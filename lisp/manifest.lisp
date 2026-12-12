(in-package #:cl-init)

;;; ---------------------------------------------------------------------------
;;; Safe Declarative Boot Manifest Loader (*read-eval* strictly NIL)
;;;
;;; Reads pure-data s-expression service descriptors from /etc/lilac/services.lisp
;;; (or another path specified via --manifest / lilac.manifest= on /proc/cmdline).
;;;
;;; Accepted top-level form shapes:
;;;   (:name :heartbeat :command ("/bin/sh" "-c" "...") :autostart t ...)
;;;   (service :name :heartbeat :command ("/bin/sh" "-c" "...") ...)
;;; ---------------------------------------------------------------------------

(defparameter *default-manifest-path* "/etc/lilac/services.lisp")

(defun %extract-service-plist (form)
  (cond
    ((and (consp form) (keywordp (first form)))
     form)
    ((and (consp form)
          (symbolp (first form))
          (string-equal (symbol-name (first form)) "SERVICE")
          (listp (rest form)))
     (rest form))
    (t
     (error "Invalid manifest entry (expected service plist): ~S" form))))

(defun %validate-and-register-manifest-entry (form)
  (let* ((plist (%extract-service-plist form))
         (name (getf plist :name))
         (command (getf plist :command))
         (deps (getf plist :dependencies))
         (restart-policy (or (getf plist :restart-policy) :on-failure))
         (max-restarts (or (getf plist :max-restarts) 5))
         (backoff (or (getf plist :backoff-seconds) 0.5))
         (description (or (getf plist :description) ""))
         (cgroup (or (getf plist :cgroup)
                     (and (symbolp name)
                          (format nil "/sys/fs/cgroup/cl-init/~(~A~)" name))))
         (autostart (if (member :autostart plist)
                        (not (null (getf plist :autostart)))
                        t)))
    (unless (and (symbolp name) (not (null name)))
      (error "Manifest service missing valid :name: ~S" form))
    (unless (and (consp command) (every #'stringp command))
      (error "Manifest service ~S requires :command list of strings" name))
    (unless (and (listp deps) (every #'symbolp deps))
      (error "Manifest service ~S has invalid :dependencies: ~S" name deps))
    (unless (member restart-policy '(:always :on-failure :never))
      (error "Manifest service ~S has invalid :restart-policy: ~S" name restart-policy))
    (register-service
     (make-instance 'service
                    :name name
                    :command command
                    :dependencies deps
                    :restart-policy restart-policy
                    :max-restarts max-restarts
                    :backoff-seconds backoff
                    :description description
                    :cgroup cgroup
                    :autostart autostart))))

(defun load-service-manifest-stream (stream &key (source-label "<stream>"))
  "Read pure-data service specs from STREAM with *READ-EVAL* strictly NIL.
Returns the list of registered SERVICE instances."
  (let ((*read-eval* nil)
        (*package* (find-package :cl-init))
        (loaded '()))
    (loop for form = (read stream nil :eof)
          until (eq form :eof)
          do (push (%validate-and-register-manifest-entry form) loaded))
    (let ((services (nreverse loaded)))
      (record-log :info :init
                  (format nil "Loaded ~D service~:P from manifest ~A"
                          (length services) source-label)
                  :data (list :source source-label
                              :services (mapcar #'service-name services)))
      services)))

(defun load-service-manifest-string (text &key (source-label "<string>"))
  (with-input-from-string (in text)
    (load-service-manifest-stream in :source-label source-label)))

(defun load-service-manifest (&key (path *default-manifest-path*) (if-does-not-exist :warn))
  "Load declarative service definitions from PATH.
IF-DOES-NOT-EXIST may be :WARN (default, returns NIL) or :ERROR."
  (if (probe-file path)
      (with-open-file (in path :direction :input :external-format :utf-8)
        (load-service-manifest-stream in :source-label (namestring path)))
      (ecase if-does-not-exist
        (:warn
         (record-log :warn :init
                     (format nil "Service manifest not found at ~A; starting with empty registry" path)
                     :data (list :path path))
         nil)
        (:error
         (error "Service manifest not found: ~A" path)))))
