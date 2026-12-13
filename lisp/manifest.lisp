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

(defun %valid-stdio-p (stdio)
  (or (member stdio '(:pipe :null))
      (and (consp stdio)
           (eq (first stdio) :tty)
           (stringp (second stdio))
           (null (cddr stdio)))))

(defun %valid-readiness-p (r)
  (or (member r '(:immediate :notify-fd :control-ack))
      (and (consp r)
           (eq (first r) :path)
           (stringp (second r))
           (null (cddr r)))))

(defun %valid-user-or-group-p (val)
  (or (null val)
      (and (stringp val) (> (length val) 0))
      (and (integerp val) (>= val 0))))

(defun %validate-and-register-manifest-entry (form)
  (let* ((plist (%extract-service-plist form))
         (name (getf plist :name))
         (command (getf plist :command))
         (deps (getf plist :dependencies))
         (wants (getf plist :wants))
         (after (getf plist :after))
         (user (getf plist :user))
         (group (getf plist :group))
         (env (getf plist :env))
         (clear-env (not (null (getf plist :clear-env))))
         (working-dir (getf plist :working-dir))
         (stdio (if (member :stdio plist) (getf plist :stdio) :pipe))
         (setsid (if (member :setsid plist) (not (null (getf plist :setsid))) nil))
         (readiness (if (member :readiness plist) (getf plist :readiness) :immediate))
         (readiness-timeout (or (getf plist :readiness-timeout) 15.0))
         (generation-slot (getf plist :generation-slot))
         (generation-grace-seconds (getf plist :generation-grace-seconds))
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
    (unless (and (listp wants) (every #'symbolp wants))
      (error "Manifest service ~S has invalid :wants: ~S" name wants))
    (unless (and (listp after) (every #'symbolp after))
      (error "Manifest service ~S has invalid :after: ~S" name after))
    (unless (%valid-user-or-group-p user)
      (error "Manifest service ~S has invalid :user: ~S" name user))
    (unless (%valid-user-or-group-p group)
      (error "Manifest service ~S has invalid :group: ~S" name group))
    (unless (and (listp env) (every (lambda (s) (and (stringp s) (position #\= s))) env))
      (error "Manifest service ~S has invalid :env (expected list of \"KEY=VAL\"): ~S" name env))
    (unless (or (null working-dir) (stringp working-dir))
      (error "Manifest service ~S has invalid :working-dir: ~S" name working-dir))
    (unless (%valid-stdio-p stdio)
      (error "Manifest service ~S has invalid :stdio: ~S" name stdio))
    (unless (%valid-readiness-p readiness)
      (error "Manifest service ~S has invalid :readiness: ~S" name readiness))
    (unless (and (realp readiness-timeout) (> readiness-timeout 0))
      (error "Manifest service ~S has invalid :readiness-timeout: ~S" name readiness-timeout))
    (unless (or (null generation-slot) (symbolp generation-slot))
      (error "Manifest service ~S has invalid :generation-slot: ~S" name generation-slot))
    (unless (or (null generation-grace-seconds)
                (and (realp generation-grace-seconds) (> generation-grace-seconds 0)))
      (error "Manifest service ~S has invalid :generation-grace-seconds: ~S"
             name generation-grace-seconds))
    (unless (member restart-policy '(:always :on-failure :never))
      (error "Manifest service ~S has invalid :restart-policy: ~S" name restart-policy))
    (register-service
     (make-instance 'service
                    :name name
                    :command command
                    :dependencies deps
                    :wants wants
                    :after after
                    :user user
                    :group group
                    :env env
                    :clear-env clear-env
                    :working-dir working-dir
                    :stdio stdio
                    :setsid setsid
                    :readiness readiness
                    :readiness-timeout readiness-timeout
                    :generation-slot generation-slot
                    :generation-grace-seconds generation-grace-seconds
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
