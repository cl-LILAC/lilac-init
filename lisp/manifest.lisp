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
(defparameter *default-manifest-dir* "/etc/lilac/services.d")

(defvar *active-manifest-path* nil
  "Active manifest file path configured at startup (NIL falls back to *DEFAULT-MANIFEST-PATH*).")

(defvar *active-manifest-dir* nil
  "Active drop-in manifest directory configured at startup (NIL falls back to *DEFAULT-MANIFEST-DIR*).")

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

(defun %validate-manifest-entry (form)
  "Validate pure-data manifest FORM and return a normalized service descriptor plist
without mutating *SERVICES*."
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
    (list :name name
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
          :autostart autostart)))

(defun %descriptor->service (descriptor)
  (apply #'make-instance 'service descriptor))

(defun %parse-manifest-stream (stream)
  "Read and validate all service descriptors from STREAM with *READ-EVAL* strictly NIL.
Does not mutate *SERVICES*."
  (let ((*read-eval* nil)
        (*package* (find-package :cl-init))
        (descriptors '()))
    (loop for form = (read stream nil :eof)
          until (eq form :eof)
          do (push (%validate-manifest-entry form) descriptors))
    (nreverse descriptors)))

(defun %parse-manifest-file (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (%parse-manifest-stream in)))

(defun load-service-manifest-stream (stream &key (source-label "<stream>"))
  "Read pure-data service specs from STREAM with *READ-EVAL* strictly NIL.
Returns the list of registered SERVICE instances."
  (let* ((descriptors (%parse-manifest-stream stream))
         (services (mapcar (lambda (desc)
                             (register-service (%descriptor->service desc)))
                           descriptors)))
    (record-log :info :init
                (format nil "Loaded ~D service~:P from manifest ~A"
                        (length services) source-label)
                :data (list :source source-label
                            :services (mapcar #'service-name services)))
    services))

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

;;; ---------------------------------------------------------------------------
;;; Drop-in Manifest Directory Loader (/etc/lilac/services.d/*.lisp) & Reload
;;; ---------------------------------------------------------------------------

(defun %manifest-directory-p (path)
  (handler-case
      (sb-posix:s-isdir (sb-posix:stat-mode (sb-posix:stat path)))
    (error () nil)))

(defun %manifest-lisp-filename-p (name)
  (and (stringp name)
       (> (length name) 5)
       (char/= (char name 0) #\.)
       (string= name ".lisp" :start1 (- (length name) 5))))

(defun %join-dir-entry (dir-str name)
  (let ((trimmed (string-right-trim "/" dir-str)))
    (if (zerop (length trimmed))
        (format nil "/~A" name)
        (format nil "~A/~A" trimmed name))))

(defun %list-manifest-dir-files (dir)
  "List *.lisp files in DIR using POSIX opendir/readdir, sorted lexicographically
with STRING<, skipping dotfiles and subdirectories."
  (let ((dir-str (cond
                   ((stringp dir) dir)
                   ((pathnamep dir) (namestring dir))
                   (t nil))))
    (when (and dir-str (> (length dir-str) 0) (%manifest-directory-p dir-str))
      (let ((names '()))
        (handler-case
            (let ((d (sb-posix:opendir dir-str)))
              (unwind-protect
                   (loop for ent = (sb-posix:readdir d)
                         until (sb-alien:null-alien ent)
                         do (let ((name (sb-posix:dirent-name ent)))
                              (when (%manifest-lisp-filename-p name)
                                (let ((full (%join-dir-entry dir-str name)))
                                  (unless (%manifest-directory-p full)
                                    (push name names))))))
                (sb-posix:closedir d)))
          (error (c)
            (record-log :error :manifest
                        (format nil "Failed to scan manifest directory ~A: ~A" dir-str c)
                        :data (list :dir dir-str :error (princ-to-string c)))
            (return-from %list-manifest-dir-files nil)))
        (mapcar (lambda (name) (%join-dir-entry dir-str name))
                (sort names #'string<))))))

(defun load-service-manifest-dir (&key (dir *default-manifest-dir*))
  "Load all sorted *.lisp drop-in manifests from DIR using the strict pure-data parser.
Malformed drop-in files are contained and logged via :ERROR :MANIFEST without preventing
other drop-ins or PID 1 from loading. Returns the list of registered service names."
  (let ((files (%list-manifest-dir-files dir))
        (registered '()))
    (dolist (file files)
      (handler-case
          (let ((services (load-service-manifest :path file :if-does-not-exist :error)))
            (dolist (svc services)
              (push (service-name svc) registered)))
        (error (c)
          (record-log :error :manifest
                      (format nil "Failed to load drop-in manifest ~A: ~A" file c)
                      :data (list :path file :error (princ-to-string c))))))
    (nreverse registered)))

(defun %service-stopped-no-pid-p (svc)
  (and (eq (service-state svc) :stopped)
       (null (service-pid svc))
       (not (and (service-process svc)
                 (ignore-errors (sb-ext:process-alive-p (service-process svc)))))))

(defun reload-service-manifests (&key (path *default-manifest-path*) (dir *default-manifest-dir*))
  "Non-disruptively reload declarative manifests from PATH and drop-in directory DIR.
Parses each file into pure-data descriptors before mutating *SERVICES*:
- Unregistered services are registered (collected in :ADDED).
- Registered :STOPPED services with no live PID are updated cleanly (:UPDATED).
- Active services (:RUNNING, :STARTING, :WAITING, :STOPPING, etc.) are left untouched (:SKIPPED-ACTIVE)."
  (let ((by-name (make-hash-table :test #'eq))
        (order '()))
    (flet ((ingest-file (file)
             (handler-case
                 (let ((descriptors (%parse-manifest-file file)))
                   (dolist (desc descriptors)
                     (let ((name (getf desc :name)))
                       (unless (gethash name by-name)
                         (push name order))
                       (setf (gethash name by-name) desc))))
               (error (c)
                 (record-log :error :manifest
                             (format nil "Failed to parse manifest ~A during reload: ~A" file c)
                             :data (list :path file :error (princ-to-string c)))))))
      (when (and path
                 (or (stringp path) (pathnamep path))
                 (probe-file path)
                 (not (%manifest-directory-p (if (pathnamep path) (namestring path) path))))
        (ingest-file path))
      (dolist (file (%list-manifest-dir-files dir))
        (ingest-file file)))
    (let ((added '())
          (updated '())
          (skipped-active '()))
      (dolist (name (nreverse order))
        (let ((desc (gethash name by-name))
              (existing (find-service name)))
          (cond
            ((null existing)
             (register-service (%descriptor->service desc))
             (push name added))
            ((%service-stopped-no-pid-p existing)
             (register-service (%descriptor->service desc))
             (push name updated))
            (t
             (push name skipped-active)))))
      (let ((added (nreverse added))
            (updated (nreverse updated))
            (skipped-active (nreverse skipped-active))
            (total (hash-table-count *services*)))
        (record-log :info :manifest
                    (format nil "Reloaded manifests (added=~D updated=~D skipped-active=~D total=~D)"
                            (length added) (length updated) (length skipped-active) total)
                    :data (list :path path
                                :dir dir
                                :added added
                                :updated updated
                                :skipped-active skipped-active
                                :total total))
        (list :reloaded t
              :added added
              :updated updated
              :skipped-active skipped-active
              :total total)))))
