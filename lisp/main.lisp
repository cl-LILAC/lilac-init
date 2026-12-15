(in-package #:cl-init)

;;; ---------------------------------------------------------------------------
;;; PID 1 Boot Sequence, Fault Containment, and CLI Entrypoint
;;; ---------------------------------------------------------------------------

(defun %current-pid ()
  (sb-posix:getpid))

(defun %signal-notify-fd-if-present ()
  "If env var LILAC_NOTIFY_FD is set to an integer fd >= 3, write \"ready\\n\" and close it.
Returns T if a valid notify fd was signaled, NIL otherwise."
  (let* ((raw (sb-posix:getenv "LILAC_NOTIFY_FD"))
         (trimmed (when (stringp raw)
                    (string-trim '(#\Space #\Tab #\Return #\Newline) raw)))
         (fd (when (and trimmed (> (length trimmed) 0))
               (ignore-errors (parse-integer trimmed)))))
    (when (and (integerp fd) (>= fd 3))
      (let ((octets (sb-ext:string-to-octets (format nil "ready~%") :external-format :utf-8))
            (wrote nil))
        (unwind-protect
             (handler-case
                 (let ((n (sb-sys:with-pinned-objects (octets)
                            (sb-posix:write fd (sb-sys:vector-sap octets) (length octets)))))
                   (setf wrote (and (integerp n) (> n 0))))
               (error () nil))
          (ignore-errors (sb-posix:close fd))
          (ignore-errors (sb-posix:unsetenv "LILAC_NOTIFY_FD")))
        (when wrote
          (record-log :info :init
                      (format nil "Signaled readiness on LILAC_NOTIFY_FD=~D" fd)
                      :data (list :notify-fd fd)))
        wrote))))

(defun %open-console-stream (&optional (path "/dev/console"))
  "Open PATH (default /dev/console) for PID 1 log mirroring.
When PATH is \"none\" or \"/dev/null\", returns NIL so console mirroring is disabled
while structured logs still stream to lilac-logd and the in-memory ring."
  (cond
    ((or (null path) (string= path "") (string-equal path "none") (string= path "/dev/null"))
     nil)
    (t
     (or (ignore-errors
           (open path :direction :output :if-exists :append :if-does-not-exist nil))
         (unless (string= path "/dev/console")
           (ignore-errors
             (open "/dev/console" :direction :output :if-exists :append :if-does-not-exist nil)))
         *standard-output*))))

(defun %detect-default-control-dev (cmdline)
  "Resolve serial control device from kernel cmdline or auto-detect virtio-serial port."
  (or (cmdline-value cmdline "lilac.control_dev")
      (when (probe-file "/dev/virtio-ports/org.lilac.control")
        "/dev/virtio-ports/org.lilac.control")))

(defun %run-resilient-pid1-supervisor (sup)
  "Run SUP inside a fault-containment barrier so unexpected Lisp errors never kill PID 1."
  (loop
    (let ((action
            (handler-case
                (run-supervisor sup)
              (error (c)
                (record-log :error :init
                            (format nil "Caught unhandled supervisor error in PID 1: ~A" c)
                            :data (list :condition (princ-to-string c)))
                (ignore-errors
                  (when *console-log-stream*
                    (format *console-log-stream* "~&[PID 1 FAULT CONTAINED] ~A~%" c)
                    (force-output *console-log-stream*)))
                (sleep 0.5)
                nil))))
      (when action
        (return action)))))

(defun %boot-pid1 (&key socket-path control-dev manifest-path manifest-dir)
  "Full Linux PID 1 early boot, service startup, supervision, and clean power transition."
  (sb-ext:disable-debugger)
  (setf *boot-monotonic-seconds* (%monotonic-seconds))
  (let ((console (%open-console-stream)))
    (setf *console-log-stream* console)
    (record-log :info :init
                (format nil "LILAC cl-init starting as PID 1 (SBCL ~A on ~A)"
                        (lisp-implementation-version) (machine-type)))
    ;; 1. Early mounts + persistent /etc/fstab mounts (@home, @var-log, @lilac-generations, /efi)
    (let* ((early-cmdline (read-kernel-cmdline))
           (ro-root (cmdline-value early-cmdline "lilac.ro_root")))
      (mount-early-filesystems :remount-rw (not ro-root))
      (mount-fstab))
    ;; 2. Re-read /proc/cmdline now that /proc is guaranteed mounted
    (let* ((cmdline (read-kernel-cmdline))
           (log-dev (cmdline-value cmdline "lilac.log_dev"))
           (hostname (or (cmdline-value cmdline "lilac.hostname")
                         (read-etc-hostname)
                         "lilac"))
           (manifest (or manifest-path
                         (cmdline-value cmdline "lilac.manifest")
                         *default-manifest-path*))
           (manifest-d (or manifest-dir
                           (cmdline-value cmdline "lilac.manifest_dir")
                           *default-manifest-dir*))
           (gen-root (cmdline-value cmdline "lilac.generations_root"))
           (ctrl-dev (or control-dev
                         (%detect-default-control-dev cmdline)))
           (sock-path (or socket-path *default-control-socket-path*)))
      (when log-dev
        (let ((old *console-log-stream*)
              (new (%open-console-stream log-dev)))
          (setf *console-log-stream* new)
          (when (and old (not (eq old new)) (not (eq old *standard-output*)))
            (ignore-errors (close old)))
          (record-log :info :init
                      (format nil "Switched PID 1 console log target to ~A" log-dev)
                      :data (list :log-dev log-dev))))
      (when gen-root
        (setf *generations-root* gen-root))
      ;; 3. Basic host setup & signal handlers
      (set-system-hostname hostname)
      (bring-up-loopback)
      (install-pid1-signal-handlers :pid 1)
      ;; 4. Control server (/run/cl-init/control.sock + optional serial/virtio-serial bridge)
      ;;    plus kernel hotplug netlink uevent monitor
      (let* ((*active-manifest-path* manifest)
             (*active-manifest-dir* manifest-d)
             (srv (start-control-server sock-path))
             (umon (open-uevent-monitor))
             (sup (make-supervisor :socket-server srv
                                   :uevent-monitor umon
                                   :tick-seconds 0.1
                                   :reap-orphans-p t)))
        (setf *supervisor* sup)
        (when ctrl-dev
          (attach-control-serial srv ctrl-dev))
        ;; 5. Load declarative boot manifest + drop-in directory & start autostart services
        (handler-case
            (load-service-manifest :path manifest :if-does-not-exist :warn)
          (error (c)
            (record-log :error :init
                        (format nil "Failed to load manifest ~A: ~A" manifest c))))
        (handler-case
            (load-service-manifest-dir :dir manifest-d)
          (error (c)
            (record-log :error :manifest
                        (format nil "Failed to load manifest dir ~A: ~A" manifest-d c))))
        (handler-case
            (start-autostart-services sup)
          (error (c)
            (record-log :error :init
                        (format nil "Error starting autostart services: ~A" c))))
        ;; 6. Readiness banner for serial monitors / QEMU smoke tests
        (record-log :info :init
                    (format nil "LILAC cl-init PID 1 ready (host=~A services=~D cgroup2=~A uevent=~A control-dev=~A)"
                            hostname
                            (hash-table-count *services*)
                            (if (cgroup2-available-p) "yes" "no")
                            (if (uevent-monitor-fd umon) "yes" "no")
                            (or ctrl-dev "none"))
                    :data (list :hostname hostname
                                :services (hash-table-count *services*)
                                :cgroup2 (cgroup2-available-p)
                                :uevent (not (null (uevent-monitor-fd umon)))
                                :control-dev ctrl-dev))
        ;; 7. Supervise until power action requested, then power off / reboot cleanly
        (let ((action
                (unwind-protect
                     (%run-resilient-pid1-supervisor sup)
                  (ignore-errors (close-uevent-monitor umon))
                  (ignore-errors (stop-control-server srv))
                  (setf *supervisor* nil))))
          (execute-power-action (or action :poweroff) :pid 1))))))

(defun cl-init-main (&key dry-run socket-path control-dev manifest-path manifest-dir
                          (serve nil) (console nil) (initrd nil))
  "Programmatic entrypoint for cl-init.
- When PID == 1 and DRY-RUN is NIL:
  * If INITRD or /etc/lilac/initrd-mode is present, runs early-boot initramfs mode (boot-initrd).
  * Otherwise executes the full Linux PID 1 boot & supervision loop.
- With :DRY-RUN T :SERVE NIL (or non-PID-1 without :SERVE), runs smoke check and returns :DRY-RUN-OK.
- With :SERVE T, runs the real supervisor + Unix socket (+ optional serial control & manifest) unprivileged."
  (let ((pid (%current-pid)))
    (when console
      (setf *console-log-stream* *standard-output*))
    (cond
      ((and (= pid 1) (not dry-run) (or initrd (initramfs-mode-p)))
       (boot-initrd))
      ((and (= pid 1) (not dry-run))
       (%boot-pid1 :socket-path socket-path
                   :control-dev control-dev
                   :manifest-path manifest-path
                   :manifest-dir manifest-dir))
      ((not serve)
       (record-log :info :init
                   (format nil "cl-init starting (pid=~D dry-run=~A serve=NIL)"
                           pid (not (null dry-run)))
                   :data (list :pid pid :dry-run (not (null dry-run)) :serve nil))
       (format t "~&cl-init: running in non-PID-1 / dry-run mode (pid=~D, services=~D)~%"
               pid (hash-table-count *services*))
       :dry-run-ok)
      (t
       (let ((*active-manifest-path* (or manifest-path
                                         *active-manifest-path*
                                         (if manifest-dir :none *default-manifest-path*)))
             (*active-manifest-dir* (or manifest-dir
                                        *active-manifest-dir*
                                        (if manifest-path :none *default-manifest-dir*))))
         (setf *boot-monotonic-seconds* (%monotonic-seconds))
         (record-log :info :init
                     (format nil "cl-init serving in non-PID-1 mode (pid=~D)" pid)
                     :data (list :pid pid :dry-run (not (null dry-run)) :serve t))
         (when manifest-path
           (load-service-manifest :path manifest-path :if-does-not-exist :warn))
         (when manifest-dir
           (load-service-manifest-dir :dir manifest-dir))
         (let* ((path (or socket-path
                          (format nil "/tmp/cl-init-~D.sock" pid)))
                (srv (start-control-server path))
                (sup (make-supervisor :socket-server srv :tick-seconds 0.05)))
           (setf *supervisor* sup)
           (unwind-protect
                (progn
                  (install-pid1-signal-handlers :pid pid)
                  (when control-dev
                    (attach-control-serial srv control-dev))
                  (handler-case
                      (start-autostart-services sup)
                    (error (c)
                      (record-log :error :init
                                  (format nil "Error starting autostart services: ~A" c))))
                  (%signal-notify-fd-if-present)
                  (run-supervisor sup))
             (ignore-errors (stop-all-services sup))
             (ignore-errors (stop-control-server srv))
             (setf *supervisor* nil))))))))

;;; ---------------------------------------------------------------------------
;;; Standalone CLI helper (--ctl / --serve / --dry-run / PID 1 auto-detect)
;;; ---------------------------------------------------------------------------

(defun %shortcut->control-request (arg)
  (cond
    ((string-equal arg "ping")        '(:id 1 :op :ping :args nil))
    ((string-equal arg "list")        '(:id 1 :op :list-services :args nil))
    ((string-equal arg "faults")      '(:id 1 :op :list-faults :args nil))
    ((string-equal arg "logs")        '(:id 1 :op :recent-logs :args (:limit 50)))
    ((string-equal arg "generations") '(:id 1 :op :list-generations :args nil))
    ((string-equal arg "reload")      '(:id 1 :op :reload-manifests :args nil))
    ((string-equal arg "poweroff")    '(:id 1 :op :system-power :args (:action :poweroff)))
    ((string-equal arg "reboot")      '(:id 1 :op :system-power :args (:action :reboot)))
    ((string-equal arg "halt")        '(:id 1 :op :system-power :args (:action :halt)))
    ((string-equal arg "stop")        '(:id 1 :op :system-power :args (:action :stop)))
    (t
     (let ((form (%safe-parse-sexp-line arg)))
       (if (and (listp form) (getf form :id))
           form
           (append (list :id 1) form))))))

(defun %parse-cli-args (argv)
  "Parse POSIX argv (excluding program name) into a keyword plist."
  (let ((mode :auto)
        (socket-path nil)
        (control-dev nil)
        (manifest-path nil)
        (manifest-dir nil)
        (generations-root nil)
        (console nil)
        (ctl-expr nil)
        (i 0)
        (n (length argv)))
    (loop while (< i n) do
      (let ((a (nth i argv)))
        (cond
          ((string= a "--dry-run")     (setf mode :dry-run))
          ((string= a "--serve")       (setf mode :serve))
          ((string= a "--console")     (setf console t))
          ((string= a "--socket")      (incf i) (setf socket-path (nth i argv)))
          ((string= a "--control-dev") (incf i) (setf control-dev (nth i argv)))
          ((string= a "--manifest")         (incf i) (setf manifest-path (nth i argv)))
          ((string= a "--manifest-dir")     (incf i) (setf manifest-dir (nth i argv)))
          ((string= a "--generations-root") (incf i) (setf generations-root (nth i argv)))
          ((string= a "--ctl")
           (setf mode :ctl)
           (incf i) (setf socket-path (nth i argv))
           (incf i) (setf ctl-expr (nth i argv)))
          ((or (string= a "-h") (string= a "--help"))
           (setf mode :help))))
      (incf i))
    (list :mode mode
          :socket-path socket-path
          :control-dev control-dev
          :manifest-path manifest-path
          :manifest-dir manifest-dir
          :generations-root generations-root
          :console console
          :ctl-expr ctl-expr)))

(defun cl-init-cli-main ()
  "Executable toplevel for build/cl-init. Auto-boots PID 1 (initrd or real root) when getpid()==1."
  (let ((pid (%current-pid)))
    (when (= pid 1)
      (cl-init-main :dry-run nil
                    :initrd (not (null (member "--initrd" (rest sb-ext:*posix-argv*) :test #'string=))))
      ;; Never return from PID 1
      (loop (sleep 1)))
    (let* ((opts (%parse-cli-args (rest sb-ext:*posix-argv*)))
           (mode (getf opts :mode)))
      (case mode
        (:help
         (format t "Usage: cl-init [--dry-run | --serve | --ctl SOCKET EXPR]~%")
         (format t "  --serve [--socket PATH] [--control-dev DEV] [--manifest FILE] [--manifest-dir DIR] [--console]~%")
         (format t "  --ctl SOCKET (ping|list|faults|logs|reload|poweroff|reboot|'<sexp>')~%")
         (sb-ext:exit :code 0))
        (:ctl
         (handler-case
             (let* ((sock (or (getf opts :socket-path) *default-control-socket-path*))
                    (req (%shortcut->control-request (or (getf opts :ctl-expr) "ping")))
                    (resp (control-call sock req :timeout-seconds 5.0)))
               (format t "~S~%" resp)
               (sb-ext:exit :code (if (getf resp :ok) 0 1)))
           (error (c)
             (format *error-output* "cl-init --ctl error: ~A~%" c)
             (sb-ext:exit :code 2))))
        (:serve
         (sb-ext:disable-debugger)
         (when (getf opts :generations-root)
           (setf *generations-root* (getf opts :generations-root)))
         (handler-case
             (progn
               (cl-init-main :dry-run t
                             :serve t
                             :socket-path (getf opts :socket-path)
                             :control-dev (getf opts :control-dev)
                             :manifest-path (getf opts :manifest-path)
                             :manifest-dir (getf opts :manifest-dir)
                             :console (getf opts :console))
               (sb-ext:exit :code 0))
           (error (c)
             (format *error-output* "cl-init --serve error: ~A~%" c)
             (force-output *error-output*)
             (sb-ext:exit :code 2))))
        (otherwise
         (cl-init-main :dry-run t :serve nil :console (getf opts :console))
         (sb-ext:exit :code 0))))))
