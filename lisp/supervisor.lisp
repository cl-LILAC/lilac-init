(in-package #:cl-init)

;;; ---------------------------------------------------------------------------
;;; Generic hooks implemented by control-server (in socket.lisp)
;;; ---------------------------------------------------------------------------

(defgeneric poll-control-server (server supervisor)
  (:documentation "Accept connections and dispatch pending control socket/serial requests.")
  (:method ((server null) supervisor)
    (declare (ignore supervisor))
    nil))

(defgeneric broadcast-control-event (server event-plist)
  (:documentation "Broadcast an async event envelope to subscribed control clients.")
  (:method ((server null) event-plist)
    (declare (ignore event-plist))
    nil))

(defgeneric control-server-poll-fds (server)
  (:documentation "Return integer file descriptors to watch with poll(2).")
  (:method ((server null))
    nil))

(defgeneric control-server-write-poll-fds (server)
  (:documentation "Return integer file descriptors with queued outbound writes to watch for POLLOUT.")
  (:method ((server null))
    nil))

;;; ---------------------------------------------------------------------------
;;; Monotonic clock helper (immune to wall-clock jumps)
;;; ---------------------------------------------------------------------------

(defun %monotonic-seconds ()
  (/ (get-internal-real-time)
     (float internal-time-units-per-second 1.0d0)))

;;; ---------------------------------------------------------------------------
;;; Spawn Trampoline Discovery (lilac-spawn)
;;; ---------------------------------------------------------------------------

(defparameter *spawn-helper-path* nil
  "Explicit override path to the lilac-spawn C exec trampoline binary.")

(defun find-spawn-helper ()
  "Locate the lilac-spawn exec trampoline binary if present on disk."
  (flet ((usable-p (p)
           (when (and (stringp p) (probe-file p))
             (handler-case
                 (progn (sb-posix:access p sb-posix:x-ok) p)
               (error () nil)))))
    (or (usable-p *spawn-helper-path*)
        (usable-p "/usr/local/libexec/lilac-spawn")
        (usable-p "/usr/local/bin/lilac-spawn")
        (usable-p (namestring (merge-pathnames "build/lilac-spawn" (truename ".")))))))

;;; ---------------------------------------------------------------------------
;;; Supervisor class
;;; ---------------------------------------------------------------------------

(defclass supervisor ()
  ((running-p        :initarg :running-p        :accessor supervisor-running-p        :initform nil)
   (shutdown-action  :initarg :shutdown-action  :accessor supervisor-shutdown-action  :initform nil)
   (socket-server    :initarg :socket-server    :accessor supervisor-socket-server    :initform nil)
   (uevent-monitor   :initarg :uevent-monitor   :accessor supervisor-uevent-monitor   :initform nil)
   (next-fault-id    :initarg :next-fault-id    :accessor supervisor-next-fault-id    :initform 1)
   (next-notify-seq  :initarg :next-notify-seq  :accessor %supervisor-notify-seq      :initform 1)
   (pending-faults   :initarg :pending-faults   :accessor supervisor-pending-faults
                     :initform (make-hash-table :test #'eql))
   (line-buffers     :initarg :line-buffers     :accessor supervisor-line-buffers
                     :initform (make-hash-table :test #'eq))
   (orphans-reaped   :initarg :orphans-reaped   :accessor supervisor-orphans-reaped   :initform 0)
   (reap-orphans-p   :initarg :reap-orphans-p   :accessor supervisor-reap-orphans-p   :initform t)
   (tick-seconds     :initarg :tick-seconds     :accessor supervisor-tick-seconds     :initform 0.1))
  (:documentation "Single-threaded non-blocking process & fault supervisor."))

(defvar *supervisor* nil
  "Active default SUPERVISOR instance.")

(defun make-supervisor (&key socket-server uevent-monitor (tick-seconds 0.1) (reap-orphans-p t))
  (make-instance 'supervisor
                 :socket-server socket-server
                 :uevent-monitor uevent-monitor
                 :tick-seconds tick-seconds
                 :reap-orphans-p reap-orphans-p))

;;; ---------------------------------------------------------------------------
;;; Event emission
;;; ---------------------------------------------------------------------------

(defmethod emit-event ((sup supervisor) topic event-name data)
  "Emit a structured event envelope to any subscribed control clients."
  (let ((envelope (list :event event-name
                        :topic topic
                        :timestamp (get-universal-time)
                        :data data)))
    (when (and sup (supervisor-socket-server sup))
      (broadcast-control-event (supervisor-socket-server sup) envelope))
    envelope))

(defmethod emit-event ((sup null) topic event-name data)
  (list :event event-name
        :topic topic
        :timestamp (get-universal-time)
        :data data))

(defun %set-service-state (sup svc new-state)
  (let ((old-state (service-state svc)))
    (unless (eq old-state new-state)
      (setf (service-state svc) new-state)
      (emit-event sup :service :service-state-changed
                  (list :name (service-name svc)
                        :from old-state
                        :to new-state
                        :pid (service-pid svc))))))

;;; ---------------------------------------------------------------------------
;;; Non-blocking child output draining (provably never blocks PID 1)
;;; ---------------------------------------------------------------------------

(defparameter *max-service-log-line* 4096)
(defparameter *max-service-drain-chars-per-tick* 65536
  "Maximum characters drained per service per supervisor tick.")
(defparameter *max-service-drain-lines-per-tick* 256
  "Maximum log lines flushed per service per supervisor tick.")

(defun %service-line-buffer (sup svc)
  (or (gethash (service-name svc) (supervisor-line-buffers sup))
      (setf (gethash (service-name svc) (supervisor-line-buffers sup))
            (make-array 128 :element-type 'character :adjustable t :fill-pointer 0))))

(defun %flush-service-line-buffer (sup svc)
  (let ((buf (%service-line-buffer sup svc)))
    (when (> (fill-pointer buf) 0)
      (let ((line (copy-seq buf)))
        (setf (fill-pointer buf) 0)
        (record-log :info (service-name svc) line
                    :data (list :pid (service-pid svc) :stream :stdout))))))

(defun %close-service-output-stream (svc)
  "Close and clear SVC's output stream so its FD is removed from poll(2)."
  (let ((stream (service-output-stream svc)))
    (when stream
      (ignore-errors (close stream))
      (setf (service-output-stream svc) nil))))

(defun %service-output-fd (svc)
  "Return the open integer FD backing SVC's captured stdout stream, or NIL."
  (let ((stream (service-output-stream svc)))
    (when (and stream (open-stream-p stream) (typep stream 'sb-sys:fd-stream))
      (let ((fd (ignore-errors (sb-sys:fd-stream-fd stream))))
        (when (and (integerp fd) (>= fd 0))
          fd)))))

(defun %drain-service-output (sup svc &key flush-partial
                                        (max-chars *max-service-drain-chars-per-tick*)
                                        (max-lines *max-service-drain-lines-per-tick*))
  "Drain immediately available characters from SVC's output stream without blocking.
Caps per-tick reads to MAX-CHARS / MAX-LINES so a noisy service cannot starve PID 1,
and closes + clears SERVICE-OUTPUT-STREAM immediately on :EOF or stream error so
poll(2) never busy-spins on POLLHUP."
  (let ((stream (service-output-stream svc)))
    (cond
      ((null stream)
       (when flush-partial
         (%flush-service-line-buffer sup svc)))
      ((not (open-stream-p stream))
       (%flush-service-line-buffer sup svc)
       (setf (service-output-stream svc) nil))
      (t
       (let ((buf (%service-line-buffer sup svc))
             (chars-read 0)
             (lines-flushed 0)
             (hit-eof-or-error nil))
         (handler-case
             (loop while (and (or (null max-chars) (< chars-read max-chars))
                              (or (null max-lines) (< lines-flushed max-lines)))
                   for ch = (read-char-no-hang stream nil :eof)
                   do (cond
                        ((null ch)
                         (return))
                        ((eq ch :eof)
                         (setf hit-eof-or-error t)
                         (return))
                        (t
                         (incf chars-read)
                         (cond
                           ((char= ch #\Newline)
                            (%flush-service-line-buffer sup svc)
                            (incf lines-flushed))
                           ((char= ch #\Return)
                            nil)
                           (t
                            (vector-push-extend ch buf)
                            (when (>= (fill-pointer buf) *max-service-log-line*)
                              (%flush-service-line-buffer sup svc)
                              (incf lines-flushed)))))))
           (error ()
             (setf hit-eof-or-error t)))
         (when (or hit-eof-or-error flush-partial)
           (%flush-service-line-buffer sup svc))
         (when hit-eof-or-error
           (%close-service-output-stream svc)))))))

(defun %close-notify-fifo (svc)
  (when (%service-notify-fd svc)
    (ignore-errors (sb-posix:close (%service-notify-fd svc)))
    (setf (%service-notify-fd svc) nil))
  (when (%service-notify-fifo-path svc)
    (ignore-errors (delete-file (%service-notify-fifo-path svc)))
    (setf (%service-notify-fifo-path svc) nil)))

(defun %close-service-process (sup svc)
  (%drain-service-output sup svc :flush-partial t)
  (%close-notify-fifo svc)
  (%close-service-output-stream svc)
  (when (service-process svc)
    (ignore-errors (sb-ext:process-close (service-process svc)))
    (setf (service-process svc) nil))
  (setf (service-pid svc) nil
        (service-ready-p svc) nil
        (%service-readiness-deadline svc) nil
        (%service-trial-promote-deadline svc) nil
        (%service-stop-deadline svc) nil
        (%service-pending-action svc) nil))

;;; ---------------------------------------------------------------------------
;;; Readiness Helpers (:immediate | (:path ...) | :notify-fd | :control-ack)
;;; ---------------------------------------------------------------------------

(defun %notify-fifo-dir ()
  (if (= (sb-posix:getpid) 1)
      "/run/cl-init/notify"
      (format nil "/tmp/cl-init-notify-~D" (sb-posix:getpid))))

(defun %open-service-notify-fifo (sup svc)
  (let* ((seq (%supervisor-notify-seq sup))
         (path (format nil "~A/~(~A~)-~D.fifo"
                       (%notify-fifo-dir) (service-name svc) seq)))
    (incf (%supervisor-notify-seq sup))
    (make-named-fifo path #o600)
    (let ((fd (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock))))
      (setf (%service-notify-fifo-path svc) path
            (%service-notify-fd svc) fd)
      path)))

(defun %arm-trial-promotion-deadline (svc)
  "If SVC is running a trial generation, arm its stability grace-window promotion deadline."
  (setf (%service-trial-promote-deadline svc) nil)
  (let ((slot (service-generation-slot svc)))
    (when slot
      (let* ((state (read-slot-state slot))
             (trial (getf state :trial))
             (active (service-active-generation svc)))
        (when (and (stringp trial) (stringp active) (string= trial active))
          (let ((grace (or (service-generation-grace-seconds svc)
                           (getf state :grace-seconds)
                           +default-grace-seconds+)))
            (setf (%service-trial-promote-deadline svc)
                  (+ (%monotonic-seconds) grace))))))))

(defun %mark-service-ready (sup svc &optional (source :readiness))
  "Transition a :STARTING service into :RUNNING (ready), closing any notify FIFO."
  (unless (service-ready-p svc)
    (%close-notify-fifo svc)
    (setf (service-ready-p svc) t
          (%service-readiness-deadline svc) nil)
    (%arm-trial-promotion-deadline svc)
    (record-log :info :service
                (format nil "Service ~S is ready (~S, pid=~D)"
                        (service-name svc) source (service-pid svc))
                :data (list :name (service-name svc)
                            :source source
                            :pid (service-pid svc)))
    (%set-service-state sup svc :running)
    (emit-event sup :service :service-ready
                (list :name (service-name svc)
                      :pid (service-pid svc)
                      :source source))))

(defun notify-service-ready (sup name)
  "Mark a :CONTROL-ACK (or :STARTING) service ready via the control protocol."
  (let ((svc (find-service name :errorp t)))
    (unless (member (service-state svc) '(:starting :running))
      (error 'service-error
             :service-name name
             :message (format nil "Service ~S is ~S, not :STARTING" name (service-state svc))))
    (%mark-service-ready sup svc :control-ack)
    svc))

(defun %check-notify-fd-ready (svc)
  "Return T if at least one byte has been written to SVC's notify FIFO."
  (let ((fd (%service-notify-fd svc)))
    (when fd
      (let ((buf (make-array 64 :element-type '(unsigned-byte 8))))
        (handler-case
            (let ((n (sb-sys:with-pinned-objects (buf)
                       (sb-posix:read fd (sb-sys:vector-sap buf) 64))))
              (and (integerp n) (> n 0)))
          (sb-posix:syscall-error () nil))))))

(defun %check-service-readiness (sup svc now)
  "Evaluate readiness for a :STARTING service; mark ready or fault on timeout."
  (let ((mode (service-readiness svc)))
    (cond
      ((eq mode :immediate)
       (%mark-service-ready sup svc :immediate))
      ((and (consp mode) (eq (first mode) :path))
       (when (probe-file (second mode))
         (%mark-service-ready sup svc :path)))
      ((eq mode :notify-fd)
       (when (%check-notify-fd-ready svc)
         (%mark-service-ready sup svc :notify-fd)))
      ((eq mode :control-ack)
       nil))
    ;; Check readiness deadline if still :STARTING
    (when (and (eq (service-state svc) :starting)
               (%service-readiness-deadline svc)
               (>= now (%service-readiness-deadline svc)))
      (let ((pid (service-pid svc)))
        (record-log :error :service
                    (format nil "Service ~S timed out waiting for readiness (~S)"
                            (service-name svc) mode)
                    :data (list :name (service-name svc) :readiness mode :pid pid))
        (when (and (service-process svc) (sb-ext:process-alive-p (service-process svc)))
          (ignore-errors (sb-ext:process-kill (service-process svc) sb-posix:sigterm))
          (kill-service-cgroup (service-cgroup svc))
          (ignore-errors (sb-ext:process-kill (service-process svc) sb-posix:sigkill)))
        (%close-service-process sup svc)
        (%record-service-failure sup svc :readiness-timeout
                                 (format nil "readiness (~S) timed out after ~,2Fs"
                                         mode (service-readiness-timeout svc))
                                 nil)))))

;;; ---------------------------------------------------------------------------
;;; Low-level process spawn (routes through lilac-spawn trampoline when available)
;;; ---------------------------------------------------------------------------

(defun %service-needs-trampoline-p (svc)
  (or (service-user svc)
      (service-group svc)
      (service-env svc)
      (service-clear-env svc)
      (service-working-dir svc)
      (not (eq (service-stdio svc) :pipe))
      (eq (service-readiness svc) :notify-fd)))

(defun %effective-service-command (svc)
  "Resolve SVC's launch command, honoring its active :GENERATION-SLOT if present.
Returns (VALUES cmd active-gen-id)."
  (let ((slot (service-generation-slot svc)))
    (if slot
        (multiple-value-bind (gen-id gen-cmd)
            (resolve-active-generation slot)
          (if (and gen-id (consp gen-cmd) (every #'stringp gen-cmd))
              (values gen-cmd gen-id)
              (values (service-command svc) nil)))
        (values (service-command svc) nil))))

(defun %build-spawn-command (sup svc helper cmd)
  "Return (VALUES prog args notify-fifo-path) for spawning SVC with CMD."
  (let* ((stdio (service-stdio svc))
         (tty-dev (when (and (consp stdio) (eq (first stdio) :tty)) (second stdio)))
         (notify-path (when (eq (service-readiness svc) :notify-fd)
                        (%open-service-notify-fifo sup svc))))
    (cond
      (helper
       (let ((args '())
             (cg (ensure-service-cgroup (service-cgroup svc))))
         (when cg
           (push "--cgroup" args)
           (push cg args)
           (unless (= (sb-posix:getpid) 1)
             (push "--cgroup-optional" args)))
         (when (or (service-setsid svc) tty-dev)
           (push "--setsid" args))
         (cond
           (tty-dev
            (push "--tty" args)
            (push tty-dev args))
           ((eq stdio :null)
            (push "--null-stdin" args))
           (t
            (push "--null-stdin" args)))
         (when (service-working-dir svc)
           (push "--chdir" args)
           (push (service-working-dir svc) args))
         (when (service-clear-env svc)
           (push "--clear-env" args))
         (dolist (kv (service-env svc))
           (push "--env" args)
           (push kv args))
         (when notify-path
           (push "--notify-fifo" args)
           (push notify-path args))
         (when (service-group svc)
           (push "--group" args)
           (push (princ-to-string (service-group svc)) args))
         (when (service-user svc)
           (push "--user" args)
           (push (princ-to-string (service-user svc)) args))
         (push "--" args)
         (values helper (append (nreverse args) cmd) notify-path)))
      ((%service-needs-trampoline-p svc)
       (error 'service-error
              :service-name (service-name svc)
              :message "Service requires lilac-spawn trampoline, but lilac-spawn binary was not found"))
      (t
       (values (first cmd) (rest cmd) notify-path)))))

(defun %spawn-service-now (sup svc)
  "Spawn SVC's OS process immediately without checking dependencies."
  (multiple-value-bind (cmd gen-id) (%effective-service-command svc)
    (unless (and (consp cmd) (stringp (first cmd)))
      (error 'service-error
             :service-name (service-name svc)
             :message (format nil "Invalid service command: ~S" cmd)))
    (%close-service-process sup svc)
    (setf (service-active-generation svc) gen-id)
    (%set-service-state sup svc :starting)
    (handler-case
        (let* ((helper (find-spawn-helper))
               (stdio (service-stdio svc))
               (tty-p (and (consp stdio) (eq (first stdio) :tty))))
          (multiple-value-bind (prog args _notify-path)
              (%build-spawn-command sup svc helper cmd)
            (declare (ignore _notify-path))
            (let* ((proc (sb-ext:run-program prog args
                                             :search t
                                             :wait nil
                                             :input nil
                                             :output (if (or tty-p (eq stdio :null)) nil :stream)
                                             :error (if (or tty-p (eq stdio :null)) nil :output)))
                   (pid (sb-ext:process-pid proc)))
              (setf (service-process svc) proc
                    (service-pid svc) pid
                    (service-output-stream svc) (if (or tty-p (eq stdio :null))
                                                     nil
                                                     (sb-ext:process-output proc))
                    (service-next-restart-time svc) nil
                    (service-exit-status svc) nil
                    (service-ready-p svc) nil)
              ;; If trampoline wasn't used, attach cgroup post-fork as fallback
              (let ((cg-attached (if helper
                                     (not (null (ensure-service-cgroup (service-cgroup svc))))
                                     (attach-pid-to-cgroup (service-cgroup svc) pid))))
                (record-log :info :service
                            (format nil "Started service ~S (pid=~D~:[~; cgroup2~]~:[~; trampoline~]~@[ gen=~A~])"
                                    (service-name svc) pid cg-attached (not (null helper)) gen-id)
                            :data (list :name (service-name svc)
                                        :pid pid
                                        :command cmd
                                        :generation gen-id
                                        :cgroup2 cg-attached
                                        :trampoline (not (null helper))
                                        :readiness (service-readiness svc))))
              (if (eq (service-readiness svc) :immediate)
                  (progn
                    (setf (service-ready-p svc) t
                          (%service-readiness-deadline svc) nil)
                    (%arm-trial-promotion-deadline svc)
                    (%set-service-state sup svc :running))
                  (setf (%service-readiness-deadline svc)
                        (+ (%monotonic-seconds) (service-readiness-timeout svc))))
              svc)))
      (error (c)
        (%close-notify-fifo svc)
        (%record-service-failure sup svc :spawn-error (princ-to-string c) nil)
        svc))))

;;; ---------------------------------------------------------------------------
;;; Fault & restart tracking
;;; ---------------------------------------------------------------------------

(defun %register-pending-fault (sup svc reason message exit-code)
  (let* ((fid (supervisor-next-fault-id sup))
         (fault (list :id fid
                      :service (service-name svc)
                      :reason reason
                      :message message
                      :exit-code exit-code
                      :timestamp (get-universal-time)
                      :restarts '(:retry-service :disable-service :mark-failed))))
    (incf (supervisor-next-fault-id sup))
    (setf (gethash fid (supervisor-pending-faults sup)) fault)
    (emit-event sup :service :service-fault-pending fault)
    fault))

(defun list-pending-faults (sup)
  (let ((acc '()))
    (maphash (lambda (_k v) (declare (ignore _k)) (push v acc))
             (supervisor-pending-faults sup))
    (sort acc #'< :key (lambda (f) (getf f :id)))))

(defun find-pending-fault (sup fault-id)
  (gethash fault-id (supervisor-pending-faults sup)))

(defun %record-service-failure (sup svc reason message exit-code)
  (setf (service-last-fault svc)
        (list :reason reason
              :message message
              :exit-code exit-code
              :timestamp (get-universal-time)))
  (record-log :error :service
              (format nil "Service ~S faulted (~S): ~A"
                      (service-name svc) reason message)
              :data (list :name (service-name svc)
                          :reason reason
                          :exit-code exit-code
                          :restart-count (service-restart-count svc)))
  (emit-event sup :service :service-fault
              (list :name (service-name svc)
                    :reason reason
                    :message message
                    :exit-code exit-code))
  ;; Pillar 2: If SVC is running a trial generation and exhausted its trial budget,
  ;; roll back automatically to known-good and restart cleanly.
  (when (%record-trial-failure-and-maybe-rollback sup svc reason)
    (return-from %record-service-failure svc))
  (let ((policy (service-restart-policy svc))
        (count (service-restart-count svc))
        (limit (service-max-restarts svc)))
    (cond
      ((and (member policy '(:always :on-failure))
            (not (eq reason :dependency-failed))
            (< count limit))
       (incf (service-restart-count svc))
       (let* ((delay (* (service-backoff-seconds svc)
                        (expt 2 (min count 4))))
              (due (+ (%monotonic-seconds) delay)))
         (setf (service-next-restart-time svc) due)
         (record-log :warn :service
                     (format nil "Scheduling restart ~D/~D for ~S in ~,2Fs"
                             (service-restart-count svc) limit (service-name svc) delay)
                     :data (list :name (service-name svc) :delay delay))
         (%set-service-state sup svc :backoff)))
      (t
       (setf (service-next-restart-time svc) nil)
       (%set-service-state sup svc :failed)
       (%register-pending-fault sup svc reason message exit-code)))))

(defun resolve-pending-fault (sup fault-id restart-name)
  "Invoke RESTART-NAME (:retry-service, :disable-service, :mark-failed) on FAULT-ID."
  (let ((fault (find-pending-fault sup fault-id)))
    (unless fault
      (error 'service-error
             :service-name fault-id
             :message (format nil "No pending fault with id ~S" fault-id)))
    (let* ((svc-name (getf fault :service))
           (svc (find-service svc-name :errorp t)))
      (ecase restart-name
        (:retry-service
         (remhash fault-id (supervisor-pending-faults sup))
         (setf (service-restart-count svc) 0
               (service-next-restart-time svc) nil)
         (start-service sup svc-name)
         (list :fault-id fault-id :service svc-name :action :retry-service
               :state (service-state svc)))
        (:disable-service
         (remhash fault-id (supervisor-pending-faults sup))
         (setf (service-restart-policy svc) :never
               (service-next-restart-time svc) nil)
         (%set-service-state sup svc :disabled)
         (list :fault-id fault-id :service svc-name :action :disable-service
               :state (service-state svc)))
        (:mark-failed
         (remhash fault-id (supervisor-pending-faults sup))
         (%set-service-state sup svc :failed)
         (list :fault-id fault-id :service svc-name :action :mark-failed
               :state (service-state svc)))))))

;;; ---------------------------------------------------------------------------
;;; Dependency readiness gating & Public Supervisor Control Operations
;;; ---------------------------------------------------------------------------

(defun %hard-dependencies-ready-p (svc)
  (every (lambda (dep-name)
           (let ((dep (find-service dep-name)))
             (and dep (eq (service-state dep) :running))))
         (service-dependencies svc)))

(defun %failed-hard-dependency (svc)
  (find-if (lambda (dep-name)
             (let ((dep (find-service dep-name)))
               (and dep (member (service-state dep) '(:failed :disabled)))))
           (service-dependencies svc)))

(defun %start-ordered-services (sup order)
  (dolist (svc order)
    (cond
      ((member (service-state svc) '(:running :starting :waiting))
       nil)
      ((eq (service-state svc) :stopping)
       ;; Service is already winding down asynchronously; queue restart once exit completes
       (setf (%service-pending-action svc) :restart))
      (t
       (setf (service-restart-count svc) 0
             (service-next-restart-time svc) nil)
       (cond
         ((%hard-dependencies-ready-p svc)
          (%spawn-service-now sup svc))
         ((%failed-hard-dependency svc)
          (let ((bad (%failed-hard-dependency svc)))
            (%record-service-failure sup svc :dependency-failed
                                     (format nil "Hard dependency ~S is not healthy" bad)
                                     nil)))
         (t
          (%set-service-state sup svc :waiting)))))))

(defun start-service (sup name)
  "Start service NAME, its hard dependencies, and any registered soft :WANTS in order.
Services whose hard dependencies are still :STARTING (awaiting readiness) enter :WAITING
and spawn automatically as soon as those dependencies become :RUNNING."
  (let ((order (resolve-start-order (list name))))
    (%start-ordered-services sup order)
    (find-service name :errorp t)))

(defun start-autostart-services (sup)
  "Start all registered services with AUTOSTART enabled in topological order."
  (let ((targets (loop for svc in (list-services)
                       when (service-autostart svc)
                         collect (service-name svc))))
    (when targets
      (let ((order (resolve-start-order targets)))
        (%start-ordered-services sup order)
        order))))

(defun %finish-stop-service (sup svc)
  "Finalize a stopped service (cgroup cleanup, fd close, :STOPPED transition)
and execute any deferred :RESTART action."
  (let ((pending (%service-pending-action svc))
        (name (service-name svc)))
    (setf (%service-pending-action svc) nil
          (%service-stop-deadline svc) nil)
    ;; Clean any remaining grandchildren in its cgroup2
    (kill-service-cgroup (service-cgroup svc))
    (%close-service-process sup svc)
    (%set-service-state sup svc :stopped)
    (record-log :info :service
                (format nil "Stopped service ~S" name)
                :data (list :name name))
    (when (eq pending :restart)
      (setf (service-restart-count svc) 0
            (service-next-restart-time svc) nil)
      (start-service sup name))
    svc))

(defun %begin-stop-service (sup svc &key (timeout 2.0) pending-action)
  "Initiate non-blocking graceful shutdown (SIGTERM -> :STOPPING state).
POLL-SERVICES finishes teardown (and runs PENDING-ACTION when :RESTART) upon exit,
or escalates to cgroup.kill + SIGKILL if STOP-DEADLINE expires."
  (let ((proc (service-process svc))
        (now (%monotonic-seconds)))
    (setf (service-next-restart-time svc) nil
          (%service-readiness-deadline svc) nil
          (%service-trial-promote-deadline svc) nil
          (%service-pending-action svc) pending-action)
    (let ((new-deadline (+ now timeout)))
      (if (eq (service-state svc) :stopping)
          (when (or (null (%service-stop-deadline svc))
                    (< new-deadline (%service-stop-deadline svc)))
            (setf (%service-stop-deadline svc) new-deadline))
          (progn
            (setf (%service-stop-deadline svc) new-deadline)
            (when (and proc (sb-ext:process-alive-p proc))
              (ignore-errors (sb-ext:process-kill proc sb-posix:sigterm)))
            (%set-service-state sup svc :stopping))))
    svc))

(defun stop-service (sup name &key (timeout 2.0) (wait nil wait-supplied-p))
  "Stop service NAME gracefully (SIGTERM -> timeout -> cgroup.kill + SIGKILL).
When WAIT is NIL (the default while SUP is running its event loop), initiates
asynchronous shutdown in :STOPPING state without blocking PID 1. When WAIT is T
(the default outside a running loop or during shutdown), waits synchronously up
to TIMEOUT seconds."
  (let* ((svc (find-service name :errorp t))
         (effective-wait (if wait-supplied-p
                             wait
                             (not (and sup (supervisor-running-p sup)))))
         (proc (service-process svc)))
    (setf (service-next-restart-time svc) nil
          (%service-readiness-deadline svc) nil
          (%service-trial-promote-deadline svc) nil
          (%service-pending-action svc) nil)
    (cond
      ((not (and proc (sb-ext:process-alive-p proc)))
       (%finish-stop-service sup svc))
      ((not effective-wait)
       (%begin-stop-service sup svc :timeout timeout :pending-action nil))
      (t
       (unless (eq (service-state svc) :stopping)
         (ignore-errors (sb-ext:process-kill proc sb-posix:sigterm)))
       (let ((deadline (+ (%monotonic-seconds) timeout)))
         (loop while (and (sb-ext:process-alive-p proc)
                          (< (%monotonic-seconds) deadline))
               do (%drain-service-output sup svc)
                  (let* ((rem-ms (max 1 (min 10 (round (* 1000.0d0
                                                          (- deadline (%monotonic-seconds)))))))
                         (out-fd (%service-output-fd svc)))
                    (if out-fd
                        (poll-fds (list out-fd) rem-ms)
                        (sleep (/ rem-ms 1000.0d0))))))
       (when (sb-ext:process-alive-p proc)
         (record-log :warn :service
                     (format nil "Service ~S did not exit on SIGTERM; escalating to SIGKILL" name)
                     :data (list :name name :pid (service-pid svc)))
         (kill-service-cgroup (service-cgroup svc))
         (ignore-errors (sb-ext:process-kill proc sb-posix:sigkill))
         (ignore-errors (sb-ext:process-wait proc)))
       (%finish-stop-service sup svc)))))

(defun restart-service (sup name &key (timeout 2.0) (wait nil wait-supplied-p))
  "Restart service NAME. Non-blocking when SUP is running unless :WAIT T is supplied."
  (let* ((svc (find-service name :errorp t))
         (effective-wait (if wait-supplied-p
                             wait
                             (not (and sup (supervisor-running-p sup)))))
         (proc (service-process svc)))
    (if (and (not effective-wait) proc (sb-ext:process-alive-p proc))
        (%begin-stop-service sup svc :timeout timeout :pending-action :restart)
        (progn
          (stop-service sup name :timeout timeout :wait effective-wait)
          (start-service sup name)))))

(defmethod %restart-services-for-slot ((sup supervisor) slot)
  (let ((targets '()))
    (maphash (lambda (_k svc)
               (declare (ignore _k))
               (when (and (eq (service-generation-slot svc) slot)
                          (member (service-state svc)
                                  '(:running :starting :waiting :backoff :failed :stopping)))
                 (push svc targets)))
             *services*)
    (dolist (svc targets)
      (setf (service-restart-count svc) 0
            (service-next-restart-time svc) nil)
      (restart-service sup (service-name svc)))))

(defun stop-all-services (sup &key (timeout 2.0))
  "Stop all active services in reverse dependency order."
  (let ((order (ignore-errors (reverse (resolve-start-order)))))
    (dolist (svc (or order (list-services)))
      (when (member (service-state svc) '(:running :starting :waiting :backoff :stopping))
        (handler-case
            (stop-service sup (service-name svc) :timeout timeout :wait t)
          (error (c)
            (record-log :error :service
                        (format nil "Error stopping service ~S during shutdown: ~A"
                                (service-name svc) c)
                        :data (list :name (service-name svc)))))))))

;;; ---------------------------------------------------------------------------
;;; Non-blocking supervision tick & poll(2)-driven main loop
;;; ---------------------------------------------------------------------------

(defun %handle-exited-service (sup svc)
  (let* ((proc (service-process svc))
         (status (sb-ext:process-status proc))
         (code (sb-ext:process-exit-code proc)))
    (%close-service-process sup svc)
    (setf (service-exit-status svc) (list :status status :code code))
    (cond
      ((and (eq status :exited) (eql code 0)
            (not (eq (service-restart-policy svc) :always)))
       (record-log :info :service
                   (format nil "Service ~S exited cleanly (code 0)"
                           (service-name svc))
                   :data (list :name (service-name svc) :code 0))
       (%set-service-state sup svc :stopped))
      (t
       (let ((reason (if (eq status :signaled) :signaled :exit-nonzero))
             (msg (if (eq status :signaled)
                      (format nil "terminated by signal ~D" code)
                      (format nil "exited with code ~D" code))))
         (%record-service-failure sup svc reason msg code))))))

(defun drain-pending-signals (&optional (sup *supervisor*))
  "Safely process any signal latched by async PID 1 signal handlers on the main loop.
Sets SUPERVISOR-SHUTDOWN-ACTION on SUP, logs the signal, and returns (VALUES action sig-name)."
  (multiple-value-bind (action sig-name) (%consume-pending-signal)
    (when action
      (let ((label (or sig-name "SIGNAL")))
        (when sup
          (setf (supervisor-shutdown-action sup) action))
        (record-log :info :init
                    (format nil "Received ~A -> scheduling ~S" label action)
                    :data (list :signal label :action action))
        (values action label)))))

(defun poll-services (sup)
  "Drain output pipes, advance readiness, progress :STOPPING escalations, wake :WAITING
dependents, detect exits, and run backoffs — iterating *SERVICES* directly with zero sorting."
  (let ((now (%monotonic-seconds)))
    (maphash
     (lambda (_k svc)
       (declare (ignore _k))
       (case (service-state svc)
         (:starting
          (%drain-service-output sup svc)
          (let ((proc (service-process svc)))
            (if (and proc (not (sb-ext:process-alive-p proc)))
                (%handle-exited-service sup svc)
                (%check-service-readiness sup svc now))))
         (:running
          (%drain-service-output sup svc)
          (let ((proc (service-process svc)))
            (if (and proc (not (sb-ext:process-alive-p proc)))
                (%handle-exited-service sup svc)
                (let ((dl (%service-trial-promote-deadline svc)))
                  (when (and dl (>= now dl) (service-generation-slot svc))
                    (setf (%service-trial-promote-deadline svc) nil)
                    (ignore-errors
                      (confirm-generation-healthy (service-generation-slot svc)
                                                  :reason :grace-elapsed
                                                  :expected-trial (service-active-generation svc)
                                                  :supervisor sup)))))))
         (:stopping
          (%drain-service-output sup svc)
          (let ((proc (service-process svc))
                (dl (%service-stop-deadline svc)))
            (cond
              ((or (null proc) (not (sb-ext:process-alive-p proc)))
               (%finish-stop-service sup svc))
              ((and dl (>= now dl))
               (record-log :warn :service
                           (format nil "Service ~S did not exit on SIGTERM; escalating to SIGKILL"
                                   (service-name svc))
                           :data (list :name (service-name svc) :pid (service-pid svc)))
               (kill-service-cgroup (service-cgroup svc))
               (ignore-errors (sb-ext:process-kill proc sb-posix:sigkill))
               ;; Advance deadline so we re-check without re-logging every tick
               (setf (%service-stop-deadline svc) (+ now 0.5))))))
         (:waiting
          (cond
            ((%hard-dependencies-ready-p svc)
             (%spawn-service-now sup svc))
            ((%failed-hard-dependency svc)
             (let ((bad (%failed-hard-dependency svc)))
               (%record-service-failure sup svc :dependency-failed
                                        (format nil "Hard dependency ~S failed" bad)
                                        nil)))))
         (:backoff
          (let ((due (service-next-restart-time svc)))
            (when (and due (>= now due))
              (if (%hard-dependencies-ready-p svc)
                  (%spawn-service-now sup svc)
                  (%set-service-state sup svc :waiting)))))))
     *services*)))

(defun %supervisor-poll-fds (sup)
  "Gather all non-blocking read fds (control server + signal self-pipe + uevent netlink
+ notify FIFOs + open child stdout pipes) for poll(2)."
  (let ((fds (when (supervisor-socket-server sup)
               (copy-list (control-server-poll-fds (supervisor-socket-server sup))))))
    (let ((sfd (signal-wakeup-fd)))
      (when (and (integerp sfd) (>= sfd 0))
        (pushnew sfd fds)))
    (let ((ufd (uevent-monitor-fd (supervisor-uevent-monitor sup))))
      (when (and (integerp ufd) (>= ufd 0))
        (pushnew ufd fds)))
    (maphash
     (lambda (_k svc)
       (declare (ignore _k))
       (let ((nfd (%service-notify-fd svc)))
         (when (and (integerp nfd) (>= nfd 0))
           (pushnew nfd fds)))
       (let ((ofd (%service-output-fd svc)))
         (when ofd
           (pushnew ofd fds))))
     *services*)
    fds))

(defun %supervisor-next-timeout-ms (sup)
  "Compute poll(2) timeout in ms, clamped to nearest backoff, stopping, or readiness deadline.
Only uses a short 25ms ceiling while a service is actively in :STARTING with (:path ...)
readiness or actively in :STOPPING."
  (let ((max-ms (max 5 (round (* 1000.0d0 (supervisor-tick-seconds sup)))))
        (now (%monotonic-seconds)))
    (maphash
     (lambda (_k svc)
       (declare (ignore _k))
       (case (service-state svc)
         (:backoff
          (let ((due (service-next-restart-time svc)))
            (when due
              (let ((rem-ms (max 1 (round (* 1000.0d0 (- due now))))))
                (when (< rem-ms max-ms)
                  (setf max-ms rem-ms))))))
         (:running
          (let ((dl (%service-trial-promote-deadline svc)))
            (when dl
              (let ((rem-ms (max 1 (round (* 1000.0d0 (- dl now))))))
                (when (< rem-ms max-ms)
                  (setf max-ms rem-ms))))))
         (:stopping
          (setf max-ms (min max-ms 25))
          (let ((dl (%service-stop-deadline svc)))
            (when dl
              (let ((rem-ms (max 1 (round (* 1000.0d0 (- dl now))))))
                (when (< rem-ms max-ms)
                  (setf max-ms rem-ms))))))
         (:waiting
          (when (or (%hard-dependencies-ready-p svc)
                    (%failed-hard-dependency svc))
            (setf max-ms (min max-ms 1))))
         (:starting
          (when (and (consp (service-readiness svc))
                     (eq (first (service-readiness svc)) :path))
            ;; Path-based readiness checks probe-file promptly (25ms ceiling)
            (setf max-ms (min max-ms 25)))
          (let ((dl (%service-readiness-deadline svc)))
            (when dl
              (let ((rem-ms (max 1 (round (* 1000.0d0 (- dl now))))))
                (when (< rem-ms max-ms)
                  (setf max-ms rem-ms))))))))
     *services*)
    max-ms))

(defun supervisor-step (sup)
  "Execute one non-blocking tick of the supervisor (signals + control channels + uevents + orphans + services)."
  (drain-pending-signals sup)
  (when (supervisor-socket-server sup)
    (poll-control-server (supervisor-socket-server sup) sup))
  (when (supervisor-uevent-monitor sup)
    (poll-uevent-monitor
     (supervisor-uevent-monitor sup)
     (lambda (ev)
       (record-log :debug :uevent
                   (format nil "uevent ~S ~S ~A"
                           (getf ev :action)
                           (getf ev :subsystem)
                           (or (getf ev :devname) (getf ev :devpath) ""))
                   :data ev)
       (emit-event sup :uevent :kernel-uevent ev))))
  (when (supervisor-reap-orphans-p sup)
    (let ((n (reap-orphans)))
      (when (> n 0)
        (incf (supervisor-orphans-reaped sup) n))))
  (poll-services sup))

(defun run-supervisor (sup)
  "Run the poll(2)-driven supervisor event loop until shutdown is requested."
  (setf (supervisor-running-p sup) t
        (supervisor-shutdown-action sup) nil)
  (let ((*log-event-hook*
          (lambda (rec)
            (emit-event sup :log :log-entry (log-record->plist rec)))))
    (unwind-protect
         (loop while (and (supervisor-running-p sup)
                          (null (supervisor-shutdown-action sup)))
               do (supervisor-step sup)
                  (when (and (supervisor-running-p sup)
                             (null (supervisor-shutdown-action sup)))
                    (poll-fds (%supervisor-poll-fds sup)
                              (%supervisor-next-timeout-ms sup)
                              :write-fds (control-server-write-poll-fds
                                          (supervisor-socket-server sup)))))
      (setf (supervisor-running-p sup) nil)
      (stop-all-services sup)))
  (supervisor-shutdown-action sup))
