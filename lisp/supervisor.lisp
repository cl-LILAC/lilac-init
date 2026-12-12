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

;;; ---------------------------------------------------------------------------
;;; Monotonic clock helper (immune to wall-clock jumps)
;;; ---------------------------------------------------------------------------

(defun %monotonic-seconds ()
  (/ (get-internal-real-time)
     (float internal-time-units-per-second 1.0d0)))

;;; ---------------------------------------------------------------------------
;;; Supervisor class
;;; ---------------------------------------------------------------------------

(defclass supervisor ()
  ((running-p        :initarg :running-p        :accessor supervisor-running-p        :initform nil)
   (shutdown-action  :initarg :shutdown-action  :accessor supervisor-shutdown-action  :initform nil)
   (socket-server    :initarg :socket-server    :accessor supervisor-socket-server    :initform nil)
   (uevent-monitor   :initarg :uevent-monitor   :accessor supervisor-uevent-monitor   :initform nil)
   (next-fault-id    :initarg :next-fault-id    :accessor supervisor-next-fault-id    :initform 1)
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

(defun emit-event (sup topic event-name data)
  "Emit a structured event envelope to any subscribed control clients."
  (let ((envelope (list :event event-name
                        :topic topic
                        :timestamp (get-universal-time)
                        :data data)))
    (when (and sup (supervisor-socket-server sup))
      (broadcast-control-event (supervisor-socket-server sup) envelope))
    envelope))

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

(defun %drain-service-output (sup svc &key flush-partial)
  "Drain all immediately available characters from SVC's output stream without blocking."
  (let ((stream (service-output-stream svc)))
    (when (and stream (open-stream-p stream))
      (let ((buf (%service-line-buffer sup svc)))
        (handler-case
            (loop for ch = (read-char-no-hang stream nil :eof)
                  while (and ch (not (eq ch :eof)))
                  do (cond
                       ((char= ch #\Newline)
                        (%flush-service-line-buffer sup svc))
                       ((char= ch #\Return)
                        nil)
                       (t
                        (vector-push-extend ch buf)
                        (when (>= (fill-pointer buf) *max-service-log-line*)
                          (%flush-service-line-buffer sup svc)))))
          (error () nil)))
      (when flush-partial
        (%flush-service-line-buffer sup svc)))))

(defun %close-service-process (sup svc)
  (%drain-service-output sup svc :flush-partial t)
  (when (service-output-stream svc)
    (ignore-errors (close (service-output-stream svc)))
    (setf (service-output-stream svc) nil))
  (when (service-process svc)
    (ignore-errors (sb-ext:process-close (service-process svc)))
    (setf (service-process svc) nil))
  (setf (service-pid svc) nil))

;;; ---------------------------------------------------------------------------
;;; Low-level process spawn & lifecycle
;;; ---------------------------------------------------------------------------

(defun %spawn-service-now (sup svc)
  "Spawn SVC's OS process immediately without checking dependencies."
  (let ((cmd (service-command svc)))
    (unless (and (consp cmd) (stringp (first cmd)))
      (error 'service-error
             :service-name (service-name svc)
             :message (format nil "Invalid service command: ~S" cmd)))
    (%close-service-process sup svc)
    (%set-service-state sup svc :starting)
    (handler-case
        (let* ((proc (sb-ext:run-program (first cmd) (rest cmd)
                                         :search t
                                         :wait nil
                                         :input nil
                                         :output :stream
                                         :error :output))
               (pid (sb-ext:process-pid proc)))
          (setf (service-process svc) proc
                (service-pid svc) pid
                (service-output-stream svc) (sb-ext:process-output proc)
                (service-next-restart-time svc) nil
                (service-exit-status svc) nil)
          (let ((cg-attached (attach-pid-to-cgroup (service-cgroup svc) pid)))
            (record-log :info :service
                        (format nil "Started service ~S (pid=~D~:[~; cgroup2~])"
                                (service-name svc) pid cg-attached)
                        :data (list :name (service-name svc)
                                    :pid pid
                                    :command cmd
                                    :cgroup2 cg-attached)))
          (%set-service-state sup svc :running)
          svc)
      (error (c)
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
  (let ((policy (service-restart-policy svc))
        (count (service-restart-count svc))
        (limit (service-max-restarts svc)))
    (cond
      ((and (member policy '(:always :on-failure))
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
;;; Public Supervisor Control Operations
;;; ---------------------------------------------------------------------------

(defun start-service (sup name)
  "Start service NAME and any stopped dependencies in topological order."
  (let ((order (resolve-start-order (list name))))
    (dolist (svc order)
      (unless (eq (service-state svc) :running)
        (setf (service-restart-count svc) 0
              (service-next-restart-time svc) nil)
        (%spawn-service-now sup svc)))
    (find-service name :errorp t)))

(defun start-autostart-services (sup)
  "Start all registered services with AUTOSTART enabled in topological order."
  (let ((targets (loop for svc in (list-services)
                       when (service-autostart svc)
                         collect (service-name svc))))
    (when targets
      (let ((order (resolve-start-order targets)))
        (dolist (svc order)
          (unless (eq (service-state svc) :running)
            (setf (service-restart-count svc) 0
                  (service-next-restart-time svc) nil)
            (%spawn-service-now sup svc)))
        order))))

(defun stop-service (sup name &key (timeout 2.0))
  "Stop service NAME gracefully (SIGTERM -> timeout -> cgroup.kill + SIGKILL)."
  (let ((svc (find-service name :errorp t)))
    (setf (service-next-restart-time svc) nil)
    (let ((proc (service-process svc)))
      (when (and proc (sb-ext:process-alive-p proc))
        (ignore-errors (sb-ext:process-kill proc sb-posix:sigterm))
        (let ((deadline (+ (%monotonic-seconds) timeout)))
          (loop while (and (sb-ext:process-alive-p proc)
                           (< (%monotonic-seconds) deadline))
                do (%drain-service-output sup svc)
                   (sleep 0.01)))
        (when (sb-ext:process-alive-p proc)
          (record-log :warn :service
                      (format nil "Service ~S did not exit on SIGTERM; escalating to SIGKILL" name)
                      :data (list :name name :pid (service-pid svc)))
          (kill-service-cgroup (service-cgroup svc))
          (ignore-errors (sb-ext:process-kill proc sb-posix:sigkill))
          (ignore-errors (sb-ext:process-wait proc)))))
    ;; Even if direct child exited on SIGTERM, clean any remaining grandchildren in its cgroup2
    (kill-service-cgroup (service-cgroup svc))
    (%close-service-process sup svc)
    (%set-service-state sup svc :stopped)
    (record-log :info :service
                (format nil "Stopped service ~S" name)
                :data (list :name name))
    svc))

(defun restart-service (sup name)
  (stop-service sup name)
  (start-service sup name))

(defun stop-all-services (sup)
  "Stop all active services in reverse dependency order."
  (let ((order (ignore-errors (reverse (resolve-start-order)))))
    (dolist (svc (or order (list-services)))
      (when (member (service-state svc) '(:running :starting :backoff))
        (stop-service sup (service-name svc))))))

;;; ---------------------------------------------------------------------------
;;; Non-blocking supervision tick & poll(2)-driven main loop
;;; ---------------------------------------------------------------------------

(defun poll-services (sup)
  "Drain output pipes, detect exited/signaled children, and execute due backoff restarts."
  (let ((now (%monotonic-seconds)))
    (dolist (svc (list-services))
      (case (service-state svc)
        (:running
         (%drain-service-output sup svc)
         (let ((proc (service-process svc)))
           (when (and proc (not (sb-ext:process-alive-p proc)))
             (let ((status (sb-ext:process-status proc))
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
                    (%record-service-failure sup svc reason msg code))))))))
        (:backoff
         (let ((due (service-next-restart-time svc)))
           (when (and due (>= now due))
             (%spawn-service-now sup svc))))))))

(defun %supervisor-poll-fds (sup)
  "Gather all non-blocking fds (control server + uevent netlink + child stdout streams) for poll(2)."
  (let ((fds (when (supervisor-socket-server sup)
               (copy-list (control-server-poll-fds (supervisor-socket-server sup))))))
    (let ((ufd (uevent-monitor-fd (supervisor-uevent-monitor sup))))
      (when (and (integerp ufd) (>= ufd 0))
        (pushnew ufd fds)))
    (dolist (svc (list-services))
      (let ((stream (service-output-stream svc)))
        (when (and stream (open-stream-p stream) (typep stream 'sb-sys:fd-stream))
          (let ((fd (ignore-errors (sb-sys:fd-stream-fd stream))))
            (when (and (integerp fd) (>= fd 0))
              (pushnew fd fds))))))
    fds))

(defun %supervisor-next-timeout-ms (sup)
  "Compute poll(2) timeout in ms, clamped to nearest scheduled backoff restart."
  (let ((max-ms (max 5 (round (* 1000.0d0 (supervisor-tick-seconds sup)))))
        (now (%monotonic-seconds)))
    (dolist (svc (list-services))
      (when (eq (service-state svc) :backoff)
        (let ((due (service-next-restart-time svc)))
          (when due
            (let ((rem-ms (max 1 (round (* 1000.0d0 (- due now))))))
              (when (< rem-ms max-ms)
                (setf max-ms rem-ms)))))))
    max-ms))

(defun supervisor-step (sup)
  "Execute one non-blocking tick of the supervisor (control channels + uevents + orphans + services)."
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
  (unwind-protect
       (loop while (and (supervisor-running-p sup)
                        (null (supervisor-shutdown-action sup)))
             do (supervisor-step sup)
                (when (and (supervisor-running-p sup)
                           (null (supervisor-shutdown-action sup)))
                  (poll-fds (%supervisor-poll-fds sup)
                            (%supervisor-next-timeout-ms sup))))
    (setf (supervisor-running-p sup) nil)
    (stop-all-services sup))
  (supervisor-shutdown-action sup))
