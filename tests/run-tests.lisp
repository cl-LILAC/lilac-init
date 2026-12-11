(require :asdf)
(require :sb-posix)
(require :sb-bsd-sockets)

(asdf:load-asd (merge-pathnames "cl-init.asd" (truename ".")))
(asdf:load-system "cl-init")

(defpackage #:cl-init-tests
  (:use #:cl #:cl-init))

(in-package #:cl-init-tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defmacro check (desc form)
  `(if ,form
       (progn (incf *pass*) (format t "  [PASS] ~A~%" ,desc))
       (progn (incf *fail*) (format t "  [FAIL] ~A~%" ,desc))))

(defun wait-until (predicate &key (timeout 3.0) (interval 0.02))
  (let ((deadline (+ (/ (get-internal-real-time)
                        (float internal-time-units-per-second 1.0d0))
                     timeout)))
    (loop
      (let ((v (funcall predicate)))
        (when v (return v)))
      (when (>= (/ (get-internal-real-time)
                   (float internal-time-units-per-second 1.0d0))
                deadline)
        (return nil))
      (sleep interval))))

(format t "~&Running cl-init test suite (Milestone 0 + Slice 1)...~%")

;;; ===========================================================================
;;; Part A: Milestone 0 Unit Tests (pure in-memory)
;;; ===========================================================================

;; 1. Structured log ring bounds & ordering
(let ((ring (make-log-ring :capacity 3)))
  (record-log :info :init "msg-1" :ring ring)
  (record-log :info :service "msg-2" :ring ring)
  (record-log :warn :service "msg-3" :ring ring)
  (record-log :error :init "msg-4" :ring ring)
  (let ((all (recent-logs :limit 10 :ring ring))
        (svc (recent-logs :limit 10 :subsystem :service :ring ring)))
    (check "log-ring enforces fixed capacity" (= (length all) 3))
    (check "log-ring preserves chronological order after wrap"
           (equal (mapcar #'log-record-message all) '("msg-2" "msg-3" "msg-4")))
    (check "log-ring filters by subsystem"
           (equal (mapcar #'log-record-message svc) '("msg-2" "msg-3")))))

;; 2. Service registration & topological sort
(clear-services)
(define-service :dbus-broker
  :command '("/usr/bin/dbus-broker-launch")
  :description "System D-Bus message broker")
(define-service :iwd
  :command '("/usr/lib/iwd/iwd")
  :dependencies (:dbus-broker)
  :description "Wireless daemon")
(define-service :lisp-de
  :command '("/usr/local/bin/lisp-de")
  :dependencies (:dbus-broker :iwd)
  :description "Desktop compositor")

(let ((order (mapcar #'service-name (resolve-start-order))))
  (check "topological sort places :dbus-broker before :iwd"
         (< (position :dbus-broker order) (position :iwd order)))
  (check "topological sort places :iwd before :lisp-de"
         (< (position :iwd order) (position :lisp-de order))))

;; 3. Cycle detection
(define-service :cycle-a :dependencies (:cycle-b))
(define-service :cycle-b :dependencies (:cycle-a))
(check "dependency cycle signals SERVICE-CYCLE-ERROR"
       (handler-case
           (progn (resolve-start-order '(:cycle-a)) nil)
         (service-cycle-error () t)))

;; Clean up cycle services before protocol tests
(clear-services)
(define-service :dbus-broker :command '("/usr/bin/dbus-broker-launch"))
(define-service :lisp-de :command '("/usr/local/bin/lisp-de") :dependencies (:dbus-broker))

;; 4. Structured service fault + interactive restarts
(let* ((svc (find-service :lisp-de :errorp t))
       (res (handler-bind ((service-fault
                            (lambda (c)
                              (declare (ignore c))
                              (invoke-restart 'retry-service))))
              (handle-service-fault svc :exit-nonzero "exited with code 139"))))
  (check "service-fault restart RETRY-SERVICE transitions state to :STARTING"
         (and (eq res :retrying)
              (eq (service-state svc) :starting)
              (eq (getf (service-last-fault svc) :reason) :exit-nonzero))))

;; 5. Direct in-memory control protocol dispatch
(let ((ping (handle-control-request '(:id 1 :op :ping :args nil)))
      (lst  (handle-control-request '(:id 2 :op :list-services :args nil)))
      (insp (handle-control-request '(:id 3 :op :inspect-object
                                      :args (:kind :service :name :lisp-de))))
      (miss (handle-control-request '(:id 4 :op :inspect-object
                                      :args (:kind :service :name :missing)))))
  (check "control :ping returns ok + protocol version"
         (and (getf ping :ok)
              (eql (getf (getf ping :result) :protocol-version) +protocol-version+)))
  (check "control :list-services returns registered services"
         (and (getf lst :ok)
              (= (length (getf lst :result)) 2)))
  (check "control :inspect-object returns service plist"
         (and (getf insp :ok)
              (eq (getf (getf insp :result) :name) :lisp-de)))
  (check "control :inspect-object handles missing service cleanly"
         (and (not (getf miss :ok))
              (eq (getf (getf miss :error) :type) :service-not-found))))

;; 6. Dry-run smoke entrypoint
(check "cl-init-main runs cleanly in dry-run smoke mode"
       (eq (cl-init-main :dry-run t) :dry-run-ok))

;;; ===========================================================================
;;; Part B: Slice 1 Real Process Supervision & Unix Control Socket Integration
;;; ===========================================================================

(format t "~&Running Slice 1 real process + Unix socket integration tests...~%")

(clear-services)
(setf *log-ring* (make-log-ring :capacity 1024))

(define-service :sleeper
  :command '("/bin/sh" "-c" "echo hello-from-sleeper; exec sleep 30")
  :restart-policy :on-failure
  :max-restarts 3
  :backoff-seconds 0.05
  :description "Long-lived supervised child that logs stdout and sleeps")

(define-service :crasher
  :command '("/bin/sh" "-c" "echo crashing-now; exit 42")
  :restart-policy :on-failure
  :max-restarts 1
  :backoff-seconds 0.05
  :description "Failing child used to test crash-loop limit and interactive fault restarts")

(let* ((sock-path (format nil "/tmp/cl-init-test-~D.sock" (sb-posix:getpid)))
       (srv (start-control-server sock-path))
       (sup (make-supervisor :socket-server srv :tick-seconds 0.01))
       (sup-thread nil)
       (sub-sock nil))
  (setf *supervisor* sup)
  (unwind-protect
       (progn
         ;; Run real supervisor loop on background thread
         (setf sup-thread
               (sb-thread:make-thread (lambda () (run-supervisor sup))
                                      :name "cl-init-test-supervisor"))
         (check "supervisor loop enters running state"
                (wait-until (lambda () (supervisor-running-p sup)) :timeout 2.0))

         ;; 7. Real Unix socket :ping
         (let ((resp (control-call sock-path '(:id 10 :op :ping :args nil))))
           (check "Unix socket :ping succeeds"
                  (and (getf resp :ok)
                       (getf (getf resp :result) :pong)
                       (= (getf (getf resp :result) :service-count) 2))))

         ;; 8. Subscribe to async :service events on a separate connection
         (setf sub-sock (connect-control-client sock-path))
         (write-control-message sub-sock '(:id 11 :op :subscribe-events :args (:topics (:service))))
         (let ((sub-ack (read-control-message sub-sock :timeout-seconds 2.0)))
           (check "Unix socket :subscribe-events acknowledged"
                  (and (getf sub-ack :ok)
                       (member :service (getf (getf sub-ack :result) :subscribed)))))

         ;; 9. Start :sleeper via control socket & verify stdout captured into structured logs
         (let* ((start-resp (control-call sock-path
                                          '(:id 12 :op :start-service :args (:name :sleeper))))
                (res (getf start-resp :result))
                (pid1 (getf res :pid)))
           (check "socket :start-service spawns live :sleeper child with PID"
                  (and (getf start-resp :ok)
                       (eq (getf res :state) :running)
                       (integerp pid1)
                       (> pid1 0)))

           ;; Subscriber should receive state transition event
           (let ((ev (read-control-message sub-sock :timeout-seconds 2.0)))
             (check "event subscriber receives live :service-state-changed envelope"
                    (and (eq (getf ev :event) :service-state-changed)
                         (eq (getf (getf ev :data) :name) :sleeper))))

           ;; Wait for stdout line to be drained into structured logs
           (check "child stdout captured into structured :recent-logs"
                  (wait-until
                   (lambda ()
                     (let* ((lr (control-call sock-path
                                              '(:id 13 :op :recent-logs
                                                :args (:limit 20 :subsystem :sleeper))))
                            (msgs (mapcar (lambda (r) (getf r :message))
                                          (getf lr :result))))
                       (member "hello-from-sleeper" msgs :test #'string=)))
                   :timeout 2.0))

           ;; 10. SIGKILL the child directly and verify automatic restart with a NEW PID
           (sb-posix:kill pid1 sb-posix:sigkill)
           (let ((pid2
                   (wait-until
                    (lambda ()
                      (let* ((r (control-call sock-path
                                              '(:id 14 :op :inspect-object
                                                :args (:kind :service :name :sleeper))))
                             (info (getf r :result))
                             (st (getf info :state))
                             (p  (getf info :pid)))
                        (when (and (eq st :running) (integerp p) (/= p pid1))
                          p)))
                    :timeout 3.0)))
             (check "SIGKILLed service automatically restarts with a new PID"
                    (and (integerp pid2) (/= pid2 pid1)))
             (let* ((r (control-call sock-path
                                     '(:id 15 :op :inspect-object
                                       :args (:kind :service :name :sleeper))))
                    (info (getf r :result)))
               (check "restarted service records restart-count=1 and last-fault :SIGNALED"
                      (and (= (getf info :restart-count) 1)
                           (eq (getf (getf info :last-fault) :reason) :signaled))))))

         ;; 11. Crash-loop protection + remote interactive :invoke-restart
         (control-call sock-path '(:id 16 :op :start-service :args (:name :crasher)))
         (let ((fault
                 (wait-until
                  (lambda ()
                    (let* ((r (control-call sock-path '(:id 17 :op :list-faults :args nil)))
                           (faults (getf r :result)))
                      (find :crasher faults :key (lambda (f) (getf f :service)))))
                  :timeout 3.0)))
           (check "crash-looping service halts at max-restarts and registers pending fault"
                  (and fault
                       (eql (getf fault :exit-code) 42)
                       (member :disable-service (getf fault :restarts))))
           (when fault
             (let* ((fid (getf fault :id))
                    (res (control-call sock-path
                                       `(:id 18 :op :invoke-restart
                                         :args (:fault-id ,fid :restart :disable-service)))))
               (check "remote :invoke-restart :DISABLE-SERVICE resolves pending fault"
                      (and (getf res :ok)
                           (eq (getf (getf res :result) :state) :disabled)))
               (let ((remaining (getf (control-call sock-path
                                                    '(:id 19 :op :list-faults :args nil))
                                      :result)))
                 (check "resolved fault removed from :list-faults"
                        (null (find fid remaining :key (lambda (f) (getf f :id)))))))))

         ;; 12. Clean shutdown via :system-power :stop
         (let ((pwr (control-call sock-path '(:id 20 :op :system-power :args (:action :stop)))))
           (check "socket :system-power :stop accepted"
                  (and (getf pwr :ok)
                       (eq (getf (getf pwr :result) :action) :stop))))
         (sb-thread:join-thread sup-thread)
         (setf sup-thread nil)
         (check "supervisor stops all supervised services on shutdown"
                (eq (service-state (find-service :sleeper :errorp t)) :stopped)))
    ;; Cleanup even on assertion failure
    (when sub-sock (close-control-client sub-sock))
    (when (and sup-thread (sb-thread:thread-alive-p sup-thread))
      (setf (supervisor-running-p sup) nil)
      (ignore-errors (sb-thread:join-thread sup-thread)))
    (stop-control-server srv)
    (setf *supervisor* nil)))

(format t "~&Results: ~D passed, ~D failed.~%" *pass* *fail*)
(sb-ext:exit :code (if (zerop *fail*) 0 1))
