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
(let* ((spec "lilac.resume=PARTUUID=abcdef01-2345-6789-abcd-abcdef123456")
       (dev "259:5")
       (writes nil))
  (flet ((parse (s) (cl-init::%resume-guid (parse-kernel-cmdline s)))
         (attempt (sig offset)
           (cl-init::%attempt-resume dev (sb-ext:string-to-octets sig) offset
                                     (lambda (d) (push d writes)))))
    (check "initrd resume is opt-in and strictly identifies a partition"
           (and (null (parse "root=/dev/vda1"))
                (equal (parse spec) "abcdef01-2345-6789-abcd-abcdef123456")
                (loop for extra in (list spec "resume=/dev/sdb" "resume_offset=42"
                                         "noresume" "nohibernate" "hibernate=no")
                      always (handler-case (progn (parse (format nil "~A ~A" spec extra)) nil)
                               (error () t)))
                (handler-case (progn (parse "lilac.resume=/swapfile") nil) (error () t))))
    (check "bad offset or header prevents kernel writes"
           (and (handler-case (progn (attempt "SWAPSPACE2" "1") nil) (error () t))
                (handler-case (progn (attempt "1234567890" "0") nil) (error () t))
                (null writes)))
    (check "cold swap is registered at offset zero"
           (and (attempt "SWAPSPACE2" "0") (equal writes (list dev))))
    (check "a returning image restore is a fatal boot error"
           (and (handler-case (progn (attempt (format nil "S1SUSPEND~C" #\Nul) "0") nil)
                  (error () t))
                (equal writes (list dev dev))))))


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

;;; ===========================================================================
;;; Part C: Slice 2 PID 1 Primitives, Manifest, Console Sink, Poll, & Serial Bridge
;;; ===========================================================================

(format t "~&Running Slice 2 PID 1, manifest, poll(2), and serial control tests...~%")

;; 13. Kernel cmdline & /proc/mounts parsing
(let ((cmd (parse-kernel-cmdline
            "console=ttyS0 ro init=/usr/local/bin/cl-init lilac.control_dev=/dev/ttyS1 lilac.hostname=eeepc")))
  (check "parse-kernel-cmdline extracts key=value parameters"
         (and (string= (cmdline-value cmd "lilac.control_dev") "/dev/ttyS1")
              (string= (cmdline-value cmd "lilac.hostname") "eeepc")
              (eq (cmdline-value cmd "ro") t)
              (string= (cmdline-value cmd "missing" "fallback") "fallback"))))

(let ((mounts (parse-proc-mounts
               (format nil "/dev/vda2 / ext4 ro,relatime 0 0~%proc /proc proc rw,nosuid,nodev,noexec 0 0~%"))))
  (let ((root (mountpoint-entry "/" mounts)))
    (check "parse-proc-mounts locates root mount and detects ro option"
           (and root
                (string= (getf root :fstype) "ext4")
                (mount-option-present-p (getf root :options) "ro")
                (not (mount-option-present-p (getf root :options) "rw"))))))

;; 14. Declarative boot manifest loader + *read-eval* rejection
(clear-services)
(let ((loaded (load-service-manifest-string
               "(:name :heartbeat
                 :command (\"/bin/sh\" \"-c\" \"echo tick\")
                 :restart-policy :always
                 :autostart t
                 :description \"Heartbeat\")
                (service :name :manual-job
                         :command (\"/bin/true\")
                         :dependencies (:heartbeat)
                         :autostart nil)")))
  (check "manifest loader registers both plist and (service ...) descriptors"
         (and (= (length loaded) 2)
              (service-autostart (find-service :heartbeat :errorp t))
              (not (service-autostart (find-service :manual-job :errorp t)))
              (equal (service-dependencies (find-service :manual-job :errorp t))
                     '(:heartbeat)))))

(check "manifest loader rejects #.(...) read-eval injection"
       (handler-case
           (progn
             (load-service-manifest-string "(:name #.(+ 1 2) :command (\"/bin/true\"))")
             nil)
         (error () t)))

;; 15. Console log mirroring
(let* ((buf (make-string-output-stream))
       (*console-log-stream* buf))
  (record-log :warn :serial "hello-serial-console")
  (let ((out (get-output-stream-string buf)))
    (check "record-log mirrors formatted timestamped lines to *console-log-stream*"
           (and (search "[WARN ]" out)
                (search "[serial]" out)
                (search "hello-serial-console" out)))))

;; 16. poll(2) wakes immediately on pipe readiness
(multiple-value-bind (rfd wfd) (sb-posix:pipe)
  (unwind-protect
       (let ((oct (sb-ext:string-to-octets "x")))
         (check "poll-fds times out cleanly when fd is idle"
                (= (poll-fds (list rfd) 10) 0))
         (sb-sys:with-pinned-objects (oct)
           (sb-posix:write wfd (sb-sys:vector-sap oct) 1))
         (check "poll-fds wakes immediately when fd becomes readable"
                (= (poll-fds (list rfd) 200) 1)))
    (ignore-errors (sb-posix:close rfd))
    (ignore-errors (sb-posix:close wfd))))

;; 17. Non-PID-1 execute-power-action is a safe no-op
(check "execute-power-action safely no-ops when not PID 1"
       (eq (execute-power-action :poweroff :pid 12345) :poweroff))

;; 18. Real Linux PTY serial control bridge (raw termios + non-echo + s-expr RPC + events)
(sb-alien:define-alien-routine ("grantpt" %test-grantpt) sb-alien:int (fd sb-alien:int))
(sb-alien:define-alien-routine ("unlockpt" %test-unlockpt) sb-alien:int (fd sb-alien:int))
(sb-alien:define-alien-routine ("ptsname" %test-ptsname) sb-alien:c-string (fd sb-alien:int))

(clear-services)
(define-service :pty-echo
  :command '("/bin/sh" "-c" "echo pty-svc-up; exec sleep 30")
  :autostart nil
  :description "Service started over serial control bridge")

(let* ((master-fd (sb-posix:open "/dev/ptmx" (logior sb-posix:o-rdwr sb-posix:o-noctty)))
       (slave-path nil)
       (sock-path (format nil "/tmp/cl-init-pty-test-~D.sock" (sb-posix:getpid)))
       (srv nil)
       (sup nil)
       (sup-thread nil))
  (unwind-protect
       (progn
         (%test-grantpt master-fd)
         (%test-unlockpt master-fd)
         (setf slave-path (%test-ptsname master-fd))
         (setf srv (start-control-server sock-path)
               sup (make-supervisor :socket-server srv :tick-seconds 0.02))
         (setf *supervisor* sup)
         (let ((sconn (attach-control-serial srv slave-path)))
           (check "attach-control-serial opens real Linux PTY in raw non-echo mode"
                  (not (null sconn))))
         (setf sup-thread
               (sb-thread:make-thread (lambda () (run-supervisor sup))
                                      :name "cl-init-pty-test-supervisor"))
         (wait-until (lambda () (supervisor-running-p sup)) :timeout 2.0)

         ;; Helper to write a request line into PTY master and read back one response line
         (labels ((pty-write (str)
                    (let ((oct (sb-ext:string-to-octets str :external-format :utf-8)))
                      (sb-sys:with-pinned-objects (oct)
                        (sb-posix:write master-fd (sb-sys:vector-sap oct) (length oct)))))
                  (pty-read-sexp (&key (timeout 2.0))
                    (let ((buf (make-array 256 :element-type '(unsigned-byte 8)
                                           :adjustable t :fill-pointer 0))
                          (ch (make-array 1 :element-type '(unsigned-byte 8)))
                          (deadline (+ (/ (get-internal-real-time)
                                          (float internal-time-units-per-second 1.0d0))
                                       timeout)))
                      (loop
                        (when (>= (/ (get-internal-real-time)
                                     (float internal-time-units-per-second 1.0d0))
                                  deadline)
                          (return nil))
                        (when (> (poll-fds (list master-fd) 20) 0)
                          (let ((n (sb-sys:with-pinned-objects (ch)
                                     (sb-posix:read master-fd (sb-sys:vector-sap ch) 1))))
                            (when (and n (= n 1))
                              (let ((b (aref ch 0)))
                                (if (= b 10)
                                    (let ((*read-eval* nil)
                                          (*package* (find-package :cl-init)))
                                      (return (read-from-string
                                               (sb-ext:octets-to-string buf :external-format :utf-8))))
                                    (vector-push-extend b buf))))))))))
           ;; Send :ping over serial PTY (proves non-echo + s-expr dispatch!)
           (pty-write (format nil "(:id 101 :op :ping :args nil)~%"))
           (let ((resp (pty-read-sexp)))
             (check "serial PTY control bridge answers :ping without echoing request"
                    (and (listp resp)
                         (eql (getf resp :id) 101)
                         (getf resp :ok)
                         (getf (getf resp :result) :pong))))
           ;; Start :pty-echo over serial PTY
           (pty-write (format nil "(:id 102 :op :start-service :args (:name :pty-echo))~%"))
           (let ((resp (pty-read-sexp)))
             (check "serial PTY control bridge can start a real supervised service"
                    (and (listp resp)
                         (eql (getf resp :id) 102)
                         (getf resp :ok)
                         (eq (getf (getf resp :result) :state) :running))))
           ;; Clean stop via serial PTY
           (pty-write (format nil "(:id 103 :op :system-power :args (:action :stop))~%"))
           (let ((resp (pty-read-sexp)))
             (check "serial PTY control bridge accepts :system-power :stop"
                    (and (listp resp)
                         (eql (getf resp :id) 103)
                         (getf resp :ok))))
           (sb-thread:join-thread sup-thread)
           (setf sup-thread nil)))
    (when (and sup-thread (sb-thread:thread-alive-p sup-thread))
      (setf (supervisor-running-p sup) nil)
      (ignore-errors (sb-thread:join-thread sup-thread)))
    (when srv (stop-control-server srv))
    (ignore-errors (sb-posix:close master-fd))
    (setf *supervisor* nil)))

;; 19. Netlink kobject uevent packet parsing + live non-blocking socket bind
(let* ((raw-str (format nil "add@/devices/pci0000:00/vda~CACTION=add~CDEVPATH=/devices/pci0000:00/vda~CSUBSYSTEM=block~CDEVNAME=vda~CDEVTYPE=disk~CSEQNUM=412~C"
                        #\Nul #\Nul #\Nul #\Nul #\Nul #\Nul #\Nul))
       (octets (sb-ext:string-to-octets raw-str :external-format :utf-8))
       (ev (parse-uevent-packet octets)))
  (check "parse-uevent-packet extracts action, subsystem, devname, devpath, and seqnum"
         (and (eq (getf ev :action) :add)
              (eq (getf ev :subsystem) :block)
              (string= (getf ev :devname) "vda")
              (string= (getf ev :devpath) "/devices/pci0000:00/vda")
              (eql (getf ev :seqnum) 412))))

(let ((umon (open-uevent-monitor)))
  (unwind-protect
       (progn
         (check "open-uevent-monitor binds a real non-blocking NETLINK_KOBJECT_UEVENT fd"
                (and umon (integerp (uevent-monitor-fd umon)) (>= (uevent-monitor-fd umon) 0)))
         (when umon
           (check "poll-uevent-monitor returns non-blocking 0 when idle"
                  (>= (poll-uevent-monitor umon (lambda (ev) (declare (ignore ev)))) 0))))
    (close-uevent-monitor umon)))

;;; ===========================================================================
;;; Part D: Phase 1 Execution Spec, lilac-spawn Trampoline, Readiness, & :log Stream
;;; ===========================================================================

(format t "~&Running Phase 1 execution spec, readiness, lilac-spawn, and :log stream tests...~%")

;; 20. Soft :wants and ordering-only :after in resolve-start-order
(clear-services)
(define-service :early-net :command '("/bin/true"))
(define-service :opt-svc   :command '("/bin/true"))
(define-service :app-main  :command '("/bin/true")
                           :wants (:opt-svc :missing-optional)
                           :after (:early-net))
(let ((only-app (mapcar #'service-name (resolve-start-order '(:app-main))))
      (both     (mapcar #'service-name (resolve-start-order '(:app-main :early-net)))))
  (check "resolve-start-order pulls registered :wants, ignores missing :wants, does not pull :after"
         (and (equal only-app '(:opt-svc :app-main))))
  (check "resolve-start-order orders :after before dependent when both are in closure"
         (< (position :early-net both) (position :app-main both))))

;; 21. Extended manifest validation
(clear-services)
(load-service-manifest-string
 "(:name :spec-svc
   :command (\"/bin/true\")
   :user \"nobody\"
   :working-dir \"/tmp\"
   :env (\"FOO=bar\")
   :stdio (:tty \"/dev/ttyS0\")
   :readiness (:path \"/run/demo.sock\")
   :wants (:opt)
   :after (:base))")
(let ((s (find-service :spec-svc :errorp t)))
  (check "manifest parses execution spec, stdio, readiness, wants, and after"
         (and (string= (service-user s) "nobody")
              (string= (service-working-dir s) "/tmp")
              (equal (service-stdio s) '(:tty "/dev/ttyS0"))
              (equal (service-readiness s) '(:path "/run/demo.sock")))))

(check "manifest rejects invalid :readiness descriptor"
       (handler-case
           (progn (load-service-manifest-string "(:name :bad :command (\"/bin/true\") :readiness :bogus)") nil)
         (error () t)))

;; 22. Live lilac-spawn trampoline + :notify-fd readiness + :path readiness + :control-ack + :log stream
(clear-services)
(setf *log-ring* (make-log-ring :capacity 1024))

(let* ((tmp-dir (format nil "/tmp/cl-init-p1-~D" (sb-posix:getpid)))
       (ready-file (format nil "~A/ready.flag" tmp-dir))
       (sock-path (format nil "~A/ctl.sock" tmp-dir))
       (srv nil)
       (sup nil)
       (sup-thread nil)
       (log-sub nil))
  (ensure-directories-exist (format nil "~A/x" tmp-dir))
  (when (probe-file ready-file) (ignore-errors (delete-file ready-file)))

  (define-service :trampoline-env
    :command '("/bin/sh" "-c" "echo \"env=$LILAC_P1_VAL cwd=$(pwd)\"; exec sleep 30")
    :working-dir tmp-dir
    :env '("LILAC_P1_VAL=trampoline-ok")
    :autostart nil)

  (define-service :notify-provider
    :command '("/bin/sh" "-c" "sleep 0.15; printf 'ready\\n' >&\"$LILAC_NOTIFY_FD\"; exec sleep 30")
    :readiness :notify-fd
    :readiness-timeout 5.0
    :autostart nil)

  (define-service :notify-consumer
    :command '("/bin/sh" "-c" "echo consumer-started; exec sleep 30")
    :dependencies (:notify-provider)
    :autostart nil)

  (define-service :path-svc
    :command (list "/bin/sh" "-c" (format nil "sleep 0.12; touch ~A; exec sleep 30" ready-file))
    :readiness (list :path ready-file)
    :readiness-timeout 5.0
    :autostart nil)

  (define-service :ack-svc
    :command '("/bin/sh" "-c" "exec sleep 30")
    :readiness :control-ack
    :readiness-timeout 5.0
    :autostart nil)

  (unwind-protect
       (progn
         (check "find-spawn-helper locates built lilac-spawn trampoline"
                (not (null (find-spawn-helper))))
         (setf srv (start-control-server sock-path)
               sup (make-supervisor :socket-server srv :tick-seconds 0.01))
         (setf *supervisor* sup)
         (setf sup-thread
               (sb-thread:make-thread (lambda () (run-supervisor sup))
                                      :name "cl-init-p1-test-supervisor"))
         (wait-until (lambda () (supervisor-running-p sup)) :timeout 2.0)

         ;; Subscribe to :log event stream
         (setf log-sub (connect-control-client sock-path))
         (write-control-message log-sub '(:id 200 :op :subscribe-events :args (:topics (:log))))
         (read-control-message log-sub :timeout-seconds 2.0)

         ;; Test trampoline --chdir and --env + live :log stream
         (control-call sock-path '(:id 201 :op :start-service :args (:name :trampoline-env)))
         (let ((expected (format nil "env=trampoline-ok cwd=~A" tmp-dir)))
           (check "lilac-spawn applies --chdir and --env cleanly"
                  (wait-until
                   (lambda ()
                     (let* ((lr (control-call sock-path
                                              '(:id 202 :op :recent-logs
                                                :args (:limit 30 :subsystem :trampoline-env))))
                            (msgs (mapcar (lambda (r) (getf r :message)) (getf lr :result))))
                       (member expected msgs :test #'string=)))
                   :timeout 2.0)))
         ;; Verify :log subscriber received at least one :log-entry envelope
         (let ((log-ev (read-control-message log-sub :timeout-seconds 2.0)))
           (check "live :log subscriber receives :LOG-ENTRY envelopes"
                  (and (eq (getf log-ev :event) :log-entry)
                       (eq (getf log-ev :topic) :log))))

         ;; Test :notify-fd readiness gating hard dependent (:notify-consumer)
         (let* ((r (control-call sock-path '(:id 203 :op :start-service :args (:name :notify-consumer))))
                (st (getf (getf r :result) :state)))
           (check ":notify-consumer enters :WAITING while :notify-provider is :STARTING"
                  (eq st :waiting)))
         (check ":notify-provider becomes :RUNNING via :notify-fd and releases :notify-consumer"
                (wait-until
                 (lambda ()
                   (let* ((p (getf (control-call sock-path
                                                 '(:id 204 :op :inspect-object
                                                   :args (:kind :service :name :notify-provider)))
                                   :result))
                          (c (getf (control-call sock-path
                                                 '(:id 205 :op :inspect-object
                                                   :args (:kind :service :name :notify-consumer)))
                                   :result)))
                     (and (eq (getf p :state) :running)
                          (getf p :ready-p)
                          (eq (getf c :state) :running))))
                 :timeout 3.0))

         ;; Test (:path ...) readiness
         (control-call sock-path '(:id 206 :op :start-service :args (:name :path-svc)))
         (check "(:path ...) readiness transitions :path-svc from :STARTING to :RUNNING once file appears"
                (wait-until
                 (lambda ()
                   (let ((info (getf (control-call sock-path
                                                   '(:id 207 :op :inspect-object
                                                     :args (:kind :service :name :path-svc)))
                                     :result)))
                     (and (eq (getf info :state) :running) (getf info :ready-p))))
                 :timeout 3.0))

         ;; Test :control-ack readiness via :notify-ready op
         (let* ((r (control-call sock-path '(:id 208 :op :start-service :args (:name :ack-svc))))
                (st (getf (getf r :result) :state)))
           (check ":control-ack service starts in :STARTING awaiting :notify-ready"
                  (eq st :starting)))
         (let* ((ack (control-call sock-path '(:id 209 :op :notify-ready :args (:name :ack-svc))))
                (info (getf ack :result)))
           (check ":notify-ready transitions :control-ack service to :RUNNING with :READY-P T"
                  (and (getf ack :ok)
                       (eq (getf info :state) :running)
                       (getf info :ready-p))))

         ;; Shut down test supervisor cleanly
         (control-call sock-path '(:id 210 :op :system-power :args (:action :stop)))
         (sb-thread:join-thread sup-thread)
         (setf sup-thread nil))
    (when log-sub (close-control-client log-sub))
    (when (and sup-thread (sb-thread:thread-alive-p sup-thread))
      (setf (supervisor-running-p sup) nil)
      (ignore-errors (sb-thread:join-thread sup-thread)))
    (when srv (stop-control-server srv))
    (ignore-errors (delete-file ready-file))
    (ignore-errors (sb-posix:rmdir tmp-dir))
    (setf *supervisor* nil)))

;;; ===========================================================================
;;; Part E: Phase 2 Per-Slot Core Generations & Automatic Rollback (Pillar 2)
;;; ===========================================================================

(format t "~&Running Phase 2 per-slot core generation & automatic rollback tests...~%")

(check "generation slug validation rejects path traversal"
       (handler-case
           (progn (read-generation-descriptor :demo "../escape" :errorp t) nil)
         (generation-error (c) (eq (generation-error-code c) :invalid-generation-slug))))

(clear-services)
(setf *log-ring* (make-log-ring :capacity 1024))

(let* ((tmp-dir (format nil "/tmp/cl-init-p2-~D" (sb-posix:getpid)))
       (gen-root (format nil "~A/generations" tmp-dir))
       (sock-path (format nil "~A/ctl.sock" tmp-dir))
       (*generations-root* gen-root)
       (srv nil)
       (sup nil)
       (sup-thread nil)
       (gen-sub nil))
  (flet ((write-gen (id cmd desc)
           (let ((p (format nil "~A/demo/~A/generation.sexp" gen-root id)))
             (ensure-directories-exist p)
             (with-open-file (out p :direction :output :if-exists :supersede)
               (format out "~S~%" (list :id id :command cmd :description desc
                                        :created-at (get-universal-time)))))))
    (write-gen "gen-1" '("/bin/sh" "-c" "echo gen-1-alive; exec sleep 30") "Initial known-good")
    (write-gen "gen-bad" '("/bin/sh" "-c" "echo gen-bad-crashing; exit 77") "Broken trial")
    (write-gen "gen-2" '("/bin/sh" "-c" "echo gen-2-alive; exec sleep 30") "Healthy upgrade")
    (write-slot-state :demo (list :slot :demo :active "gen-1" :known-good "gen-1"
                                  :trial nil :trial-failures 0
                                  :max-trial-failures 2 :grace-seconds 0.25
                                  :unhealthy nil)
                      :root gen-root))

  (define-service :gen-demo
    :command '("/bin/false")
    :generation-slot :demo
    :generation-grace-seconds 0.25
    :restart-policy :on-failure
    :max-restarts 5
    :backoff-seconds 0.05
    :autostart nil
    :description "Service supervised by per-slot generation watchdog")

  ;; Simulate an old process exiting, or reaching its grace deadline, after
  ;; another generation has been selected but before the old process is gone.
  (let ((svc (find-service :gen-demo))
        (initial (read-slot-state :demo)))
    (setf (service-active-generation svc) "gen-1")
    (activate-generation :demo "gen-2" :trial t :supervisor nil)
    (let ((before (read-slot-state :demo)))
      (cl-init::%record-trial-failure-and-maybe-rollback nil svc :exited)
      (check "late exit cannot charge a different generation's trial"
             (equal before (read-slot-state :demo)))
      (confirm-generation-healthy :demo :supervisor nil
                                  :expected-trial (service-active-generation svc))
      (check "stale grace timer cannot confirm another generation's trial"
             (equal before (read-slot-state :demo))))
    (write-slot-state :demo initial)
    (setf (service-active-generation svc) nil))

  (unwind-protect
       (progn
         (setf srv (start-control-server sock-path)
               sup (make-supervisor :socket-server srv :tick-seconds 0.01))
         (setf *supervisor* sup)
         (setf sup-thread
               (sb-thread:make-thread
                (lambda ()
                  (let ((*generations-root* gen-root))
                    (run-supervisor sup)))
                :name "cl-init-p2-test-supervisor"))
         (wait-until (lambda () (supervisor-running-p sup)) :timeout 2.0)

         (setf gen-sub (connect-control-client sock-path))
         (write-control-message gen-sub '(:id 300 :op :subscribe-events :args (:topics (:generation))))
         (read-control-message gen-sub :timeout-seconds 2.0)

         ;; 1. Start :gen-demo -> resolves gen-1 from slot :demo
         (let* ((r (control-call sock-path '(:id 301 :op :start-service :args (:name :gen-demo))))
                (info (getf r :result)))
           (check "generation-bound service launches active gen-1 command"
                  (and (getf r :ok)
                       (eq (getf info :state) :running)
                       (string= (getf info :active-generation) "gen-1"))))

         ;; 2. Activate broken gen-bad as trial -> automatic rollback back to gen-1!
         (let ((act (control-call sock-path
                                  '(:id 302 :op :activate-generation
                                    :args (:slot :demo :id "gen-bad" :trial t :max-trial-failures 2)))))
           (check "activate-generation switches slot :demo to trial gen-bad"
                  (and (getf act :ok)
                       (eq (getf (getf act :result) :status) :trial))))

         (check "crashing trial gen-bad automatically rolls back to gen-1 and marks gen-bad :UNHEALTHY"
                (wait-until
                 (lambda ()
                   (let* ((gens (getf (control-call sock-path
                                                    '(:id 303 :op :list-generations
                                                      :args (:slot :demo)))
                                      :result))
                          (g1 (find "gen-1" gens :key (lambda (g) (getf g :id)) :test #'string=))
                          (gb (find "gen-bad" gens :key (lambda (g) (getf g :id)) :test #'string=))
                          (svc (getf (control-call sock-path
                                                   '(:id 304 :op :inspect-object
                                                     :args (:kind :service :name :gen-demo)))
                                     :result)))
                     (and g1 gb
                          (getf g1 :active-p)
                          (getf gb :unhealthy-p)
                          (eq (getf gb :status) :unhealthy)
                          (eq (getf svc :state) :running)
                          (string= (getf svc :active-generation) "gen-1"))))
                 :timeout 4.0))

         ;; Drain :generation-activated and verify :generation-rolled-back arrived
         (let ((ev1 (read-control-message gen-sub :timeout-seconds 2.0))
               (ev2 (read-control-message gen-sub :timeout-seconds 2.0)))
           (check "generation event stream reports :GENERATION-ACTIVATED then :GENERATION-ROLLED-BACK"
                  (and (eq (getf ev1 :event) :generation-activated)
                       (eq (getf ev2 :event) :generation-rolled-back)
                       (string= (getf (getf ev2 :data) :to) "gen-1"))))

         ;; 3. Activate healthy gen-2 as trial -> automatically promotes after 0.25s grace window!
         (control-call sock-path
                       '(:id 305 :op :activate-generation
                         :args (:slot :demo :id "gen-2" :trial t :grace-seconds 0.25)))
         (check "healthy trial gen-2 automatically promotes to :KNOWN-GOOD after grace window"
                (wait-until
                 (lambda ()
                   (let* ((gens (getf (control-call sock-path
                                                    '(:id 306 :op :list-generations
                                                      :args (:slot :demo)))
                                      :result))
                          (g2 (find "gen-2" gens :key (lambda (g) (getf g :id)) :test #'string=)))
                     (and g2
                          (getf g2 :active-p)
                          (getf g2 :known-good-p)
                          (not (getf g2 :trial-p))
                          (eq (getf g2 :status) :known-good))))
                 :timeout 3.0))

         ;; 4. Manual rollback to gen-1
         (let* ((rb (control-call sock-path
                                  '(:id 307 :op :rollback-generation
                                    :args (:slot :demo :id "gen-1"))))
                (res (getf rb :result)))
           (check "manual :rollback-generation switches active generation back to gen-1"
                  (and (getf rb :ok)
                       (getf res :rolled-back)
                       (string= (getf res :to) "gen-1"))))

         (control-call sock-path '(:id 308 :op :system-power :args (:action :stop)))
         (sb-thread:join-thread sup-thread)
         (setf sup-thread nil))
    (when gen-sub (close-control-client gen-sub))
    (when (and sup-thread (sb-thread:thread-alive-p sup-thread))
      (setf (supervisor-running-p sup) nil)
      (ignore-errors (sb-thread:join-thread sup-thread)))
    (when srv (stop-control-server srv))
    (ignore-errors
      (sb-ext:run-program "/bin/rm" (list "-rf" tmp-dir) :wait t))
    (setf *supervisor* nil)))

;;; ---------------------------------------------------------------------------
;;; Initramfs / early-boot unit tests (GPT, FS magic, modules, glob, libzstd)
;;; ---------------------------------------------------------------------------

(let ((guid-bytes (make-array 16 :element-type '(unsigned-byte 8)
                                 :initial-contents
                                 '(#xE3 #xBC #x68 #x4F #xCD #xE8 #xB1 #x4D
                                   #x96 #xE7 #xFB #xCA #xF9 #x84 #xB7 #x09))))
  (check "format-gpt-guid decodes mixed-endian x86_64 DPS root GUID"
         (string= (format-gpt-guid guid-bytes)
                  "4f68bce3-e8cd-4db1-96e7-fbcaf984b709")))

;; Synthetic 34-sector GPT disk image with ESP (index 1) + Linux x86_64 root (index 2)
(let ((img (make-array (* 34 512) :element-type '(unsigned-byte 8) :initial-element 0)))
  ;; LBA 1 header at offset 512: "EFI PART"
  (loop for i below 8
        for c across "EFI PART"
        do (setf (aref img (+ 512 i)) (char-code c)))
  ;; partition_entry_lba = 2 (at 512 + 72)
  (setf (aref img (+ 512 72)) 2)
  ;; num_entries = 4 (at 512 + 80)
  (setf (aref img (+ 512 80)) 4)
  ;; entry_size = 128 (at 512 + 84)
  (setf (aref img (+ 512 84)) 128)
  ;; Entry 1 (ESP) at offset 1024
  (let ((esp-type '(#x28 #x73 #x2A #xC1 #x1F #xF8 #xD2 #x11 #xBA #x4B #x00 #xA0 #xC9 #x3E #xC9 #x3B)))
    (loop for i below 16 for b in esp-type do (setf (aref img (+ 1024 i)) b))
    (setf (aref img (+ 1024 16)) #x11) ; non-zero part-guid
    (loop for i below 3 for c across "ESP" do (setf (aref img (+ 1024 56 (* i 2))) (char-code c))))
  ;; Entry 2 (x86_64 DPS Linux root) at offset 1152
  (let ((root-type '(#xE3 #xBC #x68 #x4F #xCD #xE8 #xB1 #x4D #x96 #xE7 #xFB #xCA #xF9 #x84 #xB7 #x09))
        (root-part '(#xAA #xBB #xCC #xDD #x11 #x22 #x33 #x44 #x55 #x66 #x77 #x88 #x99 #xAA #xBB #xCC)))
    (loop for i below 16 for b in root-type do (setf (aref img (+ 1152 i)) b))
    (loop for i below 16 for b in root-part do (setf (aref img (+ 1152 16 i)) b))
    (setf (aref img (+ 1152 32)) #x00 (aref img (+ 1152 33)) #x08) ; 2048
    (loop for i below 4 for c across "root" do (setf (aref img (+ 1152 56 (* i 2))) (char-code c))))
  (let ((parts (parse-gpt-table img)))
    (check "parse-gpt-table extracts 2 non-empty GPT partitions"
           (= (length parts) 2))
    (check "parse-gpt-table identifies ESP and x86_64 DPS root GUIDs & names"
           (and (= (getf (first parts) :index) 1)
                (string= (getf (first parts) :name) "ESP")
                (= (getf (second parts) :index) 2)
                (string= (getf (second parts) :name) "root")
                (string= (getf (second parts) :type-guid)
                         "4f68bce3-e8cd-4db1-96e7-fbcaf984b709")
                (string= (getf (second parts) :part-guid)
                         "ddccbbaa-2211-4433-5566-778899aabbcc")
                (= (getf (second parts) :first-lba) 2048)))))

(let ((ext4-buf (make-array 2048 :element-type '(unsigned-byte 8) :initial-element 0))
      (btrfs-buf (make-array 66048 :element-type '(unsigned-byte 8) :initial-element 0))
      (xfs-buf (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)))
  (setf (aref ext4-buf 1080) #x53 (aref ext4-buf 1081) #xEF)
  (loop for i below 8 for c across "_BHRfS_M" do (setf (aref btrfs-buf (+ 65600 i)) (char-code c)))
  (loop for i below 4 for c across "XFSB" do (setf (aref xfs-buf i) (char-code c)))
  (check "detect-filesystem-type probes ext4, btrfs, xfs, and unknown"
         (and (string= (detect-filesystem-type ext4-buf) "ext4")
              (string= (detect-filesystem-type btrfs-buf) "btrfs")
              (string= (detect-filesystem-type xfs-buf) "xfs")
              (null (detect-filesystem-type (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))))))

(check "partition-device-name formats vda, nvme, and mmcblk partitions"
       (and (string= (partition-device-name "vda" 2) "vda2")
            (string= (partition-device-name "sda" 1) "sda1")
            (string= (partition-device-name "nvme0n1" 2) "nvme0n1p2")
            (string= (partition-device-name "mmcblk0" 3) "mmcblk0p3")))

(multiple-value-bind (path-deps name-map)
    (parse-modules-dep
     (format nil "kernel/drivers/virtio/virtio-gpu.ko.zst: kernel/drivers/virtio/virtio_dma_buf.ko.zst~%~
                  kernel/drivers/virtio/virtio_dma_buf.ko.zst:~%~
                  kernel/a.ko.zst: kernel/b.ko.zst~%~
                  kernel/b.ko.zst: kernel/a.ko.zst~%"))
  (check "resolve-module-load-order orders dependencies before module and handles hyphens"
         (equal (resolve-module-load-order "virtio-gpu" path-deps name-map)
                '("kernel/drivers/virtio/virtio_dma_buf.ko.zst"
                  "kernel/drivers/virtio/virtio-gpu.ko.zst")))
  (check "resolve-module-load-order terminates safely on cyclic dependencies"
         (= (length (resolve-module-load-order "a" path-deps name-map)) 2)))

(check "glob-match-p matches Linux modalias wildcards accurately"
       (and (glob-match-p "pci:v00001AF4d00001050sv*sd*bc*sc*i*"
                          "pci:v00001AF4d00001050sv00001AF4sd00001100bc03sc00i00")
            (glob-match-p "virtio:d00000010v?" "virtio:d00000010v1")
            (not (glob-match-p "virtio:d00000010v?" "virtio:d00000010v12"))
            (not (glob-match-p "pci:v00008086*" "pci:v00001AF4d00001050"))))

(let ((allowed (make-hash-table :test #'equal)))
  (setf (gethash "virtio_gpu" allowed) t)
  (let ((aliases (parse-modules-alias
                  (format nil "# comment~%alias pci:v00001AF4d00001050* virtio-gpu~%alias pci:v00008086* i915~%")
                  allowed)))
    (check "parse-modules-alias filters to present modules and normalizes names"
           (and (= (length aliases) 1)
                (string= (cdar aliases) "virtio_gpu")))))

;; Test real libzstd streaming decompression against zstd CLI output (plus raw passthrough)
(let* ((plain (map '(simple-array (unsigned-byte 8) (*)) #'char-code
                   "LILAC initrd zstd roundtrip payload 0123456789!"))
       (raw-pass (zstd-decompress-octets plain)))
  (check "zstd-decompress-octets passes uncompressed payloads through unchanged"
         (equalp raw-pass plain))
  (let* ((tmp-in  (format nil "/tmp/cl-init-zstd-~D.in" (sb-posix:getpid)))
         (tmp-zst (format nil "/tmp/cl-init-zstd-~D.zst" (sb-posix:getpid))))
    (unwind-protect
         (progn
           (with-open-file (out tmp-in :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
             (write-sequence plain out))
           (let ((proc (sb-ext:run-program "/usr/bin/zstd" (list "-q" "-f" "-o" tmp-zst tmp-in)
                                           :wait t :output nil :error nil)))
             (when (and proc (zerop (sb-ext:process-exit-code proc)) (probe-file tmp-zst))
               (let* ((compressed (with-open-file (in tmp-zst :direction :input :element-type '(unsigned-byte 8))
                                    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
                                      (read-sequence v in)
                                      v)))
                      (roundtrip (zstd-decompress-octets compressed)))
                 (check "zstd-decompress-octets decompresses real libzstd frame byte-for-byte"
                        (equalp roundtrip plain))))))
      (ignore-errors (delete-file tmp-in))
      (ignore-errors (delete-file tmp-zst)))))

(multiple-value-bind (flags data noauto nofail)
    (parse-mount-options "subvol=@root,compress=zstd:1,noatime,ro,nosuid")
  (check "parse-mount-options separates VFS flags from btrfs fs data cleanly"
         (and (= flags (logior cl-init::+ms-noatime+ cl-init::+ms-rdonly+ cl-init::+ms-nosuid+))
              (string= data "subvol=@root,compress=zstd:1")
              (null noauto)
              (null nofail))))

(let ((entries (parse-fstab
                (format nil "# LILAC fstab~%~
                             PARTUUID=11111111-2222-3333-4444-555555555555 / btrfs subvol=@root,compress=zstd:1,noatime 0 0~%~
                             PARTUUID=11111111-2222-3333-4444-555555555555 /home btrfs subvol=@home,noatime 0 0~%~
                             PARTUUID=aaaa-bbbb /efi vfat umask=0077,noauto 0 2~%"))))
  (check "parse-fstab parses btrfs subvolumes and vfat entries ignoring comments"
         (and (= (length entries) 3)
              (string= (getf (second entries) :target) "/home")
              (string= (getf (second entries) :fstype) "btrfs")
              (string= (getf (second entries) :options) "subvol=@home,noatime")
              (nth-value 2 (parse-mount-options (getf (third entries) :options))))))

;;; ---------------------------------------------------------------------------
;;; Gear-2 Btrfs OS Generation Boot & Autonomous Rollback unit tests
;;; ---------------------------------------------------------------------------

(let ((descriptors '((:id "os-001" :subvol "@root" :description "Initial known-good")
                     (:id "os-002" :subvol "@snapshots/os-002" :description "Upgrade trial"))))
  ;; 1. Normal known-good boot (no trial active -> state unchanged nil)
  (let ((state '(:slot :os :active "os-001" :known-good "os-001" :trial nil
                 :trial-boot-attempts 0 :max-trial-boots 2 :unhealthy nil :last-rollback nil)))
    (multiple-value-bind (id subvol updated ev)
        (resolve-os-generation-boot state descriptors
                                    :available-subvols '("@root" "@snapshots/os-002"))
      (check "resolve-os-generation-boot normal known-good boot chooses @root with nil updated-state"
             (and (string= id "os-001")
                  (string= subvol "@root")
                  (null updated)
                  (eq (getf ev :event) :os-boot)
                  (string= (getf ev :subvol) "@root")))))

  ;; 2. Trial boot 1 of 2 (increments :trial-boot-attempts to 1, chooses @snapshots/os-002)
  (let ((state '(:slot :os :active "os-002" :known-good "os-001" :trial "os-002"
                 :trial-boot-attempts 0 :max-trial-boots 2 :unhealthy nil :last-rollback nil)))
    (multiple-value-bind (id subvol updated ev)
        (resolve-os-generation-boot state descriptors
                                    :available-subvols '("@root" "@snapshots/os-002"))
      (check "resolve-os-generation-boot trial boot 1/2 increments attempts and selects trial subvol"
             (and (string= id "os-002")
                  (string= subvol "@snapshots/os-002")
                  (eql (getf updated :trial-boot-attempts) 1)
                  (string= (getf updated :active) "os-002")
                  (string= (getf updated :trial) "os-002")
                  (eql (getf state :trial-boot-attempts) 0) ; pure: original state unmutated
                  (eq (getf ev :event) :os-trial-boot)
                  (eql (getf ev :attempt) 1)
                  (eql (getf ev :max-boots) 2)))))

  ;; 3. Trial boot exhausted (attempts >= max-trial-boots -> autonomous rollback to os-001)
  (let ((state '(:slot :os :active "os-002" :known-good "os-001" :trial "os-002"
                 :trial-boot-attempts 2 :max-trial-boots 2 :unhealthy ("os-000") :last-rollback nil)))
    (multiple-value-bind (id subvol updated ev)
        (resolve-os-generation-boot state descriptors
                                    :available-subvols '("@root" "@snapshots/os-002"))
      (check "resolve-os-generation-boot rolls back autonomously when trial boots exhausted"
             (and (string= id "os-001")
                  (string= subvol "@root")
                  (string= (getf updated :active) "os-001")
                  (null (getf updated :trial))
                  (eql (getf updated :trial-boot-attempts) 0)
                  (member "os-002" (getf updated :unhealthy) :test #'string=)
                  (member "os-000" (getf updated :unhealthy) :test #'string=)
                  (equal (getf updated :last-rollback)
                         '(:from "os-002" :to "os-001" :reason :boot-trial-exhausted))
                  (eq (getf ev :event) :os-rolled-back)
                  (eq (getf ev :reason) :boot-trial-exhausted)
                  (string= (getf ev :from) "os-002")
                  (string= (getf ev :to) "os-001")))))

  ;; 4. Missing trial subvol (falls back immediately to os-001 with :reason :missing-subvol)
  (let ((state '(:slot :os :active "os-002" :known-good "os-001" :trial "os-002"
                 :trial-boot-attempts 0 :max-trial-boots 2 :unhealthy nil :last-rollback nil)))
    (multiple-value-bind (id subvol updated ev)
        (resolve-os-generation-boot state descriptors
                                    :available-subvols '("@root"))
      (check "resolve-os-generation-boot falls back immediately to known-good when trial subvol missing"
             (and (string= id "os-001")
                  (string= subvol "@root")
                  (string= (getf updated :active) "os-001")
                  (null (getf updated :trial))
                  (member "os-002" (getf updated :unhealthy) :test #'string=)
                  (equal (getf updated :last-rollback)
                         '(:from "os-002" :to "os-001" :reason :missing-subvol))
                  (eq (getf ev :event) :os-rolled-back)
                  (eq (getf ev :reason) :missing-subvol)))))

  ;; 5. Unsafe subvol path traversal rejected
  (let ((bad-descs '((:id "os-001" :subvol "@root")
                     (:id "os-bad" :subvol "../escape")))
        (state '(:slot :os :active "os-bad" :known-good "os-001" :trial "os-bad"
                 :trial-boot-attempts 0 :max-trial-boots 2 :unhealthy nil :last-rollback nil)))
    (multiple-value-bind (id subvol updated ev)
        (resolve-os-generation-boot state bad-descs)
      (check "resolve-os-generation-boot rejects unsafe traversal subvol and rolls back to known-good"
             (and (string= id "os-001")
                  (string= subvol "@root")
                  (not (null updated))
                  (eq (getf ev :event) :os-rolled-back)
                  (eq (getf ev :reason) :missing-subvol))))))

;; 6. replace-subvol-mount-option tests
(check "replace-subvol-mount-option replaces subvol= and preserves other btrfs options"
       (and (string= (replace-subvol-mount-option "subvol=@root,compress=zstd:1" "@snapshots/os-002")
                     "subvol=@snapshots/os-002,compress=zstd:1")
            (string= (replace-subvol-mount-option "compress=zstd:1,subvolid=256,space_cache=v2" "@root")
                     "compress=zstd:1,subvol=@root,space_cache=v2")
            (string= (replace-subvol-mount-option "compress=zstd:1" "@snapshots/os-002")
                     "subvol=@snapshots/os-002,compress=zstd:1")
            (string= (replace-subvol-mount-option nil "@snapshots/os-002")
                     "subvol=@snapshots/os-002")))

;;; ===========================================================================
;;; Part F: Drop-in Manifest Directory & Non-Disruptive :reload-manifests RPC
;;; ===========================================================================

(format t "~&Running drop-in manifest directory & live :reload-manifests tests...~%")

;; 1. CLI shortcut & --manifest-dir flag parsing
(check "CLI shortcut \"reload\" maps to :reload-manifests"
       (equal (cl-init::%shortcut->control-request "reload")
              '(:id 1 :op :reload-manifests :args nil)))

(let ((opts (cl-init::%parse-cli-args
             '("--serve" "--manifest" "/tmp/a.lisp" "--manifest-dir" "/tmp/services.d"))))
  (check "%parse-cli-args parses --manifest-dir alongside --manifest"
         (and (eq (getf opts :mode) :serve)
              (string= (getf opts :manifest-path) "/tmp/a.lisp")
              (string= (getf opts :manifest-dir) "/tmp/services.d"))))

;; 2. Unit test: load-service-manifest-dir sorted loading & malformed drop-in containment
(clear-services)
(setf *log-ring* (make-log-ring :capacity 256))

(let* ((tmp-dir (format nil "/tmp/cl-init-dropin-unit-~D" (sb-posix:getpid)))
       (subdir (format nil "~A/25-subdir.lisp" tmp-dir)))
  (flet ((write-text (rel text)
           (let ((p (format nil "~A/~A" tmp-dir rel)))
             (ensure-directories-exist p)
             (with-open-file (out p :direction :output :if-exists :supersede :external-format :utf-8)
               (write-string text out)))))
    (unwind-protect
         (progn
           (ensure-directories-exist (format nil "~A/x" subdir))
           (write-text "30-zeta.lisp"
                       "(:name :dropin-zeta :command (\"/bin/true\") :autostart nil :description \"zeta\")")
           (write-text "10-alpha.lisp"
                       "(:name :dropin-alpha :command (\"/bin/true\") :autostart nil :description \"alpha\")")
           (write-text "20-broken.lisp"
                       "(:name :dropin-poison :command (\"/bin/true\"))
                        (:name #.(+ 1 2) :command (\"/bin/true\"))")
           (write-text ".05-hidden.lisp"
                       "(:name :dropin-hidden :command (\"/bin/true\"))")
           (write-text "25-subdir.lisp/nested.lisp"
                       "(:name :dropin-nested :command (\"/bin/true\"))")
           (write-text "README.txt"
                       "(:name :dropin-readme :command (\"/bin/true\"))")
           (let ((loaded (load-service-manifest-dir :dir tmp-dir))
                 (manifest-logs (recent-logs :limit 50 :subsystem :manifest)))
             (check "load-service-manifest-dir loads *.lisp sorted, skipping dotfiles/subdirs/non-lisp and containing malformed drop-in"
                    (equal loaded '(:dropin-alpha :dropin-zeta)))
             (check "malformed drop-in does not partially register services and valid siblings remain registered"
                    (and (not (null (find-service :dropin-alpha)))
                         (not (null (find-service :dropin-zeta)))
                         (null (find-service :dropin-poison))
                         (null (find-service :dropin-hidden))
                         (null (find-service :dropin-nested))
                         (null (find-service :dropin-readme))))
             (check "malformed drop-in logs :ERROR under :MANIFEST subsystem"
                    (not (null (find :error manifest-logs :key #'log-record-level)))))
           (check "load-service-manifest-dir returns NIL cleanly for missing directory"
                  (null (load-service-manifest-dir :dir (format nil "~A/does-not-exist" tmp-dir)))))
      (ignore-errors
        (sb-ext:run-program "/bin/rm" (list "-rf" tmp-dir) :wait t)))))

;; 3. Live Unix socket integration test: (:op :reload-manifests)
(clear-services)
(setf *log-ring* (make-log-ring :capacity 1024))

(let* ((tmp-dir (format nil "/tmp/cl-init-reload-~D" (sb-posix:getpid)))
       (manifest-path (format nil "~A/services.lisp" tmp-dir))
       (manifest-dir (format nil "~A/services.d" tmp-dir))
       (sock-path (format nil "~A/ctl.sock" tmp-dir))
       (srv nil)
       (sup nil)
       (sup-thread nil))
  (flet ((write-file (path text)
           (ensure-directories-exist path)
           (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
             (write-string text out))))
    (unwind-protect
         (progn
           (ensure-directories-exist (format nil "~A/x" manifest-dir))
           (write-file manifest-path
                       "(:name :reload-running
                         :command (\"/bin/sh\" \"-c\" \"exec sleep 30\")
                         :autostart nil
                         :description \"v1-running\")
                        (:name :reload-stopped
                         :command (\"/bin/sh\" \"-c\" \"echo v1-stopped\")
                         :autostart nil
                         :description \"v1-stopped\")")
           (load-service-manifest :path manifest-path :if-does-not-exist :error)
           (load-service-manifest-dir :dir manifest-dir)

           (setf srv (start-control-server sock-path)
                 sup (make-supervisor :socket-server srv :tick-seconds 0.01))
           (setf *supervisor* sup)
           (setf sup-thread
                 (sb-thread:make-thread
                  (lambda ()
                    (let ((*active-manifest-path* manifest-path)
                          (*active-manifest-dir* manifest-dir))
                      (run-supervisor sup)))
                  :name "cl-init-reload-test-supervisor"))
           (wait-until (lambda () (supervisor-running-p sup)) :timeout 2.0)

           ;; Start :reload-running and record its live PID
           (let* ((st-resp (control-call sock-path
                                         '(:id 401 :op :start-service :args (:name :reload-running))))
                  (pid1 (getf (getf st-resp :result) :pid)))
             (check "live reload test starts :reload-running with valid PID"
                    (and (getf st-resp :ok)
                         (eq (getf (getf st-resp :result) :state) :running)
                         (integerp pid1)
                         (> pid1 0)))

             ;; Update main manifest, add new drop-in, and add a malformed drop-in
             (write-file manifest-path
                         "(:name :reload-running
                           :command (\"/bin/sh\" \"-c\" \"exec sleep 60\")
                           :autostart nil
                           :description \"v2-running\")
                          (:name :reload-stopped
                           :command (\"/bin/sh\" \"-c\" \"echo v2-stopped; exec sleep 30\")
                           :autostart nil
                           :description \"v2-stopped\")")
             (write-file (format nil "~A/10-new-dropin.lisp" manifest-dir)
                         "(:name :reload-new
                           :command (\"/bin/sh\" \"-c\" \"echo hello-from-reload-new; exec sleep 30\")
                           :autostart nil
                           :description \"brand-new-dropin\")")
             (write-file (format nil "~A/20-bad-dropin.lisp" manifest-dir)
                         "(:name :reload-bad :command (\"/bin/true\") :readiness :bogus)")

             ;; Trigger non-disruptive reload via Unix socket
             (let* ((rel-resp (control-call sock-path '(:id 402 :op :reload-manifests :args nil)))
                    (res (getf rel-resp :result)))
               (check "Unix socket :reload-manifests adds new drop-in, updates :stopped, skips :running, contains bad drop-in"
                      (and (getf rel-resp :ok)
                           (eq (getf res :reloaded) t)
                           (equal (getf res :added) '(:reload-new))
                           (equal (getf res :updated) '(:reload-stopped))
                           (equal (getf res :skipped-active) '(:reload-running))
                           (eql (getf res :total) 3))))

             ;; Verify :reload-running is completely untouched with the exact same PID
             (let* ((insp-run (control-call sock-path
                                            '(:id 403 :op :inspect-object
                                              :args (:kind :service :name :reload-running))))
                    (info (getf insp-run :result)))
               (check ":reload-manifests leaves :running service untouched with identical PID and config"
                      (and (getf insp-run :ok)
                           (eq (getf info :state) :running)
                           (eql (getf info :pid) pid1)
                           (string= (getf info :description) "v1-running"))))

             ;; Verify :reload-stopped was updated cleanly
             (let* ((insp-stop (control-call sock-path
                                             '(:id 404 :op :inspect-object
                                               :args (:kind :service :name :reload-stopped))))
                    (info (getf insp-stop :result)))
               (check ":reload-manifests updates :stopped service definition cleanly"
                      (and (getf insp-stop :ok)
                           (eq (getf info :state) :stopped)
                           (string= (getf info :description) "v2-stopped"))))

             ;; Start newly imported :reload-new service over Unix socket
             (let* ((new-resp (control-call sock-path
                                            '(:id 405 :op :start-service :args (:name :reload-new))))
                    (info (getf new-resp :result)))
               (check "newly reloaded drop-in service starts cleanly over control socket"
                      (and (getf new-resp :ok)
                           (eq (getf info :state) :running)
                           (integerp (getf info :pid))
                           (> (getf info :pid) 0)))
               (check "newly reloaded drop-in service stdout captured in :recent-logs"
                      (wait-until
                       (lambda ()
                         (let* ((lr (control-call sock-path
                                                  '(:id 406 :op :recent-logs
                                                    :args (:limit 30 :subsystem :reload-new))))
                                (msgs (mapcar (lambda (r) (getf r :message)) (getf lr :result))))
                           (member "hello-from-reload-new" msgs :test #'string=)))
                       :timeout 2.0))))

           ;; Shut down test supervisor cleanly
           (control-call sock-path '(:id 407 :op :system-power :args (:action :stop)))
           (sb-thread:join-thread sup-thread)
           (setf sup-thread nil))
      (when (and sup-thread (sb-thread:thread-alive-p sup-thread))
        (setf (supervisor-running-p sup) nil)
        (ignore-errors (sb-thread:join-thread sup-thread)))
      (when srv (stop-control-server srv))
      (ignore-errors
        (sb-ext:run-program "/bin/rm" (list "-rf" tmp-dir) :wait t))
      (setf *supervisor* nil))))

;;; ===========================================================================
;;; Part G: Per-User Session Supervisor (--serve) Hardening (ADR-006)
;;; ===========================================================================

(format t "~&Running --serve readiness (LILAC_NOTIFY_FD), missing-manifest, and teardown tests...~%")

;; 1. Unit test: %signal-notify-fd-if-present with real pipe + invalid/low fd guards
(let ((saved-env (sb-posix:getenv "LILAC_NOTIFY_FD")))
  (unwind-protect
       (progn
         ;; Unset -> returns NIL cleanly
         (sb-posix:unsetenv "LILAC_NOTIFY_FD")
         (check "%signal-notify-fd-if-present returns NIL when LILAC_NOTIFY_FD is unset"
                (null (cl-init::%signal-notify-fd-if-present)))

         ;; fd < 3 (stderr=2) -> ignored safely, stderr stays open
         (sb-posix:setenv "LILAC_NOTIFY_FD" "2" 1)
         (check "%signal-notify-fd-if-present ignores fd < 3 without closing stderr"
                (and (null (cl-init::%signal-notify-fd-if-present))
                     (not (null (ignore-errors (sb-posix:fstat 2))))))

         ;; Non-numeric -> ignored safely
         (sb-posix:setenv "LILAC_NOTIFY_FD" "not-an-fd" 1)
         (check "%signal-notify-fd-if-present ignores non-integer LILAC_NOTIFY_FD"
                (null (cl-init::%signal-notify-fd-if-present)))

         ;; Valid pipe fd >= 3 -> writes "ready\n", closes write end, unsets env var
         (multiple-value-bind (rfd wfd) (sb-posix:pipe)
           (unwind-protect
                (progn
                  (sb-posix:setenv "LILAC_NOTIFY_FD" (format nil "~D" wfd) 1)
                  (let ((signaled (cl-init::%signal-notify-fd-if-present))
                        (buf (make-array 32 :element-type '(unsigned-byte 8)))
                        (closed-p (handler-case
                                      (progn (sb-posix:fstat wfd) nil)
                                    (sb-posix:syscall-error () t))))
                    (let* ((n (sb-sys:with-pinned-objects (buf)
                                (sb-posix:read rfd (sb-sys:vector-sap buf) 32)))
                           (msg (when (and (integerp n) (> n 0))
                                  (sb-ext:octets-to-string (subseq buf 0 n)
                                                           :external-format :utf-8))))
                      (check "%signal-notify-fd-if-present writes \"ready\\n\", closes fd, and unsets env"
                             (and signaled
                                  closed-p
                                  (null (sb-posix:getenv "LILAC_NOTIFY_FD"))
                                  (string= msg (format nil "ready~%")))))))
             (ignore-errors (sb-posix:close rfd))
             (ignore-errors (sb-posix:close wfd)))))
    (if saved-env
        (sb-posix:setenv "LILAC_NOTIFY_FD" saved-env 1)
        (sb-posix:unsetenv "LILAC_NOTIFY_FD"))))

;; 2. End-to-end --serve subprocess tests via lilac-spawn --notify-fifo
(let* ((tmp-dir (format nil "/tmp/cl-init-serve-test-~D" (sb-posix:getpid)))
       (manifest-dir (format nil "~A/services.d" tmp-dir))
       (missing-manifest (format nil "~A/missing-services.lisp" tmp-dir))
       (broken-manifest (format nil "~A/broken-services.lisp" tmp-dir))
       (helper (find-spawn-helper))
       (img-path (probe-file "build/cl-init"))
       (src-newest (reduce #'max
                           (mapcar (lambda (p) (or (file-write-date p) 0))
                                   '("lisp/main.lisp" "lisp/protocol.lisp"
                                     "lisp/supervisor.lisp" "lisp/manifest.lisp"))))
       (use-image (and img-path (>= (or (file-write-date img-path) 0) src-newest)))
       (serve-prefix (if use-image
                         (list (namestring img-path))
                         (list "sbcl" "--noinform" "--non-interactive"
                               "--eval" "(require :asdf)"
                               "--eval" "(require :sb-posix)"
                               "--eval" "(require :sb-bsd-sockets)"
                               "--eval" "(asdf:load-asd (merge-pathnames \"cl-init.asd\" (truename \".\")))"
                               "--eval" "(asdf:load-system \"cl-init\")"
                               "--eval" "(cl-init:cl-init-cli-main)"
                               "--end-toplevel-options"))))
  (labels ((write-text (path text)
             (ensure-directories-exist path)
             (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
               (write-string text out)))
           (pid-alive-p (pid)
             (and (integerp pid)
                  (> pid 0)
                  (handler-case
                      (progn (sb-posix:kill pid 0) t)
                    (sb-posix:syscall-error () nil))))
           (read-fifo-ready (fd &key (timeout 8.0))
             (let ((acc (make-array 64 :element-type '(unsigned-byte 8)
                                       :adjustable t :fill-pointer 0))
                   (chunk (make-array 32 :element-type '(unsigned-byte 8)))
                   (deadline (+ (/ (get-internal-real-time)
                                   (float internal-time-units-per-second 1.0d0))
                                timeout)))
               (loop
                 (when (>= (/ (get-internal-real-time)
                              (float internal-time-units-per-second 1.0d0))
                           deadline)
                   (return (if (> (fill-pointer acc) 0)
                               (sb-ext:octets-to-string acc :external-format :utf-8)
                               nil)))
                 (when (> (poll-fds (list fd) 50) 0)
                   (let ((n (handler-case
                                (sb-sys:with-pinned-objects (chunk)
                                  (sb-posix:read fd (sb-sys:vector-sap chunk) 32))
                              (sb-posix:syscall-error () nil))))
                     (when (and (integerp n) (> n 0))
                       (dotimes (i n)
                         (vector-push-extend (aref chunk i) acc))
                       (when (position 10 acc)
                         (return (sb-ext:octets-to-string acc :external-format :utf-8))))))))))
    (unwind-protect
         (progn
           (ensure-directories-exist (format nil "~A/x" manifest-dir))
           (write-text (format nil "~A/10-user-sleeper.lisp" manifest-dir)
                       "(:name :user-sleeper
                         :command (\"/bin/sh\" \"-c\" \"echo user-sleeper-up; exec sleep 60\")
                         :autostart t
                         :restart-policy :on-failure
                         :description \"Autostart user session sleeper\")")

           ;; 2a. Missing --manifest + existing --manifest-dir + LILAC_NOTIFY_FD + :system-power :stop
           (let* ((fifo1 (format nil "~A/notify1.fifo" tmp-dir))
                  (sock1 (format nil "~A/serve1.sock" tmp-dir))
                  (rfd nil)
                  (proc nil)
                  (child-pid nil))
             (unwind-protect
                  (progn
                    (make-named-fifo fifo1 #o600)
                    (setf rfd (sb-posix:open fifo1 (logior sb-posix:o-rdonly sb-posix:o-nonblock)))
                    (setf proc (sb-ext:run-program
                                helper
                                (append (list "--notify-fifo" fifo1 "--")
                                        serve-prefix
                                        (list "--serve"
                                              "--socket" sock1
                                              "--manifest" missing-manifest
                                              "--manifest-dir" manifest-dir))
                                :search t
                                :wait nil
                                :input nil
                                :output nil
                                :error nil))
                    (let ((ready-msg (read-fifo-ready rfd :timeout 8.0)))
                      (check "--serve with missing --manifest + --manifest-dir starts cleanly and signals \"ready\\n\" on LILAC_NOTIFY_FD"
                             (and (stringp ready-msg)
                                  (string= ready-msg (format nil "ready~%")))))

                    ;; Verify :ping returns :ok t, :pid1-p nil, matching PID, and drop-in service count
                    (let* ((ping (control-call sock1 '(:id 501 :op :ping :args nil) :timeout-seconds 3.0))
                           (res (getf ping :result)))
                      (check "--serve :ping returns :ok T, :pid1-p NIL, and actual process PID"
                             (and (getf ping :ok)
                                  (getf res :pong)
                                  (null (getf res :pid1-p))
                                  (eql (getf res :pid) (sb-ext:process-pid proc))
                                  (eql (getf res :service-count) 1))))

                    ;; Verify autostart child service is running with a live PID
                    (let* ((insp (control-call sock1 '(:id 502 :op :inspect-object
                                                       :args (:kind :service :name :user-sleeper))))
                           (info (getf insp :result)))
                      (setf child-pid (getf info :pid))
                      (check "--serve autostart service from --manifest-dir is :RUNNING with live PID"
                             (and (getf insp :ok)
                                  (eq (getf info :state) :running)
                                  (pid-alive-p child-pid))))

                    ;; Add a second drop-in and verify :reload-manifests works with missing main manifest
                    (write-text (format nil "~A/20-user-manual.lisp" manifest-dir)
                                "(:name :user-manual
                                  :command (\"/bin/true\")
                                  :autostart nil
                                  :description \"Added via reload\")")
                    (let* ((rel (control-call sock1 '(:id 503 :op :reload-manifests :args nil)))
                           (res (getf rel :result)))
                      (check "--serve :reload-manifests picks up new drop-in when main manifest is missing"
                             (and (getf rel :ok)
                                  (equal (getf res :added) '(:user-manual))
                                  (eql (getf res :total) 2))))

                    ;; Stop via (:op :system-power :args (:action :stop)) and verify child is cleanly stopped
                    (let ((stop-resp (control-call sock1 '(:id 504 :op :system-power :args (:action :stop)))))
                      (check "--serve accepts (:op :system-power :args (:action :stop))"
                             (and (getf stop-resp :ok)
                                  (eq (getf (getf stop-resp :result) :action) :stop))))
                    (check "--serve exits cleanly (code 0) after :system-power :stop"
                           (and (wait-until (lambda () (not (sb-ext:process-alive-p proc))) :timeout 5.0)
                                (eql (sb-ext:process-exit-code proc) 0)))
                    (check "supervised child service is terminated (not orphaned) when --serve stops via :system-power :stop"
                           (wait-until (lambda () (not (pid-alive-p child-pid))) :timeout 2.0)))
               (when (and proc (sb-ext:process-alive-p proc))
                 (ignore-errors (sb-ext:process-kill proc sb-posix:sigkill))
                 (ignore-errors (sb-ext:process-wait proc)))
               (when proc (ignore-errors (sb-ext:process-close proc)))
               (when (pid-alive-p child-pid)
                 (ignore-errors (sb-posix:kill child-pid sb-posix:sigkill)))
               (when rfd (ignore-errors (sb-posix:close rfd)))))

           ;; 2b. --manifest-dir alone (no --manifest) + SIGTERM graceful child teardown
           (let* ((fifo2 (format nil "~A/notify2.fifo" tmp-dir))
                  (sock2 (format nil "~A/serve2.sock" tmp-dir))
                  (rfd nil)
                  (proc nil)
                  (child-pid nil))
             (unwind-protect
                  (progn
                    (make-named-fifo fifo2 #o600)
                    (setf rfd (sb-posix:open fifo2 (logior sb-posix:o-rdonly sb-posix:o-nonblock)))
                    (setf proc (sb-ext:run-program
                                helper
                                (append (list "--notify-fifo" fifo2 "--")
                                        serve-prefix
                                        (list "--serve"
                                              "--socket" sock2
                                              "--manifest-dir" manifest-dir))
                                :search t
                                :wait nil
                                :input nil
                                :output nil
                                :error nil))
                    (let ((ready-msg (read-fifo-ready rfd :timeout 8.0)))
                      (check "--serve with --manifest-dir alone (no --manifest) signals \"ready\\n\""
                             (and (stringp ready-msg)
                                  (string= ready-msg (format nil "ready~%")))))

                    (let* ((ping (control-call sock2 '(:id 511 :op :ping :args nil) :timeout-seconds 3.0))
                           (res (getf ping :result))
                           (rel (control-call sock2 '(:id 512 :op :reload-manifests :args nil)))
                           (insp (control-call sock2 '(:id 513 :op :inspect-object
                                                       :args (:kind :service :name :user-sleeper)))))
                      (setf child-pid (getf (getf insp :result) :pid))
                      (check "--serve with --manifest-dir alone loads only drop-ins and supports :reload-manifests"
                             (and (getf ping :ok)
                                  (null (getf res :pid1-p))
                                  (eql (getf res :service-count) 2)
                                  (getf rel :ok)
                                  (eql (getf (getf rel :result) :total) 2)
                                  (pid-alive-p child-pid))))

                    ;; Send SIGTERM directly to --serve and verify clean exit + child teardown
                    (sb-posix:kill (sb-ext:process-pid proc) sb-posix:sigterm)
                    (check "--serve exits cleanly (code 0) on SIGTERM"
                           (and (wait-until (lambda () (not (sb-ext:process-alive-p proc))) :timeout 5.0)
                                (eql (sb-ext:process-exit-code proc) 0)))
                    (check "supervised child service is terminated (not orphaned) when --serve receives SIGTERM"
                           (wait-until (lambda () (not (pid-alive-p child-pid))) :timeout 2.0)))
               (when (and proc (sb-ext:process-alive-p proc))
                 (ignore-errors (sb-ext:process-kill proc sb-posix:sigkill))
                 (ignore-errors (sb-ext:process-wait proc)))
               (when proc (ignore-errors (sb-ext:process-close proc)))
               (when (pid-alive-p child-pid)
                 (ignore-errors (sb-posix:kill child-pid sb-posix:sigkill)))
               (when rfd (ignore-errors (sb-posix:close rfd)))))

           ;; 2c. Existing --manifest with invalid syntax fails cleanly (non-zero, no ready)
           (write-text broken-manifest
                       "(:name :broken :command (\"/bin/true\") :readiness :invalid-mode)")
           (let* ((fifo3 (format nil "~A/notify3.fifo" tmp-dir))
                  (sock3 (format nil "~A/serve3.sock" tmp-dir))
                  (rfd nil)
                  (proc nil))
             (unwind-protect
                  (progn
                    (make-named-fifo fifo3 #o600)
                    (setf rfd (sb-posix:open fifo3 (logior sb-posix:o-rdonly sb-posix:o-nonblock)))
                    (setf proc (sb-ext:run-program
                                helper
                                (append (list "--notify-fifo" fifo3 "--")
                                        serve-prefix
                                        (list "--serve"
                                              "--socket" sock3
                                              "--manifest" broken-manifest))
                                :search t
                                :wait nil
                                :input nil
                                :output nil
                                :error nil))
                    (let ((exited (wait-until (lambda () (not (sb-ext:process-alive-p proc))) :timeout 8.0))
                          (ready-msg (read-fifo-ready rfd :timeout 0.1)))
                      (check "--serve exits non-zero without signaling ready when existing --manifest has invalid syntax"
                             (and exited
                                  (not (eql (sb-ext:process-exit-code proc) 0))
                                  (null ready-msg)))))
               (when (and proc (sb-ext:process-alive-p proc))
                 (ignore-errors (sb-ext:process-kill proc sb-posix:sigkill))
                 (ignore-errors (sb-ext:process-wait proc)))
               (when proc (ignore-errors (sb-ext:process-close proc)))
               (when rfd (ignore-errors (sb-posix:close rfd))))))
      (ignore-errors
        (sb-ext:run-program "/bin/rm" (list "-rf" tmp-dir) :wait t)))))

;;; ===========================================================================
;;; Part H: PID 1 Performance & Async-Safety Regression Tests (Wave 1C)
;;; ===========================================================================

(format t "~&Running PID 1 performance & async-safety tests (EOF/POLLHUP, drain cap, broadcast EAGAIN, signals)...~%")

;; H1. :EOF on child stdout flushes partial line, closes stream, removes FD from %supervisor-poll-fds,
;;     and non-blocking stop-service (:wait nil) transitions through :STOPPING -> :STOPPED
(clear-services)
(setf *log-ring* (make-log-ring :capacity 1024))

(define-service :eof-svc
  :command '("/bin/sh" "-c" "printf 'partial-before-eof'; exec 1>&- 2>&-; exec sleep 30")
  :autostart nil
  :restart-policy :never
  :description "Closes stdout/stderr while remaining alive")

(let ((sup (make-supervisor :tick-seconds 0.05 :reap-orphans-p nil)))
  (unwind-protect
       (progn
         (let* ((svc (start-service sup :eof-svc))
                (orig-fd (cl-init::%service-output-fd svc)))
           (check "started service exposes open stdout FD in %supervisor-poll-fds"
                  (and (integerp orig-fd)
                       (not (null (member orig-fd (cl-init::%supervisor-poll-fds sup))))))
           (let ((closed-on-eof
                   (wait-until (lambda ()
                                 (poll-services sup)
                                 (null (service-output-stream svc)))
                               :timeout 3.0)))
             (check ":eof on child stdout closes service-output-stream while child stays :RUNNING"
                    (and closed-on-eof
                         (null (service-output-stream svc))
                         (eq (service-state svc) :running)
                         (service-process svc)
                         (sb-ext:process-alive-p (service-process svc))))
             (check ":eof removes closed stdout FD from %supervisor-poll-fds (no POLLHUP busy-spin)"
                    (null (member orig-fd (cl-init::%supervisor-poll-fds sup))))
             (check ":eof flushes trailing partial line buffer into structured logs"
                    (not (null (member "partial-before-eof"
                                       (mapcar #'log-record-message
                                               (recent-logs :limit 20 :subsystem :eof-svc))
                                       :test #'string=)))))
           ;; Non-blocking stop-service (:wait nil)
           (let ((t0 (cl-init::%monotonic-seconds)))
             (stop-service sup :eof-svc :timeout 1.0 :wait nil)
             (let ((elapsed (- (cl-init::%monotonic-seconds) t0)))
               (check "non-blocking stop-service returns immediately in :STOPPING without stalling PID 1"
                      (and (< elapsed 0.2d0)
                           (member (service-state svc) '(:stopping :stopped))))))
           (check "poll-services completes async :STOPPING transition to :STOPPED"
                  (and (wait-until (lambda ()
                                     (poll-services sup)
                                     (eq (service-state svc) :stopped))
                                   :timeout 2.0)
                       (null (service-process svc))))))
    (ignore-errors (stop-service sup :eof-svc :timeout 0.5 :wait t))))

;; H2. Per-tick drain cap bounds noisy child stdout (max-lines & max-chars) and closes on :EOF
(clear-services)
(setf *log-ring* (make-log-ring :capacity 1024))

(let* ((sup (make-supervisor :tick-seconds 0.05 :reap-orphans-p nil))
       (noisy-text (with-output-to-string (out)
                     (dotimes (i 100)
                       (format out "noisy-line-~D~%" i))))
       (svc (make-instance 'service
                           :name :noisy-unit
                           :command '("/bin/true")
                           :output-stream (make-string-input-stream noisy-text))))
  (cl-init::%drain-service-output sup svc :max-lines 10 :max-chars 65536)
  (let ((after-first (length (recent-logs :limit 200 :subsystem :noisy-unit))))
    (check "per-tick drain cap bounds flushed lines to max-lines while keeping stream open"
           (and (= after-first 10)
                (not (null (service-output-stream svc)))
                (open-stream-p (service-output-stream svc)))))
  ;; Cap by max-chars on a long line
  (let ((svc-chars (make-instance 'service
                                  :name :noisy-chars
                                  :command '("/bin/true")
                                  :output-stream (make-string-input-stream
                                                  (concatenate 'string
                                                               (make-string 120 :initial-element #\x)
                                                               (string #\Newline))))))
    (cl-init::%drain-service-output sup svc-chars :max-chars 50 :max-lines 100)
    (check "per-tick drain cap bounds read characters to max-chars without consuming full stream"
           (and (zerop (length (recent-logs :limit 20 :subsystem :noisy-chars)))
                (not (null (service-output-stream svc-chars)))))
    (cl-init::%drain-service-output sup svc-chars :max-chars 200 :max-lines 100)
    (check "subsequent drain finishes line and closes stream on :EOF"
           (and (= (length (recent-logs :limit 20 :subsystem :noisy-chars)) 1)
                (= (length (log-record-message
                            (first (recent-logs :limit 20 :subsystem :noisy-chars))))
                   120)
                (null (service-output-stream svc-chars))))))

;; H3. broadcast-control-event serializes once, buffers EAGAIN non-blockingly, flushes via POLLOUT,
;;     and drops wedged clients exceeding *max-control-outbound-bytes*
(defstruct broadcast-print-probe (count 0))
(defmethod print-object ((obj broadcast-print-probe) stream)
  (incf (broadcast-print-probe-count obj))
  (write-string ":probed" stream))

(let* ((sock-path (format nil "/tmp/cl-init-bcast-test-~D.sock" (sb-posix:getpid)))
       (srv (start-control-server sock-path))
       (sup (make-supervisor :socket-server srv :tick-seconds 0.05 :reap-orphans-p nil))
       (c1 nil)
       (c2 nil)
       (c3 nil))
  (unwind-protect
       (progn
         (setf c1 (connect-control-client sock-path)
               c2 (connect-control-client sock-path)
               c3 (connect-control-client sock-path))
         (poll-control-server srv sup)
         (dolist (pair (list (cons c1 901) (cons c2 902) (cons c3 903)))
           (write-control-message (car pair)
                                  `(:id ,(cdr pair) :op :subscribe-events :args (:topics (:service)))))
         (poll-control-server srv sup)
         (dolist (c (list c1 c2 c3))
           (read-control-message c :timeout-seconds 2.0))

         ;; 0 subscribers on :uevent -> 0 serializations
         (let ((probe0 (make-broadcast-print-probe)))
           (broadcast-control-event srv (list :event :skip-ev :topic :uevent
                                              :timestamp 1 :data (list :probe probe0)))
           (check "broadcast-control-event skips serialization when no clients subscribe to topic"
                  (= (broadcast-print-probe-count probe0) 0)))

         ;; 3 subscribers on :service -> exactly 1 serialization
         (let ((probe1 (make-broadcast-print-probe)))
           (broadcast-control-event srv (list :event :probe-ev :topic :service
                                              :timestamp 1 :data (list :probe probe1)))
           (let ((m1 (read-control-message c1 :timeout-seconds 2.0))
                 (m2 (read-control-message c2 :timeout-seconds 2.0))
                 (m3 (read-control-message c3 :timeout-seconds 2.0)))
             (check "broadcast-control-event serializes once across 3 subscribed clients"
                    (and (= (broadcast-print-probe-count probe1) 1)
                         (eq (getf m1 :event) :probe-ev)
                         (eq (getf m2 :event) :probe-ev)
                         (eq (getf m3 :event) :probe-ev)
                         (eq (getf (getf m1 :data) :probe) :probed)))))

         ;; Drop c2 & c3 so only c1 remains for EAGAIN backpressure testing
         (close-control-client c2) (setf c2 nil)
         (close-control-client c3) (setf c3 nil)
         (poll-control-server srv sup)

         (let* ((sconn (first (cl-init::control-server-clients srv)))
                (sfd (sb-bsd-sockets:socket-file-descriptor (cl-init::conn-socket sconn)))
                (pad (make-string 4096 :initial-element #\a))
                (sent 0))
           ;; Fill kernel socket buffer to trigger real EAGAIN while keeping queue under 512 KiB
           (let ((*max-control-outbound-bytes* (* 512 1024))
                 (t0 (cl-init::%monotonic-seconds)))
             (loop for seq from 1 to 512 do
               (broadcast-control-event srv (list :event :burst-test
                                                  :topic :service
                                                  :timestamp 1
                                                  :data (list :seq seq :pad pad)))
               (incf sent)
               (when (>= (cl-init::conn-out-queued-bytes sconn) 8192)
                 (return)))
             (let ((elapsed (- (cl-init::%monotonic-seconds) t0)))
               (check "broadcast buffers EAGAIN non-blockingly without dropping subscriber"
                      (and (< elapsed 0.5d0)
                           (not (cl-init::conn-closed-p sconn))
                           (>= (cl-init::conn-out-queued-bytes sconn) 8192)
                           (not (null (member sfd (control-server-write-poll-fds srv))))))))
           ;; Drain all queued + in-flight frames in order via chunked read-control-message + POLLOUT flush
           (let ((received 0)
                 (in-order t))
             (loop while (< received sent) do
               (poll-control-server srv sup)
               (let ((msg (read-control-message c1 :timeout-seconds 2.0)))
                 (unless (and (eq (getf msg :event) :burst-test)
                              (eql (getf (getf msg :data) :seq) (1+ received)))
                   (setf in-order nil))
                 (incf received)))
             (poll-control-server srv sup)
             (check "queued EAGAIN frames flush intact and in order once client reads"
                    (and in-order
                         (= received sent)
                         (zerop (cl-init::conn-out-queued-bytes sconn))
                         (null (control-server-write-poll-fds srv)))))
           ;; Exceeding *max-control-outbound-bytes* drops a permanently wedged client cleanly
           (let ((*max-control-outbound-bytes* 4096))
             (loop repeat 512
                   while (not (cl-init::conn-closed-p sconn))
                   do (broadcast-control-event srv (list :event :overflow-test
                                                         :topic :service
                                                         :timestamp 1
                                                         :data (list :pad pad))))
             (check "wedged subscriber exceeding *max-control-outbound-bytes* is dropped cleanly"
                    (cl-init::conn-closed-p sconn)))))
    (when c1 (close-control-client c1))
    (when c2 (close-control-client c2))
    (when c3 (close-control-client c3))
    (stop-control-server srv)))

;; H4. Async-signal-safe PID 1 signal handlers latch flags + self-pipe without logging in signal context
(setf *log-ring* (make-log-ring :capacity 256))
(let ((sup (make-supervisor :tick-seconds 0.05 :reap-orphans-p nil)))
  (unwind-protect
       (progn
         (install-pid1-signal-handlers :pid (sb-posix:getpid))
         (let ((wfd (signal-wakeup-fd))
               (logs-before (cl-init::log-ring-count *log-ring*)))
           (check "install-pid1-signal-handlers initializes non-blocking signal wakeup self-pipe"
                  (and (integerp wfd)
                       (>= wfd 0)
                       (= (poll-fds (list wfd) 0) 0)))
           ;; Deliver a real SIGUSR1 to self
           (sb-posix:kill (sb-posix:getpid) sb-posix:sigusr1)
           (check "signal handler latches action + nudges self-pipe WITHOUT logging or mutating supervisor"
                  (and (eq cl-init::*pending-signal-action* :halt)
                       (null (supervisor-shutdown-action sup))
                       (= (cl-init::log-ring-count *log-ring*) logs-before)
                       (= (poll-fds (list wfd) 100) 1)))
           ;; Drain safely on the main loop via supervisor-step
           (supervisor-step sup)
           (let ((latest (car (last (recent-logs :limit 5 :subsystem :init)))))
             (check "supervisor-step drains signal flag + self-pipe and logs safely on the main loop"
                    (and (eq (supervisor-shutdown-action sup) :halt)
                         (null cl-init::*pending-signal-action*)
                         (= (poll-fds (list wfd) 0) 0)
                         (> (cl-init::log-ring-count *log-ring*) logs-before)
                         latest
                         (search "SIGUSR1" (log-record-message latest)))))))
    ;; Restore default handlers for the test process
    (dolist (sig (list sb-posix:sigterm sb-posix:sigint sb-posix:sigusr1 sb-posix:sigusr2))
      (ignore-errors (sb-sys:enable-interrupt sig :default)))))

;;; ===========================================================================
;;; Part I: ADR-011 Slice 2 — SO_PEERCRED & Minimal Control Authorization
;;; ===========================================================================

(format t "~&Running ADR-011 Slice 2 SO_PEERCRED & control authorization tests...~%")

;; I1. Real SO_PEERCRED capture on a live Unix domain socket + #o600 non-PID-1 mode
(let* ((sock-path (format nil "/tmp/cl-init-peercred-test-~D.sock" (sb-posix:getpid)))
       (srv (start-control-server sock-path))
       (sup (make-supervisor :socket-server srv :tick-seconds 0.05 :reap-orphans-p nil))
       (client nil)
       (unbound-sock (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
  (unwind-protect
       (progn
         ;; Non-PID-1 server restricts socket to #o600 (owner-only)
         (let ((mode (logand #o777 (sb-posix:stat-mode (sb-posix:stat sock-path)))))
           (check "start-control-server sets #o600 permissions in non-PID-1 mode"
                  (= mode #o600)))

         ;; Real connected Unix socket peer credentials
         (setf client (connect-control-client sock-path))
         (poll-control-server srv sup)
         (let* ((sconn (first (cl-init::control-server-clients srv)))
                (ssock (and sconn (cl-init::conn-socket sconn)))
                (sfd (and ssock (sb-bsd-sockets:socket-file-descriptor ssock)))
                (my-pid (sb-posix:getpid))
                (my-uid (sb-posix:geteuid))
                (my-gid (sb-posix:getegid)))
           (multiple-value-bind (pid uid gid) (socket-peer-credentials ssock)
             (check "socket-peer-credentials on accepted local-socket returns current pid/uid/gid"
                    (and (eql pid my-pid)
                         (eql uid my-uid)
                         (eql gid my-gid))))
           (multiple-value-bind (pid uid gid) (socket-peer-credentials sfd)
             (check "socket-peer-credentials on raw integer fd returns current pid/uid/gid"
                    (and (eql pid my-pid)
                         (eql uid my-uid)
                         (eql gid my-gid))))
           (check "accepted control-client-conn stores peer-pid, peer-uid, peer-gid"
                  (and sconn
                       (eql (conn-peer-pid sconn) my-pid)
                       (eql (conn-peer-uid sconn) my-uid)
                       (eql (conn-peer-gid sconn) my-gid)))

           ;; Real :ping over Unix socket binds *current-peer-credentials*
           (write-control-message client '(:id 950 :op :ping :args nil))
           (poll-control-server srv sup)
           (let* ((resp (read-control-message client :timeout-seconds 2.0))
                  (res (getf resp :result)))
             (check "Unix socket :ping reports captured :peer-uid and :peer-pid"
                    (and (getf resp :ok)
                         (eql (getf res :peer-uid) my-uid)
                         (eql (getf res :peer-pid) my-pid)))))

         ;; Failure cases return (VALUES NIL NIL NIL)
         (multiple-value-bind (p1 u1 g1) (socket-peer-credentials -1)
           (multiple-value-bind (p2 u2 g2) (socket-peer-credentials nil)
             (multiple-value-bind (p3 u3 g3) (socket-peer-credentials unbound-sock)
               (check "socket-peer-credentials returns (values nil nil nil) on invalid/unconnected fds"
                      (and (null p1) (null u1) (null g1)
                           (null p2) (null u2) (null g2)
                           (null p3) (null u3) (null g3))))))
         (multiple-value-bind (rfd wfd) (sb-posix:pipe)
           (unwind-protect
                (multiple-value-bind (pid uid gid) (socket-peer-credentials rfd)
                  (check "socket-peer-credentials returns (values nil nil nil) on non-socket fd"
                         (and (null pid) (null uid) (null gid))))
             (ignore-errors (sb-posix:close rfd))
             (ignore-errors (sb-posix:close wfd)))))
    (ignore-errors (sb-bsd-sockets:socket-close unbound-sock))
    (when client (close-control-client client))
    (stop-control-server srv)))

;; I2. Serial control connection defaults to root-equivalent peer credentials (uid=0, transport :serial)
(let ((sconn (make-instance 'control-serial-conn :path "/dev/null" :fd -1)))
  (let ((creds (cl-init::%conn-peer-credentials sconn)))
    (check "control-serial-conn peer credentials have :uid 0 and :transport :serial"
           (and (eql (conn-peer-uid sconn) 0)
                (eql (getf creds :uid) 0)
                (eq (getf creds :transport) :serial)
                (peer-authorized-for-mutation-p creds)))))

;; I3. Authorization gate via *current-peer-credentials*
(clear-services)
(setf *log-ring* (make-log-ring :capacity 256))
(define-service :auth-demo :command '("/bin/true") :description "Auth test service")

(let ((sup (make-supervisor :tick-seconds 0.05 :reap-orphans-p nil))
      (unpriv '(:pid 9999 :uid 65534 :gid 65534 :transport :unix))
      (missing-uid '(:pid nil :uid nil :gid nil :transport :unix))
      (root-unix '(:pid 1 :uid 0 :gid 0 :transport :unix))
      (root-serial '(:pid nil :uid 0 :gid 0 :transport :serial))
      (owner-unix (list :pid (sb-posix:getpid)
                        :uid (sb-posix:geteuid)
                        :gid (sb-posix:getegid)
                        :transport :unix)))
  ;; Read-only ops allowed for unprivileged peer
  (let ((*current-peer-credentials* unpriv))
    (let ((ro-requests
            '((:id 1 :op :ping :args nil)
              (:id 2 :op :list-services :args nil)
              (:id 3 :op :list-faults :args nil)
              (:id 4 :op :recent-logs :args (:limit 5))
              (:id 5 :op :list-generations :args nil)
              (:id 6 :op :inspect-object :args (:kind :service :name :auth-demo))
              (:id 7 :op :subscribe-events :args (:topics (:service))))))
      (check "unprivileged peer (uid=65534) is allowed for all read-only control ops"
             (every (lambda (req)
                      (getf (handle-control-request req :supervisor sup) :ok))
                    ro-requests))))

  ;; All mutating ops denied for unprivileged peer with :permission-denied + :warn log
  (let ((*current-peer-credentials* unpriv)
        (mut-requests
          '((:id 10 :op :start-service :args (:name :auth-demo))
            (:id 11 :op :stop-service :args (:name :auth-demo))
            (:id 12 :op :restart-service :args (:name :auth-demo))
            (:id 13 :op :reload-manifests :args nil)
            (:id 14 :op :invoke-restart :args (:fault-id 1 :restart :disable-service))
            (:id 15 :op :activate-generation :args (:slot :demo :id "gen-1"))
            (:id 16 :op :rollback-generation :args (:slot :demo))
            (:id 17 :op :confirm-generation-healthy :args (:slot :demo))
            (:id 18 :op :system-power :args (:action :poweroff))
            (:id 19 :op :notify-ready :args (:name :auth-demo)))))
    (let ((responses (mapcar (lambda (req)
                               (handle-control-request req :supervisor sup))
                             mut-requests)))
      (check "unprivileged peer (uid=65534) is denied with :permission-denied for all mutating ops"
             (every (lambda (resp)
                      (let ((err (getf resp :error)))
                        (and (not (getf resp :ok))
                             (eq (getf err :type) :permission-denied)
                             (null (getf err :restarts))
                             (stringp (getf err :message))
                             (search "uid=65534" (getf err :message)))))
                    responses))
      (let ((start-msg (getf (getf (first responses) :error) :message)))
        (check "permission-denied message names denied operation and caller uid"
               (and (search ":START-SERVICE" start-msg)
                    (search "caller uid=65534" start-msg))))
      (check "denied mutations do not mutate supervisor shutdown-action"
             (null (supervisor-shutdown-action sup)))
      (let ((ctrl-logs (recent-logs :limit 50 :subsystem :control)))
        (check "denied mutations emit :warn log entries in :control subsystem"
               (and (>= (length ctrl-logs) (length mut-requests))
                    (every (lambda (r) (eq (log-record-level r) :warn)) ctrl-logs))))))

  ;; Missing peer-uid on :unix transport fails CLOSED
  (let ((*current-peer-credentials* missing-uid))
    (let* ((resp (handle-control-request '(:id 20 :op :start-service :args (:name :auth-demo))
                                         :supervisor sup))
           (err (getf resp :error)))
      (check "missing peer-uid on :unix transport fails closed with :permission-denied"
             (and (not (getf resp :ok))
                  (eq (getf err :type) :permission-denied)))))
  (let ((*current-peer-credentials* '(:transport :unix)))
    (let* ((resp (handle-control-request '(:id 21 :op :system-power :args (:action :stop))
                                         :supervisor sup))
           (err (getf resp :error)))
      (check "omitted :uid key on :unix transport fails closed with :permission-denied"
             (and (not (getf resp :ok))
                  (eq (getf err :type) :permission-denied)))))

  ;; Root (:unix), serial (:serial), supervisor owner (:unix), and in-process (NIL) are ALLOWED
  (dolist (case-spec (list (cons "root :unix peer" root-unix)
                           (cons "serial peer (uid=0)" root-serial)
                           (cons "supervisor owner :unix peer" owner-unix)
                           (cons "in-process NIL credentials" nil)))
    (setf (supervisor-shutdown-action sup) nil)
    (let ((*current-peer-credentials* (cdr case-spec)))
      (dolist (action '(:suspend :hibernate))
        (let ((resp (handle-control-request
                     (list :id 29 :op :system-power :args (list :action action))
                     :supervisor sup)))
          (check (format nil "~A cannot latch shutdown via ~S" (car case-spec) action)
                 (and (not (getf resp :ok))
                      (eq (getf (getf resp :error) :type) :invalid-power-action)
                      (null (supervisor-shutdown-action sup))))))
      (let ((resp (handle-control-request '(:id 30 :op :system-power :args (:action :stop))
                                          :supervisor sup)))
        (check (format nil "~A is allowed for mutating control ops" (car case-spec))
               (and (getf resp :ok)
                    (eq (supervisor-shutdown-action sup) :stop)))))))

;;; ---------------------------------------------------------------------------
;;; Test: PID 1 console log routing (%open-console-stream for lilac.log_dev)
;;; ---------------------------------------------------------------------------
(let ((tmp-log (format nil "/tmp/cl-init-log-dev-~D.log" (sb-posix:getpid))))
  (unwind-protect
       (progn
         (with-open-file (out tmp-log :direction :output :if-exists :supersede)
           (write-string "" out))
         (check "%open-console-stream returns NIL for \"none\" and \"/dev/null\""
                (and (null (cl-init::%open-console-stream "none"))
                     (null (cl-init::%open-console-stream "/dev/null"))))
         (let ((s (cl-init::%open-console-stream tmp-log)))
           (unwind-protect
                (check "%open-console-stream opens explicit lilac.log_dev path"
                       (and (streamp s) (not (eq s *standard-output*))))
             (when (and (streamp s) (not (eq s *standard-output*)))
               (ignore-errors (close s))))))
    (ignore-errors (delete-file tmp-log))))

;;; ---------------------------------------------------------------------------
;;; Test: PID 1 zero-allocation idle loop gate (reap-orphans + poll-fds + supervisor-step)
;;; ---------------------------------------------------------------------------
(let* ((sock-path (format nil "/tmp/cl-init-zero-alloc-~D.sock" (sb-posix:getpid)))
       (srv (start-control-server sock-path))
       (sup (make-supervisor :socket-server srv :reap-orphans-p t))
       (fds (cl-init::%supervisor-poll-fds sup)))
  (unwind-protect
       (progn
         ;; Warm up caches / lazy buffers
         (dotimes (_ 8)
           (supervisor-step sup)
           (poll-fds fds 0))
         (sb-ext:gc :full t)
         (let ((b0 (sb-ext:get-bytes-consed)))
           (dotimes (_ 200)
             (supervisor-step sup)
             (poll-fds fds 0))
           (let ((delta (- (sb-ext:get-bytes-consed) b0)))
             (check (format nil "200 idle supervisor-step + poll-fds ticks allocate 0 bytes (got ~D B)" delta)
                    (zerop delta)))))
    (stop-control-server srv)
    (ignore-errors (delete-file sock-path))))

;;; ---------------------------------------------------------------------------
;;; Test: cgroup2 desired controller delegation list & /dev/fd symlinks
;;; ---------------------------------------------------------------------------
(check "*desired-cgroup-controllers* includes memory, pids, cpu, io, and cpuset"
       (every (lambda (c) (member c cl-init::*desired-cgroup-controllers* :test #'string=))
              '("memory" "pids" "cpu" "io" "cpuset")))

(let ((tmp-dev (format nil "/tmp/cl-init-dev-symlinks-~D" (sb-posix:getpid))))
  (unwind-protect
       (progn
         (sb-posix:mkdir tmp-dev #o755)
         (cl-init::ensure-dev-symlinks tmp-dev)
         (cl-init::ensure-dev-symlinks tmp-dev) ; idempotent
         (check "ensure-dev-symlinks creates /dev/{fd,stdin,stdout,stderr} idempotently"
                (and (string= (sb-posix:readlink (format nil "~A/fd" tmp-dev)) "/proc/self/fd")
                     (string= (sb-posix:readlink (format nil "~A/stdin" tmp-dev)) "/proc/self/fd/0")
                     (string= (sb-posix:readlink (format nil "~A/stdout" tmp-dev)) "/proc/self/fd/1")
                     (string= (sb-posix:readlink (format nil "~A/stderr" tmp-dev)) "/proc/self/fd/2"))))
    (ignore-errors
      (sb-ext:run-program "/bin/rm" (list "-rf" tmp-dev) :wait t))))

(format t "~&Results: ~D passed, ~D failed.~%" *pass* *fail*)
(sb-ext:exit :code (if (zerop *fail*) 0 1))
