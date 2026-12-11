(require :asdf)
(require :sb-posix)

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

(format t "~&Running cl-init test suite...~%")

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

;; 5. Control protocol dispatch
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

;; 6. Dry-run entrypoint
(check "cl-init-main runs cleanly in dry-run mode"
       (eq (cl-init-main :dry-run t) :dry-run-ok))

(format t "~&Results: ~D passed, ~D failed.~%" *pass* *fail*)
(sb-ext:exit :code (if (zerop *fail*) 0 1))
