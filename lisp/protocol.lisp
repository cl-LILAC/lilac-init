(in-package #:cl-init)

(defparameter +protocol-version+ 0
  "Wire protocol version for /run/cl-init/control.sock and serial control channels.")

(defvar *current-peer-credentials* nil
  "Dynamic plist (:pid PID :uid UID :gid GID :transport :unix|:serial) bound around
HANDLE-CONTROL-REQUEST when servicing a transport connection, or NIL for direct in-process calls.")

(defparameter *read-only-control-ops*
  '(:ping
    :list-services
    :list-faults
    :recent-logs
    :list-generations
    :inspect-object
    :subscribe-events)
  "Control operations permitted for any local peer regardless of UID.")

(defun peer-authorized-for-mutation-p (creds)
  "Return T if CREDS is authorized to perform mutating control operations.
NIL represents a direct in-process call (allowed). Otherwise CREDS must contain an
integer :UID that is either 0 (root) or equal to this process's effective UID.
Missing or non-integer :UID fails closed (returns NIL)."
  (if (null creds)
      t
      (let ((uid (getf creds :uid)))
        (and (integerp uid)
             (or (zerop uid)
                 (= uid (sb-posix:geteuid)))))))

(defun %ok-response (id result)
  (list :id id :ok t :result result))

(defun %err-response (id err-type message &optional restarts)
  (list :id id
        :ok nil
        :error (list :type err-type
                     :message message
                     :restarts restarts)))

(defun handle-control-request (request &key (supervisor *supervisor*) client)
  "Pure-Lisp dispatcher for s-expression control requests.
REQUEST is a plist of (:id <int> :op <keyword> :args <plist>)."
  (let ((id (getf request :id))
        (op (getf request :op))
        (args (getf request :args)))
    (unless (or (member op *read-only-control-ops* :test #'eq)
                (peer-authorized-for-mutation-p *current-peer-credentials*))
      (let ((uid (getf *current-peer-credentials* :uid))
            (pid (getf *current-peer-credentials* :pid))
            (transport (getf *current-peer-credentials* :transport)))
        (record-log :warn :control
                    (format nil "Denied control op ~S for peer uid=~A pid=~A transport=~S"
                            op uid pid transport)
                    :data (list :op op :uid uid :pid pid :transport transport))
        (return-from handle-control-request
          (%err-response id :permission-denied
                         (format nil "Operation ~S requires root or supervisor owner privileges (caller uid=~A)"
                                 op uid)))))
    (handler-case
        (case op
          (:ping
           (%ok-response id (list :pong t
                                  :protocol-version +protocol-version+
                                  :pid (sb-posix:getpid)
                                  :pid1-p (= (sb-posix:getpid) 1)
                                  :uptime-seconds (round (%uptime-seconds))
                                  :cgroup2-p (cgroup2-available-p)
                                  :uevent-p (and supervisor
                                                 (not (null (uevent-monitor-fd
                                                             (supervisor-uevent-monitor supervisor)))))
                                  :service-count (hash-table-count *services*)
                                  :orphans-reaped (if supervisor
                                                      (supervisor-orphans-reaped supervisor)
                                                      0)
                                  :pending-faults (if supervisor
                                                      (hash-table-count
                                                       (supervisor-pending-faults supervisor))
                                                      0)
                                  :peer-uid (getf *current-peer-credentials* :uid)
                                  :peer-pid (getf *current-peer-credentials* :pid))))
          (:list-services
           (%ok-response id (mapcar #'service->plist (list-services))))
          (:reload-manifests
           (let* ((raw-path (or (getf args :path) *active-manifest-path* *default-manifest-path*))
                  (raw-dir  (or (getf args :dir)  *active-manifest-dir*  *default-manifest-dir*))
                  (path (unless (eq raw-path :none) raw-path))
                  (dir  (unless (eq raw-dir :none) raw-dir)))
             (%ok-response id (reload-service-manifests :path path :dir dir))))
          (:inspect-object
           (let ((kind (getf args :kind))
                 (name (getf args :name)))
             (case kind
               (:service
                (%ok-response id (service->plist (find-service name :errorp t))))
               (:fault
                (let ((fault (and supervisor (find-pending-fault supervisor name))))
                  (if fault
                      (%ok-response id fault)
                      (%err-response id :fault-not-found
                                     (format nil "No pending fault ~S" name)))))
               (otherwise
                (%err-response id :unknown-object-kind
                               (format nil "Unsupported object kind ~S" kind))))))
          (:start-service
           (unless supervisor
             (error "No active supervisor attached"))
           (let ((svc (start-service supervisor (getf args :name))))
             (%ok-response id (service->plist svc))))
          (:stop-service
           (unless supervisor
             (error "No active supervisor attached"))
           (let ((svc (stop-service supervisor (getf args :name))))
             (%ok-response id (service->plist svc))))
          (:restart-service
           (unless supervisor
             (error "No active supervisor attached"))
           (let ((svc (restart-service supervisor (getf args :name))))
             (%ok-response id (service->plist svc))))
          (:notify-ready
           (unless supervisor
             (error "No active supervisor attached"))
           (let ((svc (notify-service-ready supervisor (getf args :name))))
             (%ok-response id (service->plist svc))))
          (:list-faults
           (%ok-response id (if supervisor
                                (list-pending-faults supervisor)
                                nil)))
          (:invoke-restart
           (unless supervisor
             (error "No active supervisor attached"))
           (%ok-response id (resolve-pending-fault supervisor
                                                   (getf args :fault-id)
                                                   (getf args :restart))))
          (:recent-logs
           (let ((limit (or (getf args :limit) 50))
                 (sub (getf args :subsystem)))
             (%ok-response id (mapcar #'log-record->plist
                                      (recent-logs :limit limit :subsystem sub)))))
          (:subscribe-events
           (let ((topics (or (getf args :topics) '(:service :log :uevent :generation))))
             (when client
               (setf (slot-value client 'subscribed-topics) topics))
             (%ok-response id (list :subscribed topics))))
          (:list-generations
           (%ok-response id (list-generations :slot (getf args :slot))))
          (:activate-generation
           (let ((trial (if (member :trial args) (not (null (getf args :trial))) t)))
             (%ok-response id (activate-generation (getf args :slot)
                                                   (getf args :id)
                                                   :trial trial
                                                   :grace-seconds (getf args :grace-seconds)
                                                   :max-trial-failures (getf args :max-trial-failures)
                                                   :supervisor supervisor))))
          (:rollback-generation
           (%ok-response id (rollback-generation (getf args :slot)
                                                 :id (getf args :id)
                                                 :reason :manual-rollback
                                                 :supervisor supervisor)))
          (:confirm-generation-healthy
           (%ok-response id (confirm-generation-healthy (getf args :slot)
                                                        :reason :explicit-confirm
                                                        :supervisor supervisor)))
          (:system-power
           (let ((action (or (getf args :action) :stop)))
             (unless (member action '(:stop :reboot :poweroff :halt :suspend))
               (return-from handle-control-request
                 (%err-response id :invalid-power-action
                                (format nil "Unsupported power action ~S" action))))
             (record-log :info :init
                         (format nil "Power action requested: ~S" action)
                         :data (list :action action))
             (when supervisor
               (setf (supervisor-shutdown-action supervisor) action))
             (%ok-response id (list :accepted t :action action))))
          (otherwise
           (%err-response id :unknown-op
                          (format nil "Unsupported control op ~S" op))))
      (generation-error (c)
        (%err-response id (generation-error-code c) (generation-error-message c)))
      (service-not-found (c)
        (%err-response id :service-not-found (princ-to-string c)))
      (service-error (c)
        (%err-response id :service-error (princ-to-string c)))
      (error (c)
        (%err-response id :internal-error (princ-to-string c))))))
