(defpackage #:cl-init
  (:use #:cl)
  (:export
   ;; Structured log ring
   #:log-record
   #:log-record-timestamp
   #:log-record-level
   #:log-record-subsystem
   #:log-record-message
   #:log-record-data
   #:log-ring
   #:*log-ring*
   #:make-log-ring
   #:record-log
   #:recent-logs
   #:log-record->plist
   ;; Services & supervision
   #:service
   #:service-name
   #:service-command
   #:service-dependencies
   #:service-state
   #:service-pid
   #:service-cgroup
   #:service-restart-policy
   #:service-description
   #:service-last-fault
   #:*services*
   #:register-service
   #:find-service
   #:list-services
   #:clear-services
   #:define-service
   #:service->plist
   #:resolve-start-order
   ;; Conditions & restarts
   #:service-error
   #:service-not-found
   #:service-cycle-error
   #:service-fault
   #:service-fault-service
   #:service-fault-reason
   #:retry-service
   #:mark-failed
   #:disable-service
   #:handle-service-fault
   ;; Control protocol
   #:+protocol-version+
   #:handle-control-request
   ;; Entrypoint
   #:cl-init-main))
