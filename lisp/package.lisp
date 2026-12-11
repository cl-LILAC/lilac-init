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
   ;; Services & definitions
   #:service
   #:service-name
   #:service-command
   #:service-dependencies
   #:service-state
   #:service-pid
   #:service-process
   #:service-output-stream
   #:service-cgroup
   #:service-restart-policy
   #:service-restart-count
   #:service-max-restarts
   #:service-backoff-seconds
   #:service-next-restart-time
   #:service-exit-status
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
   ;; Supervisor (real process supervision + fault registry + events)
   #:supervisor
   #:*supervisor*
   #:make-supervisor
   #:supervisor-running-p
   #:supervisor-shutdown-action
   #:supervisor-socket-server
   #:start-service
   #:stop-service
   #:restart-service
   #:stop-all-services
   #:poll-services
   #:supervisor-step
   #:run-supervisor
   #:list-pending-faults
   #:find-pending-fault
   #:resolve-pending-fault
   #:emit-event
   ;; Control protocol
   #:+protocol-version+
   #:handle-control-request
   ;; Unix domain socket server & client
   #:control-server
   #:control-server-socket-path
   #:control-client-conn
   #:start-control-server
   #:stop-control-server
   #:poll-control-server
   #:broadcast-control-event
   #:connect-control-client
   #:close-control-client
   #:write-control-message
   #:read-control-message
   #:control-call
   ;; Entrypoint
   #:cl-init-main))
