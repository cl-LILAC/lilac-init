(in-package #:cl-init)

(defparameter +protocol-version+ 0
  "Wire protocol version for /run/cl-init/control.sock.")

(defun %ok-response (id result)
  (list :id id :ok t :result result))

(defun %err-response (id err-type message &optional restarts)
  (list :id id
        :ok nil
        :error (list :type err-type
                     :message message
                     :restarts restarts)))

(defun handle-control-request (request)
  "Pure-Lisp dispatcher for s-expression control requests.
REQUEST is a plist of (:id <int> :op <keyword> :args <plist>)."
  (let ((id (getf request :id))
        (op (getf request :op))
        (args (getf request :args)))
    (handler-case
        (case op
          (:ping
           (%ok-response id (list :pong t
                                  :protocol-version +protocol-version+
                                  :service-count (hash-table-count *services*))))
          (:list-services
           (%ok-response id (mapcar #'service->plist (list-services))))
          (:inspect-object
           (let ((kind (getf args :kind))
                 (name (getf args :name)))
             (case kind
               (:service
                (%ok-response id (service->plist (find-service name :errorp t))))
               (otherwise
                (%err-response id :unknown-object-kind
                               (format nil "Unsupported object kind ~S" kind))))))
          (:recent-logs
           (let ((limit (or (getf args :limit) 50))
                 (sub (getf args :subsystem)))
             (%ok-response id (mapcar #'log-record->plist
                                      (recent-logs :limit limit :subsystem sub)))))
          (otherwise
           (%err-response id :unknown-op
                          (format nil "Unsupported control op ~S" op))))
      (service-not-found (c)
        (%err-response id :service-not-found (princ-to-string c)))
      (error (c)
        (%err-response id :internal-error (princ-to-string c))))))
