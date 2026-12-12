(in-package #:cl-init)

(define-condition service-error (error)
  ((service-name :initarg :service-name :reader service-error-name :initform nil)
   (message      :initarg :message      :reader service-error-message :initform ""))
  (:report (lambda (c stream)
             (format stream "Service error (~S): ~A"
                     (service-error-name c)
                     (service-error-message c)))))

(define-condition service-not-found (service-error) ()
  (:report (lambda (c stream)
             (format stream "No service named ~S" (service-error-name c)))))

(define-condition service-cycle-error (service-error)
  ((cycle :initarg :cycle :reader service-cycle-error-cycle :initform nil))
  (:report (lambda (c stream)
             (format stream "Dependency cycle detected involving ~S: ~S"
                     (service-error-name c)
                     (service-cycle-error-cycle c)))))

(define-condition service-fault (service-error)
  ((service :initarg :service :reader service-fault-service)
   (reason  :initarg :reason  :reader service-fault-reason :initform :unknown))
  (:report (lambda (c stream)
             (format stream "Service ~S faulted (~S): ~A"
                     (service-name (service-fault-service c))
                     (service-fault-reason c)
                     (service-error-message c)))))

(defclass service ()
  ((name              :initarg :name              :reader   service-name)
   (command           :initarg :command           :accessor service-command           :initform nil)
   (dependencies      :initarg :dependencies      :accessor service-dependencies      :initform nil)
   (state             :initarg :state             :accessor service-state             :initform :stopped)
   (pid               :initarg :pid               :accessor service-pid               :initform nil)
   (process           :initarg :process           :accessor service-process           :initform nil)
   (output-stream     :initarg :output-stream     :accessor service-output-stream     :initform nil)
   (cgroup            :initarg :cgroup            :accessor service-cgroup            :initform nil)
   (autostart         :initarg :autostart         :accessor service-autostart         :initform t)
   (restart-policy    :initarg :restart-policy    :accessor service-restart-policy    :initform :on-failure)
   (restart-count     :initarg :restart-count     :accessor service-restart-count     :initform 0)
   (max-restarts      :initarg :max-restarts      :accessor service-max-restarts      :initform 5)
   (backoff-seconds   :initarg :backoff-seconds   :accessor service-backoff-seconds   :initform 0.25)
   (next-restart-time :initarg :next-restart-time :accessor service-next-restart-time :initform nil)
   (exit-status       :initarg :exit-status       :accessor service-exit-status       :initform nil)
   (description       :initarg :description       :accessor service-description       :initform "")
   (last-fault        :initarg :last-fault        :accessor service-last-fault        :initform nil))
  (:documentation "First-class CLOS representation of a supervised OS service."))

(defvar *services* (make-hash-table :test #'eq)
  "Registry mapping service keyword/symbol names to SERVICE instances.")

(defun clear-services ()
  (clrhash *services*))

(defun find-service (name &key (errorp nil))
  (or (gethash name *services*)
      (when errorp
        (error 'service-not-found :service-name name))))

(defun register-service (svc)
  (check-type svc service)
  (setf (gethash (service-name svc) *services*) svc)
  (record-log :info :service
              (format nil "Registered service ~S" (service-name svc))
              :data (list :name (service-name svc)
                          :dependencies (service-dependencies svc)))
  svc)

(defun list-services ()
  (let ((acc '()))
    (maphash (lambda (_k v) (declare (ignore _k)) (push v acc)) *services*)
    (sort acc #'string< :key (lambda (s) (symbol-name (service-name s))))))

(defmacro define-service (name &key command dependencies
                                 (autostart t)
                                 (restart-policy :on-failure)
                                 (max-restarts 5)
                                 (backoff-seconds 0.25)
                                 (description "")
                                 cgroup)
  "Define and register a supervised CLOS SERVICE."
  `(register-service
    (make-instance 'service
                   :name ',name
                   :command ,command
                   :dependencies ',dependencies
                   :autostart ,autostart
                   :restart-policy ,restart-policy
                   :max-restarts ,max-restarts
                   :backoff-seconds ,backoff-seconds
                   :description ,description
                   :cgroup (or ,cgroup
                               (format nil "/sys/fs/cgroup/cl-init/~(~A~)" ',name)))))

(defun service->plist (svc)
  (let ((cg-stats (when (fboundp 'read-cgroup-stats)
                    (read-cgroup-stats (service-cgroup svc)))))
    (list :name (service-name svc)
          :command (service-command svc)
          :dependencies (service-dependencies svc)
          :autostart (service-autostart svc)
          :state (service-state svc)
          :pid (service-pid svc)
          :cgroup (service-cgroup svc)
          :cgroup-stats cg-stats
          :restart-policy (service-restart-policy svc)
          :restart-count (service-restart-count svc)
          :max-restarts (service-max-restarts svc)
          :exit-status (service-exit-status svc)
          :description (service-description svc)
          :last-fault (service-last-fault svc))))

(defun resolve-start-order (&optional target-names)
  "Return SERVICE instances in valid topological start order.
Signals SERVICE-NOT-FOUND for missing dependencies and SERVICE-CYCLE-ERROR on cycles."
  (let ((visited (make-hash-table :test #'eq))
        (visiting (make-hash-table :test #'eq))
        (order '())
        (roots (or target-names
                   (mapcar #'service-name (list-services)))))
    (labels ((visit (name stack)
               (when (gethash name visiting)
                 (error 'service-cycle-error
                        :service-name name
                        :cycle (reverse (cons name stack))))
               (unless (gethash name visited)
                 (let ((svc (find-service name :errorp t)))
                   (setf (gethash name visiting) t)
                   (dolist (dep (service-dependencies svc))
                     (visit dep (cons name stack)))
                   (remhash name visiting)
                   (setf (gethash name visited) t)
                   (push svc order)))))
      (dolist (r roots)
        (visit r nil)))
    (nreverse order)))

(defun handle-service-fault (svc reason message)
  "Signal a structured SERVICE-FAULT with interactive restarts for supervision recovery."
  (setf (service-last-fault svc) (list :reason reason :message message
                                       :timestamp (get-universal-time)))
  (record-log :error :service
              (format nil "Service ~S faulted: ~A" (service-name svc) message)
              :data (list :name (service-name svc) :reason reason))
  (restart-case
      (error 'service-fault
             :service svc
             :service-name (service-name svc)
             :reason reason
             :message message)
    (retry-service ()
      :report "Retry starting the faulted service."
      (setf (service-state svc) :starting)
      :retrying)
    (mark-failed ()
      :report "Leave the service in :FAILED state."
      (setf (service-state svc) :failed)
      :failed)
    (disable-service ()
      :report "Mark the service :DISABLED and stop restarting it."
      (setf (service-state svc) :disabled
            (service-restart-policy svc) :never)
      :disabled)))
