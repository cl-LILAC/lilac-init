(in-package #:cl-init)

(defvar *boot-monotonic-seconds*
  (/ (get-internal-real-time)
     (float internal-time-units-per-second 1.0d0))
  "Monotonic timestamp captured at init startup for relative console log timestamps.")

(defvar *console-log-stream* nil
  "Optional stream (e.g. /dev/console or *standard-output*) receiving mirrored log lines.")

(defvar *log-event-hook* nil
  "Optional function of one argument (LOG-RECORD) invoked on each global log append
to stream live :log events to subscribed clients (e.g. lilac-logd).")

(defvar *in-log-event-hook* nil
  "Reentrancy guard preventing recursive log emission inside *LOG-EVENT-HOOK*.")

(defun %uptime-seconds ()
  (max 0.0d0
       (- (/ (get-internal-real-time)
             (float internal-time-units-per-second 1.0d0))
          *boot-monotonic-seconds*)))

(defclass log-record ()
  ((timestamp :initarg :timestamp :reader log-record-timestamp
              :initform (get-universal-time))
   (level     :initarg :level     :reader log-record-level
              :initform :info)
   (subsystem :initarg :subsystem :reader log-record-subsystem
              :initform :init)
   (message   :initarg :message   :reader log-record-message
              :initform "")
   (data      :initarg :data      :reader log-record-data
              :initform nil))
  (:documentation "Structured supervisor log entry stored as a first-class CLOS object."))

(defclass log-ring ()
  ((capacity :initarg :capacity :reader log-ring-capacity :initform 1024)
   (buffer   :accessor log-ring-buffer)
   (head     :accessor log-ring-head :initform 0)
   (count    :accessor log-ring-count :initform 0))
  (:documentation "Fixed-capacity ring buffer so PID 1 logs never grow unboundedly."))

(defmethod initialize-instance :after ((ring log-ring) &key)
  (setf (log-ring-buffer ring)
        (make-array (log-ring-capacity ring) :initial-element nil)))

(defun make-log-ring (&key (capacity 1024))
  (make-instance 'log-ring :capacity capacity))

(defvar *log-ring* (make-log-ring :capacity 1024)
  "Global bounded structured log ring for cl-init.")

(defun format-log-line (rec &optional (uptime (%uptime-seconds)))
  "Format LOG-RECORD into a crisp single-line serial console representation."
  (format nil "[~8,3F] [~5A] [~(~A~)] ~A"
          uptime
          (string-upcase (symbol-name (log-record-level rec)))
          (log-record-subsystem rec)
          (log-record-message rec)))

(defun record-log (level subsystem message &key data (ring *log-ring*))
  "Append a structured LOG-RECORD to RING, optionally mirror to *CONSOLE-LOG-STREAM*, and return it."
  (let* ((rec (make-instance 'log-record
                             :level level
                             :subsystem subsystem
                             :message message
                             :data data))
         (cap (log-ring-capacity ring))
         (idx (log-ring-head ring)))
    (setf (aref (log-ring-buffer ring) idx) rec
          (log-ring-head ring) (mod (1+ idx) cap)
          (log-ring-count ring) (min cap (1+ (log-ring-count ring))))
    (when (and *console-log-stream* (eq ring *log-ring*))
      (ignore-errors
        (write-line (format-log-line rec) *console-log-stream*)
        (force-output *console-log-stream*)))
    (when (and *log-event-hook* (not *in-log-event-hook*) (eq ring *log-ring*))
      (let ((*in-log-event-hook* t))
        (ignore-errors (funcall *log-event-hook* rec))))
    rec))

(defun recent-logs (&key (limit 50) subsystem (ring *log-ring*))
  "Return up to LIMIT most-recent LOG-RECORD objects in chronological order."
  (let* ((cap (log-ring-capacity ring))
         (cnt (log-ring-count ring))
         (start (mod (- (log-ring-head ring) cnt) cap))
         (result '()))
    (dotimes (i cnt)
      (let ((rec (aref (log-ring-buffer ring) (mod (+ start i) cap))))
        (when (and rec (or (null subsystem)
                           (eq (log-record-subsystem rec) subsystem)))
          (push rec result))))
    (let ((ordered (nreverse result)))
      (if (and limit (> (length ordered) limit))
          (nthcdr (- (length ordered) limit) ordered)
          ordered))))

(defun log-record->plist (rec)
  (list :timestamp (log-record-timestamp rec)
        :level (log-record-level rec)
        :subsystem (log-record-subsystem rec)
        :message (log-record-message rec)
        :data (log-record-data rec)))
