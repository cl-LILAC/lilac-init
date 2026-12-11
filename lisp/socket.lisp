(in-package #:cl-init)

;;; ---------------------------------------------------------------------------
;;; Non-blocking Unix Domain Socket Control Server & Client (sb-bsd-sockets)
;;; ---------------------------------------------------------------------------

(defparameter *default-control-socket-path* "/run/cl-init/control.sock")
(defparameter *max-control-line-bytes* 65536)

(defclass control-client-conn ()
  ((socket            :initarg :socket            :reader   conn-socket)
   (buffer            :initarg :buffer            :accessor conn-buffer
                      :initform (make-array 256 :element-type '(unsigned-byte 8)
                                            :adjustable t :fill-pointer 0))
   (subscribed-topics :initarg :subscribed-topics :accessor conn-subscribed-topics
                      :initform nil)
   (closed-p          :initarg :closed-p          :accessor conn-closed-p
                      :initform nil)))

(defclass control-server ()
  ((socket-path    :initarg :socket-path    :reader   control-server-socket-path)
   (listen-socket  :initarg :listen-socket  :accessor control-server-listen-socket :initform nil)
   (clients        :initarg :clients        :accessor control-server-clients       :initform nil)
   (recv-scratch   :initarg :recv-scratch   :reader   control-server-recv-scratch
                   :initform (make-array 4096 :element-type '(unsigned-byte 8))))
  (:documentation "Non-blocking Unix domain socket server for the cl-init s-expr protocol."))

(defun %serialize-sexp-line (form)
  (let* ((*print-pretty* nil)
         (*print-circle* nil)
         (*print-readably* nil)
         (*package* (find-package :cl-init))
         (text (format nil "~S~%" form)))
    (sb-ext:string-to-octets text :external-format :utf-8)))

(defun %safe-parse-sexp-line (line-string)
  (let ((*read-eval* nil)
        (*package* (find-package :cl-init)))
    (read-from-string line-string)))

(defun %send-octets-all (sock octets)
  (let ((total (length octets))
        (sent 0))
    (loop while (< sent total) do
      (let* ((remaining (- total sent))
             (slice (if (zerop sent) octets (subseq octets sent)))
             (n (sb-bsd-sockets:socket-send sock slice remaining :nosignal t)))
        (unless (and n (> n 0))
          (error "Short/failed socket write"))
        (incf sent n)))))

(defun %send-sexp-to-conn (conn form)
  (unless (conn-closed-p conn)
    (handler-case
        (%send-octets-all (conn-socket conn) (%serialize-sexp-line form))
      (error ()
        (setf (conn-closed-p conn) t)
        (ignore-errors (sb-bsd-sockets:socket-close (conn-socket conn)))))))

(defun start-control-server (socket-path)
  "Bind and listen on SOCKET-PATH in non-blocking mode."
  (when (probe-file socket-path)
    (ignore-errors (delete-file socket-path)))
  (ensure-directories-exist socket-path)
  (let ((sock (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (setf (sb-bsd-sockets:non-blocking-mode sock) t)
    (sb-bsd-sockets:socket-bind sock socket-path)
    (sb-bsd-sockets:socket-listen sock 16)
    (record-log :info :socket
                (format nil "Control socket listening on ~A" socket-path)
                :data (list :path socket-path))
    (make-instance 'control-server
                   :socket-path socket-path
                   :listen-socket sock)))

(defun stop-control-server (server)
  (when server
    (dolist (c (control-server-clients server))
      (setf (conn-closed-p c) t)
      (ignore-errors (sb-bsd-sockets:socket-close (conn-socket c))))
    (setf (control-server-clients server) nil)
    (when (control-server-listen-socket server)
      (ignore-errors (sb-bsd-sockets:socket-close (control-server-listen-socket server)))
      (setf (control-server-listen-socket server) nil))
    (when (and (control-server-socket-path server)
               (probe-file (control-server-socket-path server)))
      (ignore-errors (delete-file (control-server-socket-path server))))))

(defun %accept-pending-clients (server)
  (let ((lsock (control-server-listen-socket server)))
    (when lsock
      (loop
        (let ((csock (handler-case (sb-bsd-sockets:socket-accept lsock)
                       (error () nil))))
          (unless csock (return))
          (setf (sb-bsd-sockets:non-blocking-mode csock) t)
          (push (make-instance 'control-client-conn :socket csock)
                (control-server-clients server)))))))

(defun %process-client-buffer (conn supervisor)
  (let ((buf (conn-buffer conn)))
    (loop
      (let ((nl-pos (position 10 buf)))
        (unless nl-pos (return))
        (let* ((line-octets (subseq buf 0 nl-pos))
               (rest-len (- (fill-pointer buf) (1+ nl-pos))))
          ;; Shift remaining bytes to front of buffer
          (when (> rest-len 0)
            (replace buf buf :start1 0 :start2 (1+ nl-pos) :end2 (fill-pointer buf)))
          (setf (fill-pointer buf) rest-len)
          ;; Parse and dispatch
          (let ((line-str (string-trim '(#\Space #\Tab #\Return)
                                       (sb-ext:octets-to-string line-octets
                                                                :external-format :utf-8))))
            (when (> (length line-str) 0)
              (let ((resp
                      (handler-case
                          (let ((req (%safe-parse-sexp-line line-str)))
                            (if (listp req)
                                (handle-control-request req
                                                        :supervisor supervisor
                                                        :client conn)
                                (%err-response nil :malformed-request
                                               "Request must be a plist")))
                        (error (c)
                          (%err-response nil :parse-error (princ-to-string c))))))
                (%send-sexp-to-conn conn resp)))))))))

(defun %poll-client-conn (server conn supervisor)
  (let ((scratch (control-server-recv-scratch server))
        (buf (conn-buffer conn)))
    (loop while (not (conn-closed-p conn)) do
      (handler-case
          (multiple-value-bind (data len)
              (sb-bsd-sockets:socket-receive (conn-socket conn) scratch (length scratch))
            (declare (ignore data))
            (cond
              ;; EAGAIN / nothing available right now
              ((null len)
               (return))
              ;; EOF
              ((zerop len)
               (setf (conn-closed-p conn) t)
               (ignore-errors (sb-bsd-sockets:socket-close (conn-socket conn)))
               (return))
              (t
               (when (> (+ (fill-pointer buf) len) *max-control-line-bytes*)
                 (%send-sexp-to-conn conn
                                     (%err-response nil :line-too-long
                                                    "Control request exceeded size limit"))
                 (setf (conn-closed-p conn) t)
                 (ignore-errors (sb-bsd-sockets:socket-close (conn-socket conn)))
                 (return))
               (dotimes (i len)
                 (vector-push-extend (aref scratch i) buf))
               (%process-client-buffer conn supervisor))))
        (error ()
          (setf (conn-closed-p conn) t)
          (ignore-errors (sb-bsd-sockets:socket-close (conn-socket conn)))
          (return))))))

(defmethod poll-control-server ((server control-server) supervisor)
  (%accept-pending-clients server)
  (dolist (conn (control-server-clients server))
    (unless (conn-closed-p conn)
      (%poll-client-conn server conn supervisor)))
  (setf (control-server-clients server)
        (remove-if #'conn-closed-p (control-server-clients server))))

(defmethod broadcast-control-event ((server control-server) event-plist)
  (let ((topic (getf event-plist :topic)))
    (dolist (conn (control-server-clients server))
      (when (and (not (conn-closed-p conn))
                 (member topic (conn-subscribed-topics conn)))
        (%send-sexp-to-conn conn event-plist)))))

;;; ---------------------------------------------------------------------------
;;; Blocking Client Helpers (for CLI tools, tests, and cl-lblm)
;;; ---------------------------------------------------------------------------

(defun connect-control-client (socket-path)
  "Connect to a cl-init Unix domain socket and return a connected socket."
  (let ((sock (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (sb-bsd-sockets:socket-connect sock socket-path)
    sock))

(defun close-control-client (sock)
  (when sock
    (ignore-errors (sb-bsd-sockets:socket-close sock))))

(defun write-control-message (sock form)
  (%send-octets-all sock (%serialize-sexp-line form)))

(defun read-control-message (sock &key (timeout-seconds 5.0))
  "Read one newline-delimited s-expression from SOCK (with optional timeout)."
  (let ((buf (make-array 256 :element-type '(unsigned-byte 8)
                         :adjustable t :fill-pointer 0))
        (byte-buf (make-array 1 :element-type '(unsigned-byte 8)))
        (deadline (when timeout-seconds (+ (%monotonic-seconds) timeout-seconds))))
    (setf (sb-bsd-sockets:non-blocking-mode sock) t)
    (loop
      (multiple-value-bind (_data len)
          (sb-bsd-sockets:socket-receive sock byte-buf 1)
        (declare (ignore _data))
        (cond
          ((null len)
           (when (and deadline (>= (%monotonic-seconds) deadline))
             (error "Timed out waiting for control response"))
           (sleep 0.005))
          ((zerop len)
           (error "Control socket closed before newline"))
          (t
           (let ((b (aref byte-buf 0)))
             (if (= b 10)
                 (let ((str (sb-ext:octets-to-string buf :external-format :utf-8)))
                   (return (%safe-parse-sexp-line str)))
                 (vector-push-extend b buf)))))))))

(defun control-call (socket-path request-plist &key (timeout-seconds 5.0))
  "Connect, send one REQUEST-PLIST, read the response, and close."
  (let ((sock (connect-control-client socket-path)))
    (unwind-protect
         (progn
           (write-control-message sock request-plist)
           (read-control-message sock :timeout-seconds timeout-seconds))
      (close-control-client sock))))
