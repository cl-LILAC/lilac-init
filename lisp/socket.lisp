(in-package #:cl-init)

;;; ---------------------------------------------------------------------------
;;; Non-blocking Unix Domain Socket + Serial Control Server & Client
;;;
;;; Speaks the exact same newline-delimited s-expression protocol over:
;;;   1. /run/cl-init/control.sock (Unix domain stream socket)
;;;   2. Optional serial / virtio-serial character devices (e.g. /dev/ttyS1 or
;;;      /dev/virtio-ports/org.lilac.control) for headless QEMU & hardware ops.
;;; ---------------------------------------------------------------------------

(defparameter *default-control-socket-path* "/run/cl-init/control.sock")
(defparameter *max-control-line-bytes* 65536)
(defparameter *max-control-clients* 64)

(defclass control-client-conn ()
  ((socket            :initarg :socket            :reader   conn-socket)
   (buffer            :initarg :buffer            :accessor conn-buffer
                      :initform (make-array 256 :element-type '(unsigned-byte 8)
                                            :adjustable t :fill-pointer 0))
   (subscribed-topics :initarg :subscribed-topics :accessor conn-subscribed-topics
                      :initform nil)
   (closed-p          :initarg :closed-p          :accessor conn-closed-p
                      :initform nil)))

(defclass control-serial-conn ()
  ((path              :initarg :path              :reader   serial-conn-path)
   (fd                :initarg :fd                :reader   serial-conn-fd)
   (buffer            :initarg :buffer            :accessor conn-buffer
                      :initform (make-array 256 :element-type '(unsigned-byte 8)
                                            :adjustable t :fill-pointer 0))
   (subscribed-topics :initarg :subscribed-topics :accessor conn-subscribed-topics
                      :initform nil)
   (closed-p          :initarg :closed-p          :accessor conn-closed-p
                      :initform nil))
  (:documentation "Non-blocking serial/virtio-serial control channel."))

(defclass control-server ()
  ((socket-path    :initarg :socket-path    :reader   control-server-socket-path)
   (listen-socket  :initarg :listen-socket  :accessor control-server-listen-socket :initform nil)
   (clients        :initarg :clients        :accessor control-server-clients       :initform nil)
   (serial-conns   :initarg :serial-conns   :accessor control-server-serial-conns  :initform nil)
   (recv-scratch   :initarg :recv-scratch   :reader   control-server-recv-scratch
                   :initform (make-array 4096 :element-type '(unsigned-byte 8))))
  (:documentation "Non-blocking Unix domain socket + serial server for the cl-init s-expr protocol."))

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

(defun %send-octets-fd (fd octets)
  "Write OCTETS to raw non-blocking FD with bounded EAGAIN retries so PID 1 never hangs."
  (let* ((simple (if (typep octets '(simple-array (unsigned-byte 8) (*)))
                     octets
                     (coerce octets '(simple-array (unsigned-byte 8) (*)))))
         (total (length simple))
         (sent 0)
         (retries 0))
    (sb-sys:with-pinned-objects (simple)
      (let ((base-sap (sb-sys:vector-sap simple)))
        (loop while (< sent total) do
          (handler-case
              (let ((n (sb-posix:write fd (sb-sys:sap+ base-sap sent) (- total sent))))
                (unless (and n (> n 0))
                  (error "Short write on serial fd ~D" fd))
                (incf sent n)
                (setf retries 0))
            (sb-posix:syscall-error (e)
              (let ((errno (sb-posix:syscall-errno e)))
                (if (and (or (eql errno sb-posix:eagain)
                             (eql errno sb-posix:ewouldblock)
                             (eql errno sb-posix:eintr))
                         (< retries 20))
                    (progn
                      (incf retries)
                      (sleep 0.002))
                    (error e))))))))))

(defgeneric %send-sexp-to-conn (conn form))

(defmethod %send-sexp-to-conn ((conn control-client-conn) form)
  (unless (conn-closed-p conn)
    (handler-case
        (%send-octets-all (conn-socket conn) (%serialize-sexp-line form))
      (error ()
        (setf (conn-closed-p conn) t)
        (ignore-errors (sb-bsd-sockets:socket-close (conn-socket conn)))))))

(defmethod %send-sexp-to-conn ((conn control-serial-conn) form)
  (unless (conn-closed-p conn)
    (handler-case
        (%send-octets-fd (serial-conn-fd conn) (%serialize-sexp-line form))
      (sb-posix:syscall-error (e)
        (let ((errno (sb-posix:syscall-errno e)))
          ;; Only drop serial device on fatal descriptor/device errors; transient EAGAIN/EPIPE
          ;; simply drops this frame without wedging PID 1 or tearing down the serial port.
          (when (member errno (list sb-posix:ebadf sb-posix:enodev sb-posix:eio))
            (setf (conn-closed-p conn) t)
            (ignore-errors (sb-posix:close (serial-conn-fd conn))))))
      (error () nil))))

;;; ---------------------------------------------------------------------------
;;; Raw Termios Helper (for /dev/ttyS1, /dev/ttyUSB0, PTYs; ignored on non-TTYs)
;;; ---------------------------------------------------------------------------

(defun %configure-raw-serial-tty (fd)
  "Put FD into raw non-echoing 8N1 mode if it is a TTY. Silently no-ops on non-TTYs (e.g. virtio-serial)."
  (handler-case
      (let ((tio (sb-posix:tcgetattr fd)))
        (setf (sb-posix:termios-iflag tio)
              (logand (sb-posix:termios-iflag tio)
                      (lognot (logior sb-posix:icrnl sb-posix:ixon)))
              (sb-posix:termios-oflag tio)
              (logand (sb-posix:termios-oflag tio)
                      (lognot sb-posix:opost))
              (sb-posix:termios-lflag tio)
              (logand (sb-posix:termios-lflag tio)
                      (lognot (logior sb-posix:echo sb-posix:echoe sb-posix:echok
                                      sb-posix:echonl sb-posix:icanon sb-posix:isig))))
        (sb-posix:tcsetattr fd sb-posix:tcsanow tio)
        t)
    (sb-posix:syscall-error () nil)))

(defun attach-control-serial (server device-path)
  "Open DEVICE-PATH non-blocking (raw mode if TTY) and attach it to SERVER.
Returns the CONTROL-SERIAL-CONN or NIL if unavailable."
  (handler-case
      (let ((fd (sb-posix:open device-path
                               (logior sb-posix:o-rdwr
                                       sb-posix:o-nonblock
                                       sb-posix:o-noctty))))
        (%configure-raw-serial-tty fd)
        (let ((conn (make-instance 'control-serial-conn
                                   :path device-path
                                   :fd fd)))
          (push conn (control-server-serial-conns server))
          (record-log :info :socket
                      (format nil "Serial control channel attached on ~A (fd=~D)" device-path fd)
                      :data (list :path device-path :fd fd))
          conn))
    (error (c)
      (record-log :warn :socket
                  (format nil "Could not attach serial control device ~A: ~A" device-path c)
                  :data (list :path device-path))
      nil)))

;;; ---------------------------------------------------------------------------
;;; Server lifecycle
;;; ---------------------------------------------------------------------------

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
    (dolist (sc (control-server-serial-conns server))
      (setf (conn-closed-p sc) t)
      (ignore-errors (sb-posix:close (serial-conn-fd sc))))
    (setf (control-server-serial-conns server) nil)
    (when (control-server-listen-socket server)
      (ignore-errors (sb-bsd-sockets:socket-close (control-server-listen-socket server)))
      (setf (control-server-listen-socket server) nil))
    (when (and (control-server-socket-path server)
               (probe-file (control-server-socket-path server)))
      (ignore-errors (delete-file (control-server-socket-path server))))))

(defmethod control-server-poll-fds ((server control-server))
  (let ((fds '()))
    (when (control-server-listen-socket server)
      (let ((fd (ignore-errors
                  (sb-bsd-sockets:socket-file-descriptor (control-server-listen-socket server)))))
        (when (and (integerp fd) (>= fd 0))
          (push fd fds))))
    (dolist (c (control-server-clients server))
      (unless (conn-closed-p c)
        (let ((fd (ignore-errors (sb-bsd-sockets:socket-file-descriptor (conn-socket c)))))
          (when (and (integerp fd) (>= fd 0))
            (push fd fds)))))
    (dolist (sc (control-server-serial-conns server))
      (unless (conn-closed-p sc)
        (push (serial-conn-fd sc) fds)))
    fds))

(defun %accept-pending-clients (server)
  (let ((lsock (control-server-listen-socket server)))
    (when lsock
      (loop
        (let ((csock (handler-case (sb-bsd-sockets:socket-accept lsock)
                       (error () nil))))
          (unless csock (return))
          (setf (sb-bsd-sockets:non-blocking-mode csock) t)
          (if (>= (length (control-server-clients server)) *max-control-clients*)
              (progn
                (ignore-errors
                  (%send-octets-all csock
                                    (%serialize-sexp-line
                                     (%err-response nil :too-many-clients
                                                    "Control server client limit reached"))))
                (ignore-errors (sb-bsd-sockets:socket-close csock)))
              (push (make-instance 'control-client-conn :socket csock)
                    (control-server-clients server))))))))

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

(defun %poll-serial-conn (server conn supervisor)
  (let ((scratch (control-server-recv-scratch server))
        (buf (conn-buffer conn))
        (fd (serial-conn-fd conn)))
    (sb-sys:with-pinned-objects (scratch)
      (let ((sap (sb-sys:vector-sap scratch))
            (cap (length scratch)))
        (loop while (not (conn-closed-p conn)) do
          (handler-case
              (let ((len (sb-posix:read fd sap cap)))
                (cond
                  ;; 0 bytes on serial/virtio-serial means host currently disconnected; keep open
                  ((or (null len) (zerop len))
                   (return))
                  (t
                   (when (> (+ (fill-pointer buf) len) *max-control-line-bytes*)
                     (setf (fill-pointer buf) 0)
                     (%send-sexp-to-conn conn
                                         (%err-response nil :line-too-long
                                                        "Control request exceeded size limit"))
                     (return))
                   (dotimes (i len)
                     (vector-push-extend (aref scratch i) buf))
                   (%process-client-buffer conn supervisor))))
            (sb-posix:syscall-error (e)
              (let ((errno (sb-posix:syscall-errno e)))
                (cond
                  ((or (eql errno sb-posix:eagain)
                       (eql errno sb-posix:ewouldblock)
                       (eql errno sb-posix:eintr))
                   (return))
                  (t
                   (setf (conn-closed-p conn) t)
                   (ignore-errors (sb-posix:close fd))
                   (return)))))
            (error ()
              (return))))))))

(defmethod poll-control-server ((server control-server) supervisor)
  (%accept-pending-clients server)
  (dolist (conn (control-server-clients server))
    (unless (conn-closed-p conn)
      (%poll-client-conn server conn supervisor)))
  (setf (control-server-clients server)
        (remove-if #'conn-closed-p (control-server-clients server)))
  (dolist (sc (control-server-serial-conns server))
    (unless (conn-closed-p sc)
      (%poll-serial-conn server sc supervisor)))
  (setf (control-server-serial-conns server)
        (remove-if #'conn-closed-p (control-server-serial-conns server))))

(defmethod broadcast-control-event ((server control-server) event-plist)
  (let ((topic (getf event-plist :topic)))
    (dolist (conn (control-server-clients server))
      (when (and (not (conn-closed-p conn))
                 (member topic (conn-subscribed-topics conn)))
        (%send-sexp-to-conn conn event-plist)))
    (dolist (sc (control-server-serial-conns server))
      (when (and (not (conn-closed-p sc))
                 (member topic (conn-subscribed-topics sc)))
        (%send-sexp-to-conn sc event-plist)))))

;;; ---------------------------------------------------------------------------
;;; Blocking Client Helpers (for CLI tools, tests, QEMU host harness, and cl-lblm)
;;; ---------------------------------------------------------------------------

(defun connect-control-client (socket-path)
  "Connect to a cl-init Unix domain socket (or QEMU serial chardev socket)."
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
