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
(defparameter *max-control-outbound-bytes* (* 256 1024)
  "Maximum queued outbound bytes per non-blocking control connection before dropping.")

(defconstant +msg-dontwait+ #x40)
(defconstant +msg-nosignal+ #x4000)

;;; Linux SO_PEERCRED (<sys/socket.h>, portable across x86_64/aarch64/i686 Linux)
(defconstant +sol-socket+ 1)
(defconstant +so-peercred+ 17)
(defconstant +ucred-invalid-id+ #xffffffff)

(sb-alien:define-alien-type ucred
    (sb-alien:struct ucred
      (pid (sb-alien:signed 32))
      (uid (sb-alien:unsigned 32))
      (gid (sb-alien:unsigned 32))))

(sb-alien:define-alien-routine ("getsockopt" %c-getsockopt-ucred) sb-alien:int
  (fd      sb-alien:int)
  (level   sb-alien:int)
  (optname sb-alien:int)
  (optval  (* ucred))
  (optlen  (* (sb-alien:unsigned 32))))

(defun socket-peer-credentials (fd-or-socket)
  "Query Linux SO_PEERCRED on FD-OR-SOCKET (file descriptor or SB-BSD-SOCKETS:SOCKET).
Returns (VALUES pid uid gid) on success, or (VALUES NIL NIL NIL) on failure."
  (let ((fd (cond
              ((integerp fd-or-socket) fd-or-socket)
              ((typep fd-or-socket 'sb-bsd-sockets:socket)
               (ignore-errors (sb-bsd-sockets:socket-file-descriptor fd-or-socket)))
              (t nil))))
    (unless (and (integerp fd) (>= fd 0))
      (return-from socket-peer-credentials (values nil nil nil)))
    (handler-case
        (sb-alien:with-alien ((cred ucred)
                              (len (sb-alien:unsigned 32)
                                   (sb-alien:alien-size ucred :bytes)))
          (let ((rc (%c-getsockopt-ucred fd +sol-socket+ +so-peercred+
                                         (sb-alien:addr cred)
                                         (sb-alien:addr len))))
            (if (and (zerop rc)
                     (= len (sb-alien:alien-size ucred :bytes)))
                (let ((pid (sb-alien:slot cred 'pid))
                      (uid (sb-alien:slot cred 'uid))
                      (gid (sb-alien:slot cred 'gid)))
                  ;; On Linux, an unconnected AF_UNIX socket yields pid=0, uid/gid=(uint32)-1.
                  (if (or (= uid +ucred-invalid-id+)
                          (= gid +ucred-invalid-id+))
                      (values nil nil nil)
                      (values pid uid gid)))
                (values nil nil nil))))
      (error ()
        (values nil nil nil)))))

(sb-alien:define-alien-routine ("send" %c-send) sb-alien:long
  (fd    sb-alien:int)
  (buf   (* sb-alien:unsigned-char))
  (len   sb-alien:unsigned-long)
  (flags sb-alien:int))

(defclass control-client-conn ()
  ((socket            :initarg :socket            :reader   conn-socket)
   (peer-pid          :initarg :peer-pid          :reader   conn-peer-pid
                      :initform nil)
   (peer-uid          :initarg :peer-uid          :reader   conn-peer-uid
                      :initform nil)
   (peer-gid          :initarg :peer-gid          :reader   conn-peer-gid
                      :initform nil)
   (buffer            :initarg :buffer            :accessor conn-buffer
                      :initform (make-array 256 :element-type '(unsigned-byte 8)
                                            :adjustable t :fill-pointer 0))
   (out-queue-head    :initarg :out-queue-head    :accessor conn-out-queue-head
                      :initform nil)
   (out-queue-tail    :initarg :out-queue-tail    :accessor conn-out-queue-tail
                      :initform nil)
   (out-queued-bytes  :initarg :out-queued-bytes  :accessor conn-out-queued-bytes
                      :initform 0)
   (subscribed-topics :initarg :subscribed-topics :accessor conn-subscribed-topics
                      :initform nil)
   (closed-p          :initarg :closed-p          :accessor conn-closed-p
                      :initform nil)))

(defclass control-serial-conn ()
  ((path              :initarg :path              :reader   serial-conn-path)
   (fd                :initarg :fd                :reader   serial-conn-fd)
   (peer-pid          :initarg :peer-pid          :reader   conn-peer-pid
                      :initform nil)
   (peer-uid          :initarg :peer-uid          :reader   conn-peer-uid
                      :initform 0)
   (peer-gid          :initarg :peer-gid          :reader   conn-peer-gid
                      :initform 0)
   (buffer            :initarg :buffer            :accessor conn-buffer
                      :initform (make-array 256 :element-type '(unsigned-byte 8)
                                            :adjustable t :fill-pointer 0))
   (out-queue-head    :initarg :out-queue-head    :accessor conn-out-queue-head
                      :initform nil)
   (out-queue-tail    :initarg :out-queue-tail    :accessor conn-out-queue-tail
                      :initform nil)
   (out-queued-bytes  :initarg :out-queued-bytes  :accessor conn-out-queued-bytes
                      :initform 0)
   (subscribed-topics :initarg :subscribed-topics :accessor conn-subscribed-topics
                      :initform nil)
   (closed-p          :initarg :closed-p          :accessor conn-closed-p
                      :initform nil))
  (:documentation "Non-blocking serial/virtio-serial control channel."))

(defgeneric %conn-peer-credentials (conn)
  (:documentation "Return the peer credentials plist for CONN."))

(defmethod %conn-peer-credentials ((conn control-client-conn))
  (list :pid (conn-peer-pid conn)
        :uid (conn-peer-uid conn)
        :gid (conn-peer-gid conn)
        :transport :unix))

(defmethod %conn-peer-credentials ((conn control-serial-conn))
  (list :pid (conn-peer-pid conn)
        :uid (conn-peer-uid conn)
        :gid (conn-peer-gid conn)
        :transport :serial))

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

(defun %ensure-simple-octets (octets)
  (if (typep octets '(simple-array (unsigned-byte 8) (*)))
      octets
      (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun %append-octets (buf chunk len)
  "Append LEN bytes from CHUNK into adjustable fill-pointer vector BUF."
  (when (> len 0)
    (let* ((old-len (fill-pointer buf))
           (new-len (+ old-len len)))
      (when (> new-len (array-total-size buf))
        (adjust-array buf (max new-len (* 2 (array-total-size buf)))))
      (setf (fill-pointer buf) new-len)
      (replace buf chunk :start1 old-len :end1 new-len :start2 0 :end2 len)))
  buf)

(defun %conn-has-pending-output-p (conn)
  (not (null (conn-out-queue-head conn))))

(defun %conn-clear-outbound-queue (conn)
  (setf (conn-out-queue-head conn) nil
        (conn-out-queue-tail conn) nil
        (conn-out-queued-bytes conn) 0))

(defun %conn-enqueue-octets (conn octets &optional (start 0))
  "Append (OCTETS . START) to CONN's bounded outbound queue.
Returns T if queued, or NIL if queueing would exceed *MAX-CONTROL-OUTBOUND-BYTES*."
  (let ((remaining (- (length octets) start)))
    (cond
      ((<= remaining 0) t)
      ((> (+ (conn-out-queued-bytes conn) remaining) *max-control-outbound-bytes*)
       nil)
      (t
       (let ((node (list (cons octets start))))
         (if (conn-out-queue-tail conn)
             (setf (cdr (conn-out-queue-tail conn)) node
                   (conn-out-queue-tail conn) node)
             (setf (conn-out-queue-head conn) node
                   (conn-out-queue-tail conn) node))
         (incf (conn-out-queued-bytes conn) remaining)
         t)))))

(defun %close-client-conn (conn)
  (setf (conn-closed-p conn) t)
  (%conn-clear-outbound-queue conn)
  (ignore-errors (sb-bsd-sockets:socket-close (conn-socket conn))))

(defun %close-serial-conn (conn)
  (setf (conn-closed-p conn) t)
  (%conn-clear-outbound-queue conn)
  (ignore-errors (sb-posix:close (serial-conn-fd conn))))

(defun %try-write-socket-octets (fd octets start)
  "Attempt one non-blocking MSG_NOSIGNAL|MSG_DONTWAIT send(2) of OCTETS from START.
Returns (VALUES status bytes-written errno) where STATUS is :OK, :WOULD-BLOCK, or :ERROR."
  (let ((len (- (length octets) start)))
    (when (<= len 0)
      (return-from %try-write-socket-octets (values :ok 0 0)))
    (sb-sys:with-pinned-objects (octets)
      (let ((ptr (sb-alien:sap-alien (sb-sys:sap+ (sb-sys:vector-sap octets) start)
                                     (* sb-alien:unsigned-char))))
        (dotimes (_ 4 (values :would-block 0 sb-posix:eintr))
          (declare (ignorable _))
          (let ((n (%c-send fd ptr len (logior +msg-nosignal+ +msg-dontwait+))))
            (cond
              ((> n 0)
               (return (values :ok n 0)))
              ((zerop n)
               (return (values :error 0 0)))
              (t
               (let ((err (%errno)))
                 (cond
                   ((eql err sb-posix:eintr) nil)
                   ((or (eql err sb-posix:eagain)
                        (eql err sb-posix:ewouldblock))
                    (return (values :would-block 0 err)))
                   (t
                    (return (values :error 0 err)))))))))))))

(defun %try-write-fd-octets (fd octets start)
  "Attempt one non-blocking write(2) of OCTETS from START onto raw FD.
Returns (VALUES status bytes-written errno) where STATUS is :OK, :WOULD-BLOCK, or :ERROR."
  (let ((len (- (length octets) start)))
    (when (<= len 0)
      (return-from %try-write-fd-octets (values :ok 0 0)))
    (sb-sys:with-pinned-objects (octets)
      (let ((ptr (sb-alien:sap-alien (sb-sys:sap+ (sb-sys:vector-sap octets) start)
                                     (* sb-alien:unsigned-char))))
        (dotimes (_ 4 (values :would-block 0 sb-posix:eintr))
          (declare (ignorable _))
          (let ((n (%c-raw-write fd ptr len)))
            (cond
              ((> n 0)
               (return (values :ok n 0)))
              ((zerop n)
               (return (values :error 0 0)))
              (t
               (let ((err (%errno)))
                 (cond
                   ((eql err sb-posix:eintr) nil)
                   ((or (eql err sb-posix:eagain)
                        (eql err sb-posix:ewouldblock))
                    (return (values :would-block 0 err)))
                   (t
                    (return (values :error 0 err)))))))))))))

(defun %send-octets-all (sock octets)
  "Client-side helper: write all OCTETS to SOCK, waiting via poll(2) on EAGAIN."
  (let* ((simple (%ensure-simple-octets octets))
         (fd (sb-bsd-sockets:socket-file-descriptor sock))
         (total (length simple))
         (sent 0))
    (loop while (< sent total) do
      (multiple-value-bind (status n err)
          (%try-write-socket-octets fd simple sent)
        (ecase status
          (:ok
           (incf sent n))
          (:would-block
           (poll-fds nil 50 :write-fds (list fd)))
          (:error
           (error "Failed socket write on fd ~D (errno=~D)" fd err)))))))

(defgeneric %flush-conn-outbound (conn)
  (:documentation "Flush queued outbound octets on CONN without blocking."))

(defmethod %flush-conn-outbound ((conn control-client-conn))
  (unless (or (conn-closed-p conn) (null (conn-out-queue-head conn)))
    (let ((fd (ignore-errors (sb-bsd-sockets:socket-file-descriptor (conn-socket conn)))))
      (unless (and (integerp fd) (>= fd 0))
        (%close-client-conn conn)
        (return-from %flush-conn-outbound nil))
      (loop while (and (not (conn-closed-p conn))
                       (conn-out-queue-head conn))
            do (let* ((head (conn-out-queue-head conn))
                      (entry (car head))
                      (octets (car entry))
                      (offset (cdr entry))
                      (total (length octets)))
                 (multiple-value-bind (status n _err)
                     (%try-write-socket-octets fd octets offset)
                   (declare (ignore _err))
                   (ecase status
                     (:ok
                      (decf (conn-out-queued-bytes conn) n)
                      (incf offset n)
                      (if (>= offset total)
                          (let ((next (cdr head)))
                            (setf (conn-out-queue-head conn) next)
                            (unless next
                              (setf (conn-out-queue-tail conn) nil)))
                          (setf (cdr entry) offset)))
                     (:would-block
                      (return nil))
                     (:error
                      (%close-client-conn conn)
                      (return nil)))))))))

(defmethod %flush-conn-outbound ((conn control-serial-conn))
  (unless (or (conn-closed-p conn) (null (conn-out-queue-head conn)))
    (let ((fd (serial-conn-fd conn)))
      (loop while (and (not (conn-closed-p conn))
                       (conn-out-queue-head conn))
            do (let* ((head (conn-out-queue-head conn))
                      (entry (car head))
                      (octets (car entry))
                      (offset (cdr entry))
                      (total (length octets)))
                 (multiple-value-bind (status n err)
                     (%try-write-fd-octets fd octets offset)
                   (ecase status
                     (:ok
                      (decf (conn-out-queued-bytes conn) n)
                      (incf offset n)
                      (if (>= offset total)
                          (let ((next (cdr head)))
                            (setf (conn-out-queue-head conn) next)
                            (unless next
                              (setf (conn-out-queue-tail conn) nil)))
                          (setf (cdr entry) offset)))
                     (:would-block
                      (return nil))
                     (:error
                      (if (member err (list sb-posix:ebadf sb-posix:enodev sb-posix:eio))
                          (%close-serial-conn conn)
                          ;; Transient disconnect on virtio-serial/serial: drop stale queue, keep fd
                          (%conn-clear-outbound-queue conn))
                      (return nil)))))))))

(defgeneric %send-octets-to-conn (conn octets)
  (:documentation "Send pre-serialized OCTETS to CONN without ever blocking or sleeping."))

(defmethod %send-octets-to-conn ((conn control-client-conn) octets)
  (unless (conn-closed-p conn)
    (let* ((simple (%ensure-simple-octets octets))
           (total (length simple)))
      (when (%conn-has-pending-output-p conn)
        (%flush-conn-outbound conn))
      (when (conn-closed-p conn)
        (return-from %send-octets-to-conn nil))
      (if (%conn-has-pending-output-p conn)
          (unless (%conn-enqueue-octets conn simple 0)
            (%close-client-conn conn))
          (let ((fd (ignore-errors (sb-bsd-sockets:socket-file-descriptor (conn-socket conn))))
                (offset 0))
            (unless (and (integerp fd) (>= fd 0))
              (%close-client-conn conn)
              (return-from %send-octets-to-conn nil))
            (loop while (< offset total) do
              (multiple-value-bind (status n _err)
                  (%try-write-socket-octets fd simple offset)
                (declare (ignore _err))
                (ecase status
                  (:ok
                   (incf offset n))
                  (:would-block
                   (unless (%conn-enqueue-octets conn simple offset)
                     (%close-client-conn conn))
                   (return))
                  (:error
                   (%close-client-conn conn)
                   (return))))))))))

(defmethod %send-octets-to-conn ((conn control-serial-conn) octets)
  (unless (conn-closed-p conn)
    (let* ((simple (%ensure-simple-octets octets))
           (total (length simple)))
      (when (%conn-has-pending-output-p conn)
        (%flush-conn-outbound conn))
      (when (conn-closed-p conn)
        (return-from %send-octets-to-conn nil))
      (if (%conn-has-pending-output-p conn)
          ;; Bounded queue on serial port: if full (no reader), drop frame without tearing down port
          (%conn-enqueue-octets conn simple 0)
          (let ((fd (serial-conn-fd conn))
                (offset 0))
            (loop while (< offset total) do
              (multiple-value-bind (status n err)
                  (%try-write-fd-octets fd simple offset)
                (ecase status
                  (:ok
                   (incf offset n))
                  (:would-block
                   (%conn-enqueue-octets conn simple offset)
                   (return))
                  (:error
                   (when (member err (list sb-posix:ebadf sb-posix:enodev sb-posix:eio))
                     (%close-serial-conn conn))
                   (return))))))))))

(defun %send-sexp-to-conn (conn form)
  (unless (conn-closed-p conn)
    (%send-octets-to-conn conn (%serialize-sexp-line form))))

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
                                   :fd fd
                                   :peer-pid nil
                                   :peer-uid 0
                                   :peer-gid 0)))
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
  "Bind and listen on SOCKET-PATH in non-blocking mode.
When running as PID 1, sets socket permissions to #o666 so unprivileged local
clients can perform read-only inspection while SO_PEERCRED gates mutations.
When running as non-PID-1, restricts socket permissions to #o600 (owner-only)."
  (when (probe-file socket-path)
    (ignore-errors (delete-file socket-path)))
  (ensure-directories-exist socket-path)
  (let ((sock (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (setf (sb-bsd-sockets:non-blocking-mode sock) t)
    (sb-bsd-sockets:socket-bind sock socket-path)
    (sb-posix:chmod socket-path (if (= (sb-posix:getpid) 1) #o666 #o600))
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
      (%close-client-conn c))
    (setf (control-server-clients server) nil)
    (dolist (sc (control-server-serial-conns server))
      (%close-serial-conn sc))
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

(defmethod control-server-write-poll-fds ((server control-server))
  (let ((fds '()))
    (dolist (c (control-server-clients server))
      (when (and (not (conn-closed-p c))
                 (%conn-has-pending-output-p c))
        (let ((fd (ignore-errors (sb-bsd-sockets:socket-file-descriptor (conn-socket c)))))
          (when (and (integerp fd) (>= fd 0))
            (push fd fds)))))
    (dolist (sc (control-server-serial-conns server))
      (when (and (not (conn-closed-p sc))
                 (%conn-has-pending-output-p sc))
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
                  (%try-write-socket-octets
                   (sb-bsd-sockets:socket-file-descriptor csock)
                   (%serialize-sexp-line
                    (%err-response nil :too-many-clients
                                   "Control server client limit reached"))
                   0))
                (ignore-errors (sb-bsd-sockets:socket-close csock)))
              (multiple-value-bind (pid uid gid) (socket-peer-credentials csock)
                (push (make-instance 'control-client-conn
                                     :socket csock
                                     :peer-pid pid
                                     :peer-uid uid
                                     :peer-gid gid)
                      (control-server-clients server)))))))))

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
                                (let ((*current-peer-credentials* (%conn-peer-credentials conn)))
                                  (handle-control-request req
                                                          :supervisor supervisor
                                                          :client conn))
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
               (%close-client-conn conn)
               (return))
              (t
               (when (> (+ (fill-pointer buf) len) *max-control-line-bytes*)
                 (%send-sexp-to-conn conn
                                     (%err-response nil :line-too-long
                                                    "Control request exceeded size limit"))
                 (%close-client-conn conn)
                 (return))
               (%append-octets buf scratch len)
               (%process-client-buffer conn supervisor))))
        (error ()
          (%close-client-conn conn)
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
                   (%append-octets buf scratch len)
                   (%process-client-buffer conn supervisor))))
            (sb-posix:syscall-error (e)
              (let ((errno (sb-posix:syscall-errno e)))
                (cond
                  ((or (eql errno sb-posix:eagain)
                       (eql errno sb-posix:ewouldblock)
                       (eql errno sb-posix:eintr))
                   (return))
                  (t
                   (%close-serial-conn conn)
                   (return)))))
            (error ()
              (return))))))))

(defmethod poll-control-server ((server control-server) supervisor)
  (%accept-pending-clients server)
  (dolist (conn (control-server-clients server))
    (unless (conn-closed-p conn)
      (%flush-conn-outbound conn))
    (unless (conn-closed-p conn)
      (%poll-client-conn server conn supervisor)))
  (setf (control-server-clients server)
        (remove-if #'conn-closed-p (control-server-clients server)))
  (dolist (sc (control-server-serial-conns server))
    (unless (conn-closed-p sc)
      (%flush-conn-outbound sc))
    (unless (conn-closed-p sc)
      (%poll-serial-conn server sc supervisor)))
  (setf (control-server-serial-conns server)
        (remove-if #'conn-closed-p (control-server-serial-conns server))))

(defmethod broadcast-control-event ((server control-server) event-plist)
  (let ((topic (getf event-plist :topic))
        (octets nil))
    (flet ((encoded ()
             (or octets
                 (setf octets (%serialize-sexp-line event-plist)))))
      (dolist (conn (control-server-clients server))
        (when (and (not (conn-closed-p conn))
                   (member topic (conn-subscribed-topics conn)))
          (%send-octets-to-conn conn (encoded))))
      (dolist (sc (control-server-serial-conns server))
        (when (and (not (conn-closed-p sc))
                   (member topic (conn-subscribed-topics sc)))
          (%send-octets-to-conn sc (encoded)))))))

;;; ---------------------------------------------------------------------------
;;; Blocking Client Helpers (for CLI tools, tests, QEMU host harness, and cl-lblm)
;;; ---------------------------------------------------------------------------

(defvar *client-read-buffers*
  (make-hash-table :test #'eq :weakness :key :synchronized t)
  "Per-socket unread byte buffers preserving trailing bytes across chunked READ-CONTROL-MESSAGE calls.")

(defun %client-read-buffer (sock)
  (or (gethash sock *client-read-buffers*)
      (setf (gethash sock *client-read-buffers*)
            (make-array 4096 :element-type '(unsigned-byte 8)
                        :adjustable t :fill-pointer 0))))

(defun %extract-buffered-sexp-line (buf)
  "If BUF contains a newline byte (10), consume and return (VALUES sexp T); else (VALUES NIL NIL)."
  (let ((nl-pos (position 10 buf)))
    (if nl-pos
        (let* ((line-octets (subseq buf 0 nl-pos))
               (rest-len (- (fill-pointer buf) (1+ nl-pos))))
          (when (> rest-len 0)
            (replace buf buf :start1 0 :start2 (1+ nl-pos) :end2 (fill-pointer buf)))
          (setf (fill-pointer buf) rest-len)
          (values (%safe-parse-sexp-line
                   (sb-ext:octets-to-string line-octets :external-format :utf-8))
                  t))
        (values nil nil))))

(defun connect-control-client (socket-path)
  "Connect to a cl-init Unix domain socket (or QEMU serial chardev socket)."
  (let ((sock (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (sb-bsd-sockets:socket-connect sock socket-path)
    sock))

(defun close-control-client (sock)
  (when sock
    (remhash sock *client-read-buffers*)
    (ignore-errors (sb-bsd-sockets:socket-close sock))))

(defun write-control-message (sock form)
  (%send-octets-all sock (%serialize-sexp-line form)))

(defun read-control-message (sock &key (timeout-seconds 5.0))
  "Read one newline-delimited s-expression from SOCK using 4 KiB chunked reads and poll(2)."
  (let ((buf (%client-read-buffer sock))
        (chunk (make-array 4096 :element-type '(unsigned-byte 8)))
        (deadline (when timeout-seconds (+ (%monotonic-seconds) timeout-seconds))))
    (setf (sb-bsd-sockets:non-blocking-mode sock) t)
    (loop
      (multiple-value-bind (form found-p) (%extract-buffered-sexp-line buf)
        (when found-p
          (return form)))
      (multiple-value-bind (_data len)
          (sb-bsd-sockets:socket-receive sock chunk (length chunk))
        (declare (ignore _data))
        (cond
          ((null len)
           (let ((now (%monotonic-seconds)))
             (when (and deadline (>= now deadline))
               (error "Timed out waiting for control response"))
             (let* ((fd (sb-bsd-sockets:socket-file-descriptor sock))
                    (wait-ms (if deadline
                                 (max 1 (min 100 (ceiling (* 1000.0d0 (- deadline now)))))
                                 100)))
               (poll-fds (list fd) wait-ms))))
          ((zerop len)
           (error "Control socket closed before newline"))
          (t
           (%append-octets buf chunk len)))))))

(defun control-call (socket-path request-plist &key (timeout-seconds 5.0))
  "Connect, send one REQUEST-PLIST, read the response, and close."
  (let ((sock (connect-control-client socket-path)))
    (unwind-protect
         (progn
           (write-control-message sock request-plist)
           (read-control-message sock :timeout-seconds timeout-seconds))
      (close-control-client sock))))
