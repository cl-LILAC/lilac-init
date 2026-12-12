(in-package #:cl-init)

;;; ---------------------------------------------------------------------------
;;; Isolated Linux NETLINK_KOBJECT_UEVENT Hotplug Monitor
;;;
;;; Narrow, self-contained interface:
;;;   open-uevent-monitor / uevent-monitor-fd / poll-uevent-monitor /
;;;   close-uevent-monitor / parse-uevent-packet
;;;
;;; Uses arch-independent POSIX fcntl(O_NONBLOCK/FD_CLOEXEC) and the standard
;;; 12-byte Linux sockaddr_nl layout (identical on x86_64, aarch64, and i686).
;;; ---------------------------------------------------------------------------

(defconstant +af-netlink+             16)
(defconstant +sock-dgram+             2)
(defconstant +netlink-kobject-uevent+ 15)
(defconstant +uevent-group-kernel+    1)
(defconstant +fd-cloexec+             1)
(defconstant +max-uevent-packet-bytes+ 8192)
(defconstant +max-uevent-properties+   64)

(sb-alien:define-alien-routine ("socket" %c-nl-socket) sb-alien:int
  (domain   sb-alien:int)
  (type     sb-alien:int)
  (protocol sb-alien:int))

(sb-alien:define-alien-routine ("bind" %c-nl-bind) sb-alien:int
  (fd      sb-alien:int)
  (addr    (* sb-alien:unsigned-char))
  (addrlen sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("recv" %c-nl-recv) sb-alien:long
  (fd    sb-alien:int)
  (buf   (* sb-alien:unsigned-char))
  (len   sb-alien:unsigned-long)
  (flags sb-alien:int))

(defclass uevent-monitor ()
  ((fd        :initarg :fd        :accessor %uevent-monitor-fd :initform nil)
   (recv-buf  :initarg :recv-buf  :reader   %uevent-recv-buf
              :initform (make-array +max-uevent-packet-bytes+
                                    :element-type '(unsigned-byte 8)))
   (count     :initarg :count     :accessor uevent-monitor-count :initform 0))
  (:documentation "Non-blocking Linux NETLINK_KOBJECT_UEVENT socket monitor."))

(defun uevent-monitor-fd (mon)
  (when mon (%uevent-monitor-fd mon)))

(defun %write-le-u16 (buf offset value)
  (setf (sb-alien:deref buf offset)       (logand value #xff)
        (sb-alien:deref buf (+ offset 1)) (logand (ash value -8) #xff)))

(defun %write-le-u32 (buf offset value)
  (setf (sb-alien:deref buf offset)       (logand value #xff)
        (sb-alien:deref buf (+ offset 1)) (logand (ash value -8) #xff)
        (sb-alien:deref buf (+ offset 2)) (logand (ash value -16) #xff)
        (sb-alien:deref buf (+ offset 3)) (logand (ash value -24) #xff)))

(defun open-uevent-monitor ()
  "Open and bind a non-blocking NETLINK_KOBJECT_UEVENT socket for kernel hotplug events.
Returns a UEVENT-MONITOR instance, or NIL if netlink is unavailable."
  (handler-case
      (let ((fd (%c-nl-socket +af-netlink+ +sock-dgram+ +netlink-kobject-uevent+)))
        (when (< fd 0)
          (record-log :warn :uevent
                      (format nil "socket(AF_NETLINK) failed: errno=~D" (%errno)))
          (return-from open-uevent-monitor nil))
        (let ((ok nil))
          (unwind-protect
               (progn
                 ;; Portable non-blocking + close-on-exec flags via sb-posix:fcntl
                 (let ((fl (sb-posix:fcntl fd sb-posix:f-getfl)))
                   (sb-posix:fcntl fd sb-posix:f-setfl (logior fl sb-posix:o-nonblock)))
                 (sb-posix:fcntl fd sb-posix:f-setfd +fd-cloexec+)
                 ;; struct sockaddr_nl { u16 nl_family; u16 nl_pad; u32 nl_pid; u32 nl_groups; }
                 (sb-alien:with-alien ((sa (sb-alien:array sb-alien:unsigned-char 12)))
                   (dotimes (i 12) (setf (sb-alien:deref sa i) 0))
                   (%write-le-u16 sa 0 +af-netlink+)
                   (%write-le-u32 sa 4 0) ; 0 => kernel assigns unique port ID
                   (%write-le-u32 sa 8 +uevent-group-kernel+)
                   (let ((rc (%c-nl-bind fd (sb-alien:cast sa (* sb-alien:unsigned-char)) 12)))
                     (unless (zerop rc)
                       (record-log :warn :uevent
                                   (format nil "bind(NETLINK_KOBJECT_UEVENT) failed: errno=~D" (%errno)))
                       (return-from open-uevent-monitor nil))))
                 (setf ok t)
                 (record-log :info :uevent
                             (format nil "Netlink kobject uevent monitor bound (fd=~D)" fd)
                             :data (list :fd fd))
                 (make-instance 'uevent-monitor :fd fd))
            (unless ok
              (ignore-errors (sb-posix:close fd))))))
    (error (c)
      (record-log :warn :uevent (format nil "Could not open uevent monitor: ~A" c))
      nil)))

(defun close-uevent-monitor (mon)
  (when (and mon (%uevent-monitor-fd mon))
    (ignore-errors (sb-posix:close (%uevent-monitor-fd mon)))
    (setf (%uevent-monitor-fd mon) nil)))

;;; ---------------------------------------------------------------------------
;;; Pure, Unit-Testable Kernel Uevent Packet Parser
;;; ---------------------------------------------------------------------------

(defun %keywordize-uevent-token (str)
  (when (and (stringp str) (> (length str) 0))
    (intern (string-upcase str) :keyword)))

(defun parse-uevent-packet (octets &optional (end (length octets)))
  "Parse a NUL-delimited Linux kernel uevent datagram into a structured plist:
  (:action :add :subsystem :block :devpath \"...\" :devname \"...\" :seqnum N :properties ((k . v) ...))"
  (let ((limit (min end (length octets) +max-uevent-packet-bytes+))
        (pos 0)
        (props '())
        (prop-count 0))
    (loop while (and (< pos limit) (< prop-count +max-uevent-properties+)) do
      (let* ((nul (or (position 0 octets :start pos :end limit) limit))
             (len (- nul pos)))
        (when (> len 0)
          (let* ((chunk (subseq octets pos nul))
                 (str (handler-case
                          (sb-ext:octets-to-string chunk :external-format :utf-8)
                        (error () nil)))
                 (eq-pos (and str (position #\= str))))
            (when (and eq-pos (> eq-pos 0))
              (push (cons (subseq str 0 eq-pos)
                          (subseq str (1+ eq-pos)))
                    props)
              (incf prop-count))))
        (setf pos (1+ nul))))
    (setf props (nreverse props))
    (when props
      (flet ((prop (k) (cdr (assoc k props :test #'string=))))
        (let ((seq-str (prop "SEQNUM")))
          (list :action     (%keywordize-uevent-token (prop "ACTION"))
                :subsystem  (%keywordize-uevent-token (prop "SUBSYSTEM"))
                :devpath    (prop "DEVPATH")
                :devname    (prop "DEVNAME")
                :devtype    (prop "DEVTYPE")
                :seqnum     (when seq-str (ignore-errors (parse-integer seq-str)))
                :properties props))))))

(defun poll-uevent-monitor (mon callback &key (max-events 32))
  "Drain up to MAX-EVENTS non-blocking uevent datagrams from MON and invoke CALLBACK on each plist.
Returns number of parsed events delivered."
  (let ((fd (uevent-monitor-fd mon))
        (delivered 0))
    (unless fd
      (return-from poll-uevent-monitor 0))
    (let ((buf (%uevent-recv-buf mon))
          (cap (length (%uevent-recv-buf mon))))
      (sb-sys:with-pinned-objects (buf)
        (let ((sap (sb-sys:vector-sap buf)))
          (dotimes (_ max-events)
            (let ((n (%c-nl-recv fd sap cap 0)))
              (cond
                ((> n 0)
                 (let ((ev (parse-uevent-packet buf n)))
                   (when ev
                     (incf delivered)
                     (incf (uevent-monitor-count mon))
                     (funcall callback ev))))
                (t
                 (let ((err (%errno)))
                   (unless (or (zerop n)
                               (eql err sb-posix:eagain)
                               (eql err sb-posix:ewouldblock)
                               (eql err sb-posix:eintr))
                     (record-log :warn :uevent
                                 (format nil "uevent recv error: errno=~D" err))))
                 (return))))))))
    delivered))
