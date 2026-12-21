(in-package #:cl-init)

;;; ---------------------------------------------------------------------------
;;; Portable Linux PID 1 Syscalls, Poll, Orphan Reaping, and cgroup2 Helpers
;;;
;;; Uses standard glibc signatures via SB-ALIEN so the same binary source works
;;; cleanly across x86_64, aarch64 (MNT Reform), and i686 (older Eee PCs).
;;; ---------------------------------------------------------------------------

;;; Mount flags (<sys/mount.h> — architecture-independent on Linux)
(defconstant +ms-rdonly+     1)
(defconstant +ms-nosuid+     2)
(defconstant +ms-nodev+      4)
(defconstant +ms-noexec+     8)
(defconstant +ms-remount+    32)
(defconstant +ms-noatime+    1024)
(defconstant +ms-nodiratime+ 2048)
(defconstant +ms-bind+       4096)
(defconstant +ms-move+       8192)
(defconstant +ms-relatime+   2097152)

;;; umount2 flags
(defconstant +mnt-force+  1)
(defconstant +mnt-detach+ 2)

;;; reboot(2) commands (<sys/reboot.h> — architecture-independent on Linux)
(defconstant +rb-disable-cad+ #x00000000)
(defconstant +rb-autoboot+    #x01234567)
(defconstant +rb-power-off+   #x4321fedc)
(defconstant +rb-enable-cad+  #x89abcdef)
(defconstant +rb-halt-system+ #xcdef0123)

;;; waitid(2) constants (<sys/wait.h>)
(defconstant +p-all+    0)
(defconstant +wexited+  4)
(defconstant +wnohang+  1)
(defconstant +wnowait+  #x01000000)

;;; poll(2) constants (<poll.h>)
(defconstant +pollin+   1)
(defconstant +pollout+  4)
(defconstant +pollerr+  8)
(defconstant +pollhup+  16)
(defconstant +pollnval+ 32)
(defconstant +fd-cloexec+ 1)

;;; Loopback ioctl constants (<linux/sockios.h>, <net/if.h>)
(defconstant +siocgifflags+ #x8913)
(defconstant +siocsifflags+ #x8914)
(defconstant +iff-up+       1)

;;; Foreign C definitions (resolved against standard libc.so.6)
(sb-alien:define-alien-routine ("mount" %c-mount) sb-alien:int
  (source     sb-alien:c-string)
  (target     sb-alien:c-string)
  (filesystem sb-alien:c-string)
  (flags      sb-alien:unsigned-long)
  (data       sb-alien:c-string))

(sb-alien:define-alien-routine ("umount2" %c-umount2) sb-alien:int
  (target sb-alien:c-string)
  (flags  sb-alien:int))

(sb-alien:define-alien-routine ("sync" %c-sync) sb-alien:void)

(sb-alien:define-alien-routine ("reboot" %c-reboot) sb-alien:int
  (cmd sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("sethostname" %c-sethostname) sb-alien:int
  (name sb-alien:c-string)
  (len  sb-alien:unsigned-long))

(sb-alien:define-alien-routine ("waitid" %c-waitid) sb-alien:int
  (idtype  sb-alien:int)
  (id      sb-alien:unsigned-int)
  (infop   sb-sys:system-area-pointer)
  (options sb-alien:int))

(sb-alien:define-alien-routine ("poll" %c-poll) sb-alien:int
  (fds        sb-sys:system-area-pointer)
  (nfds       sb-alien:unsigned-long)
  (timeout-ms sb-alien:int))

(sb-alien:define-alien-routine ("ioctl" %c-ioctl-ptr) sb-alien:int
  (fd      sb-alien:int)
  (request sb-alien:unsigned-long)
  (argp    (* sb-alien:unsigned-char)))

(sb-alien:define-alien-routine ("mkfifo" %c-mkfifo) sb-alien:int
  (path sb-alien:c-string)
  (mode sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("write" %c-raw-write) sb-alien:long
  (fd    sb-alien:int)
  (buf   (* sb-alien:unsigned-char))
  (count sb-alien:unsigned-long))

(sb-alien:define-alien-routine ("read" %c-raw-read) sb-alien:long
  (fd    sb-alien:int)
  (buf   (* sb-alien:unsigned-char))
  (count sb-alien:unsigned-long))

(defun make-named-fifo (path &optional (mode #o600))
  "Create a POSIX named FIFO at PATH with permissions MODE. Returns PATH on success."
  (when (probe-file path)
    (ignore-errors (delete-file path)))
  (ensure-directories-exist path)
  (let ((rc (%c-mkfifo path mode)))
    (unless (zerop rc)
      (error "mkfifo(~A) failed: errno=~D" path (%errno)))
    path))

(defun %errno ()
  (sb-alien:get-errno))

(defun %mkdir-p (path &optional (mode #o755))
  "Create PATH and any missing parent directories without failing if they exist."
  (let ((clean (string-right-trim "/" path)))
    (when (> (length clean) 0)
      (let ((slash (position #\/ clean :from-end t)))
        (when (and slash (> slash 0))
          (%mkdir-p (subseq clean 0 slash) mode)))
      (handler-case
          (sb-posix:mkdir clean mode)
        (sb-posix:syscall-error (e)
          (unless (eql (sb-posix:syscall-errno e) sb-posix:eexist)
            (error e)))))))

;;; ---------------------------------------------------------------------------
;;; /proc/cmdline and /proc/mounts parsing (pure & unit-testable)
;;; ---------------------------------------------------------------------------

(defun parse-kernel-cmdline (cmdline-string)
  "Parse a Linux /proc/cmdline string into an alist of (KEY . VALUE).
Bare tokens map to (TOKEN . T); KEY=VALUE tokens map to (KEY . VALUE)."
  (let ((result '())
        (len (length cmdline-string))
        (i 0))
    (loop while (< i len) do
      (loop while (and (< i len)
                       (member (char cmdline-string i)
                               '(#\Space #\Tab #\Newline #\Return)))
            do (incf i))
      (when (< i len)
        (let ((start i))
          (loop while (and (< i len)
                           (not (member (char cmdline-string i)
                                        '(#\Space #\Tab #\Newline #\Return))))
                do (incf i))
          (let* ((tok (subseq cmdline-string start i))
                 (eq-pos (position #\= tok)))
            (if eq-pos
                (push (cons (subseq tok 0 eq-pos)
                            (subseq tok (1+ eq-pos)))
                      result)
                (push (cons tok t) result))))))
    (nreverse result)))

(defun read-kernel-cmdline (&optional (path "/proc/cmdline"))
  "Read and parse /proc/cmdline, returning NIL if unavailable."
  (handler-case
      (with-open-file (in path :direction :input)
        (parse-kernel-cmdline (or (read-line in nil "") "")))
    (error () nil)))

(defun cmdline-value (cmdline key &optional default)
  "Look up KEY in parsed CMDLINE alist (last occurrence wins, matching Linux)."
  (let ((found default))
    (dolist (pair cmdline found)
      (when (string= (car pair) key)
        (setf found (cdr pair))))))

(defun parse-proc-mounts (text)
  "Parse /proc/mounts content into a list of (:source :target :fstype :options) plists."
  (let ((entries '()))
    (with-input-from-string (in text)
      (loop for line = (read-line in nil nil)
            while line do
              (let ((trimmed (string-trim '(#\Space #\Tab #\Return) line)))
                (when (> (length trimmed) 0)
                  (let* ((s1 (position #\Space trimmed))
                         (s2 (and s1 (position #\Space trimmed :start (1+ s1))))
                         (s3 (and s2 (position #\Space trimmed :start (1+ s2))))
                         (s4 (and s3 (position #\Space trimmed :start (1+ s3)))))
                    (when (and s1 s2 s3)
                      (push (list :source  (subseq trimmed 0 s1)
                                  :target  (subseq trimmed (1+ s1) s2)
                                  :fstype  (subseq trimmed (1+ s2) s3)
                                  :options (subseq trimmed (1+ s3) (or s4 (length trimmed))))
                            entries)))))))
    (nreverse entries)))

(defun read-proc-mounts (&optional (path "/proc/mounts"))
  (handler-case
      (with-open-file (in path :direction :input)
        (let ((out (make-string-output-stream)))
          (loop for line = (read-line in nil nil)
                while line do (write-line line out))
          (parse-proc-mounts (get-output-stream-string out))))
    (error () nil)))

(defun mountpoint-entry (target &optional (mounts (read-proc-mounts)))
  (find target mounts :key (lambda (m) (getf m :target)) :test #'string=))

(defun mount-option-present-p (options-string opt)
  "Return T if comma-separated OPTIONS-STRING contains OPT exactly."
  (let ((start 0)
        (len (length options-string)))
    (loop while (<= start len) do
      (let* ((comma (position #\, options-string :start start))
             (end (or comma len))
             (part (subseq options-string start end)))
        (when (string= part opt)
          (return t))
        (setf start (1+ end))))))

(defun parse-mount-options (options-string)
  "Split comma-separated mount OPTIONS-STRING into (VALUES vfs-flags fs-data-or-nil noauto-p nofail-p).
VFS flags (ro, nosuid, nodev, noexec, noatime, nodiratime, relatime) are translated to Linux
mount(2) bitmask flags so filesystems like btrfs/vfat receive only fs-specific options in DATA."
  (let ((flags 0)
        (fs-opts '())
        (noauto nil)
        (nofail nil))
    (when (and (stringp options-string) (> (length options-string) 0))
      (let ((start 0) (len (length options-string)))
        (loop while (<= start len) do
          (let* ((comma (position #\, options-string :start start))
                 (end (or comma len))
                 (tok (string-trim '(#\Space #\Tab) (subseq options-string start end))))
            (when (> (length tok) 0)
              (cond
                ((string= tok "defaults")   nil)
                ((string= tok "auto")       nil)
                ((string= tok "rw")         (setf flags (logandc2 flags +ms-rdonly+)))
                ((string= tok "ro")         (setf flags (logior flags +ms-rdonly+)))
                ((string= tok "nosuid")     (setf flags (logior flags +ms-nosuid+)))
                ((string= tok "nodev")      (setf flags (logior flags +ms-nodev+)))
                ((string= tok "noexec")     (setf flags (logior flags +ms-noexec+)))
                ((string= tok "noatime")    (setf flags (logior flags +ms-noatime+)))
                ((string= tok "nodiratime") (setf flags (logior flags +ms-nodiratime+)))
                ((string= tok "relatime")   (setf flags (logior flags +ms-relatime+)))
                ((string= tok "noauto")     (setf noauto t))
                ((string= tok "nofail")     (setf nofail t))
                (t                          (push tok fs-opts))))
            (setf start (1+ end))))))
    (let ((data (when fs-opts
                  (format nil "~{~A~^,~}" (nreverse fs-opts)))))
      (values flags data noauto nofail))))

(defun parse-fstab (text)
  "Parse /etc/fstab TEXT into a list of (:source :target :fstype :options) plists."
  (let ((entries '()))
    (with-input-from-string (in text)
      (loop for line = (read-line in nil nil)
            while line do
              (let ((trimmed (string-trim '(#\Space #\Tab #\Return) line)))
                (when (and (> (length trimmed) 0)
                           (char/= (char trimmed 0) #\#))
                  (let ((fields '()) (i 0) (n (length trimmed)))
                    (loop while (< i n) do
                      (loop while (and (< i n) (member (char trimmed i) '(#\Space #\Tab)))
                            do (incf i))
                      (let ((start i))
                        (loop while (and (< i n) (not (member (char trimmed i) '(#\Space #\Tab))))
                              do (incf i))
                        (when (> i start)
                          (push (subseq trimmed start i) fields))))
                    (setf fields (nreverse fields))
                    (when (>= (length fields) 3)
                      (push (list :source  (first fields)
                                  :target  (second fields)
                                  :fstype  (third fields)
                                  :options (or (fourth fields) "defaults"))
                            entries)))))))
    (nreverse entries)))

;;; ---------------------------------------------------------------------------
;;; Early PID 1 filesystem & host setup
;;; ---------------------------------------------------------------------------

(defun ensure-mount (source target fstype flags &optional data)
  "Idempotently ensure TARGET is mounted with FSTYPE. Returns :ALREADY-MOUNTED, :MOUNTED, or :FAILED."
  (when (mountpoint-entry target)
    (return-from ensure-mount :already-mounted))
  (ignore-errors (%mkdir-p target #o755))
  (let ((rc (%c-mount source target fstype flags data)))
    (cond
      ((zerop rc)
       (record-log :info :init
                   (format nil "Mounted ~A on ~A (~A)" source target fstype)
                   :data (list :source source :target target :fstype fstype))
       :mounted)
      ((eql (%errno) sb-posix:ebusy)
       :already-mounted)
      (t
       (record-log :warn :init
                   (format nil "Mount failed for ~A (~A): errno=~D" target fstype (%errno))
                   :data (list :target target :fstype fstype :errno (%errno)))
       :failed))))

(defun ensure-root-rw ()
  "Remount / read-write if currently mounted read-only."
  (let ((root (mountpoint-entry "/")))
    (when (and root (mount-option-present-p (getf root :options) "ro"))
      (let ((rc (%c-mount nil "/" nil +ms-remount+ nil)))
        (if (zerop rc)
            (progn
              (record-log :info :init "Remounted / read-write")
              :remounted-rw)
            (progn
              (record-log :warn :init
                          (format nil "Failed to remount / rw: errno=~D" (%errno)))
              :failed))))))

(defun remount-root-ro ()
  "Flush buffers and remount / read-only before shutdown/reboot."
  (%c-sync)
  (let ((rc (%c-mount nil "/" nil (logior +ms-remount+ +ms-rdonly+) nil)))
    (if (zerop rc)
        (record-log :info :init "Remounted / read-only")
        (record-log :warn :init
                    (format nil "Could not remount / read-only (errno=~D); syncing anyway"
                            (%errno))))
    (%c-sync)
    (zerop rc)))

(defun ensure-dev-symlinks (&optional (dev-dir "/dev"))
  "Idempotently ensure standard Linux /dev/{fd,stdin,stdout,stderr} symlinks exist.
Required by bash process substitution (< <(...)) and container/CLI tools."
  (let ((dir (string-right-trim "/" dev-dir)))
    (dolist (pair '(("fd"     . "/proc/self/fd")
                    ("stdin"  . "/proc/self/fd/0")
                    ("stdout" . "/proc/self/fd/1")
                    ("stderr" . "/proc/self/fd/2")))
      (let ((link (format nil "~A/~A" dir (car pair))))
        (unless (ignore-errors (sb-posix:lstat link))
          (handler-case
              (sb-posix:symlink (cdr pair) link)
            (sb-posix:syscall-error (e)
              (unless (eql (sb-posix:syscall-errno e) sb-posix:eexist)
                (record-log :warn :init
                            (format nil "Could not create ~A -> ~A: errno=~D"
                                    link (cdr pair) (sb-posix:syscall-errno e))))))))))
  t)

(defun mount-early-filesystems (&key (remount-rw t))
  "Mount standard virtual filesystems required by PID 1 and supervised services."
  ;; Mount /proc first so mountpoint-entry works for subsequent mounts
  (ensure-mount "proc"     "/proc"          "proc"     (logior +ms-nosuid+ +ms-noexec+ +ms-nodev+))
  (ensure-mount "sysfs"    "/sys"           "sysfs"    (logior +ms-nosuid+ +ms-noexec+ +ms-nodev+))
  (ensure-mount "devtmpfs" "/dev"           "devtmpfs" +ms-nosuid+ "mode=0755")
  (ensure-dev-symlinks "/dev")
  (ensure-mount "devpts"   "/dev/pts"       "devpts"   (logior +ms-nosuid+ +ms-noexec+) "mode=0620,ptmxmode=0666")
  (ensure-mount "tmpfs"    "/dev/shm"       "tmpfs"    (logior +ms-nosuid+ +ms-nodev+) "mode=1777")
  (ensure-mount "tmpfs"    "/run"           "tmpfs"    (logior +ms-nosuid+ +ms-nodev+) "mode=0755")
  (ensure-mount "cgroup2"  "/sys/fs/cgroup" "cgroup2"  (logior +ms-nosuid+ +ms-noexec+ +ms-nodev+))
  (when (probe-file "/sys/firmware/efi/efivars")
    (ensure-mount "efivarfs" "/sys/firmware/efi/efivars" "efivarfs"
                  (logior +ms-nosuid+ +ms-noexec+ +ms-nodev+)))
  (setup-cgroup2-hierarchy)
  (when remount-rw
    (ensure-root-rw))
  t)

(defun set-system-hostname (hostname)
  "Set the kernel hostname via sethostname(2)."
  (when (and (stringp hostname) (> (length hostname) 0))
    (let ((rc (%c-sethostname hostname (length hostname))))
      (if (zerop rc)
          (progn
            (record-log :info :init (format nil "Hostname set to ~A" hostname)
                        :data (list :hostname hostname))
            t)
          (progn
            (record-log :warn :init
                        (format nil "sethostname(~A) failed: errno=~D" hostname (%errno)))
            nil)))))

(defun read-etc-hostname (&optional (path "/etc/hostname"))
  (handler-case
      (with-open-file (in path :direction :input)
        (let ((line (string-trim '(#\Space #\Tab #\Newline #\Return)
                                 (or (read-line in nil "") ""))))
          (when (> (length line) 0) line)))
    (error () nil)))

(defun bring-up-loopback ()
  "Bring up the lo network interface via SIOCGIFFLAGS / SIOCSIFFLAGS ioctl."
  (handler-case
      (let* ((sock (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp))
             (fd (sb-bsd-sockets:socket-file-descriptor sock)))
        (unwind-protect
             (sb-alien:with-alien ((ifr (sb-alien:array sb-alien:unsigned-char 64)))
               (dotimes (i 64)
                 (setf (sb-alien:deref ifr i) 0))
               ;; Write "lo\0" into ifr_name
               (setf (sb-alien:deref ifr 0) (char-code #\l)
                     (sb-alien:deref ifr 1) (char-code #\o))
               (let ((rc1 (%c-ioctl-ptr fd +siocgifflags+ (sb-alien:cast ifr (* sb-alien:unsigned-char)))))
                 (if (zerop rc1)
                     (let* ((lo-byte (sb-alien:deref ifr 16))
                            (new-lo (logior lo-byte +iff-up+)))
                       (setf (sb-alien:deref ifr 16) new-lo)
                       (let ((rc2 (%c-ioctl-ptr fd +siocsifflags+
                                                (sb-alien:cast ifr (* sb-alien:unsigned-char)))))
                         (if (zerop rc2)
                             (progn
                               (record-log :info :init "Brought up loopback interface (lo)")
                               t)
                             (progn
                               (record-log :warn :init
                                           (format nil "SIOCSIFFLAGS(lo) failed: errno=~D" (%errno)))
                               nil))))
                     (progn
                       (record-log :warn :init
                                   (format nil "SIOCGIFFLAGS(lo) failed: errno=~D" (%errno)))
                       nil))))
          (ignore-errors (sb-bsd-sockets:socket-close sock))))
    (error (c)
      (record-log :warn :init (format nil "Loopback setup skipped: ~A" c))
      nil)))

;;; ---------------------------------------------------------------------------
;;; Non-blocking poll(2) wait helper (zero-alloc for <=64 fds; portable LE layout)
;;; ---------------------------------------------------------------------------

(defconstant +pollfd-bytes+ 8
  "Size of struct pollfd { int32 fd; int16 events; int16 revents; } on Linux.")

(defvar *pollfd-scratch*
  (make-array (* 64 +pollfd-bytes+) :element-type '(unsigned-byte 8) :initial-element 0)
  "Reusable byte buffer holding up to 64 struct pollfd entries with zero allocation.")

(defun %pack-pollfd (buf idx fd events)
  "Write one little-endian struct pollfd { int32 fd; int16 events; int16 revents=0 } at slot IDX."
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum idx fd events))
  (let ((off (the fixnum (* idx +pollfd-bytes+))))
    (setf (aref buf off)               (logand fd #xff)
          (aref buf (+ off 1))         (logand (ash fd -8) #xff)
          (aref buf (+ off 2))         (logand (ash fd -16) #xff)
          (aref buf (+ off 3))         (logand (ash fd -24) #xff)
          (aref buf (+ off 4))         (logand events #xff)
          (aref buf (+ off 5))         (logand (ash events -8) #xff)
          (aref buf (+ off 6))         0
          (aref buf (+ off 7))         0)))

(defun %fill-pollfd-octets (buf fds write-fds)
  "Populate byte buffer BUF with FDS (POLLIN, plus POLLOUT if in WRITE-FDS)
and any additional WRITE-FDS (POLLOUT only). Returns total nfds populated."
  (declare (type (simple-array (unsigned-byte 8) (*)) buf))
  (let ((idx 0))
    (declare (type fixnum idx))
    (dolist (fd fds)
      (%pack-pollfd buf idx fd
                    (if (and write-fds (member fd write-fds))
                        (logior +pollin+ +pollout+)
                        +pollin+))
      (incf idx))
    (dolist (wfd write-fds)
      (unless (member wfd fds)
        (%pack-pollfd buf idx wfd +pollout+)
        (incf idx)))
    idx))

(defun poll-fds (fds timeout-ms &key write-fds)
  "Wait up to TIMEOUT-MS milliseconds for POLLIN on integer descriptors FDS
(and POLLOUT on WRITE-FDS). Returns number of ready fds (or 0 on timeout / EINTR)."
  (let ((upper (+ (length fds) (length write-fds))))
    (cond
      ((zerop upper)
       (when (> timeout-ms 0)
         (sleep (/ timeout-ms 1000.0d0)))
       0)
      (t
       (let ((buf (if (<= upper 64)
                      *pollfd-scratch*
                      (make-array (* upper +pollfd-bytes+)
                                  :element-type '(unsigned-byte 8)
                                  :initial-element 0))))
         (let ((nfds (%fill-pollfd-octets buf fds write-fds)))
           (sb-sys:with-pinned-objects (buf)
             (let ((rc (%c-poll (sb-sys:vector-sap buf) nfds (max 0 (truncate timeout-ms)))))
               (if (< rc 0) 0 rc)))))))))

;;; ---------------------------------------------------------------------------
;;; PID 1 Orphan Reaping (safe alongside SBCL's sb-ext:run-program; zero-alloc)
;;; ---------------------------------------------------------------------------

(defconstant +siginfo-pid-offset+
  #+64-bit 16
  #-64-bit 12
  "Byte offset of si_pid inside Linux glibc siginfo_t.")

(defvar *waitid-siginfo-buf*
  (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)
  "Reusable 128-byte siginfo_t buffer for zero-allocation waitid(2) polling.")

(defun %ensure-waitid-siginfo-buf ()
  (or *waitid-siginfo-buf*
      (setf *waitid-siginfo-buf*
            (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))))

(defun %read-le-s32 (buf offset)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum offset))
  (let ((u (logior (aref buf offset)
                   (ash (aref buf (+ offset 1)) 8)
                   (ash (aref buf (+ offset 2)) 16)
                   (ash (aref buf (+ offset 3)) 24))))
    (if (>= u #x80000000) (- u #x100000000) u)))

(defun %known-sbcl-child-pids ()
  "Return a list of PIDs currently tracked by supervised services or SBCL run-program."
  (let ((pids '()))
    (maphash (lambda (_k svc)
               (declare (ignore _k))
               (when (integerp (service-pid svc))
                 (push (service-pid svc) pids)))
             *services*)
    (let ((sym (find-symbol "*ACTIVE-PROCESSES*" :sb-impl)))
      (when (and sym (boundp sym))
        (dolist (p (symbol-value sym))
          (let ((pid (ignore-errors (sb-ext:process-pid p))))
            (when (integerp pid)
              (pushnew pid pids))))))
    pids))

(defun reap-orphans (&key (max-reap 64))
  "Reap exited orphan grandchildren without stealing exit status from SBCL-managed processes.
Uses waitid(P_ALL, ..., WEXITED|WNOHANG|WNOWAIT) to peek first. Returns count of reaped orphans."
  (let ((reaped 0)
        (info (%ensure-waitid-siginfo-buf)))
    (declare (type (simple-array (unsigned-byte 8) (*)) info))
    (dotimes (_ max-reap)
      (fill info 0)
      (let ((rc (sb-sys:with-pinned-objects (info)
                  (%c-waitid +p-all+ 0 (sb-sys:vector-sap info)
                             (logior +wexited+ +wnohang+ +wnowait+)))))
        (when (/= rc 0)
          (return))
        (let ((pid (%read-le-s32 info +siginfo-pid-offset+)))
          (when (<= pid 0)
            (return))
          (if (member pid (%known-sbcl-child-pids))
              ;; Let SBCL reap its own active process table entry cleanly, then stop peeking
              ;; if it wasn't consumed to avoid spinning.
              (let ((fn (find-symbol "GET-PROCESSES-STATUS-CHANGES" :sb-impl)))
                (if (and fn (fboundp fn))
                    (ignore-errors (funcall fn))
                    (return))
                ;; Verify it actually got reaped before looping
                (when (member pid (%known-sbcl-child-pids))
                  (return)))
              ;; True orphaned grandchild: reap it specifically by PID
              (handler-case
                  (multiple-value-bind (rpid status)
                      (sb-posix:waitpid pid sb-posix:wnohang)
                    (when (> rpid 0)
                      (incf reaped)
                      (record-log :debug :init
                                  (format nil "Reaped orphan pid=~D (status=~D)" rpid status)
                                  :data (list :pid rpid :status status))))
                (sb-posix:syscall-error ()
                  (return)))))))
    reaped))

;;; ---------------------------------------------------------------------------
;;; cgroup2 Service Isolation & Telemetry
;;; ---------------------------------------------------------------------------

(defparameter *cgroup-root* "/sys/fs/cgroup/cl-init")
(defparameter *desired-cgroup-controllers* '("memory" "pids" "cpu" "io" "cpuset"))

(defun cgroup2-available-p ()
  "Return T if cgroup v2 unified hierarchy is mounted at /sys/fs/cgroup."
  (and (probe-file "/sys/fs/cgroup/cgroup.controllers") t))

(defun %read-cgroup-controllers (cgroup-dir)
  "Return list of controller names available in CGROUP-DIR/cgroup.controllers."
  (handler-case
      (with-open-file (in (format nil "~A/cgroup.controllers" cgroup-dir)
                          :direction :input)
        (let ((line (or (read-line in nil "") ""))
              (out '())
              (start 0)
              (len 0))
          (setf len (length line))
          (loop while (< start len) do
            (loop while (and (< start len)
                             (member (char line start) '(#\Space #\Tab #\Return #\Newline)))
                  do (incf start))
            (when (< start len)
              (let ((s start))
                (loop while (and (< start len)
                                 (not (member (char line start)
                                              '(#\Space #\Tab #\Return #\Newline))))
                      do (incf start))
                (push (subseq line s start) out))))
          (nreverse out)))
    (error () nil)))

(defun %enable-subtree-controllers (cgroup-dir controllers)
  "Enable each controller in CONTROLLERS (if available) on CGROUP-DIR/cgroup.subtree_control.
Returns list of enabled controller names."
  (let* ((available (%read-cgroup-controllers cgroup-dir))
         (wanted (remove-if-not (lambda (c) (member c available :test #'string=))
                                controllers))
         (enabled '())
         (ctl-path (format nil "~A/cgroup.subtree_control" cgroup-dir)))
    (when (and wanted (probe-file ctl-path))
      (dolist (ctrl wanted)
        (handler-case
            (progn
              (with-open-file (out ctl-path
                                   :direction :output
                                   :if-exists :overwrite
                                   :if-does-not-exist :error)
                (format out "+~A" ctrl))
              (push ctrl enabled))
          (error () nil))))
    (nreverse enabled)))

(defun setup-cgroup2-hierarchy (&key (controllers *desired-cgroup-controllers*))
  "Create *CGROUP-ROOT* and delegate memory/pids/cpu controllers to per-service child slices.
Obeys cgroup v2's no-internal-process rule by keeping PID 1 in /sys/fs/cgroup while
leaving *CGROUP-ROOT* process-free for delegation."
  (when (cgroup2-available-p)
    (handler-case
        (let ((root-enabled (%enable-subtree-controllers "/sys/fs/cgroup" controllers)))
          (%mkdir-p *cgroup-root* #o755)
          (let ((sub-enabled (%enable-subtree-controllers *cgroup-root* controllers)))
            (when sub-enabled
              (record-log :info :init
                          (format nil "Delegated cgroup2 controllers on ~A: ~{~A~^ ~}"
                                  *cgroup-root* sub-enabled)
                          :data (list :root root-enabled :delegated sub-enabled)))
            sub-enabled))
      (error () nil))))

(defun ensure-service-cgroup (cgroup-path)
  "Create CGROUP-PATH under cgroup2 if available and writable. Returns CGROUP-PATH or NIL."
  (when (and cgroup-path (cgroup2-available-p))
    (handler-case
        (progn
          (%mkdir-p *cgroup-root* #o755)
          (%mkdir-p cgroup-path #o755)
          cgroup-path)
      (error () nil))))

(defun attach-pid-to-cgroup (cgroup-path pid)
  "Move PID into CGROUP-PATH/cgroup.procs if cgroup2 is active. Returns T on success."
  (when (and cgroup-path (integerp pid) (ensure-service-cgroup cgroup-path))
    (handler-case
        (progn
          (with-open-file (out (format nil "~A/cgroup.procs" cgroup-path)
                               :direction :output
                               :if-exists :append
                               :if-does-not-exist :error)
            (format out "~D~%" pid))
          t)
      (error () nil))))

(defun kill-service-cgroup (cgroup-path)
  "Atomically kill all processes in CGROUP-PATH via cgroup.kill (Linux 5.14+)."
  (when (and cgroup-path (cgroup2-available-p))
    (let ((kill-file (format nil "~A/cgroup.kill" cgroup-path)))
      (when (probe-file kill-file)
        (handler-case
            (progn
              (with-open-file (out kill-file
                                   :direction :output
                                   :if-exists :overwrite
                                   :if-does-not-exist :error)
                (write-string "1" out))
              t)
          (error () nil))))))

(defun %read-cgroup-integer (path)
  (handler-case
      (with-open-file (in path :direction :input)
        (let ((line (read-line in nil nil)))
          (when line
            (parse-integer (string-trim '(#\Space #\Tab #\Return #\Newline) line)
                           :junk-allowed t))))
    (error () nil)))

(defun read-cgroup-stats (cgroup-path)
  "Return (:memory-bytes N :pids N) for CGROUP-PATH if available, else NIL."
  (when (and cgroup-path (cgroup2-available-p))
    (let ((mem (%read-cgroup-integer (format nil "~A/memory.current" cgroup-path)))
          (pids (%read-cgroup-integer (format nil "~A/pids.current" cgroup-path))))
      (when (or mem pids)
        (list :memory-bytes mem :pids pids)))))

;;; ---------------------------------------------------------------------------
;;; PID 1 Signals & Power Transitions
;;; ---------------------------------------------------------------------------

(defvar *supervisor* nil
  "Active default SUPERVISOR instance.")

(defvar *pending-signal-action* nil
  "Power action keyword (:poweroff, :reboot, :halt) latched by async signal handlers.")

(defvar *pending-signal-name* nil
  "Signal name string latched by async signal handlers; logged safely on the main loop.")

(defvar *signal-wakeup-read-fd* nil
  "Read end of the non-blocking self-pipe nudged by PID 1 signal handlers.")

(defvar *signal-wakeup-write-fd* nil
  "Write end of the non-blocking self-pipe nudged by PID 1 signal handlers.")

(defvar *signal-wakeup-byte-alien* nil
  "Pre-allocated 1-byte alien buffer for async-signal-safe write(2) to the self-pipe.")

(defun signal-wakeup-fd ()
  "Return the non-blocking self-pipe read FD woken by PID 1 signal handlers, or NIL."
  *signal-wakeup-read-fd*)

(defun %ensure-signal-wakeup-pipe ()
  "Create the non-blocking, close-on-exec self-pipe used by signal handlers to wake poll(2)."
  (unless (and (integerp *signal-wakeup-read-fd*)
               (integerp *signal-wakeup-write-fd*))
    (handler-case
        (multiple-value-bind (rfd wfd) (sb-posix:pipe)
          (let ((ok nil))
            (unwind-protect
                 (progn
                   (dolist (fd (list rfd wfd))
                     (let ((fl (sb-posix:fcntl fd sb-posix:f-getfl)))
                       (sb-posix:fcntl fd sb-posix:f-setfl (logior fl sb-posix:o-nonblock)))
                     (sb-posix:fcntl fd sb-posix:f-setfd +fd-cloexec+))
                   (unless *signal-wakeup-byte-alien*
                     (let ((b (sb-alien:make-alien sb-alien:unsigned-char 1)))
                       (setf (sb-alien:deref b 0) 1
                             *signal-wakeup-byte-alien* b)))
                   (setf *signal-wakeup-read-fd* rfd
                         *signal-wakeup-write-fd* wfd
                         ok t))
              (unless ok
                (ignore-errors (sb-posix:close rfd))
                (ignore-errors (sb-posix:close wfd))))))
      (error () nil)))
  *signal-wakeup-read-fd*)

(defun %drain-signal-wakeup-pipe ()
  "Drain all queued wakeup bytes from the signal self-pipe without blocking."
  (let ((rfd *signal-wakeup-read-fd*))
    (when (and (integerp rfd) (>= rfd 0))
      (sb-alien:with-alien ((buf (sb-alien:array sb-alien:unsigned-char 64)))
        (let ((ptr (sb-alien:cast buf (* sb-alien:unsigned-char))))
          (loop for n = (%c-raw-read rfd ptr 64)
                while (> n 0)))))))

(defun %latch-pid1-signal (action sig-name)
  "Async-signal-safe PID 1 signal handler body.
Only stores pre-allocated constants into simple special variables and writes 1 byte
to the non-blocking self-pipe — zero heap allocation, CLOS, formatting, or logging."
  (setf *pending-signal-action* action
        *pending-signal-name* sig-name)
  (let ((wfd *signal-wakeup-write-fd*)
        (buf *signal-wakeup-byte-alien*))
    (when (and (integerp wfd) buf)
      (%c-raw-write wfd buf 1)))
  nil)

(defun %consume-pending-signal ()
  "Atomically consume any latched PID 1 signal and drain the wakeup self-pipe.
Returns (VALUES action sig-name) or (VALUES NIL NIL)."
  (%drain-signal-wakeup-pipe)
  (sb-sys:without-interrupts
    (let ((action *pending-signal-action*)
          (sig-name *pending-signal-name*))
      (when action
        (setf *pending-signal-action* nil
              *pending-signal-name* nil))
      (values action sig-name))))

(defun install-pid1-signal-handlers (&key (pid (sb-posix:getpid)))
  "Install async-signal-safe handlers for graceful shutdown/reboot and disable hard CAD when PID 1.
Handlers only latch flag globals and nudge a non-blocking self-pipe; logging and supervisor
state transitions happen safely on the main loop via DRAIN-PENDING-SIGNALS."
  (when (= pid 1)
    ;; Ask kernel to send SIGINT to PID 1 on Ctrl-Alt-Del instead of instant hard reset
    (%c-reboot +rb-disable-cad+))
  (%ensure-signal-wakeup-pipe)
  (%consume-pending-signal)
  (sb-sys:enable-interrupt sb-posix:sigterm
                           (lambda (sig info ctx)
                             (declare (ignore sig info ctx))
                             (%latch-pid1-signal :poweroff "SIGTERM")))
  (sb-sys:enable-interrupt sb-posix:sigint
                           (lambda (sig info ctx)
                             (declare (ignore sig info ctx))
                             (%latch-pid1-signal :reboot "SIGINT")))
  (sb-sys:enable-interrupt sb-posix:sigusr1
                           (lambda (sig info ctx)
                             (declare (ignore sig info ctx))
                             (%latch-pid1-signal :halt "SIGUSR1")))
  (sb-sys:enable-interrupt sb-posix:sigusr2
                           (lambda (sig info ctx)
                             (declare (ignore sig info ctx))
                             (%latch-pid1-signal :poweroff "SIGUSR2")))
  t)

(defun execute-power-action (action &key (pid (sb-posix:getpid)))
  "Perform final sync, read-only remount, and reboot(2) when PID 1.
In non-PID-1 mode, logs and returns ACTION safely without rebooting the host."
  (unless (= pid 1)
    (record-log :info :init
                (format nil "Non-PID-1 power action ~S complete (skipping reboot syscall)" action)
                :data (list :action action :pid pid))
    (return-from execute-power-action action))
  (record-log :info :init
              (format nil "Finalizing system power transition: ~S" action)
              :data (list :action action))
  (remount-root-ro)
  (let ((cmd (case action
               (:reboot +rb-autoboot+)
               (:halt   +rb-halt-system+)
               (otherwise +rb-power-off+))))
    (%c-reboot cmd)
    ;; Fallback loop: PID 1 must never exit if reboot(2) somehow returns
    (loop (sleep 1))))
