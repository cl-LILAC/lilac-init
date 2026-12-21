(in-package #:cl-init)

;;; ---------------------------------------------------------------------------
;;; Early-boot Initramfs Mode (lilac-init --initrd / /init)
;;;
;;; Replaces systemd-based initrds with pure Common Lisp + C11 switch_root:
;;;   1. Mount /proc, /sys, /dev (devtmpfs)
;;;   2. Load required kernel modules (.ko / .ko.zst via libzstd + SYS_init_module)
;;;      matched from /sys/devices/**/modalias + modules.alias + modules.dep
;;;   3. Discover root block device from /proc/cmdline (root=/dev/...,
;;;      root=PARTUUID=...) or Discoverable Partitions Spec (GPT root type GUID),
;;;      waiting boundedly via NETLINK_KOBJECT_UEVENT
;;;   4. Probe filesystem magic / rootfstype and mount onto /sysroot
;;;   5. Exec lilac-switch-root as PID 1 -> real-root /usr/local/bin/cl-init
;;;   6. On failure: enter resilient serial/control recovery supervisor instead
;;;      of kernel panic.
;;; ---------------------------------------------------------------------------

(defparameter *initrd-marker-path* "/etc/lilac/initrd-mode"
  "Marker file placed inside lilac-init initramfs archives to trigger initrd mode.")

(defparameter *switch-root-helper-path* "/usr/local/libexec/lilac-switch-root"
  "Path to the C11 switch_root helper inside the initramfs.")

(defparameter *initrd-default-root-timeout* 15.0
  "Default seconds to wait for the root block device to appear.")

;; Linux Discoverable Partitions Specification (DPS) root partition type GUIDs
(defparameter *dps-root-type-guids*
  '((:x86-64 . "4f68bce3-e8cd-4db1-96e7-fbcaf984b709")
    (:arm64  . "b921b045-1df0-41c3-af44-4c6f280d3fae")
    (:x86    . "44479540-f297-41b2-9af7-d131d5f0458a")
    (:riscv  . "72ec70a6-cf74-40e6-bd49-4bda08e8f224"))
  "Architecture -> lowercase GPT root partition type GUID.")

(defun host-dps-root-type-guid ()
  "Return the DPS Linux root partition type GUID for the current CPU architecture."
  (cdr (assoc #+x86-64 :x86-64
              #+arm64  :arm64
              #+(and x86 (not x86-64)) :x86
              #+riscv  :riscv
              #-(or x86-64 arm64 x86 riscv) :x86-64
              *dps-root-type-guids*)))

(defun initramfs-mode-p (&optional (marker-path *initrd-marker-path*))
  "Return T when running inside a lilac-init initramfs."
  (not (null (probe-file marker-path))))

;;; ---------------------------------------------------------------------------
;;; Low-level Alien Bindings: libzstd streaming decompress, init_module, execv
;;; ---------------------------------------------------------------------------

(defconstant +sys-init-module+
  #+x86-64 175
  #+arm64  105
  #+(and x86 (not x86-64)) 128
  #+riscv  105
  #-(or x86-64 arm64 x86 riscv) 175)

(sb-alien:define-alien-type zstd-in-buffer
    (sb-alien:struct zstd-in-buffer
      (src  (* sb-alien:unsigned-char))
      (size sb-alien:unsigned-long)
      (pos  sb-alien:unsigned-long)))

(sb-alien:define-alien-type zstd-out-buffer
    (sb-alien:struct zstd-out-buffer
      (dst  (* sb-alien:unsigned-char))
      (size sb-alien:unsigned-long)
      (pos  sb-alien:unsigned-long)))

(sb-alien:define-alien-routine ("ZSTD_createDStream" %zstd-create-dstream)
    (* t))

(sb-alien:define-alien-routine ("ZSTD_freeDStream" %zstd-free-dstream)
    sb-alien:unsigned-long
  (zds (* t)))

(sb-alien:define-alien-routine ("ZSTD_decompressStream" %zstd-decompress-stream)
    sb-alien:unsigned-long
  (zds (* t))
  (output (* zstd-out-buffer))
  (input  (* zstd-in-buffer)))

(sb-alien:define-alien-routine ("ZSTD_isError" %zstd-is-error)
    sb-alien:unsigned-int
  (code sb-alien:unsigned-long))

(sb-alien:define-alien-routine ("ZSTD_getErrorName" %zstd-get-error-name)
    sb-alien:c-string
  (code sb-alien:unsigned-long))

(sb-alien:define-alien-routine ("syscall" %c-syscall-init-module) sb-alien:long
  (number sb-alien:long)
  (module-image (* sb-alien:unsigned-char))
  (len sb-alien:unsigned-long)
  (param-values sb-alien:c-string))

(sb-alien:define-alien-routine ("execv" %c-execv) sb-alien:int
  (path sb-alien:c-string)
  (argv (* sb-alien:c-string)))

(defun %zstd-magic-p (octets)
  (and (>= (length octets) 4)
       (= (aref octets 0) #x28)
       (= (aref octets 1) #xB5)
       (= (aref octets 2) #x2F)
       (= (aref octets 3) #xFD)))

(defun zstd-decompress-octets (octets)
  "Decompress a Zstandard-compressed (unsigned-byte 8) vector using libzstd.
If OCTETS does not start with the Zstandard frame magic, returns OCTETS unchanged.
Pins Lisp octet vectors directly to avoid redundant alien allocations and byte-by-byte copies."
  (check-type octets (simple-array (unsigned-byte 8) (*)))
  (unless (%zstd-magic-p octets)
    (return-from zstd-decompress-octets octets))
  (let ((dstream (%zstd-create-dstream)))
    (when (sb-alien:null-alien dstream)
      (error "ZSTD_createDStream returned NULL"))
    (let* ((in-len (length octets))
           (chunk-size 65536)
           (chunks '())
           (total-out 0))
      (unwind-protect
           (sb-sys:with-pinned-objects (octets)
             (sb-alien:with-alien ((zin zstd-in-buffer)
                                   (zout zstd-out-buffer))
               (setf (sb-alien:slot zin 'src)
                     (sb-alien:sap-alien (sb-sys:vector-sap octets)
                                         (* sb-alien:unsigned-char))
                     (sb-alien:slot zin 'size) in-len
                     (sb-alien:slot zin 'pos)  0)
               (let ((chunk (make-array chunk-size :element-type '(unsigned-byte 8))))
                 (loop
                   (let ((ret 0)
                         (produced 0))
                     (sb-sys:with-pinned-objects (chunk)
                       (setf (sb-alien:slot zout 'dst)
                             (sb-alien:sap-alien (sb-sys:vector-sap chunk)
                                                 (* sb-alien:unsigned-char))
                             (sb-alien:slot zout 'size) chunk-size
                             (sb-alien:slot zout 'pos)  0)
                       (setf ret (%zstd-decompress-stream dstream
                                                          (sb-alien:addr zout)
                                                          (sb-alien:addr zin))
                             produced (sb-alien:slot zout 'pos)))
                     (unless (zerop (%zstd-is-error ret))
                       (error "ZSTD_decompressStream failed: ~A"
                              (%zstd-get-error-name ret)))
                     (let ((done-p (and (zerop ret)
                                        (>= (sb-alien:slot zin 'pos) in-len))))
                       (when (> produced 0)
                         (incf total-out produced)
                         (if (and done-p (null chunks))
                             (return (if (= produced chunk-size)
                                         chunk
                                         (subseq chunk 0 produced)))
                             (progn
                               (push (cons chunk produced) chunks)
                               (unless done-p
                                 (setf chunk (make-array chunk-size
                                                         :element-type '(unsigned-byte 8)))))))
                       (when done-p
                         (let ((result (make-array total-out :element-type '(unsigned-byte 8)))
                               (offset 0))
                           (dolist (entry (nreverse chunks) result)
                             (let ((c (car entry))
                                   (n (cdr entry)))
                               (replace result c :start1 offset :end1 (+ offset n)
                                                 :start2 0 :end2 n)
                               (incf offset n)))
                           (return result)))))))))
        (%zstd-free-dstream dstream)))))

(defun %read-file-octets (path &optional max-bytes)
  "Read up to MAX-BYTES (or entire file when NIL) from PATH into an (unsigned-byte 8) vector."
  (with-open-file (in path :direction :input :element-type '(unsigned-byte 8))
    (if max-bytes
        (let* ((buf (make-array max-bytes :element-type '(unsigned-byte 8)))
               (n (read-sequence buf in)))
          (if (= n max-bytes) buf (subseq buf 0 n)))
        (let* ((len (or (ignore-errors (file-length in)) 0)))
          (if (> len 0)
              (let* ((buf (make-array len :element-type '(unsigned-byte 8)))
                     (n (read-sequence buf in)))
                (if (= n len) buf (subseq buf 0 n)))
              ;; Fallback for special files without seekable length
              (let ((chunks '()) (total 0))
                (loop
                  (let* ((buf (make-array 16384 :element-type '(unsigned-byte 8)))
                         (n (read-sequence buf in)))
                    (when (zerop n) (return))
                    (push (if (= n 16384) buf (subseq buf 0 n)) chunks)
                    (incf total n)))
                (let ((out (make-array total :element-type '(unsigned-byte 8)))
                      (off 0))
                  (dolist (c (nreverse chunks) out)
                    (replace out c :start1 off)
                    (incf off (length c))))))))))

(defun %read-trimmed-file (path)
  (handler-case
      (with-open-file (in path :direction :input)
        (let ((line (read-line in nil "")))
          (string-trim '(#\Space #\Tab #\Newline #\Return) line)))
    (error () nil)))

;;; ---------------------------------------------------------------------------
;;; Pure-Lisp GPT Partition Table Parser & Filesystem Magic Probe
;;; ---------------------------------------------------------------------------

(defun %u16-le (bytes off)
  (logior (aref bytes off)
          (ash (aref bytes (+ off 1)) 8)))

(defun %u32-le (bytes off)
  (logior (aref bytes off)
          (ash (aref bytes (+ off 1)) 8)
          (ash (aref bytes (+ off 2)) 16)
          (ash (aref bytes (+ off 3)) 24)))

(defun %u64-le (bytes off)
  (logior (%u32-le bytes off)
          (ash (%u32-le bytes (+ off 4)) 32)))

(defun format-gpt-guid (bytes &optional (offset 0))
  "Format a 16-byte mixed-endian GPT GUID at OFFSET in BYTES as lowercase canonical UUID string."
  (string-downcase
   (format nil "~2,'0x~2,'0x~2,'0x~2,'0x-~2,'0x~2,'0x-~2,'0x~2,'0x-~2,'0x~2,'0x-~2,'0x~2,'0x~2,'0x~2,'0x~2,'0x~2,'0x"
           (aref bytes (+ offset 3)) (aref bytes (+ offset 2))
           (aref bytes (+ offset 1)) (aref bytes (+ offset 0))
           (aref bytes (+ offset 5)) (aref bytes (+ offset 4))
           (aref bytes (+ offset 7)) (aref bytes (+ offset 6))
           (aref bytes (+ offset 8)) (aref bytes (+ offset 9))
           (aref bytes (+ offset 10)) (aref bytes (+ offset 11))
           (aref bytes (+ offset 12)) (aref bytes (+ offset 13))
           (aref bytes (+ offset 14)) (aref bytes (+ offset 15)))))

(defun %guid-zero-p (bytes offset)
  (loop for i from offset below (+ offset 16)
        always (zerop (aref bytes i))))

(defun %decode-gpt-utf16le-name (bytes offset max-bytes)
  (with-output-to-string (out)
    (loop for i from 0 below max-bytes by 2
          for ch = (%u16-le bytes (+ offset i))
          until (zerop ch)
          do (when (and (>= ch 32) (< ch 127))
               (write-char (code-char ch) out)))))

(defun parse-gpt-table (bytes &key (sector-size 512))
  "Parse GPT header and partition entries from raw disk head BYTES (at least 34 sectors).
Returns a list of plists (:index :type-guid :part-guid :first-lba :last-lba :name), or NIL."
  (let ((hdr-off sector-size))
    (when (< (length bytes) (+ hdr-off 92))
      (return-from parse-gpt-table nil))
    ;; Verify "EFI PART" signature
    (let ((sig #(#x45 #x46 #x49 #x20 #x50 #x41 #x52 #x54)))
      (unless (loop for i below 8 always (= (aref bytes (+ hdr-off i)) (aref sig i)))
        (return-from parse-gpt-table nil)))
    (let* ((part-lba (%u64-le bytes (+ hdr-off 72)))
           (num-entries (min 256 (%u32-le bytes (+ hdr-off 80))))
           (entry-size (%u32-le bytes (+ hdr-off 84)))
           (entries-off (* part-lba sector-size))
           (results '()))
      (when (or (< entry-size 128) (> entry-size 1024))
        (return-from parse-gpt-table nil))
      (loop for i below num-entries
            for off = (+ entries-off (* i entry-size))
            while (<= (+ off 128) (length bytes))
            do (unless (%guid-zero-p bytes off)
                 (push (list :index     (1+ i)
                             :type-guid (format-gpt-guid bytes off)
                             :part-guid (format-gpt-guid bytes (+ off 16))
                             :first-lba (%u64-le bytes (+ off 32))
                             :last-lba  (%u64-le bytes (+ off 40))
                             :name      (%decode-gpt-utf16le-name bytes (+ off 56) 72))
                       results)))
      (nreverse results))))

(defun detect-filesystem-type (bytes)
  "Probe common Linux filesystem superblock magic from partition head BYTES."
  (cond
    ;; ext2/3/4: 0xEF53 little-endian at offset 1024 + 56 = 1080
    ((and (>= (length bytes) 1082)
          (= (aref bytes 1080) #x53)
          (= (aref bytes 1081) #xEF))
     "ext4")
    ;; btrfs: "_BHRfS_M" at offset 65536 + 64 = 65600
    ((and (>= (length bytes) 65608)
          (loop for i below 8
                for c across "_BHRfS_M"
                always (= (aref bytes (+ 65600 i)) (char-code c))))
     "btrfs")
    ;; xfs: "XFSB" at offset 0
    ((and (>= (length bytes) 4)
          (= (aref bytes 0) (char-code #\X))
          (= (aref bytes 1) (char-code #\F))
          (= (aref bytes 2) (char-code #\S))
          (= (aref bytes 3) (char-code #\B)))
     "xfs")
    ;; squashfs: "hsqs" at offset 0
    ((and (>= (length bytes) 4)
          (= (aref bytes 0) (char-code #\h))
          (= (aref bytes 1) (char-code #\s))
          (= (aref bytes 2) (char-code #\q))
          (= (aref bytes 3) (char-code #\s)))
     "squashfs")
    (t nil)))

(defun partition-device-name (disk-name part-index)
  "Format Linux block partition device name for DISK-NAME and 1-based PART-INDEX.
Disks ending in a digit (nvme0n1, mmcblk0, loop0) use 'pN'; others (vda, sda) use 'N'."
  (let* ((len (length disk-name))
         (last-ch (and (> len 0) (char disk-name (1- len)))))
    (if (and last-ch (digit-char-p last-ch))
        (format nil "~Ap~D" disk-name part-index)
        (format nil "~A~D" disk-name part-index))))

;;; ---------------------------------------------------------------------------
;;; Pure-Lisp Kernel Module Metadata (modules.dep, modules.alias, globbing)
;;; ---------------------------------------------------------------------------

(defun normalize-module-name (name)
  "Normalize kernel module name (strip path/.ko/.zst, convert '-' to '_')."
  (let* ((slash (position #\/ name :from-end t))
         (base (if slash (subseq name (1+ slash)) name)))
    (dolist (suffix '(".ko.zst" ".ko.xz" ".ko.gz" ".ko"))
      (let ((slen (length suffix)))
        (when (and (>= (length base) slen)
                   (string= base suffix :start1 (- (length base) slen)))
          (setf base (subseq base 0 (- (length base) slen))))))
    (substitute #\_ #\- base)))

(defun %parse-modules-dep-stream (in)
  "Parse modules.dep lines from character stream IN into (VALUES path-deps name-map)."
  (let ((path-deps (make-hash-table :test #'equal))
        (name-map  (make-hash-table :test #'equal)))
    (loop for line = (read-line in nil nil)
          while line do
            (let ((colon (position #\: line)))
              (when colon
                (let* ((rel (string-trim '(#\Space #\Tab #\Return) (subseq line 0 colon)))
                       (rest-str (string-trim '(#\Space #\Tab #\Return) (subseq line (1+ colon))))
                       (deps '()))
                  (when (> (length rel) 0)
                    (let ((i 0) (n (length rest-str)))
                      (loop while (< i n) do
                        (loop while (and (< i n) (member (char rest-str i) '(#\Space #\Tab)))
                              do (incf i))
                        (let ((start i))
                          (loop while (and (< i n) (not (member (char rest-str i) '(#\Space #\Tab))))
                                do (incf i))
                          (when (> i start)
                            (push (subseq rest-str start i) deps)))))
                    (setf (gethash rel path-deps) (nreverse deps))
                    (setf (gethash (normalize-module-name rel) name-map) rel))))))
    (values path-deps name-map)))

(defun parse-modules-dep (text)
  "Parse modules.dep TEXT into (VALUES path-deps-table name-to-path-table).
PATH-DEPS-TABLE maps rel-path -> list of dependency rel-paths.
NAME-TO-PATH-TABLE maps normalized module name -> rel-path."
  (with-input-from-string (in text)
    (%parse-modules-dep-stream in)))

(defun glob-match-p (pattern str)
  "Match Linux modalias glob PATTERN (supporting '*' and '?') against STR."
  (let ((plen (length pattern))
        (slen (length str))
        (pidx 0)
        (sidx 0)
        (star-p nil)
        (star-s 0))
    (loop
      (cond
        ((and (= pidx plen) (= sidx slen))
         (return t))
        ((and (< pidx plen) (< sidx slen)
              (or (char= (char pattern pidx) #\?)
                  (char= (char pattern pidx) (char str sidx))))
         (incf pidx)
         (incf sidx))
        ((and (< pidx plen) (char= (char pattern pidx) #\*))
         (setf star-p pidx
               star-s sidx)
         (incf pidx))
        (star-p
         (incf star-s)
         (if (> star-s slen)
             (return nil)
             (setf sidx star-s
                   pidx (1+ star-p))))
        (t
         (return (and (= pidx plen) (= sidx slen))))))))

(defun %parse-modules-alias-stream (in &optional allowed-names-table)
  "Parse modules.alias lines from stream IN into a list of (PATTERN . NORMALIZED-MODNAME)."
  (let ((aliases '()))
    (loop for line = (read-line in nil nil)
          while line do
            (when (and (>= (length line) 6)
                       (string= line "alias " :end1 6))
              (let* ((rest (string-trim '(#\Space #\Tab #\Return) (subseq line 6)))
                     (sp (position #\Space rest)))
                (when sp
                  (let* ((pat (subseq rest 0 sp))
                         (mod (normalize-module-name
                               (string-trim '(#\Space #\Tab) (subseq rest (1+ sp))))))
                    (when (and (> (length pat) 0)
                               (> (length mod) 0)
                               (or (null allowed-names-table)
                                   (gethash mod allowed-names-table)))
                      (push (cons pat mod) aliases)))))))
    (nreverse aliases)))

(defun parse-modules-alias (text &optional allowed-names-table)
  "Parse modules.alias TEXT into a list of (PATTERN . NORMALIZED-MODNAME).
When ALLOWED-NAMES-TABLE (hash-table) is supplied, retains only aliases for present modules."
  (with-input-from-string (in text)
    (%parse-modules-alias-stream in allowed-names-table)))

(defun resolve-module-load-order (module-name path-deps name-map)
  "Return dependency-first list of relative module paths needed to load MODULE-NAME."
  (let* ((norm (normalize-module-name module-name))
         (root-path (or (gethash norm name-map)
                        (and (gethash module-name path-deps) module-name)))
         (visited (make-hash-table :test #'equal))
         (order '()))
    (when root-path
      (labels ((visit (rel)
                 (unless (gethash rel visited)
                   (setf (gethash rel visited) t)
                   (dolist (dep (gethash rel path-deps))
                     (visit dep))
                   (push rel order))))
        (visit root-path)))
    (nreverse order)))

;;; ---------------------------------------------------------------------------
;;; Live Initramfs Operations: Module Loading, Root Discovery, Switch-Root
;;; ---------------------------------------------------------------------------

(defun %find-modules-root ()
  "Locate /usr/lib/modules/<kver> (or /lib/modules/<kver>) inside the initramfs."
  (let ((kver (%read-trimmed-file "/proc/sys/kernel/osrelease")))
    (when (and kver (> (length kver) 0))
      (dolist (base '("/usr/lib/modules/" "/lib/modules/"))
        (let ((cand (concatenate 'string base kver)))
          (when (probe-file (concatenate 'string cand "/modules.dep"))
            (return-from %find-modules-root cand)))))
    nil))

(defun %list-dir-names (dir-path)
  "List bare entry names inside DIR-PATH (excluding '.' and '..') using POSIX opendir."
  (handler-case
      (let ((d (sb-posix:opendir dir-path))
            (names '()))
        (unwind-protect
             (loop for ent = (sb-posix:readdir d)
                   until (sb-alien:null-alien ent)
                   do (let ((name (sb-posix:dirent-name ent)))
                        (unless (or (string= name ".") (string= name ".."))
                          (push name names))))
          (sb-posix:closedir d))
        (nreverse names))
    (error () nil)))

(defun %collect-present-modules (mod-root path-deps)
  "Return a hash table of normalized module names whose .ko* files actually exist on disk."
  (let ((present (make-hash-table :test #'equal)))
    (maphash (lambda (rel deps)
               (declare (ignore deps))
               (when (probe-file (concatenate 'string mod-root "/" rel))
                 (setf (gethash (normalize-module-name rel) present) rel)))
             path-deps)
    present))

(defun %collect-sysfs-modaliases (&optional (root "/sys/devices") (max-depth 7))
  "Walk /sys/devices up to MAX-DEPTH collecting unique modalias strings."
  (let ((seen (make-hash-table :test #'equal))
        (out '()))
    (labels ((walk (dir depth)
               (when (<= depth max-depth)
                 (dolist (name (%list-dir-names dir))
                   (let ((full (concatenate 'string dir "/" name)))
                     (cond
                       ((string= name "modalias")
                        (let ((val (%read-trimmed-file full)))
                          (when (and val (> (length val) 0) (not (gethash val seen)))
                            (setf (gethash val seen) t)
                            (push val out))))
                       ((not (member name '("subsystem" "driver" "firmware_node" "power" "iommu" "iommu_group")
                                     :test #'string=))
                        (let ((st (ignore-errors (sb-posix:lstat full))))
                          (when (and st (sb-posix:s-isdir (sb-posix:stat-mode st)))
                            (walk full (1+ depth)))))))))))
      (walk root 0))
    (nreverse out)))

(defun %insmod-file (full-path loaded-set)
  "Decompress FULL-PATH if .zst and load into kernel via SYS_init_module.
Pins the Lisp octet vector directly so no second multi-MB alien copy is allocated."
  (when (gethash full-path loaded-set)
    (return-from %insmod-file :already-loaded))
  (unless (probe-file full-path)
    (return-from %insmod-file :missing))
  (handler-case
      (let* ((raw (%read-file-octets full-path))
             (image (zstd-decompress-octets raw))
             (len (length image)))
        (when (zerop len)
          (return-from %insmod-file :failed))
        (sb-sys:with-pinned-objects (image)
          (let ((rc (%c-syscall-init-module
                     +sys-init-module+
                     (sb-alien:sap-alien (sb-sys:vector-sap image)
                                         (* sb-alien:unsigned-char))
                     len
                     "")))
            (cond
              ((zerop rc)
               (setf (gethash full-path loaded-set) t)
               :loaded)
              ((eql (%errno) sb-posix:eexist)
               (setf (gethash full-path loaded-set) t)
               :already-loaded)
              (t
               (record-log :warn :initrd
                           (format nil "init_module(~A) failed: errno=~D"
                                   full-path (%errno)))
               :failed)))))
    (error (c)
      (record-log :warn :initrd
                  (format nil "Failed loading module ~A: ~A" full-path c))
      :error)))

(defstruct (initrd-module-index (:conc-name %modidx-))
  "Cached initramfs module metadata so modules.dep/modules.alias are parsed once."
  (root nil)
  (path-deps nil)
  (name-map nil)
  (present nil)
  (aliases nil)
  (loaded-set (make-hash-table :test #'equal))
  (probed-modaliases (make-hash-table :test #'equal))
  (base-loaded-p nil))

(defun %build-initrd-module-index (&key loaded-set)
  "Parse modules.dep and modules.alias once directly from disk into an INITRD-MODULE-INDEX."
  (let ((mod-root (%find-modules-root)))
    (unless mod-root
      (return-from %build-initrd-module-index nil))
    (multiple-value-bind (path-deps name-map)
        (with-open-file (in (concatenate 'string mod-root "/modules.dep") :direction :input)
          (%parse-modules-dep-stream in))
      (let* ((present (%collect-present-modules mod-root path-deps))
             (alias-path (concatenate 'string mod-root "/modules.alias"))
             (aliases (when (probe-file alias-path)
                        (with-open-file (in alias-path :direction :input)
                          (%parse-modules-alias-stream in present)))))
        (make-initrd-module-index
         :root mod-root
         :path-deps path-deps
         :name-map name-map
         :present present
         :aliases aliases
         :loaded-set (or loaded-set (make-hash-table :test #'equal)))))))

(defun %load-modules-for-modaliases (idx modaliases &key extra-modules include-defaults)
  "Load modules from cached IDX matching any newly seen MODALIASES (plus defaults when requested)."
  (let ((mod-root (%modidx-root idx))
        (path-deps (%modidx-path-deps idx))
        (name-map (%modidx-name-map idx))
        (present (%modidx-present idx))
        (aliases (%modidx-aliases idx))
        (loaded (%modidx-loaded-set idx))
        (probed (%modidx-probed-modaliases idx))
        (wanted '())
        (wanted-set (make-hash-table :test #'equal))
        (count 0))
    (flet ((want (mod)
             (let ((norm (normalize-module-name mod)))
               (when (and (gethash norm present) (not (gethash norm wanted-set)))
                 (setf (gethash norm wanted-set) t)
                 (push norm wanted)))))
      (when include-defaults
        (setf (%modidx-base-loaded-p idx) t)
        (dolist (m extra-modules) (want m))
        (dolist (fs '("ext4" "btrfs" "xfs" "vfat" "crc32c_generic" "crc32c_intel"
                      "nls_utf8" "nls_cp437" "nls_iso8859_1"
                      "virtio_pci" "virtio_blk" "nvme" "mmc_block" "ahci" "sd_mod"))
          (want fs)))
      (when aliases
        (dolist (ma modaliases)
          (when (and (stringp ma)
                     (> (length ma) 0)
                     (not (gethash ma probed)))
            (setf (gethash ma probed) t)
            (dolist (pair aliases)
              (when (glob-match-p (car pair) ma)
                (want (cdr pair))))))))
    (dolist (mod (nreverse wanted))
      (dolist (rel (resolve-module-load-order mod path-deps name-map))
        (let ((full (concatenate 'string mod-root "/" rel)))
          (when (eq (%insmod-file full loaded) :loaded)
            (incf count)))))
    count))

(defun load-initrd-modules (&key extra-modules loaded-set index modaliases (walk-sysfs t))
  "Load present initramfs modules matching MODALIASES (or /sys/devices when WALK-SYSFS is true)
plus EXTRA-MODULES. Reuses cached INDEX when supplied to avoid re-parsing modules.dep/alias.
Returns (VALUES loaded-count loaded-set index)."
  (let ((idx (or index (%build-initrd-module-index :loaded-set loaded-set))))
    (unless idx
      (return-from load-initrd-modules
        (values 0 (or loaded-set (make-hash-table :test #'equal)) nil)))
    (let* ((ma-list (if (and walk-sysfs (null modaliases))
                        (%collect-sysfs-modaliases)
                        modaliases))
           (count (%load-modules-for-modaliases
                   idx ma-list
                   :extra-modules extra-modules
                   :include-defaults (not (%modidx-base-loaded-p idx)))))
      (values count (%modidx-loaded-set idx) idx))))

(defun %block-topology-signature ()
  "Return a lightweight snapshot of /sys/block disks and their partition entries
so initrd avoids re-reading disk GPT headers when nothing in /sys/block changed."
  (let ((sig '()))
    (dolist (disk (%list-block-disks))
      (let ((parts '())
            (dlen (length disk)))
        (dolist (ent (%list-dir-names (concatenate 'string "/sys/block/" disk)))
          (when (and (> (length ent) dlen)
                     (string= ent disk :end1 dlen))
            (push ent parts)))
        (push (cons disk (sort parts #'string<)) sig)))
    (nreverse sig)))

(defun %list-block-disks ()
  "Return list of top-level non-loop/non-ram block disk names from /sys/block."
  (let ((disks '()))
    (dolist (name (%list-dir-names "/sys/block"))
      (unless (or (and (>= (length name) 4) (string= name "loop" :end1 4))
                  (and (>= (length name) 3) (string= name "ram" :end1 3))
                  (and (>= (length name) 4) (string= name "zram" :end1 4)))
        (push name disks)))
    (sort disks #'string<)))

(defun %scan-gpt-for-root (&key partuuid type-guid)
  "Scan /sys/block disks for a GPT partition matching PARTUUID or TYPE-GUID.
Returns (VALUES dev-path entry) or NIL."
  (let ((want-part (and partuuid (string-downcase partuuid)))
        (want-type (and type-guid (string-downcase type-guid))))
    (dolist (disk (%list-block-disks))
      (let ((dev (concatenate 'string "/dev/" disk)))
        (when (probe-file dev)
          (let* ((head (ignore-errors (%read-file-octets dev (* 34 512))))
                 (entries (and head (parse-gpt-table head))))
            (dolist (ent entries)
              (when (or (and want-part (string= (getf ent :part-guid) want-part))
                        (and (null want-part) want-type
                             (string= (getf ent :type-guid) want-type)))
                (let ((pnode (concatenate 'string "/dev/"
                                          (partition-device-name disk (getf ent :index)))))
                  (when (probe-file pnode)
                    (return-from %scan-gpt-for-root (values pnode ent)))))))))))
  nil)

(defun discover-root-device (cmdline)
  "Resolve the root block device path from parsed CMDLINE or GPT DPS root GUID.
Returns (VALUES dev-path description) or NIL."
  (let ((root-spec (cmdline-value cmdline "root")))
    (cond
      ((and (stringp root-spec)
            (>= (length root-spec) 5)
            (string= root-spec "/dev/" :end1 5))
       (when (probe-file root-spec)
         (values root-spec (format nil "cmdline root=~A" root-spec))))
      ((and (stringp root-spec)
            (>= (length root-spec) 9)
            (string-equal root-spec "PARTUUID=" :end1 9))
       (let ((guid (subseq root-spec 9)))
         (multiple-value-bind (dev ent) (%scan-gpt-for-root :partuuid guid)
           (when dev
             (values dev (format nil "GPT PARTUUID=~A (~A)" guid (or (getf ent :name) "")))))))
      (t
       (let ((dps-guid (host-dps-root-type-guid)))
         (multiple-value-bind (dev ent) (%scan-gpt-for-root :type-guid dps-guid)
           (when dev
             (values dev (format nil "GPT DPS root (~A, partuuid=~A)"
                                 (or (getf ent :name) "root")
                                 (getf ent :part-guid))))))))))

(defun %parse-positive-float (str default)
  (handler-case
      (let* ((*read-eval* nil)
             (val (read-from-string str)))
        (if (and (numberp val) (> val 0)) (float val 1.0d0) default))
    (error () default)))

(defun %split-csv (str)
  (when (and (stringp str) (> (length str) 0))
    (let ((parts '()) (start 0) (len (length str)))
      (loop for i from 0 to len do
        (when (or (= i len) (char= (char str i) #\,))
          (let ((seg (string-trim '(#\Space #\Tab) (subseq str start i))))
            (when (> (length seg) 0) (push seg parts)))
          (setf start (1+ i))))
      (nreverse parts))))

;;; ---------------------------------------------------------------------------
;;; Gear-2 Btrfs OS Generation Boot & Autonomous Rollback
;;; ---------------------------------------------------------------------------

(defun %safe-subvol-char-p (ch)
  (let ((code (char-code ch)))
    (or (<= 48 code 57)   ; 0-9
        (<= 65 code 90)   ; A-Z
        (<= 97 code 122)  ; a-z
        (char= ch #\@)
        (char= ch #\-)
        (char= ch #\_)
        (char= ch #\.)
        (char= ch #\/))))

(defun %safe-btrfs-subvol-p (subvol)
  "Return T when SUBVOL is a safe relative btrfs subvolume path (no leading '/', no '..', no commas)."
  (and (stringp subvol)
       (> (length subvol) 0)
       (<= (length subvol) 256)
       (char/= (char subvol 0) #\/)
       (char/= (char subvol (1- (length subvol))) #\/)
       (not (string= subvol "."))
       (not (search ".." subvol))
       (not (search "//" subvol))
       (every #'%safe-subvol-char-p subvol)))

(defun %subvol-option-token-p (tok)
  (or (and (>= (length tok) 7) (string= tok "subvol=" :end1 7))
      (and (>= (length tok) 9) (string= tok "subvolid=" :end1 9))))

(defun replace-subvol-mount-option (opt-data new-subvol)
  "Replace any existing subvol=... or subvolid=... token in comma-separated OPT-DATA
with subvol=NEW-SUBVOL (or prepend subvol=NEW-SUBVOL when none was present)."
  (unless (and (stringp new-subvol) (> (length new-subvol) 0))
    (return-from replace-subvol-mount-option opt-data))
  (let* ((replacement (concatenate 'string "subvol=" new-subvol))
         (tokens (%split-csv opt-data))
         (replaced nil)
         (out '()))
    (dolist (tok tokens)
      (if (%subvol-option-token-p tok)
          (unless replaced
            (push replacement out)
            (setf replaced t))
          (push tok out)))
    (setf out (nreverse out))
    (unless replaced
      (push replacement out))
    (format nil "~{~A~^,~}" out)))

(defun %extract-subvol-mount-option (opt-data &optional (default "@root"))
  "Extract the existing safe subvol=... value from OPT-DATA, or return DEFAULT."
  (dolist (tok (%split-csv opt-data) default)
    (when (and (> (length tok) 7) (string= tok "subvol=" :end1 7))
      (let ((val (subseq tok 7)))
        (when (%safe-btrfs-subvol-p val)
          (return val))))))

(defun %update-state-plist (state &rest kv-pairs)
  "Return a fresh shallow copy of plist STATE with KV-PAIRS updated."
  (let ((copy (copy-list (if (and (listp state) (evenp (length state))) state nil))))
    (loop for (k v) on kv-pairs by #'cddr
          do (setf (getf copy k) v))
    copy))

(defun %resolve-generation-subvol (id descriptors available-subvols)
  "Look up ID in DESCRIPTORS and return its :SUBVOL when safe and present in AVAILABLE-SUBVOLS."
  (when (stringp id)
    (let ((desc (find id descriptors
                      :key (lambda (d) (and (listp d) (evenp (length d)) (getf d :id)))
                      :test #'string=)))
      (when desc
        (let ((subvol (getf desc :subvol)))
          (when (and (%safe-btrfs-subvol-p subvol)
                     (or (null available-subvols)
                         (member subvol available-subvols :test #'string=)))
            subvol))))))

(defun %mark-unhealthy (state id)
  "Return a fresh deduplicated :UNHEALTHY list from STATE containing ID."
  (let ((existing (copy-list (getf state :unhealthy))))
    (if (and (stringp id) (not (member id existing :test #'string=)))
        (cons id existing)
        existing)))

(defun resolve-os-generation-boot (state descriptors &key available-subvols (default-subvol "@root"))
  "Pure Gear-2 OS generation boot & autonomous rollback state machine.
Returns (VALUES chosen-id chosen-subvol updated-state-or-nil event-plist)."
  (let* ((st (if (and (listp state) (evenp (length state))) state nil))
         (active (getf st :active))
         (known-good (getf st :known-good))
         (trial (getf st :trial))
         (in-trial-p (and (stringp trial) (stringp active) (string= trial active)))
         (active-subvol (%resolve-generation-subvol active descriptors available-subvols))
         (good-subvol (%resolve-generation-subvol known-good descriptors available-subvols)))
    (if in-trial-p
        (let* ((raw-attempts (getf st :trial-boot-attempts))
               (attempts (if (and (integerp raw-attempts) (>= raw-attempts 0)) raw-attempts 0))
               (raw-max (getf st :max-trial-boots))
               (max-boots (max 1 (if (integerp raw-max) raw-max 2)))
               (rollback-good-subvol (and (stringp known-good)
                                          (not (string= known-good trial))
                                          good-subvol)))
          (cond
            ((and (>= attempts max-boots) rollback-good-subvol)
             (let ((updated (%update-state-plist
                             st
                             :active known-good
                             :trial nil
                             :trial-boot-attempts 0
                             :unhealthy (%mark-unhealthy st trial)
                             :last-rollback (list :from trial :to known-good
                                                  :reason :boot-trial-exhausted))))
               (values known-good rollback-good-subvol updated
                       (list :event :os-rolled-back
                             :from trial
                             :to known-good
                             :reason :boot-trial-exhausted))))
            (active-subvol
             (let* ((next-attempt (1+ attempts))
                    (updated (%update-state-plist st :trial-boot-attempts next-attempt)))
               (values active active-subvol updated
                       (list :event :os-trial-boot
                             :id active
                             :attempt next-attempt
                             :max-boots max-boots))))
            (rollback-good-subvol
             (let ((updated (%update-state-plist
                             st
                             :active known-good
                             :trial nil
                             :trial-boot-attempts 0
                             :unhealthy (%mark-unhealthy st trial)
                             :last-rollback (list :from trial :to known-good
                                                  :reason :missing-subvol))))
               (values known-good rollback-good-subvol updated
                       (list :event :os-rolled-back
                             :from trial
                             :to known-good
                             :reason :missing-subvol))))
            (t
             (let ((updated (%update-state-plist
                             st
                             :active nil
                             :trial nil
                             :trial-boot-attempts 0
                             :unhealthy (%mark-unhealthy st trial)
                             :last-rollback (list :from trial :to nil
                                                  :reason :missing-subvol))))
               (values nil default-subvol updated
                       (list :event :os-rolled-back
                             :from trial
                             :to nil
                             :subvol default-subvol
                             :reason :missing-subvol))))))
        (let ((chosen-id (cond
                           (active-subvol active)
                           (good-subvol known-good)
                           (t nil)))
              (chosen-subvol (or active-subvol good-subvol default-subvol)))
          (values chosen-id chosen-subvol nil
                  (list :event :os-boot :id chosen-id :subvol chosen-subvol))))))

(defun %directory-exists-p (path)
  (let ((st (ignore-errors (sb-posix:stat path))))
    (and st (sb-posix:s-isdir (sb-posix:stat-mode st)))))

(defun %read-sexp-safely (path)
  "Read a single pure-data s-expression from PATH with standard syntax and *READ-EVAL* NIL."
  (handler-case
      (when (probe-file path)
        (with-open-file (in path :direction :input :external-format :utf-8)
          (with-standard-io-syntax
            (let ((*read-eval* nil)
                  (*package* (find-package :cl-init)))
              (read in nil nil)))))
    (error (c)
      (record-log :warn :initrd
                  (format nil "Failed reading sexp ~A: ~A" path c))
      nil)))

(defun %write-os-generation-state-atomic (path form)
  "Atomically persist OS generation STATE FORM via PATH.tmp -> sb-posix:rename -> sync(2)."
  (let ((tmp (concatenate 'string path ".tmp")))
    (with-open-file (out tmp
                         :direction :output
                         :if-exists :supersede
                         :if-does-not-exist :create
                         :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-pretty* nil)
              (*print-circle* nil)
              (*print-readably* nil)
              (*package* (find-package :cl-init)))
          (format out "~S~%" form)
          (finish-output out))))
    (sb-posix:rename tmp path)
    (%c-sync)
    path))

(defun %maybe-resolve-btrfs-os-generation (root-dev opt-data)
  "Mount ROOT-DEV top-level (subvolid=5) on /run/btrfs-top, evaluate Gear-2 OS generation
state and autonomous rollback if present, persist any state transition atomically, and
return updated OPT-DATA (or original OPT-DATA on absence/error)."
  (let* ((top-dir "/run/btrfs-top")
         (gen-dir "/run/btrfs-top/@lilac-generations/os-generations")
         (state-path "/run/btrfs-top/@lilac-generations/os-generations/state.sexp")
         (default-subvol (%extract-subvol-mount-option opt-data "@root"))
         (mounted-p nil)
         (result-opt-data opt-data))
    (handler-case
        (unwind-protect
             (progn
               (when (eq (ensure-mount root-dev top-dir "btrfs" 0 "subvolid=5") :mounted)
                 (setf mounted-p t))
               (when (and mounted-p (probe-file state-path))
                 (let ((state (%read-sexp-safely state-path)))
                   (if (and (listp state) (evenp (length state)) (not (null state)))
                       (let ((descriptors '())
                             (available-subvols '()))
                         (dolist (entry (%list-dir-names gen-dir))
                           (let ((entry-dir (concatenate 'string gen-dir "/" entry)))
                             (when (%directory-exists-p entry-dir)
                               (let* ((desc-path (concatenate 'string entry-dir "/generation.sexp"))
                                      (desc (%read-sexp-safely desc-path)))
                                 (when (and (listp desc) (evenp (length desc))
                                            (stringp (getf desc :id))
                                            (stringp (getf desc :subvol)))
                                   (push desc descriptors)
                                   (let ((sv (getf desc :subvol)))
                                     (when (and (%safe-btrfs-subvol-p sv)
                                                (%directory-exists-p
                                                 (concatenate 'string top-dir "/" sv)))
                                       (pushnew sv available-subvols :test #'string=))))))))
                         (when (and (%safe-btrfs-subvol-p default-subvol)
                                    (%directory-exists-p
                                     (concatenate 'string top-dir "/" default-subvol)))
                           (pushnew default-subvol available-subvols :test #'string=))
                         (if available-subvols
                             (multiple-value-bind (chosen-id chosen-subvol updated-state event-info)
                                 (resolve-os-generation-boot
                                  state (nreverse descriptors)
                                  :available-subvols available-subvols
                                  :default-subvol default-subvol)
                               (when updated-state
                                 (handler-case
                                     (%write-os-generation-state-atomic state-path updated-state)
                                   (error (c)
                                     (record-log :warn :initrd
                                                 (format nil "Failed persisting OS generation state ~A: ~A"
                                                         state-path c)))))
                               (let ((ev (getf event-info :event)))
                                 (if (eq ev :os-rolled-back)
                                     (record-log :warn :initrd
                                                 (format nil "OS generation ROLLBACK: ~A -> ~A (subvol=~A, reason=~S)"
                                                         (or (getf event-info :from) "<none>")
                                                         (or (getf event-info :to) "<default>")
                                                         chosen-subvol
                                                         (getf event-info :reason))
                                                 :data event-info)
                                     (record-log :info :initrd
                                                 (format nil "OS generation boot: id=~A subvol=~A event=~S"
                                                         (or chosen-id "<default>")
                                                         chosen-subvol
                                                         ev)
                                                 :data event-info)))
                               (setf result-opt-data
                                     (replace-subvol-mount-option opt-data chosen-subvol)))
                             (record-log :warn :initrd
                                         "No verified btrfs OS subvolumes found on /run/btrfs-top; keeping cmdline rootflags")))
                       (record-log :warn :initrd
                                   (format nil "Ignoring malformed OS generation state at ~A" state-path))))))
          (when mounted-p
            (let ((urc (%c-umount2 top-dir 0)))
              (unless (zerop urc)
                (%c-umount2 top-dir +mnt-detach+)))))
      (error (c)
        (record-log :warn :initrd
                    (format nil "OS generation resolution skipped (~A); falling back to cmdline rootflags" c))))
    result-opt-data))

(defun %exec-switch-root (helper-path newroot real-init)
  "Replace current PID 1 process with HELPER-PATH NEWROOT REAL-INIT via execv(2)."
  (let ((argv (sb-alien:make-alien sb-alien:c-string 4)))
    (setf (sb-alien:deref argv 0) helper-path
          (sb-alien:deref argv 1) newroot
          (sb-alien:deref argv 2) real-init
          (sb-alien:deref argv 3) nil)
    (%c-execv helper-path argv)
    ;; execv only returns on error
    (error "execv(~A ~A ~A) failed: errno=~D" helper-path newroot real-init (%errno))))

(defun %initrd-open-console ()
  (or (ignore-errors
        (open "/dev/console" :direction :output :if-exists :append :if-does-not-exist nil))
      *standard-output*))

(defun %initrd-detect-control-dev (cmdline)
  (or (cmdline-value cmdline "lilac.control_dev")
      (when (probe-file "/dev/virtio-ports/org.lilac.control")
        "/dev/virtio-ports/org.lilac.control")))

(defun %initrd-recovery-shell (cmdline reason)
  "On unrecoverable initrd failure, run a resilient control server on ttyS1/virtio-serial
instead of panicking the kernel."
  (record-log :error :initrd
              (format nil "Entering initrd recovery mode: ~A" reason)
              :data (list :reason reason :disks (%list-block-disks)))
  (let* ((ctrl-dev (%initrd-detect-control-dev cmdline))
         (srv (ignore-errors (start-control-server "/run/cl-init/control.sock")))
         (sup (make-supervisor :socket-server srv :tick-seconds 0.2 :reap-orphans-p t)))
    (setf *supervisor* sup)
    (when (and srv ctrl-dev)
      (attach-control-serial srv ctrl-dev))
    (record-log :warn :initrd
                (format nil "LILAC initrd recovery active (disks=~S control-dev=~A)"
                        (%list-block-disks) (or ctrl-dev "none")))
    (let ((action
            (loop
              (let ((act (handler-case (run-supervisor sup)
                           (error (c)
                             (record-log :error :initrd (format nil "Recovery error: ~A" c))
                             (sleep 0.5)
                             nil))))
                (when act (return act))))))
      (execute-power-action (or action :reboot) :pid 1))))

(defun boot-initrd ()
  "Run lilac-init as Linux initramfs /init (PID 1), mount /sysroot, and switch_root."
  (sb-ext:disable-debugger)
  (setf *boot-monotonic-seconds* (%monotonic-seconds))
  ;; 1. Mount core virtual filesystems before opening /dev/console or /proc/cmdline
  (ensure-mount "proc"     "/proc" "proc"     (logior +ms-nosuid+ +ms-noexec+ +ms-nodev+))
  (ensure-mount "sysfs"    "/sys"  "sysfs"    (logior +ms-nosuid+ +ms-noexec+ +ms-nodev+))
  (ensure-mount "devtmpfs" "/dev"  "devtmpfs" +ms-nosuid+ "mode=0755")
  (ensure-mount "tmpfs"    "/run"  "tmpfs"    (logior +ms-nosuid+ +ms-nodev+) "mode=0755")
  (setf *console-log-stream* (%initrd-open-console))

  (let* ((cmdline (read-kernel-cmdline))
         (kver (or (%read-trimmed-file "/proc/sys/kernel/osrelease") "unknown"))
         (timeout (%parse-positive-float
                   (or (cmdline-value cmdline "lilac.root_timeout") "")
                   *initrd-default-root-timeout*))
         (extra-mods (%split-csv (cmdline-value cmdline "lilac.initrd_modules")))
         (real-init (or (cmdline-value cmdline "lilac.real_init")
                        (cmdline-value cmdline "init")
                        "/usr/local/bin/cl-init"))
         (forced-fstype (cmdline-value cmdline "rootfstype"))
         (rootflags (cmdline-value cmdline "rootflags"))
         (rw-p (not (null (assoc "rw" cmdline :test #'string=))))
         (umon (open-uevent-monitor)))
    (record-log :info :initrd
                (format nil "LILAC cl-init initrd starting (kernel=~A arch=~A)"
                        kver (machine-type)))
    ;; 2. Load storage/bus/fs modules from initramfs (parsing modules.dep/alias once)
    (multiple-value-bind (loaded-n _loaded-set mod-index)
        (load-initrd-modules :extra-modules extra-mods)
      (declare (ignore _loaded-set))
      (record-log :info :initrd
                  (format nil "Initrd loaded ~D kernel module(s)" loaded-n))
      ;; 3. Wait for root block device via poll(2) on netlink uevents (250ms fallback)
      (let* ((deadline (+ (%monotonic-seconds) timeout))
             (ufd (and umon (uevent-monitor-fd umon)))
             (root-spec (cmdline-value cmdline "root"))
             (direct-dev-p (and (stringp root-spec)
                                (>= (length root-spec) 5)
                                (string= root-spec "/dev/" :end1 5)))
             (last-block-sig nil)
             (force-scan t)
             (root-dev nil)
             (root-desc nil))
        (loop
          (let ((sig (unless (or force-scan direct-dev-p)
                       (%block-topology-signature))))
            (when (or force-scan direct-dev-p (not (equal sig last-block-sig)))
              (unless direct-dev-p
                (setf last-block-sig (or sig (%block-topology-signature))))
              (setf force-scan nil)
              (multiple-value-bind (dev desc) (discover-root-device cmdline)
                (when dev
                  (setf root-dev dev root-desc desc)
                  (return)))))
          (let ((now (%monotonic-seconds)))
            (when (>= now deadline)
              (return))
            (let ((wait-ms (max 1 (min 250 (round (* 1000.0d0 (- deadline now)))))))
              (if (and (integerp ufd) (>= ufd 0))
                  (let ((ready (poll-fds (list ufd) wait-ms)))
                    (when (> ready 0)
                      (let ((new-modaliases '())
                            (saw-block nil))
                        (poll-uevent-monitor
                         umon
                         (lambda (ev)
                           (when (eq (getf ev :subsystem) :block)
                             (setf saw-block t))
                           (let* ((props (getf ev :properties))
                                  (ma (cdr (assoc "MODALIAS" props :test #'string=))))
                             (when (and (null ma)
                                        (eq (getf ev :action) :add)
                                        (stringp (getf ev :devpath)))
                               (setf ma (%read-trimmed-file
                                         (concatenate 'string "/sys" (getf ev :devpath) "/modalias"))))
                             (when (and (stringp ma) (> (length ma) 0))
                               (push ma new-modaliases)))))
                        (when saw-block
                          (setf force-scan t))
                        (when (and new-modaliases mod-index)
                          (let ((newly-loaded
                                  (load-initrd-modules :index mod-index
                                                       :modaliases (nreverse new-modaliases)
                                                       :walk-sysfs nil)))
                            (when (> newly-loaded 0)
                              (setf force-scan t)))))))
                  (sleep (/ wait-ms 1000.0d0))))))
        (ignore-errors (close-uevent-monitor umon))
        (unless root-dev
          (%initrd-recovery-shell cmdline
                                  (format nil "Root block device not found within ~,1Fs" timeout)))
        ;; Restore before even the temporary generation-selection mount.
        (handler-case (%initrd-resume cmdline root-dev)
          (error (e)
            (return-from boot-initrd (%initrd-recovery-shell cmdline (princ-to-string e)))))
        ;; 4. Probe filesystem type & mount /sysroot
        (let* ((probed-fs (or forced-fstype
                              (let ((head (ignore-errors (%read-file-octets root-dev 66048))))
                                (and head (detect-filesystem-type head)))
                              "ext4")))
          (multiple-value-bind (opt-flags opt-data) (parse-mount-options rootflags)
            (when (string= probed-fs "btrfs")
              (setf opt-data (%maybe-resolve-btrfs-os-generation root-dev opt-data)))
            (let ((flags (if rw-p
                             (logandc2 opt-flags +ms-rdonly+)
                             (logior opt-flags +ms-rdonly+))))
              (record-log :info :initrd
                          (format nil "Mounting root ~A (~A, ~A, data=~A) onto /sysroot"
                                  root-dev probed-fs root-desc (or opt-data "none")))
              (let ((res (ensure-mount root-dev "/sysroot" probed-fs flags opt-data)))
                (when (eq res :failed)
                  (%initrd-recovery-shell cmdline
                                          (format nil "Failed to mount ~A (~A) onto /sysroot"
                                                  root-dev probed-fs)))))))
          ;; 5. Verify target init & switch_root as PID 1
          (let ((full-init (concatenate 'string "/sysroot" real-init)))
            (unless (probe-file full-init)
              (%initrd-recovery-shell cmdline
                                      (format nil "Target init missing on /sysroot: ~A" full-init)))
            (record-log :info :initrd
                        (format nil "Switching root -> /sysroot (~A) in ~,2Fs"
                                real-init (- (%monotonic-seconds) *boot-monotonic-seconds*)))
            (when *console-log-stream*
              (ignore-errors (force-output *console-log-stream*)))
            (handler-case
                (%exec-switch-root *switch-root-helper-path* "/sysroot" real-init)
              (error (c)
                (%initrd-recovery-shell cmdline (princ-to-string c)))))))))

(defun %resolve-fstab-source (source)
  "Resolve PARTUUID=... or direct /dev/... / virtual source for mount-fstab."
  (cond
    ((and (stringp source)
          (>= (length source) 9)
          (string-equal source "PARTUUID=" :end1 9))
     (%scan-gpt-for-root :partuuid (subseq source 9)))
    (t source)))

(defun mount-fstab (&optional (path "/etc/fstab"))
  "Mount non-root, non-swap, non-noauto entries from /etc/fstab (e.g. btrfs @home, @var-log, @lilac-generations, /efi).
Returns number of newly mounted filesystems."
  (unless (probe-file path)
    (return-from mount-fstab 0))
  (let* ((text (handler-case
                   (with-open-file (in path :direction :input)
                     (let ((s (make-string-output-stream)))
                       (loop for l = (read-line in nil nil) while l do (write-line l s))
                       (get-output-stream-string s)))
                 (error () "")))
         (entries (parse-fstab text))
         (mounted 0))
    (dolist (ent entries mounted)
      (let ((target (getf ent :target))
            (fstype (getf ent :fstype))
            (source (getf ent :source))
            (options (getf ent :options)))
        (unless (or (string= target "/")
                    (string= target "none")
                    (string= fstype "swap"))
          (multiple-value-bind (flags data noauto nofail) (parse-mount-options options)
            (declare (ignore nofail))
            (unless noauto
              (let ((dev (%resolve-fstab-source source)))
                (if dev
                    (when (eq (ensure-mount dev target fstype flags data) :mounted)
                      (incf mounted))
                    (record-log :warn :init
                                (format nil "fstab source not found for ~A: ~A" target source)))))))))))
