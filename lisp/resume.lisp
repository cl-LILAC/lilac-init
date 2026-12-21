(in-package #:cl-init)

;;; Only the initramfs can safely attempt restore. A normal boot never
;;; touches a swap header unless an explicit, dedicated partition was named.
(defun %resume-guid (cmdline)
  (let ((spec (cmdline-value cmdline "lilac.resume")))
    (when spec
      (unless (and (stringp spec) (= 45 (length spec))
                   (string-equal "PARTUUID=" spec :end2 9)
                   (loop for i from 9 below 45
                         for c = (char spec i)
                         always (if (member i '(17 22 27 32))
                                    (char= c #\-)
                                    (digit-char-p c 16)))
                   (not (string= spec "00000000-0000-0000-0000-000000000000" :start1 9))
                   (= 1 (count "lilac.resume" cmdline :key #'car :test #'equal))
                   (not (some (lambda (key) (cmdline-value cmdline key))
                              '("resume" "resume_offset" "noresume" "nohibernate" "hibernate"))))
        (error "Expected only lilac.resume=PARTUUID=<swap partition GUID>"))
      (string-downcase (subseq spec 9)))))

(defun %resume-partition (root guid)
  ;; Limit the search to the disk containing the already resolved root.
  ;; An attached USB clone must not redirect a restore by duplicating a GUID.
  (let* ((root-name (file-namestring root))
         (disk (find-if (lambda (name)
                          (probe-file (format nil "/sys/block/~A/~A/partition" name root-name)))
                        (%list-block-disks))))
    (unless (and disk (equal "0" (%read-trimmed-file (format nil "/sys/block/~A/removable" disk))))
      (error "Resume requires a fixed GPT root disk"))
    (let* ((size (parse-integer (%read-trimmed-file
                                 (format nil "/sys/block/~A/queue/logical_block_size" disk))))
           (entries (when (member size '(512 4096))
                      (parse-gpt-table (%read-file-octets (format nil "/dev/~A" disk) (* 34 size))
                                       :sector-size size)))
           (entry (find guid entries :key (lambda (p) (getf p :part-guid)) :test #'equal)))
      (unless (and (equal "0657fd6d-a4ab-43c4-84e5-0933c84b4f4f" (getf entry :type-guid))
                   (= 1 (count guid entries :key (lambda (p) (getf p :part-guid)) :test #'equal)))
        (error "Missing or ambiguous GPT Linux swap partition"))
      (let* ((name (partition-device-name disk (getf entry :index)))
             (path (format nil "/dev/~A" name))
             (dev (%read-trimmed-file (format nil "/sys/block/~A/~A/dev" disk name))))
        (unless (and dev (probe-file path) (not (equal root-name name)))
          (error "Invalid resume device"))
        (values path dev)))))

(defun %write-resume (dev)
  (with-open-file (out "/sys/power/resume" :direction :output
                       :if-exists :overwrite :if-does-not-exist :error)
    (write-line dev out))
  (unless (equal dev (%read-trimmed-file "/sys/power/resume"))
    (error "Kernel did not configure the resume partition")))

(sb-alien:define-alien-routine ("getpagesize" %page-size) sb-alien:int)
(sb-alien:define-alien-routine ("swapon" %swapon) sb-alien:int
  (path sb-alien:c-string) (flags sb-alien:int))

(defun %attempt-resume (dev header offset writer)
  ;; Even a read-only Btrfs mount may replay the log. If an image is
  ;; present and software_resume returns, stop before mounting anything.
  (unless (equal "0" offset) (error "Resume requires a zero page offset"))
  (let* ((end (length header))
         (magic (subseq header (- end 10))))
    (cond
      ((equalp magic (sb-ext:string-to-octets "SWAPSPACE2"))
       (funcall writer dev))
      ((equalp magic (sb-ext:string-to-octets (format nil "S1SUSPEND~C" #\Nul)))
       (funcall writer dev)
       (error "Hibernation image restore failed"))
      (t (error "Unrecognized swap header")))))

(defun %initrd-resume (cmdline root)
  (let ((guid (%resume-guid cmdline)))
    (when guid
      (multiple-value-bind (path dev) (%resume-partition root guid)
        (let* ((size (%page-size)) (header (%read-file-octets path size)))
          (unless (= size (length header)) (error "Short swap header"))
          (%attempt-resume dev header (%read-trimmed-file "/sys/power/resume_offset")
                           #'%write-resume))
        ;; The original kernel resumes with its own swap state. Only a
        ;; cold boot reaches this point. /run travels through switch_root.
        (if (zerop (%swapon path 0))
            (with-open-file (out "/run/lilac-resume" :direction :output :if-exists :error)
              (format out "~A ~A~%" path dev))
            (record-log :warn :initrd "Resume swap activation failed, disk sleep disabled"))))))
