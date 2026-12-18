(in-package #:cl-init)

;;; ---------------------------------------------------------------------------
;;; Per-Slot Core Generations & Automatic Rollback Store (Pillar 2)
;;;
;;; On-disk layout under *GENERATIONS-ROOT* (default /var/lib/lilac/generations):
;;;   <root>/<slot>/state.sexp           -- atomic active/known-good/trial/unhealthy record
;;;   <root>/<slot>/<id>/generation.sexp -- immutable pure-data generation descriptor
;;;
;;; Every read binds *READ-EVAL* strictly NIL; every state write uses temp+rename
;;; so power loss can never leave a half-written state file.
;;; ---------------------------------------------------------------------------

(defparameter *generations-root* "/var/lib/lilac/generations"
  "Root directory storing per-slot generation descriptors and state.")

(defconstant +default-max-trial-failures+ 2)
(defconstant +default-grace-seconds+ 15.0)

(define-condition generation-error (error)
  ((slot    :initarg :slot    :reader generation-error-slot    :initform nil)
   (id      :initarg :id      :reader generation-error-id      :initform nil)
   (code    :initarg :code    :reader generation-error-code    :initform :generation-error)
   (message :initarg :message :reader generation-error-message :initform ""))
  (:report (lambda (c stream)
             (format stream "Generation error (~S ~S): ~A"
                     (generation-error-slot c)
                     (generation-error-id c)
                     (generation-error-message c)))))

;;; ---------------------------------------------------------------------------
;;; Safe path slugs & pure-data sexp I/O
;;; ---------------------------------------------------------------------------

(defun %valid-slug-char-p (ch)
  (let ((code (char-code ch)))
    (or (<= 48 code 57)   ; 0-9
        (<= 65 code 90)   ; A-Z
        (<= 97 code 122)  ; a-z
        (char= ch #\-)
        (char= ch #\_)
        (char= ch #\.))))

(defun %validate-slug (str kind)
  (unless (and (stringp str)
               (> (length str) 0)
               (<= (length str) 128)
               (not (string= str "."))
               (not (search ".." str))
               (every #'%valid-slug-char-p str))
    (error 'generation-error
           :code :invalid-generation-slug
           :message (format nil "Invalid ~A slug: ~S" kind str)))
  str)

(defun %slot->slug (slot)
  (let* ((sym (cond
                ((keywordp slot) slot)
                ((and (symbolp slot) (not (null slot)))
                 (intern (string-upcase (symbol-name slot)) :keyword))
                ((and (stringp slot) (> (length slot) 0))
                 (intern (string-upcase slot) :keyword))
                (t
                 (error 'generation-error
                        :slot slot
                        :code :invalid-generation-slot
                        :message (format nil "Invalid generation slot: ~S" slot)))))
         (slug (string-downcase (symbol-name sym))))
    (%validate-slug slug "slot")
    (values sym slug)))

(defun %slot-dir (slot &optional (root *generations-root*))
  (multiple-value-bind (sym slug) (%slot->slug slot)
    (values (format nil "~A/~A" (string-right-trim "/" root) slug) sym slug)))

(defun %slot-state-path (slot &optional (root *generations-root*))
  (format nil "~A/state.sexp" (%slot-dir slot root)))

(defun %generation-file-path (slot id &optional (root *generations-root*))
  (%validate-slug id "generation id")
  (format nil "~A/~A/generation.sexp" (%slot-dir slot root) id))

(defun %read-sexp-file (path)
  "Read a single pure-data s-expression from PATH with *READ-EVAL* strictly NIL."
  (when (probe-file path)
    (with-open-file (in path :direction :input :external-format :utf-8)
      (let ((*read-eval* nil)
            (*package* (find-package :cl-init)))
        (read in nil nil)))))

(defun %write-sexp-file-atomic (path form)
  "Write FORM to PATH atomically via sibling temp file + rename."
  (let ((tmp (format nil "~A.tmp.~D" path (sb-posix:getpid))))
    (ensure-directories-exist path)
    (with-open-file (out tmp
                         :direction :output
                         :if-exists :supersede
                         :if-does-not-exist :create
                         :external-format :utf-8)
      (let ((*print-pretty* nil)
            (*print-circle* nil)
            (*print-readably* nil)
            (*package* (find-package :cl-init)))
        (format out "~S~%" form)
        (finish-output out)))
    (rename-file tmp path)
    path))

;;; ---------------------------------------------------------------------------
;;; Descriptor & state reading
;;; ---------------------------------------------------------------------------

(defun %validate-generation-descriptor (slot id form)
  (unless (and (listp form) (evenp (length form)))
    (error 'generation-error :slot slot :id id :code :invalid-generation
           :message (format nil "Malformed generation descriptor for ~S/~A" slot id)))
  (let ((cmd (getf form :command)))
    (unless (and (consp cmd) (every #'stringp cmd))
      (error 'generation-error :slot slot :id id :code :invalid-generation
             :message (format nil "Generation ~S/~A missing valid :command list" slot id))))
  form)

(defun read-generation-descriptor (slot id &key (root *generations-root*) (errorp nil))
  "Read and validate generation.sexp for SLOT/ID, returning its plist or NIL."
  (let* ((path (%generation-file-path slot id root))
         (form (handler-case (%read-sexp-file path)
                 (error (c)
                   (if errorp
                       (error 'generation-error :slot slot :id id :code :invalid-generation
                              :message (princ-to-string c))
                       nil)))))
    (cond
      (form (%validate-generation-descriptor slot id form))
      (errorp
       (error 'generation-error :slot slot :id id :code :generation-not-found
              :message (format nil "No generation ~A in slot ~S" id slot)))
      (t nil))))

(defun %list-subdir-names (dir)
  (let ((names '())
        (clean (string-right-trim "/" dir)))
    (when (probe-file clean)
      (dolist (entry (directory (make-pathname :directory (append (pathname-directory (pathname (format nil "~A/" clean)))
                                                                  (list :wild))
                                               :name nil :type nil)))
        (let* ((s (string-right-trim "/" (namestring entry)))
               (slash (position #\/ s :from-end t))
               (base (if slash (subseq s (1+ slash)) s)))
          (when (and (> (length base) 0)
                     (every #'%valid-slug-char-p base)
                     (not (string= base "."))
                     (not (string= base "..")))
            (push base names)))))
    (sort names #'string<)))

(defun list-generation-slots (&key (root *generations-root*))
  "Return sorted list of keyword slot names present under ROOT."
  (mapcar (lambda (s) (intern (string-upcase s) :keyword))
          (%list-subdir-names root)))

(defun read-slot-state (slot &key (root *generations-root*))
  "Return normalized state plist for SLOT (synthesizing defaults if state.sexp absent)."
  (multiple-value-bind (dir sym) (%slot-dir slot root)
    (declare (ignore dir))
    (let* ((raw (ignore-errors (%read-sexp-file (%slot-state-path sym root))))
           (state (if (and (listp raw) (evenp (length raw))) raw nil)))
      (list :slot sym
            :active (getf state :active)
            :known-good (getf state :known-good)
            :trial (getf state :trial)
            :trial-failures (or (getf state :trial-failures) 0)
            :max-trial-failures (or (getf state :max-trial-failures) +default-max-trial-failures+)
            :grace-seconds (or (getf state :grace-seconds) +default-grace-seconds+)
            :unhealthy (copy-list (getf state :unhealthy))))))

(defun write-slot-state (slot state &key (root *generations-root*))
  (multiple-value-bind (_dir sym) (%slot-dir slot root)
    (declare (ignore _dir))
    (let ((normalized (list :slot sym
                            :active (getf state :active)
                            :known-good (getf state :known-good)
                            :trial (getf state :trial)
                            :trial-failures (or (getf state :trial-failures) 0)
                            :max-trial-failures (or (getf state :max-trial-failures)
                                                    +default-max-trial-failures+)
                            :grace-seconds (or (getf state :grace-seconds)
                                               +default-grace-seconds+)
                            :unhealthy (getf state :unhealthy))))
      (%write-sexp-file-atomic (%slot-state-path sym root) normalized)
      normalized)))

(defun %generation-snapshot (slot-sym id desc state)
  (let* ((active-p (and (stringp (getf state :active))
                        (string= id (getf state :active))))
         (good-p (and (stringp (getf state :known-good))
                      (string= id (getf state :known-good))))
         (trial-p (and (stringp (getf state :trial))
                       (string= id (getf state :trial))))
         (unhealthy-p (and (member id (getf state :unhealthy) :test #'string=) t))
         (status (cond
                   (trial-p :trial)
                   (unhealthy-p :unhealthy)
                   (good-p :known-good)
                   (t :available))))
    (list :slot slot-sym
          :id id
          :command (getf desc :command)
          :description (or (getf desc :description) "")
          :status status
          :active-p active-p
          :known-good-p good-p
          :trial-p trial-p
          :unhealthy-p unhealthy-p
          :created-at (getf desc :created-at)
          :metadata (getf desc :metadata))))

(defun list-generations (&key slot (root *generations-root*))
  "Return generation snapshot plists for SLOT (or all slots under ROOT if SLOT is NIL)."
  (let ((slots (if slot
                   (multiple-value-bind (_d sym) (%slot-dir slot root)
                     (declare (ignore _d))
                     (list sym))
                   (list-generation-slots :root root)))
        (acc '()))
    (dolist (s slots)
      (let* ((dir (%slot-dir s root))
             (state (read-slot-state s :root root))
             (ids (%list-subdir-names dir)))
        (dolist (id ids)
          (let ((desc (read-generation-descriptor s id :root root :errorp nil)))
            (when desc
              (push (%generation-snapshot s id desc state) acc))))))
    (nreverse acc)))

(defun resolve-active-generation (slot &key (root *generations-root*))
  "Return (VALUES id command state-plist) for SLOT's active generation, or NIL if none."
  (when slot
    (let* ((state (read-slot-state slot :root root))
           (active (or (getf state :active) (getf state :known-good))))
      (when (stringp active)
        (let ((desc (read-generation-descriptor slot active :root root :errorp nil)))
          (when desc
            (values active (getf desc :command) state)))))))

;;; ---------------------------------------------------------------------------
;;; Slot Transitions: Activate, Promote (Confirm Healthy), Rollback, Trial Fault
;;; ---------------------------------------------------------------------------

(defun activate-generation (slot id &key (trial t) grace-seconds max-trial-failures
                                      (root *generations-root*) (supervisor *supervisor*))
  "Activate generation ID for SLOT (as a trial by default), persist state, emit event,
and restart any registered service bound to SLOT. Returns the updated generation snapshot."
  (multiple-value-bind (_d sym) (%slot-dir slot root)
    (declare (ignore _d))
    (%validate-slug id "generation id")
    (let* ((desc (read-generation-descriptor sym id :root root :errorp t))
           (state (read-slot-state sym :root root))
           (good (getf state :known-good))
           (already-good (and (stringp good) (string= good id)))
           (effective-trial (and trial (not already-good)))
           (unhealthy (remove id (getf state :unhealthy) :test #'string=)))
      (setf (getf state :active) id
            (getf state :trial) (if effective-trial id nil)
            (getf state :trial-failures) 0
            (getf state :unhealthy) unhealthy)
      (when (and grace-seconds (realp grace-seconds) (> grace-seconds 0))
        (setf (getf state :grace-seconds) (float grace-seconds 1.0d0)))
      (when (and max-trial-failures (integerp max-trial-failures) (>= max-trial-failures 1))
        (setf (getf state :max-trial-failures) max-trial-failures))
      ;; If no known-good exists yet and non-trial activation requested, seed known-good
      (when (and (null good) (not effective-trial))
        (setf (getf state :known-good) id))
      (write-slot-state sym state :root root)
      (record-log :info :generation
                  (format nil "Activated generation ~S/~A (trial=~A)" sym id effective-trial)
                  :data (list :slot sym :id id :trial-p effective-trial))
      (when supervisor
        (emit-event supervisor :generation :generation-activated
                    (list :slot sym :id id :trial-p effective-trial))
        (%restart-services-for-slot supervisor sym))
      (%generation-snapshot sym id desc state))))

(defun confirm-generation-healthy (slot &key (reason :explicit-confirm)
                                          (expected-trial nil expected-trial-p)
                                          (root *generations-root*) (supervisor *supervisor*))
  "Promote SLOT's active/trial generation to :KNOWN-GOOD and persist state."
  (multiple-value-bind (_d sym) (%slot-dir slot root)
    (declare (ignore _d))
    (let* ((state (read-slot-state sym :root root))
           (active (getf state :active)))
      ;; An earlier service instance can outlive a slot transition. Only
      ;; promote the trial that actually survived its grace period.
      (when (and expected-trial-p
                 (not (and (stringp expected-trial)
                           (equal expected-trial active)
                           (equal expected-trial (getf state :trial)))))
        (return-from confirm-generation-healthy nil))
      (unless (stringp active)
        (error 'generation-error :slot sym :code :no-active-generation
               :message (format nil "Slot ~S has no active generation to confirm" sym)))
      (let ((desc (read-generation-descriptor sym active :root root :errorp t)))
        (setf (getf state :known-good) active
              (getf state :trial) nil
              (getf state :trial-failures) 0
              (getf state :unhealthy) (remove active (getf state :unhealthy) :test #'string=))
        (write-slot-state sym state :root root)
        (record-log :info :generation
                    (format nil "Promoted generation ~S/~A to known-good (~S)" sym active reason)
                    :data (list :slot sym :id active :reason reason))
        (when supervisor
          (emit-event supervisor :generation :generation-promoted
                      (list :slot sym :id active :reason reason)))
        (%generation-snapshot sym active desc state)))))

(defun rollback-generation (slot &key id (reason :manual-rollback)
                                   (root *generations-root*) (supervisor *supervisor*))
  "Roll SLOT back to its :KNOWN-GOOD generation (or explicit ID), persist state,
emit :GENERATION-ROLLED-BACK, and restart any bound service."
  (multiple-value-bind (_d sym) (%slot-dir slot root)
    (declare (ignore _d))
    (let* ((state (read-slot-state sym :root root))
           (old-active (getf state :active))
           (target (or id (getf state :known-good))))
      (unless (stringp target)
        (error 'generation-error :slot sym :code :no-known-good-generation
               :message (format nil "Slot ~S has no known-good generation to roll back to" sym)))
      (read-generation-descriptor sym target :root root :errorp t)
      (when (and (stringp old-active)
                 (not (string= old-active target))
                 (not (eq reason :manual-rollback)))
        (pushnew old-active (getf state :unhealthy) :test #'string=))
      (setf (getf state :active) target
            (getf state :trial) nil
            (getf state :trial-failures) 0)
      (write-slot-state sym state :root root)
      (record-log :warn :generation
                  (format nil "Rolled back slot ~S from ~A to ~A (~S)"
                          sym (or old-active "<none>") target reason)
                  :data (list :slot sym :from old-active :to target :reason reason))
      (when supervisor
        (emit-event supervisor :generation :generation-rolled-back
                    (list :slot sym :from old-active :to target :reason reason))
        (%restart-services-for-slot supervisor sym))
      (list :slot sym :from old-active :to target :rolled-back t))))

(defun %record-trial-failure-and-maybe-rollback (sup svc reason &key (root *generations-root*))
  "If SVC is running a trial generation, increment persisted trial failures and auto-rollback
to known-good once max-trial-failures is reached. Returns T if an automatic rollback occurred."
  (let ((slot (service-generation-slot svc)))
    (unless slot
      (return-from %record-trial-failure-and-maybe-rollback nil))
    (let* ((state (read-slot-state slot :root root))
           (active (getf state :active))
           (trial (getf state :trial))
           (good (getf state :known-good)))
      (when (and (stringp trial)
                 (stringp active)
                 (string= active trial)
                 (equal trial (service-active-generation svc)))
        (let* ((failures (1+ (or (getf state :trial-failures) 0)))
               (limit (or (getf state :max-trial-failures) +default-max-trial-failures+)))
          (setf (getf state :trial-failures) failures)
          (write-slot-state slot state :root root)
          (record-log :warn :generation
                      (format nil "Trial generation ~S/~A faulted (~D/~D): ~S"
                              slot trial failures limit reason)
                      :data (list :slot slot :id trial :failures failures :limit limit :reason reason))
          (when (and (>= failures limit)
                     (stringp good)
                     (not (string= good trial))
                     (read-generation-descriptor slot good :root root :errorp nil))
            (rollback-generation slot :reason reason :root root :supervisor sup)
            t))))))

(defgeneric emit-event (supervisor topic event-name data)
  (:documentation "Emit a structured event envelope to any subscribed control clients."))

(defgeneric %restart-services-for-slot (supervisor slot)
  (:documentation "Restart any active/failed/backoff service bound to generation SLOT.")
  (:method (supervisor slot)
    (declare (ignore supervisor slot))
    nil))
