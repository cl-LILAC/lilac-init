(in-package #:cl-init)

(defun %current-pid ()
  #+sbcl (sb-posix:getpid)
  #-sbcl -1)

(defun cl-init-main (&key dry-run)
  "Entrypoint for the standalone cl-init SBCL image.
In Milestone 0, supports --dry-run / non-PID-1 smoke execution; real Linux PID 1
mount/reap/socket/supervision bring-up lands in Milestone 1."
  (let ((pid (%current-pid)))
    (record-log :info :init
                (format nil "cl-init starting (pid=~D dry-run=~A)" pid (not (null dry-run)))
                :data (list :pid pid :dry-run (not (null dry-run))))
    (cond
      ((or dry-run (not (= pid 1)))
       (format t "~&cl-init: running in non-PID-1 / dry-run mode (pid=~D, services=~D)~%"
               pid (hash-table-count *services*))
       :dry-run-ok)
      (t
       (error "Real PID 1 boot loop is scheduled for Milestone 1.")))))
