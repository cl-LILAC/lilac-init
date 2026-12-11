(in-package #:cl-init)

(defun %current-pid ()
  (sb-posix:getpid))

(defun cl-init-main (&key dry-run socket-path (serve nil))
  "Entrypoint for the standalone cl-init SBCL image.
- Default non-PID-1 smoke call (`:dry-run t :serve nil`) verifies init state and returns.
- With `:dry-run t :serve t :socket-path \"/tmp/cl-init.sock\"`, runs the real
  supervisor + Unix control socket loop unprivileged on the host.
- Real PID 1 early-boot mounts/reboot syscalls land in Slice 2."
  (let ((pid (%current-pid)))
    (record-log :info :init
                (format nil "cl-init starting (pid=~D dry-run=~A serve=~A)"
                        pid (not (null dry-run)) (not (null serve)))
                :data (list :pid pid :dry-run (not (null dry-run)) :serve (not (null serve))))
    (cond
      ((and (or dry-run (not (= pid 1))) (not serve))
       (format t "~&cl-init: running in non-PID-1 / dry-run mode (pid=~D, services=~D)~%"
               pid (hash-table-count *services*))
       :dry-run-ok)
      ((or dry-run (not (= pid 1)))
       (let* ((path (or socket-path
                        (format nil "/tmp/cl-init-~D.sock" pid)))
              (srv (start-control-server path))
              (sup (make-supervisor :socket-server srv)))
         (setf *supervisor* sup)
         (unwind-protect
              (run-supervisor sup)
           (stop-control-server srv)
           (setf *supervisor* nil))))
      (t
       (error "Real PID 1 boot loop (mount/reboot syscalls) is scheduled for Slice 2.")))))
