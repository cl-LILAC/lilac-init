(asdf:defsystem "cl-init"
  :description "Minimal Common Lisp PID 1 and system supervisor for Linux"
  :version "0.2.0"
  :depends-on ("sb-posix" "sb-bsd-sockets")
  :serial t
  :components
  ((:module "lisp"
    :serial t
    :components
    ((:file "package")
     (:file "log")
     (:file "service")
     (:file "linux")
     (:file "uevent")
     (:file "manifest")
     (:file "generations")
     (:file "supervisor")
     (:file "protocol")
     (:file "socket")
     (:file "initrd")
     (:file "resume")
     (:file "main")))))
