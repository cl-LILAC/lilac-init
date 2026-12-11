(asdf:defsystem "cl-init"
  :description "Minimal Common Lisp PID 1 and system supervisor for Linux"
  :version "0.1.0"
  :serial t
  :components
  ((:module "lisp"
    :serial t
    :components
    ((:file "package")
     (:file "log")
     (:file "service")
     (:file "protocol")
     (:file "main")))))
