(asdf:defsystem "luna"
  :defsystem-depends-on ("autolith-asdf")
  :class autolith-asdf:system
  :version "0.1.0"
  :depends-on ("autolith-manager" "cl-luna-client")
  :capabilities ("tool")
  :activate "luna-lode:activate"
  :components ((:module "lode"
                :serial t
                :components ((:file "package") (:file "config") (:file "commands")
                             (:file "inputs") (:file "transport") (:file "tools")))))
