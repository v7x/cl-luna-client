(asdf:defsystem "luna-lode-tests"
  :depends-on ("luna")
  :serial t
  :components ((:file "lode/commands-tests") (:file "lode/transport-tests")
               (:file "lode/tests"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :luna-lode :run-tests)))
