(in-package #:luna)

(defun broker-main ()
  (let ((args (uiop:command-line-arguments)))
    (unless (and (= (length args) 2) (equal (first args) "--daemon"))
      (write-line "Start the service with systemctl start luna-broker@LOGIN.service.")
      (write-line "Manage sessions with luna-brokerctl.")
      (sb-ext:exit :code (if (equal args '("--help")) 0 2)))
    (setup-broker-signals)
    (handler-case
        (progn
          (protect-broker-process)
          (call-with-daemon-instance (second args) #'run-broker-daemon))
      (serious-condition ()
        (write-line "luna-broker stopped. Check service identity, configuration and runtime directory."
                    *error-output*)
        (sb-ext:exit :code 1)))
    (sb-ext:exit :code 0)))
