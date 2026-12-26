(in-package #:luna)

(defun start-broker (file &key daemon)
  (protect-broker-process)
  (if daemon
      (call-with-daemon-instance file #'run-broker-daemon)
      (multiple-value-bind (uid path profiles) (broker-config file)
        (call-with-foreground-guard
         file path
         (lambda ()
           (with-broker-terminal ()
             (call-with-broker-socket path (lambda (listener) (broker-loop listener uid profiles)))))))))

(defun broker-main ()
  (let* ((args (uiop:command-line-arguments))
         (daemon (equal (first args) "--daemon")))
    (unless (and (= (length args) (if daemon 2 1)) (not (equal args '("--help"))))
      (write-line "Usage: luna-broker /absolute/path/broker.json")
      (write-line "       luna-broker --daemon /etc/luna-broker/LOGIN.json")
      (sb-ext:exit :code (if (equal args '("--help")) 0 2)))
    (setup-broker-signals)
    (handler-case (start-broker (if daemon (second args) (first args)) :daemon daemon)
      (serious-condition ()
        (write-line "luna-broker stopped. Check service UID, protected config, socket directory and mode."
                    *error-output*)
        (sb-ext:exit :code 1)))
    (sb-ext:exit :code 0)))
