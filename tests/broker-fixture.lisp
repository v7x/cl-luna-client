(in-package #:luna)

;; This entry point is linked only into the disposable integration executable.
;; The namespace test uses a root controller. Without a namespace, only the
;; fixture's own UID can administer it. Data requests always use SO_PEERCRED.
(defun broker-test-main ()
  (setup-broker-signals)
  (handler-case
      (destructuring-bind (file &optional mode) (uiop:command-line-arguments)
        (protect-broker-process)
        (when (zerop (sb-posix:getuid)) (fail "Run the test broker unprivileged"))
        (multiple-value-bind (uid path profiles) (read-broker-config file)
          (cond ((null mode) (check-broker-uid uid))
                ((equal mode "--single-uid")
                 (setf (symbol-function 'control-peer-authorized-p)
                       (lambda (peer) (= (sb-posix:getuid) (broker-peer-uid peer)))))
                (t (fail "Unknown test broker mode")))
          (let ((instance (make-broker-instance :login "fixture" :uid uid :path path :profiles profiles))
                (control (namestring (merge-pathnames "control.sock" path))))
            (call-with-broker-socket
             path (lambda (data)
                    (call-with-broker-socket control (lambda (admin) (daemon-loop instance data admin))
                                             :mode #o600))))))
    (serious-condition () (sb-ext:exit :code 1))))
