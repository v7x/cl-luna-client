(in-package #:luna)

;; Isolated PTY/HTTPS tests on hosts without subordinate UID support. Replace
;; only the startup refusal, leaving the kernel peer check on every request.
(setf (symbol-function 'check-broker-uid)
      (lambda (uid)
        (unless (and (plusp (sb-posix:getuid)) (typep uid '(integer 1 4294967294)))
          (fail "Invalid test UID"))))
