(in-package #:luna)

(defun test-instance-accounts ()
  (let* ((client (split #\: "alice:x:1001:1001::/home/alice:/bin/sh"))
         (service (split #\: "luna-alice:x:301:302::/:/usr/sbin/nologin"))
         (group (split #\: "luna-alice:x:302:alice"))
         (passwd (list client service)))
    (assert (equal '(1001 301 302)
                   (multiple-value-list (instance-ids "alice" passwd (list group)))))
    (flet ((reject (rows groups)
             (assert (handler-case (progn (instance-ids "alice" rows groups) nil)
                       (luna-error () t)))))
      (dolist (extra '("alice:x:1002:1002::/:/bin/sh" "bob:x:01001:1002::/:/bin/sh"
                       "bob:x:301:1002::/:/bin/sh" "bob:x:1002:302::/:/bin/sh"))
        (reject (cons (split #\: extra) passwd) (list group)))
      (reject (list client (split #\: "luna-alice:x:301:302::/:/bin/sh")) (list group))
      (reject passwd (list group (split #\: "other:x:302:bob")))
      (reject passwd (list group (split #\: "other:x:303:bob,luna-alice")))
      (reject passwd (list (split #\: "luna-alice:x:302:alice,bob")))
      (reject passwd (list (split #\: "luna-alice:x:303:alice"))))))

(defun test-instance-guard ()
  (let* ((dir (sb-posix:mkdtemp (copy-seq "/tmp/luna-instance-XXXXXX")))
         (file (concatenate 'string dir "/alice.json"))
         (link (concatenate 'string dir "/bob.json"))
         (uid (sb-posix:geteuid)) (gid (sb-posix:getegid)) names)
    (unwind-protect
         (progn
           (with-open-file (out file :direction :output) (write-line "{}" out))
           (sb-posix:chmod file #o640)
           (check-instance-entry file #'sb-posix:s-isreg uid gid #o640 3)
           (sb-posix:symlink "missing" link)
           (scan-instance-directory dir (lambda (name) (push name names)))
           (assert (equal '("alice.json" "bob.json") (sort names #'string<)))
           (assert (instance-lstat link))
           (assert (handler-case (progn (check-instance-entry link #'sb-posix:s-isreg uid gid #o640) nil)
                     (luna-error () t)))
           (let ((fd (sb-posix:open file sb-posix:o-rdonly)))
             (unwind-protect
                  (progn
                    ;; The installer cannot acquire LOCK_EX during a foreground session.
                    (call-with-foreground-lock file (lambda () (assert (= -1 (broker-flock fd 6)))))
                    (assert (zerop (broker-flock fd 6)))
                    (assert (handler-case (call-with-foreground-lock file (constantly nil))
                              (luna-error () t))))
               (sb-posix:close fd))))
      (ignore-errors (sb-posix:unlink link))
      (ignore-errors (sb-posix:unlink file))
      (sb-posix:rmdir dir))))

(defun test-broker-instance ()
  (dolist (bad '(nil "" "9" "-bob" "../alice" "alice/bob" "álîce" "bob@lab" "b ob"
                 "abcdefghijklmnopqrstuvwxyz0"))
    (assert (not (instance-login-p bad))))
  (dolist (login '("alice" "A.a-1" "_" "abcdefghijklmnopqrstuvwxyz"))
    (assert (equal login (instance-config-login (instance-config-path login)))))
  (dolist (bad '("alice.json" "/etc/luna-broker/../alice.json" "/etc/luna-broker/.json"
                 "/etc/luna-broker/alice.json.bak" "/etc/luna-broker/systemd/alice.json"))
    (assert (not (instance-config-login bad))))
  (flet ((target (name)
           (make-broker-instance :login "alice" :uid 1001 :service-uid 301 :gid 302
                                 :path "/run/luna-alice/broker.sock"
                                 :profiles (obj "lab" (obj "endpoint" "https://lab.invalid"
                                                           "username" name)))))
    (assert (same-broker-instance-p (target "reader") (target "reader")))
    (assert (not (same-broker-instance-p (target "reader") (target "Reader"))))
    (assert (handler-case (progn (check-instance-profiles (instance-profiles (target "réader"))) nil)
              (luna-error () t))))
  (test-instance-accounts)
  (test-instance-guard))
