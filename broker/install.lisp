;;; Run by install-broker.sh as the unprivileged builder, never by the daemon.
(require :asdf)
(asdf:load-asd (truename "cl-luna-client.asd"))
(asdf:load-system :cl-luna-client/broker)
(in-package #:luna)

(defun check-installation-ca (file)
  ;; The service does not exist yet. A builder-owned path could pass the
  ;; ordinary broker checks as the builder, then fail under the new UID.
  (loop for end = (position #\/ file :start 1) then (position #\/ file :start (1+ end))
        for stat = (sb-posix:lstat (subseq file 0 end))
        unless (and (zerop (sb-posix:stat-uid stat))
                    (logtest (if end #o001 #o004) (sb-posix:stat-mode stat)))
          do (fail "Use a root-owned, publicly readable CA with root-owned searchable directories")
        while end))

(defun installation-profiles (args)
  (let ((profiles (obj)))
    (flet ((value ()
             (when (or (null args) (uiop:string-prefix-p "--" (first args)))
               (fail "Expected --profile NAME HTTPS-ORIGIN USERNAME [--ca FILE]"))
             (pop args)))
      (loop while args do
        (unless (equal (pop args) "--profile") (fail "Expected --profile"))
        (let* ((name (value)) (endpoint (value)) (username (value))
               (ca (when (equal (first args) "--ca") (pop args) (value))))
          (when (gethash name profiles) (fail "Duplicate broker profile"))
          (setf (gethash name profiles) (obj "endpoint" endpoint "username" username "ca" ca)))))
    (check-broker-profiles profiles)
    (loop for target being the hash-values of profiles
          for ca = (getv target "ca") when ca do (check-installation-ca ca))
    profiles))

(handler-case
    (destructuring-bind (output uid socket &rest args) (uiop:command-line-arguments)
      (let ((config (obj "uid" (parse-integer uid) "socket" socket
                         "profiles" (installation-profiles args))))
        (with-open-file (out output :direction :output :if-exists :overwrite
                                    :external-format :utf-8)
          (write-line (encode-json config :pretty t) out))))
  (luna-error (condition)
    (warn-user "~A" condition)
    (sb-ext:exit :code 2))
  (sb-posix:syscall-error ()
    (warn-user "Cannot access the specified CA path")
    (sb-ext:exit :code 2)))
