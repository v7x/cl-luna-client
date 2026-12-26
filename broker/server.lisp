(in-package #:luna)

(defun check-broker-profiles (profiles)
  (unless (and (hash-table-p profiles) (plusp (hash-table-count profiles)))
    (fail "Expected at least one broker profile"))
  (dolist (name (keys profiles))
    (let* ((target (gethash name profiles)) (ca (getv target "ca")))
      (unless (and (broker-profile-name-p name) (equal name (string-downcase name))
                   (not (member name '("native" "reset") :test #'equal))
                   (hash-table-p target)
                   (subsetp (keys target) '("endpoint" "username" "ca") :test #'equal))
        (fail "Invalid broker profile"))
      (check-broker-target (getv target "endpoint") (getv target "username") ca))))

(defun read-broker-config (file)
  (let* ((config (decode-json (uiop:read-file-string (trusted-broker-path file)
                                                     :external-format :utf-8)
                              :reject-duplicates t))
         (uid (getv config "uid")) (socket (getv config "socket"))
         (profiles (getv config "profiles")))
    (unless (and (hash-table-p config) (= 3 (hash-table-count config))
                 (stringp socket))
      (fail "Expected uid, socket and profiles"))
    (check-broker-profiles profiles)
    (values uid socket profiles)))

(defun broker-config (file)
  (multiple-value-bind (uid path profiles) (read-broker-config file)
    (check-broker-uid uid)
    (values uid path profiles)))

(defun expire-broker-sessions (sessions &optional (now (broker-boot-seconds)))
  "Drop expired sessions and return an idle wait in seconds, or NIL to wait indefinitely."
  (let (wait)
    (maphash (lambda (name session)
               (let ((deadline (broker-session-deadline session)))
                 (if (<= deadline now)
                     (remhash name sessions)
                     ;; Relative waits may pause during suspend. Recheck after resume.
                     (setf wait (min (or wait 1) (- deadline now))))))
             sessions)
    wait))

(defun broker-dispatch (sessions name request)
  ;; Recheck after reading the entire frame, even if the peer connected before expiry.
  (expire-broker-sessions sessions)
  (let ((*broker-session* (gethash name sessions)))
    (if (and *broker-session* (broker-session-active-p))
        (broker-invoke (broker-session-client *broker-session*) request)
        "{\"status\":\"denied\"}")))

(defun serve-broker-peer (peer uid sessions command-fd &optional pending-fd)
  ;; Nothing read from the socket can affect the peer check or manage sessions.
  (unwind-protect
       (handler-case
           (when (= uid (broker-peer-uid (broker-close-on-exec peer)))
             (write-broker-response
              peer
              (handler-case
                ;; Only interrupt incomplete reads. Never enter another dispatcher
                ;; from inside a request, a password prompt or a curl exchange.
                (multiple-value-bind (name request)
                    (flet ((interrupt (fd) (declare (ignore fd)) (return-from serve-broker-peer)))
                      (sb-sys:with-fd-handler (command-fd :input #'interrupt)
                        (if pending-fd
                            (sb-sys:with-fd-handler (pending-fd :input #'interrupt)
                              (read-broker-request peer t))
                            (read-broker-request peer t))))
                  (when (broker-command-pending-p) (return-from serve-broker-peer))
                  (broker-dispatch sessions name request))
                (error () "{\"status\":\"invalid\"}"))))
         ;; A broken connection or timeout must not end the session.
         ((or error sb-ext:timeout) () nil))
    (sb-bsd-sockets:socket-close peer)))

(defmacro with-broker-terminal (() &body body)
  `(with-open-stream (*terminal-io*
                       (sb-sys:make-fd-stream (sb-posix:open "/dev/tty" sb-posix:o-rdwr)
                                              :input t :output t :buffering :none
                                              :element-type 'character :external-format :utf-8))
     (sb-posix:fcntl (sb-sys:fd-stream-fd *terminal-io*) sb-posix:f-setfd 1)
     ,@body))

(defun setup-broker-signals (&key console)
  ;; Unwind termios and socket cleanups on exit. Never unlink in a signal handler.
  (dolist (signal (append (list sb-posix:sigint sb-posix:sigterm sb-posix:sighup)
                          (when console (list sb-posix:sigquit sb-posix:sigtstp
                                              sb-posix:sigttin sb-posix:sigttou))))
    (sb-sys:enable-interrupt signal (lambda (number info context)
                                      (declare (ignore info context))
                                      (sb-ext:exit :code (+ 128 number))))))
