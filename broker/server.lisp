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

(defun parse-broker-duration (text field-size)
  "Parse a positive decimal count with one unit, bounded before integer conversion."
  (when (<= 2 (length text) field-size)
    (let* ((end (1- (length text)))
           (scale (case (char text end) (#\s 1) (#\m 60) (#\h 3600))))
      (when (and scale (char/= #\0 (char text 0))
                 (loop for i below end always (char<= #\0 (char text i) #\9)))
        (* scale (parse-integer text :end end))))))

(defun broker-duration (text)
  ;; The foreground console accepts signed 32-bit lifetimes in seconds.
  (let ((seconds (parse-broker-duration text 11)))
    (and seconds (<= seconds 2147483647) seconds)))

(defun expire-broker-sessions (sessions &optional (now (broker-boot-seconds)))
  "Drop expired sessions and return an idle wait in seconds, or NIL to wait indefinitely."
  (let (wait)
    (maphash (lambda (name session)
               (let ((deadline (broker-session-deadline session)))
                 (when deadline
                   (if (<= deadline now)
                       (remhash name sessions)
                       ;; Relative waits may pause during suspend. Recheck after resume.
                       (setf wait (min (or wait 1) (- deadline now)))))))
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

(defun broker-unlock (name target sessions duration)
  ;; Invalidate an earlier login even if reauthentication fails.
  (remhash name sessions)
  (let ((endpoint (getv target "endpoint")) (username (getv target "username")))
    (format *terminal-io* "~&~A: ~A at ~A~%" name username endpoint)
    (write-line "Warning: every process with socket access under the authorized UID" *terminal-io*)
    (write-line "can use this Luna account's full permissions." *terminal-io*)
    (if duration
        (format *terminal-io* "Session lifetime: ~D second~:P.~%" duration)
        (write-line "Session lifetime: indefinite." *terminal-io*))
    (handler-case
        (let* ((client (unlock-client endpoint username (getv target "ca") (prompt-broker-password)))
               (deadline (and duration (+ (broker-boot-seconds) duration))))
          (setf (gethash name sessions) (make-broker-session :client client :deadline deadline))
          (write-line "Unlocked." *terminal-io*))
      (invalid-luna-password (e) (write-line (error-message e) *terminal-io*))
      ;; Never print authentication conditions or HTTP responses.
      (error () (write-line "Unlock failed. Check login, network and TLS settings." *terminal-io*)))))

(defparameter *broker-commands* "Commands: list, unlock NAME [8h|30m|45s], lock NAME, quit")

(defun broker-command (line profiles sessions)
  (let* ((parts (split #\Space (string-trim '(#\Space #\Tab) line)))
         (name (second parts)) (target (and name (gethash name profiles))))
    (cond ((equal parts '("quit")) :quit)
          ((equal parts '("list"))
           (let ((now (broker-boot-seconds)))
             (expire-broker-sessions sessions now)
             (dolist (key (sort (keys profiles) #'string<))
               (let* ((session (gethash key sessions))
                      (deadline (and session (broker-session-deadline session))))
                 (format *terminal-io* "~A ~:[locked~;unlocked~]~@[ (~Ds left)~]~%"
                         key session (and deadline (ceiling (- deadline now))))))))
          ((and target (= 2 (length parts)) (equal (first parts) "lock"))
           (remhash name sessions)
           (write-line "Locked." *terminal-io*))
          ((and target (equal (first parts) "unlock"))
           (let ((duration (and (= 3 (length parts)) (broker-duration (third parts)))))
             (if (or (= 2 (length parts)) duration)
                 (broker-unlock name target sessions duration)
                 (progn (remhash name sessions)
                        (write-line "Invalid duration. Profile locked." *terminal-io*)))))
          (t (write-line *broker-commands* *terminal-io*)))))

(defun broker-loop (listener uid profiles)
  ;; One serial event loop. Register handlers only while waiting, never during
  ;; a terminal prompt or HTTP request, where nested dispatch would be unsafe.
  (let ((sessions (obj)) (tty (sb-sys:fd-stream-fd *terminal-io*))
        (fd (sb-bsd-sockets:socket-file-descriptor listener)))
    (labels ((prompt () (write-string "broker> " *terminal-io*) (finish-output *terminal-io*)))
      (format *terminal-io* "All profiles locked. ~A~%" *broker-commands*)
      (prompt)
      (loop with ready do
        (setf ready nil)
        (unless (listen *terminal-io*)
          (sb-sys:with-fd-handler (tty :input (lambda (n) (setf ready n)))
            (sb-sys:with-fd-handler (fd :input (lambda (n) (unless ready (setf ready n))))
              (loop until ready do (sb-sys:serve-event (expire-broker-sessions sessions))))))
        (if (eql ready fd)
            (let ((peer (sb-bsd-sockets:socket-accept listener)))
              (when peer (serve-broker-peer peer uid sessions tty)))
            (let ((line (read-line *terminal-io* nil)))
              (when (or (null line) (eq :quit (broker-command line profiles sessions))) (return))
              (prompt)))))))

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
