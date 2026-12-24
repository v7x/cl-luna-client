(in-package #:luna)

(defun broker-config (file)
  (let* ((config (decode-json (uiop:read-file-string (trusted-broker-path file)
                                                     :external-format :utf-8)
                              :reject-duplicates t))
         (uid (getv config "uid")) (socket (getv config "socket"))
         (profiles (getv config "profiles")))
    (unless (and (hash-table-p config) (= 3 (hash-table-count config))
                 (stringp socket) (hash-table-p profiles) (plusp (hash-table-count profiles)))
      (fail "Expected uid, socket and profiles"))
    (check-broker-uid uid)
    (dolist (name (keys profiles))
      (let* ((target (gethash name profiles)) (ca (getv target "ca")))
        (unless (and (broker-profile-name-p name) (equal name (string-downcase name))
                     (not (member name '("native" "reset") :test #'equal))
                     (hash-table-p target)
                     (subsetp (keys target) '("endpoint" "username" "ca") :test #'equal))
          (fail "Invalid broker profile"))
        (check-broker-target (getv target "endpoint") (getv target "username") ca)))
    (values uid socket profiles)))

(defun serve-broker-peer (peer uid clients tty)
  ;; Nothing read from the socket can affect the peer check or manage sessions.
  (unwind-protect
       (handler-case
           (when (= uid (broker-peer-uid peer))
             (write-broker-response
              peer
              (handler-case
                  ;; Drop an unfinished request on terminal input. Unwind the
                  ;; deadline and close the peer before processing the command.
                  (multiple-value-bind (name path args)
                      (sb-sys:with-fd-handler (tty :input (lambda (fd)
                                                            (declare (ignore fd))
                                                            (return-from serve-broker-peer)))
                        (read-broker-request peer t))
                    (when (listen *terminal-io*) (return-from serve-broker-peer))
                    (let ((client (gethash name clients)))
                      (if client (broker-invoke client name path args) "{\"status\":\"denied\"}")))
                (error () "{\"status\":\"invalid\"}"))))
         ;; A broken connection or timeout must not end the session.
         ((or error sb-ext:timeout) () nil))
    (sb-bsd-sockets:socket-close peer)))

(defun broker-unlock (name target clients)
  ;; Invalidate an earlier login even if reauthentication fails.
  (remhash name clients)
  (let ((endpoint (getv target "endpoint")) (username (getv target "username")))
    (format *terminal-io* "~&~A: ~A at ~A~%" name username endpoint)
    (handler-case
        (progn
          (setf (gethash name clients)
                (unlock-client endpoint username (getv target "ca") (prompt-broker-password)))
          (write-line "Unlocked." *terminal-io*))
      (invalid-luna-password (e) (write-line (error-message e) *terminal-io*))
      ;; Never print authentication conditions or HTTP responses.
      (error () (write-line "Unlock failed. Check login, network and TLS settings." *terminal-io*)))))

(defun broker-command (line profiles clients)
  (let* ((parts (split #\Space (string-trim '(#\Space #\Tab) line)))
         (name (second parts)) (target (and (= 2 (length parts)) (gethash name profiles))))
    (cond ((equal parts '("quit")) :quit)
          ((equal parts '("list"))
           (dolist (key (sort (keys profiles) #'string<))
             (format *terminal-io* "~A ~:[locked~;unlocked~]~%" key (gethash key clients))))
          ((and target (equal (first parts) "lock"))
           (remhash name clients)
           (write-line "Locked." *terminal-io*))
          ((and target (equal (first parts) "unlock")) (broker-unlock name target clients))
          (t (write-line "Commands: list, unlock NAME, lock NAME, quit" *terminal-io*)))))

(defun broker-loop (listener uid profiles)
  ;; One serial event loop. Register handlers only while waiting, never during
  ;; a terminal prompt or HTTP request, where nested dispatch would be unsafe.
  (let ((clients (obj)) (tty (sb-sys:fd-stream-fd *terminal-io*))
        (fd (sb-bsd-sockets:socket-file-descriptor listener)))
    (labels ((prompt () (write-string "broker> " *terminal-io*) (finish-output *terminal-io*)))
      (write-line "All profiles locked. Commands: list, unlock NAME, lock NAME, quit" *terminal-io*)
      (prompt)
      (loop with ready do
        (setf ready nil)
        (unless (listen *terminal-io*)
          (sb-sys:with-fd-handler (tty :input (lambda (n) (setf ready n)))
            (sb-sys:with-fd-handler (fd :input (lambda (n) (unless ready (setf ready n))))
              (loop until ready do (sb-sys:serve-event)))))
        (if (eql ready fd)
            (let ((peer (sb-bsd-sockets:socket-accept listener)))
              (when peer (serve-broker-peer peer uid clients tty)))
            (let ((line (read-line *terminal-io* nil)))
              (when (or (null line) (eq :quit (broker-command line profiles clients))) (return))
              (prompt)))))))

(defun start-broker (file)
  (protect-broker-process)
  (multiple-value-bind (uid path profiles) (broker-config file)
    (with-open-stream (*terminal-io* (sb-sys:make-fd-stream (sb-posix:open "/dev/tty" sb-posix:o-rdwr)
                                                           :input t :output t :buffering :none
                                                           :element-type 'character :external-format :utf-8))
      (call-with-broker-socket path (lambda (listener) (broker-loop listener uid profiles))))))

(defun broker-main ()
  (let ((args (uiop:command-line-arguments)))
    (cond ((or (/= 1 (length args)) (equal args '("--help")))
           (write-line "Usage: luna-broker /absolute/path/broker.json")
           (sb-ext:exit :code (if (equal args '("--help")) 0 2)))
          (t
           ;; Use SBCL's unwinding exit so the existing termios and socket
           ;; cleanups also run on hangup. Never unlink from a signal handler.
           (dolist (signal (list sb-posix:sigint sb-posix:sigterm sb-posix:sighup))
             (sb-sys:enable-interrupt signal (lambda (number info context)
                                               (declare (ignore info context))
                                               (sb-ext:exit :code (+ 128 number)))))
           (handler-case (start-broker (first args))
             (serious-condition ()
               (write-line "luna-broker stopped. Check service UID, protected config, socket directory and terminal."
                           *error-output*)
               (sb-ext:exit :code 1)))
           (sb-ext:exit :code 0)))))
