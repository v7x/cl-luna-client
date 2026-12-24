(in-package #:luna)

(defun agent-config (file)
  (let* ((config (decode-json (uiop:read-file-string (trusted-agent-path file)
                                                     :external-format :utf-8)
                              :reject-duplicates t))
         (uid (getv config "uid")) (socket (getv config "socket"))
         (profiles (getv config "profiles")))
    (unless (and (hash-table-p config) (= 3 (hash-table-count config))
                 (stringp socket) (hash-table-p profiles) (plusp (hash-table-count profiles)))
      (fail "Expected uid, socket and profiles"))
    (check-agent-uid uid)
    (dolist (name (keys profiles))
      (let* ((target (gethash name profiles)) (ca (getv target "ca")))
        (unless (and (agent-profile-name-p name) (equal name (string-downcase name))
                     (not (member name '("native" "reset") :test #'equal))
                     (hash-table-p target)
                     (subsetp (keys target) '("endpoint" "username" "ca") :test #'equal))
          (fail "Invalid agent profile"))
        (when ca (trusted-agent-path ca))
        (check-agent-target (getv target "endpoint") (getv target "username") ca)))
    (values uid socket profiles)))

(defun serve-agent-peer (peer uid clients)
  ;; Nothing read from the socket can affect the peer check or manage sessions.
  (unwind-protect
       (handler-case
           (when (= uid (agent-peer-uid peer))
             (write-agent-response
              peer
              (handler-case
                  (multiple-value-bind (name path args) (read-agent-request peer)
                    (let ((client (gethash name clients)))
                      (if client (agent-invoke client name path args) "{\"status\":\"denied\"}")))
                (error () "{\"status\":\"invalid\"}"))))
         ;; A broken connection or timeout must not end the session.
         ((or error sb-ext:timeout) () nil))
    (sb-bsd-sockets:socket-close peer)))

(defun agent-unlock (name target clients)
  ;; Invalidate an earlier login even if reauthentication fails.
  (remhash name clients)
  (let ((endpoint (getv target "endpoint")) (username (getv target "username")))
    (format *terminal-io* "~&~A: ~A at ~A~%" name username endpoint)
    (handler-case
        (progn
          (setf (gethash name clients)
                (unlock-client endpoint username (getv target "ca") (prompt-agent-password)))
          (write-line "Unlocked." *terminal-io*))
      ;; Never print authentication conditions or HTTP responses.
      (error () (write-line "Unlock failed. Check login, network and TLS settings." *terminal-io*)))))

(defun agent-command (line profiles clients)
  (let* ((parts (split #\Space (string-trim '(#\Space #\Tab) line)))
         (name (second parts)) (target (and (= 2 (length parts)) (gethash name profiles))))
    (cond ((equal parts '("quit")) :quit)
          ((equal parts '("list"))
           (dolist (key (sort (keys profiles) #'string<))
             (format *terminal-io* "~A ~:[locked~;unlocked~]~%" key (gethash key clients))))
          ((and target (equal (first parts) "lock"))
           (remhash name clients)
           (write-line "Locked." *terminal-io*))
          ((and target (equal (first parts) "unlock")) (agent-unlock name target clients))
          (t (write-line "Commands: list, unlock NAME, lock NAME, quit" *terminal-io*)))))

(defun agent-loop (listener uid profiles)
  ;; One serial event loop. Register handlers only while waiting, never during
  ;; a terminal prompt or HTTP request, where nested dispatch would be unsafe.
  (let ((clients (obj)) (tty (sb-sys:fd-stream-fd *terminal-io*))
        (fd (sb-bsd-sockets:socket-file-descriptor listener)))
    (labels ((prompt () (write-string "agent> " *terminal-io*) (finish-output *terminal-io*)))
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
              (when peer (serve-agent-peer peer uid clients)))
            (let ((line (read-line *terminal-io* nil)))
              (when (or (null line) (eq :quit (agent-command line profiles clients))) (return))
              (prompt)))))))

(defun start-agent (file)
  (protect-agent-process)
  (multiple-value-bind (uid path profiles) (agent-config file)
    (with-open-stream (*terminal-io* (sb-sys:make-fd-stream (sb-posix:open "/dev/tty" sb-posix:o-rdwr)
                                                           :input t :output t :buffering :none
                                                           :element-type 'character :external-format :utf-8))
      (call-with-agent-socket path (lambda (listener) (agent-loop listener uid profiles))))))

(defun agent-main ()
  (let ((args (uiop:command-line-arguments)))
    (cond ((or (/= 1 (length args)) (equal args '("--help")))
           (write-line "Usage: luna-agent /absolute/path/agent.json")
           (sb-ext:exit :code (if (equal args '("--help")) 0 2)))
          (t
           (handler-case (start-agent (first args))
             (serious-condition ()
               (write-line "luna-agent stopped. Check service UID, protected config, socket directory and terminal."
                           *error-output*)
               (sb-ext:exit :code 1)))
           (sb-ext:exit :code 0)))))
