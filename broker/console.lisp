(in-package #:luna)

(defparameter *brokerctl-usage*
  "Usage: luna-brokerctl [status [LOGIN] | lock-all [LOGIN] | lock LOGIN PROFILE | unlock LOGIN PROFILE [DURATION]]
Run without arguments for the console. Durations: 8h (default), 30m, 45s, 48h.")

(defun ctl-message (message)
  (write-line message *terminal-io*)
  nil)

(defun ctl-password-line (fd deadline)
  ;; One canonical line. Read bytes directly, never retain password input in
  ;; the console command stream. Reject short EOF and truncated lines.
  (let ((bytes (make-array 1025 :element-type '(unsigned-byte 8))))
    (unwind-protect
         (progn
           (loop for left = (- deadline (broker-boot-seconds))
                 unless (plusp left) do (fail "Prompt expired")
                 until (sb-sys:wait-until-fd-usable fd :input (min 1 left) nil))
           (let ((n (sb-sys:with-pinned-objects (bytes)
                      (sb-posix:read fd (sb-sys:vector-sap bytes) (length bytes)))))
             (unless (and (< (broker-boot-seconds) deadline) (> n 1)
                          (= 10 (aref bytes (1- n))))
               (fail "Invalid password input"))
             (check-luna-password (sb-ext:octets-to-string bytes :end (1- n) :external-format :utf-8))))
      (fill bytes 0))))

(defun ctl-password (instance name duration)
  (let* ((login (instance-login instance)) (target (gethash name (instance-profiles instance)))
         (fd (sb-sys:fd-stream-fd *terminal-io*)) (original (sb-posix:tcgetattr fd))
         (hidden (sb-posix:tcgetattr fd)) (deadline (+ (broker-boot-seconds) 60)))
    (unless (logtest sb-posix:icanon (sb-posix:termios-lflag original)) (fail "Canonical TTY required"))
    (format *terminal-io* "Local user: ~A    Profile: ~A    Duration: ~A~%Controller: ~A    Luna account: ~A~%"
            login name duration (getv target "endpoint") (getv target "username"))
    (format *terminal-io* "All processes running as ~A with socket access can use this account's Luna permissions while unlocked.~%" login)
    (setf (sb-posix:termios-lflag hidden)
          (logandc2 (sb-posix:termios-lflag hidden) (logior sb-posix:echo sb-posix:echonl)))
    (unwind-protect
         (progn
           (sb-posix:tcsetattr fd sb-posix:tcsaflush hidden)
           (when (logtest sb-posix:echo (sb-posix:termios-lflag (sb-posix:tcgetattr fd)))
             (fail "Cannot disable terminal echo"))
           (write-string *luna-password-prompt* *terminal-io*)
           (finish-output *terminal-io*)
           (ctl-password-line fd deadline))
      (sb-sys:without-interrupts (sb-posix:tcsetattr fd sb-posix:tcsaflush original))
      (terpri *terminal-io*)
      (finish-output *terminal-io*))))

(defun ctl-unlock (instance name duration)
  (let ((result (control-unlock instance name duration
                                (lambda () (ctl-password instance name duration)))))
    (case result
      (:unlocked (format *terminal-io* "Unlocked ~A for ~A.~%" name duration) t)
      (:invalid-duration (ctl-message "Invalid duration. Profile locked."))
      (:busy (ctl-message "Another unlock is pending."))
      (:failed (ctl-message "Unlock failed."))
      (otherwise (ctl-message "Unlock outcome unknown. Check status or lock the profile.")))))

(defun ctl-collect (logins operation &optional completed)
  "Return results in input order. Serialize the optional completion callback."
  (let* ((results (loop for login in logins collect (list login)))
         (queue results) (mutex (sb-thread:make-mutex)) (writer (sb-thread:make-mutex)))
    (flet ((work ()
             (loop for cell = (sb-thread:with-mutex (mutex) (pop queue)) while cell do
               (setf (cdr cell) (handler-case (funcall operation (car cell))
                                 (serious-condition () nil)))
               (when completed
                 (sb-thread:with-mutex (writer) (funcall completed (car cell) (cdr cell)))))))
      (let ((workers (loop repeat (min 3 (1- (length logins)))
                           collect (ignore-errors (sb-thread:make-thread #'work)))))
        (work)
        (dolist (worker workers) (when worker (sb-thread:join-thread worker :default nil)))))
    results))

(defun ctl-result (stream lock-p login reply)
  (cond ((and lock-p reply)
         (format stream "~A locked ~D active, ~D pending~%" login (first reply) (second reply)))
        (lock-p (format stream "~A unverified~%" login))
        ((null reply) (format stream "~16A unreachable  -                unknown    -~%" login))
        (t (loop for row in reply for seconds = (aref row 2) do
             (format stream "~16A reachable    ~16A ~10A ~A~%" login (aref row 0) (aref row 1)
                     (if (plusp seconds) (format nil "~Ds" seconds) "-")))))
  (finish-output stream))

(defun ctl-report (lock-p results errors)
  (let* ((ok (count-if #'cdr results)) (missing (- (length results) ok)))
    (flet ((total (state)
             (loop for entry in results sum
               (count state (cdr entry) :key (lambda (row) (aref row 1)) :test #'equal))))
      (if lock-p
          (format *terminal-io* "~D brokers confirmed locked, ~D unverified.~%" ok missing)
          (format *terminal-io* "~D users, ~D reachable brokers, ~D unlocked, ~D pending, ~D unverified.~%"
                  (length results) ok (total "unlocked") (total "pending") missing)))
    (when (or (plusp errors) (plusp missing))
      (ctl-message "Incomplete coverage. Check inventory and stop affected services if necessary."))
    (and (zerop errors) (zerop missing))))

(defun ctl-overview (command &optional instance)
  (multiple-value-bind (logins errors foreground invalid)
      (if instance (values (list (instance-login instance)) 0 0) (instance-inventory))
    (when (plusp foreground) (format *terminal-io* "~D foreground-only configurations outside scope.~%" foreground))
    (when (plusp errors) (format *terminal-io* "Incomplete inventory: ~D errors.~%" errors))
    (dolist (name invalid) (format *terminal-io* "~A unverified: inconsistent inventory.~%" name))
    (cond ((not (or logins invalid)) (ctl-message "No managed brokers identified.")
           (and (zerop errors) (not (equal command "lock-all"))))
          ((equal command "users") (format *terminal-io* "~{~A~^  ~}~%" logins)
           (and (null invalid) (zerop errors)))
          (t (let ((lock-p (equal command "lock-all")) (stream *terminal-io*))
               (unless lock-p (ctl-message "USER             BROKER       PROFILE          SESSION    REMAINING"))
               (finish-output stream)
               (flet ((request (login)
                        (let ((target (or instance (broker-instance login))))
                          (if lock-p (multiple-value-list (control-lock target)) (control-status target))))
                      (show (login reply) (ctl-result stream lock-p login reply)))
                 (ctl-report lock-p (append (mapcar #'list invalid)
                                            (ctl-collect logins #'request #'show)) errors)))))))

(defun ctl-command (args &optional selected)
  ;; Only a direct command without LOGIN can reach the fleet lock.
  (destructuring-bind (verb &optional login name duration &rest extra) args
    (unless (and (not extra)
                 (or (and (member verb '("status" "lock-all") :test #'equal) (not name))
                     (and (equal verb "lock") name (not duration))
                     (and (equal verb "unlock") name)))
      (return-from ctl-command (ctl-message *brokerctl-usage*)))
    (unless login (return-from ctl-command (and (not selected) (ctl-overview verb))))
    (let ((instance (or selected (broker-instance login))))
      (cond ((not (equal login (instance-login instance))) (fail "Wrong instance"))
            ((not name) (ctl-overview verb instance))
            ((not (gethash name (instance-profiles instance))) (ctl-message "Unknown profile."))
            ((equal verb "lock")
             (control-lock instance name)
             (format *terminal-io* "Locked ~A.~%" name) t)
            (t (ctl-unlock instance name (or duration "8h")))))))

(defun ctl-step (parts selected &optional (lookup #'broker-instance) (dispatch #'ctl-command))
  (let ((verb (first parts)))
    (cond ((equal verb "use")
           ;; Even a malformed or unsuccessful switch forgets the old login.
           (or (and (= 2 (length parts)) (funcall lookup (second parts)))
               (ctl-message "Usage: use LOGIN")))
          ((equal parts '("back")) nil)
          (t (when (and selected (not (same-broker-instance-p selected
                                                              (funcall lookup (instance-login selected)))))
               (return-from ctl-step (ctl-message "Instance changed. Select the login again.")))
             (cond ((or (equal parts '("status")) (equal parts '("users"))) (ctl-overview verb))
                   ((and selected (member verb '("list" "unlock" "lock" "lock-all") :test #'equal))
                    (funcall dispatch (list* (if (equal verb "list") "status" verb)
                                             (instance-login selected) (rest parts)) selected))
                   (t (ctl-message "Commands: users, status, use LOGIN, back, help, quit")
                      (ctl-message "After use: list, unlock PROFILE [DURATION], lock PROFILE, lock-all")))
             selected))))

(defun ctl-safe-call (function)
  (handler-case (funcall function)
    (invalid-luna-password (e) (ctl-message (error-message e)))
    (serious-condition () (ctl-message "Broker operation failed. State unverified. Check status."))))

(defun ctl-console ()
  (ctl-message "Luna Broker Administration. Type 'help' for commands.")
  (loop with selected do
    (format *terminal-io* "brokerctl~@[[~A]~]> " (and selected (instance-login selected)))
    (finish-output *terminal-io*)
    (multiple-value-bind (line incomplete) (read-line *terminal-io* nil)
      (when (or (null line) incomplete) (return t))
      (let ((parts (remove "" (uiop:split-string line) :test #'equal)))
        (when (equal parts '("quit")) (return t))
        (setf selected (ctl-safe-call (lambda () (ctl-step parts selected))))))))

(defun brokerctl-main ()
  (let ((args (uiop:command-line-arguments)))
    (sb-ext:exit
     :code
     (handler-case
         (cond ((equal args '("--help")) (write-line *brokerctl-usage*) 0)
               (t (protect-broker-process)
                  (setup-broker-signals :console t)
                  (unless (= 0 (sb-posix:getuid) (sb-posix:geteuid)) (fail "Root required"))
                  (if (member (first args) '("--validate" "--validate-foreground" "--ready") :test #'equal)
                      (progn (brokerctl-check args) 0)
                      (with-broker-terminal ()
                        (if (if args (ctl-safe-call (lambda () (ctl-command args))) (ctl-console)) 0 1)))))
       (serious-condition ()
         (write-line "luna-brokerctl failed. Check root access, configuration, broker and terminal." *error-output*)
         1)))))
