(in-package #:luna)

;;; Only the outer event loop owns this state. A pending object is also the
;;; unique generation of an unlock. Never use a reusable file descriptor as ID.
(defstruct pending-unlock socket name seconds deadline)
(defstruct daemon-state instance (sessions (obj)) pending)

(defun pending-fd (pending)
  (sb-bsd-sockets:socket-file-descriptor (pending-unlock-socket pending)))

(defun cancel-pending (state)
  (let ((pending (daemon-state-pending state)))
    (when pending
      (setf (daemon-state-pending state) nil)
      (sb-bsd-sockets:socket-close (pending-unlock-socket pending)))))

(defun sweep-daemon (state now)
  (let ((pending (daemon-state-pending state)))
    (when (and pending (>= now (pending-unlock-deadline pending)))
      (cancel-pending state)))
  (expire-broker-sessions (daemon-state-sessions state) now))

(defun daemon-status (state now)
  (let ((pending (daemon-state-pending state))
        (profiles (instance-profiles (daemon-state-instance state))))
    (cons "status"
          (loop for name in (sort (keys profiles) #'string<)
                for session = (gethash name (daemon-state-sessions state))
                append (cond (session
                              (list name "unlocked"
                                    (format nil "~D" (ceiling (- (broker-session-deadline session) now)))))
                             ((and pending (equal name (pending-unlock-name pending)))
                              (list name "pending" "0"))
                             (t (list name "locked" "0")))))))

(defun daemon-lock (state name)
  (let* ((sessions (daemon-state-sessions state))
         (pending (daemon-state-pending state))
         (cancel (and pending (or (not name) (equal name (pending-unlock-name pending)))))
         (count (if name (if (remhash name sessions) 1 0)
                    (prog1 (hash-table-count sessions) (clrhash sessions)))))
    (when cancel (cancel-pending state))
    (list (format nil "~D" count) (if cancel "1" "0"))))

(defun daemon-command (state peer request)
  (let* ((now (broker-boot-seconds))
         (name (second request))
         (target (gethash name (instance-profiles (daemon-state-instance state)))))
    (sweep-daemon state now)
    (cond ((equal request '("status")) (daemon-status state now))
          ((equal request '("lock-all")) (cons "lock-all" (daemon-lock state nil)))
          ((and target (equal request (list "lock" name)))
           (append request (daemon-lock state name)))
          ((and target (equal (first request) "unlock") (= 3 (length request))
                (<= (length (third request)) +control-duration-size+))
           (when (daemon-state-pending state) (return-from daemon-command '("busy")))
           (remhash name (daemon-state-sessions state))
           (let ((seconds (control-duration (third request))))
             (unless seconds (return-from daemon-command '("invalid-duration")))
             (setf (daemon-state-pending state)
                   (make-pending-unlock :socket peer :name name :seconds seconds :deadline (+ now 60)))
             (control-challenge target name seconds)))
          (t (fail "Invalid broker command")))))

(defun control-peer-authorized-p (peer)
  (zerop (broker-peer-uid peer)))

(defun accept-control (state listener)
  (let ((peer (sb-bsd-sockets:socket-accept listener))
        (instance (daemon-state-instance state))
        keep)
    (when peer
      (unwind-protect
           (handler-case
               (when (control-peer-authorized-p (broker-close-on-exec peer))
                 (let ((request (read-control peer instance 256)))
                   (unless (broker-readable-p (sb-bsd-sockets:socket-file-descriptor peer))
                     (write-control peer instance (daemon-command state peer request))
                     (setf keep t))))
             ((or error sb-ext:timeout) () nil))
        (let ((pending (daemon-state-pending state)))
          (if (and pending (eq peer (pending-unlock-socket pending)))
              (unless keep (cancel-pending state))
              (sb-bsd-sockets:socket-close peer)))))))

(defun unlock-current-p (state pending deadline)
  ;; Any unread input after the secret (including EOF) cancels the transaction.
  ;; Conservatively discard login if another control operation queued during HTTP.
  (and (eq pending (daemon-state-pending state))
       (< (broker-boot-seconds) deadline)
       (not (broker-readable-p (pending-fd pending)))
       (not (broker-command-pending-p))))

(defun complete-unlock (state pending &optional (authenticate #'unlock-client))
  (unless (eq pending (daemon-state-pending state)) (return-from complete-unlock))
  (let* ((instance (daemon-state-instance state))
         (peer (pending-unlock-socket pending))
         (name (pending-unlock-name pending))
         (target (gethash name (instance-profiles instance))))
    (unwind-protect
         (handler-case
             (let ((reply (read-control peer instance 1152)))
               (unless (and (= (length reply) 2) (equal (first reply) "password")
                            (unlock-current-p state pending (pending-unlock-deadline pending)))
                 (fail "Cancelled unlock"))
               ;; The token request has its own 20s curl timeout. Never extend
               ;; either the 60s prompt deadline or this authentication budget.
               (let* ((deadline (+ 25 (broker-boot-seconds)))
                      (client (funcall authenticate (getv target "endpoint") (getv target "username")
                                       (getv target "ca") (control-password (second reply)))))
                 (unless (unlock-current-p state pending deadline) (fail "Cancelled unlock"))
                 (setf (gethash name (daemon-state-sessions state))
                       (make-broker-session :client client
                                            :deadline (+ (broker-boot-seconds)
                                                         (pending-unlock-seconds pending)))))
               (values))
           ((or error sb-ext:timeout) ()
             (ignore-errors (write-control peer instance '("failed")))
             (return-from complete-unlock))
           ;; Outside the failure handler: a lost acknowledgement is ambiguous.
           (:no-error () (ignore-errors (write-control peer instance '("unlocked")))))
      (when (eq pending (daemon-state-pending state)) (cancel-pending state)))))

(defun daemon-wait (data-fd pending timeout)
  ;; Registration only wakes this loop. Poll again in priority order, including
  ;; when several descriptors became ready together or a handler saw a timeout.
  (flet ((wake (fd) (declare (ignore fd))))
    (sb-sys:with-fd-handler (*broker-control-fd* :input #'wake)
      (sb-sys:with-fd-handler (data-fd :input #'wake)
        (if pending
            (sb-sys:with-fd-handler ((pending-fd pending) :input #'wake)
              (sb-sys:serve-event (max 0 (min 1 (- (pending-unlock-deadline pending)
                                                    (broker-boot-seconds))))))
            (sb-sys:serve-event timeout))))))

(defun daemon-loop (instance data control)
  (let ((state (make-daemon-state :instance instance))
        (data-fd (sb-bsd-sockets:socket-file-descriptor data))
        (*broker-control-fd* (sb-bsd-sockets:socket-file-descriptor control)))
    (unwind-protect
         (loop for timeout = (sweep-daemon state (broker-boot-seconds))
               for pending = (daemon-state-pending state)
               for fd = (and pending (pending-fd pending)) do
           (cond ((broker-command-pending-p) (accept-control state control))
                 ((and fd (broker-readable-p fd)) (complete-unlock state pending))
                 ((broker-readable-p data-fd)
                  ;; Continue serving unrelated profiles during password entry,
                  ;; but don't spend a full transfer timeout on them. Recheck
                  ;; prompt input before renewal and every subsequent HTTP call.
                  (let ((peer (sb-bsd-sockets:socket-accept data))
                        (*broker-prompt-fd* fd)
                        (*http-helper-seconds* (when pending 3)))
                    (when peer
                      (serve-broker-peer peer (instance-uid instance) (daemon-state-sessions state)
                                         *broker-control-fd* fd))))
                 (t (daemon-wait data-fd pending timeout))))
      (cancel-pending state))))

(defun run-broker-daemon (instance)
  (call-with-broker-socket
   (instance-path instance)
   (lambda (data)
     (call-with-broker-socket (instance-control-path instance)
                              (lambda (control) (daemon-loop instance data control)) :mode #o600))))
