(in-package #:luna)

;;; One operation per authenticated connection. A two-byte big-endian length
;;; precedes flat LF-separated UTF-8 fields. No recursive or Lisp reader syntax.
;;; Both ends check the version, login and loaded client UID on every frame.
(defconstant +control-duration-size+ 32)
(defconstant +control-frame-limit+ 32768)

(defun control-duration (text)
  "Parse a positive decimal count with one unit, bounded before integer conversion."
  (when (<= 2 (length text) +control-duration-size+)
    (let* ((end (1- (length text)))
           (scale (case (char text end) (#\s 1) (#\m 60) (#\h 3600))))
      (when (and scale (char/= #\0 (char text 0))
                 (loop for i below end always (char<= #\0 (char text i) #\9)))
        (* scale (parse-integer text :end end))))))

(defun control-integer (text &optional maximum)
  ;; Converting hours to seconds can add four digits in place of the unit.
  (unless (and (stringp text) (<= 1 (length text) (+ +control-duration-size+ 3))
               (every (lambda (c) (char<= #\0 c #\9)) text)
               (or (= 1 (length text)) (char/= #\0 (char text 0))))
    (fail "Invalid control integer"))
  (let ((value (parse-integer text)))
    (when (and maximum (> value maximum)) (fail "Invalid control count"))
    value))

(defun control-prefix (instance)
  (list "1" (instance-login instance) (format nil "~D" (instance-uid instance))))

(defun control-bytes (instance fields)
  (unless (every (lambda (field) (not (find #\Newline field))) fields)
    (fail "Invalid control field"))
  (let* ((payload (join (string #\Newline) (append (control-prefix instance) fields)))
         (bytes (sb-ext:string-to-octets payload :external-format :utf-8))
         (n (length bytes)))
    (unless (<= n +control-frame-limit+) (fail "Control message too large"))
    (concatenate '(vector (unsigned-byte 8)) (vector (ash n -8) (logand n 255)) bytes)))

(defun write-control (socket instance fields)
  (let ((bytes (control-bytes instance fields)))
    (with-broker-io (5)
      (loop while (plusp (length bytes)) do
        (wait-broker-socket socket :output)
        (let ((sent (sb-bsd-sockets:socket-send socket bytes nil :dontwait t :nosignal t)))
          (unless (and sent (plusp sent)) (fail "Short control write"))
          (when (= sent (length bytes)) (return))
          (setf bytes (subseq bytes sent)))))))

(defun read-control-bytes (socket size)
  (let ((result (make-array size :element-type '(unsigned-byte 8)))
        (buffer (make-array (min 4096 size) :element-type '(unsigned-byte 8))))
    (loop with offset = 0 while (< offset size) do
      (wait-broker-socket socket :input)
      (multiple-value-bind (chunk count)
          (sb-bsd-sockets:socket-receive socket buffer (min (length buffer) (- size offset)) :dontwait t)
        (unless (and chunk (plusp count)) (fail "Short control read"))
        (replace result chunk :start1 offset :end2 count)
        (incf offset count)))
    result))

(defun control-fields (instance bytes)
  (when (> (count 10 bytes) (+ 3 (* 128 3))) (fail "Too many control fields"))
  (let ((fields (split #\Newline (sb-ext:octets-to-string bytes :external-format :utf-8))))
    (unless (and (>= (length fields) 4) (equal (control-prefix instance) (subseq fields 0 3)))
      (fail "Wrong broker instance or protocol"))
    (nthcdr 3 fields)))

(defun read-control (socket instance limit &optional (wait 5))
  ;; A queued request can wait behind one in-flight HTTP exchange. Once
  ;; the first byte arrives, allow only five seconds for the entire frame.
  (with-broker-io (wait)
    (wait-broker-socket socket :input)
    (with-broker-io (5)
      (let* ((length (read-control-bytes socket 2))
             (size (+ (ash (aref length 0) 8) (aref length 1))))
        (unless (<= 1 size limit) (fail "Invalid control length"))
        (control-fields instance (read-control-bytes socket size))))))

(defun final-control-reply (socket reply)
  ;; The daemon closes after the last reply. Never accept a trailing frame.
  (with-broker-io (5)
    (wait-broker-socket socket :input)
    (multiple-value-bind (buffer n) (sb-bsd-sockets:socket-receive socket nil 1 :dontwait t)
      (unless (and buffer (zerop n)) (fail "Unexpected control data"))))
  reply)

(defun control-call (instance request &optional continuation)
  (call-with-instance-control
   instance (lambda (socket)
              (write-control socket instance request)
              (let ((reply (read-control socket instance +control-frame-limit+ 210)))
                (if continuation (funcall continuation socket reply)
                    (final-control-reply socket reply))))))

(defun control-rows (instance reply)
  ;; Require every configured profile exactly once, in canonical order.
  (let ((names (sort (keys (instance-profiles instance)) #'string<)) (pending 0))
    (unless (and (equal (first reply) "status") (= (length (rest reply)) (* 3 (length names))))
      (fail "Incomplete broker status"))
    (loop for expected in names for (name state time) on (rest reply) by #'cdddr
          for seconds = (control-integer time)
          unless (and (equal name expected)
                      (if (plusp seconds) (equal state "unlocked")
                          (or (equal state "locked")
                              (and (equal state "pending") (= (incf pending) 1)))))
            do (fail "Invalid broker status")
          collect (vector name state seconds))))

(defun control-status (instance)
  (control-rows instance (control-call instance '("status"))))

(defun control-lock (instance &optional name)
  (let* ((request (if name (list "lock" name) '("lock-all")))
         (reply (control-call instance request))
         (limit (if name 1 (hash-table-count (instance-profiles instance)))))
    (unless (and (= (length reply) (+ (length request) 2))
                 (equal request (subseq reply 0 (length request))))
      (fail "Lock not confirmed"))
    (let ((active (control-integer (car (last reply 2)) limit))
          (pending (control-integer (car (last reply)) 1)))
      (unless (<= (+ active pending) limit) (fail "Invalid lock counts"))
      (values active pending))))

(defun control-challenge (target name seconds)
  (list "prompt" name (getv target "endpoint") (getv target "username")
        (or (getv target "ca") "") (format nil "~D" seconds)))

(defun control-password (password)
  (unless (and (stringp password) (<= 1 (length password) 1024)
               (not (find-if (lambda (c) (member c '(#\Newline #\Return #\Null))) password))
               (<= (length (sb-ext:string-to-octets password :external-format :utf-8)) 1024))
    (fail "Invalid password input"))
  (check-luna-password password))

(defun unlock-outcome (socket instance)
  (handler-case
      ;; Allow for a short unrelated helper, its cleanup and a pending data
      ;; response before the daemon starts its 25-second authentication budget.
      (let ((result (final-control-reply socket (read-control socket instance 256 40))))
        (cond ((equal result '("unlocked")) :unlocked)
              ((equal result '("failed")) :failed)
              (t :unknown)))
    ((or error sb-ext:timeout) () :unknown)))

(defun control-unlock (instance name duration-text prompt-function)
  (let ((target (gethash name (instance-profiles instance)))
        (seconds (control-duration duration-text)))
    (unless target (fail "Unknown broker profile"))
    (control-call
     instance (list "unlock" name (if seconds duration-text "invalid"))
     (lambda (socket reply)
       (cond ((equal reply '("busy")) (final-control-reply socket :busy))
             ((and (not seconds) (equal reply '("invalid-duration")))
              (final-control-reply socket :invalid-duration))
             ((and seconds (equal reply (control-challenge target name seconds))
                   (not (broker-readable-p (sb-bsd-sockets:socket-file-descriptor socket)))
                   (same-broker-instance-p instance (broker-instance (instance-login instance))))
              ;; Do not reconnect, even on timeout. After submitting the secret,
              ;; only a definitive acknowledgement establishes the outcome.
              (let ((password (control-password (funcall prompt-function))))
                (unless (and (same-broker-instance-p instance (broker-instance (instance-login instance)))
                             (not (broker-readable-p (sb-bsd-sockets:socket-file-descriptor socket))))
                  (fail "Broker changed or unlock cancelled"))
                (handler-case
                    (progn
                      (write-control socket instance (list "password" password))
                      (unlock-outcome socket instance))
                  ((or error sb-ext:timeout) () :unknown))))
             (t (fail "Unexpected broker challenge")))))))

(defun brokerctl-check (args)
  ;; Non-interactive installation probes cannot change a session.
  (unless (and (= 2 (length args)) (zerop (sb-posix:getuid)) (zerop (sb-posix:geteuid)))
    (fail "Invalid installation check"))
  (let ((login (second args)))
    (cond ((equal (first args) "--validate") (broker-instance login :preflight t))
          ((equal (first args) "--ready")
           (with-broker-io (3)
             (let ((instance (broker-instance login)))
               (check-instance-socket instance :data)
               (unless (every (lambda (row) (equal "locked" (aref row 1))) (control-status instance))
                 (fail "Broker is not locked"))
               (let ((data (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
                 (unwind-protect
                      (progn
                        (setf (sb-bsd-sockets:non-blocking-mode data) t)
                        (sb-bsd-sockets:socket-connect data (instance-path instance))
                        (unless (= (broker-peer-uid data) (instance-service-uid instance))
                          (fail "Unexpected data listener")))
                   (sb-bsd-sockets:socket-close data))))))
          (t (fail "Unknown installation check")))))
