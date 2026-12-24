(in-package #:luna)

;; One UTF-8 JSON object per direction, terminated by LF and a half-close.
;; Waiting for EOF before dispatch makes rejection of trailing data independent
;; of how the kernel split the request across recv calls.
(defconstant +agent-request-limit+ 65536)
(defconstant +agent-response-limit+ 4194304)

(defun agent-profile-name-p (name)
  (and (stringp name) (<= 1 (length name) 128)
       (every (lambda (c) (and (< (char-code c) 128)
                               (or (alphanumericp c) (find c "._-")))) name)))

(defun validate-agent-request (request)
  (let ((profile (getv request "profile")) (operation (getv request "operation"))
        (args (getv request "args")))
    (unless (and (hash-table-p request) (= 3 (hash-table-count request))
                 (agent-profile-name-p profile)
                 (stringp operation) (<= 1 (length operation) 128)
                 (every #'agent-profile-name-p (split #\Space operation))
                 (hash-table-p args)
                 ;; Structured arguments are flat. The operation grammar
                 ;; determines allowed keys, types and values at dispatch.
                 (loop for value being the hash-values of args
                       always (or (stringp value) (integerp value) (member value '(t :false))
                                  (and (vectorp value) (every #'stringp value)))))
      (usage-error "Invalid Luna agent request"))
    (values profile operation args)))

(defun wait-agent-socket (socket direction)
  ;; Observe the enclosing deadline, without running unrelated event handlers.
  (unless (sb-sys:wait-until-fd-usable (sb-bsd-sockets:socket-file-descriptor socket)
                                       direction nil nil)
    (error 'transport-error :message "Luna agent timeout")))

(defun read-agent-frame (socket limit)
  (let ((bytes (make-array 8192 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (chunk (make-array 8192 :element-type '(unsigned-byte 8))))
    (loop
      (wait-agent-socket socket :input)
      (multiple-value-bind (buffer count)
          (sb-bsd-sockets:socket-receive socket chunk nil :dontwait t)
        (unless buffer (fail "Luna agent read failed"))
        (when (zerop count) (return))
        (when (> (+ count (length bytes)) limit) (fail "Luna agent frame too large"))
        (dotimes (i count) (vector-push-extend (aref buffer i) bytes))))
    (let ((end (1- (length bytes))))
      (unless (eql (position 10 bytes) end) (fail "Invalid Luna agent frame"))
      (decode-json (sb-ext:octets-to-string bytes :external-format :utf-8 :end end)
                   :reject-duplicates t))))

(defun write-agent-frame (socket json limit)
  (when (or (>= (length json) limit) (find #\Newline json)) (fail "Invalid Luna agent frame"))
  (let ((bytes (sb-ext:string-to-octets (concatenate 'string json (string #\Newline))
                                        :external-format :utf-8)))
    (when (> (length bytes) limit) (fail "Luna agent frame too large"))
    (loop with start = 0 while (< start (length bytes)) do
      (wait-agent-socket socket :output)
      ;; SOCKET-SEND has no start parameter. Bound copying on partial writes.
      (let* ((chunk (subseq bytes start (min (+ start 8192) (length bytes))))
             (sent (sb-bsd-sockets:socket-send socket chunk nil :dontwait t :nosignal t)))
        (unless (and sent (plusp sent)) (fail "Luna agent write failed"))
        (incf start sent))))
  (sb-bsd-sockets:socket-shutdown socket :direction :output))

(defmacro with-agent-io ((seconds) &body body)
  ;; In particular, UTF-8 decoding conditions may carry the peer's bytes.
  `(handler-case (sb-sys:with-deadline (:seconds ,seconds) ,@body)
     ((or error sb-ext:timeout) ()
       (error 'transport-error :message "Luna agent unavailable or invalid exchange"))))

(defun read-agent-request (socket)
  (with-agent-io (5)
    (validate-agent-request (read-agent-frame socket +agent-request-limit+))))

(defun write-agent-response (socket json-string)
  (with-agent-io (5)
    (write-agent-frame socket json-string +agent-response-limit+)))

(defun agent-call (socket-path profile-name operation-path args)
  "Return the agent's report as a JSON object. Never retry a failed call."
  (with-agent-io (60)
    (unless (and (stringp socket-path) (plusp (length socket-path))
                 (char= #\/ (char socket-path 0)) (not (find #\Null socket-path))
                 (< (length (sb-ext:string-to-octets socket-path :external-format :utf-8)) 108))
      (fail "Invalid Luna agent socket path"))
    (let ((request (obj "profile" profile-name "operation" (join " " operation-path) "args" args)))
      (validate-agent-request request)
      (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
        (unwind-protect
             (progn
               ;; Fail immediately if the local listener backlog is full.
               (setf (sb-bsd-sockets:non-blocking-mode socket) t)
               (sb-bsd-sockets:socket-connect socket socket-path)
               (write-agent-frame socket (encode-json request) +agent-request-limit+)
               (let ((report (read-agent-frame socket +agent-response-limit+)))
                 (unless (stringp (getv report "status")) (fail "Invalid Luna agent response"))
                 report))
          (sb-bsd-sockets:socket-close socket))))))
