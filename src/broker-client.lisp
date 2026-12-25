(in-package #:luna)

;; One UTF-8 JSON object per direction, terminated by LF and a half-close.
;; Waiting for EOF before dispatch makes rejection of trailing data independent
;; of how the kernel split the request across recv calls.
;; Allow encoded documents and the strict transport's 16 MiB response plus framing.
(defconstant +broker-request-limit+ (* 8 1024 1024))
(defconstant +broker-response-limit+ (* 20 1024 1024))

(defun broker-profile-name-p (name)
  (and (stringp name) (<= 1 (length name) 128)
       (every (lambda (c) (and (< (char-code c) 128)
                               (or (alphanumericp c) (find c "._-")))) name)))

(defun broker-request-frame (name request)
  (obj "profile" name "method" (ecase (request-method request) (:get "GET") (:post "POST"))
       "path" (request-path request) "timeout" (or (request-timeout request) 20)
       "query" (or (request-query request) :null) "body" (or (request-body request) :null)))

(defun validate-broker-request (frame)
  ;; The client owns the operation, including any discovery, document processing
  ;; and polling. Accept only origin-relative requests, never URLs or headers.
  (let ((name (getv frame "profile")) (method (getv frame "method"))
        (route (getv frame "path")) (timeout (getv frame "timeout"))
        (query (getv frame "query")) (body (getv frame "body")))
    (unless (and (hash-table-p frame) (= 6 (hash-table-count frame))
                 (broker-profile-name-p name) (member method '("GET" "POST") :test #'equal)
                 (typep timeout '(integer 1 180))
                 (stringp route) (<= 2 (length route) 65536) (char= #\/ (char route 0))
                 (not (find #\\ route)) (every #'graphic-char-p route)
                 (not (intersection (rest (split #\/ route)) '("" "." "..") :test #'equal))
                 (or (eq query :null)
                     (and (hash-table-p query)
                          (loop for value being the hash-values of query
                                never (or (hash-table-p value) (record-array-p value)))))
                 (or (eq body :null) (hash-table-p body)))
      (usage-error "Invalid Luna broker request"))
    (values name (make-request :method (if (equal method "GET") :get :post)
                               :path route :timeout timeout :headers (obj)
                               :query (unless (eq query :null) query)
                               :body (unless (eq body :null) body)))))

(defun wait-broker-socket (socket direction &optional serve-events)
  ;; Only the foreground broker opts into terminal events during request reads.
  (unless (sb-sys:wait-until-fd-usable (sb-bsd-sockets:socket-file-descriptor socket)
                                       direction nil serve-events)
    (error 'transport-error :message "Luna broker timeout")))

(defun read-broker-frame (socket limit &optional serve-events)
  (let ((bytes (make-array 8192 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (chunk (make-array 8192 :element-type '(unsigned-byte 8))))
    (loop
      (wait-broker-socket socket :input serve-events)
      (multiple-value-bind (buffer count)
          (sb-bsd-sockets:socket-receive socket chunk nil :dontwait t)
        (unless buffer (fail "Luna broker read failed"))
        (when (zerop count) (return))
        (when (> (+ count (length bytes)) limit) (fail "Luna broker frame too large"))
        (dotimes (i count) (vector-push-extend (aref buffer i) bytes))))
    (let ((end (1- (length bytes))))
      (unless (eql (position 10 bytes) end) (fail "Invalid Luna broker frame"))
      (decode-json (sb-ext:octets-to-string bytes :external-format :utf-8 :end end)
                   :reject-duplicates t))))

(defun write-broker-frame (socket json limit)
  (when (or (>= (length json) limit) (find #\Newline json)) (fail "Invalid Luna broker frame"))
  (let ((bytes (sb-ext:string-to-octets (concatenate 'string json (string #\Newline))
                                        :external-format :utf-8)))
    (when (> (length bytes) limit) (fail "Luna broker frame too large"))
    (loop with start = 0 while (< start (length bytes)) do
      (wait-broker-socket socket :output)
      ;; SOCKET-SEND has no start parameter. Bound copying on partial writes.
      (let* ((chunk (subseq bytes start (min (+ start 8192) (length bytes))))
             (sent (sb-bsd-sockets:socket-send socket chunk nil :dontwait t :nosignal t)))
        (unless (and sent (plusp sent)) (fail "Luna broker write failed"))
        (incf start sent))))
  (sb-bsd-sockets:socket-shutdown socket :direction :output))

(defmacro with-broker-io ((seconds) &body body)
  ;; In particular, UTF-8 decoding conditions may carry the peer's bytes.
  `(handler-case (sb-sys:with-deadline (:seconds ,seconds) ,@body)
     ((or error sb-ext:timeout) ()
       (error 'transport-error :message "Luna broker unavailable or invalid exchange"))))

(defun read-broker-request (socket &optional serve-events)
  (with-broker-io (5)
    (validate-broker-request (read-broker-frame socket +broker-request-limit+ serve-events))))

(defun write-broker-response (socket json-string)
  (with-broker-io (5)
    (write-broker-frame socket json-string +broker-response-limit+)))

(defun broker-exchange (socket-path profile-name request)
  "One socket per exchange. Do not replay a request after a lost reply."
  (with-broker-io ((+ 40 (or (request-timeout request) 20)))
    (unless (and (stringp socket-path) (plusp (length socket-path))
                 (char= #\/ (char socket-path 0)) (not (find #\Null socket-path))
                 (< (length (sb-ext:string-to-octets socket-path :external-format :utf-8)) 108))
      (fail "Invalid Luna broker socket path"))
    (let ((frame (broker-request-frame profile-name request)))
      (validate-broker-request frame)
      (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
        (unwind-protect
             (progn
               ;; Fail immediately if the local listener backlog is full.
               (setf (sb-bsd-sockets:non-blocking-mode socket) t)
               (sb-bsd-sockets:socket-connect socket socket-path)
                (write-broker-frame socket (encode-json frame) +broker-request-limit+)
                (read-broker-frame socket +broker-response-limit+))
          (sb-bsd-sockets:socket-close socket))))))

(defun broker-response (frame)
  (let ((status (getv frame "status")) (code (getv frame "http")))
    (cond ((equal status "denied")
           (error 'daemon-error :status 403 :message "Luna broker profile locked or unavailable"))
          ((and (equal status "failed") (typep code '(integer 100 599)))
           (error 'daemon-error :status code :message (format nil "HTTP ~D" code)))
          ((and (equal status "ok") (typep code '(integer 100 599)))
           (make-response :status code :body (getv frame "body")))
          (t (http-fail "Luna broker exchange failed. Check operation state before retrying")))))

(defun broker-client (profile &key progress)
  "Use the normal Luna handlers with a credential-free socket transport."
  (make-client :policy (profile-policy profile) :progress progress
               :transport (lambda (request)
                            (broker-response (broker-exchange (profile-socket profile)
                                                              (profile-name profile) request)))))
