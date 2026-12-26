;;;; Shared by the two out-of-process broker integration suites.
(require :asdf)
(require :sb-posix)
(require :sb-bsd-sockets)
(load "src/packages.lisp")
(load "src/core.lisp")
(load "src/json.lisp")

(defpackage #:broker-tests
  (:use #:cl)
  (:import-from #:luna #:obj #:getv #:encode-json #:decode-json))
(in-package #:broker-tests)

(defun fmt (control &rest args) (apply #'format nil control args))
(defun path (dir file) (fmt "~A/~A" (string-right-trim "/" (namestring dir)) file))
(defparameter *build* (path (truename "./") "build"))
(defun seconds () (/ (get-internal-real-time) internal-time-units-per-second))
(defun unix-time () (- (get-universal-time) 2208988800))
(defun bytes (string) (sb-ext:string-to-octets string :external-format :utf-8))
(defun text (octets) (sb-ext:octets-to-string octets :external-format :utf-8))

;; Show the failed assertion, never its arguments, captured I/O or credentials.
(define-condition test-failure (error)
  ((reason :initarg :reason :reader failure-reason)))

(defmacro check (test &optional message)
  `(unless ,test
     (error 'test-failure :reason ,(or message (fmt "Check failed: ~S" test)))))

(defmacro with-test-errors (&body body)
  `(handler-case (progn ,@body)
     ((or error sb-ext:timeout) (e)
       (format *error-output* "Broker test failed: ~A~%"
               (if (typep e 'test-failure) (failure-reason e) (type-of e)))
       (uiop:quit 1))))

(defvar *markers* nil)

(defun random-bytes (n)
  (let ((buffer (make-array n :element-type '(unsigned-byte 8))))
    (with-open-file (s "/dev/urandom" :element-type '(unsigned-byte 8))
      (check (= n (read-sequence buffer s))))
    buffer))

(defun base64url (data)
  (substitute #\_ #\/ (substitute #\- #\+ (string-right-trim "=" (luna::encode-base64 data)))))

(defun marker ()
  (let ((value (base64url (random-bytes 24))))
    (sb-ext:atomic-push value *markers*)
    value))

(defun numeric-marker ()
  (let ((value (fmt "1~{~D~}" (map 'list (lambda (b) (mod b 10)) (random-bytes 12)))))
    (sb-ext:atomic-push value *markers*)
    value))

(defun contains-marker-p (data)
  (loop for value in *markers* thereis (search (if (stringp data) value (bytes value)) data)))

(defun check-output (data)
  (check (not (contains-marker-p data)) "Credential marker in output")
  data)

(defun frame (&rest changes)
  (let ((request (obj "profile" "lab" "method" "GET" "path" "/whoami"
                      "query" :null "body" :null "timeout" 20)))
    (loop for (field value) on changes by #'cddr
          do (setf (gethash (string-downcase field) request) value))
    (bytes (fmt "~A~%" (encode-json request)))))

;;; Keep the peer I/O unbuffered. A denied peer can be disconnected before
;;; its first write completes. Inspect errno at the syscall, not after SBCL
;;; has translated it into a stream error.
(sb-alien:define-alien-routine ("shutdown" peer-shutdown) sb-alien:int
  (fd sb-alien:int) (how sb-alien:int))
(sb-alien:define-alien-routine ("send" peer-send-foreign) sb-alien:long
  (fd sb-alien:int) (data sb-alien:system-area-pointer)
  (count sb-alien:unsigned-long) (flags sb-alien:int))

(defun disconnected-p (errno)
  (member errno (list sb-posix:epipe sb-posix:econnreset sb-posix:enotconn)))

(defun peer-send (stream data &key tolerate-disconnect)
  (let ((octets (coerce data '(simple-array (unsigned-byte 8) (*))))
        (fd (sb-sys:fd-stream-fd stream)))
    (sb-ext:with-timeout 15
      (sb-sys:with-pinned-objects (octets)
        (loop with offset = 0 while (< offset (length octets)) do
          (let* ((count (peer-send-foreign fd (sb-sys:sap+ (sb-sys:vector-sap octets) offset)
                                           (- (length octets) offset) #x4000)) ; MSG_NOSIGNAL
                 (errno (when (minusp count) (sb-alien:get-errno))))
            (cond ((plusp count) (incf offset count))
                  ((eql errno sb-posix:eintr))
                  ((and tolerate-disconnect (disconnected-p errno)) (return-from peer-send nil))
                  (t (error "UNIX socket write failed")))))))
    t))

(defun shutdown-write (stream &optional tolerate-disconnect)
  (unless (zerop (peer-shutdown (sb-sys:fd-stream-fd stream) 1))
    (check (and tolerate-disconnect (disconnected-p (sb-alien:get-errno)))
           "UNIX socket shutdown failed")))

(defun peer-read (stream buffer)
  (let ((fd (sb-sys:fd-stream-fd stream)))
    (loop
      (check (sb-sys:wait-until-fd-usable fd :input 10) "Broker reply timed out")
      (handler-case
          (return (sb-sys:with-pinned-objects (buffer)
                    (sb-posix:read fd (sb-sys:vector-sap buffer) (length buffer))))
        (sb-posix:syscall-error (e)
          (let ((errno (sb-posix:syscall-errno e)))
            (cond ((= errno sb-posix:econnreset) (return 0))
                  ((/= errno sb-posix:eintr) (error e)))))))))

(defun read-status (stream)
  (let ((reply (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (buffer (make-array 4096 :element-type '(unsigned-byte 8))))
    (loop for n = (peer-read stream buffer) while (plusp n) do
      (check (<= (+ (length reply) n) (* 20 1024 1024)))
      (dotimes (i n) (vector-push-extend (aref buffer i) reply)))
    (check-output reply)
    (when (plusp (length reply))
      (check (= (position 10 reply) (1- (length reply))))
      (or (getv (decode-json (text reply)) "status") (error "Missing broker status")))))

;;; Sample the broker and direct children while the HTTP helper is waiting.
;;; PR_SET_DUMPABLE, procfs permissions and exiting tasks can hide some files.
(defstruct probe pid sock checked)

(defmacro with-proc-access (&body body)
  `(handler-case (progn ,@body)
     (sb-posix:syscall-error (e)
       (unless (member (sb-posix:syscall-errno e)
                       (list sb-posix:eacces sb-posix:eperm sb-posix:enoent sb-posix:esrch))
         (error e)))))
(defun proc-names (directory)
  (let ((handle (sb-posix:opendir directory)))
    (unwind-protect
         (loop for item = (sb-posix:readdir handle) until (sb-alien:null-alien item)
               for name = (sb-posix:dirent-name item)
               when (digit-char-p (char name 0)) collect name)
      (sb-posix:closedir handle))))

(defun proc-fields (line)
  (remove "" (uiop:split-string line :separator '(#\Space #\Newline #\Tab)) :test #'equal))

(defun record-check (probe key)
  (pushnew key (probe-checked probe) :test #'equal))

(defun check-descriptors (probe dir)
  (let* ((fds (path dir "fd"))
         (targets (loop for fd in (proc-names fds) collect (sb-posix:readlink (path fds fd))))
         (listeners (list (probe-sock probe)
                          (namestring (merge-pathnames "control.sock" (probe-sock probe))))))
    (when (some (lambda (s) (or (uiop:string-prefix-p "/dev/tty" s)
                                (uiop:string-prefix-p "/dev/pts/" s))) targets)
      (record-check probe "INHERITED"))
    (dolist (line (uiop:read-file-lines "/proc/net/unix"))
      (let* ((row (proc-fields line)) (name (eighth row)))
        (when (member name listeners :test #'equal)
          (when (member (fmt "socket:[~A]" (seventh row)) targets :test #'equal)
            (record-check probe "INHERITED"))
          (when targets
            (record-check probe "curl/fd")
            (when (equal (fourth row) "00010000")
              (record-check probe (fmt "listener/~A" (file-namestring name))))))))))

(defun sample-process (probe pid role)
  (let ((dir (fmt "/proc/~A" pid)))
    (when (equal role "curl")
      (with-proc-access (check-descriptors probe dir)))
    (dolist (field '("cmdline" "environ"))
      (handler-case
          (with-open-file (in (path dir field) :external-format :latin-1)
            (when (contains-marker-p (uiop:slurp-stream-string in)) (record-check probe "LEAK"))
            (record-check probe (path role field)))
        (file-error ())))))

(defun check-processes (probe)
  (sample-process probe (probe-pid probe) "broker")
  (let ((tasks (fmt "/proc/~D/task" (probe-pid probe))))
    (dolist (task (with-proc-access (proc-names tasks)))
      (let ((children (handler-case (uiop:read-file-string (path (path tasks task) "children"))
                        (file-error () ""))))
        (dolist (pid (proc-fields children)) (sample-process probe pid "curl"))))))

;;; One disposable controller per profile. Use OpenSSL directly so each request
;;; can be paused while the tests exercise concurrent lock and shutdown paths.
(defstruct site name ca port (password (marker)) (token "") (ttl 3600) expiry
           calls failure numeric-echo pause-whoami probe)

(defun site-endpoint (site) (fmt "https://127.0.0.1:~D" (site-port site)))
(defun site-config (site &key (endpoint (site-endpoint site)) (ca (site-ca site)))
  (obj "endpoint" endpoint "username" (site-name site) "ca" ca))

(defun issue-token (site body)
  (unless (and (hash-table-p body) (= 2 (hash-table-count body))
               (equal (getv body "username") (site-name site))
               (equal (getv body "password") (site-password site)))
    (return-from issue-token (values 401 (obj "message" (site-password site)))))
  (setf (site-expiry site) (+ (unix-time) (site-ttl site))
        (site-token site) (fmt "e30.~A.~A" (base64url (encode-json (obj "exp" (site-expiry site)))) (marker)))
  (values 201 (obj "token" (site-token site))))

(defun whoami-response (site)
  (when (site-failure site)
    (return-from whoami-response
      (values (site-failure site) (obj "user" (site-password site) "message" (site-password site)
                                       "token" (site-token site)))))
  (when (site-pause-whoami site)
    (destructuring-bind (started resume stopping) (site-pause-whoami site)
      (setf (site-pause-whoami site) nil)
      (sb-thread:signal-semaphore started)
      (check (sb-thread:wait-on-semaphore resume :timeout 10))
      (when stopping (return-from whoami-response nil))))
  (values 200 (obj "user" (site-name site) "id" 7 "source" "local" "admin" :false "usergroups" (obj))))

(defun controller-response (site method route token body)
  (setf (site-calls site) (append (site-calls site) (list route)))
  (let ((lab (equal (site-name site) "lab"))
        (number (when (site-numeric-echo site) (parse-integer (site-password site)))))
    (cond
      ((not (member method '("GET" "POST") :test #'equal)) 405)
      ((and (equal method "POST") (equal route "/token")) (issue-token site body))
      ((and (equal method "GET") (equal route "/version")) (values 200 (obj "version" "fixture")))
      ((not (equal token (site-token site))) (values 401 (obj "message" (site-password site))))
      ((equal method "POST")
       (cond ((not (equal route "/config/cloud/sample")) 401)
             ((not (equal (getv body "config" "cloud" "sample" "type") "fixture")) 400)
             (lab 201) (t 403)))
      ((equal route "/config/cloud/sample/_delete") (if lab 204 403))
      ((equal route "/fixture/extension?value=a%26b") (values 200 (obj "custom" t)))
      ((equal route "/whoami")
       (if number (values 200 (obj "user" (site-name site) "admin" number)) (whoami-response site)))
      ((member route '("/config/node" "/config/node/n1") :test #'equal)
       (let ((node (cond ((not number) (obj "name" "n1" "status" "up"))
                         ((equal route "/config/node") (obj "name" "n1" "switch" number))
                         (t (obj "name" "n1" "interfaces" (vector (obj "interface" "eth0" "mtu" number)))))))
         (values 200 (obj "config" (obj "node" (obj "n1" node))))))
      (t 404))))

;;; The clients use curl with real certificate and hostname verification. Load
;;; only the TLS server functions needed for a single HTTP/1 request per socket.
(sb-alien:load-shared-object "libssl.so.3")
(sb-alien:define-alien-routine ("TLS_server_method" tls-method) (* t))
(sb-alien:define-alien-routine ("SSL_CTX_new" tls-context) (* t) (method (* t)))
(sb-alien:define-alien-routine ("SSL_CTX_free" free-context) sb-alien:void (ctx (* t)))
(sb-alien:define-alien-routine ("SSL_CTX_use_certificate_file" use-cert) sb-alien:int
  (ctx (* t)) (file sb-alien:c-string) (kind sb-alien:int))
(sb-alien:define-alien-routine ("SSL_CTX_use_PrivateKey_file" use-key) sb-alien:int
  (ctx (* t)) (file sb-alien:c-string) (kind sb-alien:int))
(sb-alien:define-alien-routine ("SSL_new" tls-new) (* t) (ctx (* t)))
(sb-alien:define-alien-routine ("SSL_free" tls-free) sb-alien:void (ssl (* t)))
(sb-alien:define-alien-routine ("SSL_set_fd" tls-fd) sb-alien:int (ssl (* t)) (fd sb-alien:int))
(sb-alien:define-alien-routine ("SSL_accept" tls-accept) sb-alien:int (ssl (* t)))
(sb-alien:define-alien-routine ("SSL_shutdown" tls-shutdown) sb-alien:int (ssl (* t)))
(sb-alien:define-alien-routine ("SSL_read" tls-read) sb-alien:int
  (ssl (* t)) (data sb-alien:system-area-pointer) (size sb-alien:int))
(sb-alien:define-alien-routine ("SSL_write" tls-write) sb-alien:int
  (ssl (* t)) (data sb-alien:system-area-pointer) (size sb-alien:int))

(defun read-request (ssl)
  (let* ((buffer (make-array 65536 :element-type '(unsigned-byte 8)))
         (separator (bytes (fmt "~C~%~C~%" #\Return #\Return)))
         (used 0))
    (labels ((receive ()
               (check (< used (length buffer)))
               (let ((n (sb-sys:with-pinned-objects (buffer)
                          (tls-read ssl (sb-sys:sap+ (sb-sys:vector-sap buffer) used)
                                    (- (length buffer) used)))))
                 ;; curl can reject the certificate before writing any HTTP.
                 (when (and (zerop used) (not (plusp n))) (return-from read-request nil))
                 (check (plusp n))
                 (incf used n))))
      (let* ((end (loop for i = (search separator buffer :end2 used) until i do (receive)
                        finally (return i)))
             (lines (uiop:split-string (text (subseq buffer 0 end)) :separator '(#\Newline #\Return)))
             (request (proc-fields (first lines)))
             (start (+ end 4)))
        (flet ((header (name)
                 (loop for line in (rest lines) for colon = (position #\: line)
                       when (and colon (string-equal name line :end2 colon))
                         return (string-trim '(#\Space #\Tab) (subseq line (1+ colon))))))
          (let ((size (parse-integer (or (header "Content-Length") "0"))))
            (loop until (>= used (+ start size)) do (receive))
            (values (first request) (second request) (header "x-access-tokens")
                    (when (plusp size) (decode-json (text (subseq buffer start (+ start size))))))))))))

(defun serve-request (ssl site)
  (multiple-value-bind (method route token body) (read-request ssl)
    (when method
      (multiple-value-bind (code payload) (controller-response site method route token body)
        (when code
          (when (site-probe site) (check-processes (site-probe site)))
          (let* ((json (if (= code 204) "" (encode-json (or payload (obj)))))
                 (response (bytes (fmt "HTTP/1.0 ~D Fixture~C~%Content-Type: application/json~C~%Content-Length: ~D~C~%~C~%~A"
                                       code #\Return #\Return (length (bytes json)) #\Return #\Return json))))
            (sb-sys:with-pinned-objects (response)
              (check (= (length response) (tls-write ssl (sb-sys:vector-sap response) (length response)))))
            (tls-shutdown ssl)))))))

;; Bound blocked handshakes and incomplete HTTP requests, including during
;; fixture shutdown. Linux SO_RCVTIMEO and SO_SNDTIMEO take a struct timeval.
(sb-alien:define-alien-routine ("setsockopt" set-socket-option) sb-alien:int
  (fd sb-alien:int) (level sb-alien:int) (option sb-alien:int)
  (value (* sb-alien:long)) (size sb-alien:unsigned-int))

(defun bound-connection (fd)
  (sb-alien:with-alien ((timeout (array sb-alien:long 2)))
    (setf (sb-alien:deref timeout 0) 15 (sb-alien:deref timeout 1) 0)
    (dolist (option '(20 21))
      (check (zerop (set-socket-option fd 1 option (sb-alien:addr (sb-alien:deref timeout 0))
                                       (sb-alien:alien-size (array sb-alien:long 2) :bytes)))))))
(defun serve-connection (context site socket)
  (let ((ssl (tls-new context)))
    (check (not (sb-alien:null-alien ssl)))
    (unwind-protect
         (let ((fd (sb-bsd-sockets:socket-file-descriptor socket)))
           (bound-connection fd)
           (check (= 1 (tls-fd ssl fd)))
           (when (= 1 (tls-accept ssl)) (serve-request ssl site)))
      (tls-free ssl))))

(defun run-controller (context listener site thunk)
  (let* ((stop (sb-thread:make-semaphore))
         (worker (sb-thread:make-thread
                  (lambda ()
                    (handler-case
                        (loop until (sb-thread:try-semaphore stop) do
                          (when (sb-sys:wait-until-fd-usable
                                 (sb-bsd-sockets:socket-file-descriptor listener) :input 0.1)
                            (let ((socket (sb-bsd-sockets:socket-accept listener)))
                              (unwind-protect (serve-connection context site socket)
                                (sb-bsd-sockets:socket-close socket)))))
                      (error (e) e)))
                  :name (site-name site))))
    (unwind-protect (funcall thunk site)
      (sb-thread:signal-semaphore stop)
      (let ((error (sb-thread:join-thread worker)))
        (when error (error error))))))

(defun call-with-cluster (home name thunk)
  (let* ((cert (path home (fmt "~A.pem" name)))
         (key (path home (fmt "~A.key" name)))
         (listener (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
         (context (tls-context (tls-method))))
    (unwind-protect
         (progn
           (check (not (sb-alien:null-alien context)))
           (uiop:run-program (list "openssl" "req" "-x509" "-newkey" "rsa:2048" "-nodes"
                                   "-days" "1" "-subj" (fmt "/CN=~A" name) "-addext"
                                   "subjectAltName=IP:127.0.0.1" "-out" cert "-keyout" key))
           (check (= 1 (use-cert context cert 1)))
           (check (= 1 (use-key context key 1)))
           (delete-file key)
           (sb-posix:chmod cert #o644)
           (sb-bsd-sockets:socket-bind listener #(127 0 0 1) 0)
           (sb-bsd-sockets:socket-listen listener 8)
           (let ((port (nth-value 1 (sb-bsd-sockets:socket-name listener))))
             (run-controller context listener (make-site :name name :ca cert :port port) thunk)))
      (sb-bsd-sockets:socket-close listener)
      (free-context context)
      (when (probe-file key) (delete-file key)))))

(defmacro with-cluster ((var directory name) &body body)
  `(call-with-cluster ,directory ,name (lambda (,var) ,@body)))
