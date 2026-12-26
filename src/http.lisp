(in-package #:luna)

;;; Resolve paths at run time, never while building an executable.
(defvar *personal-directory* nil)
(defvar *controller-directory* #p"/trinity/local/luna/cli/config/")

;;; Bind around a trusted client's entire lifetime, including login and probes.
(defvar *strict-http* nil)
(defvar *isolated-curl* nil)
(defvar *http-response-limit* (* 16 1024 1024))

(defun personal-directory ()
  (or *personal-directory*
      (merge-pathnames ".luna/" (uiop:ensure-directory-pathname
                                 (or (uiop:getenv "HOME") (user-homedir-pathname))))))

(defun personal-ini () (merge-pathnames "luna.ini" (personal-directory)))
(defun controller-ini () (merge-pathnames "luna.ini" *controller-directory*))
(defun personal-token () (merge-pathnames "token" (personal-directory)))

(defun http-readable-p (file)
  (ignore-errors (and (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:stat file)))
                      (sb-posix:access file sb-posix:r-ok))))

(defun http-existing-p (file)
  ;; A missing personal file permits native controller discovery. A denied
  ;; or broken one must never silently select another account.
  (handler-case (sb-posix:lstat file)
    (sb-posix:syscall-error (e)
      (unless (= (sb-posix:syscall-errno e) sb-posix:enoent)
        (fail "Cannot inspect Luna credentials")))))

(defun ini-trim (string)
  (string-trim '(#\Space #\Tab #\Return #\Newline) string))

(defun read-ini (file)
  "Return section -> upper-case option -> literal string, or NIL if unreadable."
  (when (http-readable-p file)
    (handler-case
        (let ((ini (obj)) section)
          (with-open-file (in file :external-format :utf-8)
            (loop for raw = (read-line in nil) while raw
                  for line = (ini-trim raw)
                  for delimiter = (position-if (lambda (c) (find c "=:")) line)
                  unless (or (zerop (length line)) (find (char line 0) "#;"))
                    do (cond ((and (char= (char line 0) #\[)
                                   (char= (char line (1- (length line))) #\]))
                              (let* ((name (subseq line 1 (1- (length line))))
                                     (key (if (string-equal name "API") "API" name)))
                                (when (and (equal key "API") (getv ini key))
                                  (fail "Duplicate API section"))
                                (setf section (obj) (gethash key ini) section)))
                             ((and section delimiter)
                              (let ((key (string-upcase (ini-trim (subseq line 0 delimiter)))))
                                (when (and (eq section (getv ini "API")) (gethash key section))
                                  (fail "Duplicate API option"))
                                (setf (gethash key section) (ini-trim (subseq line (1+ delimiter))))))
                             (t (fail "Invalid Luna INI file")))))
          ini)
      (luna-error (condition) (error condition))
      (error () (fail "Cannot read Luna INI file")))))

(defun http-ini-string (ini)
  (with-output-to-string (out)
    (dolist (name (keys ini))
      (format out "[~a]~%" name)
      (maphash (lambda (key value) (format out "~a = ~a~%" key value)) (getv ini name))
      (terpri out))))

(defun http-private-directory (&key create)
  ;; LSTAT the directory without a trailing slash to reject symlinks.
  (let ((dir (string-right-trim "/" (namestring (personal-directory)))))
    (when create (ignore-errors (sb-posix:mkdir dir #o700)))
    (let ((stat (ignore-errors (sb-posix:lstat dir))))
      (when (or create stat)
        (unless (and stat (sb-posix:s-isdir (sb-posix:stat-mode stat))
                     (= (sb-posix:geteuid) (sb-posix:stat-uid stat)))
          (fail "Luna credential directory is not private"))
        (handler-case (sb-posix:chmod dir #o700)
          (error () (fail "Cannot secure Luna credential directory")))))))

(defun http-unlink (file)
  (handler-case (progn (sb-posix:unlink file) file)
    (sb-posix:syscall-error (e)
      (unless (= (sb-posix:syscall-errno e) sb-posix:enoent)
        (fail "Cannot remove Luna credential file")))))

(defun http-private-write (file content)
  ;; mkstemp creates a private inode. Rename within the same directory so
  ;; concurrent readers cannot observe a partial file or a permissions gap.
  (handler-case
      (multiple-value-bind (fd temporary)
          (sb-posix:mkstemp (concatenate 'string (namestring file) ".XXXXXX"))
        (unwind-protect
             (progn
               (with-open-stream (out (sb-sys:make-fd-stream fd :output t :element-type 'character
                                                               :external-format :utf-8))
                 (write-string content out))
               (sb-posix:chmod temporary #o600)
               (sb-posix:rename temporary file)
               (setf temporary nil))
          (when temporary (ignore-errors (sb-posix:unlink temporary)))))
    (error () (fail "Cannot write Luna credentials or token cache: run luna access login to work as yourself"))))

;;; Curl reads a generated configuration from a pipe. Never put a URL,
;;; token, body or password in argv, a shell command or a temporary file.
(defun http-escape (string &optional path-p)
  (with-output-to-string (out)
    (loop for byte across (sb-ext:string-to-octets string :external-format :utf-8)
          for c = (code-char byte)
          do (if (or (<= 48 byte 57) (<= 65 byte 90) (<= 97 byte 122)
                     (find c "-._~") (and path-p (char= c #\/)))
                 (write-char c out)
                 (format out "%~2,'0X" byte)))))

(defun http-url (base request)
  (let ((query (request-query request)))
    (format nil "~a~a~@[?~a~]" base (http-escape (request-path request) t)
            (when (and query (plusp (hash-table-count query)))
              (join "&" (loop for key in (keys query)
                              collect (format nil "~a=~a" (http-escape key)
                                              (http-escape (text (getv query key))))))))))

(defun http-fail (fmt &rest args)
  (error 'transport-error :message (apply #'format nil fmt args)))
(defun http-config-option (out option value)
  (format out "~a = \"" option)
  (loop for c across value do
    (when (or (< (char-code c) 32) (= (char-code c) 127))
      (fail "Invalid character in HTTP request"))
    (when (find c "\\\"") (write-char #\\ out))
    (write-char c out))
  (write-line "\"" out))

(defun http-curl-config (request url verify token &optional ca-file)
  (with-output-to-string (out)
    (http-config-option out "url" url)
    (http-config-option out "request" (ecase (request-method request) (:get "GET") (:post "POST")))
    (let ((timeout (or (request-timeout request) 20)))
      (when *strict-http*
        (unless (and verify (uiop:string-prefix-p "https://" url))
          (fail "Luna requires verified HTTPS"))
        (unless (typep timeout '(integer 1 180)) (fail "Invalid HTTP timeout"))
        (http-config-option out "noproxy" "*")
        (http-config-option out "proto" "=https"))
      (http-config-option out "max-time" (princ-to-string timeout)))
    (when ca-file
      (unless (and verify (eql 0 (search "https://" url)))
        (fail "A CA file requires verified HTTPS"))
      (http-config-option out "cacert" ca-file))
    (unless verify (write-line "insecure" out))
    (when token (http-config-option out "header" (format nil "x-access-tokens: ~a" token)))
    (when (request-headers request)
      (maphash (lambda (key value)
                 (unless (and (plusp (length key))
                              (every (lambda (c) (or (alphanumericp c) (find c "-_"))) key))
                   (fail "Invalid HTTP header"))
                 (http-config-option out "header" (format nil "~a: ~a" key value)))
               (request-headers request)))
    (when (request-body request)
      (http-config-option out "header" "Content-Type: application/json")
      (http-config-option out "data-raw" (encode-json (request-body request))))))

(defun http-read-octets (stream)
  ;; Bound the stream itself (including curl's trailer), even without Content-Length.
  (let* ((limit (and *strict-http* *http-response-limit*))
         (capacity (if limit (1+ limit) array-dimension-limit))
         (result (make-array (min 8192 capacity) :element-type '(unsigned-byte 8) :adjustable t)))
    (loop for start = 0 then end
          for end = (read-sequence result stream :start start)
          when (and limit (> end limit)) do (http-fail "Luna HTTP response too large")
          when (< end (length result)) return (subseq result 0 end)
          do (adjust-array result (min capacity (* 2 end))))))

;; Give the isolated helper a separate budget for pipe I/O and exit. Curl's
;; max-time applies to the transfer, not to reading its configuration.
(defvar *http-helper-seconds* nil)

;; An isolated helper that cannot be reaped is a fatal broker failure, not a
;; recoverable transport error. Unwind to the supervisor for group cleanup.
(define-condition http-helper-stuck (serious-condition) ())

(defun finish-http-helper (process completed)
  (cond (*isolated-curl*
         (handler-case
             (sb-sys:with-deadline (:seconds 2)
               (unless completed
                 (when (uiop:process-alive-p process)
                   (uiop:terminate-process process :urgent t)))
               (loop while (uiop:process-alive-p process) do (sleep 0.01))
               (uiop:wait-process process))
           ((or error sb-ext:timeout) () (error 'http-helper-stuck))))
        (t
         (unless completed (ignore-errors (uiop:terminate-process process :urgent t)))
         (uiop:wait-process process))))

(defun http-curl-run (configuration)
  ;; Curl >= 7.83 supplies header_json. Keep the write-out marker outside
  ;; the body, even for an empty response or arbitrary binary content.
  (let ((input (sb-ext:string-to-octets configuration :external-format :utf-8)))
    (when (> (length input) 10000000) (fail "HTTP request exceeds curl config limit"))
    (handler-case
        ;; Disable curlrc first. The isolated broker also discards the inherited
        ;; environment (including SSLKEYLOGFILE, proxy and trust overrides).
        (let ((process (apply #'uiop:launch-program
                              (cons (if *isolated-curl* "/usr/bin/curl" "curl")
                                    '("--disable" "--silent" "--globoff" "--path-as-is"
                                      "--proto" "=http,https" "--write-out" "\\nLUNA:%{http_code}:%{header_json}"
                                      "--config" "-"))
                              :input :stream :output :stream :error-output nil
                              :element-type '(unsigned-byte 8)
                              (when *isolated-curl* '(:environment ("LC_ALL=C")))))
              bytes status)
          (flet ((exchange ()
                   (with-open-stream (out (uiop:process-info-output process))
                     (with-open-stream (in (uiop:process-info-input process))
                       (write-sequence input in))
                     (http-read-octets out))))
            (unwind-protect
                 (setf bytes
                       (if *http-helper-seconds*
                           (sb-sys:with-deadline (:seconds *http-helper-seconds*)
                             (prog1 (exchange)
                               (loop while (uiop:process-alive-p process) do (sleep 0.01))))
                           (exchange)))
              (setf status (finish-http-helper process bytes))))
          (values bytes status))
      (sb-ext:timeout () (http-fail "HTTP helper timed out"))
      (transport-error (condition) (error condition))
      (error () (http-fail "Cannot execute HTTP request using curl")))))

(defun http-curl-response (bytes)
  (let* ((marker (sb-ext:string-to-octets (format nil "~%LUNA:")))
         (end (or (search marker bytes :from-end t) (fail "Invalid HTTP response")))
         (start (+ end (length marker)))
         (status (parse-integer (sb-ext:octets-to-string bytes :start start :end (+ start 3))))
         (headers (ignore-errors (decode-json (sb-ext:octets-to-string bytes :start (+ start 4)
                                                                             :external-format :utf-8))))
         (body (when (plusp end)
                 (let ((string (ignore-errors (sb-ext:octets-to-string bytes :end end
                                                                              :external-format :utf-8))))
                   (if string (or (ignore-errors (decode-json string)) string) (subseq bytes 0 end))))))
    (make-response :body body :status status :headers headers)))

(defvar *http-runner* #'http-curl-run)
(defvar *http-sleep* #'sleep)

(defun http-exchange (base verify request &optional token probe ca-file)
  (handler-case
      (let* ((url (http-url base request))
             (config (http-curl-config request url verify token ca-file))
             (*http-helper-seconds*
               (when *isolated-curl*
                 (let ((budget (+ 5 (or (request-timeout request) 20))))
                   (min budget (or *http-helper-seconds* budget)))))
             ;; Even a GET can mutate Luna. Never replay a strict request.
             (retries (if (and (not *strict-http*) (not probe) (eql (search "https://" base) 0)) 6 0)))
        (loop for attempt from 0
              do (multiple-value-bind (bytes code) (funcall *http-runner* config)
                   (cond ((zerop code)
                          (let* ((response (http-curl-response bytes))
                                 (status (response-status response)))
                           (when (or (= status 500) (and *strict-http* (member status '(401 403))))
                              (error 'daemon-error :status status :message (response-message response)))
                            ;; Keep the final gateway response for actions that interpret 503.
                            (unless (and (< attempt retries) (member status '(502 503 504)))
                              (return response))))
                         ;; DNS/connect failures only. A timed-out GET may have changed state.
                         ((and (< attempt retries) (member code '(5 6 7))))
                         ((and *strict-http* (eql code 28)) (http-fail "Luna HTTP request timed out"))
                         (probe (http-fail "Unable to reach Luna daemon. Check the configuration."))
                         ((typep code '(integer 1 255)) (http-fail "HTTP request failed (curl error ~d)" code))
                         (t (http-fail "HTTP request failed"))))
                 (when (plusp attempt) (funcall *http-sleep* (* 0.2d0 (ash 1 attempt))))))
    (luna-error (condition) (error condition))
    (error () (http-fail "Cannot exchange HTTP request with Luna daemon"))))

;;; JWT expiry is a cache hint, never authorization.
(defun http-jwt-bytes (part)
  (let ((base64 (substitute #\/ #\_ (substitute #\+ #\- part))))
    (decode-base64 (concatenate 'string base64 (make-string (mod (- (length part)) 4)
                                                           :initial-element #\=)))))

(defun http-jwt-expiry (token)
  "Return the JWT expiry in universal time, or NIL for an unusable token."
  (ignore-errors
    (let ((parts (split #\. token)))
      (when (and (= 3 (length parts)) (every #'plusp (mapcar #'length parts))
                 (every (lambda (c) (or (alphanumericp c) (find c "._-"))) token))
        (flet ((decode (part)
                 (decode-json (sb-ext:octets-to-string (http-jwt-bytes part) :external-format :utf-8))))
          (let ((exp (getv (decode (second parts)) "exp")))
            (when (and (hash-table-p (decode (first parts))) (http-jwt-bytes (third parts))
                       (realp exp))
              (+ exp 2208988800))))))))

(defun http-cached-token (file)
  (ignore-errors
    (when (http-readable-p file)
      (let* ((token (uiop:read-file-string file)) (expiry (http-jwt-expiry token)))
        (when (and expiry (> expiry (get-universal-time))) token)))))

(defun authentication-settings (api)
  (let* ((label (getv api "AUTHENTICATION"))
         (mode (or (find (or label "native") '(:native :standalone :interactive :delegated)
                         :test #'string-equal)
                   (fail "Unknown Luna authentication mode")))
         (ref (getv api "CREDENTIAL")))
    (if (eq mode :native)
        (when ref (fail "Named credentials require an explicit authentication mode"))
        (unless (and (stringp ref) (<= 1 (length ref) 64) (alphanumericp (char ref 0))
                     (every (lambda (c) (and (< (char-code c) 128)
                                             (or (alphanumericp c) (find c "_-")))) ref)
                     (string-equal "https" (getv api "PROTOCOL"))
                     (member (getv api "VERIFY_CERTIFICATE") '("yes" "true" "y") :test #'string-equal)
                     (not (set-difference (keys api)
                                          '("AUTHENTICATION" "CREDENTIAL" "PROTOCOL" "VERIFY_CERTIFICATE")
                                          :test #'equal)))
          (fail "Named authentication requires a credential reference and verified HTTPS without secrets")))
    (values mode ref)))

(defun read-authentication-settings (file)
  "Read the authentication mode and public credential reference from an explicit INI."
  (authentication-settings (or (getv (read-ini file) "API") (fail "Missing Luna API section"))))

(defun require-native-authentication (api)
  (unless (eq :native (authentication-settings api))
    (fail "Use the named Luna inventory client for this authentication mode")))

(define-condition invalid-luna-password (usage-error) ()
  (:default-initargs :message "Password rejected: Luna strips double quotes (\"). Use a password without them."))

(defun check-luna-password (password)
  (when (find #\" password) (error 'invalid-luna-password))
  password)

(defparameter *luna-password-prompt*
  "Luna strips double quotes (\"). Do not include them. Password: ")

(defun http-settings (api)
  (require-native-authentication api)
  (dolist (key '("USERNAME" "PASSWORD" "PROTOCOL" "ENDPOINT" "VERIFY_CERTIFICATE"))
    (unless (getv api key) (fail "~a is not found in API section" key)))
  (check-luna-password (getv api "PASSWORD"))
  (let ((scheme (string-downcase (getv api "PROTOCOL")))
        (endpoint (string-right-trim "/" (getv api "ENDPOINT")))
        (verify (member (getv api "VERIFY_CERTIFICATE") '("yes" "true" "y") :test #'string-equal))
        (ca-file (getv api "CA_FILE")))
    (unless (and (member scheme '("https" "http") :test #'equal) (plusp (length endpoint))
                 (not (find-if (lambda (c) (or (find c "@?# ") (< (char-code c) 32))) endpoint)))
      (fail "Invalid Luna daemon address"))
    (when (and *strict-http* (not (and verify (equal scheme "https"))))
      (fail "Luna requires HTTPS and VERIFY_CERTIFICATE=yes"))
    (when ca-file
      (unless (and verify (equal scheme "https"))
        (fail "CA_FILE requires HTTPS and VERIFY_CERTIFICATE=yes"))
      (unless (and (uiop:string-prefix-p "/" ca-file) (http-readable-p ca-file))
        (fail "CA_FILE must be an absolute path to a readable file")))
    (values (format nil "~a://~a" scheme endpoint) verify ca-file)))

(defun http-api-exchange (api request &optional token probe)
  (multiple-value-bind (base verify ca-file) (http-settings api)
    ;; Only the legacy, unauthenticated probe skips certificate checks.
    (http-exchange base (and verify (or *strict-http* (not probe) ca-file)) request token probe ca-file)))

(defun http-fetch-token (api)
  (let* ((request (make-request :method :post :path "/token" :timeout 20
                                :body (obj "username" (getv api "USERNAME")
                                           "password" (getv api "PASSWORD"))))
         (response (http-api-exchange api request))
         (body (response-body response))
         (token (and (hash-table-p body) (getv body "token"))))
    (unless (and (= (response-status response) 201) (stringp token) (plusp (length token))
                 (every (lambda (c) (<= 33 (char-code c) 126)) token))
      (error 'daemon-error :status (response-status response)
             :message (format nil "Authentication failed (HTTP ~d)" (response-status response))))
    token))

(defun http-client (&key progress (policy +default-policy+))
  (validate-policy policy)
  (let* ((personal (or (null *controller-directory*)
                       (if *strict-http* (http-existing-p (personal-ini)) (http-readable-p (personal-ini)))))
         (file (if personal (personal-ini) (controller-ini)))
         (cache (if personal (personal-token) (merge-pathnames "token.txt" *controller-directory*)))
         (ini (or (read-ini file) (fail "Cannot read Luna credentials: run luna access login")))
         (api (or (getv ini "API") (fail "API section is not found in Luna credentials"))))
    (http-settings api)
    (labels ((renew ()
               (let ((token (http-fetch-token api)))
                 (http-private-write cache token)
                 token))
             (send (request)
               (if (and (eq (request-method request) :get) (equal (request-path request) "/version"))
                   (http-api-exchange api request nil t)
                   (let* ((token (or (http-cached-token cache) (renew)))
                          (response (http-api-exchange api request token)))
                     (if (= 401 (response-status response))
                         (http-api-exchange api request (renew))
                         response)))))
      (make-client :transport #'send :progress progress :policy policy))))

(defun validate-daemon (client)
  (request client :get "/version"))

(defun http-prompt (prompt &optional (out *standard-output*))
  (write-string prompt out)
  (finish-output out)
  (or (read-line *standard-input* nil) (fail "Input required")))

(defun http-hidden-prompt (fd prompt out)
  (let ((original (sb-posix:tcgetattr fd)) (hidden (sb-posix:tcgetattr fd)))
    (setf (sb-posix:termios-lflag hidden) (logandc2 (sb-posix:termios-lflag hidden) sb-posix:echo))
    (unwind-protect
         (progn (sb-posix:tcsetattr fd sb-posix:tcsaflush hidden)
                (when (logtest sb-posix:echo (sb-posix:termios-lflag (sb-posix:tcgetattr fd)))
                  (fail "Cannot disable terminal echo"))
                (http-prompt prompt out))
      (sb-posix:tcsetattr fd sb-posix:tcsaflush original)
      (terpri out)
      (finish-output out))))

(defun prompt-password (prompt)
  (if (interactive-stream-p *standard-input*)
      (http-hidden-prompt 0 prompt *error-output*)
      (http-prompt prompt *error-output*)))

(defun login (inv)
  (let* ((file (personal-ini)) (cache (personal-token))
         (ini (or (read-ini file) (obj)))
         (controller (when *controller-directory* (getv (read-ini (controller-ini)) "API"))))
    (require-native-authentication (getv ini "API"))
    (require-native-authentication controller)
    (login-native inv file cache ini controller)))

(defun login-native (inv file cache ini controller)
  (let* ((name (arg inv "username"))
         (username (cond ((truth name) name)
                         ((zerop (sb-posix:geteuid))
                          (fail "root already holds the controller account; give a username to log in as somebody else"))
                         (t (http-prompt "Username: "))))
         (password (check-luna-password (prompt-password *luna-password-prompt*)))
         ;; Select the CA and endpoint together. Never transfer a personal
         ;; trust setting to a controller discovered during a later login.
         (personal (getv ini "API"))
         (target (if (or (null *controller-directory*) (getv personal "CA_FILE")) personal controller))
         (ca-file (getv target "CA_FILE"))
         (endpoint (or (getv target "ENDPOINT")
                       (and controller (eq target controller) "localhost:7050")
                       (http-prompt "Daemon endpoint (host:port): ")))
         (api (obj "USERNAME" username "PASSWORD" password "ENDPOINT" endpoint
                   "PROTOCOL" (or (getv target "PROTOCOL") "https")
                   "VERIFY_CERTIFICATE" (or (getv target "VERIFY_CERTIFICATE") "no"))))
    (when ca-file (setf (gethash "CA_FILE" api) ca-file))
    (dolist (value (list username password endpoint))
      (unless (and (equal value (ini-trim value)) (not (find #\Newline value)) (not (find #\Return value)))
        (fail "Login values must fit on a single INI line without outer whitespace")))
    (http-private-directory :create t)
    (http-unlink cache)
    (save-login ini api file cache (http-fetch-token api))))

(defun save-login (ini api file cache token)
  (setf (gethash "API" ini) api)
  (http-private-write file (http-ini-string ini))
  (http-private-write cache token)
  (message-result "Logged in. Personal credentials and token cache saved."))

(defun logout (inv)
  (declare (ignore inv))
  (require-native-authentication (getv (read-ini (personal-ini)) "API"))
  (http-private-directory)
  (let ((removed (remove nil (mapcar #'http-unlink (list (personal-ini) (personal-token))))))
    (message-result (if removed "Removed personal Luna credentials or token cache."
                        "Nothing to remove: you were not logged in."))))
