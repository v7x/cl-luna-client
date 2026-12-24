(in-package #:luna-lode)

(defun fixture-ini (endpoint &optional ca)
  (format nil "[API]~%ENDPOINT=~a~%USERNAME=fixture~%PASSWORD=~%PROTOCOL=https~%VERIFY_CERTIFICATE=yes~%~@[CA_FILE=~a~%~]"
          endpoint ca))

(defun fixture-token ()
  ;; A structurally valid cache hint for the stub. No signing key or live identity.
  (format nil "e30.~a.e30"
          (string-right-trim "=" (luna::encode-base64
                                  (luna:encode-json (luna:obj "exp" (get-universal-time)))))))

(defun test-named-node-views (profile)
  ;; Keep the real profile bindings while supplying a synthetic daemon reply.
  (let* ((data (luna::config-envelope "node" "n1" (luna:obj "name" "n1")))
         (body (format nil "~a~%LUNA:200:{}" (luna:encode-json data)))
         (luna::*http-runner*
           (lambda (config)
             (assert (search "/config/node" config))
             (values (sb-ext:string-to-octets body) 0))))
    (flet ((nodes (action args)
             (let* ((op (luna:find-operation (list "node" action)))
                    (reply (luna:decode-json (run-operation op profile args))))
               (assert (equal "ok" (luna:getv reply "status")))
               (luna:getv reply "result" "data"))))
      (assert (equal "n1" (luna:getv (nodes "list" "{}") "n1" "name")))
      (assert (equal "n1" (luna:getv (nodes "show" "{\"name\":\"n1\"}") "name"))))))

(defun test-target-routing (directory)
  (let* ((luna::*personal-directory* (merge-pathnames "personal/" directory))
         (luna::*controller-directory* directory)
         (source (merge-pathnames "login.ini" directory))
         (east (merge-pathnames "east/" directory))
         (native (make-profile :name "native" :policy :admin))
         (named (make-profile :name "east" :policy :admin :directory east
                              :inputs (list (cons "login" (namestring source)))))
         (calls nil) (status 201)
         (luna::*http-runner*
           (lambda (config)
             (push config calls)
             (let ((login (search "/token" config)))
               (values (sb-ext:string-to-octets
                        (format nil "~a~%LUNA:~d:{}"
                                (if login (luna:encode-json (luna:obj "token" (fixture-token))) "{}")
                                (if login status 401))) 0)))))
    (flet ((access (profile operation &optional username)
             (call-with-target profile
                               (luna:make-invocation :path (list "access" operation)
                                                     :args (luna:obj "username" username))
                               (lambda (client) (luna:request client :post "/operation"))))
           (denied (function code)
             (assert (handler-case (progn (funcall function) nil)
                       (luna:daemon-error (e) (= code (luna:error-status e)))))))
      (luna::http-private-write (luna::controller-ini) (fixture-ini "controller.invalid"))
      (luna::http-private-write source (fixture-ini "east.invalid"))
      (assert (handler-case (progn (access native "login") nil) (luna:luna-error () t)))
      (assert (handler-case (progn (access named "login" "other") nil) (luna:luna-error () t)))
      (assert (handler-case (progn (access named "whoami") nil) (input-required () t)))
      (assert (null calls))
      (denied (lambda () (access native "whoami")) 401)
      (assert (= 2 (length calls)))
      (assert (every (lambda (config) (search "https://controller.invalid/" config)) calls))
      (assert (typep (access named "login" "fixture") 'luna:result))
      (assert (search "https://east.invalid/token" (first calls)))
      (test-named-node-views named)
      (assert (not (probe-file (luna::personal-ini))))
      (luna::http-private-directory :create t)
      (luna::http-private-write (luna::personal-ini) (fixture-ini "personal.invalid"))
      (setf calls nil status 403)
      (denied (lambda () (access named "login")) 403)
      (luna::http-private-write source (fixture-ini "mismatch.invalid"))
      (assert (handler-case (progn (access named "login") nil) (luna:luna-error () t)))
      (denied (lambda () (access named "whoami")) 401)
      (assert (= 2 (length calls)))
      (assert (search "https://east.invalid/operation" (first calls)))
      (assert (search "x-access-tokens:" (first calls)))
      (denied (lambda () (access native "whoami")) 403)
      (assert (search "https://personal.invalid/token" (first calls)))
      (assert (= 3 (length calls)))
      (assert (typep (access named "logout") 'luna:result))
      (assert (not (probe-file (merge-pathnames "luna.ini" east))))
      (assert (not (probe-file (merge-pathnames "token" east))))
      (assert (probe-file (luna::personal-ini)))
      (assert (probe-file (merge-pathnames "token.txt" directory)))
      (assert (= 3 (length calls))))))

(defun call-with-loopback-server (directory function)
  ;; Serve only the test responses. Keep the ephemeral key outside the web root.
  (uiop:run-program '("openssl" "req" "-x509" "-newkey" "rsa:2048" "-noenc" "-days" "1"
                      "-keyout" "key" "-out" "cert" "-subj" "/CN=localhost"
                      "-addext" "subjectAltName=IP:127.0.0.1")
                    :directory directory)
  (let* ((web (ensure-directories-exist (merge-pathnames "www/" directory)))
         (server (uiop:launch-program '("openssl" "s_server" "-accept" "127.0.0.1:0" "-HTTP"
                                        "-cert" "../cert" "-key" "../key")
                                      :directory web :output :stream)))
    (unwind-protect
         (with-open-stream (out (uiop:process-info-output server))
           (let ((endpoint (sb-sys:with-deadline (:seconds 5)
                             (loop for line = (read-line out nil) while line
                                   when (uiop:string-prefix-p "ACCEPT 127.0.0.1:" line)
                                     return (subseq line 7)))))
             (unless endpoint (error "Cannot start the loopback TLS fixture"))
             (funcall function web endpoint (merge-pathnames "cert" directory))))
      (uiop:terminate-process server :urgent t)
      (uiop:wait-process server))))

(defun test-loopback-http (directory)
  (call-with-loopback-server
   directory
   (lambda (web endpoint ca)
     (let* ((luna::*http-runner* #'luna::http-curl-run)
            (profile (make-profile :name "tls" :directory directory :policy :read))
            (inv (luna:make-invocation :path '("access" "whoami")))
            (ini (merge-pathnames "luna.ini" directory))
            (fifo (merge-pathnames "stall" web)))
       (flet ((get-path (path)
                (call-with-target profile inv (lambda (client) (luna:request client :get path :timeout 1))))
              (serve (path status body)
                (luna::http-private-write (merge-pathnames path web)
                                          (format nil "HTTP/1.0 ~d Fixture~c~c~c~c~a" status
                                                  #\Return #\Newline #\Return #\Newline body))))
         (serve "version" 200 "{}")
         (luna::http-private-write ini (fixture-ini endpoint))
         (assert (handler-case (progn (get-path "/version") nil) (luna:transport-error () t)))
         (luna::http-private-write ini (fixture-ini endpoint ca))
         (luna::http-private-write (merge-pathnames "token" directory) (fixture-token))
         (assert (= 200 (luna:response-status (get-path "/version"))))
         (dolist (status '(401 403))
           (serve "denied" status "{}")
           (assert (handler-case (progn (get-path "/denied") nil)
                     (luna:daemon-error (e) (= status (luna:error-status e))))))
         (serve "big" 200 (make-string 65536 :initial-element #\x))
         (let ((luna::*http-response-limit* 1024))
           (assert (handler-case (progn (get-path "/big") nil)
                     (luna:transport-error (e) (search "too large" (luna:error-message e))))))
         ;; The final request completes TLS but stalls opening a FIFO without a writer.
         (sb-posix:mkfifo fifo #o600)
         (unwind-protect
              (assert (handler-case (progn (get-path "/stall") nil)
                        (luna:transport-error (e) (search "timed out" (luna:error-message e)))))
           (sb-posix:unlink fifo)))))))

(defun test-transport ()
  (let ((directory (uiop:ensure-directory-pathname (sb-posix:mkdtemp "/tmp/luna-transport-XXXXXX"))))
    (unwind-protect
         (progn (test-target-routing directory) (test-loopback-http directory) t)
      (uiop:delete-directory-tree directory :validate t))))
