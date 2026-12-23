;;; From the repository root: sbcl --script tests/integration.lisp
;;; Exercise the saved executable in a fresh process per command. Only SBCL
;;; contribs are needed. All HTTP fixtures below use ASCII and Content-Length.
(require :asdf)
(require :sb-posix)
(require :sb-bsd-sockets)

(defpackage #:luna-integration (:use #:cl #:sb-bsd-sockets))
(in-package #:luna-integration)

(defvar *home*)
(defvar *listener*)
(defvar *password*)
(defvar *token*)
(defvar *markers*)

(defun fixture-path (name) (merge-pathnames name *home*))

(defun marker ()
  (let ((value (format nil "fixture-~16,'0X" (random (ash 1 64)))))
    (push value *markers*)
    value))

(defun configure ()
  (let ((ini (fixture-path ".luna/luna.ini")))
    (ensure-directories-exist ini)
    (sb-posix:chmod (fixture-path ".luna/") #o700)
    (with-open-file (out ini :direction :output :if-exists :error)
      (format out "[API]~%USERNAME=fixture~%PASSWORD=~A~%PROTOCOL=http~%ENDPOINT=127.0.0.1:~D~%VERIFY_CERTIFICATE=false~%"
              *password* (nth-value 1 (socket-name *listener*))))
    (sb-posix:chmod ini #o600)))

(defun check-cache ()
  (let ((file (fixture-path ".luna/token")))
    (unless (and (probe-file file)
                 (= #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat file))))
                 (string= *token* (string-trim '(#\Newline #\Return) (uiop:read-file-string file))))
      (error "Missing, incorrect or insecure token cache"))))

(defun check-redaction (text)
  (when (some (lambda (s) (search s text)) *markers*)
    (error "Fixture credentials appeared in output or logs")))

(defun read-request (stream)
  (let* ((line (read-line stream))
         (route (subseq line 0 (position #\Space line :from-end t)))
         (size 0) (token nil))
    (loop for header = (string-right-trim '(#\Return) (read-line stream))
          until (zerop (length header))
          do (let* ((colon (position #\: header))
                    (key (subseq header 0 colon))
                    (value (string-trim '(#\Space #\Tab) (subseq header (1+ colon)))))
               (cond ((string-equal key "Content-Length") (setf size (parse-integer value)))
                     ((string-equal key "x-access-tokens") (setf token value)))))
    (unless (<= 0 size 4096) (error "Unexpected body size"))
    (let ((body (make-string size)))
      (unless (= size (read-sequence body stream)) (error "Short request"))
      (values route token (remove-if (lambda (c) (find c '(#\Space #\Tab #\Return #\Newline))) body)))))

(defun authenticate (body)
  (unless (or (string= body (format nil "{\"username\":\"fixture\",\"password\":\"~A\"}" *password*))
              (string= body (format nil "{\"password\":\"~A\",\"username\":\"fixture\"}" *password*)))
    (error "Wrong token request body"))
  ;; Synthetic JWT payload {"exp":4102444800}. No signing key.
  (setf *token* (format nil "e30.eyJleHAiOjQxMDI0NDQ4MDB9.~A" (marker)))
  (format nil "{\"token\":\"~A\"}" *token*))

(defun serve (step)
  (with-open-stream (io (socket-make-stream (socket-accept *listener*)
                                            :input t :output t :element-type 'character
                                            :external-format :latin-1 :timeout 3 :auto-close t))
    (multiple-value-bind (route token body) (read-request io)
      (check-redaction route)
      (unless (and step (string= route (first step)))
        (error "Expected ~A, received ~A" (first step) route))
      (destructuring-bind (expected status response &optional (payload "")) step
        (declare (ignore expected))
        (unless (if (member route '("POST /token" "GET /version") :test #'equal)
                    (null token) (and *token* (equal token *token*)))
          (error "Wrong token header for ~A" route))
        (if (eq response :authenticate)
            (setf response (authenticate body))
            (unless (member body (if (listp payload) payload (list payload)) :test #'equal)
              (error "Wrong request body for ~A" route)))
        (dolist (line (list (format nil "HTTP/1.1 ~D Fixture" status)
                            "Content-Type: application/json" "Connection: close"
                            (format nil "Content-Length: ~D" (length response)) ""))
          (format io "~A~C~%" line #\Return))
        (write-string response io)
        (finish-output io)))))

(defun run-case (argv steps &key (exit 0) stdout stderr completion)
  (format t "Testing luna ~{~A~^ ~}~@[ [~A]~]~%" argv completion)
  (let* ((out (fixture-path "stdout")) (err (fixture-path "stderr"))
         (candidates (fixture-path "candidates"))
         (env (list (format nil "HOME=~A" *home*) "PATH=/usr/bin:/bin" "LANG=C.UTF-8"))
         (fd (socket-file-descriptor *listener*)))
    (when completion
      (when (probe-file candidates) (delete-file candidates))
      (setf env (append env (list "_ARGCOMPLETE=1" "_ARGCOMPLETE_SHELL=bash"
                                  (format nil "COMP_LINE=~A" completion)
                                  (format nil "COMP_POINT=~D" (length completion))
                                  (format nil "_ARGCOMPLETE_STDOUT_FILENAME=~A" candidates)))))
    (let ((child (sb-ext:run-program (truename "build/luna") argv :wait nil
                                     :directory *home* :environment env
                                     :output out :error err :if-output-exists :supersede
                                     :if-error-exists :supersede)))
      (unwind-protect
           (sb-ext:with-timeout 15
             (loop while (sb-ext:process-alive-p child)
                   when (sb-sys:wait-until-fd-usable fd :input 0.02)
                     do (serve (pop steps)))
             (let ((actual (sb-ext:process-exit-code child))
                   (output (uiop:read-file-string out)) (errors (uiop:read-file-string err))
                   (log (fixture-path ".luna/luna2-cli.log")))
               (when (probe-file log) (check-redaction (uiop:read-file-string log)))
               (mapc #'check-redaction (list output errors))
               (when completion
                 (unless (equal output "") (error "Completion wrote to stdout"))
                 (setf output (uiop:read-file-string candidates))
                 (check-redaction output))
               (unless (and (equal exit actual) (null steps)
                            (every (lambda (word) (search word output)) stdout)
                            (if stderr (search stderr errors) (equal errors "")))
                 (error "Expected exit ~D, next request ~A. Got exit ~A, stdout ~S, stderr ~S"
                        exit (caar steps) actual output errors))))
        (when (sb-ext:process-alive-p child)
          (sb-ext:process-kill child sb-posix:sigkill)
          (sb-ext:process-wait child))
        (sb-ext:process-close child)))))

(defun suite ()
  (configure)
  (run-case '("--version") nil :stdout '("luna " "2."))
  (run-case '("--help") nil :stdout '("usage:" "--policy" "node" "control"))
  (run-case '("node" "show") nil :exit 2 :stderr "usage:")
  (run-case nil nil :completion "luna no" :stdout '("node"))
  (run-case '("access" "login" "fixture") nil :exit 1 :stderr "requires admin policy")
  (run-case '("--policy" "read" "cloud" "change" "lab" "--type" "new") nil
            :exit 1 :stderr "requires write policy")
  (let ((probe '("GET /version" 200 "{\"version\":\"2.2\"}"))
        (login '("POST /token" 201 :authenticate))
        (nodes '("GET /config/node" 200 "{\"config\":{\"node\":{\"node001\":{\"group\":\"compute\"}}}}"))
        (cloud '("GET /config/cloud/lab" 200 "{\"config\":{\"cloud\":{\"lab\":{\"type\":\"old\"}}}}"))
        (refusal (list "GET /config/node" 401 (format nil "{\"message\":\"~A\"}" (marker)))))
    (run-case '("node" "list" "--raw") (list probe login nodes)
              :stdout '("\"node001\"" "\"group\": \"compute\""))
    (check-cache)
    (let* ((ini (fixture-path ".luna/luna.ini")) (original (uiop:read-file-string ini))
           (token *token*))
      (run-case '("access" "logout") nil :exit 1 :stderr "requires admin policy")
      (unless (and (equal original (uiop:read-file-string ini)) (equal token *token*))
        (error "Policy refusal updated local credentials"))
      (check-cache))
    (run-case nil (list nodes) :completion "luna node show nod" :stdout '("node001"))
    (run-case '("control" "power" "status" "node001")
              (list probe '("GET /control/action/power/node001/_status" 200 "{\"control\":{\"power\":\"ON\"}}"))
              :stdout '("node001" "ON"))
    (run-case '("control" "power" "status" "node[001-002]")
              (list probe
                    '("POST /control/action/power/_status" 200
                      "{\"request_id\":42,\"control\":{\"power\":{\"on\":{\"node001\":true}}}}"
                      "{\"control\":{\"power\":{\"status\":{\"hostlist\":\"node[001-002]\"}}}}")
                    '("GET /control/status/42" 200 "{\"control\":{\"power\":{\"off\":{\"node002\":true}}}}")
                    '("GET /control/status/42" 404 ""))
              :stdout '("node001" "ON" "node002" "OFF"))
    (run-case '("node" "list" "-R") (list probe refusal login nodes) :stdout '("node001"))
    (check-cache)
    (run-case '("node" "list") (list probe refusal login refusal) :exit 1 :stderr "HTTP 401")
    (run-case '("cloud" "change" "lab" "--type" "new" "-v")
              (list probe cloud cloud
                    (list "POST /config/cloud/lab" 201 (format nil "{\"message\":\"~A\"}" (marker))
                          '("{\"config\":{\"cloud\":{\"lab\":{\"name\":\"lab\",\"type\":\"new\"}}}}"
                            "{\"config\":{\"cloud\":{\"lab\":{\"type\":\"new\",\"name\":\"lab\"}}}}")))
              :stdout '("Cloud lab is updated." "HTTP 201"))
    (run-case '("--policy" "admin" "access" "logout") nil)
    (when (or (probe-file (fixture-path ".luna/luna.ini")) (probe-file (fixture-path ".luna/token")))
      (error "Authorized logout did not clear personal credentials"))))

(defun main ()
  (unless (probe-file "build/luna") (error "Build build/luna before running integration tests"))
  (let* ((*listener* (make-instance 'inet-socket :type :stream :protocol :tcp))
         (*home* (uiop:ensure-directory-pathname (sb-posix:mkdtemp "/tmp/luna-integration-XXXXXX")))
         (*markers* nil) (*token* nil) (*password* (marker)))
    (unwind-protect
         (progn (socket-bind *listener* #(127 0 0 1) 0)
                (socket-listen *listener* 4)
                (suite)
                (format t "Integration tests passed.~%"))
      (socket-close *listener*)
      (uiop:delete-directory-tree *home* :validate t))))

(handler-case (main)
  (error (e) (format *error-output* "Integration failure: ~A~%" e) (sb-ext:exit :code 1)))
