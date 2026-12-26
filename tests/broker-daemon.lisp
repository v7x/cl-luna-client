(load "tests/broker-common.lisp")
(in-package #:broker-tests)

(defconstant +service-uid+ 1)
(defconstant +client-uid+ 2)
(defconstant +denied-uid+ 3)

;; Linux peer credentials are captured at connect(2), not when data is sent.
(sb-alien:define-alien-routine ("seteuid" fixture-seteuid) sb-alien:int
  (uid sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("setegid" fixture-setegid) sb-alien:int
  (gid sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("faccessat" fixture-faccessat) sb-alien:int
  (dirfd sb-alien:int) (name sb-alien:c-string)
  (mode sb-alien:int) (flags sb-alien:int))

(defun call-as-peer (uid function)
  (if (null uid)
      (funcall function)
      (progn
        (check (zerop (fixture-setegid +service-uid+)))
        (unwind-protect
             (progn
               (check (zerop (fixture-seteuid uid)))
               (unwind-protect (funcall function)
                 (check (zerop (fixture-seteuid 0)))))
          (check (zerop (fixture-setegid 0)))))))

(defmacro as-peer ((uid) &body body)
  `(call-as-peer ,uid (lambda () ,@body)))

(defun effective-access-p (name mode)
  ;; AT_FDCWD and AT_EACCESS: test effective rather than real credentials.
  (zerop (fixture-faccessat -100 name mode #x200)))

(defun fixture-command (&rest argv)
  (uiop:run-program argv :input nil :output :string :error-output :string))

(defun call-with-fixture-directory (function)
  (let ((directory (string-right-trim '(#\Newline #\Return)
                                      (fixture-command "mktemp" "-d"
                                                       "/tmp/luna-broker.XXXXXXXXXX"))))
    (check (uiop:string-prefix-p "/tmp/luna-broker." directory))
    (unwind-protect (funcall function directory)
      (fixture-command "rm" "-rf" "--" directory))))

(defmacro with-fixture-directory ((directory) &body body)
  `(call-with-fixture-directory (lambda (,directory) ,@body)))

(defun write-fixture-file (name contents mode)
  (with-open-file (stream name :direction :output :if-exists :supersede
                              :if-does-not-exist :create :external-format :utf-8)
    (sb-posix:chmod name mode)
    (write-string contents stream))
  name)

(defun fixture-files (directory)
  ;; Include dotfiles, sockets and directories, without following symlinks.
  (let ((files nil))
    (labels ((walk (dir)
               (let ((handle (sb-posix:opendir dir)))
                 (unwind-protect
                      (loop for entry = (sb-posix:readdir handle)
                            until (or (null entry) (sb-alien:null-alien entry))
                            for name = (sb-posix:dirent-name entry)
                            unless (member name '("." "..") :test #'string=)
                              do (let* ((file (path dir name))
                                        (mode (sb-posix:stat-mode (sb-posix:lstat file))))
                                   (push file files)
                                   (when (= (logand mode #o170000) #o040000)
                                     (walk file))))
                   (sb-posix:closedir handle)))))
      (walk directory))
    (sort files #'string<)))

(defun fixture-socket-p (name)
  (handler-case
      (= #o140000 (logand #o170000 (sb-posix:stat-mode (sb-posix:stat name))))
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:enoent)
        (error condition))
      nil)))

(defun fixture-environment (home &rest extra)
  (append (list (fmt "HOME=~A" home) (fmt "TMPDIR=~A" home)
                "PATH=/usr/bin:/bin" "LANG=C.UTF-8")
          extra))

(defun peer-command (argv uid)
  (if uid
      (append (list "/usr/bin/setpriv" (fmt "--reuid=~D" uid)
                    (fmt "--regid=~D" +service-uid+) "--clear-groups" "--")
              argv)
      argv))

(defun start-output-reader (stream)
  ;; Drain both pipes concurrently, including while a daemon is running.
  (sb-thread:make-thread
   (lambda ()
     (handler-case (uiop:slurp-stream-string stream)
       (error () nil)))
   :name "broker fixture output reader"))

(defun finish-output-reader (thread)
  (let ((output (sb-thread:join-thread thread :timeout 5 :default nil)))
    (check (stringp output) "Could not collect fixture process output")
    output))

(defun wait-for-process (process timeout)
  (let ((deadline (+ (seconds) timeout)))
    (loop while (sb-ext:process-alive-p process)
          do (check (< (seconds) deadline) "Fixture process timed out")
             (sleep 0.01)))
  (sb-ext:process-wait process)
  (check (eq (sb-ext:process-status process) :exited)
         "Fixture process did not exit normally")
  (sb-ext:process-exit-code process))

(defun call-with-fixture-process (argv environment function
                                   &key directory uid merge-error)
  (let* ((command (peer-command argv uid))
         (process (apply #'sb-ext:run-program (first command) (rest command)
                         :search t :environment environment :wait nil
                         :input nil :output :stream
                         :error (if merge-error :output :stream)
                         :external-format :utf-8
                         (when directory
                           (list :directory (uiop:ensure-directory-pathname directory)))))
         (stdout nil)
         (stderr nil))
    (unwind-protect
         (progn
           (setf stdout (start-output-reader (sb-ext:process-output process)))
           (unless merge-error
             (setf stderr (start-output-reader (sb-ext:process-error process))))
           (funcall function process)
           (check (eq (sb-ext:process-status process) :exited))
           (let ((out (finish-output-reader stdout))
                 (err (if stderr (finish-output-reader stderr) "")))
             (check-output (concatenate 'string out err))
             (values (sb-ext:process-exit-code process) out)))
      (when (sb-ext:process-alive-p process)
        (ignore-errors (sb-ext:process-kill process sb-posix:sigkill))
        (ignore-errors (sb-ext:process-wait process)))
      (ignore-errors (sb-ext:process-close process))
      (dolist (reader (list stdout stderr))
        (when (and reader (sb-thread:thread-alive-p reader))
          (ignore-errors (sb-thread:join-thread reader :timeout 1 :default nil))
          (when (sb-thread:thread-alive-p reader)
            (ignore-errors (sb-thread:terminate-thread reader))))))))

(defun run-fixture-process (argv environment timeout &key directory uid)
  (call-with-fixture-process argv environment
                             (lambda (process) (wait-for-process process timeout))
                             :directory directory :uid uid))

(defstruct (broker (:constructor %make-broker))
  home sock client exe settings uid process sites (probes nil))

(defun make-broker (home single sites)
  (let* ((sock (path home "broker.sock"))
         (exe (path home "luna-broker-test"))
         (settings (path home "luna.sexp"))
         (broker (%make-broker :home home :sock sock
                               :client (unless single +client-uid+)
                               :exe exe :settings settings :sites sites)))
    (dolist (name '("luna-broker-test" "luna"))
      (let ((target (path home name)))
        (fixture-command "cp" "--" (path *build* name) target)
        (sb-posix:chmod target #o755)))
    (write-fixture-file
     settings
     (with-output-to-string (out)
       (write-string "(:profile :lab :profiles ((:native :credential-source :ini)" out)
       (dolist (profile '("lab" "west" "badca" "badhost"))
         (format out "(:~A :credential-source :broker :socket ~S)" profile sock))
       (write-string "))" out))
     #o644)
    broker))

(defun call-with-local-connection (name uid timeout function)
  (let ((socket (make-instance 'sb-bsd-sockets:local-socket
                               :type :stream :protocol 0)))
    (unwind-protect
         (progn
           (as-peer (uid)
             (sb-ext:with-timeout timeout (sb-bsd-sockets:socket-connect socket name)))
           (let ((stream (sb-bsd-sockets:socket-make-stream
                          socket :input t :output t :element-type '(unsigned-byte 8)
                          :buffering :none :timeout timeout)))
             (funcall function stream)))
      (sb-bsd-sockets:socket-close socket :abort t))))

(defun control-prefix (broker)
  (list "1" "fixture" (fmt "~D" (broker-uid broker))))

(defun send-control (broker stream &rest fields)
  (let* ((body (bytes (format nil "~{~A~^~%~}"
                              (append (control-prefix broker) fields))))
         (length (length body)))
    (check (<= length #xffff))
    (write-byte (ldb (byte 8 8) length) stream)
    (write-byte (ldb (byte 8 0) length) stream)
    (write-sequence body stream)
    (finish-output stream)))

(defun receive-control-bytes (stream count)
  (let ((data (make-array count :element-type '(unsigned-byte 8))))
    (loop with offset = 0
          while (< offset count)
          for end = (read-sequence data stream :start offset)
          do (check (> end offset) "Truncated control reply")
             (setf offset end))
    data))

(defun control-reply (broker stream)
  (let* ((header (receive-control-bytes stream 2))
         (length (+ (ash (aref header 0) 8) (aref header 1)))
         (body (check-output (receive-control-bytes stream length)))
         (fields (uiop:split-string (text body) :separator '(#\Newline))))
    (check (and (>= (length fields) 3)
                (equal (subseq fields 0 3) (control-prefix broker)))
           "Invalid control reply header")
    (nthcdr 3 fields)))

(defun call-with-control (broker fields function)
  (call-with-local-connection
   (path (broker-home broker) "control.sock") nil 15
   (lambda (stream)
     (apply #'send-control broker stream fields)
     (funcall function stream))))

(defmacro with-control ((stream broker &rest fields) &body body)
  `(call-with-control ,broker (list ,@fields) (lambda (,stream) ,@body)))

(defun unlock (broker profile password &optional (duration "8h"))
  (with-control (stream broker "unlock" profile duration)
    (let ((reply (control-reply broker stream)))
      (check (and (equal (first reply) "prompt") (equal (second reply) profile))))
    (send-control broker stream "password" password)
    (check (member (control-reply broker stream) '(("unlocked") ("failed"))
                   :test #'equal))))

(defun broker-status (broker)
  (with-control (stream broker "status")
    (let ((reply (control-reply broker stream))
          (result (make-hash-table :test #'equal)))
      (check (equal (first reply) "status"))
      (loop for fields on (rest reply) by #'cdddr
            do (check (and (cdr fields) (not (gethash (first fields) result))))
               (setf (gethash (first fields) result) (second fields)))
      result)))

(defun check-initial-status (broker profiles)
  (let ((listing (broker-status broker)))
    (check (= (hash-table-count profiles) (hash-table-count listing)))
    (maphash (lambda (profile config)
               (declare (ignore config))
               (check (equal (gethash profile listing) "locked")))
             profiles)))

(defun call-with-running-broker (broker profiles uid exit-code function)
  (let* ((home (broker-home broker))
         (config (path home "config.json"))
         (control (path home "control.sock"))
         (argv (append (list (broker-exe broker) config)
                       (unless (broker-client broker) (list "--single-uid"))))
         (environment (fixture-environment
                       home (fmt "SSLKEYLOGFILE=~A" (path home "forbidden-key-log")))))
    (setf (broker-uid broker) uid)
    (write-fixture-file config
                        (luna::encode-json (obj "uid" uid "socket" (broker-sock broker)
                                                "profiles" profiles))
                        #o644)
    (let ((files (fixture-files home)))
      (unwind-protect
           (call-with-fixture-process
            argv environment
            (lambda (process)
              (setf (broker-process broker) process)
              (let ((probe (make-probe :pid (sb-ext:process-pid process)
                                       :sock (broker-sock broker))))
                (push probe (broker-probes broker))
                (dolist (site (broker-sites broker))
                  (setf (site-probe site) probe)))
              (let ((deadline (+ (seconds) 15)))
                (loop until (fixture-socket-p control)
                      do (check (and (sb-ext:process-alive-p process)
                                     (< (seconds) deadline))
                                "Broker startup failed")
                         (sleep 0.02)))
              (check (fixture-socket-p (broker-sock broker)))
              (check (= #o660 (logand #o777 (sb-posix:stat-mode
                                             (sb-posix:stat (broker-sock broker))))))
              (check-initial-status broker profiles)
              (funcall function)
              (unless exit-code
                (sb-ext:process-kill process sb-posix:sigterm))
              (check (= (wait-for-process process 10)
                        (or exit-code (+ 128 sb-posix:sigterm)))
                     "Unexpected broker exit status"))
            :directory home :uid (and (broker-client broker) +service-uid+)
            :merge-error t)
        (dolist (site (broker-sites broker)) (setf (site-probe site) nil))
        (setf (broker-process broker) nil))
      (check (equal files (fixture-files home))
             "Unexpected files or socket after shutdown"))))

(defmacro with-running-broker ((broker profiles uid &key exit-code) &body body)
  `(call-with-running-broker ,broker ,profiles ,uid ,exit-code (lambda () ,@body)))

(defun broker-cli (broker profile success &optional (command "access whoami"))
  (let* ((home (broker-home broker))
         (argv (append (list (path home "luna") "--profile-file"
                             (broker-settings broker) "--profile" profile)
                       (uiop:split-string command :separator '(#\Space)))))
    (multiple-value-bind (code output)
        (run-fixture-process argv (fixture-environment home) 15
                             :directory home :uid (broker-client broker))
      (check (eq (zerop code) (not (null success))) "Unexpected CLI exit status")
      (when success
        (cond ((string= profile "native")
               (check (search "iniuser" output)))
              ((string= command "access whoami")
               (check (search profile output)))
              ((search "--raw" command)
               (luna::decode-json output)))))))

(defun call-with-pending (broker data function &key denied incomplete)
  (let ((uid (if (and denied (broker-client broker))
                 +denied-uid+ (broker-client broker))))
    (call-with-local-connection
     (broker-sock broker) uid 10
     (lambda (stream)
       (when (and (peer-send stream data :tolerate-disconnect t) (not incomplete))
         (shutdown-write stream t))
       (funcall function stream)))))

(defmacro with-pending ((stream broker data &rest options) &body body)
  `(call-with-pending ,broker ,data (lambda (,stream) ,@body) ,@options))

(defun broker-request (broker data &rest options)
  (apply #'call-with-pending broker data #'read-status options))

(defun prepare-ini (broker site)
  ;; Only this unrelated disposable INI login should receive a token cache.
  (let* ((directory (path (broker-home broker) ".luna"))
         (ini (path directory "luna.ini")))
    (sb-posix:mkdir directory #o700)
    (write-fixture-file
     ini (fmt "[API]~%PROTOCOL=https~%ENDPOINT=127.0.0.1:~D~%VERIFY_CERTIFICATE=yes~%CA_FILE=~A~%USERNAME=~A~%PASSWORD=~A~%"
              (site-port site) (site-ca site)
              (site-name site) (site-password site))
     #o600)
    (when (broker-client broker)
      (sb-posix:chown directory +client-uid+ +service-uid+)
      (sb-posix:chown ini +client-uid+ +service-uid+))
    (broker-cli broker "native" t)
    (check (equal (site-calls site) '("/version" "/token" "/whoami")))
    (setf (site-calls site) nil)))

(defun check-lock-priority (broker lab)
  (let ((before (copy-list (site-calls lab)))
        (started (sb-thread:make-semaphore :count 0))
        (resume (sb-thread:make-semaphore :count 0)))
    (setf (site-pause-whoami lab) (list started resume nil))
    (unwind-protect
         (with-pending (current broker (frame))
           (check (sb-thread:wait-on-semaphore started :timeout 10)
                  "First request did not reach /whoami")
           (with-pending (queued broker (frame))
             (with-control (lock broker "lock" "lab")
               (sb-thread:signal-semaphore resume)
               (check (equal (read-status current) "ok"))
               (check (equal (control-reply broker lock) '("lock" "lab" "1" "0"))))
             (check (equal (read-status queued) "denied"))))
      (sb-thread:signal-semaphore resume)
      (setf (site-pause-whoami lab) nil))
    (check (equal (site-calls lab) (append before '("/whoami"))))))

(defun check-stalled-reads (broker lab)
  (dolist (data (list (bytes "") (subseq (frame) 0 8) (frame)))
    (unlock broker "lab" (site-password lab))
    (let ((before (copy-list (site-calls lab))))
      (with-pending (stalled broker data :incomplete t)
        (with-pending (queued broker (frame))
          (sleep 0.2)
          (let ((start (seconds)))
            (with-control (lock broker "lock" "lab")
              (check (equal (control-reply broker lock) '("lock" "lab" "1" "0"))))
            (check (< (- (seconds) start) 2) "Lock waited for the peer deadline"))
          (check (null (read-status stalled)))
          (check (equal (read-status queued) "denied"))))
      (check (equal (site-calls lab) before)))))

(defun check-unlock (broker lab)
  (unlock broker "lab" (site-password lab))
  (let ((before (copy-list (site-calls lab)))
        (ca (site-ca lab)))
    (unlock broker "lab" (concatenate 'string (marker) "\"" (marker)))
    (check (equal (broker-request broker (frame)) "denied"))
    (sb-posix:chmod ca #o664)
    (unwind-protect
         (progn
           (unlock broker "lab" (site-password lab))
           (check (equal (broker-request broker (frame)) "denied")))
      (sb-posix:chmod ca #o644))
    (check (equal (site-calls lab) before)))
  (let ((original (site-password lab)))
    (setf (site-password lab) (numeric-marker))
    (unwind-protect
         (progn
           (unlock broker "lab" (site-password lab))
           (broker-cli broker "lab" t)
           (setf (site-numeric-echo lab) t)
           (dolist (command '("access whoami" "node list" "node show n1"))
             (broker-cli broker "lab" nil command))
           (check (equal (last (site-calls lab) 3)
                         '("/whoami" "/config/node" "/config/node/n1"))))
      (setf (site-numeric-echo lab) nil
            (site-password lab) original))))

(defun interrupt-broker (broker signal timeout)
  (let ((process (broker-process broker)))
    (sb-ext:process-kill process signal)
    (check (= (wait-for-process process timeout) (+ 128 signal))
           "Broker did not shut down cleanly after signal")))

(defun check-shutdown (broker profiles uid lab)
  (dolist (signal (list sb-posix:sigint sb-posix:sigterm sb-posix:sighup))
    (dolist (state '(:idle :prompt :http))
      (with-running-broker (broker profiles uid :exit-code (+ 128 signal))
        (ecase state
          (:idle (interrupt-broker broker signal 5))
          (:prompt
           (with-control (stream broker "unlock" "lab" "8h")
             (let ((reply (control-reply broker stream)))
               (check (and (equal (first reply) "prompt") (equal (second reply) "lab"))))
             (interrupt-broker broker signal 5)))
          (:http
           (unlock broker "lab" (site-password lab))
           (let ((started (sb-thread:make-semaphore :count 0))
                 (resume (sb-thread:make-semaphore :count 0)))
             (setf (site-pause-whoami lab) (list started resume t))
             (unwind-protect
                  (with-pending (stream broker (frame))
                    (declare (ignore stream))
                    (check (sb-thread:wait-on-semaphore started :timeout 10)
                           "HTTP request did not start")
                    (interrupt-broker broker signal 5))
               (sb-thread:signal-semaphore resume)
               (setf (site-pause-whoami lab) nil))))))))
  (with-running-broker (broker profiles uid :exit-code (+ 128 sb-posix:sigterm))
    (with-pending (stream broker (bytes "") :incomplete t)
      (declare (ignore stream))
      (sleep 0.2)
      (interrupt-broker broker sb-posix:sigterm 2))))

(defun fixture-profiles (lab west)
  ;; The certificate contains an IP SAN only; localhost must fail verification.
  (obj "lab" (site-config lab)
       "west" (site-config west)
       "badca" (site-config lab :ca (site-ca west))
       "badhost" (site-config lab :endpoint (fmt "https://localhost:~D" (site-port lab)))))

(defun check-rejected-requests (broker lab west)
  (let ((lab-before (copy-list (site-calls lab)))
        (west-before (copy-list (site-calls west)))
        (valid (frame)))
    (dolist (data (list (bytes (fmt "not json~%"))
                        (subseq valid 0 (1- (length valid)))
                        (concatenate '(vector (unsigned-byte 8)) valid valid)
                        (frame :profile "missing")
                        (frame :headers (obj "x-access-tokens" "override"))
                        (frame :endpoint (site-endpoint west))
                        (frame :path "//another.host")
                        (frame :path "/config/../token")
                        (frame :timeout 181)
                        (frame :policy "admin")
                        (frame :operation "access login")))
      (check (member (broker-request broker data) '(nil "invalid" "denied")
                     :test #'equal)))
    ;; A complete frame without EOF must time out before dispatch.
    (check (member (broker-request broker (frame) :incomplete t)
                   '(nil "invalid") :test #'equal))
    (when (broker-client broker)
      (as-peer (+client-uid+)
        (dolist (file (list (broker-home broker) (broker-exe broker)
                            (path (broker-home broker) "config.json")))
          (check (not (effective-access-p file 2))))
        (check (not (effective-access-p
                     (fmt "/proc/~D/mem" (sb-ext:process-pid (broker-process broker))) 4))))
      (check (member (broker-request broker (frame) :denied t)
                     '(nil "denied") :test #'equal)))
    (check (and (equal lab-before (site-calls lab))
                (equal west-before (site-calls west))))))

(defun check-token-refresh (broker lab west)
  (sleep (max 0 (- (+ (site-expiry lab) 0.1d0) (unix-time))))
  (check (equal (broker-request broker (frame)) "ok"))
  (check (equal (site-calls lab) '("/token" "/whoami" "/token" "/whoami")))
  (dolist (code '(401 403))
    (setf (site-failure lab) code)
    (unwind-protect (broker-cli broker "lab" nil)
      (setf (site-failure lab) nil))
    (broker-cli broker "west" t)
    (broker-cli broker "lab" t))
  (check (equal (nthcdr 4 (site-calls lab))
                '("/whoami" "/token" "/whoami" "/whoami" "/whoami")))
  (check (equal (site-calls west)
                '("/token" "/token" "/whoami" "/whoami" "/whoami"))))

(defun check-controller-routes (broker lab west)
  (let ((listing (broker-cli broker "lab" t "node list --raw"))
        (node (broker-cli broker "lab" t "node show n1 --raw")))
    (check (equal (gethash "name" (gethash "n1" listing)) "n1"))
    (check (equal (gethash "name" node) "n1")))
  ;; Both accounts reach identical routes; only the controller grants writes.
  (dolist (site (list lab west))
    (let ((before (length (site-calls site))))
      (broker-cli broker (site-name site) (eq site lab) "cloud add sample --type fixture")
      (broker-cli broker (site-name site) (eq site lab) "cloud remove sample")
      (check (equal (nthcdr before (site-calls site))
                    '("/config/cloud/sample" "/config/cloud/sample"
                      "/config/cloud/sample/_delete")))))
  (check (equal (broker-request broker
                                (frame :path "/fixture/extension"
                                       :query (obj "value" "a&b")))
                "ok"))
  (check (equal (car (last (site-calls lab))) "/fixture/extension?value=a%26b")))

(defun check-lode (broker lab west argv)
  (with-fixture-directory (home)
    (let ((environment (fixture-environment
                        home (fmt "LUNA_TEST_SETTINGS=~A" (broker-settings broker)))))
      (check (zerop (run-fixture-process argv environment 90))
             "Lode fixture process failed")))
  (let ((writes '("/whoami" "/config/cloud/sample" "/config/cloud/sample")))
    (check (equal (last (site-calls lab) 4) (append writes '("/config/node/n1"))))
    (check (equal (last (site-calls west) 3) writes)))
  (format t "Lode tool calls passed against both unlocked profiles and one locked profile~%"))

(defun check-ini-isolation (broker lab west ini)
  ;; Even an HTTP success must be refused if ordinary fields echo secrets.
  (setf (site-failure lab) 200)
  (unwind-protect (broker-cli broker "lab" nil)
    (setf (site-failure lab) nil))
  (check (null (site-calls ini)))
  (let ((lab-before (copy-list (site-calls lab)))
        (west-before (copy-list (site-calls west))))
    (setf (site-failure ini) 403)
    (unwind-protect
         (progn
           (broker-cli broker "native" nil)
           (check (and (equal lab-before (site-calls lab))
                       (equal west-before (site-calls west)))))
      (setf (site-failure ini) nil)))
  (check (equal (site-calls ini) '("/version" "/whoami")))
  (setf (site-calls ini) nil))

(defun check-session-lifetime (broker lab)
  (check-lock-priority broker lab)
  (broker-cli broker "lab" nil)
  (broker-cli broker "west" t)
  (unlock broker "lab" (site-password lab) "3s")
  (check (equal (gethash "lab" (broker-status broker)) "unlocked"))
  ;; A successful request partway through a session must not extend it.
  (sleep 1.5)
  (check (equal (broker-request broker (frame)) "ok"))
  (let ((before (copy-list (site-calls lab))))
    (sleep 1.7)
    (check (equal (broker-request broker (frame)) "denied"))
    (check (equal (site-calls lab) before)))
  (broker-cli broker "west" t))

(defun check-process-probes (broker)
  (let ((checked (remove-duplicates
                  (loop for probe in (broker-probes broker)
                        append (copy-list (probe-checked probe)))
                  :test #'string=)))
    (check (not (member "INHERITED" checked :test #'string=))
           "Broker socket or terminal inherited by curl")
    (check (not (member "LEAK" checked :test #'string=))
           "Credential marker in process arguments or environment")
    (format t "Inspected fixture /proc entries: ~A~%"
            (if checked
                (format nil "~{~A~^, ~}" (sort checked #'string<))
                "none accessible"))))

(defun exercise (broker lab west ini lode)
  (prepare-ini broker ini)
  (let ((profiles (fixture-profiles lab west))
        (uid (or (broker-client broker) (sb-posix:getuid))))
    (with-running-broker (broker profiles uid)
      (broker-cli broker "lab" nil)
      (dolist (profile '("badca" "badhost"))
        (unlock broker profile (site-password lab))
        (broker-cli broker profile nil))
      (check (and (null (site-calls lab)) (null (site-calls west))))
      (setf (site-ttl lab) 3)
      (unlock broker "lab" (site-password lab))
      (check (equal (site-calls lab) '("/token")))
      (setf (site-ttl lab) 3600)
      (broker-cli broker "lab" t)
      (unlock broker "west" (marker))
      (broker-cli broker "west" nil)
      (unlock broker "west" (site-password west))
      (broker-cli broker "west" t)
      (let ((listing (broker-status broker)))
        (check (and (equal (gethash "lab" listing) "unlocked")
                    (equal (gethash "west" listing) "unlocked"))))
      (check-rejected-requests broker lab west)
      (check-token-refresh broker lab west)
      (check-controller-routes broker lab west)
      (when lode (check-lode broker lab west lode))
      (check-ini-isolation broker lab west ini)
      (check-session-lifetime broker lab)
      (check-stalled-reads broker lab)
      (check-unlock broker lab))
    (broker-cli broker "lab" nil)
    (check (null (site-calls ini)))
    (broker-cli broker "native" t)
    (check (equal (site-calls ini) '("/version" "/whoami")))
    (with-running-broker (broker profiles uid)
      (broker-cli broker "west" nil))
    (unless (broker-client broker)
      (with-running-broker (broker profiles (1+ uid))
        (unlock broker "lab" (site-password lab))
        (let ((before (copy-list (site-calls lab))))
          (check (member (broker-request broker (frame)) '(nil "denied") :test #'equal))
          (check (equal before (site-calls lab))))))
    (check-shutdown broker profiles uid lab)
    (check-process-probes broker)))

(defun mapped-root-p ()
  (and (zerop (sb-posix:getuid))
       (with-open-file (stream "/proc/self/uid_map" :direction :input)
         (let ((fields (remove "" (uiop:split-string (read-line stream)
                                                      :separator '(#\Space #\Tab))
                               :test #'string=)))
           (and (second fields) (not (string= (second fields) "0")))))))

(defun parse-daemon-arguments (arguments)
  (let ((single nil))
    (loop while arguments
          for option = (pop arguments)
          do (cond ((string= option "--single-uid") (setf single t))
                   ((string= option "--lode")
                    (return-from parse-daemon-arguments (values single arguments)))
                   ((member option '("-h" "--help") :test #'string=)
                    (format t "Usage: broker-daemon.lisp [--single-uid] [--lode COMMAND ...]~%")
                    (return-from parse-daemon-arguments (values nil nil t)))
                   (t (error "Unknown broker fixture option"))))
    (values single nil)))

(defun broker-daemon-main (arguments)
  (multiple-value-bind (single lode help) (parse-daemon-arguments arguments)
    (unless help
      (if single
          (check (not (zerop (sb-posix:getuid)))
                 "Single-UID fixture requires an unprivileged user")
          (check (mapped-root-p)
                 "Separate-UID fixture requires root in a mapped user namespace"))
      (with-fixture-directory (home)
        (unless single (sb-posix:chown home +service-uid+ +service-uid+))
        (sb-posix:chmod home #o750)
        (with-cluster (lab home "lab")
          (with-cluster (west home "west")
            (with-cluster (ini home "iniuser")
              (exercise (make-broker home single (list lab west)) lab west ini lode)))))
      (format t "Broker HTTPS and CLI integration passed: ~A~%"
              (if single "single UID" "separate UIDs")))))

(let ((arguments (uiop:command-line-arguments)))
  (when (equal (first arguments) "--") (pop arguments))
  (unless (equal (first arguments) "--compile-only")
    (with-test-errors
      (broker-daemon-main arguments))))
