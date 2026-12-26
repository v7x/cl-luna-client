(load "tests/broker-common.lisp")
(in-package #:broker-tests)

;;; Destructive integration test for a disposable, offline, two-boot Linux VM.
;;; Run as root from the trusted checkout with sbcl --script
;;; tests/broker-systemd.lisp first, reboot, then repeat with second.
;;; The guest needs systemd, luna_broker_test=1, only loopback, a builder
;;; with passwordless sudo, fresh alice/bob/eve accounts and build/luna.
;;; Never print captured subprocess, terminal, journal or fixture contents.

(defparameter *sd-broker* "/usr/local/bin/luna-broker")
(defparameter *sd-ctl* "/usr/local/bin/luna-brokerctl")
(defparameter *sd-unit* "/etc/systemd/system/luna-broker@.service")
(defparameter *sd-config* "/etc/luna-broker")
(defparameter *sd-fixture* "/etc/luna-broker-test")
(defparameter *sd-alice* "luna-broker@alice.service")
(defparameter *sd-bob* "luna-broker@bob.service")
(defparameter *sd-runtime* "/run/luna-alice")

(defun sd-note (message)
  (write-line message)
  (finish-output))

(defun sd-number (number)
  (write-to-string number :base 10 :radix nil))

(defun sd-trim (string)
  (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) string))

(defun sd-words (string)
  (remove "" (uiop:split-string string :separator
                                '(#\Space #\Tab #\Newline #\Return #\Page))
          :test #'string=))

(defun sd-normalize (string)
  (format nil "~{~A~^ ~}" (sd-words string)))

(defun sd-has (string &rest fragments)
  (every (lambda (fragment) (search fragment string)) fragments))

(defun sd-basename (name)
  (subseq name (1+ (or (position #\/ name :from-end t) -1))))

(defun sd-config-path (name)
  (path *sd-config* name))

(defun sd-login-path (directory login)
  (path (sd-config-path directory) login))

(defun sd-json (login)
  (sd-config-path (fmt "~A.json" login)))

(defun sd-runtime (login)
  (fmt "/run/luna-~A" login))

(defun sd-unit (login)
  (fmt "luna-broker@~A.service" login))

(defun sd-service (login)
  (fmt "luna-~A" login))

(defun sd-uid (login)
  (sb-posix:passwd-uid (sb-posix:getpwnam login)))

(defun sd-gid (login)
  (sb-posix:passwd-gid (sb-posix:getpwnam login)))

(defun sd-slurp (filename)
  ;; Reading to EOF also works for the zero-length pseudo-files in /proc.
  (with-open-file (input filename :direction :input :external-format :utf-8)
    (with-output-to-string (output)
      (loop for character = (read-char input nil nil)
            while character do (write-char character output)))))

(defun sd-read-bytes (filename)
  (with-open-file (input filename :direction :input
                                  :element-type '(unsigned-byte 8))
    (let ((data (make-array (file-length input) :element-type '(unsigned-byte 8))))
      (check (= (length data) (read-sequence data input)) "Short file read")
      data)))

(defun sd-write-bytes (filename data)
  (with-open-file (output filename :direction :output
                                  :element-type '(unsigned-byte 8)
                                  :if-exists :supersede :if-does-not-exist :create)
    (write-sequence data output)))

(defun sd-write (filename string)
  (sd-write-bytes filename (bytes string)))

(defun sd-octets (&rest sequences)
  (apply #'concatenate '(simple-array (unsigned-byte 8) (*)) sequences))

(defun sd-buffer ()
  (make-array 4096 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))

(defun sd-append (buffer data count)
  (loop for index below count do (vector-push-extend (aref data index) buffer))
  buffer)

(defun sd-checked-text (data)
  (text (check-output (sd-octets data))))

(defun sd-stat-if-present (filename &optional follow)
  (handler-case (if follow (sb-posix:stat filename) (sb-posix:lstat filename))
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:enoent)
        (error condition))
      nil)))

(defun sd-exists (filename)
  (not (null (sd-stat-if-present filename))))

(defun sd-kind-p (filename kind &optional follow)
  (let ((info (sd-stat-if-present filename follow)))
    (and info (= kind (logand #o170000 (sb-posix:stat-mode info))))))

(defun sd-regular-p (filename)
  (sd-kind-p filename #o100000 t))

(defun sd-socket-p (filename)
  (sd-kind-p filename #o140000))

(defun sd-metadata (filename uid gid mode)
  (let ((info (sb-posix:lstat filename)))
    (check (and (= uid (sb-posix:stat-uid info))
                (= gid (sb-posix:stat-gid info))
                (= mode (sb-posix:stat-mode info)))
           "Unexpected filesystem ownership, type or mode")))

(defun sd-inode (filename)
  (sb-posix:stat-ino (sb-posix:stat filename)))

(defun sd-stat-signature (filename)
  (let ((info (sb-posix:stat filename)))
    (list (sb-posix:stat-mode info) (sb-posix:stat-ino info)
          (sb-posix:stat-dev info) (sb-posix:stat-nlink info)
          (sb-posix:stat-uid info) (sb-posix:stat-gid info)
          (sb-posix:stat-size info) (sb-posix:stat-atime info)
          (sb-posix:stat-mtime info) (sb-posix:stat-ctime info))))

(defun sd-entries (directory)
  (let ((handle (sb-posix:opendir directory)))
    (unwind-protect
         (loop for entry = (sb-posix:readdir handle)
               until (or (null entry) (sb-alien:null-alien entry))
               for name = (sb-posix:dirent-name entry)
               unless (member name '("." "..") :test #'string=)
                 collect (copy-seq name))
      (sb-posix:closedir handle))))

(defun sd-walk-files (directory function)
  (when (sd-kind-p directory #o040000)
    (dolist (name (sd-entries directory))
      (let ((filename (path directory name)))
        (cond ((sd-kind-p filename #o040000)
               (sd-walk-files filename function))
              ((sd-regular-p filename) (funcall function filename)))))))

(defun sd-touch (filename)
  (sd-write filename ""))

(defun sd-mkdir (directory &optional (mode #o755))
  (sb-posix:mkdir directory mode))

(defun sd-wait-for (predicate timeout message &optional (interval 0.05))
  (let ((deadline (+ (seconds) timeout)))
    (loop until (funcall predicate) do
      (check (< (seconds) deadline) message)
      (sleep interval))))

;;; Small Linux interfaces not consistently exposed by SB-POSIX. File
;;; descriptors remain in the parent; no Lisp code runs in a forked child.
(sb-alien:define-alien-routine ("poll" sd-poll-foreign) sb-alien:int
  (fds sb-alien:system-area-pointer) (count sb-alien:unsigned-long)
  (milliseconds sb-alien:int))

(sb-alien:define-alien-routine ("openpty" sd-openpty-foreign) sb-alien:int
  (master sb-alien:int :out) (slave sb-alien:int :out)
  (name sb-alien:system-area-pointer) (attributes sb-alien:system-area-pointer)
  (window sb-alien:system-area-pointer))

(sb-alien:define-alien-routine ("tcgetattr" sd-tcgetattr) sb-alien:int
  (fd sb-alien:int) (attributes sb-alien:system-area-pointer))

(sb-alien:define-alien-routine ("tcgetpgrp" sd-tcgetpgrp) sb-alien:int
  (fd sb-alien:int))

(sb-alien:define-alien-routine ("flock" sd-flock) sb-alien:int
  (fd sb-alien:int) (operation sb-alien:int))

(sb-alien:define-alien-routine ("getgroups" sd-getgroups) sb-alien:int
  (count sb-alien:int) (groups sb-alien:system-area-pointer))

(sb-alien:define-alien-routine ("setgroups" sd-setgroups) sb-alien:int
  (count sb-alien:unsigned-long) (groups sb-alien:system-area-pointer))

(sb-alien:define-alien-routine ("seteuid" sd-seteuid) sb-alien:int
  (uid sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("setegid" sd-setegid) sb-alien:int
  (gid sb-alien:unsigned-int))

(defun sd-null-pointer ()
  (sb-sys:int-sap 0))

(defun sd-readable (fd timeout)
  ;; Linux struct pollfd: int fd; short events; short revents.
  (let ((record (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
        (deadline (+ (seconds) timeout)))
    (sb-sys:with-pinned-objects (record)
      (let ((sap (sb-sys:vector-sap record)))
        (setf (sb-sys:sap-ref-32 sap 0) fd
              (sb-sys:sap-ref-16 sap 4) 1)
        (loop for remaining = (max 0 (- deadline (seconds)))
              for result = (sd-poll-foreign sap 1 (ceiling (* 1000 remaining)))
              do (cond ((plusp result) (return t))
                       ((zerop result) (return nil))
                       ((/= (sb-alien:get-errno) sb-posix:eintr)
                        (error "Descriptor polling failed"))
                       ((>= (seconds) deadline) (return nil))))))))

(defun sd-read-chunk (fd buffer)
  (let ((chunk (make-array 8192 :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (chunk)
      (loop
        (handler-case
            (let ((count (sb-posix:read fd (sb-sys:vector-sap chunk) (length chunk))))
              (sd-append buffer chunk count)
              (return count))
          (sb-posix:syscall-error (condition)
            (unless (= (sb-posix:syscall-errno condition) sb-posix:eintr)
              (error condition))))))))

(defun sd-write-fd (fd data)
  (let ((octets (sd-octets data)))
    (sb-sys:with-pinned-objects (octets)
      (loop with offset = 0 while (< offset (length octets)) do
        (handler-case
            (let ((count (sb-posix:write
                          fd (sb-sys:sap+ (sb-sys:vector-sap octets) offset)
                          (- (length octets) offset))))
              (check (plusp count) "Short terminal write")
              (incf offset count))
          (sb-posix:syscall-error (condition)
            (unless (= (sb-posix:syscall-errno condition) sb-posix:eintr)
              (error condition))))))))

(defun sd-child-arguments (user arguments)
  (let ((account (sb-posix:getpwnam user)))
    (append (list "--reuid" (sd-number (sb-posix:passwd-uid account))
                  "--regid" (sd-number (sb-posix:passwd-gid account))
                  "--init-groups" "env" "-i" "--default-signal"
                  (fmt "HOME=~A" (sb-posix:passwd-dir account))
                  (fmt "USER=~A" user) (fmt "LOGNAME=~A" user)
                  (fmt "PATH=~A" (uiop:getenv "PATH")) "LANG=C.UTF-8")
            arguments)))

(defun sd-spawn (arguments user &key directory terminal)
  (sb-ext:run-program "setpriv" (sd-child-arguments user arguments)
                      :search t :wait nil :directory directory
                      :input terminal :output (or terminal :stream)
                      :error (if terminal :output :stream)))

(defun sd-running-p (process)
  (member (sb-ext:process-status process) '(:running :stopped)))

(defun sd-dispose-process (process)
  (when process
    (when (sd-running-p process)
      (ignore-errors (sb-ext:process-kill process sb-posix:sigkill))
      (ignore-errors (sb-ext:process-wait process)))
    (sb-ext:process-close process)))

(defun sd-exit-success-p (process)
  (and (eq :exited (sb-ext:process-status process))
       (eql 0 (sb-ext:process-exit-code process))))

(defun sd-wait-process (process timeout)
  (sd-wait-for (lambda () (not (sd-running-p process))) timeout
               "Subprocess deadline exceeded" 0.01)
  (sb-ext:process-wait process))

(defun sd-capture (process timeout)
  ;; Drain both pipes while the child runs, including large journal exports.
  (let* ((stdout (sd-buffer)) (stderr (sd-buffer))
         (out (sb-sys:fd-stream-fd (sb-ext:process-output process)))
         (err (sb-sys:fd-stream-fd (sb-ext:process-error process)))
         (deadline (+ (seconds) timeout)))
    (loop while (or out err (sd-running-p process)) do
      (check (< (seconds) deadline) "Subprocess deadline exceeded")
      (let ((progress nil))
        (when (and out (sd-readable out 0))
          (setf progress t)
          (when (zerop (sd-read-chunk out stdout)) (setf out nil)))
        (when (and err (sd-readable err 0))
          (setf progress t)
          (when (zerop (sd-read-chunk err stderr)) (setf err nil)))
        (unless progress (sleep 0.005))))
    (sb-ext:process-wait process)
    (check-output (sd-octets stdout stderr))
    (sd-octets stdout)))

(defun sd-run (arguments &key (user "root") (success t) (timeout 300)
                              directory expected-signal expected-code)
  (let ((process (sd-spawn arguments user :directory directory)))
    (unwind-protect
         (let ((output (sd-capture process timeout)))
           (cond (expected-signal
                  (check (and (eq :signaled (sb-ext:process-status process))
                              (= expected-signal (sb-ext:process-exit-code process)))
                         "Publication interruption did not deliver SIGKILL"))
                 (expected-code
                  (check (and (eq :exited (sb-ext:process-status process))
                              (= expected-code (sb-ext:process-exit-code process)))
                         "Unexpected subprocess exit code"))
                 (t (check (eq (not (null success)) (sd-exit-success-p process))
                           "Unexpected subprocess exit status")))
           output)
      (sd-dispose-process process))))

(defun sd-cmd (&rest arguments)
  (sd-trim (text (sd-run arguments))))

(defun sd-package (arguments &key remove (success t))
  (sd-run (list* "sh" (if remove "./uninstall-broker.sh" "./install-broker.sh")
                 arguments)
          :user "builder" :success success))

(defun sd-no-account (name)
  (sd-run (list "getent" "passwd" name) :expected-code 2))

(defmacro with-sd-shared-lock ((stream filename) &body body)
  `(with-open-file (,stream ,filename :direction :input
                                      :element-type '(unsigned-byte 8))
     (check (zerop (sd-flock (sb-sys:fd-stream-fd ,stream) 1))
            "Could not acquire shared lifecycle lock")
     (unwind-protect (progn ,@body)
       (check (zerop (sd-flock (sb-sys:fd-stream-fd ,stream) 8))
              "Could not release shared lifecycle lock"))))

;;; Keep an open slave in the parent so that echo restoration and discarded
;;; canonical input can be checked even after the controller has exited.
(defstruct (sd-terminal (:constructor sd-make-terminal (master slave process)))
  master slave process)

(defun sd-echo-p (terminal)
  ;; Linux/glibc termios starts with four tcflag_t (unsigned int) fields.
  (let ((attributes (make-array 256 :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (attributes)
      (let ((sap (sb-sys:vector-sap attributes)))
        (check (zerop (sd-tcgetattr (sd-terminal-master terminal) sap))
               "Cannot inspect terminal attributes")
        (logtest #o10 (sb-sys:sap-ref-32 sap 12))))))

(defun sd-terminal-open (arguments user)
  (multiple-value-bind (result master slave)
      (sd-openpty-foreign (sd-null-pointer) (sd-null-pointer) (sd-null-pointer))
    (check (zerop result) "Cannot allocate pseudo-terminal")
    (let ((stream nil) (process nil) (completed nil))
      (unwind-protect
           (progn
             (sb-posix:fchown slave (sd-uid user) #xffffffff)
             (setf stream (sb-sys:make-fd-stream
                           slave :input t :output t :buffering :none
                           :element-type '(unsigned-byte 8) :auto-close t))
             ;; --wait also propagates status if setsid must fork because
             ;; the launcher is already a process-group leader.
             (setf process (sd-spawn (append '("setsid" "--wait" "--ctty") arguments)
                                     user :terminal stream))
             (prog1 (sd-make-terminal master stream process)
               (setf completed t)))
        (unless completed
          (sd-dispose-process process)
          (if stream (close stream) (sb-posix:close slave))
          (sb-posix:close master))))))

(defun sd-terminal-close (terminal)
  (let ((process (sd-terminal-process terminal))
        (master (sd-terminal-master terminal)))
    (unwind-protect
         (progn
           (when (sd-running-p process)
             (let ((foreground (sd-tcgetpgrp master)))
               (when (> foreground 1)
                 (ignore-errors (sb-posix:kill (- foreground) sb-posix:sigkill)))))
           (sd-dispose-process process))
      (ignore-errors (close (sd-terminal-slave terminal)))
      (sb-posix:close master))))

(defmacro with-sd-terminal ((variable arguments &key (user "root")) &body body)
  `(let ((,variable (sd-terminal-open ,arguments ,user)))
     (unwind-protect (progn ,@body) (sd-terminal-close ,variable))))

(defun sd-expect (terminal prompt)
  (let ((data (sd-buffer)) (suffix (bytes prompt))
        (deadline (+ (seconds) 15)) (fd (sd-terminal-master terminal)))
    (loop until (and (>= (length data) (length suffix))
                     (not (mismatch data suffix
                                    :start1 (- (length data) (length suffix)))))
          do (check (and (< (seconds) deadline)
                         (sd-readable fd (max 0 (- deadline (seconds))))
                         (sd-running-p (sd-terminal-process terminal)))
                    "Missing terminal prompt")
             (check (plusp (sd-read-chunk fd data)) "Terminal closed at prompt")
             (check (< (length data) 65536) "Excessive terminal output"))
    (sd-checked-text data)))

(defun sd-send-line (terminal line)
  (sd-write-fd (sd-terminal-master terminal) (bytes (fmt "~A~%" line))))

(defun sd-password-prompt (terminal login site &optional (profile "lab"))
  (let ((output (sd-expect terminal "Password: ")))
    (check (sd-has output login profile (site-name site) (site-endpoint site))
           "Password prompt omitted identity or endpoint"))
  (sd-wait-for (lambda () (not (sd-echo-p terminal))) 2
               "Password prompt left echo enabled" 0.01))

(defun sd-finish (terminal &optional (success t))
  (let ((process (sd-terminal-process terminal))
        (fd (sd-terminal-master terminal)) (output (sd-buffer)))
    (sd-wait-process process 45)
    (loop while (sd-readable fd 0)
          while (plusp (sd-read-chunk fd output)))
    (let ((captured (sd-checked-text output)))
      (check (sd-echo-p terminal) "Controller did not restore terminal echo")
      (check (eq (not (null success)) (sd-exit-success-p process))
             "Unexpected controller exit status")
      (sd-normalize captured))))

(defun sd-control (arguments &key (success t) (user "root"))
  (with-sd-terminal (terminal (cons *sd-ctl* arguments) :user user)
    (sd-finish terminal success)))

(defun sd-remaining (login)
  (let* ((status (sd-control (list "status" login)))
         (prefix (fmt "~A reachable lab unlocked " login))
         (position (search prefix status)))
    (check position "Missing unlocked profile status")
    (let ((value (first (sd-words (subseq status (+ position (length prefix)))))))
      (check (and value (> (length value) 1)
                  (char= #\s (char value (1- (length value)))))
             "Missing remaining duration")
      (parse-integer value :end (1- (length value))))))

(defun sd-unlock (login site)
  (with-sd-terminal (session (list *sd-ctl* "unlock" login "lab"))
    (sd-password-prompt session login site)
    (sd-send-line session (site-password site))
    (sd-finish session)))

(defun sd-cli (login success)
  ;; A new login credential set is essential after supplementary-group changes.
  (let ((settings (path *sd-fixture* (fmt "~A.sexp" login))))
    (sd-write settings
              (fmt "(:profile :lab :profiles ((:lab :credential-source :broker :socket \"/run/luna-~A/broker.sock\")))"
                   login))
    (let ((output (sd-run (list "setsid" "--wait" (path *build* "luna")
                                "--profile-file" settings "access" "whoami")
                          :user login :success success)))
      (when success
        (check (search (bytes login) output) "Client returned the wrong identity")))))

(defun sd-pid (unit)
  (parse-integer (sd-cmd "systemctl" "show" "-p" "MainPID" "--value" unit)))

(defun sd-ready (login &optional (previous 0))
  (let* ((unit (sd-unit login)) (directory (sd-runtime login))
         (data (path directory "broker.sock"))
         (admin (path directory "control.sock")))
    (sd-wait-for (lambda ()
                   (and (sd-socket-p data) (sd-socket-p admin)
                        (not (member (sd-pid unit) (list 0 previous)))))
                 45 "Service restart timeout" 0.2)
    (sd-cmd "systemctl" "is-enabled" unit)
    (sd-cmd "systemctl" "is-active" unit)
    (let* ((service (sd-service login)) (uid (sd-uid service))
           (gid (sd-gid service)) (client (sd-uid login))
           (marker (sd-login-path "systemd" login))
           (lock (sd-login-path "locks" login)))
      (check (and (/= uid client)
                  (member gid (mapcar #'parse-integer
                                      (sd-words (sd-cmd "id" "-G" login)))))
             "Invalid service identity or client groups")
      (sd-metadata marker 0 0 #o100644)
      (check (string= (sd-slurp marker) (fmt "~D ~D ~D~%" client uid gid))
             "Invalid enrollment marker")
      (sd-metadata (sd-json login) 0 gid #o100640)
      (sd-metadata (sd-login-path "enrolled" login) 0 0 #o100644)
      (sd-metadata lock uid 0 #o100400)
      (sd-run (list "cat" lock) :user login :success nil)
      (sd-metadata directory uid gid #o040750)
      (sd-metadata data uid gid #o140660)
      (sd-metadata admin uid gid #o140600)
      (check (search (fmt "~A reachable lab locked" login)
                     (sd-control (list "status" login)))
             "Service did not start locked")
      (sd-cli login nil))))

(defun sd-artifacts ()
  (list *sd-broker* *sd-ctl* *sd-unit*))

(defun sd-receipt (artifact)
  (path (sd-config-path "package") (sd-basename artifact)))

(defun sd-check-publication ()
  ;; Inject SIGKILL only in the guest's disposable copy, never the installer.
  (let* ((work "/root/publication") (build (path work "build"))
         (broker (path work "broker")) (fault (path work "interrupt.sh"))
         (script (namestring (truename "broker/package.sh")))
         (artifacts (sd-artifacts))
         (sources (list (path build (sd-basename *sd-broker*))
                        (path build (sd-basename *sd-ctl*))
                        (path broker (sd-basename *sd-unit*))))
         (journal (sd-config-path "package/pending"))
         (destinations (cons journal
                             (loop for artifact in artifacts
                                   append (list artifact (sd-receipt artifact))))))
    (sd-mkdir work)
    (sd-mkdir build)
    (sd-mkdir broker)
    (loop for destination in destinations for version from 0 do
      (loop for source in sources for index from 0 do
        (let ((body (if (= index 2)
                        (sd-read-bytes (path "broker" (sd-basename *sd-unit*)))
                        (bytes (fmt "#!/bin/sh~%exit 0~%")))))
          (sd-write-bytes source
                          (sd-octets body (bytes (fmt "# ~A ~D~%"
                                                       (sd-basename source) version))))))
      (sd-write fault
                (concatenate 'string
                             (fmt "mv() {~%    command mv \"$@\"~%    if [ \"$3\" = \"~A\" ]; then kill -KILL $$; fi~%}~%"
                                  destination)
                             (sd-slurp script)))
      (sd-run (list "sh" fault "install" "") :directory work :timeout 60
              :expected-signal sb-posix:sigkill)
      (sd-metadata journal 0 0 #o100600)
      (when (= version 1)
        ;; Replay must refuse an artifact changed after it was renamed.
        (let ((original (sd-read-bytes *sd-broker*)))
          (unwind-protect
               (progn
                 (sd-write *sd-broker* "modified")
                 (sd-run (list "sh" script "adopt" "absent" "0") :success nil)
                 (check (and (sd-exists journal)
                             (string= "modified" (sd-slurp *sd-broker*)))
                        "Recovery overwrote a modified artifact"))
            (sd-write-bytes *sd-broker* original))))
      ;; Recovery precedes lookup; this invalid login cannot republish.
      (sd-run (list "sh" script "adopt" "absent" "0") :success nil)
      (check (not (sd-exists journal)) "Publication replay left a journal")
      (loop for artifact in artifacts for source in sources do
        (check (equalp (sd-read-bytes artifact) (sd-read-bytes source))
               "Publication replay left the wrong artifact")
        (let ((digest (first (sd-words (sd-cmd "sha256sum" source)))))
          (check (string= (sd-slurp (sd-receipt artifact))
                          (fmt "~A  ~A~%" digest artifact))
                 "Publication replay left the wrong receipt"))))
    (sd-package nil :remove t)
    (sd-note "Recovery after journal and all six artifact/receipt renames passed")))

(defun sd-reload ()
  (sd-cmd "systemctl" "daemon-reload"))

(defun sd-check-timeout-dropin ()
  ;; Keep the Fedora service-wide default through adoption and the next boot.
  (let* ((vendor-directory "/usr/lib/systemd/system/service.d")
         (vendor (path vendor-directory "10-timeout-abort.conf"))
         (default (fmt "# Service-wide stop policy~%~%[Service]~%TimeoutStopFailureMode=abort~%"))
         (extra-directory (fmt "/etc/systemd/system/~A.d" *sd-alice*))
         (extra (path extra-directory "90-test.conf")))
    (unless (sd-exists vendor)
      (unless (sd-exists vendor-directory) (sd-mkdir vendor-directory))
      (sd-write vendor (fmt "~ARestartSec=20s~%" default))
      (sd-reload)
      (sd-package '("--adopt" "alice") :success nil)
      (sd-write vendor default))
    (sd-mkdir extra-directory)
    (sd-write extra (fmt "[Service]~%RestartSec=20s~%"))
    (sd-reload)
    (sd-package '("--adopt" "alice") :success nil)
    (check (and (not (sd-exists (sd-login-path "systemd" "alice")))
                (not (sd-exists *sd-runtime*)))
           "Override rejection left an enrollment or runtime")
    (sb-posix:unlink extra)
    (sb-posix:rmdir extra-directory)
    (sd-reload)
    (check (string= vendor (sd-cmd "systemctl" "show" "-p" "DropInPaths"
                                   "--value" *sd-alice*))
           "Unexpected effective service drop-ins")))

(defun sd-install-runtime (login)
  (let ((service (sd-service login)))
    (sd-cmd "install" "-d" "-m" "0750" "-o" service "-g" service
            (sd-runtime login))))

(defun sd-check-adoption ()
  (sd-ready "alice")
  (sd-package '("--user" "alice") :remove t)
  (let ((lock (sd-login-path "locks" "alice")))
    (sb-posix:unlink lock)
    (sd-install-runtime "alice")
    ;; The retired config-only invocation must not create a second broker.
    (sd-run (list *sd-broker* (sd-json "alice")) :user "luna-alice" :success nil)
    (check (not (sd-exists (path *sd-runtime* "broker.sock")))
           "Retired invocation created a socket")
    (sb-posix:rmdir *sd-runtime*)
    (sd-check-timeout-dropin)
    (sd-package '("--adopt" "alice"))
    (sd-ready "alice")
    (sd-metadata lock (sd-uid "luna-alice") 0 #o100400)
    (sd-package '("--user" "alice") :remove t)
    (sd-note "Fedora timeout drop-in adoption, disable and override rejection passed")
    (with-sd-shared-lock (held lock)
      (sd-package '("--adopt" "alice") :success nil)
      (check (= (sd-inode lock)
                (sb-posix:stat-ino (sb-posix:fstat (sb-sys:fd-stream-fd held))))
             "Adoption replaced a busy lifecycle lock")
      (check (and (not (sd-exists (sd-login-path "systemd" "alice")))
                  (not (sd-exists *sd-runtime*)))
             "Busy lifecycle lock did not exclude adoption")))
  (sd-note "Service adoption and lifecycle lock exclusion passed"))

(defun sd-profile-arguments (profile login site)
  (list "--profile" profile (site-endpoint site) login "--ca" (site-ca site)))

(defun sd-refuse-service-login (endpoint)
  (sd-package (list "--user" "luna-alice" "--profile" "lab" endpoint "alice")
              :success nil)
  (check (not (sd-exists (sd-json "luna-alice")))
         "Service account accepted as a client login"))

(defun sd-provision (alice bob)
  (let ((staging "/home/builder/staged"))
    (sd-package (list "--destdir" staging))
    (dolist (artifact (sd-artifacts))
      (check (and (sd-regular-p (path staging (subseq artifact 1)))
                  (not (sd-exists artifact)))
             "Staging modified live installation or omitted an artifact"))
    (check (not (sd-exists *sd-config*)) "Staging created live configuration")
    (sd-package (list "--destdir" staging) :remove t)
    (sd-walk-files staging (lambda (filename)
                             (declare (ignore filename))
                             (error "Staged removal left a file"))))
  (sd-note "Unprivileged staging and removal passed")
  (sd-check-publication)
  (loop for login in '("alice" "bob") for site in (list alice bob) do
    (sd-package (append (list "--user" login)
                        (sd-profile-arguments "lab" login site)
                        (when (string= login "alice")
                          (sd-profile-arguments "spare" login site)))))
  (dolist (artifact (list *sd-broker* *sd-ctl*))
    (sd-metadata artifact 0 0 #o100755))
  (sd-metadata *sd-unit* 0 0 #o100644)
  (sd-metadata (sd-config-path "package") 0 0 #o040700)
  (sd-refuse-service-login (site-endpoint alice))
  (sd-cmd "systemd-analyze" "verify" *sd-unit*)
  (sd-ready "bob")
  (sd-check-adoption)
  (let* ((shared (append (sd-artifacts) (mapcar #'sd-receipt (sd-artifacts))))
         (before (mapcar #'sd-inode shared))
         (foreign (path *sd-runtime* "unrelated")))
    ;; Never hand a pre-existing runtime tree to the service manager.
    (sd-mkdir *sd-runtime*)
    (sd-touch foreign)
    (let ((original (sd-stat-signature foreign)))
      (sd-package '("--adopt" "alice") :success nil)
      (check (equal original (sd-stat-signature foreign))
             "Adoption changed an unrelated runtime file"))
    (sb-posix:unlink foreign)
    (sb-posix:rmdir *sd-runtime*)
    (sd-cmd "usermod" "-aG" "eve" "luna-alice")
    (unwind-protect
         (progn
           (sd-package '("--adopt" "alice") :success nil)
           (check (not (sd-exists (sd-login-path "systemd" "alice")))
                  "Unexpected adoption of a service with extra groups")
           (check (equal before (mapcar #'sd-inode shared))
                  "Rejected adoption republished shared files")
           (check (not (sd-exists (sd-config-path "package/pending")))
                  "Rejected adoption left a journal"))
      (sd-cmd "usermod" "-G" "" "luna-alice")))
  (sd-package '("--adopt" "alice"))
  (sd-ready "alice")
  (let ((config (sd-json "alice")) (saved (sd-config-path "saved-config")))
    (sb-posix:rename config saved)
    (unwind-protect
         (progn
           (sd-refuse-service-login (site-endpoint alice))
           (sd-no-account "luna-luna-alice")
           (check (sd-has (sd-control '("status") :success nil)
                          "alice unverified" "2 users, 1 reachable")
                  "Missing configuration did not invalidate fleet coverage"))
      (sb-posix:rename saved config)))
  (let ((conflict (sd-login-path "enrolled" "luna-alice")))
    (sd-touch conflict)
    (unwind-protect (sd-control '("status" "alice") :success nil)
      (sb-posix:unlink conflict)))
  (sd-run (list *sd-broker* (sd-json "alice")) :user "luna-alice" :success nil)
  (sd-ready "alice")
  (sd-package nil :remove t :success nil)
  (sd-note "Installation, unit verification, adoption and initial lock passed"))

;;; UNIX peer credentials are established at connect/listen, not when later
;;; exchanging data. Restore root and the original groups before yielding.
(defun sd-current-groups ()
  (let ((count (sd-getgroups 0 (sd-null-pointer))))
    (check (not (minusp count)) "Cannot determine supplementary groups")
    (let ((groups (make-array count :element-type '(unsigned-byte 32))))
      (sb-sys:with-pinned-objects (groups)
        (check (= count (sd-getgroups count (sb-sys:vector-sap groups)))
               "Cannot read supplementary groups"))
      groups)))

(defun sd-replace-groups (groups)
  (sb-sys:with-pinned-objects (groups)
    (check (zerop (sd-setgroups (length groups) (sb-sys:vector-sap groups)))
           "Cannot change supplementary groups")))

(defun sd-as-peer (login function &key service)
  (let ((uid (sd-uid login)) (gid (sd-gid login))
        (original-gid (sb-posix:getegid))
        (original-groups (sd-current-groups)))
    (unwind-protect
         (progn
           (if service
               (check (zerop (sd-setegid gid)) "Cannot assume service group")
               (sd-replace-groups
                (make-array 1 :element-type '(unsigned-byte 32)
                              :initial-element (sd-gid "luna-alice"))))
           (check (zerop (sd-seteuid uid)) "Cannot assume peer identity")
           (funcall function))
      (check (zerop (sd-seteuid 0)) "Cannot restore root identity")
      (check (zerop (sd-setegid original-gid)) "Cannot restore root group")
      (sd-replace-groups original-groups))))

(defun sd-local-socket ()
  (make-instance 'sb-bsd-sockets:local-socket :type :stream))

(defun sd-socket-stream (socket &optional (timeout 15))
  (sb-bsd-sockets:socket-make-stream socket :input t :output t
                                    :element-type '(unsigned-byte 8)
                                    :buffering :none :timeout timeout))

(defun sd-close-socket (socket)
  (ignore-errors (sb-bsd-sockets:socket-close socket)))

(defmacro with-sd-peer ((stream login &optional (name "broker.sock")) &body body)
  (let ((socket (gensym "SOCKET")))
    `(let ((,socket (sd-local-socket)))
       (unwind-protect
            (progn
              (sd-as-peer ,login
                          (lambda ()
                            (sb-ext:with-timeout 15
                              (sb-bsd-sockets:socket-connect
                               ,socket (path *sd-runtime* ,name)))))
              (let ((,stream (sd-socket-stream ,socket)))
                ,@body))
         (sd-close-socket ,socket)))))

(defun sd-request (stream &optional (data (frame)))
  (peer-send stream data)
  (shutdown-write stream))

(defun sd-read-exactly (stream count)
  (let ((data (make-array count :element-type '(unsigned-byte 8))))
    (check (= count (read-sequence data stream)) "Incomplete control request")
    data))

(defun sd-framed (data)
  (check (< (length data) 65536) "Control message too large")
  (sd-octets (vector (ldb (byte 8 8) (length data))
                     (ldb (byte 8 0) (length data))) data))

(defun sd-read-control-request (stream)
  (let ((header (sd-read-exactly stream 2)))
    (sd-read-exactly stream (+ (ash (aref header 0) 8) (aref header 1)))))

(defun sd-control-prefix (login)
  (bytes (fmt "1~%~A~%~D~%" login (sd-uid login))))

(defun sd-check-stuck-helper (alice)
  ;; Freeze curl during an authenticated transfer, past its own deadline.
  (let ((daemon (sd-pid *sd-alice*)) (helper nil)
        (started (sb-thread:make-semaphore)) (resume (sb-thread:make-semaphore)))
    (setf (site-pause-whoami alice) (list started resume t))
    (with-sd-peer (request "alice")
      (sd-request request (frame :timeout 3))
      (unwind-protect
           (progn
             (check (sb-thread:wait-on-semaphore started :timeout 10)
                    "Authenticated HTTP transfer did not start")
             (setf helper (parse-integer
                           (sd-cmd "pgrep" "-P" (sd-number daemon) "-x" "curl")))
             (check (> helper 1) "Invalid HTTP helper PID")
             (sb-posix:kill helper sb-posix:sigstop))
        (sb-thread:signal-semaphore resume))
      (with-sd-terminal (lock (list *sd-ctl* "lock" "alice" "lab"))
        (sd-wait-process (sd-terminal-process lock) 15)
        (check (search "Locked lab" (sd-finish lock)) "Queued lock not confirmed"))
      (check (not (sd-exists (fmt "/proc/~D" helper))) "Stopped HTTP helper survived")
      (check (= (sd-pid *sd-alice*) daemon) "Broker restarted during helper cleanup")
      (check (not (equal (read-status request) "ok"))
             "Stopped HTTP transfer returned success"))
    (sd-cli "alice" nil))
  (sd-note "Stalled HTTP helper cleanup and queued lock passed"))

(defun sd-check-prompt-contention (alice)
  (let ((started (sb-thread:make-semaphore)) (resume (sb-thread:make-semaphore)))
    (with-sd-terminal (pending (list *sd-ctl* "unlock" "alice" "spare"))
      (sd-password-prompt pending "alice" alice "spare")
      (sd-cli "alice" t)
      (setf (site-pause-whoami alice) (list started resume t))
      (with-sd-peer (request "alice")
        (sd-request request (frame :timeout 180))
        (unwind-protect
             (progn
               (check (sb-thread:wait-on-semaphore started :timeout 10)
                      "Concurrent authenticated transfer did not start")
               (sd-send-line pending (site-password alice))
               (sb-ext:with-timeout 8
                 (check (not (equal (read-status request) "ok"))
                        "Stalled transfer unexpectedly succeeded")))
          (sb-thread:signal-semaphore resume)))
      (check (search "Unlocked spare" (sd-finish pending))
             "Concurrent profile unlock failed")))
  (sd-control '("lock" "alice" "spare"))
  (sd-note "Unrelated profile service and stalled transfer during password entry passed"))

(defmacro with-sd-paused ((pid) &body body)
  (let ((daemon (gensym "DAEMON")))
    `(let ((,daemon ,pid))
       (check (> ,daemon 1) "Invalid daemon PID")
       (sb-posix:kill ,daemon sb-posix:sigstop)
       (unwind-protect (progn ,@body)
         (sb-posix:kill ,daemon sb-posix:sigcont)))))

(defun sd-check-fleet-progress ()
  ;; Resume Alice before awaiting the final fleet summary, but only after
  ;; observing Bob's confirmation while Alice is still stopped.
  (let ((fleet nil))
    (unwind-protect
         (progn
           (with-sd-paused ((sd-pid *sd-alice*))
             (setf fleet (sd-terminal-open (list *sd-ctl* "lock-all") "root"))
             (sd-expect fleet (fmt "bob locked 0 active, 0 pending~C~C"
                                   #\Return #\Newline))
             (check (sd-running-p (sd-terminal-process fleet))
                    "Fleet controller exited before delayed peer"))
           (check (search "2 brokers confirmed locked" (sd-finish fleet))
                  "Missing fleet acknowledgement"))
      (when fleet (sd-terminal-close fleet))))
  (sd-note "Immediate fleet confirmation before delayed peer passed"))

(defun sd-check-fake-control ()
  ;; Bind and listen under the real service UID, with the real unit stopped.
  (let* ((directory (sd-runtime "eve")) (filename (path directory "control.sock"))
         (prefix (sd-control-prefix "eve"))
         (hostile (sd-octets prefix (bytes (fmt "status~%lab~%~C[31mforged~%0"
                                                 (code-char 27)))))
         (listener (sd-local-socket)))
    (sd-install-runtime "eve")
    (unwind-protect
         (progn
           (sd-as-peer "luna-eve"
                       (lambda ()
                         (sb-bsd-sockets:socket-bind listener filename)
                         (sb-posix:chmod filename #o600)
                         (sb-bsd-sockets:socket-listen listener 5))
                       :service t)
           (dolist (scenario (list (list "status" (sd-framed hostile))
                                   (list "status" #(255 255))
                                   (list "status" #(0))
                                   (list "lock-all" #())))
             (destructuring-bind (verb response) scenario
               (with-sd-terminal (session (list *sd-ctl* verb "eve"))
                 (let ((connection (sb-ext:with-timeout 15
                                     (sb-bsd-sockets:socket-accept listener))))
                   (unwind-protect
                        (let ((stream (sd-socket-stream connection)))
                          (check (equalp (sd-read-control-request stream)
                                         (sd-octets prefix (bytes verb)))
                                 "Unexpected control request to fake peer")
                          (peer-send stream response)
                          (when (equalp response #(0))
                            ;; Keep the truncated frame open beyond its deadline.
                            (sd-wait-process (sd-terminal-process session) 15)))
                     (sd-close-socket connection)))
                 (let ((output (sd-finish session nil)))
                   (check (and (not (search "forged" output))
                               (not (position (code-char 27) output))
                               (or (search "eve unverified" output)
                                   (search "eve unreachable" output)))
                          "Hostile control reply was trusted or displayed"))))))
      (sd-close-socket listener)
      (when (sd-exists filename) (sb-posix:unlink filename))
      (sb-posix:rmdir directory)))
  (sd-note "Service-UID fake control peer and lost acknowledgement passed"))

(defun sd-check-console (alice bob)
  (with-sd-terminal (console (list *sd-ctl*))
    (sd-expect console "brokerctl> ")
    (loop for login in '("alice" "bob") for site in (list alice bob) do
      (let ((prompt (fmt "brokerctl[~A]> " login)))
        (sd-send-line console (fmt "use ~A" login))
        (sd-expect console prompt)
        (sd-send-line console "unlock lab 48h")
        (sd-password-prompt console login site)
        (sd-send-line console (site-password site))
        (check (search "Unlocked lab" (sd-expect console prompt))
               "Console did not acknowledge unlock")))
    (sd-send-line console "use missing")
    (sd-expect console "brokerctl> ")
    (sd-send-line console "lock-all")
    (sd-expect console "brokerctl> ")
    (sd-send-line console "quit")
    (sd-finish console))
  (check (and (equal (site-calls alice) '("/token"))
              (equal (site-calls bob) '("/token")))
         "Unexpected initial authentication calls")
  (check (<= 172680 (sd-remaining "alice") 172800) "Incorrect 48-hour duration"))

(defun sd-check-missing-marker ()
  (let ((marker (sd-login-path "systemd" "alice"))
        (saved (sd-config-path "saved-marker")))
    (sb-posix:rename marker saved)
    (unwind-protect
         (let ((partial (sd-control '("lock-all") :success nil)))
           (check (sd-has partial "alice unverified" "bob locked 1 active"
                          "1 brokers confirmed locked, 1 unverified")
                  "Missing marker did not invalidate fleet coverage"))
      (sb-posix:rename saved marker)))
  (sd-cli "alice" t)
  (sd-cli "bob" nil))

(defun sd-check-peer-access (alice before)
  (sd-control '("lock-all" "alice") :user "alice" :success nil)
  ;; Group membership permits connect but must not authorize Eve's UID.
  (with-sd-peer (denied "eve")
    (when (peer-send denied (frame) :tolerate-disconnect t)
      (shutdown-write denied t))
    (check (member (read-status denied) '(nil "denied") :test #'equal)
           "Wrong client UID was authorized"))
  ;; Even the service account owning control.sock is not a root peer.
  (with-sd-peer (denied "luna-alice" "control.sock")
    (let ((request (sd-framed (sd-octets (sd-control-prefix "alice")
                                         (bytes "status")))))
      (when (peer-send denied request :tolerate-disconnect t)
        (check (zerop (peer-read denied (make-array 1 :element-type '(unsigned-byte 8))))
               "Service UID received control data"))))
  (check (equal before (site-calls alice)) "Rejected peer reached the HTTP fixture")
  (with-sd-peer (stalled "alice")
    (peer-send stalled (subseq (frame) 0 8))
    (with-sd-peer (queued "alice")
      (sd-request queued)
      (sd-control '("lock-all" "alice"))
      (check (and (null (read-status stalled))
                  (equal "denied" (read-status queued)))
             "Queued client bypassed lock priority")))
  (check (equal before (site-calls alice)) "Queued request reached the HTTP fixture")
  (sd-cli "bob" t))

(defun sd-check-unavailable-fleet (alice before)
  (sd-package (append '("--user" "eve") (sd-profile-arguments "lab" "eve" alice)))
  (sd-ready "eve")
  (sd-cmd "systemctl" "stop" (sd-unit "eve"))
  (with-sd-terminal (pending (list *sd-ctl* "unlock" "alice" "lab"))
    (sd-password-prompt pending "alice" alice)
    (let ((status (sd-control '("status") :success nil)))
      (check (sd-has status "alice reachable lab pending"
                     "bob reachable lab unlocked" "eve unreachable - unknown"
                     "3 users, 2 reachable brokers, 1 unlocked, 1 pending, 1 unverified")
             "Incorrect mixed fleet status"))
    (let ((result (sd-control '("lock-all") :success nil)))
      (check (sd-has result "eve unverified" "2 brokers confirmed locked, 1 unverified"
                     "alice locked 0 active, 1 pending" "bob locked 1 active, 0 pending")
             "Incorrect mixed fleet lock result"))
    (when (and (sd-running-p (sd-terminal-process pending))
               (not (sd-echo-p pending)))
      (sd-send-line pending (site-password alice)))
    (sd-finish pending nil))
  (check (equal before (site-calls alice)) "Cancelled unlock submitted credentials")
  (sd-cli "alice" nil)
  (sd-cli "bob" nil)
  (sd-note "Simultaneous pending, active and unavailable fleet lock passed")
  (sd-check-fake-control)
  (sd-package '("--user" "eve") :remove t))

(defun sd-check-interrupts (alice before)
  ;; Exercise both actual terminal Ctrl-C and externally delivered signals.
  (dolist (signal (list sb-posix:sigterm sb-posix:sigint sb-posix:sigtstp
                        sb-posix:sigquit :ctrl-c))
    (with-sd-terminal (interrupted (list *sd-ctl* "unlock" "alice" "lab"))
      (sd-password-prompt interrupted "alice" alice)
      (let ((master (sd-terminal-master interrupted))
            (slave (sb-sys:fd-stream-fd (sd-terminal-slave interrupted))))
        (sd-write-fd master (bytes "partial input"))
        (if (eq signal :ctrl-c)
            (sd-write-fd master #(3))
            (let ((foreground (sd-tcgetpgrp master)))
              (check (> foreground 1) "No foreground controller process")
              (sb-posix:kill foreground signal)))
        (sd-finish interrupted nil)
        ;; After restoration a newline must not release the partial password.
        (sd-write-fd master #(10))
        (check (sd-readable slave 2) "Restored terminal did not deliver a line")
        (let ((line (sd-buffer)))
          (sd-read-chunk slave line)
          (check (equalp line #(10)) "Interrupted terminal retained partial input"))))
    (check (search "alice reachable lab locked" (sd-control '("status" "alice")))
           "Interrupted unlock left a pending or active profile"))
  (check (equal before (site-calls alice)) "Interrupted unlock reached HTTP fixture"))

(defun sd-sessions (alice bob)
  (sd-check-console alice bob)
  (sd-cli "alice" t)
  (sd-cli "bob" t)
  (sd-check-prompt-contention alice)
  (sd-unlock "alice" alice)
  (sd-check-stuck-helper alice)
  (sd-unlock "alice" alice)
  (check (<= 28680 (sd-remaining "alice") 28800) "Incorrect default duration")
  (check (search "Invalid duration"
                 (sd-control '("unlock" "alice" "lab" "0h") :success nil))
         "Zero duration was not rejected")
  (sd-cli "alice" nil)
  (sd-unlock "alice" alice)
  (sd-check-missing-marker)
  (sd-unlock "bob" bob)
  (let ((before (copy-list (site-calls alice))))
    (sd-check-peer-access alice before)
    (sd-check-unavailable-fleet alice before)
    (sd-check-interrupts alice before))
  (sd-note "Console, client sessions, peer checks, lock priority and scope passed"))

(defun sd-lifecycle (alice bob)
  (sd-unlock "alice" alice)
  (let ((old (sd-pid *sd-alice*)))
    (check (> old 1) "Invalid broker PID")
    (sb-posix:kill old sb-posix:sigkill)
    (sd-ready "alice" old))
  (sd-cmd "systemctl" "stop" *sd-alice*)
  (check (string= "success" (sd-cmd "systemctl" "show" "-p" "Result"
                                    "--value" *sd-alice*))
         "Broker did not stop cleanly")
  (check (not (sd-exists *sd-runtime*)) "Clean stop retained runtime directory")
  (sd-unlock "bob" bob)
  (check (sd-has (sd-control '("status") :success nil)
                 "alice unreachable - unknown" "bob reachable lab unlocked")
         "Incorrect stopped-service status")
  (check (sd-has (sd-control '("lock-all") :success nil)
                 "alice unverified" "bob locked 1 active"
                 "1 brokers confirmed locked, 1 unverified")
         "Partial fleet failure was not reported")
  (sd-cli "bob" nil)
  (sd-cmd "systemctl" "start" *sd-alice*)
  (sd-ready "alice")
  (sd-unlock "bob" bob)
  (let ((old (sd-pid *sd-bob*)))
    (sd-package nil)
    (check (= old (sd-pid *sd-bob*)) "Upgrade restarted the running broker")
    (sd-cli "bob" t)
    (sd-cmd "systemctl" "restart" *sd-bob*)
    (sd-ready "bob" old))
  ;; Both profiles must lose their active state across the real reboot.
  (sd-unlock "alice" alice)
  (sd-unlock "bob" bob)
  (sd-note "Crash, partial fleet failure, clean stop, upgrade and restart passed"))

(defun sd-refuse-detached-daemon (config)
  (sd-install-runtime "alice")
  (sd-run (list *sd-broker* "--daemon" config) :user "luna-alice" :success nil)
  (sb-posix:rmdir *sd-runtime*))

(defun sd-teardown ()
  (sd-ready "alice")
  (sd-ready "bob")
  (sd-cmd "systemctl" "stop" *sd-alice*)
  (let ((config (sd-json "alice")))
    (sb-posix:chmod config #o666)
    (unwind-protect
         (progn
           (sd-cmd "systemctl" "start" *sd-alice*)
           (sd-wait-for
            (lambda ()
              (not (string= "0" (sd-cmd "systemctl" "show" "-p" "ExecMainStatus"
                                         "--value" *sd-alice*))))
            30 "Unsafe configuration accepted" 0.2)
           (check (not (sd-exists (path *sd-runtime* "broker.sock")))
                  "Unsafe configuration exposed a broker socket")
           (sd-cmd "systemctl" "stop" *sd-alice*))
      (sb-posix:chmod config #o640))
    ;; Interrupted disable: opt-in removed, final drain not yet performed.
    (sd-cmd "systemctl" "disable" "--now" *sd-alice*)
    (sb-posix:unlink (sd-login-path "systemd" "alice"))
    (sd-refuse-detached-daemon config)
    (dolist (login '("alice" "bob"))
      ;; Client-readable JSON must not be the lifecycle interlock.
      (with-sd-shared-lock (config-file (sd-json login))
        (sd-package (list "--user" login) :remove t))
      (check (and (not (sd-exists (sd-login-path "enrolled" login)))
                  (not (sd-exists (sd-runtime login)))
                  (not (sd-exists (sd-login-path "systemd" login)))
                  (sd-regular-p (sd-json login)))
             "Disable retained enrollment or removed configuration")
      (sd-package (list "--user" login) :remove t))
    ;; Even an otherwise orphaned lifecycle lock reserves the service UID.
    (let ((saved (sd-config-path "saved-config")))
      (sb-posix:rename config saved)
      (unwind-protect
           (progn
             (sd-refuse-service-login "https://lab.example.org")
             (sd-no-account "luna-luna-alice"))
        (sb-posix:rename saved config)))
    (sd-refuse-detached-daemon config))
  (check (search "No managed brokers" (sd-control '("status")))
         "Disabled brokers still appear managed")
  (sd-control '("lock-all") :success nil)
  (sd-package nil :remove t)
  (sd-package nil :remove t)
  (check (notany #'sd-exists (sd-artifacts)) "Package removal left artifacts")
  (sd-note "Locked boot, failed startup and teardown passed"))

(defun sd-check-probe (site)
  (let ((observations (probe-checked (site-probe site))))
    (check (subsetp '("broker/cmdline" "curl/cmdline" "curl/fd" "curl/environ"
                      "listener/broker.sock" "listener/control.sock")
                    observations :test #'string=)
           "Missing broker, helper or listener observations")
    (check (not (intersection '("LEAK" "INHERITED") observations :test #'string=))
           "Process metadata leaked credentials or inherited descriptors")))

(defun sd-first (alice bob)
  (sd-provision alice bob)
  (sd-check-fleet-progress)
  (loop for site in (list alice bob) for unit in (list *sd-alice* *sd-bob*) do
    (setf (site-probe site)
          (make-probe :pid (sd-pid unit)
                      :sock (path (sd-runtime (site-name site)) "broker.sock"))))
  (unwind-protect
       (progn
         (sd-sessions alice bob)
         (sd-check-probe alice)
         (sd-check-probe bob))
    (setf (site-probe alice) nil (site-probe bob) nil))
  (sd-lifecycle alice bob)
  (sd-cmd "journalctl" "--sync")
  (dolist (unit (list *sd-alice* *sd-bob*))
    (let ((journal (sd-run (list "journalctl" "-b" "-u" unit "--no-pager"
                                 "-o" "export"))))
      (check (search (bytes unit) journal) "Missing unit journal evidence")))
  (dolist (root (list *sd-config* *sd-fixture* "/home/alice" "/home/bob" "/root"))
    (sd-walk-files root (lambda (filename) (check-output (sd-read-bytes filename)))))
  (sd-note "Process metadata, journal and file checks passed"))

(defun sd-main (arguments)
  (check (and (zerop (sb-posix:getuid)) (zerop (sb-posix:geteuid))
              (string= "systemd" (sd-trim (sd-slurp "/proc/1/comm")))
              (member "luna_broker_test=1" (sd-words (sd-slurp "/proc/cmdline"))
                      :test #'string=)
              (equal '("lo") (sd-entries "/sys/class/net")))
         "Requires an isolated, disposable Luna systemd test VM")
  (sb-posix:umask #o022)
  ;; openpty is in libc on recent glibc, libutil on older systems.
  (ignore-errors (sb-alien:load-shared-object "libutil.so.1"))
  (let ((boot (sd-slurp "/proc/sys/kernel/random/boot_id"))
        (prior (path *sd-fixture* "first-boot")))
    (cond ((equal arguments '("first"))
           (sd-mkdir *sd-fixture*)
           (sb-posix:chmod *sd-fixture* #o755)
           (with-cluster (alice *sd-fixture* "alice")
             (with-cluster (bob *sd-fixture* "bob")
               (sd-first alice bob)))
           (sd-write prior boot))
          ((equal arguments '("second"))
           (check (not (string= (sd-slurp prior) boot))
                  "Reboot before the second phase")
           (sd-teardown))
          (t (error "Specify first or second boot")))))

(unless (equal (rest sb-ext:*posix-argv*) '("--compile-only"))
  (with-test-errors
    (sd-main (rest sb-ext:*posix-argv*))))
