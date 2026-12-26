(in-package #:luna)

;;; A login is the only external selector. Derive all paths here, never from
;;; the caller's environment, the daemon or a directory entry under /run.
(defstruct (broker-instance (:conc-name instance-))
  login uid service-uid gid path profiles)

(defun instance-login-p (name)
  (and (stringp name) (<= 1 (length name) 26)
       (or (char= #\_ (char name 0)) (alpha-char-p (char name 0)))
       (every (lambda (c) (and (< (char-code c) 128)
                               (or (alphanumericp c) (find c "_.-")))) name)))

(defun instance-config-path (login) (format nil "/etc/luna-broker/~A.json" login))
(defun instance-marker-path (login) (format nil "/etc/luna-broker/systemd/~A" login))
(defun instance-control-path (instance)
  (format nil "/run/luna-~A/control.sock" (instance-login instance)))

(defun same-broker-instance-p (a b)
  ;; EQUALP would accept a case change in the username or CA path.
  (and (equal (instance-login a) (instance-login b))
       (= (instance-uid a) (instance-uid b))
       (= (instance-service-uid a) (instance-service-uid b))
       (= (instance-gid a) (instance-gid b))
       (equal (instance-path a) (instance-path b))
       (= (hash-table-count (instance-profiles a)) (hash-table-count (instance-profiles b)))
       (loop for name being the hash-keys of (instance-profiles a)
             always (loop for field in '("endpoint" "username" "ca")
                          always (equal (getv (instance-profiles a) name field)
                                        (getv (instance-profiles b) name field))))))

(defun instance-lstat (path)
  "Only ENOENT is absence. A dangling symlink still counts as an entry."
  (handler-case (sb-posix:lstat path)
    (sb-posix:syscall-error (e)
      (unless (= sb-posix:enoent (sb-posix:syscall-errno e)) (error e)))))

(defun check-instance-entry (path type uid gid mode &optional limit)
  (let* ((stat (sb-posix:lstat path)) (bits (sb-posix:stat-mode stat)))
    (unless (and (funcall type bits) (= uid (sb-posix:stat-uid stat))
                 (= gid (sb-posix:stat-gid stat)) (= mode (logand #o7777 bits))
                 (or (sb-posix:s-isdir bits) (= 1 (sb-posix:stat-nlink stat)))
                 (or (null limit) (<= 1 (sb-posix:stat-size stat) limit)))
      (fail "Unexpected broker file type, owner, permissions or size"))
    stat))

(defun check-instance-root (path)
  (let ((stat (sb-posix:lstat path)))
    (unless (and (sb-posix:s-isdir (sb-posix:stat-mode stat))
                 (zerop (sb-posix:stat-uid stat)) (not (logtest #o022 (sb-posix:stat-mode stat))))
      (fail "Unsafe parent directory"))))

(defun check-instance-directories ()
  (check-instance-root "/etc")
  (check-instance-entry "/etc/luna-broker" #'sb-posix:s-isdir 0 0 #o755)
  (dolist (path '("/etc/luna-broker/systemd" "/etc/luna-broker/enrolled" "/etc/luna-broker/locks"))
    (when (instance-lstat path) (check-instance-entry path #'sb-posix:s-isdir 0 0 #o755))))

(defun enrollment-path (login) (format nil "/etc/luna-broker/enrolled/~A" login))

;;; Resolve local files only. NSS modules can consult remote services, and
;;; getpwnam/getpwuid alone cannot rule out duplicate local names or numbers.
(defun instance-account-rows (file)
  (let ((stat (sb-posix:lstat file)))
    (unless (and (sb-posix:s-isreg (sb-posix:stat-mode stat))
                 (zerop (sb-posix:stat-uid stat)) (not (logtest #o022 (sb-posix:stat-mode stat))))
      (fail "Unsafe local account database")))
  (with-open-file (in file :external-format :latin-1)
    (loop for line = (read-line in nil) while line
          unless (or (zerop (length line)) (find (char line 0) "#+-"))
            collect (split #\: line))))

(defun instance-id (field)
  (unless (and (stringp field) (<= 1 (length field) 10)
               (every (lambda (c) (char<= #\0 c #\9)) field))
    (fail "Invalid numeric account field"))
  (parse-integer field))

(defun unique-instance-account (name rows)
  (let* ((entry (find name rows :key #'first :test #'equal))
         (id (instance-id (third entry))))
    (unless (and (<= 1 id 4294967294)
                 (= 1 (count name rows :key #'first :test #'equal))
                 (= 1 (count id rows :key (lambda (row) (instance-id (third row))))))
      (fail "Ambiguous broker account"))
    entry))

(defun instance-ids (login passwd groups)
  (let* ((service (concatenate 'string "luna-" login))
         (user (unique-instance-account login passwd))
         (account (unique-instance-account service passwd))
         (group (unique-instance-account service groups))
         (gid (instance-id (third group))))
    (unless (and (= 7 (length user) (length account)) (= 4 (length group))
                 (member (seventh account) '("/usr/sbin/nologin" "/sbin/nologin") :test #'equal)
                 (= gid (instance-id (fourth account))) (equal login (fourth group))
                 (notany (lambda (row) (member service (split #\, (or (fourth row) "")) :test #'equal))
                         groups)
                 (= 1 (count gid passwd :key (lambda (row) (instance-id (fourth row))))))
      (fail "Expected a dedicated service account and private broker group"))
    (values (instance-id (third user)) (instance-id (third account)) gid)))

(defun check-instance-profiles (profiles)
  ;; READ-BROKER-CONFIG already checked schema, endpoints and trusted CA paths.
  (when (> (hash-table-count profiles) 128) (fail "Too many daemon profiles"))
  (loop for target being the hash-values of profiles
        for user = (getv target "username") for ca = (getv target "ca") do
          (unless (and (<= (length user) 128) (every (lambda (c) (char<= #\Space c #\~)) user))
            (fail "Invalid daemon username"))
          (when ca
            (when (or (> (length ca) 4096)
                      (some (lambda (dir) (uiop:string-prefix-p dir ca))
                            '("/tmp/" "/var/tmp/" "/root/" "/home/" "/run/user/")))
              (fail "CA path unavailable in service"))
            (loop for end = (position #\/ ca :start 1) then (position #\/ ca :start (1+ end))
                  for stat = (sb-posix:lstat (subseq ca 0 end))
                  unless (and (zerop (sb-posix:stat-uid stat))
                              (logtest (if end #o001 #o004) (sb-posix:stat-mode stat)))
                    do (fail "Service CA must be root-owned and publicly readable")
                  while end))))

(defun broker-role-reserved-p (login)
  ;; Any one of these can survive removal of the other provisioning records.
  (or (instance-lstat (instance-config-path login))
      (instance-lstat (enrollment-path login))
      (instance-lstat (instance-marker-path login))
      (instance-lstat (format nil "/etc/luna-broker/locks/~A" login))))

(defun broker-instance (login &key preflight)
  (unless (instance-login-p login) (fail "Expected a local login"))
  (check-instance-directories)
  (when (or (broker-role-reserved-p (concatenate 'string "luna-" login))
            (and (uiop:string-prefix-p "luna-" login)
                 (instance-login-p (subseq login 5))
                 (broker-role-reserved-p (subseq login 5))))
    (fail "Conflicting client and service roles"))
  (multiple-value-bind (uid service-uid gid)
      (instance-ids login (instance-account-rows "/etc/passwd") (instance-account-rows "/etc/group"))
    (let ((file (instance-config-path login)) (marker (instance-marker-path login)))
      (unless (and preflight (not (instance-lstat marker)))
        (check-instance-entry (enrollment-path login) #'sb-posix:s-isreg 0 0 #o644)
        (check-instance-entry marker #'sb-posix:s-isreg 0 0 #o644 33)
        (unless (equal (format nil "~D ~D ~D~%" uid service-uid gid)
                       (uiop:read-file-string marker :external-format :latin-1))
          (fail "Broker account identity changed")))
      (check-instance-entry file #'sb-posix:s-isreg 0 gid #o640 (* 256 1024))
      (multiple-value-bind (client path profiles) (read-broker-config file)
        (unless (and (eql uid client) (equal path (format nil "/run/luna-~A/broker.sock" login)))
          (fail "Configuration does not match broker instance"))
        (unless (eq preflight :foreground) (check-instance-profiles profiles))
        (make-broker-instance :login login :uid uid :service-uid service-uid :gid gid
                              :path path :profiles profiles)))))

(defun instance-config-login (file)
  (when (and (uiop:string-prefix-p "/etc/luna-broker/" file) (uiop:string-suffix-p file ".json")
             (> (length file) (length "/etc/luna-broker/.json")))
    (let ((login (subseq file (length "/etc/luna-broker/") (- (length file) 5))))
      (when (instance-login-p login) login))))

(defun call-with-daemon-instance (file function)
  (let ((instance (broker-instance (instance-config-login file))))
    (check-broker-uid (instance-uid instance))
    (unless (and (= (instance-service-uid instance) (sb-posix:geteuid))
                 (= (instance-gid instance) (sb-posix:getegid) (sb-posix:getgid)))
      (fail "Wrong service identity"))
    (funcall function instance)))

(defun check-instance-socket (instance kind)
  (check-instance-root "/run")
  (let ((uid (instance-service-uid instance)) (gid (instance-gid instance)))
    (check-instance-entry (format nil "/run/luna-~A" (instance-login instance))
                          #'sb-posix:s-isdir uid gid #o750)
    (ecase kind
      (:control (check-instance-entry (instance-control-path instance) #'sb-posix:s-issock uid gid #o600))
      (:data (check-instance-entry (instance-path instance) #'sb-posix:s-issock uid gid #o660)))))

(defun call-with-instance-control (instance function)
  (check-instance-socket instance :control)
  (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (unwind-protect
         (progn
           (broker-close-on-exec socket)
           ;; A full Unix socket backlog must not block fleet administration.
           (setf (sb-bsd-sockets:non-blocking-mode socket) t)
           (sb-bsd-sockets:socket-connect socket (instance-control-path instance))
           (unless (= (instance-service-uid instance) (broker-peer-uid socket))
             (fail "Unexpected control peer"))
           (funcall function socket))
      (sb-bsd-sockets:socket-close socket))))

(sb-alien:define-alien-routine ("flock" broker-flock) sb-alien:int
  (fd sb-alien:int) (operation sb-alien:int))

(defun call-with-foreground-lock (config function)
  (let ((fd (sb-posix:open config (logior sb-posix:o-rdonly sb-posix:o-nofollow
                                          sb-posix:o-nonblock #o2000000)))) ; O_CLOEXEC
    (unwind-protect
         (progn
           (unless (zerop (broker-flock fd 5)) ; LOCK_SH | LOCK_NB
             (fail "Broker mode transition in progress"))
           (let ((current (sb-posix:lstat config)) (locked (sb-posix:fstat fd)))
             (unless (and (sb-posix:s-isreg (sb-posix:stat-mode locked))
                          (= (sb-posix:stat-dev current) (sb-posix:stat-dev locked))
                          (= (sb-posix:stat-ino current) (sb-posix:stat-ino locked)))
               (fail "Broker configuration changed")))
           (funcall function))
      (sb-posix:close fd))))

(defun call-with-foreground-guard (file path function)
  ;; Cover alternate config files and alternate socket names in the same
  ;; runtime tree. The installer takes an exclusive flock on this same inode.
  (let* ((prefix "/run/luna-")
         (runtime (when (uiop:string-prefix-p prefix path)
                    (subseq path (length prefix) (position #\/ path :start (length prefix)))))
         (config (instance-config-login file))
         (login (if (instance-login-p runtime) runtime config)))
    (if login
        (progn
          (when (and config (not (equal login config))) (fail "Broker instance mismatch"))
          (check-instance-directories)
          (let ((lock (format nil "/etc/luna-broker/locks/~A" login)))
            (flet ((start ()
                     (when (or (instance-lstat (instance-marker-path login))
                               (instance-lstat (enrollment-path login)))
                       (fail "Broker instance is reserved for systemd"))
                     (funcall function)))
              ;; Never fall back to an unlocked start. Legacy installations
              ;; must acquire their permanent lock via --adopt first.
              (check-instance-entry lock #'sb-posix:s-isreg (sb-posix:geteuid) 0 #o400)
              (call-with-foreground-lock lock #'start))))
        (funcall function))))

(defun scan-instance-directory (path function)
  ;; DIRECTORY can follow symlinks and omit dangling ones. Inspect each raw
  ;; entry, including hidden names. An incomplete scan invalidates coverage.
  (let ((dir (sb-posix:opendir path)))
    (unwind-protect
         (loop for count from 1 for entry = (sb-posix:readdir dir)
               until (sb-alien:null-alien entry) do
                 (when (> count 4098) (fail "Broker inventory too large"))
                 (let ((name (sb-posix:dirent-name entry)))
                   (unless (member name '("." "..") :test #'equal) (funcall function name))))
      (sb-posix:closedir dir))))

(defun instance-inventory ()
  "Return valid logins, scan errors, foreground count and invalid known logins."
  (let ((logins (obj)) (errors 0) (foreground 0) managed invalid)
    (handler-case (check-instance-directories)
      (error () (return-from instance-inventory (values nil 1 0))))
    (flet ((record-name (login kind)
             (if (instance-login-p login)
                 (setf (gethash login logins) kind)
                 (incf errors))))
      (handler-case
          (scan-instance-directory
           "/etc/luna-broker"
           (lambda (name)
             (when (uiop:string-suffix-p name ".json")
               (record-name (subseq name 0 (- (length name) 5)) :config))))
        (error () (incf errors)))
      (dolist (path '("/etc/luna-broker/systemd" "/etc/luna-broker/enrolled"))
        (handler-case
            (when (instance-lstat path)
              (scan-instance-directory path (lambda (name) (record-name name :marker))))
          (error () (incf errors)))))
    (maphash
     (lambda (login kind)
       (handler-case
           (if (or (eq kind :marker) (instance-lstat (instance-marker-path login))
                   (instance-lstat (enrollment-path login)))
               (progn (broker-instance login) (push login managed))
               (let ((stat (sb-posix:lstat (instance-config-path login))))
                 (check-instance-entry (instance-config-path login) #'sb-posix:s-isreg 0
                                       (sb-posix:stat-gid stat) #o640)
                 ;; A contradictory listener counts as a coverage error. Never
                 ;; discover a target from /run, or connect to it on that basis.
                 (when (instance-lstat (format nil "/run/luna-~A/control.sock" login))
                   (fail "Unmanaged control listener"))
                 (incf foreground)))
         (error () (push login invalid))))
     logins)
    (values (sort managed #'string<) errors foreground (sort invalid #'string<))))
