(in-package #:luna)

;;; Linux ABI. Fail at build time rather than guessing socket options or layouts.
#-(and linux (or x86-64 arm64))
(error "luna-agent requires x86-64 or arm64 Linux")

(sb-alien:define-alien-type agent-ucred
    (sb-alien:struct ucred (pid sb-alien:int) (uid sb-alien:unsigned-int)
                           (gid sb-alien:unsigned-int)))
(sb-alien:define-alien-routine ("getsockopt" agent-getsockopt) sb-alien:int
  (fd sb-alien:int) (level sb-alien:int) (option sb-alien:int)
  (credentials (* agent-ucred)) (size (* sb-alien:unsigned-int)))

(defun agent-peer-uid (socket)
  ;; SO_PEERCRED reports the peer at connect time, independent of request data.
  (sb-alien:with-alien ((peer agent-ucred)
                        (size sb-alien:unsigned-int (sb-alien:alien-size agent-ucred :bytes)))
    (unless (and (zerop (agent-getsockopt (sb-bsd-sockets:socket-file-descriptor socket)
                                         1 17 ; SOL_SOCKET, SO_PEERCRED
                                         (sb-alien:addr peer) (sb-alien:addr size)))
                 (= size (sb-alien:alien-size agent-ucred :bytes)))
      (fail "Cannot verify socket peer"))
    (sb-alien:slot peer 'uid)))

(sb-alien:define-alien-routine ("prctl" agent-prctl) sb-alien:int
  (op sb-alien:int) (arg2 sb-alien:unsigned-long) (arg3 sb-alien:unsigned-long)
  (arg4 sb-alien:unsigned-long) (arg5 sb-alien:unsigned-long))
(sb-alien:define-alien-type agent-rlimit
    (sb-alien:struct rlimit (soft sb-alien:unsigned-long) (hard sb-alien:unsigned-long)))
(sb-alien:define-alien-routine ("setrlimit" agent-setrlimit) sb-alien:int
  (resource sb-alien:int) (limits (* agent-rlimit)))

(defun protect-agent-process ()
  (sb-ext:disable-debugger)
  (sb-posix:umask #o077)
  (sb-alien:with-alien ((limits agent-rlimit))
    (setf (sb-alien:slot limits 'soft) 0 (sb-alien:slot limits 'hard) 0)
    (unless (and (zerop (agent-setrlimit 4 (sb-alien:addr limits))) ; RLIMIT_CORE
                 (zerop (agent-prctl 4 0 0 0 0))) ; PR_SET_DUMPABLE
      (fail "Cannot disable core dumps"))))

(defun check-agent-uid (uid)
  (unless (and (typep uid '(integer 1 4294967294))
               (plusp (sb-posix:getuid)) (= (sb-posix:getuid) (sb-posix:geteuid))
               (/= uid (sb-posix:geteuid)))
    (fail "Run under an unprivileged account distinct from the configured user")))

(defun trusted-agent-path (path &key socket)
  "Validate every component before opening a config/CA file or binding a socket."
  (unless (and (stringp path) (uiop:string-prefix-p "/" path)
               (every (lambda (c) (char<= #\Space c #\~)) path)
               (not (find #\\ path)) (not (wild-pathname-p path))
               (not (intersection '("" "." "..") (rest (split #\/ path)) :test #'equal)))
    (fail "Expected a plain absolute path"))
  (let ((parent (position #\/ path :from-end t)))
    (loop for end = (position #\/ path :start 1) then (position #\/ path :start (1+ end))
          while end for dir = (subseq path 0 end)
          for stat = (sb-posix:lstat dir) for mode = (sb-posix:stat-mode stat) do
            (unless (and (sb-posix:s-isdir mode)
                         (member (sb-posix:stat-uid stat) (list 0 (sb-posix:geteuid)))
                         (or (zerop (logand #o022 mode))
                             ;; A protected child of root's sticky /tmp cannot be replaced.
                             (and (equal dir "/tmp") (zerop (sb-posix:stat-uid stat))
                                  (logtest sb-posix:s-isvtx mode))))
              (fail "Unsafe agent directory"))
            (when (and socket (= end parent))
              (unless (and (= (sb-posix:geteuid) (sb-posix:stat-uid stat))
                           (= (sb-posix:getegid) (sb-posix:stat-gid stat))
                           (= #o750 (logand mode #o777)))
                (fail "Use a service-owned socket directory with mode 0750"))))
    (if socket
        (unless (and (plusp parent) (< (length path) 108)) (fail "Invalid socket path"))
        (let* ((stat (sb-posix:lstat path)) (mode (sb-posix:stat-mode stat)))
          (unless (and (sb-posix:s-isreg mode) (zerop (logand #o022 mode))
                       (member (sb-posix:stat-uid stat) (list 0 (sb-posix:geteuid))))
            (fail "Unsafe agent file")))))
  path)

(defun call-with-agent-socket (path function)
  (trusted-agent-path path :socket t)
  (let ((listener (make-instance 'sb-bsd-sockets:local-socket :type :stream)) created)
    (unwind-protect
         (progn
           ;; bind refuses a pre-existing entry. Never unlink one to make room.
           (sb-bsd-sockets:socket-bind listener path)
           (setf created (sb-posix:lstat path))
           (sb-posix:chmod path #o660)
           (sb-bsd-sockets:socket-listen listener 8)
           (funcall function listener))
      (sb-bsd-sockets:socket-close listener)
      (let ((current (and created (ignore-errors (sb-posix:lstat path)))))
        (when (and current (sb-posix:s-issock (sb-posix:stat-mode current))
                   (= (sb-posix:stat-dev current) (sb-posix:stat-dev created))
                   (= (sb-posix:stat-ino current) (sb-posix:stat-ino created)))
          (sb-posix:unlink path))))))
