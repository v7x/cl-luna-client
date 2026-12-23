(in-package #:luna)

(defvar *diagnostic-level* nil)
(defvar *diagnostic-system-log* #p"/var/log/luna/luna2-cli.log")

;; Inspect the opened descriptor, not a potentially stale pathname. Never wait
;; for a writer on a FIFO. Failure of optional diagnostics is nonfatal.
(defmacro with-diagnostic-file ((fd stat path flags) &body forms)
  `(ignore-errors
     (let ((,fd (sb-posix:open ,path (logior sb-posix:o-nonblock sb-posix:o-nofollow
                                             ,flags) #o600)))
       (unwind-protect
            (let ((,stat (sb-posix:fstat ,fd)))
              (when (sb-posix:s-isreg (sb-posix:stat-mode ,stat)) ,@forms))
         (sb-posix:close ,fd)))))

(defun diagnostic-append (file line &optional personal)
  (with-diagnostic-file (fd stat file (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-append))
    (when personal
      (unless (and (= (sb-posix:geteuid) (sb-posix:stat-uid stat))
                   (= 1 (sb-posix:stat-nlink stat)))
        (return-from diagnostic-append nil))
      (sb-posix:fchmod fd #o600))
    (let ((bytes (sb-ext:string-to-octets line :external-format :utf-8)))
      (sb-sys:with-pinned-objects (bytes)
        (= (length bytes) (sb-posix:write fd (sb-sys:vector-sap bytes) (length bytes)))))))

(defun diagnostic-log (level message)
  (multiple-value-bind (sec min hour day month year) (get-decoded-time)
    (let ((line (format nil "[~A]:[~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D] - ~A~%"
                        level year month day hour min sec message)))
      (when (eq *diagnostic-level* :debug) (write-string line))
      (or (diagnostic-append *diagnostic-system-log* line)
          (ignore-errors
            (let* ((directory (personal-directory))
                   (file (merge-pathnames "luna2-cli.log" directory)))
              (ensure-directories-exist file :mode #o700)
              (let ((stat (sb-posix:lstat directory)))
                (when (and (sb-posix:s-isdir (sb-posix:stat-mode stat))
                           (= (sb-posix:stat-uid stat) (sb-posix:geteuid))
                           (zerop (logand #o022 (sb-posix:stat-mode stat))))
                  (diagnostic-append file line t)))))))))

(defun log-invocation (inv)
  ;; A hand-built invocation can contain arbitrary strings even in its path.
  (setf *diagnostic-level* (if (option-p inv "verbose") :debug :info))
  (let ((operation (find-operation (invocation-path inv))))
    (diagnostic-log :info
                    (if operation
                        (format nil "Command Supplied => luna ~A" (join " " (operation-path operation)))
                        "Unrecognized Luna command"))))

(defun log-request (request)
  ;; Paths, query strings, credentials and request bodies are never logged.
  (when (eq *diagnostic-level* :debug)
    (diagnostic-log :debug
                    (case (request-method request)
                      (:get "HTTP GET") (:post "HTTP POST") (otherwise "HTTP request")))))
