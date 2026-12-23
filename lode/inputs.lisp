(in-package #:luna-lode)

(define-condition input-required (luna:usage-error) ())

(defun input-kind (path key)
  (cond ((and (equal (first path) "user") (equal key "password")) :prompt)
        ((or (equal key "password")
             (and (equal (first path) "switch") (member key '("read" "rw") :test #'equal)))
         :secret)
        ((and (equal (first path) "control") (equal key "file")) :upload)
        ((and (equal (first path) "redfishsetup")
              (member (second path) '("addaccount" "changeaccount") :test #'equal)
              (equal key "comment")) :account-comment)
        ((or (equal key "mount") (member key luna::*doc-editor-keys* :test #'equal)) :document)))

(defun input-name (path key)
  (format nil "~{~A.~}~A" path key))

(defun require-input (name)
  (error 'input-required :message (format nil "Configure an approved local input for ~A." name)))

(defun approved-input (profile name value)
  ;; References are scoped to one profile, operation and argument. A login
  ;; file, for instance, can never be selected as a Redfish upload.
  (let* ((reference (cond ((or (eq value t) (equal value "@input")) name)
                          ((and (stringp value) (> (length value) 1) (char= #\@ (char value 0)))
                           (concatenate 'string name "." (subseq value 1)))))
         (file (and reference (cdr (assoc reference (profile-inputs profile) :test #'equal)))))
    (or file (require-input name))))

(defun input-bytes (file name)
  (handler-case
      (let ((fd (sb-posix:open file (logior sb-posix:o-rdonly sb-posix:o-nonblock sb-posix:o-nofollow))))
        (unwind-protect
             (let* ((stat (sb-posix:fstat fd)) (size (sb-posix:stat-size stat)))
               (unless (and (sb-posix:s-isreg (sb-posix:stat-mode stat)) (<= 0 size (* 16 1024 1024)))
                 (require-input name))
               (let ((bytes (make-array size :element-type '(unsigned-byte 8)))
                     (stream (sb-sys:make-fd-stream fd :input t :element-type '(unsigned-byte 8))))
                 (setf fd nil)
                 (with-open-stream (in stream)
                   (unless (and (= size (read-sequence bytes in)) (null (read-byte in nil)))
                     (require-input name)))
                 bytes))
          (when fd (sb-posix:close fd))))
    (error () (require-input name))))

(defun input-text (file name &key single-line)
  (let ((text (handler-case (sb-ext:octets-to-string (input-bytes file name) :external-format :utf-8)
                (error () (require-input name)))))
    (if single-line
        (let ((line (string-right-trim '(#\Return #\Newline) text)))
          (unless (and (plusp (length line)) (every #'graphic-char-p line)) (require-input name))
          line)
        text)))

(defun call-with-inputs (profile invocation function)
  "Resolve only approved references. Never pass model strings to CLI file or editor lookup."
  (let* ((path (luna:invocation-path invocation)) (args (luna:invocation-args invocation))
         (documents (luna:obj)) password
         (luna::*document-input*
           (lambda (key value)
             (let ((entry (luna:getv documents key)) (name (input-name path key)))
               (unless (and entry (equal value (car entry))) (require-input name))
               (input-bytes (cdr entry) name))))
         (luna::*user-password-prompt*
           (lambda (prompt) (declare (ignore prompt))
             (or password (require-input (input-name path "password"))))))
    (dolist (key (luna:keys args))
      (let ((kind (input-kind path key)) (value (luna:getv args key)))
        (when (and kind (not (member value '(nil :false))))
          (let* ((name (input-name path key)) (file (approved-input profile name value)))
            (setf (gethash key args)
                  (ecase kind
                    (:prompt (setf password (input-text file name :single-line t)) t)
                    (:secret (input-text file name :single-line t))
                    (:upload (make-string-input-stream (input-text file name)))
                    (:account-comment (luna::doc-encode key (input-bytes file name)))
                    (:document
                     (let ((ref (if (eq t value) "@input" value)))
                       (setf (gethash key documents) (cons ref file))
                       ref))))))))
    (funcall function invocation)))
