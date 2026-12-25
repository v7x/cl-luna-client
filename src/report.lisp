(in-package #:luna)

;; Signalled for missing or invalid operator-approved local inputs.
(define-condition input-required (usage-error) ())

(defun operation-name (operation)
  (format nil "~{~A~^ ~}" (rest (operation-path operation))))

(defun operation-info (op)
  (obj "operation" (operation-name op) "class" (string-downcase (operation-class op))))

(defun result-value (result)
  ;; Prefer Luna's sanitized data over terminal formatting. A few views
  ;; contain only a message, table or a tree of sections.
  (labels ((json (value)
             (typecase value
               (null :null)
               (result (result-value value))
               (list (map 'vector #'json value))
               (otherwise value))))
    (let ((data (result-data result)))
      (obj "data" (and data (json data)) "message" (result-message result)
           "fields" (when (and (not data) (result-fields result)) (json (result-fields result)))
           "rows" (when (and (not data) (result-rows result)) (json (result-rows result)))))))

(defun operation-report (op thunk &key profile (seconds 600))
  "Encode an authorized operation's sanitized result and typed job events as JSON."
  (let* ((info (operation-info op)) (rows nil) (failed nil) (succeeded nil)
         (*operation-deadline* (+ (get-internal-real-time) (* seconds internal-time-units-per-second)))
         (*diagnostic-level* nil)
         (*standard-input* (make-string-input-stream "")) (*error-output* (make-broadcast-stream))
         (*job-observer*
           (lambda (event &optional value status)
             (ecase event
               (:poll (when value (setf (gethash "request_id" info) value)))
               (:failed (setf failed t))
               (:row (push (obj "node" value "status" status) rows)
                     (cond ((equal status "FAILED") (setf failed t))
                           ((not (equal status "SKIPPED")) (setf succeeded t))))))))
    (setf (gethash "profile" info) profile)
    (labels ((report (status &optional detail)
               (setf (gethash "status" info) status)
               (when detail (setf (gethash "detail" info) detail))
               (when rows (setf (gethash "outcomes" info) (coerce (reverse rows) 'vector)))
               (encode-json info)))
      (handler-case
          (let* ((result (funcall thunk))
                 (status (cond ((and failed succeeded) "partial") (failed "failed") (t "ok"))))
            (handler-case
                (progn (setf (gethash "result" info) (result-value result)) (report status))
              (error ()
                (remhash "result" info)
                (report status "Could not render the result. Do not repeat a mutation."))))
        (input-required (e) (report "input-required" (error-message e)))
        (policy-denial () (report "denied"))
        (invalid-luna-password (e) (report "invalid" (error-message e)))
        (usage-error () (report (if succeeded "partial" "invalid")
                                "Check the operation signature with help=true."))
        (daemon-error (e)
          (let ((code (error-status e)))
            (when (typep code '(integer 100 599)) (setf (gethash "http" info) code))
            (report (cond (succeeded "partial") ((member code '(401 403)) "denied") (t "failed")))))
        (error () (report (cond (succeeded "partial") (failed "failed") (t "unknown"))
                          "Check the target and operation state before retrying."))))))
