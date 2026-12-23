(in-package #:luna-lode)

(defun operation-name (operation)
  (format nil "~{~A~^ ~}" (rest (luna:operation-path operation))))

(defun family-operations (family)
  (loop for op in (luna:operations)
        when (equal family (first (luna:operation-path op))) collect op))

(defun family-description (family)
  (let ((operations (family-operations family)))
    (with-output-to-string (out)
      (format out "Luna ~A." family)
      (dolist (class '(:read :write :admin))
        (let ((names (loop for op in operations when (eq class (luna:operation-class op))
                             collect (operation-name op))))
          (when names (format out " ~:(~A~): ~{~A~^, ~}." class names)))))))

(defun operation-info (op)
  (luna:obj "operation" (operation-name op) "class" (string-downcase (luna:operation-class op))))

(defun family-help (family)
  (let ((default (luna:find-operation (list family))))
    (luna:obj "family" family "default" (when default (operation-name default))
              "operations" (map 'vector #'operation-info (family-operations family)))))

(defun argument-info (path action)
  (let* ((key (luna:getv action "dest")) (kind (input-kind path key)))
    (luna:obj "dest" key "required" (luna:getv action "required")
              "type" (cond ((eq kind :prompt) "boolean") (kind "string")
                           ((eql 0 (luna:getv action "nargs")) "boolean")
                           ((equal "int" (luna:getv action "type")) "integer")
                           ((equal "_AppendAction" (luna:getv action "action")) "string[]")
                           (t "string"))
              "choices" (luna:getv action "choices") "default" (luna:getv action "default")
              "help" (case kind
                       (:prompt "Use true for the operator-approved password.")
                       ((nil) (luna:getv action "help"))
                       (otherwise "Use @input or @label for an approved local input."))
              "input" (when kind (input-name path key)))))

(defun operation-help (op)
  (let* ((path (luna:operation-path op)) (info (operation-info op))
         (actions (remove-duplicates (luna:structured-arguments op) :from-end t
                                     :key (lambda (a) (luna:getv a "dest")) :test #'equal)))
    (setf (gethash "family" info) (first path)
          (gethash "arguments" info) (map 'vector (lambda (a) (argument-info path a)) actions))
    (when (member path '(("cluster" "change") ("network" "change")) :test #'equal)
      (setf (gethash "controllers" info) "Additional controller fields require discovery during execution."))
    (when (equal path '("access" "login")) (setf (gethash "input" info) "login"))
    info))

(defun resolve-operation (family name)
  (or (luna:find-operation (cons family (when name (uiop:split-string name :separator " "))))
      (luna::usage-error "Unknown or incomplete operation. Use help=true.")))

(defun result-value (result)
  ;; Prefer Luna's sanitized data over terminal formatting. A few views
  ;; contain only a message, table or a tree of sections.
  (labels ((json (value)
             (typecase value
               (null :null)
               (luna:result (result-value value))
               (list (map 'vector #'json value))
               (otherwise value))))
    (let ((data (luna:result-data result)))
      (luna:obj "data" (and data (json data)) "message" (luna:result-message result)
                "fields" (when (and (not data) (luna:result-fields result)) (json (luna:result-fields result)))
                "rows" (when (and (not data) (luna:result-rows result)) (json (luna:result-rows result)))))))

(defvar *target-function* 'call-with-target "Dynamically bind a mock client provider for tests.")
(defvar *operation-seconds* 600)

(defun invoke (op profile args)
  (let* ((path (luna:operation-path op))
         (dynamic (member path '(("cluster" "change") ("network" "change")) :test #'equal))
         (inv (if dynamic (luna:make-invocation :path path) (luna:structured-invocation op args))))
    (when (and (equal path '("access" "login")) (not (assoc "login" (profile-inputs profile) :test #'equal)))
      (require-input "login"))
    (funcall *target-function* profile inv
             (lambda (client)
               (when dynamic
                 (setf inv (luna:structured-invocation op args :controllers
                                                        (lambda () (luna:controller-names client)))))
               (call-with-inputs profile inv (lambda (ready) (luna:execute client ready)))))))

(defun run-operation (op profile args)
  ;; Capture only typed job events. Never surface arbitrary condition reports,
  ;; response text, prompts, terminal warnings or the invocation itself.
  (let* ((info (operation-info op)) (rows nil) (failed nil) (succeeded nil)
         (luna::*operation-deadline* (+ (get-internal-real-time)
                                      (* *operation-seconds* internal-time-units-per-second)))
         (luna::*diagnostic-level* nil)
         (*standard-input* (make-string-input-stream "")) (*error-output* (make-broadcast-stream))
         (luna::*job-observer*
           (lambda (event &optional value status)
             (ecase event
               (:poll (when value (setf (gethash "request_id" info) value)))
               (:failed (setf failed t))
               (:row (push (luna:obj "node" value "status" status) rows)
                     (cond ((equal status "FAILED") (setf failed t))
                           ((not (equal status "SKIPPED")) (setf succeeded t))))))))
    (setf (gethash "profile" info) (profile-name profile))
    (labels ((report (status &optional detail)
               (setf (gethash "status" info) status)
               (when detail (setf (gethash "detail" info) detail))
               (when rows (setf (gethash "outcomes" info) (coerce (reverse rows) 'vector)))
               (luna:encode-json info)))
      (handler-case
          (let* ((result (invoke op profile args))
                 (status (cond ((and failed succeeded) "partial") (failed "failed") (t "ok"))))
            (handler-case
                (progn (setf (gethash "result" info) (result-value result)) (report status))
              (error ()
                (remhash "result" info)
                (report status "Could not render the result. Do not repeat a mutation."))))
        (input-required (e) (report "input-required" (luna:error-message e)))
        (luna:policy-denial () (report "denied"))
        (luna:usage-error () (report (if succeeded "partial" "invalid")
                                     "Check the operation signature with help=true."))
        (luna:daemon-error (e)
          (let ((code (luna:error-status e)))
            (when (typep code '(integer 100 599)) (setf (gethash "http" info) code))
            (report (cond (succeeded "partial") ((member code '(401 403)) "denied") (t "failed")))))
        (error () (report (cond (succeeded "partial") (failed "failed") (t "unknown"))
                          "Check the target and operation state before retrying."))))))

(defun dispatch (family arguments)
  (handler-case
      (let ((name (luna:getv arguments "operation")) (help (luna:getv arguments "help"))
            (profile (luna:getv arguments "profile")) (args (gethash "args" arguments "{}")))
        (unless (and (or (member help '(nil t :false))
                         (and (find-package :autolith) (host :json-false-p help)))
                     (or (null name) (stringp name)) (stringp args)
                     (subsetp (luna:keys arguments) '("operation" "help" "profile" "args") :test #'equal))
          (luna::usage-error "Invalid Luna parameters"))
        (when (eq help t)
          (return-from dispatch
            (luna:encode-json (if name (operation-help (resolve-operation family name)) (family-help family)))))
        (let ((op (resolve-operation family name)) (target (find-profile profile)))
          (luna:authorize-operation (luna:operation-path op) (profile-policy target))
          (run-operation op target args)))
    (luna:policy-denial (e) (luna:encode-json (luna:obj "status" "denied" "detail" (luna:error-message e))))
    (luna:usage-error (e) (luna:encode-json (luna:obj "status" "invalid" "detail" (luna:error-message e))))
    (error () "{\"status\":\"unknown\",\"detail\":\"Check operation state before retrying.\"}")))

(defmacro define-family-tools ()
  `(progn
     ,@(loop for family in (remove-duplicates (mapcar (lambda (op) (first (luna:operation-path op)))
                                                    (luna:operations)) :test #'equal)
             collect
             `(autolith-asdf:defcommand ,(intern (string-upcase family) :luna-lode)
                (family-description ,family)
                ,(format nil "luna.~A help=true" family)
                :parameters ((operation :string "Subcommand path, e.g. list or dns list.")
                             (help :boolean "Show family operations or one signature offline.")
                             (profile :string "Required for execution. Use the named connection in Luna context.")
                             (args :string "JSON object string, default {}. Use help for local input references. Never send secrets or local paths."))
                (arguments) (dispatch ,family arguments)))))

(define-family-tools)
