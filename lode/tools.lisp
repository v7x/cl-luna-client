(in-package #:luna-lode)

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
  (ecase (profile-credential-source profile)
    (:ini
     (luna::operation-report op (lambda () (invoke op profile args))
                             :profile (profile-name profile) :seconds *operation-seconds*))
    (:broker
     ;; No target creation, input expansion, or discovery on this path.
     (let ((input (handler-case (luna::structured-input args)
                    (luna:usage-error () (luna::usage-error "Expected a JSON object.")))))
       (luna:encode-json (luna::broker-call (profile-socket profile) (profile-name profile)
                                           (luna:operation-path op) input))))))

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
    (luna:transport-error () (luna:encode-json (luna:obj "status" "failed" "detail" "Luna broker unavailable or invalid response.")))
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
                             (profile :string "Required. Use the named connection in Luna context. Broker profiles support approved read operations only.")
                             (args :string "JSON object string, default {}. Use help for local input references. Never send secrets or local paths."))
                (arguments) (dispatch ,family arguments)))))

(define-family-tools)
