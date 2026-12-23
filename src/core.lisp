(in-package #:luna)

(define-condition luna-error (error)
  ((message :initarg :message :reader error-message)
   (status :initarg :status :initform nil :reader error-status))
  (:report (lambda (c stream) (write-string (error-message c) stream))))

(define-condition usage-error (luna-error) ())
(define-condition daemon-error (luna-error) ())
(define-condition transport-error (luna-error) ())

(define-condition policy-denial (luna-error)
  ((path :initarg :path :reader policy-denial-path)
   (required-class :initarg :required-class :reader policy-denial-required-class)
   (ceiling :initarg :ceiling :reader policy-denial-ceiling)))

(defconstant +default-policy+ :write)

(defun policy-rank (level)
  (ecase level (:read 0) (:write 1) (:admin 2)))

(defun validate-policy (level)
  (unless (member level '(:read :write :admin))
    (usage-error "Invalid policy: choose read, write or admin"))
  level)

(defun narrow-policy (ceiling requested)
  (validate-policy ceiling)
  (cond ((null requested) ceiling)
        ((< (policy-rank (validate-policy requested)) (policy-rank ceiling)) requested)
        (t ceiling)))

(defvar *operation-path* nil
  "Canonical name of the operation being executed, for safe diagnostics.")

(defun fail (fmt &rest args)
  (error 'luna-error :message (apply #'format nil fmt args)))

(defun usage-error (fmt &rest args)
  (error 'usage-error :message (apply #'format nil fmt args)))

(defun warn-user (fmt &rest args)
  (format *error-output* "~?~%" fmt args))

(defun obj (&rest pairs)
  "Build an object. NIL is absent, :NULL and :FALSE are wire values."
  (let ((object (make-hash-table :test 'equal)))
    (loop for (key value) on pairs by #'cddr
          when value do (setf (gethash key object) value))
    object))

(defun getv (object &rest keys)
  (dolist (key keys object)
    (setf object (cond ((hash-table-p object) (gethash key object))
                       ((and (vectorp object) (typep key '(integer 0)) (< key (length object)))
                        (aref object key))))))

(defun keys (object)
  (when (hash-table-p object) (loop for k being the hash-keys of object collect k)))

(defun copy-object (object &rest excluded-keys)
  (let ((copy (obj)))
    (dolist (key (keys object) copy)
      (unless (member key excluded-keys :test #'equal)
        (setf (gethash key copy) (gethash key object))))))

(defun items (sequence)
  (unless (eq sequence :null) (coerce sequence 'list)))

(defun truth (value)
  (not (or (member value '(nil :false :null))
           (and (numberp value) (zerop value))
           (and (vectorp value) (zerop (length value)))
           (and (hash-table-p value) (zerop (hash-table-count value))))))

(defun text (value)
  (case value
    ((nil :null) "None") (:false "False") ((t :true) "True")
    (otherwise (princ-to-string value))))

(defun split (delimiter string)
  (uiop:split-string string :separator (list delimiter)))

(defun join (separator strings)
  (with-output-to-string (s)
    (loop for (string . rest) on strings do (write-string string s)
          when rest do (write-string separator s))))

(defun path (&rest segments)
  "Assemble a daemon route from individual components, never a caller-supplied subpath."
  (let ((parts (mapcar #'text (remove nil segments))))
    (dolist (part parts)
      (when (or (member part '("" "." "..") :test #'equal)
                (find-if (lambda (char)
                           (or (find char "/\\") (< (char-code char) 32) (= (char-code char) 127)))
                         part))
        (usage-error "Invalid Luna route component")))
    (concatenate 'string "/" (join "/" parts))))

(defstruct (invocation (:print-object print-invocation)) path args)

(defun print-invocation (invocation stream)
  (print-unreadable-object (invocation stream :type t)))
(defun arg (inv key &optional default)
  (or (getv (invocation-args inv) key) default))
(defun option-p (inv key) (truth (arg inv key)))

(defstruct result data (view :json) title fields rows message dividers)
(defun message-result (string) (make-result :view :message :message string))

(defstruct (request (:print-object print-request)) method path body query (timeout 20) headers)
(defstruct (response (:print-object print-response)) status body headers)

(defun print-request (request stream)
  (print-unreadable-object (request stream :type t)))

(defun print-response (response stream)
  (print-unreadable-object (response stream :type t)
    (when (typep (response-status response) '(integer 100 599))
      (format stream "HTTP ~D" (response-status response)))))

(defclass client ()
  ((transport :initarg :transport :reader client-transport)
   (sleep-function :initarg :sleep-function :reader client-sleep-function)
   (progress :initarg :progress :reader client-progress)
   (policy :initarg :policy :reader client-policy :initform +default-policy+)))

(defmethod initialize-instance :after ((client client) &key)
  (validate-policy (client-policy client)))

(defun make-client (&key transport (sleep-function #'sleep) progress (policy +default-policy+))
  "Construct a client with a transport, optional progress callback and policy ceiling."
  (make-instance 'client :transport transport :sleep-function sleep-function
                         :progress progress :policy policy))

(defvar *operation-deadline* nil
  "Optional internal real time cutoff for starting another request or poll delay.")

(defun check-operation-deadline (&optional (delay 0))
  (when (and *operation-deadline*
             (>= (+ (get-internal-real-time) (* delay internal-time-units-per-second))
                 *operation-deadline*))
    (error 'transport-error :message "Operation deadline reached")))

(defun pause (client seconds)
  (check-operation-deadline seconds)
  (funcall (client-sleep-function client) seconds))

(defun progress (client fmt &rest args)
  (when (client-progress client)
    (funcall (client-progress client) (apply #'format nil fmt args))))

(defgeneric send-request (transport request)
  (:documentation "Send REQUEST and return a RESPONSE, without printing or exiting.")
  (:method ((function function) request) (funcall function request)))

(defun response-message (response)
  ;; Do not interpret daemon replies, even successful ones, as diagnostic text.
  (let ((status (response-status response)))
    (if (typep status '(integer 100 599))
        (format nil "HTTP ~D" status)
        "Invalid Luna daemon response")))

(defun request (client method path &key body query (timeout 20))
  "Trusted transport primitive. Preserve non-500 statuses; no operation policy is applied."
  (check-operation-deadline)
  (let ((request (make-request :method method :path path :query query :body body
                               :headers (obj) :timeout timeout)))
    (when (fboundp 'log-request) (log-request request))
    (let ((response (if *operation-path*
                        (handler-case (send-request (client-transport client) request)
                          (luna-error (e) (error e))
                          (error () (error 'transport-error :message "Luna transport failed")))
                        (send-request (client-transport client) request))))
      (unless (and (response-p response) (typep (response-status response) '(integer 100 599)))
        (error 'transport-error :message "Invalid Luna daemon response"))
      (when (= 500 (response-status response))
        (error 'daemon-error :status 500 :message (response-message response)))
      response)))

(defun api (client method path &key body query (timeout 20))
  "Return decoded data and the response as a secondary value. Signal on non-2xx."
  (let ((response (request client method path :body body :query query :timeout timeout)))
    (unless (<= 200 (response-status response) 299)
      (error 'daemon-error :status (response-status response)
                           :message (text (response-message response))))
    (values (response-body response) response)))

(defvar *handlers* (make-hash-table :test 'equal))
(defun register-handler (family function)
  (setf (gethash family *handlers*) function))

(defun authorize-operation (path ceiling)
  (validate-policy ceiling)
  (let ((operation (find-operation path)))
    (unless operation (usage-error "Unknown or incomplete Luna operation"))
    (let ((required (operation-class operation)))
      (when (> (policy-rank required) (policy-rank ceiling))
        (let ((canonical (operation-path operation)))
          (error 'policy-denial :path canonical :required-class required :ceiling ceiling
                 :message (format nil "Operation ~{~A~^ ~} requires ~A policy (ceiling: ~A)"
                                  canonical (string-downcase required) (string-downcase ceiling))))))
    operation))

(defun execute (client inv &key policy)
  "Authorize and dispatch a named operation. POLICY may only narrow CLIENT's ceiling."
  (unless (invocation-p inv) (usage-error "Expected a Luna invocation"))
  (let* ((operation (authorize-operation (invocation-path inv)
                                        (narrow-policy (if client (client-policy client) +default-policy+)
                                                       policy)))
         (*operation-path* (operation-path operation))
         (handler (gethash (first *operation-path*) *handlers*)))
    (unless handler (usage-error "Unknown Luna operation"))
    (unless (or (null (invocation-args inv)) (hash-table-p (invocation-args inv)))
      (usage-error "Expected an object of Luna operation arguments"))
    (let* ((canonical (make-invocation :path *operation-path* :args (invocation-args inv)))
           (result (handler-case (safe-result-copy (funcall handler client canonical))
                     (luna-error (e) (error e))
                     (error () (fail "Operation ~{~A~^ ~} failed" *operation-path*)))))
      (when (and (option-p canonical "raw") (result-data result))
        (setf (result-view result) :json))
      result)))
