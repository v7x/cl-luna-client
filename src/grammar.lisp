(in-package #:luna)

(defparameter *policy-option*
  (obj "options" #("--policy") "dest" "policy" "action" "_StoreAction"
       "nargs" 1 "default" "==SUPPRESS==" "choices" #("read" "write" "admin")))

(defun cli-policy-keyword (word)
  (cdr (assoc word '(("read" . :read) ("write" . :write) ("admin" . :admin)) :test #'equal)))

(defun cli-effective-policy (client requested)
  (if client
      (narrow-policy (client-policy client) requested)
      (or requested +default-policy+)))

;; Load once into the image. The executable does not need the source tree.
;; The policy switch belongs to Luna, not the upstream grammar export.
(defparameter *grammar*
  (let* ((grammar (decode-json (uiop:read-file-string
                                (asdf:system-relative-pathname :cl-luna-client "data/grammar.json")
                                :external-format :utf-8)))
         (usage (getv grammar "usage"))
         (usage-end (position #\Newline usage))
         (policy-usage (concatenate 'string (subseq usage 0 usage-end)
                                    " [--policy {read,write,admin}]" (subseq usage usage-end))))
    (setf (gethash "actions" grammar) (concatenate 'vector (getv grammar "actions") (vector *policy-option*))
          (gethash "usage" grammar) policy-usage
          (gethash "help" grammar) (format nil "~A~A~%  --policy {read,write,admin}~%                        Operation ceiling (default: write; cannot raise a supplied client's ceiling)."
                                           policy-usage (subseq (getv grammar "help") (length usage))))
    grammar))

(defun grammar-controller-scope-p (node)
  (member (getv node "prog") '("luna network change" "luna cluster change") :test #'equal))

(defun grammar-actions (node &optional controllers)
  "Return actions in declaration order. Resolve dynamic names only for relevant commands."
  (let ((actions (items (getv node "actions")))
        (network (equal (getv node "prog") "luna network change")))
    (if (and controllers (grammar-controller-scope-p node))
        (let* ((names (items (if (functionp controllers) (funcall controllers) controllers)))
               (dynamic
                 (loop for name in (remove-duplicates names :test #'equal)
                       for option = (concatenate 'string "--" name)
                       unless (some (lambda (a) (find option (getv a "options") :test #'equal)) actions)
                         collect (obj "options" (vector option) "dest" (substitute #\_ #\- name)
                                      "controller" name "nargs" 1 "action" "_StoreAction"
                                      "metavar" "<IP Address>" "help"
                                      (format nil (if network "Changing the IP address for Controller ~A"
                                                      "Controller ~A IP address") name)))))
          (append (subseq actions 0 2) dynamic (cddr actions)))
        actions)))

(defun grammar-controller-usage (node dynamic)
  ;; Both usage strings contain bracketed options, with a final NAME for network.
  ;; Network's --clear metavar contains nested brackets.
  (let* ((usage (getv node "usage"))
         (indent (position #\[ usage))
         (network (equal (getv node "prog") "luna network change"))
         (offset (if network 1 2))
         (parts (loop for start = indent then (position #\[ usage :start end)
                      while start for end = (1+ (position #\] usage :start start))
                      when (and (< end (length usage)) (char= #\] (char usage end))) do (incf end)
                      collect (subseq usage start end)))
         (new (loop for a in dynamic collect (format nil "[~A <IP Address>]" (getv a "options" 0)))))
    (with-output-to-string (s)
      (write-string usage s :end (1- indent))
      (loop with column = (1- indent)
            for part in (append (subseq parts 0 offset) new (nthcdr offset parts))
            do (if (> (+ column 1 (length part)) 78)
                   (progn (format s "~%~vT" indent) (setf column indent))
                   (progn (write-char #\Space s) (incf column)))
               (write-string part s)
               (incf column (length part)))
      (when network (format s "~%~vTname" indent)))))

(defun grammar-help (node actions &optional usage-only)
  (let ((dynamic (remove-if-not (lambda (a) (getv a "controller")) actions)))
    (if (null dynamic)
        (getv node (if usage-only "usage" "help"))
        (let* ((usage (grammar-controller-usage node dynamic))
               (help (getv node "help"))
               (mark (or (search "  -cn," help) (search "  -N," help))))
          (if usage-only usage
              (with-output-to-string (s)
                (write-string usage s)
                (write-string help s :start (length (getv node "usage")) :end mark)
                (dolist (a dynamic)
                  (let ((label (format nil "  ~A <IP Address>" (getv a "options" 0))))
                    (format s "~A~:[~;~%~]~24T~A~%" label (> (length label) 22) (getv a "help"))))
                (write-string help s :start mark)))))))

(defun grammar-error (node format &rest args)
  ;; Usage and labels in diagnostics come from the static grammar, never argv
  ;; or daemon-supplied controller names.
  (usage-error "~A~%~A: error: ~?" (getv node "usage") (getv node "prog") format args))

(defun grammar-label (a)
  (if (plusp (length (getv a "options")))
      (join "/" (items (getv a "options")))
      (or (getv a "metavar") (getv a "dest"))))

(defun grammar-diagnostic-label (action)
  (if (getv action "controller") "controller option" (grammar-label action)))

(defun grammar-option-p (word)
  ;; '-' and negative numbers can be values without an explicit '--'.
  (and (> (length word) 1) (char= #\- (char word 0))
       (not (or (digit-char-p (char word 1))
                (and (> (length word) 2) (char= #\. (char word 1)) (digit-char-p (char word 2)))
                (find #\Space word)))))

(defun grammar-resolve (word node actions)
  "Return the action, explicit value (including empty strings), and whether short options can stack."
  (let* ((eq (position #\= word)) (prefix (subseq word 0 eq))
         (explicit (when eq (subseq word (1+ eq))))
         (short (unless (char= (char word 1) #\-) (subseq word 0 2)))
         (matches nil))
    (dolist (action actions)
      (loop for name across (getv action "options") do
        (when (equal prefix name) (return-from grammar-resolve (values action explicit nil)))
        (when (or (equal name short) (uiop:string-prefix-p prefix name))
          (push (cons name action) matches))))
    (when (cdr matches)
      (grammar-error node "ambiguous option"))
    (when matches
      (if (equal short (caar matches))
          (values (cdar matches) (subseq word 2) t)
          (values (cdar matches) explicit nil)))))

(defun grammar-value (word action node)
  (let ((type (getv action "type")) (choices (getv action "choices")))
    (when (and choices (not (find word choices :test #'equal)))
      (grammar-error node "argument ~A: invalid choice (choose from ~A)"
                     (grammar-diagnostic-label action) (join ", " (items choices))))
    (if (equal type "int")
        (handler-case (parse-integer word)
          (parse-error ()
            (grammar-error node "argument ~A: invalid int value" (grammar-diagnostic-label action))))
        word)))

(defun grammar-check-file (word action node)
  (unless (or (equal word "-")
              (ignore-errors (with-open-file (s word :direction :input) (open-stream-p s))))
    (grammar-error node "argument ~A: can't open input file" (grammar-diagnostic-label action))))

(defun grammar-defaults (args actions)
  ;; Each subparser creates a new namespace. Its defaults overwrite parent
  ;; values, but actions sharing one dest in this scope use the first default.
  (loop with initialized = nil
        for a in actions for dest = (getv a "dest") for default = (getv a "default")
        unless (or (equal default "==SUPPRESS==") (member dest initialized :test #'equal))
          do (push dest initialized)
             (if default (setf (gethash dest args) default) (remhash dest args))))

(defun parse-cli (argv &key controllers check-operation (validate-files t))
  "Parse ARGV (excluding program name). Return invocation or help/version, and requested policy.
With CHECK-OPERATION, call it on the path and policy before controller discovery or file
validation. A false return indicates an incomplete, non-executable prefix.
Use RUN-CLI for enforcement, or pass the requested policy to EXECUTE when dispatching."
  (let ((words (items argv)) (args (obj)) path extras-p files requested-policy)
    (labels
        ((scan (node)
           (let* ((controller-source
                    (when (and controllers (grammar-controller-scope-p node))
                      (when check-operation
                        ;; Static help does not need discovery, even with options before -h.
                        (let ((offline (handler-case (parse-cli argv :validate-files nil)
                                         (usage-error () nil))))
                          (when (result-p offline)
                            (return-from parse-cli (values offline requested-policy)))))
                      (when (or (null check-operation) (funcall check-operation (reverse path) requested-policy))
                        controllers)))
                  (actions (grammar-actions node controller-source))
                  (positional (remove-if (lambda (a) (plusp (length (getv a "options")))) actions))
                  (children (getv node "children"))
                  (literal nil) (seen nil))
             (grammar-defaults args actions)
             (flet ((store (a word)
                      (let ((dest (getv a "dest"))
                            (value (if word (grammar-value word a node) (getv a "const"))))
                        (push a seen)
                        (when (and validate-files word (equal (getv a "type") "FileType"))
                          (push (list word a node) files))
                        (if (eq a *policy-option*)
                            (setf requested-policy (cli-policy-keyword value))
                            (setf (gethash dest args)
                                  (if (equal (getv a "action") "_AppendAction")
                                      (concatenate 'vector (getv args dest) (vector value))
                                      value))))))
               (loop while words for word = (pop words) do
                 (cond
                   ((and (not literal) (equal word "--"))
                     (unless positional (setf extras-p t))
                    (setf literal t))
                   ((and (not literal) (grammar-option-p word))
                    (multiple-value-bind (a explicit stack) (grammar-resolve word node actions)
                      (cond
                        ((null a) (setf extras-p t))
                        ((eql 0 (getv a "nargs"))
                         (when explicit
                           (let ((next (concatenate 'string "-" (subseq explicit 0 (min 1 (length explicit))))))
                             (unless (and stack (some (lambda (x) (find next (getv x "options") :test #'equal)) actions))
                               (grammar-error node "argument ~A: ignored explicit argument"
                                              (grammar-diagnostic-label a)))
                             (push (concatenate 'string "-" explicit) words)))
                         (cond ((equal (getv a "action") "_HelpAction")
                                 (return-from parse-cli (values (message-result (grammar-help node actions))
                                                                requested-policy)))
                          ((getv a "version")
                           (return-from parse-cli (values (message-result (getv a "version")) requested-policy)))
                           (t (store a nil))))
                        ((or explicit (and words (not (grammar-option-p (car words)))))
                         (store a (or explicit (pop words))))
                        (t (grammar-error node "argument ~A: expected one argument" (grammar-diagnostic-label a))))))
                   (positional (store (pop positional) word))
                   ((getv children word)
                    (push word path)
                    (setf (gethash (getv node "dest") args) word)
                    (scan (getv children word)))
                   ((getv node "dest")
                    (grammar-error node "argument ~A: invalid choice (choose from ~A)"
                                   (getv node "dest") (join ", " (keys children))))
                    (t (setf extras-p t))))
               (let ((missing (loop for a in actions
                                    when (and (eq t (getv a "required")) (not (member a seen)))
                                     collect (grammar-diagnostic-label a))))
                (when missing
                  (grammar-error node "the following arguments are required: ~A" (join ", " missing))))))))
      (scan *grammar*))
    (when extras-p
      (grammar-error *grammar* "unrecognized arguments"))
    (setf path (nreverse path))
    (values (if path
                (progn
                  (when (or (null check-operation) (funcall check-operation path requested-policy))
                    (dolist (file (nreverse files)) (apply #'grammar-check-file file)))
                  (make-invocation :path path :args args))
                (message-result (getv *grammar* "help")))
            requested-policy)))

(defun structured-arguments (operation)
  "Return fresh, offline grammar records in path order. Editor flags and their
inline string alternatives may share a destination. Controllers require discovery."
  (unless (and (operation-p operation) (eq operation (find-operation (operation-path operation))))
    (usage-error "Unknown Luna operation"))
  (loop for action in (operation-arguments operation)
        unless (member (getv action "dest") '("verbose" "raw" "csv") :test #'equal)
          collect action))

(defun structured-input (json)
  (unless (stringp json) (usage-error "Expected a JSON object string"))
  (let ((input (handler-case (decode-json json :reject-duplicates t)
                 (luna-error (e) (usage-error "~A" (error-message e))))))
    (unless (hash-table-p input) (usage-error "Expected a JSON object"))
    input))

(defun structured-store (args actions dest value node)
  ;; Select by JSON type for shared destinations such as --comment and --quick-comment.
  (let* ((flag (member value '(t :false)))
         (action (find-if (lambda (a)
                            (and (equal (getv a "dest") dest)
                                 (if flag (eql 0 (getv a "nargs")) (not (eql 0 (getv a "nargs"))))))
                          actions)))
    (unless action (usage-error "Invalid argument type"))
    (labels ((invalid () (usage-error "Invalid type for ~A" (grammar-diagnostic-label action)))
             (scalar (item)
               (if (equal (getv action "type") "int")
                   (unless (integerp item) (invalid))
                   (unless (stringp item) (invalid)))
               (grammar-value (text item) action node)))
      (cond (flag
             ;; False means the flag was omitted. Preserve its parser default.
             (when (eq value t) (setf (gethash dest args) (getv action "const"))))
            ((equal (getv action "action") "_AppendAction")
             (unless (and (vectorp value) (not (stringp value)) (plusp (length value))) (invalid))
             (setf (gethash dest args) (map 'vector #'scalar value)))
            (t (setf (gethash dest args) (scalar value)))))))

(defun structured-invocation (operation args-json-string &key controllers)
  "Validate a JSON object keyed by grammar destinations. Never open input files.
CONTROLLERS is a list or thunk as for PARSE-CLI. Authorize before supplying a
thunk that performs discovery. Only extra fields on controller scopes need it."
  (let* ((actions (structured-arguments operation))
         (path (operation-path operation))
         (input (structured-input args-json-string))
         (node *grammar*) (args (obj)))
    ;; Derive selectors rather than accepting them from INPUT. Apply defaults
    ;; in the same scope order as the CLI, including intermediate positionals.
    (dolist (word path)
      (grammar-defaults args (grammar-actions node))
      (setf (gethash (getv node "dest") args) word
            node (getv node "children" word)))
    (grammar-defaults args (grammar-actions node))
    (dolist (action actions)
      (let* ((dest (getv action "dest")) (value (getv input dest)))
        (cond (value
               (structured-store args actions dest value node)
               (remhash dest input))
              ((and (eq t (getv action "required")) (not (getv args dest)))
               (usage-error "Missing required argument: ~A" dest)))))
    (when (plusp (hash-table-count input))
      (unless (and controllers (grammar-controller-scope-p node)
                   (not (intersection (keys input) '("command" "action" "help" "version" "policy"
                                                     "verbose" "raw" "csv") :test #'equal)))
        (usage-error "Unknown or inapplicable argument"))
      (let ((dynamic (remove-if-not (lambda (a) (getv a "controller")) (grammar-actions node controllers))))
        (dolist (dest (keys input))
          (unless (= 1 (count dest dynamic :key (lambda (a) (getv a "dest")) :test #'equal))
            (usage-error "Unknown or ambiguous controller argument"))
          (structured-store args dynamic dest (getv input dest) node))))
    (make-invocation :path path :args args)))
