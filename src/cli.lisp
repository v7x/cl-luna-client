(in-package #:luna)

(defun cli-progress (line)
  (write-line line)
  (finish-output))

(defun cli-action-order (family children)
  ;; The reference warning follows handler order, not argparse declaration order.
  (let ((order '("list" "show" "add" "change" "rename" "clone" "remove" "member"
                 "pack" "cancel" "kernel" "tag" "updatecerts"
                 "osgrab" "ospush" "biosgrab" "biospush" "firmwarepush"
                 "listinterface" "showinterface" "changeinterface" "removeinterface" "renameinterface"
                 "listinventory" "showinventory" "refreshinventory" "setupredfish"
                 "addmember" "removemember" "map" "addmap" "removemap")))
    (when (equal family "cloud") (push "rename" children)) ; displayed, not accepted
    (when (equal family "biosconfig")
      (setf order '("list" "show" "change" "clone" "rename" "remove" "status")))
    (stable-sort children #'< :key (lambda (name) (or (position name order :test #'equal)
                                                     (length order))))))

(defun cli-prefix-children (path)
  "Return children for incomplete prefixes with no implicit operation."
  (unless (member path '(("cluster") ("osimage" "tag") ("network" "route")
                         ("network" "dns") ("secrets" "list")) :test #'equal)
    (let ((node (reduce (lambda (node word) (getv node "children" word)) path :initial-value *grammar*)))
      (keys (getv node "children")))))

(defun cli-prefix (inv &optional (children (cli-prefix-children (invocation-path inv))))
  (when children
    (destructuring-bind (family &rest rest) (invocation-path inv)
      (cond ((equal family "service")
             (job-warning (if rest
                              "Kindly choose action from ['start', 'stop', 'restart', 'reload', 'status']."
                              "Kindly choose service ['dhcp', 'dns'].")))
            ((equal family "monitor")
             (job-warning "Use status or queue to see the status of monitor service."))
            ((equal family "control")
             (job-warning (if rest
                              (format nil "Kindly choose from [~{'~A'~^, ~}]" children)
                              "Kindly choose from ['power', 'sel', 'chassis', 'redfish', 'nextboot'].")))
            ((and (equal family "secrets") rest)
             (warn-user "Either select node or group")
             (make-result :view :silent))
            (t (message-result (format nil "Kindly choose from [~{'~A'~^, ~}]."
                                       (cli-action-order family children))))))))

(defun cli-profile-options (argv)
  "Consume profile selectors before the normal Luna grammar, without probing credentials."
  (let ((words (items argv)) file name)
    (loop for option = (first words)
          while (member option '("--profile-file" "--profile") :test #'equal) do
      (pop words)
      (let ((value (pop words)))
        (unless (and (plusp (length value)) (not (uiop:string-prefix-p "-" value)))
          (usage-error "Expected a value for ~A" option))
        (if (equal option "--profile-file")
            (if file (usage-error "Duplicate --profile-file") (setf file value))
            (if name (usage-error "Duplicate --profile") (setf name value)))))
    ;; A misplaced selector must fail before dynamic controller discovery.
    (loop for word in words until (equal word "--")
          when (member (subseq word 0 (position #\= word)) '("--profile" "--profile-file") :test #'equal)
            do (usage-error "Use --profile-file FILE or --profile NAME before all other options"))
    (values words
            (when (or file name)
              (let ((config (load-settings (or file (merge-pathnames ".config/luna/luna.sexp"
                                                                      (user-homedir-pathname))))))
                (or (lookup-profile (or name (settings-profile config)) config)
                    (usage-error "Unknown Luna profile")))))))

(defun cli-broker-arguments (descriptor inv)
  ;; Select only structured destinations. Let the broker reapply defaults and
  ;; derive selectors itself. For zero-argument flags true means "supplied".
  (let ((args (obj)))
    (dolist (action (structured-arguments descriptor) args)
      (let* ((dest (getv action "dest")) (value (arg inv dest)))
        (unless (or (null value) (eq value :null) (equal value (getv action "default")))
          (setf (gethash dest args) (if (eql 0 (getv action "nargs")) t value)))))))

(defun run-cli-command (argv profile client validate)
  (when (and client profile) (usage-error "Cannot combine a supplied client and a profile"))
  (let* ((*diagnostic-level* nil) (connection client) effective descriptor
         (broker (and profile (eq :broker (profile-credential-source profile))))
         (directory (and profile (profile-directory profile)))
         (*strict-http* (or *strict-http* (not (null profile))))
         (*personal-directory* (or directory *personal-directory*))
         (*controller-directory* (unless directory *controller-directory*)))
    (labels ((check-operation (path requested)
               (setf effective (if profile (narrow-policy (profile-policy profile) requested)
                                    (cli-effective-policy client requested))
                     descriptor (unless (cli-prefix-children path)
                                  (authorize-operation path effective))))
             (connect ()
               (or connection (setf connection (http-client :policy effective :progress #'cli-progress))))
             (controllers ()
               (handler-case (controller-names (connect))
                 (luna-error (e) (when (eql 500 (error-status e)) (error e)) nil))))
      (let ((inv (parse-cli argv :controllers (unless broker #'controllers)
                                 :validate-files (not broker) :check-operation #'check-operation)))
        (cond
          ((result-p inv)
           (render-result inv)
           (when (equal (result-message inv) (getv *grammar* "help"))
             (format t "~&~%Profile selectors (place first, before --policy):
  --profile-file FILE   Read luna.sexp settings and use the configured default profile.
  --profile NAME        Select a profile from FILE or ~~/.config/luna/luna.sexp.
  Without either option, use native INI credentials. Profiles default to INI
  and a write ceiling. Broker profiles are read-only and return JSON.
  --policy can lower a profile's ceiling, never raise it.~%")))
          ((null descriptor) (render-result (cli-prefix inv)))
          (broker
           (let ((report (broker-call (profile-socket profile) (profile-name profile)
                                     (operation-path descriptor) (cli-broker-arguments descriptor inv))))
             (write-line (encode-json report))
             (unless (equal "ok" (getv report "status")) (return-from run-cli-command 1))))
          (t
           (unless client (log-invocation inv))
           (if (member (operation-path descriptor) '(("access" "login") ("access" "logout")) :test #'equal)
               ;; These operations manage local credentials without an existing connection.
               (unless connection (setf connection (make-client :policy effective)))
               (progn (connect) (when validate (validate-daemon connection))))
           (render-result (execute connection inv :policy effective))))
        0))))

(defun run-cli (argv &key client (validate t))
  "Run an argv list (excluding program name). Return exit status, never terminate the caller."
  (handler-case
      (multiple-value-bind (words profile) (cli-profile-options argv)
        (run-cli-command words profile client validate))
    (usage-error (e) (format *error-output* "~A~&" e) 2)
    (luna-error (e)
      (let ((message (error-message e)))
        (format *error-output* "~A~:[.~;~]~&" message (or (find #\Newline message)
                                                           (uiop:string-suffix-p message "."))))
      1)
    (file-error () (format *error-output* "File error.~%") 1)
    (sb-sys:interactive-interrupt () (format *error-output* "~%Keyboard Interrupted~%") 1)))

(defun main ()
  (restart-case
      (sb-ext:exit :code
        (handler-case
            (if (uiop:getenv "_ARGCOMPLETE") (complete-cli) (run-cli (cdr sb-ext:*posix-argv*)))
          (error (condition)
            ;; Keep low-level conditions inspectable in the REPL but never dump
            ;; request objects, credentials, or raw response data on the terminal.
            (format *error-output* "Luna client error (~A).~%" (type-of condition)) 1)))
    (abort () (sb-ext:exit :code 1))))
