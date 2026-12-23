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

(defun run-cli (argv &key client (validate t))
  "Run an argv list (excluding program name). Return exit status, never terminate the caller."
  (let ((*diagnostic-level* nil) (connection client) effective descriptor)
    (labels ((check-operation (path requested)
               (setf effective (cli-effective-policy client requested)
                     descriptor (unless (cli-prefix-children path)
                                  (authorize-operation path effective))))
             (connect ()
               (or connection (setf connection (http-client :policy effective :progress #'cli-progress))))
             (controllers ()
               (handler-case (controller-names (connect))
                 (luna-error (e) (when (eql 500 (error-status e)) (error e)) nil))))
      (handler-case
          (let ((inv (parse-cli argv :controllers #'controllers :check-operation #'check-operation)))
            (cond
              ((result-p inv) (render-result inv))
              ((null descriptor) (render-result (cli-prefix inv)))
              (t
               (unless client (log-invocation inv))
               (if (member (operation-path descriptor) '(("access" "login") ("access" "logout")) :test #'equal)
                   ;; These operations manage local credentials without an existing connection.
                   (unless connection (setf connection (make-client :policy effective)))
                   (progn (connect) (when validate (validate-daemon connection))))
               (render-result (execute connection inv :policy effective))))
            0)
        (usage-error (e) (format *error-output* "~A~&" e) 2)
        (luna-error (e)
          (let ((message (error-message e)))
            (format *error-output* "~A~:[.~;~]~&" message (or (find #\Newline message)
                                                               (uiop:string-suffix-p message "."))))
          1)
        (file-error () (format *error-output* "File error.~%") 1)
        (sb-sys:interactive-interrupt () (format *error-output* "~%Keyboard Interrupted~%") 1)))))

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
