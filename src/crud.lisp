(in-package #:luna)

(defun config-fields (inv)
  (let ((fields (copy-object (invocation-args inv) "command" "action" "verbose" "raw" "local")))
    (dolist (key (keys fields) fields)
      (when (or (null (getv fields key))
                (and (eq (getv fields key) :false)
                     (member key *doc-editor-keys* :test #'equal)))
        (remhash key fields)))))

(defun config-envelope (table name payload)
  (obj "config" (obj table (obj name payload))))

(defun config-write (client method uri payload &rest statuses)
  (multiple-value-bind (body reply) (api client method uri :body payload)
    (declare (ignore body))
    (unless (member (response-status reply) statuses)
      (error 'daemon-error :status (response-status reply) :message (text (response-message reply))))
    (values (response-message reply) reply)))

(defun crud-add (client inv table fields name uri)
  (let* ((payload (prepare-fields client inv nil fields))
         (existing (request client :get uri)))
    (case (response-status existing)
      (200 (fail "~A already present in ~A" name (string-capitalize table)))
      (404 (message-result (config-write client :post uri (config-envelope table name payload) 201)))
      (otherwise (error 'daemon-error :status (response-status existing)
                                      :message (text (response-message existing)))))))

(defun crud-change (client inv table fields name uri)
  (let* ((existing (api client :get uri))
         (current (getv existing "config" table name)))
    (when (every (lambda (key) (equal (getv current key) (getv fields key))) (keys fields))
      (warn-user "Nothing is changed, Kindly change something to update")
      (return-from crud-change (make-result :view :silent))))
  (let ((message
          (call-with-prepared-fields
           client inv table fields
           (lambda (payload)
             ;; Recheck existence after editing, before submitting the patch.
             (let ((check (request client :get uri)))
               (unless (= 200 (response-status check))
                 (fail "Kindly add the ~A first" name)))
             (when (<= (hash-table-count payload) 1) (fail "Kindly choose something to update."))
             (config-write client :post uri (config-envelope table name payload) 201 204)))))
    (message-result (format nil "~A ~A is updated. ~A" (string-capitalize table) name message))))

(defun crud-members (client table name)
  (let* ((data (api client :get (path "config" table name "_member")))
         (members (getv data "config" table name "members")))
    (make-result :view :table :title (format nil "<< ~A ~A Member Nodes >>" (string-capitalize table) name)
                 :fields '("#" "Nodes") :data members
                 :rows (loop for node in (if (hash-table-p members) (keys members) (items members))
                             for n from 1 collect (list n node)))))

(defun crud (client inv &key (table (first (invocation-path inv))))
  "Standard config operations. Mutations use the daemon's action URLs, not REST verbs."
  (let* ((action (second (invocation-path inv)))
         (name (arg inv "name")) (uri (path "config" table name))
         (fields (config-fields inv)))
    (cond
      ((equal action "list") (record-result inv table (api client :get (path "config" table)) client))
      ((equal action "show") (record-result inv table (api client :get uri) client))
      ((equal action "member") (crud-members client table name))
      ((not name) (usage-error "Missing name for ~A ~A" table action))
      ((equal action "add") (crud-add client inv table fields name uri))
      ((equal action "change") (crud-change client inv table fields name uri))
      ((equal action "remove")
       (config-write client :get (path "config" table name "_delete") nil 204)
       (message-result (format nil "~A ~A is removed." (string-capitalize table) name)))
      ((equal action "rename")
       (let ((new-name (loop for key in (keys fields) when (uiop:string-prefix-p "new" key)
                             return (getv fields key))))
         (unless new-name (usage-error "Missing new name"))
         (config-write client :post uri (config-envelope table name fields) 204)
         (message-result (format nil "~A ~A is renamed to ~A." (string-capitalize table) name new-name))))
      ((equal action "clone")
       (let ((payload (prepare-fields client inv table fields)))
         (message-result (config-write client :post (path "config" table name "_clone")
                                       (config-envelope table name payload) 201))))
      (t (usage-error "Unknown ~A operation: ~A" table action)))))

(defun list-inventory (client table)
  (let ((*operation-path* (operation-path (authorize-operation (list table "list") (client-policy client)))))
    (multiple-value-bind (data reply) (api client :get (path "config" table))
      (let ((records (safe-response-copy (getv data "config" table))))
        (values records (make-response :status (response-status reply)
                                       :body (obj "config" (obj table records))))))))

(defun list-nodes (client)
  "Return sanitized node records and a response containing only the status and those records."
  (list-inventory client "node"))

(defun list-groups (client)
  "Return sanitized group records and the corresponding sanitized response."
  (list-inventory client "group"))

(defun change-node (client name fields)
  "Apply a single node patch using the same field preparation as the CLI."
  (let ((args (copy-object fields)))
    (setf (gethash "name" args) name (gethash "action" args) "change" (gethash "command" args) "node")
    (execute client (make-invocation :path '("node" "change") :args args))))

(defun power-status (client nodes)
  "Return a result for a single node or hostlist. Stream progress through CLIENT."
  (execute client (make-invocation :path '("control" "power" "status")
                                   :args (obj "command" "control" "system" "power"
                                              "action" "status" "node" nodes))))
