(in-package #:luna)

(defun node-columns (record fields)
  (mapcar (lambda (field) (getv record field)) fields))

(defun node-inventory-list (client)
  (let* ((data (api client :get "/config/node/inventory"))
         (nodes (safe-response-copy (getv data "config" "node")))
         (fields '("source" "product" "serial" "cpu_count" "memory_mb" "disk_count"
                   "disk_total_gb" "gpu_count" "nic_count" "updated")))
    (unless nodes (fail "No node inventory is available."))
    (make-result :view :table :data nodes :title " << Node Hardware Inventory >>"
                 :fields '("Node" "Source" "Product" "Serial" "CPUs" "Memory (MB)"
                           "Disks" "Disk Total (GB)" "GPUs" "NICs" "Updated")
                 :rows (loop for name in (sort (keys nodes) #'string<)
                             collect (cons name (node-columns (getv nodes name) fields))))))

(defun node-inventory-snapshot (name snapshot)
  (let* ((source (getv snapshot "source"))
         (fields (keys (copy-object snapshot "disks" "gpus" "nics")))
         (summary (make-result :view :vertical :fields fields
                               :title (format nil "Node ~A Inventory [~A]" name source)
                               :rows (node-columns snapshot fields))))
    (cons summary
          (loop for (key title headings columns) in
            '(("disks" "Disks" ("Name" "Size (GB)" "Type" "Model" "Serial")
               ("name" "size_gb" "type" "model" "serial"))
              ("gpus" "GPUs" ("Bus ID" "Vendor" "Model" "Memory (MB)" "UUID")
               ("busid" "vendor" "model" "memory_mb" "uuid"))
              ("nics" "NICs" ("Name" "MAC" "Speed (Mbps)" "Capabilities")
               ("name" "mac" "speed_mbps" "capabilities")))
                for devices = (items (getv snapshot key))
                when devices collect
                  (make-result :view :table :fields headings
                               :title (format nil " << ~A ~A [~A] >>" name title source)
                               :rows (loop for d in devices collect (node-columns d columns)))))))

(defun node-inventory-show (client name)
  (let* ((data (api client :get (path "config" "node" name "inventory")))
         (snapshots (safe-response-copy (getv data "config" "node" name "inventory"))))
    (unless snapshots (fail "No inventory found for node ~A." name))
    (make-result :view :sections :data snapshots
                 :rows (loop for snapshot in (items snapshots)
                             append (node-inventory-snapshot name snapshot)))))

(defun node-redfish (client inv accounts-p)
  (let ((name (arg inv "name")) (group (arg inv "group")))
    (unless (or (truth name) (truth group))
      (fail "Give a node, a hostlist, or -g <group>"))
    ;; Inventory supports a synchronous request for a single node. Account
    ;; provisioning and all sweeps instead return a control status stream.
    (if (and (not accounts-p) (not (truth group)) (= 1 (length (hostlist name))))
        (progn
          (api client :get (path "config" "node" name "inventory" "_redfish"))
          (message-result (format nil "Node ~A inventory collected." name)))
        (let* ((target (if (truth group) (obj "group" group) (obj "hostlist" name)))
               (route (if accounts-p "/config/node/redfishaccounts/_provision"
                          "/config/node/inventory/_redfish"))
               (data (api client :post route :body (obj "config" (obj "node" target))))
               (queued (getv data "config" "node" (if accounts-p "accounts" "inventory") "queued"))
               (message (format nil "~A~@[ for ~D nodes~]..."
                                (if accounts-p "Settling Redfish accounts" "Collecting inventory")
                                (and (typep queued '(integer 0)) queued)))
               (id (getv data "request_id")))
          (if (truth id)
              (progn
                (progress client "~A" message)
                (poll-job client id "control" :system (if accounts-p "redfish" "inventory"))
                (make-result :view :silent :data (obj "request_id" (job-display-id id))))
              (message-result message))))))

(defun node-post (client table name suffix record &optional action)
  (api client :post (path "config" table name suffix action)
       :body (obj "config" (obj table (obj name record)))))

(defun node-profile (client inv table name assign-p)
  (node-post client table name "profiles" (obj "profile" (arg inv "profile"))
             (unless assign-p "_unassign"))
  (message-result (format nil "~A ~A is updated." (string-capitalize table) name)))

(defun node-bios (client inv table name push-p)
  (let* ((record (obj "biosconfig" (arg inv "biosconfig")
                      "version_match" (and push-p (arg inv "version_match"))))
         (data (node-post client table name (if push-p "_biospush" "_biosgrab") record))
         (id (getv data "request_id")))
    (if (and push-p (truth id))
        (progn
          (progress client "BIOS push queued.")
          (unless (poll-job client id "config" :system "bios")
            (fail "[ FAILED ] BIOS push for ~A ~A finished with failures - see the lines above" table name))
          (make-result :view :silent :data (obj "request_id" (job-display-id id))))
        (message-result (if push-p "BIOS push requested." "BIOS configuration collected.")))))

(defun node-firmware-preview (client inv table name)
  (let* ((data (api client :get (path "config" table name "firmware" "_preview")))
         (preview (getv data "config" "firmware" "preview"))
         (skipped (getv preview "skipped"))
         (skipped-count (loop for group being the hash-values of (if (hash-table-p skipped) skipped (obj))
                              when (and (vectorp group) (not (stringp group))) sum (length group)))
         (answer (safe-response-copy (copy-object preview "skipped" "summary")))
         (component (arg inv "component")) (number 0) rows)
    (setf (gethash "skipped_count" answer) skipped-count)
    (when (option-p inv "raw")
      (return-from node-firmware-preview (make-result :data answer)))
    (dolist (plan (items (getv answer "ready")))
      (dolist (diff (items (getv plan "differs")))
        (when (or (not (truth component)) (equal component (getv diff "component")))
          (let ((running (getv diff "running")) (image (getv diff "imagefile")))
            (push (list (incf number) (getv plan "node") (getv diff "component")
                        (if (truth running) running "unknown") (getv diff "wanted")
                        (getv diff "entry") (if (truth image) image "-")) rows)))))
    (when (plusp skipped-count)
      (warn-user "~D node(s) skipped." skipped-count))
    (make-result :view :sections :data answer
                 :rows (append
                        (when rows
                          (list (make-result :view :table :title " << Firmware Push Preview >>"
                                             :fields '("#" "node" "component" "running" "would become" "entry" "image")
                                             :rows (nreverse rows))))
                        (unless rows (list (message-result "Nothing would change.")))))))

(defun node-firmware (client inv table name)
  (if (option-p inv "dry_run")
      (node-firmware-preview client inv table name)
      (progn
        (node-post client table name "_firmwarepush" (obj "component" (arg inv "component")))
        (message-result (format nil "Firmware push requested.~%Watch it with: luna firmwarecatalog status")))))

(defun node-image (client inv table name grab-p)
  (let* ((record (obj "name" name "osimage" (arg inv "osimage")
                      "bare" (and grab-p (option-p inv "bare")) "nodry" (option-p inv "nodry")))
         (data (node-post client table name (if grab-p "_osgrab" "_ospush") record))
         (id (getv data "request_id")))
    (unless (and (truth id) (poll-job client id "config" :system (if grab-p "osgrab" "ospush")))
      (fail "[ FAILED ] OSImage not ~A for ~A ~A." (if grab-p "grabbed" "pushed") table name))
    (message-result (format nil "[========] OSImage ~A for ~A ~A." (if grab-p "Grabbed" "Pushed") table name))))

(defun node-expand-name (name)
  ;; In addition to ordinary hostlists, the node commands accept n01..04.
  (if (search ".." name)
      (let ((numbers (loop for start = (position-if #'digit-char-p name)
                             then (position-if #'digit-char-p name :start end)
                           while start
                           for end = (or (position-if-not #'digit-char-p name :start start)
                                         (length name))
                           collect (subseq name start end)))
            (stem (remove-if #'digit-char-p (remove #\. name :start (search ".." name) :count 2))))
        (unless (= 2 (length numbers)) (fail "Incorrect Hostlist: ~A" name))
        (hostlist (format nil "~A[~A-~A]" stem (first numbers) (second numbers))))
      (list name)))

(defun node-ports (names port)
  (if (truth port)
      (let ((ports (hostlist port)))
        (unless (= (length ports) (length names))
          (fail "--switchport ~A expands to ~D port(s), which does not match the ~D node(s) supplied."
                port (length ports) (length names)))
        ports)
      (make-list (length names) :initial-element port)))

(defun node-check-ports (switch names ports records)
  (when (truth switch)
    (let ((used (obj)) (seen (obj)))
      (maphash (lambda (name record)
                 (when (equal switch (getv record "switch"))
                   (push name (gethash (getv record "switchport") used)))) records)
      (loop for name in names for port in ports when (truth port) do
        (let ((owner (find-if-not (lambda (other) (equal name other)) (getv used port))))
          (when owner
            (fail "Switchport ~A on switch ~A is already assigned to node ~A" port switch owner)))
        (when (getv seen port)
          (fail "Switchport ~A on switch ~A is assigned to more than one node in this command (~A, ~A)."
                port switch (getv seen port) name))
        (setf (gethash port seen) name)))))

(defun node-write-args (inv multiple-p)
  "Pack the inline interface without modifying the caller's invocation."
  (destructuring-bind (table action) (invocation-path inv)
    (let ((args (copy-object (invocation-args inv))) (interface (obj)))
      (when (and (null (arg inv "interface"))
                 (some (lambda (k) (option-p inv k)) '("network" "ipaddress" "macaddress" "options")))
        (fail "Kindly supply the interface in order to use the ~A."
              (if (equal table "node") "network, ipaddress, macaddress or options" "network or options")))
      (when (option-p inv "interface")
        (dolist (key '("interface" "network" "vlanid" "vlan_parent" "bond_mode" "bond_slaves"
                       "ipaddress" "macaddress" "options" "mtu" "dhcp"))
          (let ((value (arg inv key)))
            (remhash key args)
            (when (cond
                    ;; Python node.clone only forwards DHCP when explicitly cleared.
                    ((and (equal key "dhcp") (equal table "node") (equal action "clone"))
                     (equal value ""))
                    ((truth value))
                    ((equal value "")
                     (or (member key '("macaddress" "options" "mtu") :test #'equal)
                         (and (not (equal action "add"))
                              (member key '("vlanid" "vlan_parent" "bond_mode") :test #'equal)))))
              (setf (gethash key interface) value))))
        (when (and multiple-p (or (getv interface "ipaddress") (getv interface "macaddress")))
          (fail "Interface IP Address or MAC Address can not be used with a hostlist."))
        (setf (gethash "interfaces" args) (vector interface)))
      args)))

(defun node-existing (client create-p)
  (let* ((response (request client :get "/config/node"))
         (status (response-status response))
         (nodes (getv (response-body response) "config" "node")))
    (cond ((and (= status 404) create-p) (obj))
          ((and (= status 200) (hash-table-p nodes)) nodes)
          ((= status 200) (fail "Node are not available at this moment."))
          (t (error 'daemon-error :message (text (response-message response)) :status status)))))

(defun node-batch (client inv action)
  ;; Validate every destination before the first write. Clone alone tolerates
  ;; a mixed list, skipping existing destinations without shifting their ports.
  (let* ((clone-p (equal action "clone"))
         (add-p (equal action "add"))
         (key (if clone-p "newnodename" "name"))
         (names (mapcan #'node-expand-name (hostlist (arg inv key))))
         (ports (node-ports names (arg inv "switchport")))
         (args (node-write-args inv (rest names))))
    (unless names (fail "~A is not a node name or a hostlist" (arg inv key)))
    (let ((records (node-existing client (or add-p clone-p))))
      (dolist (name names)
        (cond ((and add-p (getv records name)) (fail "Node already present in database: ~A" name))
              ((not (or add-p clone-p (getv records name)))
               (fail "Node is not present in database: ~A" name))))
      (node-check-ports (arg inv "switch") names ports records)
      (let ((results
              (loop for name in names for port in ports
                    if (and clone-p (getv records name)) do (observe-job :row name "SKIPPED")
                    else collect
                      (prog1
                          (if (member action '("osgrab" "ospush") :test #'equal)
                              (node-image client inv "node" name (equal action "osgrab"))
                              (let ((fields (copy-object args "switchport")))
                                (setf (gethash key fields) name)
                                (when port (setf (gethash "switchport" fields) port))
                                (crud client (make-invocation :path (invocation-path inv) :args fields))))
                        (observe-job :row name "OK")))))
        (cond ((null results) (fail "Node already present in database: ~A" (join ", " names)))
              ((null (rest results)) (first results))
              (t (make-result :view :sections :rows results)))))))

(defun node-operation (client inv)
  (destructuring-bind (table &optional action) (invocation-path inv)
    (let ((name (arg inv "name")))
      (cond
        ((null action) (warn-user "Kindly choose a ~A action." table) (make-result :view :silent))
        ((search "interface" action) (interface-operation client inv))
        ((member action '("showdisklayout" "showmounts" "addmount" "removemount") :test #'equal)
         (mount-operation client inv))
        ((member action '("assignprofile" "unassignprofile") :test #'equal)
         (node-profile client inv table name (equal action "assignprofile")))
        ((equal action "listinventory") (node-inventory-list client))
        ((equal action "showinventory") (node-inventory-show client name))
        ((equal action "refreshinventory") (node-redfish client inv nil))
        ((equal action "setupredfish") (node-redfish client inv t))
        ((equal action "firmwarepush") (node-firmware client inv table name))
        ((equal action "biosgrab") (node-bios client inv table name nil))
        ((equal action "biospush") (node-bios client inv table name t))
        ((and (equal table "node")
              (member action '("add" "change" "clone" "remove" "osgrab" "ospush") :test #'equal))
         (node-batch client inv action))
        ((equal action "ospush") (node-image client inv table name nil))
        ((member action '("add" "change" "clone") :test #'equal)
         (crud client (make-invocation :path (invocation-path inv) :args (node-write-args inv nil))))
        (t (crud client inv))))))

(register-handler "node" #'node-operation)
(register-handler "group" #'node-operation)
