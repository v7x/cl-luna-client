(in-package #:luna)

;;; Field layouts from Luna2 CLI utils/constant.py (ClusterVision, GPLv3+).

(defparameter *record-columns*
  '(("user" "username" "source" "enabled" "admin" "delegate" "usergroups" "lastlogin")
   ("usergroup" "name" "comment" "hardware" "members")
   ("cloud" "name" "type")
   ("bmcsetup" "name" "userid" "netchannel" "mgmtchannel" "unmanaged_bmc_users" "cipher")
   ("redfishsetup" "name" "scheme" "port" "verify" "accounts")
   ("biosconfig" "name" "manufacturer" "model" "biosversion" "grabbedfrom" "settings")
   ("firmwarecatalog" "name" "manufacturer" "model" "component" "version" "imagefile")
   ("group" "name" "bmcsetupname" "osimage" "roles" "interfaces")
   ("groupinterface" "interface" "network" "options" "vlanid" "vlan_parent" "bond_mode"
    "bond_slaves" "dhcp" "mtu")
   ("groupsecrets" "Group" "name" "path" "owner" "mode" "content")
   ("clustersecrets" "name" "path" "owner" "mode" "content")
   ("profile" "name" "scope" "service" "action" "files")
   ("profilefile" "name" "path" "owner" "mode" "content")
   ("network" "name" "network" "type" "zone" "dhcp" "dhcp_range_begin" "dhcp_range_end"
    "shared" "dhcp_mode")
   ("dns" "host" "ipaddress")
   ("route" "name" "destination" "gateway" "metric" "device" "assigned")
   ("node" "name" "group" "osimage" "setupbmc" "bmcsetup" "status" "tpm_present" "interfaces")
   ("nodeinterface" "interface" "ipaddress" "macaddress" "network" "options" "mtu" "vlanid"
    "vlan_parent" "bond_mode" "bond_slaves" "dhcp")
   ("switchinterface" "interface" "mgmt" "ipaddress" "ipaddress_ipv6" "macaddress" "network")
   ("nodesecrets" "Node" "name" "path" "owner" "mode" "content")
   ("osimage" "name" "path" "kernelversion" "distribution" "osrelease")
   ("otherdev" "name" "network" "ipaddress" "macaddress" "comment")
   ("switch" "name" "network" "oid" "read" "ipaddress" "netboot")
   ("osimagetag" "osimage" "name" "kernelfile" "initrdfile" "imagefile" "path" "nodes"
    "groups")
   ("status" "username_initiator" "request_id" "read" "message" "created")
   ("queue" "username_initiator" "queue_id" "request_id" "level" "status" "subsystem" "task"
    "created")))

(defparameter *record-overrides*
  '(("node" "osimage" "osimagetag" "kerneloptions" "setupbmc" "bmcsetup" "redfishsetup"
     "biosconfig" "netboot" "ipxe_kernel" "bootmenu" "roles" "scripts" "prescript"
     "partscript" "postscript" "install_mode" "disklayout" "osimage_filter" "mounts"
     "provision_interface" "provision_method" "provision_fallback" "routes"
     "unmanaged_bmc_users")
   ("group" "provision_method" "provision_interface" "provision_fallback" "kerneloptions"
    "osimagetag" "install_mode" "routes" "mounts" "ipxe_kernel" "bootmenu"
    "unmanaged_bmc_users")))

(defparameter *record-order*
  '(("cluster" "name" "controller" "technical_contacts" "provision_method"
     "provision_fallback" "install_mode" "packing_bootpause" "mounts" "nameserver_ip"
     "forwardserver_ip" "domain_search" "bind_legacy" "dnssec_enable" "dnssec_validation"
     "ntp_server" "nextnode_discover" "createnode_ondemand" "createnode_macashost" "security"
     "user" "owners" "usergroups" "access" "debug")
   ("cloud" "name" "type")
   ("node" "info" "name" "hostname" "status" "vendor" "assettag" "group" "osimage"
    "osimagetag" "interfaces" "routes" "position" "switch" "switchport" "cloud" "setupbmc"
    "setupredfish" "bmcsetup" "redfishsetup" "unmanaged_bmc_users" "netboot" "ipxe_kernel"
    "kerneloptions" "biosconfig" "bootmenu" "service" "roles" "scripts" "profiles"
    "profiles_digest" "install_mode" "_disklayout_source" "disklayout"
    "_osimage_filter_source" "osimage_filter" "_mounts_source" "mounts" "_prescript_source"
    "prescript" "_partscript_source" "partscript" "_postscript_source" "postscript"
    "provision_interface" "provision_method" "provision_fallback" "tpm_uuid" "tpm_pubkey"
    "tpm_sha256" "comment" "macaddress")
   ("group" "info" "name" "domain" "osimage" "osimagetag" "interfaces" "routes" "setupbmc"
    "setupredfish" "bmcsetupname" "redfishsetupname" "unmanaged_bmc_users" "netboot"
    "ipxe_kernel" "kerneloptions" "biosconfig" "bootmenu" "roles" "scripts" "profiles"
    "install_mode" "disklayout" "osimage_filter" "_mounts_source" "mounts" "prescript"
    "partscript" "postscript" "provision_interface" "provision_method" "provision_fallback"
    "comment")
   ("bmcsetup" "name" "userid" "username" "password" "unmanaged_bmc_users" "netchannel"
    "mgmtchannel" "cipher" "owners" "usergroups" "access" "comment")
   ("redfishsetup" "name" "scheme" "port" "verify" "accounts" "owners" "usergroups" "access"
    "comment")
   ("biosconfig" "name" "manufacturer" "model" "biosversion" "grabbedfrom" "updated"
    "settings" "grab_exclude" "owners" "usergroups" "access" "comment")
   ("firmwarecatalog" "name" "manufacturer" "model" "component" "version" "imagefile"
    "updated" "owners" "usergroups" "access" "comment")
   ("osimage" "name" "path" "kernelversion" "distribution" "osrelease" "tag" "kerneloptions"
    "kernelmodules" "grab_filesystems" "grab_exclude" "kernelfile" "initrdfile" "imagefile"
    "owners" "usergroups" "access" "comment")
   ("switch" "name" "vendor" "ostype" "mgmt_interface" "uplinkports" "network" "ipaddress"
    "ipaddress_ipv6" "macaddress" "oid" "read" "rw" "netboot" "default_url" "bootfile"
    "ztpformat" "ztpconfig" "url_protocol" "url_server" "tftp_enable" "owners" "usergroups"
    "access" "comment")
   ("otherdev" "name" "network" "ipaddress" "macaddress" "comment")
   ("nodeinterface" "interface" "ipaddress" "macaddress" "network" "mtu" "options" "vlanid"
    "vlan_parent" "bond_mode" "bond_slaves")
   ("switchinterface" "interface" "mgmt" "ipaddress" "ipaddress_ipv6" "macaddress" "network")
   ("groupinterface" "interface" "network" "mtu" "options" "vlanid" "vlan_parent" "bond_mode"
    "bond_slaves")
   ("groupsecrets" "Group" "name" "path" "owner" "mode" "content")
   ("nodesecrets" "Node" "name" "path" "owner" "mode" "content")
   ("clustersecrets" "name" "path" "owner" "mode" "content")
   ("profile" "name" "scope" "service" "action" "files")
   ("profilefile" "name" "path" "owner" "mode" "content")
   ("network" "name" "type" "zone" "non_authoritative" "dhcp" "network" "gateway"
    "nameserver_ip" "dhcp_range_begin" "dhcp_range_end" "network_ipv6" "gateway_ipv6"
    "nameserver_ip_ipv6" "dhcp_range_begin_ipv6" "dhcp_range_end_ipv6" "ntp_server"
    "gateway_metric" "routes" "dhcp_nodes_in_pool" "dhcp_nodes_only" "shared" "dhcp_relay"
    "dhcp_link_subnet" "dhcp_link_subnet_ipv6" "owners" "usergroups" "access" "comment")
   ("osimagetag" "osimage" "name" "kernelfile" "initrdfile" "imagefile" "path" "nodes"
    "groups")
   ("route" "name" "destination" "gateway" "metric" "device" "comment" "assigned")
   ("user" "name" "username" "source" "external_id" "enabled" "admin" "delegate"
    "password_set" "usergroups" "createdby" "created" "lastlogin")
   ("usergroup" "name" "comment" "hardware" "members")))

(defparameter *record-dividers*
  '(("cluster" "technical_contacts" "mounts" "ntp_server" "createnode_macashost" "user"
     "access" "debug")
   ("node" "info" "osimagetag" "cloud" "unmanaged_bmc_users" "service" "profiles_digest"
    "mounts" "prescript" "partscript" "postscript" "comment")
   ("group" "info" "osimagetag" "routes" "unmanaged_bmc_users" "bootmenu" "profiles" "mounts"
    "prescript" "partscript" "postscript" "comment")
   ("osimage" "tag" "kernelmodules" "grab_exclude" "imagefile" "access")
   ("network" "dhcp" "dhcp_range_end" "dhcp_range_end_ipv6" "routes" "dhcp_nodes_only"
    "dhcp_link_subnet_ipv6" "access")
   ("switch" "ostype" "macaddress" "rw" "ztpconfig" "tftp_enable" "access")
   ("bmcsetup" "unmanaged_bmc_users" "cipher" "access")
   ("redfishsetup" "verify" "accounts" "access")
   ("biosconfig" "biosversion" "updated" "grab_exclude" "access")
   ("firmwarecatalog" "component" "updated" "access")
   ("user" "external_id" "usergroups")))

(defparameter *record-governed*
  '("node" "group" "osimage" "bmcsetup" "redfishsetup" "biosconfig" "firmwarecatalog"
    "profile" "cluster" "network" "route" "cloud" "switch" "otherdevices" "otherdev" "rack"))
(defparameter *record-access* '("owners" "usergroups" "access"))
(defparameter *record-scripts* '("prescript" "partscript" "postscript"))
(defparameter *record-editor-keys*
  (append *record-scripts* '("options" "content" "comment" "grab_filesystems" "grab_exclude"
                            "kerneloptions" "ztpconfig" "disklayout" "osimage_filter" "mounts")))

(defun record-layout (table layouts)
  (let ((fields (cdr (assoc table layouts :test #'equal))))
    (append fields (when (member table *record-governed* :test #'equal)
                     (remove-if (lambda (k) (member k fields :test #'equal)) *record-access*)))))

(defun record-columns (table) (record-layout table *record-columns*))
(defun record-order (table) (record-layout table *record-order*))
(defun record-mark (field) (concatenate 'string field " *"))
(defun record-divider (table)
  (let ((fields (cdr (assoc table *record-dividers* :test #'equal))))
    (append fields (when (member table '("node" "group") :test #'equal)
                     (mapcar #'record-mark fields)))))

(defun record-show-rbac-p (&optional (files (cons (personal-ini)
                                                 (when *controller-directory*
                                                   (list (controller-ini))))))
  (dolist (file files t)
    (let ((value (handler-case (getv (read-ini file) "DISPLAY" "SHOW_RBAC")
                   (error ()
                     (warn-user "WARNING :: Cannot read display preferences from ~a; using defaults or the next file." file)
                     nil))))
      (when value
        (return (cond ((member value '("no" "false" "off" "0") :test #'string-equal) nil)
                      ((member value '("yes" "true" "on" "1") :test #'string-equal) t)
                      (t (warn-user "WARNING :: Invalid [DISPLAY] SHOW_RBAC in ~a; using yes." file)
                         t)))))))

(defvar *read-display-preferences* t
  "Bind to NIL to render without consulting local Luna INI files.")

(defun record-visible (table fields)
  ;; Filter before attaching the '*' override markers or computing any rows.
  (if (and *read-display-preferences* (member table *record-governed* :test #'equal)
           (not (record-show-rbac-p)))
      (remove-if (lambda (field) (member field *record-access* :test #'equal)) fields)
      fields))

(defun record-array-p (x) (and (vectorp x) (not (stringp x))))

(defun record-normalize (value)
  (cond ((not (stringp value)) value)
        ((string-equal value "true") t)
        ((string-equal value "false") :false)
        ((member value '("null" "none") :test #'string-equal) :null)
        (t value)))

(defun safe-record-row (row &optional table)
  (let ((out (safe-response-copy row)))
    ;; SNMP communities are credentials even though the switch API calls them read/rw.
    (when (and (equal table "switch") (hash-table-p out))
      (dolist (key (keys out))
        (when (member (presentation-key key) '("read" "rw") :test #'equal) (remhash key out))))
    out))
(defun record-source-field (key)
  (when (and (> (length key) 7) (uiop:string-suffix-p key "_source"))
    (subseq key (if (char= (char key 0) #\_) 1 0) (- (length key) 7))))

(defun record-deviations (table row)
  (let ((allowed (cdr (assoc table *record-overrides* :test #'equal))))
    (sort (loop for key in (keys row) for field = (record-source-field key)
                when (and (member field allowed :test #'equal) (equal (getv row key) table))
                  collect field) #'string<)))

(defun record-source-value (value)
  (if (stringp value)
      (let ((trimmed (string-right-trim '(#\Space #\Tab #\Newline #\Return #\Page) value)))
        (if (zerop (length trimmed)) "<empty>" trimmed))
      (text value)))

(defun record-show-data (table row)
  (let ((out (copy-object row "_override")))
    (when (truth (getv row "_override"))
      (setf (gethash "info" out) "Config differs from parent - local overrides"))
    (loop for key in (keys row) for field = (record-source-field key)
          when (and field (getv out field)) do
            (let* ((source (getv row key)) (label (getv row source))
                   (value (record-source-value (getv out field))))
              (remhash key out)
              (setf (gethash field out)
                    (if (and (not label) (equal source table)) value
                        (format nil "~a (~a)" value (text (or label source)))))))
    out))

(defun record-access-words (mode)
  (if (and (stringp mode) (= (length mode) 9) (every (lambda (c) (find c "rwx-")) mode))
      (format nil "~a (~{~a~^ · ~})" mode
              (loop for label in '("owner" "team" "others") for i from 0 by 3
                    for words = (loop for c across (subseq mode i (+ i 3)) unless (char= c #\-)
                                        collect (case c (#\r "read") (#\w "change") (#\x "operate")))
                    collect (format nil "~a: ~a" label (if words (join ", " words) "nothing"))))
      mode))

(defun record-nested (entries &optional allowed)
  (format nil "~{~a~^~%~}"
          (loop for entry across entries
                append (if (hash-table-p entry)
                           (loop for k in (keys entry) when (or (null allowed) (member k allowed :test #'equal))
                                   collect (format nil "~a~a = ~a"
                                                   (if (member k '("interface" "name") :test #'equal) "" "  ")
                                                   k (text (getv entry k))))
                           (list (text entry))))))

(defun record-show-cell (key value)
  (cond ((record-array-p value) (record-nested value))
        ((hash-table-p value)
         (format nil "~{~a~^~%~}" (loop for k in (keys value)
                                         collect (format nil "~a = ~a " k (text (getv value k))))))
        ((equal key "access") (record-access-words value))
        (t value)))

(defun record-show (inv table raw)
  (let* ((row (record-show-data table raw))
         (order (record-order table))
         (fields (remove-duplicates (append order (keys row)) :test #'equal :from-end t))
         (marks (record-deviations table raw))
         (labels nil) (values nil))
    (dolist (key (record-visible table fields))
      (when (getv row key)
        (push (cond ((uiop:string-prefix-p "_" key) "source")
                    ((member key marks :test #'equal) (record-mark key)) (t key)) labels)
        (push (record-show-cell key (getv row key)) values)))
    (make-result :view :vertical :data raw :fields (nreverse labels) :rows (nreverse values)
                 :dividers (record-divider table)
                 :title (format nil "~a => ~a" (string-capitalize table)
                                (or (getv raw "name") (arg inv "name") table)))))

(defun record-node-addresses (interfaces mac-p)
  (let ((lines
          (loop for entry across interfaces for name = (getv entry "interface")
                when (if mac-p (getv entry "macaddress") (truth name))
                  collect (if mac-p
                              (format nil "~a = ~a" (text name) (text (getv entry "macaddress")))
                              (format nil "~a = ~{~a ~}~:[~;dhcp ~] " name
                                      (remove-if-not #'truth (list (getv entry "ipaddress")
                                                                   (getv entry "ipaddress_ipv6")))
                                      (truth (getv entry "dhcp")))))))
    (format nil "~{~a~^~%~}~:[~;~%~]" lines (cdr lines))))

(defun record-network-value (row key value)
  (if (equal key "dhcp_mode")
      (cond ((truth (getv row "dhcp_nodes_in_pool")) "nodes_in_pool")
            ((truth (getv row "dhcp_nodes_only")) "nodes_only") (t "--NA--"))
      (let ((v6 (getv row (concatenate 'string key "_ipv6"))))
        (if (and (truth (getv row "network_ipv6")) v6)
            (format nil "~a~%~a" (text value) (text v6)) value))))

(defun record-list-cell (table row key more)
  (let ((value (getv row key)))
    (flet ((spaced (s) (if more (format nil "~a~%" (text s)) s)))
      (cond ((member key '("MAC addresses" "IP addresses") :test #'equal)
             (let ((interfaces (getv row "interfaces")))
               (if (record-array-p interfaces)
                   (record-node-addresses interfaces (equal key "MAC addresses")) "--NA--")))
            ((null value) "--NA--")
            ((and (equal key "name") (truth (getv row "_override"))) (record-mark value))
            ((record-array-p value)
             (spaced (record-nested value (when (equal table "redfishsetup") '("name" "username")))))
            ((hash-table-p value)
             (join ", " (loop for k in (keys value)
                              collect (format nil "~a (~a)" k (text (getv value k))))))
            ((and (equal table "network")
                  (member key '("network" "dhcp_range_begin" "dhcp_range_end" "dhcp_mode") :test #'equal))
             (spaced (record-network-value row key value)))
            (t value)))))

(defun record-list (inv table data)
  (let ((fields (remove-if (lambda (field)
                             (or (private-response-key-p field)
                                 (and (equal table "switch") (member field '("read" "rw") :test #'equal))))
                           (record-visible table (record-columns table)))))
    (when (equal table "node")
      (setf fields (append (remove "interfaces" fields :test #'equal)
                           (when (option-p inv "port") '("switch" "switchport"))
                           '("MAC addresses" "IP addresses"))))
    (make-result :view :table :data data :fields (cons "#" fields)
                 :title (format nil " << ~a >>" (string-capitalize table))
                 :rows (loop for (name . more) on (keys data) for i from 1
                             for row = (getv data name)
                             collect (cons i (loop for k in fields
                                                   collect (record-list-cell table row k more)))))))

(defun record-csv (table data column)
  (let ((values nil) (matched nil))
    (labels ((take-one (v)
               (unless (or (hash-table-p v) (eq v :null) (equal v "")) (push (text v) values)))
             (take-field (row)
               (let ((v (getv row column)))
                 (when v
                   (setf matched t)
                   (if (record-array-p v) (map nil #'take-one v) (take-one v))
                   t))))
      ;; A direct match shadows fields nested inside arrays of this record.
      (loop for row being the hash-values of data unless (take-field row) do
        (loop for key in (keys row) for v = (getv row key)
              when (record-array-p v) do (map nil #'take-field v))))
    (unless matched
      (let ((fields (loop for row being the hash-values of data append (keys row))))
        (fail "Requested column is not available for ~a. Choose one of: ~a" table
              (join ", " (sort (remove-duplicates
                                (remove-if (lambda (k) (uiop:string-prefix-p "_" k)) fields)
                                :test #'equal) #'string<)))))
    (make-result :view :csv :rows (nreverse values))))

(defun record-deviated (client table records raw)
  (let ((data (obj)) (rows nil))
    (loop for name in (keys records) for i from 1
          for detail = (safe-record-row (if client
                                            (getv (api client :get (path "config" table name)) "config" table name)
                                            (getv records name)) table)
          for fields = (remove-if-not (lambda (key) (nth-value 1 (gethash key detail)))
                                      (and detail (record-deviations table detail)))
          for values = (obj) do
            (dolist (key fields)
              (setf (gethash key values) (or (record-normalize (getv detail key)) :null)))
            (setf (gethash name data) (obj "name" name "deviated" values))
            (push (list i name (join ", " fields)) rows))
    (make-result :view (if raw :json :table) :data data :rows (nreverse rows)
                 :fields '("#" "name" "deviated")
                 :title (format nil " << ~a - Deviated >>" (string-capitalize table)))))

(defun record-result (inv table data &optional client)
  "Format a config envelope. Deviation lists need detail reads for source metadata."
  (let* ((show (equal (car (last (invocation-path inv))) "show"))
         (name (and show (arg inv "name")))
         (records (getv data "config" table))
         (selected (if name (getv records name) records))
         (raw (option-p inv "raw"))
         (deviate (and (not show) (option-p inv "deviate"))))
    (unless (hash-table-p selected) (fail "~a is not found." (or name table)))
    (when deviate
      (setf selected (obj))
      (maphash (lambda (k row)
                 (when (truth (getv row "_override")) (setf (gethash k selected) row))) records)
      (unless (truth selected)
        (return-from record-result
          (message-result (format nil "No ~a deviates from its parent." table)))))
    (setf selected (if name (safe-record-row selected table)
                       (presentation-map (lambda (row) (safe-record-row row table)) selected)))
    (cond ((and (option-p inv "csv") (or (not raw) (member table '("node" "group") :test #'equal)))
           (record-csv table selected (arg inv "csv")))
          (deviate (record-deviated client table selected raw))
          (raw (make-result :view :json :data selected))
          (show (record-show inv table selected))
          (t (record-list inv table selected)))))
