(in-package #:luna)

(defun broker-node-name-p (name)
  ;; A single literal route segment. Exclude action names and the inventory
  ;; collection, which also live below /config/node/.
  (flet ((ascii-alnum (c) (and (< (char-code c) 128) (alphanumericp c))))
    (and (stringp name) (<= 1 (length name) 253)
         (ascii-alnum (char name 0))
         (every (lambda (c) (or (ascii-alnum c) (find c "-_."))) name)
         (not (search ".." name)) (not (string-equal name "inventory")))))

(defun broker-node-data (row)
  (let ((data (presentation-metadata row '("name" "hostname" "group" "osimage" "osimagetag"
                                          "status" "tpm_present" "switch" "switchport")))
        (interfaces (getv row "interfaces")))
    (when (record-array-p interfaces)
      (setf (gethash "interfaces" data)
            (map 'vector (lambda (entry)
                           (presentation-metadata entry '("interface" "network" "ipaddress" "ipaddress_ipv6"
                                                          "macaddress" "vlanid" "mtu" "dhcp")))
                 interfaces)))
    data))

(defun broker-projection (path)
  ;; :READ describes effects, not disclosure. Opt in only reviewed handlers:
  ;; GET /whoami and /config/node[/NAME]. No documents, scripts or job output.
  (cond ((equal path "access whoami")
         (lambda (data) (presentation-metadata data '("user" "id" "source" "admin"))))
        ((equal path "node list") (lambda (data) (presentation-map #'broker-node-data data)))
        ((equal path "node show") #'broker-node-data)))

(defun broker-execute (client op args projection)
  ;; In particular, reject deviate (extra requests from daemon-supplied
  ;; names), full_scripts, CSV and all client configuration overrides.
  (unless (and (hash-table-p args)
               (if (equal (operation-path op) '("node" "show"))
                   (and (= 1 (hash-table-count args)) (broker-node-name-p (getv args "name")))
                   (zerop (hash-table-count args))))
    (usage-error "Invalid broker arguments"))
  (let ((inv (structured-invocation op (encode-json args))))
    ;; Select the data branch of record-result internally. Rendering tables
    ;; would consult the service account's INI for display preferences.
    (setf (gethash "raw" (invocation-args inv)) t)
    (let ((result (execute client inv :policy :read)))
      (make-result :data (funcall projection (result-data result))))))

(defun broker-invoke (client profile-name path args)
  "Return an encoded report for one operation on an unlocked profile."
  (let* ((words (and (stringp path) (<= 1 (length path) 64)
                     (uiop:split-string path :separator " ")))
         (op (find-operation words))
         (projection (broker-projection path)))
    (cond ((not (and op (equal words (operation-path op)))) "{\"status\":\"invalid\"}")
          ((not projection) "{\"status\":\"denied\"}")
          (t (operation-report op (lambda ()
                                    (authorize-operation words :read)
                                    (broker-execute client op args projection))
                               :profile profile-name :seconds 30)))))
