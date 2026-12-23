(in-package #:luna)

(defun mount-field (record key &optional (default "-"))
  (let ((value (getv record key)))
    (if (truth value) value default)))

(defun mount-blank-p (value)
  (or (null value) (eq value :null)
      (and (stringp value)
           (zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return) value))))))

(defun mount-array-p (value)
  (and (vectorp value) (not (stringp value))))

(defun mount-summary (raw field key render)
  ;; Generic show must tolerate malformed stored data. Dedicated show exposes it.
  (handler-case
      (let ((decoded (unless (mount-blank-p raw) (decode-content raw))))
        (if (mount-blank-p decoded)
            (or decoded raw)
            (let ((entries (getv (decode-json decoded) key)))
              (unless (and (mount-array-p entries) (every #'hash-table-p entries))
                (fail "Invalid ~A array" key))
              (or (funcall render (items entries)) decoded))))
    (error () (format nil "<unreadable ~A JSON - see show~A -R>" field field))))

(defun brief-mounts (raw)
  (mount-summary raw "mounts" "mounts"
                 (lambda (entries)
                   (if entries
                       (format nil "~D mounts: ~A" (length entries)
                               (join ", " (loop for entry in entries
                                               collect (text (getv entry "path")))))
                       "no mounts"))))

(defun mount-volume-description (volume)
  (check-type volume hash-table)
  (let ((point (mount-field volume "mountpoint" "?"))
        (fs (mount-field volume "fs" "?")))
    (format nil "~A~@[ ~A~] ~A" point (unless (equal point fs) fs)
            (mount-field volume "size"))))

(defun mount-set-description (disk-set)
  (let* ((devices (getv disk-set "devices"))
         (where (if (and (mount-array-p devices) (plusp (length devices)))
                    (join ", " (items devices))
                    (mount-field disk-set "selection" "?")))
         (volumes (getv disk-set "volumes")))
    (format nil "set = ~A (~A, raid ~A)~@[~%  ~A~]"
            (text (getv disk-set "name")) where (text (getv disk-set "raid"))
            (when (and (mount-array-p volumes) (plusp (length volumes)))
              (join ", " (map 'list #'mount-volume-description volumes))))))

(defun brief-disklayout (raw)
  (mount-summary raw "disklayout" "sets"
                 (lambda (sets)
                   (when sets
                     (join (string #\Newline) (mapcar #'mount-set-description sets))))))

(defun project-document-array (data fn)
  (when (mount-array-p data)
    (map 'vector fn (remove-if-not #'hash-table-p data))))

(defun safe-mount-document (data layout-p)
  ;; Mount options can contain credentials (e.g. CIFS password=...).
  ;; Never fall back to passing through opaque document text or unknown fields.
  (if layout-p
      (obj "sets" (project-document-array
                    (getv data "sets")
                    (lambda (entry)
                      (let ((out (presentation-metadata entry '("name" "role" "selection" "raid"))))
                        (setf (gethash "devices" out) (safe-identifiers (getv entry "devices"))
                              (gethash "volumes" out)
                              (project-document-array
                               (getv entry "volumes")
                               (lambda (volume)
                                 (presentation-metadata volume '("name" "mountpoint" "fs" "provider" "size")))))
                        out))))
      (obj "mounts" (project-document-array
                      (getv data "mounts")
                      (lambda (entry)
                        (let ((out (presentation-metadata entry '("path" "type" "server" "source" "state")))
                              (clients (getv entry "export" "clients")))
                          (when clients
                            (setf (gethash "export" out)
                                  (obj "clients" (project-document-array clients
                                                   (lambda (client) (presentation-metadata client '("to")))))))
                          out))))))
(defun mount-export-clients (export)
  (if (truth export)
      (join ", " (loop for client in (items (getv export "clients"))
                      collect (format nil "~A~@[(~A)~]" (text (getv client "to"))
                                      (mount-field client "options" nil))))
      "-"))

(defun mount-table (document who source)
  (make-result
   :view :table :data document
   :title (format nil "~A Mounts [from ~A]" (string-upcase (string-downcase who) :end 1) source)
   :fields '("Path" "Type" "Server" "Source" "Options" "State" "Exported to")
   :rows (loop for mount in (items (getv document "mounts"))
               collect (list (getv mount "path") (mount-field mount "type" "nfs")
                             (mount-field mount "server") (mount-field mount "source")
                             (mount-field mount "options") (mount-field mount "state")
                             (mount-export-clients (getv mount "export"))))))

(defun mount-layout-tables (document title)
  (let* ((sets (items (getv document "sets")))
         (set-rows
           (loop for s in sets
                 for devices = (join ", " (items (getv s "devices")))
                 collect (list (getv s "name") (getv s "role") (getv s "selection")
                               (getv s "raid") (if (truth devices) devices "discovered")
                               (length (items (getv s "volumes"))))))
         (volumes
           (loop for s in sets append
                 (loop for v in (items (getv s "volumes"))
                       collect (list (getv s "name") (getv v "name") (getv v "mountpoint")
                                     (getv v "fs") (getv v "provider") (mount-field v "size"))))))
    (make-result
     :view :sections :data document
     :rows (cons (make-result :view :table :title title :rows set-rows
                              :fields '("Set" "Role" "Selection" "RAID" "Devices" "Volumes"))
                 (when volumes
                   (list (make-result
                          :view :table :title (format nil "~A :: Volumes" title)
                          :fields '("Set" "Volume" "Mountpoint" "Filesystem" "Provider" "Size")
                          :rows volumes)))))))

(defun mount-show (client inv table name layout-p)
  (let* ((field (if layout-p "disklayout" "mounts"))
         (data (api client :get (path "config" table name field)))
         (group (getv data "config" table))
         (record (if name (getv group name) group))
         (who (format nil "~A~@[ ~A~]" table name))
         (raw (decode-content (mount-field record field ""))))
    (when (mount-blank-p raw)
      (warn-user "No ~A ~A configured for ~A." field (if layout-p "is" "are") who)
      (return-from mount-show (make-result :view :silent)))
    (let ((doc (handler-case (safe-mount-document (decode-json raw) layout-p)
                 (luna-error ()
                   (warn-user "The stored ~A is not valid JSON." field)
                   (return-from mount-show (make-result :view :silent))))))
      (cond ((option-p inv "raw") (make-result :view :json :data doc))
            (layout-p
             (mount-layout-tables doc (format nil "~A ~A Disk Layout [from ~A]"
                                              (string-capitalize table) name
                                              (mount-field record "_disklayout_source" "node"))))
            (t (mount-table doc who (mount-field record "_mounts_source" table)))))))

(defun mount-change (client inv table name remove-p)
  (let* ((route (path "config" table name "mounts" (when remove-p "_remove")))
         (entry (if remove-p
                    (obj "path" (arg inv "path"))
                    (obj "mount" (encode-base64 (encode-json (mount-entry (arg inv "mount")))))))
         (body (obj "config" (obj table (if name (obj name entry) entry)))))
    (api client :post route :body body)
    (message-result (format nil "~A~@[ ~A~] is updated." (string-capitalize table) name))))

(defun mount-operation (client inv)
  (destructuring-bind (table action) (invocation-path inv)
    (let ((name (arg inv "name")))
      (cond ((equal action "showdisklayout") (mount-show client inv table name t))
            ((equal action "showmounts") (mount-show client inv table name nil))
            ((equal action "addmount") (mount-change client inv table name nil))
            ((equal action "removemount") (mount-change client inv table name t))
            (t (fail "Unknown mount operation: ~A" action))))))
