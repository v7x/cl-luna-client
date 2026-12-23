(in-package #:luna)

;;; libyaml 0.2 event API (yaml.h). Work at the event boundary so aliases
;;; cannot expand, duplicate keys are visible, and '0755' stays text.
;;; Only the error header of yaml_parser_t is accessed; reserve the rest as
;;; opaque storage (the whole struct is 480 bytes on Linux x86-64).
(sb-alien:define-alien-type doc-parser
  (sb-alien:struct doc-parser
    (error-kind sb-alien:int) (problem sb-alien:c-string)
    (offset sb-alien:unsigned-long) (bad-byte sb-alien:int)
    (index sb-alien:unsigned-long) (line sb-alien:unsigned-long)
    (column sb-alien:unsigned-long)
    (opaque (sb-alien:array sb-alien:unsigned-char 1024))))

;; The scalar is the largest member of the event's data union. Collection
;; start events share its anchor and tag fields.
(sb-alien:define-alien-type doc-event
  (sb-alien:struct doc-event
    (kind sb-alien:int) (anchor (* sb-alien:char)) (tag sb-alien:c-string)
    (bytes (* sb-alien:unsigned-char)) (size sb-alien:unsigned-long)
    (plain sb-alien:int) (quoted sb-alien:int) (style sb-alien:int)
    (marks (sb-alien:array sb-alien:unsigned-long 6))))

(sb-alien:define-alien-routine ("yaml_parser_initialize" doc-init) sb-alien:int
  (parser (* doc-parser)))
(sb-alien:define-alien-routine ("yaml_parser_set_input_string" doc-input) sb-alien:void
  (parser (* doc-parser)) (data (* sb-alien:unsigned-char)) (size sb-alien:unsigned-long))
(sb-alien:define-alien-routine ("yaml_parser_parse" doc-parse) sb-alien:int
  (parser (* doc-parser)) (event (* doc-event)))
(sb-alien:define-alien-routine ("yaml_event_delete" doc-delete-event) sb-alien:void
  (event (* doc-event)))
(sb-alien:define-alien-routine ("yaml_parser_delete" doc-delete-parser) sb-alien:void
  (parser (* doc-parser)))

(defconstant +doc-max+ 1048576)

(defun doc-octets (data)
  (if (stringp data) (sb-ext:string-to-octets data :external-format :utf-8) data))

(defun doc-text (data)
  (handler-case (sb-ext:octets-to-string data :external-format :utf-8)
    (error () (fail "not valid UTF-8"))))

(defun doc-scalar (event)
  (let* ((size (sb-alien:slot event 'size))
         (data (make-array size :element-type '(unsigned-byte 8)))
         (ptr (sb-alien:slot event 'bytes))
         (tag (sb-alien:slot event 'tag)))
    (dotimes (i size) (setf (aref data i) (sb-alien:deref ptr i)))
    (let ((word (doc-text data)))
      (cond ((equal tag "tag:yaml.org,2002:null") :null)
            ((and tag (not (member tag '("!" "tag:yaml.org,2002:str" "tag:yaml.org,2002:int"
                                         "tag:yaml.org,2002:float" "tag:yaml.org,2002:bool"
                                         "tag:yaml.org,2002:timestamp") :test #'equal)))
             (fail "unsupported YAML scalar tag"))
            ((or tag (/= 1 (sb-alien:slot event 'style))) word)
            ((member word '("" "~" "null" "Null" "NULL") :test #'equal) :null)
            ((equal word "<<") :merge)
            (t word)))))

(defun doc-next (parser)
  (sb-alien:with-alien ((event doc-event))
    (when (zerop (doc-parse (sb-alien:alien-sap parser) (sb-alien:addr event)))
      (fail "invalid YAML at line ~D, column ~D"
            (1+ (sb-alien:slot parser 'line)) (1+ (sb-alien:slot parser 'column))))
    (unwind-protect
         (case (sb-alien:slot event 'kind)
           (1 :start) (2 :end) (3 :document) (4 :done)
           (5 (fail "YAML anchors and aliases aren't supported"))
           (6 (doc-scalar event))
           ((7 9) (when (sb-alien:slot event 'tag) (fail "unsupported YAML collection tag"))
                  (if (= 7 (sb-alien:slot event 'kind)) :sequence :mapping))
           (8 :sequence-end) (10 :mapping-end))
      (doc-delete-event (sb-alien:addr event)))))

(defun doc-node (parser token depth)
  (when (> depth 100) (fail "YAML nested too deeply"))
  (case token
    (:sequence
     (coerce (loop for item = (doc-next parser) until (eq item :sequence-end)
                   collect (doc-node parser item (1+ depth))) 'vector))
    (:mapping
     (loop with object = (obj)
           for key = (doc-next parser) until (eq key :mapping-end)
           do (when (eq key :merge) (fail "YAML merge keys (<<) aren't supported"))
              (unless (stringp key) (fail "keys must be text"))
              (when (nth-value 1 (gethash key object)) (fail "duplicate YAML key"))
              (setf (gethash key object) (doc-node parser (doc-next parser) (1+ depth)))
           finally (return object)))
    (:merge "<<")
    (otherwise token)))

(defun doc-read (raw)
  (let ((bytes (doc-octets raw)))
    (when (> (length bytes) +doc-max+) (fail "document is too big"))
    ;; Reject UTF-16 before libyaml's automatic encoding detection.
    (doc-text bytes)
    (when (find 0 bytes) (fail "invalid YAML: unexpected NUL"))
    (handler-case (sb-alien:load-shared-object "libyaml-0.so.2")
      (error () (fail "Reading YAML requires libyaml-0.so.2")))
    (sb-sys:with-pinned-objects (bytes)
      (sb-alien:with-alien ((parser doc-parser))
        (when (zerop (doc-init (sb-alien:addr parser))) (fail "Cannot initialize YAML parser"))
        (unwind-protect
             (progn
               (doc-input (sb-alien:addr parser) (sb-sys:vector-sap bytes) (length bytes))
               (doc-next parser) ; stream start
               (unless (eq :document (doc-next parser)) (fail "document is empty"))
               (let ((record (doc-node parser (doc-next parser) 0)))
                 (unless (and (eq :done (doc-next parser)) (eq :end (doc-next parser)))
                   (fail "expected a single YAML document"))
                 (when (eq :null record) (fail "document is empty"))
                 (unless (hash-table-p record) (fail "document must be an object"))
                 record))
          (doc-delete-parser (sb-alien:addr parser)))))))

(defun doc-trim (string)
  (string-trim '(#\Space #\Tab #\Return #\Newline) string))

(defun doc-list-p (value) (and (vectorp value) (not (stringp value))))

(defun doc-integer (key value)
  (or (and (stringp value) (< (length value) 4301)
           (ignore-errors (parse-integer value :radix 10)))
      (fail "~A must be a whole number" key)))

(defun doc-boolean (key value)
  (let ((word (and (stringp value) (string-downcase (doc-trim value)))))
    (cond ((member word '("true" "yes" "on" "y") :test #'equal) t)
          ((member word '("false" "no" "off" "n") :test #'equal) :false)
          (t (fail "~A must be true or false" key)))))

(defun doc-layout-types (node)
  (cond ((hash-table-p node)
         (loop for key in (keys node) for value = (getv node key)
               do (setf (gethash key node)
                        (cond ((member key '("count" "spares" "version") :test #'equal)
                               (doc-integer key value))
                              ((member key '("save" "include_san" "persistent" "allow_degraded"
                                             "clear_uefi_nvram") :test #'equal)
                               (doc-boolean key value))
                              ((equal key "bootloader")
                               (unless (stringp value) (fail "bootloader must be one word"))
                               value)
                              (t (doc-layout-types value))))))
        ((doc-list-p node) (map nil #'doc-layout-types node)))
  node)

(defun doc-defaults (record &rest pairs)
  (loop for (key value) on pairs by #'cddr
        when (and value (not (getv record key))) do (setf (gethash key record) value))
  record)

(defun doc-size-p (word)
  (let* ((end (length word))
         (digits (if (and (plusp end) (find (char word (1- end)) "KMGTP%"))
                     (subseq word 0 (1- end)) word))
         (parts (split #\. digits)))
    (and (<= (length parts) 2)
         (every (lambda (part) (and (plusp (length part)) (every #'digit-char-p part))) parts))))

(defun doc-volume (volume)
  (typecase volume
    (hash-table volume)
    (string (obj "mountpoint" volume))
    (vector
     (let ((record (obj)))
       (loop for token across volume
             for word = (if (stringp token) (doc-trim token) (fail "volume token must be text"))
             for key = (cond ((or (equal word "swap") (eql 0 (position #\/ word))) "mountpoint")
                             ((member word '("vfat" "xfs" "ext4") :test #'equal) "fs")
                             ((member word '("partition" "lvm" "memory" "zpool") :test #'equal) "provider")
                             ((doc-size-p word) "size")
                             (t (fail "bad volume token")))
             do (when (getv record key) (fail "volume has two ~A" key))
                (setf (gethash key record) word))
       (unless (getv record "mountpoint") (fail "volume has no mountpoint"))
       record))
    (otherwise (fail "volume must be a string, list, or map"))))

(defun doc-volume-name (mount)
  (cond ((equal mount "/") "root") ((equal mount "/boot") "boot")
        ((equal mount "/boot/efi") "uefi")
        (t (let ((base (with-output-to-string (s)
                         (loop with separator = nil with seen = nil
                               for c across (string-downcase mount)
                               do (if (or (char<= #\a c #\z) (char<= #\0 c #\9))
                                      (progn (when separator (write-char #\- s))
                                             (write-char c s) (setf separator nil seen t))
                                      (setf separator seen))))))
             (if (truth base) base "vol")))))

(defun doc-name-records (records key &optional (derive #'identity))
  ;; Reserve explicit names first, even those appearing later in the file.
  (let ((taken (obj)) (ordinals (obj)))
    (loop for record across records for name = (getv record "name")
          when name do (setf (gethash name taken) t))
    (loop for record across records for source = (getv record key)
          when (and (stringp source) (not (getv record "name")))
            do (loop with base = (funcall derive source) with name = base
                     while (gethash name taken)
                     do (setf name (format nil "~A~D" base (incf (gethash base ordinals 1))))
                     finally (setf (gethash name taken) t (gethash "name" record) name)))))

(defun doc-fill-volume (volume)
  (let ((mount (getv volume "mountpoint")))
    (cond ((equal (getv volume "provider") "memory")
           (doc-defaults volume "mountpoint" "/" "size" "80%" "options" "mpol=interleave"))
          ((stringp mount)
           (destructuring-bind (fs provider size)
               (cond ((equal mount "/boot/efi") '("vfat" "partition" "600M"))
                     ((equal mount "/boot") '("xfs" "partition" "1G"))
                     ((equal mount "swap") '("swap" "partition" nil))
                     (t (list "xfs" "lvm" (when (equal mount "/") "100%"))))
             (doc-defaults volume "fs" fs "provider" provider "size" size)))))
  volume)

(defun doc-fill-layout (layout)
  (doc-layout-types layout)
  (when (and (not (getv layout "sets")) (or (getv layout "role") (getv layout "volumes")))
    (setf layout (obj "sets" (vector layout))))
  (let ((sets (getv layout "sets")))
    (when (doc-list-p sets)
      (loop for record across sets for volumes = (getv record "volumes")
            when (hash-table-p record) do
              (unless (getv record "role") (fail "set needs 'role: os' or 'role: data'"))
              (doc-defaults record "raid" "none" "selection"
                            (if (truth (getv record "devices")) "manual" "discover"))
              (when (doc-list-p volumes)
                (map-into volumes #'doc-volume volumes)
                (map nil #'doc-fill-volume volumes)
                (doc-name-records volumes "mountpoint" #'doc-volume-name)))
      (doc-name-records sets "role")))
  (doc-defaults layout "version" 2))

(defun doc-ordered (value)
  (cond ((hash-table-p value)
         (let ((out (obj)))
           (dolist (key (sort (keys value) #'string<) out)
             (setf (gethash key out) (doc-ordered (getv value key))))))
        ((doc-list-p value) (map 'vector #'doc-ordered value))
        (t value)))

(defun canonical-document (key raw)
  (handler-case
      (let ((doc (doc-read raw)))
        (cond ((equal key "disklayout") (setf doc (doc-fill-layout doc)))
              ((equal key "mounts")
               (setf (gethash "version" doc) (doc-integer "version" (or (getv doc "version") "1"))))
              (t (fail "unknown document type")))
        (encode-json (doc-ordered doc)))
    (luna-error (e) (fail "invalid ~A :: ~A" key e))))

(defun document-yaml (json)
  "Echo the complete resolved layout. Quote strings as JSON to avoid YAML ambiguity."
  (with-output-to-string (s)
    (labels ((emit (value indent)
               (cond ((and (hash-table-p value) (truth value))
                      (loop for key in (keys value)
                            do (format s "~VA~A:" indent ""
                                       (if (and (plusp (length key))
                                                (every (lambda (c) (or (alpha-char-p c) (char= c #\_))) key)
                                                (not (string-equal key "null")))
                                           key (encode-json key)))
                               (child (getv value key) indent)))
                     ((and (doc-list-p value) (truth value))
                      (loop for item across value do (format s "~VA-" indent "") (child item indent)))
                     (t (format s "~A~%" (encode-json value)))))
             (child (value indent)
               (if (and (or (doc-list-p value) (hash-table-p value)) (truth value))
                   (terpri s) (write-char #\Space s))
               (emit value (+ indent 2))))
      (emit (decode-json json) 0))))

;;; Quick options and editor input share byte-level validation. Only text
;;; fields are decoded, so arbitrary octets in secrets/profile files survive.
(defparameter *doc-editor-keys*
  '("options" "content" "comment" "prescript" "partscript" "postscript" "grab_filesystems"
    "grab_exclude" "kerneloptions" "ztpconfig" "disklayout" "osimage_filter" "mounts"))

(defun doc-key-p (key) (member key '("disklayout" "mounts") :test #'equal))

(defun doc-path-like-p (key value)
  (let ((word (doc-trim value)))
    (and (member key '("disklayout" "mounts" "osimage_filter" "options" "mount") :test #'equal)
         (plusp (length word)) (not (find (char word 0) "{["))
         (not (find #\Newline word)) (not (find #\= word))
         (or (some (lambda (prefix) (uiop:string-prefix-p prefix word)) '("/" "./" "../" "~"))
             (some (lambda (ext) (uiop:string-suffix-p (string-downcase word) ext))
                   '(".json" ".yaml" ".yml"))))))

(defun doc-read-file (file &optional limited)
  (handler-case
      (with-open-file (in (sb-ext:parse-native-namestring file) :element-type '(unsigned-byte 8))
        (let ((size (file-length in)))
          (when (and limited (> size +doc-max+)) (fail "document is too big"))
          (let ((data (make-array size :element-type '(unsigned-byte 8))))
            (unless (and (= size (read-sequence data in)) (null (read-byte in nil)))
              (fail "File changed while reading document"))
            data)))
    (file-error () (fail "Could not read document file"))))

(defvar *document-input* nil
  "Optional (key, value) to octets resolver. Bypass CLI path and inline detection.")

(defun doc-quick-input (key value)
  (when *document-input* (return-from doc-quick-input (funcall *document-input* key value)))
  (let ((stat (ignore-errors (sb-posix:stat value))))
    (cond (stat
           (unless (sb-posix:s-isreg (sb-posix:stat-mode stat)) (fail "Expected a regular document file"))
           (doc-read-file value (or (doc-key-p key) (equal key "mount"))))
          ((doc-path-like-p key value)
           (fail "~A :: file does not exist. Give an existing file, or the ~A itself in-line" key key))
          (t (doc-octets value)))))

(defun mount-entry (value)
  (let* ((entry (doc-read (doc-quick-input "mount" value))) (path (getv entry "path")))
    (unless (and (stringp path) (truth path)) (fail "a mount entry must be an object with a path"))
    entry))

(defun doc-encode (key bytes)
  (when (member key '("comment" "prescript" "partscript" "postscript") :test #'equal)
    (let* ((text (doc-text bytes)) (index (position-if (lambda (c) (> (char-code c) 127)) text)))
      (when index
        (fail "~A contains characters outside plain ASCII: U+~4,'0X at position ~D"
              key (char-code (char text index)) index))))
  (encode-base64 (if (doc-key-p key) (canonical-document key bytes) bytes)))

(defun quick-field (key value)
  (if (equal value "") "" (doc-encode key (doc-quick-input key value))))

(defstruct doc-edit key file target)
(defvar *doc-edits* nil)
(defvar *doc-keep* nil)

(defun doc-open-editor (file)
  (let ((command (or (uiop:getenvp "VISUAL") (uiop:getenvp "EDITOR"))))
    (loop for args in (if command (list (remove "" (uiop:split-string command) :test #'equal))
                          '(("sensible-editor") ("nano") ("joe") ("vi")))
          for process = (and args (ignore-errors
                                    (sb-ext:run-program (first args) (append (rest args) (list file))
                                                        :search t :input t :output t :error t)))
          when process do
            (unless (and (eq :exited (sb-ext:process-status process))
                         (zerop (sb-ext:process-exit-code process)))
              (fail "Editor exited unsuccessfully"))
            (return t)
          finally (fail "Could not start editor. Set VISUAL or EDITOR."))))

(defvar *doc-editor* #'doc-open-editor)

(defun doc-retry-p ()
  (when (interactive-stream-p *standard-input*)
    (write-string "Edit again? [Y/n] ") (finish-output)
    (let ((answer (read-line *standard-input* nil)))
      (and answer (member (doc-trim answer) '("" "y" "yes") :test #'string-equal)))))

(defvar *doc-retry* #'doc-retry-p)

(defun doc-retry (reason)
  (warn-user "ERROR :: ~A" reason)
  (unless (restart-case (funcall *doc-retry*)
            (edit-again () :report "Return to the editor." t))
    (setf *doc-keep* t)
    (fail "Your edit is kept in ~A" (join ", " (mapcar #'doc-edit-file *doc-edits*)))))

(defun doc-clean-edit (bytes)
  ;; Drop CR at end of line and never forward refusal annotations.
  (let ((mark (doc-octets "# luna: refused: ")) (write 0))
    (loop for start = 0 then (1+ end) while (< start (length bytes))
          for end = (or (position 10 bytes :start start) (length bytes))
          for stop = (if (and (> end start) (= (aref bytes (1- end)) 13)) (1- end) end)
          unless (and (>= (- end start) (length mark))
                      (null (mismatch mark bytes :start2 start :end2 (+ start (length mark)))))
            do (replace bytes bytes :start1 write :start2 start :end2 stop)
               (incf write (- stop start))
               (when (< end (length bytes)) (setf (aref bytes write) 10) (incf write)))
    (subseq bytes 0 write)))

(defun doc-write-file (file data &optional reason)
  (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (sb-posix:chmod file #o600)
    (when reason
      (dolist (line (split #\Newline (text reason)))
        (write-sequence (doc-octets (format nil "# luna: refused: ~A~%" line)) out)))
    (write-sequence (doc-octets data) out)))

(defun doc-run-edit (edit &optional reason)
  (let ((file (doc-edit-file edit)) (key (doc-edit-key edit)))
    (loop
      (when reason (doc-write-file file (doc-clean-edit (doc-read-file file)) reason))
      (funcall *doc-editor* file)
      (handler-case
          (return (doc-encode key (doc-clean-edit (doc-read-file file (doc-key-p key)))))
        (luna-error (e)
          (unless (doc-key-p key) (error e))
          (doc-retry e)
          (setf reason e))))))

(defun doc-session (function)
  (let ((*doc-edits* nil) (*doc-keep* nil))
    (unwind-protect (funcall function)
      (unless *doc-keep*
        (dolist (edit *doc-edits*)
          (uiop:delete-directory-tree (uiop:pathname-directory-pathname (doc-edit-file edit))
                                      :validate t :if-does-not-exist :ignore))))))

(defun doc-start-edit (key previous target)
  (unless (member key *doc-editor-keys* :test #'equal) (fail "Unknown editor field ~A" key))
  (let* ((data (cond ((not (truth previous)) "")
                     ((doc-key-p key) (document-yaml (decode-content previous)))
                     ((equal key "content") (handler-case (decode-base64 previous) (luna-error () previous)))
                     (t (decode-content previous))))
         (directory (sb-posix:mkdtemp (copy-seq "/tmp/lunatmp-XXXXXX")))
         (file (format nil "~A/~A" directory key))
         (edit (make-doc-edit :key key :file file :target target)))
    (push edit *doc-edits*)
    (doc-write-file file data)
    (doc-run-edit edit)))

(defun edit-field (key previous)
  (doc-session (lambda () (doc-start-edit key previous nil))))

(defparameter *doc-choice-keys*
  '("debug" "security" "createnode_ondemand" "createnode_macashost" "nextnode_discover"
    "dhcp" "setupbmc" "setupredfish" "netboot" "bootmenu" "service"))

(defun doc-find (object key)
  (cond ((hash-table-p object)
         (or (getv object key)
             (loop for value being the hash-values of object thereis (doc-find value key))))
        ((doc-list-p object) (loop for value across object thereis (doc-find value key)))))

(defun doc-existing (client inv table fields key interface)
  (when table
    (let* ((name (or (getv fields "name") (arg inv "name")))
           (current (api client :get (path "config" table name)))
           (source (doc-find current (format nil "_~A_source" key))))
      (cond ((equal source "default")
             (warn-user "WARNING :: ~A contents are 'default'. changes will be set locally" key))
            ((and (truth source) (not (equal table source)) (not (option-p inv "local")))
             (fail "~A is currently inherited from parent. use --local to override" key)))
      (if (and interface (equal key "options"))
          (let ((reply (request client :get (path "config" table name "interfaces" interface))))
            (when (= 200 (response-status reply)) (doc-find (response-body reply) key)))
          (doc-find current key)))))

(defun doc-prepare (client inv table fields)
  (labels ((walk (value)
             (cond ((hash-table-p value)
                    (let ((copy (obj)))
                      (loop for key in (keys value) for item = (getv value key)
                            for prepared = (prepare key item copy (getv value "interface"))
                            when prepared do (setf (gethash key copy) prepared))
                      copy))
                   ((doc-list-p value) (map 'vector #'walk value))
                   (t value)))
           (prepare (key value target interface)
             (cond ((member key *doc-editor-keys* :test #'equal)
                    (case value
                      ((nil :false) nil)
                      ((t) (doc-start-edit key (doc-existing client inv table fields key interface) target))
                      (otherwise (if (stringp value) (quick-field key value) value))))
                   ((and (stringp value) (truth value) (member key *doc-choice-keys* :test #'equal))
                    (if (member value '("y" "yes" "true") :test #'string-equal) t :false))
                   (t (walk value)))))
    (walk fields)))

(defun prepare-fields (client inv table fields)
  (doc-session (lambda () (doc-prepare client inv table fields))))

(defun call-with-prepared-fields (client inv table fields submit)
  "Keep editor files until acceptance. Never replay on ambiguous server/transport failures."
  (doc-session
   (lambda ()
     (let ((payload (doc-prepare client inv table fields)))
       (loop
         (handler-case (return (funcall submit payload))
           (daemon-error (e)
             (unless (and *doc-edits* (typep (error-status e) '(integer 400 499))) (error e))
             (doc-retry e)
             (dolist (edit (reverse *doc-edits*))
               (setf (gethash (doc-edit-key edit) (doc-edit-target edit)) (doc-run-edit edit e))))))))))
