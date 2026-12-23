(in-package #:luna)

(defun presentation-key (key)
  (when (or (stringp key) (symbolp key))
    (remove-if-not #'alphanumericp (string-downcase (string key)))))

(defun private-response-key-p (key)
  (let ((name (presentation-key key)))
    (and name (not (equal name "passwordset"))
         (or (member name '("auth" "credentials" "pwd" "bmcpass" "bmcpwd" "ipmipass"
                            "apikey" "secretkey" "clientsecret" "secret" "secrets"
                            "authorization" "proxyauthorization" "authheader" "authheaders"
                            "psk" "sshpass" "headers" "message" "detail" "traceback" "error"
                            "errors" "stdout" "stderr" "content" "contents" "encoded"
                            "decoded" "payload" "excerpt" "preview" "notes" "comment"
                            "comments" "description" "info" "options" "kerneloptions"
                            "prescript" "partscript" "postscript" "scripts" "ztpconfig"
                            "disklayout" "grabfilesystems" "grabexclude" "osimagefilter"
                            "snmpcommunity" "community") :test #'equal)
             (some (lambda (fragment) (search fragment name))
                   '("password" "passwd" "passphrase" "privatekey" "token" "cookie"
                     "encodedcontent" "decodedcontent" "authorization"))))))

(defun safe-response-copy (value)
  "Copy presentation data, omitting private keys. Do not use to build write payloads.
Domain projections must tackle unstructured text before it becomes a result cell."
  (typecase value
    (hash-table
     (let ((out (make-hash-table :test (hash-table-test value))))
       (maphash (lambda (key v)
                  (let ((name (presentation-key key)))
                    (when (and name (not (private-response-key-p key))
                               (or (not (equal name "passwordset")) (member v '(nil t :null :false :true)))
                               (or (not (equal name "mounts")) (and (vectorp v) (not (stringp v)))))
                      (setf (gethash (safe-response-copy key) out) (safe-response-copy v)))))
                value)
       out))
    (string (copy-seq value))
    (vector (map 'vector #'safe-response-copy value))
    (cons (cons (safe-response-copy (car value)) (safe-response-copy (cdr value))))
    ((or number character symbol) value)
    (t nil)))

(defun presentation-metadata (object fields)
  "Project an exact allowlist of scalar metadata fields from a JSON object."
  (let ((out (obj)))
    (dolist (key fields out)
      (multiple-value-bind (value present) (when (hash-table-p object) (gethash key object))
        (when (and present (or (stringp value) (numberp value) (member value '(t :false :true :null))))
          (setf (gethash key out) (safe-response-copy value)))))))

(defun presentation-map (function object)
  "Project a map keyed by a resource identifier, not by field name."
  (let ((out (obj)))
    (dolist (name (keys object) out)
      (when (stringp name)
        (setf (gethash (copy-seq name) out) (funcall function (getv object name)))))))

(defun safe-identifiers (value)
  (when (and (vectorp value) (not (stringp value)))
    (map 'vector #'copy-seq (remove-if-not #'stringp value))))

(defun safe-result-copy (result)
  (make-result :data (safe-response-copy (result-data result))
               :view (result-view result)
               :title (safe-response-copy (result-title result))
               :fields (safe-response-copy (result-fields result))
               :rows (if (eq (result-view result) :sections)
                         (mapcar #'safe-result-copy (result-rows result))
                         (safe-response-copy (result-rows result)))
               :message (safe-response-copy (result-message result))
               :dividers (safe-response-copy (result-dividers result))))