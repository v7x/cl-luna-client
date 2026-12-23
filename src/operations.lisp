(in-package #:luna)

;; Each row names a path prefix, then explicitly classified suffixes. See
;; .agent-docs/luna-operation-classes.md for the handler review.
(defparameter *operation-classes*
  '(("access" :read ("whoami")
              :admin ("login" "logout" "chmod" "chgrp" "chown" "addusergroup"
                      "removeusergroup" "addowner" "removeowner"))
    ("biosconfig" :read ("list" "show" "status") :write ("change" "clone" "rename")
                  :admin ("remove"))
    ("bmcsetup" :read ("list" "show" "member") :admin ("add" "change" "clone" "rename" "remove"))
    ("boot" :read ("status"))
    ("cloud" :read ("list" "show") :write ("add" "change") :admin ("remove"))
    ("cluster" :read ("show" "showmounts") :admin ("addmount" "removemount" "change"))
    ("control power" :read ("status") :admin ("on" "off" "reset" "cycle"))
    ("control sel" :read ("list") :admin ("clear"))
    ("control chassis" :admin ("identify" "noidentify"))
    ("control nextboot" :read ("status") :admin ("bios" "clear"))
    ("control redfish" :admin ("upload" "setting"))
    ("firmwarecatalog" :read ("list" "show" "status") :write ("rename")
                       :admin ("add" "change" "remove"))
    ("group" :read ("list" "show" "showdisklayout" "showmounts" "member" "listinterface"
                    "showinterface")
             :write ("rename" "changeinterface" "renameinterface" "addmount")
             :admin ("add" "change" "clone" "remove" "removemount" "removeinterface"
                     "assignprofile" "unassignprofile" "ospush" "biospush" "firmwarepush"))
    ("monitor" :read ("status" "queue"))
    ("network" :read ("list" "show" "reserve" "ipinfo" "nextip")
               :write ("add" "change" "rename") :admin ("remove"))
    ("network dns" :read ("list") :write ("add" "change") :admin ("remove"))
    ("network route" :read ("list" "show") :write ("add" "change") :admin ("remove"))
    ("node" :read ("list" "show" "listinterface" "showinterface" "listinventory" "showinventory"
                   "showdisklayout" "showmounts")
            :write ("rename" "changeinterface" "renameinterface" "addmount" "refreshinventory" "biosgrab")
            :admin ("add" "change" "clone" "remove" "removeinterface" "removemount"
                    "assignprofile" "unassignprofile" "osgrab" "ospush" "biospush" "firmwarepush" "setupredfish"))
    ("osimage" :read ("list" "show" "member" "tag" "tag show")
               :admin ("add" "change" "rename" "tag change" "clone" "remove" "pack" "cancel"
                       "updatecerts" "kernel" "tag remove"))
    ("otherdev" :read ("list" "show") :write ("add" "change" "clone" "rename") :admin ("remove"))
    ("profile" :read ("list" "show" "status" "member")
               :admin ("add" "change" "clone" "rename" "remove" "addfile" "changefile" "removefile"))
    ("redfishsetup" :read ("list" "show" "member")
                    :admin ("add" "change" "clone" "rename" "remove" "addaccount" "changeaccount" "removeaccount"))
    ("secrets" :read ("list"))
    ("secrets list" :read ("node" "group" "cluster"))
    ("secrets show" :read ("node" "group" "cluster"))
    ("secrets add" :admin ("node" "group" "cluster"))
    ("secrets change" :admin ("node" "group" "cluster"))
    ("secrets clone" :admin ("node" "group" "cluster"))
    ("secrets remove" :admin ("node" "group" "cluster"))
    ("service dhcp" :read ("status") :admin ("start" "stop" "restart" "reload"))
    ("service dns" :read ("status") :admin ("start" "stop" "restart" "reload"))
    ("switch" :read ("list" "show" "listinterface" "showinterface")
              :write ("changeinterface" "renameinterface")
              :admin ("add" "change" "clone" "rename" "remove" "removeinterface"))
    ("user" :read ("list" "show" "access") :admin ("add" "change" "rename" "remove"))
    ("usergroup" :read ("list" "show" "access" "member" "map")
                 :admin ("add" "change" "rename" "remove" "addmember" "removemember"
                         "addmap" "removemap"))))

(defparameter *operation-aliases*
  '((("cluster") ("cluster" "show"))
    (("network" "dns") ("network" "dns" "list"))
    (("network" "route") ("network" "route" "list"))))

(defstruct (operation (:constructor %make-operation (path class arguments))
                      (:conc-name %operation-))
  (path nil :read-only t)
  (class nil :read-only t)
  (arguments nil :read-only t))

(defun operation-path (operation)
  "Return a fresh copy of the canonical invocation path."
  (mapcar #'copy-seq (%operation-path operation)))

(defun operation-class (operation)
  "Return the exact class of OPERATION, independent of any client ceiling."
  (%operation-class operation))

(defun copy-operation-metadata (value)
  (typecase value
    (hash-table
     (let ((copy (make-hash-table :test 'equal)))
       (maphash (lambda (k v) (setf (gethash (copy-seq k) copy) (copy-operation-metadata v))) value)
       copy))
    (string (copy-seq value))
    (vector (map 'vector #'copy-operation-metadata value))
    (t value)))

(defun operation-arguments (operation)
  "Return fresh grammar action records, from global scope to leaf order.
Each record is a string-keyed JSON object. Help and version are not invocation
arguments. Controller-specific flags require discovery and are not listed."
  (mapcar #'copy-operation-metadata (%operation-arguments operation)))

(defun operation-grammar-arguments (grammar path)
  (labels ((visit (node words)
             (unless node (error "Classified Luna operation missing from grammar: ~S" path))
             (append (loop for action in (items (getv node "actions"))
                           unless (or (equal (getv action "action") "_HelpAction") (getv action "version"))
                             collect action)
                     (when words (visit (getv node "children" (first words)) (rest words))))))
    (visit grammar path)))

(defun build-operation-registry (grammar)
  (let ((registry (make-hash-table :test 'equal)) canonical)
    (dolist (row *operation-classes*)
      (destructuring-bind (prefix &rest classes) row
        (loop for (class suffixes) on classes by #'cddr do
          (unless (member class '(:read :write :admin)) (error "Invalid Luna class: ~S" class))
          (dolist (suffix suffixes)
            (let* ((path (append (split #\Space prefix) (split #\Space suffix)))
                   (descriptor (%make-operation path class (operation-grammar-arguments grammar path))))
              (when (gethash path registry) (error "Duplicate Luna operation: ~S" path))
              (push descriptor canonical)
              (setf (gethash path registry) descriptor))))))
    (dolist (alias *operation-aliases*)
      (destructuring-bind (path target) alias
        (operation-grammar-arguments grammar path)
        (when (gethash path registry) (error "Duplicate Luna operation alias: ~S" path))
        (unless (gethash target registry) (error "Unregistered Luna alias target: ~S" target))
        (setf (gethash path registry) (gethash target registry))))
    (values registry (sort canonical #'string< :key (lambda (op) (join " " (%operation-path op)))))))

(defparameter *operation-registry-state*
  (multiple-value-list
   (build-operation-registry
    (decode-json (uiop:read-file-string
                  (asdf:system-relative-pathname :cl-luna-client "data/grammar.json") :external-format :utf-8)))))

(defun operations (&key class)
  "Return canonical descriptors in path order. CLASS is an exact filter, not a ceiling."
  (when (and class (not (member class '(:read :write :admin))))
    (error 'type-error :datum class :expected-type '(member nil :read :write :admin)))
  (loop for op in (second *operation-registry-state*)
        when (or (null class) (eq class (operation-class op))) collect op))

(defun find-operation (path)
  "Resolve a full invocation path (a nonempty list of strings), or return NIL."
  (when (and (consp path) (ignore-errors (list-length path)) (every #'stringp path))
    (gethash (mapcar #'string-downcase path) (first *operation-registry-state*))))
