;;; Run by tests/check-host.sh, once per fresh process. The 0.78 release
;;; bootstrap resets ASDF's source registry when loading locked dependencies.
(require :asdf)
(pushnew ".qlot" asdf::*default-source-registry-exclusions* :test #'equal)
(let ((root (pathname (uiop:getenv "AUTOLITH_SOURCE_ROOT")))
      (*compile-verbose* nil) (*load-verbose* nil))
  (load (merge-pathnames "script/roots.lisp" root))
  (assert (autolith-script-load-dependencies (pathname (first (uiop:command-line-arguments)))))
  (autolith-script-configure-locked-cffi)
  (asdf:load-asd (merge-pathnames "autolith.asd" root))
  (asdf:load-system :autolith/clients))

(in-package :autolith)

(defparameter *stage* (second (uiop:command-line-arguments)))
(defparameter *export* (merge-pathnames "common-lisp/local-luna/" (user-homedir-pathname)))
(defparameter *host-config* (make-configuration :provider-validation-p nil))
(defparameter *host-registry* (make-instance 'tool-registry))
(defparameter *families*
  '("cluster" "cloud" "network" "osimage" "bmcsetup" "redfishsetup" "biosconfig"
    "firmwarecatalog" "switch" "otherdev" "group" "node" "secrets" "profile" "boot"
    "service" "control" "monitor" "user" "usergroup" "access"))

(defun run-operation (operation)
  ;; Same operation and keyword arguments as the application prompt commands.
  (funcall (lode-operation-handler (lode-operation-find operation))
           (make-instance 'lode-operation-context :configuration *host-config*
                                                  :registry *host-registry*)
           (unless (equal operation "list") '(:system "luna"))))

(defun check-registrations (active)
  (let* ((tools (tool-registry-canonical-names *host-registry*))
         (commands (loop for command in (application-command-list)
                         for name = (application-command-name command)
                         when (uiop:string-prefix-p "luna-" name) collect name))
         (context (loop for entry in (context-contributor-registrations)
                        when (eq (getf entry :source) (lode-registration-source "luna"))
                          collect (getf entry :identifier))))
    (assert (equal tools (when active (sort (loop for family in *families*
                                                 collect (format nil "luna.~A" family))
                                           #'string<))))
    (assert (equal (sort commands #'string<)
                   (when active '("luna-mode" "luna-profile" "luna-reload" "luna-status"))))
    (assert (equal context (when active '("luna"))))))

(defun check-install ()
  (assert (null (lode-state *host-config* "luna")))
  (let* ((checkout (make-instance 'lode-checkout :directory *export*))
         (manifest (lode-preflight *host-config* checkout "luna")))
    (assert (equal "luna" (getf (rest manifest) :name)))
    (assert (equal '("tool") (getf (rest manifest) :capabilities))))
  ;; Invalid host settings must not affect the isolated verification worker.
  (run-operation "install")
  (assert (eq :enabled (lode-state *host-config* "luna")))
  (multiple-value-bind (runs failures) (lode-startup *host-config* :registry *host-registry*)
    (assert (and (null runs) (= 1 (length failures))))
    (assert (eq :failed (autolith-manager:run-status (lode-run-for "luna")))))
  (check-registrations nil))

(user-init-load *host-config*)
(unless (equal *stage* "removed")
  (assert (equal (configuration-user-init-path *host-config*)
                 (lode-declaration-pathname (lode-declaration-find "luna"))))
  (assert (equal *export* (asdf:system-source-directory "cl-luna-client"))))

(when (equal *stage* "install")
  (check-install)
  (uiop:quit 0))

(multiple-value-bind (runs failures) (lode-startup *host-config* :registry *host-registry*)
  (assert (null failures) () "Autolith startup failed: ~A" failures)
  (if (member *stage* '("disabled" "removed") :test #'equal)
      (progn
        (assert (null runs))
        (check-registrations nil)
        (if (equal *stage* "disabled")
            (progn
              (assert (eq :disabled (lode-state *host-config* "luna")))
              (run-operation "uninstall"))
            (progn
              (assert (null (lode-declaration-find "luna")))
              (assert (null (asdf:find-system "luna" nil)))))
        (assert (null (lode-state *host-config* "luna")))
        (uiop:quit 0))
      (assert (= 1 (length runs)))))

;; Only read Luna symbols after the host loaded the plugin itself.
(defun call-family (family &rest args)
  (let* ((tool (tool-registry-find *host-registry* "luna" family))
         (context (make-instance 'tool-context :configuration *host-config*))
         (source (luna:encode-json (apply #'luna:obj args)))
         (result (tool-execute tool context (tool-decode-arguments tool source))))
    (luna:decode-json (tool-result-content result))))

(defun check-help (family)
  (let* ((overview (call-family family "help" t))
         (operations (luna:getv overview "operations")))
    (assert (equal family (luna:getv overview "family")))
    (assert (plusp (length operations)))
    (loop for summary across operations
          for name = (luna:getv summary "operation")
          for op = (luna:find-operation (cons family (uiop:split-string name :separator " ")))
          for help = (call-family family "help" t "operation" name)
          do (assert (equal family (luna:getv help "family")))
             (assert (equal name (luna:getv help "operation")))
             (assert (equal (string-downcase (luna:operation-class op)) (luna:getv help "class")))
             (assert (vectorp (luna:getv help "arguments"))))
    (length operations)))

(defun check-active ()
  (check-registrations t)
  (assert (equal *export* (asdf:system-source-directory "luna")))
  (assert (equal (truename (merge-pathnames "data/grammar.json" *export*))
                 (asdf:system-relative-pathname "cl-luna-client" "data/grammar.json")))
  (assert (search "luna" (run-operation "list")))
  (let ((info (run-operation "info")))
    (assert (= 233 (loop for family in *families*
                         do (assert (search (format nil "`luna.~A`" family) info))
                         sum (check-help family)))))
  (let ((result (call-family "control" "help" :false "profile" "offline" "operation" "power on")))
    (assert (equal "denied" (luna:getv result "status")) ()
            "False decoded as ~S. Denial response: ~S" (json-decode "false") (luna:encode-json result))))

(when (equal *stage* "activate")
  (load (merge-pathnames "lode/commands-tests.lisp" *export*))
  (assert (luna-lode::test-commands)))
(check-active)
(cond ((equal *stage* "activate")
       (run-operation "reload")
       (check-active))
      ((equal *stage* "restart")
       (dolist (operation '("deactivate" "activate" "deactivate"))
         (run-operation operation)
         (if (equal operation "activate") (check-active) (check-registrations nil))))
      (t (error "Unexpected stage ~S" *stage*)))
