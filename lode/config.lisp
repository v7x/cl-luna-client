(in-package #:luna-lode)

;; Only the host has application packages. Verification loads these definitions too.
(defun host (name &rest args)
  (apply #'uiop:symbol-call :autolith name args))

(defun settings-error (message)
  (error 'luna:usage-error :message message))

(defun settings-pathname ()
  ;; During startup the declaration may precede the current application.
  (let* ((configuration (uiop:symbol-call :setinka :configuration-current))
         (declaration (host :lode-declaration-find "luna"))
         (path (and declaration (host :lode-declaration-pathname declaration))))
    (merge-pathnames
     "luna.sexp"
     (cond (configuration (uiop:symbol-call :setinka :config :config-root configuration))
           ((and path (eq :user (host :lode-declaration-registration-source declaration))
                 (not (equal ".autolith" (car (last (pathname-directory path))))))
            (uiop:pathname-directory-pathname path))
           (t (settings-error "Declare Luna in the global Autolith init.lisp."))))))

(defstruct profile name directory policy inputs)

(defmethod print-object ((profile profile) stream)
  (print-unreadable-object (profile stream :type t)
    (write-string (profile-name profile) stream)))

(defstruct settings mode profile profiles)
(defvar *settings* nil)
(defvar *settings-file* nil)
(defvar *settings-lock* (sb-thread:make-mutex :name "Luna configuration"))

(defun settings ()
  (or *settings* (settings-error "Luna lode is inactive.")))

(defun lookup-profile (name config)
  (find name (settings-profiles config) :key #'profile-name :test #'equal))

(defun find-profile (name)
  "Resolve an explicit tool profile against one validated snapshot."
  (or (lookup-profile name (settings)) (settings-error "Unknown Luna profile.")))

(defun check-options (options keys)
  (unless (and (listp options) (evenp (length options)))
    (settings-error "Expected Luna setting/value pairs."))
  (loop for (key) on options by #'cddr do
    (unless (member key keys) (settings-error "Unknown or duplicate Luna setting."))
    (setf keys (remove key keys))))

(defun public-name (value)
  (let ((name (if (keywordp value) (string-downcase value) value)))
    (unless (and (stringp name) (plusp (length name))
                 (every (lambda (ch) (or (char<= #\a ch #\z) (char<= #\A ch #\Z)
                                         (char<= #\0 ch #\9) (find ch "_.-"))) name))
      (settings-error "Use letters, digits, underscores, dots or hyphens in Luna names."))
    name))

(defun checked-local-path (value &key directory)
  ;; Validate syntax only. Authorization precedes any probe of the target.
  (unless (and (stringp value) (uiop:string-prefix-p "/" value)
               (every #'graphic-char-p value)
               (not (find #\\ value))
               (not (search "//" value))
               (not (intersection '("." "..") (uiop:split-string value :separator "/")
                                  :test #'equal))
               (not (wild-pathname-p value))
               (or directory (not (uiop:directory-pathname-p value))))
    (settings-error "Expected an absolute, literal local Luna path."))
  (if directory (uiop:ensure-directory-pathname value) value))

(defun parse-inputs (entries)
  (let ((inputs nil))
    (dolist (entry entries (nreverse inputs))
      (unless (and (consp entry) (= 2 (length entry)) (stringp (first entry)))
        (settings-error "Expected Luna input pairs of name and file path strings."))
      (let ((name (public-name (first entry))))
        (when (assoc name inputs :test #'equal) (settings-error "Duplicate Luna input."))
        (push (cons name (checked-local-path (second entry))) inputs)))))

(defun parse-profile (entry)
  (unless (and (consp entry) (keywordp (first entry)))
    (settings-error "Expected a Luna profile beginning with a keyword."))
  (let* ((name (public-name (first entry))) (options (rest entry))
         (native (equal name "native")))
    (when (equal name "reset") (settings-error "The Luna profile :reset is reserved."))
    (check-options options (if native '(:policy :inputs) '(:directory :policy :inputs)))
    (let ((policy (getf options :policy :write)))
      (unless (member policy '(:read :write :admin)) (settings-error "Invalid Luna policy."))
      (make-profile :name name :policy policy
                    :directory (unless native
                                 (checked-local-path (getf options :directory) :directory t))
                    :inputs (parse-inputs (getf options :inputs))))))

(defun parse-settings (options)
  (check-options options '(:mode :profile :profiles))
  (let* ((mode (getf options :mode :read))
         (default (getf options :profile :native))
         (profiles (mapcar #'parse-profile (getf options :profiles '((:native)))))
         (names (mapcar #'profile-name profiles)))
    (unless (member mode '(:read :write :admin)) (settings-error "Invalid Luna mode."))
    (unless (= (length names) (length (remove-duplicates names :test #'equal)))
      (settings-error "Duplicate Luna profile."))
    (unless (and (keywordp default) (member (public-name default) names :test #'equal))
      (settings-error "Select a configured default Luna :profile."))
    (make-settings :mode mode :profile (public-name default) :profiles profiles)))

(defun load-settings (file &key optional)
  (handler-case
      (with-open-file (stream file :if-does-not-exist (if optional nil :error))
        (unless stream (return-from load-settings (parse-settings nil)))
        (let ((*read-eval* nil) (*readtable* (copy-readtable nil)) (*package* (find-package :cl)))
          ;; Also disallow reader constructors, feature tests and circular data.
          (set-macro-character #\# (lambda (stream char)
                                    (declare (ignore stream char))
                                    (settings-error "Reader dispatch is disabled in luna.sexp.")))
          (let ((options (read stream)))
            (unless (and (consp options) (eq stream (read stream nil stream)))
              (settings-error "Expected a single property list in luna.sexp."))
            (parse-settings options))))
    (luna:usage-error (e) (error e))
    (error () (settings-error "Cannot read Luna settings. Check luna.sexp."))))

(defun reload-settings ()
  ;; Publish only after validation. A missing file on reload is not a reset.
  (sb-thread:with-mutex (*settings-lock*)
    (setf *settings* (load-settings *settings-file* :optional (null *settings*)))))
