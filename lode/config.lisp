(in-package #:luna-lode)

;; Only the host has application packages. Verification loads these definitions too.
(defun host (name &rest args)
  (apply #'uiop:symbol-call :autolith name args))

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

(defvar *settings* nil)
(defvar *settings-file* nil)
(defvar *settings-lock* (sb-thread:make-mutex :name "Luna configuration"))

(defun settings ()
  (or *settings* (settings-error "Luna lode is inactive.")))

(defun find-profile (name)
  "Resolve an explicit tool profile against one validated snapshot."
  (or (lookup-profile name (settings)) (settings-error "Unknown Luna profile.")))

(defun reload-settings ()
  ;; Publish only after validation. A missing file on reload is not a reset.
  (sb-thread:with-mutex (*settings-lock*)
    (setf *settings* (load-settings *settings-file* :optional (null *settings*)))))
