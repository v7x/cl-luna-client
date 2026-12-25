(in-package #:luna-lode)

;; Don't let a login/logout switch the token halfway through another
;; conversation's operation. Unrelated targets can proceed independently.
(defvar *target-locks* (make-hash-table :test 'equal :synchronized t :weakness :value))

(defun target-lock ()
  (let ((key (namestring (luna::personal-directory))))
    (sb-ext:with-locked-hash-table (*target-locks*)
      (or (gethash key *target-locks*)
          (setf (gethash key *target-locks*) (sb-thread:make-mutex))))))

(defun existing-settings (file)
  (when (luna::http-existing-p file)
    (or (luna::read-ini file) (luna::fail "Cannot read existing Luna configuration"))))

(defun target-login (profile invocation)
  ;; The operator supplies one complete identity, including the endpoint and
  ;; its trust settings. No model-provided value is used for authentication.
  (let* ((source (cdr (assoc "login" (profile-inputs profile) :test #'equal)))
         (api (or (and source (luna:getv (luna::read-ini source) "API"))
                  (require-input "login")))
         (name (luna:arg invocation "username"))
         (file (luna::personal-ini))
         (cache (luna::personal-token))
         (ini (or (existing-settings file) (luna:obj)))
         (current (or (luna:getv ini "API")
                      (and luna::*controller-directory*
                           (luna:getv (existing-settings (luna::controller-ini)) "API")))))
    (luna::http-settings api)
    (when (and (luna::truth name) (not (equal name (luna:getv api "USERNAME"))))
      (luna::fail "Requested username does not match the approved login input"))
    (when current
      (luna::require-native-authentication current)
      (unless (and (equal (string-right-trim "/" (or (luna:getv current "ENDPOINT") ""))
                          (string-right-trim "/" (luna:getv api "ENDPOINT")))
                   (equal (luna:getv current "CA_FILE") (luna:getv api "CA_FILE")))
        (luna::fail "Login input does not match the configured Luna target")))
    (let ((token (luna::http-fetch-token api)))
      (luna::http-private-directory :create t)
      (luna::http-unlink cache)
      (luna::save-login ini api file cache token))))

(defun target-client (profile)
  ;; Only configuration is read here. Handle transport errors separately once
  ;; a request may have reached the daemon.
  (handler-case (luna:http-client :policy (profile-policy profile))
    (luna::invalid-luna-password (e) (error e))
    (luna:luna-error ()
      (error 'input-required :message "Configure verified HTTPS and local Luna credentials for this profile."))))

(defun call-with-target (profile invocation function)
  "Run one authorized operation with a strictly verified, profile-local client."
  (when (eq :broker (profile-credential-source profile))
    (let ((luna::*read-display-preferences* nil))
      (return-from call-with-target (funcall function (luna::broker-client profile)))))
  (let* ((directory (profile-directory profile))
         (luna::*strict-http* t)
         (luna::*personal-directory* (if directory (uiop:ensure-directory-pathname directory)
                                        (luna::personal-directory)))
         ;; Only native Luna can discover the controller account.
         (luna::*controller-directory* (unless directory luna::*controller-directory*))
         (path (luna:invocation-path invocation)))
    (sb-thread:with-mutex ((target-lock))
      (luna::check-operation-deadline)
      (cond ((equal path '("access" "login")) (target-login profile invocation))
            ((equal path '("access" "logout")) (luna::logout invocation))
            (t (funcall function (target-client profile)))))))
