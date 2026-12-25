(in-package #:luna)

(defun broker-invoke (client request)
  "Forward one exchange. Only the trusted transport supplies the origin and token."
  (handler-case
      (let ((response (send-request (client-transport client) request)))
        (encode-json (obj "status" "ok" "http" (response-status response)
                          "body" (response-body response))))
    ;; Strict HTTP raises on authorization failures and server errors. Preserve
    ;; their status without relaying diagnostic text, headers or raw conditions.
    (daemon-error (e) (encode-json (obj "status" "failed" "http" (error-status e))))
    (error () "{\"status\":\"failed\"}")))
