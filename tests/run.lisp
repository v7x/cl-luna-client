(in-package #:luna)

(defun run-tests ()
  (let ((suites '(test-core test-json test-http test-diagnostics test-grammar test-tables
                  test-documents test-mounts test-records test-jobs test-identity test-secrets
                  test-hardware test-nodes test-images test-network test-completion
                  http-test-agent-auth test-agent-client test-agent-operations test-agent-server
                  test-coverage test-operations test-policy test-cli-policy test-oracle)))
    (dolist (suite suites)
      (format t "~&Running ~A~%" suite)
      (funcall suite))
    (format t "~&~D suites passed.~%" (length suites))))
