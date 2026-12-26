(in-package #:luna)

(defun run-tests ()
  (let ((suites '(test-core test-json test-http test-diagnostics test-grammar test-tables
                  test-documents test-mounts test-records test-jobs test-identity test-secrets
                  test-hardware test-nodes test-images test-network test-completion
                  http-test-broker-auth test-broker-client test-broker-operations test-broker-server
                  test-broker-instance test-broker-control test-broker-console
                  test-coverage test-operations test-policy test-cli-policy test-oracle)))
    (dolist (suite suites)
      (format t "~&Running ~A~%" suite)
      (funcall suite))
    (format t "~&~D suites passed.~%" (length suites))))
