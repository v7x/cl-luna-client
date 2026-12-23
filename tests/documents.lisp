(in-package #:luna)

(defun test-documents ()
  (let* ((raw "role: os
count: 02
save: no
bootloader: no
devices: [/dev/sda]
volumes: [/, /boot/efi, [ext4, /usr/local, 10.5G], {provider: memory}]")
         (json (canonical-document "disklayout" raw))
         (record (getv (decode-json json) "sets" 0)))
    (assert (equal json (canonical-document "disklayout" (document-yaml json))))
    (assert (equal json (canonical-document "disklayout" json)))
    (assert (= 2 (getv record "count")))
    (assert (eq :false (getv record "save")))
    (assert (equal "no" (getv record "bootloader")))
    (assert (equal "manual" (getv record "selection")))
    (assert (equal "600M" (getv record "volumes" 1 "size")))
    (assert (equal "usr-local" (getv record "volumes" 2 "name")))
    (assert (equal "root2" (getv record "volumes" 3 "name")))
    (assert (equal "80%" (getv record "volumes" 3 "size"))))
  (assert (equal (canonical-document "mounts" "mounts: [{path: /x, mode: 0755}]")
                 "{\"mounts\":[{\"mode\":\"0755\",\"path\":\"/x\"}],\"version\":1}"))
  (assert (equal "0755" (getv (mount-entry "{path: /x, mode: 0755}") "mode")))
  (dolist (raw '("" "[]" "{" "x: &a [*a]" "{<<: {}}" "{a: null, a: b}" "x: !bad word"
                 "save: 0" "version: no" "sets: [{}]" "volumes: [/boot]"
                 "{role: os, volumes: [[/, xfs, ext4]]}" "{role: os, volumes: [[1G]]}"
                 "---
x: 1
---
x: 2"))
    (assert (handler-case (progn (canonical-document "disklayout" raw) nil) (luna-error () t))))
  (dolist (input '(("mounts" "missing.yml") ("options" "/missing/path") ("comment" "é")))
    (assert (handler-case (progn (apply #'quick-field input) nil) (luna-error () t))))
  (assert (equal "/ /boot" (decode-content (quick-field "grab_filesystems" "/ /boot"))))
  (let* ((fields (obj "comment" :false "debug" "y" "interfaces"
                      (vector (obj "interface" "eth0" "options" "cert=/a.yaml" "dhcp" "n"))))
         (copy (prepare-fields nil nil nil fields)))
    (assert (equal "cert=/a.yaml" (getv fields "interfaces" 0 "options")))
    (assert (equal "cert=/a.yaml" (decode-content (getv copy "interfaces" 0 "options"))))
    (assert (eq :false (getv copy "interfaces" 0 "dhcp")))
    (assert (eq t (getv copy "debug")))
    (assert (null (getv copy "comment"))))
  (let ((*doc-editor* (lambda (file) (assert (equal "/wA=" (quick-field "content" file))))))
    (assert (equal "/wA=" (edit-field "content" "/wA="))))
  (let* ((calls 0) (last-file nil) (*error-output* (make-broadcast-stream))
         (*doc-retry* (constantly t))
         (*doc-editor*
           (lambda (file)
             (setf last-file file)
             (case (incf calls)
               (1 (doc-write-file file "["))
               (2 (assert (search "# luna: refused:" (uiop:read-file-string file)))
                  (doc-write-file file "mounts: []"))
               (3 (assert (search "# luna: refused: bad mount" (uiop:read-file-string file))))))))
    (call-with-prepared-fields
     nil nil nil (obj "mounts" t)
     (lambda (payload)
       (when (= calls 2) (error 'daemon-error :status 400 :message "bad mount"))
       (assert (equal "{\"mounts\":[],\"version\":1}" (decode-content (getv payload "mounts"))))))
    (assert (= 3 calls))
    (assert (not (probe-file last-file))))
  t)
