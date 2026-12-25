(in-package #:luna-lode)

(defun test-settings-reload ()
  (let ((previous (settings)))
    (dolist (invalid '("(:mode :write :mode :admin)" "(:mode #.:read)" "(:mode :read) ()"
                       "(:profile :missing)" "(:profiles ((:native) (:native)))"
                      "(:profiles ((:native :credential-source :unknown)))"
                      "(:profiles ((:native :socket \"/tmp/test.sock\")))"
                      "(:profiles ((:native) (:lab :credential-source :broker)))"
                      "(:profiles ((:native) (:lab :credential-source :broker :socket \"/test\" :directory \"/ini/\")))"
                       "(:profiles ((:native) (:lab :credential-source :broker :socket \"/test\" :inputs ((\"login\" \"/login\")))))"
                       "(:profiles ((:native :password 1)))"
                       "(:profiles ((:native :inputs ((\"login\" \"../login\")))))"
                       "(:profiles ((:native :inputs ((\"x\" \"/tmp/x*\")))))"
                       "(:profiles ((:native :inputs ((\"x\" \"/tmp/x\") (\"x\" \"/tmp/y\")))))"
                       "(:profile :east :profiles ((:east :directory \"relative\")))"))
      (uiop:with-temporary-file (:stream out :pathname file)
        (write-string invalid out)
        :close-stream
        (let ((*settings-file* file))
          (assert (handler-case (progn (reload-settings) nil) (luna:usage-error () t)))
          (assert (eq previous (settings)))))))
  (uiop:with-temporary-file (:stream out :pathname file)
    (write-string "(:mode :write)" out)
    :close-stream
    (let ((*settings-file* file)) (reload-settings)))
  (assert (eq :write (profile-policy (find-profile "native"))))
  (assert (null (profile-directory (find-profile "native"))))
  (assert (handler-case (progn (find-profile "west") nil) (luna:usage-error () t))))

(defun test-concurrent-intent ()
  (let ((table *overrides*) (config *settings*))
    (flet ((select-intent (id mode profile)
             (let ((*overrides* table) (*settings* config))
               (set-conversation-settings id :mode mode :profile profile))))
      (let ((a (sb-thread:make-thread #'select-intent :arguments '("a" :write :west)))
            (b (sb-thread:make-thread #'select-intent :arguments '("b" :admin "east"))))
        (sb-thread:join-thread a)
        (sb-thread:join-thread b)))
    (assert (equal '(:mode :write :profile "west") (conversation-settings "a")))
    (assert (equal '(:mode :admin :profile "east") (conversation-settings "b")))))

(defun test-luna-context ()
  ;; Only when running in a disposable host with the real context types.
  (let ((conversation (make-instance (find-symbol "CONVERSATION" :autolith)
                                     :identifier "child" :parent-identifier "parent"
                                     :pathname (merge-pathnames "removed-child.sexp" (uiop:temporary-directory)))))
    (flet ((context (name)
             (luna-context
              (make-instance (find-symbol "REQUEST-CONTEXT" :autolith)
                             :conversation conversation
                             :tool-namespaces (vector (host :json-object "name" name))))))
      (assert (null (context "other")))
      (let ((text (host :context-contribution-instruction (context "luna"))))
        (assert (search "profile=west" text))
        (assert (search "mode=admin" text))
        (assert (not (search "/private" text))))
      (conversation-settings "next" :parent-id "parent")
      (assert (null (gethash "child" *overrides*))))))

(defun test-commands ()
  (let* ((*overrides* (make-hash-table :test #'equal))
         (*settings* (parse-settings
                      '(:profile :east :profiles
                        ((:east :directory "/private/east/")
                         (:west :directory "/private/west" :policy :read
                                :inputs (("bmcsetup.change.password" "/private/input")))))))
         (west (find-profile "west")))
    (assert (equal #p"/private/west/" (profile-directory west)))
    (assert (equal '(("bmcsetup.change.password" . "/private/input")) (profile-inputs west)))
    (assert (eq :read (profile-policy west)))
    (funcall (activate (make-instance 'autolith-manager:runtime-context :data '(:lode-verification t))))
    (test-concurrent-intent)
    (set-conversation-settings "parent" :profile :west :mode :admin)
    (assert (handler-case (progn (set-conversation-settings "parent" :profile :missing :mode :read) nil)
              (luna:usage-error () t)))
    (assert (equal '(:mode :admin :profile "west") (conversation-settings "parent")))
    (conversation-settings "child" :parent-id "parent")
    (set-conversation-settings "parent" :profile :reset :mode :reset)
    (assert (equal '(:mode :read :profile "east") (conversation-settings "parent")))
    (assert (equal '(:mode :admin :profile "west") (conversation-settings "child" :parent-id "parent")))
    (when (and (find-package :autolith) (find-class (find-symbol "REQUEST-CONTEXT" :autolith) nil))
      (test-luna-context))
    (test-settings-reload)
    ;; Preserve a stale explicit selection rather than silently retargeting it.
    (assert (equal "west" (getf (conversation-settings "a") :profile)))
    (assert (equal '(:mode :write :profile "native")
                   (set-conversation-settings "a" :mode :reset :profile :reset))))
  t)
