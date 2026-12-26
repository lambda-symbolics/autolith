(in-package #:autolith)

;;;; -- Optional Structural Product Boundary Tests --

(-> structural-tests--program () string)
(defun structural-tests--program ()
  "Return the configured real ast-grep executable or find it on the native PATH."
  (or (uiop:getenv "CLASTED_AST_GREP")
      *structural-program*
      (loop for directory in (uiop:getenv-pathnames "PATH" :ensure-directory t)
            when directory
              do (loop for name in '("ast-grep" "ast-grep.exe")
                       for candidate = (merge-pathnames name directory)
                       when (platform-executable-file-p *platform* candidate)
                         do (return-from structural-tests--program (uiop:native-namestring candidate))))
      (error 'structural-workspace-error
             :code    ':unavailable
             :message "Set CLASTED_AST_GREP or put a real ast-grep executable on PATH for structural integration tests.")))

(-> structural-tests--fixture (function) t)
(defun structural-tests--fixture (function)
  "Run FUNCTION against an isolated ordinary workspace with explicitly approved backend execution."
  (with-test-configuration (configuration root)
    (let* ((configuration (configuration-copy configuration :working-directory root))
           (registry      (make-instance 'tool-registry))
           (commands      nil)
           (context       (make-instance
                           'tool-context :configuration configuration :registry registry :worker nil
                           :conversation (conversation-create configuration :identifier "structural")
                           :command-authorization-function
                           (lambda (command directory)
                             (declare (ignore directory))
                             (push command commands)
                             ':full-access))))
      (default-tools--register-workspace registry)
      (structural-register-tools registry :program (structural-tests--program))
      (unwind-protect
           (funcall function configuration registry context (lambda () commands))
        (tool-registry-close-runtime-state registry)))))

(-> structural-tests--call (tool-context string json-object) json-object)
(defun structural-tests--call (context operation arguments)
  "Invoke the registered tool and decode its bounded JSON result."
  (let ((result (tool-registry-execute-call
                 (tool-context-registry context)
                 (json-object "namespace" "structural" "name" operation
                              "arguments" (json-encode arguments)) context)))
    (test-assert (tool-result-success-p result) (format nil "structural invocation: ~A" (tool-result-content result)))
    (json-decode (tool-result-content result))))

(-> structural-tests--revision (tool-context string) string)
(defun structural-tests--revision (context uri)
  "Observe a workspace URI and retain its ordinary conversation-local revision handle."
  (let* ((resource    (resource-registry-resolve
                       (tool-registry-resource-registry (tool-context-registry context)) uri context))
         (observation (workspace-file--call-with-authorized-access
                       resource context ':read
                       :function (lambda () (resource-observe resource context)))))
    (resource-observation-state-alias
     (resource-observation-state-ensure (tool-context-conversation context) observation :visible-ranges nil))))

(-> structural-tests--arguments
    (string &key (:pattern string) (:replacement (option string)) (:apply-p boolean)) json-object)
(defun structural-tests--arguments (revision &key (pattern "foo($A)") replacement apply-p)
  "Build a request against a previously observed fixture revision."
  (let ((arguments (json-object "uri" "workspace:source.js" "base-revision" revision
                                "language" "javascript" "pattern" pattern)))
    (when replacement (setf (gethash "replacement" arguments) replacement))
    (when apply-p (setf (gethash "apply" arguments) t))
    arguments))

(-> test-structural-runtime-capability () null)
(defun test-structural-runtime-capability ()
  "Exercise optional registration, provider lookup, disabled runtime and required arguments."
  (structural-tests--fixture
   (lambda (configuration registry context commands)
     (declare (ignore configuration commands))
     (let ((status (structural-tests--call context "status" (json-object))))
       (test-assert (eq t (json-get status "configured")) "explicit backend capability"))
     (test-assert (plusp (length (tool-registry-provider-schemas registry))) "optional schemas project")
     (structural-register-tools registry :program nil)
     (test-assert (not (eq t (json-get (structural-tests--call context "status" (json-object)) "configured")))
                  "disabled runtime is observable")
     (let ((result (tool-registry-execute-call
                    registry (json-object "namespace" "structural" "name" "query" "arguments" "{}") context)))
       (test-assert (not (tool-result-success-p result)) "missing revision and query arguments fail at invocation"))
     (let ((tool (tool-registry-find registry "structural" "query")))
       (test-assert
        (handler-case
            (progn (tool-execute tool context (structural-tests--arguments "unobserved")) nil)
          (structural-workspace-error (condition)
            (eq ':unavailable (structural-workspace-error-code condition))))
        "disabled operation signals typed availability failure"))
     (let ((result (tool-registry-execute-call
                    registry (json-object "namespace" "structural" "name" "query"
                                          "arguments" (json-encode (structural-tests--arguments "unobserved"))) context)))
       (test-assert (eq ':unavailable (tool-result-error-code result))
                    "structural failure code survives ordinary invocation"))))
  nil)

(-> test-structural-real-query-and-publication () null)
(defun test-structural-real-query-and-publication ()
  "Test queries, previews and applied rewrites with the real ast-grep executable."
  (structural-tests--fixture
   (lambda (configuration registry context commands)
     (declare (ignore registry))
     (let* ((path      (test-write-text
                        (merge-pathnames "source.js" (config :working-directory configuration))
                        "const emoji = '😀'; foo(1); foo(2);"))
            (revision  (structural-tests--revision context "workspace:source.js"))
            (arguments (structural-tests--arguments revision))
            (first     (structural-tests--call context "query" arguments))
            (matches   (json-get first "matches")))
       (test-assert (and (equal "workspace:source.js" (json-get first "uri"))
                         (equal revision (json-get first "revision"))
                         (plusp (length matches))
                         (equal (json-get first "snapshot") (json-get (aref matches 0) "snapshot")))
                    "query rows identify the observed workspace snapshot")
       (let ((preview (structural-tests--call context "rewrite"
                                              (structural-tests--arguments revision :replacement "bar($A)")))
             (write   (structural-tests--arguments revision :replacement "bar($A)" :apply-p t)))
         (test-assert (equal "const emoji = '😀'; foo(1); foo(2);" (uiop:read-file-string path))
                      "a preview writes nothing")
         (test-assert (= 2 (length (json-get preview "edits"))) "the preview lists both edits")
         (let ((result (structural-tests--call context "rewrite" write)))
           (test-assert (and (= 1 (json-get result "resources"))
                             (= 2 (length (json-get result "edits"))))
                        "the result contains the number of written files and the edits"))
         (let ((published (uiop:read-file-string path)))
           (test-assert (equal "const emoji = '😀'; bar(1); bar(2);" published) "the file contains the rewrite")
           (test-assert (equal (json-get preview "preview") published) "the file is equal to the preview"))
         (test-assert (test-signals-p '(or tool-error cl-resources:resource-error)
                       (lambda () (tool-execute (tool-registry-find (tool-context-registry context) "structural" "rewrite")
                                                context write)))
                      "the revision is stale after the rewrite"))
       (test-assert (some (lambda (command) (search "--stdin" command)) (funcall commands))
                    "actual backend argv passed through command authorization"))))
  nil)

(-> test-structural-stale-revision () null)
(defun test-structural-stale-revision ()
  "Test that a changed file rejects queries and rewrites, including rewrites without matches."
  (structural-tests--fixture
   (lambda (configuration registry context commands)
     (declare (ignore commands))
     (let ((path (merge-pathnames "source.js" (config :working-directory configuration))))
       (flet ((rejected-p (operation arguments)
                "Return true if OPERATION signals an error for ARGUMENTS."
                (test-signals-p '(or tool-error cl-resources:resource-error)
                                (lambda ()
                                  (tool-execute (tool-registry-find registry "structural" operation)
                                                context arguments)))))
         (test-write-text path "foo(1);")
         (let ((revision (structural-tests--revision context "workspace:source.js")))
           (test-write-text path "changed(1);")
           (test-assert (rejected-p "query" (structural-tests--arguments revision)) "a stale query is rejected")
           (test-assert (rejected-p "rewrite" (structural-tests--arguments revision :replacement "bar($A)" :apply-p t))
                        "a stale rewrite is rejected"))
         ;; The file changes after the backend has read it.
         (structural-register-tools registry :program     (structural-tests--program)
                                             :cancelled-p (lambda () (test-write-text path "changed(1);") nil))
         (dolist (pattern '("foo($A)" "missing($A)"))
           (test-write-text path "foo(1);")
           (let ((revision (structural-tests--revision context "workspace:source.js")))
             (test-assert (rejected-p "rewrite" (structural-tests--arguments
                                                 revision :pattern pattern :replacement "bar($A)" :apply-p t))
                          "a change during the rewrite is rejected")
             (test-assert (equal "changed(1);" (uiop:read-file-string path))
                          "a rejected rewrite writes nothing")))))))
  nil)

(-> test-structural-authorization-cancellation-errors () null)
(defun test-structural-authorization-cancellation-errors ()
  "Exercise denied backend commands, cancellation, backend errors and resource bounds."
  (structural-tests--fixture
   (lambda (configuration registry context commands)
     (declare (ignore commands))
     (let* ((path      (test-write-text (merge-pathnames "source.js" (config :working-directory configuration)) "foo(1);"))
            (revision  (structural-tests--revision context "workspace:source.js"))
            (arguments (structural-tests--arguments revision :replacement "bar($A)"))
            (query     (tool-registry-find registry "structural" "query")))
       (dolist (decision '(:deny :sandboxed))
         (let ((denied (make-instance
                        'tool-context :configuration configuration :registry registry :worker nil
                         :conversation (tool-context-conversation context)
                         :command-authorization-function
                         (lambda (command directory)
                           (declare (ignore directory))
                           (if (uiop:string-prefix-p "structural -- " command)
                               ':full-access
                               decision)))))
            (test-assert (handler-case (progn (tool-execute query denied arguments) nil)
                           (structural-workspace-error (condition)
                             (eq ':authorization (structural-workspace-error-code condition))))
                         "unsandboxed backend requires full-access approval")))
       (structural-register-tools registry :program (structural-tests--program) :cancelled-p (lambda () t))
       (test-assert
        (handler-case
            (progn (tool-execute (tool-registry-find registry "structural" "rewrite") context arguments) nil)
          (structural-workspace-error (condition)
            (eq ':cancelled (structural-workspace-error-code condition)))) "a cancelled backend call has a typed error")
       (structural-register-tools registry :program (structural-tests--program))
       (let ((*structural-maximum-bytes* 2))
         (test-assert (test-signals-p '(or tool-error cl-resources:resource-error) (lambda () (tool-execute query context arguments))) "bounded source snapshot"))
       (structural-register-tools registry :program (uiop:native-namestring (merge-pathnames "missing-ast-grep" (config :working-directory configuration))))
       (test-assert (test-signals-p '(or tool-error cl-resources:resource-error)
                     (lambda () (tool-execute (tool-registry-find registry "structural" "query") context arguments))) "missing executable rejected")
       (test-assert (equal "foo(1);" (uiop:read-file-string path)) "failed operations publish no source"))))
  nil)

(-> test-structural-no-match-and-apply-cancellation () null)
(defun test-structural-no-match-and-apply-cancellation ()
  "Test that rewrites without matches and cancelled rewrites write nothing."
  (structural-tests--fixture
   (lambda (configuration registry context commands)
     (declare (ignore registry commands))
     (let* ((path     (test-write-text (merge-pathnames "source.js" (config :working-directory configuration)) "foo(1);"))
            (revision (structural-tests--revision context "workspace:source.js"))
            (result   (structural-tests--call
                       context "rewrite"
                       (structural-tests--arguments revision :pattern "missing($A)" :replacement "bar($A)" :apply-p t))))
       (test-assert (= 0 (json-get result "resources")) "a rewrite without matches writes no file")
       (multiple-value-bind (resource snapshot) (structural--snapshot context "workspace:source.js" revision)
         (let ((plan (clasted:rewrite (structural--backend context (structural-tests--program)) snapshot
                                      :language "javascript" :pattern "foo($A)" :replacement "bar($A)")))
           (test-assert (handler-case
                            (progn (structural--publish context resource plan :cancelled-p (lambda () t)) nil)
                          (structural-workspace-error (condition)
                            (eq ':cancelled (structural-workspace-error-code condition))))
                        "a cancelled rewrite has a typed error")))
       (test-assert (equal "foo(1);" (uiop:read-file-string path)) "the file is unchanged"))))
  nil)

(-> test-structural-external-path-authority () null)
(defun test-structural-external-path-authority ()
  "Authorize out-of-root source, executable and publication paths independently through ordinary boundaries."
  (structural-tests--fixture
   (lambda (configuration registry original commands)
     (declare (ignore commands))
     (let* ((root          (config :working-directory configuration))
            (workspace     (merge-pathnames "workspace/" root))
            (configuration (configuration-copy configuration :working-directory workspace :source-root workspace))
            (source        (test-write-text (merge-pathnames "external.js" root) "foo(1);"))
            (uri           (concatenate 'string "workspace:" (workspace-file--encode-identifier (uiop:native-namestring source))))
            (phase         ':allow)
            (requests      nil)
            (context       (make-instance
                            'tool-context :configuration configuration :registry registry :worker nil
                            :conversation (tool-context-conversation original)
                            :command-authorization-function
                            (lambda (command directory)
                              (declare (ignore directory))
                              (push command requests)
                              (if (or (and (eq phase ':deny-read) (uiop:string-prefix-p "resource.read --" command))
                                      (and (eq phase ':deny-program) (uiop:string-prefix-p "structural --" command))
                                      (and (eq phase ':deny-edit) (uiop:string-prefix-p "resource.edit --" command)))
                                  ':deny ':full-access)))))
       (ensure-directories-exist workspace)
       (let* ((revision  (structural-tests--revision context uri))
              (arguments (structural-tests--arguments revision))
              (query     (tool-registry-find registry "structural" "query"))
              (rewrite   (tool-registry-find registry "structural" "rewrite")))
         (setf (gethash "uri" arguments) uri
               phase ':deny-read)
         (test-assert (test-signals-p '(or tool-error cl-resources:resource-error) (lambda () (tool-execute query context arguments)))
                      "external source needs ordinary read approval")
         (setf phase ':deny-program)
         (test-assert (test-signals-p '(or tool-error cl-resources:resource-error) (lambda () (tool-execute query context arguments)))
                      "external executable path needs structural path approval")
         (test-assert (not (some (lambda (command) (search "--stdin" command)) requests))
                      "path denials happen before backend invocation")
         (setf phase ':allow)
         (test-assert (= 1 (length (json-get (structural-tests--call context "query" arguments) "matches")))
                      "approved external source and program queried")
         (setf (gethash "replacement" arguments) "bar($A)"
               phase ':deny-edit)
         (test-assert (equal "bar(1);" (json-get (structural-tests--call context "rewrite" arguments) "preview"))
                      "a preview needs read approval only")
         (setf (gethash "apply" arguments) t)
         (test-assert (test-signals-p '(or tool-error cl-resources:resource-error)
                       (lambda () (tool-execute rewrite context arguments)))
                      "an applied rewrite needs edit approval")
         (test-assert (equal "foo(1);" (uiop:read-file-string source)) "a denied rewrite writes nothing")
         (setf phase ':allow)
         (structural-tests--call context "rewrite" arguments)
         (test-assert (equal "bar(1);" (uiop:read-file-string source)) "an approved rewrite writes the external file")
         (test-assert (every (lambda (prefix)
                               (some (lambda (command) (uiop:string-prefix-p prefix command)) requests))
                             '("resource.read --" "resource.edit --" "structural --"))
                      "all path approvals use their ordinary operation names")))))
  nil)

(-> test-structural-lode-lifecycle () null)
(defun test-structural-lode-lifecycle ()
  "Test activation and deactivation on existing and future registries."
  (with-test-configuration (configuration root)
    (declare (ignore root))
    (let ((system "autolith-structural")
          (early  (make-instance 'tool-registry))
          (late   (make-instance 'tool-registry)))
      (unwind-protect
           (progn
             (lode-apply-installations early configuration)
             (test-assert (null (tool-registry-find early "structural" "query"))
                          "loading code alone does not publish structural tools")
             (let* ((run        (lode-activate system :registry early :configuration configuration))
                    (early-tool (tool-registry-find early "structural" "query")))
               (test-assert (eq ':active (autolith-manager:run-status run))
                            (format nil "manifest activates: ~A" (autolith-manager:run-entry-error run)))
               (lode-apply-installations late configuration)
               (test-assert (and early-tool (tool-registry-find late "structural" "query"))
                            "both registries receive structural tools")
               (test-assert (null (lode-deactivate run :registry early)) "deactivation drains cleanly"))
             (test-assert (and (null (tool-registry-find early "structural" "query"))
                               (null (tool-registry-find late "structural" "query")))
                          "deactivation removes tools from both registries"))
        (when-let ((run (lode-run-for system)))
          (when (eq ':active (autolith-manager:run-status run))
            (lode-deactivate run :registry early)))
        (tool-registry-close-runtime-state late)
        (tool-registry-close-runtime-state early))))
  nil)

(define-test-suite structural
  test-structural-lode-lifecycle
  test-structural-runtime-capability
  test-structural-real-query-and-publication
  test-structural-stale-revision
  test-structural-authorization-cancellation-errors
  test-structural-no-match-and-apply-cancellation
  test-structural-external-path-authority)
