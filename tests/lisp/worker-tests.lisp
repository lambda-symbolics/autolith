(in-package #:autolith)

;;;; -- Subsystem Tests --

(-> test--write-lisp-worker-text (pathname string) pathname)
(defun test--write-lisp-worker-text (pathname content)
  "Replace PATHNAME with exact UTF-8 CONTENT."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname
                          :direction         ':output
                          :if-exists         ':supersede
                          :if-does-not-exist ':create
                          :external-format   ':utf-8)
    (write-string content stream))
  pathname)

(-> test--write-lisp-worker-audit-system (pathname keyword) pathname)
(defun test--write-lisp-worker-audit-system (directory marker)
  "Write a source-audit ASDF system beneath DIRECTORY using MARKER."
  (let ((asd (merge-pathnames "autolith-worker-source-audit.asd" directory)))
    (test--write-lisp-worker-text
     asd
     (format nil
             "(asdf:defsystem #:autolith-worker-source-audit~%  :serial t~%  :components ((:file \"source\"))~%  :perform (asdf:test-op (operation component)~%             (declare (ignore operation component))~%             (setf cl-user::*autolith-worker-source-audit-tested* '~S)))~%"
             marker))
    (test--write-lisp-worker-text
     (merge-pathnames "source.lisp" directory)
     (format nil
             "(defparameter cl-user::*autolith-worker-source-audit-loaded* '~S)~%"
             marker))
    asd))

(-> test-lisp-image-manifests () null)
(defun test-lisp-image-manifests ()
  "Test that saved images are listed with notes and reserved names are rejected."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (identifier    "instrumented-compiler")
         (pool          (lisp-worker-pool-create configuration)))
    (unwind-protect
         (progn
           (lisp-worker-save-image
            configuration
            (lisp-worker-manager-start pool "default" "pristine")
            :identifier identifier
            :note       "Traces compiler type derivation for comparison.")
           (let ((inventory (lisp-image-render-inventory configuration)))
             (test-assert
              (and (search "pristine  compatible  immutable base" inventory)
                   (search "instrumented-compiler  compatible  parent pristine"
                           inventory))
              "the image inventory distinguishes the pristine base and saved image"))
           (test-assert
            (search "Traces compiler type derivation"
                    (lisp-image-prompt-entries configuration))
            "the prompt inventory includes durable image notes")
           (lisp-worker-manager-start pool "compiler" identifier)
           (test-assert
            (search "compiler  running  image instrumented-compiler"
                    (lisp-worker-manager-render pool))
            "the REPL inventory identifies the saved image selected for a named worker")
           (test-assert
            (handler-case
                (progn
                  (lisp-worker-save-image
                   configuration
                   (lisp-worker-manager-worker pool "default")
                   :identifier "pristine"
                   :note       "Reserved image identifier.")
                  nil)
              (lisp-image-error (condition)
                (string= (tool-error-tool-name condition) "lisp.images")))
            "the library image failure is translated for the Autolith images tool"))
      (sbcl-worker-pool-stop-all pool)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-lisp-worker-sandbox () null)
(defun test-lisp-worker-sandbox ()
  "Test that worker processes enforce grants and release their plans when stopped."
  (unless (and (platform-supports-p *platform* ':worker-sandbox) (application--command-sandbox-available-p))
    (fiveam:skip "The host lacks a supported worker sandbox.")
    (return-from test-lisp-worker-sandbox nil))
  (with-test-configuration (base root)
    (let* ((workspace     (ensure-directories-exist (merge-pathnames "workspace/" root)))
           (configuration (configuration-copy base :working-directory workspace))
           (private       (merge-pathnames "private/" workspace))
           (secret        (merge-pathnames "secret" private))
           (inside        (merge-pathnames "output" workspace))
           (extra         (ensure-directories-exist (merge-pathnames "extra/" root)))
           (outside       (merge-pathnames "output" extra))
           (conversation  (conversation-create configuration))
           (provider      (make-instance 'model-provider))
           (registry      (make-default-tool-registry :configuration configuration))
           (pool          (lisp-worker-pool-create configuration))
           (agent         (agent-create :configuration configuration :provider provider
                                        :conversation conversation :tool-registry registry :worker pool))
           (application   (make-instance 'application :configuration configuration :provider provider
                                                      :conversation conversation :tool-registry registry
                                                      :agent agent :worker pool))
           (context       (application-tool-context application))
           (cleanup       (symbol-function 'cl-exec-sandbox:sandbox-plan-cleanup))
           (cleaned       0)
           (choice        ':once)
           (*tool-path-blacklist* (cons private *tool-path-blacklist*)))
      (labels ((invoke (name &rest arguments)
                 (test-resource-call registry context :namespace "lisp" :name name
                                                      :arguments (list* "repl" "confined" arguments)))

               (run (name &rest arguments)
                 (let ((result (apply #'invoke name arguments)))
                   (test-assert (tool-result-success-p result)
                                (format nil "lisp.~A failed: ~A" name (tool-result-content result)))
                   (tool-result-content result)))

               (grant (scope)
                 (setf choice scope)
                 (let ((result (test-resource-call
                                registry context :namespace "permission" :name "request"
                                :arguments (list "write-paths" (vector (uiop:native-namestring extra))
                                                 "scope" (string-downcase scope) "reason" "Write build output."))))
                   (test-assert (tool-result-success-p result) (tool-result-content result))))

               (write-output (path)
                 (run "eval" "forms"
                      (vector (format nil "(handler-case (with-open-file (out ~S :direction :output :if-exists :supersede) (write-line \"worker-output\" out)) (file-error () :write-denied))"
                                      path))))

               (check-read-denial ()
                 (test-assert (search "READ-DENIED"
                                      (run "eval" "forms"
                                           (vector (format nil "(handler-case (uiop:read-file-string ~S) (file-error () :read-denied))" secret))))
                              "A blacklisted file inside the workspace cannot be read."))

               (check-stale ()
                 (test-assert (not (tool-result-success-p (invoke "eval" "forms" #("42"))))
                              "A stale REPL cannot accept another command.")))
        (unwind-protect
             (test-call-with-function-replacements
              (list (list 'cl-exec-sandbox:sandbox-plan-cleanup
                          (lambda (plan)
                            (multiple-value-prog1 (funcall cleanup plan) (incf cleaned))))
                    (list 'application-approval-possible-p (lambda (owner) (declare (ignore owner)) t))
                    (list 'application-select-approval
                          (lambda (owner &rest arguments) (declare (ignore owner arguments)) choice)))
              (lambda ()
                (test-write-text secret "private")
                (setf (application-permission-mode application) ':sandboxed)
                (grant ':once)
                (check-read-denial)
                (write-output inside)
                (test-assert (probe-file inside) "The worker can write in the workspace.")
                (test-assert (and (search "WRITE-DENIED" (write-output outside)) (not (probe-file outside))
                                  (find ':once (sandbox-active-grants context) :key (lambda (grant) (getf grant :scope))))
                             "A persistent worker cannot use or consume a one-shot grant.")
                (grant ':session)
                (check-stale)
                (run "reset")
                (write-output outside)
                (test-assert (probe-file outside) "The replacement worker receives the session grant.")
                (run "eval" "forms" #("(defparameter *sandbox-saved-value* 314159)"))
                (run "save-image" "image" "sandbox-test" "note" "Test saved worker scope.")
                (run "reset" "image" "sandbox-test")
                (check-read-denial)
                (run "eval" "forms"
                     #("(let ((cache (uiop:ensure-directory-pathname (uiop:getenv \"AUTOLITH_ASDF_CACHE\"))))
                          (assert (uiop:subpathp cache (uiop:temporary-directory)))
                          (ensure-directories-exist (merge-pathnames \"probe/\" cache)))"))
                (let ((output (run "eval" "host-tools" #("resource.read") "forms"
                                   #("(list *sandbox-saved-value* (getf (autolith:worker-tool-call \"resource.read\" \"{\\\"uri\\\":\\\"workspace:output\\\"}\") :content))"))))
                  (test-assert (and (search "314159" output) (search "worker-output" output))
                               "The saved worker retains heap state and can call an authorized host tool."))
                (let ((before cleaned))
                  (run "stop")
                  (test-assert (= cleaned (1+ before)) "Stopping the worker releases its plan exactly once."))
                (run "start")
                (setf (application-permission-mode application) ':ask)
                (check-stale)
                (run "reset")
                (check-read-denial)
                (lisp-worker-manager-change-working-directory
                 pool (configuration-copy configuration :working-directory extra))
                (check-stale)))
          (lisp-worker-manager-stop pool)
          (tool-registry-close-runtime-state registry)))))
  nil)

(-> test-lisp-worker-protocol () null)
(defun test-lisp-worker-protocol ()
  "Test portable worker request execution and condition reporting."
  (let ((host-error-output (make-string-output-stream)))
    (let ((*error-output* host-error-output))
      (lisp-worker--call
       (lambda ()
         (write-string "worker diagnostic" *error-output*)
         nil)))
    (test-assert
     (string= (get-output-stream-string host-error-output) "")
     "worker subprocess diagnostics do not leak into the host error stream"))
  (let ((worker        (allocate-instance (find-class 'sbcl-worker)))
        (cancel-count  0)
        (request-count 0))
    (test-call-with-function-replacements
     (list
      (list 'sbcl-worker-request
            (lambda (ignored-worker operation arguments)
              (declare (ignore ignored-worker operation arguments))
              (incf request-count)
              (if (= request-count 1)
                  (error 'job-aborted
                         :message    "Synthetic request cancellation."
                         :identifier "request-cancellation"
                         :reason     ':cancelled)
                  '(:response :id 1 :status :ok :values ("42")))))
      (list 'sbcl-worker-cancel-request
            (lambda (ignored-worker)
              (declare (ignore ignored-worker))
              (incf cancel-count)
              nil)))
     (lambda ()
       (test-assert
        (handler-case
            (progn
              (lisp-worker-request worker ':eval '(:forms ("(+ 40 2)")))
              nil)
          (job-aborted ()
            t))
        "an interrupted worker request re-signals its cancellation")
       (test-assert
        (equal (lisp-worker-request worker ':eval '(:forms ("(+ 40 2)")))
               '(:response :id 1 :status :ok :values ("42")))
        "a later worker request can complete normally")
       (handler-case
           (error 'job-aborted
                  :message    "Synthetic post-request cancellation."
                  :identifier "post-request-cancellation"
                  :reason     ':cancelled)
         (job-aborted ()
           nil))))
    (test-assert
     (= cancel-count 1)
     "only cancellation inside the worker protocol request detaches the REPL"))
  (let ((success
          (worker-handle-request
           '(:request :id 1 :operation :eval :arguments (:forms ("(+ 20 22)")))))
        (failure
          (worker-handle-request
           '(:request :id 2 :operation :eval :arguments (:forms ("(/ 1 0)"))))))
    (test-assert (eq (getf (rest success) :status) :ok)
                 "the worker evaluates a valid request")
    (test-assert (equal (getf (rest success) :values) '("42"))
                 "the worker returns rendered values")
    (test-assert (eq (getf (rest failure) :status) :error)
                 "the worker turns evaluation conditions into protocol errors")
    (test-assert (non-empty-string-p (getf (rest failure) :message))
                 "worker protocol errors carry a readable condition report"))
  (let ((source
          (worker-handle-request
           '(:request :id 3 :operation :source
             :arguments (:name "CL:MAPCAR" :kind "function")))))
    (test-assert (eq (getf (rest source) :status) :ok)
                 "the worker resolves implementation definition source")
    (test-assert (search "src/code/list.lisp"
                         (getf (rest source) :output))
                 "implementation source comes from the exact managed tree"))
  (let ((previous-command (uiop:getenv "AUTOLITH_SBCL")))
    (unwind-protect
         (progn
           (platform-setenv "AUTOLITH_SBCL" "/tmp/autolith-test-sbcl")
           (test-assert (string= (sbcl-command)
                                 "/tmp/autolith-test-sbcl")
                        "the disposable worker honors the configured SBCL")
           (platform-setenv "AUTOLITH_SBCL" "")
           (test-assert (string= (sbcl-command) "sbcl")
                        "the disposable worker falls back to PATH"))
      (if previous-command
          (platform-setenv "AUTOLITH_SBCL" previous-command)
          (platform-unsetenv "AUTOLITH_SBCL"))))
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (worker        (lisp-worker-create configuration)))
    (unwind-protect
         (let ((evaluation
                 (lisp-worker-request worker :eval '(:forms ("(+ 40 2)"))))
               (source
                 (lisp-worker-request
                  worker
                  :source
                  '(:name "CL:MAPCAR" :kind "function"))))
           (test-assert (eq (getf (rest evaluation) :status) :ok)
                        "the named worker starts through its direct active loader")
           (test-assert (equal (getf (rest evaluation) :values) '("42"))
                        "the launched worker completes its isolated protocol request")
           (test-assert
            (and (eq (getf (rest source) :status) :ok)
                 (search "src/code/list.lisp" (getf (rest source) :output)))
            "a launched worker can read its matching implementation source"))
      (lisp-worker-stop worker)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  (with-test-fixture (':posix-shell "the stable launcher exporting worker source")
    (let* ((source-root (asdf:system-source-directory :autolith))
           (launcher    (merge-pathnames "bin/autolith" source-root))
           (output
             (with-input-from-string
                 (input
                  (format nil
                          "(:request :id 7 :operation :source :arguments (:name ~
                           \"CL:MAPCAR\" :kind \"function\"))~%"))
               (uiop:run-program
                (append (list "env")
                        (unless (non-empty-string-p (uiop:getenv "AUTOLITH_NIX_SOURCE_ROOT"))
                          (list "-u" "AUTOLITH_SBCL_SOURCE_ROOT"))
                        (test-active-core-environment)
                        (list (namestring launcher)
                              "--worker"))
                :input        input
                :output       ':string
                :error-output *error-output*))))
      (let ((*read-eval* nil))
        (with-input-from-string (stream output)
          (let ((handshake (read stream t nil))
                (response  (read stream t nil)))
            (test-assert (and (eq (first handshake) :autolith-worker)
                              (eq (getf (rest response) :status) :ok)
                              (search "src/code/list.lisp"
                                      (getf (rest response) :output)))
                         "the stable launcher exports matching source to workers")))))
    (let* ((source-root    (asdf:system-source-directory :autolith))
           (launcher       (merge-pathnames "bin/autolith" source-root))
           (runtime-source (uiop:getenv "AUTOLITH_SBCL_SOURCE_ROOT"))
           (temporary-root
             (merge-pathnames
              (format nil "autolith-inherited-source-~A/" (make-identifier))
              (uiop:temporary-directory)))
           (data-home      (merge-pathnames "data/" temporary-root))
           (state-home     (merge-pathnames "state/" temporary-root)))
      (unwind-protect
           (progn
             (unless (non-empty-string-p runtime-source)
               (error "The test runtime has no matching SBCL source root."))
             (ensure-directories-exist data-home)
             (ensure-directories-exist state-home)
             (let ((output
                     (with-input-from-string
                         (input
                          (format nil
                                  "(:request :id 8 :operation :source :arguments ~
                                   (:name \"CL:MAPCAR\" :kind \"function\"))~%"))
                       (uiop:run-program
                        (append (list "env"
                                      (format nil "XDG_DATA_HOME=~A" data-home)
                                      (format nil "XDG_STATE_HOME=~A" state-home)
                                      (format nil "AUTOLITH_SBCL_SOURCE_ROOT=~A"
                                              runtime-source))
                                (test-active-core-environment)
                                (list (namestring launcher)
                                      "--worker"))
                        :input        input
                        :output       ':string
                        :error-output *error-output*))))
               (let ((*read-eval* nil))
                 (with-input-from-string (stream output)
                   (let ((handshake (read stream t nil))
                         (response  (read stream t nil)))
                     (test-assert
                      (and (eq (first handshake) :autolith-worker)
                           (eq (getf (rest response) :status) :ok)
                           (search "src/code/list.lisp"
                                   (getf (rest response) :output)))
                      "the stable launcher preserves inherited matching source"))))))
        (platform-delete-directory-tree *platform* temporary-root
                                        :validate          t
                                        :if-does-not-exist ':ignore))))
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (pool          (lisp-worker-pool-create configuration)))
    (unwind-protect
         (let* ((alpha (lisp-worker-manager-start pool "alpha" "pristine"))
                (beta  (lisp-worker-manager-start pool "beta" "pristine")))
           (lisp-worker-request alpha :eval '(:forms ("(defparameter *pool-value* 41)")))
           (let ((alpha-result
                   (lisp-worker-request alpha :eval '(:forms ("(1+ *pool-value*)"))))
                 (beta-result
                   (lisp-worker-request beta :eval '(:forms ("(boundp '*pool-value*)")))))
             (test-assert (equal (getf (rest alpha-result) :values) '("42"))
                          "one named REPL retains its own heap state")
             (test-assert (equal (getf (rest beta-result) :values) '("NIL"))
                          "named REPLs do not share heap state"))
           (let* ((registry (make-default-tool-registry))
                  (conversation
                    (conversation-create configuration :identifier "repl-routing"))
                  (context  (make-instance 'tool-context
                                           :configuration configuration
                                           :worker        pool
                                           :conversation  conversation))
                  (result
                    (tool-execute
                     (tool-registry-find registry "lisp" "eval")
                     context
                     (json-object "forms" (vector "(1+ *pool-value*)")
                                  "repl" "alpha"))))
             (test-assert (and (tool-result-success-p result)
                               (search "42" (tool-result-content result)))
                          "lisp.eval routes requests to the named REPL")
             (flet ((evaluate (forms)
                      "Run lisp.eval with FORMS in the alpha REPL."
                      (tool-execute (tool-registry-find registry "lisp" "eval")
                                    context
                                    (json-object "forms" forms "repl" "alpha"))))
               (let ((late (evaluate
                            (vector "(defpackage #:lisp-eval-late (:use #:cl) (:export #:answer))"
                                    "(defun lisp-eval-late:answer () 42)"
                                    "(lisp-eval-late:answer)"))))
                 (test-assert (and (tool-result-success-p late)
                                   (search "42" (tool-result-content late)))
                              "a later form uses a package an earlier form created"))
               (let ((failed (evaluate (vector "(defparameter *sequence-marker* 1)"
                                               "(error \"second form failed\")"
                                               "(defparameter *sequence-marker* 3)"))))
                 (test-assert (and (not (tool-result-success-p failed))
                                   (search "Form 2 of 3 failed: second form failed"
                                           (tool-result-content failed))
                                   (equal (getf (rest (lisp-worker-request
                                                       alpha :eval '(:forms ("*sequence-marker*"))))
                                                :values)
                                          '("1")))
                              "a failing form is named and later forms do not run"))
               (test-assert (handler-case (progn (evaluate "(+ 1 2)") nil)
                              (tool-error ()
                                t))
                            "forms must be an array rather than one string")))
           (test-assert (search "alpha  running  image pristine"
                                (lisp-worker-manager-render pool))
                        "the worker pool lists each active REPL and image")
           (let* ((workspace           (merge-pathnames "moved-workspace/" root))
                  (moved-configuration nil))
             (ensure-directories-exist workspace)
             (setf moved-configuration
                   (configuration-copy configuration :working-directory workspace))
             (lisp-worker-manager-change-working-directory pool moved-configuration)
             (let ((marker
                     (lisp-worker-request alpha :eval
                                          '(:forms ("(1+ *pool-value*)"))))
                   (worker-directory
                     (lisp-worker-request
                      alpha :eval '(:forms ("(namestring (uiop:getcwd))"))))
                   (default-directory
                     (lisp-worker-request
                      alpha :eval
                      '(:forms ("(namestring *default-pathname-defaults*)")))))
               (test-assert (equal (getf (rest marker) :values) '("42"))
                            "moving a REPL preserves its heap state")
               (test-assert
                (search (namestring workspace)
                        (first (getf (rest worker-directory) :values)))
                "moving a REPL changes its process working directory")
               (test-assert
                (search (namestring workspace)
                        (first (getf (rest default-directory) :values)))
                "moving a REPL changes its pathname defaults"))
             (let* ((gamma (lisp-worker-manager-start pool "gamma" "pristine"))
                    (gamma-directory
                      (lisp-worker-request
                       gamma :eval '(:forms ("(namestring (uiop:getcwd))")))))
               (test-assert
                (search (namestring workspace)
                        (first (getf (rest gamma-directory) :values)))
                "new REPLs start in the moved pool workspace"))
             (lisp-worker-manager-change-working-directory pool configuration))
           (let ((invalid-configuration
                   (configuration-copy
                    configuration
                    :working-directory (merge-pathnames "missing/" root))))
             (test-assert
              (handler-case
                  (progn
                    (lisp-worker-manager-change-working-directory
                     pool invalid-configuration)
                    nil)
                (worker-error ()
                  t))
              "a failed REPL workspace change reports a worker error")
             (let ((marker
                     (lisp-worker-request alpha :eval
                                          '(:forms ("(1+ *pool-value*)")))))
               (test-assert (equal (getf (rest marker) :values) '("42"))
                            "a failed REPL workspace change preserves heap state")))
           (handler-case
               (progn
                 (lisp-worker-manager-start pool "alpha" "another-image")
                 (test-assert nil
                              "an existing REPL never switches images implicitly"))
             (worker-error ()
               (test-assert t
                            "an existing REPL never switches images implicitly")))
           (lisp-worker-manager-reset pool "alpha" "pristine")
           (let ((result
                   (lisp-worker-request
                    (lisp-worker-manager-worker pool "alpha")
                    :eval
                    '(:forms ("(boundp '*pool-value*)")))))
             (test-assert (equal (getf (rest result) :values) '("NIL"))
                          "reset replaces only the selected REPL heap"))
           (lisp-worker-manager-stop-worker pool "beta")
           (test-assert (not (search "beta" (lisp-worker-manager-render pool)))
                        "stopping one REPL leaves it out of the pool"))
      (sbcl-worker-pool-stop-all pool)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-lisp-execution-jobs () null)
(defun test-lisp-execution-jobs ()
  "Test inspectable Lisp jobs, named REPL affinity, cancellation, and restart."
  (let* ((base-configuration (test-configuration))
         (root               (test-configuration-root base-configuration))
         (configuration
           (configuration-copy base-configuration :working-directory root))
         (pool               (lisp-worker-pool-create configuration))
         (registry
           (task-augment-tool-registry (make-default-tool-registry)))
         (orchestrator       (tool-registry-runtime-binding registry 'task-orchestrator))
         (primary
           (task-tests--primary-agent
            configuration "lisp-execution-primary" registry))
         (context
           (make-instance
            'tool-context
            :configuration configuration
            :worker        pool
            :conversation  (agent-conversation primary)
            :registry      registry
            :agent         primary
            :call-id       "lisp-execution-test"))
         (cancel-marker      (merge-pathnames "lisp-cancel-started" root))
         (alpha              nil)
         (beta               nil)
         (cancel-worker      nil)
         (scratch-worker     nil))
    (labels ((run-lisp (name &rest arguments)
               "Execute lisp.NAME with decoded test ARGUMENTS."
               (tool-execute
                (tool-registry-find registry "lisp" name)
                context
                (apply #'json-object arguments)))

             (handoff-job (result)
               "Return RESULT's visible handed-off execution job."
               (let* ((details    (tool-result-details result))
                      (record     (and (tool-result-handed-off-p result)
                                       (getf (rest details) :job)))
                      (identifier (and record (getf record :id))))
                 (and identifier
                      (task-orchestrator-find-visible-job
                       orchestrator identifier :viewer primary :tool-name "lisp.eval"))))

             (run-completed-lisp (name &rest arguments)
               "Await lifecycle work even when a cold worker outlives the tool grace."
               (let* ((result (apply #'run-lisp name arguments))
                      (job    (handoff-job result)))
                 (if job
                     (multiple-value-bind (snapshot terminal-p)
                         (session-job-await job 90)
                       (let ((outcome (getf snapshot :result)))
                         (if (and terminal-p
                                  (eq (getf snapshot :state) ':completed)
                                  (eq (getf outcome :status) ':success))
                             (tool-success (getf outcome :content))
                             (tool-failure (format nil "Lisp job did not complete: ~S" snapshot)))))
                     result)))

             (worker-values (worker form)
               "Evaluate FORM directly in WORKER and return rendered values."
               (getf
                (rest
                 (lisp-worker-request worker :eval (list :forms (list form))))
                :values))

             (async-schema-p (name)
               "Return true when lisp.NAME advertises one async Boolean."
               (let* ((tool (tool-registry-find registry "lisp" name))
                      (properties
                        (and tool
                             (json-get (tool-parameters tool) "properties")))
                      (property
                        (and properties (gethash "async" properties))))
                  (and (json-object-p property)
                       (string= (json-get property "type") "boolean"))))

             (asd-schema-p (name)
               "Return true when lisp.NAME advertises one optional ASD string."
               (let* ((tool     (tool-registry-find registry "lisp" name))
                      (properties
                        (and tool
                             (json-get (tool-parameters tool) "properties")))
                      (property (and properties (gethash "asd" properties))))
                 (and (json-object-p property)
                      (string= (json-get property "type") "string")))))
      (unwind-protect
           (progn
             (setf alpha (lisp-worker-manager-start pool "alpha" "pristine")
                   beta (lisp-worker-manager-start pool "beta" "pristine")
                   cancel-worker
                   (lisp-worker-manager-start pool "cancel" "pristine")
                   scratch-worker
                   (lisp-worker-manager-start pool "scratch-async" "pristine"))
             (test-assert
              (every #'async-schema-p
                     '("eval" "load-system" "run-tests" "scratchpad-run"))
              "only execution-oriented Lisp tools advertise asynchronous jobs")
             (test-assert
              (every #'asd-schema-p '("load-system" "run-tests"))
              "system execution tools advertise an optional exact ASD file")
             (let* ((eval-tool        (tool-registry-find registry "lisp" "eval"))
                    (properties       (json-get (tool-parameters eval-tool) "properties"))
                    (compile-property (json-get properties "compile")))
               (test-assert
                (and (json-object-p compile-property)
                     (string= (json-get compile-property "type") "boolean"))
                "lisp.eval advertises its compilation mode"))
             (let* ((*tool-execution-blocking-grace-seconds* 5)
                    (result
                      (run-lisp "eval"
                                "forms" (vector "(+ 20 22)")
                                "repl" "alpha")))
               (test-assert
                (and (tool-result-success-p result)
                     (not (typep result 'task-tool-result))
                     (search "42" (tool-result-content result)))
                "a fast default Lisp evaluation returns its ordinary result"))
             (let* ((*tool-execution-blocking-grace-seconds* 0.01)
                    (result
                      (run-lisp
                       "eval"
                       "forms"
                       (vector "(progn (defparameter *async-once* (1+ (if (boundp '*async-once*) *async-once* 0))) (sleep 1) *async-once*)")
                       "repl" "alpha"))
                    (details                                 (tool-result-details result))
                    (job                                     (handoff-job result))
                    (identifier                              (and job (session-job-identifier job))))
               (test-assert
                (and (typep result 'task-tool-result)
                     (eq (getf (rest details) :handoff-reason)
                         :grace-expired)
                     job
                     (session-job-detached-p job))
                "a slow default Lisp evaluation hands off its existing job")
               (multiple-value-bind (snapshot terminal-p)
                   (session-job-await job 5)
                 (test-assert
                  (and terminal-p
                       (eq (getf snapshot :state) :completed)
                       (string= identifier (getf snapshot :job-id))
                       (equal (worker-values alpha "*async-once*") '("1"))
                       (equal (worker-values beta "(boundp '*async-once*)")
                              '("NIL")))
                  "the handed-off evaluation runs once in its selected named REPL")))
             (let* ((result
                      (run-lisp
                       "eval"
                       "forms" (vector "(progn (sleep 1) (+ 2 3))")
                       "compile" t
                       "repl" "beta"
                       "async" t))
                    (details (tool-result-details result))
                    (job     (handoff-job result)))
              (test-assert
               (and (typep result 'task-tool-result)
                    (eq (getf (rest details) :handoff-reason) :requested)
                    job)
               "explicit async returns an inspectable Lisp compilation job")
              (multiple-value-bind (snapshot terminal-p)
                  (session-job-await job 5)
                (test-assert
                 (and terminal-p
                      (eq (getf snapshot :state) :completed)
                      (search "5" (getf (getf snapshot :result) :content)))
                 "the asynchronous Lisp compilation retains its result")))
             (let* ((form
                      (format nil
                              "(progn (with-open-file (stream ~A :direction :output :if-exists :supersede :if-does-not-exist :create) (write-string \"started\" stream)) (sleep 30) :done)"
                              (prin1-to-string cancel-marker)))
                    (result
                      (run-lisp "eval"
                                "forms" (vector form)
                                "repl" "cancel"
                                "async" t))
                    (job        (handoff-job result))
                    (identifier (and job (session-job-identifier job))))
               (test-assert
                (and job
                     (task-tests--wait-until
                      (lambda () (probe-file cancel-marker)) 5))
                "an asynchronous Lisp evaluation reaches its worker before cancellation")
               (dolist (tool (tool-registry-tools registry))
                 (when (string= (tool-namespace tool) "job")
                   (let ((property (json-get (json-get (tool-parameters tool) "properties") "id")))
                     (when property
                       (test-assert
                        (loop for variant across (json-get property "anyOf")
                              thereis (and (equal (json-get variant "type") "integer")
                                           (eql (json-get variant "minimum") 0)))
                        "job ID schemas advertise nonnegative numeric shorthand")))))
               (let* ((tool (tool-registry-find registry "job" "get"))
                      (result
                        (tool-execute tool context
                                      (tool-decode-arguments
                                       tool (format nil "{\"id\":~D}"
                                                    (parse-integer identifier
                                                                   :start (1+ (position #\: identifier))))))))
                 (test-assert (tool-result-success-p result)
                              "job.get resolves a decoded JSON number to its visible job"))
               (test-assert
                (handler-case
                    (progn
                      (tool-execute (tool-registry-find registry "job" "get")
                                    context (json-object "id" 999999))
                      nil)
                  (task-error (condition)
                    (and (search "No visible job is numbered 999999" (princ-to-string condition))
                         t)))
                "a job number naming no visible job is refused")
               (let* ((tool    (tool-registry-find registry "job" "cancel"))
                      (cancel-result
                        (tool-execute
                         tool context
                         (tool-decode-arguments
                          tool (format nil "{\"id\":~D}"
                                       (parse-integer identifier
                                                      :start (1+ (position #\: identifier)))))))
                      (details (rest (tool-result-details cancel-result))))
                 (test-assert
                  (and (tool-result-success-p cancel-result)
                       (getf details :accepted-p))
                  "job.cancel accepts cancellation of a running Lisp request by its number"))
               (multiple-value-bind (snapshot terminal-p)
                   (session-job-await job 5)
                 (test-assert
                  (and terminal-p
                       (eq (getf snapshot :state) :aborted)
                       (eq (getf (getf snapshot :result) :status) :aborted)
                       (not (sbcl-worker-running-p cancel-worker)))
                  "cancelling a Lisp job aborts it and stops the interrupted REPL")))
             (let* ((*tool-execution-blocking-grace-seconds* 20)
                    (result
                       (run-completed-lisp "eval"
                                "forms" (vector "(+ 40 2)")
                                "repl" "cancel")))
               (test-assert
                (and (tool-result-success-p result)
                     (search "42" (tool-result-content result))
                     (sbcl-worker-running-p cancel-worker)
                     (eq cancel-worker
                          (lisp-worker-manager-worker pool "cancel")))
                "the cancelled named REPL restarts safely for its next request"))
             (let ((load-result
                     (let ((*tool-execution-blocking-grace-seconds* 5))
                       (run-lisp "load-system"
                                 "system" "asdf"
                                 "repl" "alpha"))))
               (test-assert
                (tool-result-success-p load-result)
                "lisp.load-system uses the shared execution path"))
             (let* ((audit-root (merge-pathnames "lisp-source-audit/" root))
                    (old-asd
                      (test--write-lisp-worker-audit-system
                       (merge-pathnames "old/" audit-root) ':old))
                    (new-asd
                      (test--write-lisp-worker-audit-system
                       (merge-pathnames "new/" audit-root) ':new)))
               (lisp-worker-request
                alpha
                :load-system
                (list :system       ':autolith-worker-source-audit
                      :asd-pathname (namestring old-asd)))
               (test-assert
                (equal
                 (worker-values
                  alpha "cl-user::*autolith-worker-source-audit-loaded*")
                 '(":OLD"))
                "the exact-ASD fixture starts from its stale definition")
               (let* ((*tool-execution-blocking-grace-seconds* 5)
                      (load-result
                        (run-completed-lisp
                         "load-system"
                         "system" "autolith-worker-source-audit"
                         "asd" (namestring new-asd)
                         "repl" "alpha")))
                 (test-assert
                  (and (tool-result-success-p load-result)
                       (equal
                        (worker-values
                         alpha
                         "cl-user::*autolith-worker-source-audit-loaded*")
                        '(":NEW")))
                  "lisp.load-system replaces stale registration from a canonical ASD file"))
               (lisp-worker-request
                alpha
                :load-system
                (list :system       ':autolith-worker-source-audit
                      :asd-pathname (namestring old-asd)))
               (let* ((*tool-execution-blocking-grace-seconds* 5)
                      (test-result
                        (run-completed-lisp
                         "run-tests"
                         "system" "autolith-worker-source-audit"
                         "asd" (namestring new-asd)
                         "repl" "alpha")))
                 (test-assert
                  (and (tool-result-success-p test-result)
                       (equal
                        (worker-values
                         alpha
                         "cl-user::*autolith-worker-source-audit-tested*")
                        '(":NEW")))
                  "lisp.run-tests replaces stale registration from a canonical ASD file")))
             (let* ((read-result
                      (test-resource-call
                       registry context
                       :namespace "resource"
                       :name      "read"
                       :arguments (list "uri" "scratchpad:async-program.lisp")))
                    (revision
                      (test-resource-field
                       (tool-result-content read-result) "Revision: "))
                    (write-result
                      (test-resource-call
                       registry context
                       :namespace "resource"
                       :name      "edit"
                       :arguments
                       (list "uri" "scratchpad:async-program.lisp"
                             "base-revision" revision
                             "operations"
                             (vector
                              (workspace-resource-tests--operation
                               "replace-empty"
                               "content"
                               (format nil
                                       "(defparameter *async-scratchpad-value* 41)~%~
                                         (sleep 1)~%~
                                         (incf *async-scratchpad-value*)~%"))))))
                    (run-result
                      (run-lisp "scratchpad-run"
                                "path" "async-program.lisp"
                                "repl" "scratch-async"
                                "async" t))
                    (job (handoff-job run-result)))
              (test-assert
               (and (tool-result-success-p write-result)
                    (typep run-result 'task-tool-result)
                    job)
               "lisp.scratchpad-run returns an inspectable execution job")
              (multiple-value-bind (snapshot terminal-p)
                  (session-job-await job 90)
                (test-assert
                 (and terminal-p
                      (eq (getf snapshot :state) :completed)
                      (equal
                       (worker-values
                        scratch-worker "*async-scratchpad-value*")
                       '("42")))
                 "the asynchronous scratchpad loads once into its selected REPL"))))
        (ignore-errors (tool-registry-close-runtime-state registry))
        (ignore-errors (sbcl-worker-pool-stop-all pool))
        (platform-delete-directory-tree *platform* root
                                        :validate          t
                                        :if-does-not-exist ':ignore))))
  nil)

(-> test-lisp-busy-worker-operations () null)
(defun test-lisp-busy-worker-operations ()
  "Test worker inspection and lifecycle calls hand off instead of blocking."
  (let* ((base-configuration (test-configuration))
         (root               (test-configuration-root base-configuration))
         (configuration
           (configuration-copy base-configuration :working-directory root))
         (pool               (lisp-worker-pool-create configuration))
         (registry
           (task-augment-tool-registry (make-default-tool-registry)))
         (orchestrator       (tool-registry-runtime-binding registry 'task-orchestrator))
         (primary
           (task-tests--primary-agent
            configuration "lisp-busy-worker-primary" registry))
         (context
           (make-instance
            'tool-context
            :configuration configuration
            :worker        pool
            :conversation  (agent-conversation primary)
            :registry      registry
            :agent         primary
            :call-id       "lisp-busy-worker-test")))
    (labels ((run-lisp (name &rest arguments)
               "Execute lisp.NAME with decoded test ARGUMENTS."
               (tool-execute
                (tool-registry-find registry "lisp" name)
                context
                (apply #'json-object arguments)))

             (execution-job (result tool-name)
               "Return RESULT's visible execution job for TOOL-NAME."
               (let* ((details    (tool-result-details result))
                      (record     (and (tool-result-handed-off-p result)
                                       (getf (rest details) :job)))
                      (identifier (and record (getf record :id))))
                 (and identifier
                      (task-orchestrator-find-visible-job
                       orchestrator identifier :viewer primary :tool-name tool-name))))

             (start-blocker (name)
               "Start and return one marked slow evaluation job for REPL NAME."
               (let* ((marker
                        (merge-pathnames
                         (format nil "~A-~A-started" name (make-identifier)) root))
                      (form
                        (format nil
                                "(progn (with-open-file (stream ~A :direction :output :if-exists :supersede :if-does-not-exist :create) (write-string \"started\" stream)) (sleep 1) :done)"
                                (prin1-to-string marker)))
                      (result
                        (run-lisp "eval"
                                  "forms" (vector form)
                                  "repl" name
                                  "async" t))
                      (job (execution-job result "lisp.eval")))
                 (test-assert
                  (and job
                       (task-tests--wait-until
                        (lambda () (probe-file marker)) 90))
                  (format nil "the ~A blocker reaches its Lisp worker" name))
                 job))

             (await-state (job state message)
               "Assert that JOB reaches terminal STATE within the test bound."
               (multiple-value-bind (snapshot terminal-p)
                   (session-job-await job 20)
                 (test-assert
                  (and terminal-p (eq (getf snapshot :state) state))
                  (format nil "~A: ~S" message snapshot))))

             (exercise (repl-name tool-name arguments &key after)
               "Queue one Lisp TOOL-NAME behind a blocker and verify handoff."
               (let* ((blocker                                 (start-blocker repl-name))
                      (*tool-execution-blocking-grace-seconds* 0.01)
                      (result
                        (apply #'run-lisp
                               tool-name
                               (append arguments (list "repl" repl-name))))
                      (details                                 (tool-result-details result))
                      (job
                        (execution-job
                         result (format nil "lisp.~A" tool-name))))
                 (test-assert
                  (and (typep result 'task-tool-result)
                       (eq (getf (rest details) :handoff-reason)
                           :grace-expired)
                       job
                       (session-job-detached-p job))
                  (format nil
                          "lisp.~A hands off while REPL ~A is busy"
                          tool-name repl-name))
                 (await-state blocker :completed
                              "the busy worker blocker completes")
                 (await-state job :completed
                              (format nil "lisp.~A completes after the blocker" tool-name))
                 (when after
                   (funcall after)))))
      (unwind-protect
           (progn
             ;; These operations leave the heap intact; reuse one booted worker.
             (exercise "busy" "describe" '("designator" "cons"))
             (exercise "busy" "source"
                       '("name" "cons" "kind" "function"))
             (test-call-with-function-replacements
              (list
               (list 'lisp-worker-manager-reset
                     (lambda (manager name image)
                       (declare (ignore manager name image))
                       (sleep 1)
                       nil))
               (list 'lisp-worker-manager-stop-worker
                     (lambda (manager name)
                       (declare (ignore manager name))
                       (sleep 1)
                       nil)))
              (lambda ()
                (exercise "busy" "reset" nil)
                (exercise "busy" "stop" nil))))
           (let ((worker (lisp-worker-manager-start pool "busy" "pristine")))
             (test-call-with-function-replacements
              (list
               (list 'lisp-worker-manager-worker
                     (lambda (manager name)
                       (declare (ignore manager name))
                       (sleep 1)
                       worker)))
              (lambda ()
                (let* ((*tool-execution-blocking-grace-seconds* 0.01)
                       (result
                         (run-lisp "eval"
                                   "forms" (vector "(+ 20 22)")
                                   "repl" "busy"))
                       (details                                 (tool-result-details result))
                       (job                                     (execution-job result "lisp.eval")))
                  (test-assert
                   (and (typep result 'task-tool-result)
                        (eq (getf (rest details) :handoff-reason)
                            :grace-expired)
                        job)
                   "Lisp worker resolution runs inside the execution job")
                  (await-state job :completed
                               "the delayed worker resolution completes")))))
        (ignore-errors (tool-registry-close-runtime-state registry))
        (ignore-errors (sbcl-worker-pool-stop-all pool))
        (platform-delete-directory-tree *platform* root
                                        :validate          t
                                        :if-does-not-exist ':ignore))))
  nil)

(-> test-lisp-scratchpad-tools () null)
(defun test-lisp-scratchpad-tools ()
  "Test conversation-scoped scratchpad resources, execution, and deletion."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (pool          (lisp-worker-pool-create configuration))
         (registry      (make-default-tool-registry))
         (conversation  (conversation-create configuration))
         (other         (conversation-create configuration))
         (context       (make-instance 'tool-context
                                       :configuration configuration
                                       :worker        pool
                                       :conversation  conversation))
         (other-context (make-instance 'tool-context
                                       :configuration configuration
                                       :worker        pool
                                       :conversation  other)))
    (labels ((call-resource (authority name &rest arguments)
               "Execute resource.NAME with ARGUMENTS under AUTHORITY."
               (test-resource-call
                registry authority :namespace "resource"
                                   :name      name
                                   :arguments arguments))

             (read-resource (authority uri)
               "Read URI under AUTHORITY."
               (call-resource authority "read" "uri" uri))

             (observation-field (result label)
               "Return LABEL from successful resource RESULT."
               (test-resource-field
                (tool-result-content result) label))

             (edit-resource (authority result &rest operations)
               "Edit the exact resource observation in RESULT with OPERATIONS."
               (call-resource
                authority "edit"
                "uri" (observation-field result "URI: ")
                "base-revision" (observation-field result "Revision: ")
                "operations" (coerce operations 'vector)))

             (create-resource (authority uri content)
               "Create missing scratchpad URI with exact CONTENT."
               (call-resource
                authority "edit"
                "uri" uri
                "create-new" (json-boolean t)
                "operations" (vector (workspace-resource-tests--operation
                                      "replace-empty" "content" content)))))
      (unwind-protect
           (progn
             (lisp-worker-manager-start pool "scratch" "pristine")
             (test-assert
              (tool-registry-find registry "lisp" "scratchpad-run")
              "lisp.scratchpad-run is registered")
             (let* ((other-root  (read-resource other-context "scratchpad:."))
                    (replacement (create-resource other-context "scratchpad:." "not a directory")))
               (test-assert
                (and (not (tool-result-success-p other-root))
                     (eq (tool-result-error-code other-root) ':not-found)
                     (search "Kind: missing" (tool-result-content other-root))
                     (not (tool-result-success-p replacement))
                     (eq (workspace-file--path-kind
                          (lisp-scratchpad-root other-context))
                         ':missing))
                "scratchpad:. reports not-found with an observation and cannot create its root as a file"))
             (let ((result
                     (create-resource
                      context
                      "scratchpad:program.lisp"
                      (format nil
                              "(defparameter *scratchpad-value* 40)~%~
                               (incf *scratchpad-value* 2)~%"))))
               (test-assert
                (and (tool-result-success-p result)
                     (probe-file (merge-pathnames
                                  "program.lisp"
                                  (lisp-scratchpad-root context))))
                "create a scratchpad file without a read or a revision"))
             (test-assert
              (not (tool-result-success-p
                    (create-resource context "scratchpad:program.lisp" "(error \"Overwrite\")")))
              "refuse to overwrite a scratchpad file in create mode")
             (let* ((observed (read-resource context "scratchpad:program.lisp"))
                    (edited
                      (edit-resource
                       context observed
                       (workspace-resource-tests--operation
                        "replace-lines"
                        "start-line" 1
                        "end-line" 1
                        "content" "(defparameter *scratchpad-value* 41)"))))
               (test-assert
                (and (tool-result-success-p edited)
                     (search "*scratchpad-value* 41"
                             (tool-result-content edited)))
                "scratchpad resources inherit revision-gated original-line edits"))
             (let ((result
                     (create-resource context
                                      "scratchpad:broken.lisp"
                                      "(list 1")))
               (test-assert
                (and (tool-result-success-p result)
                     (search "delimiter checking found 1 unmatched"
                             (tool-result-content result)))
                "scratchpad resource edits preserve non-fatal delimiter warnings"))
             (create-resource context "scratchpad:utf8.txt" "λ café")
             (let ((result (read-resource context "scratchpad:utf8.txt")))
               (test-assert
                (and (tool-result-success-p result)
                     (search "λ café" (tool-result-content result)))
                "scratchpad resources decode exact UTF-8 content"))
             (create-resource context "scratchpad:c++/x.lisp" "(+ 1 2)")
             (let ((result (read-resource context "scratchpad:c++/x.lisp")))
               (test-assert
                (and (tool-result-success-p result)
                     (search "(+ 1 2)" (tool-result-content result)))
                "scratchpad URIs preserve literal plus characters"))
             (with-test-fixture (':wildcard-file-names
                                 "scratchpad names holding pathname metacharacters")
               (create-resource
                context "scratchpad:notes*[1]?\\x.lisp" "(+ 2 3)")
               (let ((result
                       (read-resource
                        context "scratchpad:notes*[1]?\\x.lisp")))
                 (test-assert
                  (and (tool-result-success-p result)
                       (search "URI: scratchpad:notes%2A%5B1%5D%3F%5Cx.lisp"
                               (tool-result-content result))
                       (search "(+ 2 3)" (tool-result-content result)))
                  "scratchpad resources preserve native pathname metacharacters")))
             (create-resource context "scratchpad:oversized.txt" "123456789")
             (let* ((*workspace-file-resource-maximum-bytes* 8)
                    (result                                  (read-resource context "scratchpad:oversized.txt")))
               (test-assert
                (and (not (tool-result-success-p result))
                     (search "up to 8 bytes"
                             (tool-result-content result)))
                "scratchpad resources reject files above the exact byte limit"))
             (let ((result
                     (tool-execute
                      (tool-registry-find registry "lisp" "scratchpad-run")
                      context
                      (json-object "path" "program.lisp"
                                   "repl" "scratch"))))
               (test-assert
                (tool-result-success-p result)
                "lisp.scratchpad-run loads a resource-created file"))
             (let ((result
                     (lisp-worker-request
                      (lisp-worker-manager-worker pool "scratch")
                      :eval
                      '(:forms ("*scratchpad-value*")))))
               (test-assert
                (equal (getf (rest result) :values) '("43"))
                "scratchpad execution retains definitions in the selected REPL"))
             (let ((result (read-resource other-context "scratchpad:.")))
               (test-assert
                (and (not (tool-result-success-p result))
                     (eq (tool-result-error-code result) ':not-found)
                     (not (search "program.lisp" (tool-result-content result)))
                     (not (equal (lisp-scratchpad-root context)
                                 (lisp-scratchpad-root other-context))))
                "different conversations resolve isolated scratchpad roots"))
             (with-test-fixture (':symbolic-links
                                 "scratchpad URI resolution through escaping symlinks")
               (let* ((outside (merge-pathnames "outside/" root))
                      (escape  (merge-pathnames "escape"
                                                (lisp-scratchpad-root context))))
                 (ensure-directories-exist (merge-pathnames "secret.txt" outside))
                 (with-open-file (stream (merge-pathnames "secret.txt" outside)
                                         :direction         ':output
                                         :if-exists         ':supersede
                                         :if-does-not-exist ':create
                                         :external-format   ':utf-8)
                   (write-string "secret" stream))
                 (test-fixture-make-symbolic-link
                  *platform* (namestring outside) (namestring escape))
                 (test-assert
                  (handler-case
                      (progn
                        (resource-registry-resolve
                         (tool-registry-resource-registry registry)
                         "scratchpad:escape/new.lisp"
                         context)
                        nil)
                    (tool-error ()
                      t))
                  "scratchpad URI resolution rejects missing descendants through escaping symlinks")
                 (test-fixture-remove-link *platform* (namestring escape))))
             (let* ((observed (read-resource context "scratchpad:program.lisp"))
                    (path     (merge-pathnames "program.lisp"
                                               (lisp-scratchpad-root context))))
               (with-open-file (stream path
                                       :direction       ':output
                                       :if-exists       ':append
                                       :external-format ':utf-8)
                 (write-string "; changed" stream))
               (let ((stale
                       (edit-resource
                        context observed
                        (workspace-resource-tests--operation
                         "scratchpad-delete"))))
                 (test-assert
                  (and (not (tool-result-success-p stale))
                       (search "stale" (string-downcase
                                        (tool-result-content stale)))
                       (probe-file path))
                  "scratchpad deletion rejects an exact stale file observation"))
               (let* ((fresh (read-resource context "scratchpad:program.lisp"))
                      (deleted
                        (edit-resource
                         context fresh
                         (workspace-resource-tests--operation
                          "scratchpad-delete"))))
                 (test-assert
                  (and (tool-result-success-p deleted)
                       (not (probe-file path)))
                  "scratchpad-delete removes an exactly observed file")))
             (create-resource context "scratchpad:delete-me/child.txt" "child")
             (let* ((directory (read-resource context "scratchpad:delete-me/"))
                    (deleted
                      (edit-resource
                       context directory
                       (workspace-resource-tests--operation
                        "scratchpad-delete"))))
               (test-assert
                (and (tool-result-success-p deleted)
                     (not (uiop:directory-exists-p
                           (merge-pathnames "delete-me/"
                                            (lisp-scratchpad-root context)))))
                "scratchpad-delete recursively removes an observed directory"))
             (create-resource context "scratchpad:crowded/a.txt" "a")
             (create-resource context "scratchpad:crowded/b.txt" "b")
             (let* ((*workspace-file-resource-maximum-directory-entries* 1)
                    (directory                                           (read-resource context "scratchpad:crowded/"))
                    (rejected
                      (edit-resource
                       context directory
                       (workspace-resource-tests--operation
                        "scratchpad-delete"))))
               (test-assert
                (and (search "[directory listing truncated]"
                             (tool-result-content directory))
                     (not (tool-result-success-p rejected))
                     (uiop:directory-exists-p
                      (merge-pathnames "crowded/"
                                       (lisp-scratchpad-root context))))
                "scratchpad-delete refuses a truncated directory observation"))
             (let* ((scratchpad-root (read-resource context "scratchpad:."))
                    (deleted
                      (edit-resource
                       context scratchpad-root
                       (workspace-resource-tests--operation
                        "scratchpad-delete"))))
               (test-assert
                (and (tool-result-success-p deleted)
                     (not (uiop:directory-exists-p
                           (lisp-scratchpad-root context))))
                "scratchpad-delete clears the exactly observed conversation root")))
        (ignore-errors (tool-registry-close-runtime-state registry))
        (ignore-errors (sbcl-worker-pool-stop-all pool))
        (platform-delete-directory-tree *platform* root
                                        :validate          t
                                        :if-does-not-exist ':ignore))))
  nil)

(-> test-lisp-worker-failure-diagnostics () null)
(defun test-lisp-worker-failure-diagnostics ()
  "Test a failed system load reports the compiler diagnostic that caused it."
  (with-test-configuration (configuration root)
    (let ((asd    (merge-pathnames "diagnostic-fixture/autolith-diagnostic-fixture.asd" root))
          (worker (lisp-worker-create configuration :name "diagnostics")))
      (ensure-directories-exist asd)
      (with-open-file (stream asd :direction ':output :if-exists ':supersede)
        (write-line "(asdf:defsystem #:autolith-diagnostic-fixture :components ((:file \"broken\")))" stream))
      (with-open-file (stream (merge-pathnames "broken.lisp" asd)
                              :direction ':output :if-exists ':supersede)
        (write-line "(defun autolith-diagnostic-fixture () (cl-user::list (uiop:autolith-not-external-symbol)))" stream))
      (unwind-protect
           (progn
             (dolist (case '(("(/ 1 0)" :division-by-zero)
                             ("(error \"boom-custom\")" :simple-error)
                             ("(+ 1 \"two\")" :type-error)))
               (let ((result (worker-response-tool-result
                              (lisp-worker-request worker ':eval (list :forms (list (first case)))))))
                 (test-assert
                  (and (not (tool-result-success-p result))
                       (eq (tool-result-error-code result) (second case)))
                  "Worker failures retain fixed condition categories across the process boundary.")))
             (test-assert
              (eq (tool-result-error-code
                   (worker-response-tool-result
                    '(:response :status :error :condition-type "PRIVATE-CUSTOM-CONDITION")))
                  ':worker-failure)
              "Unknown worker classes use a fixed category instead of exporting their names.")
             (let ((result (worker-response-tool-result
                            (lisp-worker-request worker ':load-system
                                                 (list :system       "autolith-diagnostic-fixture"
                                                       :asd-pathname (namestring asd))))))
               (test-assert (not (tool-result-success-p result))
                            "a system with a compile error fails to load")
               (let* ((content      (tool-result-content result))
                      (output-start (search "Output:" content))
                      (output       (and output-start
                                         (subseq content output-start
                                                 (search "Backtrace:" content
                                                         :start2 output-start)))))
                 (test-assert (and output
                                   (search "AUTOLITH-NOT-EXTERNAL-SYMBOL" (string-upcase output)))
                              "the failed load reports the compiler diagnostic, not only the condition"))))
        (lisp-worker-stop worker))))
  nil)
