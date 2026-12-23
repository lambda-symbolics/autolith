(in-package #:autolith)

;;;; -- LSP Integration Tests --

(-> lsp-client-tests--configuration (&key (:name string) (:command string)) lsp-server-configuration)
(defun lsp-client-tests--configuration (&key (name "test") (command "test-lsp"))
  "Build a small server configuration for client tests."
  (make-instance 'lsp-server-configuration :name name :command command :arguments nil
                 :extensions '(".txt") :language-id "text" :root-markers nil
                 :initialization-options (json-object) :settings (json-object)
                 :disabled-p nil))

(-> lsp-client-tests--client ((or pathname string) &key (:capabilities t) (:transport t)) lsp-client)
(defun lsp-client-tests--client (root &key capabilities transport)
  "Build a client without starting a process."
  (let ((client (make-instance 'lsp-client
                               :configuration (lsp-client-tests--configuration)
                               :root          (uiop:ensure-directory-pathname root))))
    (setf (lsp-client-capabilities client) (or capabilities (json-object))
          (lsp-client-transport client) transport)
    client))

(defmacro lsp-client-tests--assert (form)
  "Record a client-test assertion with a stable description."
  `(test-assert ,form "LSP client assertion"))

(defmacro lsp-client-tests--with-replacements (replacements &body body)
  "Run BODY while temporarily replacing the listed functions."
  `(test-call-with-function-replacements ,replacements (lambda () ,@body)))

(-> lsp-client-tests--write (configuration string string) pathname)
(defun lsp-client-tests--write (configuration name text)
  "Write TEXT beneath CONFIGURATION's temporary workspace."
  (test-write-text (merge-pathnames name (test-configuration-root configuration))
                   text :external-format ':default))

(-> test-lsp-result-bounds () null)
(defun test-lsp-result-bounds ()
  "Keep bounded LSP documents valid through successful tool result transport."
  (let ((nested 0))
    (dotimes (index 1000) (setf nested (vector nested)))
    (dolist (value (list (json-object "message" (make-string 50000 :initial-element #\"))
                         (make-array 10000 :initial-element (json-object "severity" 1 "message" "error"))
                         (json-object (make-string 30000 :initial-element #\x) "large key")
                         nested))
      (dolist (limit '(64 8000 24000))
        (let* ((text    (lsp-tool--render value limit))
               (result  (tool-success text))
               (decoded (json-decode (tool-result-content result))))
          (test-assert (and (<= (length text) (min limit 8000))
                            (string= text (tool-result-content result))
                            (json-object-p decoded) (json-get decoded "truncated"))
                       "large LSP values retain valid JSON and explicit truncation after transport"))))
    (let* ((value   (json-object "server" "small" "result" (vector 1 "hello")))
           (decoded (json-decode (lsp-tool--render value))))
      (test-assert (and (equal "small" (json-get decoded "server"))
                        (equalp #(1 "hello") (json-get decoded "result"))
                        (not (json-get decoded "truncated")))
                   "complete small results preserve their structured values"))))

(-> test-lsp-tool-position-and-query () null)
(defun test-lsp-tool-position-and-query ()
  "Test one-based UTF-16 tool positions and read-only query dispatch."
  (with-test-configuration (configuration)
    (let* ((path      (lsp-client-tests--write configuration "a.txt" "a😀
"))
           (document  (make-instance 'lsp-document :path path :text "a😀
"))
           (client    (lsp-client-tests--client (config :working-directory configuration)
                                                :capabilities (json-object "hoverProvider" t)
                                                 :transport   (list :live t)))
           (arguments (json-object "operation" "hover" "line" 1 "character" 4)))
      (lsp-client-tests--assert (= 0 (json-get (lsp-tool--position document arguments) "line")))
      (lsp-client-tests--assert (= 3 (json-get (lsp-tool--position document arguments) "character")))
      (lsp-client-tests--with-replacements
       (list (list 'lsp-transport-request
                    (lambda (transport method params &key cancel-p)
                     (declare (ignore transport method params cancel-p))
                     (json-object "contents" "ok"))))
       (lsp-client-tests--assert (string= (json-get (lsp-tool--query client document arguments) "contents") "ok")))))
  nil)

(-> lsp-tests--call-with-activation (function) t)
(defun lsp-tests--call-with-activation (function)
  "Call FUNCTION while the language server lode owns its native contributions."
  (let ((run (lode-activate "autolith-lsp")))
    (unwind-protect
         (funcall function)
      (lode-deactivate run))))

(-> test-lsp-tool-conditional-registration () null)
(defun test-lsp-tool-conditional-registration ()
  "Test that an active lode registers native tools for configured registries."
  (lsp-tests--call-with-activation
   (lambda ()
     (with-test-configuration (configuration)
       (labels ((status (configuration)
                  (let ((registry (make-default-tool-registry :configuration configuration)))
                    (unwind-protect
                         (tool-registry-find registry "lsp" "status")
                      (tool-registry-close-runtime-state registry)))))
         (test-assert (null (status configuration))
                      "missing lsp.sexp registers no LSP tools")
         (lsp-configuration-tests--write
          configuration
          "(:version 1 :servers ((:name \"c\" :command \"clangd\" :extensions (\".c\") :language-id \"c\")))")
         (test-assert (typep (status configuration) 'lsp-status-tool)
                      "an enabled server registers native LSP tools")
         (lsp-configuration-tests--write
          configuration
          "(:version 1 :servers ((:name \"c\" :command \"clangd\" :extensions (\".c\") :language-id \"c\" :disabled-p t)))")
         (test-assert (null (status configuration))
                      "only disabled servers register no LSP tools")
         (lsp-configuration-tests--write configuration "(:version 1 :bogus t)")
         (test-assert (typep (status configuration) 'lsp-status-tool)
                      "malformed lsp.sexp keeps LSP tools registered so the error surfaces")
         (test-assert (null (status nil))
                      "registries without a configuration register no LSP tools")))))
  nil)

(-> lsp-tests--cancelled-p (function) boolean)
(defun lsp-tests--cancelled-p (function)
  "Return true when FUNCTION signals a typed LSP cancellation."
  (handler-case (progn (funcall function) nil)
    (cl-lsp:lsp-cancelled () t)))

(-> lsp-tests--tool-context (configuration tool-registry) tool-context)
(defun lsp-tests--tool-context (configuration registry)
  "Build a tool context rooted in CONFIGURATION's temporary workspace."
  (make-instance 'tool-context :configuration configuration :registry registry :worker nil
                               :conversation (conversation-create configuration)))

(-> lsp-tests--gated-retirement (tool-registry function) null)
(defun lsp-tests--gated-retirement (registry operation)
  "Run OPERATION to a barrier, close REGISTRY, then check admission on reentry."
  (let ((entered (sb-thread:make-semaphore))
        (release (sb-thread:make-semaphore))
        (worker  nil)
        (closer  nil))
    (unwind-protect
         (progn
           (setf worker
                 (sb-thread:make-thread
                  (lambda ()
                    (lsp-tests--cancelled-p
                     (lambda ()
                       (funcall operation
                                (lambda ()
                                  (sb-thread:signal-semaphore entered)
                                  (sb-thread:wait-on-semaphore release :timeout 15))))))))
           (test-assert (sb-thread:wait-on-semaphore entered :timeout 15) "The invocation reaches the retirement barrier.")
           (setf closer (sb-thread:make-thread (lambda () (tool-registry-close-runtime-state registry) t)))
           (test-assert (sb-thread:join-thread closer :timeout 15 :default nil) "Final close completes before releasing the invocation.")
           (sb-thread:signal-semaphore release)
           (test-assert (sb-thread:join-thread worker :timeout 15 :default nil) "The resumed operation signals LSP-CANCELLED."))
      (sb-thread:signal-semaphore release)
      (dolist (thread (list worker closer))
        (when thread
          (sb-thread:join-thread thread :timeout 15 :default nil)))))
  nil)

(-> test-lsp-retired-admission () null)
(defun test-lsp-retired-admission ()
  "Test cancellation during captured tool dispatch, configuration and client admission."
  (with-test-configuration (base root)
    (let* ((configuration  (configuration-copy base :working-directory root))
           (path           (lsp-client-tests--write configuration "admission.txt" "fixture"))
           (configurations (list (lsp-client-tests--configuration))))
      (dolist (stage '(:dispatch :loader :map :root :restart :semantic))
        (let* ((registry     (lsp-register-tools (make-instance 'tool-registry)))
               (context      (lsp-tests--tool-context configuration registry))
               (query        (tool-registry-find registry "lsp" "query"))
               (manager      (lsp-tool-manager query))
               (tool         (tool-registry-find registry "lsp"
                                                 (case stage (:restart
                                                              "restart")
                                                             (:semantic
                                                              "semantic")
                                                             (t
                                                              "query"))))
               (arguments    (json-object "path" (namestring path) "operation" "inspect"))
               (configure    (symbol-function 'lsp-manager-configure))
               (check-active (symbol-function 'cl-lsp:lsp-manager-check-active))
               (close        (symbol-function 'lsp-manager-close))
               (loads        0)
               (starts       0))
          (unwind-protect
               (lsp-tests--gated-retirement
                registry
                (lambda (pause)
                  (lsp-client-tests--with-replacements
                   (list (list 'lsp-load-configurations
                               (lambda (ignored)
                                 (declare (ignore ignored))
                                 (incf loads)
                                 (when (eq stage ':loader)
                                   (funcall pause))
                                 configurations))
                         (list 'lsp-manager-configure
                               (lambda (target configuration)
                                 (prog1 (funcall configure target configuration)
                                   (when (eq stage ':map)
                                     (funcall pause)))))
                         (list 'cl-lsp:lsp-project-root
                               (lambda (&rest ignored)
                                 (declare (ignore ignored))
                                 (funcall pause)
                                 root))
                         (list 'lsp-manager-close
                               (lambda (target &rest options)
                                 (prog1 (apply close target options)
                                   (when (and (eq target manager) (eq stage ':restart))
                                     (funcall pause)))))
                         (list 'cl-lsp:lsp-manager-check-active
                               (lambda (target)
                                 (prog1 (funcall check-active target)
                                   (when (and (eq target manager) (eq stage ':semantic))
                                     (funcall pause)))))
                         (list 'cl-lsp::lsp-client--open
                               (lambda (ignored)
                                 (declare (ignore ignored))
                                 (incf starts)
                                 nil)))
                   (when (eq stage ':dispatch)
                     (funcall pause))
                   (tool-execute tool context arguments))))
            (tool-registry-close-runtime-state registry))
          (test-assert (and (zerop starts)
                            (= loads (if (member stage '(:dispatch :restart :semantic)) 0 1)))
                       "The retired call cannot do new configuration or process work.")))))
  nil)

(-> test-lsp-lode-lifecycle () null)
(defun test-lsp-lode-lifecycle ()
  "Test that activation owns native managers in existing and future registries."
  (with-test-configuration (configuration)
    (lsp-configuration-tests--write
     configuration
     "(:version 1 :servers ((:name \"c\" :command \"clangd\" :extensions (\".c\") :language-id \"c\")))")
    (let* ((*lode-manager*        (make-instance 'autolith-manager:manager))
           (*lode-runs*           (make-hash-table :test #'equal))
           (*lode-installations*  (make-hash-table :test #'eq))
           (*lode-skill-registry* (make-hash-table :test #'equal))
           (early                 (make-default-tool-registry :configuration configuration))
           (late                  nil)
           (run                   nil)
           (closed                nil)
           (retire-manager        (symbol-function 'cl-lsp:lsp-manager-retire)))
      (unwind-protect
           (lsp-client-tests--with-replacements
            (list (list 'cl-lsp:lsp-manager-retire
                        (lambda (manager)
                          (push manager closed)
                          (funcall retire-manager manager))))
            (setf run (lode-activate "autolith-lsp" :registry early :configuration configuration)
                  late (make-default-tool-registry :configuration configuration))
            (let* ((registries (list early late))
                   (managers   (mapcar (lambda (registry)
                                         (let ((tool (tool-registry-find registry "lsp" "status")))
                                           (test-assert (typep tool 'lsp-status-tool)
                                                        "An active lode registers native LSP tools.")
                                           (lsp-tool-manager tool)))
                                       registries)))
              (test-assert (not (eq (first managers) (second managers)))
                           "Each registry owns a separate language server manager.")
              (lode-deactivate run)
              (setf run nil)
              (loop for registry in registries
                    for manager in managers
                    do (test-assert (= 1 (count manager closed :test #'eq))
                                    "Deactivation closes each shared native runtime once.")
                       (test-assert (null (tool-registry-find registry "lsp" "status"))
                                    "Deactivation removes the owned tools."))
              (dolist (manager managers)
                (test-assert (lsp-tests--cancelled-p (lambda () (cl-lsp:lsp-manager-check-active manager)))
                             "Deactivation terminally fences each captured manager."))
              (setf run (lode-activate "autolith-lsp" :registry late :configuration configuration))
              (loop for registry in registries
                    for manager in managers
                    for tool = (tool-registry-find registry "lsp" "status")
                    do (test-assert (and (typep tool 'lsp-status-tool)
                                         (not (eq manager (lsp-tool-manager tool))))
                                    "Reactivation installs fresh native managers in both registries."))))
        (when run (lode-deactivate run))
        (when late (tool-registry-close-runtime-state late))
        (tool-registry-close-runtime-state early))))
  nil)

(-> test-lsp-session-context () null)
(defun test-lsp-session-context ()
  "Contribute configured server names to provider request context."
  (with-test-configuration (configuration)
    (let ((conversation
            (conversation-create configuration :identifier "lsp-context")))
      (labels ((contribution ()
                 (lsp-context-contribution
                  (make-instance 'request-context
                                 :configuration   configuration
                                 :conversation    conversation
                                 :tool-namespaces #()))))
        (test-assert (null (contribution))
                     "missing lsp.sexp contributes no session context")
        (lsp-configuration-tests--write
         configuration
         "(:version 1 :servers ((:name \"clangd\" :command \"clangd\" :extensions (\".c\") :language-id \"c\") (:name \"disabled-one\" :command \"x\" :extensions (\".x\") :language-id \"x\" :disabled-p t)))")
        (let* ((contribution (contribution))
               (instruction
                 (and contribution
                      (context-contribution-instruction contribution))))
          (test-assert (typep contribution 'context-contribution)
                       "configured servers contribute session context")
          (test-assert (search "clangd" instruction)
                       "the contribution names enabled servers")
          (test-assert (not (search "disabled-one" instruction))
                       "disabled servers stay unnamed"))
        (lsp-configuration-tests--write configuration "(:version 1 :bogus t)")
        (test-assert (null (contribution))
                     "malformed lsp.sexp contributes no session context")
        (lsp-configuration-tests--write
         configuration
         "(:version 1 :servers ((:name \"c1\" :command \"x\" :extensions (\".c\") :language-id \"c\") (:name \"c2\" :command \"x\" :extensions (\".c\") :language-id \"c\") (:name \"c3\" :command \"x\" :extensions (\".c\") :language-id \"c\") (:name \"c4\" :command \"x\" :extensions (\".c\") :language-id \"c\") (:name \"c5\" :command \"x\" :extensions (\".c\") :language-id \"c\")))")
        (let ((instruction
                (context-contribution-instruction (contribution))))
          (test-assert (and (search "c1" instruction)
                            (search "more" instruction))
                       "long server lists are summarized")))))
  nil)

(-> test-lsp-edit-diagnostics-completion () null)
(defun test-lsp-edit-diagnostics-completion ()
  "Test that diagnostic follow-up follows activation and preserves completed edits."
  (dolist (outcome '(:success :failure :cancelled))
    (with-test-configuration (base-configuration root)
      (let* ((configuration (configuration-copy base-configuration :working-directory root))
             (path          (lsp-client-tests--write configuration "diagnostics.txt" "before"))
             (registry      (lsp-register-tools (make-default-tool-registry)))
             (context       (make-instance 'tool-context :configuration configuration :worker nil
                                                  :registry registry :conversation (conversation-create configuration)))
             (reports       (vector (json-object "server" "test" "result"
                                           (json-object "diagnostics" #()))))
             (run           nil)
             (calls         0))
        (unwind-protect
             (lsp-client-tests--with-replacements
              (list
               (list 'lsp-tool--call-for-file
                     (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (incf calls)
                       (ecase outcome
                         (:success
                          reports)
                         (:failure
                          (error 'lsp-error :message "Fixture diagnostics failure."))
                         (:cancelled
                          (error 'cl-lsp:lsp-cancelled :message "Retired after the save."))))))
              (loop for active-p in '(t nil t)
                    for index from 0
                    for content = (format nil "after-~D" index)
                    do (if active-p
                           (setf run (lode-activate "autolith-lsp"))
                           (progn
                             (lode-deactivate run)
                             (setf run nil)))
                       (setf calls 0)
                       (let* ((read-result (test-resource-call registry context
                                                              :namespace "resource" :name "read"
                                                              :arguments (list "uri" "workspace:diagnostics.txt")))
                              (revision    (test-resource-field (tool-result-content read-result) "Revision: "))
                              (result      (test-resource-call
                                             registry context :namespace "resource" :name "edit"
                                             :arguments
                                             (list "uri" "workspace:diagnostics.txt" "base-revision" revision
                                                   "operations" (vector (json-object "op" "replace-lines" "start-line" 1
                                                                                     "end-line" 1 "content" content))))))
                         (test-assert (= calls (if active-p 1 0))
                                      "Diagnostic follow-up follows activation, removal and reactivation.")
                         (when (eq outcome ':cancelled)
                           (test-assert (not (search "Retired after the save" (tool-result-content result)))
                                        "Cancellation does not decorate a successful saved edit."))
                         (test-assert (and (tool-result-success-p result)
                                           (string= content (string-trim '(#\Newline #\Return)
                                                                         (uiop:read-file-string path))))
                                      "The saved edit is complete after diagnostic success or failure."))))
          (when run (lode-deactivate run))
          (tool-registry-close-runtime-state registry)))))
  nil)

(-> lsp-tests--stdio-fixture (pathname (option keyword)) lsp-server-configuration)
(defun lsp-tests--stdio-fixture (marker stage)
  "Run a framed SBCL fixture that answers document symbols unless blocked at STAGE."
  (make-instance
   'lsp-server-configuration :name (if stage "blocked" "fixture") :extensions '(".txt") :language-id "text"
   :command (namestring sb-ext:*runtime-pathname*)
   :arguments
   (list "--noinform" "--no-sysinit" "--no-userinit" "--non-interactive" "--eval"
         (let ((*package*      (find-package '#:autolith))
               (*print-pretty* nil))
           (prin1-to-string
            `(labels ((read-frame ()
                        (let ((size nil))
                          (loop for line = (read-line *standard-input* nil nil)
                                while (and line (plusp (length (string-trim '(#\Return) line))))
                                do (when (search "Content-Length:" line)
                                     (setf size (parse-integer line :start 15 :junk-allowed t))))
                          (when size
                            (let ((body (make-string size)))
                              (read-sequence body *standard-input*)
                              body))))

                      (reply (id result)
                        (let ((body (format nil "{\"jsonrpc\":\"2.0\",\"id\":~A,\"result\":~A}" id result)))
                          (format t "Content-Length: ~D~C~C~C~C~A" (length body)
                                  #\Return #\Newline #\Return #\Newline body)
                          (finish-output)))

                      (block-reply ()
                        (with-open-file (stream ,(namestring marker) :direction ':output)
                          (write-line "Received the request." stream))
                        (loop (sleep 60))))
               (assert (search "initialize" (read-frame)))
               ,(if (eq stage ':initialize)
                    '(block-reply)
                    `(progn
                       (reply 1 "{\"capabilities\":{\"documentSymbolProvider\":true}}")
                       (loop for request = (read-frame)
                             while request
                             do (cond
                                  ((search "textDocument/documentSymbol" request)
                                   ,(if (eq stage ':rpc) '(block-reply) '(reply 2 "[]")))
                                  ((search "shutdown" request)
                                   (reply 3 "null"))
                                  ((search "exit" request)
                                   (return))))))))))))

(-> test-lsp-retire-stdio () null)
(defun test-lsp-retire-stdio ()
  "Test cancellation and reaping of blocked initialization and requests through LSP tools."
  (with-test-configuration (base root)
    (let* ((configuration (configuration-copy base :working-directory root))
           (path          (lsp-client-tests--write configuration "fixture.txt" "fixture"))
           (arguments     (json-object "path" (namestring path) "operation" "document-symbols")))
      (dolist (stage '(:initialize :rpc nil))
        (let* ((registry (lsp-register-tools (make-instance 'tool-registry)))
               (context  (lsp-tests--tool-context configuration registry))
               (query    (tool-registry-find registry "lsp" "query"))
               (restart  (tool-registry-find registry "lsp" "restart"))
               (marker   (merge-pathnames (format nil "received-~A" stage) root))
               (server   (lsp-tests--stdio-fixture marker stage))
               (open     (symbol-function 'cl-lsp::lsp-transport--start-workers))
               (starts   nil)
               (worker   nil)
               (closer   nil))
          (lsp-client-tests--with-replacements
           (list (list 'lsp-load-configurations
                       (lambda (ignored)
                         (declare (ignore ignored))
                         (if stage (list server (lsp-tests--stdio-fixture marker nil)) (list server))))
                 (list 'cl-lsp::lsp-transport--start-workers
                       (lambda (transport)
                         (prog1 (funcall open transport)
                           (push (list transport (cl-lsp::lsp-transport-process transport)
                                       (copy-list (cl-lsp::lsp-transport-threads transport)))
                                 starts)))))
           (unwind-protect
                (if stage
                    (progn
                      (setf worker
                            (sb-thread:make-thread
                             (lambda ()
                               (lsp-tests--cancelled-p (lambda () (tool-execute query context arguments))))))
                      (test-assert (loop repeat 1000 thereis (probe-file marker) do (sleep 0.01))
                                   "The server receives the framed request before closing the registry.")
                      (setf closer (sb-thread:make-thread (lambda () (tool-registry-close-runtime-state registry) t)))
                      (test-assert (sb-thread:join-thread closer :timeout 15 :default nil)
                                   "Final registry close interrupts a server withholding its response.")
                      (test-assert (sb-thread:join-thread worker :timeout 15 :default nil)
                                   "The blocked tool signals LSP-CANCELLED.")
                      (test-assert (= 1 (length starts)) "Cancellation prevents any second server start."))
                    (loop for index below 2
                          for result = (tool-execute query context arguments)
                          for rows = (json-decode (tool-result-content result))
                          do (test-assert (and (tool-result-success-p result)
                                               (vectorp rows) (= 1 (length rows))
                                               (equalp #() (json-get (aref rows 0) "result")))
                                          "The live query receives an empty document-symbol result.")
                          when (zerop index)
                            do (test-assert (tool-result-success-p (tool-execute restart context (json-object)))
                                            "The live restart succeeds.")
                          finally (test-assert (= 2 (length starts)) "Live restart permits one new process.")))
             (tool-registry-close-runtime-state registry)
             (dolist (thread (list worker closer))
               (when thread
                 (sb-thread:join-thread thread :timeout 15 :default nil))))
           (dolist (start starts)
             (destructuring-bind (transport process threads) start
               (test-assert (and process (not (uiop:process-alive-p process))) "The server process is reaped.")
               (test-assert (and threads (notany #'sb-thread:thread-alive-p threads)) "All transport workers stop.")
               (test-assert (notany #'open-stream-p
                                    (list (cl-lsp::lsp-transport-input transport)
                                          (cl-lsp::lsp-transport-output transport)
                                          (cl-lsp::lsp-transport-error-output transport)))
                            "All server pipes are closed."))))))))
  nil)
