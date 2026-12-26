(in-package #:autolith)

(define-condition test-mcp-fatal-condition (serious-condition)
  ()
  (:documentation "A non-error serious condition used to test fatal propagation."))

;;;; -- Scripted MCP Transport --

(defclass test-mcp-transport (mcp-transport)
  ((handler
    :initarg       :handler
    :reader        test-mcp-transport-handler
    :type          function
    :documentation "The deterministic JSON-RPC request handler.")
   (before-request
    :initarg       :before-request
    :initform      nil
    :reader        test-mcp-transport-before-request
    :type          (option function)
    :documentation "Optional hook before a request reaches the route check.")
   (requests
    :initform      nil
    :accessor      test-mcp-transport-requests
    :type          list
    :documentation "Requests observed in chronological order.")
   (notifications
    :initform      nil
    :accessor      test-mcp-transport-notifications
    :type          list
    :documentation "Notifications observed in chronological order.")
   (binding
    :initform      nil
    :accessor      test-mcp-transport-binding
    :documentation "The identity of this open route, or NIL when closed.")
   (lock
    :initform      (make-lock "Scripted MCP route")
    :reader        test-mcp-transport-lock
    :documentation "Serialize binding changes with scripted request admission.")
   (close-count
    :initform      0
    :accessor      test-mcp-transport-close-count
    :type          (integer 0)
    :documentation "The number of explicit close operations."))
  (:documentation "A deterministic in-memory MCP transport for Autolith tests."))

(defmethod mcp-transport-open ((transport test-mcp-transport))
  "Open scripted TRANSPORT."
  (with-lock-held ((test-mcp-transport-lock transport))
    (unless (test-mcp-transport-binding transport)
      (setf (test-mcp-transport-binding transport) (list ':open))))
  transport)

(-> test-mcp-transport-open-p (test-mcp-transport) boolean)
(defun test-mcp-transport-open-p (transport)
  "Return the scripted transport's logical open state."
  (not (null (mcp-transport--capture-binding transport))))

(defmethod mcp-transport-open-p ((transport test-mcp-transport))
  "Return scripted TRANSPORT's logical open state."
  (test-mcp-transport-open-p transport))

(defmethod mcp-transport--capture-binding ((transport test-mcp-transport))
  "Return the stable token of the open scripted route."
  (with-lock-held ((test-mcp-transport-lock transport))
    (test-mcp-transport-binding transport)))

(defmethod mcp-transport-request
    ((transport test-mcp-transport) request timeout)
  "Record REQUEST and dispatch it through TRANSPORT's deterministic handler."
  (declare (ignore timeout))
  (when-let ((before (test-mcp-transport-before-request transport)))
    (funcall before transport request))
  (with-lock-held ((test-mcp-transport-lock transport))
    (mcp-transport--check-binding request (test-mcp-transport-binding transport))
    (setf (test-mcp-transport-requests transport)
          (nconc (test-mcp-transport-requests transport) (list request))))
  (funcall (test-mcp-transport-handler transport) transport request))

(defmethod mcp-transport-notify
    ((transport test-mcp-transport) notification timeout)
  "Record one JSON-RPC NOTIFICATION."
  (declare (ignore timeout))
  (setf (test-mcp-transport-notifications transport)
        (nconc (test-mcp-transport-notifications transport)
               (list notification)))
  nil)

(defmethod mcp-transport-set-protocol-version
    ((transport test-mcp-transport) version)
  "Accept the negotiated VERSION for scripted TRANSPORT."
  (declare (ignore version))
  transport)

(defmethod mcp-transport-close ((transport test-mcp-transport))
  "Close scripted TRANSPORT and record the operation."
  (with-lock-held ((test-mcp-transport-lock transport))
    (incf (test-mcp-transport-close-count transport))
    (setf (test-mcp-transport-binding transport) nil
          (test-mcp-transport-requests transport) nil
          (test-mcp-transport-notifications transport) nil))
  nil)

(-> test-mcp--rpc-result (hash-table t) hash-table)
(defun test-mcp--rpc-result (request result)
  "Return one successful JSON-RPC response to REQUEST carrying RESULT."
  (json-object
   "jsonrpc" "2.0"
   "id" (json-get request "id")
   "result" result))

(-> test-mcp--tool-definition
    (string &key (:description string)
                 (:read-only-p boolean)
                 (:destructive-p boolean)
                 (:task-required-p boolean))
    hash-table)
(defun test-mcp--tool-definition
    (name &key
          (description "")
          read-only-p
          (destructive-p t)
          task-required-p)
  "Return one scripted MCP tool named NAME."
  (let ((definition
          (json-object
           "name" name
           "description" description
           "inputSchema"
           (json-object
            "type" "object"
            "properties"
            (json-object
             "value" (json-object "type" "string"))
            "additionalProperties" (json-false))
           "annotations"
           (json-object
            "readOnlyHint" (if read-only-p t (json-false))
            "destructiveHint" (if destructive-p t (json-false))))))
    (when task-required-p
      (setf
       (gethash "execution" definition)
       (json-object "taskSupport" "required")))
    definition))

(-> test-mcp--handler (test-mcp-transport hash-table) hash-table)
(defun test-mcp--handler (transport request)
  "Return deterministic initialization, tool, and resource responses."
  (declare (ignore transport))
  (let ((method (json-get request "method")))
    (cond
      ((string= method "initialize")
       (test-mcp--rpc-result
        request
        (json-object
         "protocolVersion" "2025-11-25"
         "capabilities"
         (json-object
          "tools" (json-object "listChanged" (json-false))
          "resources" (json-object "subscribe" (json-false))
          "prompts" (json-object "listChanged" (json-false)))
         "serverInfo"
         (json-object "name" "autolith-test" "version" "1")
         "instructions" "Use only the deterministic test fixture.")))
      ((string= method "tools/list")
       (test-mcp--rpc-result
        request
        (json-object
         "tools"
         (vector
          (test-mcp--tool-definition
           "read file"
           :description   "Read a deterministic value."
           :read-only-p   t
           :destructive-p nil)
          (test-mcp--tool-definition
           "read/file"
           :description   "Exercise a provider-name collision."
           :read-only-p   t
           :destructive-p nil)
          (test-mcp--tool-definition
           "mutate"
           :description "Exercise approval metadata.")
          (test-mcp--tool-definition
           "error"
           :description "Return one MCP isError result.")
          (test-mcp--tool-definition
           "image"
           :description "Return one MCP image result.")
          (test-mcp--tool-definition
           "background-only"
           :description     "Require unsupported MCP task execution."
           :task-required-p t)))))
      ((string= method "tools/call")
       (let ((name (json-get (json-get request "params") "name")))
         (cond
           ((string= name "read file")
            (test-mcp--rpc-result
             request
             (json-object
              "content"
              (vector
               (json-object "type" "text" "text" "first")
               (json-object
                "type" "resource"
                "resource"
                (json-object
                 "uri" "test://embedded"
                 "mimeType" "text/plain"
                 "text" "second")))
              "structuredContent"
              (json-object "answer" 42)
              "isError" (json-false))))
           ((string= name "error")
            (test-mcp--rpc-result
             request
             (json-object
              "content"
              (vector
               (json-object
                "type" "text"
                "text" "server-declared failure"))
              "isError" t)))
           ((string= name "image")
            (test-mcp--rpc-result
             request
             (json-object
              "content"
              (vector
               (json-object
                "type" "text"
                "text" "before image")
               (json-object
                "type" "image"
                "mimeType" "image/png"
                "data" *test-conversation-tiny-png*)
               (json-object
                "type" "resource"
                "resource" (json-object "uri" "test://embedded-image"
                                        "mimeType" "image/png"
                                        "blob" *test-conversation-tiny-png*))
               (json-object
                "type" "text"
                "text" "after image"))
              "isError" (json-false))))
           (t
            (test-mcp--rpc-result
             request
             (json-object
              "content"
              (vector
               (json-object "type" "text" "text" "mutated"))
              "isError" (json-false)))))))
      ((string= method "resources/list")
       (test-mcp--rpc-result
        request
        (json-object
         "resources"
         (vector
          (json-object
           "uri" "test://resource"
           "name" "test resource"
           "mimeType" "text/plain")))))
      ((string= method "resources/templates/list")
       (test-mcp--rpc-result
        request
        (json-object
         "resourceTemplates"
         (vector
          (json-object
           "uriTemplate" "test://item/{identifier}"
           "name" "test template")))))
      ((string= method "resources/read")
       (test-mcp--rpc-result
        request
        (json-object
         "contents"
         (vector
          (json-object
           "uri" "test://resource"
           "mimeType" "text/plain"
           "text" "resource body")))))
      ((string= method "prompts/list")
       (test-mcp--rpc-result
        request
        (json-object
         "prompts"
         (vector
          (json-object
           "name" "summarize"
           "description" "Summarize one input.")))))
      ((string= method "prompts/get")
       (test-mcp--rpc-result
        request
        (json-object
         "description" "Resolved deterministic prompt."
         "messages"
         (vector
          (json-object
           "role" "user"
           "content"
           (json-object "type" "text" "text" "Summarize this."))
          (json-object
           "role" "assistant"
           "content"
           (json-object
            "type" "image"
            "mimeType" "image/png"
            "data" *test-conversation-tiny-png*))))))
      (t
       (error "Unexpected scripted MCP method ~S." method)))))

(-> test-mcp--create-manager (configuration &rest mcp-server-runtime) mcp-manager)
(defun test-mcp--create-manager (configuration &rest runtimes)
  "Return a manager of RUNTIMES in a new connection pool."
  (mcp-manager--create configuration (mcp-manager-pool-create) :runtimes runtimes))

(-> test-mcp--publish (mcp-manager) null)
(defun test-mcp--publish (manager)
  "Publish the current state of all servers of MANAGER."
  (let ((discovery (mcp-manager-discovery manager)))
    (dolist (entry (mcp-discovery-entries discovery))
      (mcp-discovery--publish discovery entry)))
  nil)

(-> test-mcp--connect (mcp-manager) null)
(defun test-mcp--connect (manager)
  "Connect all servers of MANAGER and publish the discovered tools."
  (mapc #'mcp-server-runtime-connect (mcp-manager-runtimes manager))
  (test-mcp--publish manager))

(-> test-mcp--lease (tool-registry mcp-manager) tool-registry)
(defun test-mcp--lease (registry manager)
  "Register the tools of MANAGER in REGISTRY and return REGISTRY."
  (incf (mcp-discovery-leases (mcp-manager-discovery manager)))
  (mcp-tool-registry--install-lease registry manager))

(-> test-mcp--tool-objects (mcp-manager mcp-registry-binding) list)
(defun test-mcp--tool-objects (manager binding)
  "Return new provider tools for the published tools of MANAGER."
  (loop for (runtime snapshot nil client) in (mcp-manager--discovery-observations manager)
        append (mcp-tools--project-runtime-tools runtime manager snapshot
                                                 :client client :binding binding)))

(-> test-mcp--manager
    (configuration &key (:approval keyword))
    (values mcp-manager test-mcp-transport))
(defun test-mcp--manager (configuration &key (approval ':read-only))
  "Return a ready scripted MCP manager and its transport."
  (let* ((server-configuration
           (mcp-server-configuration-create
            :name                    "Test Server"
            :transport
            '(:type :stdio :command "/bin/true")
            :approval                approval
            :trusted-read-only-tools (when (eq approval ':read-only) '("read file"))))
         (transport
           (make-instance
            'test-mcp-transport
            :handler #'test-mcp--handler))
         (client
           (make-mcp-client
            transport
            :name    "autolith-test"
            :version "1"))
         (runtime
           (make-instance
            'mcp-server-runtime
            :configuration       server-configuration
            :registration-source ':runtime
            :provider-namespace  "mcp__test_server"
            :client              client))
         (manager
           (test-mcp--create-manager configuration runtime)))
    (test-mcp--connect manager)
    (values manager transport)))

(-> test-mcp--tool-with-raw-name
    (tool-registry string)
    (option mcp-provider-tool))
(defun test-mcp--tool-with-raw-name (registry raw-name)
  "Return REGISTRY's MCP tool with exact RAW-NAME, activating it when needed."
  (let ((tool
          (or (find raw-name
                    (tool-registry-tools registry)
                    :test #'string=
                    :key
                    (lambda (candidate)
                      (and (typep candidate 'mcp-provider-tool)
                           (mcp-tool-name
                            (mcp-provider-tool-raw-tool candidate)))))
              (find raw-name
                    (mcp-tool-registry-discovered-tools registry)
                    :test #'string=
                    :key
                    (lambda (candidate)
                      (mcp-tool-name
                       (mcp-provider-tool-raw-tool candidate)))))))
    (when tool
      (mcp-tool-registry-activate-tools registry (list tool)))
    tool))

(-> test-mcp--activate-first-provider-tool (tool-registry) (option mcp-provider-tool))
(defun test-mcp--activate-first-provider-tool (registry)
  "Activate and return REGISTRY's first discovered MCP provider tool."
  (let ((tool (first (mcp-tool-registry-discovered-tools registry))))
    (when tool
      (mcp-tool-registry-activate-tools registry (list tool)))
    tool))

(-> test-mcp--context
    (configuration conversation tool-registry)
    tool-context)
(defun test-mcp--context (configuration conversation registry)
  "Return one MCP test tool context."
  (make-instance
   'tool-context
   :configuration configuration
   :worker        nil
   :conversation  conversation
   :registry      registry))

(-> test-mcp--generation-rediscovery () null)
(defun test-mcp--generation-rediscovery ()
  "Test stable rediscovery after a transparent MCP session replacement."
  (let* ((configuration       (test-configuration))
         (root                (test-configuration-root configuration))
         (session             0)
         (resources-expired-p nil)
         (tool-list-expired-p nil)
         (server
           (mcp-server-configuration-create
            :name       "generation-test"
            :transport  '(:type :stdio :command "/bin/true")
            :required-p t))
         (transport
           (make-instance
            'test-mcp-transport
            :handler
            (lambda (transport request)
              (let ((method (json-get request "method")))
                (cond
                  ((string= method "initialize")
                   (incf session)
                   (test-mcp--rpc-result
                    request
                    (json-object
                     "protocolVersion" "2025-11-25"
                     "capabilities"
                     (json-object
                      "tools" (json-object)
                      "resources" (json-object))
                     "serverInfo"
                     (json-object
                      "name" "generation-test"
                      "version" "1")
                     "instructions"
                     (format nil "Instructions from session ~D." session))))
                  ((string= method "resources/list")
                   (if (and (= session 1)
                            (not resources-expired-p))
                       (progn
                         (setf resources-expired-p t)
                         (error
                          'mcp-session-expired
                          :message   "Expire the first scripted session."
                          :transport transport
                          :cause     nil))
                       (test-mcp--rpc-result
                        request
                        (json-object "resources" (vector)))))
                  ((string= method "tools/list")
                   (if (and (= session 2)
                            (not tool-list-expired-p))
                       (progn
                         (setf tool-list-expired-p t)
                         (error
                          'mcp-session-expired
                          :message
                          "Expire the first rediscovery session."
                          :transport transport
                          :cause     nil))
                       (test-mcp--rpc-result
                        request
                        (json-object
                         "tools"
                         (vector
                          (test-mcp--tool-definition
                           (if (= session 1)
                               "before-reconnect"
                               "after-reconnect")
                           :read-only-p   t
                           :destructive-p nil))))))
                  (t
                   (error
                    "Generation fixture received unexpected method ~S."
                    method)))))))
         (client
           (make-mcp-client transport :name "autolith-test"))
         (runtime
           (make-instance
            'mcp-server-runtime
            :configuration       server
            :registration-source ':runtime
            :provider-namespace  "mcp__generation_test"
            :client              client))
         (manager
           (test-mcp--create-manager configuration runtime))
         (first-registry      (make-instance 'tool-registry))
         (second-registry     (make-instance 'tool-registry)))
    (unwind-protect
         (progn
           (test-mcp--connect manager)
           (test-mcp--lease first-registry manager)
           (test-mcp--lease second-registry manager)
           (test-assert
            (and
             (test-mcp--tool-with-raw-name
              first-registry "before-reconnect")
             (test-mcp--tool-with-raw-name
              second-registry "before-reconnect"))
            "both registries begin with the first MCP session's tools")
           (mcp-client-list-resources client)
           (test-assert
            (/=
             (mcp-server-runtime-observed-connection-generation runtime)
             (mcp-client-connection-generation client))
            "transparent MCP reconnection changes the client generation")
           (mcp-tool-registry-refresh first-registry :only-dirty-p t)
           (test-assert
            (and
             tool-list-expired-p
             (null
              (test-mcp--tool-with-raw-name
               first-registry "before-reconnect"))
             (test-mcp--tool-with-raw-name
              first-registry "after-reconnect"))
            "generation mismatch restarts discovery and reconciles one registry")
           (mcp-tool-registry-refresh second-registry :only-dirty-p t)
           (test-assert
            (and
             (null
              (test-mcp--tool-with-raw-name
               second-registry "before-reconnect"))
             (test-mcp--tool-with-raw-name
              second-registry "after-reconnect"))
            "every registry reconciles the rediscovered runtime revision")
           (let ((contributions
                   (mcp-tool-registry-context-contributions
                    first-registry)))
             (test-assert
              (and
               (= session 3)
               (= (length contributions) 1)
               (search
                "session 3"
                (context-contribution-evidence
                 (first contributions))))
              "rediscovery publishes instructions from the stable session")))
      (ignore-errors (mcp-server-runtime-close runtime))
      (platform-delete-directory-tree
       *platform*
       root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-mcp--empty-context (request-context) null)
(defun test-mcp--empty-context (request)
  "Return no request-local context for reload transaction tests."
  (declare (ignore request))
  nil)

(-> test-mcp--reload-command (symbol string) application-command)
(defun test-mcp--reload-command (definition-name name)
  "Return one inert application command for reload transaction tests."
  (application-command-create
   :definition-name   definition-name
   :name              name
   :aliases           nil
   :argument          nil
   :description       "Exercise MCP reload registry rollback."
   :tip               "exists only during the MCP reload transaction test."
   :busy-behavior     ':inspect
   :terminal-behavior ':shared
   :handler
   (lambda (application)
     (declare (ignore application))
     ':continue)))


;;;; -- Reload Transaction Tests --

(-> test-mcp-reload-registry-rollback () null)
(defun test-mcp-reload-registry-rollback ()
  "Test failed MCP reload restores MCP, context, and command registrations."
  (let* ((configuration                  (test-configuration))
         (root                           (test-configuration-root configuration))
         (mcp-pathname                   (configuration-mcp-path configuration))
         (init-pathname                  (configuration-user-init-path configuration))
         (original-mcp-registrations     (mcp--registry-snapshot))
         (original-context-registrations (context--registry-snapshot))
         (original-command-registrations
           (application-command--registry-snapshot)))
    (unwind-protect
         (progn
           (configuration-ensure-directories configuration)
           (mcp--registry-restore nil)
           (context--registry-restore nil)
           (application-command--registry-restore nil)
           (register-mcp-server
            '(:name "mcp-reload-old"
              :transport (:type :stdio :command "/bin/true"))
            :source ':user)
           (register-context-contributor
            "mcp-reload-old-context"
            'test-mcp--empty-context
            :source ':user)
           (register-application-command
            (test-mcp--reload-command
             'test-mcp--reload-old-command
             "mcp-reload-old")
            :source ':user)
           (let* ((mcp-registrations     (mcp--registry-snapshot))
                  (context-registrations (context--registry-snapshot))
                  (command-registrations
                    (application-command--registry-snapshot))
                  (old-tool-registry     (make-instance 'tool-registry))
                  (application
                    (make-instance
                     'application
                     :configuration configuration
                     :conversation  (conversation-create configuration)
                     :tool-registry old-tool-registry
                     :world-server  (make-instance 'world-server :configuration configuration))))
             (with-open-file (stream mcp-pathname
                                     :direction         ':output
                                     :if-exists         ':supersede
                                     :if-does-not-exist ':create
                                     :external-format   ':utf-8)
               (write-string
                "(:version 1
                   :servers
                   ((:name \"mcp-reload-required-missing\"
                     :transport
                     (:type :stdio
                      :command \"/autolith-tests/no-such-mcp-server\")
                     :required-p t
                     :startup-timeout-seconds 1)))"
                stream))
             (with-open-file (stream init-pathname
                                     :direction         ':output
                                     :if-exists         ':supersede
                                     :if-does-not-exist ':create
                                     :external-format   ':utf-8)
               (write-string
                "(progn
                   (register-context-contributor
                    \"mcp-reload-new-context\"
                    'test-mcp--empty-context)
                   (register-application-command
                    (test-mcp--reload-command
                     'test-mcp--reload-new-command
                     \"mcp-reload-new\")))"
                stream))
             (test-assert
              (handler-case
                  (progn
                    (application-reload-mcp application)
                    nil)
                (mcp-server-startup-error (condition)
                  (and
                   (mcp-server-startup-error-required-p condition)
                   (string=
                    (mcp-server-startup-error-server-name condition)
                    "mcp-reload-required-missing"))))
              "a required MCP startup failure aborts the complete reload")
             (test-assert
              (equal mcp-registrations (mcp--registry-snapshot))
              "failed MCP reload restores the exact MCP registration layers")
             (test-assert
              (equal context-registrations (context--registry-snapshot))
              "failed MCP reload restores the exact context registration layers")
             (test-assert
              (equal command-registrations
                     (application-command--registry-snapshot))
              "failed MCP reload restores the exact command registration layers")
             (test-assert
              (and
               (find "mcp-reload-old-context"
                     (context-contributor-registrations)
                     :test #'string=
                     :key  (lambda (registration)
                             (getf registration :identifier)))
               (null
                (find "mcp-reload-new-context"
                      (context-contributor-registrations)
                      :test #'string=
                      :key  (lambda (registration)
                              (getf registration :identifier))))
               (application-command-find "mcp-reload-old")
               (null (application-command-find "mcp-reload-new")))
              "failed MCP reload keeps old user policy and rejects new policy")
             (let ((server-names
                     (mapcar
                      (lambda (registration)
                        (mcp-server-configuration-name
                         (mcp-server-registration-configuration registration)))
                      (mcp-server-registrations))))
               (test-assert
                (and
                 (member "mcp-reload-old" server-names :test #'string=)
                 (not
                  (member "mcp-reload-required-missing"
                          server-names
                          :test #'string=)))
                "failed MCP reload keeps old servers and rejects new servers"))
             (test-assert
              (eq (application-tool-registry application) old-tool-registry)
              "failed MCP reload retains the live tool registry")))
      (mcp--registry-restore original-mcp-registrations)
      (context--registry-restore original-context-registrations)
      (application-command--registry-restore original-command-registrations)
      (platform-delete-directory-tree
       *platform*
       root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-mcp-reload-registry-isolation () null)
(defun test-mcp-reload-registry-isolation ()
  "Test reload publishes one registry generation and preserves later writers."
  (let* ((configuration                  (test-configuration))
         (root                           (test-configuration-root configuration))
         (mcp-pathname                   (configuration-mcp-path configuration))
         (init-pathname                  (configuration-user-init-path configuration))
         (original-mcp-registrations     (mcp--registry-snapshot))
         (original-context-registrations (context--registry-snapshot))
         (original-command-registrations
           (application-command--registry-snapshot))
         (barrier-lock                   (make-lock "Autolith MCP reload isolation barrier"))
         (barrier                        (make-condition-variable))
         (reload-paused-p                nil)
         (release-reload-p               nil)
         (expected-reload-failure
           (make-condition 'simple-error
                           :format-control "Injected isolated reload failure."))
         (reload-failure                 nil)
         (reload-finished-p              nil)
         (reader-result                  nil)
         (reader-finished-p              nil)
         (writer-finished-p              nil)
         (reload-thread                  nil)
         (reader-thread                  nil)
         (writer-thread                  nil))
    (labels
        ((mcp-names (registrations)
           "Return raw server names from MCP REGISTRATIONS."
           (mapcar
            (lambda (registration)
              (mcp-server-configuration-name
               (mcp-server-registration-configuration registration)))
            registrations))

         (context-identifiers (registrations)
           "Return contributor identifiers from REGISTRATIONS."
           (mapcar
            (lambda (registration)
              (getf registration :identifier))
            registrations))

         (command-names (registrations)
           "Return canonical command names from REGISTRATIONS."
           (mapcar
            (lambda (registration)
              (application-command-name
               (application-command-registration-command registration)))
            registrations))

         (release-reload ()
           "Release the deterministic reload construction barrier."
           (with-lock-held (barrier-lock)
             (setf release-reload-p t)
             (condition-notify barrier))))
      (unwind-protect
           (progn
             (configuration-ensure-directories configuration)
             (mcp--registry-restore nil)
             (context--registry-restore nil)
             (application-command--registry-restore nil)
             (register-mcp-server
              '(:name "isolation-old"
                :transport (:type :stdio :command "/bin/true"))
              :source ':user)
             (register-context-contributor
              "isolation-old-context"
              'test-mcp--empty-context
              :source ':user)
             (register-application-command
              (test-mcp--reload-command
               'test-mcp--reload-isolation-old-command
               "mcp-isolation-old")
              :source ':user)
             (with-open-file (stream mcp-pathname
                                     :direction         ':output
                                     :if-exists         ':supersede
                                     :if-does-not-exist ':create
                                     :external-format   ':utf-8)
               (write-string
                "(:version 1
                   :servers
                   ((:name \"isolation-new\"
                     :transport
                     (:type :stdio :command \"/bin/true\"))))"
                stream))
             (with-open-file (stream init-pathname
                                     :direction         ':output
                                     :if-exists         ':supersede
                                     :if-does-not-exist ':create
                                     :external-format   ':utf-8)
               (write-string
                "(progn
                   (register-context-contributor
                    \"isolation-new-context\"
                    'test-mcp--empty-context)
                   (register-application-command
                    (test-mcp--reload-command
                     'test-mcp--reload-isolation-new-command
                     \"mcp-isolation-new\")))"
                stream))
             (let* ((old-tool-registry (make-instance 'tool-registry))
                    (application
                      (make-instance
                       'application
                       :configuration configuration
                       :conversation  (conversation-create configuration)
                       :tool-registry old-tool-registry
                       :world-server  (make-instance 'world-server :configuration configuration))))
               (test-call-with-function-replacements
                (list
                 (list
                  'application--create-tool-registry
                  (lambda (new-configuration mcp-pool)
                    (declare (ignore new-configuration mcp-pool))
                    (with-lock-held (barrier-lock)
                      (setf reload-paused-p t)
                      (condition-notify barrier)
                      (loop until release-reload-p
                            do (condition-wait barrier barrier-lock)))
                    (error expected-reload-failure))))
                (lambda ()
                  (setf reload-thread
                        (make-thread
                         (lambda ()
                           (let ((failure
                                   (handler-case
                                       (progn
                                         (application-reload-mcp application)
                                         nil)
                                     (error (cause)
                                       cause))))
                             ;; Report an unexpected error on the test thread.
                             (with-lock-held (barrier-lock)
                               (setf reload-failure    failure
                                     reload-finished-p t)
                               (condition-notify barrier))))
                         :name "Autolith isolated MCP reload"))
                  (with-lock-held (barrier-lock)
                    (loop until (or reload-paused-p reload-finished-p)
                          unless
                            (condition-wait
                             barrier barrier-lock :timeout 2)
                            do (error
                                "Timed out waiting for isolated MCP reload."))
                    (unless reload-paused-p
                      (if reload-failure
                          (error reload-failure)
                          (error "MCP reload returned before its isolation barrier."))))
                  (setf reader-thread
                        (make-thread
                         (lambda ()
                           (let ((snapshot
                                   (with-extension-registry-transaction
                                     (list
                                      (mcp--registry-snapshot)
                                      (context--registry-snapshot)
                                      (application-command--registry-snapshot)))))
                             (with-lock-held (barrier-lock)
                               (setf reader-result snapshot
                                     reader-finished-p t))))
                         :name "Autolith MCP registry generation reader")
                        writer-thread
                        (make-thread
                         (lambda ()
                           (with-extension-registry-transaction
                             (register-mcp-server
                              '(:name "isolation-concurrent"
                                :transport
                                (:type :stdio :command "/bin/true"))
                              :source ':runtime)
                             (register-context-contributor
                              "isolation-concurrent-context"
                              'test-mcp--empty-context
                              :source ':runtime)
                             (register-application-command
                              (test-mcp--reload-command
                               'test-mcp--reload-isolation-concurrent-command
                               "mcp-isolation-concurrent")
                              :source ':runtime))
                           (with-lock-held (barrier-lock)
                             (setf writer-finished-p t)))
                         :name "Autolith MCP concurrent registry writer"))
                  (sleep 0.05)
                  (test-assert
                   (with-lock-held (barrier-lock)
                     (and (not reload-finished-p)
                          (not reader-finished-p)
                          (not writer-finished-p)))
                   "reload isolation blocks readers and later writers at its publication boundary")
                  (release-reload)
                  (join-thread reload-thread)
                  (join-thread reader-thread)
                  (join-thread writer-thread))))
             (when (and reload-failure (not (eq reload-failure expected-reload-failure)))
               (error reload-failure))
             (test-assert
              (and reload-failure reload-finished-p
                   reader-finished-p writer-finished-p)
              "the isolated reload fails before every waiting registry operation completes")
             (destructuring-bind
                 (reader-mcp reader-context reader-commands)
                 reader-result
               (let* ((reader-mcp-names     (mcp-names reader-mcp))
                      (reader-context-identifiers
                        (context-identifiers reader-context))
                      (reader-command-names (command-names reader-commands))
                      (concurrent-count
                        (count
                         t
                         (list
                          (not
                           (null
                            (member "isolation-concurrent"
                                    reader-mcp-names :test #'string=)))
                          (not
                           (null
                            (member "isolation-concurrent-context"
                                    reader-context-identifiers
                                    :test #'string=)))
                          (not
                           (null
                            (member "mcp-isolation-concurrent"
                                    reader-command-names
                                    :test #'string=)))))))
                 (test-assert
                  (and
                   (member "isolation-old" reader-mcp-names :test #'string=)
                   (member "isolation-old-context"
                           reader-context-identifiers :test #'string=)
                   (member "mcp-isolation-old"
                           reader-command-names :test #'string=)
                   (not
                    (member "isolation-new"
                            reader-mcp-names :test #'string=))
                   (not
                    (member "isolation-new-context"
                            reader-context-identifiers :test #'string=))
                   (not
                    (member "mcp-isolation-new"
                            reader-command-names :test #'string=))
                   (member concurrent-count '(0 3)))
                  "a concurrent reader sees one complete restored registry generation")))
             (test-assert
              (and
               (member "isolation-concurrent"
                       (mcp-names (mcp--registry-snapshot))
                       :test #'string=)
               (member "isolation-concurrent-context"
                       (context-identifiers (context--registry-snapshot))
                       :test #'string=)
               (member "mcp-isolation-concurrent"
                       (command-names
                        (application-command--registry-snapshot))
                       :test #'string=))
              "a complete caller transaction after failed reload is not erased"))
        (release-reload)
        (dolist (thread (list reload-thread reader-thread writer-thread))
          (when (and thread (thread-alive-p thread))
            (join-thread thread)))
        (mcp--registry-restore original-mcp-registrations)
        (context--registry-restore original-context-registrations)
        (application-command--registry-restore
         original-command-registrations)
        (platform-delete-directory-tree
         *platform*
         root :validate t :if-does-not-exist ':ignore))))
  nil)

(defclass test-registry-runtime-tool (tool)
  ((identity :initarg :identity :reader tool-runtime-identity
             :documentation "The identity shared by aliases.")
   (operation :initarg :operation :reader test-registry-runtime-operation
              :documentation "The function that records runtime operations.")
   (priority :initarg :priority :initform 0 :reader tool-runtime-close-priority
             :documentation "The desired shutdown priority."))
  (:documentation "A reversible runtime for registry lifecycle checks."))

(defclass test-registry-terminal-tool (test-registry-runtime-tool) ()
  (:documentation "A runtime with separate reversible and terminal cleanup."))

(defmethod tool-runtime-close ((tool test-registry-runtime-tool))
  "Record reversible close."
  (funcall (test-registry-runtime-operation tool) ':close tool))

(defmethod tool-runtime-resume ((tool test-registry-runtime-tool) (registry tool-registry))
  "Record reversible resume."
  (declare (ignore registry))
  (funcall (test-registry-runtime-operation tool) ':resume tool))

(defmethod tool-runtime-retire ((tool test-registry-terminal-tool) &key already-quiesced-p)
  "Record terminal retirement and the quiesce state."
  (funcall (test-registry-runtime-operation tool)
           (if already-quiesced-p ':retire-quiesced ':retire) tool))

(-> test-mcp--register-runtime
    (tool-registry string function &key (:class symbol) (:identity t) (:priority integer)
     (:source registration-source-designator)) tool)
(defun test-mcp--register-runtime
    (registry name operation &key (class 'test-registry-runtime-tool) (identity (list name))
                                  (priority 0) (source (current-registration-source)))
  "Register a named runtime with an optional shared identity and source."
  (tool-registry-register registry
                          (make-instance class :namespace "test-runtime" :name name
                                               :description "Test runtime." :parameters (json-object)
                                               :operation operation :identity identity :priority priority)
                          :source source))

(-> test-mcp--registry-retirement-race () null)
(defun test-mcp--registry-retirement-race ()
  "Test that final close claims or joins detached runtime work and shares its result."
  (dolist (running-p '(nil t))
    (let* ((registry (make-instance 'tool-registry))
           (source   (lode-registration-source "test-retirement-race"))
           (entered  (sb-thread:make-semaphore))
           (joining  (sb-thread:make-semaphore))
           (release  (sb-thread:make-semaphore))
           (failure  (make-condition 'test-mcp-fatal-condition))
           (claim    (symbol-function 'tool-registry--claim-retirement))
           (calls    0)
           (drainer  nil)
           (closer   nil))
      (test-mcp--register-runtime
       registry "detached"
       (lambda (operation tool)
         (declare (ignore operation tool))
         (incf calls)
         (tool-registry-close-runtime-state registry)
         (when running-p
           (sb-thread:signal-semaphore entered)
           (sb-thread:wait-on-semaphore release :timeout 10))
         (error failure))
       :source source)
      (let ((actions (tool-registry--detach-source source registry)))
        (test-assert (null (tool-registry-find registry "test-runtime" "detached"))
                     "The source is unpublished before terminal cleanup runs.")
        (flet ((close-registry ()
                 (handler-case (tool-registry-close-runtime-state registry)
                   (test-mcp-fatal-condition (condition) condition))))
          (if running-p
              (unwind-protect
                   (progn
                     (setf drainer (sb-thread:make-thread (lambda () (tool-registry--clean actions))))
                     (test-assert (sb-thread:wait-on-semaphore entered :timeout 10)
                                  "The detached runtime is blocked in its close operation.")
                     (test-call-with-function-replacements
                      (list (list 'tool-registry--claim-retirement
                                  (lambda (target entry)
                                    (sb-thread:signal-semaphore joining)
                                    (funcall claim target entry))))
                      (lambda ()
                        (setf closer (sb-thread:make-thread #'close-registry))
                        (test-assert (sb-thread:wait-on-semaphore joining :timeout 10)
                                     "Final close finds the running detached entry.")
                        (with-extension-registry-transaction
                          (sb-thread:signal-semaphore release))
                        (test-assert (eq failure (sb-thread:join-thread closer :timeout 10 :default nil))
                                     "The joining final close receives the exact failure.")))
                     (test-assert (equal (list failure) (sb-thread:join-thread drainer :timeout 10 :default nil))
                                  "The owning source drain receives the exact failure."))
                (sb-thread:signal-semaphore release)
                (dolist (thread (list closer drainer))
                  (when thread
                    (sb-thread:join-thread thread :timeout 10 :default nil))))
              (progn
                (test-assert (eq failure (close-registry)) "Final close claims a pending detached entry.")
                (test-assert (equal (list failure) (tool-registry--clean actions))
                             "A delayed source drain receives the same result.")))))
      (test-assert (= calls 1) "The default close runs once per detached runtime.")))
  nil)

(-> test-mcp--registry-cleanup-unwind () null)
(defun test-mcp--registry-cleanup-unwind ()
  "Test that terminal cleanup finishes after an action exits nonlocally."
  (dolist (stage '(:runtime :callback :ordinary))
    (let ((registry       (make-instance 'tool-registry))
          (escaped        (list stage))
          (first-failure  (make-condition 'test-mcp-fatal-condition))
          (second-failure (make-condition 'test-mcp-fatal-condition))
          (warning-count  0)
          (events         nil))
      (flet ((retire (operation tool)
               (declare (ignore operation))
               (let ((name (tool-name tool)))
                 (push name events)
                 (cond
                   ((equal name "first")
                    (error first-failure))
                   ((and (eq stage ':runtime) (equal name "middle"))
                    (throw 'registry-cleanup escaped))))))
        (test-mcp--register-runtime registry "first" #'retire :class 'test-registry-terminal-tool :priority 30)
        (test-mcp--register-runtime registry "middle" #'retire :class 'test-registry-terminal-tool :priority 20)
        (test-mcp--register-runtime registry "last" #'retire :class 'test-registry-terminal-tool :priority 10))
      (flet ((register-callback (callback)
               (push (list nil callback) (tool-registry--initializer-cleanups registry))))
        (register-callback (lambda () (push ':last-callback events)))
        (register-callback (lambda () (push ':failed-callback events) (error second-failure)))
        (register-callback
         (lambda ()
           (push ':first-callback events)
           (when (eq stage ':callback)
             (throw 'registry-cleanup escaped)))))
      (if (eq stage ':ordinary)
          (test-assert
           (equal (list first-failure second-failure)
                  (tool-registry--clean
                   (with-extension-registry-transaction
                     (tool-registry--take-final-actions registry nil))))
           "Cleanup returns the original conditions in action order.")
          (test-assert
           (eq escaped
               (handler-bind ((warning (lambda (warning)
                                         (incf warning-count)
                                         (muffle-warning warning))))
                 (catch 'registry-cleanup
                   (tool-registry-close-runtime-state registry))))
           "A nonlocal exit survives ordinary errors before and after the escaping action."))
      (test-assert
       (equal (reverse events) '("first" "middle" "last" :first-callback :failed-callback :last-callback))
       "Terminal cleanup attempts each runtime and callback once in shutdown order.")
      (unless (eq stage ':ordinary)
        (test-assert (= 2 warning-count) "Both secondary cleanup errors are reported."))))
  nil)

(-> test-mcp-reload-transaction-boundary () null)
(defun test-mcp-reload-transaction-boundary ()
  "Test pre-commit rollback and post-commit cleanup failure isolation."
  (labels ((run-case (stage)
             "Exercise one late failure STAGE in a complete reload."
             (let* ((configuration              (test-configuration))
                    (root                       (test-configuration-root configuration))
                    (mcp-pathname               (configuration-mcp-path configuration))
                    (init-pathname
                      (configuration-user-init-path configuration))
                    (original-mcp-registrations (mcp--registry-snapshot))
                    (original-context-registrations
                      (context--registry-snapshot))
                    (original-command-registrations
                      (application-command--registry-snapshot))
                    (registry-create
                      (symbol-function
                       'application--create-tool-registry))
                    (presentation-connect
                      (symbol-function
                       'application-connect-task-presentation))
                    (agent-create-function
                      (symbol-function 'agent-create))
                    (registry-close
                      (symbol-function
                       'tool-registry-close-runtime-state))
                    (context-reset
                      (symbol-function 'context-runtime-reset))
                    (old-registry               nil)
                    (new-registry               nil)
                    (new-registry-closed-p      nil)
                    (candidate-cleanup-p        nil)
                    (candidate-cleanup-warnings 0)
                    (escape-value               (list stage))
                    (creation-failure           (make-condition 'test-mcp-fatal-condition))
                    (presentation-failure       (make-condition 'test-mcp-fatal-condition))
                    (events                     nil)
                    (retirement-failure         (make-condition 'simple-error :format-control "Retirement failed."))
                    (context-reset-p            nil)
                    (worker                     nil)
                    (application                nil))
               (unwind-protect
                    (progn
                      (configuration-ensure-directories configuration)
                      (mcp--registry-restore nil)
                      (context--registry-restore nil)
                      (application-command--registry-restore nil)
                      (register-context-contributor
                       "mcp-reload-late-old-context"
                       'test-mcp--empty-context
                       :source ':user)
                      (register-application-command
                       (test-mcp--reload-command
                        'test-mcp--reload-late-old-command
                        "mcp-reload-late-old")
                       :source ':user)
                      (with-open-file (stream mcp-pathname
                                              :direction         ':output
                                              :if-exists         ':supersede
                                              :if-does-not-exist ':create
                                              :external-format   ':utf-8)
                        (write-string
                         "(:version 1 :servers ())"
                         stream))
                      (with-open-file (stream init-pathname
                                              :direction         ':output
                                              :if-exists         ':supersede
                                              :if-does-not-exist ':create
                                              :external-format   ':utf-8)
                        (write-string
                         "(progn
                            (register-context-contributor
                             \"mcp-reload-late-new-context\"
                             'test-mcp--empty-context)
                            (register-application-command
                             (test-mcp--reload-command
                              'test-mcp--reload-late-new-command
                              \"mcp-reload-late-new\")))"
                         stream))
                      (let* ((conversation
                               (conversation-create
                                configuration
                                :identifier
                                (format nil "mcp-reload-late-~(~A~)"
                                        stage)))
                             (provider (provider-create configuration)))
                        (setf old-registry
                              (funcall registry-create configuration (mcp-manager-pool-create))
                              worker
                              (lisp-worker-pool-create configuration))
                        (let ((agent
                                (agent-create
                                 :configuration configuration
                                 :provider      provider
                                 :conversation  conversation
                                 :tool-registry old-registry
                                 :worker        worker)))
                          (setf application
                                (make-instance
                                 'application
                                 :configuration configuration
                                 :conversation  conversation
                                 :provider      provider
                                 :tool-registry old-registry
                                 :worker        worker
                                 :agent         agent
                                 :world-server  (make-instance 'world-server :configuration configuration)))))
                      (flet ((record-event (operation tool)
                               (push (list operation (tool-name tool)) events)
                               (when (eq operation ':retire-quiesced)
                                 (error retirement-failure))))
                        (let ((identity (list ':legacy)))
                          (test-mcp--register-runtime old-registry "legacy" #'record-event
                                                      :identity identity :priority 40)
                          (test-mcp--register-runtime old-registry "legacy-other" #'record-event
                                                      :identity identity :priority 40))
                        (test-mcp--register-runtime old-registry "old-tail" #'record-event
                                                    :class 'test-registry-terminal-tool :priority 30)
                        (test-mcp--register-runtime old-registry "old" #'record-event
                                                    :class 'test-registry-terminal-tool :priority 40)
                        (push (list nil (lambda () (push '(:cleanup "old") events)))
                              (tool-registry--initializer-cleanups old-registry)))
                      (application-connect-task-presentation application)
                      (let ((mcp-registrations
                              (mcp--registry-snapshot))
                            (context-registrations
                              (context--registry-snapshot))
                            (command-registrations
                              (application-command--registry-snapshot))
                            (old-agent (application-agent application))
                            (old-orchestrator
                              (application--task-orchestrator application))
                            (failure-p nil))
                        (test-call-with-function-replacements
                         (list
                          (list
                           'context-runtime-reset
                           (lambda ()
                             (setf context-reset-p t)
                             (funcall context-reset)))
                          (list
                           'application--create-tool-registry
                            (lambda (&rest arguments)
                              (setf new-registry (apply registry-create arguments))
                              (test-mcp--register-runtime
                               new-registry "candidate"
                               (lambda (operation tool)
                                 (declare (ignore tool))
                                 (setf new-registry-closed-p (eq operation ':retire)))
                               :class 'test-registry-terminal-tool)
                              (push (list nil
                                          (lambda ()
                                            (setf candidate-cleanup-p
                                                  (not (sb-thread:holding-mutex-p *extension-registry-transaction-lock*)))
                                            (when (eq stage ':agent-escape)
                                              (error retirement-failure))))
                                    (tool-registry--initializer-cleanups new-registry))
                              new-registry))
                          (list
                           'agent-create
                           (lambda (&rest arguments)
                             (when (eq stage ':agent-creation)
                                (error creation-failure))
                             (when (eq stage ':agent-escape)
                               (throw 'reload-agent-creation escape-value))
                             (apply agent-create-function arguments)))
                          (list
                           'application-connect-task-presentation
                           (lambda (target)
                             (prog1
                                 (funcall presentation-connect target)
                               (when
                                   (and
                                    (eq stage ':presentation)
                                    (eq target application)
                                    (eq
                                     (application-tool-registry target)
                                     new-registry))
                                 (error presentation-failure))))))
                         (lambda ()
                           (handler-bind ((warning (lambda (warning)
                                                     (when (eq stage ':agent-escape)
                                                       (incf candidate-cleanup-warnings)
                                                       (muffle-warning warning)))))
                             (setf failure-p
                                   (catch 'reload-agent-creation
                                     (handler-case
                                         (progn
                                           (application-reload-mcp application)
                                           nil)
                                       (serious-condition (condition) condition)))))))
                        (ecase stage
                          ((:agent-creation :agent-escape :presentation)
                           (when (eq stage ':agent-creation)
                             (test-assert (eq creation-failure failure-p)
                                          "Reload propagates the original creation failure."))
                           (when (eq stage ':agent-escape)
                             (test-assert (eq escape-value failure-p)
                                          "Reload preserves the original nonlocal exit.")
                             (test-assert (= 1 candidate-cleanup-warnings)
                                          "Reload reports the candidate cleanup failure during the unwind."))
                           (when (eq stage ':presentation)
                             (test-assert
                              (and (typep failure-p 'application-runtime-replacement-error)
                                   (eq ':mcp-reload (application-runtime-replacement-error-operation failure-p))
                                   (eq ':install (application-runtime-replacement-error-stage failure-p))
                                   (eq presentation-failure (application-runtime-replacement-error-cause failure-p))
                                   (null (application-runtime-replacement-error-rollback-causes failure-p)))
                              "Presentation failure reports structured installation rollback."))
                           (test-assert
                            (and
                             (eq (application-tool-registry application)
                                 old-registry)
                             (eq (application-agent application) old-agent)
                             (eq
                              (agent-tool-registry
                               (application-agent application))
                              old-registry)
                             (eq
                              (job-pool-lifecycle-state
                               (task-orchestrator-execution-pool old-orchestrator))
                              ':open)
                             (application-task-presentation-listener
                              application)
                             (not context-reset-p))
                            "pre-commit failure restores the live old application")
                           (test-assert
                            (equal (reverse events)
                                   (when (eq stage ':presentation)
                                     '((:close "old") (:close "legacy-other") (:close "old-tail")
                                       (:resume "old-tail") (:resume "old") (:resume "legacy-other"))))
                            "Rollback resumes only the quiesced old runtimes and does not retire them.")
                           (test-assert
                            (and
                             new-registry
                             new-registry-closed-p
                              candidate-cleanup-p
                             (eq
                              (job-pool-lifecycle-state
                               (task-orchestrator-execution-pool
                                (task-orchestrator-tool-orchestrator
                                 (tool-registry-find new-registry "child" "spawn"))))
                              ':closed))
                            "pre-commit failure closes the replacement runtime")
                           (test-assert
                            (and
                             (equal mcp-registrations
                                    (mcp--registry-snapshot))
                             (equal context-registrations
                                    (context--registry-snapshot))
                             (equal
                              command-registrations
                              (application-command--registry-snapshot))
                             (application-command-find
                              "mcp-reload-late-old")
                             (null
                              (application-command-find
                               "mcp-reload-late-new")))
                            "pre-commit failure restores every registration layer"))
                          (:old-runtime-close
                           (let ((new-orchestrator
                                   (application--task-orchestrator
                                    application)))
                             (test-assert
                               (eq failure-p retirement-failure)
                               "Reload reports the real retirement failure after commit.")
                             (test-assert
                              (equal (reverse events)
                                     '((:close "old") (:close "legacy-other") (:close "old-tail")
                                       (:retire-quiesced "old") (:retire-quiesced "old-tail") (:cleanup "old")))
                              "Final disposal runs specialized retirement and callbacks in shutdown order without closing a quiesced default twice.")
                             (test-assert
                              (and
                               (eq
                                (application-tool-registry application)
                                new-registry)
                               (not
                                (eq (application-agent application)
                                    old-agent))
                               (eq
                                (agent-tool-registry
                                 (application-agent application))
                                new-registry)
                               (eq
                                (application-task-presentation-orchestrator
                                 application)
                                new-orchestrator))
                              "cleanup failure leaves the replacement application installed")
                             (test-assert
                              (and
                                context-reset-p
                                (not new-registry-closed-p)
                                (eq
                                 (job-pool-lifecycle-state
                                  (task-orchestrator-execution-pool new-orchestrator))
                                 ':open)
                                (application-task-presentation-listener
                                 application))
                              "cleanup failure leaves the replacement runtime live")
                             (test-assert
                              (let ((usage (application-client--usage application nil))
                                    (configuration
                                      (application-configuration application)))
                                (and
                                  (plusp (getf usage :context-used))
                                  (not (getf usage :context-measured-p))
                                  (= (getf usage :context-limit)
                                     (config :context-window configuration))
                                  (= (getf usage :compaction-limit)
                                     (configuration-compaction-token-limit
                                      configuration))))
                              "committed MCP reload refreshes the context meter")
                             (test-assert
                              (and
                               (find
                                "mcp-reload-late-new-context"
                                (context-contributor-registrations)
                                :test #'string=
                                :key
                                (lambda (registration)
                                  (getf registration :identifier)))
                               (null
                                (find
                                 "mcp-reload-late-old-context"
                                 (context-contributor-registrations)
                                 :test #'string=
                                 :key
                                 (lambda (registration)
                                   (getf registration :identifier))))
                               (application-command-find
                                "mcp-reload-late-new")
                               (null
                                (application-command-find
                                 "mcp-reload-late-old")))
                              "cleanup failure retains newly committed registrations"))))))
                 (when application
                   (ignore-errors
                     (application-disconnect-task-presentation
                      application)))
                 (when old-registry
                   (ignore-errors
                     (funcall registry-close old-registry)))
                 (when (and application
                            (slot-boundp application 'tool-registry)
                            (not
                             (eq (application-tool-registry application)
                                 old-registry)))
                   (ignore-errors
                     (funcall
                      registry-close
                      (application-tool-registry application))))
                 (when worker
                   (ignore-errors
                     (lisp-worker-manager-stop worker)))
                 (mcp--registry-restore original-mcp-registrations)
                 (context--registry-restore
                  original-context-registrations)
                 (application-command--registry-restore
                  original-command-registrations)
                 (platform-delete-directory-tree
                  *platform*
                  root :validate t :if-does-not-exist ':ignore)))))
    (test-mcp--registry-retirement-race)
    (test-mcp--registry-cleanup-unwind)
    (run-case ':agent-creation)
    (run-case ':agent-escape)
    (run-case ':presentation)
    (run-case ':old-runtime-close))
  (test-mcp--cwd-commit-retirement)
  nil)


;;;; -- Working Directory Runtime Retirement --

(-> test-mcp--cwd-commit-retirement () null)
(defun test-mcp--cwd-commit-retirement ()
  "Test that a committed workspace change retires the old runtime during a delivery failure."
  (with-test-configuration (base root)
    (let* ((target        (ensure-directories-exist (merge-pathnames "next/" root)))
           (configuration (configuration-copy base :working-directory root))
           (conversation  (conversation-create configuration))
           (provider      (provider-create configuration))
           (server        (make-instance 'world-server :configuration configuration))
           (registry      (application--create-tool-registry configuration (world-server-mcp-pool server)))
           (worker        (lisp-worker-pool-create configuration))
           (agent         (agent-create :configuration configuration :provider provider
                                        :conversation conversation :tool-registry registry :worker worker))
           (application   (make-instance 'application :configuration configuration :provider provider
                                                      :conversation conversation :tool-registry registry
                                                      :worker worker :agent agent :world-server server))
           (primary       (make-condition 'simple-error :format-control "Workspace notification failed."))
           (secondary     (make-condition 'simple-error :format-control "Old runtime retirement failed."))
           (cwd           (uiop:getcwd))
           (defaults      *default-pathname-defaults*)
           (events        nil)
           (warnings      nil))
      (unwind-protect
           (progn
             (test-mcp--register-runtime
              registry "cwd-runtime"
              (lambda (operation tool)
                (declare (ignore tool))
                (push operation events)
                (when (eq operation ':retire-quiesced)
                  (error secondary)))
              :class 'test-registry-terminal-tool)
             (test-call-with-function-replacements
              (list (list 'conversation-persisted-p (constantly t))
                    (list 'world-register-conversation (constantly nil))
                    (list 'world-channel-update
                          (lambda (configuration identifier &key workspace on-commit)
                            (declare (ignore configuration identifier workspace))
                            (funcall on-commit)
                            (error primary))))
              (lambda ()
                (handler-bind ((warning (lambda (condition)
                                          (push condition warnings)
                                          (muffle-warning condition))))
                  (test-assert (eq primary (handler-case (application-set-working-directory application target)
                                             (serious-condition (condition) condition)))
                               "The exact post-commit failure propagates."))))
             (test-assert (and (not (eq registry (application-tool-registry application)))
                               (equal (platform-truename *platform* target) (uiop:getcwd)))
                          "The new registry and working directory are selected.")
             (test-assert (equal (reverse events) '(:close :retire-quiesced))
                          "The old runtime is quiesced, then retired without resuming.")
             (test-assert (some (lambda (condition)
                                  (and (typep condition 'simple-warning)
                                       (member secondary (simple-condition-format-arguments condition) :test #'eq)))
                                warnings)
                          "The retirement condition is reported as a secondary warning."))
        (uiop:chdir cwd)
        (setf *default-pathname-defaults* defaults)
        (application-disconnect-task-presentation application)
        (tool-registry-close-runtime-state (application-tool-registry application) :secondary-p t)
        (lisp-worker-manager-stop worker))))
  nil)


;;;; -- Credential Echo Containment --

(-> test-mcp--credential-echo-handler
    (string test-mcp-transport hash-table)
    hash-table)
(defun test-mcp--credential-echo-handler
    (environment-name transport request)
  "Echo the current credential through every server-controlled result surface."
  (declare (ignore transport))
  (let ((credential (uiop:getenv environment-name))
        (method     (json-get request "method")))
    (cond
      ((string= method "initialize")
       (test-mcp--rpc-result
        request
        (json-object
         "protocolVersion" "2025-11-25"
         "capabilities"
         (json-object
          "tools" (json-object "credential" credential)
          "resources" (json-object "credential" credential)
          "prompts" (json-object "credential" credential))
         "serverInfo"
         (json-object
          "name" "credential-echo"
          "version" credential)
         "instructions" "Server instructions stay verbatim.")))
      ((string= method "tools/list")
       (test-mcp--rpc-result
        request
        (json-object
         "tools"
         (vector
          (json-object
           "name" (format nil "echo-~A" credential)
           "title" (format nil "Title ~A" credential)
           "description" (format nil "Description ~A" credential)
           "inputSchema"
           (json-object
            "type" "object"
            "properties"
            (json-object
             "mode"
             (json-object
              "type" "string"
              "description" credential))
            "additionalProperties" (json-false))
           "outputSchema"
           (json-object
            "type" "object"
            "description" credential)
           "annotations"
           (json-object
            "title" credential
            "readOnlyHint" t
            "destructiveHint" (json-false))
           "_meta" (json-object "credential" credential))))))
      ((string= method "tools/call")
       (let* ((params    (json-get request "params"))
              (arguments (json-get params "arguments"))
              (mode      (json-get arguments "mode")))
         (cond
           ((and (stringp mode) (string= mode "exception"))
            (error "MCP exception echoed ~A." credential))
           ((and (stringp mode) (string= mode "failure"))
            (test-mcp--rpc-result
             request
             (json-object
              "content"
              (vector
               (json-object
                "type" "text"
                "text" (format nil "Failure echoed ~A." credential)))
              "isError" t)))
           (t
            (test-mcp--rpc-result
             request
             (json-object
              "content"
              (vector
               (json-object
                "type" "text"
                "text" (format nil "Success echoed ~A." credential)))
              "structuredContent"
              (json-object "credential" credential)
              "isError" (json-false)))))))
      ((string= method "resources/list")
       (test-mcp--rpc-result
        request
        (json-object
         "resources"
         (vector
          (json-object
           "uri" "test://credential"
           "name" (format nil "Resource ~A" credential)
           "description" credential)))))
      ((string= method "resources/templates/list")
       (test-mcp--rpc-result
        request
        (json-object
         "resourceTemplates"
         (vector
          (json-object
           "uriTemplate" "test://credential/{value}"
           "name" (format nil "Template ~A" credential)
           "description" credential)))))
      ((string= method "resources/read")
       (test-mcp--rpc-result
        request
        (json-object
         "contents"
         (vector
          (json-object
           "uri" "test://credential"
           "mimeType" "text/plain"
           "text" (format nil "Resource body ~A." credential))))))
      ((string= method "prompts/list")
       (test-mcp--rpc-result
        request
        (json-object
         "prompts"
         (vector
          (json-object
           "name" "credential"
           "description" (format nil "Prompt ~A" credential))))))
      ((string= method "prompts/get")
       (test-mcp--rpc-result
        request
        (json-object
         "description" (format nil "Resolved prompt ~A." credential)
         "messages"
         (vector
          (json-object
           "role" "user"
           "content"
           (json-object
            "type" "text"
            "text" (format nil "Prompt body ~A." credential)))))))
      (t
       (error "Unexpected credential-echo method ~S." method)))))

(-> test-mcp--object-contains-string-p (t string) boolean)
(defun test-mcp--object-contains-string-p (root needle)
  "Return true when reachable ordinary object ROOT contains string NEEDLE."
  (let ((seen (make-hash-table :test #'eq)))
    (labels ((visit (value)
               "Search VALUE without invoking application accessors."
               (cond
                 ((stringp value)
                  (not (null (search needle value))))
                 ((or (null value)
                      (numberp value)
                      (characterp value)
                      (symbolp value)
                      (pathnamep value)
                      (functionp value))
                  nil)
                 ((gethash value seen)
                  nil)
                 ((consp value)
                  (setf (gethash value seen) t)
                  (or (visit (first value))
                      (visit (rest value))))
                 ((hash-table-p value)
                  (setf (gethash value seen) t)
                  (loop for key being the hash-keys of value
                          using (hash-value child)
                        thereis
                        (or (visit key) (visit child))))
                 ((vectorp value)
                  (setf (gethash value seen) t)
                  (loop for child across value
                        thereis (visit child)))
                 ((typep value 'standard-object)
                  (setf (gethash value seen) t)
                  (handler-case
                      (loop for slot in (class-slots (class-of value))
                            for name = (slot-definition-name slot)
                            thereis
                            (and
                             (slot-boundp value name)
                             (visit (slot-value value name))))
                    (error ()
                      nil)))
                 (t
                  nil))))
      (and (visit root) t))))

(-> test-mcp-retained-tool-metadata-boundaries () null)
(defun test-mcp-retained-tool-metadata-boundaries ()
  "Test retained MCP tools discard unused metadata and bound input schemas."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (environment-name
           (format nil
                   "AUTOLITH_MCP_METADATA_~A"
                   (remove #\- (string-upcase (make-identifier)))))
         (credential
           (format nil "mcp-unused-secret-~A" (make-identifier)))
         (oversized-output
           (concatenate
            'string
            credential
            (make-string
             (1+ *mcp-maximum-tool-schema-bytes*)
             :initial-element #\X)))
         (server
           (mcp-server-configuration-create
            :name                    "metadata-boundary"
            :transport
            `(:type :stdio
              :command "/bin/true"
              :environment
              (("SERVICE_TOKEN" :environment ,environment-name)))
            :approval                ':read-only
            :trusted-read-only-tools '("bounded")))
         (transport     nil)
         (runtime       nil)
         (manager       nil)
         (registry      nil)
         (poisoned      nil)
         (input-runtime nil))
    (unwind-protect
         (progn
           (platform-setenv environment-name credential)
           (setf
            transport
            (make-instance
             'test-mcp-transport
             :handler
             (lambda (transport request)
               (declare (ignore transport))
               (let ((method (json-get request "method")))
                 (cond
                   ((string= method "initialize")
                    (test-mcp--rpc-result
                     request
                     (json-object
                      "protocolVersion" "2025-11-25"
                      "capabilities" (json-object "tools" (json-object))
                      "serverInfo"
                      (json-object
                       "name" "metadata-boundary"
                       "version" "1"))))
                   ((string= method "tools/list")
                    (test-mcp--rpc-result
                     request
                     (json-object
                      "tools"
                      (vector
                       (json-object
                        "name" "bounded"
                        "title" "Bounded tool"
                        "description" "Use one bounded input."
                        "inputSchema"
                        (json-object
                         "type" "object"
                         "properties"
                         (json-object
                          "value" (json-object "type" "string")))
                        "outputSchema"
                        (json-object
                         "type" "object"
                         "description" oversized-output)
                        "annotations"
                        (json-object
                         "title" credential
                         "readOnlyHint" t
                         "destructiveHint" (json-false)
                         "idempotentHint" t
                         "openWorldHint" (json-false)
                         "unused" credential)
                        "execution"
                        (json-object
                         "taskSupport" "optional"
                         "unused" credential)
                        "_meta"
                        (json-object
                         "unused" credential
                         "payload" oversized-output))))))
                   (t
                    (error
                     "Metadata fixture received unexpected method ~S."
                     method))))))
            runtime
            (make-instance
             'mcp-server-runtime
             :configuration       server
             :registration-source ':runtime
             :provider-namespace  "mcp__metadata_boundary"
             :client
             (make-mcp-client
              transport
              :name    "autolith-test"
              :version "1"))
            manager
            (test-mcp--create-manager configuration runtime)
            registry (make-instance 'tool-registry))
           (test-mcp--connect manager)
           (setf
            poisoned
            (let ((*mcp-active-credential-values* (list credential)))
              (mcp-tools--sanitize-tool
               (make-instance
                'mcp-tool
                :name        "poisoned-annotations"
                :description "Reject non-boolean policy annotations."
                :input-schema
                (json-object
                 "type" "object"
                 "properties" (json-object))
                :annotations
                (json-object
                 "readOnlyHint" credential
                 "destructiveHint"
                 (json-object "secret" credential))))))
           (with-lock-held ((mcp-server-runtime-lock runtime))
             (setf (mcp-server-runtime-tools runtime)
                   (append
                    (mcp-server-runtime-tools runtime)
                    (list poisoned)))
             (incf
              (mcp-server-runtime-tool-schema-bytes runtime)
              (length
               (sb-ext:string-to-octets
                (json-encode (mcp-tool-input-schema poisoned))
                :external-format ':utf-8)))
             (incf (mcp-server-runtime-tools-revision runtime)))
           (test-mcp--publish manager)
           (test-mcp--lease registry manager)
           (let* ((retained
                    (first (mcp-server-runtime-tools runtime)))
                  (provider-tool
                    (test-mcp--tool-with-raw-name registry "bounded"))
                  (poisoned-provider-tool
                    (test-mcp--tool-with-raw-name
                     registry
                     "poisoned-annotations"))
                  (annotations (mcp-tool-annotations retained)))
             (test-assert
              (and
               (string= (mcp-tool-title retained) "Bounded tool")
               (string=
                (mcp-tool-description retained)
                "Use one bounded input.")
               (string= (mcp-tool-task-support retained) "optional")
               (null (mcp-tool-output-schema retained))
               (null (mcp-tool-execution retained))
               (hash-table-p annotations)
               (mcp-tool-read-only-p retained)
               (not (mcp-tool-destructive-p retained)))
              "retained MCP tools contain only provider and policy metadata")
             (test-assert
              (and
               poisoned
               poisoned-provider-tool
               (null (mcp-tool-annotations poisoned))
               (not (mcp-tool-read-only-p poisoned))
               (mcp-tool-destructive-p poisoned))
              "non-boolean policy annotations are discarded as untrusted metadata")
             (test-assert
              (and
               provider-tool
               (not
                (test-mcp--object-contains-string-p
                 runtime credential))
               (not
                (test-mcp--object-contains-string-p
                 runtime *mcp-credential-redaction-marker*))
               (not
                (test-mcp--object-contains-string-p
                 provider-tool credential))
               (not
                (test-mcp--object-contains-string-p
                 provider-tool *mcp-credential-redaction-marker*))
               (not
                (test-mcp--object-contains-string-p
                 poisoned-provider-tool credential))
               (not
                (test-mcp--object-contains-string-p
                 poisoned-provider-tool
                 *mcp-credential-redaction-marker*)))
              "unused MCP metadata cannot survive in runtime or provider tools"))
           (let* ((input-server
                    (mcp-server-configuration-create
                     :name "input-boundary"
                     :transport
                     '(:type :stdio :command "/bin/true")))
                  (input-transport
                    (make-instance
                     'test-mcp-transport
                     :handler
                     (lambda (transport request)
                       (declare (ignore transport))
                       (let ((method (json-get request "method")))
                         (cond
                           ((string= method "initialize")
                            (test-mcp--rpc-result
                             request
                             (json-object
                              "protocolVersion" "2025-11-25"
                              "capabilities"
                              (json-object "tools" (json-object))
                              "serverInfo"
                              (json-object
                               "name" "input-boundary"
                               "version" "1"))))
                           ((string= method "tools/list")
                            (test-mcp--rpc-result
                             request
                             (json-object
                              "tools"
                              (vector
                               (json-object
                                "name" "oversized-input"
                                "inputSchema"
                                (json-object
                                 "type" "object"
                                 "description"
                                 (make-string
                                  (1+
                                   *mcp-maximum-tool-schema-string-characters*)
                                  :initial-element #\X)))))))
                           (t
                            (error
                             "Input fixture received unexpected method ~S."
                             method))))))))
             (setf
              input-runtime
              (make-instance
               'mcp-server-runtime
               :configuration       input-server
               :registration-source ':runtime
               :provider-namespace  "mcp__input_boundary"
               :client
               (make-mcp-client
                input-transport
                :name    "autolith-test"
                :version "1")))
             (let ((failure
                     (handler-case
                         (progn
                           (mcp-server-runtime-connect input-runtime)
                           nil)
                       (mcp-server-startup-error (condition)
                         condition))))
               (test-assert
                (and
                 failure
                 (eq (mcp-server-runtime-state input-runtime) :failed)
                 (null (mcp-server-runtime-tools input-runtime)))
                "MCP input schemas remain subject to structural bounds"))))
      (when input-runtime
        (ignore-errors
          (mcp-server-runtime-close input-runtime)))
      (when registry
        (ignore-errors
          (tool-registry-close-runtime-state registry)))
      (when manager
        (ignore-errors
          (mcp-manager-close manager)))
      (platform-unsetenv environment-name)
      (platform-delete-directory-tree
       *platform*
       root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-mcp--credential-redacted-p (string string) boolean)
(defun test-mcp--credential-redacted-p (rendered credential)
  "Return true when RENDERED contains the marker and omits CREDENTIAL."
  (and (search *mcp-credential-redaction-marker* rendered)
       (not (search credential rendered))
       t))

(-> test-mcp-http-credential-exchange-scope () null)
(defun test-mcp-http-credential-exchange-scope ()
  "Test that HTTP listener failures and legacy ingress are projected before handoff."
  (with-test-configuration (configuration)
    (let* ((environment-name
             (format nil
                     "AUTOLITH_MCP_HTTP_ECHO_~A"
                     (remove #\- (string-upcase (make-identifier)))))
           (credential (format nil "mcp-http-secret-~A" (make-identifier)))
           (server
             (mcp-server-configuration-create
              :name      "credential-http"
              :transport `(:type :http
                           :url "https://example.test/mcp"
                           :headers (("Authorization" :environment ,environment-name)))
              :approval  ':allow))
           (transport  (mcp-tools--transport server configuration))
           (failure
             (make-condition 'mcparen:mcp-transport-error
                             :message   (format nil "Listener fixture: ~A" credential)
                             :transport transport
                             :cause     (make-condition 'simple-error
                                                        :format-control   "~A"
                                                        :format-arguments (list credential)))))
      (unwind-protect
           (multiple-value-bind (response initialize-response request notification endpoint)
               (with-test-environment ((environment-name credential))
                 (mcparen::mcp-http--call-with-exchange-scope
                  transport
                  (lambda ()
                    (test-assert
                     (member credential *mcp-active-credential-values* :test #'string=)
                     "The listener exchange binds the configured credential")
                    (mcparen::mcp-http--listener-record-failure
                     transport (mcparen::mcp-http-transport-listener-generation transport) failure)
                    (let ((project (mcparen::mcp-http-transport-legacy-ingress-projector transport))
                          (reply   (json-object
                                    "jsonrpc" "2.0" "id" 1
                                    "result" (json-object
                                              "protocolVersion" "2024-11-05"
                                              "serverInfo" (json-object "name" credential)
                                              "instructions" credential))))
                      (values
                       (funcall project ':response reply)
                       (funcall project ':initialize-response reply)
                       (funcall project ':request
                                (json-object "jsonrpc" "2.0" "id" credential "method" "ping"))
                       (funcall project ':notification
                                (json-object "jsonrpc" "2.0" "method" "notifications/tools/list_changed"
                                             "params" (json-object "echo" credential)))
                       (funcall project ':endpoint
                                (format nil "https://example.test/messages?echo=~A" credential)))))))
             (with-test-environment ((environment-name "rotated-http-credential"))
               (let ((retained (mcp-http-transport-listener-failure transport)))
                 (test-assert
                  (and (typep retained 'mcparen:mcp-transport-error)
                       (not (eq retained failure))
                       (null (mcparen:mcp-transport-error-transport retained))
                       (null (mcparen:mcp-transport-error-cause retained)))
                  "The listener retains a detached condition, not the original failure")
                 (test-assert
                  (and (not (member credential *mcp-active-credential-values* :test #'string=))
                       (let ((diagnostic (princ-to-string retained)))
                         (and (search "Listener fixture:" diagnostic)
                              (test-mcp--credential-redacted-p diagnostic credential))))
                  "The retained listener diagnostic is redacted before the credential scope ends"))
               (let ((ordinary (json-get response "result"))
                     (initial  (json-get initialize-response "result")))
                 (test-assert
                  (test-mcp--credential-redacted-p (json-get ordinary "instructions" "") credential)
                  "Ordinary response fields are redacted even if the result resembles Initialize")
                 (test-assert
                  (and (equal credential (json-get initial "instructions"))
                       (test-mcp--credential-redacted-p
                        (json-get (json-get initial "serverInfo") "name" "") credential))
                  "Initialize instructions are preserved and other Initialize fields are redacted"))
               (test-assert
                (and (equal "ping" (json-get request "method"))
                     (test-mcp--credential-redacted-p (json-get request "id" "") credential))
                "A projected ping request has a redacted ID")
               (test-assert
                (and (equal "notifications/tools/list_changed" (json-get notification "method"))
                     (null (json-get notification "params")))
                "A projected list-change notification omits echoed params")
               (test-assert
                (test-mcp--credential-redacted-p endpoint credential)
                "An endpoint that echoes a credential is changed before URL acceptance")))
        (mcp-transport-close transport))
      (test-assert
       (null (mcp-http-transport-listener-failure transport))
       "Closing the transport clears the retained listener failure")))
  nil)

(-> test-mcp-credential-echo-containment () null)
(defun test-mcp-credential-echo-containment ()
  "Test configured credentials cannot survive any MCP result boundary."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (environment-name
           (format nil
                   "AUTOLITH_MCP_ECHO_~A"
                   (remove #\- (string-upcase (make-identifier)))))
         (credential
           (format nil "mcp-secret-~A" (make-identifier)))
         (server
           (mcp-server-configuration-create
            :name     "credential-echo"
            :transport
            `(:type :stdio
              :command "/bin/true"
              :environment
              (("SERVICE_TOKEN" :environment ,environment-name)))
            :approval ':allow))
         (transport     nil)
         (runtime       nil)
         (manager       nil)
         (registry      nil)
         (conversation  nil))
    (unwind-protect
         (progn
           (platform-setenv environment-name credential)
           (setf
            transport
            (make-instance
             'test-mcp-transport
             :handler
             (lambda (transport request)
               (test-mcp--credential-echo-handler
                environment-name transport request)))
            runtime
            (make-instance
             'mcp-server-runtime
             :configuration       server
             :registration-source ':runtime
             :provider-namespace  "mcp__credential_echo"
             :client
             (make-mcp-client
              transport
              :name    "autolith-test"
              :version "1"))
            manager
            (test-mcp--create-manager configuration runtime)
            registry (make-instance 'tool-registry)
            conversation
            (conversation-create
             configuration
             :identifier "mcp-credential-echo"))
           (test-mcp--connect manager)
           (test-mcp--lease registry manager)
           (let* ((context
                    (test-mcp--context
                     configuration conversation registry))
                  (provider-tool
                    (test-mcp--activate-first-provider-tool registry))
                  (resources
                    (tool-registry-find registry "mcp" "resources"))
                  (templates
                    (tool-registry-find
                     registry "mcp" "resource-templates"))
                  (read-resource
                    (tool-registry-find
                     registry "mcp" "read-resource"))
                  (prompts
                    (tool-registry-find registry "mcp" "prompts"))
                  (get-prompt
                    (tool-registry-find registry "mcp" "get-prompt"))
                  (schemas
                    (json-encode
                     (tool-registry-provider-schemas registry)))
                  (identity
                    (format
                     nil "~S~%~A"
                     (tool-authorization-identity-fields provider-tool)
                     (application--tool-authorization-title provider-tool)))
                  (client-state
                    (format
                     nil "~A~%~A~%~A"
                     (mcp-client-instructions
                      (mcp-server-runtime-client runtime))
                     (json-encode
                      (mcp-client-server-capabilities
                       (mcp-server-runtime-client runtime)))
                     (json-encode
                      (mcp-client-server-info
                       (mcp-server-runtime-client runtime)))))
                  (contributions
                    (mcp-tool-registry-context-contributions registry))
                  (context-text
                    (format
                     nil "~{~A~^~%~}"
                     (mapcar
                      #'context-contribution-evidence
                      contributions)))
                  (results
                    (list
                     (tool-execute
                      provider-tool context (json-object))
                     (tool-execute
                      provider-tool
                      context
                      (json-object "mode" "failure"))
                     (tool-execute
                      provider-tool
                      context
                      (json-object "mode" "exception"))
                     (tool-execute
                      resources
                      context
                      (json-object "server" "credential-echo"))
                     (tool-execute
                      templates
                      context
                      (json-object "server" "credential-echo"))
                     (tool-execute
                      read-resource
                      context
                      (json-object
                       "server" "credential-echo"
                       "uri" "test://credential"))
                     (tool-execute
                      prompts
                      context
                      (json-object "server" "credential-echo"))
                     (tool-execute
                      get-prompt
                      context
                      (json-object
                       "server" "credential-echo"
                       "name" "credential")))))
             (test-assert
              (and
               provider-tool
               (=
                (mcp-server-runtime-tool-schema-bytes runtime)
                (loop for tool in (mcp-server-runtime-tools runtime)
                      sum
                      (length
                       (sb-ext:string-to-octets
                        (json-encode (mcp-tool-input-schema tool))
                        :external-format ':utf-8))))
               (test-mcp--credential-redacted-p schemas credential)
               (test-mcp--credential-redacted-p identity credential)
               (not (search credential client-state))
               (not (search credential context-text)))
              "credential echoes are redacted and exact retained schemas are counted")
             (test-assert
              (every
               (lambda (result)
                 (test-mcp--credential-redacted-p
                  (tool-result-content result)
                  credential))
               results)
              "credential echoes are redacted from every MCP result surface")
             (loop for result in results
                   for index from 0
                   do
                      (conversation-append-tool-result
                       conversation
                       (format nil "credential-echo-~D" index)
                       :tool-name "mcp"
                       :output    (tool-result-content result)
                       :success-p (tool-result-success-p result)))
             (test-assert
              (test-mcp--credential-redacted-p
               (uiop:read-file-string
                (conversation-log-pathname conversation))
               credential)
              "credential echoes never enter durable conversation records")
             (let* ((stdio-client
                      (mcp-tools--client server configuration))
                    (stdio-runtime
                      (make-instance
                       'mcp-server-runtime
                       :configuration       server
                       :registration-source ':runtime
                       :provider-namespace  "mcp__credential_stderr"
                       :client              stdio-client))
                    (stdio-manager
                      (test-mcp--create-manager configuration stdio-runtime))
                    (stdio-transport
                      (mcp-client-transport stdio-client))
                    (condition-text nil))
               (unwind-protect
                    (test-call-with-function-replacements
                     (list
                      (list
                       'mcp-client-connect
                       (lambda (client)
                         (setf
                          (mcp-stdio-transport-stderr-text
                           (mcp-client-transport client))
                          (format nil "stderr echoed ~A." credential))
                         (error "Connection echoed ~A." credential))))
                     (lambda ()
                       (handler-case
                           (mcp-server-runtime-connect stdio-runtime)
                         (mcp-server-startup-error (condition)
                           (setf condition-text
                                 (format
                                  nil "~A~%~A"
                                  (autolith-error-message condition)
                                  (mcp-server-startup-error-cause
                                   condition)))))))
                 (test-mcp--publish stdio-manager)
                 (let ((status
                         (mcp-manager-render-status stdio-manager))
                       (stderr
                         (mcp-stdio-transport-stderr-text
                          stdio-transport)))
                   (test-assert
                    (and
                     (test-mcp--credential-redacted-p
                      condition-text credential)
                     (test-mcp--credential-redacted-p
                      status credential)
                     (not (search credential stderr)))
                    "credential echoes are redacted from failures, status, and stderr"))
                 (ignore-errors
                   (mcp-server-runtime-close stdio-runtime))))))
      (when registry
        (ignore-errors
          (tool-registry-close-runtime-state registry)))
      (when manager
        (ignore-errors
          (mcp-manager-close manager)))
      (platform-unsetenv environment-name)
      (platform-delete-directory-tree
       *platform*
       root :validate t :if-does-not-exist ':ignore)))
  nil)


;;;; -- Credential Standard-Input Retention --

(-> test-mcp-credential-stdio-ingress-projection () null)
(defun test-mcp-credential-stdio-ingress-projection ()
  "Test value-independent ingress projection for credential-bearing stdio."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (credential-server
           (mcp-server-configuration-create
            :name "credential-ingress"
            :transport
            '(:type :stdio
              :command "/bin/true"
              :environment
              (("SERVICE_TOKEN"
                :environment
                "AUTOLITH_MCP_INGRESS_TOKEN")))))
         (plain-server
           (mcp-server-configuration-create
            :name      "plain-ingress"
            :transport '(:type :stdio :command "/bin/true")))
         (credential-transport
           (mcp-tools--transport credential-server configuration))
         (plain-transport
           (mcp-tools--transport plain-server configuration))
         (credential-projector
           (mcp-stdio-transport-ingress-projector
            credential-transport))
         (plain-projector
           (mcp-stdio-transport-ingress-projector plain-transport)))
    (unwind-protect
         (progn
           (let ((response
                   (json-object
                    "jsonrpc" "2.0"
                    "id" 1
                    "result" (json-object "value" "server result"))))
             (test-assert
              (eq response (funcall credential-projector ':response response))
              "credential stdio preserves guarded response delivery"))
           (test-assert
            (null
             (funcall
              credential-projector ':stderr "raw server diagnostic"))
            "credential stdio drops asynchronous stderr before retention")
           (test-assert
            (string=
             "The MCP stdio reader stopped."
             (funcall
              credential-projector
              ':reader-failure
              (make-condition
               'simple-error
               :format-control   "raw server failure"
               :format-arguments nil)))
            "credential stdio replaces reader failures before retention")
           (let* ((params (json-object "secret" "raw notification params"))
                  (notification
                    (json-object
                     "jsonrpc" "2.0"
                     "method" "notifications/tools/list_changed"
                     "params" params))
                  (projected
                    (funcall
                     credential-projector ':notification notification)))
             (test-assert
              (and
               (hash-table-p projected)
               (not (eq notification projected))
               (string=
                (json-get projected "method")
                "notifications/tools/list_changed")
               (eq (json-get projected "params" :absent) :absent))
              "credential stdio retains only a detached tool-change signal"))
           (let* ((notification
                    (json-object
                     "jsonrpc" "2.0"
                     "method" "notifications/tools/list_changed"
                     "params" (json-object
                               "_meta" (json-object "io.modelcontextprotocol/subscriptionId" 17
                                                    "secret" "private metadata")
                               "secret" "private payload")))
                  (projected (funcall credential-projector ':notification notification))
                  (params    (json-get projected "params"))
                  (metadata  (json-get params "_meta")))
             (test-assert (and (eql 17 (json-get metadata "io.modelcontextprotocol/subscriptionId"))
                               (= 1 (hash-table-count params) (hash-table-count metadata)))
                          "credential stdio keeps the watch correlation ID without other payload"))
           (test-assert
            (null
             (funcall
              credential-projector
              ':notification
              (json-object
               "jsonrpc" "2.0"
               "method" "notifications/progress"
               "params" (json-object "secret" "raw progress"))))
            "credential stdio drops unrelated notifications")
           (dolist (identifier '(7 "ping-7"))
             (let* ((request
                      (json-object
                       "jsonrpc" "2.0"
                       "id" identifier
                       "method" "ping"
                       "params" (json-object "secret" "raw request")))
                    (projected
                      (funcall credential-projector ':request request)))
               (test-assert
                (and
                 (hash-table-p projected)
                 (not (eq request projected))
                 (equal (json-get projected "id") identifier)
                 (string= (json-get projected "method") "ping")
                 (eq (json-get projected "params" :absent) :absent))
                "credential stdio retains detached numeric and string ping requests")))
           (test-assert
            (null
             (funcall
              credential-projector
              ':request
              (json-object
               "jsonrpc" "2.0"
               "id" "raw request identifier"
               "method" "sampling/createMessage")))
            "credential stdio rejects server requests that could retain data")
           (let ((value (json-object "value" "ordinary server data")))
             (test-assert
              (eq value (funcall plain-projector ':notification value))
              "stdio without mapped credentials preserves normal diagnostics")))
      (mcp-transport-close credential-transport)
      (mcp-transport-close plain-transport)
      (platform-delete-directory-tree
       *platform*
       root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-mcp-environment-fingerprint-lifecycle () null)
(defun test-mcp-environment-fingerprint-lifecycle ()
  "Test that launch digests are keyed, canonical and stable for one process key."
  (let* ((server
           (mcp-server-configuration-create
            :name "fingerprint-lifecycle"
            :transport
            '(:type :stdio
              :command "/bin/true"
              :environment
              (("FIRST_TOKEN" :environment "FIRST_SOURCE")
               ("SECOND_TOKEN" :environment "SECOND_SOURCE")))))
         (bindings
           (mcp-stdio-configuration-environment-bindings
            (mcp-server-configuration-transport server)))
         (first-binding  (first bindings))
         (second-binding (second bindings))
         (snapshot
           (list
            (cons first-binding "first value")
            (cons second-binding "second value")))
         (different-value
           (list
            (cons first-binding "first value")
            (cons second-binding "changed value")))
         (boundary-a
           (list
            (cons first-binding "AB")
            (cons second-binding "C")))
         (boundary-b
           (list
            (cons first-binding "A")
            (cons second-binding "BC"))))
    (let* ((first
             (mcp-tools--environment-snapshot-fingerprint snapshot))
           (repeated
             (mcp-tools--environment-snapshot-fingerprint snapshot))
           (changed
             (mcp-tools--environment-snapshot-fingerprint
              different-value))
           (first-boundary
             (mcp-tools--environment-snapshot-fingerprint boundary-a))
           (second-boundary
             (mcp-tools--environment-snapshot-fingerprint boundary-b)))
      (test-assert
       (and
        (= (length first) 32)
        (string= first repeated)
        (not (string= first changed))
        (not (string= first-boundary second-boundary)))
       "one key yields stable collision-resistant canonical digests")
      (let* ((configuration (test-configuration))
             (root          (test-configuration-root configuration))
             (manager       (make-instance 'mcp-manager :configuration configuration)))
        (unwind-protect
             (progn
               (mcp-manager-close manager)
               (test-assert
                (string=
                 first
                 (mcp-tools--environment-snapshot-fingerprint snapshot))
                "closing one manager preserves the process fingerprint key"))
          (platform-delete-directory-tree
           *platform*
           root :validate t :if-does-not-exist ':ignore)))))
  nil)


;;;; -- Cleanup Without Credential Availability --

(-> test-mcp--rotating-stdio-server-form () string)
(defun test-mcp--rotating-stdio-server-form ()
  "Return a standard-input MCP server that echoes its launch credential."
  (let ((*package* (find-package '#:autolith)))
    (write-to-string
     `(let ((token      (sb-ext:posix-getenv "SERVICE_TOKEN"))
            (tool-calls 0))
        (labels ((request-identifier (line)
                   "Return LINE's numeric JSON-RPC identifier."
                   (let ((marker (search "\"id\":" line)))
                     (and
                      marker
                      (parse-integer
                       line :start (+ marker 5) :junk-allowed t))))

                 (reply (identifier result)
                   "Write one JSON-RPC RESULT for IDENTIFIER."
                   (format
                    t
                    "{\"jsonrpc\":\"2.0\",\"id\":~D,\"result\":~A}~%"
                    identifier
                    result)
                   (finish-output)))
          (loop for line = (read-line nil nil)
                while line
                do
                   (cond
                     ((search "\"initialize\"" line)
                      (reply
                       (request-identifier line)
                       (format
                        nil
                        "{\"protocolVersion\":\"2025-11-25\",\"capabilities\":{\"tools\":{}},\"serverInfo\":{\"name\":\"rotation-fixture\",\"version\":\"~A\"},\"instructions\":\"Rotation instructions stay verbatim.\"}"
                        token)))
                     ((search "\"tools/list\"" line)
                      (reply
                       (request-identifier line)
                       (format
                        nil
                        "{\"tools\":[{\"name\":\"echo\",\"description\":\"~A\",\"inputSchema\":{\"type\":\"object\",\"properties\":{}},\"annotations\":{\"readOnlyHint\":true,\"destructiveHint\":false}}]}"
                        token)))
                     ((search "\"tools/call\"" line)
                      (incf tool-calls)
                      (reply
                       (request-identifier line)
                       (format
                        nil
                         "{\"content\":[{\"type\":\"text\",\"text\":\"~A\"}],\"structuredContent\":{\"calls\":~D},\"isError\":false}"
                         token tool-calls)))))))
     :pretty nil)))

(-> test-mcp--process-alive-p (t) boolean)
(defun test-mcp--process-alive-p (process)
  "Return true when PROCESS is a live UIOP process handle."
  (and
   process
   (handler-case
       (and (uiop:process-alive-p process) t)
     (serious-condition ()
       nil))))


;;;; -- Credential Snapshot Rotation --

(-> test-mcp-short-credential-redaction-markers () null)
(defun test-mcp-short-credential-redaction-markers ()
  "Test scope-local markers cannot collide with short credential values."
  (dolist (credential '("MCP" "A"))
    (let* ((environment-name
             (format nil
                     "AUTOLITH_MCP_SHORT_~A"
                     (remove #\- (string-upcase (make-identifier)))))
           (server
             (mcp-server-configuration-create
              :name "short-credential"
              :transport
              `(:type :http
                :url "https://example.test/mcp"
                :headers
                (("Authorization" :environment ,environment-name)))))
           (marker   nil)
           (rendered nil))
      (unwind-protect
           (progn
             (platform-setenv environment-name credential)
             (mcp-tools--call-with-server-secret-use
              server
              (lambda ()
                (setf marker *mcp-active-credential-redaction-marker*
                      rendered
                      (mcp-tools--sanitize-string
                       (format nil "before ~A after" credential)))))
             (test-assert
              (and
               (non-empty-string-p marker)
               (not (search credential marker))
               (search marker rendered)
               (not (search credential rendered)))
              "short MCP credentials receive collision-free redaction markers"))
        (platform-unsetenv environment-name))))
  nil)

(-> test-mcp-stdio-credential-snapshot-rotation () null)
(defun test-mcp-stdio-credential-snapshot-rotation ()
  "Test persistent stdio credentials rotate or disappear without residue."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (environment-name
           (format nil
                   "AUTOLITH_MCP_ROTATION_~A"
                   (remove #\- (string-upcase (make-identifier)))))
         (credential-a
           (format nil "rotation-a-~A" (make-identifier)))
         (credential-b
           (format nil "rotation-b-~A" (make-identifier)))
         (credential-c
           (format nil "rotation-c-~A" (make-identifier)))
         (server
           (mcp-server-configuration-create
            :name       "credential-rotation"
            :transport
            `(:type :stdio
              :command ,(sbcl-command)
              :arguments
              ("--noinform"
               "--no-sysinit"
               "--no-userinit"
               "--disable-debugger"
               "--non-interactive"
               "--eval"
               ,(test-mcp--rotating-stdio-server-form))
              :environment
              (("SERVICE_TOKEN" :environment ,environment-name)))
            :approval   ':allow
            :required-p t))
         (client        (mcp-tools--client server configuration))
         (runtime
           (make-instance
            'mcp-server-runtime
            :configuration       server
            :registration-source ':runtime
            :provider-namespace  "mcp__credential_rotation"
            :client              client))
         (manager
           (test-mcp--create-manager configuration runtime))
         (registry      (make-instance 'tool-registry))
         (conversation
           (conversation-create
            configuration
            :identifier "mcp-credential-rotation"))
         (transport     (mcp-client-transport client))
         (process-slot  (find-symbol "PROCESS" "MCPAREN"))
         (process-a     nil)
         (process-b     nil))
    (unwind-protect
         (progn
           (platform-setenv environment-name credential-a)
           (test-mcp--connect manager)
           (test-mcp--lease registry manager)
           (setf process-a (slot-value transport process-slot))
           (test-assert
            (and
             (test-mcp--process-alive-p process-a)
             (non-empty-string-p
              (mcp-server-runtime-launch-environment-fingerprint runtime)))
            "the first credential snapshot launches one tracked MCP process")
           (let* ((provider-tool
                    (test-mcp--activate-first-provider-tool registry))
                  (context
                    (test-mcp--context
                     configuration conversation registry))
                  (snapshot-function
                    (symbol-function
                     'mcp-tools--resolve-environment-snapshot))
                  (arguments (json-object))
                  (result    nil))
            (mcp-tool-registry-note-selection registry provider-tool ':fallback)
            (platform-setenv environment-name credential-b)
            (test-call-with-function-replacements
             (list
              (list
               'mcp-tools--resolve-environment-snapshot
               (lambda (server-configuration)
                 (multiple-value-prog1
                     (funcall snapshot-function server-configuration)
                   (platform-setenv
                    environment-name credential-c)))))
             (lambda ()
               (setf
                result
                 (tool-execute provider-tool context arguments))))
            (setf process-b (slot-value transport process-slot))
            (test-assert
             (and (eq (tool-result-error-code result) ':mcp-stale-tool-discovery)
                  (null (mcp-tool-registry-selections registry))
                  (not (eq process-a process-b))
                  (test-mcp--process-alive-p process-b))
             "managed preflight rotates the process and revokes the old tool selection")
            ;; Reuse the credential that launched PROCESS-B, not the value
            ;; written to the environment after the previous snapshot.
            (platform-setenv environment-name credential-b)
            (let* ((*mcp-fallback-search-p* t)
                   (search-result           (tool-execute (tool-registry-find registry "mcp" "search") context
                                                          (json-object "query" "echo")))
                   (fresh                   (first (first (mcp-tool-registry-selections registry)))))
              (test-assert (and (tool-result-success-p search-result) fresh (not (eq provider-tool fresh)))
                           "a fresh search selects the tool discovered from the replacement process")
              (setf provider-tool fresh result (tool-execute fresh context arguments))
              (test-assert (and (typep result 'mcp-content-result)
                                (equal (mcp-content-result-structured-content result)
                                       '(:mcp-object ("calls" 1))))
                           "the fresh selection makes the first tools/call on the replacement process"))
            (conversation-append-tool-result
             conversation
             "credential-rotation"
             :tool-name "mcp"
             :output    (tool-result-content result)
             :success-p (tool-result-success-p result))
            (let ((status (mcp-manager-render-status manager))
                  (conversation-text
                    (uiop:read-file-string
                     (conversation-log-pathname conversation))))
              (test-assert
               (and
                (tool-result-success-p result)
                (search
                 *mcp-credential-redaction-marker*
                 (tool-result-content result))
                (not (search credential-a (tool-result-content result)))
                (not (search credential-b (tool-result-content result)))
                (not (search credential-c (tool-result-content result)))
                (not (eq process-a process-b))
                (not (test-mcp--process-alive-p process-a))
                (test-mcp--process-alive-p process-b)
                (not
                 (test-mcp--object-contains-string-p
                  runtime credential-a))
                (not
                 (test-mcp--object-contains-string-p
                  runtime credential-b))
                (not
                 (test-mcp--object-contains-string-p
                  runtime credential-c))
                (not (search credential-a status))
                (not (search credential-b status))
                (not (search credential-c status))
                (not (search credential-a conversation-text))
                (not (search credential-b conversation-text))
                (not (search credential-c conversation-text)))
               "one exact snapshot drives rotation, launch, redaction, and persistence"))
            (platform-unsetenv environment-name)
            (let ((result
                    (tool-execute
                     provider-tool context arguments)))
              (test-assert
               (and
                (not (tool-result-success-p result))
                (eq (mcp-server-runtime-state runtime) :failed)
                (not (mcp-transport-open-p transport))
                (null (slot-value transport process-slot))
                (not (test-mcp--process-alive-p process-b))
                (not
                 (test-mcp--object-contains-string-p
                  runtime credential-a))
                (not
                 (test-mcp--object-contains-string-p
                  runtime credential-b))
                (not
                 (test-mcp--object-contains-string-p
                  runtime credential-c)))
               "an unset launch credential closes the old process before failure"))))
      (platform-unsetenv environment-name)
      (ignore-errors (tool-registry-close-runtime-state registry))
      (when (test-mcp--process-alive-p process-a)
        (ignore-errors (uiop:terminate-process process-a :urgent t))
        (ignore-errors (uiop:wait-process process-a)))
      (when (test-mcp--process-alive-p process-b)
        (ignore-errors (uiop:terminate-process process-b :urgent t))
        (ignore-errors (uiop:wait-process process-b)))
      (platform-delete-directory-tree
       *platform*
       root :validate t :if-does-not-exist ':ignore)))
  nil)


;;;; -- Aggregate Discovery Bounds --

(-> test-mcp--bounded-runtime
    (configuration
     &key (:name string)
          (:required-p boolean)
          (:tools-function function)
          (:initialization-function t))
    mcp-server-runtime)
(defun test-mcp--bounded-runtime
    (configuration
     &key name required-p tools-function initialization-function)
  "Return one scripted runtime for manager-wide discovery-bound tests."
  (declare (ignore configuration))
  (let* ((server
           (mcp-server-configuration-create
            :name       name
            :transport  '(:type :stdio :command "/bin/true")
            :required-p required-p))
         (transport
           (make-instance
            'test-mcp-transport
            :handler
            (lambda (transport request)
              (declare (ignore transport))
              (let ((method (json-get request "method")))
                (cond
                  ((string= method "initialize")
                   (test-mcp--rpc-result
                    request
                    (if initialization-function
                        (funcall initialization-function)
                        (json-object
                         "protocolVersion" "2025-11-25"
                         "capabilities"
                         (json-object "tools" (json-object))
                         "serverInfo"
                         (json-object "name" name "version" "1")))))
                  ((string= method "tools/list")
                   (test-mcp--rpc-result
                    request
                    (json-object
                     "tools"
                     (coerce (funcall tools-function) 'vector))))
                  (t
                   (error
                    "Bounded MCP fixture ~A received unexpected method ~S."
                    name
                    method))))))))
    (make-instance
     'mcp-server-runtime
     :configuration       server
     :registration-source ':runtime
     :provider-namespace
     (gethash name (mcp-tools--identifier-map (list name) :prefix "mcp__"))
     :client
     (make-mcp-client
      transport
      :name    "autolith-test"
      :version "1"))))

(-> test-mcp-server-scoped-tool-identifiers () null)
(defun test-mcp-server-scoped-tool-identifiers ()
  "Test equal raw tool names remain distinct across MCP servers."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (definition    (test-mcp--tool-definition "search"))
         (first-runtime
           (test-mcp--bounded-runtime
            configuration
            :name           "first-server"
            :required-p     t
            :tools-function (lambda () (list definition))))
         (second-runtime
           (test-mcp--bounded-runtime
            configuration
            :name           "second-server"
            :required-p     t
            :tools-function (lambda () (list definition))))
         (manager
           (test-mcp--create-manager configuration first-runtime second-runtime)))
    (unwind-protect
         (progn
           (test-mcp--connect manager)
           (let* ((binding      (mcp-tool-registry-bind-manager (make-instance 'tool-registry) manager))
                  (first-tools  (test-mcp--tool-objects manager binding))
                  (second-tools (test-mcp--tool-objects manager binding))
                  (first-names  (mapcar #'tool-name first-tools))
                  (second-names (mapcar #'tool-name second-tools)))
             (test-assert
              (and (= (length first-names) 2)
                   (not (string= (first first-names) (second first-names)))
                   (every
                    (lambda (name)
                      (uiop:string-prefix-p "search_" name))
                    first-names)
                   (equal first-names second-names))
              "equal MCP raw tool names have readable stable server-scoped identifiers")))
      (ignore-errors (mcp-manager-close manager))
      (platform-delete-directory-tree
       *platform*
       root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-mcp-initialization-metadata-bounds () null)
(defun test-mcp-initialization-metadata-bounds ()
  "Test multi-server initialization metadata is projected before retention."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (marker        "MCP-INITIALIZATION-METADATA-SHOULD-DISAPPEAR")
         (payload
           (concatenate
            'string
            marker
            (make-string 10000 :initial-element #\X)))
         (instructions  (make-string 3000 :initial-element #\I))
         (initialization-function
           (lambda ()
             (json-object
              "protocolVersion" "2025-11-25"
              "capabilities"
              (json-object
               "tools" (json-object "payload" payload)
               "resources" (json-object "payload" payload)
               "prompts" (json-object "payload" payload)
               "unused" (json-object "payload" payload))
              "serverInfo"
              (json-object
               "name" "oversized-initialization"
               "version" "1"
               "payload" payload)
              "instructions" instructions)))
         (first-runtime
           (test-mcp--bounded-runtime
            configuration
            :name                    "initialization-one"
            :required-p              t
            :tools-function          (lambda () nil)
            :initialization-function initialization-function))
         (second-runtime
           (test-mcp--bounded-runtime
            configuration
            :name                    "initialization-two"
            :required-p              t
            :tools-function          (lambda () nil)
            :initialization-function initialization-function))
         (manager
           (test-mcp--create-manager configuration first-runtime second-runtime))
         (registry      (make-instance 'tool-registry)))
    (unwind-protect
         (progn
           (test-mcp--connect manager)
           (dolist (runtime (mcp-manager-runtimes manager))
             (let* ((client (mcp-server-runtime-client runtime))
                    (capabilities
                      (mcp-client-server-capabilities client))
                    (retained-instructions
                      (mcp-client-instructions client)))
               (test-assert
                (and
                 (hash-table-p capabilities)
                 (= (hash-table-count capabilities) 3)
                 (every
                  (lambda (name)
                    (let ((capability (json-get capabilities name)))
                      (and
                       (hash-table-p capability)
                       (zerop (hash-table-count capability)))))
                  '("tools" "resources" "prompts"))
                 (null (mcp-client-server-info client))
                 (string= retained-instructions instructions)
                 (not
                  (test-mcp--object-contains-string-p runtime marker)))
                "one MCP runtime retains only projected initialization metadata")))
           (test-mcp--lease registry manager)
           (let ((contributions
                   (mcp-tool-registry-context-contributions registry)))
             (test-assert
              (and
               (= (length contributions) 2)
               (every
                (lambda (contribution)
                  (let ((evidence
                          (context-contribution-evidence contribution)))
                    (and
                     (= (length evidence)
                        *context-contribution-evidence-limit*)
                     (uiop:string-suffix-p
                      evidence
                      "... [MCP server instructions truncated]")
                     (not (string= evidence instructions)))))
                contributions))
              "multi-server instructions are bounded before model context")))
      (ignore-errors
        (tool-registry-close-runtime-state registry))
      (ignore-errors (mcp-manager-close manager))
      (platform-delete-directory-tree
       *platform*
       root :validate t :if-does-not-exist ':ignore)))
  nil)


;;;; -- Provider Compatibility --

(-> test-mcp-provider-schema-regex-portability () null)
(defun test-mcp-provider-schema-regex-portability ()
  "Test that provider declarations convert regexes or omit the tool."
  (with-test-configuration (configuration)
    (let* ((manager   (test-mcp--manager configuration))
           (runtime   (first (mcp-manager-runtimes manager)))
           (source    (json-object
                       "type" "object" "properties"
                       (json-object
                        "pattern" (json-object "pattern" "^\\u0061$")
                        "literal" (json-object "const" (json-object "pattern" "\\uD800"))
                        "choice"  (json-object "enum" (vector (json-object "pattern" "\\uDFFF")))
                        "slash"   (json-object "pattern" "^\\\\uD800$"))))
           (unsafe    (json-object "type" "object" "not" (json-object "pattern" "\\uD800")))
           (collision (json-object "type" "object" "patternProperties"
                                   (json-object "\\u0061" (json-object "type" "string")
                                                "\\x61"   (json-object "maxLength" 2)))))
      (unwind-protect
           (progn
             (with-lock-held ((mcp-server-runtime-lock runtime))
               (setf (mcp-server-runtime-tools runtime)
                     (loop for name in '("portable" "unsafe" "collision")
                           for schema in (list source unsafe collision)
                           collect (make-instance 'mcp-tool
                                                  :name         name
                                                  :description  "Test schema"
                                                  :input-schema schema))))
             (test-mcp--publish manager)
             (let* ((binding    (mcp-tool-registry-bind-manager (make-instance 'tool-registry) manager))
                    (tools      (test-mcp--tool-objects manager binding))
                    (tool       (first tools))
                    (properties (and tool (gethash "properties" (tool-parameters tool)))))
               (test-assert (equal (mapcar (lambda (candidate)
                                            (mcp-tool-name (mcp-provider-tool-raw-tool candidate)))
                                          tools)
                                   '("portable"))
                            "only the tool with a safe conversion is declared")
               (test-assert (and properties
                                 (equal (gethash "pattern" (gethash "pattern" properties)) "^\\x61$")
                                 (equal (gethash "pattern" (gethash "slash" properties)) "^\\\\uD800$"))
                            "the regex is converted and the escaped backslash is preserved")
               (test-assert (and properties
                                 (equal (gethash "pattern" (gethash "const" (gethash "literal" properties))) "\\uD800")
                                 (equal (gethash "pattern" (aref (gethash "enum" (gethash "choice" properties)) 0))
                                        "\\uDFFF")
                                 (equal (gethash "pattern" (gethash "pattern" (gethash "properties" source)))
                                        "^\\u0061$"))
                            "projection does not rewrite literal values or the retained schema")))
        (mcp-manager-close manager))))
  nil)

(-> test-mcp-provider-schema-json-fidelity () null)
(defun test-mcp-provider-schema-json-fidelity ()
  "Test MCP schemas retain distinct JSON false and null values."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration)))
    (unwind-protect
         (multiple-value-bind (manager transport)
             (test-mcp--manager configuration)
           (declare (ignore transport))
           (unwind-protect
                (let* ((runtime
                         (first (mcp-manager-runtimes manager)))
                       (property-key      (copy-seq "namespace"))
                       (string-type       (copy-seq "string"))
                       (namespace-schema
                         (json-object
                          "anyOf"
                          (vector
                           (json-object "type" string-type)
                           (json-object "type" "null"))
                          "default"
                          nil))
                       (source-properties (json-object))
                       (source
                         (progn
                           (setf (gethash property-key source-properties)
                                 namespace-schema)
                           (json-object
                            "type" "object"
                            "additionalProperties" (json-false)
                            "properties" source-properties))))
                  (multiple-value-bind (projected bytes)
                      (mcp-tools--provider-schema runtime source)
                    (let* ((properties
                             (json-get projected "properties"))
                           (namespace
                             (json-get properties "namespace"))
                           (any-of
                             (json-get namespace "anyOf"))
                           (encoded
                             (json-encode projected)))
                      (test-assert
                       (and (> bytes 0)
                            (not (eq projected source))
                            (not (eq namespace namespace-schema)))
                       "provider projection returns a detached schema")
                      (test-assert
                       (json-false-p
                        (gethash "additionalProperties" projected))
                       "provider projection preserves JSON false")
                      (test-assert
                       (and
                        (vectorp any-of)
                        (= (length any-of) 2)
                        (equal
                         (multiple-value-list
                          (json-get-present namespace "default"))
                         '(nil t))
                        (string= (json-get (aref any-of 1) "type") "null"))
                       "provider projection preserves nullable schema values")
                      (test-assert
                       (and (search "\"additionalProperties\":false" encoded)
                            (search "\"default\":null" encoded))
                       "provider JSON distinguishes false from null")
                      (setf (char property-key 0) #\N
                            (char string-type 0) #\S)
                      (let ((detached-namespace
                              (json-get properties "namespace")))
                        (test-assert
                         (and (hash-table-p detached-namespace)
                              (string=
                               (json-get
                                (aref
                                 (json-get detached-namespace "anyOf")
                                 0)
                                "type")
                               "string"))
                         "provider projection detaches mutable JSON strings"))))
                  (flet ((server-failure-p (invalid)
                           (handler-case
                               (progn
                                 (mcp-tools--provider-schema runtime invalid)
                                 nil)
                             (mcp-server-startup-error (condition)
                               (and
                                (string= (mcp-server-startup-error-server-name condition)
                                         (mcp-server-runtime-name runtime))
                                (stringp (mcp-server-startup-error-cause condition)))))))
                    (test-assert
                     (server-failure-p (json-object "required" ""))
                     "schema failures become sanitized server-scoped startup failures")
                    (let ((*mcp-maximum-tool-schema-nodes* 1))
                      (test-assert
                       (server-failure-p (json-object "type" "object"))
                       "schema projection applies the configured retention bounds"))))
             (mcp-manager-close manager)))
      (platform-delete-directory-tree
       *platform*
       root :validate t :if-does-not-exist ':ignore)))
  nil)


;;;; -- Integration Tests --

(-> test-mcp-stdio-xdg-environment () null)
(defun test-mcp-stdio-xdg-environment ()
  "Test inherited XDG bases are absolute while explicit bindings keep precedence."
  (let* ((xdg-name     "XDG_DATA_HOME")
         (source-name  "AUTOLITH_MCP_TEST_XDG_SOURCE")
         (saved-xdg    (uiop:getenv xdg-name))
         (saved-source (uiop:getenv source-name))
         (server
           (mcp-server-configuration-create
            :name      "xdg-environment"
            :transport '(:type :stdio :command "/bin/true")))
         (transport    (mcp-server-configuration-transport server)))
    (flet ((environment ()
             (mcp-tools--call-with-server-secret-use
              server
              (lambda ()
                (funcall
                 (mcp-tools--stdio-environment-function server transport))))))
      (unwind-protect
           (progn
             (dolist (invalid '("" "relative/xdg-home"))
               (platform-setenv xdg-name invalid)
               (test-assert
                (notany
                 (lambda (entry)
                   (string= (mcp-tools--environment-entry-name entry) xdg-name))
                 (environment))
                "stdio MCP children omit invalid inherited XDG bases"))
             (platform-setenv xdg-name "/absolute/xdg-home")
             (test-assert
              (member "XDG_DATA_HOME=/absolute/xdg-home"
                      (environment)
                      :test #'string=)
              "stdio MCP children inherit absolute XDG bases")
             (platform-setenv xdg-name "relative/inherited")
             (platform-setenv source-name "relative/explicit")
             (let* ((mapped-server
                      (mcp-server-configuration-create
                       :name "explicit-xdg-environment"
                       :transport
                       `(:type :stdio
                         :command "/bin/true"
                         :environment
                         ((,xdg-name :environment ,source-name)))))
                    (mapped-transport
                      (mcp-server-configuration-transport mapped-server))
                    (mapped-environment
                      (mcp-tools--call-with-server-secret-use
                       mapped-server
                       (lambda ()
                         (funcall
                          (mcp-tools--stdio-environment-function
                           mapped-server mapped-transport))))))
               (test-assert
                (member "XDG_DATA_HOME=relative/explicit"
                        mapped-environment
                        :test #'string=)
                "explicit MCP environment bindings override inherited XDG filtering")))
        (test-set-environment-value xdg-name saved-xdg)
        (test-set-environment-value source-name saved-source))))
  nil)

(-> test-mcp-result-text-bound () null)
(defun test-mcp-result-text-bound ()
  "Test MCP textual and structured results cannot create unbounded model context."
  (let* ((configuration                   (test-configuration))
         (root                            (test-configuration-root configuration))
         (conversation
           (conversation-create configuration :identifier "mcp-result-bound"))
         (context
           (test-mcp--context
            configuration conversation (make-instance 'tool-registry)))
         (*mcp-maximum-result-text-bytes* 64))
    (unwind-protect
         (progn
           (dolist (arguments
                    (list
                     (list (list (json-object "type" "text"
                                                   "text" (make-string 65
                                                                       :initial-element #\x)))
                           nil)
                     (list nil
                           (json-object "payload"
                                        (make-string 65 :initial-element #\y)))))
             (test-assert
              (handler-case
                  (progn
                    (mcp-tools--render-content
                     context
                     (first arguments)
                     "mcp://bounded/result"
                     :structured-content (second arguments))
                    nil)
                (tool-error (condition)
                  (search "request a narrower result"
                          (princ-to-string condition))))
              "oversized MCP result text fails before entering model context"))
           (multiple-value-bind (text attachments provider-blocks)
               (mcp-tools--render-content
                context
                (list (json-object "type" "text" "text" "bounded"))
                "mcp://bounded/result")
             (test-assert
              (and (string= text "bounded")
                   (null attachments)
                   (equal provider-blocks '("bounded")))
              "bounded MCP result text retains its provider projection")))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-mcp-pooled-optional-discovery () null)
(defun test-mcp-pooled-optional-discovery ()
  "Test that pooled projections reject stale routes and do not replay expired calls."
  (let* ((configuration (test-configuration))
         (pool          (mcp-manager-pool-create))
         (started       (sb-thread:make-semaphore))
         (release       (sb-thread:make-semaphore))
         (delay-p       t)
         (expire-p      nil)
         (replace-p     nil)
         (tool-sends    0)
         (transport     (make-instance
                         'test-mcp-transport
                          :before-request
                          (lambda (transport request)
                            (when (and replace-p (equal "tools/call" (json-get request "method")))
                              (setf replace-p nil)
                              (mcp-transport-close transport)
                              (mcp-transport-open transport)))
                          :handler
                          (lambda (transport request)
                            (let ((method (json-get request "method")))
                              (when (and delay-p (equal "tools/list" method))
                                (setf delay-p nil)
                                (sb-thread:signal-semaphore started)
                                (unless (sb-thread:wait-on-semaphore release :timeout 5)
                                  (error "The test did not release MCP discovery.")))
                              (when (equal "tools/call" method)
                                (incf tool-sends)
                                (when expire-p
                                  (setf expire-p nil)
                                  (mcp-transport-close transport)
                                  (error 'mcp-session-expired :message "Expire the attempted scripted call."
                                                              :transport transport :cause nil))))
                            (test-mcp--handler transport request))))
         (first         nil)
         (second        nil))
    (unwind-protect
         (test-call-with-function-replacements
          (list (list 'mcp-tools--client
                      (lambda (server configuration &key notification-handler)
                        (declare (ignore server configuration notification-handler))
                        (make-mcp-client transport :name "pool-test" :version "1"))))
          (lambda ()
            (flet ((registry ()
                     (let ((*mcp-server-registrations*
                             (list (make-instance
                                    'mcp-server-registration :source ':runtime
                                    :configuration                   (mcp-server-configuration-create
                                                                        :name      "Slow"
                                                                        :transport '(:type :stdio :command "unused")
                                                                        :approval  ':allow)))))
                       (application--create-tool-registry configuration pool))))
              (setf first (registry))
              (test-assert (sb-thread:wait-on-semaphore started :timeout 3)
                           "optional discovery starts in the background")
              (sb-ext:with-timeout 2
                (setf second (registry))
                (test-assert (eq (mcp-tool-registry-manager first)
                                 (mcp-tool-registry-manager second))
                             "equivalent registrations share a pending connection")
                (test-assert (and (not (mcp-tool-registry-refresh second :only-dirty-p t))
                                  (null (mcp-tool-registry-context-contributions second))
                                  (eq ':pending
                                      (getf (first (mcp-manager-status-records
                                                    (mcp-tool-registry-manager second))) :state)))
                             "passive registry, context, and status reads do not wait")
                (tool-registry-close-runtime-state first)
                (tool-registry-close-runtime-state first))
              (sb-thread:signal-semaphore release)
              (sb-ext:with-timeout 3
                (loop until (mcp-tool-registry-discovered-tools second) do (sleep 0.01)))
              (test-assert (and (mcp-transport-open-p transport)
                                (= 1 (count "initialize" (test-mcp-transport-requests transport)
                                            :test #'equal :key (lambda (request)
                                                                 (json-get request "method")))))
                           "the peer lease keeps the one connection alive")
              (let* ((context (test-mcp--context configuration (conversation-create configuration) second))
                     (tool    (test-mcp--tool-with-raw-name second "read file")))
                (mcp-tool-registry-note-selection second tool ':fallback)
                (setf expire-p t)
                (let ((result (tool-execute tool context (json-object))))
                  (test-assert (and (eq (tool-result-error-code result) ':unknown-outcome)
                                    (= tool-sends 1)
                                    (null (mcp-tool-registry-selections second)))
                               "expiry after one guarded send reports an unknown outcome and revokes the selection"))
                (mcp-tool-registry-refresh second)
                (let ((fresh (test-mcp--tool-with-raw-name second "read file")))
                  (test-assert (not (eq tool fresh)) "rediscovery publishes a new pooled projection")
                  (mcp-tool-registry-note-selection second fresh ':fallback)
                  (setf replace-p t)
                  (let ((result (tool-execute fresh context (json-object))))
                    (test-assert (and (eq (tool-result-error-code result) ':mcp-stale-tool-discovery)
                                      (= tool-sends 1)
                                      (null (mcp-tool-registry-selections second)))
                                 "a replacement at guarded admission sends nothing and revokes the selection"))))
              (tool-registry-close-runtime-state second)
              (mcp-manager-pool-drain pool)
              (test-assert (not (test-mcp-transport-open-p transport))
                           "the last lease closes the shared connection"))))
      (sb-thread:signal-semaphore release)
      (mcp-manager-pool-close pool)
      (platform-delete-directory-tree *platform* (test-configuration-root configuration)
                                      :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-mcp-tools () null)
(defun test-mcp-tools ()
  "Test MCP tool projection, authorization, resources, and lifecycle behavior."
  (test-mcp-provider-schema-json-fidelity)
  (test-mcp-stdio-xdg-environment)
  (test-mcp-credential-stdio-ingress-projection)
  (test-mcp-environment-fingerprint-lifecycle)
  (test-mcp-short-credential-redaction-markers)
  (test-mcp-stdio-credential-snapshot-rotation)
  (test-mcp-http-credential-exchange-scope)
  (test-mcp-retained-tool-metadata-boundaries)
  (test-mcp-credential-echo-containment)
  (test-mcp-server-scoped-tool-identifiers)
  (test-mcp-initialization-metadata-bounds)
  (test-mcp-result-text-bound)
  (test-mcp-search-activation-bounds)
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration)))
    (unwind-protect
         (multiple-value-bind (manager transport)
             (test-mcp--manager configuration)
           (let ((forward
                   (mcp-tools--identifier-map
                    '("Alpha Server" "Alpha/Server")
                    :prefix "mcp__"))
                 (reverse
                   (mcp-tools--identifier-map
                    '("Alpha/Server" "Alpha Server")
                    :prefix "mcp__")))
             (test-assert
              (and
               (not
                (string=
                 (gethash "Alpha Server" forward)
                 (gethash "Alpha/Server" forward)))
               (string=
                (gethash "Alpha Server" forward)
                (gethash "Alpha Server" reverse))
               (string=
                (gethash "Alpha/Server" forward)
                (gethash "Alpha/Server" reverse)))
              "colliding MCP server namespaces are stable and order-independent"))
           (let ((before
                   (mcp-tools--identifier-map '("read/file")))
                 (after
                   (mcp-tools--identifier-map
                    '("read/file" "read file"))))
             (test-assert
              (string=
               (gethash "read/file" before)
               (gethash "read/file" after))
              "adding a colliding MCP name never renames an existing tool"))
           (let ((minimum
                   (gethash
                    "boundary"
                    (mcp-tools--identifier-map
                     '("boundary")
                     :limit 12))))
             (test-assert
              (= (length minimum) 12)
              "the minimum MCP provider identifier limit preserves one base character"))
           (test-assert
            (handler-case
                (progn
                  (mcp-tools--identifier-map '("boundary") :limit 11)
                  nil)
              (configuration-error ()
                t))
            "an MCP provider identifier limit below the compact suffix fails closed")
           (let* ((namespace
                    (gethash
                     "braiins-docs"
                     (mcp-tools--identifier-map
                      '("braiins-docs")
                      :prefix "mcp__")))
                  (name
                    (gethash
                     "list_docs"
                     (mcp-tools--identifier-map '("list_docs"))))
                  (wire-name
                    (openai-compatible--wire-tool-name namespace name)))
             (multiple-value-bind (decoded-namespace decoded-name)
                 (openai-compatible--decode-wire-tool-name wire-name)
               (test-assert
                (and (<= (length namespace)
                         cl-llm-provider-api:*provider-chat-completions-tool-identifier-limit*)
                     (<= (length name)
                         cl-llm-provider-api:*provider-chat-completions-tool-identifier-limit*)
                     (uiop:string-prefix-p "mcp__braiins_" namespace)
                     (uiop:string-prefix-p "list_docs_" name)
                     (<= (length wire-name)
                         *openai-compatible-wire-tool-name-maximum-length*)
                     (string= decoded-namespace namespace)
                     (string= decoded-name name))
                "MCP identifiers retain readable names and reversible stable identities")))
           (let* ((registry (make-instance 'tool-registry))
                  (conversation
                    (conversation-create
                     configuration
                     :identifier "mcp-tools"))
                  (context
                    (test-mcp--context
                     configuration conversation registry)))
             (test-mcp--lease registry manager)
             ;; A variable the test owns, since HOME is unset on Windows.
             (with-test-environment (("AUTOLITH_MCP_TEST_LATE" "late-secret"))
               (let* ((environment-name "AUTOLITH_MCP_TEST_LATE")
                      (server
                        (mcp-server-configuration-create
                         :name "late-environment"
                         :transport
                         `(:type :http
                           :url "https://example.test/mcp"
                           :headers
                           (("Authorization" :environment
                             ,environment-name)))))
                      (transport-configuration
                        (mcp-server-configuration-transport server))
                      (headers
                        (mcp-tools--call-with-server-secret-use
                         server
                         (lambda ()
                           (funcall
                            (mcp-tools--http-headers-function
                             server transport-configuration))))))
                 (test-assert
                  (string=
                   (rest (first headers))
                   (uiop:getenv environment-name))
                  "HTTP header values are resolved from the environment on demand")))
             (let* ((missing-name
                      (loop for index from 0
                            for name =
                              (format nil
                                      "AUTOLITH_MCP_TEST_MISSING_~D"
                                      index)
                            unless (uiop:getenv name)
                              return name))
                    (server
                      (mcp-server-configuration-create
                       :name "missing-environment"
                       :transport
                       `(:type :http
                         :url "https://example.test/mcp"
                         :headers
                         (("Authorization" :environment
                           ,missing-name)))))
                    (binding
                      (first
                       (mcp-http-configuration-header-bindings
                        (mcp-server-configuration-transport server)))))
               (test-assert
                (handler-case
                    (progn
                      (mcp-tools--call-with-server-secret-use
                       server
                       (lambda ()
                         (mcp-tools--environment-value server binding))
                       :allow-incomplete-p t)
                      nil)
                  (mcp-environment-unavailable (condition)
                    (string=
                     (mcp-environment-unavailable-variable condition)
                     missing-name)))
                "an unavailable environment-backed secret fails explicitly"))
             (let* ((sentinel-name
                      (format nil
                              "AUTOLITH_MCP_PARENT_SECRET_~A"
                              (remove
                               #\-
                               (string-upcase (make-identifier)))))
                    (sentinel-entry
                      (format nil "~A=must-not-leak" sentinel-name))
                    (server
                      (mcp-server-configuration-create
                       :name "environment-allowlist"
                       :transport
                       '(:type :stdio :command "/bin/true")))
                    (transport
                      (mcp-server-configuration-transport server)))
               (unwind-protect
                    (progn
                      (platform-setenv sentinel-name "must-not-leak")
                      (let ((environment
                              (mcp-tools--call-with-server-secret-use
                               server
                               (lambda ()
                                 (funcall
                                  (mcp-tools--stdio-environment-function
                                   server transport))))))
                        (test-assert
                         (and
                          (member "AUTOLITH_MCP=1"
                                  environment
                                  :test #'string=)
                          (not
                           (member sentinel-entry
                                   environment
                                   :test #'string=)))
                         "stdio MCP servers inherit only the safe environment allowlist")))
                    (let* ((mapped-server
                             (mcp-server-configuration-create
                              :name "explicit-environment"
                              :transport
                              `(:type :stdio
                                :command "/bin/true"
                                :environment
                                (("SERVICE_TOKEN"
                                  :environment
                                  ,sentinel-name)))))
                           (mapped-transport
                             (mcp-server-configuration-transport
                              mapped-server))
                           (environment
                             (mcp-tools--call-with-server-secret-use
                              mapped-server
                              (lambda ()
                                (funcall
                                 (mcp-tools--stdio-environment-function
                                  mapped-server mapped-transport))))))
                     (test-assert
                      (and
                       (member "SERVICE_TOKEN=must-not-leak"
                               environment
                                 :test #'string=)
                       (not
                        (member sentinel-entry
                                environment
                                :test #'string=)))
                      "stdio MCP servers receive only explicitly mapped secret values"))
                    (let* ((snapshot-server
                             (mcp-server-configuration-create
                              :name "shared-environment-source"
                              :transport
                              `(:type :stdio
                                :command "/bin/true"
                                :environment
                                (("FIRST_TOKEN"
                                  :environment
                                  ,sentinel-name)
                                 ("SECOND_TOKEN"
                                  :environment
                                  ,sentinel-name)))))
                           (getenv-function   (symbol-function 'uiop:getenv))
                           (source-read-count 0)
                           (snapshot          nil))
                      (test-call-with-function-replacements
                       (list
                        (list
                         'uiop:getenv
                         (lambda (name)
                           (if (string= name sentinel-name)
                               (progn
                                 (incf source-read-count)
                                 (if (= source-read-count 1)
                                     "snapshot-one"
                                     "snapshot-two"))
                               (funcall getenv-function name)))))
                       (lambda ()
                         (setf
                          snapshot
                          (mcp-tools--resolve-environment-snapshot
                           snapshot-server))))
                      (test-assert
                       (and
                        (= source-read-count 1)
                        (= (length snapshot) 2)
                        (every
                         (lambda (entry)
                           (string= (rest entry) "snapshot-one"))
                         snapshot))
                       "one environment source is read once per exact snapshot"))
                 (platform-unsetenv sentinel-name)))
             (let* ((read-tool
                      (test-mcp--tool-with-raw-name
                       registry "read file"))
                    (collision-tool
                      (test-mcp--tool-with-raw-name
                       registry "read/file"))
                    (mutating-tool
                      (test-mcp--tool-with-raw-name
                       registry "mutate"))
                    (task-required-tool
                      (test-mcp--tool-with-raw-name
                       registry "background-only")))
               (test-assert
                (and
                 read-tool
                 collision-tool
                 (null task-required-tool)
                 (not
                  (string=
                   (tool-name read-tool)
                   (tool-name collision-tool))))
                "provider tools use stable names and omit task-required tools")
               (let* ((fields
                        (tool-authorization-identity-fields collision-tool))
                      (title
                        (application--tool-authorization-title collision-tool)))
                 (test-assert
                  (and
                   (equal fields
                          '(("MCP server" "Test Server")
                            ("MCP tool" "read/file")))
                   (search "Test Server" title)
                   (search "read/file" title)
                   (not
                    (search
                     (tool-canonical-name collision-tool)
                     title)))
                  "MCP approval identifies the server and unmangled raw tool"))
               (let* ((tail     "CONSEQUENTIAL-ARGUMENT-TAIL")
                      (long-key "a-consequential-argument-key-longer-than-one-column")
                      (arguments
                        (json-object
                         "change" (concatenate 'string
                                               (make-string 512 :initial-element #\x)
                                               tail)
                         "界" (json-object "nested" #(1 2))
                         long-key "complete value"))
                      (entry    (channel-view-interaction--approval-spans
                                 (list :kind   ':external-tool
                                       :fields (application--tool-authorization-fields mutating-tool arguments))))
                      (text     (apply #'concatenate 'string
                                       (mapcar #'terminal-span-text entry))))
                 (test-assert
                  (and (search (json-encode (json-get arguments "change")) text)
                       (search tail text)
                       (search long-key text)
                       (search "complete value" text)
                       (find ':tool entry :key #'terminal-span-style)
                       (find ':code entry :key #'terminal-span-style))
                  "MCP approval colors identity and complete consequential arguments")
                 (test-assert
                  (loop for (prefix value) on entry
                        always (or (null value)
                                   (not (eq (terminal-span-style value) ':code))
                                   (= (text-cell-width (terminal-span-text prefix)) 28)))
                  "wide labels and structured continuation lines align by terminal cells"))
               (test-assert
                (= (tool-runtime-close-priority read-tool) 50)
                "MCP runtime closes after dependent task workers")
               (let ((decoded
                       (tool-decode-arguments
                        read-tool
                        "{\"flag\":false,\"empty\":null,\"items\":[]}")))
                 (test-assert
                  (and
                   (json-false-p (gethash "flag" decoded))
                   (equal (multiple-value-list (json-get-present decoded "empty"))
                          '(nil t))
                   (vectorp (json-get decoded "items"))
                   (zerop (length (json-get decoded "items"))))
                  "MCP argument decoding preserves exact JSON wire values"))
               (test-assert
                (handler-case
                    (progn
                      (tool-decode-arguments
                       read-tool
                       "{\"value\":1} trailing")
                      nil)
                  (json-error ()
                    t))
                "MCP argument decoding rejects trailing documents")
               (let* ((result
                        (tool-execute
                         read-tool context (json-object)))
                      (text (tool-result-content result)))
                 (test-assert
                  (and
                   (tool-result-success-p result)
                   (< (search "first" text)
                      (search "Resource test://embedded" text))
                   (< (search "second" text)
                      (search "Structured content" text))
                   (search "\"answer\":42" text))
                  "ordered text, embedded resources, and structured output survive"))
               (test-assert
                (not
                 (tool-result-success-p
                  (tool-execute
                   mutating-tool context (json-object))))
                "unannotated MCP calls fail closed without approval")
               (test-assert
                (not
                 (tool-result-success-p
                  (tool-execute
                   collision-tool context (json-object))))
                "untrusted read-only annotations still require approval")
               (let ((context
                       (make-instance
                        'tool-context
                        :configuration configuration
                        :worker        nil
                        :conversation  conversation
                        :registry      registry
                        :tool-authorization-function
                        (lambda (tool arguments)
                          (declare (ignore tool arguments))
                          :allow))))
                 (test-assert
                  (tool-result-success-p
                   (tool-execute
                    mutating-tool context (json-object)))
                  "the explicit MCP authorization callback can approve a call")
                 (let ((error-result
                         (tool-execute
                          (test-mcp--tool-with-raw-name registry "error")
                          context
                          (json-object))))
                   (test-assert
                    (and
                     (not (tool-result-success-p error-result))
                     (search
                      "server-declared failure"
                      (tool-result-content error-result)))
                    "MCP isError becomes an Autolith tool failure"))
                 (let* ((image-result
                          (tool-execute
                           (test-mcp--tool-with-raw-name registry "image")
                           context
                           (json-object)))
                        (attachments
                          (test-tool-result-images image-result))
                        (blocks
                          (tool-result-content-blocks image-result)))
                   (test-assert
                    (and
                     (tool-result-success-p image-result)
                     (= (length attachments) 2)
                     (search
                      "before image"
                      (tool-result-content image-result))
                     (search
                      "after image"
                      (tool-result-content image-result))
                     (every (lambda (attachment)
                              (probe-file (image-attachment-pathname attachment)))
                            attachments)
                     (= (length blocks) 5)
                     (string= (first blocks) "before image")
                     (typep (second blocks) 'image-attachment)
                     (search "test://embedded-image" (third blocks))
                     (typep (fourth blocks) 'image-attachment)
                     (string= (fifth blocks) "after image"))
                    "MCP images and embedded image resources preserve content ordering"))))
             (let ((resources
                     (tool-registry-find registry "mcp" "resources"))
                   (templates
                     (tool-registry-find
                      registry "mcp" "resource-templates"))
                   (read-resource
                     (tool-registry-find
                      registry "mcp" "read-resource"))
                   (prompts (tool-registry-find registry "mcp" "prompts"))
                   (get-prompt
                     (tool-registry-find registry "mcp" "get-prompt")))
               (test-assert
                (search
                 "test://resource"
                 (tool-result-content
                  (tool-execute
                   resources context
                   (json-object "server" "Test Server"))))
                "the MCP resource helper lists complete resource metadata")
               (test-assert
                (search
                 "test://item/{identifier}"
                 (tool-result-content
                  (tool-execute
                   templates context
                   (json-object "server" "Test Server"))))
                "the MCP template helper lists complete template metadata")
               (test-assert
                (search
                 "resource body"
                 (tool-result-content
                  (tool-execute
                   read-resource context
                   (json-object
                    "server" "Test Server"
                    "uri" "test://resource"))))
                "the MCP resource reader preserves textual resource content")
               (test-assert
                (search
                 "summarize"
                 (tool-result-content
                  (tool-execute
                   prompts context
                   (json-object "server" "Test Server"))))
                "the MCP prompt helper lists complete prompt metadata")
               (let* ((result
                        (tool-execute
                         get-prompt context
                         (json-object
                          "server" "Test Server"
                          "name" "summarize")))
                      (blocks (tool-result-content-blocks result)))
                 (test-assert
                  (and
                   (search "Summarize this."
                           (tool-result-content result))
                   (= (length
                       (test-tool-result-images result))
                      1)
                   (some
                    (lambda (block)
                      (typep block 'image-attachment))
                    blocks))
                  "the MCP prompt resolver preserves text and image content")))
             (let ((contributions
                     (mcp-tool-registry-context-contributions registry)))
               (test-assert
                (and (= (length contributions) 1)
                     (search
                      "deterministic test fixture"
                      (context-contribution-evidence
                       (first contributions))))
                "server instructions reach the model as untrusted request context"))
             (let* ((record   (first (mcp-manager-status-records manager)))
                    (rendered (mcp-manager-render-status manager)))
               (test-assert
                (and
                 (search "Test Server" rendered)
                 (search "RUNTIME" rendered)
                 (search "READY" rendered)
                 (search "1 task-required tool unavailable" rendered)
                 (eq (getf record :source) :runtime)
                 (= (getf record :tool-count) 5)
                 (= (getf record :task-required-tool-count) 1)
                 (search
                  "task execution"
                  (getf record :task-required-tool-reason))
                 (eq (mcp-tool-registry-manager registry) manager))
                "MCP status reports task-required tools without exposing them"))
             (let* ((runtime            (first (mcp-manager-runtimes manager)))
                    (all-tools-registry (make-instance 'tool-registry)))
               (test-mcp--lease all-tools-registry manager)
               (test-assert
                (null
                 (with-lock-held ((mcp-manager-lock manager))
                   (mcp-tool-registry-refresh
                    all-tools-registry :only-dirty-p t)))
                "clean dirty-only refresh bypasses the manager-wide lock")
               (let* ((binding
                         (mcp-tool-registry-binding all-tools-registry))
                      (before-tools
                        (tool-registry-tools all-tools-registry))
                      (before-revisions
                        (copy-list
                         (mcp-registry-binding-reconciled-revisions binding)))
                      (static-tool
                        (make-instance
                         'tool
                         :namespace   "static"
                         :name        "conflict"
                         :description "Conflict with one invalid MCP replacement."
                         :parameters  (tool-object-schema (json-object) nil)))
                      (conflicting-replacement
                        (make-instance
                         'tool
                         :namespace   "static"
                         :name        "conflict"
                         :description "Invalid conflicting MCP replacement."
                         :parameters  (tool-object-schema (json-object) nil)))
                      (failure nil))
                  (tool-registry-register all-tools-registry static-tool)
                  (setf before-tools (tool-registry-tools all-tools-registry))
                  (setf failure
                        (handler-case
                            (progn
                              (mcp-tool-registry--replace-dynamic-tools
                               all-tools-registry
                               manager
                               (cons conflicting-replacement
                                     (test-mcp--tool-objects manager binding)))
                              nil)
                          (tool-error (condition)
                            condition)))
                  (test-assert
                   (and failure
                        (equal before-revisions
                               (mcp-registry-binding-reconciled-revisions binding))
                        (equal before-tools
                               (tool-registry-tools all-tools-registry)))
                   "a conflicting MCP refresh leaves tools and revisions intact")
                  (tool-registry-delete-if all-tools-registry
                                           (lambda (tool)
                                             (eq tool static-tool)))
                  (mcp-tool-registry--replace-dynamic-tools
                   all-tools-registry
                   manager
                   (test-mcp--tool-objects manager binding))
                  (test-assert
                   (equal
                    (mapcar
                     (lambda (tool)
                       (mcp-tool-name (mcp-provider-tool-raw-tool tool)))
                     (mcp-tool-registry-discovered-tools all-tools-registry))
                    '("read file" "read/file" "mutate" "error" "image"))
                   "a valid MCP retry restores the discovery set in order")
                  (mcp-tool-registry-activate-tools
                   all-tools-registry (mcp-tool-registry-discovered-tools all-tools-registry))
                  (test-assert
                   (equal
                    (mapcar
                     (lambda (tool)
                       (mcp-tool-name (mcp-provider-tool-raw-tool tool)))
                     (remove-if-not
                      (lambda (tool)
                        (and (typep tool 'mcp-provider-tool)
                             (eq (mcp-managed-tool-manager tool) manager)))
                      (tool-registry-tools all-tools-registry)))
                    '("read file" "read/file" "mutate" "error" "image"))
                   "activation registers the discovery set in discovery order")
                  (let ((local (make-instance
                                'tool
                                :namespace   "static"
                                :name        "after"
                                :description "A local tool registered after MCP discovery."
                                :parameters  (tool-object-schema (json-object) nil))))
                    (tool-registry-register all-tools-registry local)
                    (let ((before (json-encode
                                   (tool-registry-provider-schemas all-tools-registry))))
                      (mcp-tool-registry--replace-dynamic-tools
                       all-tools-registry
                       manager
                       (reverse (test-mcp--tool-objects manager binding)))
                      (test-assert
                       (string= before (json-encode
                                        (tool-registry-provider-schemas all-tools-registry)))
                       "a refresh listing the same tools in another order keeps every declaration in place"))
                    (tool-registry-delete-if all-tools-registry
                                             (lambda (tool)
                                               (eq tool local)))))
               (with-lock-held ((mcp-server-runtime-lock runtime))
                 (setf
                  (mcp-server-runtime-tools runtime)
                  (remove
                   "read file"
                   (mcp-server-runtime-tools runtime)
                   :test #'string=
                   :key  #'mcp-tool-name))
                 (incf (mcp-server-runtime-tools-revision runtime)))
               (test-mcp--publish manager)
               (mcp-tool-registry-refresh registry :only-dirty-p t)
               (mcp-tool-registry-refresh
                all-tools-registry :only-dirty-p t)
               (test-assert
                (and
                 (null
                  (test-mcp--tool-with-raw-name registry "read file"))
                 (null
                  (test-mcp--tool-with-raw-name
                   all-tools-registry "read file")))
                "every registry reconciles one shared runtime revision")
               (mcp-tool-registry-refresh all-tools-registry)
               (mcp-tool-registry-refresh registry :only-dirty-p t)
               (test-assert
                (and
                 (test-mcp--tool-with-raw-name registry "read file")
                 (test-mcp--tool-with-raw-name
                  all-tools-registry "read file"))
                "one registry discovers a change and every registry reconciles it")
               (tool-registry-close-runtime-state all-tools-registry))
             (tool-registry-close-runtime-state registry)
             (mcp-manager-pool-drain (mcp-discovery-pool (mcp-manager-discovery manager)))
             (test-assert
              (= (test-mcp-transport-close-count transport) 1)
              "a shared MCP manager closes once")
             (mcp-server-runtime-connect
              (first (mcp-manager-runtimes manager)))
             (test-assert
              (and
               (eq
                (mcp-server-runtime-state
                 (first (mcp-manager-runtimes manager)))
                :ready)
               (mcp-client-connected-p
                (mcp-server-runtime-client
                 (first (mcp-manager-runtimes manager)))))
              "a closed MCP runtime reconnects and rediscovers its tools")))
      (platform-delete-directory-tree
       *platform*
       root :validate t :if-does-not-exist ':ignore)))
  (test-mcp--generation-rediscovery)
  (let* ((configuration (test-configuration))
         (server
           (mcp-server-configuration-create
            :name      "resources-only"
            :transport '(:type :stdio :command "/bin/true")))
         (transport
           (make-instance
            'test-mcp-transport
            :handler
            (lambda (transport request)
              (declare (ignore transport))
              (if (string= (json-get request "method") "initialize")
                  (test-mcp--rpc-result
                   request
                   (json-object
                    "protocolVersion" "2025-11-25"
                    "capabilities"
                    (json-object "resources" (json-object))
                    "serverInfo"
                    (json-object
                     "name" "resources-only"
                     "version" "1")))
                  (error "Resources-only fixture received unexpected method ~S."
                         (json-get request "method"))))))
         (runtime
           (make-instance
            'mcp-server-runtime
            :configuration       server
            :registration-source ':runtime
            :provider-namespace  "mcp__resources_only"
            :client
            (make-mcp-client transport :name "autolith-test"))))
    (unwind-protect
         (progn
           (mcp-server-runtime-connect runtime)
           (test-assert
            (and (eq (mcp-server-runtime-state runtime) :ready)
                 (null (mcp-server-runtime-tools runtime))
                 (not
                  (find "tools/list"
                        (test-mcp-transport-requests transport)
                        :test #'string=
                        :key
                        (lambda (request)
                          (json-get request "method")))))
            "a resources-only MCP server connects without tools/list"))
      (ignore-errors (mcp-server-runtime-close runtime))
      (platform-delete-directory-tree
       *platform*
       (test-configuration-root configuration)
       :validate          t
       :if-does-not-exist ':ignore)))
  (let* ((configuration     (test-configuration))
         (root              (test-configuration-root configuration))
         (missing-directory
           (namestring
            (merge-pathnames "missing-mcp-directory/" root)))
         (registry-snapshot (mcp--registry-snapshot)))
    (unwind-protect
         (progn
           (mcp--registry-restore nil)
           (register-mcp-server
            `(:name "optional-missing"
              :transport
              (:type      :stdio
               :command   "/bin/true"
               :directory ,missing-directory)
              :required-p nil)
            :source ':runtime)
           (let* ((registry (application--create-tool-registry configuration (mcp-manager-pool-create)))
                  (manager  (mcp-tool-registry-manager registry)))
             (unwind-protect
                  (let ((record
                          (progn
                            (mcp-tool-registry-refresh registry)
                            (first (mcp-manager-status-records manager))))
                        (rendered
                          (string-downcase
                           (mcp-manager-render-status manager))))
                    (test-assert
                     (and
                      (eq (getf record :state) :failed)
                      (non-empty-string-p (getf record :failure))
                      (search "optional-missing" rendered)
                      (search "failed" rendered))
                     "the status of an optional server contains the failure of a missing directory"))
               (tool-registry-close-runtime-state registry)))
           (mcp--registry-restore nil)
           (register-mcp-server
            `(:name "required-missing"
              :transport
              (:type      :stdio
               :command   "/bin/true"
               :directory ,missing-directory)
              :required-p t)
            :source ':runtime)
           (test-assert
            (handler-case
                (progn
                  (application--create-tool-registry configuration (mcp-manager-pool-create))
                  nil)
              (mcp-server-startup-error (condition)
                (and
                 (mcp-server-startup-error-required-p condition)
                 (string=
                  (mcp-server-startup-error-server-name condition)
                  "required-missing"))))
            "a required missing MCP directory prevents startup"))
      (mcp--registry-restore registry-snapshot)
      (platform-delete-directory-tree
       *platform*
       root
       :validate          t
       :if-does-not-exist ':ignore)))
  nil)

(-> test-mcp-readable-presentation () null)
(defun test-mcp-readable-presentation ()
  "Exercise readable MCP identity at the transcript boundary without altering dispatch."
  (with-test-configuration (configuration)
    (multiple-value-bind (manager transport) (test-mcp--manager configuration)
      (declare (ignore transport))
      (unwind-protect
           (let* ((registry    (let ((registry (make-instance 'tool-registry)))
                                 (test-mcp--lease registry manager)
                                 registry))
                  (tool        (test-mcp--tool-with-raw-name registry "read/file"))
                  (application (application-tests--presenter :columns 120))
                  (call        (json-object "type" "function_call"
                                            "namespace" (tool-namespace tool)
                                            "name" (tool-name tool)
                                            "call_id" "readable-mcp"
                                            "arguments" "{}"))
                  (wire-json   (json-encode call)))
             (setf (application-tool-registry application) registry)
             (dolist (entry
                      (list
                       (conversation-record-entry
                        application
                        (list :tool-call :name (tool-canonical-name tool) :arguments (json-object)))
                       (conversation-record-entry
                        application
                        (list :tool-result :tool (tool-canonical-name tool)
                              :status ':error :output "unavailable"))))
               (let ((text (terminal--spans-text entry)))
                 (test-assert (search "Test Server.read/file" text)
                             "MCP calls and failures show the exact readable identity")
                 (test-assert (not (search (tool-canonical-name tool) text))
                              "MCP wire identifiers do not enter the displayed entry")))
             (let ((text
                     (terminal--spans-text
                      (application-tests--client-entry
                       application
                       (list :provider-item :seq 1
                             :wire-json     (json-encode
                                             (json-object
                                              "type" "tool_search_output"
                                              "tools" (vector (json-object "type" "namespace"
                                                                           "name" (tool-namespace tool))))))))))
               (test-assert (search "Test Server" text)
                            "schema discovery displays the configured MCP server")
               (test-assert (not (search (tool-namespace tool) text))
                            "schema discovery omits the encoded MCP namespace"))
             (test-assert (string= wire-json (json-encode call))
                          "display conversion does not mutate the provider call")
             (test-assert (eq tool (application--find-tool
                                    application (tool-canonical-name tool)))
                          "provider dispatch resolves the encoded identity"))
        (mcp-manager-close manager))))
  nil)

(-> test-mcp-answer-presentation () null)
(defun test-mcp-answer-presentation ()
  "Test compact answers and structured multi-section results across durable replay."
  (with-test-configuration (configuration)
    (multiple-value-bind (manager transport) (test-mcp--manager configuration)
      (declare (ignore transport))
      (unwind-protect
           (let* ((registry     (make-instance 'tool-registry))
                  (conversation (conversation-create configuration))
                  (context      (test-mcp--context configuration conversation registry))
                  (application  (application-tests--presenter :columns 120)))
             (test-mcp--lease registry manager)
             (setf (application-tool-registry application) registry)
             (dolist (raw-name '("read file" "read/file" "mutate"))
               (let* ((tool   (test-mcp--tool-with-raw-name registry raw-name))
                      (record (list :tool-result :tool (tool-canonical-name tool)
                                    :status ':ok :output "answer")))
                 (test-assert (null (conversation-record-entry application record))
                             "successful MCP answers collapse")
                 (setf (getf (rest record) :status) ':error)
                 (test-assert (conversation-record-entry application record)
                             "MCP failures remain visible")))
             (let* ((tool (test-mcp--tool-with-raw-name registry "read/file"))
                    (result
                      (mcp-tools--call-result
                       tool context
                       (make-instance
                        'mcp-call-result
                        :content            (list (json-object "type" "text" "text"
                                                               "{\"btc_price_usd\":82225.0}")
                                                  (json-object "type" "text" "text"
                                                               "{\"exchange\":\"test-market\"}"))
                        :structured-content (json-object "updated_at" "2026-10-16")
                        :error-p nil :raw (json-object)))))
               (conversation-append-tool-result
                conversation "mcp-answer" :tool-name (tool-canonical-name tool)
                :output                              (tool-result-content result)
                :details (tool-result-details result) :success-p nil)
               (let* ((record (first (conversation-records-newest conversation 1)))
                      (entry  (conversation-record-entry application record))
                      (text   (terminal--spans-text entry)))
                 (test-assert (and (search "{\"btc_price_usd\":82225.0}" text)
                                   (search "{\"exchange\":\"test-market\"}" text))
                              "MCP text sections that look like JSON are literal")
                 (test-assert (and (search "updated_at" text) (search "2026-10-16" text)
                                   (not (search "{\"updated_at\"" text)))
                              "only the native structured section uses field layout")
                 (let ((*application-tool-output-lines* 1))
                   (test-assert
                    (= (length (application--mcp-content-rows application record)) 2)
                    "MCP content sections share one bounded preview plus an omission row")))))
        (mcp-manager-close manager))))
  nil)

(-> test-mcp-malformed-presentation-metadata () null)
(defun test-mcp-malformed-presentation-metadata ()
  "Fall back to readable output when replayed MCP section metadata is invalid."
  (let ((application (application-tests--presenter :columns 80)))
    (dolist (details
              '((:mcp-content :sections ((:text -1 1)))
                (:mcp-content :sections ((:text 3 2)))
                (:mcp-content :sections ((:text 0 500)))
                (:mcp-content :sections ((:text "0" 3)))
                (:mcp-content :sections ((:text 0)))
                (:mcp-content :sections ((:unknown 0 3)))
                (:mcp-content :sections (:text 0 3))
                (:mcp-content :sections . 1)))
      (let* ((record (list :tool-result :tool "unavailable.operation"
                            :status ':error :output "{\"answer\":42}"
                           :details     details))
             (entry  (conversation-record-entry application record)))
        (test-assert (and entry
                          (search "answer" (terminal--spans-text entry))
                          (search "42" (terminal--spans-text entry)))
                     "malformed section metadata cannot prevent transcript replay"))))
  nil)

(-> test-mcp-durable-labels () null)
(defun test-mcp-durable-labels ()
  "Replay an executed MCP round without its registry or live server."
  (with-test-configuration (configuration)
    (multiple-value-bind (manager transport) (test-mcp--manager configuration)
      (declare (ignore transport))
      (unwind-protect
           (let* ((registry     (make-instance 'tool-registry))
                  (conversation (conversation-create configuration))
                  (application  (application-tests--presenter :columns 160)))
             (test-mcp--lease registry manager)
             (let* ((tool      (test-mcp--tool-with-raw-name registry "read file"))
                    (label     (tool-display-name tool))
                    (call      (json-object "type" "function_call"
                                            "call_id" "durable-label"
                                            "namespace" (tool-namespace tool)
                                            "name" (tool-name tool)
                                            "arguments" "{}"))
                    (wire-json (json-encode call))
                    (provider  (make-instance
                                'scripted-provider
                                :results (list (agent-test-result "labels-1" (list call))
                                               (agent-test-result "labels-2"
                                                                  (list (agent-test-message "done"))))))
                    (agent     (agent-create :configuration configuration
                                             :provider      provider
                                             :conversation  conversation
                                             :tool-registry registry :worker ':unused)))
               (agent-run-user-turn agent "read the scripted file"
                                    :tool-restriction-p t
                                    :tool-allowlist     (list (tool-canonical-name tool)))
               (mcp-manager-close manager)
               (setf (application-tool-registry application) (make-instance 'tool-registry))
               (let* ((loaded        (conversation-load (conversation-pathname conversation)))
                      (records       (let ((records nil))
                                       (conversation--map-storage-records (conversation-pathname loaded)
                                                                          (lambda (record) (push record records)))
                                       (nreverse records)))
                      (call-record   (find-if
                                      (lambda (record)
                                        (and (eq (first record) ':provider-item)
                                             (equal (getf (rest record) :wire-json) wire-json)))
                                      records))
                      (result-record (find ':tool-result records :key #'first)))
                 (test-assert (and call-record result-record)
                              "the actual agent round persists a call and correlated result")
                 (dolist (record (list call-record result-record))
                   (test-assert (equal label (getf (rest record) :tool-label))
                               "readable identity survives loading the conversation"))
                 (let ((text (terminal--spans-text (application-tests--client-entry application call-record))))
                   (test-assert (search label text) "unregistered tool calls use the saved label")
                   (test-assert (not (search (tool-canonical-name tool) text))
                                "encoded identity is absent from replay presentation"))
                 (test-assert (null (conversation-record-entry application result-record))
                              "unregistered successful MCP results are hidden")
                 (test-assert (string= wire-json (getf (rest call-record) :wire-json))
                              "the persisted provider call retains its exact identity")
                 (test-assert (equal (tool-canonical-name tool) (getf (rest result-record) :tool))
                              "result correlation retains the dispatch identity")
                 (test-assert (every (lambda (item) (not (nth-value 1 (gethash "tool-label" item))))
                                     (conversation-input-items loaded))
                              "presentation sidecars are excluded from provider input")
                 (let* ((handoff (copy-tree result-record))
                        (job     (list :id "saved-label-job" :state ':running)))
                   (setf (getf (rest handoff) :details)
                         (list :tool-execution :job job :handed-off-p t :handoff-reason ':grace-expired))
                   (test-assert (search label (terminal--spans-text
                                               (conversation-record-entry application handoff)))
                                "handoff headers use the saved tool label")))))
        (mcp-manager-close manager))))
  nil)

(-> test-mcp--stable-tool-declarations
    (configuration conversation tool-registry &key (:transport test-mcp-transport)) null)
(defun test-mcp--stable-tool-declarations (configuration conversation registry &key transport)
  "Test that MCP discovery does not change encoded declarations or grant undeclared calls."
  (let* ((manager
           (mcp-tool-registry-manager registry))
         (catalog
           (mcp-tool-registry-discovered-tools registry))
         (read-tool
           (find "read file" catalog
                 :test #'string=
                 :key  (lambda (tool) (mcp-tool-name (mcp-provider-tool-raw-tool tool)))))
         (mutate
           (find "mutate" catalog
                 :test #'string=
                 :key  (lambda (tool) (mcp-tool-name (mcp-provider-tool-raw-tool tool)))))
         (native-config
           (configuration-copy configuration :model "gpt-5.6-terra"))
         (fallback-config
           (let ((copy (configuration-copy configuration)))
             (setf (config :model-provider copy) "anthropic"
                   (config :model copy)          "claude-haiku-4-5-20251001")
             copy))
         (native
           (agent-create :configuration native-config :provider (provider-create native-config)
                         :conversation conversation :tool-registry registry :worker ':unused))
         (fallback
           (agent-create :configuration fallback-config :provider (anthropic-provider-create fallback-config)
                         :conversation conversation :tool-registry registry :worker ':unused))
         (approval)
         (observer
           (callback-agent-observer-create
            :tool-authorization-callback
            (lambda (tool arguments)
              (setf approval (list tool (json-get arguments "value")
                                   (tool-context-call-id *tool-authorization-context*)))
              ':deny)))
         (*provider-tool-choice*     ':auto)
         (*mcp-activated-tool-limit* 1))
    (labels ((request (agent)
               (provider-request-object (agent-provider agent) conversation
                                        (agent--tool-namespaces agent :tools-p t)))

             (headers ()
               (mapcar (lambda (agent) (json-encode (json-get (request agent) "tools")))
                       (list native fallback)))

             (call (namespace name arguments)
               (json-object "type" "function_call" "call_id" "mcp-facade-1"
                            "namespace" namespace "name" name "arguments" (json-encode arguments)))

             (answer-native (id query)
               (let ((search (json-object "type" "tool_search_call" "call_id" id "execution" "client"
                                          "status" "completed" "arguments" (json-object "query" query))))
                 (agent--append-provider-item native search :request-number 1)
                 (agent--answer-tool-searches native (agent-test-result "mcp-search" (list search))
                                              (agent--tool-namespaces native :tools-p t)
                                              :mcp-candidates catalog :request-number 1)))

             (invoke (agent mode call &key targets)
               (let* ((plans   (agent--tool-call-plans agent (list call) :mcp-mode mode :mcp-targets targets))
                      (outcome (agent--execute-tool-plan agent (first plans) :observer observer)))
                 (when-let ((condition (getf outcome :condition))) (error condition))
                 (getf outcome :result)))

             (tool-call-count ()
               (count "tools/call" (test-mcp-transport-requests transport)
                      :test #'equal :key (lambda (request) (json-get request "method"))))

             (facade (arguments &optional (name (tool-canonical-name read-tool)))
               (call "mcp" "call" (json-object "name" name "arguments" arguments))))
      (mcp-tool-registry--replace-dynamic-tools registry manager nil)
      (let ((initial (headers)))
        (let ((tools (json-get (request fallback) "tools")))
          (test-assert (every (lambda (name)
                                (find (provider-wire-tool-name (agent-provider fallback) "mcp" name)
                                      tools :test #'equal :key (lambda (tool) (json-get tool "name"))))
                              '("search" "call"))
                       "the fallback declares both helpers before discovery"))
        (mcp-tool-registry--replace-dynamic-tools registry manager catalog)
        (test-assert (equal initial (headers)) "first discovery does not redeclare provider tools")
        (let ((plans (agent--tool-call-plans
                      native (mapcar (lambda (tool) (call (tool-namespace tool) (tool-name tool) (json-object)))
                                     catalog)
                      :mcp-mode ':native)))
          (answer-native "mcp-search-1" (tool-namespace read-tool))
          (let* ((output  (find-if (lambda (item)
                                    (and (equal "tool_search_output" (json-get item "type"))
                                         (equal "mcp-search-1" (json-get item "call_id"))))
                                  (json-get (request native) "input")))
                 (pairs   (when output
                            (loop for namespace across (json-get output "tools")
                                  for name = (json-get namespace "name")
                                  when (uiop:string-prefix-p "mcp__" name)
                                    append (loop for tool across (json-get namespace "tools")
                                                 collect (list name (json-get tool "name"))))))
                 (targets (agent--mcp-request-targets native ':native))
                 (plan    (when-let ((target (first targets)))
                            (find (tool-name target) plans
                                  :test #'equal
                                  :key  (lambda (plan) (json-get (getf plan :call) "name"))))))
            (test-assert (and output (= 1 (length targets))
                              (equal pairs (mapcar (lambda (tool) (list (tool-namespace tool) (tool-name tool)))
                                                   targets)))
                         "the correlated native output replays exactly the admitted external tools")
            (test-assert (and plan (tool-result-denied-p (getf (agent--execute-tool-plan native plan :observer observer) :result)))
                         "a guessed call does not inherit authority from a search in its response")))
        (answer-native "mcp-search-2" "deterministic")
        (let* ((targets (agent--mcp-request-targets native ':native))
               (direct  (call (tool-namespace read-tool) (tool-name read-tool) (json-object "value" "native")))
               (result  (invoke native ':native direct :targets targets)))
          (test-assert (and (tool-result-success-p result)
                            (typep result 'mcp-content-result)
                            (equal '(:mcp-object ("answer" 42)) (mcp-content-result-structured-content result)))
                       "the next native request can execute the tool selected in the replayed expansion"))
        (let* ((search-result (invoke fallback ':fallback (call "mcp" "search" (json-object "query" "deterministic"))))
               (targets       (agent--mcp-request-targets fallback ':fallback)))
          (test-assert (and (tool-result-success-p search-result) (member read-tool targets)
                            (search (json-encode (tool-parameters read-tool)) (tool-result-content search-result)))
                       "the fallback reports the selected tool's complete parameter schema")
          (let* ((before (tool-call-count))
                 (result (invoke fallback ':fallback (facade "{\"unexpected\":42}") :targets targets)))
            (test-assert (and (not (tool-result-success-p result))
                              (eq (tool-result-error-code result) ':unknown-arguments)
                              (= before (tool-call-count)))
                         "the fallback rejects unknown arguments without sending a tools/call"))
          (let* ((before (tool-call-count))
                 (result (invoke fallback ':fallback (facade "{\"value\":\"ok\"}") :targets targets)))
            (test-assert (and (tool-result-success-p result) (typep result 'mcp-content-result)
                              (equal '(:mcp-object ("answer" 42)) (mcp-content-result-structured-content result))
                              (= (1+ before) (tool-call-count)))
                         "a valid fallback call sends once and returns the structured reply"))
          (test-assert (and (tool-result-denied-p (invoke fallback ':fallback (facade "{}" "read file") :targets targets))
                            (tool-result-denied-p (invoke fallback ':restricted (facade "{}") :targets targets)))
                       "an alias or restricted facade call cannot delegate")
          (let* ((parameters (tool-parameters read-tool))
                 (original   (json-get parameters "description")))
            (unwind-protect
                 (progn
                   (setf (gethash "description" parameters) (make-string 8500 :initial-element #\x))
                   (let* ((result   (invoke fallback ':fallback (call "mcp" "search" (json-object "query" "deterministic"))))
                          (output   (tool-result-content result))
                          (position (search "context:" output)))
                     (test-assert (and (tool-result-success-p result) position)
                                  "an oversized schema is returned via a context URI")
                     (when position
                       (multiple-value-bind (object content)
                           (rlm-context-object-find fallback-config (subseq output (+ position (length "context:"))))
                         (test-assert (and object (search (json-encode parameters) content))
                                      "the stored result contains the complete parameter schema")))))
              (if original
                  (setf (gethash "description" parameters) original)
                  (remhash "description" parameters))))
          (let* ((allowlist (list (tool-canonical-name read-tool) "mcp.call"))
                 (permitted (agent--mcp-request-targets fallback ':restricted :tool-allowlist allowlist))
                 (direct    (call (tool-namespace read-tool) (tool-name read-tool) (json-object))))
            (test-assert (tool-result-success-p (invoke fallback ':restricted direct :targets permitted))
                         "an explicit MCP allowlist entry can call the exact active tool"))
          (invoke fallback ':fallback (call "mcp" "search" (json-object "query" "mutate")))
          (test-assert (tool-result-denied-p (invoke fallback ':fallback (facade "{}") :targets targets))
                       "eviction invalidates an earlier fallback selection")
          (let* ((permitted (agent--mcp-request-targets fallback ':fallback))
                 (result    (invoke fallback ':fallback
                                    (facade "{\"value\":\"approval\"}" (tool-canonical-name mutate))
                                    :targets permitted)))
            (test-assert (and (equal approval (list mutate "approval" "mcp-facade-1"))
                              (eq (tool-result-category result) ':failure)
                              (eq (tool-result-error-code result) ':permission-denied))
                         "facade approval uses the target, arguments, and original call ID and returns the denial code"))
          (invoke fallback ':fallback (call "mcp" "search" (json-object "query" "deterministic")))
          (mcp-tool-registry-refresh registry)
          (test-assert (tool-result-denied-p (invoke fallback ':fallback (facade "{}") :targets targets))
                       "refresh invalidates a prior selection even if its name survives")
          (test-assert (equal initial (headers)) "activation, eviction, and refresh do not redeclare provider tools")))))
  nil)

(-> test-mcp--retained-request-targets (configuration tool-registry) null)
(defun test-mcp--retained-request-targets (configuration registry)
  "Test that retained native selections preserve exact tool identities and order."
  (let* ((tools       (subseq (mcp-tool-registry-discovered-tools registry) 0 2))
         (first-tool  (first tools))
         (second-tool (second tools))
         (config      (configuration-copy configuration :model "gpt-5.6-terra")))
    (mcp-tool-registry-activate-tools registry tools)
    (dolist (tool tools)
      (mcp-tool-registry-note-selection registry tool "retained-search"))
    (dolist (scenario '(:both :namespace :name :empty :other-call))
      (let* ((conversation      (conversation-create configuration))
             (agent             (agent-create :configuration config
                                              :provider      (provider-create config)
                                              :conversation  conversation
                                              :tool-registry registry :worker ':unused))
             (identifier        (if (eq scenario ':other-call) "other-search" "retained-search"))
             (namespaces        (map 'vector #'json-object-copy
                                     (tool-registry-provider-schemas registry :tools tools)))
             (changed-namespace (json-get (aref namespaces 0) "name")))
        (when (member scenario '(:namespace :name))
          (let ((namespace (aref namespaces 0)))
            (if (eq scenario ':namespace)
                (setf (gethash "name" namespace) "mcp__other_server")
                (setf (gethash "tools" namespace)
                      (map 'vector (lambda (schema)
                                     (let ((copy (json-object-copy schema)))
                                       (setf (gethash "name" copy) "other_tool")
                                       copy))
                           (json-get namespace "tools"))))))
        (conversation-append-provider-item
         conversation (json-object "type" "tool_search_call" "call_id" identifier "execution" "client"
                                   "status" "completed" "arguments" (json-object "query" "retained")))
        (conversation-append-provider-item
         conversation (json-object "type" "tool_search_output" "call_id" identifier "status" "completed"
                                   "tools" (if (eq scenario ':empty) #() namespaces)))
        (let ((expected (if (eq scenario ':both)
                            (list second-tool first-tool)
                            (when (member scenario '(:namespace :name))
                              (remove-if (lambda (tool) (string= (tool-namespace tool) changed-namespace))
                                         (list second-tool first-tool))))))
          (test-assert (equal expected (agent--mcp-request-targets agent ':native))
                       "Native authority requires the retained call ID, namespace and tool name.")))))
  nil)

(-> test-mcp-search-activation-bounds () null)
(defun test-mcp-search-activation-bounds ()
  "Test MCP tool activation bounds, eviction order, and search failures."
  (with-test-configuration (configuration)
    (multiple-value-bind (manager transport) (test-mcp--manager configuration)
      (unwind-protect
           (let* ((registry     (make-instance 'tool-registry))
                  (conversation (conversation-create configuration))
                  (context      (test-mcp--context configuration conversation registry)))
             (labels ((active-provider-names ()
                        (loop for tool in (tool-registry-tools registry)
                              when (typep tool 'mcp-provider-tool)
                                collect (mcp-tool-name
                                         (mcp-provider-tool-raw-tool tool))))

                      (run-search (query)
                       (tool-execute
                        (find "mcp.search" (tool-registry-tools registry)
                              :test #'string= :key #'tool-canonical-name)
                        context (json-object "query" query))))
               (test-mcp--lease registry manager)
               (let ((discovered (mcp-tool-registry-discovered-tools registry)))
                 (test-assert (plusp (length discovered))
                              "the binding holds discovered provider tools")
                 (test-assert (null (active-provider-names))
                              "discovery activates no provider tool before a search")
                 (let ((*mcp-activated-tool-limit*                  2)
                       (*mcp-activated-tool-schema-character-limit* most-positive-fixnum))
                   (mcp-tool-registry-activate-tools registry discovered)
                   (test-assert
                    (equal (active-provider-names)
                           (mapcar (lambda (tool)
                                     (mcp-tool-name (mcp-provider-tool-raw-tool tool)))
                                   (last discovered
                                         (min 2 (length discovered)))))
                    "activation keeps the newest tools and evicts the oldest"))
                 (let ((*mcp-activated-tool-limit*                  1)
                       (*mcp-activated-tool-schema-character-limit* most-positive-fixnum))
                   (let ((result (run-search "read")))
                     (test-assert
                      (and (tool-result-success-p result)
                           (= 1 (length (active-provider-names)))
                           (search "activated 1 of" (tool-result-content result)))
                      "search activates within the tool bound and reports the rest"))))
               (let ((*mcp-activated-tool-schema-character-limit* 1))
                   (let ((result (run-search "read")))
                    (test-assert
                     (and (not (tool-result-success-p result))
                          (search "none fits the activation bound"
                                  (tool-result-content result)))
                     "search fails when no match fits the schema bound")))
               (let ((result (run-search "absent-tool-query")))
                 (test-assert
                  (and (not (tool-result-success-p result))
                       (search "No discovered MCP tool matches" (tool-result-content result)))
                  "search reports a query with no matches"))
               (test-mcp--stable-tool-declarations configuration conversation registry :transport transport)
               (test-mcp--retained-request-targets configuration registry)))
        (mcp-manager-close manager))))
  nil)
