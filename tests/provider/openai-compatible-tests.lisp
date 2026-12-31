(in-package #:autolith)

(-> openai-compatible-provider-tests--save-key
    (configuration string string)
    oauth-credentials)
(defun openai-compatible-provider-tests--save-key (configuration provider-name api-key)
  "Save one test API key in CONFIGURATION's private provider-key store."
  (api-key-credential-manager-save-key
   (api-key-credential-manager-create
    :provider-name provider-name
    :pathname      (configuration-api-keys-path configuration))
   api-key))

(-> openai-compatible-provider-tests--call-with-input
    (string function)
    t)
(defun openai-compatible-provider-tests--call-with-input (content function)
  "Call FUNCTION with a descriptor-backed input stream containing CONTENT."
  (test-fixture-call-with-descriptor-input *platform* content function))

(-> test-openai-compatible-provider-environment-key () null)
(defun test-openai-compatible-provider-environment-key ()
  "Prefer an environment API key while retaining the private-store fallback."
  (with-test-configuration (configuration)
    (let ((registry-snapshot (provider--registry-snapshot))
          (provider-name     "environment-key-test")
          (model             "environment-key/model")
          (variable          "AUTOLITH_TEST_CUSTOM_PROVIDER_KEY"))
      (unwind-protect
           (progn
             (openai-compatible-provider-tests--save-key
              configuration provider-name "stored-secret")
             (register-openai-compatible-provider
              :name                         provider-name
              :endpoint                     "https://provider.invalid/v1/chat/completions"
              :models-endpoint              "https://provider.invalid/v1/models"
              :models                       (list model)
              :api-key-environment-variable variable)
             (with-test-environment ((variable "environment-secret"))
               (let ((provider
                       (openai-compatible-provider-create
                        configuration
                        :name                         provider-name
                        :family                       ':fixture
                        :api-key-environment-variable variable)))
                 (with-credentials (credentials (provider-credential-manager provider))
                   (test-assert
                    (string= (oauth-credentials-access-token credentials)
                             "environment-secret")
                    "an environment API key takes precedence over a stored key")))
               (let ((observed-headers nil))
                 (test-call-with-function-replacements
                  (list
                   (list 'dexador:get
                         (lambda (url &rest arguments)
                           (declare (ignore url))
                           (setf observed-headers (getf arguments :headers))
                           (values "{\"data\":[{\"id\":\"environment-key/discovered\"}]}"
                                   200 nil nil))))
                  (lambda ()
                    (test-assert
                     (null (provider-refresh-models
                            configuration :provider-name provider-name))
                     "environment-key discovery succeeds")
                    (test-assert
                     (equal (rest (assoc "Authorization" observed-headers
                                         :test #'string=))
                            "Bearer environment-secret")
                     "model discovery uses the environment API key")))))
             (with-test-environment ((variable nil))
               (let ((provider
                       (openai-compatible-provider-create
                        configuration
                        :name                         provider-name
                        :family                       ':fixture
                        :api-key-environment-variable variable)))
                 (with-credentials (credentials (provider-credential-manager provider))
                   (test-assert
                    (string= (oauth-credentials-access-token credentials)
                             "stored-secret")
                    "the private store remains the fallback when the environment is unset"))))
             (test-assert
              (handler-case
                  (progn
                    (register-openai-compatible-provider
                     :name                         "invalid-environment-key-test"
                     :endpoint                     "https://provider.invalid/v1/chat/completions"
                     :models                       '("invalid-environment-key/model")
                     :api-key-environment-variable "")
                    nil)
                (configuration-error ()
                  t))
              "an empty API-key environment variable is rejected"))
        (provider--registry-restore registry-snapshot))))
  nil)

(-> test-openai-compatible-provider-tool-schemas () null)
(defun test-openai-compatible-provider-tool-schemas ()
  "Project built-in tools at the request boundary without relaxing local validation."
  (with-test-configuration (configuration)
    (let* ((provider     (openai-compatible-provider-create
                          configuration :name "chat-schema-fixture" :family ':fixture))
           (registry     (make-default-tool-registry :configuration configuration))
           (conversation (conversation-create configuration))
           (search-tool  (tool-registry-find registry "search" "content"))
           (canonical    (json-encode (tool-parameters search-tool)))
           (context      (make-instance 'tool-context
                                        :configuration configuration
                                        :conversation  conversation
                                        :registry      registry
                                        :worker        nil))
           (request
             (json-decode
              (json-encode
               (provider-request-object
                provider conversation (tool-registry-provider-schemas registry :tools (list search-tool))))))
           (tools        (json-get request "tools"))
           (search-function
             (find "content" tools
                   :key  (lambda (tool) (json-get (json-get tool "function") "name"))
                   :test #'string=)))
      (test-assert
       (and (plusp (length tools))
            (every (lambda (tool)
                     (let ((schema (json-get (json-get tool "function") "parameters")))
                       (and (json-string= (json-get schema "type") "object")
                            (notany (lambda (keyword) (nth-value 1 (gethash keyword schema)))
                                    '("oneOf" "anyOf" "allOf" "enum" "const" "not")))))
                   tools))
       "the search function has an OpenAI-compatible root schema")
      (test-assert
       (let ((properties (json-get (json-get (json-get search-function "function") "parameters")
                                   "properties")))
         (and (json-string= (json-get (json-get properties "query") "type") "string")
              (json-string= (json-get (json-get properties "patterns") "type") "array")))
       "the actual encoded search function declares its original argument fields")
      (test-assert
       (and (gethash "oneOf" (tool-parameters search-tool))
            (string= canonical (json-encode (tool-parameters search-tool))))
       "wire projection does not mutate the canonical exclusive search schema")
      (let ((worker-calls 0))
        (test-call-with-function-replacements
         (list (list 'search-worker-request
                     (lambda (worker config &key operation arguments)
                       (declare (ignore worker config operation arguments))
                       (incf worker-calls)
                       "Fixture search matches.")))
         (lambda ()
           (dolist (arguments '("{}" "{\"query\":\"needle\",\"patterns\":[\"needle\"]}"))
             (let ((result (tool-registry-execute-call
                            registry
                            (json-object "namespace" "search" "name" "content" "arguments" arguments)
                            context)))
               (test-assert (not (tool-result-success-p result))
                            "local dispatch rejects both or neither search input after projection")))
           (test-assert (zerop worker-calls) "invalid inputs never reach the search worker")
           (dolist (arguments '("{\"query\":\"needle\"}" "{\"patterns\":[\"needle\"]}"))
             (test-assert
              (tool-result-success-p
               (tool-registry-execute-call
                registry
                (json-object "namespace" "search" "name" "content" "arguments" arguments)
                context))
              "each exclusive search input dispatches successfully after projection"))
           (test-assert (= worker-calls 2) "only valid inputs reach the search worker"))))))
  nil)

(-> test-openai-compatible-provider-bootstrap () null)
(defun test-openai-compatible-provider-bootstrap ()
  "Test deferred startup validation for user-defined model metadata."
  (let* ((registry-snapshot      (provider--registry-snapshot))
         (configuration          (test-configuration))
         (root                   (test-configuration-root configuration))
         (model                  "bootstrap/chat-model")
         (old-environment-model  (uiop:getenv "AUTOLITH_MODEL"))
         (old-environment-effort (uiop:getenv "AUTOLITH_REASONING_EFFORT")))
    (unwind-protect
         (progn
           (preferences-store configuration :model model)
           (preferences-store configuration :reasoning-effort "minimal")
           (register-openai-compatible-provider
            :name     "bootstrap-openai"
            :endpoint "https://provider.invalid/v1/chat/completions"
            :models
            '((:name              "bootstrap/chat-model"
               :reasoning-efforts ("minimal")))
            :source   ':runtime)
           (let ((selected (preferences-tests--create configuration)))
             (test-assert
              (and (string= (config :model selected) model)
                   (string= (config :reasoning-effort selected) "minimal"))
              "registered model metadata completes deferred preference selection"))
           (let ((conversation
                   (conversation-create
                    (configuration-copy configuration :model model)
                    :identifier "bootstrap-unserved-model")))
             (unregister-provider "bootstrap-openai" :source ':runtime)
             (let ((selected (preferences-tests--create configuration)))
               (test-assert
                (and (null (config :model selected))
                     (string= (config :reasoning-effort selected)
                              (config :reasoning-effort configuration)))
                "a saved model no registered provider serves is dropped"))
             (let ((restored
                     (application--configuration-for-conversation
                      configuration
                      conversation)))
               (test-assert
                (and (string= (config :model restored)
                              (config :model configuration))
                     (member (config :reasoning-effort restored)
                             (configuration--reasoning-efforts-for
                              (config :model configuration))
                             :test #'string=))
                "an unserved conversation model falls back to the active model"))
             (setf (conversation-model conversation) nil
                   (conversation-reasoning-effort conversation) nil)
             (let ((restored
                     (application--configuration-for-conversation
                      configuration
                      conversation)))
               (test-assert
                (and (string= (config :model restored)
                              (config :model configuration))
                     (string= (config :reasoning-effort restored)
                              (config :reasoning-effort configuration)))
                "a conversation without a recorded selection keeps the active choices")))
           (platform-setenv "AUTOLITH_MODEL" model)
           (platform-setenv "AUTOLITH_REASONING_EFFORT" "minimal")
           (let ((selected (configuration-create
                            :defer-provider-validation-p t)))
             (test-assert
              (and (string= (config :model selected) model)
                   (string= (config :reasoning-effort selected) "minimal"))
              "startup defers environment effort validation for init-defined models")))
      (if old-environment-model
          (platform-setenv "AUTOLITH_MODEL" old-environment-model)
          (platform-unsetenv "AUTOLITH_MODEL"))
      (if old-environment-effort
          (platform-setenv "AUTOLITH_REASONING_EFFORT" old-environment-effort)
          (platform-unsetenv "AUTOLITH_REASONING_EFFORT"))
      (provider--registry-restore registry-snapshot)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-openai-compatible-provider-deferred-main-validation () null)
(defun test-openai-compatible-provider-deferred-main-validation ()
  "Test that session startup and the status command defer provider validation."
  (let ((model                  "main-bootstrap/model")
        (old-environment-model  (uiop:getenv "AUTOLITH_MODEL"))
        (old-environment-effort (uiop:getenv "AUTOLITH_REASONING_EFFORT")))
    (unwind-protect
         (progn
           (platform-setenv "AUTOLITH_MODEL" model)
           (platform-setenv "AUTOLITH_REASONING_EFFORT" "minimal")
           (let ((observed-configuration nil)
                 (*active-application*   nil))
             (test-call-with-function-replacements
              (list
               (list 'world-startup-selection
                     (lambda (configuration arguments)
                       (declare (ignore configuration arguments))
                       nil))
               (list 'main--interactive-input-p (constantly t))
               (list 'main--run-world-client
                     (lambda (configuration &rest arguments)
                       (declare (ignore arguments))
                       (setf observed-configuration configuration))))
              (lambda ()
                (main-dispatch nil)))
             (test-assert
              (and observed-configuration
                   (string= (config :model observed-configuration) model)
                   (string= (config :reasoning-effort
                             observed-configuration)
                            "minimal"))
              "main startup defers custom provider validation until user init"))
           (let ((observed-configuration nil))
             (test-call-with-function-replacements
              (list
                (list 'world-startup-connect
                      (lambda (configuration &key start-p permission-mode immutable-p capabilities)
                        (declare (ignore start-p permission-mode immutable-p capabilities))
                        (setf observed-configuration configuration)
                        nil)))
              (lambda ()
                (main-dispatch '("status"))))
             (test-assert
              (and observed-configuration
                   (string= (config :model observed-configuration) model)
                   (string= (config :reasoning-effort
                             observed-configuration)
                            "minimal"))
              "The status command defers validation of custom providers.")))
      (if old-environment-model
          (platform-setenv "AUTOLITH_MODEL" old-environment-model)
          (platform-unsetenv "AUTOLITH_MODEL"))
      (if old-environment-effort
          (platform-setenv "AUTOLITH_REASONING_EFFORT"
                          old-environment-effort)
          (platform-unsetenv "AUTOLITH_REASONING_EFFORT"))))
  nil)

(-> test-openai-compatible-provider-bare-auth-selection () null)
(defun test-openai-compatible-provider-bare-auth-selection ()
  "Test bare authentication selects the persisted registered provider."
  (let* ((registry-snapshot      (provider--registry-snapshot))
         (configuration          (test-configuration))
         (root                   (test-configuration-root configuration))
         (model                  "bare-auth/model")
         (old-environment-model  (uiop:getenv "AUTOLITH_MODEL"))
         (old-environment-effort (uiop:getenv "AUTOLITH_REASONING_EFFORT")))
    (unwind-protect
         (progn
           (platform-unsetenv "AUTOLITH_MODEL")
           (platform-unsetenv "AUTOLITH_REASONING_EFFORT")
           (preferences-store configuration :model model)
           (preferences-store configuration :reasoning-effort "minimal")
           (let ((authentication-calls nil)
                 (create               #'configuration-create))
             (test-call-with-function-replacements
              (list
               (list 'configuration-create
                     (lambda (&rest arguments)
                       (apply create
                              :source-root       (config :source-root configuration)
                              :working-directory (config :working-directory configuration)
                              :config-root       (config :config-root configuration)
                              :data-root         (config :data-root configuration)
                              :state-root        (config :state-root configuration)
                              :cache-root        (config :cache-root configuration)
                              :codex-auth-path   (config :codex-auth-path configuration)
                              arguments)))
               (list 'world-startup-selection
                     (lambda (configuration arguments)
                       (declare (ignore configuration arguments))
                       nil))
               (list 'user-init-load
                     (lambda (configuration &key layers)
                       (declare (ignore configuration layers))
                       (register-openai-compatible-provider
                        :name     "bare-auth"
                        :endpoint "https://provider.invalid/v1/chat/completions"
                        :models
                        '((:name              "bare-auth/model"
                           :reasoning-efforts ("minimal"))))
                       nil))
               (list 'main-authenticate
                     (lambda (configuration selection &optional method)
                       (push (list configuration selection method)
                             authentication-calls)
                       nil))
               (list 'main--interactive-input-p (constantly t))
               (list 'main--run-world-client
                     (lambda (configuration &rest arguments)
                       (declare (ignore configuration arguments))
                       nil)))
              (lambda ()
                (let ((*active-application* nil))
                  (main-dispatch '("auth"))
                  (main-dispatch '("auth" "chatgpt" "device")))))
             (let ((calls (nreverse authentication-calls)))
               (test-assert (= (length calls) 2)
                            "auth commands authenticate exactly once each")
               (destructuring-bind (bare explicit) calls
                 (test-assert
                  (and (typep (first bare) 'configuration)
                       (null (second bare))
                       (null (third bare))
                       (string= (config :model (first bare)) model)
                       (string= (config :reasoning-effort (first bare))
                                "minimal"))
                  "bare auth selects the persisted registered provider")
                 (test-assert
                  (and (typep (first explicit) 'configuration)
                       (string= (second explicit) "chatgpt")
                       (eq (third explicit) ':device-code))
                  "command-line auth passes its explicit provider and method")))))
      (if old-environment-model
          (platform-setenv "AUTOLITH_MODEL" old-environment-model)
          (platform-unsetenv "AUTOLITH_MODEL"))
      (if old-environment-effort
          (platform-setenv "AUTOLITH_REASONING_EFFORT"
                          old-environment-effort)
          (platform-unsetenv "AUTOLITH_REASONING_EFFORT"))
      (provider--registry-restore registry-snapshot)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-openai-compatible-provider-model-cache-boundary () null)
(defun test-openai-compatible-provider-model-cache-boundary ()
  "Test the model cache persists dynamic metadata without retired static entries."
  (let* ((registry-snapshot (provider--registry-snapshot))
         (configuration     (test-configuration))
         (root              (test-configuration-root configuration))
         (original-get      (symbol-function 'dexador:get))
         (provider-name     "cache-boundary-test")
         (endpoint          "https://provider.invalid/v1/chat/completions")
         (models-endpoint   "https://provider.invalid/v1/models"))
    (labels ((registration-models ()
               "Return the effective model identifiers for the test provider."
               (mapcar #'provider-model-name
                       (provider-registration-models
                        (provider-registration-find provider-name))))

             (register (&optional models)
               "Register the test provider with optional static MODELS."
               (register-openai-compatible-provider
                :name            provider-name
                :endpoint        endpoint
                :models-endpoint models-endpoint
                :models          models)))
      (unwind-protect
           (progn
             (register '("cache/static"))
             (openai-compatible-provider-tests--save-key
              configuration provider-name "synthetic-cache-key")
             (setf (symbol-function 'dexador:get)
                   (lambda (url &rest arguments)
                     (declare (ignore url arguments))
                     (values "{\"data\":[{\"id\":\"cache/live\"}]}"
                             200 nil nil)))
             (test-assert
              (null (provider-refresh-models
                     configuration :provider-name provider-name))
              "the cache-boundary provider refresh succeeds")
             (test-assert
              (equal (registration-models)
                     '("cache/static" "cache/live"))
              "static metadata precedes the discovered model")
             (register)
             (test-assert
              (equal (registration-models) '("cache/live"))
              "runtime re-registration does not retain removed static models")
             (unregister-provider provider-name :source ':runtime)
             (register)
             (provider-bootstrap-configuration configuration)
             (test-assert
              (equal (registration-models) '("cache/live"))
              "cache reload does not resurrect removed static models"))
        (setf (symbol-function 'dexador:get) original-get)
        (provider--registry-restore registry-snapshot)
        (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore))))
  nil)

(define-condition test-provider-model-discovery-interrupt (serious-condition)
  ()
  (:documentation "A synthetic non-error interrupt during provider model discovery."))

(-> test-openai-compatible-provider-discovery () null)
(defun test-openai-compatible-provider-discovery ()
  "Test OpenAI-compatible model discovery, failures, and interrupts."
  (let* ((registry-snapshot (provider--registry-snapshot))
         (configuration     (test-configuration))
         (root              (test-configuration-root configuration))
         (original-get      (symbol-function 'dexador:get))
         (response-body
           "{\"data\":[{\"id\":\"dynamic/model-a\",\"context_length\":128000},{\"id\":\"dynamic/model-b\",\"max_context_length\":64000}]}")
         (response-status   200)
         (response-error-p  nil)
         (observed-url      nil)
         (observed-headers  nil))
    (unwind-protect
         (progn
           (register-openai-compatible-provider
            :name            "dynamic-test"
            :endpoint        "https://provider.invalid/v1/chat/completions"
            :models-endpoint "https://provider.invalid/v1/models"
            :models
            '((:name              "dynamic/model-a"
               :description       "Preferred dynamic model"
               :context-window    456789
               :reasoning-efforts ("low"))))
           (register-openai-compatible-provider
            :name            "dynamic-only"
            :endpoint        "https://provider.invalid/v1/chat/completions"
            :models-endpoint "https://provider.invalid/v1/models")
           (openai-compatible-provider-tests--save-key
            configuration "dynamic-test" "synthetic-discovery-key")
           (openai-compatible-provider-tests--save-key
            configuration "dynamic-only" "synthetic-discovery-key")
           (setf (symbol-function 'dexador:get)
                 (lambda (url &rest arguments)
                   (setf observed-url url
                         observed-headers (getf arguments :headers))
                   (cond
                     ((eq response-error-p ':interrupt)
                      (error 'test-provider-model-discovery-interrupt))
                     (response-error-p
                      (error "Synthetic model discovery transport failure.")))
                   (values response-body response-status nil nil)))
           (let ((failures
                   (provider-refresh-models
                    configuration
                    :provider-name "dynamic-test")))
             (test-assert
              (null failures)
              "dynamic provider model discovery succeeds")
             (test-assert
              (and (string= observed-url
                            "https://provider.invalid/v1/models")
                   (search "synthetic-discovery-key"
                           (rest (assoc "Authorization"
                                        observed-headers
                                        :test #'string=))))
              "model discovery uses the request-time bearer key")
             (test-assert
              (and (member "dynamic/model-a"
                           (provider-model-identifiers)
                           :test #'string=)
                   (member "dynamic/model-b"
                           (provider-model-identifiers)
                           :test #'string=))
              "discovered model identifiers enter the registry")
             (let ((metadata   (provider-model-for "dynamic/model-a"))
                   (discovered (provider-model-for "dynamic/model-b")))
               (test-assert
                (and (= (provider-model-context-window metadata) 456789)
                     (string= (provider-model-description metadata)
                              "Preferred dynamic model")
                     (equal (provider-model-reasoning-efforts metadata)
                            '("low")))
                "static model metadata overrides discovered defaults")
               (test-assert
                (= (provider-model-context-window discovered) 64000)
                "discovered models use the catalog context window")))
           (let ((failures
                   (provider-refresh-models
                    configuration
                    :provider-name "dynamic-only")))
             (test-assert
              (null failures)
              "dynamic providers may omit static models")
             (test-assert
              (member "dynamic/model-b"
                      (provider-model-identifiers)
                      :test #'string=)
              "model discovery supplies models for an empty static declaration"))
           (setf response-body
                 "{\"data\":[{\"id\":\"dynamic/model-a\"},{\"id\":17}]}"
                 response-status 200)
           (let ((failures
                   (provider-refresh-models
                    configuration
                    :provider-name "dynamic-test")))
             (test-assert
              (and (= (length failures) 1)
                   (typep (first failures)
                          'provider-model-discovery-error))
              "invalid model-list entries fail discovery")
             (test-assert
              (and (member "dynamic/model-a"
                           (provider-model-identifiers)
                           :test #'string=)
                   (member "dynamic/model-b"
                           (provider-model-identifiers)
                           :test #'string=))
              "invalid model-list entries retain the last successful list"))
           (let ((snapshot (application--extension-registry-snapshot)))
             (setf response-body "{\"data\":[{\"id\":\"dynamic/model-c\"}]}"
                   response-status 200)
             (provider-refresh-models configuration :provider-name "dynamic-test")
             (let ((models
                     (provider-registration-models
                      (provider-registration-find "dynamic-test"))))
               (test-assert
                (and (member "dynamic/model-c"
                             (mapcar #'provider-model-name models)
                             :test #'string=)
                     (not (member "dynamic/model-b"
                                  (mapcar #'provider-model-name models)
                                  :test #'string=)))
                "successful model refresh replaces stale discovered identifiers"))
             (application--extension-registry-restore snapshot)
             (let ((models
                     (provider-registration-models
                      (provider-registration-find "dynamic-test"))))
               (test-assert
                (and (member "dynamic/model-b"
                             (mapcar #'provider-model-name models)
                             :test #'string=)
                     (not (member "dynamic/model-c"
                                  (mapcar #'provider-model-name models)
                                  :test #'string=)))
                "extension registry snapshots restore effective model lists")))
           (setf response-status 503)
           (let ((failures
                   (provider-refresh-models
                    configuration
                    :provider-name "dynamic-test")))
             (test-assert
              (and (= (length failures) 1)
                   (typep (first failures)
                          'provider-model-discovery-error))
              "model discovery reports endpoint failures without signaling")
             (test-assert
              (and (member "dynamic/model-a"
                           (provider-model-identifiers)
                           :test #'string=)
                   (member "dynamic/model-b"
                           (provider-model-identifiers)
                           :test #'string=))
              "model discovery failures retain the last successful model list")))
         (setf response-error-p t)
         (let ((failures
                 (provider-refresh-models
                  configuration
                  :provider-name "dynamic-test")))
           (test-assert
            (and (= (length failures) 1)
                 (typep (first failures)
                        'provider-model-discovery-error))
            "model discovery normalizes dependency transport failures"))
         (setf response-error-p ':interrupt)
         (test-assert
          (handler-case
              (progn
                (provider-refresh-models
                 configuration
                 :provider-name "dynamic-test")
                nil)
            (test-provider-model-discovery-interrupt ()
              t))
          "model discovery does not swallow non-error interrupts")
      (setf (symbol-function 'dexador:get) original-get)
      (provider--registry-restore registry-snapshot)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-openai-compatible-provider-registration-identity () null)
(defun test-openai-compatible-provider-registration-identity ()
  "Test reload validation distinguishes user providers from built-ins by source."
  (let* ((registry-snapshot (provider--registry-snapshot))
         (configuration     (test-configuration))
         (root              (test-configuration-root configuration)))
    (unwind-protect
         (let ((provider (provider-create configuration)))
           (flet ((register-layer (source model)
                    "Register one provider layer for source-precedence testing."
                    (let ((*extension-registration-source* source))
                      (register-openai-compatible-provider
                       :name     "layered-openai"
                       :endpoint "https://provider.invalid/v1/chat/completions"
                       :models   (list model)))))
             (register-layer ':builtin "builtin/model")
             (register-layer ':site "site/model")
             (register-layer ':user "user/model")
             (register-layer ':runtime "runtime/model")
             (dolist (case '((:runtime . "runtime/model")
                             (:user . "user/model")
                             (:site . "site/model")
                             (:builtin . "builtin/model")))
               (let ((registration
                       (provider-registration-find "layered-openai")))
                 (test-assert
                  (and
                   (eq (provider-registration-source registration)
                       (first case))
                   (member (rest case)
                           (mapcar #'provider-model-name
                                   (provider-registration-models registration))
                           :test #'string=))
                  (format nil
                          "~A provider registration is effective at its precedence layer"
                          (first case))))
               (unless (eq (first case) ':builtin)
                 (unregister-provider "layered-openai"
                                      :source (first case)))))
           (register-openai-compatible-provider
            :name     "chatgpt"
            :endpoint "https://provider.invalid/v1/chat/completions"
            :models   '((:name "gpt-5.6-sol"))
            :source   ':user)
           (test-assert
            (handler-case
                (progn
                  (application--validate-provider-registration
                   provider configuration)
                  nil)
              (configuration-error () t))
            "reload rejects a same-name user provider replaced by a built-in"))
      (provider--registry-restore registry-snapshot)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-openai-compatible-provider-authentication-bootstrap () null)
(defun test-openai-compatible-provider-authentication-bootstrap ()
  "Test named authentication refreshes dynamic models after saving an API key."
  (let* ((registry-snapshot (provider--registry-snapshot))
         (configuration     (test-configuration))
         (root              (test-configuration-root configuration)))
    (unwind-protect
         (progn
           (register-openai-compatible-provider
            :name            "bootstrap-auth"
            :endpoint        "https://provider.invalid/v1/chat/completions"
            :models-endpoint "https://provider.invalid/v1/models")
           (let* ((provider
                    (provider-authentication-provider
                     configuration "bootstrap-auth"))
                  (output (make-string-output-stream))
                  (input
                    (make-string-input-stream
                     (format nil
                             "~C[200~~bootstrap-key~C[201~~~%"
                             *terminal-escape-character*
                             *terminal-escape-character*)))
                  (message
                    (test-call-with-function-replacements
                     (list
                      (list 'dexador:get
                            (lambda (url &rest arguments)
                              (declare (ignore url arguments))
                              (values
                               (json-encode
                                (json-object
                                 "data"
                                 (json-array
                                  (json-object "id" "bootstrap-auth/live-model"))))
                               200 nil))))
                     (lambda ()
                       (let ((*standard-input*                input)
                             (*standard-output*               output)
                             (*api-key-input-file-descriptor* -1))
                         (provider-authenticate provider
                                                :stream         output
                                                :open-browser-p nil))))))
             (test-assert
              (typep provider 'openai-compatible-provider)
              "named authentication creates a discovery-only provider before a key exists")
             (test-assert
              (search "API key was saved" message)
              "discovery-only provider authentication saves the first key")
             (test-assert
              (member "bootstrap-auth/live-model"
                      (provider-model-identifiers)
                      :test #'string=)
              "authentication immediately refreshes dynamic provider models")
             (let ((credentials
                     (credential-source-load
                      (credential-manager-primary-source
                       (provider-credential-manager provider)))))
               (test-assert
                (and credentials
                     (string= (oauth-credentials-access-token credentials)
                              "bootstrap-key"))
                "bracketed paste saves the exact API key without terminal markers"))
             (let ((failure-message
                     (test-call-with-function-replacements
                      (list
                       (list 'dexador:get
                             (lambda (url &rest arguments)
                               (declare (ignore url arguments))
                               (error "synthetic discovery failure"))))
                      (lambda ()
                        (let ((*standard-input*
                                (make-string-input-stream
                                 (format nil "replacement-key~%")))
                              (*standard-output*               output)
                              (*api-key-input-file-descriptor* -1))
                          (provider-authenticate provider
                                                 :stream         output
                                                 :open-browser-p nil))))))
               (test-assert
                (and (search "API key was saved" failure-message)
                     (search "Model discovery warnings:" failure-message)
                     (search "Could not discover models for provider bootstrap-auth."
                             failure-message))
                "authentication reports model discovery failure without failing login")
               (test-assert
                (member "bootstrap-auth/live-model"
                        (provider-model-identifiers)
                        :test #'string=)
                "failed authentication refresh retains the last dynamic model list"))))
      (provider--registry-restore registry-snapshot)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> openai-compatible-provider-tests--compaction-choice
    (openai-compatible-provider conversation) null)
(defun openai-compatible-provider-tests--compaction-choice (provider conversation)
  "Test that a rejected forced checkpoint call is retried once with automatic tool selection."
  (let* ((rejection              '(400 "tool_choice: type \"tool\" and \"any\" are not supported for this model"))
         (tools                  (continuation-tool-namespaces))
         (requests               nil)
         (failures               (list rejection))
         (*provider-tool-choice* *continuation-submit-tool*))
    (flet ((post (url content &key headers)
             "Record the request and return the next rejection or a valid submission."
             (declare (ignore url headers))
             (push (json-decode (utf8-octets-to-string content)) requests)
             (when failures
               (destructuring-bind (status message) (pop failures)
                 (let ((body (json-encode (json-object "error" (json-object "message" message)))))
                   (if (= status 422)
                       (return-from post (values (make-string-input-stream body) status nil))
                       (error 'http-request-failed :status status :body body
                                                   :headers nil :uri nil :method ':post)))))
             (let* ((arguments (json-get (agent-test-checkpoint-call) "arguments"))
                    (function  (json-object "name" "submit" "arguments" arguments))
                    (call      (json-object "index" 0 "id" "checkpoint" "function" function))
                    (delta     (json-object "tool_calls" (vector call)))
                    (choice    (json-object "index" 0 "delta" delta "finish_reason" "tool_calls"))
                    (event     (json-object "id" "summary" "choices" (vector choice)))
                    (data      (format nil "~Adata: [DONE]~2%" (test-sse-event-string event))))
               (values (make-string-input-stream data) 200 nil)))

           (send (compaction-p)
             "Stream one request with the checkpoint tool."
             (provider-stream-turn provider conversation :tool-namespaces tools
                                                         :event-callback  #'identity
                                                         :compaction-p    compaction-p)))
      (test-call-with-function-replacements
       (list (list 'provider-post-event-stream #'post))
       (lambda ()
         (test-assert (agent--compaction-submission (send t) nil nil)
                      "The automatic retry returns a valid checkpoint.")
         (destructuring-bind (retry first) requests
           (test-assert (json-object-p (json-get first "tool_choice"))
                        "The first request forces the checkpoint tool.")
           (setf (gethash "tool_choice" first) "auto")
           (test-assert (equalp first retry) "Only the tool choice changes on retry."))
         (loop for (compaction-p errors) in
               (list (list t (list '(422 "Forced tool choice is unsupported.") rejection))
                     (list t '((400 "Invalid messages.")))
                     (list nil (list rejection)))
               do (setf failures errors
                        requests nil)
                  (test-assert (handler-case (progn (send compaction-p) nil)
                                 (provider-error (condition)
                                   (eql (provider-error-status condition) 400)))
                               "The caller receives the final rejection.")
                  (test-assert (= (length errors) (length requests))
                               "Only a forced compaction can retry once.")))))
    nil))

(-> test-openai-compatible-provider () null)
(defun test-openai-compatible-provider ()
  "Test registration, product projection, authentication and request policy."
  (let ((registry-snapshot (provider--registry-snapshot))
        (built-in-models   (provider-model-identifiers))
        (configuration     nil)
        (root              nil)
        (key               (make-string 12 :initial-element #\LATIN_SMALL_LETTER_K)))
    (unwind-protect
        (progn
         (register-openai-compatible-provider :name "test-openai" :description
                                              "Synthetic OpenAI-compatible endpoint"
                                              :family ':test-openai :models
                                              '((:name "test/chat-model" :description
                                                 "Synthetic chat model" :context-window
                                                 123456 :reasoning-efforts
                                                 ("none" "high")))
                                              :endpoint
                                              "https://provider.invalid/v1/chat/completions"
                                              :headers
                                              '(("X-Test-Provider" . "synthetic"))
                                              :reasoning-parameter "reasoning_effort")
         (setf configuration (test-configuration)
               root (test-configuration-root configuration))
         (openai-compatible-provider-tests--save-key configuration "test-openai" key)
         (let ((pathname (configuration-api-keys-path configuration)))
           (test-assert (probe-file pathname)
            "API keys are persisted in the private provider-key store")
           (test-assert (test-fixture-permissions-p *platform* pathname ':private-file)
            "the provider-key store is private to the user"))
         (let* ((model             "test/chat-model")
                (provider-configuration
                  (configuration-copy
                   (configuration-copy configuration :reasoning-effort "ultra")
                   :model model))
                (provider          (provider-create provider-configuration))
                (registration      (provider-registration-find "test-openai"))
                (metadata          (provider-model-for model))
                (astra-model       (provider-model-for "gpt-6-astra"))
                (model-identifiers (provider-model-identifiers))
                (model-position    (position model model-identifiers :test #'string=)))
           (test-assert
            (and model-position
                 (equal built-in-models
                        (subseq model-identifiers 0 (length built-in-models)))
                 (>= model-position (length built-in-models)))
            "registered models appear after the built-in provider models")
           (test-assert
            (and astra-model (= (provider-model-context-window astra-model) 272000)
                 (equal (provider-model-reasoning-efforts astra-model)
                        '("low" "medium" "high" "xhigh" "max" "ultra")))
            "ChatGPT exposes gpt-6-astra with current Codex metadata")
           (dolist (name '("gpt-6.2-astra" "gpt-6.2-sol"))
             (let* ((model-metadata      (provider-model-for name))
                    (model-configuration (configuration-copy configuration :model name)))
               (test-assert
                (and model-metadata
                     (= (provider-model-context-window model-metadata) 272000)
                     (equal (provider-model-reasoning-efforts model-metadata)
                            '("low" "medium" "high" "xhigh" "max" "ultra"))
                     (eq (provider-family (provider-create model-configuration)) ':codex))
                (format nil "~A is selectable with Codex subscription defaults" name))))
           (dolist (entry '(("gpt-6.1-sol" "low" "medium" "high" "xhigh" "max" "ultra")
                            ("gpt-6-sol" "low" "medium" "high" "xhigh" "max" "ultra")
                            ("gpt-6-luna" "low" "medium" "high" "xhigh" "max")))
             (let* ((name                (first entry))
                    (model-metadata      (provider-model-for name))
                    (model-configuration (configuration-copy configuration :model name)))
               (test-assert
                (and model-metadata
                     (= (provider-model-context-window model-metadata) 272000)
                     (equal (provider-model-reasoning-efforts model-metadata) (rest entry))
                     (eq (provider-family (provider-create model-configuration)) ':codex)
                     (configuration-codex-fast-mode-available-p model-configuration))
                (format nil "~A exposes Codex reasoning, context, and Fast support" name))))
           (test-assert
            (and registration
                 (string= (provider-registration-description registration)
                          "Synthetic OpenAI-compatible endpoint"))
            "provider registrations retain their display metadata")
           (test-assert
            (and metadata (= (provider-model-context-window metadata) 123456)
                 (equal (provider-model-reasoning-efforts metadata) '("none" "high")))
            "registered models retain context and reasoning metadata")
           (test-assert
            (and (equal (configuration--reasoning-efforts-for model) '("none" "high"))
                 (string= (config :reasoning-effort provider-configuration)
                          "none"))
            "model selection uses the registered reasoning efforts")
           (test-assert
            (and (typep provider 'openai-compatible-provider)
                 (typep provider 'chat-completions-provider)
                 (eq (provider-wire-protocol provider) ':chat-completions)
                 (eq (provider-family provider) ':test-openai)
                 (openai-compatible-provider-stream-usage-p provider)
                 (string= (config :provider-endpoint provider-configuration)
                          "https://provider.invalid/v1/chat/completions"))
            "registered models create the configured OpenAI-compatible provider")
           (let* ((reconfiguration
                   (configuration-copy provider-configuration :reasoning-effort "high"))
                  (reconfigured (provider-with-configuration provider reconfiguration)))
             (test-assert
              (and (eq (class-of reconfigured) (class-of provider))
                   (eq (provider-configuration reconfigured) reconfiguration)
                   (eq (model-provider-registration reconfigured)
                       (model-provider-registration provider))
                   (eq (provider-credential-manager reconfigured)
                       (provider-credential-manager provider))
                   (string= (provider-session-id reconfigured)
                            (provider-session-id provider))
                   (string= (openai-compatible-provider-display-name reconfigured)
                            "test-openai")
                   (eq (openai-compatible-provider-family reconfigured) ':test-openai)
                   (equal (openai-compatible-provider-headers reconfigured)
                          '(("X-Test-Provider" . "synthetic")))
                   (not
                    (eq (openai-compatible-provider-headers reconfigured)
                        (openai-compatible-provider-headers provider)))
                   (string=
                    (openai-compatible-provider-reasoning-parameter reconfigured)
                    "reasoning_effort")
                   (openai-compatible-provider-stream-usage-p reconfigured))
              "OpenAI-compatible reconfiguration composes session and wire initargs"))
           (let ((application
                  (make-instance 'application :configuration provider-configuration)))
             (let ((named-provider
                     (provider-authentication-provider
                      (application-configuration application) "test-openai"
                      :reasoning-summaries-p (application-reasoning-traces-p application))))
               (test-assert
                (and (typep named-provider 'openai-compatible-provider)
                     (string= (openai-compatible-provider-display-name named-provider)
                              "test-openai"))
                "Selecting a provider by name uses the named registration.")))
           (let ((registered-state (provider--registry-snapshot)))
             (unregister-provider "test-openai" :source ':runtime)
             (test-assert
              (handler-case
                  (progn
                    (application--validate-provider-registration provider provider-configuration)
                    nil)
                (configuration-error () t))
              "reload rejects a lost active custom provider instead of falling back")
             ;; Restore the rejected reload before exercising the provider's wire protocol.
             (provider--registry-restore registered-state))
           (let* ((output (make-string-output-stream))
                  (message
                   (openai-compatible-provider-tests--call-with-input
                    (format nil "~A~%" key)
                    (lambda (input)
                      (let ((*standard-input* input) (*standard-output* output))
                        (provider-authenticate provider :stream output :open-browser-p
                                               nil))))))
             (test-assert
              (and (search "API key was saved" message) (not (search key message))
                   (not (search key (get-output-stream-string output))))
              "API-key authentication replaces keys without exposing them"))
           (let ((conversation
                  (conversation-create provider-configuration :identifier
                                       "openai-compatible-request"))
                 (tools
                  (json-array
                   (json-object "type" "namespace" "name" "fs" "tools"
                                (json-array
                                 (json-object "type" "function" "name" "read"
                                              "description" "Read one file." "strict"
                                              (json-false) "parameters"
                                              (json-object "type" "object")))))))
             (conversation-append-user-message conversation "Read the file.")
             (multiple-value-bind (request delivery)
                 (provider-request-object provider conversation tools :goal-context
                                          "keep the active goal" :compaction-p nil)
               (let ((messages (json-get request "messages")))
                 (test-assert
                  (and (vectorp messages)
                       (search "Read the file" (json-encode messages)))
                  "Chat Completions requests carry projected conversation messages")
                 (test-assert
                  (let* ((system-message  (aref messages 0))
                         (context-message (aref messages (1- (length messages))))
                         (system-content  (json-get system-message "content"))
                         (context-content (json-get context-message "content")))
                    (and delivery (= (length messages) 3)
                         (string= (json-get system-message "role") "system")
                         (string= system-content
                                  (system-prompt provider-configuration))
                         (null (search "keep the active goal" system-content))
                         (null (search "Temporary context" system-content))
                         (string= (json-get context-message "role") "user")
                         (search "keep the active goal" context-content)
                         (search "Temporary context" context-content)))
                  "goal and mutable context trail cacheable conversation history")
                 (test-assert (null (json-get request "prompt_cache_key"))
                             "generic OpenAI-compatible requests omit unsupported cache fields")))
             (conversation-append-provider-item
              conversation (json-object "type" "reasoning_content" "content" "Check both files."))
             (conversation-append-provider-item
              conversation (json-object "type" "message" "role" "assistant" "content" "I will read both."))
             (dolist (id '("first" "second"))
               (conversation-append-provider-item
                conversation (json-object "type" "function_call" "call_id" id "namespace" "fs"
                                          "name" "read" "arguments" "{}")))
             (dolist (id '("first" "second"))
               (conversation-append-tool-result conversation id :tool-name "fs.read" :output id :success-p t))
             (let* ((loaded   (conversation-load (conversation-pathname conversation)))
                    (messages (json-get (provider-request-object provider loaded tools) "messages"))
                    (answer   (aref messages 2)))
               (test-assert
                (and (equal (json-get answer "reasoning_content") "Check both files.")
                     (equal (json-get answer "content") "I will read both.")
                     (equal (map 'list (lambda (call) (json-get call "id")) (json-get answer "tool_calls"))
                            '("first" "second"))
                     (equal (json-get (aref messages 3) "tool_call_id") "first")
                     (equal (json-get (aref messages 4) "tool_call_id") "second")
                     (notany #'chat-reasoning-item-p (conversation-input-items-for-family loaded ':openai)))
                "After reload, only the original provider gets the reasoning with the text and both calls")))
           (register-openai-compatible-provider :name           "test-openai-no-stream-usage"
                                                :models         '("test/no-stream-usage")
                                                :endpoint
                                                "https://provider.invalid/v1/chat/completions"
                                                :stream-usage-p nil)
           (let* ((opt-out-configuration
                   (configuration-copy configuration :model "test/no-stream-usage"))
                  (opt-out-provider (provider-create opt-out-configuration))
                  (opt-out-conversation
                   (conversation-create opt-out-configuration :identifier
                                        "openai-compatible-no-stream-usage")))
             (conversation-append-user-message opt-out-conversation "Hello.")
             (multiple-value-bind (request delivery)
                 (provider-request-object opt-out-provider opt-out-conversation #())
               (declare (ignore delivery))
               (test-assert
                (and (not (openai-compatible-provider-stream-usage-p opt-out-provider))
                     (null (json-get request "stream_options")))
                "registered providers can omit unsupported stream options")))
           (let ((conversation
                  (conversation-create provider-configuration :identifier
                                       "openai-compatible-compaction")))
             (conversation-append-user-message conversation "Compact this history.")
             (test-compaction-request provider conversation)
             (openai-compatible-provider-tests--compaction-choice provider conversation)
             (multiple-value-bind (request delivery)
                 (provider-request-object provider conversation #() :compaction-p t)
               (let* ((messages       (json-get request "messages"))
                      (system-message (aref messages 0)))
                 (test-assert
                  (and (null delivery)
                       (string= (json-get system-message "role") "system")
                       (not (search *compaction-instructions*
                                    (json-get system-message "content")))
                       (test-object-contains-string-p (aref messages (1- (length messages)))
                                                      *compaction-instructions*))
                  "compaction keeps the ordinary system message and ends with its instructions"))))
           (let* ((prompt-provider
                   (openai-compatible-provider-create configuration :name
                                                      "prompt-openai" :family
                                                      ':prompt-openai :headers nil
                                                      :reasoning-parameter nil))
                  (prompt-output (make-string-output-stream))
                  (message
                   (openai-compatible-provider-tests--call-with-input "prompt-keyn"
                    (lambda (input)
                      (let ((*standard-input* input) (*standard-output* prompt-output))
                        (provider-authenticate prompt-provider :stream prompt-output
                                               :open-browser-p         nil))))))
             (test-assert
              (and (search "API key was saved" message)
                   (not (search "prompt-key" message))
                   (not
                    (search "prompt-key" (get-output-stream-string prompt-output))))
              "API-key authentication stores prompted keys without echoing them"))
           (register-provider "chatgpt" :source ':user :family ':codex :models
                              '("shadow/chatgpt") :factory
                              (lambda (configuration &key reasoning-summaries-p)
                                (declare (ignore configuration reasoning-summaries-p))
                                (make-instance 'model-provider)))
           (test-assert
            (and (member "shadow/chatgpt" (provider-model-identifiers) :test #'string=)
                 (not
                  (member "gpt-5.6-sol" (provider-model-identifiers) :test #'string=)))
            "a higher-precedence provider registration hides its shadowed models")
           (configuration-ensure-directories configuration)
           (let ((pathname (configuration-user-init-path configuration)))
             (with-open-file
                 (stream pathname :direction ':output :if-exists ':supersede
                  :if-does-not-exist ':create :external-format ':utf-8)
               (write-string "(register-openai-compatible-provider
                    :name \"init-openai\"
                    :description \"Provider from init.lisp\"
                    :endpoint \"https://init.invalid/v1/chat/completions\"
                    :models '(\"init/chat-model\"))"
                             stream))
             (test-assert (equal (user-init-load configuration) pathname)
              "init.lisp loads an OpenAI-compatible provider registration")
             (let ((registration (provider-registration-find "init-openai")))
               (test-assert
                (and registration
                     (eq (provider-registration-source registration) ':user)
                     (member "init/chat-model" (provider-model-identifiers) :test
                             #'string=))
                "init.lisp provider registrations expose user models"))
             (delete-file pathname)
             (user-init-load configuration)
             (test-assert
              (not
               (member "init/chat-model" (provider-model-identifiers) :test #'string=))
              "removing init.lisp removes its provider registrations")))
         (provider--registry-restore registry-snapshot)
         (when root
           (uiop/filesystem:delete-directory-tree root :validate t :if-does-not-exist
                                                  ':ignore))))
    nil))

(-> test-openai-api-responses () null)
(defun test-openai-api-responses ()
  "Exercise public API projection, portable tools, transport, and key lifecycle."
  (let ((snapshot (provider--registry-snapshot)))
    (unwind-protect
         (with-test-configuration (configuration)
           (let* ((registry    (make-default-tool-registry :configuration configuration))
                  (search-tool (tool-registry-find registry "search" "content"))
                  (schemas     (tool-registry-provider-schemas registry :tools (list search-tool)))
                  (canonical   (json-encode (tool-parameters search-tool))))
             (openai-compatible-provider-tests--save-key configuration "openai-api" "discovery-fixture-key")
             (test-call-with-function-replacements
              (list (list 'dexador:get
                          (lambda (endpoint &key headers &allow-other-keys)
                            (test-assert
                             (and (string= endpoint "https://api.openai.com/v1/models")
                                  (equal "Bearer discovery-fixture-key"
                                         (rest (assoc "Authorization" headers :test #'string-equal))))
                             "model discovery uses the private key without account identity")
                            (values "{\"data\":[{\"id\":\"gpt-4.1\"},{\"id\":\"gpt-6.3-astra\"},{\"id\":\"gpt-6-astra\"},{\"id\":\"gpt-6.1-sol\"}]}"
                                   200 nil))))
              (lambda ()
                (test-assert (null (provider-refresh-models configuration :provider-name "openai-api"))
                             "the public API catalog is discovered successfully")))
             (dolist (model '("gpt-4.1" "gpt-6-astra" "gpt-6.1-sol"))
               (let* ((selected     (configuration-copy configuration :model          model
                                                                      :model-provider "openai-api"))
                      (provider     (provider-create selected))
                      (conversation (conversation-create selected))
                      (request      (provider-request-object provider conversation schemas)))
                 (test-assert (typep provider 'openai-api-provider)
                              "official models use the API-key Responses adapter")
                 (test-assert
                  (and (vectorp (json-get request "input"))
                       (not (gethash "messages" request))
                       (not (gethash "reasoning" request))
                       (not (gethash "reasoning_effort" request))
                       (eq yason:false (json-get request "store"))
                       (eq t (json-get request "parallel_tool_calls"))
                       (equal (json-get request "prompt_cache_key")
                              (conversation-prompt-cache-key conversation)))
                  "modern and legacy models use default reasoning, storage disabled, parallel calls, and the conversation's cache key")
                 (test-assert
                  (every (lambda (tool)
                           (let ((schema (json-get tool "parameters")))
                             (and (json-string= (json-get schema "type") "object")
                                  (notany (lambda (key) (gethash key schema))
                                          '("oneOf" "anyOf" "allOf" "enum" "const" "not")))))
                         (json-get request "tools"))
                  "built-in functions have acceptable Responses parameter roots")
                 (test-assert (string= canonical (json-encode (tool-parameters search-tool)))
                              "wire projection leaves canonical validation intact")
                 (let ((compaction (test-compaction-request provider conversation)))
                   (test-assert (and (eq yason:false (json-get compaction "store"))
                                     (not (gethash "reasoning" compaction)))
                                "compaction uses the public API policy"))
                 (let ((reconfigured (provider-with-configuration provider selected)))
                   (test-assert
                    (and (typep reconfigured 'openai-api-provider)
                         (equal (provider-session-id provider) (provider-session-id reconfigured))
                         (eq (provider-credential-manager provider)
                             (provider-credential-manager reconfigured)))
                    "reconfiguration preserves the API session and private key manager"))))
             (let* ((selected     (configuration-copy configuration :model           "gpt-6.3-astra"
                                                                     :model-provider "openai-api"))
                    (provider     (provider-create selected))
                    (conversation (conversation-create selected))
                    (item         (json-object "type" "function_call" "id" "server-call"
                                               "call_id" "api-tool"
                                               "name" "content"
                                               "arguments" "{\"query\":\"fixture\"}"))
                    (source       (concatenate
                                   'string
                                   (test-sse-event-string
                                    (json-object "type" "response.output_item.done" "item" item))
                                   (test-sse-event-string
                                    (json-object "type" "response.completed"
                                                 "response" (json-object "id" "public-response")))))
                    (requests     nil))
               (conversation-append-user-message conversation "Public API question")
               (openai-compatible-provider-tests--save-key selected "openai-api" "public-fixture-key")
               (test-call-with-function-replacements
                (list (list 'provider-post-event-stream
                            (lambda (endpoint content &key headers &allow-other-keys)
                              (test-assert
                               (and (string= endpoint "https://api.openai.com/v1/responses")
                                    (equal "Bearer public-fixture-key"
                                           (rest (assoc "Authorization" headers :test #'string-equal)))
                                    (not (assoc "ChatGPT-Account-Id" headers :test #'string-equal))
                                    (not (assoc "OpenAI-Beta" headers :test #'string-equal)))
                               "transport uses public bearer auth without subscription headers")
                              (push (json-decode (utf8-octets-to-string content)) requests)
                              (values (make-string-input-stream source) 200 nil))))
                (lambda ()
                  (dolist (goal '("First temporary goal" "Second temporary goal"))
                    (let* ((result (provider-attempt-turn
                                    provider conversation
                                    :tool-namespaces schemas
                                    :goal-context    goal
                                    :event-callback  #'identity
                                    :force-refresh   nil))
                           (call   (first (provider-result-tool-calls result))))
                      (test-assert
                       (and (string= "public-response" (provider-result-response-id result))
                            (string= "search" (json-get call "namespace"))
                            (string= "content" (json-get call "name")))
                       "the authenticated stream returns canonical calls from the request's declarations")))))
               (destructuring-bind (second first) requests
                 (let ((input (json-get first "input")))
                   (test-assert
                    (and (= 2 (length input))
                         (equal "developer" (json-get (aref input 0) "role"))
                         (equal "user" (json-get (aref input 1) "role"))
                         (string= (json-encode input) (json-encode (json-get second "input")))
                         (equal (json-get first "prompt_cache_key") (json-get second "prompt_cache_key"))
                         (search "First temporary goal" (json-get first "instructions"))
                         (search "Second temporary goal" (json-get second "instructions")))
                    "public GPT-6.3 Astra reuses the developer and user input with a different temporary goal")))
               (test-assert
                (equal "public-fixture-key"
                       (oauth-credentials-access-token
                        (credential-source-load
                         (credential-manager-primary-source (provider-credential-manager provider)))))
                "replacing the API key updates the private credential store"))))
      (provider--registry-restore snapshot)))
  nil)

(-> test-openai-compatible-provider-request-headers () null)
(defun test-openai-compatible-provider-request-headers ()
  "Send conversation-specific headers across repeated requests, resume and reconfiguration."
  (with-test-configuration (configuration)
    (let ((snapshot  (provider--registry-snapshot))
          (requests  nil)
          (count     0)
          (invalid-p nil))
      (unwind-protect
           (progn
             (register-openai-compatible-provider
              :name "request-headers" :models '("request-headers/model")
              :endpoint "https://provider.invalid/v1/chat/completions"
              :headers  '(("X-Session-Id" . "static") ("X-Static" . "fixed"))
              :request-headers
              (lambda (conversation)
                (if invalid-p
                    '(("X-Invalid" . 42))
                    (list (cons "x-session-id" (conversation-identifier conversation))
                          (cons "X-Request" (write-to-string (incf count)))
                          (cons "Authorization" "override")))))
             (let* ((selected (configuration-copy configuration :model "request-headers/model"))
                    (provider (provider-create selected))
                    (owner    (conversation-create selected :identifier "headers-one")))
               (openai-compatible-provider-tests--save-key selected "request-headers" "fixture-key")
               (conversation-append-user-message owner "Hello.")
               (test-call-with-function-replacements
                (list (list 'provider-post-event-stream
                            (lambda (endpoint content &key headers &allow-other-keys)
                              (declare (ignore endpoint content))
                              (push headers requests)
                              (values (make-string-input-stream "") 200 nil))))
                (lambda ()
                  (labels ((send (provider conversation)
                             (with-credentials (credentials (provider-credential-manager provider))
                               (close (provider-open-response-stream
                                       provider (json-object) :credentials credentials
                                       :conversation                       conversation)))))
                    (send provider owner)
                    (send provider owner)
                    (send (provider-with-configuration provider selected)
                          (conversation-load (conversation-pathname owner)))
                    (send provider (conversation-create selected :identifier "headers-two"))
                    (setf requests (nreverse requests))
                    (test-assert
                     (equal (mapcar (lambda (headers)
                                      (rest (assoc "X-Session-Id" headers :test #'string-equal)))
                                    requests)
                            '("headers-one" "headers-one" "headers-one" "headers-two"))
                     "routing headers identify the durable conversation across resume")
                    (test-assert
                     (equal (mapcar (lambda (headers)
                                      (rest (assoc "X-Request" headers :test #'string-equal)))
                                    requests)
                            '("1" "2" "3" "4"))
                     "the callback supplies fresh headers for each HTTP request")
                    (test-assert
                     (every (lambda (headers)
                              (and (= 1 (count "X-Session-Id" headers :key #'first :test #'string-equal))
                                   (equal (rest (assoc "X-Static" headers :test #'string-equal)) "fixed")
                                   (equal (rest (assoc "Authorization" headers :test #'string-equal))
                                          "Bearer fixture-key")))
                            requests)
                     "dynamic headers replace static duplicates while preserving bearer authentication")
                    (setf invalid-p t)
                    (test-assert
                     (handler-case (progn (send provider owner) nil)
                       (configuration-error () t))
                     "invalid callback headers signal a configuration error"))))))
        (provider--registry-restore snapshot))))
  nil)

(-> test-openai-compatible-provider-responses () null)
(defun test-openai-compatible-provider-responses ()
  "Test registration and streaming through an OpenAI-compatible Responses endpoint."
  (with-test-configuration (configuration)
    (let ((snapshot           (provider--registry-snapshot))
          (endpoint           "https://provider.invalid/custom/chat/completions")
          (models-endpoint    "https://provider.invalid/custom/models")
          (request-headers    (lambda (conversation)
                                (list (cons "X-Session" (conversation-identifier conversation))
                                      (cons "Authorization" "ignored"))))
          (observed-endpoint  nil)
          (observed-headers   nil)
          (observed-discovery nil))
      (unwind-protect
           (progn
             (dolist (options '((:type :unknown) (:type :responses-api :reasoning-parameter "effort")
                                (:type :responses-api :reasoning-parameter nil)
                                (:type :responses-api :stream-usage-p nil)
                                (:type :responses-api :stream-usage-p t)))
               (test-assert
                (handler-case
                    (progn
                      (apply #'register-openai-compatible-provider
                             :name "invalid-responses" :models '("invalid/model")
                             :endpoint endpoint options)
                      nil)
                  (configuration-error () t))
                "invalid protocol selections and incompatible options are rejected"))
             (register-openai-compatible-provider
              :name "implicit-chat" :models '("implicit-chat/model")
              :endpoint "https://provider.invalid/custom/responses")
             (let ((chat (provider-create (configuration-copy configuration :model "implicit-chat/model"))))
               (test-assert
                (and (typep chat 'openai-compatible-provider)
                     (eq (provider-wire-protocol chat) ':chat-completions))
                "the default selects Chat Completions independently of the endpoint"))
             (register-openai-compatible-provider
              :type ':responses-api :name "responses-compatible"
              :models '("responses-compatible/model") :endpoint endpoint
              :models-endpoint models-endpoint :family ':responses-fixture
              :headers         '(("X-Static" . "fixed") ("X-Session" . "old"))
              :request-headers request-headers)
             (let* ((selected     (configuration-copy configuration :model "responses-compatible/model"))
                    (provider     (provider-create selected))
                    (conversation (conversation-create selected :identifier "responses-session"))
                    (reconfigured (provider-with-configuration provider selected))
                    (tools        (json-array
                                   (json-object "type" "namespace" "name" "fs" "tools"
                                                (json-array
                                                 (json-object "type" "function" "name" "read"
                                                              "description" "Read." "parameters"
                                                              (json-object "type" "object")))))))
               (openai-compatible-provider-tests--save-key selected "responses-compatible" "fixture-key")
               (test-assert
                (and (typep provider 'registered-openai-compatible-responses-provider)
                     (eq (provider-wire-protocol provider) ':responses-api)
                     (eq (provider-family provider) ':responses-fixture)
                     (equal (config :provider-endpoint (provider-configuration provider)) endpoint))
                "explicit Responses registration selects its custom endpoint and family")
               (test-assert
                (and (eq (class-of provider) (class-of reconfigured))
                     (eq (provider-credential-manager provider) (provider-credential-manager reconfigured))
                     (equal (provider-session-id provider) (provider-session-id reconfigured))
                     (eq (openai-compatible-provider-request-headers reconfigured) request-headers)
                     (equal (openai-compatible-provider-headers provider)
                            (openai-compatible-provider-headers reconfigured)))
                "reconfiguration preserves compatible credentials, session and headers")
               (conversation-append-user-message conversation "Read the file.")
               (let* ((request (provider-request-object provider conversation tools))
                      (name    "read")
                      (source  (concatenate
                                'string
                                (format nil "data: ~A~%~%"
                                        (json-encode (json-object "type" "response.output_text.delta"
                                                                  "delta" "hello")))
                                (format nil "data: ~A~%~%"
                                        (json-encode (json-object "type" "response.output_item.done" "item"
                                                                  (json-object "type" "function_call"
                                                                               "call_id" "call-1" "name" name
                                                                               "arguments" "{}"))))
                                (format nil "data: ~A~%~%"
                                        (json-encode (json-object "type" "response.completed" "response"
                                                                  (json-object "id" "response-1" "usage"
                                                                               (json-object "input_tokens" 7)))))))
                      (events  nil))
                 (test-assert
                  (and (vectorp (json-get request "input"))
                       (not (nth-value 1 (gethash "messages" request)))
                       (search "Read the file" (json-encode (json-get request "input")))
                       (equal (json-get (aref (json-get request "tools") 0) "name") name))
                  "the product request uses Responses input and compatible tool names")
                 (test-call-with-function-replacements
                  (list (list 'provider-post-event-stream
                              (lambda (url body &key headers &allow-other-keys)
                                (declare (ignore body))
                                (setf observed-endpoint url observed-headers headers)
                                (values (make-string-input-stream source) 200 nil))))
                  (lambda ()
                    (let* ((result (provider-attempt-turn
                                    reconfigured conversation :tool-namespaces tools
                                    :event-callback                            (lambda (event) (push event events))
                                    :force-refresh                             nil))
                           (call   (first (provider-result-tool-calls result)))
                           (replay (provider-wire-input-item reconfigured call)))
                      (test-assert
                       (and (equal (json-get call "namespace") "fs")
                            (equal (json-get call "name") "read")
                            (equal (json-get replay "name") name)
                            (= (json-get (provider-result-usage result) "input_tokens") 7)
                            (some (lambda (event) (typep event 'assistant-delta-event)) events))
                       "Responses returns the declared call, text and usage and replays the function name."))))
                 (test-assert
                  (and (equal observed-endpoint endpoint)
                       (equal (rest (assoc "Authorization" observed-headers :test #'string-equal))
                              "Bearer fixture-key")
                       (equal (rest (assoc "X-Session" observed-headers :test #'string-equal))
                              "responses-session")
                       (equal (rest (assoc "X-Static" observed-headers :test #'string-equal)) "fixed"))
                  "the Responses request uses the custom endpoint and shared authentication headers"))
               (test-call-with-function-replacements
                (list (list 'dexador:get
                            (lambda (url &rest arguments)
                              (setf observed-discovery (list url (getf arguments :headers)))
                              (values "{\"data\":[{\"id\":\"discovered/model\"}]}" 200 nil nil))))
                (lambda ()
                  (test-assert (null (provider-refresh-models selected :provider-name "responses-compatible"))
                               "Responses providers support model discovery")))
               (test-assert
                (and (equal (first observed-discovery) models-endpoint)
                     (equal (rest (assoc "Authorization" (second observed-discovery) :test #'string-equal))
                            "Bearer fixture-key")
                     (member "discovered/model" (provider-model-identifiers) :test #'equal))
                "model discovery uses the configured endpoint and bearer key")))
        (provider--registry-restore snapshot))))
  nil)
