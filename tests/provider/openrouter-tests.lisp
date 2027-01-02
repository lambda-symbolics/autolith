(in-package #:autolith)

;;;; -- OpenRouter Provider Tests --

(-> openrouter-provider-test/configuration
    (&key
     (:model non-empty-string)
     (:reasoning-effort non-empty-string)
     (:provider-endpoint non-empty-string))
    configuration)
(defun openrouter-provider-test/configuration
    (&key
       (model (openrouter/model-name "openai/gpt-5-mini"))
       (reasoning-effort *default-reasoning-effort*)
       (provider-endpoint *openrouter-chat-completions-endpoint*))
  "Return an isolated OpenRouter test configuration."
  (declare (ignore provider-endpoint))
  (let ((configuration (configuration-copy (test-configuration))))
    (setf (configuration-validation-deferred-p configuration) t
          (config :model-provider configuration) "openrouter"
          (config :model configuration) model
          (config :reasoning-effort configuration) reasoning-effort)
    configuration))

(-> openrouter-provider-test/restore-environment
    (string (option string))
    null)
(defun openrouter-provider-test/restore-environment (name value)
  "Restore environment variable NAME to VALUE."
  (if value
      (platform-setenv name value)
      (platform-unsetenv name))
  nil)

(-> openrouter-provider-test/credentials () null)
(defun openrouter-provider-test/credentials ()
  "Test OpenRouter environment precedence and private-store fallback."
  (let* ((configuration (openrouter-provider-test/configuration))
         (root          (test-configuration-root configuration))
         (saved         (uiop:getenv *openrouter-environment-variable*)))
    (unwind-protect
         (progn
           (platform-setenv *openrouter-environment-variable* "openrouter-environment-key")
           (let ((manager (openrouter-credential-manager-create configuration)))
             (api-key-credential-manager-save-key manager "openrouter-private-key"))
           (let* ((manager (openrouter-credential-manager-create configuration))
                  (loaded  (credential-manager-load manager)))
             (test-assert
              (string= (oauth-credentials-access-token loaded)
                       "openrouter-environment-key")
              "OpenRouter environment credentials take precedence"))
           (platform-unsetenv *openrouter-environment-variable*)
           (let* ((manager (openrouter-credential-manager-create configuration))
                  (loaded  (credential-manager-load manager)))
             (test-assert
              (string= (oauth-credentials-access-token loaded)
                       "openrouter-private-key")
              "OpenRouter uses its private key when the environment is absent")))
      (openrouter-provider-test/restore-environment
       *openrouter-environment-variable* saved)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> openrouter-provider-test/model-decoding () null)
(defun openrouter-provider-test/model-decoding ()
  "Test OpenRouter local and wire model namespacing."
  (test-assert
   (string= (openrouter/wire-model-name
             "openrouter/anthropic/claude-haiku-4.5")
            "anthropic/claude-haiku-4.5")
   "OpenRouter preserves the upstream vendor and model slug on the wire")
  (test-assert
   (handler-case
       (progn
         (openrouter/wire-model-name "openai/gpt-5-mini")
         nil)
     (configuration-error () t))
   "OpenRouter rejects an unnamespaced local model identifier")
  nil)

(-> openrouter-provider-test/provider () null)
(defun openrouter-provider-test/provider ()
  "Test OpenRouter attribution and request translation."
  (let* ((configuration
           (openrouter-provider-test/configuration :reasoning-effort "medium"))
         (root     (test-configuration-root configuration))
         (provider (openrouter-provider-create configuration))
         (conversation
           (conversation-create configuration :identifier "openrouter-request"))
         (credentials
           (make-instance 'oauth-credentials
                          :access-token "synthetic-openrouter-key"
                          :account-id   "openrouter"
                          :source-path  #P"/tmp/openrouter-test-key")))
    (unwind-protect
         (progn
           (let ((headers
                   (openai-compatible/request-headers
                    provider credentials conversation)))
             (test-assert
              (and (string= (rest (assoc "HTTP-Referer" headers :test #'string=))
                            "https://github.com/lambda-symbolics/autolith")
                   (string= (rest (assoc "X-OpenRouter-Title" headers
                                         :test #'string=))
                            "Autolith"))
              "OpenRouter requests include application attribution"))
           (conversation-append-user-message conversation "Hello OpenRouter.")
           (let ((*provider-maximum-output-tokens* 321))
             (multiple-value-bind (request delivery)
                 (provider-request-object provider conversation (json-array)
                                          :goal-context nil
                                          :compaction-p nil)
               (declare (ignore delivery))
               (test-assert
                (string= (json-get request "model") "openai/gpt-5-mini")
                "OpenRouter strips its namespace from the wire model")
               (test-assert
                (string= (json-get (json-get request "reasoning") "effort")
                         "medium")
                "OpenRouter uses its normalized reasoning schema")
               (test-assert
                (= (json-get request "max_tokens") 321)
                "OpenRouter requests include max_tokens")
               (test-assert
                (null (json-get request "max_completion_tokens"))
                "OpenRouter requests omit max_completion_tokens"))))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> openrouter-provider-test/endpoints-and-discovery () null)
(defun openrouter-provider-test/endpoints-and-discovery ()
  "Test endpoint overrides, authenticated discovery, filtering, and validation."
  (let* ((configuration (openrouter-provider-test/configuration))
         (root          (test-configuration-root configuration))
         (saved-chat    (uiop:getenv "AUTOLITH_OPENROUTER_PROVIDER_ENDPOINT"))
         (saved-models  (uiop:getenv "AUTOLITH_OPENROUTER_MODELS_ENDPOINT"))
         (saved-key     (uiop:getenv *openrouter-environment-variable*))
         (observed      nil))
    (unwind-protect
         (progn
           ;; A key in the host environment would outrank the stored one.
           (platform-unsetenv *openrouter-environment-variable*)
           (platform-setenv "AUTOLITH_OPENROUTER_PROVIDER_ENDPOINT"
                            "https://chat.openrouter.invalid/v1/chat/completions")
           (platform-setenv "AUTOLITH_OPENROUTER_MODELS_ENDPOINT"
                            "https://models.openrouter.invalid/v1/models")
           (test-assert
            (string= (configuration/provider-endpoint-for
                      "openrouter/openai/gpt-5-mini")
                     "https://chat.openrouter.invalid/v1/chat/completions")
            "OpenRouter chat endpoint overrides registered metadata")
           (test-assert
            (string= (openrouter-models-endpoint)
                     "https://models.openrouter.invalid/v1/models")
            "OpenRouter model discovery has an independent override")
           (api-key-credential-manager-save-key
            (openrouter-credential-manager-create configuration)
            "openrouter-discovery-key")
           (test-call-with-function-replacements
            (list
             (list 'dexador:get
                   (lambda (url &key headers &allow-other-keys)
                     (push (list url headers) observed)
                     (values
                      (json-encode
                       (json-object
                        "data"
                        (json-array
                         (json-object
                            "id" "google/gemini-3.5-flash"
                            "context_length" 1048576
                            "architecture"
                            (json-object "output_modalities" (json-array "text"))
                            "supported_parameters"
                            (json-array "tools" "tool_choice" "reasoning"))
                         (json-object
                          "id" "vendor/text-only"
                          "architecture"
                          (json-object "output_modalities" (json-array "text"))
                          "supported_parameters" (json-array "temperature")))))
                      200
                      nil))))
            (lambda ()
              (test-assert
               (equal (openrouter/fetch-models configuration)
                      '((:name           "openrouter/google/gemini-3.5-flash"
                         :context-window 1048576)))
               "OpenRouter fetches and namespaces compatible models")
             (openrouter-validate-api-key "openrouter-validation-key")))
           (test-assert
            (= (length observed) 2)
            "OpenRouter discovery and validation each issue a request")
           (test-assert
            (every
             (lambda (request)
               (string= (first request)
                        "https://models.openrouter.invalid/v1/models"))
             observed)
            "OpenRouter discovery and validation use the configured endpoint")
           (test-assert
            (some
             (lambda (request)
               (equal (rest (assoc "Authorization" (second request)
                                   :test #'string=))
                      "Bearer openrouter-discovery-key"))
             observed)
            "OpenRouter discovery authenticates with the stored key")
           (test-assert
            (some
             (lambda (request)
               (equal (rest (assoc "Authorization" (second request)
                                   :test #'string=))
                      "Bearer openrouter-validation-key"))
             observed)
            "OpenRouter validation authenticates with the supplied key")
           (test-assert
            (some
             (lambda (request)
               (string= (rest (assoc "X-OpenRouter-Title" (second request)
                                     :test #'string=))
                        "Autolith"))
             observed)
            "OpenRouter external-boundary requests include attribution"))
      (openrouter-provider-test/restore-environment
       "AUTOLITH_OPENROUTER_PROVIDER_ENDPOINT" saved-chat)
      (openrouter-provider-test/restore-environment
       "AUTOLITH_OPENROUTER_MODELS_ENDPOINT" saved-models)
      (openrouter-provider-test/restore-environment
       *openrouter-environment-variable* saved-key)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> openrouter-provider-test/builtin-registration () null)
(defun openrouter-provider-test/builtin-registration ()
  "Test the built-in OpenRouter external-boundary registration."
  (let ((registration (provider-registration-find "openrouter")))
    (test-assert registration
                 "the built-in OpenRouter registration exists")
    (test-assert
     (eq (provider-registration-family registration) ':openrouter)
     "the built-in OpenRouter registration declares its family")
    (test-assert
     (string= (provider-registration-endpoint registration)
              *openrouter-chat-completions-endpoint*)
     "the built-in OpenRouter registration declares its chat endpoint")
    (test-assert
     (string= (provider-registration-model-discovery-endpoint registration)
              *openrouter-models-endpoint*)
     "the built-in OpenRouter registration declares its discovery endpoint")
    (test-assert
     (functionp (provider-registration-model-discovery registration))
     "the built-in OpenRouter registration declares discovery behavior")
    nil))

(-> test-openrouter-routing-validation () null)
(defun test-openrouter-routing-validation ()
  "Validate routing through the setting boundary, including every model entry."
  (with-test-environment (("AUTOLITH_OPENROUTER_PROVIDER_ROUTING" nil))
    (with-test-configuration (configuration)
      (dolist (text '("" "{}" "{\"*\":{}}"
                      "{\"openai/gpt-5-mini\":{\"order\":[\"baseten\"],\"allow_fallbacks\":false}}"))
        (setf (config :openrouter-provider-routing configuration) text)
        (test-assert (string= text (config :openrouter-provider-routing configuration))
                     "valid routing is stored in the configuration"))
      (dolist (text '("[]" "null" "true" "not json" "   "
                      "{\"openai/gpt-5-mini\":\"skip\"}"
                      "{\"openai/gpt-5-mini\":null}"
                      "{\"*\":[]}" "{\"\":{}}"))
        (test-assert
         (handler-case
             (progn (setf (config :openrouter-provider-routing configuration) text) nil)
           (setting-error () t))
         "invalid routing is rejected before a request is built"))))
  nil)

(-> test-openrouter-provider-routing () null)
(defun test-openrouter-provider-routing ()
  "Select and serialize provider preferences at the OpenRouter request boundary."
  (with-test-environment (("AUTOLITH_OPENROUTER_PROVIDER_ROUTING" nil))
    (with-test-configuration (configuration)
      (setf (configuration-validation-deferred-p configuration) t
            (config :model-provider configuration) "openrouter"
            (config :model configuration) (openrouter/model-name "openai/gpt-5-mini"))
      (let* ((provider             (openrouter-provider-create configuration))
             (conversation         (conversation-create configuration))
             (first-preferences    (json-object "order" (json-array "baseten" "together")
                                                "allow_fallbacks" (json-boolean t)))
             (second-preferences   (json-object "order" (json-array "relace")
                                                "allow_fallbacks" (json-boolean nil)))
             (wildcard-preferences (json-object "sort" "throughput"
                                                "max_price" (json-object "prompt" 2)))
             (empty-preferences    (json-object)))
        (conversation-append-user-message conversation "Route this request.")
        (test-assert
         (not (nth-value 1 (gethash "provider" (provider-request-object provider conversation (json-array)))))
         "unconfigured requests omit provider routing")
        (setf (config :openrouter-provider-routing configuration)
              (json-encode (json-object "openai/gpt-5-mini" first-preferences
                                        "vendor/other-model" second-preferences
                                        "vendor/default-routing" empty-preferences
                                        "*" wildcard-preferences)))
        (dolist (case (list (list "openai/gpt-5-mini" first-preferences)
                           (list "vendor/other-model" second-preferences)
                           (list "vendor/unlisted" wildcard-preferences)
                           (list "vendor/default-routing" empty-preferences)))
          (setf (config :model configuration) (openrouter/model-name (first case)))
          (let ((request (json-decode
                          (json-encode (provider-request-object provider conversation (json-array))))))
            (test-assert (equalp (second case) (gethash "provider" request))
                         "the wire request preserves the selected object, including booleans and nested fields"))))))
  nil)

(-> test-openrouter-cache-breakpoints () null)
(defun test-openrouter-cache-breakpoints ()
  "Test that Claude cache breakpoints precede all temporary content."
  (with-test-environment (("AUTOLITH_OPENROUTER_PROVIDER_ROUTING" nil))
    (with-test-configuration (configuration)
      (setf (configuration-validation-deferred-p configuration) t)
      (let ((conversation (conversation-create configuration)))
        (conversation-append-user-message conversation "Cache this history.")
        (flet ((messages (model)
                 "Return the encoded messages of a request to MODEL with goal context."
                 (setf (config :model configuration) (openrouter/model-name model))
                 (json-get (provider-request-object (openrouter-provider-create configuration)
                                                    conversation (json-array)
                                                    :goal-context "Temporary goal.")
                           "messages"))

               (marked-p (message)
                 "Return true when MESSAGE's last content part requests caching."
                 (let ((content (json-get message "content")))
                   (when (and (vectorp content) (not (stringp content)))
                     (let ((control (json-get (aref content (1- (length content)))
                                              "cache_control")))
                       (and control
                            (equal (json-get control "type") "ephemeral")))))))
          (let ((claude (messages "anthropic/claude-haiku-4.5")))
            (test-assert (and (marked-p (aref claude 0))
                              (marked-p (aref claude (- (length claude) 2))))
                         "Claude caches the system prompt and the durable history")
            (test-assert (not (marked-p (aref claude (1- (length claude)))))
                         "the temporary context after the breakpoint stays uncached"))
          (test-assert (notany #'marked-p (messages "meta-llama/llama-4-maverick"))
                       "other models keep their provider's own caching")
          (conversation-append-provider-item
           conversation
           (json-object "type" "message" "role" "assistant"
                        "content" (json-array (json-object "type" "output_text"
                                                           "text" "Durable answer."))))
          (conversation-append-provider-item
           conversation
           (json-object "type" "function_call" "namespace" "skill" "name" "load"
                        "call_id" "volatile-call" "arguments" "{}")
           :persistence ':next-response)
          (conversation-append-tool-result conversation "volatile-call"
                                           :tool-name   "skill.load"
                                           :output      "Blocked."
                                           :success-p   nil
                                           :persistence ':next-response)
          ;; Chat combines assistant text and tool calls in the same message.
          ;; The last reusable message precedes the whole exchange.
          (let ((claude (messages "anthropic/claude-haiku-4.5")))
            (test-assert (and (= (length claude) 5)
                              (marked-p (aref claude 0))
                              (marked-p (aref claude 1))
                              (search "Cache this history." (json-encode (aref claude 1)))
                              (notany #'marked-p (subseq claude 2))
                              (search "Durable answer." (json-encode (aref claude 2)))
                              (let ((calls (json-get (aref claude 2) "tool_calls")))
                                (and (= (length calls) 1)
                                     (equal "volatile-call" (json-get (aref calls 0) "id"))))
                              (equal "volatile-call" (json-get (aref claude 3) "tool_call_id"))
                              (search "Blocked." (json-encode (aref claude 3)))
                              (search "Temporary goal." (json-encode (aref claude 4))))
                         "The last breakpoint precedes the assistant message with a temporary call."))))))
  nil)

(-> test-openrouter-context-suffix () null)
(defun test-openrouter-context-suffix ()
  "Send current context after Claude's marked history in Chat requests."
  (with-test-environment (("AUTOLITH_OPENROUTER_PROVIDER_ROUTING" nil))
    (let* ((*context-contributors*        nil)
           (*context-resolver*            (cl-llm-provider-api:make-context-resolver))
           (*context-last-deliveries*     (make-hash-table :test #'equal))
           (*context-last-delivery-order* nil)
           (configuration                 (openrouter-provider-test/configuration
                                           :model (openrouter/model-name
                                                   "anthropic/claude-haiku-4.5")))
           (provider                      (openrouter-provider-create configuration))
           (conversation                  (conversation-create configuration)))
      (register-context-contributor
       "openrouter-suffix-test"
       (lambda (context)
         (declare (ignore context))
         (list (make-context-contribution :identifier "skill" :instruction "CURRENT-SKILL-BODY"))))
      (conversation-append-user-message conversation "Use the skill.")
      (conversation-append-provider-item
       conversation (json-object "type" "function_call" "name" "sample"
                                 "call_id" "suffix-round" "arguments" "{}"))
      (conversation-append-provider-item
       conversation (json-object "type" "function_call_output"
                                 "call_id" "suffix-round" "output" "Skill tool result."))
      (let* ((messages (json-get (provider-request-object provider conversation #()) "messages"))
             (blocks   (loop for message across messages
                             for content = (json-get message "content")
                             append (if (stringp content) (list content) (coerce content 'list))))
             (result   (position-if (lambda (block)
                                      (test-object-contains-string-p block "Skill tool result."))
                                    blocks))
             (marker   (position-if (lambda (block)
                                      (and (json-object-p block) (json-get block "cache_control")))
                                    blocks :from-end t))
             (body     (position-if (lambda (block)
                                      (test-object-contains-string-p block "CURRENT-SKILL-BODY"))
                                    blocks)))
        (test-assert (and result marker body (<= result marker) (< marker body))
                     "the tool result and the last cache marker precede current context"))))
  nil)

(-> test-openrouter-routing-environment () null)
(defun test-openrouter-routing-environment ()
  "Load and validate routing supplied through the process environment."
  (with-test-configuration (configuration)
    (labels ((load-configuration ()
               "Load environment settings using the isolated configuration roots."
               (configuration-create
                :durable-p                   nil
                :defer-provider-validation-p t
                :config-root                 (config :config-root configuration)
                :site-config-root            nil
                :data-root                   (config :data-root configuration)
                :state-root                  (config :state-root configuration)
                :cache-root                  (config :cache-root configuration))))
      (with-test-environment (("AUTOLITH_OPENROUTER_PROVIDER_ROUTING"
                               "{\"*\":{\"order\":[\"baseten\"]}}"))
        (test-assert
         (equalp #("baseten")
                 (json-get (openrouter/provider-preferences
                            "vendor/model" (load-configuration)) "order"))
         "environment routing is available to the request builder"))
      (with-test-environment (("AUTOLITH_OPENROUTER_PROVIDER_ROUTING" "{\"*\":\"skip\"}"))
        (test-assert
         (handler-case
             (progn (load-configuration) nil)
           (setting-error () t))
         "invalid environment routing is rejected at configuration loading"))))
  nil)

(-> test-openrouter-provider () null)
(defun test-openrouter-provider ()
  "Run the offline OpenRouter provider tests."
  (let ((registry-snapshot (provider/registry-snapshot)))
    (unwind-protect
         (progn
           (register-provider
            "openrouter-test"
            :family   ':openrouter
            :protocol ':chat-completions
            :models   '("openrouter/openai/gpt-5-mini")
            :endpoint *openrouter-chat-completions-endpoint*
            :factory  (partial #'provider-family-create ':openrouter)
            :source   ':runtime)
           (openrouter-provider-test/credentials)
           (openrouter-provider-test/model-decoding)
           (openrouter-provider-test/provider)
           (openrouter-provider-test/endpoints-and-discovery)
           (openrouter-provider-test/builtin-registration))
      (provider/registry-restore registry-snapshot)))
  nil)

(-> test-openrouter-ephemeral-reasoning () null)
(defun test-openrouter-ephemeral-reasoning ()
  "Test that OpenRouter reasoning survives reload and replay across a volatile cache boundary."
  (with-test-environment (("AUTOLITH_OPENROUTER_PROVIDER_ROUTING" nil))
    (with-test-configuration (configuration)
      (setf (configuration-validation-deferred-p configuration) t
            (config :model-provider configuration) "openrouter"
            (config :model configuration) (openrouter/model-name "anthropic/claude-haiku-4.5"))
      (dolist (durable-call-p '(nil t))
        (let* ((conversation (conversation-create configuration))
               (provider     (openrouter-provider-create configuration))
               (encrypted    (json-object "type" "reasoning.encrypted" "id" "repeat" "index" 0 "data" "opaque"))
               (extension    (json-object "id" "repeat" "index" 0 "extension" (json-array (json-object "v" 1))))
               (details      (vector encrypted extension encrypted))
               (encoded      (json-encode details)))
          (conversation-append-user-message conversation "Plan the calls.")
          (conversation-append-provider-item
           conversation
           (json-object "type" "reasoning_content" "content" "Think through this exchange."
                        "reasoning_details" details))
          (when durable-call-p
            (conversation-append-provider-item
             conversation (json-object "type" "function_call" "namespace" "skill" "name" "load"
                                       "call_id" "barrier" "arguments" "{}")))
          (conversation-append-provider-item
           conversation (json-object "type" "function_call" "namespace" "shell" "name" "run"
                                     "call_id" "blocked" "arguments" "{}")
           :persistence ':next-response)
          (when durable-call-p
            (conversation-append-tool-result conversation "barrier" :tool-name "skill.load"
                                             :output "Loaded." :success-p t))
          (conversation-append-tool-result conversation "blocked" :tool-name "shell.run"
                                           :output "Blocked." :success-p nil :persistence ':next-response)
          (let* ((request  (provider-request-object provider conversation #()))
                 (messages (json-get request "messages"))
                 (answer   (aref messages 2))
                 (calls    (json-get answer "tool_calls")))
            (test-assert (and (equal "Think through this exchange." (json-get answer "reasoning_content"))
                              (equal encoded (json-encode (json-get answer "reasoning_details")))
                              (= (length calls) (if durable-call-p 2 1))
                              (equal "blocked" (json-get (aref calls (1- (length calls))) "id")))
                         "Captured thinking and every same-response call share one assistant message")
            (test-assert (equal (if durable-call-p "barrier" "blocked")
                                (json-get (aref messages 3) "tool_call_id"))
                         "Tool outputs follow the complete assistant call group in wire order")
            (test-assert (json-get (aref (json-get (aref messages 1) "content") 0) "cache_control")
                         "The unchanged durable user prefix remains cacheable")
            (test-assert
             (loop for message across (subseq messages 2)
                   for content = (json-get message "content")
                   always (or (null content) (stringp content)
                              (notany (lambda (part) (json-get part "cache_control")) content)))
             "No part of the mixed assistant exchange receives a cache breakpoint"))
          (when durable-call-p
            (let* ((loaded   (conversation-load (conversation-pathname conversation)))
                   (history  (provider-history-items provider loaded))
                   (thinking (second history))
                   (foreign  (conversation-input-items-for-family loaded ':openai))
                   (request  (provider-request-object provider loaded #()))
                   (messages (json-get request "messages"))
                   (answer   (aref messages 2)))
              (test-assert (and (chat-reasoning-item-p thinking)
                                (equal encoded (json-encode (json-get thinking "reasoning_details")))
                                (equal "barrier" (json-get (third history) "call_id"))
                                (notany #'chat-reasoning-item-p foreign)
                                (equal "barrier" (json-get (second foreign) "call_id")))
                           "Reload preserves ordered reasoning beside the durable call for OpenRouter alone")
              (test-assert (and (equal encoded (json-encode (json-get answer "reasoning_details")))
                                (equal "barrier" (json-get (aref (json-get answer "tool_calls") 0) "id"))
                                (equal "barrier" (json-get (aref messages 3) "tool_call_id")))
                           "The reloaded request pairs the complete reasoning sequence with the original call and output")))))))
  nil)
