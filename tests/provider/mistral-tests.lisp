(in-package #:autolith)

;;;; -- Mistral Provider Tests --

(-> mistral-provider-test--configuration () configuration)
(defun mistral-provider-test--configuration ()
  "Return an isolated Mistral test configuration."
  (let ((configuration (configuration-copy (test-configuration))))
    (setf (configuration-validation-deferred-p configuration) t
          (config :model configuration) "mistral-test"
          (config :reasoning-effort configuration) *default-reasoning-effort*)
    configuration))

(-> mistral-provider-test--restore-environment
    (string (option string))
    null)
(defun mistral-provider-test--restore-environment (name value)
  "Restore environment variable NAME to VALUE."
  (if value
      (platform-setenv name value)
      (platform-unsetenv name))
  nil)

(-> mistral-provider-test--credentials () null)
(defun mistral-provider-test--credentials ()
  "Test Mistral environment precedence and private-store fallback."
  (let* ((configuration (mistral-provider-test--configuration))
         (root          (test-configuration-root configuration))
         (saved         (uiop:getenv *mistral-environment-variable*)))
    (unwind-protect
         (progn
           (platform-setenv *mistral-environment-variable* "mistral-environment-key")
           (let ((manager (mistral-credential-manager-create configuration)))
             (api-key-credential-manager-save-key manager "mistral-private-key"))
           (let* ((manager (mistral-credential-manager-create configuration))
                  (loaded  (credential-manager-load manager)))
             (test-assert
              (string= (oauth-credentials-access-token loaded)
                       "mistral-environment-key")
              "Mistral environment credentials take precedence"))
           (platform-unsetenv *mistral-environment-variable*)
           (let* ((manager (mistral-credential-manager-create configuration))
                  (loaded  (credential-manager-load manager)))
             (test-assert
              (string= (oauth-credentials-access-token loaded)
                       "mistral-private-key")
              "Mistral uses its private key when the environment is absent")))
      (mistral-provider-test--restore-environment
       *mistral-environment-variable* saved)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> mistral-provider-test--model-entry ((or string list) &rest t) json-object)
(defun mistral-provider-test--model-entry (names &rest capabilities)
  "Return the entry for a model that supports CAPABILITIES in a model list.

NAMES is the identifier of the model or a list of the identifier and the aliases."
  (json-object "id" (first (uiop:ensure-list names)) "aliases" (coerce (rest (uiop:ensure-list names)) 'vector)
               "max_context_length" 32000
               "capabilities" (loop with object = (json-object "vision" (json-false))
                                    for capability in capabilities
                                    do (setf (gethash capability object) t)
                                    finally (return object))))

(-> mistral-provider-test--request-fields () null)
(defun mistral-provider-test--request-fields ()
  "Test that requests contain a supported effort, a stable cache key and a permitted output limit."
  (with-test-configuration (configuration)
    (setf (configuration-validation-deferred-p configuration) t
          (config :model-provider configuration) "mistral-test")
    (let ((conversation (conversation-create configuration :identifier "mistral-request"))
          (other        (conversation-create configuration :identifier "mistral-other")))
      (labels ((request (&key (model "mistral-test") (effort "high") (conversation conversation) compaction-p)
                 "Return the encoded request for CONVERSATION, MODEL and EFFORT."
                 (setf (config :model configuration) model
                       (config :reasoning-effort configuration) effort)
                 (let ((*provider-maximum-output-tokens* 321))
                   (nth-value 0 (provider-request-object (mistral-provider-create configuration)
                                                         conversation #() :compaction-p compaction-p)))))
        (dolist (conversation (list conversation other))
          (conversation-append-user-message conversation "Hello Mistral."))
        (dolist (case '(("mistral-test" "low" "low")
                        ("mistral-test" "high" "high")
                        ("mistral-test" "max" "max")
                        ("mistral-default" "none" "none")
                        ("mistral-default" "ultra" "max")
                        ("mistral-plain" "none" nil)
                        ("mistral-unknown" "high" nil)))
          (destructuring-bind (model effort expected) case
            (test-assert (equal (json-get (request :model model :effort effort) "reasoning_effort") expected)
                         (format nil "~A sends the effort ~A as ~A" model effort expected))))
        (setf (config :model-provider configuration) "")
        (test-assert (and (equal (json-get (request :effort "low") "reasoning_effort") "low")
                          (eql (json-get (request) "max_tokens") 256))
                     "An empty provider setting retains the effort and the output limit of the model.")
        (setf (config :model-provider configuration) "mistral-test")
        (test-assert (and (eql (json-get (request) "max_tokens") 256)
                          (eql (json-get (request :model "mistral-default") "max_tokens") 321)
                          (null (json-get (request) "max_completion_tokens")))
                     "The requested output limit is reduced to the limit of the model.")
        (let ((key (json-get (request) "prompt_cache_key")))
          (test-assert (and (non-empty-string-p key)
                            (equal key (json-get (request) "prompt_cache_key"))
                            (equal key (json-get (request :compaction-p t) "prompt_cache_key"))
                            (not (equal key (json-get (request :conversation other) "prompt_cache_key"))))
                       "All requests of one conversation contain the same cache key.")))))
  nil)

(-> mistral-provider-test--thinking-replay () null)
(defun mistral-provider-test--thinking-replay ()
  "Test that streamed thinking blocks survive a reload and are replayed with their response."
  (with-test-configuration (configuration)
    (setf (configuration-validation-deferred-p configuration) t
          (config :model-provider configuration) "mistral-test"
          (config :model configuration) "mistral-test")
    (let* ((conversation (conversation-create configuration))
           (provider     (mistral-provider-create configuration))
           (thinking     (json-object "type" "thinking" "signature" "signed"
                                      "thinking" (vector (json-object "type" "text" "text" "Look first."))))
           (answer       (json-object "type" "text" "text" "I look."))
           (call         (json-object "index" 0 "id" "call-look" "function"
                                      (json-object "name" (openai-compatible--wire-tool-name "fs" "read")
                                                   "arguments" (json-object "path" "x")))))
      (conversation-append-user-message conversation "Look at the file.")
      (dolist (item (provider-result-output-items
                     (provider-consume-stream
                      provider
                      (make-string-input-stream
                       (format nil "~{~A~}data: [DONE]~2%"
                               (loop for (delta finish)
                                       in (list (list (json-object "content" (vector thinking)) :null)
                                                (list (json-object "content" (vector answer)) :null)
                                                (list (json-object "tool_calls" (vector call)) "tool_calls"))
                                     collect (test-sse-event-string
                                              (json-object "id" "mistral-thinking" "choices"
                                                           (vector (json-object "index" 0 "delta" delta
                                                                                "finish_reason" finish)))))))
                      #'identity)))
        (conversation-append-provider-item conversation item))
      (conversation-append-tool-result conversation "call-look" :tool-name "fs.read" :output "Done." :success-p t)
      (let* ((loaded   (conversation-load (conversation-pathname conversation)))
             (messages (json-get (provider-request-object provider loaded #()) "messages"))
             (message  (aref messages 2)))
        (test-assert (and (equal (json-encode (json-get message "content")) (json-encode (vector thinking answer)))
                          (equal (json-get (json-get (aref (json-get message "tool_calls") 0) "function") "arguments")
                                 (json-encode (json-object "path" "x")))
                          (equal (json-get (aref messages 3) "tool_call_id") "call-look"))
                     "The reloaded request contains the complete assistant message before the tool result."))))
  nil)

(-> mistral-provider-test--cache-diagnostics () null)
(defun mistral-provider-test--cache-diagnostics ()
  "Test that lost blocks, stalled reads and omitted counters of the Mistral cache are handled."
  (with-test-environment (("AUTOLITH_MISTRAL_PROVIDER_ENDPOINT" nil))
    (with-test-configuration (configuration)
      (setf (configuration-validation-deferred-p configuration) t
            (config :model-provider configuration) "mistral-test"
            (config :model configuration) "mistral-test")
      (let ((conversation (conversation-create configuration))
            (credentials  (make-instance 'oauth-credentials :access-token "mistral-cache-key"))
            (usage        (prompt-cache-tests--usage 12000 128)))
        (labels ((project (text)
                   "Append TEXT as a user message and return the fingerprints of the next request."
                   (conversation-append-user-message conversation text)
                   (let* ((provider                         (mistral-provider-create configuration))
                          (prefix                           nil)
                          (*provider-cache-request-prefix*  nil)
                          (*provider-cache-prefix-function* (lambda (value) (setf prefix value)))
                          (request                          (provider-request-object
                                                             provider conversation #() :goal-context "temporary")))
                     (provider-cache-prefix-observe provider request :conversation conversation
                                                                     :credentials  credentials)
                     prefix))

                 (cached-tokens (usage)
                   "Return the normalized cache reads of the wire USAGE."
                   (json-get (provider-usage-normalize
                              (provider-usage-complete (mistral-provider-create (configuration-copy configuration))
                                                       usage))
                             "cached_input_tokens")))
          (test-assert (and (eql 0 (cached-tokens (json-object "prompt_tokens" 100)))
                            (eql 64 (cached-tokens (json-object "prompt_tokens" 100 "prompt_tokens_details"
                                                                (json-object "cached_tokens" 64)))))
                       "An omitted counter means that no tokens were read from the cache.")
          (let* ((first    (project "Start."))
                 (second   (project (make-string 20000 :initial-element #\x)))
                 (third    (project "Continue."))
                 (baseline (prompt-cache-baseline-create usage :prefix first)))
            (test-assert (and (eql 64 (getf (prompt-cache-miss-detect
                                             baseline (prompt-cache-tests--usage 12000 64) :prefix second)
                                            :lost-tokens))
                              (null (prompt-cache-miss-detect
                                     baseline (prompt-cache-tests--usage 12000 65) :prefix second)))
                         "The loss of one block of 64 tokens is reported.")
            (let* ((advanced (prompt-cache-baseline-advance baseline usage :prefix second))
                   (miss     (prompt-cache-miss-detect advanced usage :prefix third)))
              (test-assert (and (eq (getf miss :kind) ':stalled)
                                (eql (getf miss :history-growth-characters)
                                     (- (provider-cache-prefix-characters second)
                                        (provider-cache-prefix-characters first))))
                           "Unchanged reads after shared growth are a stall at any message boundary.")
              (test-assert (null (prompt-cache-miss-detect
                                  advanced (prompt-cache-tests--usage 12000 192) :prefix third))
                           "Growing reads are not a stall.")))
          (platform-setenv "AUTOLITH_MISTRAL_PROVIDER_ENDPOINT" "https://proxy.invalid/v1/chat/completions")
          (test-assert (and (null (provider-cache-stall-policy
                                   (mistral-provider-create (configuration-copy configuration))))
                            (null (cached-tokens (json-object "prompt_tokens" 100))))
                       "The cache rules of Mistral do not apply to other endpoints.")))))
  nil)

(-> mistral-provider-test--retries () null)
(defun mistral-provider-test--retries ()
  "Test that permanent request limits are not retried and that Retry-After is respected."
  (with-test-configuration (configuration)
    (let ((provider (mistral-provider-create configuration)))
      (loop for (status headers retryable-p)
              in '((429 (("x-ratelimit-limit-req-minute" . "0")) nil)
                   (429 (("x-ratelimit-limit-req-minute" . "0") ("retry-after" . "5")) nil)
                   (429 (("x-ratelimit-limit-req-minute" . "60")) t)
                   (429 nil t)
                   (503 nil t)
                   (400 nil nil))
            do (test-assert (eq retryable-p (not (null (provider-retryable-status-p provider status headers))))
                            (format nil "Status ~D with the headers ~S has the correct retry class." status headers)))
      (flet ((delay (seconds)
               "Return the delay before the first retry after a failure with Retry-After SECONDS."
               (provider-retry-delay provider 1 (make-condition 'provider-retryable-error
                                                                :message "limited" :retry-after seconds))))
        (test-assert (and (= (delay 90) 90) (<= 1 (delay 0) 2) (<= 1 (delay nil) 2))
                     "The delay is at least the Retry-After time."))))
  nil)

(-> mistral-provider-test--endpoints-and-discovery () null)
(defun mistral-provider-test--endpoints-and-discovery ()
  "Test endpoint overrides, authenticated discovery, and key validation."
  (let* ((configuration (mistral-provider-test--configuration))
         (root          (test-configuration-root configuration))
         (saved-chat    (uiop:getenv "AUTOLITH_MISTRAL_PROVIDER_ENDPOINT"))
         (saved-models  (uiop:getenv "AUTOLITH_MISTRAL_MODELS_ENDPOINT"))
         (observed      nil))
    (unwind-protect
         (progn
           (platform-setenv "AUTOLITH_MISTRAL_PROVIDER_ENDPOINT"
                            "https://chat.mistral.invalid/v1/chat/completions")
           (platform-setenv "AUTOLITH_MISTRAL_MODELS_ENDPOINT"
                            "https://models.mistral.invalid/v1/models")
           (test-assert
            (string= (configuration--provider-endpoint-for "mistral-test")
                     "https://chat.mistral.invalid/v1/chat/completions")
            "Mistral chat endpoint overrides registered metadata")
           (test-assert
            (string= (mistral-models-endpoint)
                     "https://models.mistral.invalid/v1/models")
            "Mistral model discovery has an independent override")
           (api-key-credential-manager-save-key
            (mistral-credential-manager-create configuration)
            "mistral-discovery-key")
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
                         (mistral-provider-test--model-entry
                          '("mistral-small-latest" "mistral-small-2603")
                          "completion_chat" "function_calling" "reasoning")
                         (mistral-provider-test--model-entry
                          "mistral-large-4-0" "completion_chat" "function_calling" "reasoning")
                         (mistral-provider-test--model-entry
                          "mistral-future" "completion_chat" "function_calling" "reasoning")
                         (mistral-provider-test--model-entry
                          "mistral-tools" "completion_chat" "function_calling")
                         (mistral-provider-test--model-entry "mistral-chat" "completion_chat")
                         (mistral-provider-test--model-entry "codestral-embed")
                         (json-object "id" "mistral-incomplete"))))
                      200
                      nil))))
            (lambda ()
                (test-assert
                 (equal (mistral--fetch-models configuration)
                        '((:name "mistral-small-latest" :context-window 32000 :reasoning-efforts ("none" "high"))
                          (:name "mistral-large-4-0" :context-window 32000 :reasoning-efforts ("low" "medium" "high"))
                          (:name "mistral-future" :context-window 32000 :reasoning-efforts ("none"))
                          (:name "mistral-tools" :context-window 32000 :reasoning-efforts ("none"))))
                 "Mistral fetches the models that support chat and function calls with their known efforts")
             (mistral-validate-api-key "mistral-validation-key")))
           (test-assert
            (and (= (length observed) 2)
                 (every
                  (lambda (request)
                    (string= (first request)
                             "https://models.mistral.invalid/v1/models"))
                  observed)
                 (some
                  (lambda (request)
                    (equal (rest (assoc "Authorization" (second request)
                                        :test #'string=))
                           "Bearer mistral-discovery-key"))
                  observed)
                 (some
                  (lambda (request)
                    (equal (rest (assoc "Authorization" (second request)
                                        :test #'string=))
                           "Bearer mistral-validation-key"))
                  observed))
            "Mistral discovery and validation use the configured endpoint and key"))
      (mistral-provider-test--restore-environment
       "AUTOLITH_MISTRAL_PROVIDER_ENDPOINT" saved-chat)
      (mistral-provider-test--restore-environment
       "AUTOLITH_MISTRAL_MODELS_ENDPOINT" saved-models)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-mistral-provider () null)
(defun test-mistral-provider ()
  "Run the offline Mistral provider tests."
  (let ((registry-snapshot (provider--registry-snapshot)))
    (unwind-protect
         (progn
           (register-provider
            "mistral-test"
            :family   ':mistral
            :protocol ':chat-completions
            :models   '((:name "mistral-test" :output-limit 256 :reasoning-efforts ("low" "high" "max"))
                        "mistral-default"
                        (:name "mistral-plain" :reasoning-efforts ("none")))
            :endpoint *mistral-chat-completions-endpoint*
            :factory  (partial #'provider-family-create ':mistral)
            :source   ':runtime)
           (mistral-provider-test--credentials)
           (mistral-provider-test--request-fields)
           (mistral-provider-test--thinking-replay)
           (mistral-provider-test--cache-diagnostics)
           (mistral-provider-test--retries)
           (mistral-provider-test--endpoints-and-discovery))
      (provider--registry-restore registry-snapshot)))
  nil)
