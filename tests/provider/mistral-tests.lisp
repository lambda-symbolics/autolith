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

(-> mistral-provider-test--model-entry (string &rest t) json-object)
(defun mistral-provider-test--model-entry (name &rest capabilities)
  "Return the entry for the model NAME, which supports CAPABILITIES, in a model list."
  (json-object "id" name "max_context_length" 32000
               "capabilities" (loop with object = (json-object "vision" (json-false))
                                    for capability in capabilities
                                    do (setf (gethash capability object) t)
                                    finally (return object))))

(-> mistral-provider-test--provider () null)
(defun mistral-provider-test--provider ()
  "Test Mistral's output-token request field."
  (let* ((configuration (mistral-provider-test--configuration))
         (root          (test-configuration-root configuration))
         (provider      (mistral-provider-create configuration))
         (conversation
           (conversation-create configuration :identifier "mistral-request")))
    (unwind-protect
         (progn
           (conversation-append-user-message conversation "Hello Mistral.")
           (let ((*provider-maximum-output-tokens* 321))
             (multiple-value-bind (request delivery)
                 (provider-request-object provider conversation (json-array)
                                          :goal-context nil
                                          :compaction-p nil)
               (declare (ignore delivery))
              (test-assert
               (= (json-get request "max_tokens") 321)
               "Mistral requests include max_tokens")
              (test-assert
               (null (json-get request "max_completion_tokens"))
               "Mistral requests omit max_completion_tokens"))))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> mistral-provider-test--cache-diagnostics () null)
(defun mistral-provider-test--cache-diagnostics ()
  "Test that lost cache blocks and stalled cache reads of Mistral are detected."
  (with-test-environment (("AUTOLITH_MISTRAL_PROVIDER_ENDPOINT" nil))
    (with-test-configuration (configuration)
      (setf (configuration-validation-deferred-p configuration) t
            (config :model-provider configuration) "mistral-test"
            (config :model configuration) "mistral-test")
      (let ((conversation (conversation-create configuration))
            (credentials  (make-instance 'oauth-credentials :access-token "mistral-cache-key"))
            (usage        (prompt-cache-tests--usage 12000 1024)))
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
                     prefix)))
          (let* ((first    (project "Start."))
                 (second   (project (make-string 20000 :initial-element #\x)))
                 (third    (project "Continue."))
                 (baseline (prompt-cache-baseline-create usage :prefix first)))
            (test-assert (and (eql 64 (getf (prompt-cache-miss-detect
                                             baseline (prompt-cache-tests--usage 12000 960) :prefix second)
                                            :lost-tokens))
                              (null (prompt-cache-miss-detect
                                     baseline (prompt-cache-tests--usage 12000 961) :prefix second)))
                         "The loss of one block of 64 tokens is reported.")
            (let* ((advanced (prompt-cache-baseline-advance baseline usage :prefix second))
                   (miss     (prompt-cache-miss-detect advanced usage :prefix third)))
              (test-assert (and (eq (getf miss :kind) ':stalled)
                                (eql (getf miss :history-growth-characters)
                                     (- (provider-cache-prefix-characters second)
                                        (provider-cache-prefix-characters first))))
                           "Unchanged reads after shared growth are a stall at any message boundary.")
              (test-assert (null (prompt-cache-miss-detect
                                  advanced (prompt-cache-tests--usage 12000 1088) :prefix third))
                           "Growing reads are not a stall."))))
        (platform-setenv "AUTOLITH_MISTRAL_PROVIDER_ENDPOINT" "https://proxy.invalid/v1/chat/completions")
        (test-assert (null (provider-cache-stall-policy
                            (mistral-provider-create (configuration-copy configuration))))
                     "The cache policy does not apply to other endpoints."))))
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
                          "mistral-small-latest" "completion_chat" "function_calling" "reasoning")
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
                        '((:name "mistral-small-latest" :context-window 32000)
                          (:name "mistral-tools" :context-window 32000 :reasoning-efforts ("none"))))
                 "Mistral fetches the models that support chat and function calls")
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
            :models   '("mistral-test")
            :endpoint *mistral-chat-completions-endpoint*
            :factory  #'provider--mistral-registration-factory
            :source   ':runtime)
           (mistral-provider-test--credentials)
           (mistral-provider-test--provider)
           (mistral-provider-test--cache-diagnostics)
           (mistral-provider-test--endpoints-and-discovery))
      (provider--registry-restore registry-snapshot)))
  nil)
