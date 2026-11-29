(in-package #:autolith)

;;;; -- Built-in Provider Registrations --

(-> provider--codex-registration-factory
    (configuration &key (:reasoning-summaries-p boolean))
    model-provider)
(defun provider--codex-registration-factory (configuration &key reasoning-summaries-p)
  "Create the built-in ChatGPT provider."
  (provider-family-create ':codex
                           configuration
                           :reasoning-summaries-p reasoning-summaries-p))

(-> provider--grok-registration-factory
    (configuration &key (:reasoning-summaries-p boolean))
    model-provider)
(defun provider--grok-registration-factory (configuration &key reasoning-summaries-p)
  "Create the built-in Grok provider."
  (declare (ignore reasoning-summaries-p))
  (provider-family-create ':grok configuration))

(-> provider--gemini-registration-factory
    (configuration &key (:reasoning-summaries-p boolean))
    model-provider)
(defun provider--gemini-registration-factory
    (configuration &key reasoning-summaries-p)
  "Create the built-in Gemini Code Assist subscription provider."
  (declare (ignore reasoning-summaries-p))
  (gemini-code-assist-provider-create configuration))

(-> provider--nous-registration-factory
    (configuration &key (:reasoning-summaries-p boolean))
    model-provider)
(defun provider--nous-registration-factory
    (configuration &key reasoning-summaries-p)
  "Create the built-in Nous Research provider."
  (declare (ignore reasoning-summaries-p))
  (provider-family-create ':nous configuration))

(-> provider--fireworks-registration-factory
    (configuration &key (:reasoning-summaries-p boolean))
    model-provider)
(defun provider--fireworks-registration-factory
    (configuration &key reasoning-summaries-p)
  "Create the built-in Fireworks provider."
  (declare (ignore reasoning-summaries-p))
  (provider-family-create ':fireworks configuration))

(-> provider--opencode-registration-factory
    (configuration &key (:reasoning-summaries-p boolean))
    model-provider)
(defun provider--opencode-registration-factory
    (configuration &key reasoning-summaries-p)
  "Create the built-in OpenCode provider."
  (declare (ignore reasoning-summaries-p))
  (provider-family-create ':opencode configuration))

(-> provider--opencode-zen-registration-factory
    (configuration &key (:reasoning-summaries-p boolean)) model-provider)
(defun provider--opencode-zen-registration-factory
    (configuration &key reasoning-summaries-p)
  "Create the built-in OpenCode Zen provider."
  (provider-family-create ':opencode-zen configuration
                          :reasoning-summaries-p reasoning-summaries-p))

(-> provider--openrouter-registration-factory
    (configuration &key (:reasoning-summaries-p boolean))
    model-provider)
(defun provider--openrouter-registration-factory
    (configuration &key reasoning-summaries-p)
  "Create the built-in OpenRouter provider."
  (declare (ignore reasoning-summaries-p))
  (provider-family-create ':openrouter configuration))

(-> provider--mistral-registration-factory
    (configuration &key (:reasoning-summaries-p boolean))
    model-provider)
(defun provider--mistral-registration-factory
    (configuration &key reasoning-summaries-p)
  "Create the built-in Mistral provider."
  (declare (ignore reasoning-summaries-p))
  (provider-family-create ':mistral configuration))

(-> provider--anthropic-registration-factory
    (configuration &key (:reasoning-summaries-p boolean))
    model-provider)
(defun provider--anthropic-registration-factory
    (configuration &key reasoning-summaries-p)
  "Create the built-in Anthropic provider."
  (declare (ignore reasoning-summaries-p))
  (provider-family-create ':anthropic configuration))


;; ChatGPT subscription metadata: https://github.com/openai/codex,
;; codex-rs/models-manager/models.json at c465563aa9626d99420062135b187d299f904f81.
;; GPT-6.2 IDs: https://openai.com/index/introducing-gpt-6-2-astra-sol/
;; They are absent from Codex catalog 7457b7268fe109e5387bf0eac80ef4acd7c31365;
;; use their predecessors' subscription context and reasoning defaults.
(defparameter *codex-models*
  '((:name              "gpt-6.1-sol"
     :context-window    272000
     :reasoning-efforts ("low" "medium" "high" "xhigh" "max" "ultra"))
    (:name              "gpt-6.2-astra"
     :context-window    272000
     :reasoning-efforts ("low" "medium" "high" "xhigh" "max" "ultra"))
    (:name              "gpt-6.2-sol"
     :context-window    272000
     :reasoning-efforts ("low" "medium" "high" "xhigh" "max" "ultra"))
    (:name              "gpt-6.1-terra"
     :context-window    272000
     :reasoning-efforts ("low" "medium" "high" "xhigh" "max" "ultra"))
    (:name              "gpt-6-astra"
     :context-window    272000
     :reasoning-efforts ("low" "medium" "high" "xhigh" "max" "ultra"))
    (:name              "gpt-6-sol"
     :context-window    272000
     :reasoning-efforts ("low" "medium" "high" "xhigh" "max" "ultra"))
    (:name              "gpt-6-luna"
     :context-window    272000
     :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
    (:name              "gpt-5.6-sol"
     :context-window    272000
     :reasoning-efforts ("low" "medium" "high" "xhigh" "max" "ultra"))
    (:name              "gpt-5.6-luna"
     :context-window    272000
     :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
    (:name              "gpt-5.6-terra"
     :context-window    272000
     :reasoning-efforts ("low" "medium" "high" "xhigh" "max" "ultra")))
  "Codex subscription defaults, independent of public OpenAI API metadata.

gpt-6.1-terra is not yet in that catalog; it takes gpt-5.6-terra's window and
efforts until upstream publishes its entry.")

(register-provider
 "chatgpt"
 :description "ChatGPT Codex subscription"
 :family      ':codex
 :protocol    ':responses
 :models      *codex-models*
 :factory     #'provider--codex-registration-factory
 :source      ':builtin)

(-> provider-codex-context-window-for
    (string &key (:provider (option string)))
    (option integer))
(defun provider-codex-context-window-for (model &key provider)
  "Return Codex's default window for a known built-in ChatGPT MODEL, or NIL."
  (multiple-value-bind (identifier registration)
      (provider--resolve-model-metadata model :provider provider)
    (when (and registration
               (eq (provider-registration-source registration) ':builtin)
               (equal (provider-registration-name registration) "chatgpt"))
      (getf (find identifier *codex-models*
                  :key (lambda (spec) (getf spec :name)) :test #'string=)
            :context-window))))

(register-provider
 "openai-api"
 :description              "OpenAI API (pay-per-token)"
 :family                   ':openai-api
 :protocol                 ':responses
 :endpoint                 "https://api.openai.com/v1/responses"
 :model-discovery          #'openai-api--fetch-models
 :model-discovery-endpoint "https://api.openai.com/v1/models"
 :factory                  #'openai-api--registration-factory
 :source                   ':builtin)

(register-provider
 "gemini"
 :description "Gemini Code Assist subscription"
 :family      ':gemini-code-assist
 :protocol    ':gemini-code-assist
 :models      *gemini-code-assist-models*
 :factory     #'provider--gemini-registration-factory
 :endpoint    *gemini-code-assist-endpoint*
 :source      ':builtin)

(register-provider
 "grok"
 :description "Grok subscription"
 :family      ':grok
 :protocol    ':responses
 :models      '((:name "grok-4.7" :context-window 500000
                 :reasoning-efforts ("low" "medium" "high" "xhigh"))
                (:name "grok-4.6" :context-window 500000)
                (:name "grok-4.5" :context-window 500000))
 :factory     #'provider--grok-registration-factory
 :source      ':builtin)

(register-provider
 "nous"
 :description                       "Nous Research subscription"
 :family                            ':nous
 :protocol                          ':chat-completions+messages
 :endpoint                          (nous-chat-completions-endpoint)
 :factory                           #'provider--nous-registration-factory
 :model-discovery                   #'nous--fetch-models
 :model-discovery-endpoint          (nous-models-endpoint)
 :model-discovery-endpoint-resolver #'nous-models-endpoint
 :source                            ':builtin)

(register-provider
 "fireworks"
 :description "Fireworks AI"
 :family      ':fireworks
 :protocol    ':responses
 :models      '((:name           "accounts/fireworks/models/kimi-k3"
                 :context-window 1048576)
                ;; Fireworks advertises a 262k token context window.
                (:name              "accounts/fireworks/models/qwen3p7-plus"
                 :context-window    262144
                 :reasoning-efforts ("none")))
 :factory     #'provider--fireworks-registration-factory
 :endpoint    *fireworks-responses-endpoint*
 :source      ':builtin)

(register-provider
 "anthropic"
 :description "Anthropic API (pay-per-token)"
 :family      ':anthropic
 :protocol    ':messages
 :models      '((:name "claude-fable-5-2" :context-window 1000000
                 :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
                (:name "claude-opus-5-5" :context-window 1000000
                 :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
                (:name "claude-sonnet-5-5" :context-window 1000000
                 :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
                (:name "claude-haiku-5-5" :context-window 1000000
                 :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
                (:name "claude-opus-5" :context-window 200000
                 :reasoning-efforts ("low" "medium" "high"))
                (:name "claude-sonnet-5" :context-window 200000
                 :reasoning-efforts ("low" "medium" "high"))
                (:name "claude-haiku-4-5-20251001" :context-window 200000
                 :reasoning-efforts ("low" "medium" "high")))
 :factory     #'provider--anthropic-registration-factory
 :endpoint    *anthropic-messages-endpoint*
 :source      ':builtin)

(register-provider
 "opencode-go"
 :description                       "OpenCode Go"
 :family                            ':opencode
 :protocol                          ':chat-completions
 :endpoint                          *opencode-chat-completions-endpoint*
 :factory                           #'provider--opencode-registration-factory
 :model-discovery                   #'opencode--fetch-models
 :model-discovery-endpoint          *opencode-models-endpoint*
 :model-discovery-endpoint-resolver #'opencode-models-endpoint
 :source                            ':builtin)


(register-provider
 "opencode-zen"
 :description                       "OpenCode Zen (pay-per-token)"
 :family                            ':opencode-zen
 :protocol                          ':chat-completions
 :endpoint                          *opencode-zen-chat-completions-endpoint*
 :factory                           #'provider--opencode-zen-registration-factory
 :model-discovery                   #'opencode-zen--fetch-models
 :model-discovery-endpoint          *opencode-zen-models-endpoint*
 :model-discovery-endpoint-resolver #'opencode-zen-models-endpoint
 :source                            ':builtin)

(register-provider
 "openrouter"
 :description                       "OpenRouter (pay-per-token)"
 :family                            ':openrouter
 :protocol                          ':chat-completions
 :endpoint                          *openrouter-chat-completions-endpoint*
 :factory                           #'provider--openrouter-registration-factory
 :model-discovery                   #'openrouter--fetch-models
 :model-discovery-endpoint          *openrouter-models-endpoint*
 :model-discovery-endpoint-resolver #'openrouter-models-endpoint
 :source                            ':builtin)

(register-provider
 "mistral"
 :description                       "Mistral AI"
 :family                            ':mistral
 :protocol                          ':chat-completions
 :endpoint                          *mistral-chat-completions-endpoint*
 :factory                           #'provider--mistral-registration-factory
 :model-discovery                   #'mistral--fetch-models
 :model-discovery-endpoint          *mistral-models-endpoint*
 :model-discovery-endpoint-resolver #'mistral-models-endpoint
 :source                            ':builtin)

(register-provider
 "vertex-gemini"
 :description "Gemini on Google Vertex AI"
 :family      ':gemini
 :protocol    ':gemini-generate-content
 :models      '((:name "gemini-3.5-flash" :context-window 1048576)
                (:name "gemini-3.1-pro-preview" :context-window 1048576))
 :factory     #'vertex-gemini-provider-create
 :endpoint    "https://aiplatform.googleapis.com"
 :source      ':builtin)

(register-provider
 "vertex-anthropic"
 :description "Claude on Google Vertex AI"
 :family      ':anthropic
 :protocol    ':messages
 :models      '((:name "claude-opus-5-5" :context-window 1000000)
                (:name "claude-sonnet-4-6" :context-window 1000000)
                (:name "claude-haiku-4-5@20251001" :context-window 200000))
 :factory     #'vertex-anthropic-provider-create
 :endpoint    "https://aiplatform.googleapis.com"
 :source      ':builtin)

;; Model identifiers: https://platform.claude.com/docs/en/build-with-claude/claude-in-amazon-bedrock
;; Inference profiles and context windows:
;; https://platform.claude.com/docs/en/build-with-claude/claude-on-amazon-bedrock-legacy
;; A bare identifier goes to the bedrock-mantle endpoint. An inference profile
;; goes to the bedrock-runtime endpoint, which alone serves its model.
(register-provider
 "bedrock"
 :description "Claude on Amazon Bedrock"
 :family      ':anthropic
 :protocol    ':messages
 :models      '((:name "anthropic.claude-opus-5-5" :context-window 1000000
                 :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
                (:name "anthropic.claude-sonnet-5-5" :context-window 1000000
                 :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
                (:name "anthropic.claude-haiku-5-5" :context-window 1000000
                 :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
                (:name "global.anthropic.claude-fable-5-2" :context-window 1000000
                 :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
                (:name "anthropic.claude-fable-5-1" :context-window 1000000
                 :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
                (:name "anthropic.claude-fable-5" :context-window 1000000
                 :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
                (:name "anthropic.claude-opus-5" :context-window 1000000
                 :reasoning-efforts ("low" "medium" "high"))
                (:name "anthropic.claude-sonnet-5" :context-window 1000000
                 :reasoning-efforts ("low" "medium" "high"))
                (:name "anthropic.claude-opus-4-8" :context-window 1000000
                 :reasoning-efforts ("none"))
                (:name "anthropic.claude-opus-4-7" :context-window 1000000
                 :reasoning-efforts ("none"))
                (:name "global.anthropic.claude-opus-4-6-v1" :context-window 1000000
                 :reasoning-efforts ("none"))
                (:name "global.anthropic.claude-sonnet-4-6" :context-window 1000000
                 :reasoning-efforts ("none"))
                (:name "anthropic.claude-haiku-4-5" :context-window 200000
                 :reasoning-efforts ("low" "medium" "high")))
 :factory     #'bedrock-provider-create
 :endpoint    "https://bedrock-mantle.{region}.api.aws"
 :source      ':builtin)
