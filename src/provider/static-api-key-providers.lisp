(in-package #:autolith)

;;;; -- Built-in Static API-Key Providers --

(define-static-api-key-provider anthropic
  :display-name         "Anthropic"
  :environment-variable "ANTHROPIC_API_KEY"
  :models-endpoint      *anthropic-models-endpoint*
  :key-headers          (lambda (key)
                          (list (cons "x-api-key" key)
                                (cons "anthropic-version" *anthropic-api-version*)
                                (cons "User-Agent" (provider-user-agent)))))

(define-static-api-key-provider openrouter
  :display-name         "OpenRouter"
  :environment-variable "OPENROUTER_API_KEY"
  :models-endpoint      (openrouter-models-endpoint)
  :key-headers          (lambda (key)
                          (list (cons "Authorization" (concatenate 'string "Bearer " key)))))

(define-static-api-key-provider mistral
  :display-name         "Mistral"
  :environment-variable "MISTRAL_API_KEY"
  :models-endpoint      (mistral-models-endpoint)
  :key-headers          (lambda (key)
                          (list (cons "Authorization" (concatenate 'string "Bearer " key)))))

(define-static-api-key-provider opencode
  :display-name         "OpenCode Go"
  :environment-variable "OPENCODE_API_KEY"
  :source-class         autolith-credential-source
  :source-path          (configuration-opencode-auth-path configuration)
  :login-hint           "run autolith auth opencode-go")

(define-static-api-key-provider opencode-zen
  :display-name         "OpenCode Zen"
  :environment-variable "OPENCODE_ZEN_API_KEY"
  :source-class         autolith-credential-source
  :source-path          (configuration-opencode-zen-auth-path configuration)
  :login-hint           "run autolith auth opencode-zen")
