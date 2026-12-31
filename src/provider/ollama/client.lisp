(in-package #:autolith)

;;;; -- Ollama Cloud --

(defparameter *ollama-cloud-api-base-url* "https://ollama.com/api"
  "The hosted Ollama API base URL.")

(-> ollama-cloud--validate-api-key (string) null)
(defun ollama-cloud--validate-api-key (key)
  "Validate KEY with the authenticated Ollama Cloud balance endpoint."
  (api-key-validate-probe
   "Ollama Cloud"
   (lambda ()
     (handler-case
         (cl-llm-provider-api:ollama-account-balance
          (make-instance 'cl-llm-provider-api:ollama-cloud-provider
                         :base-url *ollama-cloud-api-base-url*)
          :api-key key)
       (provider-unauthorized ()
         (error 'authentication-error :message "Ollama Cloud rejected the entered API key."))
       (provider-error (condition)
         (let ((status (provider-error-status condition)))
           (error 'authentication-error
                  :message (if status
                               (format nil "Ollama Cloud could not validate the API key (HTTP ~D)." status)
                               "Ollama Cloud could not validate the API key. Check the network."))))))))

(define-static-api-key-provider ollama-cloud
  :display-name         "Ollama Cloud"
  :environment-variable "OLLAMA_API_KEY"
  :login-hint           "run autolith auth ollama-cloud"
  :validate-function    ollama-cloud--validate-api-key)

(defclass ollama-cloud-provider
    (session-preserving-provider-mixin cl-llm-provider-api:ollama-cloud-provider)
  ()
  (:documentation "An authenticated Autolith adapter for the native hosted Ollama API."))

(defmethod provider-family ((provider ollama-cloud-provider))
  "Identify the hosted Ollama family for conversation projection."
  (declare (ignore provider))
  ':ollama-cloud)

(defmethod provider-account-label ((provider ollama-cloud-provider))
  "Name the hosted Ollama service in credential diagnostics."
  (declare (ignore provider))
  "Ollama Cloud")

(defmethod provider-family-create ((family (eql ':ollama-cloud)) (configuration configuration)
                                   &key reasoning-summaries-p)
  "Create a provider for CONFIGURATION without acquiring credentials or a model."
  (declare (ignore family reasoning-summaries-p))
  (make-instance 'ollama-cloud-provider
                 :base-url           *ollama-cloud-api-base-url*
                 :configuration      configuration
                 :credential-manager (ollama-cloud-credential-manager-create configuration)
                 :session-id         (make-identifier)))

(defmethod provider-authenticate ((provider ollama-cloud-provider) &key stream open-browser-p)
  "Prompt for, validate, and save an Ollama Cloud API key."
  (declare (ignore open-browser-p))
  (ollama-cloud-api-key-login (provider-credential-manager provider) :stream (or stream *standard-output*)))

(-> ollama-cloud-client (ollama-cloud-provider) cl-llm-provider-api:ollama-cloud-provider)
(defun ollama-cloud-client (provider)
  "Return the native API client of PROVIDER. The client does not hold a request key."
  provider)

(-> ollama-cloud-call-with-client (ollama-cloud-provider function) *)
(defun ollama-cloud-call-with-client (provider function)
  "Call FUNCTION with the native client and request-local key of PROVIDER."
  (with-credentials (credentials (provider-credential-manager provider))
    (let* ((*provider-active-credential-values* (oauth-credentials-secret-values credentials))
           (*provider-active-credential-redaction-marker*
             (safe-redaction-marker *provider-credential-redaction-marker*
                                    *provider-active-credential-values*)))
      (funcall function (ollama-cloud-client provider) (oauth-credentials-access-token credentials)))))


;;;; -- Model Discovery --

(-> ollama-cloud--model-usable-p (t) boolean)
(defun ollama-cloud--model-usable-p (capabilities)
  "Return false only when CAPABILITIES rule out chat completion or tools."
  (or (not (typep capabilities 'sequence))
      (null capabilities)
      (and (find "completion" capabilities :test #'equal)
           (find "tools" capabilities :test #'equal)
           t)))

(-> ollama-cloud--context-window (t) (option (integer 1)))
(defun ollama-cloud--context-window (information)
  "Return the positive context window advertised in INFORMATION, or NIL."
  (when (json-object-p information)
    (let* ((architecture (json-get information "general.architecture"))
           (length       (and (non-empty-string-p architecture)
                              (json-get information (concatenate 'string architecture ".context_length")))))
      (when (typep length '(integer 1))
        length))))

(-> ollama-cloud--model-spec (list t) (option list))
(defun ollama-cloud--model-spec (spec detail)
  "Enrich one catalog SPEC from /show DETAIL and omit known unusable models."
  (let* ((decoded      (and detail (cl-llm-provider-api:ollama-decode-model-detail detail)))
         (capabilities (getf decoded :capabilities)))
    (when (ollama-cloud--model-usable-p capabilities)
      (let ((window   (and detail (ollama-cloud--context-window (json-get detail "model_info"))))
            (thinking (getf decoded :thinking-values)))
        (append (list :reasoning-efforts (cons "default" (mapcar #'first thinking))
                      :thinking-values   thinking)
                (when window (list :context-window window))
                spec)))))

(-> ollama-cloud--fetch-models (configuration) list)
(defun ollama-cloud--fetch-models (configuration)
  "Discover Ollama Cloud models and their advertised capabilities for CONFIGURATION."
  (ollama-cloud-call-with-client
   (provider-family-create ':ollama-cloud configuration)
   (lambda (client key)
     (handler-case
         (loop for spec in (cl-llm-provider-api:ollama-decode-models
                            (cl-llm-provider-api:ollama-list-models client :api-key key))
               for name = (getf spec :name)
               for detail =
               (handler-case
                   (cl-llm-provider-api:ollama-show-model client name :api-key key)
                 (provider-error (condition)
                   (unless (eql (provider-error-status condition) 404)
                     (error condition))))
               for model = (ollama-cloud--model-spec spec detail)
               when model collect model)
       (provider-unauthorized ()
         (error 'authentication-error
                :message "Ollama Cloud rejected the current API key. Run autolith auth ollama-cloud."))))))


;;;; -- Chat Requests --

(-> ollama-cloud--wire-thinking (configuration) (or null string (eql t) (eql :json-false)))
(defun ollama-cloud--wire-thinking (configuration)
  "Return the exact advertised think value for CONFIGURATION, or NIL to leave it to Ollama."
  (let* ((metadata (provider-model-for (config :model configuration) :provider "ollama-cloud"))
         (options  (and metadata (cl-llm-provider-api:provider-model-thinking-values metadata)))
         (value    (rest (assoc (config :reasoning-effort configuration) options :test #'string=))))
    (case value
      (:on
       t)
      (:off
       ':json-false)
      (otherwise
       value))))

(defmethod provider-request-object
    ((provider ollama-cloud-provider) (conversation conversation)
     (tool-namespaces vector) &key goal-context compaction-p)
  "Encode Autolith history, context and tools as a native Ollama request."
  (let* ((configuration (provider-configuration provider))
         (delivery      (unless compaction-p
                          (context-resolve-request configuration conversation tool-namespaces
                                                   :goal-context goal-context)))
         (thinking      (ollama-cloud--wire-thinking configuration)))
    (multiple-value-bind (history durable)
        (with-recursive-lock-held ((conversation-append-lock conversation))
          (values (provider-history-items provider conversation :include-ephemeral-p (not compaction-p))
                  (provider-history-items provider conversation :include-ephemeral-p nil)))
      (multiple-value-bind (shared items) (provider-shared-items-split history durable)
        (multiple-value-bind (turn-context request-context) (context-delivery-suffix delivery)
          (values
           (provider-request-object
            provider
            (make-instance 'cl-llm-provider-api:wire-request
                           :model   (config :model configuration)
                           :items   items
                           :prefix  (list (provider-system-prompt provider configuration))
                           :suffix  (if compaction-p
                                        (list *compaction-instructions*)
                                        (append (list goal-context) turn-context (list request-context)))
                           :options (append (list :shared-items          shared
                                                  :durable-items         durable
                                                  :tool-choice           *provider-tool-choice*
                                                  :maximum-output-tokens (provider-output-ceiling provider))
                                            (when thinking
                                              (list :think thinking))))
            tool-namespaces :compaction-p compaction-p)
           delivery))))))

(defmethod provider-open-response-stream ((provider ollama-cloud-provider) (request hash-table)
                                          &key credentials conversation)
  "Open a native NDJSON chat stream using the current request credential."
  (declare (ignore conversation))
  (cl-llm-provider-api:ollama-open-response-stream
   (ollama-cloud-client provider) request :api-key (oauth-credentials-access-token credentials)))
