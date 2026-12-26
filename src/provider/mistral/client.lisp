(in-package #:autolith)

;;;; -- Mistral API Provider --

(defclass mistral-api-key-provider (openai-compatible-provider)
  ()
  (:documentation
   "A static API key client for the Mistral Chat Completions API."))

(defmethod provider-account-label ((provider mistral-api-key-provider))
  "Name the Mistral account service in user-visible failures."
  (declare (ignore provider))
  "Mistral")

(defmethod provider-family ((provider mistral-api-key-provider))
  "Return the Mistral model family."
  (declare (ignore provider))
  ':mistral)

(defmethod openai-compatible-provider-output-ceiling-field
    ((provider mistral-api-key-provider))
  "Use Mistral's documented output limit field."
  (declare (ignore provider))
  "max_tokens")

(defmethod provider-family-create
    ((family (eql ':mistral))
     (configuration configuration)
     &key reasoning-summaries-p)
  "Create the Mistral API key provider."
  (declare (ignore family reasoning-summaries-p))
  (mistral-provider-create configuration))

(-> mistral-provider-create (configuration) mistral-api-key-provider)
(defun mistral-provider-create (configuration)
  "Create the Mistral API key provider for CONFIGURATION."
  (make-instance
   'mistral-api-key-provider
   :configuration      configuration
   :credential-manager (mistral-credential-manager-create configuration)
   :session-id         (make-identifier)
   :display-name       "Mistral"
   :family             ':mistral))

(defmethod provider-authenticate ((provider mistral-api-key-provider)
                                  &key stream open-browser-p)
  "Prompt for, validate, and save the Mistral API key."
  (declare (ignore open-browser-p))
  (mistral-api-key-login (provider-credential-manager provider)
                         :stream (or stream *standard-output*)))


;;;; -- Model Discovery --

(-> mistral--agent-model-p (json-object) boolean)
(defun mistral--agent-model-p (entry)
  "Return true if the Mistral model in ENTRY supports Chat Completions and function calls."
  (let ((capabilities (json-get entry "capabilities")))
    (and (json-object-p capabilities)
         (json-true-p (json-get capabilities "completion_chat"))
         (json-true-p (json-get capabilities "function_calling")))))

(-> mistral--model-properties (json-object) list)
(defun mistral--model-properties (entry)
  "Return the effort none for the Mistral model in ENTRY if the model does not reason.

Mistral does not list the efforts of reasoning models. NIL is returned for these
models."
  (unless (json-true-p (json-get (json-get entry "capabilities") "reasoning"))
    (list :reasoning-efforts (list "none"))))

(-> mistral--fetch-models (configuration) list)
(defun mistral--fetch-models (configuration)
  "Discover Mistral models that support Chat Completions and function calls."
  (openai-compatible--fetch-models
   configuration
   :provider-name      "Mistral"
   :endpoint           (mistral-models-endpoint)
   :credential-manager (mistral-credential-manager-create configuration)
   :entry-predicate    #'mistral--agent-model-p
   :entry-properties   #'mistral--model-properties))
