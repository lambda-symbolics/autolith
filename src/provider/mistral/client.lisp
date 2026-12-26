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

(defmethod openai-compatible-provider-reasoning-parameter ((provider mistral-api-key-provider))
  "Return the field for the reasoning effort, or NIL if the model has no selectable effort."
  (let* ((configuration (provider-configuration provider))
         (efforts       (provider-model-reasoning-efforts-for
                         (config :model configuration)
                         :provider (config :model-provider configuration))))
    (when (set-difference efforts '("none") :test #'string=)
      "reasoning_effort")))

(defmethod provider-request-object :around
    ((provider mistral-api-key-provider)
     (conversation conversation)
     (tool-namespaces vector)
     &key goal-context compaction-p)
  "Add the prompt cache key of CONVERSATION and translate the reasoning effort."
  (declare (ignore goal-context compaction-p))
  (multiple-value-bind (request delivery)
      (call-next-method)
    (setf (gethash "prompt_cache_key" request) (conversation-prompt-cache-key conversation))
    (when (json-get request "reasoning_effort")
      (setf (gethash "reasoning_effort" request)
            (configuration-wire-effort (provider-configuration provider))))
    (values request delivery)))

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


;;;; -- Retries --

;;; The rate limits are described at
;;; https://docs.mistral.ai/resources/error-glossary.

(defmethod provider-retryable-status-p ((provider mistral-api-key-provider) (status integer) headers)
  "Return false for a request limit of zero, because a retry cannot succeed."
  (and (not (and (= status 429)
                 (equal (response-header headers "x-ratelimit-limit-req-minute") "0")))
       (call-next-method)))

(defmethod provider-retry-delay ((provider mistral-api-key-provider) retry-number condition)
  "Return the backoff delay for RETRY-NUMBER, or the Retry-After time of CONDITION if it is longer."
  (declare (ignore retry-number))
  (max (call-next-method) (or (provider-error-retry-after condition) 0)))


;;;; -- Prompt Cache --

;;; The cache is described at
;;; https://docs.mistral.ai/inference/conversations/advanced/prompt-caching.

(defmethod provider-prompt-cache-block-tokens ((provider mistral-api-key-provider))
  "Return the documented size of the cache blocks of Mistral."
  (declare (ignore provider))
  64)

(-> mistral--public-endpoint-p (mistral-api-key-provider) boolean)
(defun mistral--public-endpoint-p (provider)
  "Return true if PROVIDER sends requests to the public Mistral endpoint."
  (equal (config :provider-endpoint (provider-configuration provider))
         *mistral-chat-completions-endpoint*))

(defmethod provider-usage-complete ((provider mistral-api-key-provider) usage)
  "Add zero cached tokens to the USAGE of the public endpoint if the counter is missing.

Mistral can omit the counter if no tokens were read from the cache."
  (if (and (mistral--public-endpoint-p provider)
           (json-object-p usage)
           (not (json-get (provider-usage-normalize usage) "cached_input_tokens")))
      (let ((details (json-get usage "prompt_tokens_details"))
            (usage   (json-object-copy usage)))
        (setf details (if (json-object-p details) (json-object-copy details) (json-object))
              (gethash "cached_tokens" details) 0
              (gethash "prompt_tokens_details" usage) details)
        usage)
      usage))

(defmethod provider-cache-stall-policy ((provider mistral-api-key-provider))
  "Return the policy for the public Mistral endpoint, or NIL for other endpoints.

A request can read all complete blocks at the start of the prompt that are also
in an earlier prompt."
  (when (mistral--public-endpoint-p provider)
    ':mistral-prefix-blocks-v1))

(defmethod provider-cache-stall-evidence
    ((provider mistral-api-key-provider) request wire &key conversation credentials)
  "Return the durable messages of WIRE as evidence for the cache policy of Mistral."
  (declare (ignore request conversation))
  (let ((policy (provider-cache-stall-policy provider)))
    (when (and policy credentials)
      (list :state        ':mapped
            :policy       policy
            :minimum-read (provider-prompt-cache-block-tokens provider)
            :account      (first (provider-cache-prefix--entry (oauth-credentials-access-token credentials)))
            :end          (getf wire :prefix-items)
            :any-end-p    t
            :fields       (getf wire :fields)
            :items        (getf *provider-cache-request-prefix* :items)
            :characters   (provider-cache-prefix-characters *provider-cache-request-prefix*)))))


;;;; -- Model Discovery --

(-> mistral--agent-model-p (json-object) boolean)
(defun mistral--agent-model-p (entry)
  "Return true if the Mistral model in ENTRY supports Chat Completions and function calls."
  (let ((capabilities (json-get entry "capabilities")))
    (and (json-object-p capabilities)
         (json-true-p (json-get capabilities "completion_chat"))
         (json-true-p (json-get capabilities "function_calling")))))

(defparameter *mistral-reasoning-efforts*
  '(("mistral-5-flash"     "low" "high" "max")
    ("mistral-5-0-flash"   "low" "high" "max")
    ("mistral-5-nano"      "low" "high" "max")
    ("mistral-5-0-nano"    "low" "high" "max")
    ("mistral-large-4"     "low" "medium" "high")
    ("mistral-medium-3-5"  "none" "high")
    ("mistral-medium-2604" "none" "high")
    ("mistral-small-4"     "none" "high")
    ("mistral-small-2603"  "none" "high")
    ("magistral-medium"    "none" "high")
    ("deepseek-v4-1-flash" "none" "low" "high" "max")
    ("zai-glm-5-3"         "low" "high" "max")
    ("zai-glm-5-4"         "low" "high" "max"))
  "A list of model name prefixes, each followed by the reasoning efforts that these models accept.")

(-> mistral--model-properties (json-object) list)
(defun mistral--model-properties (entry)
  "Return the reasoning efforts of the Mistral model in ENTRY as registry properties.

The response of the Mistral model endpoint does not contain the efforts. The
effort none is returned for unknown reasoning models. No effort is then sent, and
the default of the model applies."
  (let* ((aliases (json-get entry "aliases"))
         (names   (list* (json-get entry "id") (json-get entry "name")
                         (when (vectorp aliases) (coerce aliases 'list))))
         (efforts (when (json-true-p (json-get (json-get entry "capabilities") "reasoning"))
                    (rest (find-if (lambda (prefix)
                                     (some (lambda (name) (and (stringp name) (uiop:string-prefix-p prefix name)))
                                           names))
                                   *mistral-reasoning-efforts*
                                   :key #'first)))))
    (list :reasoning-efforts (or (copy-list efforts) (list "none")))))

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
