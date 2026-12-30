(in-package #:autolith)

;;;; -- OpenAI-Compatible Providers --

(defclass openai-compatible-provider-mixin ()
  ((display-name
    :initarg       :display-name
    :reader        openai-compatible-provider-display-name
    :type          non-empty-string
    :documentation "The user-visible provider name.")
   (family
    :initarg       :family
    :reader        openai-compatible-provider-family
    :type          keyword
    :documentation "The provider family used for conversation projection.")
   (headers
    :initarg       :headers
    :initform      nil
    :reader        openai-compatible-provider-headers
    :type          list
    :documentation "Additional non-secret HTTP headers for provider requests.")
   (request-headers
    :initarg       :request-headers
    :initform      nil
    :reader        openai-compatible-provider-request-headers
    :type          (option function)
    :documentation "An optional function of the conversation returning additional non-secret request headers.")
   (reasoning-parameter
    :initarg       :reasoning-parameter
    :initform      nil
    :reader        openai-compatible-provider-reasoning-parameter
    :type          (option string)
    :documentation "The optional request field receiving the reasoning effort.")
   (stream-usage-p
    :initarg       :stream-usage-p
    :initform      t
    :reader        openai-compatible-provider-stream-usage-p
    :type          boolean
    :documentation "Whether streaming requests ask the provider to report usage.")
   (api-key-environment-variable
    :initarg       :api-key-environment-variable
    :initform      nil
    :reader        openai-compatible-provider-api-key-environment-variable
    :type          (option string)
    :documentation "The optional environment variable preferred for this provider's API key."))
  (:documentation "Shared metadata for registered OpenAI-compatible providers."))

(defclass openai-compatible-provider
    (session-preserving-provider-mixin openai-compatible-provider-mixin chat-completions-provider)
  ()
  (:documentation "A registered OpenAI-compatible Chat Completions provider."))

(defclass registered-openai-compatible-responses-provider
    (session-preserving-provider-mixin openai-compatible-provider-mixin
     cl-llm-provider-api:openai-compatible-responses-provider)
  ()
  (:documentation "A registered OpenAI-compatible Responses provider."))

(defmethod provider-output-ceiling-p
    ((provider registered-openai-compatible-responses-provider))
  "Responses accepts max_output_tokens."
  (declare (ignore provider))
  t)

(defmethod provider-responses-wire-effort
    ((provider registered-openai-compatible-responses-provider) (configuration configuration))
  "Leave reasoning effort at the service default."
  (declare (ignore provider configuration))
  nil)

(defmethod provider-output-ceiling-p ((provider openai-compatible-provider))
  "Chat Completions accepts max_completion_tokens."
  (declare (ignore provider))
  t)

(defgeneric openai-compatible-provider-output-ceiling-field (provider)
  (:documentation "Return the request field carrying PROVIDER's output limit."))

(defmethod openai-compatible-provider-output-ceiling-field
    ((provider openai-compatible-provider))
  "Use the modern OpenAI-compatible output limit field."
  (declare (ignore provider))
  "max_completion_tokens")

(defgeneric openai-compatible-provider-cache-breakpoint-fields (provider configuration)
  (:documentation
   "Return the wire fields marking PROVIDER's cache breakpoints for CONFIGURATION's model, or NIL.

The fields go on the system message and on the final durable history message,
before the temporary context, so each request caches a prefix the next one
repeats. NIL leaves caching to the provider's own placement."))

(defmethod openai-compatible-provider-cache-breakpoint-fields
    ((provider openai-compatible-provider) (configuration configuration))
  "Mark no breakpoints; most Chat Completions services place them implicitly."
  (declare (ignore provider configuration))
  nil)

(defmethod provider-account-label ((provider openai-compatible-provider-mixin))
  "Return the configured OpenAI-compatible provider name."
  (openai-compatible-provider-display-name provider))

(defmethod provider-family ((provider openai-compatible-provider-mixin))
  "Return the configured OpenAI-compatible conversation family."
  (openai-compatible-provider-family provider))

(-> openai-compatible-provider-create
    (configuration &key
                   (:type keyword)
                   (:name non-empty-string)
                   (:family keyword)
                   (:headers list)
                   (:request-headers (option function))
                   (:reasoning-parameter (option string))
                   (:api-key-environment-variable (option string))
                   (:stream-usage-p boolean))
    openai-compatible-provider-mixin)
(defun openai-compatible-provider-create
    (configuration &key (type ':chat-completions) name family headers request-headers
                        reasoning-parameter api-key-environment-variable
                        (stream-usage-p t))
  "Create one OpenAI-compatible provider from registered endpoint metadata."
  (make-instance
   (ecase type
     (:chat-completions
      'openai-compatible-provider)
     (:responses-api
      'registered-openai-compatible-responses-provider))
   :configuration                configuration
   :credential-manager
   (api-key-credential-manager-create
    :provider-name        name
    :pathname             (configuration-api-keys-path configuration)
    :environment-variable api-key-environment-variable)
   :session-id                   (make-identifier)
   :display-name                 name
   :family                       family
   :headers                      (copy-tree headers)
   :request-headers              request-headers
   :reasoning-parameter          reasoning-parameter
   :api-key-environment-variable api-key-environment-variable
   :stream-usage-p               stream-usage-p))

(defmethod provider-reconfiguration-initargs append
    ((provider openai-compatible-provider-mixin))
  "Preserve PROVIDER's display, family, headers, reasoning, key, and usage options."
  (list :display-name    (openai-compatible-provider-display-name provider)
        :family          (openai-compatible-provider-family provider)
        :headers         (copy-tree (openai-compatible-provider-headers provider))
        :request-headers (openai-compatible-provider-request-headers provider)
        :reasoning-parameter
        (openai-compatible-provider-reasoning-parameter provider)
        :api-key-environment-variable
        (openai-compatible-provider-api-key-environment-variable provider)
        :stream-usage-p
        (openai-compatible-provider-stream-usage-p provider)))

(-> openai-compatible--authenticate
    (model-provider &key
                    (:stream stream)
                    (:open-browser-p boolean))
    string)
(defun openai-compatible--authenticate (provider &key stream open-browser-p)
  "Interactively store or replace PROVIDER's private API key."
  (declare (ignore open-browser-p))
  (let* ((manager       (provider-credential-manager provider))
         (source        (credential-manager-primary-source manager))
         (provider-name (provider-account-label provider)))
    (let ((api-key (api-key-read-hidden
                    provider-name
                    :stream (or stream *standard-output*))))
     (setf api-key
           (and api-key
                (string-trim *line-whitespace* api-key)))
     (unless (non-empty-string-p api-key)
       (error 'credentials-unavailable
              :message
              (format nil "No ~A API key was entered; ~A."
                      provider-name
                      (credential-manager-login-hint manager))
              :searched-paths
              (list (credential-source-pathname source))))
     (api-key-credential-manager-save-key manager api-key)
     (format nil
             "~A API key was saved in Autolith's private credential store."
             provider-name))))

(defmethod provider-authenticate ((provider openai-compatible-provider-mixin)
                                  &key stream open-browser-p)
  "Authenticate PROVIDER with its private API key."
  (openai-compatible--authenticate provider
                                   :stream         stream
                                   :open-browser-p open-browser-p))


;;;; -- Model Discovery --

(-> openai-compatible--authenticated-headers
    (oauth-credentials &key
                       (:accept non-empty-string)
                       (:content-type (option string))
                       (:custom list))
    list)
(defun openai-compatible--authenticated-headers
    (credentials &key accept content-type custom)
  "Return authenticated HTTP headers with non-reserved CUSTOM headers.

Ignore CUSTOM overrides for Authorization, Content-Type, Accept and User-Agent."
  (let ((default
          (remove nil
                  (list
                   (cons "Authorization"
                         (format nil "Bearer ~A"
                                 (oauth-credentials-access-token credentials)))
                   (and content-type (cons "Content-Type" content-type))
                   (cons "Accept" accept)
                   (cons "User-Agent" (provider-user-agent)))))
        (reserved '("authorization" "content-type" "accept" "user-agent")))
    (append
     default
     (remove-if
      (lambda (header)
        (member (string-downcase (first header)) reserved :test #'string=))
      (copy-tree custom)))))

(-> openai-compatible--decode-model-list
    (string &key (:entry-predicate (option function)) (:entry-properties (option function)))
    list)
(defun openai-compatible--decode-model-list (body &key entry-predicate entry-properties)
  "Decode and optionally filter an OpenAI-compatible model-list response.

Each kept entry becomes a property list with :NAME and, when the catalog
advertises one, :CONTEXT-WINDOW. The properties that ENTRY-PROPERTIES returns for
an entry are added to the list."
  (handler-case (model-list-decode body :entry-predicate  entry-predicate
                                        :entry-properties entry-properties)
    (provider-model-list-error (condition)
      (error 'configuration-error
             :message (cl-llm-provider-api:provider-api-error-message condition)))))

(-> openai-compatible--signal-model-discovery-status
    (non-empty-string credential-manager integer)
    null)
(defun openai-compatible--signal-model-discovery-status
    (provider-name manager status)
  "Signal the appropriate model discovery error for HTTP STATUS."
  (if (= status 401)
      (error 'authentication-error
             :message
             (format nil "~A rejected Autolith's ~A; ~A."
                     provider-name
                     (credential-manager-credential-description manager)
                     (credential-manager-login-hint manager)))
      (error 'configuration-error
             :message
             (format nil "The model discovery endpoint returned HTTP ~D."
                     status))))

(-> openai-compatible--fetch-models
    (configuration &key
                   (:provider-name non-empty-string)
                   (:endpoint non-empty-string)
                   (:headers list)
                   (:credential-manager (option credential-manager))
                   (:entry-predicate (option function))
                   (:entry-properties (option function)))
    list)
(defun openai-compatible--fetch-models
    (configuration &key provider-name endpoint headers credential-manager
                        entry-predicate entry-properties)
  "Fetch and optionally filter models from one OpenAI-compatible endpoint.

When CREDENTIAL-MANAGER is supplied, use it instead of creating a default API-key
manager from PROVIDER-NAME. ENTRY-PREDICATE selects the entries of the response, and
ENTRY-PROPERTIES returns additional properties of an entry."
  (let ((manager
          (or credential-manager
              (api-key-credential-manager-create
               :provider-name provider-name
               :pathname      (configuration-api-keys-path configuration)))))
    (call-with-credentials
     manager
     (lambda (credentials)
       (multiple-value-bind (body status response-headers)
           (handler-case
              (provider-call-with-response-deadline
               30
               (lambda ()
                 (dexador:get
                  endpoint
                  :headers
                  (openai-compatible--authenticated-headers
                   credentials
                   :accept "application/json"
                   :custom headers)
                  :force-string    t
                  :connect-timeout 10
                  :read-timeout    30)))
            (sb-sys:deadline-timeout ()
              (error 'configuration-error
                     :message
                     "The model discovery endpoint could not be reached."))
            (dexador.error:http-request-unauthorized (condition)
              (provider--error-body-text (response-body condition))
              (openai-compatible--signal-model-discovery-status
               provider-name manager 401))
            (http-request-failed (condition)
              (provider--error-body-text (response-body condition))
              (let ((status (response-status condition)))
                (if (integerp status)
                    (openai-compatible--signal-model-discovery-status
                     provider-name manager status)
                    (error 'configuration-error
                           :message
                           "The model discovery endpoint could not be reached."))))
            (error ()
              (error 'configuration-error
                     :message
                     "The model discovery endpoint could not be reached.")))
         (declare (ignore response-headers))
         (unless (and (integerp status) (<= 200 status 299))
           (openai-compatible--signal-model-discovery-status
            provider-name manager status))
         (openai-compatible--decode-model-list
          body
          :entry-predicate  entry-predicate
          :entry-properties entry-properties))))))


;;;; -- Provider Registration --

(-> register-openai-compatible-provider
    (&key
     (:type keyword)
     (:name non-empty-string)
     (:description (option string))
     (:family (option keyword))
     (:models (option list))
     (:models-endpoint (option string))
     (:endpoint non-empty-string)
     (:headers list)
     (:request-headers (option function))
     (:reasoning-parameter (option string))
     (:api-key-environment-variable (option string))
     (:stream-usage-p boolean)
     (:source keyword))
    string)
(defun register-openai-compatible-provider
    (&key (type ':chat-completions) name description family models models-endpoint endpoint
      headers request-headers (reasoning-parameter nil reasoning-parameter-p)
      api-key-environment-variable (stream-usage-p t stream-usage-supplied-p)
      (source (provider--current-registration-source)))
  "Register an OpenAI-compatible Chat Completions or Responses provider.

The provider resolves its bearer key from API-KEY-ENVIRONMENT-VARIABLE when that
is nonempty, then from Autolith's private API-key store using NAME. MODELS contains
optional static strings or model property lists accepted by REGISTER-PROVIDER.
MODELS-ENDPOINT discovers additional model identifiers and advertised context
windows. TYPE selects :CHAT-COMPLETIONS by default or :RESPONSES-API.
REASONING-PARAMETER and STREAM-USAGE-P apply only to Chat Completions.
REQUEST-HEADERS is an optional function called with the conversation before
each HTTP request. It returns an alist of non-secret headers that override
HEADERS case-insensitively. Authentication and wire-format headers cannot be
overridden. Model discovery uses only HEADERS."
  (unless (member type '(:chat-completions :responses-api))
    (error 'configuration-error :message
           (format nil "Provider ~A has an unsupported OpenAI-compatible type ~S." name type)))
  (when (and (eq type ':responses-api)
             (or reasoning-parameter-p stream-usage-supplied-p))
    (error 'configuration-error :message
           (format nil "Provider ~A uses Chat Completions options with Responses." name)))
  (unless (or models models-endpoint)
    (error 'configuration-error
           :message
           (format nil
                   "OpenAI-compatible provider ~A needs :models or :models-endpoint."
                   name)))
  (when (and models-endpoint
             (not (non-empty-string-p models-endpoint)))
    (error 'configuration-error
           :message
           (format nil "Provider ~A has an invalid models endpoint."
                   name)))
  (when (and api-key-environment-variable
             (not (non-empty-string-p api-key-environment-variable)))
    (error 'configuration-error
           :message
           (format nil "Provider ~A has an invalid API-key environment variable."
                   name)))
  (openai-compatible--validate-headers name headers)
  (let* ((effective-family (or family (provider-name-family name)))
         (model-discovery
           (and models-endpoint
                (lambda (configuration)
                  (openai-compatible--fetch-models
                   configuration
                   :provider-name name
                   :endpoint      models-endpoint
                   :headers       headers
                   :credential-manager
                   (api-key-credential-manager-create
                    :provider-name        name
                    :pathname             (configuration-api-keys-path configuration)
                    :environment-variable api-key-environment-variable))))))
    (register-provider
     name
     :description              description
     :family                   effective-family
     :models                   models
     :model-discovery          model-discovery
     :model-discovery-endpoint models-endpoint
     :protocol                 type
     :endpoint                 endpoint
     :authenticator            #'openai-compatible--authenticate
     :factory
     (lambda (configuration &key reasoning-summaries-p)
       (declare (ignore reasoning-summaries-p))
       (openai-compatible-provider-create
        configuration
        :type                         type
        :name                         name
        :family                       effective-family
        :headers                      headers
        :request-headers              request-headers
        :reasoning-parameter          reasoning-parameter
        :api-key-environment-variable api-key-environment-variable
        :stream-usage-p               stream-usage-p))
     :source                   source)))

(defparameter *openai-compatible-compaction-choice* nil
  "The tool choice for the current Chat Completions compaction turn.")

(defmethod provider-stream-turn
    ((provider openai-compatible-provider) (conversation conversation)
     &key compaction-p &allow-other-keys)
  "Use the same tool choice across transport retries after a rejection."
  (let ((*openai-compatible-compaction-choice* (and compaction-p *provider-tool-choice*)))
    (call-next-method)))

(defmethod provider-request-object
           ((provider openai-compatible-provider) (conversation conversation)
            (tool-namespaces vector)
            &key goal-context compaction-p)
  "Project product history and context into a Chat Completions request."
  (let* ((configuration   (provider-configuration provider))
         (delivery
          (unless compaction-p
            (context-resolve-request configuration conversation tool-namespaces
                                     :goal-context goal-context)))
         (durable-history
          (conversation-input-items-for-family conversation (provider-family provider)
                                               :include-ephemeral-p nil))
         (history
          (if compaction-p
              durable-history
              (conversation-input-items-for-family conversation (provider-family provider)
                                                   :include-ephemeral-p t)))
         (ephemeral-p     (/= (length history) (length durable-history)))
         (cache-fields    (openai-compatible-provider-cache-breakpoint-fields provider configuration))
         (projection
          ;; Project the complete exchange; the wire encoder chooses whole-message cache boundaries.
          (multiple-value-bind (shared items)
              (provider-shared-items-split history durable-history)
            (let ((context (and delivery (context-delivery-rendered delivery))))
              (make-instance
               'cl-llm-provider-api:wire-request
               :model  (config :model configuration)
               :items  items
               :prefix (list (provider-system-prompt provider configuration))
               :suffix (if compaction-p
                           (list *compaction-instructions*)
                           (list goal-context context))
               :options
               (list :shared-items            shared
                     :tool-choice
                     (or *openai-compatible-compaction-choice* *provider-tool-choice*)
                     :stream-usage-p
                     (openai-compatible-provider-stream-usage-p provider)
                     :reasoning-parameter
                     (openai-compatible-provider-reasoning-parameter provider)
                     :reasoning-effort
                     (config :reasoning-effort configuration)
                     :maximum-output-tokens
                     (and (provider-output-ceiling-p provider)
                          (provider-output-ceiling provider))
                     :output-ceiling-field
                     (openai-compatible-provider-output-ceiling-field provider)
                     :cache-breakpoint-fields cache-fields
                     :durable-items
                     (if ephemeral-p durable-history (append shared items)))))))
         (request         (provider-request-object provider projection tool-namespaces)))
    (values request (and (not compaction-p) delivery))))


;;;; -- OpenAI-Compatible Transport --

(-> openai-compatible--validate-headers (string t) list)
(defun openai-compatible--validate-headers (name headers)
  "Return HEADERS as a header alist, or signal a configuration error for NAME."
  (unless (and (proper-list-p headers)
               (every (lambda (header)
                        (and (consp header)
                             (non-empty-string-p (first header))
                             (stringp (rest header))))
                      headers))
    (error 'configuration-error
           :message (format nil "Provider ~A requires an alist of HTTP header names and string values."
                            name)))
  headers)

(-> openai-compatible--request-headers
    (openai-compatible-provider-mixin oauth-credentials conversation)
    list)
(defun openai-compatible--request-headers (provider credentials conversation)
  "Return authenticated headers with per-request additions for CONVERSATION."
  (let* ((function (openai-compatible-provider-request-headers provider))
         (dynamic  (when function
                     (openai-compatible--validate-headers
                      (openai-compatible-provider-display-name provider)
                      (funcall function conversation))))
         (custom   (remove-duplicates
                    (append dynamic (openai-compatible-provider-headers provider))
                    :key #'first :test #'string-equal :from-end t)))
    (openai-compatible--authenticated-headers
     credentials
     :accept       "text/event-stream"
     :content-type "application/json"
     :custom       custom)))

(-> openai-compatible--tool-choice-rejected-p (provider-error) boolean)
(defun openai-compatible--tool-choice-rejected-p (condition)
  "Return true if CONDITION identifies a rejected tool choice."
  (let ((message (cl-llm-provider-api:provider-api-error-message condition)))
    (and (member (provider-error-status condition) '(400 422))
         (or (search "tool_choice" message :test #'char-equal)
             (search "forced tool choice" message :test #'char-equal))
         t)))

(defmethod provider-open-response-stream :around
    ((provider openai-compatible-provider) (request hash-table) &key &allow-other-keys)
  "Retry a rejected checkpoint request once with automatic tool selection."
  (unless (and (equal *openai-compatible-compaction-choice* *continuation-submit-tool*)
               (json-object-p (json-get request "tool_choice")))
    (return-from provider-open-response-stream (call-next-method)))
  (handler-case
      (multiple-value-bind (stream status headers)
          (handler-case (call-next-method)
            (http-request-failed (condition)
              (provider-signal-transport-failure provider condition)))
        ;; Some transports return the error response instead of signaling it.
        (unless (= status 200)
          (let ((body (provider--error-body-text stream))
                (safe (provider--sanitize-wire-value headers)))
            (provider-note-response-headers provider safe)
            (provider--signal-http-status-failure provider status :headers safe :raw-body body)))
        (values stream status headers))
    (provider-error (condition)
      (unless (openai-compatible--tool-choice-rejected-p condition)
        (error condition))
      (setf *openai-compatible-compaction-choice* ':auto
            (gethash "tool_choice" request)       "auto")
      (call-next-method))))

(defmethod provider-open-response-stream
    ((provider openai-compatible-provider-mixin)
     (request hash-table)
     &key credentials conversation)
  "Open one authenticated streaming OpenAI-compatible request."
  (declare (type oauth-credentials credentials)
           (type conversation conversation))
  (provider-post-event-stream
   (config :provider-endpoint (provider-configuration provider))
   (json-encode-utf8 request)
   :headers (openai-compatible--request-headers provider credentials conversation)))

(defmethod provider-request-output-paths ((provider openai-compatible-provider))
  "Use the compatible provider's selected output field before standard aliases."
  (remove-duplicates
   (cons (list (openai-compatible-provider-output-ceiling-field provider))
         (call-next-method))
   :test #'equal :from-end t))
