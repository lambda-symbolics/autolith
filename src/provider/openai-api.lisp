(in-package #:autolith)

;;;; -- Official OpenAI API --

(defclass openai-api-provider
    (session-preserving-provider-mixin responses-api-provider)
  ()
  (:documentation "The public OpenAI Responses API with private API-key authentication."))

(defmethod provider-account-label ((provider openai-api-provider))
  "Identify the API-key service separately from ChatGPT subscriptions."
  (declare (ignore provider))
  "openai-api")

(defmethod provider-family ((provider openai-api-provider))
  "Project public API conversations as standard Responses items."
  (declare (ignore provider))
  ':openai-api)

(-> openai-api-provider-create (configuration) openai-api-provider)
(defun openai-api-provider-create (configuration)
  "Create the public API provider without loading secrets into provider state."
  (make-instance 'openai-api-provider
                 :configuration configuration
                 :credential-manager
                 (api-key-credential-manager-create
                  :provider-name "openai-api"
                  :pathname      (configuration-api-keys-path configuration))
                 :session-id    (make-identifier)))

(defmethod provider-authenticate ((provider openai-api-provider)
                                  &key stream open-browser-p)
  "Enter or replace the public API key in the private credential store."
  (openai-compatible--authenticate provider :stream        stream
                                           :open-browser-p open-browser-p))

(defmethod provider-output-ceiling-p ((provider openai-api-provider))
  "Accept the standard Responses maximum output token field."
  (declare (ignore provider))
  t)

(defmethod provider-responses-wire-effort
    ((provider openai-api-provider) (configuration configuration))
  "Use the model default when the API catalog advertises no reasoning controls."
  (declare (ignore provider configuration))
  nil)

(defmethod provider-responses-instructions-placement ((provider openai-api-provider))
  "Split stable and temporary instructions on supported built-in public Responses routes."
  (if (and (eq (class-of provider) (find-class 'openai-api-provider))
           (provider--responses-suffix-field-p provider "openai-api" "https://api.openai.com/v1/responses"))
      ':input-prefix-and-top-level-suffix
      (call-next-method)))

(defmethod provider-responses-request-fields
    ((provider openai-api-provider) (conversation conversation) &key compaction-p)
  "Disable server-side response storage and allow parallel calls for public API requests.

Parallel calls let one response carry independent calls, which the agent runs
in waves, instead of spending a model request on each. A compaction request
allows them too: the service renders the setting into the tool section, where
the cached prompt begins.
CONVERSATION's prompt cache key routes its requests to the same cache."
  (declare (ignore provider compaction-p))
  (list "store" yason:false
        "parallel_tool_calls" t
        "prompt_cache_key" (conversation-prompt-cache-key conversation)))

(defmethod provider-wire-tool-name
    ((provider openai-api-provider) (namespace string) (name string))
  "Use the shared reversible codec for OpenAI's restricted function names."
  (declare (ignore provider))
  (openai-compatible--wire-tool-name namespace name))

(defmethod provider-wire-tool
    ((provider openai-api-provider) (namespace string) (tool hash-table))
  "Project only function parameter roots, retaining the Responses envelope."
  (let ((wire (call-next-method)))
    (setf (gethash "parameters" wire)
          (cl-llm-provider-api:openai-compatible--wire-parameters
           (json-get tool "parameters")))
    wire))

(defmethod provider-normalize-output-item
    ((provider openai-api-provider) (item hash-table))
  "Decode completed function names for local dispatch and portable history."
  (call-next-method)
  (when (clinker-transcript:function-call-item-p item)
    (multiple-value-bind (namespace name)
        (openai-compatible--decode-wire-tool-name (json-get item "name"))
      (when (and namespace name)
        (setf (gethash "namespace" item) namespace
              (gethash "name" item) name))))
  item)

(defmethod provider-open-response-stream
    ((provider openai-api-provider) (request hash-table)
     &key credentials conversation)
  "Send a public API request with bearer authentication and no subscription headers."
  (declare (ignore conversation))
  (provider-post-event-stream
   (config :provider-endpoint (provider-configuration provider))
   (json-encode-utf8 request)
   :headers (openai-compatible--authenticated-headers
             credentials :accept       "text/event-stream"
                         :content-type "application/json")))


;;;; -- Implicit Prompt-Cache Endings --

(defparameter *openai-prompt-cache-minimum-tokens* 1024
  "The smallest number of prompt tokens that the OpenAI cache stores.")

(defmethod provider-cache-stall-policy ((provider openai-api-provider))
  "Recognize only the built-in public Responses route for GPT-6.2 Sol."
  (let ((configuration (provider-configuration provider))
        (registration  (model-provider-registration provider)))
    (when (and (eq (class-of provider) (find-class 'openai-api-provider))
               registration
               (eq (provider-registration-source registration) ':builtin)
               (equal (provider-registration-name registration) "openai-api")
               (equal (config :provider-endpoint configuration) "https://api.openai.com/v1/responses")
               (equal (config :model configuration) "gpt-6.2-sol"))
      ':openai-responses-sol-implicit-v1)))

(-> openai-api--cache-fields-p (t list) boolean)
(defun openai-api--cache-fields-p (object fields)
  "Return true if OBJECT contains only the modeled FIELDS."
  (and (json-object-p object)
       (loop for key being the hash-keys of object always (member key fields :test #'equal))))

(-> openai-api--cache-text-part-p (t string) boolean)
(defun openai-api--cache-text-part-p (part type)
  "Accept text parts, with no annotations or log probabilities carrying data."
  (and (openai-api--cache-fields-p part (if (string= type "output_text")
                                          '("type" "text" "annotations" "logprobs")
                                          '("type" "text")))
       (equal (json-get part "type") type)
       (stringp (json-get part "text"))
       (loop for key in '("annotations" "logprobs")
             always (multiple-value-bind (value present-p) (gethash key part)
                      (or (not present-p) (and (provider-cache-wire--array-p value) (zerop (length value))))))))

(-> openai-api--cache-item-kind (t) (option keyword))
(defun openai-api--cache-item-kind (item)
  "Classify a modeled Responses input item, or return NIL for an unknown shape."
  (block nil
    (unless (and (json-object-p item)
                 (or (not (nth-value 1 (gethash "id" item))) (non-empty-string-p (json-get item "id")))
                 (or (not (nth-value 1 (gethash "status" item))) (equal (json-get item "status") "completed")))
      (return nil))
    (let ((type (json-get item "type")))
      (cond
        ((equal type "message")
         (let* ((role  (json-get item "role"))
                (kind  (cond ((equal role "user")
                              ':user)
                             ((equal role "developer")
                              ':developer)
                             ((equal role "assistant")
                              ':assistant)))
                (text  (if (eq kind ':assistant) "output_text" "input_text"))
                (parts (json-get item "content")))
           (and kind (openai-api--cache-fields-p item '("type" "id" "status" "role" "content"))
                (provider-cache-wire--array-p parts) (plusp (length parts))
                (every (lambda (part) (openai-api--cache-text-part-p part text)) parts)
                kind)))
        ((equal type "function_call")
         (and (openai-api--cache-fields-p item '("type" "id" "status" "call_id" "name" "arguments"))
              (non-empty-string-p (json-get item "call_id"))
              (non-empty-string-p (json-get item "name"))
              (stringp (json-get item "arguments"))
              ':call))
        ((equal type "function_call_output")
         (and (openai-api--cache-fields-p item '("type" "id" "status" "call_id" "output"))
              (non-empty-string-p (json-get item "call_id"))
              (stringp (json-get item "output"))
              ':output))))))

(-> openai-api--cache-endings (vector) (values (option keyword) (integer 0) (integer 0)))
(defun openai-api--cache-endings (input)
  "Return the analysis state, selected end, and initial developer end of INPUT.

Each end counts whole items from the start. Zero denotes no end. Under the
implicit policy every possible lookup ending is at or before the selected end."
  (let ((selected 0)
        (initial  0))
    (loop for item across input
          for end from 1
          for kind = (openai-api--cache-item-kind item)
          do (case kind
               ((nil)
                (return-from openai-api--cache-endings (values nil 0 0)))
               (:developer
                (when (= initial (1- end))
                  (setf initial end selected end)))
               ((:user :output)
                ;; Only the last output in a consecutive group can survive as SELECTED.
                (setf selected end))))
    (values (if (plusp selected) ':selected ':no-ending) selected initial)))

(-> openai-api--cache-function-tool-p (t) boolean)
(defun openai-api--cache-function-tool-p (tool)
  "Accept only an ordinary Responses function declaration."
  (and (openai-api--cache-fields-p tool '("type" "name" "description" "parameters" "strict"))
       (equal (json-get tool "type") "function")
       (non-empty-string-p (json-get tool "name"))
       (stringp (json-get tool "description"))
       (json-object-p (json-get tool "parameters"))
       (member (json-get tool "strict") (list t yason:false))
       t))

(-> openai-api--cache-request-p (json-object) boolean)
(defun openai-api--cache-request-p (request)
  "Accept the public adapter's modeled fields under the default implicit policy."
  (let ((tools (json-get request "tools")))
    (and (openai-api--cache-fields-p
          request '("input" "model" "tools" "tool_choice" "instructions" "stream" "store"
                    "parallel_tool_calls" "prompt_cache_key" "max_output_tokens"))
         (equal (json-get request "model") "gpt-6.2-sol")
         (provider-cache-wire--array-p (json-get request "input"))
         (eq (json-get request "stream") t)
         (eq (json-get request "store") yason:false)
         (eq (json-get request "parallel_tool_calls") t)
         (non-empty-string-p (json-get request "prompt_cache_key"))
         (or (not (nth-value 1 (gethash "instructions" request))) (stringp (json-get request "instructions")))
         (or (not (nth-value 1 (gethash "max_output_tokens" request)))
             (typep (json-get request "max_output_tokens") '(integer 1)))
         (provider-cache-wire--array-p tools)
         (every #'openai-api--cache-function-tool-p tools)
         (if (zerop (length tools))
             (not (nth-value 1 (gethash "tool_choice" request)))
             (not (null (member (json-get request "tool_choice") '("auto" "none") :test #'equal)))))))

(-> openai-api--cache-durable-request (openai-api-provider cl-llm-provider-api:wire-request vector)
    (values (option json-object) list))
(defun openai-api--cache-durable-request (provider projection tools)
  "Encode durable input from PROJECTION and retain any top-level suffix for comparison."
  (let* ((options (cl-llm-provider-api:wire-request-options projection))
         (durable (getf options :stall-durable-history)))
    (if (and durable
             (not (getf options :deferred-tool-loading-p))
             (loop for (name) on (getf options :fields) by (lambda (tail) (nthcdr 2 tail))
                   always (member name '("store" "parallel_tool_calls" "prompt_cache_key") :test #'equal)))
        (let* ((*provider-cache-prefix-function* nil)
               (*provider-context-request*       nil)
               (items                            (first durable))
               (sibling
                 (make-instance 'cl-llm-provider-api:wire-request
                                :model   (cl-llm-provider-api:wire-request-model projection)
                                :prefix  (cl-llm-provider-api:wire-request-prefix projection)
                                :suffix  (when (eq (getf options :responses-instructions-placement)
                                                   ':input-prefix-and-top-level-suffix)
                                            (cl-llm-provider-api:wire-request-suffix projection))
                                :items   items
                                :options options)))
          (values (provider-request-object provider sibling tools) items))
        (values nil nil))))

(-> openai-api--cache-mapped-p (json-object list (integer 1)) boolean)
(defun openai-api--cache-mapped-p (durable wire end)
  "Compare the durable encoding with final WIRE fingerprints through END."
  (let ((stable (json-get durable "input"))
        (items  (getf wire :items))
        (fields (getf wire :fields)))
    (and (provider-cache-wire--array-p stable)
         (= (length stable) end)
         (<= end (length items))
         (loop for item across stable
               for fingerprint in items
               always (equal (provider-cache-prefix--entry item) fingerprint))
         ;; Mission headroom may change the output limit after the projection.
         (loop for field in '("model" "instructions" "tools" "tool_choice" "stream" "store"
                              "parallel_tool_calls" "prompt_cache_key")
               for entry = (assoc field fields :test #'equal)
               always (multiple-value-bind (value present-p) (gethash field durable)
                        (if present-p
                            (and entry (equal (provider-cache-prefix--entry value) (rest entry)))
                            (null entry)))))))

(defmethod provider-cache-stall-evidence
    ((provider openai-api-provider) (request hash-table) wire &key conversation credentials)
  "Return detached implicit cache evidence for the final public Responses request."
  (let ((policy (provider-cache-stall-policy provider))
        (token  (and (typep credentials 'oauth-credentials) (oauth-credentials-access-token credentials))))
    (when (and policy (non-empty-string-p token) conversation
               (eq conversation (getf *provider-context-request* :conversation))
               (eq provider (getf *provider-context-request* :encoder))
               (openai-api--cache-request-p request))
      (multiple-value-bind (state end initial) (openai-api--cache-endings (json-get request "input"))
        (case state
          (:no-ending
           (list :state ':no-ending :policy policy))
          (:selected
             (let* ((projection (getf *provider-context-request* :projection))
                    (options    (cl-llm-provider-api:wire-request-options projection)))
               (multiple-value-bind (durable items)
                   (openai-api--cache-durable-request provider projection (getf *provider-context-request* :tools))
                 (when (and durable (openai-api--cache-mapped-p durable wire end))
                   (let ((history (mapcar #'provider-cache-prefix--entry items)))
                     (list :state        ':mapped
                           :policy       policy
                           :minimum-read *openai-prompt-cache-minimum-tokens*
                           ;; Compare bearer scopes without retaining the key or its length.
                           :account      (first (provider-cache-prefix--entry token))
                           :end          end
                           :initial-end  initial
                           :fields       (if (eq (getf options :responses-instructions-placement)
                                                 ':input-prefix-and-top-level-suffix)
                                             (remove "instructions" (getf wire :fields) :key #'first :test #'equal)
                                             (getf wire :fields))
                           :items        history
                           :characters   (provider-cache-prefix-characters (list :items history)))))))))))))

(-> openai-api--registration-factory
    (configuration &key (:reasoning-summaries-p boolean)) openai-api-provider)
(defun openai-api--registration-factory (configuration &key reasoning-summaries-p)
  "Construct a public API client from registration metadata."
  (declare (ignore reasoning-summaries-p))
  (openai-api-provider-create configuration))

(-> openai-api--fetch-models (configuration) list)
(defun openai-api--fetch-models (configuration)
  "Discover models using the public API key and standard models endpoint."
  (openai-compatible--fetch-models
   configuration :provider-name "openai-api"
                 :endpoint      "https://api.openai.com/v1/models"))
