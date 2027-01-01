(in-package #:autolith)

;;;; -- Turns Through External CLIs --

(defparameter *cli-provider-instructions*
  "Return the next assistant turn for the conversation in messages. Follow instructions and context.
Use text for the reply. Request tools through calls, not the native CLI. Each call needs the name
of an offered function (learn or use for discovery, namespace.name for a grouped tool) and arguments
as a JSON object encoded as a string. If required is set, request exactly that tool once.
Use an empty calls array for a final answer. Autolith executes calls and supplies the results."
  "The instructions for the structured reply from the CLI.")

(defparameter *cli-provider-schema*
  (json-encode
   (tool-object-schema
    (json-object "text" (json-object "type" "string")
                 "calls" (json-object
                          "type" "array"
                          "items" (tool-object-schema
                                   (json-object "name" (json-object "type" "string")
                                                "arguments" (json-object "type" "string"))
                                   '("name" "arguments"))))
    '("text" "calls")))
  "The fixed output schema for both CLIs. Send request data through stdin.")

(defclass cli-provider (model-provider)
  ((configuration :initarg       :configuration
                  :reader        provider-configuration
                  :type          configuration
                  :documentation "The configuration for the current channel."))
  (:documentation "A provider that runs a local CLI for each request."))

(defgeneric cli-provider-invoke (provider prompt schema)
  (:documentation "Send PROMPT to the CLI of PROVIDER. Return the result for SCHEMA and the usage."))

(defmethod provider-family ((provider cli-provider))
  "Return the family of the registered CLI provider."
  (provider-registration-family (model-provider-registration provider)))

(defmethod provider-credential-manager ((provider cli-provider))
  "Return NIL because sign-in and logout take place in the CLI."
  (declare (ignore provider))
  nil)

(defmethod provider-request-history ((provider cli-provider) (request hash-table))
  "Return the projected messages and the name of the history field."
  (values (json-get request "messages") "messages"))

(defmethod provider-request-object
    ((provider cli-provider) (conversation conversation) (tool-namespaces vector)
     &key goal-context compaction-p)
  "Return the request for a fresh CLI session and the context delivery for this turn."
  (let* ((configuration (provider-configuration provider))
         (history       (provider-history-items provider conversation :include-ephemeral-p (not compaction-p)))
         (delivery      (unless compaction-p
                          (context-resolve-request configuration conversation tool-namespaces
                                                   :goal-context goal-context))))
    (when (some #'cli-provider/media-p history)
      (cli-provider/fail "cli_media" "The CLI providers accept text only. Choose a provider that accepts images."))
    (values
     (json-object
      "protocol"     *cli-provider-instructions*
      "instructions" (provider-system-prompt provider configuration)
      "messages"     (coerce history 'vector)
      "goal"         (unless compaction-p goal-context)
      "context"      (if compaction-p *compaction-instructions* (and delivery (context-delivery-rendered delivery)))
      "tools"        (if (eq *provider-tool-choice* ':none) #() tool-namespaces)
      "required"     (when (consp *provider-tool-choice*) (format nil "~{~A~^.~}" *provider-tool-choice*)))
     delivery)))

(defmethod provider-stream-turn
    ((provider cli-provider) (conversation conversation)
     &key (tool-namespaces #()) event-callback goal-context compaction-p)
  "Run a CLI turn and publish the result after validation of the entire response."
  (cli-provider/check-registration provider)
  (multiple-value-bind (request delivery)
      (provider-request-object provider conversation tool-namespaces
                               :goal-context goal-context :compaction-p compaction-p)
    (when (and delivery event-callback)
      (context-delivery-notify delivery event-callback))
    (cli-provider/check-registration provider)
    (multiple-value-bind (reply usage)
        (cli-provider-invoke provider (json-encode request) *cli-provider-schema*)
      (cli-provider/check-registration provider)
      (let ((result (cli-provider/result reply request usage)))
        (when delivery
          (context-delivery-complete delivery))
        (when *provider-result-diagnostic-function*
          (handler-case (funcall *provider-result-diagnostic-function* result)
            (error () nil)))
        (when event-callback
          (let ((text (json-get reply "text")))
            (when (plusp (length text))
              (funcall event-callback (make-instance 'assistant-delta-event :text text))))
          (funcall event-callback
                   (make-instance 'cl-llm-provider-api:provider-completed-event
                                  :response-id (provider-result-response-id result)
                                  :usage       usage)))
        result))))

(-> cli-provider-register (&key (:name string) (:description string) (:class symbol) (:family keyword) (:models list)) function)
(defun cli-provider-register (&key name description class family models)
  "Register CLASS under NAME with FAMILY and MODELS. Return the lode cleanup function."
  (register-provider name :description description :family family
                     :protocol ':cli :endpoint (format nil "cli:~A" name)
                     :models  (loop for model in models
                                    collect (list :name model :reasoning-efforts '("default")))
                     :factory (lambda (configuration &key reasoning-summaries-p)
                                (declare (ignore reasoning-summaries-p))
                                (make-instance class :configuration configuration)))
  (constantly nil))

(-> cli-provider/model-options (cli-provider) list)
(defun cli-provider/model-options (provider)
  "Return CLI arguments for the selected model. Use the CLI settings for default."
  (let ((model (config :model (provider-configuration provider))))
    (unless (equal model "default")
      (list "--model" model))))

(-> cli-provider/usage (t &key (:read-key string) (:write-key (option string))) (option json-object))
(defun cli-provider/usage (usage &key read-key write-key)
  "Return portable token counts. Claude reports cache reads and writes separately from fresh input."
  (when usage
    (unless (json-object-p usage)
      (cli-provider/invalid))
    (flet ((tokens (key)
             (let ((count (gethash key usage 0)))
               (unless (typep count '(integer 0))
                 (cli-provider/invalid))
               count)))
      (let* ((read   (tokens read-key))
             (write  (if write-key (tokens write-key) 0))
             (input  (+ (tokens "input_tokens") (if write-key (+ read write) 0)))
             (output (tokens "output_tokens")))
        (json-object "input_tokens" input "output_tokens" output "total_tokens" (+ input output)
                     "cached_input_tokens" read "cache_creation_input_tokens" write
                     "reasoning_output_tokens" (tokens "thinking_tokens"))))))

(-> cli-provider/check-registration (cli-provider) null)
(defun cli-provider/check-registration (provider)
  "Reject PROVIDER if the active registration changed since creation."
  (let ((registration (model-provider-registration provider)))
    (unless (and registration (eq registration (provider-registration-find (provider-registration-name registration))))
      (cli-provider/fail "cli_inactive" "Select a model from an active provider lode."))))

(-> cli-provider/media-p (t) boolean)
(defun cli-provider/media-p (item)
  "Return true if ITEM contains an image or a file in a message or tool result."
  (typecase item
    (hash-table
     (or (not (null (member (json-get item "type") '("input_image" "input_file" "image_url") :test #'equal)))
         (cli-provider/media-p (json-get item "content"))
         (cli-provider/media-p (json-get item "output"))))
    (string
     nil)
    (vector
     (some #'cli-provider/media-p item))))

(-> cli-provider/invalid () nil)
(defun cli-provider/invalid ()
  "Signal a protocol error without including any data from the CLI."
  (cli-provider/fail "cli_protocol" "The provider CLI did not return a valid structured turn."))

(-> cli-provider/object (t) json-object)
(defun cli-provider/object (text)
  "Decode exactly one JSON object from TEXT or signal a provider error."
  (let ((object (and (stringp text) (handler-case (json-decode text) (json-error () nil)))))
    (unless (json-object-p object)
      (cli-provider/invalid))
    object))

(-> cli-provider/call (t vector) json-object)
(defun cli-provider/call (call tools)
  "Translate a structured CALL to an offered function in TOOLS. Assign a fresh call ID."
  (unless (and (json-object-p call) (= 2 (hash-table-count call)))
    (cli-provider/invalid))
  (let ((name      (json-get call "name"))
        (arguments (json-get call "arguments")))
    (cli-provider/object arguments)
    (flet ((make-call (tool &optional namespace)
             (let ((item (json-object "type" "function_call" "call_id" (daemon-random-nonce)
                                      "name" (json-get tool "name") "arguments" arguments)))
               (when namespace
                 (setf (gethash "namespace" item) namespace))
               (return-from cli-provider/call item))))
      (loop for group across tools
            for key = (json-get group "name")
            do (cond
                 ((json-string= (json-get group "type") "namespace")
                  (loop for tool across (json-get group "tools")
                        when (equal name (format nil "~A.~A" key (json-get tool "name")))
                          do (make-call tool key)))
                 ((and (json-string= (json-get group "type") "function") (equal name key))
                  (make-call group))))
      (cli-provider/invalid))))

(-> cli-provider/result (t json-object t) provider-result)
(defun cli-provider/result (reply request usage)
  "Validate REPLY against REQUEST. Return assistant text, tool calls and USAGE as a provider result."
  (unless (and (json-object-p reply) (= 2 (hash-table-count reply)))
    (cli-provider/invalid))
  (let ((text     (json-get reply "text"))
        (calls    (json-get reply "calls"))
        (required (json-get request "required")))
    (unless (and (stringp text) (vectorp calls) (not (stringp calls))
                 (or (plusp (length calls)) (plusp (length (string-trim '(#\Space #\Tab #\Return #\Newline) text))))
                 (or (null required)
                     (and (= 1 (length calls)) (json-object-p (aref calls 0))
                          (equal required (json-get (aref calls 0) "name")))))
      (cli-provider/invalid))
    (let ((items   (loop for call across calls collect (cli-provider/call call (json-get request "tools"))))
          (message (when (plusp (length text))
                     (json-object "type" "message" "role" "assistant"
                                  "content" (json-array (json-object "type" "output_text" "text" text))))))
      (make-instance 'provider-result
                     :response-id  (daemon-random-nonce)
                     :output-items (if message (cons message items) items)
                     :tool-calls   items
                     :usage        usage))))
