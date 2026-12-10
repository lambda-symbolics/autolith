(in-package #:autolith)

;;;; -- Anthropic Account Adapter --

(defclass anthropic-product-provider-mixin ()
  ()
  (:documentation "Autolith history and context projection for Messages transports."))

(defclass anthropic-api-key-provider
    (anthropic-product-provider-mixin session-preserving-provider-mixin
     subscription-provider cl-llm-provider-api:anthropic-messages-provider)
  ()
  (:documentation "A static API key client for the Anthropic Messages API."))

(defmethod provider-prompt-cache-retention-estimate
    ((provider anthropic-api-key-provider))
  "Return the cache lifetime used to schedule idle compaction."
  (provider-prompt-cache-lifetime provider))

(defmethod provider-prompt-cache-lifetime ((provider anthropic-api-key-provider))
  "Return the requested cache lifetime in seconds."
  (provider-prompt-cache-ttl-seconds (provider-configuration provider)))

(defmethod provider-account-label ((provider anthropic-api-key-provider))
  "Return the Anthropic service name for user-visible errors."
  (declare (ignore provider))
  "Anthropic")

(defmethod provider-family ((provider anthropic-api-key-provider))
  "Return the Anthropic model family."
  (declare (ignore provider))
  ':anthropic)

(defmethod provider-family-create
    ((family (eql ':anthropic))
     (configuration configuration)
     &key reasoning-summaries-p)
  "Create the Anthropic API key provider."
  (declare (ignore reasoning-summaries-p))
  (anthropic-provider-create configuration))

(-> anthropic-provider-create (configuration) anthropic-api-key-provider)
(defun anthropic-provider-create (configuration)
  "Create the Anthropic API key provider for CONFIGURATION."
  (make-instance 'anthropic-api-key-provider
                 :configuration      configuration
                 :credential-manager (anthropic-credential-manager-create
                                      configuration)
                 :session-id         (make-identifier)))

(defparameter *anthropic-model-prices*
  '(("claude-fable-5-2"  8  1/5  40)
    ("claude-fable-5-1"  10 1/4  50)
    ("claude-fable-5"    10 1    50)
    ("claude-opus-5-5"   4  1/5  20)
    ("claude-opus-5"     5  1/2  25)
    ("claude-opus-4-8"   5  1/2  25)
    ("claude-opus-4-7"   5  1/2  25)
    ("claude-opus-4-6"   5  1/2  25)
    ("claude-sonnet-5-5" 2  1/10 10)
    ("claude-sonnet-5"   2  1/5  10)
    ("claude-sonnet-4-6" 3  3/10 15)
    ("claude-haiku-4-5"  1  1/10 5))
  "Anthropic API list prices as (MODEL INPUT CACHE-READ OUTPUT), US dollars per million tokens.

Taken from Anthropic's published prices as of 2026-11-15. Haiku 5.5 uses
prompt-length tiers selected from normalized request usage.")

(defmethod provider-model-price
    ((provider anthropic-api-key-provider) (configuration configuration) &key usage)
  "Use configured prices, else list prices at USAGE's prompt length and cache lifetime.

A cache write costs 1.25 times input for five minutes and twice input for one hour."
  (or (call-next-method)
      (let* ((model        (config :model configuration))
             (input-tokens (and (json-object-p usage) (json-get usage "input_tokens")))
             (entry
               (if (string= model "claude-haiku-5-5")
                   (when (typep input-tokens '(integer 0))
                     (if (<= input-tokens 100000)
                         (list model 1/10 1/100 1/2)
                         (list model 1/2 1/20 5/2)))
                   (assoc model *anthropic-model-prices* :test #'string=))))
        (when entry
          (destructuring-bind (model input cache-read output) entry
            (declare (ignore model))
            (make-model-price :input       input
                              :cache-read  cache-read
                              :cache-write (* input (if (provider-prompt-cache-ttl configuration)
                                                        2
                                                        5/4))
                              :output      output
                              :source      "Anthropic list prices, 2026-11-15"))))))

(defmethod provider-authenticate ((provider anthropic-api-key-provider)
                                  &key stream open-browser-p)
  "Prompt for, validate, and save the Anthropic API key."
  (declare (ignore open-browser-p))
  (anthropic-api-key-login (provider-credential-manager provider)
                           :stream (or stream *standard-output*)))


;;;; -- Anthropic Product Request Projection --

(defmethod provider-request-object
    ((provider anthropic-product-provider-mixin) (conversation conversation)
     (tool-namespaces vector) &key goal-context compaction-p)
  "Project product prompts and history into the shared Anthropic wire request.
Return the encoded request and the context delivery for ordinary requests.
Compaction requests use the durable history followed by compaction instructions."
  (let* ((configuration   (provider-configuration provider))
         (request-namespaces
           (provider-request-tool-namespaces provider tool-namespaces))
         (effective-tools (provider-wire-tools provider request-namespaces))
         (delivery
           (unless compaction-p
             (context-resolve-request configuration conversation request-namespaces
                                      :goal-context goal-context)))
         (durable-items
           (conversation-input-items-for-family
            conversation (provider-family provider) :include-ephemeral-p nil))
         (ephemeral-items
           (unless compaction-p
             (remove-if
              (lambda (item) (member item durable-items :test #'eq))
              (conversation-input-items-for-family
               conversation (provider-family provider) :include-ephemeral-p t))))
         (projection
           (multiple-value-bind (shared items)
               (provider-shared-items-split durable-items durable-items)
             (make-instance
              'cl-llm-provider-api:wire-request
              :model   (config :model configuration)
              :items   items
              :prefix  (list (provider-system-prompt provider configuration))
              :suffix  (remove-if-not
                        #'non-empty-string-p
                        (if compaction-p
                            (list *compaction-instructions*)
                            (list goal-context (and delivery (context-delivery-rendered delivery)))))
              :options (list :shared-items          shared
                             :ephemeral-items       ephemeral-items
                             ;; Forced tools reject thinking on current models and
                             ;; change the ordinary message-prefix cache key.
                             :tool-choice           (unless compaction-p *provider-tool-choice*)
                             :maximum-output-tokens *provider-maximum-output-tokens*
                             :cache-ttl             (provider-prompt-cache-ttl
                                                     configuration)
                             :failed-output-p       (partial #'conversation-item-failed-p
                                                             conversation))))))
    (let* ((request (provider-request-object provider projection effective-tools))
           (choice  (json-get request "tool_choice")))
      ;; Anthropic does not allow adaptive thinking with a forced named tool.
      (unless (and (json-object-p choice) (json-string= (json-get choice "type") "tool"))
        (anthropic--configure-effort request (config :reasoning-effort configuration))
        (anthropic--apply-binding-policy request conversation))
      (values request delivery))))


;;;; -- Scoped Thinking Binding Recovery --

(-> anthropic--model-name (t) t)
(defun anthropic--model-name (model)
  "Return MODEL without the publisher prefix that Amazon Bedrock puts before a model name."
  (let ((start (and (stringp model) (search "anthropic." model))))
    (if start
        (subseq model (+ start (length "anthropic.")))
        model)))

(-> anthropic--adaptive-model-p (t) boolean)
(defun anthropic--adaptive-model-p (model)
  "Recognize the direct models with documented default adaptive thinking."
  (not (null (member (anthropic--model-name model)
                     '("claude-fable-5-2" "claude-fable-5-1" "claude-fable-5"
                       "claude-opus-5-5" "claude-sonnet-5-5" "claude-haiku-5-5")
                     :test #'equal))))

(-> anthropic--configure-effort (json-object t) null)
(defun anthropic--configure-effort (request effort)
  "Apply supported configured EFFORT to current direct models, without overriding a mode."
  (when (and (anthropic--adaptive-model-p (json-get request "model"))
             (member effort '("low" "medium" "high" "xhigh" "max") :test #'equal)
             (or (null (json-get request "thinking"))
                 (anthropic--binding-supported-p request)))
    (unless (json-get request "thinking")
      (setf (gethash "thinking" request) (json-object "type" "adaptive")))
    (let ((output (or (json-get request "output_config") (json-object))))
      (setf (gethash "effort" output) effort
            (gethash "output_config" request) output)))
  nil)

(-> anthropic--thinking-signature-digest (t) (option string))
(defun anthropic--thinking-signature-digest (block)
  "Return a digest of BLOCK's signed thinking identity, without retaining its text."
  (when (and (json-object-p block) (equal (json-get block "type") "thinking")
             (non-empty-string-p (json-get block "signature")))
    (fact-source-text-digest (json-get block "signature"))))

(-> anthropic--request-signatures (json-object) list)
(defun anthropic--request-signatures (request)
  "Return deduplicated signed thinking identities present in REQUEST."
  (remove-duplicates
   (loop for message across (or (json-get request "messages") #())
         append (let ((content (json-get message "content")))
                  (when (and (vectorp content) (not (stringp content)))
                    (loop for block across content
                          for digest = (anthropic--thinking-signature-digest block)
                          when digest collect digest))))
   :test #'equal))

(-> anthropic--binding-supported-p (json-object) boolean)
(defun anthropic--binding-supported-p (request)
  "Return true only for the thinking modes supporting binding controls."
  (let ((thinking (json-get request "thinking")))
    (if (json-object-p thinking)
        (not (null (member (json-get thinking "type") '("enabled" "adaptive")
                           :test #'equal)))
        (and (null thinking) (anthropic--adaptive-model-p (json-get request "model"))))))

(-> anthropic--apply-binding-policy (json-object conversation) null)
(defun anthropic--apply-binding-policy (request conversation)
  "Allow server-side mismatch removal only while a specifically rejected block is sent."
  (when (and (anthropic--binding-supported-p request)
             (intersection (anthropic--request-signatures request)
                           (conversation-anthropic-rejected-thinking conversation)
                           :test #'equal))
    (unless (json-get request "thinking")
      (setf (gethash "thinking" request) (json-object "type" "adaptive")))
    (setf (gethash "block_binding" (json-get request "thinking"))
          (json-object "prefix_mismatch_behavior" "drop_block")))
  nil)

(defmethod conversation--project-record
    ((kind (eql :anthropic-thinking-binding)) conversation properties)
  "Restore a bounded set of specifically rejected signature digests."
  (let ((digests (getf properties :signatures)))
    (when (and (proper-list-p digests) (<= (length digests) 32)
               (every (lambda (digest)
                        (and (stringp digest) (= (length digest) 64)
                             (every (lambda (character) (digit-char-p character 16)) digest)))
                      digests))
      (setf (conversation-anthropic-rejected-thinking conversation)
            (remove-duplicates digests :test #'equal)))))

(-> anthropic--note-binding-rejection (conversation string) null)
(defun anthropic--note-binding-rejection (conversation digest)
  "Persist DIGEST once, retaining at most the newest 32 rejected identities."
  (with-recursive-lock-held ((conversation-append-lock conversation))
    (unless (member digest (conversation-anthropic-rejected-thinking conversation) :test #'equal)
      (let* ((digests (cons digest (conversation-anthropic-rejected-thinking conversation)))
             (record  (list :anthropic-thinking-binding
                            :signatures (subseq digests 0 (min 32 (length digests))))))
        (conversation-append-record conversation record)
        (conversation--project-record (first record) conversation (rest record)))))
  nil)

(-> anthropic--binding-rejected-signature (provider-error json-object) (option string))
(defun anthropic--binding-rejected-signature (condition request)
  "Identify only the indexed thinking block in a documented prefix-binding HTTP 400."
  (let ((message (cl-llm-provider-api:provider-api-error-message condition)))
    (when (and (eql (provider-error-status condition) 400)
               (stringp message)
               (search "signature" message :test #'char-equal)
               (search "thinking.block_binding.prefix_mismatch_behavior" message)
               (search "thinking-binding-controls-2026-08-01" message))
      (multiple-value-bind (match groups)
          (cl-ppcre:scan-to-strings "messages\\.([0-9]+)\\.content\\.([0-9]+)" message)
        (when match
          (let* ((messages    (json-get request "messages"))
                 (index       (parse-integer (aref groups 0)))
                 (content     (and (vectorp messages) (< index (length messages))
                                   (json-get (aref messages index) "content")))
                 (block-index (parse-integer (aref groups 1))))
            (when (and (vectorp content) (not (stringp content))
                       (< block-index (length content)))
              (anthropic--thinking-signature-digest (aref content block-index)))))))))


;;;; -- Anthropic Transport --

(defgeneric provider-post-messages-request (provider request &key credentials)
  (:documentation
   "Post the Messages REQUEST of PROVIDER with CREDENTIALS and return the values of the response stream."))

(-> anthropic--request-betas (&optional json-object) list)
(defun anthropic--request-betas (&optional request)
  "Return the names of the betas that REQUEST uses, which is the one of a scoped binding control."
  (when (and request (json-object-p (json-get request "thinking"))
             (json-get (json-get request "thinking") "block_binding"))
    (list "thinking-binding-controls-2026-08-01")))

(-> anthropic--protocol-headers (&optional json-object) list)
(defun anthropic--protocol-headers (&optional request)
  "Return the Messages headers without credentials and the beta required by a scoped binding control."
  (append
   (list (cons "anthropic-version" *anthropic-api-version*)
         (cons "Content-Type" "application/json")
         (cons "Accept" "text/event-stream")
         (cons "User-Agent" (provider-user-agent)))
   (when-let ((betas (anthropic--request-betas request)))
     (list (cons "anthropic-beta" (format nil "~{~A~^,~}" betas))))))

(-> anthropic--request-headers (oauth-credentials &optional json-object) list)
(defun anthropic--request-headers (credentials &optional request)
  "Return authenticated headers and the beta required by a scoped binding control."
  (cons (cons "x-api-key" (oauth-credentials-access-token credentials))
        (anthropic--protocol-headers request)))

(defmethod provider-post-messages-request
    ((provider anthropic-api-key-provider) (request hash-table) &key credentials)
  "Post REQUEST to the configured Messages endpoint with the API key of CREDENTIALS."
  (provider-post-event-stream
   (config :provider-endpoint (provider-configuration provider))
   (json-encode-utf8 request)
   :headers (anthropic--request-headers credentials request)))

(defmethod provider-open-response-stream
    ((provider anthropic-api-key-provider) (request hash-table) &key credentials conversation)
  "Open an SSE request, recovering once from an identified thinking-prefix mismatch."
  (declare (type oauth-credentials credentials)
           (type conversation conversation))
  (labels ((send ()
             "Normalize transport failures before applying the narrow recovery policy."
             (handler-case
                 (provider-post-messages-request provider request :credentials credentials)
               (http-request-failed (condition)
                 (provider-signal-transport-failure provider condition)))))
    (handler-case (send)
      (provider-error (condition)
        (let ((digest (anthropic--binding-rejected-signature condition request)))
          (unless (and digest (anthropic--binding-supported-p request)
                       (or (null (json-get request "thinking"))
                           (not (json-get (json-get request "thinking") "block_binding"))))
            (error condition))
          (anthropic--note-binding-rejection conversation digest)
          (anthropic--apply-binding-policy request conversation)
          (send))))))
