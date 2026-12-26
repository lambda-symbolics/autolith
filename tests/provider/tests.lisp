(in-package #:autolith)

;;;; -- Subsystem Tests --

(-> test-provider-rate-limits () null)
(defun test-provider-rate-limits ()
  "Test rate limit header parsing into portable snapshots."
  (let ((snapshot (provider-rate-limit-snapshot
                   '(("x-codex-primary-used-percent" . "28.5")
                     ("x-codex-primary-window-minutes" . "300")
                     ("x-codex-primary-reset-at" . "1783000000")
                     ("x-codex-secondary-used-percent" . "45")
                     ("x-codex-secondary-window-minutes" . "10080")))))
    (test-assert (= (getf (getf snapshot :primary) :window-minutes) 300)
                 "primary rate limit windows parse their minutes")
    (test-assert (= (round (* 10 (getf (getf snapshot :primary)
                                       :used-percent)))
                    285)
                 "decimal used percents parse without the Lisp reader")
    (test-assert (= (getf (getf snapshot :primary) :resets-at)
                    (unix-time->universal-time 1783000000))
                 "reset times convert from the POSIX epoch")
    (test-assert (= (getf (getf snapshot :secondary) :used-percent) 45)
                 "secondary rate limit windows parse")
    (test-assert (null (getf (getf snapshot :secondary) :resets-at))
                 "missing reset headers stay absent"))
  (test-assert (null (provider-rate-limit-snapshot
                      '(("content-type" . "text/event-stream"))))
               "absent rate limit headers produce no snapshot")
  (test-assert
   (search "model_not_found means this model is unavailable"
           (provider--http-error-message
            404
            "{\"error\":{\"message\":\"model_not_found means this model is unavailable\"}}"))
   "HTTP errors surface the provider's own explanation")
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (provider      (provider-create configuration))
         (condition
           (make-condition
            'http-request-failed
            :body    "rate limited"
            :status  429
            :headers '(("x-request-id" . "request-429")
                       ("x-codex-primary-used-percent" . "100")
                       ("x-codex-primary-window-minutes" . "300"))
            :uri     nil
            :method  ':post)))
    (unwind-protect
         (progn
           (test-assert
            (handler-case
                (progn
                  (provider-signal-http-failure provider condition)
                  nil)
              (provider-retryable-error (error)
                (and (= (provider-error-status error) 429)
                     (string= (provider-error-request-id error)
                              "request-429"))))
            "HTTP 429 is eligible for bounded retry")
           (test-assert
            (and (handler-case
                     (progn
                       (provider--signal-http-status-failure
                        provider 408
                        :headers '(("Retry-After" . "3")))
                       nil)
                   (provider-retryable-error (error)
                     (= (provider-error-status error) 408)))
                 (not (provider-retryable-status-p provider 408 nil)))
            "Retry-After makes an otherwise terminal status retryable")
           (test-assert
            (= (getf (getf (provider-rate-limits provider) :primary)
                     :used-percent)
               100)
            "HTTP error headers refresh the visible rate limit snapshot")
           (let ((stream-condition
                   (make-condition
                    'http-request-failed
                    :body    (make-string-input-stream
                              "{\"error\":{\"message\":\"input item is not supported\"}}")
                    :status  400
                    :headers '(("request-id" . "request-400"))
                    :uri     nil
                    :method  ':post)))
             (test-assert
              (handler-case
                  (progn
                    (provider-signal-http-failure provider stream-condition)
                    nil)
                (provider-error (error)
                  (and (= (provider-error-status error) 400)
                       (string= (provider-error-request-id error)
                                "request-400")
                       (search "input item is not supported"
                               (format nil "~A" error))
                       (search "input item is not supported"
                               (or (provider-error-response error) ""))
                       t)))
              "a streamed failure body reaches both the message and the response"))
           (dolist (status '(500 503))
             (let ((transient-condition
                     (make-condition
                      'http-request-failed
                      :body    "temporary provider failure"
                      :status  status
                      :headers nil
                      :uri     nil
                      :method  ':post)))
               (test-assert
                (handler-case
                    (progn
                      (provider-signal-http-failure provider transient-condition)
                      nil)
                  (provider-retryable-error (error)
                    (= (provider-error-status error) status)))
                (format nil "HTTP ~D is eligible for bounded retry" status)))))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> provider-tests--request-tools (json-object) vector)
(defun provider-tests--request-tools (request)
  "Return REQUEST's top-level standard Responses tools."
  (json-get request "tools"))

(-> provider-tests--request-tool-of-type
    (json-object string) (option json-object))
(defun provider-tests--request-tool-of-type (request type)
  "Return REQUEST's first standard Responses tool whose type equals TYPE."
  (find type
        (provider-tests--request-tools request)
        :key  (lambda (tool)
                (and (json-object-p tool)
                     (json-get tool "type")))
        :test #'equal))

(-> provider-tests--search-filter-schemas () vector)
(defun provider-tests--search-filter-schemas ()
  "Return one ordinary namespace and the local web namespace."
  (json-array
   (json-object
    "type" "namespace"
    "name" "resource"
    "tools" (json-array
             (json-object "name" "read"
                          "description" "Read a resource."
                          "parameters" (json-object "type" "object"))))
   (json-object
    "type" "namespace"
    "name" "web"
    "tools" (json-array
             (json-object "name" "run"
                          "description" "Search the web."
                          "parameters" (json-object "type" "object"))
             (json-object "name" "gist"
                          "description" "Retrieve one page as Markdown."
                          "parameters" (json-object "type" "object"))))))

(-> test-provider-reserved-web-schema () null)
(defun test-provider-reserved-web-schema ()
  "Test that web.run can be declared eagerly or loaded through native discovery."
  (with-test-configuration (configuration)
    (let ((registry     (make-default-tool-registry :configuration configuration))
          (conversation (conversation-create configuration)))
      (unwind-protect
           (let* ((schemas
                    (tool-registry-provider-schemas registry :canonical-names '("web.run")))
                  (eager
                    (provider-family-create
                     ':codex (configuration-copy configuration :model   "gpt-5.3-codex"
                                                 :provider-validation-p nil)))
                  (deferred
                    (provider-family-create
                     ':codex (configuration-copy configuration :model   "gpt-6.1-sol"
                                                 :provider-validation-p nil)))
                  (expected (web-run-provider-schema)))
             (setf (gethash "name" expected) (provider-wire-tool-name eager "web" "run"))
             (dolist (scenario (list (cons eager ':auto) (cons deferred '("web" "run"))))
               (let* ((*provider-tool-choice* (rest scenario))
                      (request                (provider-request-object (first scenario) conversation schemas))
                      (tools                  (provider-tests--request-tools request)))
                 ;; The encoder uses a different Lisp value for JSON false.
                 (test-assert (equalp (json-decode (json-encode tools)) (vector expected))
                              "Eager and forced requests declare the complete reserved web tool.")))
             (let* ((request (provider-request-object deferred conversation schemas))
                    (tools   (provider-tests--request-tools request))
                    (search  (provider-tests--request-tool-of-type request "tool_search"))
                    (call    (json-object "type" "tool_search_call" "call_id" "web-search"
                                          "execution" "client" "status" "completed"
                                          "arguments" (json-object "query" "web.run")))
                    (output  (provider-answer-tool-search deferred call schemas)))
               (test-assert (and (= (length tools) 1) (equal (json-get search "execution") "client"))
                            "A web-only request starts with client tool discovery.")
               (conversation-append-provider-item conversation call)
               (conversation-append-provider-item conversation output)
               (let* ((request   (provider-request-object deferred conversation schemas))
                      (replayed  (find "tool_search_output" (json-get request "input") :test #'equal
                                       :key                                                  (lambda (item) (json-get item "type"))))
                      (namespace (and replayed (first (coerce (json-get replayed "tools") 'list))))
                      (web       (web-run-provider-schema)))
                 (setf (gethash "defer_loading" web) t)
                 (test-assert (and (equal (json-get replayed "call_id") "web-search")
                                   (equal (json-get namespace "name") "web")
                                   (equalp (json-decode (json-encode (json-get namespace "tools")))
                                           (vector web)))
                              "The search result carries the complete reserved web tool on replay."))))
        (tool-registry-close-runtime-state registry))))
  nil)

(-> provider-test--tool-result-forms (model-provider conversation) list)
(defun provider-test--tool-result-forms (provider conversation)
  "Return, per tool result PROVIDER sends for CONVERSATION, the field that calls it failed.

A result is its own Responses item, a tool_result block or a function
response. The form is :IS-ERROR or :ERROR for a failed result, NIL for a plain
one, and the list of unexpected field names for an item with more fields than
a Responses function-call output has."
  (let ((body (provider-request-object provider conversation (json-array))))
    (flet ((parts (messages field)
             "Return every element of FIELD across MESSAGES."
             (loop for message across messages
                   for content = (json-get message field)
                   when (vectorp content)
                     append (coerce content 'list))))
      (append
       (loop for item across (or (json-get body "input") #())
             when (json-string= (json-get item "type") "function_call_output")
               collect (loop for field being the hash-keys of item
                             unless (member field '("type" "call_id" "output") :test #'string=)
                               collect field))
       (loop for block in (parts (or (json-get body "messages") #()) "content")
             when (json-string= (json-get block "type") "tool_result")
               collect (and (eq (json-get block "is_error") t) ':is-error))
       (loop for part in (parts (or (json-get body "contents") #()) "parts")
             for response = (json-get part "functionResponse")
             when response
               collect (and (nth-value 1 (gethash "error" (json-get response "response")))
                            ':error))))))

(-> test-provider-failed-tool-results () null)
(defun test-provider-failed-tool-results ()
  "Test Anthropic and Gemini requests mark failed tool results and Codex requests do not."
  (with-test-configuration (configuration)
    (let ((cases
            (list (list (anthropic-provider-create
                         (configuration-copy configuration :model "claude-haiku-4-5-20251001"))
                        ':is-error nil)
                  (list (test-vertex-gemini-provider configuration) ':error t)
                  (list (provider-create configuration) nil t))))
      (loop for (provider failed forced-p) in cases
            do (let* ((configuration (provider-configuration provider))
                      (conversation  (conversation-create configuration))
                      (results
                        '(("call-1" :output "contents" :success-p t)
                          ("call-2" :output "fs.read failed: no such file" :success-p nil)
                          ("call-3" :output "Tool fs.read was not executed." :success-p nil
                           :category :mechanics)
                          ("call-4" :output "This call was not executed." :success-p nil
                           :persistence :next-response))))
                 (conversation-append-user-message conversation "read the files")
                 (loop for (call-id . arguments) in results
                       do (conversation-append-provider-item
                           conversation
                           (json-object "type" "function_call" "namespace" "fs" "name" "read"
                                        "call_id" call-id "arguments" "{}")
                           :persistence (getf arguments :persistence ':durable))
                          (apply #'conversation-append-tool-result conversation call-id
                                 :tool-name "fs.read" arguments))
                 (test-assert
                  (equal (provider-test--tool-result-forms provider conversation)
                         (list nil failed failed failed))
                  (format nil "~A marks each failed tool result and no successful one"
                          (type-of provider)))
                 (let ((reloaded (conversation-load-by-id
                                  configuration (conversation-identifier conversation))))
                   (test-assert
                    (equal (provider-test--tool-result-forms provider reloaded)
                           (list nil failed failed))
                    (format nil "~A marks the same durable results after a reload"
                            (type-of provider)))
                   (test-compaction-request provider reloaded :forced-p forced-p))))))
  nil)

(-> test-provider-tool-choice () null)
(defun test-provider-tool-choice ()
  "Disable tool calls on every wire format while keeping the same tool definitions."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (registry      (make-default-tool-registry :configuration configuration))
         (conversation  (conversation-create configuration :identifier "tool-choice")))
    (unwind-protect
         (progn
           (conversation-append-user-message conversation "Answer now.")
           (loop for (label provider choice-of) in
                 (list (list "Responses" (provider-create configuration)
                             (lambda (request) (json-get request "tool_choice")))
                       (list "Chat Completions"
                             (openai-compatible-provider-create
                              configuration :name                "choice-openai"
                                            :family              ':openai
                                            :headers             nil
                                            :reasoning-parameter nil
                                            :stream-usage-p      t)
                             (lambda (request) (json-get request "tool_choice")))
                       (list "Messages" (anthropic-provider-create configuration)
                             (lambda (request)
                               (json-get (json-get request "tool_choice") "type")))
                       (list "GenerateContent"
                             (test-vertex-gemini-provider configuration)
                             (lambda (request)
                               (let ((tool-configuration (json-get request "toolConfig")))
                                 (if tool-configuration
                                     (string-downcase
                                      (json-get (json-get tool-configuration
                                                          "functionCallingConfig")
                                                "mode"))
                                     "auto")))))
                 do (flet ((encode (choice)
                             "Encode PROVIDER's request with tool CHOICE."
                             (let ((*provider-tool-choice* choice))
                               (provider-request-object
                                provider conversation
                                (tool-registry-provider-schemas registry)))))
                      (let ((automatic (encode ':auto))
                            (disabled  (encode ':none)))
                        (test-assert
                         (and (equal (funcall choice-of automatic) "auto")
                              (equal (funcall choice-of disabled) "none"))
                         (format nil "~A requests carry the bound tool choice" label))
                        (test-assert
                         (string= (json-encode (json-get (or (json-get disabled "request")
                                                             disabled)
                                                         "tools"))
                                  (json-encode (json-get (or (json-get automatic "request")
                                                             automatic)
                                                         "tools")))
                         (format nil "~A requests keep their tool definitions" label))))))
      (tool-registry-close-runtime-state registry)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-provider-prompt-cache-ttl () null)
(defun test-provider-prompt-cache-ttl ()
  "Request the configured cache lifetime on Claude routes and nowhere else."
  (with-test-environment (("AUTOLITH_OPENROUTER_PROVIDER_ROUTING" nil))
    (with-test-configuration (configuration)
      (setf (configuration-validation-deferred-p configuration) t)
      (let ((conversation (conversation-create configuration :identifier "cache-ttl")))
        (conversation-append-user-message conversation "Cache this history.")
        (labels ((controls (value)
                   "Return every cache_control object inside the JSON VALUE."
                   (cond
                     ((json-object-p value)
                      (append (let ((control (json-get value "cache_control")))
                                (and control (list control)))
                              (loop for child being the hash-values of value
                                    append (controls child))))
                     ((and (vectorp value) (not (stringp value)))
                      (loop for child across value
                            append (controls child)))
                     (t
                      nil)))

                 (request (route model ttl)
                   "Encode a request through ROUTE to MODEL with cache lifetime TTL."
                   (setf (config :prompt-cache-ttl configuration) ttl
                         (config :model configuration)
                         (if (eq route ':openrouter) (openrouter--model-name model) model))
                   (provider-request-object (if (eq route ':openrouter)
                                                (openrouter-provider-create configuration)
                                                (anthropic-provider-create configuration))
                                            conversation (json-array))))
          (dolist (case '((:anthropic  "claude-haiku-4-5"           :5m   (nil))
                          (:anthropic  "claude-haiku-4-5"           :1h   ("1h"))
                          (:openrouter "anthropic/claude-haiku-4.5" :5m   (nil))
                          (:openrouter "anthropic/claude-haiku-4.5" :1h   ("1h"))
                          (:openrouter "openai/gpt-5.1"             :1h   (nil))))
            (destructuring-bind (route model ttl expected) case
              (test-assert (equal expected
                                  (remove-duplicates
                                   (mapcar (lambda (control) (json-get control "ttl"))
                                           (controls (request route model ttl)))
                                   :test #'equal))
                           (format nil "~A ~A markers request lifetime ~A" route model ttl))))
          (test-assert (equal (conversation-prompt-cache-key conversation)
                              (json-get (request ':openrouter "anthropic/claude-haiku-4.5" ':5m)
                                        "session_id"))
                       "OpenRouter requests carry the conversation's session identifier")))))
  nil)

(-> test-provider-shared-items-breakpoint () null)
(defun test-provider-shared-items-breakpoint ()
  "End shared leading items at their own cache marker on Claude routes."
  (with-test-environment (("AUTOLITH_OPENROUTER_PROVIDER_ROUTING" nil))
    (with-test-configuration (configuration)
      (setf (configuration-validation-deferred-p configuration) t)
      (let ((conversation (conversation-create configuration :identifier "shared-items")))
        (conversation-append-user-message conversation "Shared views.")
        (conversation-append-user-message conversation "Task: one question.")
        (flet ((breakpoints (route count)
                 "Return the cache marker paths of a request through ROUTE sharing COUNT items."
                 (setf (config :model configuration)
                       (if (eq route ':openrouter)
                           (openrouter--model-name "anthropic/claude-haiku-4.5")
                           "claude-haiku-4-5"))
                 (let ((*provider-shared-item-count* count))
                   (let ((provider (if (eq route ':openrouter) (openrouter-provider-create configuration) (anthropic-provider-create configuration))))
                    (mapcar #'first (getf (provider-cache-wire-plan provider (provider-request-object provider conversation (json-array))) :breakpoints))))))
          (test-assert (and (member '("messages" 0 "content" 0) (breakpoints ':anthropic 1)
                                    :test #'equal)
                            (not (member '("messages" 0 "content" 0) (breakpoints ':anthropic 0)
                                         :test #'equal)))
                       "Messages marks the shared block inside the merged user message")
          (test-assert (and (member '("messages" 1 "content" 0) (breakpoints ':openrouter 1)
                                    :test #'equal)
                            (not (member '("messages" 1 "content" 0) (breakpoints ':openrouter 0)
                                         :test #'equal)))
                       "Chat marks the end of the shared message")
          (conversation-append-provider-item
           conversation
           (json-object "type" "function_call" "namespace" "skill" "name" "load"
                        "call_id" "volatile-call" "arguments" "{}")
           :persistence ':next-response)
          (conversation-append-tool-result conversation "volatile-call"
                                           :tool-name   "skill.load"
                                           :output      "Blocked."
                                           :success-p   nil
                                           :persistence ':next-response)
          (test-assert (member '("messages" 1 "content" 0) (breakpoints ':openrouter 1)
                               :test #'equal)
                       "Chat keeps the shared marker beside one-response exchanges")))))
  nil)

(defclass cost-test-provider (subscription-provider)
  ((usage
    :initarg       :usage
    :reader        cost-test-provider-usage
    :documentation "The usage every response reports."))
  (:documentation "A configured provider answering every request with fixed usage."))

(defmethod provider-stream-turn
    ((provider cost-test-provider) (conversation conversation)
     &key tool-namespaces event-callback goal-context compaction-p)
  "Answer with the provider's fixed usage."
  (declare (ignore tool-namespaces event-callback goal-context compaction-p))
  (agent-test-result (make-identifier) (list (agent-test-message "priced"))
                     :usage (cost-test-provider-usage provider)))

(-> test-provider-cost () null)
(defun test-provider-cost ()
  "Price requests from settings or list prices, count unpriced ones, and enforce the limit."
  (with-test-configuration (configuration)
    (setf (configuration-validation-deferred-p configuration) t)
    (let* ((*provider-cost-ledger* (make-cost-ledger))
           (conversation           (conversation-create configuration :identifier "cost"))
           (provider
             (make-instance 'cost-test-provider
                            :configuration configuration
                            :usage         (json-object "input_tokens"        1000000
                                                        "cached_input_tokens" 500000
                                                        "output_tokens"       100000))))
      (flet ((list-price ()
               "Return the direct Anthropic route's price for the configured model."
               (provider-model-price (anthropic-provider-create configuration) configuration)))
        (setf (config :model configuration) "claude-opus-5-5")
        (test-assert (and (= (model-price-input (list-price)) 4)
                          (= (model-price-cache-write (list-price)) 5))
                     "Anthropic list prices charge five-minute cache writes at 1.25 times input")
        (setf (config :prompt-cache-ttl configuration) ':1h)
        (test-assert (= (model-price-cache-write (list-price)) 8)
                     "a one-hour cache lifetime doubles the write price"))
      (setf (config :model configuration) "claude-haiku-5-5")
      (let ((anthropic (anthropic-provider-create configuration)))
        (test-assert (null (provider-model-price anthropic configuration))
                     "tiered prices require observed prompt usage")
        (dolist (case '((100000 1/10 1/100 1/2) (100001 1/2 1/20 5/2)))
          (destructuring-bind (tokens input cached output) case
            (let ((price (provider-model-price
                          anthropic configuration
                          :usage (json-object "input_tokens" tokens))))
              (test-assert (and (= (model-price-input price) input)
                                (= (cl-llm-provider-api:model-price-cache-read price) cached)
                                (= (model-price-cache-write price) (* 2 input))
                                (= (cl-llm-provider-api:model-price-output price) output))
                           "Haiku 5.5 selects all rates at the 100k prompt boundary"))))
        (setf (config :model-prices configuration)
              "{\"claude-haiku-5-5\": {\"input\": 7, \"cache_read\": 1, \"output\": 9}}")
        (test-assert (= (model-price-input
                         (provider-model-price anthropic configuration
                                               :usage (json-object "input_tokens" 100001)))
                        7)
                     "configured rates override prompt-length tiers")
        (setf (config :model-prices configuration) ""))
      (setf (config :model configuration) "local-model")
      (provider-stream-turn provider conversation)
      (test-assert (equal (getf (cost-ledger-summary *provider-cost-ledger*) :counts)
                          '(:reported 0 :estimated 0 :unpriced 1 :unknown 0))
                   "a request without a price is counted as unpriced")
      (setf (config :model-prices configuration)
            "{\"local-model\": {\"input\": 2, \"cache_read\": 0.2, \"output\": 10}}")
      (provider-stream-turn provider conversation)
      (test-assert (= (cost-ledger-total *provider-cost-ledger*) 21/10)
                   "configured prices estimate each token category")
      (test-assert (search "$2.1000 this process, 1 request unpriced"
                           (application--cost-description configuration))
                   "status reports spending next to unpriced requests")
      (setf (config :cost-limit configuration) 2)
      (test-assert (handler-case (progn (provider-stream-turn provider conversation) nil)
                     (cost-limit-reached ()
                       t))
                   "requests past the cost limit are refused")
      (test-assert (= (cost-ledger-total *provider-cost-ledger*) 21/10)
                   "a refused request records nothing")
      (let ((*provider-cost-ledger*         (make-cost-ledger))
            (*bounded-retry-sleep-function* #'identity)
            (attempts                       0)
            (failing                        (make-instance
                                             'cost-test-provider
                                             :configuration      configuration
                                             :credential-manager (mistral-credential-manager-create configuration))))
        (setf (config :cost-limit configuration) 4)
        (test-assert (handler-case
                         (provider--call-with-bounded-retries
                          failing
                          (lambda (refresh callback)
                            (declare (ignore refresh))
                            (incf attempts)
                            (funcall callback
                                     (make-instance 'provider-response-metadata-event
                                                    :metadata (make-instance 'provider-response-metadata
                                                                             :usage (cost-test-provider-usage provider))))
                            (error 'provider-retryable-error :message "truncated" :generation-started-p t))
                          #'identity)
                       (cost-limit-reached ()
                         t))
                     "the cost of failed attempts stops the retries at the limit")
        (test-assert (and (= attempts 2)
                          (= (cost-ledger-total *provider-cost-ledger*) 42/10))
                     "each failed attempt is priced exactly once"))))
  nil)

(-> test-provider-request-tool-filtering () null)
(defun test-provider-request-tool-filtering ()
  "Test local web schemas are sent only when the request can execute them."
  (let* ((base-configuration (test-configuration))
         (root               (test-configuration-root base-configuration))
         (disabled-configuration
           (configuration-copy base-configuration :web-search-mode ':disabled))
         (schemas            (provider-tests--search-filter-schemas)))
    (unwind-protect
         (progn
           (let ((filtered
                   (provider-request-tool-namespaces
                    (provider-create base-configuration) schemas :hosted-web-search-p t)))
             (test-assert
              (= (length filtered) 2)
              "hosted search suppresses only the provider-backed web.run tool")
             (let ((entry (find-if
                           (lambda (candidate)
                             (json-string= (json-get candidate "name") "web"))
                           (coerce filtered 'list))))
               (test-assert
                (and entry
                     (= (length (json-get entry "tools")) 1)
                     (json-string=
                      (json-get (aref (json-get entry "tools") 0) "name")
                      "gist"))
                "hosted search keeps the independent web_extra.gist tool")))
           (test-assert
            (and (provider-hosted-web-search-tools-p
                  (list (json-object "type" "web_search_preview")))
                 (not (provider-hosted-web-search-tools-p
                       (list (json-object "type" "code_interpreter")))))
            "only actual hosted search declarations suppress local web tools")
           (let* ((conversation
                    (conversation-create disabled-configuration
                                         :identifier "responses-search-filter"))
                  (provider  (provider-create disabled-configuration))
                  (request
                    (progn
                      (conversation-append-user-message conversation "inspect")
                      (provider-request-object provider conversation schemas)))
                  (tools     (json-get request "tools"))
                  (namespace (aref tools 0))
                  (web       (aref tools 1)))
             (test-assert
              (and (= (length tools) 3)
                   (json-string= (json-get namespace "type") "namespace")
                   (json-string= (json-get namespace "name") "resource")
                   (json-string= (json-get web "name") "web")
                   (= (length (json-get web "tools")) 1)
                   (json-string=
                    (json-get (aref (json-get web "tools") 0) "name")
                    "gist")
                   (json-string= (json-get (aref tools 2) "type")
                                 "tool_search"))
              "Responses keeps web_extra.gist but omits web.run when search is disabled"))
           (let* ((conversation
                    (conversation-create disabled-configuration
                                         :identifier "chat-search-filter"))
                  (provider
                    (openai-compatible-provider-create
                     disabled-configuration
                     :name                "search-filter"
                     :family              ':codex
                     :headers             nil
                     :reasoning-parameter nil))
                  (request
                    (progn
                      (conversation-append-user-message conversation "inspect")
                      (provider-request-object provider conversation schemas)))
                  (tools (json-get request "tools")))
             (test-assert
              (and (= (length tools) 2)
                   (string= (json-get
                             (json-get (aref tools 0) "function")
                             "description")
                            "Read a resource.")
                   (string= (json-get
                             (json-get (aref tools 1) "function")
                             "description")
                            "Retrieve one page as Markdown."))
              "Chat Completions keeps web_extra.gist but omits web.run when search is disabled"))
           (let* ((configuration
                    (configuration-copy
                     (configuration-copy
                      disabled-configuration :model "claude-haiku-4-5-20251001")
                     :web-search-mode ':disabled))
                  (conversation
                    (conversation-create configuration
                                         :identifier "anthropic-search-filter"))
                  (provider (anthropic-provider-create configuration))
                  (request
                    (progn
                      (conversation-append-user-message conversation "inspect")
                      (provider-request-object provider conversation schemas)))
                  (tools    (json-get request "tools")))
             (test-assert
              (and (= (length tools) 2)
                   (string= (json-get (aref tools 0) "description")
                            "Read a resource.")
                   (string= (json-get (aref tools 1) "description")
                            "Retrieve one page as Markdown."))
              "Anthropic keeps web_extra.gist but omits web.run when search is disabled"))
           (dolist (configuration (list base-configuration disabled-configuration))
             (let* ((filtered
                      (provider-tool-search-namespaces
                       (grok-provider-create configuration) schemas))
                    (web (find "web" filtered
                               :key  (lambda (entry) (json-get entry "name"))
                               :test #'equal)))
               (test-assert
                (and web
                     (= (length (json-get web "tools")) 1)
                     (json-string=
                      (json-get (aref (json-get web "tools") 0) "name") "gist"))
                "Grok advertises page retrieval with backend search enabled or disabled")))
           (let ((search-only
                   (json-array
                    (json-object "type" "namespace" "name" "web"
                                 "tools" (json-array (json-object "name" "run"))))))
             (test-assert
              (and (zerop (length (provider-request-tool-namespaces
                                   (provider-create disabled-configuration) search-only)))
                   (zerop (length (provider-tool-search-namespaces
                                   (grok-provider-create base-configuration)
                                   search-only))))
              "filtering the sole search tool omits the empty namespace")))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-provider-deferred-tool-models () null)
(defun test-provider-deferred-tool-models ()
  "Test the deferred-tool capability gate over registered and hypothetical names."
  (dolist (registered-model
           (provider-registration-models (provider-registration-find "chatgpt")))
    (test-assert
     (provider-deferred-tool-model-p (provider-model-name registered-model))
     (format nil "registered Codex model ~A defers tool loading"
             (provider-model-name registered-model))))
  (dolist (entry '(("gpt-6.1-sol" . t)
                   ("gpt-6.1-terra" . t)
                   ("gpt-6-astra" . t)
                   ("gpt-6-sol" . t)
                   ("gpt-6-luna" . t)
                   ("gpt-6" . t)
                   ("gpt-7.2-nova" . t)
                   ("gpt-5.6-terra" . t)
                   ("gpt-5.4-codex" . t)
                   ("gpt-5.7-codex" . t)
                   ("gpt-5.3-codex" . nil)
                   ("gpt-5-codex" . nil)
                   ("gpt-5." . nil)
                   ("gpt-" . nil)
                   ("gpt-x-sol" . nil)
                   ("grok-4.5" . nil)))
    (test-assert
     (eq (provider-deferred-tool-model-p (first entry)) (rest entry))
     (format nil "model ~A ~:[keeps eager tools~;defers tool loading~]"
             (first entry) (rest entry))))
  nil)

(-> test-provider-deferred-tool-loading () null)
(defun test-provider-deferred-tool-loading ()
  "Test Codex native namespace discovery and exact eager fallback."
  (let* ((base-configuration (test-configuration))
         (root               (test-configuration-root base-configuration))
         (schemas
           (json-array
            (json-object
             "type" "namespace"
             "name" "resource"
             "description" "Read and edit model-addressable resources."
             "tools"
             (json-array
              (json-object
               "name" "read"
               "description" "Read one resource."
               "parameters"
               (json-object
                "type" "object"
                "properties" (json-object
                              "uri" (json-object "type" "string")))))))))
    (unwind-protect
         (let* ((configuration
                  (configuration-copy base-configuration
                                        :model             "gpt-5.6-terra"
                                        :working-directory root))
                (provider  (provider-create configuration))
                (conversation
                  (conversation-create configuration
                                       :identifier "deferred-tools"))
                (request   (provider-request-object provider conversation schemas))
                (tools     (json-get request "tools"))
                (namespace (aref tools 0))
                (child     (aref (json-get namespace "tools") 0))
                (call      (json-object "type" "function_call"
                                        "call_id" "call-1"
                                        "namespace" "resource"
                                        "name" "read"
                                        "arguments" "{}")))
           (test-assert
            (and (provider-deferred-tool-loading-p provider)
                 (= (length tools) 2)
                 (json-string= (json-get namespace "type") "namespace")
                 (json-string= (json-get namespace "name") "resource")
                 (json-string= (json-get child "name") "read")
                 (eq (json-get child "defer_loading") t)
                 (json-string= (json-get (aref tools 1) "type") "tool_search"))
            "capable Codex requests defer tools inside native namespaces")
           (let* ((*provider-tool-choice* '("annealing" "submit"))
                  (submission             (rlm--submission-namespaces *provider-tool-choice* *annealing-review-contract*))
                  (mixed                  (json-get (provider-request-object
                                                     provider conversation
                                                     (concatenate 'vector schemas submission))
                                                    "tools"))
                  (call
                    (provider-normalize-output-item
                     provider (json-object "type" "function_call" "call_id" "submission-1"
                                           "name" (json-get (aref mixed 2) "name")
                                           "arguments" "{\"decisions\":[]}"))))
             (test-assert
              (and (equal (map 'list (lambda (tool) (json-get tool "type")) mixed)
                          '("namespace" "tool_search" "function"))
                   (eq (json-get (aref (json-get (aref mixed 0) "tools") 0) "defer_loading") t))
              "an explicitly forced namespace is eager while other namespaces are deferred")
             (test-assert (and (equal (json-get call "namespace") "annealing")
                               (equal (json-get call "name") "submit"))
                          "a flat response normalizes to the current dispatch name")
             (conversation-append-provider-item conversation call)
             (conversation-append-tool-result conversation "submission-1" :output "Correct the submission.")
             (let* ((request   (provider-request-object provider conversation submission))
                    (tools     (json-get request "tools"))
                    (choice    (json-get request "tool_choice"))
                    (input     (json-get request "input"))
                    (replayed  (find-if #'function-call-item-p input))
                    (output    (find-if #'function-call-output-item-p input))
                    (wire-name (provider-wire-tool-name provider "annealing" "submit")))
               (test-assert
                (and (= (length tools) 1)
                     (equal (json-get (aref tools 0) "type") "function")
                     (equal (json-get (aref tools 0) "name") wire-name)
                     (eq (json-get (aref tools 0) "strict") t)
                     (equalp (json-get (json-get (aref tools 0) "parameters") "required") #("decisions"))
                     (equal (json-get choice "type") "function")
                     (equal (json-get choice "name") wire-name))
                "the forced choice names the only function and the function declares strict arguments")
               (test-assert
                (and replayed output
                     (equal (json-get replayed "name") wire-name)
                     (null (json-get replayed "namespace"))
                     (equal (json-get replayed "call_id") "submission-1")
                     (equal (json-get output "call_id") "submission-1"))
                "a rejected eager call and its output replay with the same call identifier")))
           (let* ((future-configuration
                    (configuration-copy configuration
                                        :model                 "gpt-5.7-codex"
                                        :provider-validation-p nil))
                  (future-provider (provider-create future-configuration)))
             (test-assert
              (provider-deferred-tool-loading-p future-provider)
              "future GPT models retain documented deferred-tool support"))
           (let* ((fallback-configuration
                    (configuration-copy configuration :model   "gpt-5.3-codex"
                                        :provider-validation-p nil))
                  (fallback-provider (provider-create fallback-configuration))
                  (fallback-tools    (provider-wire-tools fallback-provider schemas))
                  (fallback-call
                    (provider-wire-input-item fallback-provider call)))
             (test-assert
              (and (not (provider-deferred-tool-loading-p fallback-provider))
                   (= (length fallback-tools) 1)
                   (json-string= (json-get (aref fallback-tools 0) "type")
                                 "function")
                   (null (find "tool_search" fallback-tools
                               :key  (lambda (tool) (json-get tool "type"))
                               :test #'string=))
                   (null (json-get fallback-call "namespace"))
                   (not (string= (json-get fallback-call "name") "read")))
              "unsupported Codex models retain the exact eager wire fallback"))
           (let* ((eager-characters
                    (length (json-encode
                             (provider-wire-tools
                              (provider-create
                               (configuration-copy configuration :model "gpt-5.3-codex"
                                        :provider-validation-p          nil))
                              schemas))))
                  (visible-characters
                    (length
                     (json-encode
                      (json-array
                       (json-object "type" "namespace"
                                    "name" (json-get namespace "name")
                                    "description"
                                    (json-get namespace "description"))
                       (json-object "type" "tool_search"))))))
             (test-assert
              (< visible-characters eager-characters)
              "deferred discovery reduces model-visible schema characters"))
           (let ((search-tool (aref tools 1)))
             (test-assert
              (and (json-string= (json-get search-tool "execution") "client")
                   (json-object-p (json-get (json-get search-tool "parameters")
                                            "properties"))
                   (json-object-p
                    (json-get (json-get (json-get search-tool "parameters")
                                        "properties")
                              "query")))
              "tool search is declared client-executed with a query parameter"))
           (let* ((search-output
                    (json-object
                     "type" "tool_search_output"
                     "status" "completed"
                     "call_id" "search-1"
                     "execution" "client"
                     "tools" (json-array
                              (json-object
                                "type" "namespace"
                                "name" "resource"
                                "description" "Resources."
                               "tools" (json-array
                                        (json-object
                                         "type" "function"
                                           "name" "read"
                                           "description" "Read a resource."
                                         "defer_loading" t
                                         "parameters"
                                         (json-object "type" "object"
                                                      "properties" (json-object))
                                         "output_schema" nil)
                                        (json-object
                                         "type" "function"
                                         "name" "broken"
                                         "defer_loading" t
                                         "parameters" nil
                                         "output_schema" nil))))))
                  (search-call (json-object "type" "tool_search_call" "call_id" "search-1"
                                            "execution" "client" "status" "completed"
                                            "arguments" (json-object "query" "resource read")))
                  (namespaces  (concatenate 'vector schemas (continuation-tool-namespaces))))
              (conversation-append-provider-item conversation search-call)
              (conversation-append-provider-item conversation search-output)
              (conversation-append-provider-item conversation (provider-normalize-output-item provider call))
              (conversation-append-tool-result conversation "call-1" :output "Read result.")
              (labels ((build (conversation offered &key choice compaction-p)
                         "Build an encoded request with the current declarations."
                         (let ((*provider-tool-choice* choice))
                           (provider-request-object provider conversation offered :compaction-p compaction-p)))

                       (exchange (request)
                         "Encode the historical search and the native and flat calls from REQUEST."
                         (json-encode (remove-if-not
                                       (lambda (item)
                                         (member (json-get item "call_id")
                                                 '("search-1" "call-1" "submission-1") :test #'equal))
                                       (json-get request "input")))))
                (let* ((ordinary           (build conversation namespaces))
                       (baseline           (exchange ordinary))
                       (replayed           (find "tool_search_output" (json-get ordinary "input")
                                                 :test #'equal :key (lambda (item) (json-get item "type"))))
                       (replayed-namespace (aref (json-get replayed "tools") 0))
                       (replayed-child     (aref (json-get replayed-namespace "tools") 0)))
                  (test-assert
                   (and (= (length (json-get replayed "tools")) 1)
                        (= (length (json-get replayed-namespace "tools")) 1)
                        (json-string= (json-get replayed-child "name") "read")
                        (eq (json-get replayed-child "defer_loading") t)
                        (not (nth-value 1 (json-get-present replayed-child "output_schema")))
                        (nth-value 1 (json-get-present replayed-child "strict"))
                        (json-object-p (json-get replayed-child "parameters")))
                   "stored search expansions replay in the deferred wire shape")
                  (let ((native (find "call-1" (json-get ordinary "input") :test #'equal
                                      :key                                       (lambda (item) (json-get item "call_id")))))
                    (test-assert (and (search "tool_search_call" baseline)
                                      (equal (json-get native "namespace") "resource")
                                      (equal (json-get native "name") "read")
                                      (search (provider-wire-tool-name provider "annealing" "submit") baseline)
                                      (not (search "responses_wire_name" baseline)))
                                 "the wire contains the native search and both call forms"))
                  (conversation-append-user-message conversation "Continue the task.")
                  (let* ((loaded (conversation-load (conversation-pathname conversation)))
                         (edited (json-normalize namespaces)))
                    (setf (gethash "description" (aref edited 0)) "Updated resource declaration.")
                    (let ((changed    (build loaded edited))
                          (forced     (build loaded edited :choice '("resource" "read")))
                          (compaction (build loaded namespaces :choice       *continuation-submit-tool*
                                                               :compaction-p t)))
                      (test-assert (and (string= baseline (exchange changed))
                                        (string= baseline (exchange forced))
                                        (string= baseline (exchange compaction)))
                                   "append, reopen, schema edits and both forced choices preserve all old exchanges")
                      (test-assert (and (not (equalp (json-get ordinary "tools") (json-get changed "tools")))
                                        (equal (json-get (json-get forced "tool_choice") "name")
                                               (provider-wire-tool-name provider "resource" "read"))
                                        (equalp (json-get ordinary "tools") (json-get compaction "tools")))
                                   "the edited and forced declarations affect only the current tool offering"))
                    (let* ((other-configuration
                             (configuration-copy configuration :model "claude-haiku-5-5"))
                           (other-provider (anthropic-provider-create other-configuration))
                           (other-request  (provider-request-object other-provider loaded #()))
                           (other-wire     (json-encode other-request)))
                      (test-assert (and (search "submission-1" other-wire)
                                        (not (search "responses_wire_name" other-wire))
                                        (not (search "search-1" other-wire)))
                                   "cross-family wire carries the portable call but no Responses private fields")))))))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-provider-request () null)
(defun test-provider-request ()
  "Test the standard Codex Responses request shape after a date rollover."
  (let* ((*system-prompt-session-date* (cons (current-process-id) "2000-01-01"))
         (base-configuration           (test-configuration))
         (root                         (test-configuration-root base-configuration))
         (configuration
           (configuration-copy base-configuration
                                 :working-directory root
                                 :reasoning-effort  "ultra")))
    (unwind-protect
         (let* ((conversation (conversation-create configuration
                                                   :identifier "request-shape"))
                (provider     (provider-create configuration))
                (schemas      (json-array
                               (json-object
                                "type" "namespace"
                                "name" "test"
                                "description" "Test tools."
                                "tools"
                                (json-array
                                 (json-object
                                  "name" "inspect"
                                  "description" "Inspect a value."
                                  "parameters" (json-object "type" "object"))))))
                (request      nil))
           (conversation-append-user-message conversation "hello")
           (setf request (provider-request-object provider conversation schemas))
           (test-assert (provider-child-reference-history-p provider)
                        "Codex enables inherited child reference history")
           (test-assert (null (json-get request "service_tier"))
                        "standard Codex requests omit the service tier")
           (let* ((model (first *codex-fast-mode-models*))
                  (fast-configuration
                    (configuration-copy
                     (configuration-copy configuration :model model) :codex-fast-mode-p t))
                  (fast-request
                    (provider-request-object
                     (provider-create fast-configuration) conversation schemas)))
             (test-assert
              (and (configuration-codex-fast-mode-active-p fast-configuration)
                   (string= (json-get fast-request "service_tier") "priority"))
              "a supported Codex model requests the Fast service tier"))
           (let* ((unknown-configuration
                    (configuration-copy configuration
                                        :model                 "gpt-future-unknown"
                                        :codex-fast-mode-p     t
                                        :provider-validation-p nil))
                  (unknown-provider (provider-create unknown-configuration))
                  (unknown-request
                    (provider-request-object
                     unknown-provider conversation schemas)))
             (test-assert
              (and (config :codex-fast-mode-p unknown-configuration)
                   (not (configuration-codex-fast-mode-active-p
                         unknown-configuration))
                   (null (json-get unknown-request "service_tier")))
              "unknown Codex models use the standard service tier"))
           (test-assert (null (json-get request "max_output_tokens"))
                        "requests omit the output ceiling when none is bound")
           (let ((input (json-get request "input")))
             (test-assert
              (and (> (length input) 1)
                   (string= (json-get (aref input 0) "role") "user")
                   (every (lambda (item)
                            (string= (json-get item "role") "developer"))
                          (subseq input 1))
                   (some (lambda (item)
                           (search "Current workspace agenda"
                                   (context--message-text item)))
                         (subseq input 1)))
              "standard Responses input delivers mutable context after user history"))
           (test-assert
            (non-empty-string-p (json-get request "instructions"))
            "standard Responses uses top-level stable instructions")
           (let* ((goal-text  "<goal_context>persist</goal_context>")
                  (goal-request
                    (provider-request-object
                     provider conversation schemas :goal-context goal-text))
                  (goal-input (json-get goal-request "input")))
             (test-assert
              (and (> (length goal-input) 2)
                   (string= (json-get (aref goal-input 0) "role") "user")
                   (every (lambda (item)
                            (string= (json-get item "role") "developer"))
                          (subseq goal-input 1))
                   (search goal-text
                           (context--message-text (aref goal-input 1)))
                   (some (lambda (item)
                           (search "Current workspace agenda"
                                   (context--message-text item)))
                         (subseq goal-input 2)))
              "goal and mutable context follow durable conversation input")
             (test-assert
              (not (search goal-text (json-get goal-request "instructions")))
              "goal context stays outside the stable instructions"))
           (with-recursive-lock-held (*agenda-lock*)
             (let ((state (agenda-load configuration)))
               (agenda-add :configuration    configuration
                           :state            state
                           :text             "cache-prefix mutation"
                           :status           ':doing
                           :fact-identifiers nil)))
           (let* ((mutated-request
                    (provider-request-object provider conversation schemas))
                  (mutated-input (json-get mutated-request "input")))
             (test-assert
              (string= (json-get request "instructions")
                       (json-get mutated-request "instructions"))
              "an agenda mutation preserves byte-identical stable instructions")
             (test-assert
              (some (lambda (item)
                      (search "cache-prefix mutation" (context--message-text item)))
                    (subseq mutated-input 1))
              "an agenda mutation appears in trailing request context"))
           (test-assert
            (null (provider-tests--request-tool-of-type request "web_search"))
            "requests omit the nonfunctional native web search tool")
           (test-assert
            (string= (json-get (json-get request "reasoning") "effort") "max")
            "the provider request maps Ultra reasoning to Max")
           (multiple-value-bind (value present-p)
               (gethash "summary" (json-get request "reasoning"))
             (declare (ignore value))
             (test-assert (not present-p)
                          "hidden traces do not request reasoning summaries"))
           (let* ((trace-provider
                    (provider-create configuration :reasoning-summaries-p t))
                  (trace-request
                    (provider-request-object
                     trace-provider conversation schemas))
                  (trace-reasoning (json-get trace-request "reasoning")))
             (test-assert
              (string= (json-get trace-reasoning "summary") "auto")
              "visible traces request the best supported reasoning summary")
             (let ((compaction-reasoning
                     (json-get
                      (provider-request-object
                       trace-provider conversation schemas :compaction-p t)
                      "reasoning")))
               (multiple-value-bind (value present-p)
                   (gethash "summary" compaction-reasoning)
                 (declare (ignore value))
                 (test-assert
                  (not present-p)
                  "side-channel compaction does not request unused summaries")))
             (setf (provider-rate-limits trace-provider)
                   '((:primary (:used-percent 42))))
             (let* ((reconfiguration
                      (configuration-copy configuration :reasoning-effort "high"))
                    (reconfigured
                      (provider-with-configuration
                       trace-provider reconfiguration)))
               (test-assert
                (and (eq (class-of reconfigured) (class-of trace-provider))
                     (eq (provider-configuration reconfigured) reconfiguration)
                     (eq (model-provider-registration reconfigured)
                         (model-provider-registration trace-provider))
                     (eq (provider-credential-manager reconfigured)
                         (provider-credential-manager trace-provider))
                     (string= (provider-session-id reconfigured)
                              (provider-session-id trace-provider))
                     (provider-reasoning-summaries-p reconfigured)
                     (equal (provider-rate-limits reconfigured)
                            (provider-rate-limits trace-provider))
                     (not (eq (provider-rate-limits reconfigured)
                              (provider-rate-limits trace-provider))))
                "Codex reconfiguration preserves copied protocol and session state")))
           (test-assert
            (and (string= (json-get request "tool_choice") "auto")
                 (eq (json-get request "parallel_tool_calls") t)
                 (json-false-p (gethash "store" request))
                 (eq (json-get request "stream") t))
            "standard Responses requests carry their transport controls")
           (test-assert
            (equalp (json-get request "include")
                    (json-array "reasoning.encrypted_content"))
            "the provider request retains encrypted reasoning for replay")
           (test-assert
            (string= (json-get request "prompt_cache_key")
                     (conversation-identifier conversation))
            "the root conversation is the stable prompt cache key")
           (let* ((child-conversation
                    (conversation-create
                     configuration
                     :identifier "child-request-shape"
                     :prompt-cache-key
                     (conversation-prompt-cache-key conversation)))
                  (child-provider
                    (provider-with-configuration provider configuration)))
             (conversation-append-user-message child-conversation "inspect")
             (let ((child-request
                     (provider-request-object
                      child-provider child-conversation schemas)))
               (test-assert
                (string= (json-get child-request "prompt_cache_key")
                         (json-get request "prompt_cache_key"))
                "reconfigured child providers share the parent prompt cache key")))
           (let* ((other-conversation
                    (conversation-create configuration
                                         :identifier "other-request-shape"))
                  (other-request
                    (provider-request-object provider other-conversation schemas)))
             (test-assert
              (not (string= (json-get other-request "prompt_cache_key")
                            (json-get request "prompt_cache_key")))
              "independent root conversations keep isolated prompt cache keys"))
           (test-assert
            (string= (json-get (json-get request "text") "verbosity") "low")
            "the provider request asks for restrained text verbosity")
           (let* ((fallback-configuration
                    (configuration-copy configuration :model   "gpt-5.3-codex"
                                        :provider-validation-p nil))
                  (fallback-provider (provider-create fallback-configuration))
                  (tools             (provider-wire-tools fallback-provider schemas))
                  (wire-name
                    (provider-wire-tool-name fallback-provider "test" "inspect")))
             (test-assert
              (and (= (length tools) 1)
                   (string= (json-get (aref tools 0) "name") wire-name)
                   (provider-wire-function-name--valid-p wire-name))
              "eager Responses fallback uses the shared grammar-safe tool codec"))
           (let* ((compaction-request (test-compaction-request provider conversation))
                  (input              (json-get compaction-request "input"))
                  (submit
                    (find (apply #'provider-wire-tool-name provider *continuation-submit-tool*)
                          (json-get compaction-request "tools")
                          :key (lambda (tool) (json-get tool "name")) :test #'equal)))
             (test-assert
              (and (json-string= (json-get submit "type") "function")
                   (eq t (json-get submit "strict"))
                   (test-object-contains-string-p (aref input (1- (length input)))
                                                  "Call compaction.submit once"))
              "a compaction request declares the strict submit tool eagerly and ends with its instructions"))
           (let* ((fallback-configuration
                    (configuration-copy configuration :model  "gpt-5.3-codex"
                                       :provider-validation-p nil))
                  (fallback-provider (provider-create fallback-configuration))
                  (local-call
                    (json-object
                     "type" "function_call"
                     "namespace" "test"
                     "name" "inspect"
                     "call_id" "call-standard"))
                  (wire-call
                    (provider-wire-input-item fallback-provider local-call))
                  (normalized
                    (provider-normalize-output-item
                     fallback-provider (json-object-copy wire-call))))
             (test-assert
              (and (null (json-get wire-call "namespace"))
                   (provider-wire-function-name--valid-p
                    (json-get wire-call "name"))
                   (string= (json-get normalized "namespace") "test")
                   (string= (json-get normalized "name") "inspect"))
              "eager Codex wire hooks round-trip the local tool namespace")))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-sse-event-string (json-object) string)
(defun test-sse-event-string (event)
  "Encode EVENT as one complete server-sent event."
  (format nil "data: ~A~%~%" (json-encode event)))

(defclass test-character-input-stream
    (trivial-gray-streams:fundamental-character-input-stream)
  ((source
    :initarg       :source
    :reader        test-character-input-stream-source
    :type          string
    :documentation "The deterministic character source.")
   (position
    :initform      0
    :accessor      test-character-input-stream-position
    :type          integer
    :documentation "The next source character offset."))
  (:documentation "A test stream implementing character reads but not line reads."))

(defmethod trivial-gray-streams:stream-read-char ((stream test-character-input-stream))
  "Read one character from STREAM, returning the Gray-stream EOF marker at its end."
  (let ((position (test-character-input-stream-position stream))
        (source   (test-character-input-stream-source stream)))
    (if (< position (length source))
        (prog1 (char source position)
          (incf (test-character-input-stream-position stream)))
        :eof)))

(defclass test-delayed-sse-stream (test-character-input-stream)
  ((line-delays
    :initarg       :line-delays
    :accessor      test-delayed-sse-stream-line-delays
    :type          list
    :documentation "The delays before successive SSE lines, in seconds."))
  (:documentation "A character stream with scripted SSE line arrival times."))

(defmethod trivial-gray-streams:stream-read-char :before ((stream test-delayed-sse-stream))
  "Wait for the next scripted line before reading the first character."
  (let ((position (test-character-input-stream-position stream))
        (source   (test-character-input-stream-source stream)))
    (when (and (< position (length source))
               (or (zerop position)
                   (char= (char source (1- position)) #\Newline)))
      (when-let ((delay (pop (test-delayed-sse-stream-line-delays stream))))
        (sleep delay)))))

(defclass test-tls-eof-stream (test-character-input-stream)
  ()
  (:documentation "A provider stream that signals an unclean TLS EOF after its source."))

(defmethod trivial-gray-streams:stream-read-char ((stream test-tls-eof-stream))
  "Read the scripted input, then signal the OpenSSL unexpected-EOF condition."
  (let ((character (call-next-method)))
    (if (eq character ':eof)
        (error (provider-tests--tls-eof-condition))
        character)))

(defclass test-failing-close-stream (test-character-input-stream)
  ((close-abort-p
    :initform      nil
    :accessor      test-failing-close-stream-close-abort-p
    :type          boolean
    :documentation "Whether the attempted close was abortive."))
  (:documentation "A deterministic provider stream whose close operation fails."))

(defmethod close ((stream test-failing-close-stream) &key abort)
  "Record ABORT and inject the low-level TLS cleanup failure under test."
  (setf (test-failing-close-stream-close-abort-p stream)
        (not (null abort)))
  (error 'ssl-error-syscall
         :queue         nil
         :printed-queue nil
         :ret           -1
         :handle        nil
         :syscall       'close))

(define-condition test-provider-tls-error (cl+ssl-error)
  ((detail
    :initarg       :detail
    :reader        test-provider-tls-error-detail
    :type          string
    :documentation "The synthetic TLS diagnostic shown by the condition."))
  (:report
   (lambda (condition stream)
     (write-string (test-provider-tls-error-detail condition) stream)))
  (:documentation "A TLS failure with deterministic model-visible detail."))

(defclass test-transport-provider (codex-subscription-provider)
  ((outcomes
    :initarg       :outcomes
    :accessor      test-transport-provider-outcomes
    :type          list
    :documentation "The connection outcomes returned or signaled in order.")
   (attempt-count
    :initform      0
    :accessor      test-transport-provider-attempt-count
    :type          integer
    :documentation "The number of response streams requested."))
  (:documentation "A subscription provider injecting transport boundary outcomes."))

(defmethod provider-open-response-stream
    ((provider test-transport-provider)
     (request hash-table)
     &key credentials conversation)
  "Return or signal the next scripted transport outcome for PROVIDER."
  (declare (ignore request credentials conversation))
  (incf (test-transport-provider-attempt-count provider))
  (let ((outcome (pop (test-transport-provider-outcomes provider))))
    (cond
      ((typep outcome 'condition)
       (error outcome))
      ((eq outcome ':syscall)
       (error 'ssl-error-syscall
              :queue         nil
              :printed-queue nil
              :ret           -1
              :handle        nil
              :syscall       'connect))
      ((eq outcome ':tls)
       (error 'test-provider-tls-error
              :detail "certificate verification failed"))
      ((and (consp outcome) (eq (first outcome) ':tls))
       (error 'test-provider-tls-error :detail (second outcome)))
      ((eq outcome ':name-service)
       (error 'sb-bsd-sockets:name-service-error
              :errno   1
              :symbol  'getaddrinfo
              :syscall 'getaddrinfo))
      ((eq outcome ':simple-error)
       (error "Synthetic provider transport failure."))
      ((consp outcome)
       (values-list outcome))
      (t
       (values outcome 200 nil)))))

(-> provider-tests--tls-eof-condition () cl+ssl::ssl-error-ssl)
(defun provider-tests--tls-eof-condition ()
  "Return the pinned cl+ssl condition for an OpenSSL 3+ unclean peer EOF."
  (make-condition 'cl+ssl::ssl-error-ssl
                  :handle        nil
                  :ret           1
                  :queue         nil
                  :printed-queue "00000000:error:0A000126:SSL routines::unexpected eof while reading:ssl/record/example.c:1:"))

(-> provider-tests--completed-sse-source (string) string)
(defun provider-tests--completed-sse-source (response-id)
  "Return a minimal successful SSE response carrying RESPONSE-ID."
  (concatenate
   'string
   (test-sse-event-string
    (json-object
     "type" "response.created"
     "response" (json-object "id" response-id)))
   (test-sse-event-string
    (json-object
     "type" "response.completed"
     "response" (json-object
                 "id" response-id
                 "usage" (json-object "input_tokens" 1))))))

(-> provider-tests--transport-provider
    (configuration list)
    test-transport-provider)
(defun provider-tests--transport-provider (configuration outcomes)
  "Return a test provider yielding transport OUTCOMES."
  (make-instance
   'test-transport-provider
   :configuration      configuration
   :credential-manager (credential-manager-create configuration)
   :session-id         (make-identifier)
   :outcomes           outcomes))

(-> test-provider-context-presentation () null)
(defun test-provider-context-presentation ()
  "Exercise presentation events through authenticated ordinary and compaction requests."
  (with-test-configuration (configuration)
    (let* ((*context-contributors*        nil)
           (*context-resolver*            (cl-llm-provider-api:make-context-resolver))
           (*context-last-deliveries*     (make-hash-table :test #'equal))
           (*context-last-delivery-order* nil)
           (conversation                  (conversation-create configuration))
           (credentials                   (provider-tests--credentials configuration)))
      (fact-remember configuration
                       :title   "Granite reference"
                       :content "Inspect this reference before use."
                       :scope   ':workspace
                       :tags    '("granite"))
      (register-context-contributor "related-facts" 'fact-related-context
                                    :source ':built-in)
      (conversation-append-user-message conversation "granite")
      (dolist (compaction-p '(nil t))
        (let* ((response-id  (if compaction-p "compaction-presentation" "ordinary-presentation"))
               (stream       (make-instance 'test-character-input-stream
                                            :source (provider-tests--completed-sse-source response-id)))
               (provider     (provider-tests--transport-provider configuration (list stream)))
               (fact-notices 0))
          (credential-source-save
           (credential-manager-primary-source (provider-credential-manager provider))
           credentials)
          (let ((result (provider-attempt-turn
                         provider conversation
                         :tool-namespaces #()
                         :event-callback  (lambda (event)
                                            (when (typep event 'fact-context-event)
                                              (incf fact-notices)))
                         :force-refresh   nil
                         :compaction-p    compaction-p)))
            (test-assert (and (string= (provider-result-response-id result) response-id)
                              (= (test-transport-provider-attempt-count provider) 1))
                         "both request modes reach transport and complete with a callback")
            (test-assert (= fact-notices (if compaction-p 0 1))
                         "only ordinary requests announce their selected facts"))))))
  nil)

(-> test-provider-tls-eof-recovery () null)
(defun test-provider-tls-eof-recovery ()
  "Reconnect on TLS EOF across authenticated opens and SSE reads."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration))
           (credentials  (provider-tests--credentials configuration))
           (*bounded-retry-sleep-function*
             (lambda (seconds)
               (declare (ignore seconds)))))
      (conversation-append-user-message conversation "continue after reconnecting")
      (dolist (boundary '(:open :stream-before-output :stream-after-output))
        (let* ((output-p (eq boundary ':stream-after-output))
               (first-outcome
                 (if (eq boundary ':open)
                     (provider-tests--tls-eof-condition)
                     (make-instance
                      'test-tls-eof-stream
                      :source
                      (concatenate
                       'string
                       (test-sse-event-string
                        (json-object "type" "response.created"
                                     "response" (json-object "id" "failed-tls-response")))
                       (if output-p
                           (test-sse-event-string
                            (json-object "type" "response.output_text.delta" "delta" "partial"))
                           "")))))
               (success-outcome
                 (make-instance
                  'test-character-input-stream
                  :source (provider-tests--completed-sse-source "tls-reconnected")))
               (provider
                 (provider-tests--transport-provider
                  configuration (list first-outcome success-outcome)))
               (events   nil))
          (credential-source-save
           (credential-manager-primary-source (provider-credential-manager provider))
           credentials)
          (let ((result
                  (provider-stream-turn
                   provider conversation
                   :tool-namespaces #()
                   :event-callback  (lambda (event) (push event events)))))
            (test-assert
             (and (= (test-transport-provider-attempt-count provider) 2)
                  (string= (provider-result-response-id result) "tls-reconnected"))
             "each TLS EOF boundary reconnects and returns the next successful response"))
          (let ((failures
                  (remove-if-not
                   (lambda (event) (typep event 'provider-attempt-failed-event)) events)))
            (test-assert
             (and (= (length failures) 1)
                  (provider-attempt-failed-event-retryable-p (first failures))
                  (typep (provider-attempt-failed-event-condition (first failures))
                         'provider-transport-error)
                  (eq (provider-attempt-failed-event-output-received-p (first failures)) output-p))
             "TLS EOF retains its retryable transport class and observed output state"))
          (test-assert
           (= (count-if (lambda (event) (typep event 'provider-retry-event)) events) 2)
           "each TLS EOF schedules one bounded reconnect")))))
  nil)

(-> test-provider-transport-boundary () null)
(defun test-provider-transport-boundary ()
  "Test connection normalization and failure-proof provider stream cleanup."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (conversation
           (conversation-create configuration
                                :identifier "provider-transport"))
         (credentials   (provider-tests--credentials configuration)))
    (unwind-protect
         (progn
           (let* ((success-stream
                    (make-instance
                     'test-character-input-stream
                     :source
                     (provider-tests--completed-sse-source
                      "transport-retry-success")))
                  (provider
                    (provider-tests--transport-provider
                     configuration
                     (list :syscall success-stream))))
             (credential-source-save
              (credential-manager-primary-source
               (provider-credential-manager provider))
              credentials)
             (let ((*bounded-retry-sleep-function*
                     (lambda (seconds)
                       (declare (ignore seconds)))))
               (let ((result
                       (provider-stream-turn
                        provider
                        conversation
                        :tool-namespaces #()
                        :event-callback  #'identity)))
                 (test-assert
                  (string= (provider-result-response-id result)
                           "transport-retry-success")
                  "an open-time TLS syscall failure reconnects successfully")
                 (test-assert
                  (= (test-transport-provider-attempt-count provider) 2)
                  "a transient open failure consumes one bounded retry"))))
           (let* ((success-stream
                    (make-instance
                     'test-character-input-stream
                     :source
                     (provider-tests--completed-sse-source
                      "name-service-retry-success")))
                  (provider
                    (provider-tests--transport-provider
                     configuration
                     (list ':name-service success-stream))))
             (credential-source-save
              (credential-manager-primary-source
               (provider-credential-manager provider))
              credentials)
             (let ((*bounded-retry-sleep-function*
                     (lambda (seconds)
                       (declare (ignore seconds)))))
               (let ((result
                       (provider-stream-turn
                        provider
                        conversation
                        :tool-namespaces #()
                        :event-callback  #'identity)))
                 (test-assert
                  (string= (provider-result-response-id result)
                           "name-service-retry-success")
                  "an SBCL name-service error reconnects successfully")
                 (test-assert
                  (= (test-transport-provider-attempt-count provider) 2)
                  "an SBCL name-service error remains inside the retry boundary"))))
           (let* ((*provider-active-credential-values*           '("tls-secret"))
                  (*provider-active-credential-redaction-marker* "[redacted]")
                  (provider
                    (provider-tests--transport-provider
                     configuration
                     (list '(:tls "certificate rejected tls-secret")))))
             (test-assert
              (handler-case
                  (progn
                    (provider--open-response-stream
                     provider
                     (json-object)
                     :credentials  credentials
                     :conversation conversation)
                    nil)
                (provider-error (condition)
                  (and
                   (not (typep condition 'provider-retryable-error))
                   (string=
                    (autolith-error-message condition)
                    "The provider TLS connection could not be established: certificate rejected [redacted]"))))
              "TLS failures append useful credential-redacted condition detail"))
           (let ((provider
                   (provider-tests--transport-provider
                    configuration
                    (list ':simple-error))))
             (test-assert
              (handler-case
                  (progn
                    (provider--open-response-stream
                     provider
                     (json-object)
                     :credentials  credentials
                     :conversation conversation)
                    nil)
                (provider-error (condition)
                  (and (not (typep condition 'provider-retryable-error))
                       (string=
                        (autolith-error-message condition)
                        "The provider transport failed before a response was received: Synthetic provider transport failure."))))
              "a raw transport SIMPLE-ERROR becomes a terminal provider failure"))
           (let* ((stream
                    (make-instance
                     'test-failing-close-stream
                     :source
                     (provider-tests--completed-sse-source
                      "close-failure-success")))
                  (provider
                    (provider-tests--transport-provider
                     configuration
                     (list stream))))
             (credential-source-save
              (credential-manager-primary-source
               (provider-credential-manager provider))
              credentials)
             (let ((result
                     (provider-attempt-turn
                      provider
                      conversation
                      :tool-namespaces #()
                      :event-callback  #'identity
                      :force-refresh   nil
                      :goal-context    nil
                      :compaction-p    nil)))
               (test-assert
                (string= (provider-result-response-id result)
                         "close-failure-success")
                "cleanup failure cannot replace a completed provider result")
               (test-assert
                (test-failing-close-stream-close-abort-p stream)
                "provider response streams close abortively")))
           (let* ((stream
                    (make-instance
                     'test-failing-close-stream
                     :source "data: {"))
                  (provider
                    (provider-tests--transport-provider
                     configuration
                     (list stream))))
             (credential-source-save
              (credential-manager-primary-source
               (provider-credential-manager provider))
              credentials)
             (test-assert
              (handler-case
                  (progn
                    (provider-attempt-turn
                     provider
                     conversation
                     :tool-namespaces #()
                     :event-callback  #'identity
                     :force-refresh   nil
                     :goal-context    nil
                     :compaction-p    nil)
                    nil)
                (provider-protocol-error (condition)
                  (not (typep condition 'provider-retryable-error))))
              "cleanup failure preserves the terminal stream protocol failure")
             (test-assert
              (test-failing-close-stream-close-abort-p stream)
              "protocol-invalid provider streams also close abortively"))
           (let* ((stream
                    (make-instance
                     'test-failing-close-stream
                     :source "retry buffer failure"))
                  (provider
                    (provider-tests--transport-provider
                     configuration
                     (list (list stream 507 nil)))))
             (credential-source-save
              (credential-manager-primary-source
               (provider-credential-manager provider))
              credentials)
             (test-assert
              (handler-case
                  (test-call-with-function-replacements
                   (list
                    (list
                     'provider--signal-http-status-failure
                     (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (error "synthetic status normalization failure"))))
                   (lambda ()
                     (provider-attempt-turn
                      provider
                      conversation
                      :tool-namespaces #()
                      :event-callback  #'identity
                      :force-refresh   nil
                      :goal-context    nil
                      :compaction-p    nil)))
                (simple-error ()
                  t))
              "status normalization failures retain their original condition")
             (test-assert
              (test-failing-close-stream-close-abort-p stream)
              "non-success provider responses remain under stream cleanup"))
           (let ((provider
                   (provider-tests--transport-provider
                    configuration
                    (list :tls))))
             (credential-source-save
              (credential-manager-primary-source
               (provider-credential-manager provider))
              credentials)
             (test-assert
              (handler-case
                  (progn
                    (provider-attempt-turn
                     provider
                     conversation
                     :tool-namespaces #()
                     :event-callback  #'identity
                     :force-refresh   nil
                     :goal-context    nil
                     :compaction-p    nil)
                    nil)
                (provider-error (condition)
                  (not (typep condition 'provider-retryable-error))))
              "non-transient TLS setup failures remain typed and terminal")))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> provider-tests--credentials (configuration) oauth-credentials)
(defun provider-tests--credentials (configuration)
  "Return four distinct synthetic credentials for provider containment tests."
  (make-instance
   'oauth-credentials
   :access-token  "provider-test-access-7f386d"
   :refresh-token "provider-test-refresh-a280c4"
   :id-token      "provider-test-identity-f969b1"
   :account-id    "provider-test-account-a0542e"
   :expires-at    nil
   :source-path   (configuration-auth-path configuration)))

(-> provider-tests--assert-credential-free (t list string) null)
(defun provider-tests--assert-credential-free (root secrets description)
  "Assert ROOT contains none of SECRETS, reporting DESCRIPTION."
  (dolist (secret secrets)
    (test-assert
     (not (test-object-contains-string-p root secret))
     description))
  nil)

(-> test-provider-credential-echo-containment () null)
(defun test-provider-credential-echo-containment ()
  "Test provider wire data cannot echo request credentials into retained state."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (conversation
           (conversation-create configuration
                                :identifier "provider-secret-echo"))
         (provider      (provider-create configuration))
         (credentials   (provider-tests--credentials configuration))
         (secrets       (oauth-credentials-secret-values credentials)))
    (labels
        ((attempt (response-function event-callback)
           "Run one real provider attempt against RESPONSE-FUNCTION."
           (test-call-with-function-replacements
            (list
             (list
              'provider-open-response-stream
              (lambda (active-provider request
                       &key active-credentials active-conversation
                       &allow-other-keys)
                (declare
                 (ignore active-provider request active-credentials
                         active-conversation))
                (funcall response-function))))
            (lambda ()
              (provider-attempt-turn
               provider
               conversation
               :tool-namespaces #()
               :event-callback  event-callback
               :force-refresh   nil
               :goal-context    nil
               :compaction-p    nil)))))
      (unwind-protect
           (progn
             (credential-source-save
              (credential-manager-primary-source
               (provider-credential-manager provider))
              credentials)
             (let* ((events nil)
                    (source
                      (concatenate
                       'string
                       (test-sse-event-string
                        (json-object
                         "type" "response.created"
                         "response"
                         (json-object
                          "id"
                          (oauth-credentials-access-token credentials))))
                       (test-sse-event-string
                        (json-object
                         "type" "response.output_text.delta"
                         "delta"
                         (oauth-credentials-refresh-token credentials)))
                       (test-sse-event-string
                        (json-object
                         "type" "response.reasoning_summary_text.delta"
                         "output_index" 0
                         "summary_index" 0
                         "delta"
                         (oauth-credentials-id-token credentials)))
                       (test-sse-event-string
                        (json-object
                         "type" "response.output_item.done"
                         "item"
                         (json-object
                          "type" "message"
                          "role" "assistant"
                          "content"
                          (json-array
                           (json-object
                            "type" "output_text"
                            "text"
                            (oauth-credentials-account-id credentials))))))
                       (test-sse-event-string
                        (json-object
                         "type" "response.completed"
                         "response"
                         (json-object
                          "id"
                          (oauth-credentials-access-token credentials)
                          "usage"
                          (json-object
                           "echo"
                           (coerce secrets 'vector)))))))
                    (headers
                      (list
                       (cons "x-request-id"
                             (oauth-credentials-account-id credentials))
                       (cons "x-codex-turn-state"
                             (format nil "~{~A~^/~}" secrets))))
                    (result
                      (attempt
                       (lambda ()
                         (values
                          (make-instance
                           'test-character-input-stream
                           :source source)
                          200
                          headers))
                       (lambda (event)
                         (push event events)))))
               (provider-tests--assert-credential-free
                (list result events)
                secrets
                "successful provider results and callbacks contain no credential")
               (test-assert
                (test-object-contains-string-p
                 (list result events)
                 *provider-credential-redaction-marker*)
                "successful credential echoes carry an explicit redaction marker")
               (test-assert
                (and (provider-result-response-id result)
                     (provider-result-usage result)
                     (provider-result-turn-state result)
                     (find-if
                      (lambda (event)
                        (typep event 'assistant-delta-event))
                      events)
                     (find-if
                      (lambda (event)
                        (typep event 'reasoning-delta-event))
                      events)
                     (find-if
                      (lambda (event)
                        (typep event 'provider-item-event))
                      events))
                "successful containment retains each semantic provider channel"))
             (let* ((source
                      (test-sse-event-string
                       (json-object
                        "type" "response.failed"
                        "response"
                        (json-object
                         "id" (oauth-credentials-access-token credentials)
                         "error"
                         (json-object
                          "code" "invalid_prompt"
                          "message"
                          (oauth-credentials-refresh-token credentials)
                          "request_id"
                          (oauth-credentials-account-id credentials))))))
                    (condition
                      (handler-case
                          (progn
                            (attempt
                             (lambda ()
                               (values
                                (make-instance
                                 'test-character-input-stream
                                 :source source)
                                200
                                nil))
                             #'identity)
                            nil)
                        (provider-error (failure)
                          failure))))
               (provider-tests--assert-credential-free
                condition
                secrets
                "structured provider failures contain no credential")
               (test-assert
                (test-object-contains-string-p
                 condition
                 *provider-credential-redaction-marker*)
                "structured provider failures retain a redaction marker"))
             (let* ((source
                      (format
                       nil
                       "data: {\"type\":\"~A~%~%"
                       (oauth-credentials-access-token credentials)))
                    (condition
                      (handler-case
                          (progn
                            (attempt
                             (lambda ()
                               (values
                                (make-instance
                                 'test-character-input-stream
                                 :source source)
                                200
                                (list
                                 (cons
                                  "x-request-id"
                                  (oauth-credentials-id-token credentials)))))
                             #'identity)
                            nil)
                        (provider-error (failure)
                          failure))))
               (provider-tests--assert-credential-free
                condition
                secrets
                "malformed provider events contain no credential"))
             (dolist (signaled-p '(nil t))
               (let ((condition
                       (handler-case
                           (progn
                             (attempt
                              (lambda ()
                                (let ((headers
                                        (list
                                         (cons
                                          "x-request-id"
                                          (oauth-credentials-id-token
                                           credentials))))
                                      (body
                                        (json-encode
                                         (json-object
                                          "error"
                                          (json-object
                                           "message"
                                           (oauth-credentials-refresh-token
                                            credentials))))))
                                  (if signaled-p
                                      (error
                                       (make-condition
                                        'http-request-failed
                                        :body    body
                                        :status  400
                                        :headers headers
                                        :uri     nil
                                        :method  ':post))
                                      (values
                                       (make-string-input-stream body)
                                       400
                                       headers))))
                              #'identity)
                             nil)
                         (provider-error (failure)
                           failure))))
                 (provider-tests--assert-credential-free
                  condition
                  secrets
                  "HTTP provider failures contain no credential")
                 (test-assert
                  (test-object-contains-string-p
                   condition
                   *provider-credential-redaction-marker*)
                  "HTTP credential echoes carry a redaction marker")))
             (let* ((collision "PROVIDER")
                    (marker
                      (safe-redaction-marker
                       *provider-credential-redaction-marker*
                       (list collision))))
               (test-assert
                (not (search collision marker))
                "credential collisions select a marker without the credential")))
        (platform-delete-directory-tree
         *platform*
         root :validate t :if-does-not-exist ':ignore)))
    (test-assert
     (and (null *provider-active-credential-values*)
          (null *provider-active-credential-redaction-marker*))
     "provider attempts retain no dynamic credential redaction state"))
  nil)

(defclass test-codex-provider (codex-subscription-provider)
  ((outcomes
    :initarg       :outcomes
    :accessor      test-codex-provider-outcomes
    :type          list
    :documentation "The attempt outcomes returned in order.")
   (refresh-flags
    :initform      nil
    :accessor      test-codex-provider-refresh-flags
    :type          list
    :documentation "The force-refresh values observed by attempts."))
  (:documentation "A direct-provider test double for bounded authentication retries."))

(defmethod provider-attempt-turn
    ((provider test-codex-provider)
     (conversation conversation)
     &key
     tool-namespaces
     event-callback
     force-refresh
     goal-context
     compaction-p)
  "Return the next scripted PROVIDER outcome and record FORCE-REFRESH."
  (declare (ignore conversation tool-namespaces event-callback goal-context
                   compaction-p))
  (push force-refresh (test-codex-provider-refresh-flags provider))
  (let ((outcome (pop (test-codex-provider-outcomes provider))))
    (cond
      ((typep outcome 'provider-result)
       outcome)
      ((typep outcome 'provider-unauthorized)
       (error outcome))
      ((eq outcome :unauthorized)
       (error 'provider-unauthorized
              :message    "The provider returned HTTP 401. Provider explanation: Upstream account unavailable."
              :status     401
              :code       "missing_upstream_credential"
              :request-id "request-authentication"
              :response   nil))
      ((eq outcome :stream-error)
       (error 'response-stream-error
              :message    "Injected stream interruption."
              :status     nil
              :request-id nil
              :response   nil))
      ((eq outcome :server-error)
       (error 'provider-retryable-error
              :message     "Injected transient server failure."
              :status      nil
              :code        "server_error"
              :request-id  "request-server-error"
              :response-id "response-server-error"
              :response    nil))
      ((eq outcome :overloaded)
       (error 'provider-retryable-error
              :message     "Injected provider overload."
              :status      nil
              :code        "server_is_overloaded"
              :request-id  "request-overloaded"
              :response-id "response-overloaded"
              :response    nil))
      ((eq outcome :slow-down)
       (error 'provider-retryable-error
              :message     "Injected provider slowdown."
              :status      nil
              :code        "slow_down"
              :request-id  "request-slow-down"
              :response-id "response-slow-down"
              :response    nil))
      ((eq outcome :resample)
       (error 'provider-resample-requested
              :message          "Injected provider loop report."
              :status           nil
              :request-id       nil
              :response         nil
              :triggers         (list "tail_repetition:4@thinking")
              :attempt          1
              :maximum-attempts 2))
      (t
       (error "Invalid scripted provider outcome ~S." outcome)))))

(-> test-codex-provider-create (configuration list) test-codex-provider)
(defun test-codex-provider-create (configuration outcomes)
  "Return a test direct provider yielding OUTCOMES."
  (make-instance 'test-codex-provider
                 :configuration      configuration
                 :credential-manager (credential-manager-create configuration)
                 :session-id         (make-identifier)
                 :outcomes           outcomes))

(-> provider-tests--authentication-hook (subscription-provider) null)
(defun provider-tests--authentication-hook (provider)
  "Exercise Dexador condition bodies at the host hook, including hostile fields."
  (let* ((body     "{\"error\":{\"message\":\"Account refused\",\"code\":\"invalid_api_key\"}}")
         (stream   (make-string-input-stream body))
         (fallback (format nil "The provider rejected the current ~A credentials."
                           (provider-account-label provider))))
    (dolist (case (list (list body "Account refused" "invalid_api_key")
                       (list (sb-ext:string-to-octets body) "Account refused" "invalid_api_key")
                       (list stream "Account refused" "invalid_api_key")
                       (list (format nil "{\"error\":{\"message\":~S,\"code\":\"invalid_api_key\"}}"
                                     fallback) fallback "invalid_api_key")
                       (list "{broken" nil nil) (list "{}" nil nil)
                       (list "{\"error\":{\"message\":[],\"code\":{}}}" nil nil)
                       (list "{\"error\":{\"code\":\"scope_missing\"}}" nil "scope_missing")))
      (let* ((condition (make-condition 'http-request-failed
                                       :status  401
                                       :body    (first case)
                                       :headers '(("x-request-id" . "auth-hook-request"))
                                       :uri     nil
                                       :method  ':post))
             (failure   (handler-case
                            (provider-signal-transport-failure provider condition)
                          (provider-unauthorized (failure)
                            failure)))
             (terminal  (provider--authentication-condition provider failure)))
        (test-assert (typep failure 'provider-unauthorized)
                     "host401 remains catchable by bounded credential refresh")
        (test-assert (and (= (provider-error-status failure) 401)
                          (equal (provider-error-request-id failure) "auth-hook-request")
                          (null (provider-error-response failure)))
                     "host401 preserves status and request-id without its body")
        (test-assert
         (and (equal (cl-llm-provider-api:provider-api-error-message failure)
                     (or (second case) fallback))
              (search (or (second case) fallback) (princ-to-string failure))
              (equal (provider-error-code failure) (third case)))
         "only valid JSON string fields replace the generic401 explanation")
        (test-assert
         (and (search "HTTP 401" (princ-to-string terminal))
              (search "auth-hook-request" (princ-to-string terminal))
              (if (second case)
                  (and (not (typep failure 'provider--unauthorized-without-message))
                       (search (second case) (princ-to-string terminal)))
                  (and (typep failure 'provider--unauthorized-without-message)
                       (not (search fallback (princ-to-string terminal)))))
              (or (null (third case)) (search (third case) (princ-to-string terminal))))
         "render body messages and codes, but omit synthesized fallback text")))
    (test-assert (not (open-stream-p stream)) "the error-body stream closes after one drain"))
  (let* ((*provider-active-credential-values* '("public-credential" "public-extra"))
         (body                                (copy-seq "{\"error\":{\"message\":\"public\\u002dcredential\\npublic-extra\\u001b\",\"code\":\"public\\u002dcredential\"}}"))
         (id                                  (copy-seq (format nil "public-credential~%public-extra")))
         (failure
           (handler-case
               (provider-signal-transport-failure
                provider (make-condition 'http-request-failed
                                         :status  401
                                         :body    body
                                         :headers (list (cons "x-request-id" id))
                                         :uri     nil
                                         :method  ':post))
             (provider-unauthorized (condition)
               condition)))
         (terminal                            (provider--authentication-condition provider failure))
         (report                              (princ-to-string terminal)))
    (test-assert (and (not (search "public-credential" report))
                      (not (search "public-extra" report))
                      (notany (lambda (character) (< (char-code character) 32)) report))
                 "decoded fields and request identity redact active secrets and controls")
    (fill body #\x)
    (fill id #\x)
    (test-assert (and (equal report (princ-to-string terminal))
                      (null (provider-error-response terminal)))
                 "the terminal report detaches from mutable wire strings"))
  (let* ((body (format nil "{\"error\":{\"message\":\"~A\",\"code\":\"~A\"}}"
                       (make-string 1600 :initial-element #\m)
                       (make-string 500 :initial-element #\c)))
         (failure
           (handler-case
               (provider-signal-transport-failure
                provider (make-condition 'http-request-failed
                                         :status 401 :body body :headers nil
                                         :uri nil :method ':post))
             (provider-unauthorized (condition)
               condition))))
    (test-assert
     (and (<= (length (cl-llm-provider-api:provider-api-error-message failure))
              *provider-error-detail-limit*)
          (<= (length (provider-error-code failure)) 80)
          (null (provider-error-request-id failure)))
     "message and code are bounded while absent request identity stays absent")
    (test-assert
     (not (search "request NIL" (princ-to-string
                                 (provider--authentication-condition provider failure))))
     "missing diagnostic fields add no fabricated value"))
  nil)

(-> test-provider-authentication-retries () null)
(defun test-provider-authentication-retries ()
  "Test bounded refresh and detached terminal authentication diagnostics."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (conversation  (conversation-create configuration :identifier "provider-retry"))
         (result
           (make-instance 'provider-result
                          :response-id  "retry-success"
                          :output-items nil
                          :tool-calls   nil
                          :usage        nil
                          :turn-state   nil)))
    (unwind-protect
         (progn
           (provider-tests--authentication-hook
            (test-codex-provider-create configuration nil))
           (let ((provider
                   (test-codex-provider-create
                    configuration
                    (list :unauthorized result)))
                 (events nil))
             (test-assert
              (eq (provider-stream-turn provider conversation
                                        :tool-namespaces #()
                                        :event-callback  (lambda (event) (push event events)))
                  result)
              "one forced refresh may satisfy the first unauthorized response")
             (test-assert
              (equal (nreverse (test-codex-provider-refresh-flags provider))
                     '(nil t))
              "the first retry forces credential refresh")
             (test-assert (null events) "credential refresh adds no provider events"))
           (dolist (case '((nil nil) (t nil) (nil t) (t t)))
             (let* ((refreshable-p (first case))
                    (missing-p     (second case))
                    (message       (copy-seq "Upstream account unavailable."))
                    (code          (copy-seq "missing_upstream_credential"))
                    (request-id    (copy-seq "request-authentication"))
                    (original
                      (make-condition (if missing-p
                                          'provider--unauthorized-without-message
                                          'provider-unauthorized)
                                      :message    message
                                      :status     401
                                      :code       code
                                      :request-id request-id
                                      :response   (list :discarded-body)))
                    (provider
                      (if refreshable-p
                          (test-codex-provider-create
                           configuration (list :unauthorized original :unexpected))
                          (make-instance
                           'test-codex-provider
                           :configuration      configuration
                           :credential-manager (api-key-credential-manager-create
                                                :provider-name "retry-api-key"
                                                :pathname      (configuration-api-keys-path configuration))
                           :session-id         (make-identifier)
                           :outcomes           (list original :unexpected))))
                    (events        nil)
                    (terminal
                      (handler-case
                          (provider-stream-turn
                           provider conversation
                           :tool-namespaces #()
                           :event-callback  (lambda (event) (push event events)))
                        (authentication-error (condition)
                          condition))))
               (test-assert (typep terminal 'authentication-error)
                            "exhausted unauthorized responses become authentication failures")
               (test-assert
                (and (not (typep terminal 'provider-error))
                     (not (typep terminal 'provider-retryable-error)))
                "terminal authentication is outside provider retry classification")
               (test-assert
                (equal (nreverse (test-codex-provider-refresh-flags provider))
                       (if refreshable-p '(nil t) '(nil)))
                "only refreshable credentials receive one forced refresh")
               (test-assert (null events) "authentication exhaustion adds no provider events")
               (let* ((report      (princ-to-string terminal))
                      (preserved-p (if missing-p
                                       (not (search message report))
                                       (search message report))))
                 (test-assert preserved-p "terminal authentication renders only provider body messages")
                 (test-assert
                  (equal (cl-llm-provider-api:provider-api-error-message original) message)
                  "the source condition keeps its own message for other callers")
                 (test-assert
                  (and (search (if refreshable-p
                                   "rejected Autolith's credentials after a bounded refresh."
                                   "rejected Autolith's API key;") report)
                       (or refreshable-p (search (credential-manager-login-hint
                                                  (provider-credential-manager provider)) report))
                       (search "HTTP 401" report)
                       (search code report) (search request-id report))
                  "both auth hints survive alongside rendered provider diagnostics")
                 (test-assert
                  (and preserved-p (= (provider-error-status terminal) 401))
                  "terminal authentication preserves HTTP status")
                 (test-assert
                  (and preserved-p (equal (provider-error-code terminal) code))
                  "terminal authentication preserves provider code")
                 (test-assert
                  (and preserved-p (equal (provider-error-request-id terminal) request-id))
                  "terminal authentication preserves request identity")
                 (test-assert
                  (and preserved-p (null (provider-error-response terminal))
                       (null (provider-error-response-id terminal)))
                  "terminal authentication retains no provider response or response identity")
                 (test-assert
                  (and preserved-p
                       (equal (cl-llm-provider-api:provider-api-error-message terminal) report)
                       (equal (autolith-error-message terminal) report))
                  "diagnostic readers and rendering expose the same actionable report")
                 (fill message #\x)
                 (fill code #\x)
                 (fill request-id #\x)
                 (test-assert
                  (and preserved-p
                       (equal (princ-to-string terminal) report)
                       (equal (provider-error-code terminal) "missing_upstream_credential")
                       (equal (provider-error-request-id terminal) "request-authentication"))
                  "terminal diagnostic strings are detached from the original condition")))))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> provider-tests--stream-failure () condition)
(defun provider-tests--stream-failure ()
  "Return a retryable stream failure carrying identifiers for the audit trail."
  (make-condition 'response-stream-error
                  :message     "Injected stream interruption."
                  :status      nil
                  :code        nil
                  :request-id  "req-stream"
                  :response-id "resp-stream"
                  :response    nil))

(-> test-agent-attempt-failure-metadata () null)
(defun test-agent-attempt-failure-metadata ()
  "Test failed provider attempts persist an audit record under their request."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration)))
    (unwind-protect
         (let* ((conversation
                  (conversation-create configuration :identifier "attempt-audit"))
                (statuses nil)
                (observer (make-instance 'callback-agent-observer
                                         :status-callback
                                         (lambda (status details)
                                           (push (list status details) statuses)
                                           nil)))
                (callback (agent--provider-event-callback
                           observer
                           :conversation   conversation
                           :request-number 4)))
           (funcall callback
                    (make-instance 'provider-attempt-failed-event
                                   :attempt           2
                                   :elapsed-seconds   17
                                   :output-received-p t
                                   :retryable-p       t
                                   :condition         (provider-tests--stream-failure)))
           (let ((records nil))
             (conversation--map-storage-records
              (conversation-pathname conversation)
              (lambda (record)
                (when (eq (first record) ':provider)
                  (push (getf (rest record) :metadata) records))))
             (let ((metadata (first records)))
               (test-assert
                (and (= (length records) 1)
                     (= (getf metadata :request-number) 4)
                     (= (getf metadata :attempt) 2)
                     (= (getf metadata :elapsed-seconds) 17)
                     (eq (getf metadata :output-received-p) t)
                     (eq (getf metadata :retryable-p) t)
                     (string= (getf (getf metadata :failure) :request-id)
                              "req-stream")
                     (string= (getf (getf metadata :failure) :response-id)
                              "resp-stream"))
                "a failed attempt persists its audit record under the request number")))
           (test-assert
            (and (= (length statuses) 1)
                 (eq (first (first statuses)) ':provider-attempt-failed)
                 (= (getf (second (first statuses)) :attempt) 2))
            "a failed attempt is reported to the observer"))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> provider-tests--connected-stream-pair () (values stream t t t))
(defun provider-tests--connected-stream-pair ()
  "Return a loopback character stream plus the sockets holding it open."
  (let ((listener (make-instance 'sb-bsd-sockets:inet-socket
                                 :type     ':stream
                                 :protocol ':tcp)))
    (setf (sb-bsd-sockets:sockopt-reuse-address listener) t)
    (sb-bsd-sockets:socket-bind listener
                                (sb-bsd-sockets:make-inet-address "127.0.0.1")
                                0)
    (sb-bsd-sockets:socket-listen listener 1)
    (multiple-value-bind (address port) (sb-bsd-sockets:socket-name listener)
      (let ((client (make-instance 'sb-bsd-sockets:inet-socket
                                   :type     ':stream
                                   :protocol ':tcp)))
        (sb-bsd-sockets:socket-connect client address port)
        (let ((accepted (sb-bsd-sockets:socket-accept listener)))
          (values (sb-bsd-sockets:socket-make-stream client
                                                     :input        t
                                                     :output       t
                                                     :element-type 'character)
                  client
                  accepted
                  listener))))))

(-> test-provider-response-deadlines () null)
(defun test-provider-response-deadlines ()
  "Test response deadlines, diagnostic body draining, and transport routing."
  (dolist (keepalive-p '(t nil))
    (with-test-configuration (configuration root)
      (declare (ignore root))
      (let* ((conversation                   (conversation-create configuration))
             (stream
               (make-instance
                'test-delayed-sse-stream
                :source
                (if keepalive-p
                    (concatenate 'string
                                 (format nil "event: message~%: OPENROUTER PROCESSING~%~%: OPENROUTER PROCESSING~%")
                                 (provider-tests--completed-sse-source "late-data"))
                    (provider-tests--completed-sse-source "periodic-data"))
                :line-delays (if keepalive-p '(0.3 0.3 0.3 0.3) '(0.6 0 0.6 0))))
             (provider
               (provider-tests--transport-provider
                configuration
                (list stream
                      (make-instance 'test-character-input-stream
                                     :source (provider-tests--completed-sse-source "inactivity-recovered")))))
             (*sse-inactivity-seconds*       1)
             (*bounded-retry-sleep-function* (constantly nil))
             (events                         nil))
        (credential-source-save
         (credential-manager-primary-source (provider-credential-manager provider))
         (provider-tests--credentials configuration))
        (let ((result (provider-stream-turn
                       provider conversation :tool-namespaces #()
                       :event-callback                        (lambda (event) (push event events)))))
          (test-assert
           (string= (provider-result-response-id result)
                    (if keepalive-p "inactivity-recovered" "periodic-data"))
           "Only data lines renew the provider response inactivity budget")
          (test-assert
           (= (test-transport-provider-attempt-count provider) (if keepalive-p 2 1))
           "Keepalive-only attempts reconnect while periodic data completes one attempt")
          (when keepalive-p
            (test-assert
             (some (lambda (event)
                     (and (typep event 'provider-attempt-failed-event)
                          (provider-attempt-failed-event-retryable-p event)
                          (typep (provider-attempt-failed-event-condition event)
                                 'response-stream-error)))
                   events)
             "SSE data inactivity produces a retryable stream failure"))
          (test-assert (not (open-stream-p stream))
                       "Response cleanup closes the completed or stalled stream")))))
  (multiple-value-bind (stream client accepted listener)
      (provider-tests--connected-stream-pair)
    (unwind-protect
         (let ((*provider-error-body-deadline-seconds* 1)
               (started                                (get-universal-time)))
           (test-assert (null (provider--drain-error-body stream))
                        "a silent optional error body produces no diagnostic text")
           (test-assert (< (- (get-universal-time) started) 30)
                        "optional error-body draining stops at its short deadline")
           (test-assert (not (open-stream-p stream))
                        "optional error-body draining closes the response stream"))
      (ignore-errors (close stream))
      (ignore-errors (sb-bsd-sockets:socket-close accepted))
      (ignore-errors (sb-bsd-sockets:socket-close client))
      (ignore-errors (sb-bsd-sockets:socket-close listener))))
  (multiple-value-bind (stream client accepted listener)
      (provider-tests--connected-stream-pair)
    (let* ((configuration                          (test-configuration))
           (root                                   (test-configuration-root configuration))
           (provider                               (provider-create configuration))
           (*provider-error-body-deadline-seconds* 1)
           (condition
             (make-condition 'http-request-failed
                             :body    stream
                             :status  500
                             :headers nil
                             :uri     nil
                             :method  ':post)))
      (unwind-protect
           (test-assert
            (handler-case
                (progn
                  (provider-signal-http-failure provider condition)
                  nil)
              (provider-retryable-error (failure)
                (= (provider-error-status failure) 500)))
            "a body-drain deadline preserves the originating HTTP status failure")
        (ignore-errors (close stream))
        (ignore-errors (sb-bsd-sockets:socket-close accepted))
        (ignore-errors (sb-bsd-sockets:socket-close client))
        (ignore-errors (sb-bsd-sockets:socket-close listener))
        (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore))))
  (let ((stream
          (make-instance 'test-failing-close-stream
                         :source "{\"error\":\"synthetic\"}")))
    (test-call-with-function-replacements
     (list
      (list
       'dexador:request
       (lambda (&rest arguments)
         (declare (ignore arguments))
         (error 'http-request-failed
                :body    stream
                :status  500
                :headers nil
                :uri     nil
                :method  ':post))))
     (lambda ()
       (multiple-value-bind (body status headers)
           (credential-manager-refresh-request
            (make-instance 'grok-credential-manager
                           :primary-source
                           (make-instance 'autolith-credential-source
                                          :pathname #P"/tmp/grok-auth.sexp"))
            :url     "https://provider.invalid/oauth"
            :headers nil
            :content "")
         (declare (ignore headers))
         (test-assert
          (and (= status 500)
               (search "synthetic" body)
               (test-failing-close-stream-close-abort-p stream))
          "OAuth refresh drains and abort-closes a streamed error body")))))
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (manager
           (api-key-credential-manager-create
            :provider-name "deadline-model-errors"
            :pathname      (configuration-api-keys-path configuration)))
         (stream
           (make-instance 'test-failing-close-stream
                          :source "{\"error\":\"synthetic\"}")))
    (unwind-protect
         (progn
           (api-key-credential-manager-save-key manager "deadline-key")
           (test-call-with-function-replacements
            (list
             (list
              'dexador:get
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (error 'http-request-failed
                       :body    stream
                       :status  500
                       :headers nil
                       :uri     nil
                       :method  ':get))))
            (lambda ()
              (test-assert
               (handler-case
                   (progn
                     (openai-compatible--fetch-models
                      configuration
                      :provider-name      "deadline-model-errors"
                      :endpoint           "https://provider.invalid/models"
                      :headers            nil
                      :credential-manager manager)
                     nil)
                 (configuration-error ()
                   t))
               "model discovery preserves typed HTTP failure mapping")))
           (test-assert (test-failing-close-stream-close-abort-p stream)
                        "model discovery drains and abort-closes a streamed error body"))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (credentials
           (make-instance 'oauth-credentials
                          :access-token  "deadline-access"
                          :refresh-token "deadline-refresh"
                          :account-id    "deadline-account"
                          :expires-at    nil))
         (grok-manager
           (make-instance
            'grok-credential-manager
            :primary-source
            (make-instance 'autolith-credential-source
                           :pathname (configuration-grok-auth-path configuration)))))
    (unwind-protect
         (test-call-with-function-replacements
          (list
           (list
            'provider-call-with-response-deadline
            (lambda (seconds function)
              (declare (ignore seconds function))
              (error 'sb-sys:deadline-timeout))))
          (lambda ()
            (flet ((signals-type-p (thunk type)
                     (handler-case
                         (progn (funcall thunk) nil)
                       (condition (condition)
                         (typep condition type)))))
              (dolist (thunk
                       (list
                        (lambda () (anthropic-validate-api-key "key"))
                        (lambda () (openrouter-validate-api-key "key"))
                        (lambda () (mistral-validate-api-key "key"))
                        (lambda ()
                          (chatgpt-oauth--request
                           :url "https://provider.invalid/oauth" :content ""))))
                (test-assert (signals-type-p thunk 'authentication-error)
                             "authentication response deadlines map to typed failures"))
              (test-assert
               (signals-type-p
                (lambda ()
                  (credential-manager-refresh-exchange
                   grok-manager credentials "deadline-refresh"))
                'token-refresh-failed)
               "OAuth refresh deadlines map to a typed token failure"))))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-provider-stream-retries () null)
(defun test-provider-stream-retries ()
  "Test bounded stream reconnection, observer events, and final failure."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (conversation
           (conversation-create configuration :identifier "provider-stream-retry"))
         (result
           (make-instance 'provider-result
                          :response-id  "stream-retry-success"
                          :output-items nil
                          :tool-calls   nil
                          :usage        nil
                          :turn-state   nil)))
    (unwind-protect
         (let ((*bounded-retry-sleep-function*
                 (lambda (seconds)
                   (declare (ignore seconds)))))
           (dolist (failure
                    '(:stream-error :server-error :overloaded :slow-down))
             (let ((events nil)
                   (provider
                     (test-codex-provider-create
                      configuration
                      (list failure result))))
               (test-assert
                (eq (provider-stream-turn
                     provider
                     conversation
                     :tool-namespaces #()
                     :event-callback  (lambda (event) (push event events)))
                    result)
                "transient stream and server failures retry the provider turn")
               (let* ((retry-events
                        (reverse
                         (remove-if-not (lambda (event)
                                          (typep event 'provider-retry-event))
                                        events)))
                      (announcement (first retry-events))
                      (in-flight    (second retry-events)))
                 (test-assert
                  (and announcement
                       (= (provider-retry-event-attempt announcement) 1)
                       (= (provider-retry-event-maximum-attempts announcement) 6)
                       (<= 1 (provider-retry-event-delay announcement) 60))
                  "provider retries expose their attempt and delay to the observer")
                 (test-assert
                  (and in-flight
                       (= (provider-retry-event-attempt in-flight) 1)
                       (zerop (provider-retry-event-delay in-flight)))
                  "the reconnect attempt itself reports no remaining countdown"))
               (test-assert
                (equal (nreverse
                        (test-codex-provider-refresh-flags provider))
                       '(nil nil))
                "provider retries do not force an authentication refresh")))
           (let ((delays nil)
                 (provider
                   (test-codex-provider-create
                    configuration
                    (list :overloaded :overloaded result))))
             (let ((*bounded-retry-sleep-function*
                     (lambda (seconds)
                       (push seconds delays))))
               (test-assert
                (eq (provider-stream-turn
                     provider
                     conversation
                     :tool-namespaces #()
                     :event-callback  #'identity)
                    result)
                "provider overload retries may recover")
               (test-assert
                (and (= (length delays) 2)
                     (every (lambda (delay) (<= 1 delay 60)) delays))
                "provider overload retries use bounded jittered backoff")))
           (let ((provider
                   (test-codex-provider-create
                    configuration
                    (list :overloaded result))))
             (let ((*bounded-retry-sleep-function*
                     (lambda (seconds)
                       (declare (ignore seconds))
                       (error
                        (make-condition 'application-turn-cancelled)))))
               (test-assert
                (handler-case
                    (progn
                      (provider-stream-turn
                       provider
                       conversation
                       :tool-namespaces #()
                       :event-callback  #'identity)
                      nil)
                  (application-turn-cancelled ()
                    t))
                "turn cancellation interrupts provider overload backoff")
               (test-assert
                (= (length
                    (test-codex-provider-refresh-flags provider))
                   1)
                "turn cancellation prevents another provider attempt")))
           (let ((provider
                   (test-codex-provider-create
                    configuration
                    (append (make-list 7 :initial-element :server-error)
                            (list result)))))
             (test-assert
              (handler-case
                  (progn
                    (provider-stream-turn provider conversation
                                          :tool-namespaces #()
                                          :event-callback  #'identity)
                    nil)
                (provider-retryable-error ()
                  t))
              "transient provider recovery stops after six retries")
             (test-assert
              (= (length (test-codex-provider-refresh-flags provider)) 7)
              "retry exhaustion permits exactly seven total attempts")))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-provider-codex-request-headers () null)
(defun test-provider-codex-request-headers ()
  "Test Codex requests carry conversation identity and no routing token."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (conversation
           (conversation-create configuration :identifier "provider-headers"))
         (provider      (provider-tests--transport-provider configuration nil))
         (credentials   (provider-tests--credentials configuration)))
    (unwind-protect
         (flet ((header (headers name)
                  (rest (assoc name headers :test #'string=))))
           (let ((headers (provider--codex-request-headers
                           provider credentials conversation
                           :accept "text/event-stream")))
             (test-assert
              (every (lambda (name)
                       (string= (header headers name)
                                (conversation-identifier conversation)))
                     '("session-id" "thread-id" "x-client-request-id"))
              "cache affinity and request identity headers name the conversation")
             (test-assert
              (null (assoc "x-codex-turn-state" headers :test #'string=))
              "the backend's routing token is never replayed")))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-provider-usage-limit-terminal () null)
(defun test-provider-usage-limit-terminal ()
  "Test an exhausted ChatGPT allowance fails at once while rate limits still retry."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (provider      (provider-create configuration)))
    (unwind-protect
         (flet ((failure (body)
                  "Return the condition signaled for an HTTP 429 carrying BODY."
                  (handler-case
                      (progn
                        (provider-signal-transport-failure
                         provider
                         (make-condition 'http-request-failed
                                         :body    body
                                         :status  429
                                         :headers '(("x-request-id" . "request-quota")
                                                    ("x-codex-primary-used-percent" . "100"))
                                         :uri     nil
                                         :method  ':post))
                        nil)
                    (provider-error (condition)
                      condition))))
           (let ((cases
                   '(("{\"error\":{\"type\":\"usage_limit_reached\",\"plan_type\":\"plus\",\"resets_at\":1790000000}}"
                      "usage limit was reached" "plus plan" "resets at")
                     ("{\"error\":{\"type\":\"usage_not_included\"}}"
                      "does not include usage of this model" nil nil)
                     ("{\"error\":{\"code\":\"credit_balance_exhausted\",\"message\":\"no credits\"}}"
                      "usage limit was reached" nil nil))))
             (loop for (body . fragments) in cases
                   for condition = (failure body)
                   do (test-assert
                       (and condition
                            (not (typep condition 'provider-retryable-error))
                            (= (provider-error-status condition) 429)
                            (string= (provider-error-request-id condition)
                                     "request-quota")
                            (every (lambda (fragment)
                                     (or (null fragment)
                                         (search fragment
                                                 (autolith-error-message condition))))
                                   fragments))
                       "an exhausted allowance is a terminal, explained failure")))
           (test-assert
            (typep (failure "{\"error\":{\"type\":\"rate_limit_exceeded\",\"message\":\"slow down\"}}")
                   'provider-retryable-error)
            "an ordinary rate limit keeps its bounded retries")
           (test-assert
            (typep (failure "rate limited") 'provider-retryable-error)
            "an unreadable 429 body keeps its bounded retries")
           (test-assert
            (= (getf (getf (provider-rate-limits provider) :primary) :used-percent)
               100)
            "usage-limit responses still record the rate limit snapshot"))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-provider-truncation-recovery () null)
(defun test-provider-truncation-recovery ()
  "Exercise Chat truncation recovery and exhaustion through authenticated requests."
  (with-test-configuration (configuration)
    (let ((snapshot                             (provider--registry-snapshot))
          (*provider-maximum-transient-retries* 6)
          (*provider-maximum-streaming-retries* 2))
      (unwind-protect
           (progn
             (register-openai-compatible-provider
              :name     "truncation-test"
              :endpoint "https://provider.invalid/v1/chat/completions"
              :models   '("retry/chat-model"))
             (openai-compatible-provider-tests--save-key
              configuration "truncation-test" "synthetic-truncation-key")
             (let* ((selected     (configuration-copy configuration :model "retry/chat-model"))
                    (provider     (provider-create selected))
                    (conversation (conversation-create selected :identifier "truncation-recovery")))
               (labels ((source (truncated-p)
                          "Return a complete SSE response, optionally ending in truncation."
                          (format nil "data: ~A~%~%data: [DONE]~%~%"
                                  (json-encode
                                   (json-object
                                    "id" "truncation-response"
                                    "choices"
                                    (json-array
                                     (json-object
                                      "delta"
                                      (if truncated-p
                                          (json-object
                                           "content" "partial"
                                           "tool_calls"
                                           (json-array
                                            (json-object
                                             "index" 0 "id" "partial-call" "type" "function"
                                             "function"
                                             (json-object
                                              "name" (provider-wire-function-name--encode "test" "unwanted")
                                              "arguments" "{\"incomplete\":"))))
                                          (json-object "content" "finished"))
                                      "finish_reason" (if truncated-p "length" "stop"))))))))
                 (dolist (mode '(:recover :exhaust))
                   (let ((attempts 0)
                         (streams  nil)
                         (delays   nil)
                         (result   nil)
                         (failure  nil))
                     (let ((*bounded-retry-sleep-function* (lambda (delay) (push delay delays))))
                       (test-call-with-function-replacements
                        (list
                         (list 'dexador:request
                               (lambda (url &rest arguments)
                                 (declare (ignore url arguments))
                                 (incf attempts)
                                 (let ((stream (make-string-input-stream
                                                (source (or (eq mode ':exhaust) (= attempts 1))))))
                                   (push stream streams)
                                   (values stream 200 '(("x-request-id" . "truncation-request")))))))
                        (lambda ()
                          (handler-case
                              (setf result (provider-stream-turn provider conversation
                                                                 :tool-namespaces #()
                                                                 :event-callback  #'identity))
                            (provider-stream-abandoned (condition)
                              (setf failure condition))))))
                     (test-assert (= attempts (if (eq mode ':recover) 2 3))
                                  "recovery stops at success and exhaustion stops after three attempts")
                     (test-assert (and (= (length delays) (1- attempts))
                                       (every (lambda (delay) (<= 1 delay 60)) delays))
                                  "each permitted retry uses bounded backoff")
                     (test-assert (every (lambda (stream) (not (open-stream-p stream))) streams)
                                  "every attempted response stream is closed")
                     (if (eq mode ':recover)
                         (test-assert (and result (null failure)
                                           (string= (provider-result-assistant-text result) "finished")
                                           (null (provider-result-tool-calls result)))
                                      "only the completed retry exposes output or executable calls")
                         (test-assert (and failure (null result)
                                           (= (provider-stream-abandoned-attempts failure) 3)
                                           (string= (provider-error-request-id failure) "truncation-request"))
                                      "exhaustion returns the typed terminal failure and last request ID")))))))
        (provider--registry-restore snapshot))))
  nil)

(-> test-codex-context-request () null)
(defun test-codex-context-request ()
  "Keep Codex request context after the history, so changing it never splits a cached prefix."
  (with-test-configuration (configuration)
    (let* ((*context-contributors*        nil)
           (*context-resolver*            (cl-llm-provider-api:make-context-resolver))
           (*context-last-deliveries*     (make-hash-table :test #'equal))
           (*context-last-delivery-order* nil)
           (conversation                  (conversation-create configuration))
           (provider                      (provider-create configuration)))
      (conversation-append-user-message conversation "synthetic task")
      (flet ((input (goal)
               (json-get (provider-request-object provider conversation #() :goal-context goal)
                         "input"))
             (history-count ()
               (length (conversation-input-items-for-family conversation
                                                            (provider-family provider)))))
        (let* ((first       (provider-request-object provider conversation #()
                                                     :goal-context "current goal"))
               (first-input (json-get first "input"))
               (cache-key   (json-get first "prompt_cache_key")))
          (test-assert (equalp (aref first-input (1- (length first-input)))
                               (responses-developer-message "current goal"))
                       "request context follows the history")
          (conversation-append-provider-item
           conversation (json-object "type" "function_call" "name" "sample"
                                     "call_id" "a" "arguments" "{}"))
          (conversation-append-provider-item
           conversation (json-object "type" "function_call_output" "call_id" "a" "output" "one"))
          (let* ((history (json-encode (conversation-input-items-for-family
                                        conversation (provider-family provider))))
                 (count   (history-count))
                 (second  (input "current goal"))
                 (changed (input "updated goal")))
            (test-assert (equalp (subseq first-input 0 (1- (length first-input)))
                                 (subseq second 0 (1- (length first-input))))
                         "a tool round extends the prior history")
            (test-assert (equal cache-key (json-get (provider-request-object
                                                     provider conversation #()
                                                     :goal-context "current goal")
                                                    "prompt_cache_key"))
                         "context placement preserves root cache identity")
            (test-assert (and (equalp (subseq second 0 count) (subseq changed 0 count))
                              (equalp (aref changed (1- (length changed)))
                                      (responses-developer-message "updated goal")))
                         "changed context leaves the complete history as the shared prefix")
            (let ((request (provider-request-object
                            provider conversation #()
                            :goal-context "ignored during compaction" :compaction-p t)))
              (test-assert (not (search "ignored during compaction" (json-encode request)))
                           "ordinary goal context is omitted from compaction"))
            (test-assert (equal history (json-encode (conversation-input-items-for-family
                                                      conversation (provider-family provider))))
                         "request placement does not mutate durable history"))))))
  nil)

(-> test-codex-reasoning-context () null)
(defun test-codex-reasoning-context ()
  "Request reasoning from every turn only for the Codex models that keep it."
  (with-test-configuration (configuration)
    (dolist (model '("gpt-6.3-astra" "gpt-6.2-astra" "gpt-6.2-sol"))
      (let* ((selected     (configuration-copy configuration :model model))
             (conversation (conversation-create selected))
             (provider     (provider-create selected))
             (request      (provider-request-object provider conversation #())))
        (test-assert (equal "all_turns" (json-get (json-get request "reasoning") "context"))
                     (format nil "~A requests reasoning from every turn" model)))))
  nil)

(-> test-codex-rendered-context-request () null)
(defun test-codex-rendered-context-request ()
  "Exercise actual goal plus rendered-context ordering and partial omission."
  (with-test-configuration (configuration)
    (let* ((*context-contributors*        nil)
           (*context-resolver*            (cl-llm-provider-api:make-context-resolver))
           (*context-last-deliveries*     (make-hash-table :test #'equal))
           (*context-last-delivery-order* nil)
           (instruction                   "Current request data: λ.")
           (conversation                  (conversation-create configuration))
           (provider                      (provider-create configuration)))
      (register-context-contributor
       "codex-placement-test"
       (lambda (context)
         (declare (ignore context))
         (when instruction
           (make-context-contribution :identifier  "codex-placement-test"
                                      :instruction instruction))))
      (conversation-append-user-message conversation "synthetic task")
      (multiple-value-bind (first delivery)
          (provider-request-object provider conversation #() :goal-context "current goal")
        (let* ((first-input (json-get first "input"))
               (rendered    (context-delivery-rendered delivery)))
          (test-assert
           (string= (json-encode (subseq first-input (- (length first-input) 2)))
                    (json-encode (vector (responses-developer-message "current goal")
                                         (responses-developer-message rendered))))
           "goal precedes rendered context in the actual wire suffix")
          (conversation-append-provider-item
           conversation (json-object "type" "function_call" "name" "sample"
                                     "call_id" "a" "arguments" "{}"))
          (conversation-append-provider-item
           conversation (json-object "type" "function_call_output"
                                     "call_id" "a" "output" "one"))
          (let* ((history (json-encode (conversation-input-items-for-family
                                        conversation (provider-family provider))))
                 (second-input
                   (json-get (provider-request-object provider conversation #()
                                                      :goal-context "current goal")
                             "input")))
            (test-assert
             (string= (json-encode (subseq first-input 0 (- (length first-input) 2)))
                      (json-encode (subseq second-input 0 (- (length first-input) 2))))
             "a tool round keeps the preceding history as the shared prefix")
            (test-assert
             (string= (json-encode (subseq first-input (- (length first-input) 2)))
                      (json-encode (subseq second-input (- (length second-input) 2))))
             "unchanged goal and rendered context follow the extended history")
            (multiple-value-bind (partial partial-delivery)
                (provider-request-object provider conversation #())
              (let ((input (json-get partial "input")))
                (test-assert
                 (string= (json-encode (aref input (1- (length input))))
                          (json-encode
                           (responses-developer-message
                            (context-delivery-rendered partial-delivery))))
                 "omitting the goal leaves the rendered context at the tail")
                (test-assert (not (search "current goal" (json-encode input)))
                             "partial omission never replays the former goal")))
            (setf instruction nil)
            (let ((input (json-get (provider-request-object provider conversation #()) "input")))
              (test-assert (not (search "Current request data" (json-encode input)))
                           "omitting all context never replays its data"))
            (test-assert
             (string= history (json-encode (conversation-input-items-for-family
                                            conversation (provider-family provider))))
             "rendered context placement leaves durable history unchanged"))))))
  nil)

(-> test-codex-catalog-context-suffix () null)
(defun test-codex-catalog-context-suffix ()
  "Test that catalog changes affect only the temporary instructions sent by Codex."
  (with-test-configuration (base-configuration)
    (let* ((*context-contributors*        nil)
           (*context-resolver*            (cl-llm-provider-api:make-context-resolver))
           (*context-last-deliveries*     (make-hash-table :test #'equal))
           (*context-last-delivery-order* nil)
           (configuration                 (configuration-copy base-configuration :model "gpt-6.3-astra"))
           (conversation                  (conversation-create configuration))
           (tools                         (continuation-tool-namespaces))
           (direct-url                    "https://chatgpt.com/backend-api/codex/responses")
           (row                           "FIRST-CATALOG-ROW λ")
           (request-instruction           "REQUEST-INSTRUCTION")
           (goal                          "CURRENT-GOAL")
           (sent                          nil))
      (register-context-contributor
       "codex-catalog-test"
       (lambda (context)
         (declare (ignore context))
         (append
          (when row
            (list (knowledge-catalog--contribution
                   :identifier "procedure-catalog" :introduction "Procedures"
                   :rows (list (knowledge-catalog--row row nil)) :resource "fact:procedures"
                   :description-limit 0)))
          (when request-instruction
            (list (make-context-contribution :identifier  "request-context"
                                             :instruction request-instruction
                                             :lifetime    ':next-request))))))
      (conversation-append-user-message conversation "Question")
      (flet ((send (url &key compaction-p)
               "Return the decoded request posted to URL by the Codex transport."
               (with-test-environment (("AUTOLITH_PROVIDER_ENDPOINT" url))
                 (let* ((provider (provider-create (configuration-copy configuration)))
                        (request  (provider-request-object provider conversation tools
                                                           :goal-context goal :compaction-p compaction-p)))
                   (close (provider-open-response-stream provider request :conversation conversation
                                                         :credentials                   (provider-tests--credentials configuration)))
                   (test-assert (equal url (first sent)) "Codex posts to the configured endpoint")
                   (second sent)))))
        (test-call-with-function-replacements
         (list (list 'provider-post-event-stream
                     (lambda (url content &key headers keep-alive-p)
                       (declare (ignore headers keep-alive-p))
                       (setf sent (list url (json-decode (utf8-octets-to-string content))))
                       (values (make-string-input-stream "") 200 nil))))
         (lambda ()
           (let* ((legacy       (send "https://example.invalid/codex/responses"))
                  (legacy-input (json-get legacy "input"))
                  (first        (send direct-url))
                  (first-input  (json-get first "input"))
                  (instructions (json-get first "instructions")))
             (test-assert
              (and (= 4 (length legacy-input))
                   (search goal (json-encode (aref legacy-input 1)))
                   (search row (json-encode (aref legacy-input 2)))
                   (search request-instruction (json-encode (aref legacy-input 3))))
              "the override route puts the goal, catalog and one-request context after history")
             (test-assert
              (string= (json-encode first-input)
                       (json-encode (vector (responses-developer-message (json-get legacy "instructions"))
                                            (aref legacy-input 0))))
              "the direct route prepends the stable developer prompt to the user message")
             (let ((row-position     (search row instructions))
                   (request-position (search request-instruction instructions)))
               (test-assert
                (and (eql 0 (search goal instructions))
                     row-position request-position (< (length goal) row-position request-position))
                "the direct route orders the goal, catalog and one-request context in instructions"))
             (conversation-append-provider-item
              conversation (json-object "type" "reasoning" "summary" #() "encrypted_content" "opaque-astra-envelope"))
             (conversation-append-provider-item
              conversation (json-object "type" "message" "role" "assistant"
                                        "content" (vector (json-object "type" "output_text" "text" "I will look it up."))))
             (conversation-append-provider-item
              conversation (json-object "type" "function_call" "call_id" "a" "arguments" "{}"
                                        "namespace" "resource" "name" "read"
                                        "responses_wire_name" (json-object "family" "CODEX" "name" "old_flat_read")))
             (conversation-append-tool-result conversation "a" :tool-name "resource.read" :output "Lookup result" :success-p t)
             (setf conversation (conversation-load (conversation-pathname conversation))
                   row "SECOND-CATALOG-ROW"
                   request-instruction nil)
             (let* ((changed       (send direct-url))
                    (changed-input (json-get changed "input"))
                    (compact       (send direct-url :compaction-p t)))
               (test-assert
                (and (= 6 (length changed-input))
                     (string= (json-encode first-input)
                              (json-encode (subseq changed-input 0 (length first-input))))
                     (equal "opaque-astra-envelope" (json-get (aref changed-input 2) "encrypted_content"))
                     (equal "old_flat_read" (json-get (aref changed-input 4) "name"))
                     (equal "Lookup result" (json-get (aref changed-input 5) "output")))
                "the next request reuses the input prefix and appends the saved exchange")
               (test-assert
                (and (search row (json-get changed "instructions"))
                     (not (search "FIRST-CATALOG-ROW" (json-get changed "instructions")))
                     (not (search "REQUEST-INSTRUCTION" (json-get changed "instructions"))))
                "the direct route sends the edited catalog and omits the expired request context")
               (setf row nil goal nil)
               (let ((expired (send direct-url)))
                 (test-assert (not (nth-value 1 (gethash "instructions" expired)))
                              "the instructions field is omitted after temporary context expires")
                 (test-assert (equal *compaction-instructions* (json-get compact "instructions"))
                              "compaction puts the checkpoint instructions in the field instead of ordinary context")
                 (dolist (request (list expired compact))
                   (test-assert (string= (json-encode changed-input) (json-encode (json-get request "input")))
                                "expiry and compaction preserve the extended input"))
                 (dolist (request (list first changed expired compact))
                   (test-assert
                    (and (equal (json-get legacy "prompt_cache_key") (json-get request "prompt_cache_key"))
                         (string= (json-encode (json-get legacy "tools")) (json-encode (json-get request "tools"))))
                    "the cache key and tools match across requests"))))))))))
  nil)

(defclass test-error-body-character-stream (test-character-input-stream)
  ((reads :initform 0 :accessor test-error-body-reads
          :documentation "Number of character reads, including EOF probes.")
   (closes :initform 0 :accessor test-error-body-closes
           :documentation "Number of attempted closes.")
   (abort-p :initform nil :accessor test-error-body-abort-p
            :documentation "Whether cleanup requested an abortive close.")
   (failure :initarg :failure :initform nil :reader test-error-body-failure
            :documentation "Synthetic read failure or nonlocal exit.")
   (close-failure :initarg :close-failure :initform nil
                  :reader        test-error-body-close-failure
                  :documentation "Synthetic cleanup failure."))
  (:documentation "An optional diagnostic body with observable read and cleanup behavior."))

(defmethod trivial-gray-streams:stream-read-char
    ((stream test-error-body-character-stream))
  "Count a body read and optionally leave it by a synthetic failure or throw."
  (incf (test-error-body-reads stream))
  (unless (open-stream-p stream) (error "Synthetic body is already closed."))
  (case (test-error-body-failure stream)
    (:error
     (error "Synthetic diagnostic read failure."))
    (:throw
     (throw 'test-error-body-exit :cancelled))
    (:deadline
     (error 'sb-sys:deadline-timeout :seconds 2)))
  (call-next-method))

(defmethod close ((stream test-error-body-character-stream) &key abort)
  "Record abort-close independently of the optional cleanup failure."
  (incf (test-error-body-closes stream))
  (setf (test-error-body-abort-p stream) (not (null abort)))
  (call-next-method)
  (case (test-error-body-close-failure stream)
    (:error
     (error "Synthetic diagnostic close failure."))
    (:deadline
     (error 'sb-sys:deadline-timeout :seconds 2))))

(defclass test-error-body-binary-stream
    (trivial-gray-streams:fundamental-binary-input-stream)
  ((source :initarg :source :reader test-error-body-binary-source
           :documentation "Synthetic UTF-8 or invalid diagnostic octets.")
   (position :initform 0 :accessor test-error-body-binary-position
             :documentation "The next unread byte offset.")
   (closes :initform 0 :accessor test-error-body-binary-closes
           :documentation "Number of attempted closes.")
   (abort-p :initform nil :accessor test-error-body-binary-abort-p
            :documentation "Whether cleanup requested an abortive close."))
  (:documentation "An undecoded diagnostic body for the existing bounded UTF-8 drain."))

(defmethod stream-element-type ((stream test-error-body-binary-stream))
  "Declare the undecoded diagnostic body's byte element type."
  '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-byte
    ((stream test-error-body-binary-stream))
  "Return the next byte or the Gray EOF marker."
  (let ((position (test-error-body-binary-position stream))
        (source   (test-error-body-binary-source stream)))
    (if (< position (length source))
        (prog1 (aref source position)
          (incf (test-error-body-binary-position stream)))
        :eof)))

(defmethod close ((stream test-error-body-binary-stream) &key abort)
  "Record the binary diagnostic body's abort-close."
  (incf (test-error-body-binary-closes stream))
  (setf (test-error-body-binary-abort-p stream) (not (null abort)))
  (call-next-method))

(-> test-provider-usage-limit-streams () null)
(defun test-provider-usage-limit-streams ()
  "Classify HTTP conditions through Codex's retry boundary.

Transport is synthetic; retry delays are suppressed."
  (with-test-configuration (configuration)
    (let ((provider                       (provider-create configuration))
          (*bounded-retry-sleep-function* (lambda (seconds) (declare (ignore seconds))))
          (quota                          "{\"error\":{\"type\":\"usage_limit_reached\",\"code\":\"insufficient_quota\",\"message\":\"Synthetic local quota exhausted\",\"plan_type\":\"stub\"}}")
          (rate                           "{\"error\":{\"type\":\"rate_limit_exceeded\",\"message\":\"synthetic rate detail\"}}"))
      (labels ((body (text representation)
                 (ecase representation
                   (:string
                    text)
                   (:octets
                    (sb-ext:string-to-octets text :external-format :utf-8))
                   (:character
                    (make-instance 'test-error-body-character-stream :source text))
                   (:binary
                    (make-instance 'test-error-body-binary-stream
                                   :source (sb-ext:string-to-octets text :external-format :utf-8)))))

               (failure (content &optional (status 429))
                 (handler-case
                     (provider-signal-transport-failure
                      provider (make-condition 'http-request-failed
                                               :status status :body content :uri nil :method :post
                                               :headers '(("x-request-id" . "synthetic-body-id")
                                                          ("retry-after" . "1"))))
                   (provider-error (condition) condition)))

               (check (condition class)
                 (test-assert (typep condition class) "the original HTTP status selects its typed failure")
                 (test-assert (string= (provider-error-request-id condition) "synthetic-body-id")
                              "body normalization retains request attribution"))

               (closed (stream)
                 (when (streamp stream)
                   (test-assert (not (open-stream-p stream)) "diagnostic body is closed")
                   (etypecase stream
                     (test-error-body-character-stream
                      (test-assert (and (= (test-error-body-closes stream) 1)
                                        (test-error-body-abort-p stream))
                                   "the raw character body is abort-closed once"))
                     (test-error-body-binary-stream
                      (test-assert (and (= (test-error-body-binary-closes stream) 1)
                                        (test-error-body-binary-abort-p stream))
                                   "the raw binary body is abort-closed once"))))))
        (dolist (representation '(:string :octets :character :binary))
          (dolist (text (list quota rate))
            (let ((attempts 0) (streams nil)
                  (quota-p (eq text quota)))
              (let ((condition
                      (handler-case
                          (provider--call-with-bounded-retries
                           provider
                           (lambda (refresh callback)
                             (declare (ignore callback))
                             (test-assert (not refresh) "quota and rate failures do not refresh credentials")
                             (incf attempts)
                             (let ((content (body text representation)))
                               (when (streamp content) (push content streams))
                               (error (failure content))))
                           (lambda (event) (declare (ignore event))))
                        (provider-error (condition) condition))))
                (check condition 'provider-error)
                (test-assert (= (provider-error-status condition) 429) "the status survives the body drain")
                (test-assert (eq (not (null (typep condition 'provider-retryable-error))) (not quota-p))
                             "only the recognized allowance is terminal")
                (test-assert (= attempts (if quota-p 1 7)) "the original bounded retry counts are retained")
                (unless quota-p
                  (test-assert (search "synthetic rate detail" (autolith-error-message condition))
                               "fallback retains the normalized body after quota inspection")))
              (dolist (stream streams)
                (closed stream)
                (when (typep stream 'test-error-body-character-stream)
                  (test-assert (<= (test-error-body-reads stream) (+ 2 (length text)))
                               "quota miss never drains the raw stream a second time"))))))
        (dolist (representation '(:octets :character :binary))
          (let* ((text      "{\"error\":{\"type\":\"rate_limit_exceeded\",\"message\":\"synthetic café\"}}")
                 (content   (body text representation))
                 (condition (failure content)))
            (check condition 'provider-retryable-error)
            (test-assert (search "café" (autolith-error-message condition)) "UTF-8 diagnostic detail is retained")
            (closed content)))
        (dolist (content (list nil "" "{" "[]" "null" "{\"error\":42}"
                               "{\"error\":{\"type\":42}}" "usage_limit_reached" 42
                               (make-array 1 :element-type '(unsigned-byte 8) :initial-element 255)))
          (check (failure content) 'provider-retryable-error))
        (dolist (mode '(:error :deadline))
          (let* ((stream    (make-instance 'test-error-body-character-stream :source quota :failure mode))
                 (condition (failure stream)))
            (check condition 'provider-retryable-error)
            (closed stream)))
        (dolist (mode '(:error))
          (let* ((stream    (make-instance 'test-error-body-character-stream :source quota :close-failure mode))
                 (condition (failure stream)))
            (check condition 'provider-error)
            (test-assert (not (typep condition 'provider-retryable-error))
                         "cleanup failure does not mask the terminal allowance classification")
            (closed stream)))
        (let ((stream    (make-instance 'test-error-body-character-stream :source quota :close-failure :deadline))
              (attempts  0)
              (escaped-p nil))
          (handler-case
              (provider--call-with-bounded-retries
               provider
               (lambda (refresh callback)
                 (declare (ignore refresh callback))
                 (incf attempts)
                 (failure stream))
               (lambda (event) (declare (ignore event))))
            (sb-sys:deadline-timeout () (setf escaped-p t)))
          (test-assert escaped-p "a native CLOSE deadline escapes before provider classification")
          (test-assert (= attempts 1) "a native CLOSE deadline is not retried")
          (closed stream))
        (let ((stream (make-instance 'test-error-body-character-stream :source quota :failure :throw)))
          (test-assert (eq (catch 'test-error-body-exit (failure stream)) :cancelled)
                       "a nonlocal body exit is preserved")
          (closed stream))
        (let ((stream (make-instance 'test-error-body-character-stream
                                     :source (concatenate 'string (make-string 4500 :initial-element #\Space) quota))))
          (check (failure stream) 'provider-retryable-error)
          (test-assert (= (test-character-input-stream-position stream) 4000)
                       "optional body drain is bounded")
          (closed stream))
        (let ((stream (make-instance 'test-error-body-binary-stream
                                     :source (make-array 1 :element-type '(unsigned-byte 8) :initial-element 255))))
          (check (failure stream) 'provider-retryable-error)
          (closed stream))
        (let ((stream (make-instance 'test-error-body-character-stream :source quota)))
          (close stream :abort t)
          (check (failure stream) 'provider-retryable-error)
          (test-assert (= (test-error-body-closes stream) 1) "an already closed body is not closed again"))
        (dolist (status '(500 401))
          (let* ((stream (body rate :character)) (condition (failure stream status)))
            (check condition (if (= status 401) 'provider-unauthorized 'provider-retryable-error))
            (test-assert (= (provider-error-status condition) status) "normalization retains nonquota status")
            (closed stream))))))
  nil)

(-> test-provider-transient-event-retries () null)
(defun test-provider-transient-event-retries ()
  "Exercise real SSE classification through the host retry ladder without waiting."
  (with-test-configuration (configuration)
    (let ((provider (test-codex-provider-create configuration nil)))
      (dolist (code '("service_unavailable_error" "overloaded_error" "rate_limit_error"
                      "invalid_request_error" "authentication_error" "invalid_prompt"))
        (dolist (recover-p '(t nil))
          (let* ((attempts                             0)
                 (delays                               nil)
                 (statuses                             nil)
                 (failure                              nil)
                 (result                               nil)
                 (*provider-maximum-transient-retries* 2)
                 (*bounded-retry-sleep-function*
                   (lambda (delay) (push delay delays))))
            (let* ((observer
                     (make-instance 'callback-agent-observer
                                    :status-callback
                                    (lambda (kind details)
                                      (push (cons kind details) statuses))))
                   (callback (agent--provider-event-callback observer)))
              (setf result
                    (handler-case
                        (provider--call-with-bounded-retries
                         provider
                         (lambda (refresh event-callback)
                           (declare (ignore refresh))
                           (incf attempts)
                           (if (and recover-p (> attempts 1))
                               :success
                               (provider-consume-stream
                                provider
                                (make-string-input-stream
                                 (test-sse-event-string
                                  (json-object
                                   "type" "error" "sequence_number" 3
                                   "error" (json-object "type" code "code" :null
                                                        "message" "Temporary provider failure"))))
                                event-callback)))
                         callback)
                      (provider-error (condition)
                        (setf failure condition)
                        nil))))
            (let* ((transient-p       (member code '("service_unavailable_error" "overloaded_error"
                                                     "rate_limit_error") :test #'string=))
                   (expected-attempts (if transient-p (if recover-p 2 3) 1))
                   (exhausted         (assoc :provider-retries-exhausted statuses)))
              (test-assert (= attempts expected-attempts)
                           "only transient SSE errors enter the bounded retry ladder")
              (test-assert (and (= (length delays) (1- expected-attempts))
                                (every (lambda (delay) (<= 1 delay 60)) delays))
                           "each retry sleeps once with bounded backoff")
              (test-assert (if (and transient-p recover-p)
                               (and (eq result :success) (null failure))
                               (and (typep failure 'provider-error)
                                    (string= (provider-error-code failure) code)
                                    (search "Temporary provider failure" (princ-to-string failure))))
                           "success ends recovery and terminal failures retain the provider reason")
              (test-assert (if (and transient-p (not recover-p))
                               (and exhausted (= (getf (rest exhausted) :attempts) 3)
                                    (string= (getf (rest exhausted) :code) code))
                               (null exhausted))
                           "only true retry exhaustion emits a request-local notice")))))
      (dolist (status '(503 429))
        (test-assert
         (handler-case (provider--signal-http-status-failure provider status)
           (provider-retryable-error () t))
         "HTTP service and rate-limit failures already permit retry"))))
  nil)

(-> test-provider-exhaustion-boundaries () null)
(defun test-provider-exhaustion-boundaries ()
  "Distinguish real exhaustion from streaming safety stops and interrupted backoff."
  (with-test-configuration (configuration)
    (let ((provider (test-codex-provider-create configuration nil)))
      (dolist (mode '(:partial :abort :resample :fresh))
        (let* ((attempts                             0)
               (sleeps                               0)
               (notices                              nil)
               (last-condition                       nil)
               (abort-condition                      (make-condition 'provider-retryable-error :message "Interrupted backoff"))
               (*provider-maximum-transient-retries* 2)
               (*provider-maximum-streaming-retries* 0)
               (*bounded-retry-sleep-function*
                 (lambda (delay)
                   (declare (ignore delay))
                   (incf sleeps)
                   (when (eq mode ':abort) (error abort-condition))))
               (observer
                 (make-instance 'callback-agent-observer
                                :status-callback
                                (lambda (kind details)
                                  (when (eq kind ':provider-retries-exhausted)
                                    (push details notices)))))
               (failure
                 (handler-case
                     (provider--call-with-bounded-retries
                      provider
                      (lambda (refresh callback)
                        (declare (ignore refresh))
                        (incf attempts)
                        (when (and (eq mode ':resample) (= attempts 1))
                          (error 'provider-resample-requested :message "Resample"
                                 :attempt 1 :maximum-attempts 2))
                        (unless (eq mode ':fresh)
                          (when (eq mode ':partial)
                            (funcall callback (make-instance 'assistant-delta-event :text "partial")))
                          (setf last-condition
                                (make-condition 'provider-retryable-error
                                                :message "Service unavailable"
                                                :code    "service_unavailable_error"))
                          (error last-condition)))
                      (agent--provider-event-callback observer))
                   (provider-error (condition) condition))))
          (ecase mode
            (:partial
             (test-assert (and (= attempts 1) (zerop sleeps)
                               (typep failure 'provider-stream-abandoned) (null notices))
                          "partial output obeys the safety cap without a false exhaustion notice"))
            (:abort
             (test-assert (and (= attempts 1) (= sleeps 1)
                               (eq failure abort-condition) (null notices))
                          "interrupted backoff preserves its condition without claiming exhaustion"))
            (:resample
             (test-assert (and (= attempts 4) (= sleeps 2)
                               (eq failure last-condition) (= (length notices) 1)
                               (= (getf (first notices) :attempts) 4))
                          "independent resampling does not corrupt exhausted attempt counts"))
            (:fresh
             (test-assert (and (= attempts 1) (zerop sleeps) (null failure) (null notices))
                          "a later request starts with no retry or notice state")))))
      (let ((anthropic (make-instance 'anthropic-messages-provider)))
        (dolist (code '("overloaded_error" "rate_limit_error"))
          (test-assert
           (handler-case
               (provider-consume-stream
                anthropic
                (make-string-input-stream
                 (test-sse-event-string
                  (json-object "type" "error" "error"
                               (json-object "type" code "message" "Temporary failure"))))
                #'identity)
             (provider-retryable-error (condition)
               (string= (provider-error-code condition) code)))
           "Anthropic error events use the same exact transient classification")))))
  nil)
