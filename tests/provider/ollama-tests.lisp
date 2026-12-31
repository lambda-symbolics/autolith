(in-package #:autolith)

;;;; -- Ollama Cloud Provider Tests --

(-> test-ollama-provider-authentication () null)
(defun test-ollama-provider-authentication ()
  "Test that sign-in and logout change only the saved key and that failures redact credentials."
  (with-test-environment (("OLLAMA_API_KEY" nil) ("AUTOLITH_MODEL" nil))
    (with-test-configuration (configuration)
      (setf (config :model configuration) nil)
      (let* ((registration (provider-registration-find "ollama-cloud"))
             (provider     (provider-authentication-provider configuration "ollama-cloud"))
             (manager      (provider-credential-manager provider))
             (source       (credential-manager-primary-source manager))
             (other        (mistral-credential-manager-create configuration))
             (application  (make-instance 'application :configuration configuration))
             (model        (config :model configuration))
             (selection    (config :model-provider configuration))
             (status       200)
             (requests     nil))
        (test-assert (and (typep provider 'ollama-cloud-provider)
                          (eq (provider-registration-protocol registration) ':ollama-cloud)
                          (equal (provider-registration-endpoint registration) "https://ollama.com/api/chat")
                          (not (non-empty-string-p model)))
                     "a fresh model-free configuration can construct the native hosted provider")
        (api-key-credential-manager-save-key other "fixture-other")
        (test-call-with-function-replacements
         (list (list 'api-key-read-hidden (lambda (&rest arguments)
                                           (declare (ignore arguments))
                                           " fixture-entered "))
               (list 'application-present-document
                     (lambda (selected document)
                       (declare (ignore selected document))
                       nil))
               (list 'dexador:request
                     (lambda (url &key method headers content want-stream &allow-other-keys)
                       (test-assert (and (equal url "https://ollama.com/api/balance")
                                         (eq method ':get) (null content) (null want-stream))
                                    "sign-in validates against the authenticated hosted balance endpoint")
                       (let* ((bearer (cdr (assoc "Authorization" headers :test #'string-equal)))
                              (key    (subseq bearer (length "Bearer "))))
                         (push bearer requests)
                         (values (if (= status 200)
                                     (json-encode
                                      (json-object
                                       "included" (json-object
                                                   "balance_usd" 8 "allowance_usd" 10
                                                   "period" (json-object "from" "2026-09-15T00:00:00Z"
                                                                         "until" "2026-10-15T00:00:00Z"))
                                       "purchased" (json-object "balance_usd" 1)))
                                     (json-encode (json-object "error" (concatenate 'string "reflected " key))))
                                 status (list (cons "Retry-After" "61") (cons "X-Request-ID" key)))))))
         (lambda ()
           (dolist (failure '(401 429))
             (setf status failure)
             (let* ((condition (handler-case (provider-authenticate provider :stream (make-broadcast-stream))
                                 (authentication-error (condition) condition)))
                    (message   (princ-to-string condition)))
               (test-assert (and (typep condition 'authentication-error)
                                 (not (search "fixture-entered" message))
                                 (if (= failure 401)
                                     (search "rejected" message)
                                     (search "HTTP 429" message))
                                 (null (credential-source-load source)))
                            "failed validation does not save a key or misclassify rate limiting")))
           (setf status 200)
           (provider-authenticate provider :stream (make-broadcast-stream))
           (test-assert (equal (oauth-credentials-access-token (credential-source-load source)) "fixture-entered")
                        "successful sign-in saves the entered key in the private store")
           (provider-account-balance provider)
           (test-assert (equal (first requests) "Bearer fixture-entered")
                        "scoped account calls load the saved key when the environment has none")
           (with-test-environment (("OLLAMA_API_KEY" "fixture-environment"))
             (setf status 429)
             (let ((condition (handler-case (provider-account-balance provider)
                                (provider-error (condition) condition))))
               (test-assert (and (typep condition 'provider-retryable-error)
                                 (= (provider-error-status condition) 429)
                                 (= (provider-error-retry-after condition) 61)
                                 (null (provider-error-response condition))
                                 (equal (first requests) "Bearer fixture-environment")
                                 (notany (lambda (value) (and value (search "fixture-environment" value)))
                                         (list (princ-to-string condition)
                                               (cl-llm-provider-api:provider-api-error-message condition)
                                               (provider-error-request-id condition)
                                               (provider-error-code condition))))
                            "after credential scope exits, the native condition has retry data but no key"))
             (let ((operation (application-operation-find application "logout"))
                   (before    (length requests)))
               (test-assert (application-operation-invoke operation application '("ollama-cloud"))
                            "logout runs through the command registry and removes the saved key")
               (test-assert (not (application-operation-invoke operation application '("ollama-cloud")))
                            "a second logout has no saved key to remove")
               (test-assert (and (null (credential-source-load source))
                                 (equal (oauth-credentials-access-token (credential-manager-load manager))
                                        "fixture-environment")
                                 (equal (oauth-credentials-access-token
                                         (credential-source-load (credential-manager-primary-source other)))
                                        "fixture-other")
                                 (eq (application-configuration application) configuration)
                                 (equal (config :model configuration) model)
                                 (equal (config :model-provider configuration) selection)
                                 (= (length requests) before))
                            "logout is local and does not change other keys, the environment or the selection"))))))))
  nil)

(-> ollama-provider-tests--model-detail (string) (option json-object))
(defun ollama-provider-tests--model-detail (model)
  "Return the fixture detail for MODEL, or NIL for an unavailable detail."
  (cond
    ((equal model "named:cloud")
     (json-object "capabilities" #("completion" "tools" "thinking")
                  "thinking" (json-object "values" (vector t ':json-false "on" "HiGh" "default")
                                          "default" "HiGh")
                  "model_info" (json-object "general.architecture" "fixture" "fixture.context_length" 65536)))
    ((equal model "boolean:cloud")
     (json-object "capabilities" #("completion" "tools" "thinking")
                  "thinking" (json-object "values" (vector t ':json-false) "default" t)))
    ((equal model "unknown:cloud")
     (json-object "capabilities" #("completion" "tools" "thinking")))
    ((equal model "no-tools:cloud")
     (json-object "capabilities" #("completion")))))

(-> test-ollama-provider-models () null)
(defun test-ollama-provider-models ()
  "Test that the hosted catalog cache preserves picker options and exact thinking values."
  (with-test-environment (("OLLAMA_API_KEY" "fixture-catalog"))
    (with-test-configuration (configuration)
      (let ((snapshot (provider--registry-snapshot))
            (models   '("named:cloud" "boolean:cloud" "unknown:cloud" "missing:cloud" "no-tools:cloud"))
            (requests nil))
        (unwind-protect
             (progn
               (test-call-with-function-replacements
                (list (list 'dexador:request
                            (lambda (url &key method headers content want-stream &allow-other-keys)
                              (push url requests)
                              (test-assert (and (not want-stream)
                                                (equal (cdr (assoc "Authorization" headers :test #'string-equal))
                                                       "Bearer fixture-catalog"))
                                           "tags and show use the current hosted credential")
                              (cond
                                ((and (eq method ':get) (equal url "https://ollama.com/api/tags"))
                                 (values (json-encode (json-object "models"
                                                                   (map 'vector (lambda (name)
                                                                                  (json-object "name" name "model" name))
                                                                        models)))
                                         200 nil))
                                ((and (eq method ':post) (equal url "https://ollama.com/api/show"))
                                 (let ((detail (ollama-provider-tests--model-detail
                                                (json-get (json-decode content) "model"))))
                                   (if detail
                                       (values (json-encode detail) 200 nil)
                                       (values "{\"error\":\"model not found\"}" 404 nil))))
                                (t
                                 (test-assert nil "unexpected catalog request"))))))
                (lambda ()
                  (test-assert (null (provider-refresh-models configuration :provider-name "ollama-cloud"))
                               "the real hosted catalog refresh succeeds, including a model deleted during refresh")))
               (test-assert (= (length requests) (1+ (length models))) "one detail request is made per tag")
               (provider--registry-restore snapshot)
               (provider-load-model-cache configuration)
               (let* ((application (make-instance 'application :configuration configuration))
                      (offered     (application--model-items application :provider "ollama-cloud"))
                      (names       (mapcar (lambda (item) (getf item :model)) offered)))
                 (test-assert (and (= (length names) 4)
                                   (every (lambda (name) (member name names :test #'equal)) (subseq models 0 4)))
                              "the reloaded picker excludes only the model that advertises no tools"))
               (test-assert (= (provider-model-context-window-for "named:cloud" :provider "ollama-cloud") 65536)
                            "the advertised architecture context length survives the cache")
               (dolist (scenario '(("boolean:cloud" "off" :json-false) ("boolean:cloud" "on" t)
                                   ("named:cloud" "on (string)" "on") ("named:cloud" "HiGh" "HiGh")
                                   ("named:cloud" "default (string)" "default") ("named:cloud" "default" nil)
                                   ("unknown:cloud" "default" nil) ("missing:cloud" "default" nil)))
                 (destructuring-bind (model effort wire) scenario
                   (let* ((selected     (application--model-configuration configuration model :provider "ollama-cloud"))
                          (configured   (configuration-copy selected :reasoning-effort effort))
                          (provider     (provider-create configured))
                          (conversation (conversation-create configured))
                          (request      (provider-request-object provider conversation #())))
                     (test-assert (equal (config :reasoning-effort configured) effort)
                                  "model selection accepts cached reasoning choices without recasing them")
                     (multiple-value-bind (think present-p) (gethash "think" (json-decode (json-encode request)))
                       (test-assert (cond
                                      ((null wire)
                                       (not present-p))
                                      ((eq wire ':json-false)
                                       (and present-p (json-false-p think)))
                                      (t
                                       (and present-p (equal think wire))))
                                    "the wire preserves the advertised type and spelling, or omits server default"))))))
          (provider--registry-restore snapshot)))))
  nil)

(-> ollama-provider-tests--namespaces () vector)
(defun ollama-provider-tests--namespaces ()
  "Return two namespaces with distinct direct functions."
  (map 'vector
       (lambda (namespace name)
         (json-object "type" "namespace" "name" namespace "description" "Fixture namespace"
                      "tools" (vector (json-object "type" "function" "name" name
                                                  "description" "Read the fixture"
                                                  "parameters" (json-object "type" "object")))))
       '("test_first" "test-second") '("read" "inspect")))

(-> ollama-provider-tests--stream (vector) stream)
(defun ollama-provider-tests--stream (calls)
  "Return a native NDJSON stream with thinking, text and CALLS."
  (make-string-input-stream
   (with-output-to-string (output)
     (dolist (message (list (json-object "role" "assistant" "thinking" "First ")
                            (json-object "role" "assistant" "thinking" "consider the data.")
                            (json-object "role" "assistant" "content" "I'll read both." "tool_calls" calls)))
       (write-line (json-encode (json-object "message" message "done" ':json-false)) output))
     (write-line "{\"done\":true,\"done_reason\":\"stop\",\"prompt_eval_count\":17,\"eval_count\":5}"
                 output))))

(-> test-ollama-provider-stream-and-replay () null)
(defun test-ollama-provider-stream-and-replay ()
  "Test that native NDJSON yields thinking, text and tool calls and that replay uses the saved items."
  (with-test-environment (("OLLAMA_API_KEY" "fixture-chat"))
    (with-test-configuration (configuration)
      (let* ((configuration (configuration-copy configuration :provider-validation-p nil))
             (namespaces    (ollama-provider-tests--namespaces))
             (wire-names    nil)
             (transport     (lambda (url &key method headers content want-stream)
                              (test-assert (and (equal url "https://ollama.com/api/chat")
                                                (eq method ':post) want-stream
                                                (equal (cdr (assoc "Accept" headers :test #'string-equal))
                                                       "application/x-ndjson"))
                                           "the chat request uses the hosted native NDJSON transport")
                              (test-assert (equal (cdr (assoc "Authorization" headers :test #'string-equal))
                                                  "Bearer fixture-chat")
                                           "chat uses the installed static credential")
                              (let ((tools (json-get (json-decode content) "tools")))
                                (setf wire-names
                                      (map 'list (lambda (tool) (json-get (json-get tool "function") "name")) tools))
                                (test-assert (equal wire-names '("read" "inspect"))
                                             "Ollama receives the declared function names.")
                                (values (ollama-provider-tests--stream
                                         (map 'vector (lambda (name)
                                                        (json-object "function"
                                                                     (json-object "name" name "arguments"
                                                                                  (json-object "source" name))))
                                              wire-names))
                                        200 nil))))
             (provider      nil)
             (conversation  nil))
        (setf (config :model configuration) "fixture:cloud"
              (config :model-provider configuration) "ollama-cloud"
              conversation (conversation-create configuration)
              provider (make-instance 'ollama-cloud-provider
                                      :configuration      configuration
                                      :credential-manager (ollama-cloud-credential-manager-create configuration)
                                      :session-id         (make-identifier)
                                      :http-function      transport))
        (conversation-append-user-message conversation "Read both fixtures.")
        (let* ((*provider-maximum-output-tokens* 73)
               (*provider-tool-choice*           ':none)
               (request                          (provider-request-object provider conversation namespaces)))
          (fiveam:is (eql 73 (json-get (or (json-get request "options") (json-object)) "num_predict")))
          (fiveam:is (null (json-get request "tools"))))
        (dolist (*provider-tool-choice* '(:required ("test_first" "read")))
          (fiveam:signals cl-llm-provider-api:provider-api-error
            (provider-request-object provider conversation namespaces)))
        (let* ((result (provider-attempt-turn provider conversation :tool-namespaces namespaces))
               (calls  (remove-if-not #'function-call-item-p (provider-result-output-items result)))
               (ids    (mapcar (lambda (call) (json-get call "call_id")) calls)))
          (test-assert (and (equal (provider-result-assistant-text result) "I'll read both.")
                            (equal (mapcar (lambda (call) (json-get call "namespace")) calls)
                                   '("test_first" "test-second"))
                            (equal (mapcar (lambda (call) (json-get call "name")) calls) wire-names)
                            (every #'non-empty-string-p ids) (not (equal (first ids) (second ids))))
                       "the normalized response contains the text and two dispatchable, correlated calls")
          (agent--persist-provider-result (agent-create :configuration configuration
                                                       :conversation   conversation
                                                       :provider       provider)
                                          result :request-number 1)
          (loop for call in calls for index from 1
                do (conversation-append-tool-result conversation (json-get call "call_id")
                                                    :tool-name (function-call-canonical-name call)
                                                    :output    (format nil "result ~D" index)
                                                    :success-p t))
          (let* ((loaded   (conversation-load (conversation-pathname conversation)))
                 (request  (provider-request-object provider loaded namespaces))
                 (messages (coerce (json-get request "messages") 'list))
                 (exchange (member "assistant" messages :test #'equal
                                   :key                       (lambda (message) (json-get message "role"))))
                 (answer   (first exchange))
                 (replayed (and answer (json-get answer "tool_calls")))
                 (results  (subseq (rest exchange) 0 2)))
            (test-assert (and (equal (json-get answer "thinking") "First consider the data.")
                              (equal (json-get answer "content") "I'll read both.")
                              (equal (map 'list (lambda (call) (json-get (json-get call "function") "name"))
                                          replayed)
                                     wire-names)
                              (equal (mapcar (lambda (message) (json-get message "role")) results) '("tool" "tool"))
                              (equal (mapcar (lambda (message) (json-get message "tool_name")) results) wire-names)
                              (equal (mapcar (lambda (message) (json-get message "content")) results)
                                     '("result 1" "result 2")))
                         "after reload, one assistant message precedes both matching native tool outputs")
            (test-assert (notany #'chat-reasoning-item-p (conversation-input-items-for-family loaded ':openai))
                         "Ollama thinking is excluded from a foreign provider's history"))))))
  nil)

(-> test-ollama-provider-stream-inactivity () null)
(defun test-ollama-provider-stream-inactivity ()
  "Test that a stalled NDJSON stream reconnects and that steady output renews the deadline."
  (with-test-environment (("OLLAMA_API_KEY" "fixture-chat"))
    (loop
      for (line-delays expected-text expected-attempts) in '(((1.2 1.2 1.2) "first" 1)
                                                             ((0 4)         "second" 2))
      do (with-test-configuration (configuration)
           (let* ((configuration                  (configuration-copy configuration :provider-validation-p nil))
                  (*sse-inactivity-seconds*       3)
                  (*bounded-retry-sleep-function* (constantly nil))
                  (attempts                       0)
                  (events                         nil)
                  (conversation                   nil))
             (labels ((response-source (text)
                        "Return indented NDJSON lines that contain TEXT and a terminal event."
                        (format nil "~{  ~A~%~}"
                                (mapcar #'json-encode
                                        (list (json-object "message" (json-object "role"    "assistant"
                                                                                  "content" text)
                                                           "done"    ':json-false)
                                              (json-object "message" (json-object "role"    "assistant"
                                                                                  "content" "")
                                                           "done"    ':json-false)
                                              (json-object "done" t "done_reason" "stop")))))

                      (transport (url &key method headers content want-stream)
                        "Return the delayed response first and an immediate response afterwards."
                        (declare (ignore url method headers content want-stream))
                        (incf attempts)
                        (values (if (= attempts 1)
                                    (make-instance 'test-delayed-sse-stream
                                                   :source      (response-source "first")
                                                   :line-delays line-delays)
                                    (make-string-input-stream (response-source "second")))
                                200 nil)))
               (setf (config :model configuration) "fixture:cloud"
                     (config :model-provider configuration) "ollama-cloud"
                     conversation (conversation-create configuration))
               (conversation-append-user-message conversation "Answer slowly.")
               (let ((result (provider-stream-turn
                              (make-instance 'ollama-cloud-provider
                                             :configuration      configuration
                                             :credential-manager (ollama-cloud-credential-manager-create
                                                                  configuration)
                                             :session-id         (make-identifier)
                                             :http-function      #'transport)
                              conversation
                              :tool-namespaces #()
                              :event-callback  (lambda (event) (push event events)))))
                 (test-assert (and (= attempts expected-attempts)
                                   (equal (provider-result-assistant-text result) expected-text))
                              "only a stream without data for the whole limit reconnects")
                 (test-assert (= (count-if (lambda (event)
                                             (and (typep event 'provider-attempt-failed-event)
                                                  (provider-attempt-failed-event-retryable-p event)
                                                  (typep (provider-attempt-failed-event-condition event)
                                                         'response-stream-error)))
                                           events)
                                 (1- expected-attempts))
                              "a stalled stream is reported as a retryable stream failure")))))))
  nil)
