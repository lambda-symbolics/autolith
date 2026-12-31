(in-package #:autolith)

;;;; -- System One Permission Classifier --

(defmethod lode-classify-command
    ((source (eql (lode-registration-source "autolith-systemone"))) command directory
     &key model configuration user-instructions guidance)
  "Ask the selected System One service whether to grant full access to COMMAND."
  (let* ((slash      (position #\/ model))
         (service    (subseq model 0 slash))
         (wire-model (when slash (subseq model (1+ slash)))))
    (unless (non-empty-string-p wire-model)
      (return-from lode-classify-command (values "deny" "System One requires a service and model")))
    (let ((request (json-object "model" wire-model
                                "state" (json-object "user_instructions" user-instructions
                                                     "command" command
                                                     "working_directory" (namestring directory))
                                "questions" (json-object "decision" (systemone/question guidance)))))
      (handler-case
          (cond
            ((string= service "ollama")
             (systemone/submit "http://127.0.0.1:11434/v1/systemone" request
                               '(("Content-Type" . "application/json"))))
            ((string= service "openrouter")
             (systemone/openrouter request configuration))
            (t
             (values "deny" "unknown System One service")))
        (credentials-unavailable ()
          (values "deny" "OpenRouter credentials are unavailable"))
        (http-request-failed (condition)
          (values "deny" (format nil "System One returned HTTP ~D" (response-status condition))))
        (error ()
          ;; HTTP and decoding conditions can contain the headers or body.
          (values "deny" "the System One request failed"))))))

(-> systemone/question (string) json-object)
(defun systemone/question (guidance)
  "Describe the two possible decisions under the current permission policy."
  (json-object "type" "choice"
               "instructions" guidance
               "criteria" (json-object "full" "Run the operation with the user's full privileges."
                                       "deny" "Do not run the proposed operation.")))

(-> systemone/openrouter (json-object configuration) (values string string))
(defun systemone/openrouter (request configuration)
  "Submit REQUEST with the OpenRouter credentials and routing from CONFIGURATION."
  (when-let ((routing (openrouter/provider-preferences (json-get request "model") configuration)))
    (setf (gethash "provider" request) routing))
  (with-credentials (credentials (openrouter-credential-manager-create configuration))
    (systemone/submit "https://openrouter.ai/api/v1/decisions" request
                      (openai-compatible/authenticated-headers
                       credentials :accept       "application/json"
                                   :content-type "application/json"
                                   :custom       *openrouter-request-headers*))))

(-> systemone/submit (string json-object list) (values string string))
(defun systemone/submit (endpoint request headers)
  "Send REQUEST and HEADERS only to ENDPOINT and return a decision and reason."
  (multiple-value-bind (body status)
      (dexador:request endpoint :method        ':post
                                :headers       headers
                                :content       (json-encode request)
                                :max-redirects 0
                                :proxy         nil
                                :verbose       nil
                                :force-string  t)
    (if (eql status 200)
        (systemone/decision (json-decode body))
        (values "deny" (format nil "System One returned HTTP ~D" status)))))

(-> systemone/decision (t) (values string string))
(defun systemone/decision (response)
  "Grant full access only if the probability of the chosen full label is at least 0.8."
  (let* ((answer      (json-path-get-present response '("answers" "decision")))
         (probability (json-path-get-present answer '("probabilities" "full"))))
    (cond
      ((or (not (json-object-p answer))
           (json-get response "error") (json-get answer "error")
           (json-get response "refusal") (json-get answer "refusal")
           (not (equal (json-get answer "type") "choice")))
       (values "deny" "System One returned no valid choice"))
      ((not (equal (json-get answer "choice") "full"))
       (values "deny" "System One did not choose full access"))
      ((not (typep probability '(real 0 1)))
       (values "deny" "System One returned no valid probability for full access"))
      ((< probability 0.8d0)
       (values "deny" "the probability of full access was below 0.8"))
      (t
       (values "full" (format nil "System One chose full access with probability ~,3F" probability))))))
