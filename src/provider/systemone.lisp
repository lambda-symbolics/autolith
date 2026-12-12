(in-package #:autolith)

;;;; -- SystemOne Decision Provider --

(defparameter *systemone-request-timeout* 60
  "The seconds one SystemOne decision request may take.")

(defclass systemone-provider (model-provider)
  ((configuration
    :initarg       :configuration
    :reader        provider-configuration
    :documentation "The configuration this provider instance serves.")
   (endpoint
    :initarg       :endpoint
    :reader        systemone-provider-endpoint
    :type          non-empty-string
    :documentation "The absolute SystemOne decision endpoint.")
   (credential-manager
    :initarg       :credential-manager
    :reader        provider-credential-manager
    :documentation "The API-key manager used for request credentials and reporting."))
  (:documentation "A provider for a SystemOne decision endpoint."))

(defmethod provider-attempt-turn
    ((provider systemone-provider) conversation
     &key tool-namespaces event-callback force-refresh goal-context compaction-p)
  "Refuse conversation turns because the endpoint serves decision questions only."
  (declare (ignore conversation tool-namespaces event-callback force-refresh
                   goal-context compaction-p))
  (error 'configuration-error
         :message "The SystemOne provider serves permission decisions and cannot answer conversation turns."))

(-> register-systemone-provider
    (&key
     (:name non-empty-string)
     (:description (option string))
     (:models (option list))
     (:endpoint non-empty-string)
     (:api-key-environment-variable (option string))
     (:source keyword))
    string)
(defun register-systemone-provider
    (&key name description models endpoint api-key-environment-variable
          (source (provider--current-registration-source)))
  "Register a SystemOne decision provider.

MODELS lists the decision model identifiers served at ENDPOINT. The endpoint
answers one choice question per request. A local endpoint needs no key and
runs unauthenticated. API-KEY-ENVIRONMENT-VARIABLE names the environment
variable for a hosted endpoint; the stored or environment key is sent as a
Bearer credential and remains visible to credential inspection."
  (unless (non-empty-string-p endpoint)
    (error 'configuration-error
           :message (format nil "SystemOne provider ~A needs a non-empty endpoint." name)))
  (unless models
    (error 'configuration-error
           :message (format nil "SystemOne provider ~A needs :models." name)))
  (register-provider
   name
   :description description
   :models      models
   :protocol    ':systemone
   :endpoint    endpoint
   :factory     (lambda (configuration &key reasoning-summaries-p)
                  (declare (ignore reasoning-summaries-p))
                  (make-instance
                   'systemone-provider
                   :configuration configuration
                   :endpoint      endpoint
                   :credential-manager
                   (api-key-credential-manager-create
                    :provider-name        name
                    :pathname             (configuration-api-keys-path configuration)
                    :environment-variable api-key-environment-variable)))
   :source      source))

(-> systemone--request-object
    (string string &key (:instructions string) (:criteria list))
    hash-table)
(defun systemone--request-object (model state &key instructions criteria)
  "Return the SystemOne request body for one choice question.

The body is
{\"model\": MODEL, \"state\": STATE,
 \"questions\": {\"decision\": {\"type\": \"choice\", \"instructions\": INSTRUCTIONS,
                              \"criteria\": {LABEL: DESCRIPTION}}}}.
CRITERIA holds (LABEL DESCRIPTION) lists. The endpoint answers
{\"answers\": {\"decision\": {\"choice\": LABEL, \"probabilities\": {LABEL: NUMBER}}}}."
  (let ((question       (make-hash-table :test #'equal))
        (questions      (make-hash-table :test #'equal))
        (request        (make-hash-table :test #'equal))
        (criteria-table (make-hash-table :test #'equal)))
    (dolist (criterion criteria)
      (setf (gethash (first criterion) criteria-table) (second criterion)))
    (setf (gethash "type" question)         "choice"
          (gethash "instructions" question) instructions
          (gethash "criteria" question)     criteria-table
          (gethash "decision" questions)    question
          (gethash "model" request)         model
          (gethash "state" request)         state
          (gethash "questions" request)     questions)
    request))

(-> systemone--request-headers ((option string)) list)
(defun systemone--request-headers (api-key)
  "Return the headers for one SystemOne request, authenticating with API-KEY when set."
  (append (when (non-empty-string-p api-key)
            (list (cons "Authorization" (format nil "Bearer ~A" api-key))))
          (list (cons "content-type" "application/json")
                (cons "accept" "application/json"))))

(-> systemone--post
    (string string &key (:api-key (option string)))
    (values string (integer 0)))
(defun systemone--post (endpoint body &key api-key)
  "Send BODY to ENDPOINT with API-KEY when supplied and return the response and status."
  (multiple-value-bind (response status)
      (dexador:post endpoint
                    :content         body
                    :headers         (systemone--request-headers api-key)
                    :connect-timeout *systemone-request-timeout*
                    :read-timeout    *systemone-request-timeout*)
    (values response status)))

(-> systemone--post-with-credentials
    (systemone-provider string)
    (values string (integer 0)))
(defun systemone--post-with-credentials (provider body)
  "Post BODY to PROVIDER's endpoint, using its stored API key when one exists."
  (handler-case
      (call-with-credentials
       (provider-credential-manager provider)
       (lambda (credentials)
         (systemone--post (systemone-provider-endpoint provider) body
                          :api-key (oauth-credentials-access-token credentials))))
    (credentials-unavailable ()
      (systemone--post (systemone-provider-endpoint provider) body))))

(-> systemone--parse-answer (string) (values (option string) (option real)))
(defun systemone--parse-answer (response)
  "Return the chosen label and probability in RESPONSE."
  (handler-case
      (let* ((value         (json-decode response))
             (answers       (and value (json-get value "answers")))
             (decision      (and answers (json-get answers "decision")))
             (choice        (and decision (json-get decision "choice")))
             (probabilities (and decision (json-get decision "probabilities")))
             (probability   (and (hash-table-p probabilities)
                                 (non-empty-string-p choice)
                                 (json-get probabilities choice))))
        (unless (non-empty-string-p choice)
          (error 'provider-error
                 :message "The SystemOne endpoint returned no decision choice."))
        (values choice
                (and (realp probability)
                     (coerce probability 'double-float))))
    (provider-error (condition)
      (error condition))
    (error (condition)
      (error 'provider-error
             :message
             (format nil "The SystemOne response could not be read: ~A"
                     (single-line-excerpt (princ-to-string condition) 200))))))

(-> systemone-provider-decide
    (systemone-provider string &key (:instructions string) (:criteria list))
    (values (option string) (option real)))
(defun systemone-provider-decide (provider state &key instructions criteria)
  "Return the chosen criterion and its probability for STATE.

Signal PROVIDER-ERROR when the endpoint fails or its answer is malformed."
  (let* ((configuration (provider-configuration provider))
         (request       (systemone--request-object
                         (config :model configuration)
                         state
                         :instructions instructions
                         :criteria     criteria))
         (body          (json-encode request)))
    (multiple-value-bind (response status)
        (systemone--post-with-credentials provider body)
      (unless (eql status 200)
        (error 'provider-error
               :message (format nil "The SystemOne endpoint returned HTTP ~D." status)
               :status  status))
      (systemone--parse-answer response))))
