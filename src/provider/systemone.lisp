(in-package #:autolith)

;;;; -- SystemOne Decision Provider --

(defclass systemone-provider (subscription-provider)
  ((endpoint :initarg :endpoint :reader systemone-provider-endpoint
             :type          non-empty-string
             :documentation "The absolute SystemOne decision endpoint."))
  (:documentation "A provider for a SystemOne decision endpoint."))

(-> register-systemone-provider
    (&key
     (:name string)
     (:models (option list))
     (:endpoint non-empty-string)
     (:api-key-environment-variable (option string))
     (:credential-provider-name (option string))
     (:source keyword))
    string)
(defun register-systemone-provider (&key name models endpoint api-key-environment-variable
                                    credential-provider-name
                                    (source (provider--current-registration-source)))
  "Register a SystemOne decision provider serving MODELS at ENDPOINT.
A local endpoint needs no API key. API-KEY-ENVIRONMENT-VARIABLE names the
environment variable that holds a hosted endpoint's key
CREDENTIAL-PROVIDER-NAME names the stored key to use."
  (register-provider name
   :models   models
   :protocol ':systemone
   :endpoint endpoint
   :factory  (lambda (configuration &key reasoning-summaries-p)
               (declare (ignore reasoning-summaries-p))
               (make-instance 'systemone-provider
                              :configuration configuration
                              :endpoint      endpoint
                              :credential-manager
                              (api-key-credential-manager-create
                               :provider-name        (or credential-provider-name name)
                               :pathname             (configuration-api-keys-path configuration)
                               :environment-variable api-key-environment-variable)))
   :source   source))

(-> systemone-provider-decide
    (model-provider string &key
                    (:instructions string)
                    (:criteria list))
    (values string (option double-float)))
(defun systemone-provider-decide (provider state &key instructions criteria)
  "Return the chosen criterion and its probability for STATE.
Signal PROVIDER-ERROR when the endpoint fails or answers malformed."
  (let* ((request  (let ((question  (make-hash-table :test #'equal))
                         (questions (make-hash-table :test #'equal))
                         (body      (make-hash-table :test #'equal))
                         (labels    (make-hash-table :test #'equal)))
                     (dolist (criterion criteria)
                       (setf (gethash (first criterion) labels) (second criterion)))
                     (setf (gethash "type" question) "choice"
                           (gethash "instructions" question) instructions
                           (gethash "criteria" question) labels
                           (gethash "decision" questions) question
                           (gethash "model" body) (config :model (provider-configuration provider))
                           (gethash "state" body) state
                           (gethash "questions" body) questions)
                     body))
         (headers  (append (let ((manager (provider-credential-manager provider)))
                             (handler-case
                                 (call-with-credentials manager
                                   (lambda (credentials)
                                     (list (cons "Authorization"
                                                 (format nil "Bearer ~A"
                                                         (oauth-credentials-access-token credentials))))))
                               (credentials-unavailable () nil)))
                           '(("content-type" . "application/json")
                             ("accept" . "application/json"))))
         (response nil)
         (status   0))
    (multiple-value-setq (response status)
      (dexador:post (systemone-provider-endpoint provider)
        :content         (json-encode request)
        :headers         headers
        :connect-timeout 60
        :read-timeout    60))
    (unless (eql status 200)
      (error 'provider-error :message (format nil "The SystemOne endpoint returned HTTP ~D." status) :status status))
    (let* ((value         (json-decode response))
           (answers       (and value (json-get value "answers")))
           (decision      (and answers (json-get answers "decision")))
           (choice        (and decision (json-get decision "choice")))
           (probabilities (and decision (json-get decision "probabilities")))
           (probability   (and (hash-table-p probabilities)
                               (non-empty-string-p choice)
                               (json-get probabilities choice))))
      (unless (non-empty-string-p choice)
        (error 'provider-error :message "The SystemOne endpoint returned no decision choice."))
      (values choice (and (realp probability) (coerce probability 'double-float))))))

(register-systemone-provider
 :name                         "openrouter-systemone"
 :endpoint                     "https://openrouter.ai/api/v1/systemone"
 :models                       '("~perplexity/pplx-decider-flash-latest")
 :credential-provider-name     "openrouter"
 :api-key-environment-variable "OPENROUTER_API_KEY"
 :source                       ':builtin)

(register-systemone-provider
 :name     "ollama-systemone"
 :endpoint "http://127.0.0.1:11434/v1/systemone"
 :models   '("d3:2b")
 :source   ':builtin)
