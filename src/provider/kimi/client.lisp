(in-package #:autolith)

;;;; -- Kimi Code Provider --

(defclass kimi-code-provider (anthropic-api-key-provider)
  ()
  (:documentation "A Kimi Code subscription client on the Anthropic Messages wire."))

(defmethod provider-account-label ((provider kimi-code-provider))
  "Return the Kimi service name for user-visible errors."
  (declare (ignore provider))
  "Kimi Code")

(defmethod provider-family ((provider kimi-code-provider))
  "Return the Kimi Code conversation family."
  (declare (ignore provider))
  ':kimi-code)

(-> kimi-code-provider-create (configuration) kimi-code-provider)
(defun kimi-code-provider-create (configuration)
  "Create the Kimi Code provider for CONFIGURATION."
  (make-instance 'kimi-code-provider
                 :configuration      configuration
                 :credential-manager (kimi-code-credential-manager-create configuration)
                 :session-id         (make-identifier)))

(defmethod provider-family-create
    ((family (eql ':kimi-code)) (configuration configuration) &key reasoning-summaries-p)
  "Create the Kimi Code subscription provider."
  (declare (ignore family reasoning-summaries-p))
  (kimi-code-provider-create configuration))

(defmethod provider-device-authentication-client ((provider kimi-code-provider))
  "Return a device client for PROVIDER's credential region."
  (kimi-code-device-authentication-client-create
   :oauth-host
   (kimi-code--oauth-host-for-region
    (kimi-code-credential-manager-region (provider-credential-manager provider)))))

(defmethod provider-authenticate ((provider kimi-code-provider) &key stream open-browser-p)
  "Authenticate PROVIDER through Kimi Code's device flow."
  (device-authentication-login
   (provider-device-authentication-client provider)
   (provider-credential-manager provider)
   :stream         (or stream *standard-output*)
   :open-browser-p open-browser-p)
  "Kimi Code authentication was saved by Autolith.")

(defparameter *kimi-code-efforts* '("low" "high" "max")
  "The reasoning efforts Kimi Code accepts in output_config.")

(defparameter *kimi-code-effortless-models* '("kimi-for-coding-highspeed")
  "Kimi Code models that think without accepting an output_config effort.")

(defmethod provider-request-object :around
    ((provider kimi-code-provider) (conversation conversation)
     (tool-namespaces vector) &key goal-context compaction-p)
  "Enable Kimi thinking and send the configured effort where the model accepts it."
  (declare (ignore goal-context compaction-p))
  (multiple-value-bind (request delivery)
      (call-next-method)
    (let* ((configuration (provider-configuration provider))
           (effort        (configuration-wire-effort configuration))
           (model         (config :model configuration)))
      (setf (gethash "thinking" request) (json-object "type" "enabled"))
      (when (and (member effort *kimi-code-efforts* :test #'string=)
                 (not (member model *kimi-code-effortless-models* :test #'string=)))
        (setf (gethash "output_config" request) (json-object "effort" effort))))
    (values request delivery)))


;;;; -- Model Discovery --

(-> kimi-code--decode-models (string) list)
(defun kimi-code--decode-models (body)
  "Decode Kimi model identifiers, context windows, and supported thinking efforts."
  (let* ((document
           (handler-case (json-decode body)
             (error ()
               (error 'configuration-error
                      :message "The Kimi Code models endpoint returned invalid JSON."))))
         (data (and (json-object-p document) (json-get document "data"))))
    (unless (vectorp data)
      (error 'configuration-error
             :message "The Kimi Code models endpoint returned no model list."))
    (loop for item across data
          for object-p = (json-object-p item)
          for id = (and object-p (json-get item "id"))
          for limit = (and object-p (json-get item "limit"))
          for context = (and (json-object-p limit) (json-get limit "context"))
          for efforts = (and object-p (json-get item "think_efforts"))
          for valid-efforts = (and (json-object-p efforts)
                                   (json-get efforts "valid_efforts"))
          when (and (non-empty-string-p id) (integerp context) (plusp context))
            collect (append (list :name id :context-window context)
                            (when (vectorp valid-efforts)
                              (list :reasoning-efforts (coerce valid-efforts 'list)))))))

(-> kimi-code--fetch-models (configuration) list)
(defun kimi-code--fetch-models (configuration)
  "Discover the subscription's Kimi Code models with their context and efforts."
  (let ((manager (kimi-code-credential-manager-create configuration)))
    (call-with-credentials
     manager
     (lambda (credentials)
       (multiple-value-bind (body status response-headers)
           (handler-case
               (provider-call-with-response-deadline
                30
                (lambda ()
                  (dexador:get
                   (kimi-code--models-endpoint-for-region
                    (kimi-code-credential-manager-region manager))
                   :headers         (openai-compatible--authenticated-headers
                                     credentials :accept "application/json")
                   :force-string    t
                   :connect-timeout 10
                   :read-timeout    30)))
             (sb-sys:deadline-timeout ()
               (error 'configuration-error
                      :message "The Kimi Code model discovery endpoint could not be reached."))
             (dexador.error:http-request-unauthorized (condition)
               (provider--error-body-text (response-body condition))
               (openai-compatible--signal-model-discovery-status
                "Kimi Code" manager 401))
             (http-request-failed (condition)
               (provider--error-body-text (response-body condition))
               (let ((status (response-status condition)))
                 (if (integerp status)
                     (openai-compatible--signal-model-discovery-status
                      "Kimi Code" manager status)
                     (error 'configuration-error
                            :message "The Kimi Code model discovery endpoint could not be reached."))))
             (error ()
               (error 'configuration-error
                      :message "The Kimi Code model discovery endpoint could not be reached.")))
         (declare (ignore status response-headers))
         (kimi-code--decode-models body))))))


;;;; -- Messages Transport --

(defmethod provider-open-response-stream
    ((provider kimi-code-provider) (request hash-table) &key credentials conversation)
  "Open one streaming Kimi Code Messages request."
  (declare (type oauth-credentials credentials)
           (ignore conversation))
  (handler-case
      (provider-post-event-stream
       (kimi-code--messages-endpoint-for-region
        (kimi-code-credential-manager-region (provider-credential-manager provider)))
       (json-encode-utf8 request)
       :headers (anthropic--request-headers credentials request))
    (http-request-failed (condition)
      (provider-signal-transport-failure provider condition))))
