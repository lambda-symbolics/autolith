(in-package #:autolith)

;;;; -- Kimi Code Provider --

(defclass kimi-code-provider
    (anthropic-product-provider-mixin session-preserving-provider-mixin
     subscription-provider cl-llm-provider-api:kimi-code-messages-provider)
  ()
  (:documentation "An Autolith account adapter for the Kimi Code Messages client."))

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
  "Return a device client for the credential region of PROVIDER."
  (make-instance 'kimi-code-device-authentication-client
                 :issuer (kimi-code--oauth-host-for-region
                          (kimi-code-credential-manager-region (provider-credential-manager provider)))))

(defmethod provider-authenticate ((provider kimi-code-provider) &key stream open-browser-p)
  "Authenticate PROVIDER through the Kimi Code device flow."
  (device-authentication-login
   (provider-device-authentication-client provider)
   (provider-credential-manager provider)
   :stream         (or stream *standard-output*)
   :open-browser-p open-browser-p)
  "Kimi Code authentication was saved by Autolith.")


;;;; -- Model Discovery --

(-> kimi-code--fetch-models (configuration) list)
(defun kimi-code--fetch-models (configuration)
  "Discover Kimi Code models with the region and credentials of CONFIGURATION."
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
                   (cl-llm-provider-api:kimi-code-models-endpoint
                    (kimi-code-credential-manager-region manager))
                   :headers         (cl-llm-provider-api:kimi-code-models-headers
                                     credentials :user-agent (provider-user-agent))
                   :max-redirects   0
                   :force-string    t
                   :connect-timeout 10
                   :read-timeout    30)))
             (sb-sys:deadline-timeout ()
               (error 'configuration-error
                      :message "The Kimi Code models endpoint could not be reached."))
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
                            :message "The Kimi Code models endpoint could not be reached."))))
             (error ()
               (error 'configuration-error
                      :message "The Kimi Code models endpoint could not be reached.")))
         (declare (ignore response-headers))
         (unless (and (integerp status) (<= 200 status 299))
           (if (integerp status)
               (openai-compatible--signal-model-discovery-status "Kimi Code" manager status)
               (error 'configuration-error
                      :message "The Kimi Code models endpoint returned no HTTP status.")))
         (handler-case
             (cl-llm-provider-api:kimi-code-decode-models body)
           (cl-llm-provider-api:provider-model-list-error ()
             (error 'configuration-error
                    :message "The Kimi Code models endpoint returned an invalid catalog."))))))))


;;;; -- Messages Transport --

(defmethod provider-open-response-stream
    ((provider kimi-code-provider) (request hash-table) &key credentials conversation)
  "Open a Kimi Code Messages stream with the account region of PROVIDER."
  (declare (type oauth-credentials credentials)
           (ignore conversation))
  (handler-case
      (multiple-value-bind (stream status headers)
          (provider-post-event-stream
           (cl-llm-provider-api:kimi-code-messages-endpoint
            (kimi-code-credential-manager-region (provider-credential-manager provider)))
           (json-encode-utf8 request)
           :max-redirects 0
           :headers       (cl-llm-provider-api:kimi-code-messages-headers
                           credentials request :user-agent (provider-user-agent)))
        (when (and (integerp status) (<= 300 status 399))
          (when (streamp stream)
            (handler-case (close stream)
              (error ()
                nil)))
          (error 'provider-error
                 :message (format nil "Kimi Code returned HTTP ~A." status)
                 :status  status))
        (values stream status headers))
    (http-request-failed (condition)
      (provider-signal-transport-failure provider condition))))
