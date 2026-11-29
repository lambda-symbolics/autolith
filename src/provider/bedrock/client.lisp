(in-package #:autolith)

;;;; -- Amazon Bedrock Provider --

(defparameter *bedrock-messages-path* "/anthropic/v1/messages"
  "The path of the Messages API on a bedrock-mantle endpoint.")

(defclass bedrock-provider (anthropic-api-key-provider)
  ()
  (:documentation
   "Claude through the Messages API of Amazon Bedrock, with local AWS credentials."))

(defgeneric bedrock-request-headers (credentials request &key region body)
  (:documentation
   "Return the headers that authenticate REQUEST, whose encoded octets are BODY, in REGION with CREDENTIALS."))

(defmethod bedrock-request-headers
    ((credentials oauth-credentials) (request hash-table) &key region body)
  "Send the Amazon Bedrock API key of CREDENTIALS in place of a signature."
  (declare (ignore region body))
  (anthropic--request-headers credentials request))

(defmethod bedrock-request-headers
    ((credentials bedrock-signing-credentials) (request hash-table) &key region body)
  "Sign the content type, the host and the body with the access key of CREDENTIALS."
  (let ((headers (anthropic--protocol-headers request)))
    (append headers
            (aws-signature-headers
             :access-key-id     (oauth-credentials-account-id credentials)
             :secret-access-key (oauth-credentials-access-token credentials)
             :session-token     (bedrock-signing-credentials-session-token credentials)
             :region            region
             :service           "bedrock-mantle"
             :host              (bedrock--host region)
             :path              *bedrock-messages-path*
             :headers           (list (assoc "Content-Type" headers :test #'string=))
             :body              body
             :time              (get-universal-time)))))

(defmethod provider-account-label ((provider bedrock-provider))
  "Return the name of the Amazon Bedrock account service."
  (declare (ignore provider))
  "Amazon Bedrock")

(defmethod provider-call-with-request-adapter
    ((provider bedrock-provider) (credentials bedrock-signing-credentials) (function function)
     &key conversation)
  "Call FUNCTION with PROVIDER and the session token of CREDENTIALS as an additional secret."
  (declare (ignore conversation))
  (funcall function provider
           (when-let ((token (bedrock-signing-credentials-session-token credentials)))
             (list token))))

(defmethod provider-post-messages-request
    ((provider bedrock-provider) (request hash-table) &key credentials)
  "Post REQUEST to the Messages endpoint of the configured region, authenticated by CREDENTIALS."
  (let ((region (bedrock--region (provider-configuration provider)))
        (body   (json-encode-utf8 request)))
    (provider-post-event-stream
     (format nil "https://~A~A" (bedrock--host region) *bedrock-messages-path*)
     body
     :headers (bedrock-request-headers credentials request :region region :body body))))

(defmethod provider-authenticate ((provider bedrock-provider) &key stream open-browser-p)
  "Find the local AWS credentials of PROVIDER without copying them into the state of Autolith."
  (declare (ignore stream open-browser-p))
  (with-credentials (credentials (provider-credential-manager provider))
    (declare (ignore credentials))
    "Amazon Bedrock credentials were found. The first request checks them."))

(-> bedrock-provider-create
    (configuration &key (:reasoning-summaries-p boolean)) bedrock-provider)
(defun bedrock-provider-create (configuration &key reasoning-summaries-p)
  "Create the registered Amazon Bedrock provider for CONFIGURATION, which must name an AWS region."
  (declare (ignore reasoning-summaries-p))
  (bedrock--region configuration)
  (make-instance 'bedrock-provider
                 :configuration      configuration
                 :credential-manager (make-instance 'bedrock-credential-manager)
                 :session-id         (make-identifier)))

(-> bedrock--region (configuration) string)
(defun bedrock--region (configuration)
  "Return the AWS region of CONFIGURATION, or signal CONFIGURATION-ERROR when it is missing or malformed."
  (let ((region (config :bedrock-region configuration)))
    (unless (and (non-empty-string-p region)
                 (every (lambda (character)
                          (find character "abcdefghijklmnopqrstuvwxyz0123456789-"))
                        region))
      (error 'configuration-error
             :message "Set AWS_REGION or :bedrock-region to the AWS region of Amazon Bedrock."))
    region))

(-> bedrock--host (string) string)
(defun bedrock--host (region)
  "Return the host of the bedrock-mantle endpoint in REGION."
  (format nil "bedrock-mantle.~A.api.aws" region))
