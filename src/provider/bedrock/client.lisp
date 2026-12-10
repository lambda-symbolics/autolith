(in-package #:autolith)

;;;; -- Amazon Bedrock Provider --

(defparameter *bedrock-messages-path* "/anthropic/v1/messages"
  "The path of the Messages API on a bedrock-mantle endpoint.")

(defparameter *bedrock-invoke-version* "bedrock-2023-05-31"
  "The Messages version that the body of an InvokeModel request names.")

(defparameter *bedrock-exception-codes*
  '(("throttlingException" . "rate_limit_error")
    ("serviceUnavailableException" . "service_unavailable_error")
    ("internalServerException" . "internal_server_error")
    ("modelStreamErrorException" . "server_error"))
  "An alist from the stream exceptions that Amazon Bedrock asks to retry to retryable Messages error codes.")

(defclass bedrock-provider (anthropic-api-key-provider)
  ()
  (:documentation "Claude on Amazon Bedrock, with local AWS credentials."))

(defclass bedrock-mantle-provider (bedrock-provider)
  ()
  (:documentation "A client of the Messages API on the bedrock-mantle endpoint."))

(defclass bedrock-runtime-provider (bedrock-provider)
  ()
  (:documentation "A client of InvokeModelWithResponseStream on the bedrock-runtime endpoint."))

(defgeneric bedrock-authentication-headers
    (credentials &key region service host path headers body)
  (:documentation
   "Return the headers that authenticate one POST request with CREDENTIALS.
The request posts the octets BODY with HEADERS to PATH on HOST, for SERVICE in
REGION."))

(defmethod bedrock-authentication-headers
    ((credentials oauth-credentials) &key region service host path headers body)
  "Send the Amazon Bedrock API key of CREDENTIALS as a bearer token."
  (declare (ignore region service host path headers body))
  (list (cons "Authorization"
              (concatenate 'string "Bearer " (oauth-credentials-access-token credentials)))))

(defmethod bedrock-authentication-headers
    ((credentials bedrock-signing-credentials) &key region service host path headers body)
  "Sign the content type, the host and BODY with the access key of CREDENTIALS."
  (aws-signature-headers
   :access-key-id     (oauth-credentials-account-id credentials)
   :secret-access-key (oauth-credentials-access-token credentials)
   :session-token     (bedrock-signing-credentials-session-token credentials)
   :region            region
   :service           service
   :host              host
   :path              path
   :headers           (list (assoc "Content-Type" headers :test #'string=))
   :body              body
   :time              (get-universal-time)))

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
    ((provider bedrock-mantle-provider) (request hash-table) &key credentials)
  "Post REQUEST to the Messages endpoint of the configured region, authenticated by CREDENTIALS."
  (let* ((region  (bedrock--region (provider-configuration provider)))
         (host    (format nil "bedrock-mantle.~A.api.aws" region))
         (headers (anthropic--protocol-headers request))
         (body    (json-encode-utf8 request)))
    (provider-post-event-stream
     (format nil "https://~A~A" host *bedrock-messages-path*)
     body
     :headers (append headers
                      (bedrock-authentication-headers
                       credentials
                       :region  region
                       :service "bedrock-mantle"
                       :host    host
                       :path    *bedrock-messages-path*
                       :headers headers
                       :body    body)))))

(defmethod provider-post-messages-request
    ((provider bedrock-runtime-provider) (request hash-table) &key credentials)
  "Invoke the model of REQUEST in the configured region, authenticated by CREDENTIALS.
Return the response event stream as the character stream of a Messages SSE
response, with the status and the headers of the response."
  (let* ((region  (bedrock--region (provider-configuration provider)))
         (host    (format nil "bedrock-runtime.~A.amazonaws.com" region))
         (path    (bedrock--invoke-path (json-get request "model")))
         (headers (list (cons "Content-Type" "application/json")
                        (cons "User-Agent" (provider-user-agent))))
         (body    (json-encode-utf8 (bedrock--invoke-body request))))
    (multiple-value-bind (stream status response-headers)
        (bedrock--post-event-stream
         (format nil "https://~A~A" host path)
         body
         :headers (append headers
                          (bedrock-authentication-headers
                           credentials
                           :region  region
                           :service "bedrock"
                           :host    host
                           :path    path
                           :headers headers
                           :body    body)))
      (values (make-instance 'event-stream-text-stream
                             :source     stream
                             :translator #'bedrock--message-text)
              status
              response-headers))))

(defmethod provider-with-configuration
    ((provider bedrock-provider) (configuration configuration))
  "Copy PROVIDER for CONFIGURATION as the client of the endpoint that serves its model."
  (bedrock--provider-make configuration
                          (provider-credential-manager provider)
                          (provider-session-id provider)
                          :registration (model-provider-registration provider)))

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
  (bedrock--provider-make configuration
                          (make-instance 'bedrock-credential-manager)
                          (make-identifier)))

(-> bedrock--provider-make
    (configuration credential-manager non-empty-string
     &key (:registration (option provider-registration)))
    bedrock-provider)
(defun bedrock--provider-make (configuration manager session-id &key registration)
  "Create the client of the endpoint that serves the model of CONFIGURATION.
Signal CONFIGURATION-ERROR when CONFIGURATION names no usable region. The
model need not be one that Amazon Bedrock serves."
  (bedrock--region configuration)
  (make-instance (if (bedrock--mantle-model-p (config :model configuration))
                     'bedrock-mantle-provider
                     'bedrock-runtime-provider)
                 :configuration      configuration
                 :registration       registration
                 :credential-manager manager
                 :session-id         session-id))

(-> bedrock--mantle-model-p (string) boolean)
(defun bedrock--mantle-model-p (model)
  "Return T when MODEL is a bare model identifier, which the bedrock-mantle endpoint serves.
An inference profile identifier puts a geography before the publisher, and the
bedrock-runtime endpoint serves it."
  (if (uiop:string-prefix-p "anthropic." model) t nil))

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

(-> bedrock--invoke-path (t) string)
(defun bedrock--invoke-path (model)
  "Return the path that invokes MODEL with a response stream.
Signal CONFIGURATION-ERROR unless MODEL is one path segment of letters, digits,
hyphens, periods and underscores, which needs no percent-encoding."
  (unless (and (non-empty-string-p model)
               (every (lambda (character)
                        (find character "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-._"))
                      model)
               (notevery (lambda (character) (char= character #\.)) model))
    (error 'configuration-error
           :message (format nil "The bedrock-runtime endpoint cannot take the model identifier ~S. Use an inference profile identifier of letters, digits, hyphens, periods and underscores."
                            model)))
  (format nil "/model/~A/invoke-with-response-stream" model))

(-> bedrock--invoke-body (json-object) json-object)
(defun bedrock--invoke-body (request)
  "Return the InvokeModel body of the Messages REQUEST, which is left unchanged.
The body names the Messages version and the betas, and leaves out the model
and the stream flag that the path carries."
  (let ((body  (json-object-copy request))
        (betas (anthropic--request-betas request)))
    (remhash "model" body)
    (remhash "stream" body)
    (setf (gethash "anthropic_version" body) *bedrock-invoke-version*)
    (when betas
      (setf (gethash "anthropic_beta" body) (coerce betas 'vector)))
    body))

(-> bedrock--post-event-stream (string vector &key (:headers list)) *)
(defun bedrock--post-event-stream (url body &key headers)
  "POST the octets BODY to URL and return the binary response stream, the status and the headers.
The response must begin within 300 seconds."
  (provider-call-with-response-deadline
   300
   (lambda ()
     (dexador:post url
                   :headers             headers
                   :content             body
                   :want-stream         t
                   :force-binary        t
                   :keep-alive          nil
                   :use-connection-pool nil
                   :connect-timeout     30
                   :read-timeout        300))))

(-> bedrock--message-text (event-stream-message) (option string))
(defun bedrock--message-text (message)
  "Return the Messages SSE text of one response stream MESSAGE, or NIL when MESSAGE carries no event.
A chunk gives the event that it encodes. An exception or an error gives an
error event, with a retryable code where Amazon Bedrock asks for a retry."
  (labels ((header (name)
             "Return the value of the header NAME."
             (event-stream-message-header message name))

           (payload ()
             "Return the decoded JSON payload."
             (json-decode (utf8-octets-to-string (event-stream-message-payload message))))

           (event (text)
             "Return TEXT as the data of one SSE event."
             (format nil "~{data: ~A~%~}~%" (uiop:split-string text :separator '(#\Newline))))

           (failure (type detail)
             "Return the error event of an exception of TYPE that is described by DETAIL."
             (event
              (json-encode
               (json-object
                "type" "error"
                "error" (json-object
                         "type" (or (rest (assoc type *bedrock-exception-codes* :test #'equal))
                                    type
                                    "exception")
                         "message" (format nil "~@[~A~]~@[: ~A~]" type detail)))))))
    (let ((type (header ":message-type")))
      (cond
        ((equal type "exception")
         (failure (header ":exception-type")
                  (let ((payload (payload)))
                    (or (json-get payload "message") (json-get payload "Message")))))
        ((equal type "error")
         (failure (header ":error-code") (header ":error-message")))
        ((equal (header ":event-type") "chunk")
         (event (utf8-octets-to-string
                 (base64-string-to-usb8-array (json-get (payload) "bytes")))))
        (t
         nil)))))
