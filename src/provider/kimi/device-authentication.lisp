(in-package #:autolith)

;;;; -- Kimi Code Device Authentication --

(defclass kimi-code-device-authentication-client (rfc8628-device-authentication-client)
  ()
  (:documentation "The RFC 8628 device authorization client for Kimi Code."))

(defmethod device-authentication-request-code
    ((client kimi-code-device-authentication-client))
  "Request a device code from Kimi Code using its public client identifier."
  (call-with-secret-use
   (lambda ()
     (let* ((document
              (device-authentication-json-request
               :client       client
               :url          (device-authentication-issuer-url
                              client "/api/oauth/device_authorization")
               :content-type "application/x-www-form-urlencoded"
               :content      (quri:url-encode-params
                              (list (cons "client_id"
                                          (device-authentication-client-id client))))
               :stage        ':request-code))
            (device-code               (json-get document "device_code"))
            (user-code                 (json-get document "user_code"))
            (verification-uri          (json-get document "verification_uri"))
            (verification-uri-complete (json-get document "verification_uri_complete"))
            (expires-in                (json-get document "expires_in"))
            (interval                  (json-get document "interval")))
       (unless (and (non-empty-string-p device-code)
                    (non-empty-string-p user-code)
                    (or (non-empty-string-p verification-uri-complete)
                        (non-empty-string-p verification-uri))
                    (integerp expires-in)
                    (plusp expires-in))
         (device-authentication-fail
          :stage   ':request-code
          :message "The Kimi device authorization response omitted required fields."))
       (make-instance
        (rfc8628-device-authentication-authorization-class client)
        :verification-url        (or (and (non-empty-string-p verification-uri-complete)
                                         verification-uri-complete)
                                     verification-uri)
        :user-code               user-code
        :device-authorization-id device-code
        :poll-interval           (device-authentication-poll-interval (or interval 5))
        :issued-at               (funcall (device-authentication-client-clock-function client))
        :expires-in              expires-in)))))

(defmethod rfc8628-device-authentication-account-id
    ((client kimi-code-device-authentication-client) (document hash-table))
  "Return the access token subject, or a stable account for opaque Kimi tokens."
  (declare (ignore client))
  (let ((access-token (json-get document "access_token")))
    (or (and (stringp access-token) (jwt-subject access-token))
        "kimi-code")))

(defmethod rfc8628-device-authentication-publish-credentials
    ((client kimi-code-device-authentication-client)
     (manager kimi-code-credential-manager)
     (credentials oauth-credentials))
  "Save CREDENTIALS for MANAGER's region before publishing it as the default."
  (declare (ignore client))
  (multiple-value-prog1 (call-next-method)
    (snapshot-write (kimi-code--manager-region-pathname manager)
                    (kimi-code-credential-manager-region manager))))

(-> kimi-code-device-authentication-client-create
    (&key
     (:oauth-host string)
     (:client-id string)
     (:request-function (option function))
     (:poll-function (option function))
     (:sleep-function function)
     (:clock-function function)
     (:browser-function function)
     (:poll-timeout integer))
    kimi-code-device-authentication-client)
(defun kimi-code-device-authentication-client-create
    (&key
       (oauth-host (kimi-code-oauth-host))
       (client-id *kimi-code-oauth-client-id*)
       request-function
       poll-function
       (sleep-function nil sleep-supplied-p)
       (clock-function nil clock-supplied-p)
       (browser-function nil browser-supplied-p)
       (poll-timeout nil timeout-supplied-p))
  "Create a Kimi Code device client with optional I/O and timing overrides."
  (apply #'make-instance 'kimi-code-device-authentication-client
         :issuer oauth-host :client-id client-id
         :device-code-path "/api/oauth/device_authorization"
         :token-path       "/api/oauth/token"
         (append (when request-function (list :request-function request-function))
                 (when poll-function (list :poll-function poll-function))
                 (when sleep-supplied-p (list :sleep-function sleep-function))
                 (when clock-supplied-p (list :clock-function clock-function))
                 (when browser-supplied-p (list :browser-function browser-function))
                 (when timeout-supplied-p (list :poll-timeout poll-timeout)))))

(defmethod device-authentication-display-code
    ((client kimi-code-device-authentication-client)
     (authorization device-authorization)
     (stream stream))
  "Display the Kimi verification URL and one-time code."
  (declare (ignore client))
  (format stream
          "~&Sign in with Kimi Code:~%  Open: ~A~%  Code: ~A~%~%Continue only if you started this login in Autolith.~%"
          (device-authorization-verification-url authorization)
          (device-authorization-user-code authorization))
  (finish-output stream)
  nil)
