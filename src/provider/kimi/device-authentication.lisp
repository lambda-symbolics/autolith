(in-package #:autolith)

;;;; -- Kimi Code Device Authentication --

(defclass kimi-code-device-authentication-client (rfc8628-device-authentication-client)
  ()
  (:documentation "The RFC 8628 device authorization client for Kimi Code."))

(defmethod rfc8628-device-authentication-account-id
    ((client kimi-code-device-authentication-client) (document hash-table))
  "Return the token subject or a fixed account identifier for opaque Kimi Code tokens."
  (or (call-next-method) "kimi-code"))

(defmethod rfc8628-device-authentication-publish-credentials
    ((client kimi-code-device-authentication-client)
     (manager kimi-code-credential-manager)
     (credentials oauth-credentials))
  "Save CREDENTIALS and record the region of MANAGER as the default."
  (declare (ignore client))
  (credential-manager-call-with-refresh-lock
   manager
   (lambda ()
     (credential-source-save (credential-manager-primary-source manager) credentials)
     (credential-manager-accept-account manager credentials :allow-change t)
     (snapshot-write (kimi-code--manager-region-pathname manager)
                     (kimi-code-credential-manager-region manager))
     credentials)))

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
