(in-package #:autolith)

;;;; -- Kimi Code Device Authentication --

(defclass kimi-code-device-authentication-client
    (device-authentication-prompt rfc8628-device-authentication-client)
  ()
  (:default-initargs
   :service-name     "Kimi Code"
   :notice           "Continue only if you started this login in Autolith."
   :client-id        *kimi-code-oauth-client-id*
   :device-code-path "/api/oauth/device_authorization"
   :token-path       "/api/oauth/token")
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
