(in-package #:autolith)

;;;; -- Nous Device Authentication --

;;; Protocol details were verified against NousResearch/hermes-agent reference
;;; commit f293e7206b4ddd66042329442c6afebc19a8808d.

(defclass nous-device-authentication-client
    (device-authentication-prompt rfc8628-device-authentication-client)
  ()
  (:default-initargs
   :service-name     "Nous Research"
   :issuer           (nous-portal-url)
   :client-id        *nous-oauth-client-id*
   :device-code-path "/api/oauth/device/code"
   :token-path       "/api/oauth/token"
   :scope            *nous-oauth-scope*)
  (:documentation "The RFC 8628 device authorization client for Nous Portal."))

(defmethod rfc8628-device-authentication-validate-token-response
    ((client nous-device-authentication-client) (document hash-table))
  "Require a Nous access JWT with the inference:invoke scope."
  (declare (ignore client))
  (let ((access-token (json-get document "access_token")))
    (unless (and (non-empty-string-p access-token)
                 (jwt-payload access-token))
      (device-authentication-fail
       :stage   ':credentials
       :message "The Nous device flow did not return an access JWT."))
    (unless (nous-authentication--access-token-scope-p
             access-token
             *nous-oauth-scope*)
      (device-authentication-fail
       :stage ':credentials
       :message
       "The Nous access token lacks the inference:invoke scope.")))
  nil)

(defmethod rfc8628-device-authentication-account-id
    ((client nous-device-authentication-client) (document hash-table))
  "Return the stable subject carried by the Nous access JWT."
  (declare (ignore client))
  (let ((access-token (json-get document "access_token")))
    (and (stringp access-token)
         (jwt-subject access-token))))

(defmethod rfc8628-device-authentication-publish-credentials
    ((client nous-device-authentication-client)
     (manager nous-credential-manager)
     (credentials oauth-credentials))
  "Save Nous CREDENTIALS under the process-shared rotation lock."
  (declare (ignore client))
  (credential-manager-call-with-refresh-lock
   manager
   (lambda ()
     (credential-manager-accept-account manager credentials :allow-change t)
     (credential-source-save (credential-manager-primary-source manager) credentials))))
