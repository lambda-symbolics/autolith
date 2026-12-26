(in-package #:autolith)

;;;; -- Grok Device Authentication --

;;; Autolith implements the RFC 8628 device authorization grant against the
;;; xAI OAuth issuer, matching grok-build reference commit 47348d13.

(defclass grok-device-authentication-client
    (device-authentication-prompt rfc8628-device-authentication-client)
  ()
  (:default-initargs
   :service-name            "Grok"
   :issuer                  *grok-oauth-issuer*
   :client-id               *grok-oauth-client-id*
   :device-code-path        "/oauth2/device/code"
   :token-path              "/oauth2/token"
   :scope                   (format nil "~{~A~^ ~}" *grok-oauth-scopes*)
   :request-code-parameters (list (cons "referrer" "autolith")))
  (:documentation "The RFC 8628 device authorization client for the xAI issuer."))
