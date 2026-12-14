(in-package #:autolith)

;;;; -- Kimi Code Regions and Endpoints --

;;; Protocol details follow MoonshotAI/kimi-code commit eebb92b.

(defparameter *kimi-code-oauth-client-id* "17e5f671-d194-4dfb-9706-5516cb48c098"
  "The public OAuth client identifier of the Kimi Code CLI.")

(-> kimi-code--region-pathname (pathname) pathname)
(defun kimi-code--region-pathname (directory)
  "Return the pathname of Kimi Code's remembered region file in DIRECTORY."
  (merge-pathnames "kimi-code-region.sexp" directory))

(-> kimi-code--region-name ((option string)) (option (member :global :mainland-cn)))
(defun kimi-code--region-name (text)
  "Return the region named by TEXT, or NIL when it names none."
  (cond ((and text (string-equal text "mainland-cn"))
         ':mainland-cn)
        ((and text (string-equal text "global"))
         ':global)
        (t
         nil)))

(-> kimi-code-region (&optional (option configuration)) (member :global :mainland-cn))
(defun kimi-code-region (&optional configuration)
  "Return the explicit or last saved Kimi Code region preference, defaulting to global."
  (or (kimi-code--region-name (uiop:getenv "KIMI_CODE_REGION"))
      (handler-case
          (multiple-value-bind (region complete-p)
              (snapshot-read
               (kimi-code--region-pathname
                (if configuration
                    (config :state-root configuration)
                    (config :state-root)))
               :maximum-octets 64)
            (and complete-p (typep region '(member :global :mainland-cn)) region))
        ((or store-error configuration-missing) ()
          nil))
      ':global))

(-> kimi-code--oauth-host-for-region ((member :global :mainland-cn)) string)
(defun kimi-code--oauth-host-for-region (region)
  "Return the OAuth issuer for REGION."
  (if (eq region ':mainland-cn) "https://auth.kimi.com" "https://auth.kimi.ai"))

(-> kimi-code--base-url-for-region ((member :global :mainland-cn)) string)
(defun kimi-code--base-url-for-region (region)
  "Return the Kimi Code API base URL for REGION."
  (if (eq region ':mainland-cn)
      "https://api.kimi.com/coding/v1"
      "https://api.kimi.ai/coding/v1"))

(-> kimi-code-oauth-host (&optional (option configuration)) string)
(defun kimi-code-oauth-host (&optional configuration)
  "Return the OAuth issuer of the configured Kimi Code region."
  (kimi-code--oauth-host-for-region (kimi-code-region configuration)))

(-> kimi-code--messages-endpoint-for-region ((member :global :mainland-cn)) string)
(defun kimi-code--messages-endpoint-for-region (region)
  "Return the Kimi Code Messages endpoint for REGION."
  (concatenate 'string (kimi-code--base-url-for-region region) "/messages"))

(-> kimi-code-messages-endpoint (&optional (option configuration)) string)
(defun kimi-code-messages-endpoint (&optional configuration)
  "Return the regional Kimi Code Messages endpoint."
  (kimi-code--messages-endpoint-for-region (kimi-code-region configuration)))

(-> kimi-code--models-endpoint-for-region ((member :global :mainland-cn)) string)
(defun kimi-code--models-endpoint-for-region (region)
  "Return the Kimi Code model discovery endpoint for REGION."
  (concatenate 'string (kimi-code--base-url-for-region region) "/models"))

(-> kimi-code-models-endpoint (&optional (option configuration)) string)
(defun kimi-code-models-endpoint (&optional configuration)
  "Return the regional Kimi Code model discovery endpoint."
  (kimi-code--models-endpoint-for-region (kimi-code-region configuration)))


;;;; -- Kimi Code Credential Management --

(defclass kimi-code-credential-manager (oauth-credential-manager)
  ((region
    :initarg       :region
    :initform      ':global
    :reader        kimi-code-credential-manager-region
    :type          (member :global :mainland-cn)
    :documentation "The region that issued this manager's credentials."))
  (:documentation "The OAuth credential manager for the Kimi Code subscription."))

(-> kimi-code--manager-region-pathname (kimi-code-credential-manager) pathname)
(defun kimi-code--manager-region-pathname (manager)
  "Return the pathname of the region preference beside MANAGER's credential file."
  (kimi-code--region-pathname
   (uiop:pathname-directory-pathname
    (credential-source-pathname (credential-manager-primary-source manager)))))

(defmethod credential-manager-provider-label ((manager kimi-code-credential-manager))
  "Name the Kimi Code account service in user-visible failures."
  (declare (ignore manager))
  "Kimi Code")

(defmethod credential-manager-login-hint ((manager kimi-code-credential-manager))
  "Return the Kimi Code login command."
  (declare (ignore manager))
  "run autolith auth kimi-code")

(defmethod credential-manager-token-endpoint ((manager kimi-code-credential-manager))
  "Return the regional Kimi Code OAuth token endpoint."
  (concatenate 'string
               (kimi-code--oauth-host-for-region
                (kimi-code-credential-manager-region manager))
               "/api/oauth/token"))

(defmethod credential-manager-client-id ((manager kimi-code-credential-manager))
  "Return the Kimi Code CLI OAuth client identifier."
  (declare (ignore manager))
  *kimi-code-oauth-client-id*)

(defmethod credential-manager-refreshed-account-ids
    ((manager kimi-code-credential-manager) document)
  "Keep the stored account because Kimi refresh responses have no account claim."
  (declare (ignore manager document))
  nil)

(-> kimi-code-credential-manager-create
    (configuration &key (:region (member :global :mainland-cn)))
    kimi-code-credential-manager)
(defun kimi-code-credential-manager-create
    (configuration &key (region (kimi-code-region configuration)))
  "Create the Kimi Code credential manager for CONFIGURATION and REGION."
  (make-instance
   'kimi-code-credential-manager
   :region region
   :primary-source
   (make-instance 'autolith-credential-source
                  :pathname (configuration-kimi-code-auth-path configuration region))))
