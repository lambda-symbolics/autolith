(in-package #:autolith)

;;;; -- Credential Commands --

(define-application-command application--builtin-logout-command
    (:name              "logout"
     :help-topic        :models
     :help-order        20
     :argument          "PROVIDER"
     :description       "remove a provider's saved API key"
     :tip               "Use (logout \"ollama-cloud\") to remove its saved API key."
     :busy-behavior     :apply
     :terminal-behavior :shared)
    (application provider)
  (let* ((name    (provider--canonical-name (string provider)))
         (client  (provider-authentication-provider (application-configuration application) name))
         (manager (provider-credential-manager client))
         (source  (and manager (credential-manager-primary-source manager))))
    (unless (typep source 'api-key-credential-source)
      (error 'configuration-error :message (format nil "~A does not use this private API-key store." name)))
    (let* ((removed-p (api-key-credential-source-forget source))
           (note      (api-key-login-note manager)))
      (application-present-document
       application
       (document-line (format nil "~A~@[ ~A~]"
                              (if removed-p
                                  (format nil "Removed the saved API key for ~A." name)
                                  (format nil "No API key was saved for ~A." name))
                              note)))
      (values ':continue removed-p))))
