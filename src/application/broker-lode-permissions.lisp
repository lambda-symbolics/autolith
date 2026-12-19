(in-package #:autolith)

(-> broker-authorize-lode-permissions (lode-declaration application) (option sandbox-grant))
(defun broker-authorize-lode-permissions (declaration application)
  "Request the declared guest permissions for the current channel of APPLICATION.
Return the approved grant or NIL if DECLARATION needs no grant. Signal a denial
if the broker declines the request."
  (when (eq (lode-declaration-trust declaration) ':guest)
    (when-let ((permissions (lode-declaration-permissions declaration)))
      (let ((system  (lode-declaration-system declaration))
            (channel (conversation-identifier (application-conversation application)))
            (broker  (application-ensure-authority-broker application)))
        (or (authority-broker-request broker channel (lode-permissions-grant system permissions))
            (error 'tool-authority-denied
                   :tool-name "permission.request"
                   :message   (format nil "Sandbox permissions for lode ~S were denied." system)))))))
