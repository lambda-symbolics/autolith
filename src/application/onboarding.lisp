(in-package #:autolith)

(define-application-command application--builtin-onboard-command
    (:name              "onboard"
     :help-topic        :display
     :help-order        1
     :argument          nil
     :description       "replay the onboarding tour"
     :tip               "Use `(onboard)` to replay the internal onboarding guide."
     :busy-behavior     :apply
     :terminal-behavior :exclusive)
    (application)
  (declare (ignore application))
  (error 'configuration-error :message "This command requires an attached client."))
