(in-package #:autolith)

;;;; -- Lode Commands --

(define-application-command application--builtin-lodes-command
    (:name              "lodes"
     :help-topic        :runtime
     :help-order        5
     :argument          nil
     :description       "show declared lode systems and their load state"
     :tip               "shows each lode declaration joined with its registered ASDF load state."
     :busy-behavior     :inspect
      :terminal-behavior :shared)
    (application)
  (application-present application (lode-status-text (lode-status-entries)))
  ':continue)

(define-application-command application--builtin-lode-info-command
    (:name              "lode.info"
     :help-topic        :runtime
     :help-order        6
     :argument          "[:SYSTEM NAME]"
     :description       "show the commands and skills of one active lode"
     :tip               "Use `(lode.info :system \"name\")` to list one active lode."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &rest arguments)
  (let ((system (getf arguments :system)))
    (if (non-empty-string-p system)
        (let ((installation (lode-installation-for (lode-registration-source system))))
          (if installation
              (application-present
               application
               (application--markdown-body application (lode-info-document installation)))
              (application-present
               application
               (application-failure-line
                (format nil "No active lode names the system ~S." system)))))
        (application-present
         application
         (application-failure-line
          "usage: (lode.info :system \"name\"). Run (lodes) to list lode systems.")))
    ':continue))
