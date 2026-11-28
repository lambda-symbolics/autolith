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
     :terminal-behavior :shared
     :callable          t)
    (application)
  (application-present application (lode-status-text (lode-status-entries)))
  ':continue)
