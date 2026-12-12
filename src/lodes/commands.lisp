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

(define-application-command application--builtin-lode-reload-command
    (:name              "lode.reload"
     :help-topic        :runtime
     :help-order        7
     :argument          "[:SYSTEM NAME]"
     :description       "reload one active lode and apply its change set"
     :tip               "Use `(lode.reload :system \"name\")` to reload one active lode."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &rest arguments)
  (let ((system (getf arguments :system)))
    (if (non-empty-string-p system)
        (handler-case
            (progn
              (lode-reload system
                           :registry      (application-tool-registry application)
                           :configuration (application-configuration application))
              (application-present
               application
               (application--markdown-body application
                                          (format nil "Reloaded ~A." system))))
          (lode-change-error (condition)
            (application-present
             application
             (application-failure-line (autolith-error-message condition)))))
        (application-present
         application
         (application-failure-line
          "usage: (lode.reload :system \"name\")."))))
  ':continue)

(define-application-command application--builtin-lode-define-command
    (:name              "lode.define"
     :help-topic        :runtime
     :help-order        8
     :argument          "[:SYSTEM NAME] [:PACKAGE NAME] [:FORM FORM]"
     :description       "apply one change to an active lode"
     :tip               "Use `(lode.define :system \"name\" :package \"package\" :form \"(defun ...)\")`."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &rest arguments)
  (let ((system  (getf arguments :system))
        (package (getf arguments :package))
        (form    (getf arguments :form)))
    (if (and (non-empty-string-p system)
             (non-empty-string-p package)
             (non-empty-string-p form))
        (handler-case
            (let ((configuration (application-configuration application)))
              (lode-change-stage configuration system form package
                                 :registry (application-tool-registry application))
              (application-present
               application
               (application--markdown-body
                application
                (format nil "Applied one change to ~A. Pending changes: ~D."
                        system
                        (length (lode-change-pending configuration
                                                     (string-downcase (string system))))))))
          (lode-change-error (condition)
            (application-present
             application
             (application-failure-line (autolith-error-message condition)))))
        (application-present
         application
         (application-failure-line
          "usage: (lode.define :system \"name\" :package \"package\" :form \"(defun ...)\")."))))
  ':continue)

(define-application-command application--builtin-lode-diff-command
    (:name              "lode.diff"
     :help-topic        :runtime
     :help-order        9
     :argument          "[:SYSTEM NAME]"
     :description       "show the selected change set and the pending changes of one lode"
     :tip               "Use `(lode.diff :system \"name\")` to list the changes of one lode."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &rest arguments)
  (let ((system (getf arguments :system)))
    (if (non-empty-string-p system)
        (application-present
         application
         (application--markdown-body
          application
          (lode-change-report (application-configuration application) system)))
        (application-present
         application
         (application-failure-line
          "usage: (lode.diff :system \"name\")."))))
  ':continue)

(define-application-command application--builtin-lode-discard-command
    (:name              "lode.discard"
     :help-topic        :runtime
     :help-order        10
     :argument          "[:SYSTEM NAME]"
     :description       "discard the newest pending change of one lode"
     :tip               "Use `(lode.discard :system \"name\")` to discard the newest pending change."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &rest arguments)
  (let ((system (getf arguments :system)))
    (if (non-empty-string-p system)
        (handler-case
            (let ((removed (lode-change-discard (application-configuration application)
                                                system
                                                :registry (application-tool-registry application))))
              (application-present
               application
               (application--markdown-body
                application
                (format nil "Discarded the pending change ~A." (getf removed ':id)))))
          (lode-change-error (condition)
            (application-present
             application
             (application-failure-line (autolith-error-message condition)))))
        (application-present
         application
         (application-failure-line
          "usage: (lode.discard :system \"name\")."))))
  ':continue)

(define-application-command application--builtin-lode-commit-command
    (:name              "lode.commit"
     :help-topic        :runtime
     :help-order        11
     :argument          "[:SYSTEM NAME] [:TITLE TITLE]"
     :description       "commit the pending changes of one lode"
     :tip               "Use `(lode.commit :system \"name\" :title \"change\")` to commit the pending changes."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &rest arguments)
  (let ((system (getf arguments :system)))
    (if (non-empty-string-p system)
        (handler-case
            (let ((identifier (lode-change-commit (application-configuration application)
                                                  system
                                                  :title (getf arguments :title))))
              (application-present
               application
               (application--markdown-body
                application
                (format nil "Committed the changes of ~A as ~A." system identifier))))
          (lode-change-error (condition)
            (application-present
             application
             (application-failure-line (autolith-error-message condition)))))
        (application-present
         application
         (application-failure-line
          "usage: (lode.commit :system \"name\" :title \"title\")."))))
  ':continue)

(define-application-command application--builtin-lode-rollback-command
    (:name              "lode.rollback"
     :help-topic        :runtime
     :help-order        12
     :argument          "[:SYSTEM NAME]"
     :description       "select the parent change set of one lode"
     :tip               "Use `(lode.rollback :system \"name\")` to select the parent change set."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &rest arguments)
  (let ((system (getf arguments :system)))
    (if (non-empty-string-p system)
        (handler-case
            (let ((parent (lode-change-rollback (application-configuration application)
                                                system
                                                :registry (application-tool-registry application))))
              (application-present
               application
               (application--markdown-body
                application
                (format nil "Rolled ~A back to ~:[the pristine source~;change set ~A~]."
                        system parent parent))))
          (lode-change-error (condition)
            (application-present
             application
             (application-failure-line (autolith-error-message condition)))))
        (application-present
         application
         (application-failure-line
          "usage: (lode.rollback :system \"name\")."))))
  ':continue)
