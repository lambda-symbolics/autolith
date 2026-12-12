(in-package #:autolith)

;;;; -- Rule Commands --

;;; (rules)

(-> application-knowledge-rules-entry (application) list)
(defun application-knowledge-rules-entry (application)
  "Return the rules visible in this workspace and whether each is active."
  (let* ((configuration (application-configuration application))
         (entries       (sort (knowledge-base-rule-entries (knowledge-base-read configuration)
                                                           :workspace (knowledge--workspace
                                                                       configuration))
                              #'string< :key (lambda (entry) (getf entry :id)))))
    (if (null entries)
        (application-hint-line "no rules are defined; Autolith proposes rules when a derivation recurs")
        (append
         (list (terminal-span ':brand "# rules")
               (terminal-span ':dim (format nil "  ~D~%" (length entries))))
         (loop for entry in entries
               for latest = (first (last (getf entry :versions)))
               for active = (getf entry :active)
               append
               (list (if (eql active (getf latest :version))
                         (terminal-span ':success "  ✓ ")
                         (terminal-span ':notice "  ? "))
                     (terminal-span ':strong (format nil "~A v~D" (getf entry :id)
                                                     (getf latest :version)))
                     (terminal-span ':dim
                                   (format nil " ~(~A~) · ~A~%"
                                           (getf entry :scope)
                                           (if active (format nil "active v~D" active) "inactive")))
                     (terminal-span ':plain
                                    (format nil "    ~A~%"
                                            (sanitize-text
                                             (fact-knowledge--rule-text (getf latest :rule))
                                             :single-line-p t)))))))))

(-> application-knowledge-retire-rule-entry (application string) list)
(defun application-knowledge-retire-rule-entry (application identifier)
  "Retire rule IDENTIFIER and confirm what changed."
  (let* ((configuration (application-configuration application))
         (entry         (knowledge-base-rule (knowledge-base-read configuration) identifier
                                             :workspace (knowledge--workspace configuration))))
    (if (null entry)
        (terminal-failure-line (format nil "No rule ~S exists. Use (rules) to list rules." identifier))
        (handler-case
            (let ((version (knowledge-retire-rule configuration identifier :scope (getf entry :scope))))
              (list (terminal-span ':success "✓ retired  ")
                    (terminal-span ':strong (format nil "~A v~D~%" identifier version))))
          (knowledge-error (condition)
            (terminal-failure-line (autolith-error-message condition)))))))


;;;; -- Command Definitions --

(define-application-command application--builtin-rules-command
    (:name              "rules"
     :argument          nil
     :description       "list the rules that derive facts"
     :tip               "show the latest and active versions of all rules."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application)
  (application-present application (application-knowledge-rules-entry application))
  ':continue)

(define-application-command application--builtin-retire-rule-command
    (:name              "retire-rule"
     :argument          "[ID]"
     :description       "stop a rule deriving facts"
     :tip               "retires a rule; facts derived through the rule stop holding unless something else supports them."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &optional identifier)
  (application-present
   application
   (if identifier
       (application-knowledge-retire-rule-entry application identifier)
       (terminal-failure-line "Use (retire-rule \"ID\") to retire a rule. Use (rules) to list rules.")))
  ':continue)
