(in-package #:autolith)

;;;; -- Rule Commands --

;;; (rules)

(-> application-knowledge-rules-document (application) list)
(defun application-knowledge-rules-document (application)
  "Return a notice document with the rules visible in this workspace and whether each is active."
  (let* ((configuration (application-configuration application))
         (entries       (sort (knowledge-base-rule-entries (knowledge-base-read configuration)
                                                           :workspace (knowledge--workspace
                                                                       configuration))
                              #'string< :key (lambda (entry) (getf entry :id)))))
    (if (null entries)
        (document-line
         (document-span ':hint "no rules are defined; Autolith proposes rules when a derivation recurs"))
        (document
         (list (document-heading
                (list "rules " (document-span ':detail (princ-to-string (length entries)))))
               (document-list
                (loop for entry in entries
                      for latest = (first (last (getf entry :versions)))
                      for active = (getf entry :active)
                      collect (document-item
                               (list (document-span ':title (format nil "~A v~D" (getf entry :id)
                                                                    (getf latest :version)))
                                     " "
                                     (document-span ':detail
                                                    (format nil "~(~A~), ~A"
                                                            (getf entry :scope)
                                                            (if active (format nil "active v~D" active) "inactive"))))
                               :state  (if (eql active (getf latest :version)) ':active ':inactive)
                               :detail (fact-knowledge--rule-text (getf latest :rule))))))))))

(-> application-knowledge-retire-rule-document (application string) list)
(defun application-knowledge-retire-rule-document (application identifier)
  "Retire rule IDENTIFIER. Return a notice document with the retired version or the failure."
  (let* ((configuration (application-configuration application))
         (entry         (knowledge-base-rule (knowledge-base-read configuration) identifier
                                             :workspace (knowledge--workspace configuration))))
    (if (null entry)
        (document-line (format nil "No rule ~S exists. Use (rules) to list rules." identifier) :level ':error)
        (handler-case
            (let ((version (knowledge-retire-rule configuration identifier :scope (getf entry :scope))))
              (document-line (list "retired " (document-span ':title (format nil "~A v~D" identifier version)))
                             :level ':success))
          (knowledge-error (condition)
            (document-line (autolith-error-message condition) :level ':error))))))


;;;; -- Command Definitions --

(define-application-command application--builtin-rules-command
    (:name              "rules"
     :argument          nil
     :description       "list the rules that derive facts"
     :tip               "show the latest and active versions of all rules."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application)
  (application-present-document application (application-knowledge-rules-document application))
  ':continue)

(define-application-command application--builtin-retire-rule-command
    (:name              "retire-rule"
     :argument          "[ID]"
     :description       "stop a rule deriving facts"
     :tip               "retires a rule; facts derived through the rule stop holding unless something else supports them."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &optional identifier)
  (application-present-document
   application
   (if identifier
       (application-knowledge-retire-rule-document application identifier)
       (document-line "Use (retire-rule \"ID\") to retire a rule. Use (rules) to list rules." :level ':error)))
  ':continue)
