(in-package #:autolith)

;;;; -- Procedure Commands --

;;; (procedures) lists the procedures of this workspace. (run-procedure "ID"
;;; :NAME VALUE ...) runs one with ordinary tool authorization.
;;; (retire-procedure) retires one until it is defined again.


;;; (procedures)

(-> application-procedures-document (application) list)
(defun application-procedures-document (application)
  "Return a notice document with the procedures in the workspace of APPLICATION.

The document contains the parameters and the documentation of the procedures."
  (let* ((configuration (application-configuration application))
         (entries       (knowledge-base-procedures (knowledge-base-read configuration)
                                                   (knowledge--workspace configuration))))
    (if (null entries)
        (document-line (document-span ':hint "no procedures are defined yet"))
        (document (list (document-heading "procedures")
                        (document-list (mapcar #'application-procedures--item entries)))))))

(-> application-procedures--item (list) list)
(defun application-procedures--item (entry)
  "Return the list item of the procedure ENTRY."
  (handler-case
      (document-item (document-span ':title (procedure-signature entry))
                     :state  (if (getf entry :retired-p) ':retired ':active)
                     :detail (procedure-documentation entry))
    (knowledge-error (condition)
      (document-item (document-span ':title (getf entry :id))
                     :state  ':failed
                     :detail (autolith-error-message condition)))))


;;; (run-procedure), (retire-procedure)

(-> application-procedure-run-document (application string list) list)
(defun application-procedure-run-document (application identifier arguments)
  "Run the procedure IDENTIFIER with the keyword ARGUMENTS. Return a notice document with the result."
  (handler-case
      (document-line (list "ran "
                           (document-span ':detail (procedure-run (application-tool-context application)
                                                                  identifier arguments)))
                     :level ':success)
    (shell-command-error (condition)
      (document-line (autolith-error-message condition) :level ':error))
    (knowledge-error (condition)
      (document-line (autolith-error-message condition) :level ':error))))

(-> application-procedure-retire-document (application string) list)
(defun application-procedure-retire-document (application identifier)
  "Retire the procedure IDENTIFIER. Return a notice document with the result."
  (handler-case
      (progn
        (procedure-retire (application-configuration application) identifier)
        (document-line (list "retired " (document-span ':title identifier)) :level ':success))
    (knowledge-error (condition)
      (document-line (format nil "~A (procedures) lists them." (autolith-error-message condition))
                     :level ':error))))


;;;; -- Command Definitions --

(define-application-command application--builtin-procedures-command
    (:name              "procedures"
     :argument          nil
     :description       "list the procedures of this workspace."
     :tip               "shows the procedures and their parameters"
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application)
  (application-present-document application (application-procedures-document application))
  ':continue)

(define-application-command application--builtin-run-procedure-command
    (:name              "run-procedure"
     :argument          "[ID] [NAME VALUE ...]"
     :description       "run a procedure without the model."
     :tip               "runs a procedure with keyword arguments"
     :busy-behavior     :apply
     :terminal-behavior :shared)
    (application &optional identifier &rest arguments)
  (application-present-document
   application
   (if identifier
       (application-procedure-run-document application identifier arguments)
       (document-line "usage: (run-procedure \"ID\" :NAME VALUE ...). Run (procedures) to list them."
                      :level ':error)))
  ':continue)

(define-application-command application--builtin-retire-procedure-command
    (:name              "retire-procedure"
     :argument          "[ID]"
     :description       "retire a procedure until it is defined again."
     :tip               "retires a procedure"
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &optional identifier)
  (application-present-document
   application
   (if identifier
       (application-procedure-retire-document application identifier)
       (document-line "usage: (retire-procedure \"ID\"). Run (procedures) to list them." :level ':error)))
  ':continue)

(define-application-command application--builtin-anneal-command
    (:name              "anneal"
     :argument          nil
     :description       "review workspace experience and procedures in the background."
     :tip               "reviews pending experience and the current uncompacted conversation"
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application)
  (let ((configuration (application-configuration application))
        (conversation  (application-conversation application)))
    (if (annealing-enabled-p configuration)
        (progn
          (experience-recover-compactions configuration conversation)
          (unless (annealing-start configuration :force-p     t
                                                :conversation conversation
                                                :observer     (application-agent-observer application))
            (application-present-document
             application (document-line (document-span ':hint "no new experience or due definitions to review")))))
        (application-present-document
         application
         (document-line (document-span ':hint "annealing is disabled; use (settings :annealing-p t) to enable it")))))
  ':continue)
