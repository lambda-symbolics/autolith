(in-package #:autolith)

;;;; -- Contracted Tool Calls --

(-> tool-contracts-for-call
    (configuration tool json-object &key (:registry (option tool-registry))) list)
(defun tool-contracts-for-call (configuration tool arguments &key registry)
  "Return contract matches for TOOL's canonical name and unambiguous display alias.

When REGISTRY is supplied, include display-name contracts only if the alias
resolves to TOOL. Without a registry, match only the canonical name."
  (let ((display   (tool-display-name tool))
        (canonical (tool-canonical-name tool)))
    (append (knowledge-contracts-for-call configuration canonical arguments)
            (and registry
                 (string/= display canonical)
                 (eq tool (tool-registry-resolve registry display))
                 (knowledge-contracts-for-call configuration display arguments)))))

(-> tool-contract--check-call (configuration tool json-object &key (:registry (option tool-registry)))
    (values list list))
(defun tool-contract--check-call (configuration tool arguments &key registry)
  "Return warnings and the checked contract matches for a call of TOOL with ARGUMENTS.

The warnings describe unmet requirements if knowledge is active. If the contracts
cannot be read or matched, the only warning describes this error."
  (handler-case
      (when-let ((matches (tool-contracts-for-call configuration tool arguments :registry registry)))
        (multiple-value-bind (warnings checked) (knowledge-contract-check configuration matches)
          (values (and (knowledge-active-p configuration) warnings) checked)))
    (knowledge-error (condition)
      (values (list (format nil "The contracts of ~A could not be checked: ~A"
                            (tool-canonical-name tool) (autolith-error-message condition)))
              nil))))

(-> tool-execute-with-contracts (tool tool-context json-object) tool-result)
(defun tool-execute-with-contracts (tool context arguments)
  "Execute TOOL with ARGUMENTS under CONTEXT and record the facts described by its contracts.

Contracts are matched by the canonical name of TOOL and by the display name if
it is unique in the registry of CONTEXT. The result contains a warning for all
requirements that are not met and all facts that could not be recorded."
  (let ((configuration (tool-context-configuration context)))
    (shell-log-call-with-publication
     configuration
     (lambda ()
       (multiple-value-bind (warnings matches)
           (when (and configuration (knowledge-capture-p configuration))
             (tool-contract--check-call configuration tool arguments
                                        :registry (tool-context-registry context)))
         (let ((result (tool-execute tool context arguments)))
           (when (and matches
                      (tool-result-success-p result)
                      (not (tool-result-handed-off-p result)))
             (setf warnings
                   (append warnings
                           (nth-value 1 (knowledge-contract-record
                                         configuration matches
                                         :arguments    arguments
                                         :result       result
                                         :tool         (tool-canonical-name tool)
                                         :conversation (and (tool-context-conversation context)
                                                            (conversation-identifier
                                                             (tool-context-conversation context))))))))
           (tool-result-append-notes result warnings :label "Warning")))))))
