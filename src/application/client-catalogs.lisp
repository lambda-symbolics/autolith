(in-package #:autolith)

;;;; -- Native Operation Catalog and Invocation --

(-> application-client-catalog--operation-schema (application-operation) t)
(defun application-client-catalog--operation-schema (operation)
  "Return OPERATION's native argument schema."
  (if (typep operation 'application-tool-operation)
      (if-let ((schema (tool-parameters (application-operation-backend operation))))
        (application-client--json-data schema)
        '(:object ("type" "object")))
      (list :type  :list
            :items (list :type :any))))

(-> application-client-catalog--operation-row (application-operation boolean boolean) list)
(defun application-client-catalog--operation-row (operation idle-p own-turn-p)
  "Project OPERATION's native metadata and admission state."
  (let* ((command  (and (typep operation 'application-command-operation)
                        (application-operation-backend operation)))
         (active-p (and own-turn-p command
                        (member (application-command-busy-behavior command)
                                '(:inspect :execute :apply)))))
    (list :name              (application-operation-name operation)
          :kind              (application-operation-kind operation)
          :description       (application-operation-description operation)
          :argument-schema   (application-client-catalog--operation-schema operation)
          :admitted-p        (and (or idle-p active-p)
                                  (application-client-operation-admitted-p operation))
          :terminal-owning-p (application-client-operation-terminal-p operation)
          :terminal-without-arguments-p
          (and command (eq (application-command-terminal-behavior command)
                           :exclusive-without-arguments))
          :argument-hint     (and command (application-command-argument command))
          :help              (and command (application-command-tip command))
          :choices           (and command (copy-list (application-command-static-options command)))
          :aliases           (and command (copy-list (application-command-aliases command))))))

(-> application-client-operations (application) list)
(defun application-client-operations (application)
  "Return the registered operation catalog as native values."
  (let* ((controller (application-input-controller application))
         (busy-p     (and controller (application-input-controller-busy-p controller))))
    (list :items (mapcar (lambda (operation)
                           (application-client-catalog--operation-row
                            operation (not busy-p) busy-p))
                         (application-operation-list application)))))

(-> application-client-invoke (application &key (:operation (or string symbol)) (:arguments list))
    (values (option list) (option string) &optional))
(defun application-client-invoke (application &key operation (arguments nil arguments-p))
  "Invoke a named operation and return the native result and delivery status.
Return NIL as the first value if the operation settled without a sendable result."
  (unless (and operation arguments-p)
    (error 'application-client-unavailable :reason "An invocation requires an operation and arguments."))
  (let* ((name    (etypecase operation
                    (string
                     operation)
                    (symbol
                     (string-downcase (symbol-name operation)))))
         (backend (application-client-operation-find application name))
         (decoded (if (typep backend 'application-command-operation)
                      (let* ((command   (application-operation-backend backend))
                             (arguments (mapcar #'application-client--command-value arguments)))
                        (when (and (eq (application-command-definition-name command)
                                       'application--builtin-settings-command)
                                   (rest arguments)
                                   (typep (first arguments) '(or string symbol)))
                          (setf (second arguments)
                                (application-client--setting-value (first arguments) (second arguments))))
                        (application-operation--command-invocation command arguments))
                      (progn
                        (unless (evenp (length arguments))
                          (error 'application-client-unavailable :reason "Tool arguments require key and value pairs."))
                        (loop for (key value) on arguments by (partial #'nthcdr 2)
                              append (list key (if (application-client--structured-data-p value)
                                                   (cl-llm-provider-api:output-sexp->json value)
                                                   value)))))))
    (multiple-value-bind (result delivery)
        (application-client-operation-invoke application backend decoded)
      (values (handler-case
                  (list :result   (application-client--json-data result :preserve-nil-p t)
                        :delivery delivery)
                (error ()
                  nil))
              delivery))))
