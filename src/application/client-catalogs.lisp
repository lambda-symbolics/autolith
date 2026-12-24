(in-package #:autolith)

;;;; -- Native Operation Catalog and Invocation --

(defgeneric application-client-catalog--operation-schema (operation)
  (:documentation "Return the native argument schema for OPERATION."))

(defmethod application-client-catalog--operation-schema ((operation application-operation))
  "Describe a list of native arguments."
  (list :type  :list
        :items (list :type :any)))

(defmethod application-client-catalog--operation-schema ((operation application-tool-operation))
  "Return the parameter schema of the tool."
  (if-let ((schema (tool-parameters (application-operation-backend operation))))
    (application-client--json-data schema)
    (json-object "type" "object")))

(-> application-client-catalog--operation-row (application-operation boolean) list)
(defun application-client-catalog--operation-row (operation busy-p)
  "Return the native metadata for OPERATION and whether the operation can be admitted."
  (let ((command (application-operation-command operation)))
    (list :name            (application-operation-name operation)
          :kind            (application-operation-kind operation)
          :description     (application-operation-description operation)
          :argument-schema (application-client-catalog--operation-schema operation)
          :admitted-p      (or (not busy-p) (application-operation-queueable-p operation))
          :accepts-empty-p (and command
                                (not (eq (application-command-terminal-behavior command)
                                         ':exclusive-without-arguments)))
          :argument-hint   (and command (application-command-argument command))
          :help            (and command (application-command-tip command))
          :choices         (and command (copy-list (application-command-static-options command)))
          :aliases         (and command (copy-list (application-command-aliases command))))))

(-> application-client-operations (application) list)
(defun application-client-operations (application)
  "Return one consistent catalogue of the operations in APPLICATION.

:ITEMS describes the operations available for headless invocation.
:COMPLETIONS lists the composer completions for all operations, command options and help subjects.
:COMMAND-NAMES lists the names and aliases of all commands.
:REVISION identifies the registry generation of the catalogue."
  (with-extension-registry-transaction
    (let* ((controller (application-input-controller application))
           (busy-p     (and controller (application-input-controller-busy-p controller))))
      (list :items         (loop for operation in (application-operation-list application)
                                 when (application-operation-admitted-p operation)
                                   collect (application-client-catalog--operation-row operation busy-p))
            :completions   (application-operation-completion-entries application)
            :command-names (loop for command in (application-command-list)
                                 append (cons (application-command-name command)
                                              (application-command-aliases command)))
            :revision      (application-client--completion-revision application)))))

(-> application-client--tool-arguments (list) json-object)
(defun application-client--tool-arguments (arguments)
  "Decode unique string keys and native JSON values into one tool argument object."
  (unless (evenp (length arguments))
    (error 'application-client-invalid-argument :message "Tool arguments require unique string keys."))
  (let ((object (json-object)))
    (loop for (key value) on arguments by #'cddr
          do (unless (and (non-empty-string-p key) (not (nth-value 1 (gethash key object))))
               (error 'application-client-invalid-argument :message "Tool arguments require unique string keys."))
             (setf (gethash key object)
                   (cond
                     ((null value)
                      (json-false))
                     ((eq value ':null)
                      nil)
                     (t
                      value))))
    (application-client--json-data object)))

(-> application-client--read-invocation (string) (option list))
(defun application-client--read-invocation (input)
  "Read one parenthesized operation without evaluating the source."
  (when (input-lisp-p input)
    (handler-case
        (let ((form (with-standard-io-syntax
                      (let ((*package* (find-package '#:autolith)))
                        (self-read-form input :read-eval nil)))))
          (when (and (consp form) (proper-list-p form) (symbolp (first form)))
            form))
      (error ()
        nil))))

(-> application-client--source-argument (t) t)
(defun application-client--source-argument (argument)
  "Return a literal command argument without evaluating Lisp."
  (unless (typep argument '(or string number character pathname keyword boolean))
    (error 'application-client-invalid-argument
           :message "Use literal command arguments or submit the source for Lisp evaluation."))
  argument)

(-> application-client-invoke
    (application &key (:operation (option string)) (:arguments list) (:input (option string))
                      (:admit-function (option function))) t)
(defun application-client-invoke (application &key operation (arguments nil arguments-p) input admit-function)
  "Decode one operation and return the result of admitting it as channel work."
  (unless (or (and input (not operation) (not arguments-p))
              (and operation arguments-p (not input)))
    (error 'application-client-invalid-argument
           :message "Provide input or an operation name and arguments."))
  (unless admit-function
    (error 'application-client-operation-unavailable))
  (let* ((form    (and input (application-client--read-invocation input)))
         (name    (or operation (and form (string-downcase (symbol-name (first form))))))
         (backend (if name
                      (application-client-operation-find application name)
                      (error 'application-client-invalid-argument
                             :message "Input must contain one registered command.")))
         (command (application-operation-command backend))
         (decoded (cond
                    (command
                     (when (eq (application-command-definition-name command)
                               'application--builtin-delete-command)
                       (world-mux-reject ':invalid-arguments *application-delete-confirmation-message*))
                     (application-operation--command-invocation
                      command (if form
                                  (mapcar #'application-client--source-argument (rest form))
                                  (mapcar #'application-client--command-value arguments))))
                    (input
                     (error 'application-client-invalid-argument
                            :message "Call a tool by name with structured arguments."))
                    (t
                     (application-client--tool-arguments arguments)))))
    (unless (application-operation-admitted-p backend decoded)
      (error 'application-client-operation-unavailable))
    (funcall admit-function backend decoded :queue-p (application-operation-queueable-p backend))))

(-> application-client-complete (application &key (:kind keyword) (:query string) (:limit (option integer))) list)
(defun application-client-complete (application &key kind query limit)
  "Return the first LIMIT completions of QUERY under :ITEMS. :MORE-P is true if more completions exist.

KIND is :PATH for workspace paths or :MENTION for world mentions. LIMIT defaults to 64."
  (let ((limit (or limit 64)))
    (multiple-value-bind (rows more-p)
        (case kind
          (:path
           (multiple-value-bind (paths more-p) (application-path-search-files application query :limit limit)
             (values (mapcar (lambda (path) (list :name path)) paths) more-p)))
          (:mention
           (let ((rows (funcall (application-world-mention-function (application-configuration application))
                                (string-left-trim "@" query))))
             (values (take limit rows) (not (null (nthcdr limit rows)))))))
      (list :items  (loop for row in rows
                          collect (list :name        (getf row :name)
                                        :argument    (getf row :argument)
                                        :description (getf row :description)
                                        :primary     (getf row :primary)))
            :more-p more-p))))
