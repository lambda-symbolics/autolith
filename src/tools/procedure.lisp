(in-package #:autolith)

;;;; -- Procedure Tools --

(defclass procedure-define-tool (tool)
  ()
  (:documentation "A tool for defining procedures."))

(defclass procedure-tool (tool)
  ((identifier
    :initarg       :identifier
    :reader        procedure-tool-identifier
    :type          string
    :documentation "The stored procedure identifier.")
   (keywords
    :initarg       :keywords
    :reader        procedure-tool-keywords
    :type          list
    :documentation "An association list from JSON parameter names to Lisp keyword names."))
  (:documentation "A stored procedure exposed as a tool with direct keyword arguments."))

(defmethod tool-execution-policy ((tool procedure-tool))
  "Return the exclusive execution policy for procedure calls."
  (declare (ignore tool))
  ':exclusive)

(defvar *procedure-shell-result-function* nil
  "A function that receives native shell results from procedure calls, or NIL.")

(-> procedure-run (tool-context string list) (values string list))
(defun procedure-run (context identifier arguments)
  "Call the procedure IDENTIFIER with the keyword ARGUMENTS.

Execute tool calls in CONTEXT. Return the rendered result and evaluation
sections. Signal KNOWLEDGE-ERROR if no active procedure is named IDENTIFIER.

Within procedures, completed shell.run calls return output text. Background
shell.run calls return native handoff records. Get the job ID with
(getf (getf (rest handoff) :job) :id)."
  (let* ((configuration (tool-context-configuration context))
         (entry         (knowledge-base-procedure (knowledge-base-read configuration)
                                                  (knowledge--workspace configuration) identifier)))
    (when (or (null entry) (getf entry :retired-p))
      (knowledge--fail ':unknown-procedure identifier "No active procedure is named ~A." identifier))
    (application-operation-install-tool-bindings (tool-context-registry context))
    (let ((*tool-lisp-context* context))
      (multiple-value-bind (result-values output)
          (self-capture-evaluation
             (lambda ()
               (values-list
                (remove-if #'tool-execution-handoff-p
                           (multiple-value-list
                            (apply (eval (procedure-form (getf entry :source))) arguments))))))
        (self-evaluation-result result-values output)))))

(-> procedure--tool (list) procedure-tool)
(defun procedure--tool (entry)
  "Return a direct tool with documentation and keyword parameters from ENTRY."
  (let* ((identifier (getf entry :id))
         (form       (procedure-form (getf entry :source)))
         (properties (json-object))
         (bindings   nil))
    (multiple-value-bind (required optional rest keywords allow-other-keys auxiliary)
        (parse-ordinary-lambda-list (second form))
      (declare (ignore required optional rest auxiliary))
      (dolist (specification keywords)
        (let* ((keyword     (first (first specification)))
               (symbol-name (symbol-name keyword))
               (name        (if (string= symbol-name (string-upcase symbol-name))
                                (string-downcase symbol-name)
                                symbol-name)))
          (push (cons name keyword) bindings)
          (setf (gethash name properties)
                (json-object "description"
                             (format nil "Keyword ~S. Default form: ~S."
                                     keyword (second specification))))))
      (let ((schema (tool-object-schema properties nil)))
        (setf (gethash "additionalProperties" schema) (json-boolean allow-other-keys))
        (make-instance 'procedure-tool
                     :namespace             "procedure"
                     :name                  (if (member identifier '("run" "define") :test #'string=)
                                                (concatenate 'string "_" identifier)
                                                identifier)
                     :description           (if (non-empty-string-p (third form))
                                                (third form)
                                                (format nil "Run procedure ~A." identifier))
                     :parameters            schema
                     :correction-metadata-p nil
                     :identifier            identifier
                     :keywords              bindings)))))

(-> procedure-tools (configuration &optional (option string)) list)
(defun procedure-tools (configuration &optional identifier)
  "Return active workspace procedures as direct tools, or only IDENTIFIER.

Return NIL when knowledge is disabled. IDENTIFIER may be a stored ID or the
escaped tool name _run or _define. Other tool names are the stored IDs.
Keyword parameters are optional and accept JSON values without inferred Lisp
types. Their defaults are evaluated only by the existing procedure runner."
  (when (knowledge-active-p configuration)
    (let* ((base      (knowledge-base-read configuration))
           (workspace (knowledge--workspace configuration))
           (entries
             (if identifier
                 (let ((entry (knowledge-base-procedure
                               base workspace
                               (if (member identifier '("_run" "_define") :test #'string=)
                                   (subseq identifier 1)
                                   identifier))))
                   (when entry (list entry)))
                 (knowledge-base-procedures base workspace))))
      (loop for entry in entries
            unless (getf entry :retired-p)
              collect (procedure--tool entry)))))

(-> procedure-tool-count (configuration) (integer 0))
(defun procedure-tool-count (configuration)
  "Return the active workspace procedure count without constructing tool objects."
  (let ((count 0))
    (when (knowledge-active-p configuration)
      (let ((base      (knowledge-base-read configuration))
            (workspace (knowledge--workspace configuration)))
        (maphash (lambda (key entry)
                   (when (and (equal (first key) workspace) (not (getf entry :retired-p)))
                     (incf count)))
                 (knowledge-base-procedures-table base))))
    count))

(-> procedure.run (&rest t &key (:id t) (:arguments t)) string)
(defun procedure.run (&rest options &key id arguments)
  "Call a stored procedure with ID and its keyword ARGUMENTS object.

Require the current tool context and return the rendered result text.
Nested shell calls retain their results."
  (declare (ignore id arguments))
  (let* ((context  *tool-lisp-context*)
         (registry (and context (tool-context-registry context))))
    (unless context
      (error 'configuration-error :message "Operation procedure.run requires an active tool context."))
    (unless (and registry (tool-registry-procedures-p registry))
      (error 'tool-error :message "Procedure calls are unavailable in this context."))
    (let* ((local      (application-operation--tool-arguments options))
           (identifier (tool-argument local "id" :required t))
           (parameters (tool-argument local "arguments")))
      (unless (stringp identifier)
        (error 'tool-error :message "The procedure id must be a string."))
      (unless (or (null parameters) (json-object-p parameters))
        (error 'tool-error :message "Procedure arguments must be a JSON object."))
      (let ((tool (first (procedure-tools (tool-context-configuration context) identifier))))
        (unless tool
          (error 'tool-error :message (format nil "No active procedure is named ~A." identifier)))
        (tool-result-content (application-operation--call-tool context tool (or parameters (json-object))))))))

(defmethod tool-execute ((tool procedure-define-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Define a procedure of the workspace."
  (declare (ignore tool))
  (let ((identifier   (tool-argument arguments "id" :required t))
        (conversation (tool-context-conversation context)))
    (handler-case
        (procedure-define (tool-context-configuration context) identifier
                          (tool-argument arguments "source" :required t)
                          :source-conversation (and conversation
                                                    (conversation-identifier conversation)))
      (knowledge-error (condition)
        (error 'tool-error :message (autolith-error-message condition))))
    (tool-success (format nil "Procedure ~A is defined. Discover it with learn or call it with use." identifier))))

(defmethod tool-execute ((tool procedure-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Run a procedure of the workspace."
  (let ((shell-calls nil)
        (omitted     0)
        (receive     *procedure-shell-result-function*))
    (flet ((details (&optional evaluation)
             (append (when evaluation (list :evaluation evaluation))
                     (when shell-calls (list :shell-calls (reverse shell-calls)))
                     (when (plusp omitted) (list :shell-calls-omitted omitted)))))
      (let ((*procedure-shell-result-function*
              (lambda (result)
                (when receive
                  (funcall receive result))
                (let* ((details (tool-result-details result))
                       (job     (when (tool-result-handed-off-p result)
                                  (getf (rest details) :job))))
                  (when (= (length shell-calls) 3)
                    (setf shell-calls (butlast shell-calls))
                    (incf omitted))
                  (push (list :success-p  (tool-result-success-p result)
                              :error-code (tool-result-error-code result)
                              :denied-p   (tool-result-denied-p result)
                              :details    (cond
                                            (job
                                             (list :job-id (getf job :id) :state (getf job :state)
                                                   :handoff-reason (getf (rest details) :handoff-reason)))
                                            ((shell-output-captured-p details)
                                             (shell-output-metadata details))))
                        shell-calls)))))
        (handler-case
            (multiple-value-bind (text evaluation)
                (procedure-run
                 context (procedure-tool-identifier tool)
                 (loop for name being the hash-keys of arguments using (hash-value value)
                       append (list (or (cdr (assoc name (procedure-tool-keywords tool) :test #'string=))
                                        (intern (string-upcase name) '#:keyword))
                                    value)))
              (tool-success text :details (details evaluation)))
          (shell-command-error (condition)
            (let ((result (shell-command-error-result condition)))
              (tool-failure (tool-result-content result)
                            :code     (tool-result-error-code result)
                            :denied-p (tool-result-denied-p result)
                            :details  (details))))
          (knowledge-error (condition)
            (error 'tool-error :message (autolith-error-message condition))))))))
