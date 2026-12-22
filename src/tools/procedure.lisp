(in-package #:autolith)

;;;; -- Procedure Tools --

(defclass procedure-define-tool (lisp-source-input tool)
  ()
  (:documentation "A tool for defining procedures."))

(defclass procedure-run-tool (procedure-run-presentation tool)
  ()
  (:documentation "A tool for running procedures."))

(defmethod tool-source-argument ((tool procedure-define-tool))
  "Name the Lisp source that defines a procedure."
  (declare (ignore tool))
  "source")

(defmethod tool-execution-policy ((tool procedure-run-tool))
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

(-> procedure--arguments ((option json-object)) list)
(defun procedure--arguments (object)
  "Return the keyword arguments named by the keys of the JSON OBJECT."
  (when object
    (loop for key being the hash-keys of object using (hash-value value)
          append (list (intern (string-upcase key) '#:keyword) value))))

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
        (error 'tool-error :message   (autolith-error-message condition)
                           :tool-name "procedure.define")))
    (tool-success (format nil "Procedure ~A is defined. Run it with procedure.run." identifier))))

(defmethod tool-execute ((tool procedure-run-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Run a procedure of the workspace."
  (declare (ignore tool))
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
                (procedure-run context (tool-argument arguments "id" :required t)
                               (procedure--arguments (tool-argument arguments "arguments")))
              (tool-success text :details (details evaluation)))
          (shell-command-error (condition)
            (let ((result (shell-command-error-result condition)))
              (tool-failure (tool-result-content result)
                            :code     (tool-result-error-code result)
                            :denied-p (tool-result-denied-p result)
                            :details  (details))))
          (knowledge-error (condition)
            (error 'tool-error :message   (autolith-error-message condition)
                               :tool-name "procedure.run")))))))
