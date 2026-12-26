(in-package #:autolith)

(defvar *shell-log-publications* nil
  "Internal live publication scopes inherited by tool execution threads.")

;;;; -- Tool Presentation Metadata --

(defclass tool-presentation ()
  ((namespace
    :initarg       :namespace
    :reader        tool-namespace
    :type          non-empty-string
    :documentation "The Responses namespace containing this tool.")
   (name
    :initarg       :name
    :reader        tool-name
    :type          non-empty-string
    :documentation "The function name inside the namespace.")
   (compact-result-visible-p
    :initarg       :compact-result-visible-p
    :initform      nil
    :reader        tool-presentation-compact-result-visible-p
    :type          boolean
    :documentation "Whether successful recorded results are visible in compact mode."))
  (:documentation "The namespace and name used to present a tool call or result."))

(defclass shell-run-presentation (tool-presentation)
  ()
  (:documentation "Presentation metadata for external commands."))

(defclass papercut-report-presentation (tool-presentation)
  ()
  (:documentation "Presentation metadata for papercut reports."))

(defclass procedure-run-presentation (tool-presentation)
  ()
  (:documentation "Presentation metadata for procedure invocations."))

(defclass plan-update-presentation (tool-presentation)
  ()
  (:documentation "Presentation metadata for plan updates."))

(defclass child-spawn-presentation (tool-presentation)
  ()
  (:documentation "Presentation metadata for child assignments."))

(defclass self-set-presentation (tool-presentation)
  ()
  (:documentation "Presentation metadata for active-image bindings."))

(defclass resource-read-presentation (tool-presentation)
  ()
  (:documentation "Presentation metadata for retained resource source."))

(defclass resource-edit-presentation (tool-presentation)
  ()
  (:documentation "Presentation metadata for resource mutations."))

(defclass lisp-paren-check-presentation (tool-presentation)
  ()
  (:documentation "Presentation metadata for delimiter checks."))

(defclass lisp-source-presentation (tool-presentation)
  ()
  (:documentation "Presentation metadata for Lisp source results."))

(defclass self-diff-presentation (tool-presentation)
  ()
  (:documentation "Presentation metadata for active-image differences."))

(defclass search-content-presentation (tool-presentation)
  ()
  (:documentation "Presentation metadata for retained search snippets."))


;;;; -- Tool Metadata --

(defclass tool (tool-presentation)
  ((description
    :initarg       :description
    :reader        tool-description
    :type          non-empty-string
    :documentation "The model-visible operation documentation.")
   (parameters
    :initarg       :parameters
    :reader        tool-parameters
    :type          json-object
    :documentation "The JSON Schema accepted by this tool.")
   (correction-metadata-p
    :initarg :correction-metadata-p :initform nil :reader tool-correction-metadata-p
    :type boolean :documentation "Whether the registry consumes the reserved correction annotation."))
  (:documentation "A documented, model-visible operation."))

(defclass resource-tool (tool)
  ((resource-registry
    :initarg       :resource-registry
    :reader        resource-tool-resource-registry
    :type          resource-registry
    :documentation "The exact per-agent resolver registry owning this tool."))
  (:documentation "A model-facing tool resolving resources in one agent registry."))

(defclass resource-read-tool (resource-read-presentation resource-tool)
  ()
  (:documentation "Read one resource through its model-facing CLOS protocol."))

(defclass resource-edit-tool (resource-edit-presentation resource-tool)
  ()
  (:documentation "Edit one resource through its model-facing CLOS protocol."))

(defclass lisp-tool (tool)
  ()
  (:documentation "A tool whose operation is isolated in a named Lisp worker."))

(defclass web-run-tool (tool)
  ()
  (:documentation "A tool that performs provider-backed web search."))

(defclass self-tool (tool)
  ()
  (:documentation "A tool whose operation targets the active Autolith image."))

(defclass mutable-self-tool (self-tool)
  ()
  (:documentation "A self tool omitted when Autolith runs in immutable mode."))

(defclass lisp-source-input ()
  ()
  (:documentation "A tool whose call carries Common Lisp source the transcript lays out and expands."))

(defgeneric tool-source-argument (tool)
  (:documentation "Return the name of the argument that holds TOOL's Common Lisp source."))

(defclass lisp-input-presentation (lisp-source-input tool-presentation)
  ((source-argument
    :initarg       :source-argument
    :reader        tool-source-argument
    :type          string
    :documentation "The argument containing the recorded Lisp source."))
  (:documentation "Presentation metadata for expandable Lisp inputs."))

(defclass lisp-eval-tool (lisp-source-input lisp-tool)
  ()
  (:documentation "Evaluate a sequence of Common Lisp forms in the worker."))

(defmethod tool-source-argument ((tool lisp-eval-tool))
  "Name the forms a worker evaluation runs."
  (declare (ignore tool))
  "forms")

(defclass lisp-system-tool (lisp-tool)
  ()
  (:documentation "Load an ASDF system or run its tests in the worker."))

(defclass lisp-describe-tool (lisp-tool)
  ()
  (:documentation "Describe one Lisp object or symbol in the worker."))

(defclass lisp-source-tool (lisp-source-presentation lisp-tool)
  ()
  (:documentation "Read exact matching source for one worker definition."))

(defclass lisp-apropos-tool (lisp-tool)
  ()
  (:documentation "List defined active-image names matching a query."))

(defclass lisp-reset-tool (lisp-tool)
  ()
  (:documentation "Reset one named Lisp REPL from a selected image."))

(defclass lisp-start-tool (lisp-tool)
  ()
  (:documentation "Start one named Lisp REPL from a selected image."))

(defclass lisp-stop-tool (lisp-tool)
  ()
  (:documentation "Stop and forget one named Lisp REPL."))

(defclass lisp-repls-tool (lisp-tool)
  ()
  (:documentation "List the active named Lisp REPLs."))

(defclass lisp-images-tool (lisp-tool)
  ()
  (:documentation "List pristine and saved Lisp worker images with notes."))

(defclass lisp-save-image-tool (lisp-tool)
  ()
  (:documentation "Save one named REPL as an immutable worker image."))

(defclass self-eval-tool (lisp-source-input mutable-self-tool)
  ()
  (:documentation "Evaluate one exploratory form in the active image."))

(defmethod tool-source-argument ((tool self-eval-tool))
  "Name the forms an active-image evaluation runs."
  (declare (ignore tool))
  "forms")

(defclass self-define-tool (lisp-source-input mutable-self-tool)
  ()
  (:documentation "Compile and install a new or replacement top-level definition."))

(defmethod tool-source-argument ((tool self-define-tool))
  "Name the definition an exploratory installation compiles."
  (declare (ignore tool))
  "definition")

(defclass self-set-tool (self-set-presentation mutable-self-tool)
  ()
  (:documentation "Set one active global binding to an evaluated value."))

(defclass self-status-tool (self-tool)
  ()
  (:documentation "Summarize active-image mutation and recovery state."))

(defclass self-discard-tool (mutable-self-tool)
  ()
  (:documentation "Restore and discard one effective exploratory mutation."))

(defclass self-exercise-tool (lisp-source-input mutable-self-tool)
  ()
  (:documentation "Run and journal one focused live-mutation exercise."))

(defmethod tool-source-argument ((tool self-exercise-tool))
  "Name the form a live-mutation exercise runs."
  (declare (ignore tool))
  "form")

(defclass self-diff-tool (self-diff-presentation self-tool)
  ()
  (:documentation "Show uncommitted reconstructible active-image mutations."))

(defclass self-commit-tool (mutable-self-tool)
  ()
  (:documentation "Persist pending live mutations as a private image commit."))

(-> tool-operation (tool) keyword)
(defun tool-operation (tool)
  "Return TOOL's name as the keyword a tool serving several operations dispatches on."
  (values (intern (string-upcase (tool-name tool)) '#:keyword)))

(-> tool-canonical-name (tool-presentation) string)
(defun tool-canonical-name (tool)
  "Return TOOL's dotted dispatch identity."
  (format nil "~A.~A" (tool-namespace tool) (tool-name tool)))

(defgeneric tool-user-callable-p (tool)
  (:documentation "Return true if TOOL is callable from local Lisp."))

(defmethod tool-user-callable-p ((tool tool))
  "Expose ordinary tools to local Lisp."
  (declare (ignore tool))
  t)

(defgeneric tool-display-namespace (tool)
  (:documentation "Return TOOL's namespace label for user interfaces."))

(defmethod tool-display-namespace ((tool tool-presentation))
  "Use the dispatch namespace for ordinary tools."
  (tool-namespace tool))

(defgeneric tool-display-name (tool)
  (:documentation "Return TOOL's complete readable identity for user interfaces."))

(defmethod tool-display-name ((tool tool-presentation))
  "Use the dotted dispatch identity for ordinary tools."
  (tool-canonical-name tool))

(defgeneric tool-authorization-identity-fields (tool)
  (:documentation
   "Return ordered label and exact value pairs identifying TOOL for approval."))

(defmethod tool-authorization-identity-fields ((tool tool))
  "Identify an ordinary TOOL by its canonical Autolith name."
  (list (list "tool" (tool-canonical-name tool))))

(-> tool-object-schema (json-object list) json-object)
(defun tool-object-schema (properties required)
  "Return a closed JSON object schema with PROPERTIES and REQUIRED names."
  (cl-llm-provider-api:provider-object-schema properties required))

(-> tool-string-property (string) json-object)
(defun tool-string-property (description)
  "Return a documented JSON string property schema."
  (cl-llm-provider-api:provider-string-property description))

(-> tool-integer-property (string) json-object)
(defun tool-integer-property (description)
  "Return a documented JSON integer property schema."
  (cl-llm-provider-api:provider-integer-property description))

(-> tool-boolean-property (string) json-object)
(defun tool-boolean-property (description)
  "Return a documented JSON boolean property schema."
  (cl-llm-provider-api:provider-boolean-property description))

(-> tool-restart-property () json-object)
(defun tool-restart-property ()
  "Return the shared schema of the optional restart selection argument."
  (tool-string-property
   "The restart to invoke, such as CONTINUE."))

(-> tool-restart-value-property () json-object)
(defun tool-restart-value-property ()
  "Return the shared schema of the optional restart value argument."
  (tool-string-property
   "The Lisp value form for a restart such as USE-VALUE."))

(-> tool-registry-describe-namespace (tool-registry string string) string)
(defun tool-registry-describe-namespace (registry namespace description)
  "Record NAMESPACE's model-visible DESCRIPTION in REGISTRY."
  (setf (gethash namespace (tool-registry-namespace-descriptions registry))
        description))

(-> tool-namespace-description (tool-registry string) string)
(defun tool-namespace-description (registry namespace)
  "Return REGISTRY's model-visible description of NAMESPACE."
  (or (gethash namespace (tool-registry-namespace-descriptions registry))
      (if (uiop:string-prefix-p "mcp__" namespace)
          "Tools supplied by one configured external MCP server."
          "Autolith operations.")))

(defgeneric tool-provider-schema (tool)
  (:documentation "Return TOOL's namespaced function schema for the Responses API."))

(defmethod tool-provider-schema ((tool tool))
  "Declare a function that validates its arguments during dispatch."
  (json-object
   "type" "function"
   "name" (tool-name tool)
   "description" (tool-description tool)
   "strict" (json-false)
   "parameters" (tool-parameters tool)))


;;;; -- Tool Context and Results --

(defclass tool-context ()
  ((configuration
    :initarg       :configuration
    :reader        tool-context-configuration
    :type          configuration
    :documentation "The active process configuration.")
   (worker
    :initarg       :worker
    :reader        tool-context-worker
    :type          t
    :documentation "The named Lisp worker manager.")
   (conversation
    :initarg       :conversation
    :reader        tool-context-conversation
    :type          conversation
    :documentation "The conversation requesting the operation.")
   (registry
    :initarg       :registry
    :initform      nil
    :reader        tool-context-registry
    :type          t
    :documentation "The registry dispatching this execution, when available.")
   (command-authorization-function
    :initarg       :command-authorization-function
    :initform      nil
    :reader        tool-context-command-authorization-function
    :type          (option function)
    :documentation "The callback deciding whether and how shell commands may run.")
   (tool-authorization-function
    :initarg  :tool-authorization-function
    :initform nil
    :reader   tool-context-tool-authorization-function
    :type     (option function)
    :documentation
    "The callback deciding whether one externally implemented tool may run.")
   (agent
    :initarg       :agent
    :initform      nil
    :reader        tool-context-agent
    :type          t
    :documentation "The agent whose provider call requested this tool.")
   (observer
    :initarg       :observer
    :initform      nil
    :reader        tool-context-observer
    :type          t
    :documentation "The observer presenting the parent tool lifecycle.")
   (call-id
    :initarg       :call-id
    :initform      nil
    :reader        tool-context-call-id
    :type          (option string)
    :documentation "The provider function call identifier for this execution."))
  (:documentation "The explicit capabilities supplied to one tool execution."))

(defmethod resource-capabilities ((resource read-only-resource) (context tool-context))
  "Advertise only reading for resources that opt in to this class."
  (declare (ignore resource context))
  '(:read))

(defmethod resource-context-child-agent-p ((context tool-context))
  "Return true when CONTEXT belongs to a child conversation."
  (let ((conversation (tool-context-conversation context)))
    (and conversation (conversation-parent-identifier conversation) t)))

(defvar *tool-authorization-context* nil
  "The exact tool execution whose permission callback is running on this thread.")

(defvar *tool-lisp-context* nil
  "The tool context of the tool functions called on this thread, or NIL for the local user.")

(-> tool-context-authorize-command
    (tool-context string pathname)
    keyword)
(defun tool-context-authorize-command (context command directory)
  "Return :DENY, :SANDBOXED, or :FULL-ACCESS for COMMAND in DIRECTORY."
  (let* ((*tool-authorization-context* context)
         (function                     (tool-context-command-authorization-function context))
         (decision                     (if function
                                           (funcall function command directory)
                                           ':deny)))
    (unless (member decision '(:deny :sandboxed :full-access))
      (error 'tool-error
             :message (format nil "Command authorization returned invalid decision ~S."
                              decision)))
    decision))

(-> tool-context-authorize-tool
    (tool-context tool json-object)
    keyword)
(defun tool-context-authorize-tool (context tool arguments)
  "Return :ALLOW or :DENY for externally implemented TOOL and ARGUMENTS."
  (let* ((*tool-authorization-context* context)
         (function                     (tool-context-tool-authorization-function context))
         (decision                     (if function
                                           (funcall function tool arguments)
                                           ':deny)))
    (unless (member decision '(:allow :deny))
      (error 'tool-error
             :message
             (format nil "Tool authorization returned invalid decision ~S."
                     decision)))
    decision))

(defclass tool-result ()
  ((content
    :initarg       :content
    :reader        tool-result-content
    :type          string
    :documentation "The bounded model-visible result.")
   (details
    :initarg       :details
    :initform      nil
    :documentation "Portable bounded semantics for consumers of the result.")
   (native-value
    :initarg       :native-value
    :initform      nil
    :reader        tool-result-native-value
    :documentation "The exact detached native value delivered by this result.")
   (native-present-p
    :initarg       :native-present-p
    :initform      nil
    :reader        tool-result-native-present-p
    :type          boolean
    :documentation "Whether NATIVE-VALUE is an intentional delivered value.")
   (content-blocks
    :initarg  :content-blocks
    :initform nil
    :reader   tool-result-content-blocks
    :type     list
    :documentation
    "The ordered list of provider text and image blocks, if supplied.")
   (success-p
    :initarg       :success-p
    :reader        tool-result-success-p
    :type          boolean
    :documentation "True when the tool operation succeeded.")
   (category
    :initarg       :category
    :reader        tool-result-category
    :type          (member :success :failure :neutral :mechanics)
    :documentation "The semantic outcome category independent of progress or retry policy.")
   (denied-p
    :initarg       :denied-p
    :initform      nil
    :reader        tool-result-denied-p
    :type          boolean
    :documentation "True when this terminal failure reports a user or policy authorization denial.")
   (error-code
    :initarg       :error-code
    :initform      nil
    :reader        tool-result-error-code
    :type          (option keyword)
    :documentation "The failure's machine-readable code, when one exists."))
  (:documentation "The model-visible outcome of exactly one tool call."))

(defmethod initialize-instance :after ((result tool-result) &key)
  "Derive a compatible default outcome category for specialized result classes."
  (unless (slot-boundp result 'category)
    (setf (slot-value result 'category)
          (if (tool-result-success-p result)
              ':success
              ':failure)))
  (when (and (not (tool-result-success-p result))
             (null (tool-result-error-code result)))
    (setf (slot-value result 'error-code) ':tool-failure)))

(defgeneric tool-result-details (result)
  (:documentation "Return RESULT's machine-readable details, or NIL if it has none.")
  (:method ((result tool-result))
    (slot-value result 'details)))

(-> tool-result--normalize-content-blocks (list) list)
(defun tool-result--normalize-content-blocks (blocks)
  "Validate BLOCKS and bound their aggregate model-visible text."
  (let ((remaining  8000)
        (normalized nil))
    (dolist (block blocks)
      (etypecase block
        (string
         (when (plusp remaining)
           (let ((bounded
                   (subseq block 0 (min remaining (length block)))))
             (push bounded normalized)
             (decf remaining (length bounded)))))
        (image-attachment
         (push block normalized))))
    (nreverse normalized)))

(defvar *tool-result-overflow-function* nil
  "Function that durably stores a complete oversized tool result, or NIL.

Bound per dispatched call. The function receives the full result text and
returns a resource URI where the complete text can be read, or NIL if storage
is unavailable. Without a URI, the result's tail is discarded.")

(-> tool-success
    (t &key (:content-blocks list) (:details t)
         (:native-value t) (:native-present-p boolean))
    tool-result)
(defun tool-success (content &key content-blocks details native-value native-present-p)
  "Return a successful bounded tool result with optional native data."
  (let* ((blocks (tool-result--normalize-content-blocks content-blocks))
         (bounded-content
           (bounded-string content
                           :overflow-uri-function *tool-result-overflow-function*))
         (native-copy
           (when (and native-present-p (null blocks)
                      (stringp content) (string= content bounded-content))
             (handler-case
                 (cons t (json-normalize native-value))
               (error () nil))))
         (native-valid-p
           (and native-copy
                (handler-case
                    (string= (json-encode (rest native-copy)) bounded-content)
                  (error () nil)))))
    (make-instance 'tool-result
                   :content          bounded-content
                   :content-blocks   blocks
                   :details          details
                   :native-value     (and native-valid-p (rest native-copy))
                   :native-present-p native-valid-p
                   :success-p        t
                   :category         ':success)))

(defgeneric agent-record-overflow-context (agent digest)
  (:documentation "Record an emitted context DIGEST on AGENT's durable producer record."))

(defmethod agent-record-overflow-context (agent digest)
  "Primary or unknown agents need no child overflow grant."
  (declare (ignore agent digest))
  nil)

(-> tool--spill-result-text (tool-context string string) (option string))
(defun tool--spill-result-text (context tool-name text)
  "Intern oversized result TEXT durably and return its context URI, or NIL."
  (handler-case
      (let ((digest (rlm-context-object-digest
                     (rlm-context-intern (tool-context-configuration context)
                                         text :label (format nil "~A result" tool-name)))))
       (agent-record-overflow-context (tool-context-agent context) digest)
       (format nil "context:~A" digest))
    (error ()
      nil)))

(-> tool-failure (t &key (:code (option keyword)) (:denied-p boolean) (:details t)) tool-result)
(defun tool-failure (content &key code denied-p details)
  "Return a bounded terminal failure with optional CODE, denial status and DETAILS."
  (make-instance 'tool-result
                 :content    (bounded-string
                              content
                              :overflow-uri-function *tool-result-overflow-function*)
                 :details    details
                 :success-p  nil
                 :category   ':failure
                 :error-code code
                 :denied-p   denied-p))

(-> tool-mechanics (t &key (:code (option keyword))) tool-result)
(defun tool-mechanics (content &key code)
  "Return a bounded non-executed tool result caused by call mechanics."
  (make-instance 'tool-result
                 :content    (bounded-string
                              content
                              :overflow-uri-function *tool-result-overflow-function*)
                 :success-p  nil
                 :category   ':mechanics
                 :error-code code))

(-> tool-execution-handoff-p (t) boolean)
(defun tool-execution-handoff-p (details)
  "Recognize the native record of a call handed off to a job."
  (and (consp details)
       (eq (first details) ':tool-execution)
       (proper-list-p details)
       (evenp (length (rest details)))
       (eq (getf (rest details) :handed-off-p) t)))

(-> tool-result-handed-off-p (tool-result) boolean)
(defun tool-result-handed-off-p (result)
  "Return true when RESULT reports admission to a background job."
  (tool-execution-handoff-p (tool-result-details result)))

(defgeneric tool-execute (tool context arguments)
  (:documentation "Execute TOOL with validated JSON ARGUMENTS inside CONTEXT."))

(defgeneric tool-failure-summary (tool content)
  (:documentation
   "Return the cause of TOOL's failure from CONTENT for display to a person,
omitting details meant only to help the model act on the failure."))

(defmethod tool-failure-summary (tool content)
  "Show a failure's complete content."
  (declare (ignore tool))
  content)

(defmethod tool-failure-summary ((tool resource-read-tool) content)
  "Show only a read failure's leading cause line, which names the resource.

A missing file's failure also carries its observation for resource.edit."
  (declare (ignore tool))
  (subseq content 0 (or (position #\Newline content) (length content))))

(defgeneric tool-normalize-local-arguments (tool arguments)
  (:documentation
   "Return TOOL's native argument plist ready for the common JSON conversion.
ARGUMENTS is a proper alternating key/value list. Preserve caller-owned data."))

(defmethod tool-normalize-local-arguments ((tool tool) arguments)
  "Use ordinary native arguments without tool-specific expansion."
  (declare (ignore tool))
  arguments)

(defgeneric tool-decode-arguments (tool source)
  (:documentation
   "Decode one provider argument SOURCE according to TOOL's JSON requirements."))

(defmethod tool-decode-arguments ((tool tool) source)
  "Decode ordinary TOOL arguments with the application's default JSON policy."
  (declare (ignore tool))
  (json-decode source))

(defgeneric tool-conversation-persistence (tool)
  (:documentation
   "Return how TOOL's call and result participate in conversation persistence."))

(defmethod tool-conversation-persistence ((tool tool))
  "Persist ordinary tool calls and their results in durable conversation history."
  ':durable)

(defgeneric tool-provider-round-trip-barrier-p (tool)
  (:documentation
   "Return true when TOOL must finish before the provider may issue later calls."))

(defmethod tool-provider-round-trip-barrier-p ((tool tool))
  "Allow ordinary tool calls to execute in provider wire order."
  nil)

(defgeneric tool-execution-policy (tool)
  (:documentation
   "Return whether TOOL may execute beside independent calls or needs exclusivity."))

(defmethod tool-execution-policy ((tool tool))
  "Run ordinary tools concurrently when the provider emits one call batch."
  ':parallel)

(defmethod tool-execution-policy ((tool resource-edit-tool))
  "Serialize resource mutations so revision and persistence state remain ordered."
  ':exclusive)

(defmethod tool-execution-policy ((tool lisp-tool))
  "Serialize Lisp worker operations until per-REPL execution keys are available."
  ':exclusive)

(defmethod tool-execution-policy ((tool mutable-self-tool))
  "Serialize active-image mutations and lifecycle operations."
  ':exclusive)

(defgeneric tool-concurrency-key (tool)
  (:documentation
   "Return TOOL's shared runtime serialization key, or NIL when calls are independent."))

(defmethod tool-concurrency-key ((tool tool))
  "Serialize tools sharing one declared runtime identity."
  (tool-runtime-identity tool))

(defgeneric tool-runtime-identity (tool)
  (:documentation
   "Return TOOL's shared ephemeral runtime identity, or NIL when it owns none."))

(defmethod tool-runtime-identity ((tool tool))
  "Return NIL because ordinary tools own no ephemeral runtime."
  nil)

(defgeneric tool-runtime-close-priority (tool)
  (:documentation
   "Return TOOL runtime shutdown priority; larger values close first."))

(defmethod tool-runtime-close-priority ((tool tool))
  "Give ordinary independent runtimes the baseline shutdown priority."
  0)

(defgeneric tool-runtime-close (tool)
  (:documentation "Stop TOOL's ephemeral runtime and release its resources."))

(defmethod tool-runtime-close ((tool tool))
  "Leave an ordinary stateless TOOL unchanged."
  nil)

(defgeneric tool-runtime-retire (tool &key already-quiesced-p)
  (:documentation "Dispose of TOOL's runtime permanently. ALREADY-QUIESCED-P records a successful close."))

(defmethod tool-runtime-retire ((tool tool) &key already-quiesced-p)
  "Close legacy runtimes only if they were not successfully quiesced."
  (unless already-quiesced-p
    (tool-runtime-close tool))
  nil)

(-> tool-argument (json-object string &key (:required boolean)) t)
(defun tool-argument (arguments name &key required)
  "Return NAME from ARGUMENTS, signaling TOOL-ERROR when REQUIRED and absent."
  (multiple-value-bind (value present-p)
      (json-get-present arguments name)
    (when (and required (not present-p))
      (error 'tool-error
             :message (format nil "Required tool argument ~S is missing." name)))
    value))

(-> tool-integer-argument
    (json-object string &key (:fallback (option integer)) (:minimum integer) (:maximum integer))
    (option integer))
(defun tool-integer-argument
    (arguments name &key fallback (minimum 0) (maximum most-positive-fixnum))
  "Return the integer NAME from ARGUMENTS, or FALLBACK if the value is absent or null.

A value below MINIMUM is replaced with MINIMUM. A value above MAXIMUM is replaced
with MAXIMUM, and a note about it is recorded for the current resource tool result."
  (let ((value (tool-argument arguments name)))
    (cond
      ((null value)
       fallback)
      ((and (realp value) (= value (round value)))
       (when (> value maximum)
         (resource-tool-note "~A ~D was reduced to the limit of ~D." name (round value) maximum))
       (max minimum (min maximum (round value))))
      (t
       (error 'tool-error
              :message (format nil "Tool argument ~S must be an integer." name))))))

(-> tool-string-argument
    (json-object string &key (:required boolean) (:fallback (option string)) (:empty-p boolean))
    (option string))
(defun tool-string-argument (arguments name &key required fallback (empty-p t))
  "Return the string NAME from ARGUMENTS, or FALLBACK if the value is absent or null.

If REQUIRED is true, signal a TOOL-ERROR for an absent value. If EMPTY-P is NIL,
signal a TOOL-ERROR for an empty string."
  (let ((value (tool-argument arguments name :required required)))
    (cond
      ((and (null value) (not required))
       fallback)
      ((and (stringp value) (or empty-p (non-empty-string-p value)))
       value)
      (t
       (error 'tool-error
              :message (format nil "Tool argument ~S must be a ~:[non-empty ~;~]string." name empty-p))))))

(-> tool-boolean-argument
    (json-object string &key (:default boolean))
    boolean)
(defun tool-boolean-argument (arguments name &key default)
  "Return optional JSON Boolean NAME from ARGUMENTS, defaulting to DEFAULT."
  (multiple-value-bind (value present-p)
      (json-get-present arguments name)
    (cond
      ((not present-p)
       (and default t))
      ((eq value t)
       t)
      ((null value)
       nil)
      ((json-false-p value)
       nil)
      (t
       (error 'tool-error
              :message (format nil "Tool argument ~S must be a boolean." name))))))

(-> tool-forms-argument (json-object) list)
(defun tool-forms-argument (arguments)
  "Return the required non-empty FORMS source list from ARGUMENTS."
  (let ((forms (tool-argument arguments "forms" :required t)))
    (unless (and (vectorp forms)
                 (not (stringp forms))
                 (plusp (length forms))
                 (every #'stringp forms))
      (error 'tool-error
             :message "Tool argument \"forms\" must be a non-empty array of strings, each holding one Common Lisp form."))
    (coerce forms 'list)))

(-> tool-forms-property (string) json-object)
(defun tool-forms-property (description)
  "Return the schema of a non-empty array of single-form source strings."
  (json-object "type" "array"
               "minItems" 1
               "description" description
               "items" (tool-string-property "Exactly one readable Common Lisp form.")))


;;;; -- Resource Tool Dispatch --

(defmethod tool-description ((tool resource-read-tool))
  "Follow TOOL's lead sentence with the read documentation of each registered scheme."
  (format nil "~A ~A"
          (call-next-method)
          (resource-registry-documentation (resource-tool-resource-registry tool)
                                           #'resource-resolver-read-documentation)))

(defmethod tool-description ((tool resource-edit-tool))
  "Follow TOOL's lead sentence with the edit documentation of each editable scheme."
  (format nil "~A ~A"
          (call-next-method)
          (resource-registry-documentation (resource-tool-resource-registry tool)
                                           #'resource-resolver-edit-documentation)))

(defmethod tool-parameters ((tool resource-edit-tool))
  "Return the closed resource.edit parameters for the current resolver registry."
  (let ((properties
          (json-object
           "uri" (load-time-value (json-object "type" "string") t)
           "base-revision" (load-time-value
                             (tool-string-property "Use the revision from resource.read. Omit for create-new or writable fact collections.")
                             t)
           "create-new" (load-time-value
                         (tool-boolean-property "Create an absent file without a prior read or base-revision. Send one replace-empty operation. Never overwrite an existing path.")
                         t)
           "operations" (json-object "type" "array" "minItems" 1
                                     "items" (resource-registry-edit-operation-schema
                                              (resource-tool-resource-registry tool))))))
    (when (tool-correction-metadata-p tool)
      (setf (gethash "corrects_previous" properties)
            (load-time-value (tool-boolean-property "Set true if correcting the preceding tool call.") t)))
    (tool-object-schema properties '("uri" "operations"))))

(defgeneric resource-tool-read (resource tool context arguments)
  (:documentation
   "Read RESOURCE for the model through TOOL under CONTEXT and ARGUMENTS."))

(defmethod resource-tool-read
    ((resource resource) (tool resource-read-tool)
     (context tool-context) (arguments hash-table))
  "Reject model-facing reads not implemented by RESOURCE's concrete class."
  (declare (ignore tool context arguments))
  (error 'resource-operation-unsupported
         :uri       (resource-uri resource)
         :operation ':read))

(defgeneric resource-tool-edit (resource tool context arguments)
  (:documentation
   "Edit RESOURCE for the model through TOOL under CONTEXT and ARGUMENTS."))

(defgeneric resource-edited-lines (resource context arguments)
  (:documentation
   "Return the lines of RESOURCE that the edit operations in ARGUMENTS replace, or NIL.

The list has one plist for each operation. :START is the number of the first
replaced line, :LINES is the list of the replaced lines, and :ADDED-START is the
number of the first added line in the result. :LINES is NIL for insertions.
:ADDED-START is NIL for deletions."))

(defmethod resource-edited-lines ((resource resource) (context tool-context) (arguments hash-table))
  "Return NIL for a resource that is not edited by lines."
  (declare (ignore resource context arguments))
  nil)

(defgeneric tool-call-edited-lines (tool context arguments)
  (:documentation
   "Return the lines that a call of TOOL with ARGUMENTS replaces, or NIL.

The list has the format returned by RESOURCE-EDITED-LINES."))

(defmethod tool-call-edited-lines ((tool tool) (context tool-context) (arguments hash-table))
  "Return NIL for a tool that does not edit resources."
  (declare (ignore tool context arguments))
  nil)

(-> resource-tool--ensure-capability (resource tool-context keyword) null)
(defun resource-tool--ensure-capability (resource context operation)
  "Require RESOURCE to advertise OPERATION under CONTEXT."
  (unless (member operation (resource-capabilities resource context) :test #'eq)
    (error 'resource-operation-unsupported
           :uri       (resource-uri resource)
           :operation operation))
  nil)

(defmethod resource-tool-read :around
    ((resource resource) (tool resource-read-tool)
     (context tool-context) (arguments hash-table))
  "Reject model-facing reads excluded by RESOURCE's explicit capabilities."
  (declare (ignore tool arguments))
  (resource-tool--ensure-capability resource context ':read)
  (call-next-method))

(defmethod resource-tool-edit :around
    ((resource resource) (tool resource-edit-tool)
     (context tool-context) (arguments hash-table))
  "Validate creation mode and require the capabilities used by this edit."
  (declare (ignore tool))
  (resource-tool--ensure-capability resource context ':edit)
  (multiple-value-bind (create-new supplied-p) (gethash "create-new" arguments)
    (unless (or (not supplied-p) (json-true-p create-new) (json-false-p create-new))
      (error 'tool-error :message "Resource edit create-new must be a Boolean."))
    (when (json-true-p create-new)
      (resource-tool--ensure-capability resource context ':create-new)
      (when (nth-value 1 (gethash "base-revision" arguments))
        (error 'tool-error :message "Omit base-revision with create-new."))))
  (call-next-method))

(defmethod resource-tool-edit
    ((resource resource) (tool resource-edit-tool)
     (context tool-context) (arguments hash-table))
  "Reject model-facing edits not implemented by RESOURCE's concrete class."
  (declare (ignore tool context arguments))
  (error 'resource-operation-unsupported
         :uri       (resource-uri resource)
         :operation ':edit))

(-> resource-tool--detail-text (string) string)
(defun resource-tool--detail-text (text)
  "Bound a producer-supplied resource result label for presentation."
  (text--bounded-ellipsis text 160 :ellipsis "…"))

(-> resource-tool--stale-edit-details (string) list)
(defun resource-tool--stale-edit-details (revision)
  "Identify a stale edit without retaining its model-facing recovery prose."
  (list :resource-edit (list :stale-revision (resource-tool--detail-text revision))))

(defmethod resource-tool-edit
    ((resource single-operation-resource) (tool resource-edit-tool)
     (context tool-context) (arguments hash-table))
  "Apply one guarded operation and retain its fresh model-facing observation."
  (declare (ignore tool))
  (let* ((uri             (tool-argument arguments "uri" :required t))
         (base-revision   (tool-argument arguments "base-revision" :required t))
         (operation-array (tool-argument arguments "operations" :required t)))
    (unless (non-empty-string-p base-revision)
      (error 'tool-error
             :message "Resource edit base-revision must be a non-empty string."))
    (unless (and (vectorp operation-array) (= (length operation-array) 1))
      (error 'tool-error
             :message (format nil "~A: resources require exactly one operation per resource.edit call."
                              (single-operation-resource-scheme resource))))
    (handler-case
        (multiple-value-bind (observation summary exact-uri)
            (resource-apply-operations resource context
                                       :base-revision base-revision
                                       :operations    (coerce operation-array 'list))
          (let ((state
                   (resource-observation-state-ensure
                    (tool-context-conversation context)
                    observation)))
            (tool-success
             (format nil "~A~@[~%Exact URI: ~A~]~%~A"
                     summary exact-uri (resource-item-read-result state))
             :details (list :resource-edit (list :summary (resource-tool--detail-text summary))))))
      (resource-revision-stale (condition)
        (tool-failure
         (single-operation-resource-stale-message
          resource condition :uri uri :base-revision base-revision)
         :details (resource-tool--stale-edit-details base-revision))))))

(-> resource-tool-identity (t) (values t boolean))
(defun resource-tool-identity (uri)
  "Return the resource URI and whether the caller supplied a relative path.

Encode native paths as workspace identifiers before decoding any URI escapes."
  (let ((absolute-p (and (non-empty-string-p uri)
                         (handler-case (uiop:absolute-pathname-p (uiop:parse-native-namestring uri))
                           (parse-error ()
                             nil)))))
    (if (or absolute-p (and (non-empty-string-p uri) (not (find #\: uri))))
        (values (format nil "workspace:~A" (workspace-file--encode-identifier uri)) (not absolute-p))
        (values uri nil))))

(defvar *workspace-file-mutation-lock*
  (make-recursive-lock "Autolith workspace file mutations")
  "Serialize native workspace file writes and filesystem probes for registered access.")

(-> resource-tool--resolve (resource-tool tool-context json-object) resource)
(defun resource-tool--resolve (tool context arguments)
  "Resolve the URI or path in ARGUMENTS through the resource registry under CONTEXT."
  (let ((uri      (tool-argument arguments "uri" :required t))
        (registry (resource-tool-resource-registry tool)))
    (multiple-value-bind (identity relative-p) (resource-tool-identity uri)
      (when relative-p
        (resource-tool-note "~A has no scheme, so it was read as workspace:~A." uri uri))
      ;; Channel history and exact shell-log reads do not consult scheme or child authority policy.
      (cond
        ((and (typep tool 'resource-read-tool)
              (member (resource-uri-parse identity) '("channel" "shell-log") :test #'string=))
         (cl-resources:resource-registry-resolve registry identity context))
        ((string= (resource-uri-parse identity) "workspace")
         (with-recursive-lock-held (*workspace-file-mutation-lock*)
           (resource-registry-resolve registry identity context)))
        (t
         (resource-registry-resolve registry identity context))))))

(defvar *resource-tool-notes* ':inactive
  "Notes a resource tool call collects about arguments it adjusted instead of rejecting.

Calls bind it to a list; outside them it is :INACTIVE and notes are dropped,
so direct adapter calls never accumulate notes in the global value.")

(-> resource-tool-note (string &rest t) null)
(defun resource-tool-note (control &rest arguments)
  "Record a note, formatted from CONTROL and ARGUMENTS, for the current resource tool result."
  (when (listp *resource-tool-notes*)
    (push (apply #'format nil control arguments) *resource-tool-notes*))
  nil)

(-> tool-result-append-notes (tool-result list) tool-result)
(defun tool-result-append-notes (result notes)
  "Append NOTES, oldest first, to RESULT's model-visible content."
  (when notes
    (setf (slot-value result 'content)
          (format nil "~A~%~{Note: ~A~%~}" (tool-result-content result) notes)
          (slot-value result 'native-value) nil
          (slot-value result 'native-present-p) nil))
  result)

(defmethod tool-execute
    ((tool resource-read-tool) (context tool-context) (arguments hash-table))
  "Resolve and dispatch one model-facing resource read, appending any adjustment notes."
  (let ((*resource-tool-notes* nil))
    (let ((result (resource-tool-read (resource-tool--resolve tool context arguments)
                                      tool context arguments)))
      (tool-result-append-notes result (reverse *resource-tool-notes*)))))

(defmethod tool-execute
    ((tool resource-edit-tool) (context tool-context) (arguments hash-table))
  "Resolve and dispatch one model-facing resource edit, appending any adjustment notes."
  (let ((*resource-tool-notes* nil))
    (let ((result (resource-tool-edit (resource-tool--resolve tool context arguments)
                                      tool context arguments)))
      (tool-result-append-notes result (reverse *resource-tool-notes*)))))

(defmethod tool-call-edited-lines ((tool resource-edit-tool) (context tool-context) (arguments hash-table))
  "Return the lines that the edit replaces in the resource identified by ARGUMENTS."
  (resource-edited-lines (resource-tool--resolve tool context arguments) context arguments))


;;;; -- Registry and Dispatch --

(defstruct (tool-runtime-retirement (:constructor make-tool-runtime-retirement (identity tool priority)))
  "A representative and its shared terminal cleanup. Protect completion with LOCK."
  (identity nil :read-only t)
  (tool nil :type tool :read-only t)
  (priority 0 :read-only t)
  (already-quiesced-p nil :type boolean)
  (lock (sb-thread:make-mutex :name "Tool runtime retirement") :read-only t)
  (waitqueue (sb-thread:make-waitqueue :name "Tool runtime retirement") :read-only t)
  (owner nil)
  (completed-p nil :type boolean)
  (failure nil :type (option serious-condition)))

(defvar *tool-registry-retirement-stack* nil
  "Registries with a terminal runtime cleanup on this thread's stack.")

(defclass tool-registry ()
  ((tools
    :initform (make-ordered-map :test #'equal)
    :reader   tool-registry-tool-map
    :type     ordered-map
    :documentation
    "Canonical dotted tool names mapped to tools in presentation order.")
   (sources
    :initform (make-ordered-map :test #'equal)
    :reader   tool-registry-source-map
    :type     ordered-map
    :documentation
    "Canonical dotted tool names mapped to the registration source that added them.")
   (callable-tools
    :initform      (make-hash-table :test #'equal)
    :reader        tool-registry--callable-tools
    :type          hash-table
    :documentation "Lowercase canonical names of tools callable from local Lisp.")
   (namespace-descriptions
    :initform (make-hash-table :test #'equal)
    :reader   tool-registry-namespace-descriptions
    :type     hash-table
    :documentation
    "Model-visible namespace descriptions recorded at registration.")
   (runtime-bindings
    :initform (make-hash-table :test #'eq)
    :reader   tool-registry-runtime-bindings
    :type     hash-table
    :documentation
    "Subsystem-specific bindings used to reconcile shared dynamic runtimes.")
   (resource-registry
    :initform       (make-resource-registry)
    :initarg        :resource-registry
    :reader         tool-registry-resource-registry
    :type           resource-registry
     :documentation "The per-agent registry of authority-neutral resource resolvers.")
   (resolver-sources
    :initform      (make-hash-table :test #'equal)
    :reader        tool-registry--resolver-sources
    :documentation "Sources of the resolvers registered through Autolith.")
   (initializer-cleanups
    :initform       nil
    :accessor       tool-registry--initializer-cleanups
     :documentation "Installed initializers and their optional cleanup functions, newest first.")
   (retirements
    :initform      nil
    :accessor      tool-registry--retirements
    :documentation "Pending and running retirements, in detach order. Use the extension lock.")
   (retired-p
    :initform      nil
    :accessor      tool-registry--retired-p
    :documentation "Whether final close has queued all registered runtimes. Use the extension lock."))
  (:documentation "The model-visible tools and their active dispatch objects."))

(-> tool-registry-tools (tool-registry) list)
(defun tool-registry-tools (registry)
  "Return a fresh list of REGISTRY's tools in presentation order."
  (coerce (ordered-map-values (tool-registry-tool-map registry)) 'list))

(-> tool-registry-canonical-names (tool-registry) list)
(defun tool-registry-canonical-names (registry)
  "Return REGISTRY's canonical tool names in deterministic lexical order."
  (sort (mapcar #'tool-canonical-name (tool-registry-tools registry))
        #'string<))

(-> tool-registry-capability-diff
    (tool-registry tool-registry)
    (values list list))
(defun tool-registry-capability-diff (old-registry new-registry)
  "Return deterministic added and removed tool names from OLD-REGISTRY to NEW-REGISTRY."
  (let ((old-names (tool-registry-canonical-names old-registry))
        (new-names (tool-registry-canonical-names new-registry)))
    (values
     (remove-if (lambda (name)
                  (member name old-names :test #'string=))
                new-names)
     (remove-if (lambda (name)
                  (member name new-names :test #'string=))
                old-names))))

(defgeneric tool-runtime-resume (tool registry)
  (:documentation
   "Restart TOOL's shared ephemeral runtime and reconcile REGISTRY."))

(defmethod tool-runtime-resume ((tool tool) (registry tool-registry))
  "Leave an ordinary stateless TOOL unchanged."
  (declare (ignore tool registry))
  nil)

(-> tool-registry-runtime-binding (tool-registry symbol) t)
(defun tool-registry-runtime-binding (registry key)
  "Return REGISTRY's runtime binding under KEY, or NIL."
  (gethash key (tool-registry-runtime-bindings registry)))

(-> tool-registry-bind-runtime (tool-registry symbol t) t)
(defun tool-registry-bind-runtime (registry key binding)
  "Associate BINDING with KEY in REGISTRY and return BINDING."
  (setf (gethash key (tool-registry-runtime-bindings registry)) binding))

(-> tool-registry--runtime-representatives
    (tool-registry &key (:reverse-p boolean))
    list)
(defun tool-registry--runtime-representatives (registry &key reverse-p)
  "Return one representative for every runtime in REGISTRY."
  (let ((tools
          (remove-if-not #'tool-runtime-identity
                         (tool-registry-tools registry))))
    (remove-duplicates (if reverse-p (nreverse tools) tools)
                       :key      #'tool-runtime-identity
                       :test     #'eq
                       :from-end t)))

(-> tool-registry--ordered-runtime-representatives
    (tool-registry &key (:reverse-p boolean) (:priority-p boolean))
    list)
(defun tool-registry--ordered-runtime-representatives (registry &key reverse-p priority-p)
  "Return REGISTRY runtime representatives in the requested operation order."
  (let ((representatives (tool-registry--runtime-representatives registry :reverse-p reverse-p)))
    (if priority-p
        (stable-sort representatives #'>
                     :key #'tool-runtime-close-priority)
        representatives)))

(-> tool-registry--attempt-runtime-operation (list function)
    (values list (option serious-condition)))
(defun tool-registry--attempt-runtime-operation (tools function)
  "Apply FUNCTION to TOOLS, returning successful tools and the first failure."
  (let ((completed     nil)
        (first-failure nil))
    (dolist (tool tools)
      (handler-case
          (progn
            (funcall function tool)
            (push tool completed))
        (serious-condition (condition)
          (unless first-failure
            (setf first-failure condition)))))
    (values (nreverse completed) first-failure)))

(-> tool-registry--queue-retirements (tool-registry list &key (:quiesced-tools list)) list)
(defun tool-registry--queue-retirements (registry tools &key quiesced-tools)
  "Record terminal cleanup for TOOLS in shutdown order while holding the extension lock."
  (let ((quiesced-identities (mapcar #'tool-runtime-identity quiesced-tools))
        (entries             nil))
    (dolist (tool tools)
      (when-let ((identity (tool-runtime-identity tool)))
        (let ((entry (or (find identity (tool-registry--retirements registry)
                              :key #'tool-runtime-retirement-identity :test #'eq)
                         (let ((entry (make-tool-runtime-retirement
                                       identity tool (tool-runtime-close-priority tool))))
                           (setf (tool-registry--retirements registry)
                                 (nconc (tool-registry--retirements registry) (list entry)))
                           entry))))
          (when (member identity quiesced-identities :test #'eq)
            (sb-thread:with-mutex ((tool-runtime-retirement-lock entry))
              (unless (or (tool-runtime-retirement-owner entry)
                          (tool-runtime-retirement-completed-p entry))
                (setf (tool-runtime-retirement-already-quiesced-p entry) t))))
          (pushnew entry entries :test #'eq))))
    (nreverse entries)))

(-> tool-registry--claim-retirement (tool-registry tool-runtime-retirement) boolean)
(defun tool-registry--claim-retirement (registry entry)
  "Claim ENTRY or join its owner. Do not wait recursively."
  (sb-thread:with-mutex ((tool-runtime-retirement-lock entry))
    (loop while (tool-runtime-retirement-owner entry)
          do (when (member registry *tool-registry-retirement-stack* :test #'eq)
               (return-from tool-registry--claim-retirement nil))
             (sb-thread:condition-wait (tool-runtime-retirement-waitqueue entry)
                                       (tool-runtime-retirement-lock entry)))
    (unless (tool-runtime-retirement-completed-p entry)
      (setf (tool-runtime-retirement-owner entry) (current-thread))
      t)))

(-> tool-registry--run-retirement (tool-registry tool-runtime-retirement) null)
(defun tool-registry--run-retirement (registry entry)
  "Retire ENTRY once or join its owner without holding the extension lock."
  (let ((claimed-p nil)
        (failure   nil))
    (sb-sys:without-interrupts
      (unwind-protect
           (if (setf claimed-p (sb-sys:allow-with-interrupts
                                 (tool-registry--claim-retirement registry entry)))
               (let ((*tool-registry-retirement-stack* (cons registry *tool-registry-retirement-stack*)))
                 (handler-case
                     (sb-sys:with-local-interrupts
                       (tool-runtime-retire (tool-runtime-retirement-tool entry)
                                            :already-quiesced-p (tool-runtime-retirement-already-quiesced-p entry)))
                   (serious-condition (condition)
                     (setf failure condition))))
               (sb-thread:with-mutex ((tool-runtime-retirement-lock entry))
                 (setf failure (tool-runtime-retirement-failure entry))))
        (when claimed-p
          (sb-thread:with-mutex ((tool-runtime-retirement-lock entry))
            (setf (tool-runtime-retirement-failure entry)     failure
                  (tool-runtime-retirement-completed-p entry) t
                  (tool-runtime-retirement-owner entry)       nil)
            (sb-thread:condition-broadcast (tool-runtime-retirement-waitqueue entry)))
          (with-extension-registry-transaction
            (setf (tool-registry--retirements registry)
                  (remove entry (tool-registry--retirements registry) :test #'eq))))))
    (when failure
      (error failure)))
  nil)

(-> tool-registry-quiesce-runtime-state (tool-registry) (values list (option serious-condition)))
(defun tool-registry-quiesce-runtime-state (registry)
  "Close every runtime of REGISTRY and return the quiesced tools and the first failure."
  (tool-registry--attempt-runtime-operation
   (tool-registry--ordered-runtime-representatives registry :reverse-p t :priority-p t)
   #'tool-runtime-close))

(-> tool-registry-close-runtime-state
    (tool-registry &key (:quiesced-tools list) (:secondary-p boolean)) null)
(defun tool-registry-close-runtime-state (registry &key quiesced-tools secondary-p)
  "Retire REGISTRY's runtimes, join detached retirements, and run initializer cleanups."
  (tool-registry--finish-cleanup
   (with-extension-registry-transaction
     (tool-registry--take-final-actions registry quiesced-tools))
   :secondary-p secondary-p))

(-> tool-registry-resume-runtime-state
    (tool-registry &key (:tools list))
    null)
(defun tool-registry-resume-runtime-state
    (registry &key (tools nil tools-supplied-p))
  "Restart selected quiesced runtimes in dependency order and reconcile REGISTRY."
  (let ((ordered
          (stable-sort
           (copy-list
            (if tools-supplied-p
                tools
                (tool-registry--runtime-representatives registry)))
           #'<
           :key #'tool-runtime-close-priority)))
    (multiple-value-bind (completed first-failure)
        (tool-registry--attempt-runtime-operation
         ordered
         (lambda (tool)
           (tool-runtime-resume tool registry)))
      (declare (ignore completed))
      (when first-failure
        (error first-failure))))
  nil)

(defvar *tool-registry-installing-source* nil
  "The source installing tools and resolvers as one registry contribution.")

(defvar *tool-registry-initializer-registrations* nil
  "The registry and newly registered tools and resolvers for one initializer call.")

(-> tool-registry-register
    (tool-registry tool &key (:source registration-source-designator))
    tool)
(defun tool-registry-register (registry tool &key (source (current-registration-source)))
  "Register TOOL under SOURCE and return TOOL.

The registry records each tool's source, so a plugin removes its own tools as a
group. An existing name keeps its presentation position."
  (with-extension-registry-transaction
      (let* ((name       (tool-canonical-name tool))
             (key        (string-downcase name))
             (callable-p (tool-user-callable-p tool))
             (source     (registration-source-coerce source))
             (map        (tool-registry-tool-map registry))
             (source-map (tool-registry-source-map registry))
             (index      (tool-registry--callable-tools registry))
             (previous   (ordered-map-get map name))
             (existing   (gethash key index)))
        (when (and previous
                   (or (eq registry (first *tool-registry-initializer-registrations*))
                       (and *tool-registry-installing-source*
                            (not (eq source (ordered-map-get source-map name))))))
          (error 'configuration-error
                 :message (format nil "An extension already supplies tool ~S." name)))
        (when callable-p
          (when (and existing (not (eq existing previous)))
            (error 'configuration-error
                   :message (format nil "Registered user operations repeat canonical name ~S." key)))
          (when (fboundp 'application-operation--validate-tool-registration)
            (application-operation--validate-tool-registration registry key)))
        (prog1 (ordered-map-set map name tool)
          (ordered-map-set source-map name source)
         (cond
           (callable-p
            (setf (gethash key index) tool))
           ((eq existing previous)
            (remhash key index)))
         (when (eq registry (first *tool-registry-initializer-registrations*))
           (push tool (second *tool-registry-initializer-registrations*)))
         (extension-registry--advance-generation)))))

(-> tool-registry-source (tool-registry tool) (option registration-source-designator))
(defun tool-registry-source (registry tool)
  "Return the registration source that added TOOL to REGISTRY, when present."
  (ordered-map-get (tool-registry-source-map registry)
                   (tool-canonical-name tool)))

(-> tool-registry-remove-source (tool-registry registration-source-designator) list)
(defun tool-registry-remove-source (registry source)
  "Remove every tool REGISTRY attributes to SOURCE and return the removed tools."
  (let ((source  (registration-source-coerce source))
        (removed nil))
    (tool-registry-delete-if
     registry
     (lambda (tool)
       (when (eq source (tool-registry-source registry tool))
         (push tool removed)
         t)))
    (nreverse removed)))

(-> tool-registry-register-resolver
    (tool-registry resource-resolver &key (:source registration-source-designator))
    (values resource-resolver (option resource-resolver)))
(defun tool-registry-register-resolver (registry resolver &key (source (current-registration-source)))
  "Register RESOLVER under SOURCE, returning it and the previous resolver."
  (with-extension-registry-transaction
    (let* ((resources (tool-registry-resource-registry registry))
           (scheme    (cl-resources:resource-resolver-scheme resolver))
           (sources   (tool-registry--resolver-sources registry))
           (source    (registration-source-coerce source)))
      (when (and (cl-resources:resource-registry-find resources scheme)
                 (or (eq registry (first *tool-registry-initializer-registrations*))
                     (and *tool-registry-installing-source*
                          (not (eq source (gethash scheme sources))))))
        (error 'configuration-error
               :message (format nil "An extension already supplies resource scheme ~S." scheme)))
      (multiple-value-prog1 (resource-registry-register resources resolver)
        (setf (gethash scheme sources) source)
        (when (eq registry (first *tool-registry-initializer-registrations*))
          (push resolver (third *tool-registry-initializer-registrations*)))
        (extension-registry--advance-generation)))))

(-> tool-registry--remove-resolver-source (tool-registry registration-source) null)
(defun tool-registry--remove-resolver-source (registry source)
  "Remove the resolvers registered under SOURCE."
  (let ((sources   (tool-registry--resolver-sources registry))
        (resources (tool-registry-resource-registry registry)))
    (maphash (lambda (scheme owner)
               (when (eq owner source)
                 (cl-resources:resource-registry-unregister resources scheme)
                 (remhash scheme sources)))
             sources))
  nil)

(-> tool-registry-delete-if (tool-registry function) tool-registry)
(defun tool-registry-delete-if (registry predicate)
  "Delete every tool satisfying PREDICATE from REGISTRY and return REGISTRY."
  (with-extension-registry-transaction
    (let ((map        (tool-registry-tool-map registry))
          (source-map (tool-registry-source-map registry))
          (index      (tool-registry--callable-tools registry)))
      (unwind-protect
           (ordered-map-map
            (lambda (name tool)
              (when (funcall predicate tool)
                (let* ((removed (ordered-map-delete map name))
                       (key     (string-downcase name)))
                  (when removed
                    (ordered-map-delete source-map name)
                    (when (eq removed (gethash key index))
                      (remhash key index))))))
            map)
        (extension-registry--advance-generation))))
  registry)

(-> tool-registry-find (tool-registry string string) (option tool))
(defun tool-registry-find (registry namespace name)
  "Return the tool named NAMESPACE.NAME from REGISTRY, or NIL."
  (ordered-map-get (tool-registry-tool-map registry)
                   (format nil "~A.~A" namespace name)))

(-> tool-registry-resolve (tool-registry string) (option tool))
(defun tool-registry-resolve (registry name)
  "Resolve NAME as a canonical name or a unique display alias in REGISTRY.

Canonical names take precedence. Return NIL for a missing or ambiguous alias."
  (or (ordered-map-get (tool-registry-tool-map registry) name)
      (let ((matches (remove-if-not
                      (lambda (tool) (string= name (tool-display-name tool)))
                      (tool-registry-tools registry))))
        (and (null (rest matches)) (first matches)))))

(-> tool-context-execution-runtime (tool-context) t)
(defun tool-context-execution-runtime (context)
  "Return CONTEXT's shared inspectable execution runtime, or NIL when absent."
  (let ((registry (tool-context-registry context)))
    (and (typep registry 'tool-registry)
         (tool-registry-runtime-binding registry 'task-orchestrator))))

(-> tool-recursive-inference-p (string) boolean)
(defun tool-recursive-inference-p (name)
  "Return true when canonical tool NAME denotes recursive inference work."
  (not (null (member name '("rlm.infer" "rlm.map" "rlm.complete")
                     :test #'string=))))

(defgeneric tool-execution-activity-callback (runtime)
  (:documentation
   "Capture the current execution's bounded activity reporter, if available.

Call from inside the operation. The returned callback may be shared with
nested workers and accepts only compact, content-free phase descriptions."))

(defmethod tool-execution-activity-callback ((runtime null))
  "Return no reporter when executing without a session job runtime."
  nil)

(defgeneric tool-execution-invoke
    (runtime parent
     &key tool-name description summary operation-function async-p parent-call-id abandon-function)
  (:documentation
   "Run one operation synchronously or through inspectable RUNTIME.

Call ABANDON-FUNCTION on failure or cancellation, including cancellation before execution."))

(defmethod tool-execution-invoke
    ((runtime null) parent
     &key tool-name description summary operation-function async-p parent-call-id abandon-function)
  "Run directly when no session execution runtime is available."
  (declare (ignore runtime parent tool-name description summary parent-call-id abandon-function))
  (when async-p
    (error 'tool-error
           :message
           "Asynchronous execution requires the active session job runtime."))
  (funcall operation-function))

(-> tool-registry-provider-schemas
    (tool-registry &key (:canonical-names (option list)) (:tools list))
    vector)
(defun tool-registry-provider-schemas
    (registry &key (canonical-names nil canonical-names-supplied-p)
                   (tools (tool-registry-tools registry)))
  "Group TOOLS from REGISTRY into provider schemas, optionally filtered by name."
  (cl-llm-provider-api:provider-group-tool-schemas
   (if canonical-names-supplied-p
       (remove-if-not
        (lambda (tool)
          (member (tool-canonical-name tool) canonical-names :test #'string=))
        tools)
       tools)
   :namespace-function   #'tool-namespace
   :schema-function      #'tool-provider-schema
   :description-function (lambda (namespace)
                           (tool-namespace-description registry namespace))))

(-> function-call-canonical-name (json-object) string)
(defun function-call-canonical-name (call)
  "Return the dotted or bare canonical name carried by function CALL."
  (cl-llm-provider-api:provider-call-canonical-name call))


;;;; -- Argument Name Correction --

;; Some tool-call training data spells parameter names with underscores even
;; when the tool schema declares the hyphenated spelling, so a model can only
;; emit "start_line" for a declared "start-line".  These helpers rewrite such
;; names to the declared spelling before the argument diagnostic runs, so the
;; call executes instead of being rejected.

(-> tool--schema-branches (json-object) list)
(defun tool--schema-branches (node)
  "Return the oneOf and anyOf alternative schemas declared by NODE."
  (let ((branches nil))
    (dolist (key '("oneOf" "anyOf"))
      (let ((alternatives (json-get node key)))
        (when (vectorp alternatives)
          (loop for branch across alternatives
                when (json-object-p branch)
                  do (push branch branches)))))
    (nreverse branches)))

(-> tool--schema-properties (json-object) list)
(defun tool--schema-properties (schema)
  "Return the properties declared by SCHEMA and its oneOf/anyOf branches.

Each element is a cons of the declared name and its subschema."
  (let ((properties nil))
    (labels ((collect (node)
               (let ((declared (json-get node "properties")))
                 (when (json-object-p declared)
                   (maphash (lambda (name subschema)
                              (push (cons name subschema) properties))
                            declared)))
               (dolist (branch (tool--schema-branches node))
                 (collect branch))))
      (when (json-object-p schema)
        (collect schema)))
    (nreverse properties)))

(-> tool--integer-schema-p (t) boolean)
(defun tool--integer-schema-p (schema)
  "Return true when SCHEMA declares the JSON integer type alone."
  (and (json-object-p schema)
       (equal (json-get schema "type") "integer")
       t))

(-> tool--decimal-integer-text-p (string) boolean)
(defun tool--decimal-integer-text-p (text)
  "Return true when TEXT is one plain decimal integer and nothing else."
  (let ((start (if (and (plusp (length text))
                        (member (char text 0) '(#\+ #\-) :test #'char=))
                   1
                   0)))
    (and (< start (length text))
         (loop for index from start below (length text)
               always (digit-char-p (char text index)))
         t)))

(-> tool--boolean-schema-p (t) boolean)
(defun tool--boolean-schema-p (schema)
  "Return true when SCHEMA declares the JSON boolean type alone."
  (and (json-object-p schema)
       (equal (json-get schema "type") "boolean")
       t))

(-> tool--declared-boolean (string) t)
(defun tool--declared-boolean (text)
  "Return TEXT as a JSON boolean when it spells one, else TEXT unchanged."
  (cond
    ((string= text "true")
     t)
    ((string= text "false")
     (json-false))
    (t
     text)))

(-> tool--declared-scalar (t t) t)
(defun tool--declared-scalar (schema value)
  "Return VALUE in the JSON type SCHEMA declares when its text form is exact.

A transport can carry a declared integer as decimal text or a declared boolean
as its JSON spelling. Accept those spellings so the call executes, and leave
every other value unchanged so a malformed value still reaches the argument
diagnostic."
  (cond
    ((and (stringp value)
          (tool--integer-schema-p schema)
          (tool--decimal-integer-text-p value))
     (parse-integer value))
    ((and (stringp value) (tool--boolean-schema-p schema))
     (tool--declared-boolean value))
    (t
     value)))

(-> tool--corrected-value (t t) t)
(defun tool--corrected-value (schema value)
  "Return VALUE corrected against SCHEMA.

A declared name accepts its underscore spelling, a declared integer accepts its
own decimal text, and a declared boolean accepts its JSON spelling."
  (cond
    ((and (json-object-p schema) (json-object-p value))
     (tool--corrected-object (tool--schema-properties schema) value))
    ((and (json-object-p schema) (vectorp value) (not (stringp value)))
     (let ((items (json-get schema "items")))
       (if (json-object-p items)
           (map 'simple-vector (lambda (element) (tool--corrected-value items element)) value)
           value)))
    (t
     (tool--declared-scalar schema value))))

(-> tool--corrected-object (list json-object) json-object)
(defun tool--corrected-object (properties object)
  "Return OBJECT with underscore-spelled names corrected against PROPERTIES.

Each element of PROPERTIES is a cons of a declared name and its subschema.
An underscore spelling is renamed only when the hyphenated spelling is
declared and absent from OBJECT; when both spellings arrive, the declared
one wins and the duplicate is dropped."
  (let* ((result (json-object-copy object))
         (keys   (loop for key being the hash-keys of object collect key)))
    (dolist (key keys)
      (unless (assoc key properties :test #'string=)
        (let ((candidate (substitute #\- #\_ key)))
          (when (and (not (string= candidate key))
                     (assoc candidate properties :test #'string=))
            (remhash key result)
            (unless (nth-value 1 (gethash candidate object))
              (setf (gethash candidate result) (gethash key object)))))))
    (dolist (key (loop for key being the hash-keys of result collect key))
      (let ((entry (assoc key properties :test #'string=)))
        (when entry
          (setf (gethash key result)
                (tool--corrected-value (rest entry) (gethash key result))))))
    result))

(-> tool--corrected-arguments (json-object json-object) json-object)
(defun tool--corrected-arguments (schema arguments)
  "Return ARGUMENTS with underscore-spelled names corrected against SCHEMA."
  (if (json-object-p arguments)
      (tool--corrected-object (tool--schema-properties schema) arguments)
      arguments))

(-> tool--argument-problem (tool json-object) (option tool-result))
(defun tool--argument-problem (tool arguments)
  "Project a provider argument diagnostic into a tool mechanics result."
  (let* ((schema (tool-parameters tool))
         (diagnostic
           (cl-llm-provider-api:provider-schema-argument-diagnostic
            schema arguments
            :allowed-extra-names (when (tool-correction-metadata-p tool)
                                   '("corrects_previous")))))
    (when diagnostic
      (let* ((code        (cl-llm-provider-api:provider-argument-diagnostic-code diagnostic))
             (names       (cl-llm-provider-api:provider-argument-diagnostic-names diagnostic))
             (suggestions (cl-llm-provider-api:provider-argument-diagnostic-suggestions diagnostic))
             (reports     (if (eq code ':unknown-arguments)
                              (mapcar (lambda (name)
                                        (let ((suggestion (rest (assoc name suggestions :test #'equal))))
                                          (if suggestion

                                              (format nil "~A (did you mean ~A?)" name suggestion)
                                              name))) names)
                              names))
             (retry       (cl-llm-provider-api:provider-schema-argument-retry schema arguments diagnostic)))
        (tool-mechanics
         (format nil "Tool ~A was not executed because ~A: ~{~A~^, ~}.~%Call skeleton: ~A"
                 (tool-canonical-name tool)
                 (if (eq code ':unknown-arguments)
                     "it received unknown arguments"
                     "required arguments are missing")
                 reports
                 (json-encode (json-object "namespace" (tool-namespace tool)
                                           "name" (tool-name tool)
                                           "arguments" retry)))
         :code code)))))

(defgeneric tool-decode-native-arguments (tool arguments)
  (:documentation
   "Detach native ARGUMENTS with TOOL's decoding policy.
Custom textual decoders receive encoded input unless they specialize this protocol."))

(defmethod tool-decode-native-arguments ((tool tool) arguments)
  "Normalize the default decoder's input; preserve custom textual decoding."
  (let* ((decoder #'tool-decode-arguments)
         (methods (compute-applicable-methods decoder (list tool "")))
         (default (find-method decoder nil (list (find-class 'tool) (find-class 't)))))
    (if (and (null (rest methods)) (eq (first methods) default))
        (json-normalize arguments)
        (tool-decode-arguments tool (json-encode arguments)))))

(-> tool-registry--only-named (tool-registry string) (option tool))
(defun tool-registry--only-named (registry name)
  "Return the single tool called NAME across namespaces, when unique.

Some Chat Completions models echo only the bare half of an advertised
tool name; a unique bare name still dispatches, while an ambiguous one
signals with the candidate canonical names."
  (let ((matches (remove-if-not (lambda (tool)
                                  (string= (tool-name tool) name))
                                (tool-registry-tools registry))))
    (cond
      ((null matches)
       nil)
      ((rest matches)
       (error 'tool-error
              :message
              (format nil "Ambiguous tool name ~A: use one of ~{~A~^, ~}."
                      name (mapcar #'tool-canonical-name matches))))
      (t
       (first matches)))))

(-> tool-registry--execute-call
    (tool-registry json-object tool-context &key (:native-p boolean))
    tool-result)
(defun tool-registry--execute-call (registry call context &key native-p)
  "Validate and execute CALL, selecting native decoding only for internal callers."
  (let* ((namespace      (json-get call "namespace"))
         (name           (json-get call "name"))
         (canonical-name (function-call-canonical-name call))
         (*tool-result-overflow-function*
           (lambda (text)
             (tool--spill-result-text context canonical-name text))))
    (handler-case
        (progn
          (unless (non-empty-string-p name)
            (error 'tool-error
                   :message "The provider returned a function call without a tool name."))
          (let ((tool (if (non-empty-string-p namespace)
                          (tool-registry-find registry namespace name)
                          (tool-registry--only-named registry name))))
            (unless tool
              (error 'tool-error
                     :message (format nil "Unknown tool ~A." canonical-name)))
            (when (typep tool 'web-run-tool)
              (web--search-route context))
            (let* ((source
                    (if native-p
                        (multiple-value-bind (value present-p) (gethash "arguments" call)
                          (if present-p value (json-object)))
                        (or (json-get call "arguments") "{}")))
                   (arguments (if native-p
                                  (tool-decode-native-arguments tool source)
                                  (tool-decode-arguments tool source))))
              (unless (json-object-p arguments)
                (error 'tool-error
                       :message (format nil "Arguments for ~A are not a JSON object."
                                        canonical-name)))
              (setf arguments (tool--corrected-arguments (tool-parameters tool) arguments))
              (let ((problem (tool--argument-problem tool arguments)))
                (if problem
                    problem
                    (progn
                      (when (tool-correction-metadata-p tool)
                        (multiple-value-bind (value present-p) (gethash "corrects_previous" arguments)
                          (when (and present-p (not (or (json-true-p value) (json-false-p value))))
                            (error 'tool-error
                                              :message "corrects_previous must be a boolean."))
                          (when *telemetry-tool-capture-p*
                            (setf *telemetry-tool-corrects-previous-p* (and present-p (json-true-p value))))
                          (remhash "corrects_previous" arguments)))
                      (when *telemetry-tool-capture-p* (setf *telemetry-tool-arguments* arguments))
                      (tool-execute-with-contracts tool context arguments)))))))
      (active-image-corruption (condition)
        (error condition))
      (error (condition)
        (tool-failure
         (format nil "~A failed: ~A" canonical-name condition)
         :code     (tool-failure-code condition)
         :details  (cond
                     ((typep condition 'self-correctable-error)
                      (list :evaluation (self-correctable-error-sections condition)))
                     ((string= canonical-name "shell.run")
                      (list :shell-invocation-diagnostic-p t)))
         :denied-p (typep condition '(or tool-authority-denied command-authorization-unavailable)))))))

(-> tool-registry-execute-call
    (tool-registry json-object tool-context)
    tool-result)
(defun tool-registry-execute-call (registry call context)
  "Validate and execute one textual provider function CALL through REGISTRY."
  (tool-registry--execute-call registry call context))

(-> tool-registry-execute-native-call
    (tool-registry json-object tool-context)
    tool-result)
(defun tool-registry-execute-native-call (registry call context)
  "Execute internal CALL through the shared registry path with detached arguments."
  (tool-registry--execute-call registry call context :native-p t))
