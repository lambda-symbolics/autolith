(in-package #:autolith)

;;;; -- Resource Failure Integration --

(defmethod tool-failure-code ((condition resource-access-denied))
  "Expose generic authority denials through the tool transport."
  ':access-denied)

(defmethod tool-failure-code ((condition platform-error))
  "Retain portable filesystem failure reasons without exposing paths or reports."
  (cond ((platform-permission-error-code-p *platform* (platform-error-code condition))
         ':os-permission-denied)
        ((eq (platform-error-reason condition) ':missing)
         ':not-found)
        (t
         ':file-error)))

(defmethod tool-failure-code ((condition file-operation-failed))
  "Classify exact-file failures before their condition details are discarded."
  (cond ((platform-permission-error-code-p *platform* (file-operation-failed-code condition))
         ':os-permission-denied)
        ((eq (file-operation-failed-reason condition) ':missing)
         ':not-found)
        (t
         ':file-error)))

(defmethod tool-failure-code ((condition resource-operation-unsupported))
  "Expose generic unsupported operations through the tool transport."
  ':operation-unsupported)


;;;; -- Resource Protocol --

(defparameter *resource-edit-kinds*
  '(:replace-lines :delete-lines :insert-before :insert-after :replace-empty
    :agenda-add :agenda-update :agenda-remove
    :fact-remember :fact-replace :fact-forget
    :papercut-close)
  "The operations a resource edit names with its op, each spelled as its lower-case name.")

(-> resource-edit-kind (t) (option keyword))
(defun resource-edit-kind (name)
  "Return the edit kind that NAME, an operation's op, spells, or NIL when it spells none."
  (and (stringp name)
       (find name *resource-edit-kinds*
             :test (lambda (name kind) (string= name (string-downcase kind))))))

(defparameter *resource-readable-schemes* nil
  "Optional exact URI schemes permitted during one restricted tool call.")

(defclass read-only-resource (resource)
  ()
  (:documentation "An Autolith resource that supports reading but not editing."))

(defclass resource-observation-state ()
  ((alias
    :initarg       :alias
    :reader        resource-observation-state-alias
    :type          non-empty-string
    :documentation "The short opaque revision alias visible to the model.")
   (observation
    :initarg       :observation
    :reader        resource-observation-state-observation
    :type          resource-observation
    :documentation "The complete internal observation represented by the alias."))
  (:documentation "Conversation-local state for one model-visible resource observation."))

(defmethod resource-observation-state-weight
    (alias (state resource-observation-state))
  "Charge no retained workspace bytes for a general resource observation."
  (declare (ignore alias state))
  0)

(-> resource-observation-state-new-alias (fifo-cache) non-empty-string)
(defun resource-observation-state-new-alias (states)
  "Return a fresh opaque alias not present in resource observation STATES."
  (loop for candidate = (format nil "R~A"
                                (subseq (daemon-random-token) 0 16))
        unless (nth-value 1 (fifo-cache-get states candidate))
          return candidate))

(-> resource-observation-state-find
    (fifo-cache non-empty-string t)
    (option resource-observation-state))
(defun resource-observation-state-find (states alias class)
  "Return ALIAS from STATES only when it is an instance of CLASS."
  (multiple-value-bind (state present-p)
      (fifo-cache-get states alias)
    (and present-p (typep state class) state)))

(defgeneric resource-observation-state-family-and-key (observation)
  (:documentation
   "Return OBSERVATION's state class and exact retention-equivalence key."))

(defgeneric resource-observation-state-merge (state observation &rest initargs)
  (:documentation "Merge family INITARGS into equivalent retained STATE.")
  (:method ((state resource-observation-state)
            (observation resource-observation) &rest initargs)
    "Return STATE unchanged without retaining additional metadata."
    (declare (ignore observation initargs))
    state))

(defgeneric resource-observation-state-maximum (state)
  (:documentation
   "Return the maximum conversation-local observations retained for STATE's family."))

(defgeneric resource-observation-state-trim-storage (conversation state)
  (:documentation "Apply family storage limits after retaining STATE in CONVERSATION.")
  (:method ((conversation conversation) (state resource-observation-state))
    "Apply no additional storage limit to a general observation STATE."
    (declare (ignore conversation state))
    nil))

(-> resource-observation-state-ensure
    (conversation resource-observation &rest t)
    resource-observation-state)
(defun resource-observation-state-ensure (conversation observation &rest initargs)
  "Return CONVERSATION's retained state for OBSERVATION, creating it if needed.
Use family-specific INITARGS to create or merge the state. Reusing an
observation preserves its alias and makes it the newest state in its family."
  (with-recursive-lock-held
      ((conversation-resource-observation-lock conversation))
    (multiple-value-bind (family key)
        (resource-observation-state-family-and-key observation)
      (let* ((states
               (conversation-resource-observations conversation))
             (matching
               (nth-value
                1
                (fifo-cache-find-if
                 (lambda (alias state)
                   (declare (ignore alias))
                   (and (typep state family)
                        (equal key
                               (nth-value
                                1
                                (resource-observation-state-family-and-key
                                 (resource-observation-state-observation state))))))
                 states))))
        (when matching
          ;; A reread is the model's newest view; keep it from being evicted next.
          (fifo-cache-move-to-back states (resource-observation-state-alias matching))
          (return-from resource-observation-state-ensure
            (apply #'resource-observation-state-merge
                   matching observation initargs)))
        (let* ((alias   (resource-observation-state-new-alias states))
               (state   (apply #'make-instance family
                               :alias alias :observation observation initargs))
               (family-state-p
                 (lambda (candidate-alias candidate)
                   (declare (ignore candidate-alias))
                   (typep candidate family)))
               (maximum (resource-observation-state-maximum state)))
          (fifo-cache-put states alias state)
          (loop while (> (fifo-cache-count-if family-state-p states) maximum)
                do (fifo-cache-delete-first-if family-state-p states))
          (resource-observation-state-trim-storage conversation state)
          state)))))

(-> resource-snapshot-digest
    ((simple-array (unsigned-byte 8) (*)) string)
    non-empty-string)
(defun resource-snapshot-digest (key content)
  "Return a keyed full SipHash digest for exact UTF-8 CONTENT."
  (let ((mac (make-mac ':siphash key :digest-length 16)))
    (update-mac mac (utf8-string-to-octets content))
    (string-upcase (ironclad:byte-array-to-hex-string (produce-mac mac)))))

(-> resource-readable-snapshot-digest
    ((simple-array (unsigned-byte 8) (*)) list)
    non-empty-string)
(defun resource-readable-snapshot-digest (key snapshot)
  "Return a keyed digest for the printed exact SNAPSHOT structure.

Strings print the same whatever their element type: SBCL's readable syntax
sets base strings apart, and Windows namestrings and environment values are
often base strings while the same text built elsewhere is not."
  (resource-snapshot-digest
   key
   (with-standard-io-syntax
     (let ((*print-readably* nil))
       (prin1-to-string snapshot)))))

(defgeneric resource-whole-text (resource context &key maximum-bytes tool-name)
  (:documentation
   "Return RESOURCE's complete current text under CONTEXT for a whole-text consumer.

Whole-text consumers may accept more text than editing observations retain.
Implementations may read without establishing an editing observation.
MAXIMUM-BYTES limits the accepted UTF-8 byte count; TOOL-NAME identifies the
consumer in errors."))

(defmethod resource-whole-text (resource context &key maximum-bytes tool-name)
  "Return RESOURCE's ordinary observation text within the consumer's UTF-8 limit."
  (let ((content (resource-observation-content (resource-observe resource context))))
    (when (and (stringp content)
               (> (utf8-string-length content) maximum-bytes))
      (error 'tool-error
             :message   (format nil "Resource ~A exceeds the ~:D-byte whole-text limit for ~A."
                                (resource-uri resource) maximum-bytes tool-name)
             :tool-name tool-name))
    content))

(defgeneric resource-context-child-agent-p (context)
  (:documentation "Return true when CONTEXT executes a task child agent."))

(defmethod resource-context-child-agent-p (context)
  "Treat unknown contexts as non-child contexts."
  (declare (ignore context))
  nil)

(defgeneric resource-resolver-read-documentation (resolver)
  (:documentation
   "Return the resource.read sentences documenting RESOLVER's scheme, or NIL."))

(defmethod resource-resolver-read-documentation ((resolver resource-resolver))
  "Document nothing for a scheme without model-facing reads."
  (declare (ignore resolver))
  nil)

(defgeneric resource-resolver-edit-documentation (resolver)
  (:documentation
   "Return the resource.edit sentences documenting RESOLVER's scheme, or NIL."))

(defmethod resource-resolver-edit-documentation ((resolver resource-resolver))
  "Document nothing for a read-only scheme."
  (declare (ignore resolver))
  nil)

(defgeneric resource-resolver-edit-schema (resolver)
  (:documentation
   "Return the operation names and a property list of names and JSON schemas as two values.
The contributions are read-only. Return NIL for both values for a read-only scheme."))

(defmethod resource-resolver-edit-schema ((resolver resource-resolver))
  "Return no edit operations or properties."
  (declare (ignore resolver))
  (values nil nil))

(-> resource-registry-edit-operation-schema (resource-registry) json-object)
(defun resource-registry-edit-operation-schema (registry)
  "Return one closed operation schema from the resolvers in REGISTRY."
  (let ((seen-names (make-hash-table :test #'equal))
        (names      nil)
        (properties (json-object "op" nil)))
    (dolist (scheme (cl-resources:resource-registry-schemes registry))
      (let ((resolver (cl-resources:resource-registry-find registry scheme)))
        (when resolver
          (multiple-value-bind (operations fields) (resource-resolver-edit-schema resolver)
            (dolist (name operations)
              (unless (gethash name seen-names)
                (setf (gethash name seen-names) t)
                (push name names)))
            (loop for (name schema) on fields by (alexandria:curry #'nthcdr 2)
                  do (multiple-value-bind (previous present-p) (gethash name properties)
                       (if present-p
                           (unless (and (not (string= name "op"))
                                        (json-value-equal-p previous schema))
                             (error 'tool-error
                                    :tool-name "resource.edit"
                                    :message   (format nil "Conflicting resource.edit property ~S from scheme ~S."
                                                       name scheme)))
                           (setf (gethash name properties) schema))))))))
    (setf (gethash "op" properties)
          (if names
              (cl-llm-provider-api:provider-enum-schema (nreverse names))
              (json-object "type" "string")))
    (tool-object-schema properties '("op"))))

(-> resource-registry-documentation (resource-registry function) string)
(defun resource-registry-documentation (registry documentation-function)
  "Compose resource tool descriptions by joining DOCUMENTATION-FUNCTION's sentences
for REGISTRY's resolvers in scheme order."
  (format nil "~{~A~^ ~}"
          (loop for scheme in (cl-resources:resource-registry-schemes registry)
                for text = (funcall documentation-function
                                    (cl-resources:resource-registry-find registry scheme))
                when text
                  collect text)))

(-> resource-registry-resolve (resource-registry t t) resource)
(defun resource-registry-resolve (registry uri context)
  "Resolve URI within the current read-frame scheme restriction."
  (cl-resources:resource-registry-resolve
   registry uri context
   :before-resolve
   (lambda (scheme resolver)
     (declare (ignore resolver))
     (when (and *resource-readable-schemes*
                (not (member scheme *resource-readable-schemes* :test #'string=)))
       (error 'resource-access-denied :uri uri)))))
