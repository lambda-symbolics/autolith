(in-package #:autolith)

;;;; -- Fact Resources --

(defparameter *fact-resource-maximum-observations* 16
  "The maximum number of fact observations retained per conversation.")

(defvar *fact-resource-digest-key* (random-data 16)
  "The process-local key identifying exact fact snapshots.")

(defclass fact-resource (resource)
  ((identifier :initarg       :identifier
               :reader        fact-resource-identifier
               :type          non-empty-string
               :documentation "The collection name or case-sensitive fact ID.")
   (kind       :initarg       :kind
               :reader        fact-resource-kind
               :type          keyword
               :documentation "The selected scope, exact item or knowledge view.")
   (knowledge-p :initarg       :knowledge-p
                :reader        fact-resource-knowledge-p
                :type          boolean
                :documentation "Whether this resource offers symbolic knowledge operations."))
  (:documentation "A revisioned fact collection, exact item or related knowledge view."))

(defclass fact-resolver (resource-resolver)
  ((knowledge-p :initarg       :knowledge-p
                :initform      t
                :reader        fact-resolver-knowledge-p
                :type          boolean
                :documentation "Whether symbolic knowledge operations and side views are offered."))
  (:documentation "Resolve resources in the fact: scheme."))

(defclass fact-observation (resource-observation)
  ((identifier :initarg       :identifier
               :reader        fact-observation-identifier
               :type          non-empty-string
               :documentation "The collection name or exact fact ID observed.")
   (snapshot   :initarg       :snapshot
               :reader        fact-observation-snapshot
               :type          list
               :documentation "The detached structural snapshot for revision comparison."))
  (:documentation "An exact rendered and structural fact snapshot."))

(defclass fact-observation-state (resource-observation-state)
  ()
  (:documentation "One conversation-local observation of a fact resource."))

(defmethod resource-observation-state-family-and-key ((observation fact-observation))
  "Return the fact state family and structural snapshot key."
  (values 'fact-observation-state (list (resource-observation-uri observation)
                                       (resource-observation-revision observation)
                                       (fact-observation-snapshot observation)
                                       (resource-observation-metadata observation))))

(defmethod resource-observation-state-class ((resource fact-resource))
  "Return the fact observation-state class."
  (declare (ignore resource))
  'fact-observation-state)

(defmethod resource-item-identity ((resource fact-resource))
  "Return the collection name or stable fact ID."
  (fact-resource-identifier resource))

(defmethod resource-observation-identity ((observation fact-observation))
  "Return the collection name or stable fact ID observed."
  (fact-observation-identifier observation))

(defmethod resource-observation-state-maximum ((state fact-observation-state))
  "Return the configured fact observation limit."
  (declare (ignore state))
  *fact-resource-maximum-observations*)


;;;; -- Participant Authority --

(-> fact-resource--principal (tool-context) (values (option string) boolean))
(defun fact-resource--principal (context)
  "Return the durable owner and shared-write authority carried by CONTEXT.

Local user calls without an agent retain shared access. For an agent, use the
registered participant ID as the owner. Shared writes by agents require that
registration regardless of parentage."
  (let ((agent (tool-context-agent context)))
    (if (null agent)
        (values nil t)
        (let* ((identity    (and (typep agent 'agent)
                               (slot-boundp agent 'participant-state)
                               (participant-state-identity (agent-participant-state agent))))
               (world       (and identity (world-load (tool-context-configuration context))))
               (participant (and (typep identity 'participant)
                                 (world-participant-find world (participant-identifier identity)))))
          (if (and participant (eq (participant-kind participant) ':agent))
              (values (participant-identifier participant) t)
              (values nil nil))))))

(-> fact-resource--collection-p (fact-resource) boolean)
(defun fact-resource--collection-p (resource)
  "Return true when RESOURCE lists facts."
  (and (member (fact-resource-kind resource) '(:all :relevant :workspace :global :personal)) t))

(defmethod resource-capabilities ((resource fact-resource) (context tool-context))
  "Expose edits only in the requesting participant's ownership domain."
  (multiple-value-bind (owner shared-write-p) (fact-resource--principal context)
    (let ((*fact-owner* owner))
      (if (case (fact-resource-kind resource)
            (:personal
             owner)
            ((:relevant :workspace :global)
             shared-write-p)
            (:item
             (let ((fact (fact-find (tool-context-configuration context)
                                    (fact-resource-identifier resource))))
               (and fact (if (eq (fact-scope fact) ':personal) owner shared-write-p)))))
          '(:read :edit)
          '(:read)))))

(-> fact-resource--call-with-context (fact-resource tool-context function) t)
(defun fact-resource--call-with-context (resource context function)
  "Call FUNCTION under CONTEXT's durable participant identity."
  (let ((*fact-owner* (fact-resource--principal context)))
    (when (and (eq (fact-resource-kind resource) ':personal) (null *fact-owner*))
      (error 'resource-access-denied :uri (resource-uri resource)))
    (funcall function)))

(defmethod resource-observe :around ((resource fact-resource) (context tool-context))
  "Confine observation and dependent notices to the requesting participant."
  (fact-resource--call-with-context resource context (lambda () (call-next-method))))

(defmethod resource-tool-read :around
    ((resource fact-resource) (tool resource-read-tool) (context tool-context) (arguments hash-table))
  "Confine filtered reads to the requesting participant."
  (fact-resource--call-with-context resource context (lambda () (call-next-method))))

(defmethod resource-tool-edit :around
    ((resource fact-resource) (tool resource-edit-tool) (context tool-context) (arguments hash-table))
  "Check write authority before validation or source capture."
  (unless (member ':edit (resource-capabilities resource context))
    (error 'resource-access-denied :uri (resource-uri resource)))
  (fact-resource--call-with-context resource context (lambda () (call-next-method))))


;;;; -- URI Resolution --

(defmethod resource-resolver-read-documentation ((resolver fact-resolver))
  "Document the fact resource scheme."
  (format nil "Use fact:relevant, fact:workspace, fact:global, fact:personal, fact:all or fact:id/<percent-encoded-stable-id>. Use query and max-results for collections.~:[~; Catalogs: fact:predicates, fact:rules, fact:contracts, fact:procedures and fact:diagnoses. Use query for a name fragment or NAME SCOPE [vN] [STATE]. Use fact:changes for changes.~]"
          (fact-resolver-knowledge-p resolver)))

(defmethod resource-resolver-edit-documentation ((resolver fact-resolver))
  "Document canonical fact operations."
  (let ((knowledge-p (fact-resolver-knowledge-p resolver)))
    (format nil "Use fact-assert on writable fact collections~:[ with content~; with content, predicate and arguments, or both~]. On exact fact:id/ URIs, send one fact-replace or fact-retract.~:[~; Use fact:relevant for definitions and retirements.~]"
            knowledge-p knowledge-p)))

(defmethod resource-resolver-edit-schema ((resolver fact-resolver))
  "Return the fact operations and properties for the knowledge mode of RESOLVER."
  (let ((operations '("fact-assert" "fact-replace" "fact-retract"))
        (properties
          (load-time-value
           (let ((string (json-object "type" "string")))
             (list "content" string "id" string "title" string "reason" string
                   "tags" (json-object "type" "array" "maxItems" *fact-tag-count-limit*
                                       "items" (json-object "type" "string" "minLength" 1 "maxLength" *fact-tag-limit*))
                   "scope" (cl-llm-provider-api:provider-enum-schema '("personal" "global" "workspace"))
                   "sources" (json-object "type" "array" "maxItems" *fact-source-count-limit*
                                          "items" (tool-object-schema
                                                   (json-object "file" string "url" string "user" string "quote" string)
                                                   nil))))
           t)))
    (if (fact-resolver-knowledge-p resolver)
        (values (append operations '("predicate-define" "predicate-retire" "rule-define" "contract-define"
                                     "contract-retire" "diagnosis-retire"))
                (append properties
                        (load-time-value
                         (let* ((string (json-object "type" "string"))
                                (array  (json-object "type" "array" "items" (json-object)))
                                (basis  (cl-llm-provider-api:provider-enum-schema
                                          '("observation" "user-assertion" "assumption" "model-proposal"))))
                           (list "premises" array "predicate" string "arguments" array
                                 "key" (json-object "type" "array" "items" string)
                                 "template" string "description" string "guards" array "bindings" array
                                 "conclusion" array
                                 "predicates" (json-object "type" "array" "items" (json-object "type" "object"))
                                 "tool" string "when" (json-object "type" "object")
                                 "requires" array "effects" array "observes" array
                                 "accepts" (json-object "type" "array" "items" basis)
                                 "negated" (json-object "type" "boolean")
                                 "basis" basis "valid-from" string "valid-until" string "support" string))
                         t)))
        (values operations
                (append properties
                        (load-time-value
                         (list "premises" (json-object "type" "array" "items" (json-object "type" "string")
                                                       "maxItems" *fact-premise-count-limit*))
                         t))))))

(defmethod resource-resolver-resolve
    ((resolver fact-resolver) identifier (context tool-context))
  "Resolve scoped collections, exact case-sensitive IDs, and knowledge views."
  (declare (ignore context))
  (let* ((knowledge-p (fact-resolver-knowledge-p resolver))
         (collection  (find identifier '(:all :relevant :workspace :global :personal)
                            :key (lambda (kind) (string-downcase (symbol-name kind))) :test #'string=))
         (view        (and knowledge-p
                          (find identifier '(:predicates :rules :contracts :procedures :diagnoses :changes)
                                 :key (lambda (kind) (string-downcase (symbol-name kind))) :test #'string=))))
    (cond
      ((or collection view)
       (make-instance 'fact-resource :uri (format nil "fact:~A" identifier)
                      :identifier identifier :kind (or collection view) :knowledge-p knowledge-p))
      ((uiop:string-prefix-p "id/" identifier)
       (let ((id (resource-item-decode-identifier "fact" "fact" (subseq identifier 3))))
         (make-instance 'fact-resource :uri (resource-item-uri "fact" id)
                        :identifier id :kind ':item :knowledge-p knowledge-p)))
      (t
       nil))))


;;;; -- Fact Presentation --

(-> fact-resource--scope-label (fact) string)
(defun fact-resource--scope-label (fact)
  "Return a concise scope label without disclosing a private owner ID."
  (case (fact-scope fact)
    (:workspace
     (format nil "workspace ~A" (fact-workspace fact)))
    (:global
     "global")
    (:personal
     "personal")))

(-> fact-resource--source-parts (list) (values string (option string) string))
(defun fact-resource--source-parts (outcome)
  "Return the source label, optional quote and validation note of OUTCOME."
  (let* ((source     (getf outcome :source))
         (properties (rest source)))
    (values
     (case (first source)
       (:file
        (format nil "file ~A" (fact-source-file-display source)))
       (:url
        (format nil "url ~A" (getf properties :url)))
       (:user
        "user said")
       (otherwise
        (string-downcase (symbol-name (first source)))))
     (getf properties :quote)
     (case (getf (getf outcome :reason) :kind)
       ((nil)
        "")
       (:file-changed
        " (changed)")
       (:file-missing
        " (missing)")
       (otherwise
        " (could not be checked)")))))

(-> fact-resource--source-line (list) string)
(defun fact-resource--source-line (outcome)
  "Return a rendered source and its validation outcome."
  (multiple-value-bind (label quote note) (fact-resource--source-parts outcome)
    (format nil "  - ~A~@[ \"~A\"~]~A~%" label quote note)))

(-> fact-resource--premise-line (list &key (:bullet string)) string)
(defun fact-resource--premise-line (outcome &key (bullet "-"))
  "Return a canonical premise link and its validation outcome."
  (let ((reason (getf outcome :reason)))
    (format nil "  ~A ~A~@[ (~A)~]~%" bullet
            (resource-item-uri "fact" (getf outcome :id))
            (when reason
              (case (getf reason :kind)
                (:premise-claim
                 (format nil "~(~A~)" (getf reason :applicability)))
                (otherwise
                 (format nil "~(~A~)" (getf reason :kind))))))))

(-> fact-resource--render-item (fact (option fact-assessment) list) string)
(defun fact-resource--render-item (fact assessment dependents)
  "Return the prose metadata, evidence and text associated with FACT."
  (with-output-to-string (stream)
    (format stream "id: ~A~%scope: ~A~%" (node-identifier fact) (fact-resource--scope-label fact))
    (when (plusp (fact-created-at fact))
      (format stream "created: ~A~%" (format-utc-timestamp (fact-created-at fact))))
    (when (plusp (fact-updated-at fact))
      (format stream "updated: ~A~%" (format-utc-timestamp (fact-updated-at fact))))
    (when (fact-source-conversation fact)
      (format stream "source conversation: ~A~%"
              (conversation-identifier-display (fact-source-conversation fact))))
    (format stream "~@[title: ~A~%~]~@[tags: ~{~A~^, ~}~%~]" (fact-title fact) (fact-tags fact))
    (when (and assessment (not (eq (fact-assessment-status assessment) ':current)))
      (format stream "status: ~(~A~) (~A)~%"
              (fact-assessment-status assessment) (fact-assessment-summary assessment)))
    (when assessment
      (format stream "~@[sources:~%~{~A~}~]~@[premises:~%~{~A~}~]"
              (mapcar #'fact-resource--source-line (fact-assessment-source-outcomes assessment))
              (mapcar #'fact-resource--premise-line (fact-assessment-premise-outcomes assessment))))
    (format stream "~@[relied on by: ~{~A~^, ~}~%~]~@[~%~A~%~]"
            (mapcar (lambda (item) (resource-item-uri "fact" (node-identifier item))) dependents)
            (fact-content fact))))


;;;; -- Fact Operation Inputs --

(-> fact-resource--fail (string &rest t) nil)
(defun fact-resource--fail (control &rest arguments)
  "Signal a corrective fact resource edit failure."
  (error 'tool-error
         :message   (apply #'format nil control arguments)
         :tool-name "resource.edit"))

(-> fact-resource--array-p (t) boolean)
(defun fact-resource--array-p (value)
  "Return true when VALUE represents a JSON array, not a string."
  (and (vectorp value) (not (stringp value))))

(-> fact-resource--operation-tags (json-object) (values list boolean))
(defun fact-resource--operation-tags (operation)
  "Return the supplied tag list, or NIL and false if omitted."
  (multiple-value-bind (tags supplied-p) (gethash "tags" operation)
    (when (and supplied-p (not (and (fact-resource--array-p tags) (every #'stringp tags))))
      (fact-resource--fail "tags must be an array of strings."))
    (values (and tags (coerce tags 'list)) supplied-p)))

(-> fact-resource--operation-scope (json-object) (option keyword))
(defun fact-resource--operation-scope (operation)
  "Return the optional personal, global or workspace scope."
  (multiple-value-bind (scope supplied-p) (gethash "scope" operation)
    (when supplied-p
      (or (and (stringp scope)
               (find scope '(:personal :global :workspace)
                     :key (lambda (kind) (string-downcase (symbol-name kind))) :test #'string=))
          (fact-resource--fail "scope must be personal, global or workspace.")))))

(-> fact-resource--source-request (t) list)
(defun fact-resource--source-request (value)
  "Return one validated request from a model-supplied source object."
  (unless (hash-table-p value)
    (fact-resource--fail "Each fact source must be an object."))
  (let ((kinds (remove-if-not (lambda (name) (nth-value 1 (gethash name value)))
                              '("file" "url" "user")))
        (quote (gethash "quote" value)))
    (unless (= (length kinds) 1)
      (fact-resource--fail "Each fact source names exactly one of file, url, or user."))
    (loop for name being the hash-keys of value
          unless (member name (if (string= (first kinds) "user")
                                  '("user")
                                  (list (first kinds) "quote"))
                         :test #'string=)
            do (fact-resource--fail "A ~A source does not accept field ~A." (first kinds) name))
    (let ((target (gethash (first kinds) value)))
      (unless (non-empty-string-p target)
        (fact-resource--fail "Source ~A must be a non-empty string." (first kinds)))
      (when (and (nth-value 1 (gethash "quote" value)) (not (fact-source-quote-p quote)))
        (fact-resource--fail "A source quote needs ~D to ~D characters of the cited text."
                             *fact-quote-minimum* *fact-quote-limit*))
      (cond
        ((string= (first kinds) "file")
         (when (> (length target) *fact-source-path-limit*)
           (fact-resource--fail "A cited file path may contain at most ~D characters." *fact-source-path-limit*))
         (list :file :path target :quote quote))
        ((string= (first kinds) "url")
         (unless (and (<= (length target) *fact-source-url-limit*)
                      (or (uiop:string-prefix-p "https://" target)
                          (uiop:string-prefix-p "http://" target)))
           (fact-resource--fail "A URL source must be an HTTP or HTTPS address."))
         (list :url :url target :quote quote))
        (t
         (unless (fact-source-quote-p target)
           (fact-resource--fail "Quote ~D to ~D characters of the user's words."
                                *fact-quote-minimum* *fact-quote-limit*))
         (list :user :quote target))))))

(-> fact-resource--operation-sources (json-object) (values list boolean))
(defun fact-resource--operation-sources (operation)
  "Return validated source requests and whether OPERATION supplied them."
  (multiple-value-bind (sources supplied-p) (gethash "sources" operation)
    (when supplied-p
      (unless (fact-resource--array-p sources)
        (fact-resource--fail "sources must be an array of source objects."))
      (when (> (length sources) *fact-source-count-limit*)
        (fact-resource--fail "A fact may cite at most ~D sources." *fact-source-count-limit*)))
    (values (and sources (map 'list #'fact-resource--source-request sources)) supplied-p)))

(-> fact-resource--premise-identifier (t) non-empty-string)
(defun fact-resource--premise-identifier (value)
  "Return the ID named by a premise ID or canonical fact URI."
  (unless (non-empty-string-p value)
    (fact-resource--fail "Premises must be fact identifiers or fact:id/ URIs."))
  (if (uiop:string-prefix-p "fact:id/" value)
      (handler-case
          (resource-item-decode-identifier "fact" "fact" (subseq value (length "fact:id/")))
        (resource-uri-malformed (condition)
          (fact-resource--fail "Malformed premise URI ~S: ~A."
                               value (resource-uri-malformed-reason condition))))
      value))

(-> fact-resource--operation-premises (json-object) (values list boolean))
(defun fact-resource--operation-premises (operation)
  "Return validated premise identifiers and whether OPERATION supplied them."
  (multiple-value-bind (premises supplied-p) (gethash "premises" operation)
    (when (and supplied-p (not (fact-resource--array-p premises)))
      (fact-resource--fail "premises must be an array of fact identifiers."))
    (values (and premises (map 'list #'fact-resource--premise-identifier premises)) supplied-p)))

(-> fact-resource--observe-source (tool-context list timestamp) (values (option list) (option string)))
(defun fact-resource--observe-source (context request time)
  "Return a source record or a verification note, after any required authorization."
  (ecase (first request)
    (:file
     (let ((pathname (workspace-tool-path context (getf (rest request) :path)
                                          :tool-name "resource.edit"))
           (quote    (getf (rest request) :quote)))
       (handler-case
           (values (fact-source-observe-file pathname :quote quote :time time) nil)
         (fact-source-unverified (condition)
           (if quote
               (values nil (autolith-error-message condition))
               (error condition))))))
    (:url
     (values (list :url
                   :url         (getf (rest request) :url)
                   :quote       (getf (rest request) :quote)
                   :observed-at time)
             nil))
    (:user
     (let ((conversation (tool-context-conversation context))
           (quote        (getf (rest request) :quote)))
       (if (block found
             (conversation-map-input-history conversation
                                             (lambda (input)
                                               (when (fact-source-quote-found-p quote input)
                                                 (return-from found t))))
             nil)
           (values (list :user
                         :quote        quote
                         :conversation (conversation-identifier conversation)
                         :observed-at  time)
                   nil)
           (values nil "The quote was not found in this conversation. Quote the user's words exactly."))))))
