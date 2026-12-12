(in-package #:autolith)

;;;; -- Fact Collections and Explanations --

(defparameter *fact-resource-default-results* 16
  "The default number of facts shown by a collection read.")

(defparameter *fact-resource-maximum-results* 50
  "The largest number of facts shown by a collection read.")

(-> fact-resource--matches-p (fact (option fact) list) boolean)
(defun fact-resource--matches-p (fact evaluated terms)
  "Return true if each query term appears in FACT or its EVALUATED proposition."
  (let ((text (string-downcase (format nil "~A ~@[~A~] ~@[~A~] ~{~A~^ ~}"
                                      (node-identifier fact) (fact-title fact)
                                      (fact-content fact) (fact-tags fact)))))
    (every (lambda (term)
             (or (search term text)
                 (and evaluated (plusp (fact-relevance evaluated (list term))))))
           terms)))

(-> fact-resource--collection-line (fact &key (:evaluated (option fact)) (:view (option knowledge-view))
                                    (:assessor fact-assessor))
    string)
(defun fact-resource--collection-line (fact &key evaluated view assessor)
  "Return a bounded summary of FACT and, when available, its evaluated proposition."
  (let* ((object  (if evaluated (fact-json view evaluated) (json-object)))
         (content (fact-content fact))
         (title   (fact-title fact)))
    (when (and view (not evaluated) (node-proposition fact))
      (setf (gethash "fact" object) (proposition-display (node-proposition fact) nil)
            (gethash "status" object) "not evaluated in this workspace"))
    (setf (gethash "id" object)    (node-identifier fact)
          (gethash "uri" object)   (resource-item-uri "fact" (node-identifier fact))
          (gethash "scope" object) (fact-resource--scope-label fact))
    (when title
      (setf (gethash "title" object) title))
    (when content
      (setf (gethash "excerpt" object)
            (if (> (length content) 240) (concatenate 'string (subseq content 0 237) "...") content)))
    (when (fact-tags fact)
      (setf (gethash "tags" object) (coerce (fact-tags fact) 'vector)))
    (when (or content (fact-sources fact) (fact-premises fact))
      (let ((status (fact-assessment-status (fact-assess assessor fact))))
        (unless (eq status ':current)
          (setf (gethash "prose-status" object) (string-downcase (symbol-name status))))))
    (json-encode object)))

(-> fact-resource--render-collection
    (fact-resource configuration fact-assessor &key (:base knowledge-base) (:view (option knowledge-view))
     (:query (option string)) (:maximum-results integer))
    (values string list))
(defun fact-resource--render-collection (resource configuration assessor &key base view query maximum-results)
  "Render the scoped union of stored and evaluated facts, and return delivered proof IDs."
  (let* ((terms     (and query (fact--search-terms query)))
         (kind      (fact-resource-kind resource))
         (inventory (if view
                        (fact-current configuration :visibility kind :view view)
                        (fact-list configuration :visibility kind :base base)))
         (delivered nil))
    (let* ((matches (sort (loop for fact in inventory
                               for evaluated = (and view (view-node view (node-identifier fact)))
                               when (fact-resource--matches-p fact evaluated terms)
                                 collect (cons fact evaluated))
                          (lambda (left right)
                            (let ((a (fact-updated-at (first left)))
                                  (b (fact-updated-at (first right))))
                              (if (= a b)
                                  (string< (node-identifier (first left)) (node-identifier (first right)))
                                  (> a b))))))
           (shown   (subseq matches 0 (min maximum-results (length matches)))))
      (values
       (with-output-to-string (stream)
         (format stream "collection: ~(~A~)~@[ matching ~S~]~%count: ~D~:[~; (showing ~D; narrow with query or raise max-results)~]~%"
                 kind query (length matches) (> (length matches) (length shown)) (length shown))
         (when (and view (view-incomplete view))
           (format stream "incomplete: rules ~{~A~^, ~} reached a work limit; missing conclusions are unknown, not false~%"
                   (view-incomplete view)))
         (dolist (entry shown)
           (let ((fact (first entry)) (evaluated (rest entry)))
             (when evaluated
               (push (node-identifier evaluated) delivered))
             (write-line (fact-resource--collection-line fact :evaluated evaluated :view view :assessor assessor)
                         stream))))
       (nreverse delivered)))))

(-> fact-knowledge--render-support (list stream integer) null)
(defun fact-knowledge--render-support (support stream indent)
  "Write one explained SUPPORT to STREAM at INDENT."
  (format stream "~vTsupport ~A: ~(~A~), ~A (~A)~%"
          indent
          (getf support :support)
          (getf support :basis)
          (getf support :text)
          (knowledge-applicability-text (getf support :state) (getf support :reason)))
  nil)

(-> fact-resource--render-tree (list stream integer) null)
(defun fact-resource--render-tree (tree stream indent)
  "Write the explanation TREE to STREAM with links to exact premise resources."
  (let* ((id  (getf tree :claim))
         (uri (resource-item-uri "fact" id)))
    (cond
      ((getf tree :repeated)
       (format stream "~vT~A (shown above)~%" indent uri))
      ((getf tree :more)
       (format stream "~vT~A: read ~A~%" indent (getf tree :text) uri))
      (t
       (format stream "~vT~A ~A [~(~A~), ~(~A~)]~@[ bases ~{~{~(~A~)~^+~}~^ or ~}~]~%"
               indent uri (or (getf tree :text) "unknown fact")
               (getf tree :status) (getf tree :applicability) (getf tree :bases))
       (dolist (support (getf tree :supports))
         (fact-knowledge--render-support support stream (+ indent 2)))
       (dolist (justification (getf tree :justifications))
         (format stream "~vTderived by ~A~@[ with ~{~A~^, ~}~] from:~%"
                 (+ indent 2) (knowledge-justification-label justification)
                 (mapcar (lambda (binding)
                           (format nil "~A = ~A" (first binding) (term-display (rest binding))))
                         (getf justification :bindings)))
         (dolist (premise (getf justification :premises))
           (fact-resource--render-tree premise stream (+ indent 4))))
       (when (getf tree :conflicts)
         (format stream "~vTconflicts with ~{~A~^, ~}~%" (+ indent 2)
                 (mapcar (lambda (id) (resource-item-uri "fact" id)) (getf tree :conflicts)))))))
  nil)

(-> fact-knowledge--catalog-selector (list) string)
(defun fact-knowledge--catalog-selector (entry)
  "Return the name, scope and optional version used to find ENTRY."
  (destructuring-bind (name scope version state body) entry
    (declare (ignore state body))
    (format nil "~A ~(~A~)~@[ v~D~]" name scope version)))

(-> fact-knowledge--render-catalog
    (string list function &key (:query (option string)) (:maximum-results (option integer))
                               (:empty-message string))
    string)
(defun fact-knowledge--render-catalog (kind entries writer &key query maximum-results empty-message)
  "Return complete definitions from ENTRIES that match QUERY.

ENTRIES are (NAME SCOPE VERSION STATE BODY). WRITER receives one entry and
an output stream. QUERY is a name fragment or an exact selector of the form
NAME SCOPE [VERSION] [STATE]. If QUERY or MAXIMUM-RESULTS is supplied, bound
the number of definitions. Otherwise return all definitions."
  (let* ((qualified-p (and query (find #\Space query)))
         (matches     (sort (loop for entry in entries
                                  for name = (first entry)
                                  for selector = (fact-knowledge--catalog-selector entry)
                                  for state = (fourth entry)
                                  for label = (format nil "~A~@[ ~(~A~)~]" selector state)
                                  for rank = (cond
                                               ((or (null query) (string-equal query name)
                                                    (string-equal query selector) (string-equal query label))
                                                0)
                                               ((and (not qualified-p) (search query name :test #'char-equal))
                                                1))
                                  when rank
                                    collect (cons (format nil "~D ~A ~D ~A" rank name
                                                          (if (member state '(:proposed :inactive :retired :shadowed))
                                                              1 0)
                                                          label)
                                                  entry))
                            #'string< :key #'first))
         (matched     (length matches))
         (shown       (if (or query maximum-results)
                          (min matched *fact-resource-maximum-results*
                               (or maximum-results *fact-resource-default-results*))
                          matched)))
    (with-output-to-string (stream)
      (format stream "collection: ~A~@[ matching ~S~]~%count: ~D~%" kind query matched)
      (when (or query maximum-results)
        (format stream "showing: ~D~%" shown))
      (loop for pair in matches repeat shown do (funcall writer (rest pair) stream))
      (cond
        ((and query (zerop matched))
         (format stream "~%No definitions match the query."))
        ((zerop matched)
         (format stream "~%~A" empty-message))))))

(-> fact-knowledge--catalog-value (t) string)
(defun fact-knowledge--catalog-value (value)
  "Return the Lisp representation of the stored VALUE without eliding parts."
  (with-standard-io-syntax
    (let ((*print-circle* t))
      (prin1-to-string value))))

(-> fact-knowledge--write-contract (list stream) null)
(defun fact-knowledge--write-contract (entry stream)
  "Write the complete contract in ENTRY to STREAM."
  (destructuring-bind (name scope version state contract) entry
    (format stream "~%~A ~(~A~) v~D [~(~A~)]: ~A~@[ when ~{~A~^, ~}~]~@[~%  requires ~{~A~^ and ~}~]~@[ on ~{~(~A~)~^, ~}~]~@[~%  predicts ~{~A~^ and ~}~]~@[~%  observes ~{~A~^ and ~}~]~@[~%  ~A~]~%"
            name scope version state (getf contract :tool)
            (mapcar (lambda (condition)
                      (format nil "~A = ~A" (first condition)
                              (fact-knowledge--catalog-value (rest condition))))
                    (getf contract :when))
            (mapcar #'pattern-display (getf contract :requires))
            (getf contract :accepts)
            (mapcar #'pattern-display (getf contract :effects))
            (mapcar (lambda (observation)
                      (format nil "~A(~{~A~^, ~})" (getf observation :predicate)
                              (mapcar #'fact-knowledge--catalog-value (getf observation :arguments))))
                    (getf contract :observes))
            (getf contract :description)))
  nil)

(-> fact-knowledge--render-contracts
    (knowledge-base (option string) &key (:query (option string)) (:maximum-results (option integer)))
    string)
(defun fact-knowledge--render-contracts (base workspace &key query maximum-results)
  "Return visible proposed contracts and the effective admitted definitions."
  (let ((entries
          (loop for entry being the hash-values of (knowledge-base-contracts-table base)
                for scope = (getf entry :scope)
                when (knowledge-visible-p scope (getf entry :workspace) workspace)
                  append (let* ((current   (rest (getf entry :contract)))
                                (name      (getf current :id))
                                (admission (getf entry :admission)))
                           (if (knowledge-contract-admitted-p entry)
                               (list (list name scope (getf entry :contract-version) ':admitted current))
                               (cons (list name scope (getf entry :contract-version) ':proposed current)
                                     (when admission
                                       (list (list name scope (getf admission :contract-version) ':admitted
                                                   (rest (getf admission :contract)))))))))))
    (fact-knowledge--render-catalog "contracts" entries #'fact-knowledge--write-contract
                                    :query query :maximum-results maximum-results
                                    :empty-message "No contracts are defined.")))

(-> fact-knowledge--write-procedure (list stream) null)
(defun fact-knowledge--write-procedure (entry stream)
  "Write the full procedure source in ENTRY to STREAM."
  (destructuring-bind (name scope version state source) entry
    (declare (ignore scope version))
    (format stream "~%~A~:[~; (retired)~]~%~A~%" name (eq state ':retired) source))
  nil)

(-> fact-knowledge--render-procedures
    (knowledge-base string &key (:query (option string)) (:maximum-results (option integer)))
    string)
(defun fact-knowledge--render-procedures (base workspace &key query maximum-results)
  "Return the status and full source of the procedures of WORKSPACE."
  (let ((entries (loop for entry in (knowledge-base-procedures base workspace)
                       collect (list (getf entry :id) ':workspace nil
                                     (if (getf entry :retired-p) ':retired ':active)
                                     (getf entry :source)))))
    (fact-knowledge--render-catalog "procedures" entries #'fact-knowledge--write-procedure
                                    :query query :maximum-results maximum-results
                                    :empty-message "No procedures are defined yet. Define one with procedure.define.")))

(-> fact-knowledge--write-diagnosis (list stream) null)
(defun fact-knowledge--write-diagnosis (entry stream)
  "Write the complete diagnosis in ENTRY to STREAM."
  (destructuring-bind (name scope version state diagnosis) entry
    (declare (ignore version state))
    (format stream "~%~A(~{~A~^, ~}) (~(~A~))~@[: ~A~]~%"
            name (getf diagnosis :parameters) scope (getf diagnosis :description))
    (dolist (hypothesis (getf diagnosis :hypotheses))
      (format stream "  hypothesis ~A~@[: ~A~]~%    predicts ~{~A~^ and ~}~%~@[    repair: ~A~%~]"
              (getf hypothesis :id) (getf hypothesis :description)
              (mapcar #'pattern-display (getf hypothesis :predicts)) (getf hypothesis :repair)))
    (dolist (probe (getf diagnosis :probes))
      (format stream "  probe ~A(~{~{~A=~A~}~^, ~}) (cost ~A)~%"
              (getf probe :tool)
              (loop for (parameter value) in (getf probe :arguments)
                     collect (list parameter (fact-knowledge--catalog-value value)))
              (getf probe :cost))))
  nil)

(-> fact-knowledge--render-diagnoses
    (knowledge-base (option string) &key (:query (option string)) (:maximum-results (option integer)))
    string)
(defun fact-knowledge--render-diagnoses (base workspace &key query maximum-results)
  "Return the full saved diagnoses available by name from WORKSPACE."
  (let ((entries (loop for entry being the hash-values of (knowledge-base-diagnoses-table base)
                       for diagnosis = (getf entry :diagnosis)
                       for name = (getf (rest diagnosis) :id)
                       for scope = (getf entry :scope)
                       when (and (knowledge-visible-p scope (getf entry :workspace) workspace)
                                 (eq diagnosis (knowledge-base-diagnosis base name :workspace workspace)))
                         collect (list name scope nil nil (rest diagnosis)))))
    (fact-knowledge--render-catalog "diagnoses" entries #'fact-knowledge--write-diagnosis
                                    :query query :maximum-results maximum-results
                                    :empty-message "No diagnoses are saved.")))

(-> fact-knowledge--render-changes (configuration string knowledge-view) string)
(defun fact-knowledge--render-changes (configuration viewer view)
  "Return what changed for VIEWER since it last read fact:changes, and record this read."
  (multiple-value-bind (changes previous first-p)
      (knowledge-viewer-changes configuration viewer view)
    (cond
      (first-p
       (format nil "First look: ~D fact~:P hold now. Later reads of fact:changes report what changed since this one."
               (length (knowledge-view-snapshot view))))
      (changes
       (format nil "Changes since ~A:~%~{~A~%~}"
               (format-utc-timestamp previous) (knowledge-change-lines changes)))
      (t
       (format nil "Nothing changed since ~A." (format-utc-timestamp previous))))))

(-> fact-knowledge--write-predicate (list stream) null)
(defun fact-knowledge--write-predicate (entry stream)
  "Write the complete predicate definition in ENTRY to STREAM."
  (destructuring-bind (name scope version state schema) entry
    (format stream "~%~A(~{~A~^, ~}) v~D ~(~A~)~@[ key ~{~A~^, ~}~]~@[ template ~S~]~@[ [~(~A~)]~]~@[: ~A~]"
            name
            (mapcar (lambda (argument)
                      (format nil "~A ~(~A~)~@[ in ~A~]"
                              (getf argument :name) (getf argument :type) (getf argument :unit)))
                    (schema-arguments schema))
            version scope
            (mapcar (lambda (position) (getf (nth position (schema-arguments schema)) :name))
                    (schema-key schema))
            (getf (rest schema) :template)
            (and (eq state ':shadowed) state)
            (getf (rest schema) :description)))
  nil)

(-> fact-knowledge--render-predicates
    (knowledge-base (option string) &key (:query (option string)) (:maximum-results (option integer)))
    string)
(defun fact-knowledge--render-predicates (base workspace &key query maximum-results)
  "Return the full stored predicate definitions visible from WORKSPACE."
  (let ((entries (loop for (scope owner name) being the hash-keys of (knowledge-base-schemas base)
                         using (hash-value value)
                       when (knowledge-visible-p scope owner workspace)
                         collect (list name scope (second value)
                                       (if (eq (first value) (knowledge-base-schema base name :workspace workspace))
                                           ':effective ':shadowed)
                                       (first value)))))
    (fact-knowledge--render-catalog "predicates" entries #'fact-knowledge--write-predicate
                                    :query query :maximum-results maximum-results
                                    :empty-message "No predicates are defined. Define one with predicate-define on fact:relevant.")))

(-> fact-knowledge--write-rule (list stream) null)
(defun fact-knowledge--write-rule (entry stream)
  "Write the complete rule version in ENTRY to STREAM."
  (destructuring-bind (name scope version state rule) entry
    (format stream "~%~A v~D ~(~A~): ~:[inactive~;~:*active version ~D~]~%  ~A~@[~%  ~A~]~%"
            name version scope (and (eq state ':active) version)
            (fact-knowledge--rule-text rule) (getf (rest rule) :description)))
  nil)

(-> fact-knowledge--render-rules
    (knowledge-base (option string) &key (:query (option string)) (:maximum-results (option integer)))
    string)
(defun fact-knowledge--render-rules (base workspace &key query maximum-results)
  "Return the full active and latest versions of the rules visible from WORKSPACE."
  (let ((entries
          (loop for entry in (knowledge-base-rule-entries base :workspace workspace)
                for name = (getf entry :id)
                for scope = (getf entry :scope)
                for latest = (first (last (getf entry :versions)))
                for version = (getf latest :version)
                for active = (getf entry :active)
                append (cons (list name scope version (if (eql active version) ':active ':inactive)
                                   (getf latest :rule))
                             (when (and active (not (eql active version)))
                               (list (list name scope active ':active
                                           (getf (knowledge-rule-entry-version entry active) :rule))))))))
    (fact-knowledge--render-catalog "rules" entries #'fact-knowledge--write-rule
                                    :query query :maximum-results maximum-results
                                    :empty-message "No rules are defined.")))


;;;; -- Observation --

(-> fact-resource--record-snapshot ((option fact)) list)
(defun fact-resource--record-snapshot (fact)
  "Return the detached direct record fields that exact edits compare in the store lock."
  (when fact (fact--record fact)))

(-> fact-resource--observe-item (fact-resource configuration fact-assessor
                                 &key (:base knowledge-base) (:view (option knowledge-view)))
    (values string list list))
(defun fact-resource--observe-item (resource configuration assessor &key base view)
  "Return the rendered exact item, delivered proof IDs and direct record snapshot."
  (let* ((id        (fact-resource-identifier resource))
         (stored    (fact-find configuration id :base base))
         (evaluated (and view (view-node view id)))
         (tree      (when (and view (or (null stored) evaluated (node-proposition stored)))
                      (first (knowledge-explain view id))))
         (proof     (and (getf tree :text) tree)))
    (unless (and (not (getf (knowledge-base-claim base id) :forgotten-at))
                 (or stored evaluated proof))
      (error 'tool-error :message   (format nil "No accessible fact at ~A." (resource-uri resource))
                         :tool-name "resource.read"))
    (values
     (with-output-to-string (stream)
       (let ((fact (or stored evaluated)))
         (when fact
           (write-string
            (fact-resource--render-item
             fact (when (and stored (or (fact-content stored) (fact-sources stored) (fact-premises stored)))
                    (fact-assess assessor stored))
             (fact-assessor-dependents assessor id))
            stream)))
       (cond
         (proof
          (format stream "~%Proposition and evidence:~%")
          (fact-resource--render-tree proof stream 0))
         ((and view stored (node-proposition stored))
          (format stream "~%Proposition: ~A (not evaluated in this workspace)~%"
                  (proposition-display (node-proposition stored) nil)))))
     (and evaluated proof (list id))
     (fact-resource--record-snapshot stored))))

(-> fact-resource--observe
    (fact-resource tool-context &key (:query (option string)) (:maximum-results (option integer)))
    (values fact-observation list (option knowledge-view)))
(defun fact-resource--observe (resource context &key query maximum-results)
  "Observe RESOURCE, returning the proof IDs and view actually presented to the caller."
  (let* ((configuration   (tool-context-configuration context))
         (workspace       (knowledge--workspace configuration))
         (kind            (fact-resource-kind resource))
         (items-p         (or (fact-resource--collection-p resource) (eq kind ':item)))
         (assessor        (when items-p (fact-assessor-create configuration)))
         (assessment-view (when assessor (fact-assessor-view assessor)))
         (view            (when (fact-resource-knowledge-p resource)
                            (or assessment-view (when (eq kind ':changes) (knowledge-view-current configuration)))))
         (base            (if (or view assessment-view)
                              (knowledge-view-base (or view assessment-view))
                              (knowledge-base-read configuration))))
    (multiple-value-bind (content delivered record)
        (if (fact-resource--collection-p resource)
            (fact-resource--render-collection resource configuration assessor :base base :view view :query query
                                              :maximum-results (min (or maximum-results *fact-resource-default-results*)
                                                                    *fact-resource-maximum-results*))
            (ecase kind
              (:item
               (fact-resource--observe-item resource configuration assessor :base base :view view))
              (:predicates
               (fact-knowledge--render-predicates base workspace :query query :maximum-results maximum-results))
              (:rules
               (fact-knowledge--render-rules base workspace :query query :maximum-results maximum-results))
              (:contracts
               (fact-knowledge--render-contracts base workspace :query query :maximum-results maximum-results))
              (:procedures
               (fact-knowledge--render-procedures base workspace :query query :maximum-results maximum-results))
              (:diagnoses
               (fact-knowledge--render-diagnoses base workspace :query query :maximum-results maximum-results))
              (:changes
               (fact-knowledge--render-changes configuration
                                               (format nil "conversation:~A"
                                                       (conversation-identifier (tool-context-conversation context)))
                                               view))))
      (let ((snapshot (list :uri (resource-uri resource) :workspace workspace :owner *fact-owner*
                            :query query :maximum-results maximum-results :content content :record record)))
        (values (make-instance 'fact-observation
                               :uri        (resource-uri resource)
                               :revision   (resource-readable-snapshot-digest *fact-resource-digest-key* snapshot)
                               :content    content
                               :metadata   (list :kind kind :query query :maximum-results maximum-results)
                               :identifier (fact-resource-identifier resource)
                               :snapshot   snapshot)
                delivered view)))))

(defmethod resource-observe ((resource fact-resource) (context tool-context))
  "Observe a fact resource without recording proof delivery."
  (fact-resource--observe resource context))

(defmethod resource-tool-read
    ((resource fact-resource) (tool resource-read-tool) (context tool-context) (arguments hash-table))
  "Read a complete fact, a fact collection, or a knowledge view."
  (declare (ignore tool))
  (flet ((fail (message)
           (error 'tool-error :message message :tool-name "resource.read")))
    (let ((query   (tool-argument arguments "query"))
          (maximum (tool-argument arguments "max-results")))
      (when (and (or query maximum)
                 (not (or (fact-resource--collection-p resource)
                          (member (fact-resource-kind resource) '(:predicates :rules :contracts :procedures :diagnoses)))))
        (resource-tool-note "Use query and max-results on collections or definition catalogs. Showing ~A in full."
                            (resource-uri resource))
        (setf query nil maximum nil))
      (when (and query (not (non-empty-string-p query)))
        (fail "query must be non-empty text."))
      (when (and maximum (not (and (integerp maximum) (plusp maximum))))
        (fail "max-results must be a positive integer."))
      (handler-case
          (multiple-value-bind (observation delivered view)
              (fact-resource--observe resource context :query query :maximum-results maximum)
            (let* ((conversation (tool-context-conversation context))
                   (state        (resource-observation-state-ensure conversation observation)))
              (when delivered
                (fact-context-note-given (tool-context-configuration context) conversation delivered :view view))
              (tool-success (resource-item-read-result state))))
        (knowledge-error (condition)
          (fail (autolith-error-message condition)))
        (fact-error (condition)
          (fail (autolith-error-message condition)))))))


;;;; -- Operations --

(defparameter *fact-knowledge-type-names*
  '("entity" "string" "number" "boolean" "instant" "date" "duration" "quantity")
  "The argument type names a predicate definition accepts.")

(-> fact-knowledge--fields
    (hash-table string &key (:allowed list) (:required list))
    null)
(defun fact-knowledge--fields (operation name &key allowed required)
  "Require the NAME operation to contain the REQUIRED fields and no fields outside ALLOWED."
  (let ((extra   (loop for field being the hash-keys of operation
                       unless (member field allowed :test #'string=) collect field))
        (missing (remove-if (lambda (field) (nth-value 1 (gethash field operation))) required)))
    (when (or extra missing)
      (fact-resource--fail "Invalid ~A.~@[ Unsupported: ~{~A~^, ~}.~]~@[ Missing: ~{~A~^, ~}.~] Use fields from ~{~A~^, ~}. The fields always required are ~{~A~^, ~}."
                           name extra missing allowed (cons "op" required))))
  nil)

(-> fact-knowledge--scope (hash-table) knowledge-scope)
(defun fact-knowledge--scope (operation)
  "Return OPERATION's scope, workspace unless it names global."
  (let ((scope (gethash "scope" operation "workspace")))
    (cond
      ((equal scope "workspace")
       ':workspace)
      ((equal scope "global")
       ':global)
      (t
       (fact-resource--fail "scope must be workspace or global.")))))

(-> fact-knowledge--list (t string) list)
(defun fact-knowledge--list (value field)
  "Return JSON array VALUE of FIELD as a list."
  (unless (fact-resource--array-p value)
    (fact-resource--fail "~A must be an array." field))
  (coerce value 'list))

(-> fact-knowledge--define (configuration hash-table) string)
(defun fact-knowledge--define (configuration operation)
  "Apply one predicate-define OPERATION and describe the result."
  (fact-knowledge--fields operation "predicate-define"
                          :allowed  '("op" "predicate" "arguments" "key" "template" "description" "scope")
                          :required '("predicate" "arguments"))
  (multiple-value-bind (schema version)
      (knowledge-define-schema configuration (knowledge-schema-from-json operation)
                               :scope (fact-knowledge--scope operation))
    (format nil "Defined ~A version ~D." (schema-predicate schema) version)))

(-> fact-knowledge--evidence (tool-context list (option string)) (values (option list) (option string)))
(defun fact-knowledge--evidence (context source workspace)
  "Return checked evidence for SOURCE, or a note when a URL has no matching receipt."
  (let ((properties (rest source)))
    (ecase (first source)
      (:file
       (let* ((pathname (uiop:parse-native-namestring (getf properties :path)))
              (relative (and workspace (uiop:subpathp pathname (uiop:ensure-directory-pathname workspace)))))
         (values (knowledge-observe :source    (list :file
                                                     :path (if relative
                                                               (uiop:unix-namestring relative)
                                                               (getf properties :path))
                                                     :relative (and relative t)
                                                     :quote    (getf properties :quote))
                                    :workspace (and relative workspace)
                                    :digest    (getf properties :digest)
                                    :excerpt   (getf properties :quote)
                                    :adapter   "file/1"
                                    :time      (getf properties :observed-at))
                 nil)))
      (:url
       (let* ((url     (getf properties :url))
              (quote   (getf properties :quote))
              (receipt (fact-knowledge--url-receipt (tool-context-conversation context) url quote
                                                    :configuration (tool-context-configuration context))))
         (if receipt
             (values (knowledge-observe :source  (list :url :url url :quote quote :retrieval "web_extra.gist")
                                        :digest  (getf receipt :result-digest)
                                        :excerpt quote
                                        :adapter "web-retrieval/1"
                                        :time    (getf receipt :observed-at))
                     nil)
             (values nil
                     (format nil "~A was not retrieved~:[~; with that text~] in this conversation. Use web_extra.gist to verify it."
                             url quote)))))
      (:user
       (values (knowledge-observe :source  (list :user
                                                 :quote        (getf properties :quote)
                                                 :conversation (getf properties :conversation))
                                  :excerpt (getf properties :quote)
                                  :adapter "user/1"
                                  :time    (getf properties :observed-at))
               nil)))))

(-> fact-knowledge--time (hash-table string) (option timestamp))
(defun fact-knowledge--time (operation field)
  "Return OPERATION's optional instant FIELD as a universal time."
  (multiple-value-bind (value supplied-p) (gethash field operation)
    (when supplied-p
      (or (and (stringp value) (parse-instant value))
          (fact-resource--fail "~A must be an ISO-8601 instant with a zone." field)))))

(-> fact-resource--proposition (fact-resource configuration hash-table) (values list boolean))
(defun fact-resource--proposition (resource configuration operation)
  "Return the typed proposition, and whether OPERATION supplied one."
  (let ((predicate-p (nth-value 1 (gethash "predicate" operation)))
        (arguments-p (nth-value 1 (gethash "arguments" operation)))
        (negated-p   (nth-value 1 (gethash "negated" operation))))
    (unless (and (eq predicate-p arguments-p) (or predicate-p (not negated-p)))
      (fact-resource--fail "Supply predicate and arguments together. negated requires a proposition."))
    (unless predicate-p
      (return-from fact-resource--proposition (values nil nil)))
    (unless (fact-resource-knowledge-p resource)
      (fact-resource--fail "Typed propositions require the knowledge feature."))
    (let* ((predicate (gethash "predicate" operation))
           (schema    (and (non-empty-string-p predicate)
                           (knowledge-base-schema (knowledge-base-read configuration) predicate
                                                  :workspace (knowledge--workspace configuration))))
           (negated   (gethash "negated" operation)))
      (unless schema
        (fact-resource--fail "Define predicate ~S with predicate-define on fact:relevant first." predicate))
      (when (and negated-p (not (or (json-true-p negated) (json-false-p negated))))
        (fact-resource--fail "negated must be a boolean."))
      (values (knowledge-make-proposition schema
                                           (fact-knowledge--list (gethash "arguments" operation) "arguments")
                                           :negated (and negated-p (json-true-p negated)))
              t))))

(-> fact-knowledge--requested-basis (hash-table) (option keyword))
(defun fact-knowledge--requested-basis (operation)
  "Return OPERATION's requested basis, or NIL if it was omitted."
  (multiple-value-bind (basis supplied-p) (gethash "basis" operation)
    (when supplied-p
      (or (and (stringp basis)
               (find basis '(:observation :user-assertion :assumption :model-proposal)
                     :key (lambda (item) (string-downcase (symbol-name item))) :test #'string=))
          (fact-resource--fail "basis must be observation, user-assertion, assumption, or model-proposal.")))))

(-> fact-resource--write-scope (fact-resource hash-table (option keyword)) keyword)
(defun fact-resource--write-scope (resource operation existing-scope)
  "Return the scope specified by an edit and reject an incompatible destination."
  (let* ((kind     (fact-resource-kind resource))
         (explicit (fact-resource--operation-scope operation))
         (scope    (or explicit existing-scope (if (eq kind ':relevant) ':workspace kind))))
    (unless (case kind
              (:relevant
               (member scope '(:global :workspace)))
              (:item
               (and existing-scope (eq (eq scope ':personal) (eq existing-scope ':personal))))
              (otherwise
               (eq kind scope)))
      (fact-resource--fail "Scope ~A is not accepted at ~A." scope (resource-uri resource)))
    scope))

(-> fact-resource--remember
    (fact-resource tool-context hash-table &key (:existing list) (:guard (option function)))
    string)
(defun fact-resource--remember (resource context operation &key existing guard)
  "Capture prose and proposition inputs, then write one atomic fact revision."
  (let* ((replacement-p (eq (fact-resource-kind resource) ':item))
         (name          (if replacement-p "fact-replace" "fact-assert"))
         (configuration (tool-context-configuration context))
         (conversation  (tool-context-conversation context)))
    (fact-knowledge--fields operation name
                            :allowed '("op" "title" "content" "tags" "scope" "sources" "premises"
                                       "predicate" "arguments" "negated" "basis" "valid-from" "valid-until"))
    (multiple-value-bind (proposition proposition-p) (fact-resource--proposition resource configuration operation)
      (multiple-value-bind (requests sources-p) (fact-resource--operation-sources operation)
        (multiple-value-bind (premises premises-p) (fact-resource--operation-premises operation)
          (multiple-value-bind (tags tags-p) (fact-resource--operation-tags operation)
            (let* ((scope         (fact-resource--write-scope resource operation (getf existing :scope)))
                   (typed-write-p (or proposition-p (and sources-p (fact-resource-knowledge-p resource)
                                                        (getf existing :proposition))))
                   (now           (knowledge-now))
                   (requested     (fact-knowledge--requested-basis operation))
                   (valid-from    (fact-knowledge--time operation "valid-from"))
                   (valid-until   (fact-knowledge--time operation "valid-until"))
                   (workspace     (and (eq scope ':workspace) (knowledge--workspace configuration)))
                   (sources       nil)
                   (evidence      nil)
                   (bases         nil)
                   (unverified    nil)
                   (notes         nil)
                   (options       (list :source-conversation (conversation-identifier conversation))))
              (when (or (not replacement-p) (nth-value 1 (gethash "scope" operation)))
                (setf (getf options :scope) scope))
              (when (and (or valid-from valid-until) (not typed-write-p))
                (fact-resource--fail "valid-from and valid-until require a proposition or new sources for a typed fact."))
              (unless (or replacement-p proposition-p (non-empty-string-p (gethash "content" operation)))
                (fact-resource--fail "Record prose in content, or supply a predicate and its arguments."))
              (dolist (field '("title" "content"))
                (multiple-value-bind (value supplied-p) (gethash field operation)
                  (when supplied-p
                    (unless (non-empty-string-p value)
                      (fact-resource--fail "~A must be non-empty text." field))
                    (setf (getf options (if (string= field "title") ':title ':content)) value))))
              (when tags-p (setf (getf options :tags) tags))
              (dolist (request requests)
                (multiple-value-bind (source note) (fact-resource--observe-source context request now)
                  (if note
                      (push note unverified)
                      (multiple-value-bind (item note) (fact-knowledge--evidence context source workspace)
                        (if note
                            (push note unverified)
                            (multiple-value-bind (basis note) (fact-knowledge--basis item requested)
                              (push source sources)
                              (push item evidence)
                              (push basis bases)
                              (when note (pushnew note notes :test #'string=))))))))
              (when sources-p
                (setf (getf options :sources) (nreverse sources)
                      (getf options :evidence) (nreverse evidence)))
              (when premises-p (setf (getf options :premises) premises))
              (when replacement-p
                (setf (getf options :identifier) (fact-resource-identifier resource)
                      (getf options :guard) guard))
              (when proposition-p
                (setf (getf options :proposition) proposition))
              (when valid-from (setf (getf options :valid-from) valid-from))
              (when valid-until (setf (getf options :valid-until) valid-until))
              (cond
                (unverified
                 (setf (getf options :basis) ':model-proposal
                       notes (cons "Recorded as a model proposal." unverified)))
                (bases
                 (setf (getf options :basis) (nreverse bases)))
                ((or requested (and typed-write-p (or sources-p (not (getf existing :proposition)))))
                 (when (member requested '(:observation :user-assertion))
                   (push "No checked source supports the requested basis. Recorded as a model proposal." notes))
                 (setf (getf options :basis) (if (eq requested ':assumption) ':assumption ':model-proposal))))
              (let* ((fact (apply #'fact-remember configuration options))
                     (uri  (resource-item-uri "fact" (node-identifier fact))))
                (format nil "~A ~A.~{ ~A~}" (if replacement-p "Replaced" "Asserted") uri (nreverse notes))))))))))

(-> fact-knowledge--basis (list (option keyword)) (values keyword (option string)))
(defun fact-knowledge--basis (evidence requested)
  "Return the basis EVIDENCE establishes, at most REQUESTED, and a note when it was lowered.

A basis comes from where the evidence was checked, never from the label the
model asks for. Checked file and URL evidence are observations. The user's
own words are a user assertion. The model may ask for a weaker basis."
  (let* ((source      (getf (rest evidence) :source))
         (established (ecase (first source)
                        ((:file :url)
                         ':observation)
                        (:user
                         ':user-assertion))))
    (cond
      ((member requested '(:assumption :model-proposal))
       (values requested nil))
      ((or (null requested) (eq requested established))
       (values established nil))
      (t
       (values established
               (format nil "The ~(~A~) source supports it as ~(~A~), not ~(~A~)."
                       (first source) established requested))))))

(-> fact-knowledge--receipt-content
    (list string (option configuration)) (option string))
(defun fact-knowledge--receipt-content (receipt output configuration)
  "Verify OUTPUT's presentation and return the retained retrieved text.

Without overflow storage only the original prefix is evidence, never the
omission notice. With storage, verify the complete object's retrieval digest.
Older receipts identify their complete, unbounded output directly."
  (let ((output-digest   (getf receipt :output-digest))
        (content-object  (getf receipt :content-object))
        (retained-length (getf receipt :retained-length)))
    (when (equal (or output-digest (getf receipt :result-digest))
                 (fact-source-text-digest output))
      (cond
        ((null output-digest)
         output)
        (content-object
         (when (and configuration
                    (stringp content-object)
                    (uiop:string-prefix-p "context:" content-object))
           (multiple-value-bind (object content)
               (rlm-context-object-find configuration (subseq content-object 8))
             (when (and object (stringp content)
                        (equal (getf receipt :result-digest)
                               (fact-source-text-digest content)))
               content))))
        ((typep retained-length `(integer 0 ,(length output)))
         (subseq output 0 retained-length))))))

(-> fact-knowledge--gist-result-p (list) boolean)
(defun fact-knowledge--gist-result-p (record)
  "Return true for a successful web_extra.gist result with a call ID and text."
  (let ((fields (rest record)))
    (and (eq (first record) ':tool-result)
         (equal (getf fields :tool) "web_extra.gist")
         (non-empty-string-p (getf fields :call-id))
         (eq (getf fields :status) ':ok)
         (stringp (getf fields :output)))))

(-> fact-knowledge--url-completions (conversation string) hash-table)
(defun fact-knowledge--url-completions (conversation url)
  "Index each successful result sequence by its nearest preceding eligible receipt for URL."
  (let ((pending     (make-hash-table :test #'equal))
        (completions (make-hash-table)))
    (conversation-map-records-reverse
     conversation
     (lambda (record)
       (let* ((fields (rest record))
              (call   (getf fields :call-id)))
         (cond
           ((fact-knowledge--gist-result-p record)
            (push (getf fields :seq) (gethash call pending)))
           ((and (eq (first record) ':web-retrieval)
                 (equal (getf fields :tool) "web_extra.gist")
                 (equal (getf fields :url) url)
                 (gethash call pending)
                 (fact-source-digest-p (getf fields :result-digest))
                 (typep (getf fields :observed-at) 'timestamp)
                 (<= (getf fields :observed-at) (knowledge-now)))
            (dolist (sequence (gethash call pending))
              (setf (gethash sequence completions) fields))
            (remhash call pending))))))
    completions))

(-> fact-knowledge--url-receipt
    (conversation string (option string) &key (:configuration (option configuration)))
    (option list))
(defun fact-knowledge--url-receipt (conversation url quote &key configuration)
  "Return the latest verified retrieval receipt for URL containing QUOTE.
On equal observation times prefer the earliest completion. Reread matching
results after validating the full history to avoid retaining their output."
  (handler-case
      (let ((completions (fact-knowledge--url-completions conversation url))
            (found       nil))
        (unless (zerop (hash-table-count completions))
          (conversation-map-records-reverse
           conversation
           (lambda (record)
             (let* ((fields   (rest record))
                    (sequence (getf fields :seq))
                    (receipt  (gethash sequence completions)))
               (when receipt
                 (unless (and (fact-knowledge--gist-result-p record)
                              (equal (getf fields :call-id) (getf receipt :call-id)))
                   (return-from fact-knowledge--url-receipt nil))
                 (when-let ((content (fact-knowledge--receipt-content receipt (getf fields :output) configuration)))
                   (when (and (or (null quote) (fact-source-quote-found-p quote content))
                              (or (null found) (>= (getf receipt :observed-at) (getf found :observed-at))))
                     (setf found receipt)))
                 (remhash sequence completions)
                 (when (zerop (hash-table-count completions))
                   (return-from fact-knowledge--url-receipt found)))))))
        nil)
    (error ()
      nil)))

(-> fact-resource--retract (fact-resource tool-context hash-table &key (:guard function)) string)
(defun fact-resource--retract (resource context operation &key guard)
  "Retract the observed exact record or one named support in a comparison-guarded write."
  (fact-knowledge--fields operation "fact-retract" :allowed '("op" "support" "reason"))
  (let ((support (gethash "support" operation))
        (reason  (gethash "reason" operation))
        (id      (fact-resource-identifier resource)))
    (when (and (nth-value 1 (gethash "support" operation)) (not (non-empty-string-p support)))
      (fact-resource--fail "support must be a non-empty support ID."))
    (when (and (nth-value 1 (gethash "reason" operation)) (not (non-empty-string-p reason)))
      (fact-resource--fail "reason must be non-empty text."))
    (when (and support (not (fact-resource-knowledge-p resource)))
      (fact-resource--fail "Support IDs require the knowledge feature."))
    (fact-forget (tool-context-configuration context) id :support support :reason reason :guard guard
                 :source-conversation (conversation-identifier (tool-context-conversation context)))
    (format nil "Retracted ~@[support ~A of ~]~A." support (resource-uri resource))))

(-> fact-knowledge--rule-text (list) string)
(defun fact-knowledge--rule-text (rule)
  "Return RULE's premises, guards, bindings and conclusion as text."
  (format nil "~{~A~^ and ~}~@[ where ~{~A~^, ~}~]~@[ with ~{~A~^, ~}~] => ~A"
          (mapcar #'pattern-display (getf (rest rule) :premises))
          (fact-knowledge--guard-texts rule)
          (fact-knowledge--binding-texts rule)
          (pattern-display (getf (rest rule) :conclusion))))

(-> fact-knowledge--guard-texts (list) list)
(defun fact-knowledge--guard-texts (rule)
  "Return RULE's guards as text."
  (mapcar (lambda (guard)
            (format nil "~A ~A ~A"
                    (fact-knowledge--expression-text (second guard))
                    (first guard)
                    (fact-knowledge--expression-text (third guard))))
          (getf (rest rule) :guards)))

(-> fact-knowledge--binding-texts (list) list)
(defun fact-knowledge--binding-texts (rule)
  "Return RULE's bindings as text."
  (mapcar (lambda (binding)
            (format nil "~A = ~A" (first binding)
                    (fact-knowledge--expression-text (second binding))))
          (getf (rest rule) :bindings)))

(-> fact-knowledge--expression-text (t) string)
(defun fact-knowledge--expression-text (expression)
  "Return a rule EXPRESSION in infix-style text people read."
  (cond
    ((variable-p expression)
     expression)
    ((and (expression-call-p expression)
          (= (length expression) 3)
          (member (first expression) '("+" "-" "*" "/") :test #'string=))
     (format nil "(~A ~A ~A)"
             (fact-knowledge--expression-text (second expression))
             (first expression)
             (fact-knowledge--expression-text (third expression))))
    ((expression-call-p expression)
     (format nil "~A(~{~A~^, ~})" (first expression)
             (mapcar #'fact-knowledge--expression-text (rest expression))))
    (t
     (term-display expression))))

(-> fact-knowledge--define-contract (tool-context hash-table) string)
(defun fact-knowledge--define-contract (context operation)
  "Propose a contract and admit its exact content only after command authorization."
  (fact-knowledge--fields operation "contract-define"
                            :allowed  '("op" "id" "tool" "when" "requires" "effects" "observes"
                                        "accepts" "description" "scope")
                            :required '("id" "tool"))
  (let* ((configuration (tool-context-configuration context))
         (scope         (fact-knowledge--scope operation))
         (workspace     (knowledge--owner configuration scope)))
    (multiple-value-bind (identifier changed-p version)
        (knowledge-define-contract configuration
                                   :id                  (gethash "id" operation)
                                   :tool                (gethash "tool" operation)
                                   :when                (gethash "when" operation)
                                   :requires            (gethash "requires" operation #())
                                   :effects             (gethash "effects" operation #())
                                   :observes            (gethash "observes" operation #())
                                   :accepts             (gethash "accepts" operation #())
                                   :description         (gethash "description" operation)
                                   :scope scope :admit nil
                                   :source-conversation (conversation-identifier
                                                         (tool-context-conversation context)))
      (let* ((entry    (gethash (list scope workspace identifier)
                               (knowledge-base-contracts-table (knowledge-base-read configuration))))
             (contract (getf entry :contract))
             (active-p (knowledge-contract-admitted-p entry))
             (decision
               (unless active-p
                 (tool-context-authorize-command
                  context
                  (with-standard-io-syntax
                    (format nil "contract.admit -- ~(~A~) ~A v~D: ~S"
                            scope identifier version contract))
                  (config :working-directory configuration)))))
        (cond
          (active-p
           (format nil "Contract ~A version ~D is unchanged and active." identifier version))
          ((eq decision ':deny)
           (format nil "~:[Contract ~A version ~D is unchanged~;Proposed contract ~A version ~D~]; admission was declined, so that version has no runtime effects."
                   changed-p identifier version))
          (t
           (knowledge-admit-contract configuration identifier :scope scope
                                     :contract contract :version version
                                     :by                             decision)
           (format nil "Admitted contract ~A version ~D." identifier version)))))))

(-> fact-knowledge--define-rule (tool-context hash-table) string)
(defun fact-knowledge--define-rule (context operation)
  "Define a validated workspace rule from OPERATION and describe its version."
  (fact-knowledge--fields operation "rule-define"
                          :allowed  '("op" "id" "premises" "guards" "bindings" "conclusion" "description" "predicates")
                          :required '("id" "premises" "conclusion"))
  (multiple-value-bind (id version)
      (knowledge-define-rule
       (tool-context-configuration context)
       (list :id          (gethash "id" operation)
             :premises    (fact-knowledge--list (gethash "premises" operation) "premises")
             :guards      (fact-knowledge--list (gethash "guards" operation #()) "guards")
             :bindings    (fact-knowledge--list (gethash "bindings" operation #()) "bindings")
             :conclusion  (fact-knowledge--list (gethash "conclusion" operation) "conclusion")
             :description (gethash "description" operation)
             :schemas     (mapcar #'knowledge-schema-from-json
                                  (fact-knowledge--list (gethash "predicates" operation #()) "predicates")))
       :source-conversation (conversation-identifier (tool-context-conversation context)))
    (format nil "Defined rule ~A version ~D." id version)))

(-> fact-knowledge--retire (tool-context hash-table string) string)
(defun fact-knowledge--retire (context operation name)
  "Retire one named definition in its exact scope, authorizing removal of an admitted contract."
  (let* ((kind  (cond
                  ((string= name "predicate-retire")
                   ':schema-retired)
                  ((string= name "contract-retire")
                   ':contract-retired)
                  (t
                   ':diagnosis-retired)))
         (field (if (eq kind ':schema-retired) "predicate" "id")))
    (fact-knowledge--fields operation name :allowed (list "op" field "scope") :required (list field))
    (let* ((id            (gethash field operation))
           (scope         (fact-knowledge--scope operation))
           (configuration (tool-context-configuration context))
           (conversation  (tool-context-conversation context))
           (guard         nil))
      (unless (funcall (if (eq kind ':schema-retired) #'predicate-name-p #'rule-name-p) id)
        (fact-resource--fail "~A needs a valid ~A." name field))
      (when (eq kind ':contract-retired)
        (let* ((key   (list scope (knowledge--owner configuration scope) id))
               (entry (copy-tree (gethash key (knowledge-base-contracts-table (knowledge-base-read configuration))))))
          (when-let ((admission (getf entry :admission)))
            (when (eq ':deny (tool-context-authorize-command
                              context
                              (with-standard-io-syntax
                                (format nil "contract.retire -- ~(~A~) ~A v~D: ~S"
                                        scope id (getf entry :contract-version) (getf admission :contract)))
                              (config :working-directory configuration)))
              (error 'tool-authority-denied :tool-name "resource.edit" :message "Contract retirement was declined.")))
          (setf guard (lambda (current)
                        (unless (knowledge--contract-data-equal-p entry current)
                          (fact-resource--fail "Contract ~A changed before retirement. Try again." id))))))
      (knowledge-retire-definition configuration kind id :scope scope :guard guard
                                   :source-conversation (conversation-identifier conversation))
      (format nil "Retired ~(~A~) ~A ~A." scope
              (ecase kind
                (:schema-retired
                 "predicate")
                (:contract-retired
                 "contract")
                (:diagnosis-retired
                 "diagnosis"))
              id))))

(-> fact-resource--apply-collection (fact-resource tool-context hash-table) string)
(defun fact-resource--apply-collection (resource context operation)
  "Apply one assertion or admitted definition in RESOURCE's scope."
  (let ((name          (gethash "op" operation))
        (definitions-p (and (fact-resource-knowledge-p resource) (eq (fact-resource-kind resource) ':relevant))))
    (cond
      ((equal name "fact-assert")
       (fact-resource--remember resource context operation))
      ((and definitions-p (equal name "predicate-define"))
       (fact-knowledge--define (tool-context-configuration context) operation))
      ((and definitions-p (equal name "rule-define"))
       (fact-knowledge--define-rule context operation))
      ((and definitions-p (equal name "contract-define"))
       (fact-knowledge--define-contract context operation))
      ((and definitions-p (member name '("predicate-retire" "contract-retire" "diagnosis-retire") :test #'equal))
       (fact-knowledge--retire context operation name))
      (t
       (fact-resource--fail "~A accepts fact-assert~:[~;, predicate-define, rule-define, contract-define, predicate-retire, contract-retire and diagnosis-retire~]."
                            (resource-uri resource) definitions-p)))))

(-> fact-resource--apply-item (fact-resource tool-context hash-table &key (:observation fact-observation)) string)
(defun fact-resource--apply-item (resource context operation &key observation)
  "Apply one guarded write against the direct record captured in OBSERVATION."
  (let* ((snapshot      (fact-observation-snapshot observation))
         (expected      (getf snapshot :record))
         (configuration (tool-context-configuration context))
         (uri           (resource-uri resource))
         (id            (fact-resource-identifier resource))
         (name          (gethash "op" operation)))
    (unless expected
      (fact-resource--fail "~A has no stored assertion to replace or retract." uri))
    (flet ((guard (base)
             (unless (equal expected (fact-resource--record-snapshot (fact-find configuration id :base base)))
               (fact-resource--fail "~A has changed since this observation. Reread it before editing." uri))))
      (cond
        ((equal name "fact-replace")
         (fact-resource--remember resource context operation :existing (rest expected) :guard #'guard))
        ((equal name "fact-retract")
         (fact-resource--retract resource context operation :guard #'guard))
        (t
         (fact-resource--fail "~A accepts fact-replace and fact-retract." uri))))))

(-> fact-resource--edit-observation (fact-resource tool-context string) fact-observation)
(defun fact-resource--edit-observation (resource context revision)
  "Resolve an edit revision in the current conversation, workspace and participant context."
  (let* ((uri         (resource-uri resource))
         (state       (handler-case
                          (resource-item-find-observation-state (tool-context-conversation context) resource revision)
                        (resource-revision-stale ()
                          (fact-resource--fail "Revision ~A was not observed for ~A or has expired. Reread it first."
                                               revision uri))))
         (observation (resource-observation-state-observation state))
         (snapshot    (fact-observation-snapshot observation)))
    (unless (and (equal *fact-owner* (getf snapshot :owner))
                 (equal (knowledge--workspace (tool-context-configuration context)) (getf snapshot :workspace)))
      (fact-resource--fail "Reread ~A in the current workspace and participant context before editing." uri))
    observation))

(-> fact-resource--edit-collection (fact-resource tool-context vector) tool-result)
(defun fact-resource--edit-collection (resource context operations)
  "Execute OPERATIONS in order, without rolling back successful writes."
  (flet ((apply-one (operation)
           (unless (hash-table-p operation)
             (fact-resource--fail "Each fact operation must be an object."))
           (fact-resource--apply-collection resource context operation)))
    (if (= (length operations) 1)
        (tool-success (apply-one (aref operations 0)))
        (let ((successes 0)
              (denied-p  nil))
          (let ((report
                  (with-output-to-string (stream)
                    (loop for operation across operations
                          for index from 1
                          do (handler-case
                                 (let ((summary (apply-one operation)))
                                   (incf successes)
                                   (format stream "~D. ~A~%" index summary))
                               ((or tool-error fact-error knowledge-error command-authorization-unavailable) (condition)
                                 (when (typep condition '(or tool-authority-denied command-authorization-unavailable))
                                   (setf denied-p t))
                                 (format stream "~D. Failed: ~A~%" index (autolith-error-message condition))))))))
            (if (plusp successes)
                (tool-success report)
                (tool-failure report :denied-p denied-p)))))))

(-> fact-knowledge--write-state (knowledge-view) hash-table)
(defun fact-knowledge--write-state (view)
  "Snapshot supported derivations and conflicts without advancing any viewer cursor."
  (let ((state (make-hash-table :test #'equal)))
    (maphash (lambda (identifier node)
               (when (node-supported-p node)
                 (setf (gethash identifier state)
                       (list :derived   (node-derived-p node)
                             :conflicts (sort (copy-list (node-conflicts node)) #'string<)))))
             (view-nodes view))
    state))

(-> fact-knowledge--write-feedback (hash-table knowledge-view) (option string))
(defun fact-knowledge--write-feedback (before view)
  "Summarize new derivations and conflicts in VIEW, with at most eight bounded entries."
  (let ((derived    nil)
        (conflicted nil))
    (maphash
     (lambda (identifier node)
       (when (node-supported-p node)
         (let ((old (gethash identifier before)))
           (when (and (node-derived-p node) (not (getf old :derived)))
             (push node derived))
           (when (and (node-conflicts node)
                      (not (equal (getf old :conflicts)
                                  (sort (copy-list (node-conflicts node)) #'string<))))
             (push node conflicted)))))
     (view-nodes view))
    (when (or derived conflicted (view-incomplete view) (view-errors view))
      (let ((entries (append (mapcar (lambda (node) (cons "Conflict" node))
                                    (sort conflicted #'string< :key #'node-identifier))
                             (mapcar (lambda (node) (cons "Derived" node))
                                     (sort derived #'string< :key #'node-identifier)))))
        (with-output-to-string (stream)
          (format stream "Symbolic feedback: ~D new conclusion~:P, ~D conflict update~:P."
                  (length derived) (length conflicted))
          (loop for (label . node) in entries
                for text = (format nil "fact:id/~A ~A" (node-identifier node) (fact-text node))
                repeat 8
                do (format stream "~%~A: ~A" label
                           (if (> (length text) 240)
                               (concatenate 'string (subseq text 0 237) "...")
                               text)))
          (when (> (length entries) 8)
            (format stream "~%~D more entries omitted." (- (length entries) 8)))
          (when (or (view-incomplete view) (view-errors view))
            (format stream "~%Evaluation is incomplete; read fact:relevant for details.")))))))

(defmethod resource-tool-edit
    ((resource fact-resource) (tool resource-edit-tool) (context tool-context) (arguments hash-table))
  "Apply one revision-guarded item operation or a batch of collection operations."
  (declare (ignore tool))
  (let ((item-p     (eq (fact-resource-kind resource) ':item))
        (operations (tool-argument arguments "operations" :required t)))
    (multiple-value-bind (revision supplied-p) (gethash "base-revision" arguments)
      (when (and (or item-p supplied-p) (not (non-empty-string-p revision)))
        (fact-resource--fail "base-revision must be a non-empty revision returned by resource.read."))
      (unless (and (fact-resource--array-p operations) (plusp (length operations)))
        (fact-resource--fail "Fact edit operations must be a non-empty JSON array."))
      (when (and item-p (not (and (= (length operations) 1) (hash-table-p (aref operations 0)))))
        (fact-resource--fail "An exact fact accepts exactly one operation object per edit."))
      (let* ((observation (when supplied-p (fact-resource--edit-observation resource context revision)))
             (feedback-p  (and (fact-resource-knowledge-p resource)
                               (some (lambda (operation)
                                       (and (hash-table-p operation)
                                            (member (gethash "op" operation)
                                                    '("fact-assert" "fact-replace" "rule-define")
                                                    :test #'equal)))
                                     operations)))
             (before      (when feedback-p
                            (handler-case
                                (fact-knowledge--write-state
                                 (knowledge-view-current (tool-context-configuration context)))
                              ((or knowledge-error fact-error file-error) ()
                                nil)))))
        (handler-case
            (let* ((result (if item-p
                               (tool-success (fact-resource--apply-item resource context (aref operations 0)
                                                                       :observation observation))
                               (fact-resource--edit-collection resource context operations)))
                   (feedback
                     (when (and feedback-p (tool-result-success-p result))
                       (if before
                           (handler-case
                               (fact-knowledge--write-feedback
                                before (knowledge-view-current (tool-context-configuration context)))
                             ((or knowledge-error fact-error file-error) (condition)
                               (let ((message (princ-to-string condition)))
                                 (format nil "Write succeeded; symbolic feedback unavailable: ~A"
                                         (subseq message 0 (min 240 (length message)))))))
                           "Write succeeded; symbolic feedback unavailable."))))
              (if feedback
                  (tool-success (format nil "~A~%~A" (tool-result-content result) feedback))
                  result))
          ((or knowledge-error fact-error) (condition)
            (fact-resource--fail "~A" (autolith-error-message condition))))))))
