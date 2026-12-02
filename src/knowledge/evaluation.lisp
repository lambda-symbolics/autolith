(in-package #:autolith)

;;;; -- Knowledge Evaluation --

(defparameter *knowledge-match-limit* 4096
  "Maximum rule conclusions before evaluation is marked incomplete.")

(defparameter *knowledge-step-limit* 250000
  "Maximum candidate claims examined before evaluation is marked incomplete.")

(defparameter *knowledge-error-limit* 32
  "The most rule evaluation errors one view retains.")

(defparameter *knowledge-basis-order*
  '(:observation :user-assertion :model-proposal :assumption)
  "The canonical order of bases within a basis set.")

(defclass knowledge-view ()
  ((base
    :initarg       :base
    :reader        knowledge-view-base
    :type          knowledge-base
    :documentation "The folded log the view was evaluated from.")
   (check
    :initarg       :check
    :initform      (evidence-check-create)
    :reader        knowledge-view-check
    :type          evidence-check
    :documentation "The shared provenance checks used for every stored fact.")
   (workspace
    :initarg       :workspace
    :reader        knowledge-view-workspace
    :type          (option string)
    :documentation "The workspace whose visible knowledge the view holds.")
   (now
    :initarg       :now
    :reader        knowledge-view-now
    :type          timestamp
    :documentation "The time validity and expiry were evaluated at.")
   (nodes
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-view-nodes
    :type          hash-table
    :documentation "Evaluated claims by identifier, stored and derived.")
   (supported
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-view-supported
    :type          hash-table
    :documentation "Supported positive nodes by predicate.")
   (negated
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-view-negated
    :type          hash-table
    :documentation "Supported negated nodes by predicate.")
   (argument-index
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-view-argument-index
    :type          hash-table
    :documentation "Supported positive nodes by (PREDICATE POSITION STRING-TERM).")
   (incomplete
    :initform      nil
    :accessor      knowledge-view-incomplete
    :type          list
    :documentation "Identifiers of rules whose evaluation hit a work limit.")
   (errors
    :initform      nil
    :accessor      knowledge-view-errors
    :type          list
    :documentation "The plists that describe failed rule computations.")
   (matches
    :initform      0
    :accessor      knowledge-view-matches
    :type          (integer 0)
    :documentation "Rule conclusions derived so far.")
   (steps
    :initform      0
    :accessor      knowledge-view-steps
    :type          (integer 0)
    :documentation "Candidate claims examined so far.")
   (boundary
    :initform      nil
    :accessor      knowledge-view-boundary
    :type          (option timestamp)
    :documentation "The earliest later time a support or evidence starts or stops being valid."))
  (:documentation "Knowledge visible from one workspace, evaluated at one time."))


;;;; -- Node Status --

(-> fact-supported-p (fact) boolean)
(defun fact-supported-p (node)
  "Return true when an applicable support or a derivation supports NODE."
  (and (or (fact-justifications node)
           (find ':current (fact-supports node)
                 :key (lambda (support) (getf support :state))))
       t))

(-> fact-derived-p (fact) boolean)
(defun fact-derived-p (node)
  "Return true when a rule derives NODE."
  (and (fact-justifications node) t))

(-> fact-negated-p (fact) boolean)
(defun fact-negated-p (node)
  "Return true when NODE claims an explicit negation."
  (knowledge-negation-p (fact-proposition node)))

(-> fact-status (knowledge-view fact) keyword)
(defun fact-status (view node)
  "Return NODE's logical status: :SUPPORTED, :CONFLICTED, :REFUTED, or :UNKNOWN.

A supported claim contradicted by another supported claim is conflicted; an
unsupported claim whose explicit negation is supported is refuted."
  (cond
    ((and (fact-supported-p node) (fact-conflicts node))
     ':conflicted)
    ((fact-supported-p node)
     ':supported)
    ((and (fact-proposition node) (knowledge--opposite-nodes view node))
     ':refuted)
    (t
     ':unknown)))

(-> fact-applicability (fact) keyword)
(defun fact-applicability (node)
  "Return whether NODE applies now, or the strongest reason it does not.

A supported claim is :CURRENT. Otherwise the reason is taken from its supports:
:STALE when evidence changed or disappeared, then :UNVERIFIED, :EXPIRED,
:PENDING, :RETRACTED, and :UNKNOWN when it has no supports at all."
  (if (fact-supported-p node)
      ':current
      (let ((states (mapcar (lambda (support) (getf support :state))
                            (fact-supports node))))
        (cond
          ((intersection states '(:changed :missing))
           ':stale)
          ((member ':unverified states)
           ':unverified)
          ((member ':expired states)
           ':expired)
          ((member ':pending states)
           ':pending)
          ((member ':retracted states)
           ':retracted)
          (t
           ':unknown)))))

(-> knowledge--opposite-nodes (knowledge-view fact) list)
(defun knowledge--opposite-nodes (view node)
  "Return all supported claims in VIEW that explicitly contradict NODE.

Storage scope identifies ownership, not a separate truth domain within a view."
  (let* ((proposition (fact-proposition node))
         (opposite    (if (knowledge-negation-p proposition)
                          (second proposition)
                          (list :not proposition)))
         (index       (if (fact-negated-p node)
                          (knowledge-view-supported view)
                          (knowledge-view-negated view))))
    (remove-if-not
     (lambda (candidate)
       (knowledge-propositions-equal-p opposite (fact-proposition candidate)))
     (gethash (knowledge-proposition-predicate proposition) index))))


;;;; -- Bases --

(-> knowledge--basis-set (list) list)
(defun knowledge--basis-set (bases)
  "Return BASES as a canonical, duplicate-free basis set."
  (remove-if-not (lambda (basis) (member basis bases)) *knowledge-basis-order*))

(-> knowledge--add-basis-set (fact list) null)
(defun knowledge--add-basis-set (node set)
  "Add basis SET to NODE, keeping every minimal set.

Canonical sets draw from the four bases, so there are at most sixteen sets."
  (let ((sets (fact-bases node)))
    (unless (some (lambda (existing) (subsetp existing set)) sets)
      (setf (fact-bases node)
            (cons set (remove-if (lambda (existing) (subsetp set existing)) sets)))))
  nil)

(-> knowledge--premise-basis-sets (list) list)
(defun knowledge--premise-basis-sets (premises)
  "Return every distinct union of one basis set from each of PREMISES.

Canonicalizing after each premise bounds the intermediate result by the
sixteen subsets of the four bases, rather than the number of proof paths."
  (let ((sets (list nil)))
    (dolist (premise premises sets)
      (setf sets
            (remove-duplicates
             (loop for set in sets
                   append (loop for alternative in (fact-bases premise)
                                collect (knowledge--basis-set (append set alternative))))
             :test #'equal)))))

(defparameter *knowledge-established-bases* '(:observation :user-assertion)
  "The bases a fact may rest on to satisfy a gate or an action's requirement by default.")

(-> fact-admissible-p (knowledge-view fact &key (:accepted list)) boolean)
(defun fact-admissible-p
    (view node &key (accepted *knowledge-established-bases*))
  "Return true when NODE may justify an action, a gate, or a diagnosis.

The view must be complete and error-free, and some complete support path must
rest only on ACCEPTED bases with no conflicted premise. Independent paths are
alternatives; a disputed derivation does not disqualify a clean observation."
  (when (or (knowledge-view-incomplete view) (knowledge-view-errors view))
    (return-from fact-admissible-p nil))
  (let ((states (make-hash-table :test #'eq)))
    (labels ((accepted-support-p (support)
               (and (eq (getf support :state) ':current)
                    (member (getf support :basis) accepted)))

             (accepted-justification-p (justification)
               (every (lambda (identifier)
                        (let ((premise (knowledge-view-node view identifier)))
                          (and premise (admissible-p premise))))
                      (getf justification :premises)))

             (admissible-p (candidate)
               (multiple-value-bind (state known-p) (gethash candidate states)
                 (if known-p
                     (eq state ':accepted)
                     (progn
                       (setf (gethash candidate states) ':visiting)
                       (let ((admitted-p
                               (and (fact-supported-p candidate)
                                    (not (fact-conflicts candidate))
                                    (or (some #'accepted-support-p
                                              (fact-supports candidate))
                                        (some #'accepted-justification-p
                                              (fact-justifications candidate))))))
                         (setf (gethash candidate states)
                               (if admitted-p ':accepted ':rejected))
                         (and admitted-p t)))))))
      (admissible-p node))))

(-> fact-observed-p (fact &key (:accepted list)) boolean)
(defun fact-observed-p (node &key (accepted '(:observation :user-assertion)))
  "Return true when some path supporting NODE rests only on ACCEPTED bases.

For decisions, use FACT-ADMISSIBLE-P to validate the view and every premise
of a support path."
  (and (some (lambda (set) (subsetp set accepted)) (fact-bases node)) t))


;;;; -- Building the View --

(-> knowledge--view-node
    (knowledge-view string
     &key (:proposition list) (:scope fact-scope) (:workspace (option string)) (:owner (option string)))
    fact)
(defun knowledge--view-node (view identifier &key proposition scope workspace owner)
  "Return VIEW's fact IDENTIFIER, creating its canonical projection when absent."
  (let ((existing (knowledge-view-node view identifier)))
    (when (and existing
               (not (and (equal (fact-proposition existing) proposition)
                         (eq (fact-scope existing) scope)
                         (equal (fact-workspace existing) workspace)
                         (equal (fact-owner existing) owner))))
      (knowledge--fail ':identifier-collision identifier "Fact identifier ~A names a different fact." identifier))
    (or existing
        (setf (gethash identifier (knowledge-view-nodes view))
              (fact--snapshot (knowledge-view-base view)
                              (list :id identifier :proposition proposition
                                    :scope scope :workspace workspace :owner owner))))))

(-> knowledge--index-supported (knowledge-view fact) null)
(defun knowledge--index-supported (view node)
  "Index supported NODE for rule matching, once."
  (let* ((proposition (fact-proposition node))
         (predicate   (knowledge-proposition-predicate proposition)))
    (if (fact-negated-p node)
        (pushnew node (gethash predicate (knowledge-view-negated view)))
        (unless (member node (gethash predicate (knowledge-view-supported view)))
          (push node (gethash predicate (knowledge-view-supported view)))
          (loop for term in (knowledge-proposition-arguments proposition)
                for position from 0
                when (stringp term)
                  do (push node (gethash (list predicate position term)
                                         (knowledge-view-argument-index view)))))))
  nil)

(-> knowledge--note-boundaries (knowledge-view list (option list)) null)
(defun knowledge--note-boundaries (view support evidence)
  "Lower VIEW's boundary to SUPPORT's or EVIDENCE's next validity change.

A support becomes valid at its valid-from time and stops being valid the
second after its valid-until time, so those are the instants that change it."
  (let ((now (knowledge-view-now view)))
    (dolist (time (list (getf support :valid-from)
                        (let ((until (getf support :valid-until))) (and until (1+ until)))
                        (let ((until (and evidence (getf evidence :valid-until))))
                          (and until (1+ until)))))
      (when (and time (> time now)
                 (or (null (knowledge-view-boundary view))
                     (< time (knowledge-view-boundary view))))
        (setf (knowledge-view-boundary view) time))))
  nil)

(-> knowledge--evaluate-stored (knowledge-view evidence-check) null)
(defun knowledge--evaluate-stored (view check)
  "Evaluate every visible stored fact and index formal propositions for rules."
  (let ((base (knowledge-view-base view))
        (workspace (knowledge-view-workspace view)))
    (loop for entry being the hash-values of (knowledge-base-claims base)
          when (and (null (getf entry :forgotten-at))
                    (knowledge-visible-p (getf entry :scope) (getf entry :workspace) workspace
                                         :owner (getf entry :owner)))
            do (let ((node (or (knowledge-view-node view (getf entry :id))
                              (setf (gethash (getf entry :id) (knowledge-view-nodes view))
                                    (fact--snapshot base entry)))))
                 (setf (fact-supports node) nil)
                 (dolist (identifier (getf entry :supports))
                   (let ((support (knowledge-base-support base identifier)))
                     (knowledge--note-boundaries view support nil)
                     (dolist (evidence-id (knowledge-support-evidence-identifiers support))
                       (knowledge--note-boundaries view support
                                                   (knowledge-base-evidence-record base evidence-id)))
                     (multiple-value-bind (state reason)
                         (evidence-check-support check base support)
                       (let ((evaluated (copy-tree support)))
                         (setf (getf evaluated :id) identifier
                               (getf evaluated :state) state
                               (getf evaluated :reason) reason)
                         (push evaluated (fact-supports node)))
                       (when (eq state ':current)
                         (knowledge--add-basis-set node (list (getf support :basis)))))))
                 (when (and (fact-proposition node) (fact-supported-p node))
                   (knowledge--index-supported view node)))))
  nil)

(-> knowledge--rule-order (list) list)
(defun knowledge--rule-order (rules)
  "Return RULES so that each runs after every rule concluding a predicate it reads."
  (let ((producers (make-hash-table :test #'equal))
        (visited   (make-hash-table :test #'eq))
        (ordered   nil))
    (dolist (item rules)
      (push item (gethash (knowledge-rule-conclusion-predicate (third item)) producers)))
    (labels ((visit (item)
               (unless (gethash item visited)
                 (setf (gethash item visited) t)
                 (dolist (predicate (knowledge-rule-premise-predicates (third item)))
                   (mapc #'visit (gethash predicate producers)))
                 (push item ordered))))
      (mapc #'visit rules))
    (nreverse ordered)))

(-> knowledge--relevant-rules (list list) list)
(defun knowledge--relevant-rules (rules goals)
  "Return the RULES that can contribute to predicates in GOALS, or all when GOALS is empty."
  (if (null goals)
      rules
      (let ((needed  (make-hash-table :test #'equal))
            (pending (copy-list goals)))
        (loop while pending
              do (let ((predicate (pop pending)))
                   (unless (gethash predicate needed)
                     (setf (gethash predicate needed) t)
                     (dolist (item rules)
                       (when (string= (knowledge-rule-conclusion-predicate (third item))
                                      predicate)
                         (setf pending (append (knowledge-rule-premise-predicates (third item))
                                               pending)))))))
        (remove-if-not (lambda (item)
                         (gethash (knowledge-rule-conclusion-predicate (third item)) needed))
                       rules))))

(-> knowledge--candidates (knowledge-view list list) list)
(defun knowledge--candidates (view pattern environment)
  "Return supported nodes that could match positive PATTERN under ENVIRONMENT.

A bound or literal string argument selects candidates through the argument index."
  (let ((predicate (first pattern)))
    (loop for item in (rest pattern)
          for position from 0
          for value = (if (knowledge-variable-p item)
                          (rest (assoc item environment :test #'string=))
                          item)
          when (stringp value)
            do (return-from knowledge--candidates
                 (values (gethash (list predicate position value)
                                  (knowledge-view-argument-index view)))))
    (values (gethash predicate (knowledge-view-supported view)))))

(-> knowledge--unify (list list list) (values list boolean))
(defun knowledge--unify (pattern proposition environment)
  "Extend ENVIRONMENT so PATTERN's arguments match PROPOSITION's, or fail.

Return the extended environment and whether matching succeeded."
  (let ((result environment))
    (loop for item in (rest pattern)
          for term in (knowledge-proposition-arguments proposition)
          do (if (knowledge-variable-p item)
                 (let ((bound (assoc item result :test #'string=)))
                   (cond
                     ((null bound)
                      (push (cons item term) result))
                     ((not (knowledge-term= (rest bound) term))
                      (return-from knowledge--unify (values nil nil)))))
                 (unless (knowledge-term= item term)
                   (return-from knowledge--unify (values nil nil)))))
    (values result t)))

(-> knowledge--instantiate-term (t list) t)
(defun knowledge--instantiate-term (item environment)
  "Return the value from ENVIRONMENT if ITEM is a bound variable. Otherwise return ITEM."
  (if (knowledge-variable-p item)
      (if-let ((binding (assoc item environment :test #'string=))) (rest binding) item)
      item))

(-> knowledge--instantiate-pattern (list list) list)
(defun knowledge--instantiate-pattern (pattern environment)
  "Replace the bound variables in PATTERN with their values from ENVIRONMENT."
  (if (knowledge-negation-p pattern)
      (list :not (knowledge--instantiate-pattern (second pattern) environment))
      (cons (first pattern)
            (mapcar (lambda (item) (knowledge--instantiate-term item environment))
                    (rest pattern)))))

(-> knowledge--instantiate (list list) list)
(defun knowledge--instantiate (pattern environment)
  "Return PATTERN with its variables replaced by their values in ENVIRONMENT."
  (if (knowledge-negation-p pattern)
      (list :not (knowledge--instantiate (second pattern) environment))
      (cons (first pattern)
            (mapcar (lambda (item)
                      (if (knowledge-variable-p item)
                          (rest (assoc item environment :test #'string=))
                          item))
                    (rest pattern)))))

(-> knowledge--negation-nodes (knowledge-view list list &key (:test (option function))) list)
(defun knowledge--negation-nodes (view pattern environment &key test)
  "Return all supported explicit negations of PATTERN under ENVIRONMENT.

When TEST is given, include only negations it accepts. Distinct visible scopes
are independent support paths even when their propositions agree."
  (let ((atom (knowledge--instantiate pattern environment)))
    (remove-if-not (lambda (node)
                     (and (knowledge-propositions-equal-p
                           (second (fact-proposition node)) atom)
                          (or (null test) (funcall test node))))
                   (gethash (first atom) (knowledge-view-negated view)))))

(-> knowledge--record-error
    (knowledge-view list &key (:version integer) (:message string)) null)
(defun knowledge--record-error (view entry &key version message)
  "Record a failed computation of VERSION of rule ENTRY in VIEW."
  (when (< (length (knowledge-view-errors view)) *knowledge-error-limit*)
    (pushnew (list :rule (getf entry :id) :owner (knowledge--rule-owner-key entry)
                   :version version :message message)
             (knowledge-view-errors view)
             :test #'equal))
  nil)

(-> knowledge--conclude
    (knowledge-view list
     &key (:rule list) (:version integer) (:premises list) (:environment list))
    null)
(defun knowledge--conclude (view entry &key rule version premises environment)
  "Derive RULE's conclusion for one complete match of PREMISES under ENVIRONMENT."
  (let ((table (make-hash-table :test #'equal)))
    (loop for (variable . value) in environment
          do (setf (gethash variable table) value))
    (handler-case
        (progn
          (dolist (binding (getf (rest rule) :bindings))
            (setf (gethash (first binding) table)
                  (knowledge-evaluate-expression (second binding) table)))
          (when (every (lambda (guard) (knowledge-guard-holds-p guard table))
                       (getf (rest rule) :guards))
            (let* ((pattern     (getf (rest rule) :conclusion))
                   (proposition (knowledge--instantiate
                                 pattern
                                 (loop for variable being the hash-keys of table
                                         using (hash-value value)
                                       collect (cons variable value))))
                   (schema      (knowledge-base-schema (knowledge-view-base view)
                                                       (knowledge-proposition-predicate proposition)
                                                       :workspace (knowledge-view-workspace view))))
              (unless (and schema (knowledge-proposition-valid-p proposition schema))
                (knowledge--fail ':evaluation proposition
                                 "The conclusion does not fit the schema of ~A."
                                 (knowledge-proposition-predicate proposition)))
              (let* ((workspace-p         (or (eq (getf entry :scope) ':workspace)
                                              (some (lambda (premise)
                                                      (eq (fact-scope premise) ':workspace))
                                                    premises)))
                     (personal-p          (some (lambda (premise) (eq (fact-scope premise) ':personal)) premises))
                     (scope               (cond (personal-p ':personal) (workspace-p ':workspace) (t ':global)))
                     (fact-owner          (and personal-p *fact-owner*))
                     (workspace           (and workspace-p (not personal-p) (knowledge-view-workspace view)))
                     (stored              (fact--matching-claim (knowledge-view-base view) proposition
                                                                :scope scope :workspace workspace :owner fact-owner))
                     (node                (knowledge--view-node
                                           view
                                           (or (getf stored :id)
                                               (knowledge--checked-claim-identifier
                                                (knowledge-view-base view) proposition :scope scope
                                                :workspace workspace :owner fact-owner))
                                           :proposition proposition
                                           :scope       scope
                                           :workspace   workspace
                                           :owner       fact-owner))
                     (premise-identifiers (mapcar #'fact-identifier premises))
                     (owner               (knowledge--rule-owner-key entry))
                     (justification       (knowledge-digest-identifier
                                           #\j (list owner version premise-identifiers))))
                (unless (find justification (fact-justifications node)
                              :key (lambda (item) (getf item :id)) :test #'string=)
                  (incf (knowledge-view-matches view))
                  (push (list :id       justification
                              :rule     (getf entry :id)
                              :owner    owner
                              :version  version
                              :premises premise-identifiers
                              :bindings (loop for binding in (getf (rest rule) :bindings)
                                              collect (cons (first binding)
                                                            (gethash (first binding) table))))
                        (fact-justifications node))
                  (dolist (set (knowledge--premise-basis-sets premises))
                    (knowledge--add-basis-set node set))
                  (knowledge--index-supported view node))))))
      (knowledge-error (condition)
        (knowledge--record-error view entry
                                 :version version
                                 :message (autolith-error-message condition)))))
  nil)

(-> knowledge--run-rule (knowledge-view list) null)
(defun knowledge--run-rule (view item)
  "Derive every conclusion of one active rule ITEM, (ENTRY VERSION RULE), within limits."
  (destructuring-bind (entry version rule) item
    (let ((positive (remove-if #'knowledge-negation-p (getf (rest rule) :premises)))
          (negative (remove-if-not #'knowledge-negation-p (getf (rest rule) :premises))))
      (labels ((exhausted-p ()
                 (or (>= (knowledge-view-matches view) *knowledge-match-limit*)
                     (>= (knowledge-view-steps view) *knowledge-step-limit*)))

               (match-negative (patterns environment premises)
                 (cond
                   ((exhausted-p)
                    (pushnew (getf entry :id) (knowledge-view-incomplete view)
                             :test #'string=))
                   ((null patterns)
                    (knowledge--conclude view entry
                                         :rule        rule
                                         :version     version
                                         :premises    (reverse premises)
                                         :environment environment))
                   (t
                    (dolist (node (knowledge--negation-nodes
                                   view (second (first patterns)) environment))
                      (when (exhausted-p)
                        (pushnew (getf entry :id) (knowledge-view-incomplete view)
                                 :test #'string=)
                        (return))
                      (incf (knowledge-view-steps view))
                      (match-negative (rest patterns) environment (cons node premises))))))

               (match (patterns environment premises)
                 (cond
                   ((exhausted-p)
                    (pushnew (getf entry :id) (knowledge-view-incomplete view)
                             :test #'string=))
                   ((null patterns)
                    (match-negative negative environment premises))
                   (t
                    (dolist (node (knowledge--candidates view (first patterns) environment))
                      (when (exhausted-p)
                        (pushnew (getf entry :id) (knowledge-view-incomplete view)
                                 :test #'string=)
                        (return))
                      (incf (knowledge-view-steps view))
                      (multiple-value-bind (extended matched-p)
                          (knowledge--unify (first patterns) (fact-proposition node)
                                            environment)
                        (when matched-p
                          (match (rest patterns) extended (cons node premises)))))))))
        (match positive nil nil))))
  nil)

(-> knowledge--detect-conflicts (knowledge-view) null)
(defun knowledge--detect-conflicts (view)
  "Mark supported claims that disagree on a keyed value or contradict a negation."
  (let ((groups (make-hash-table :test #'equal)))
    (loop for node being the hash-values of (knowledge-view-nodes view)
          when (and (fact-proposition node) (fact-supported-p node))
            do (if (fact-negated-p node)
                   (dolist (positive (knowledge--opposite-nodes view node))
                     (pushnew (fact-identifier positive)
                              (fact-conflicts node) :test #'string=)
                     (pushnew (fact-identifier node)
                              (fact-conflicts positive) :test #'string=))
                   (when-let ((key (and (fact-schema node)
                                        (knowledge-proposition-key (fact-proposition node)
                                                                   (fact-schema node)))))
                     (push node (gethash (prin1-to-string key) groups)))))
    (loop for nodes being the hash-values of groups
          do (dolist (node nodes)
               (dolist (other nodes)
                 (unless (or (eq node other)
                             (knowledge-propositions-equal-p (fact-proposition node)
                                                             (fact-proposition other)))
                   (pushnew (fact-identifier other) (fact-conflicts node)
                            :test #'string=))))))
  nil)

(-> knowledge--evaluate-rules (knowledge-view list) knowledge-view)
(defun knowledge--evaluate-rules (view goals)
  "Run the active rules relevant to GOALS on VIEW and mark conflicts.

Return VIEW. If GOALS is NIL, run all active rules."
  (let ((rules (knowledge-base-active-rules (knowledge-view-base view)
                                            :workspace (knowledge-view-workspace view))))
    (dolist (item (knowledge--rule-order (knowledge--relevant-rules rules goals)))
      (knowledge--run-rule view item)))
  (knowledge--detect-conflicts view)
  view)

(-> knowledge-evaluate
    (knowledge-base &key (:workspace (option string)) (:check evidence-check) (:goals list))
    knowledge-view)
(defun knowledge-evaluate (base &key workspace check goals)
  "Return the view of BASE from WORKSPACE, with evidence decided by CHECK.

GOALS, a list of predicates, limits rule evaluation to rules that can
contribute to them; by default every active rule runs. A view whose work
limits were reached lists the unfinished rules as incomplete; their absent
conclusions are unknown, never false."
  (let* ((check (or check (evidence-check-create)))
         (view (make-instance 'knowledge-view :base base :check check
                                             :workspace workspace :now (evidence-check-now check)))
         (dependencies-p (loop for evidence being the hash-values of (knowledge-base-evidence base)
                               thereis (eq (first (getf evidence :source)) ':fact))))
    (setf (evidence-check-base check) base
          (evidence-check-view check) view)
    (loop for entry being the hash-values of (knowledge-base-claims base)
          when (and (null (getf entry :forgotten-at))
                    (knowledge-visible-p (getf entry :scope) (getf entry :workspace) workspace
                                         :owner (getf entry :owner)))
            do (setf (gethash (getf entry :id) (evidence-check-facts check))
                     (fact--snapshot base entry)))
    (loop with progress = nil
          repeat (if dependencies-p (1+ (hash-table-count (knowledge-base-claims base))) 1)
          for previous = nil then progress
          do (when dependencies-p
               (maphash (lambda (id outcome)
                          (declare (ignore outcome))
                          (when (eq (first (getf (knowledge-base-evidence-record base id) :source)) ':fact)
                            (remhash id (evidence-check-results check))))
                        (evidence-check-results check)))
             (knowledge--evaluate-stored view check)
             (knowledge--evaluate-rules view (unless dependencies-p goals))
             (setf progress (list (knowledge-view-matches view)
                                  (loop for node being the hash-values of (knowledge-view-nodes view)
                                        count (fact-supported-p node))))
          until (or (equal previous progress) (knowledge-view-incomplete view)))
    view))

(-> knowledge-view-node (knowledge-view string) (option fact))
(defun knowledge-view-node (view identifier)
  "Return VIEW's evaluated claim IDENTIFIER, or NIL."
  (values (gethash identifier (knowledge-view-nodes view))))

(-> knowledge-view-holds (knowledge-view list) list)
(defun knowledge-view-holds (view pattern)
  "Return VIEW's supported claims matching PATTERN, a proposition with variables.

A negated PATTERN matches supported explicit negations."
  (let ((negated-p (knowledge-negation-p pattern))
        (atom      (knowledge-proposition-atom pattern)))
    (remove-if-not
     (lambda (node)
       (nth-value 1 (knowledge--unify atom
                                      (knowledge-proposition-atom
                                       (fact-proposition node))
                                      nil)))
     (if negated-p
         (gethash (first atom) (knowledge-view-negated view))
         (gethash (first atom) (knowledge-view-supported view))))))


;;;; -- Queries --

(defparameter *knowledge-solution-limit* 64
  "The most solutions one pattern query returns.")

(-> knowledge-view-solve (knowledge-view list &key (:limit integer) (:test (option function)))
    (values list boolean))
(defun knowledge-view-solve (view patterns &key (limit *knowledge-solution-limit*) test)
  "Return joint solutions for PATTERNS using VIEW's supported facts.

Each solution is (BINDINGS . NODES). BINDINGS is an alist mapping variables to
terms. NODES lists the facts matching positive patterns in order, then the explicit
negations required by negative patterns. If TEST is supplied, use only facts it accepts.
The second value is true if a result or step limit stopped the search; further
solutions may then exist."
  (let ((positive  (remove-if #'knowledge-negation-p patterns))
        (negative  (remove-if-not #'knowledge-negation-p patterns))
        (solutions nil)
        (count     0)
        (steps     0)
        (cut-p     nil))
    (labels ((match-negative (remaining environment nodes)
               (cond
                 ((or (>= count limit) (>= steps *knowledge-step-limit*))
                  (setf cut-p t))
                 ((null remaining)
                  (incf count)
                  (push (cons (reverse environment) (reverse nodes)) solutions))
                 (t
                  (dolist (node (knowledge--negation-nodes
                                 view (second (first remaining)) environment :test test))
                    (when (or (>= count limit) (>= steps *knowledge-step-limit*))
                      (setf cut-p t)
                      (return))
                    (incf steps)
                    (match-negative (rest remaining) environment (cons node nodes))))))

             (match (remaining environment nodes)
               (cond
                 ((or (>= count limit) (>= steps *knowledge-step-limit*))
                  (setf cut-p t))
                 ((null remaining)
                  (match-negative negative environment nodes))
                 (t
                  (dolist (node (remove-if-not (lambda (node) (or (null test) (funcall test node)))
                                               (knowledge--candidates view (first remaining)
                                                                      environment)))
                    (incf steps)
                    (multiple-value-bind (extended matched-p)
                        (knowledge--unify (first remaining) (fact-proposition node)
                                          environment)
                      (when matched-p
                        (match (rest remaining) extended (cons node nodes)))))))))
      (match positive nil nil))
    (values (nreverse solutions) cut-p)))

(-> knowledge-pattern-text (list) string)
(defun knowledge-pattern-text (pattern)
  "Return PATTERN, possibly negated and with variables, as compact text."
  (if (knowledge-negation-p pattern)
      (format nil "not ~A" (knowledge-pattern-text (second pattern)))
      (format nil "~A(~{~A~^, ~})" (first pattern)
              (mapcar (lambda (item)
                        (if (knowledge-variable-p item) item (knowledge-term-display item)))
                      (rest pattern)))))


;;;; -- Current Views --

(defparameter *knowledge-view-cache-limit* 8
  "Maximum cached views. Each isolated task worktree is its own workspace, so
without a limit every child would leave a whole view and its base behind.")

(defvar *knowledge-view-cache*
  (structlisp:make-fifo-cache :test 'equal :maximum-count *knowledge-view-cache-limit*)
  "The latest view per (knowledge log, workspace), in evaluation order.")

(defvar *knowledge-view-cache-lock* (make-lock "knowledge view cache")
  "Owner lock for view lookup, validation, evaluation and bounded admission.")

(-> knowledge--view-cache-current () structlisp:fifo-cache)
(defun knowledge--view-cache-current ()
  "Return the cache with the current policy, while its owner lock is held."
  (unless (typep *knowledge-view-cache* 'structlisp:fifo-cache)
    (setf *knowledge-view-cache*
          (structlisp:make-fifo-cache :test 'equal :maximum-count *knowledge-view-cache-limit*)))
  (unless (= (structlisp:fifo-cache-maximum-count *knowledge-view-cache*)
             *knowledge-view-cache-limit*)
    (let ((replacement (structlisp:make-fifo-cache
                        :test 'equal :maximum-count *knowledge-view-cache-limit*)))
      (structlisp:fifo-cache-map
       (lambda (key entry) (structlisp:fifo-cache-put replacement key entry))
       *knowledge-view-cache*)
      (setf *knowledge-view-cache* replacement)))
  *knowledge-view-cache*)

(-> knowledge--file-fingerprint (pathname source-observation-context) t)
(defun knowledge--file-fingerprint (pathname sources)
  "Return PATHNAME's observed digest or failure from the shared pass SOURCES."
  (let ((entry (source-observation-context-file sources pathname)))
    (or (source-observation-digest entry) (source-observation-failure entry))))

(-> knowledge--file-unchanged-p (list source-observation-context) boolean)
(defun knowledge--file-unchanged-p (file sources)
  "Return true when cached FILE's fingerprint matches this pass's observation.

Use the same observation for cache validation and any later evidence or prose
assessment, including files modified within a filesystem timestamp tick."
  (destructuring-bind (pathname status fingerprint) file
    (declare (ignore status))
    (and (equal (knowledge--file-fingerprint pathname sources) fingerprint) t)))

(-> knowledge--view-cache-valid-p
    (list knowledge-base &key (:now timestamp) (:sources source-observation-context)) boolean)
(defun knowledge--view-cache-valid-p (entry base &key now sources)
  "Return true when cached ENTRY describes BASE and the observed files at NOW."
  (let ((view (getf entry :view)))
    (and view
         (eq (knowledge-base-graph-token (knowledge-view-base view))
             (knowledge-base-graph-token base))
         (>= now (knowledge-view-now view))
         (let ((boundary (knowledge-view-boundary view)))
           (or (null boundary) (< now boundary)))
         (every (lambda (file) (knowledge--file-unchanged-p file sources))
                (getf entry :files))
         t)))

(-> knowledge-view-current
    (configuration &key (:workspace (option string)) (:sources source-observation-context))
    knowledge-view)
(defun knowledge-view-current (configuration &key workspace
                                                 (sources (source-observation-context-create)))
  "Return the current knowledge view of CONFIGURATION from WORKSPACE.

Reuse a view while its fact graph, observed files and validity boundaries agree.
Views are shared and must not be modified."
  (with-lock-held (*knowledge-view-cache-lock*)
    (let* ((workspace  (or workspace (knowledge--workspace configuration)))
           (base       (knowledge-base-read configuration))
           (now        (knowledge-now))
           (key (list (namestring (configuration-fact-path configuration)) workspace *fact-owner*))
           (cache      (knowledge--view-cache-current))
           (cached     (structlisp:fifo-cache-get cache key)))
      (if (and cached (knowledge--view-cache-valid-p cached base
                                                   :now        now
                                                   :sources    sources))
          (getf cached :view)
          (let* ((check (evidence-check-create
                                :now      now
                                 :facts (fact-list configuration :visibility ':all :base base)
                                :sources  sources))
                 (view         (knowledge-evaluate base :workspace workspace :check check)))
            (unless (source-observation-context-exhausted-p sources)
              (structlisp:fifo-cache-move-to-back cache key)
              (structlisp:fifo-cache-put
               cache key (list :view         view
                               :files        (loop for pathname being the hash-keys
                                                   of (source-observation-context-files sources)
                                                   using (hash-value entry)
                                                   collect (list (pathname pathname)
                                                                 (source-observation-status entry)
                                                                 (or (source-observation-digest entry)
                                                                     (source-observation-failure entry)))))))
            view)))))
