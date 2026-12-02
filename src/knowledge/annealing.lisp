(in-package #:autolith)

(defparameter *annealing-base-turns* 342
  "The model turns before review at age one, three times the measured mean.")

;;;; -- Review State --

(defparameter *annealing-trace-threshold* 15
  "The number of pending experience traces needed to trigger a review.")

(defparameter *annealing-cold-start-trace-threshold* 5
  "The pending traces needed for review without active workspace procedures or rules.")

(defparameter *annealing-conversation-turn-threshold* 21
  "The unreviewed model turns needed to review an uncompacted conversation.")

(defparameter *annealing-trace-limit* 21
  "The most independent traces selected for one review.")

(defparameter *annealing-object-limit* 8
  "The most due objects included in one review.")

(-> annealing--kind (list) keyword)
(defun annealing--kind (object)
  "Return the kind of OBJECT. Older records describe procedures."
  (getf object :kind ':procedure))

(-> annealing--key (list) list)
(defun annealing--key (object)
  "Return the review key of OBJECT."
  (list (annealing--kind object) (getf object :id)))

(-> annealing--entry (knowledge-base string list) (option list))
(defun annealing--entry (base workspace key)
  "Look up the entry for review KEY owned by WORKSPACE."
  (destructuring-bind (kind identifier) key
    (ecase kind
      (:procedure
       (knowledge-base-procedure base workspace identifier))
      (:rule
       (values (gethash (list ':workspace workspace identifier) (knowledge-base-rules base)))))))

(-> annealing--rule-definition (list) (option list))
(defun annealing--rule-definition (entry)
  "Return the active version record of rule ENTRY."
  (when-let ((version (getf entry :active)))
    (knowledge-rule-entry-version entry version)))

(-> annealing--revision (keyword (option list)) (option string))
(defun annealing--revision (kind entry)
  "Return the revision of ENTRY of KIND."
  (when entry
    (ecase kind
      (:procedure
       (annealing-procedure-revision entry))
      (:rule
       (knowledge-digest-identifier #\a (list (getf entry :active) (getf entry :versions)))))))

(-> annealing--entries (knowledge-base string) list)
(defun annealing--entries (base workspace)
  "Return the pairs of kind and entry for definitions owned by WORKSPACE."
  (append (loop for entry in (knowledge-base-procedures base workspace)
                collect (cons ':procedure entry))
          (loop for entry in (knowledge-base-rule-entries base :workspace workspace)
                if (eq (getf entry :scope) ':workspace)
                  collect (cons ':rule entry))))

(-> annealing--entry-time (keyword list) (option timestamp))
(defun annealing--entry-time (kind entry)
  "Return the definition time of ENTRY of KIND."
  (getf (if (eq kind ':rule) (annealing--rule-definition entry) entry) :time))

(-> annealing--dependencies (knowledge-base string list) (option string))
(defun annealing--dependencies (base workspace entry)
  "Return the revision of the upstream rules and schemas used by ENTRY."
  (when-let ((rule (getf (annealing--rule-definition entry) :rule)))
    (let* ((upstream (datalisp:relevant-rules
                      (remove (knowledge--rule-owner-key entry)
                              (knowledge-base-active-rules base :workspace workspace)
                              :key (lambda (item) (knowledge--rule-owner-key (first item))) :test #'equal)
                      (rule-premise-predicates rule)))
           (schemas  (remove-duplicates
                      (loop for definition in (cons rule (mapcar #'third upstream))
                            append (cons (rule-conclusion-predicate definition)
                                         (rule-premise-predicates definition)))
                      :test #'equal)))
      (knowledge-digest-identifier
       #\a (list (sort (loop for (provider) in upstream
                            collect (list (knowledge--rule-owner-key provider)
                                          (annealing--revision ':rule provider)))
                      #'string< :key #'prin1-to-string)
                 (loop for predicate in (sort schemas #'string<)
                       collect (cons predicate
                                     (multiple-value-list
                                      (knowledge-base-schema base predicate :workspace workspace)))))))))

(-> annealing--trace-before-p (experience-trace experience-trace) boolean)
(defun annealing--trace-before-p (left right)
  "Order traces oldest first, breaking ties by ID."
  (let ((left-time  (experience-trace-time left))
        (right-time (experience-trace-time right)))
    (if (= left-time right-time)
        (and (string< (experience-trace-id left) (experience-trace-id right)) t)
        (< left-time right-time))))

(-> annealing--selected-trace-ids (list) list)
(defun annealing--selected-trace-ids (snapshot)
  "Return the IDs selected for review in SNAPSHOT."
  (mapcar (lambda (trace) (getf trace :id)) (getf snapshot :traces)))

(-> annealing-record-valid-p (list) boolean)
(defun annealing-record-valid-p (record)
  "Return true for an annealing record with valid review, turn or setting data."
  (let ((properties (rest record)))
    (and (non-empty-string-p (getf properties :workspace))
         (typep (getf properties :time) 'timestamp)
         (case (first record)
           (:annealing-toggled
            (and (member :enabled-p properties)
                 (typep (getf properties :enabled-p) 'boolean)))
           ((:annealing-compacted :annealing-turn)
            (and (non-empty-string-p (getf properties :conversation))
                 (typep (getf properties :sequence) '(integer 1))
                 (or (eq (first record) ':annealing-turn)
                     (typep (getf properties :turns) '(integer 0)))))
           ((:annealing-reviewed :annealing-rules-reviewed)
            (and (if (eq (first record) ':annealing-reviewed)
                     (let ((ids   (getf properties :traces ':missing))
                           (range (getf properties :manual-range)))
                       (and (proper-list-p ids)
                            (every #'non-empty-string-p ids)
                            (= (length ids) (length (remove-duplicates ids :test #'equal)))
                            (or (null range)
                                (and (experience-trace--range-source-p range)
                                    (< (getf range :after) (getf range :through))))))
                     (and (null (getf properties :traces)) (null (getf properties :manual-range))))
                 (proper-list-p (getf properties :objects))
                 (every (lambda (object)
                          (and (knowledge--properties-p object)
                               (rule-name-p (getf object :id))
                               (eq (annealing--kind object)
                                   (if (eq (first record) ':annealing-reviewed) ':procedure ':rule))
                               (if (member :turns object)
                                   (and (typep (getf object :age) '(integer 1))
                                        (typep (getf object :turns) '(integer 0)))
                                   (and (typep (getf object :age) '(integer 0))
                                        (typep (getf object :maturity) '(real 0))))
                               (typep (getf object :reviewed-at) 'timestamp)))
                        (getf properties :objects))))
           ;; Historical usage records are readable but have no effect on maturity.
           ((:annealing-signal :annealing-rule-signal)
            (and (rule-name-p (getf properties :id))
                 (stringp (getf properties :revision))
                 (member (getf properties :outcome) '(:success :failure))))
           (otherwise
            nil))
         t)))

(-> annealing--state (knowledge-base string) list)
(defun annealing--state (base workspace)
  "Return the immutable review state of WORKSPACE in BASE."
  (gethash workspace (knowledge-base-annealing-table base)))

(-> annealing-enabled-p (configuration &optional (option knowledge-base)) boolean)
(defun annealing-enabled-p (configuration &optional base)
  "Return the workspace setting, using locked BASE when supplied."
  (let ((state (annealing--state (or base (knowledge-base-read configuration))
                                 (knowledge--workspace configuration))))
    (if (getf state :toggle-count)
        (getf state :enabled-p)
        (config :annealing-p configuration))))

(-> annealing--find-object (list list) (option list))
(defun annealing--find-object (key objects)
  "Find the object with KEY in OBJECTS."
  (find key objects :key #'annealing--key :test #'equal))

(-> annealing--object-state (list string &optional keyword) list)
(defun annealing--object-state (state identifier &optional (kind ':procedure))
  "Return the metadata for IDENTIFIER of KIND in STATE."
  (annealing--find-object (list kind identifier) (getf state :objects)))

(-> annealing-sync (configuration &key (:now timestamp)) null)
(defun annealing-sync (configuration &key (now (get-universal-time)))
  "Persist a changed annealing setting at NOW."
  (let* ((workspace (knowledge--workspace configuration))
         (enabled-p (config :annealing-p configuration)))
    (knowledge-transact
     configuration
     (lambda (base)
       (if (eq enabled-p (getf (annealing--state base workspace) :enabled-p t))
           (values nil nil nil)
           (values (list (list :annealing-toggled :workspace workspace
                               :enabled-p enabled-p :time now))
                   nil t)))))
  nil)

(-> annealing-record-apply (knowledge-base list) null)
(defun annealing-record-apply (base record)
  "Fold RECORD into BASE without modifying shared review metadata."
  (let* ((properties (rest record))
         (workspace  (getf properties :workspace))
         (state      (copy-list (annealing--state base workspace))))
    (labels ((save-object (object)
               (let ((object (copy-list object)))
                 (unless (member :turns object)
                   (setf (getf object :age) (1+ (getf object :age 0))
                         (getf object :turns) 0)
                   (dolist (key '(:maturity :uses :successes :failures :last-signal
                                  :success-ids :failure-ids :urgent-p))
                     (remf object key)))
                 (setf (getf state :objects)
                       (cons object (remove (annealing--key object) (getf state :objects)
                                            :key #'annealing--key :test #'equal)))))

             (credit (turns &optional response-time)
               (loop for (kind . entry) in (annealing--entries base workspace)
                     when (and (if (eq kind ':rule) (getf entry :active) (not (getf entry :retired-p)))
                               (or (not response-time)
                                   (<= (or (annealing--entry-time kind entry) 0) response-time)))
                       do (let* ((revision (annealing--revision kind entry))
                                 (prior    (annealing--object-state state (getf entry :id) kind))
                                 (object   (if (equal revision (getf prior :revision))
                                               (copy-list prior)
                                               (list :kind kind :id (getf entry :id) :revision revision
                                                     :age 1 :turns 0
                                                     :dependencies (and (eq kind ':rule)
                                                                        (annealing--dependencies base workspace entry))
                                                     :urgent-p     (and prior t)))))
                            (incf (getf object :turns 0) turns)
                            (save-object object))))

             (advance (key conversation sequence)
               (let ((positions (getf state key)))
                 (when (> sequence (or (rest (assoc conversation positions :test #'equal)) 0))
                   (setf (getf state key)
                         (acons conversation sequence (remove conversation positions :key #'first :test #'equal)))
                   t))))
      (case (first record)
        (:annealing-toggled
         (incf (getf state :toggle-count 0))
         (setf (getf state :enabled-p) (getf properties :enabled-p)))
        ((:annealing-compacted :annealing-turn)
         (let ((ordinary-p (eq (first record) ':annealing-turn)))
           (when (advance (if ordinary-p ':completed-turns ':compactions)
                          (getf properties :conversation) (getf properties :sequence))
             (if ordinary-p
                 (credit 1 (getf properties :time))
                 (credit (getf properties :turns))))))
        (:annealing-reviewed
         (incf (getf state :review-count 0))
         (dolist (id (getf properties :traces))
           (pushnew id (getf state :processed) :test #'equal))
         (when-let ((range (getf properties :manual-range)))
           (advance ':manual-ranges (getf range :conversation) (getf range :through)))
         (mapc #'save-object (getf properties :objects))
         (setf (getf state :last-review) properties))
        (:annealing-rules-reviewed
         (mapc #'save-object (getf properties :objects))))
      (setf (gethash workspace (knowledge-base-annealing-table base)) state)))
  nil)

(-> annealing-procedure-revision ((option list)) (option string))
(defun annealing-procedure-revision (entry)
  "Return a content revision of procedure ENTRY, including its retirement state."
  (when entry
    (knowledge-digest-identifier #\a (list (getf entry :source) (getf entry :retired-p)
                                          (getf entry :time)))))

(-> annealing--object (knowledge-base string keyword &key (:entry list) (:state list)) list)
(defun annealing--object (base workspace kind &key entry state)
  "Describe ENTRY of KIND and the corresponding metadata from STATE."
  (list :kind kind :id (getf entry :id) :time (annealing--entry-time kind entry)
        :revision     (annealing--revision kind entry)
        :source       (if (eq kind ':rule) (getf (annealing--rule-definition entry) :rule) (getf entry :source))
        :dependencies (and (eq kind ':rule) (annealing--dependencies base workspace entry))
        :metadata     (annealing--object-state state (getf entry :id) kind)))

(-> annealing--urgent-p (list) boolean)
(defun annealing--urgent-p (object)
  "Return true if OBJECT has a changed definition or dependency."
  (let ((metadata (getf object :metadata)))
    (and metadata
         (or (getf metadata :urgent-p)
             (not (equal (getf object :revision) (getf metadata :revision)))
             (not (equal (getf object :dependencies) (getf metadata :dependencies))))
         t)))

(-> annealing--manual-through (list string) (integer 0))
(defun annealing--manual-through (state conversation)
  "Return the last sequence reviewed manually for CONVERSATION in STATE."
  (or (rest (assoc conversation (getf state :manual-ranges) :test #'equal)) 0))

(-> annealing--manual-range (conversation list) (option list))
(defun annealing--manual-range (conversation state)
  "Return the durable range of CONVERSATION that has not been compacted or reviewed."
  (with-recursive-lock-held ((conversation-append-lock conversation))
    (let* ((identifier (conversation-identifier conversation))
           (after      (max (annealing--manual-through state identifier)
                            (or (lastcar (conversation-compaction-sequences conversation)) 0)))
           (through    (1- (conversation-next-sequence conversation))))
      (when (< after through)
        (list :kind ':conversation-range :conversation identifier :after after :through through)))))

(-> annealing--conversation-due-p (conversation list) boolean)
(defun annealing--conversation-due-p (conversation range)
  "Return true when RANGE contains enough completed model turns for review."
  (block due
    (let ((turns 0))
      (conversation-map-records-reverse
       conversation
       (lambda (record)
         (let ((properties (rest record)))
           (when (<= (getf properties :seq 0) (getf range :after))
             (return-from due nil))
           (when (and (<= (getf properties :seq 0) (getf range :through))
                      (eq (first record) ':provider)
                      (getf (getf properties :metadata) :annealing-turn-p)
                      (>= (incf turns) *annealing-conversation-turn-threshold*))
             (return-from due t)))))
      nil)))

(-> annealing-snapshot
    (configuration &key (:force-p boolean) (:conversation (option conversation)) (:now timestamp)) (option list))
(defun annealing-snapshot (configuration &key force-p conversation (now (get-universal-time)))
  "Capture pending traces and due objects, or return NIL if no review is due.

Include unreviewed CONVERSATION evidence on demand or when it helps trigger a
review before the trace threshold. FORCE-P bypasses thresholds."
  (unless (knowledge-active-p configuration) (return-from annealing-snapshot nil))
  (let* ((base      (knowledge-base-read configuration))
         (workspace (knowledge--workspace configuration))
         (state     (annealing--state base workspace)))
    (unless (annealing-enabled-p configuration base) (return-from annealing-snapshot nil))
    (let* ((traces
             (sort
              (loop for key being the hash-keys of (knowledge-base-experience-traces-table
                                                    base) using (hash-value trace)
                    when (and (equal (first key) workspace)
                              (not (member (second key) (getf state :processed) :test #'equal)))
                    collect trace)
              #'annealing--trace-before-p))
           (entries     (annealing--entries base workspace))
           (objects
            (loop for (kind . entry) in entries
                  when (if (eq kind ':rule)
                           (getf entry :active)
                           (not (getf entry :retired-p)))
                  collect (annealing--object base workspace kind :entry entry :state state)))
           (due
            (sort (remove-if-not (lambda (object) (annealing--due-p object)) objects)
                  (lambda (left right)
                    (if (eq (annealing--urgent-p left) (annealing--urgent-p right))
                        (> (getf (getf left :metadata) :turns 0)
                           (getf (getf right :metadata) :turns 0))
                        (annealing--urgent-p left)))))
           (trace-due-p (>= (length traces) (if objects
                                               *annealing-trace-threshold*
                                               (min *annealing-cold-start-trace-threshold*
                                                    *annealing-trace-threshold*))))
           (range       (when (and conversation (or force-p (not trace-due-p)))
                          (let ((range (annealing--manual-range conversation state)))
                            (when (and range (or force-p due (annealing--conversation-due-p conversation range)))
                              range)))))
      (when (or range (and force-p traces) trace-due-p due)
        (list* :base base
               (copy-tree
                (list :workspace workspace :time now :review-count (getf state :review-count 0)
                      :toggle-count (getf state :toggle-count 0) :manual-range range
                       :traces (append (loop for trace in traces
                                             repeat *annealing-trace-limit*
                                             collect (rest (experience-trace->record trace)))
                                       (when range
                                         (list (list :id      (knowledge-digest-identifier #\m range)
                                                     :goal    "Review the uncompacted conversation range."
                                                     :sources (list range)))))
                      :objects (subseq due 0 (min (length due) *annealing-object-limit*)) :observed
                      (loop for (kind . entry) in entries
                            collect (cons (list kind (getf entry :id))
                                          (annealing--revision kind entry)))
                      :catalog (subseq objects 0 (min (length objects) 32)))))))))


;;;; -- Rule Verification --

(-> annealing--fact-snapshot (list &key (:now timestamp) (:facts list)) list)
(defun annealing--fact-snapshot (snapshot &key (now (getf snapshot :time)) facts)
  "Capture current live roots and current or expired established exercise cases."
  (let* ((base  (getf snapshot :base))
         (check (evidence-check-create :now now :facts facts))
         (view  (knowledge-evaluate base :workspace (getf snapshot :workspace) :check check))
         (nodes (sort (loop for node being the hash-values of (view-nodes view)
                            when (node-proposition node) collect node)
                      (lambda (left right)
                        (if (= (fact-updated-at left) (fact-updated-at right))
                            (string< (node-identifier left) (node-identifier right))
                            (> (fact-updated-at left) (fact-updated-at right)))))))
    (labels ((established-p (support states)
               (and (member (getf support :state) states)
                    (member (getf support :basis) *knowledge-established-bases*)))

             (root (node)
               (list (node-identifier node) (node-proposition node)
                     (fact-scope node) (fact-workspace node))))
      (list :time  now
            :roots (loop for node in nodes
                         when (some (lambda (support) (established-p support '(:current))) (fact-supports node))
                           collect (root node))
            :cases (loop for node in nodes
                         for supports = (remove-if-not (lambda (support) (established-p support '(:current :expired)))
                                                       (fact-supports node))
                         when supports
                           collect (append (root node)
                                           (list (knowledge-digest-identifier
                                                  #\e (sort (mapcar (lambda (support)
                                                                      (knowledge-base-support base (getf support :id)))
                                                                    supports)
                                                            #'string< :key #'prin1-to-string)))))))))

(-> annealing--rule-view (knowledge-base string list &key (:goals list)) knowledge-view)
(defun annealing--rule-view (base workspace facts &key goals)
  "Evaluate GOALS from the facts in FACTS and the active rules in BASE."
  (let ((view (knowledge--make-view base :workspace workspace :now (getf facts :time))))
    (loop for (id proposition scope owner) in (getf facts :roots)
          for node = (knowledge--view-node view id :proposition proposition :scope scope :workspace owner)
          do (push (list :id id :state ':current :basis ':observation) (fact-supports node))
             (node-add-basis-set node '(:observation))
             (seed-node view node))
    (knowledge--evaluate-rules view goals)))

(-> annealing--proof-matches-p (list list integer &key (:premises list)) boolean)
(defun annealing--proof-matches-p (proof owner version &key premises)
  "Return true if PROOF comes from OWNER and VERSION, using PREMISES if supplied."
  (and (equal (getf proof :owner) owner)
       (= (getf proof :version) version)
       (or (null premises) (equal (getf proof :premises) premises))))

(-> annealing--ground-proposition (t knowledge-base string) list)
(defun annealing--ground-proposition (value base workspace)
  "Read a ground exercise proposition using BASE's visible predicate schemas."
  (let ((proposition
          (knowledge--pattern-from-input
           value (lambda (predicate) (knowledge-base-schema base predicate :workspace workspace))
           :negatable t)))
    (when (pattern-variables proposition)
      (knowledge--fail ':invalid-review value "Exercise facts must be ground propositions."))
    proposition))

(-> annealing--associated-case-p (list list list &key (:allow-opposed-p boolean)) boolean)
(defun annealing--associated-case-p (rule propositions target &key allow-opposed-p)
  "Check that PROPOSITIONS match the atoms of RULE and bind the inputs of TARGET.

If ALLOW-OPPOSED-P is true, accept opposed polarity and literal premise values
while preserving shared variable bindings. A computed output may differ from TARGET."
  (let* ((patterns    (getf (rest rule) :premises))
         (positive    (remove-if #'negation-p patterns))
         (negative    (remove-if-not #'negation-p patterns))
         (conclusion  (getf (rest rule) :conclusion))
         (environment nil))
    (when (and (= (length patterns) (length propositions))
               (loop for pattern in (append positive negative)
                     for proposition in propositions
                     for atom = (proposition-atom pattern)
                     for match = (if allow-opposed-p
                                     (cons (first atom)
                                           (loop for item in (rest atom)
                                                 for term in (proposition-arguments proposition)
                                                 collect (if (variable-p item) item term)))
                                     atom)
                     always (and (or allow-opposed-p
                                     (eq (negation-p pattern) (negation-p proposition)))
                                 (string= (proposition-predicate pattern)
                                          (proposition-predicate proposition))
                                 (multiple-value-bind (extended matched-p)
                                     (pattern-match match proposition environment)
                                   (setf environment extended)
                                   matched-p))))
      (and (eq (negation-p conclusion) (negation-p target))
           (string= (proposition-predicate conclusion) (proposition-predicate target))
           (nth-value 1 (pattern-match (proposition-atom conclusion) target environment))
           t))))

(-> annealing--rule-case-p
    (knowledge-view list &key (:entry list) (:case-data list) (:positive-p boolean)) boolean)
(defun annealing--rule-case-p (view facts &key entry case-data positive-p)
  "Check an observed or self-contained case in isolation against the active ENTRY."
  (let* ((base        (knowledge-view-base view))
         (workspace   (knowledge-view-workspace view))
         (rule        (getf (annealing--rule-definition entry) :rule))
         (synthetic-p (not (stringp (getf case-data :expected))))
         (ids         (getf case-data :premises))
         (roots       (or (getf facts :cases) (getf facts :roots)))
         (expected    (if synthetic-p
                          (annealing--ground-proposition (getf case-data :expected) base workspace)
                          (second (assoc (getf case-data :expected) roots :test #'equal))))
         (target      expected))
    (unless expected (return-from annealing--rule-case-p nil))
    (setf roots
          (if synthetic-p
              (loop for value in ids
                    for proposition = (annealing--ground-proposition value base workspace)
                    collect (list (knowledge-claim-identifier proposition :scope ':workspace :workspace workspace)
                                  proposition ':workspace workspace))
              (remove-if-not (lambda (root)
                               (member (first root) (cons (getf case-data :expected) ids) :test #'equal)) roots)))
    (when synthetic-p (setf ids (mapcar #'first roots)))
    (setf view (annealing--rule-view base workspace (list :time (getf facts :time) :roots roots)
                                   :goals (list (rule-conclusion-predicate rule))))
    (unless (or synthetic-p positive-p)
      (setf target
            (if (getf case-data :excluded)
                (let* ((excluded (annealing--ground-proposition (getf case-data :excluded) base workspace))
                       (schema   (knowledge-base-schema base (proposition-predicate expected)
                                                        :workspace workspace))
                       (key      (proposition-key expected schema)))
                  (unless (and key (equal key (proposition-key excluded schema))
                               (not (propositions-equal-p expected excluded)))
                    (return-from annealing--rule-case-p nil))
                  excluded)
                (if (negation-p expected) (second expected) (list :not expected)))))
    (let ((nodes         (mapcar (lambda (id) (view-node view id)) ids))
          (expected-node (and (not synthetic-p) (view-node view (getf case-data :expected))))
          (owner         (knowledge--rule-owner-key entry))
          (version       (getf entry :active)))
      (and (or synthetic-p (and expected-node (fact-admissible-p view expected-node)))
           (null (view-errors view)) (null (view-incomplete view))
           (every (lambda (id node)
                    (and (assoc id roots :test #'equal) node (fact-admissible-p view node))) ids nodes)
           (annealing--associated-case-p rule (mapcar #'node-proposition nodes) target
                                         :allow-opposed-p (not positive-p))
           (let ((proofs (loop for node in (view-holds view target)
                               append (node-justifications node))))
             (if positive-p
                 (some (lambda (proof) (annealing--proof-matches-p proof owner version :premises ids)) proofs)
                 (notany (lambda (proof) (annealing--proof-matches-p proof owner version)) proofs)))
           t))))

(-> annealing--related-predicates (knowledge-base list &key (:workspace string)) list)
(defun annealing--related-predicates (base decisions &key workspace)
  "Return predicates connected to the proposed and existing rules in DECISIONS."
  (let ((rules      (knowledge-base-active-rules base :workspace workspace))
        (predicates nil))
    (labels ((include-rule (rule)
               (when rule
                 (dolist (predicate (cons (rule-conclusion-predicate rule)
                                         (rule-premise-predicates rule)))
                   (pushnew predicate predicates :test #'equal)))))
      (dolist (decision decisions)
        (when (eq (annealing--kind decision) ':rule)
          (include-rule (getf (annealing--rule-definition
                               (annealing--entry base workspace (annealing--key decision))) :rule))
          (dolist (schema (getf (getf decision :rule) :schemas))
            (pushnew (schema-predicate schema) predicates :test #'equal))
          (when (getf decision :rule)
            ;; Input patterns are normalized when staging the rule.
            (dolist (pattern (cons (getf (getf decision :rule) :conclusion)
                                  (coerce (getf (getf decision :rule) :premises) 'list)))
              (let* ((items (coerce pattern 'list))
                     (atom  (if (member (first items) '(:not "not") :test #'equal)
                                (coerce (second items) 'list) items)))
                (pushnew (first atom) predicates :test #'equal))))))
      (loop for count = (length predicates)
            do (dolist (item rules)
                 (let ((rule (third item)))
                   (when (intersection predicates
                                       (cons (rule-conclusion-predicate rule)
                                             (rule-premise-predicates rule)) :test #'equal)
                     (include-rule rule))))
            until (= count (length predicates))))
    (sort predicates #'string<)))

(-> annealing--rule-inputs (knowledge-base list &key (:workspace string) (:facts list)) list)
(defun annealing--rule-inputs (base decisions &key workspace facts)
  "Capture the relevant graph, schemas and exact observed case revisions."
  (let* ((predicates (annealing--related-predicates base decisions :workspace workspace))
         (case-ids   (remove-duplicates
                      (loop for decision in decisions
                            when (eq (annealing--kind decision) ':rule)
                              append (loop for key in '(:positive :negative)
                                           for case-data = (getf (getf decision :cases) key)
                                           when (stringp (getf case-data :expected))
                                             append (cons (getf case-data :expected) (getf case-data :premises))))
                      :test #'equal)))
    (list :schemas (loop for predicate in predicates
                         collect (list predicate (multiple-value-list
                                                  (knowledge-base-schema base predicate :workspace workspace))))
          :rules   (sort (loop for (entry version rule) in (knowledge-base-active-rules base :workspace workspace)
                               when (member (rule-conclusion-predicate rule) predicates :test #'equal)
                                 collect (list (knowledge--rule-owner-key entry) version rule))
                         #'string< :key #'prin1-to-string)
          :facts   (loop for id in (sort case-ids #'string<)
                         collect (list id (assoc id (or (getf facts :cases) (getf facts :roots)) :test #'equal))))))

(-> annealing--check-rule-view
    (knowledge-base list &key (:workspace string) (:facts list) (:predicates list)) knowledge-view)
(defun annealing--check-rule-view
    (base decisions &key workspace facts
                         (predicates (annealing--related-predicates base decisions :workspace workspace)))
  "Evaluate the affected rule graph and reject errors, incomplete work or conflicts."
  (let ((view (annealing--rule-view base workspace facts :goals predicates)))
    (when (or (view-errors view) (view-incomplete view)
              (loop for node being the hash-values of (view-nodes view)
                    thereis (and (node-conflicts node)
                                 (member (proposition-predicate (node-proposition node))
                                         predicates :test #'equal))))
      (knowledge--fail ':verification-failed nil "The affected rule graph has errors or conflicting conclusions."))
    view))

(-> annealing--verify-rule (knowledge-base list &key (:facts list) (:workspace string)) boolean)
(defun annealing--verify-rule (base decision &key facts workspace)
  "Verify observed or self-contained cases and the affected live rule graph."
  (let* ((entry (annealing--entry base workspace (annealing--key decision)))
         (view  (annealing--check-rule-view base (list decision) :workspace workspace :facts facts))
         (cases (getf decision :cases)))
    (unless (and (annealing--rule-case-p view facts :entry entry :case-data (getf cases :positive) :positive-p t)
                 (annealing--rule-case-p view facts :entry entry :case-data (getf cases :negative)))
      (knowledge--fail ':verification-failed (getf decision :id)
                       "Rule ~A did not pass its positive and negative cases." (getf decision :id)))
    t))


;;;; -- Review Publication --

(defgeneric annealing--plan-change (kind base decision &key workspace now)
  (:documentation "Return the knowledge records for DECISION of KIND against BASE."))

(defmethod annealing--plan-change ((kind (eql :procedure)) base decision &key workspace now)
  "Return the definition or retirement record for a procedure."
  (declare (ignore base))
  (let ((action     (getf decision :action))
        (identifier (getf decision :id)))
    (cond
      ((equal action "define")
       (list (procedure--definition-record workspace identifier (getf decision :source) :now now)))
      ((equal action "retire")
       (list (procedure--retirement-record workspace identifier now))))))

(defmethod annealing--plan-change ((kind (eql :rule)) base decision &key workspace now)
  "Return definition or retirement records for a workspace rule."
  (let ((action     (getf decision :action))
        (identifier (getf decision :id)))
    (cond
      ((equal action "define")
       (values (knowledge--plan-rule-definition base (list* :id identifier (getf decision :rule))
                                               :scope ':workspace :workspace workspace :viewer workspace
                                               :check-cycle-p nil :now now)))
      ((equal action "retire")
       (values (knowledge--plan-rule-retirement base identifier :scope ':workspace
                                                               :workspace workspace :now now))))))

(-> annealing--stage (list list &key (:now timestamp)) (values knowledge-base list))
(defun annealing--stage (snapshot decisions &key now)
  "Return a private base with predicate proposals and DECISIONS applied, and its records."
  (let* ((base      (knowledge--copy-base (getf snapshot :base)))
         (workspace (getf snapshot :workspace))
         (records   nil))
    (labels ((apply-records (new)
               (dolist (record new)
                 (knowledge--reduce (knowledge-base-pathname base) base record)
                 (push record records))))
      (dolist (decision decisions)
        (dolist (schema (getf (getf decision :rule) :schemas))
          (let ((existing (knowledge-base-schema base (schema-predicate schema) :workspace workspace)))
            (when (and existing (not (equal existing schema)))
              (knowledge--fail ':invalid-review (schema-predicate schema)
                               "Predicate proposals may introduce missing schemas, not replace existing ones."))
            (unless existing
              (apply-records (knowledge--plan-schema-definition base schema :scope ':workspace :workspace workspace))))))
      (dolist (decision decisions)
        (apply-records (annealing--plan-change (annealing--kind decision) base decision
                                              :workspace workspace :now now))))
    (unless (or (notany (lambda (decision) (eq (annealing--kind decision) ':rule)) decisions)
                (rules-acyclic-p (mapcar #'third (knowledge-base-active-rules base :workspace workspace))))
      (knowledge--fail ':rule-cycle nil "The proposed rules would form a cycle."))
    (values base (nreverse records))))

(-> knowledge-define-rule (configuration list &key (:source-conversation (option string))) (values string integer))
(defun knowledge-define-rule (configuration rule &key source-conversation)
  "Define a workspace RULE after schema, cycle and live-conflict checks, returning ID and version."
  (let ((workspace (knowledge--workspace configuration))
        (decision  (list :kind ':rule :id (getf rule :id) :action "define" :rule rule)))
    (values-list
     (knowledge-transact
      configuration
      (lambda (base)
        (multiple-value-bind (staged records)
            (annealing--stage (list :base base :workspace workspace) (list decision) :now (get-universal-time))
          (let ((facts (annealing--fact-snapshot
                        (list :base base :workspace workspace :time (get-universal-time))
                        :facts (fact-list configuration :visibility ':all :base base))))
            (annealing--check-rule-view staged (list decision) :workspace workspace :facts facts))
          (dolist (record records) (setf (getf (rest record) :source-conversation) source-conversation))
          (let ((entry (annealing--entry staged workspace (annealing--key decision))))
            (values records (list (getf rule :id) (getf entry :active)) (and records t)))))))))

(-> annealing--reviewed-object
    (knowledge-base list list &key (:workspace string) (:state list) (:now timestamp)) list)
(defun annealing--reviewed-object (base decision snapshot &key workspace state now)
  "Return the review metadata of DECISION, preserving turns credited during review."
  (let* ((key        (annealing--key decision))
         (kind       (first key))
         (entry      (annealing--entry base workspace key))
         (revision   (annealing--revision kind entry))
         (prior      (annealing--find-object key (getf state :objects)))
         (captured   (getf (annealing--find-object key (getf snapshot :objects)) :metadata))
         (retained-p (equal (getf decision :action) "retain"))
         (same-p     (and retained-p (equal revision (getf prior :revision)))))
    (list :kind kind :id (second key) :revision revision
          :age          (+ (if same-p (getf prior :age 1) 1)
                           (if (and retained-p (getf decision :supported-p)) 1 0))
          :turns        (if same-p (max 0 (- (getf prior :turns 0) (getf captured :turns 0))) 0)
          :reviewed-at  now
          :dependencies (and (eq kind ':rule) (annealing--dependencies base workspace entry))
          :reason (getf decision :reason) :evidence (getf decision :evidence)
          :review-basis (getf decision :review-basis) :cases (getf decision :cases)
          :verified     (getf decision :verified-p))))

(-> annealing--observed-revision (list list) (option string))
(defun annealing--observed-revision (key snapshot)
  "Return the observed revision for KEY in SNAPSHOT."
  (rest (assoc key (getf snapshot :observed) :test #'equal)))

(-> annealing-publish (configuration list list &key (:now timestamp) (:rule-facts (option list))) keyword)
(defun annealing-publish (configuration snapshot decisions &key (now (get-universal-time)) rule-facts)
  "Publish verified decisions and consume the selected evidence in one transaction.

Return :PUBLISHED, :CONFLICT or :DISABLED. Failed publication consumes no evidence."
  (let* ((ids           (annealing--selected-trace-ids snapshot))
         (manual-range  (getf snapshot :manual-range))
         (range-id      (and manual-range (knowledge-digest-identifier #\m manual-range)))
         (trace-ids     (remove range-id ids :test #'equal))
         (rule-review-p (some (lambda (decision) (eq (annealing--kind decision) ':rule)) decisions))
         (inputs        (and rule-review-p
                             (annealing--rule-inputs (getf snapshot :base) decisions
                                                    :workspace (getf snapshot :workspace) :facts rule-facts))))
    (when (and manual-range
               (not (and (experience-trace--range-source-p manual-range)
                         (= 1 (count range-id ids :test #'equal))
                         (equal (getf (find range-id (getf snapshot :traces)
                                            :key (lambda (trace) (getf trace :id)) :test #'equal) :sources)
                                (list manual-range)))))
      (knowledge--fail ':invalid-review manual-range "Range review requires one conversation-range evidence card."))
    (dolist (decision decisions)
      (unless (subsetp (getf decision :evidence) ids :test #'equal)
        (knowledge--fail ':invalid-review (getf decision :id) "Cite only evidence selected for this review."))
      (when (and (or (equal (getf decision :action) "define")
                     (and (eq (annealing--kind decision) ':rule) (getf decision :supported-p)))
                 (not (getf decision :verified-p)))
        (knowledge--fail ':unverified-review (getf decision :id) "Verify the decision before publication.")))
    (when (and rule-review-p (null rule-facts)
               (some (lambda (decision)
                       (and (eq (annealing--kind decision) ':rule) (getf decision :verified-p))) decisions))
      (knowledge--fail ':unverified-review nil "Supply the facts used to verify the rules."))
    (knowledge-transact
     configuration
     (lambda (base)
       (block nil
         (let* ((workspace     (getf snapshot :workspace))
                (state         (annealing--state base workspace))
                (current-facts (when rule-review-p
                                 (annealing--fact-snapshot
                                  (list :base base :workspace workspace :time now) :now (knowledge-now)
                                  :facts                                                (fact-list configuration :visibility ':all :base base)))))
           (unless (annealing-enabled-p configuration base)
             (return (values nil ':disabled nil)))
           (unless (and (equal workspace (knowledge--workspace configuration))
                        (= (getf snapshot :review-count 0) (getf state :review-count 0))
                        (= (getf snapshot :toggle-count 0) (getf state :toggle-count 0))
                        (or (null manual-range)
                            (> (getf manual-range :through)
                               (annealing--manual-through state (getf manual-range :conversation))))
                        (not (intersection trace-ids (getf state :processed) :test #'equal))
                        (every (lambda (id)
                                 (gethash (list workspace id) (knowledge-base-experience-traces-table base))) trace-ids)
                        (or (not rule-review-p)
                            (equal inputs (annealing--rule-inputs base decisions :workspace workspace :facts current-facts)))
                        (every (lambda (decision)
                                 (let* ((key     (annealing--key decision))
                                        (current (annealing--entry base workspace key)))
                                   (equal (annealing--observed-revision key snapshot)
                                          (annealing--revision (first key) current)))) decisions))
             (return (values nil ':conflict nil)))
           (multiple-value-bind (staged records)
               (annealing--stage (list :base base :workspace workspace) decisions :now now)
             (when rule-review-p
               (handler-case
                   (annealing--check-rule-view
                    staged decisions :workspace workspace :facts current-facts
                                     :predicates (annealing--related-predicates base decisions :workspace workspace))
                 (knowledge-error (condition)
                   (if (eq (knowledge-error-code condition) ':verification-failed)
                       (return (values nil ':conflict nil))
                       (error condition)))))
             (let* ((objects (loop for decision in decisions
                                   collect (annealing--reviewed-object
                                            staged decision snapshot :workspace workspace :state state :now now)))
                    (rules   (remove ':procedure objects :key #'annealing--kind)))
               (values
                (append records
                        (list (append (list :annealing-reviewed :workspace workspace :time now
                                             :traces trace-ids
                                            :objects (remove ':rule objects :key #'annealing--kind))
                                      (when manual-range (list :manual-range manual-range))))
                        (when rules
                          (list (list :annealing-rules-reviewed :workspace workspace :time now :objects rules))))
                ':published t)))))))))

(-> annealing--note-credit
    (configuration keyword &key (:conversation string) (:sequence (integer 1))
                               (:turns (integer 0)) (:now timestamp)) null)
(defun annealing--note-credit (configuration kind &key conversation sequence (turns 0) now)
  "Record maturity credit of KIND once per CONVERSATION and SEQUENCE."
  (when (knowledge-capture-p configuration)
    (knowledge-transact
     configuration
     (lambda (base)
       (let* ((workspace  (knowledge--workspace configuration))
              (state      (annealing--state base workspace))
              (ordinary-p (eq kind ':annealing-turn))
              (positions  (getf state (if ordinary-p ':completed-turns ':compactions))))
         (if (or (not (annealing-enabled-p configuration base))
                 (<= sequence (or (rest (assoc conversation positions :test #'equal)) 0)))
             (values nil nil nil)
             (values (list (list* kind :workspace workspace :time now :conversation conversation :sequence sequence
                                  (unless ordinary-p (list :turns turns))))
                     nil t))))))
  nil)

(-> annealing-note-compaction
    (configuration &key (:conversation string) (:sequence (integer 1))
                        (:turns (integer 0)) (:now timestamp)) null)
(defun annealing-note-compaction
    (configuration &key conversation sequence turns (now (get-universal-time)))
  "Add legacy TURNS from a compaction, deduplicated by CONVERSATION and SEQUENCE."
  (annealing--note-credit configuration ':annealing-compacted :conversation conversation
                         :sequence sequence :turns turns :now now))

(-> annealing-note-turn
    (configuration &key (:conversation string) (:sequence (integer 1)) (:now timestamp)) null)
(defun annealing-note-turn (configuration &key conversation sequence (now (get-universal-time)))
  "Credit one durable model response in CONVERSATION at SEQUENCE."
  (annealing--note-credit configuration ':annealing-turn :conversation conversation :sequence sequence :now now))

(-> annealing--due-p (list) boolean)
(defun annealing--due-p (object)
  "Return true if OBJECT changed or its credited turns reached its age-scaled allowance."
  (let ((metadata (getf object :metadata)))
    (and (or (annealing--urgent-p object)
             (>= (getf metadata :turns 0)
                 (* *annealing-base-turns* (getf metadata :age 1))))
         t)))
