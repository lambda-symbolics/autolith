(in-package #:autolith)

(defparameter *annealing-base-turns* 750
  "The model turns before review at age one.")

;;;; -- Review State --

(defparameter *annealing-trace-threshold* 30
  "The number of pending experience traces needed to trigger a review.")

(defparameter *annealing-cold-start-trace-threshold* 10
  "The pending traces needed for review without active workspace procedures or rules.")

(defparameter *annealing-conversation-turn-threshold* 80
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
    ;; The reducer replaces procedure and rule entries instead of changing them.
    (or (and *annealing-replay-revisions*
             (gethash entry *annealing-replay-revisions*))
        (let ((revision (ecase kind
                          (:procedure
                           (annealing-procedure-revision entry))
                          (:rule
                           (knowledge-digest-identifier #\a (list (getf entry :active) (getf entry :versions)))))))
          (when *annealing-replay-revisions*
            (setf (gethash entry *annealing-replay-revisions*) revision))
          revision))))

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

(-> annealing--redefinition-age (list) (integer 1))
(defun annealing--redefinition-age (metadata)
  "Return the age after redefinition, reduced by one with a minimum of one."
  (max 1 (1- (getf metadata :age 1))))

(-> annealing-sync (configuration &key (:now timestamp)) null)
(defun annealing-sync (configuration &key (now (get-universal-time)))
  "Persist a changed annealing setting at NOW."
  (let ((workspace (knowledge--workspace configuration))
        (enabled-p (config :annealing-p configuration)))
    (flet ((unchanged-p (base)
             (eq enabled-p (getf (annealing--state base workspace) :enabled-p t))))
      (unless (unchanged-p (knowledge-base-read configuration))
        (knowledge-transact
         configuration
         (lambda (base)
           (if (unchanged-p base)
               (values nil nil nil)
               (values (list (list :annealing-toggled :workspace workspace
                                   :enabled-p enabled-p :time now))
                       nil t)))))))
  nil)

(-> annealing-record-apply (knowledge-base list) null)
(defun annealing-record-apply (base record)
  "Fold RECORD into BASE without modifying shared review metadata."
  (let* ((properties (rest record))
         (workspace  (getf properties :workspace))
         (state      (copy-list (annealing--state base workspace)))
         (objects    (getf state :objects))
         (replay     (and (eq base (first *annealing-replay-credits*)) (rest *annealing-replay-credits*)))
         (lower      0)
         (upper      nil)
         (index      nil)
         (saved      nil))
    (labels ((object-index ()
               (or index
                   (let ((table (make-hash-table :test #'equal)))
                     (dolist (object objects)
                       (let ((key (annealing--key object)))
                         (unless (gethash key table)
                           (setf (gethash key table) object))))
                     (setf index table))))

             (save-object (object &optional (key (annealing--key object)))
               (let ((object (copy-list object)))
                 (unless (member :turns object)
                   (setf (getf object :age) (1+ (getf object :age 0))
                         (getf object :turns) 0)
                   (dolist (field '(:maturity :uses :successes :failures :last-signal
                                    :success-ids :failure-ids :urgent-p))
                     (remf object field)))
                 (setf (gethash key (object-index)) object)
                 ;; Reserve the plist field before the review adds :LAST-REVIEW.
                 (unless saved
                   (setf (getf state :objects) objects))
                 (push key saved)))

             (eligible-p (kind entry response-time)
               ;; The same entries qualify throughout [LOWER, UPPER). Compactions credit all.
               (when (if (eq kind ':rule) (getf entry :active) (not (getf entry :retired-p)))
                 (let ((time (or (annealing--entry-time kind entry) 0)))
                   (if (and response-time (> time response-time))
                       (progn
                         (setf upper (if upper (min time upper) time))
                         nil)
                       (progn
                         (setf lower (max time lower))
                         t)))))

             (credit (turns &optional response-time)
               (when-let ((prior (and replay (gethash workspace replay))))
                 (destructuring-bind (token head count start end) prior
                   ;; Definitions change the graph token. Reviews replace the list head.
                   ;; Only the freshly saved prefix belongs to this unpublished fold.
                   (when (and (eq token (knowledge-base-graph-token base)) (eq head objects)
                              (if response-time
                                  (and (<= start response-time) (or (null end) (< response-time end)))
                                  (null end)))
                     (loop for object in objects repeat count do (incf (getf object :turns) turns))
                     (return-from credit nil))))
               (loop for (kind . entry) in (annealing--entries base workspace)
                     when (eligible-p kind entry response-time)
                       do (let* ((key      (list kind (getf entry :id)))
                                 (revision (annealing--revision kind entry))
                                 (prior    (gethash key (object-index)))
                                 (object   (if (equal revision (getf prior :revision))
                                               (copy-list prior)
                                               (list :kind kind :id (getf entry :id) :revision revision
                                                     :age (annealing--redefinition-age prior) :turns 0
                                                     :dependencies (and (eq kind ':rule)
                                                                        (annealing--dependencies base workspace entry))
                                                     :urgent-p     (and prior (eq kind ':rule))))))
                            (incf (getf object :turns 0) turns)
                            (save-object object key))))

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
      (when saved
        ;; Keep the last save for each key, then keep untouched objects in order.
        (setf (getf state :objects)
              (nconc (loop for key in saved
                           for object = (gethash key index)
                           when object
                             collect object
                             and do (remhash key index))
                     (when (plusp (hash-table-count index))
                       (remove-if-not (lambda (object) (gethash (annealing--key object) index)) objects))))
        (when (and replay (member (first record) '(:annealing-turn :annealing-compacted)))
          ;; Credit visits each (kind, id) once, so every saved key contributes one object.
          (setf (gethash workspace replay)
                (list (knowledge-base-graph-token base) (getf state :objects) (length saved) lower upper))))
      (setf (gethash workspace (knowledge-base-annealing-table base)) state)))
  nil)

(-> annealing-procedure-revision ((option list)) (option string))
(defun annealing-procedure-revision (entry)
  "Return a content revision of procedure ENTRY, including its retirement state."
  (when entry
    (knowledge-digest-identifier #\a (list (getf entry :source) (getf entry :retired-p)
                                          (getf entry :time)))))

(-> annealing-procedure-definition-apply (knowledge-base string list) null)
(defun annealing-procedure-definition-apply (base workspace entry)
  "Reduce the age and reset turn credit for a revised procedure ENTRY in BASE."
  (let* ((state    (copy-list (annealing--state base workspace)))
         (prior    (annealing--object-state state (getf entry :id)))
         (revision (annealing-procedure-revision entry)))
    (when (and prior (not (equal revision (getf prior :revision))))
      (let ((object (list :kind ':procedure :id (getf entry :id) :revision revision
                          :age (annealing--redefinition-age prior) :turns 0)))
        (setf (getf state :objects)
              (cons object (remove (annealing--key object) (getf state :objects)
                                   :key #'annealing--key :test #'equal))
              (gethash workspace (knowledge-base-annealing-table base)) state))))
  nil)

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
  "Return true if OBJECT is a rule with a changed definition or dependency."
  (let ((metadata (getf object :metadata)))
    (and (eq (annealing--kind object) ':rule) metadata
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
                      :catalog (subseq objects 0 (min (length objects) 16)))))))))


;;;; -- Rule Verification --

(-> annealing--fact-snapshot (list &key (:now timestamp) (:facts list)) list)
(defun annealing--fact-snapshot (snapshot &key (now (getf snapshot :time)) facts)
  "Capture current directly established facts for live rule verification."
  (let* ((check (evidence-check-create :now now :facts facts))
         (view  (knowledge-evaluate (getf snapshot :base) :workspace (getf snapshot :workspace) :check check))
         (nodes (sort (loop for node being the hash-values of (view-nodes view)
                            when (node-proposition node) collect node)
                      (lambda (left right)
                        (if (= (fact-updated-at left) (fact-updated-at right))
                            (string< (node-identifier left) (node-identifier right))
                            (> (fact-updated-at left) (fact-updated-at right)))))))
    (list :time  now
          :roots (loop for node in nodes
                       when (some (lambda (support)
                                    (and (eq (getf support :state) ':current)
                                         (member (getf support :basis) *knowledge-established-bases*)))
                                  (fact-supports node))
                         collect (list (node-identifier node) (node-proposition node)
                                       (fact-scope node) (fact-workspace node))))))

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

(-> annealing--rule-inputs (knowledge-base list &key (:workspace string)) list)
(defun annealing--rule-inputs (base decisions &key workspace)
  "Capture the relevant active-rule graph and predicate schemas."
  (let ((predicates (annealing--related-predicates base decisions :workspace workspace)))
    (list :schemas (loop for predicate in predicates
                         collect (list predicate (multiple-value-list
                                                  (knowledge-base-schema base predicate :workspace workspace))))
          :rules   (sort (loop for (entry version rule) in (knowledge-base-active-rules base :workspace workspace)
                               when (member (rule-conclusion-predicate rule) predicates :test #'equal)
                                 collect (list (knowledge--rule-owner-key entry) version rule))
                         #'string< :key #'prin1-to-string))))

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
          :age          (+ (cond
                             (same-p
                              (getf prior :age 1))
                             ((equal (getf decision :action) "retire")
                              1)
                             (t
                              (annealing--redefinition-age prior)))
                           (if (and retained-p (getf decision :supported-p)) 1 0))
          :turns        (if same-p (max 0 (- (getf prior :turns 0) (getf captured :turns 0))) 0)
          :reviewed-at  now
          :dependencies (and (eq kind ':rule) (annealing--dependencies base workspace entry))
          :reason (getf decision :reason) :evidence (getf decision :evidence)
          :review-basis (getf decision :review-basis)
          :verified     (getf decision :verified-p))))

(-> annealing--observed-revision (list list) (option string))
(defun annealing--observed-revision (key snapshot)
  "Return the observed revision for KEY in SNAPSHOT."
  (rest (assoc key (getf snapshot :observed) :test #'equal)))

(-> annealing-publish (configuration list list &key (:now timestamp)) keyword)
(defun annealing-publish (configuration snapshot decisions &key (now (get-universal-time)))
  "Publish verified decisions and consume the selected evidence in one transaction.

Return :PUBLISHED, :CONFLICT or :DISABLED. Failed publication consumes no evidence."
  (let* ((ids           (annealing--selected-trace-ids snapshot))
         (manual-range  (getf snapshot :manual-range))
         (range-id      (and manual-range (knowledge-digest-identifier #\m manual-range)))
         (trace-ids     (remove range-id ids :test #'equal))
         (rule-review-p (some (lambda (decision) (eq (annealing--kind decision) ':rule)) decisions))
         (inputs        (and rule-review-p
                             (annealing--rule-inputs (getf snapshot :base) decisions
                                                     :workspace (getf snapshot :workspace)))))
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
      (when (and (equal (getf decision :action) "define") (not (getf decision :verified-p)))
        (knowledge--fail ':unverified-review (getf decision :id) "Verify the decision before publication.")))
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
                            (equal inputs (annealing--rule-inputs base decisions :workspace workspace)))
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
