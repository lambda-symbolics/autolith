(in-package #:autolith)

;;;; -- Review State --

(defparameter *annealing-trace-threshold* 15
  "The number of pending experience traces needed to trigger a review.")

(defparameter *annealing-maturity-threshold* 7
  "The review pressure at which an object is due.")

(defparameter *annealing-trace-limit* 21
  "The most independent traces selected for one review.")

(defparameter *annealing-object-limit* 8
  "The most due objects included in one review.")

(defparameter *annealing-rule-signal-limit* 64
  "The number of recent proof IDs or failure fingerprints kept per rule revision and outcome.")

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
    (let* ((upstream (knowledge--relevant-rules
                      (remove (knowledge--rule-owner-key entry)
                              (knowledge-base-active-rules base :workspace workspace)
                              :key (lambda (item) (knowledge--rule-owner-key (first item))) :test #'equal)
                      (knowledge-rule-premise-predicates rule)))
           (schemas  (remove-duplicates
                      (loop for definition in (cons rule (mapcar #'third upstream))
                            append (cons (knowledge-rule-conclusion-predicate definition)
                                         (knowledge-rule-premise-predicates definition)))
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

(-> annealing--trace-before-p (experience-trace experience-trace list) boolean)
(defun annealing--trace-before-p (left right state)
  "Prefer unattempted traces, then the least recently deferred, with stable ties."
  (let* ((deferred      (getf state :deferred))
         (left-attempt  (rest (assoc (experience-trace-id left) deferred :test #'equal)))
         (right-attempt (rest (assoc (experience-trace-id right) deferred :test #'equal)))
         (left-time     (experience-trace-time left))
         (right-time    (experience-trace-time right)))
    (cond
      ((not (eql left-attempt right-attempt))
       (or (null left-attempt) (and right-attempt (< left-attempt right-attempt))))
      ((/= left-time right-time)
       (< left-time right-time))
      (t
       (and (string< (experience-trace-id left) (experience-trace-id right)) t)))))

(-> annealing--trace-dispositions-p (t) boolean)
(defun annealing--trace-dispositions-p (dispositions)
  "Check that each trace ID has exactly one well-formed submitted disposition."
  (and (proper-list-p dispositions)
       (let ((seen (make-hash-table :test #'equal)))
         (every (lambda (entry)
                  (and (plist-schema-p entry :required-keys '(:id :disposition)
                                             :allowed-keys  '(:id :disposition))
                       (non-empty-string-p (getf entry :id))
                       (member (getf entry :disposition) '(:reviewed :deferred))
                       (not (gethash (getf entry :id) seen))
                       (setf (gethash (getf entry :id) seen) t)))
                dispositions))))

(-> annealing--reviewed-trace-ids (list) list)
(defun annealing--reviewed-trace-ids (dispositions)
  "Return the IDs explicitly marked reviewed."
  (loop for entry in dispositions
        when (eq (getf entry :disposition) ':reviewed)
          collect (getf entry :id)))

(-> annealing--normalize-dispositions (list list) list)
(defun annealing--normalize-dispositions (snapshot dispositions)
  "Check submitted IDs against SNAPSHOT and defer selected traces left out of the submission."
  (let ((ids (mapcar (lambda (trace) (getf trace :id)) (getf snapshot :traces))))
    (unless (and (annealing--trace-dispositions-p dispositions)
                 (every (lambda (entry) (member (getf entry :id) ids :test #'equal)) dispositions))
      (knowledge--fail ':invalid-review nil "Each disposition must name a different selected trace."))
    (loop for id in ids
          collect (list :id id :disposition
                        (or (getf (find id dispositions :key (lambda (entry) (getf entry :id)) :test #'equal)
                                  :disposition)
                            ':deferred)))))

(-> annealing-record-valid-p (list) boolean)
(defun annealing-record-valid-p (record)
  "Return true if RECORD describes a review, a use or an annealing setting."
  (let ((properties (rest record)))
    (and (non-empty-string-p (getf properties :workspace))
         (typep (getf properties :time) 'timestamp)
         (case (first record)
          (:annealing-toggled
           (and (member :enabled-p properties)
                (typep (getf properties :enabled-p) 'boolean)))
          ((:annealing-reviewed :annealing-rules-reviewed)
           (and (annealing--trace-dispositions-p (getf properties :trace-dispositions))
                (or (eq (first record) ':annealing-reviewed)
                    (null (getf properties :trace-dispositions)))
                (proper-list-p (getf properties :objects))
                (every (lambda (object)
                         (and (knowledge--properties-p object)
                              (knowledge-rule-name-p (getf object :id))
                              (eq (annealing--kind object)
                                  (if (eq (first record) ':annealing-reviewed) ':procedure ':rule))
                              (typep (getf object :age) '(integer 0))
                              (typep (getf object :maturity) '(real 0))
                              (typep (getf object :reviewed-at) 'timestamp)))
                       (getf properties :objects))))
          ((:annealing-signal :annealing-rule-signal)
           (and (knowledge-rule-name-p (getf properties :id))
                (stringp (getf properties :revision))
                (or (eq (first record) ':annealing-signal)
                    (stringp (getf properties :signal))
                    (and (or (getf properties :success-ids) (getf properties :failure-ids))
                         (every (lambda (key)
                                  (let ((ids (getf properties key)))
                                    (and (proper-list-p ids) (every #'stringp ids))))
                                '(:success-ids :failure-ids))))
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
  "Return the current workspace setting, using locked BASE when supplied."
  (let ((state (annealing--state (or base (knowledge-base-read configuration))
                                (knowledge--workspace configuration))))
    (if (getf state :toggle-count)
        (not (getf state :paused-at))
        (config :annealing-p configuration))))

(-> annealing--find-object (list list) (option list))
(defun annealing--find-object (key objects)
  "Find the object with KEY in OBJECTS."
  (find key objects :key #'annealing--key :test #'equal))

(-> annealing--object-state (list string &optional keyword) list)
(defun annealing--object-state (state identifier &optional (kind ':procedure))
  "Return the metadata for IDENTIFIER of KIND in STATE."
  (annealing--find-object (list kind identifier) (getf state :objects)))

(-> annealing--resume-objects
    (knowledge-base &key (:workspace string) (:state list) (:now timestamp)) list)
(defun annealing--resume-objects (base &key workspace state now)
  "Return metadata that excludes the paused interval from baseline maturity."
  (loop for (kind . entry) in (annealing--entries base workspace)
        for identifier = (getf entry :id)
        for prior = (annealing--object-state state identifier kind)
        for revision = (annealing--revision kind entry)
        for object = (if (equal revision (getf prior :revision))
                         (copy-list prior)
                         (list :kind kind :id identifier :revision revision :age 0 :maturity 0
                               :dependencies (and (eq kind ':rule)
                                                  (annealing--dependencies base workspace entry))
                               :urgent-p     (and prior t)))
        for baseline = (or (getf object :reviewed-at) (annealing--entry-time kind entry) now)
        do (setf (getf object :reviewed-at)
                 (+ baseline (max 0 (- now (max baseline (getf state :paused-at))))))
        collect object))

(-> annealing-sync (configuration &key (:now timestamp)) null)
(defun annealing-sync (configuration &key (now (get-universal-time)))
  "Persist a changed annealing setting and pause or resume time-based maturity at NOW."
  (let* ((workspace (knowledge--workspace configuration))
         (enabled-p (config :annealing-p configuration))
         (state     (annealing--state (knowledge-base-read configuration) workspace)))
    (unless (eq enabled-p (not (getf state :paused-at)))
      (knowledge-transact
       configuration
       (lambda (base)
         (if (eq enabled-p (not (getf (annealing--state base workspace) :paused-at)))
             (values nil nil nil)
             (values (list (list :annealing-toggled :workspace workspace
                                 :enabled-p enabled-p :time now))
                     nil t))))))
  nil)

(-> annealing-record-apply (knowledge-base list) null)
(defun annealing-record-apply (base record)
  "Fold RECORD into BASE without modifying shared review metadata."
  (let* ((properties (rest record))
         (workspace  (getf properties :workspace))
         (state      (copy-list (annealing--state base workspace))))
    (flet ((save-object (object)
             (setf (getf state :objects)
                   (cons object (remove (annealing--key object) (getf state :objects)
                                        :key #'annealing--key :test #'equal)))))
      (case (first record)
        (:annealing-toggled
         (incf (getf state :toggle-count 0))
         (if (getf properties :enabled-p)
             (progn
               (when (getf state :paused-at)
                 (setf (getf state :objects)
                       (annealing--resume-objects base :workspace workspace :state state
                                                      :now (getf properties :time))))
               (remf state :paused-at))
             (unless (getf state :paused-at)
               (setf (getf state :paused-at) (getf properties :time)))))
        (:annealing-reviewed
         (incf (getf state :review-count 0))
         (dolist (entry (getf properties :trace-dispositions))
           (let* ((id       (getf entry :id))
                  (deferred (remove id (getf state :deferred) :key #'first :test #'equal)))
             (if (eq (getf entry :disposition) ':reviewed)
                 (pushnew id (getf state :processed) :test #'equal)
                 (push (cons id (getf state :review-count)) deferred))
             (setf (getf state :deferred) deferred)))
         (mapc #'save-object (getf properties :objects))
         (setf (getf state :last-review) properties))
        (:annealing-rules-reviewed
         (mapc #'save-object (getf properties :objects)))
        ((:annealing-signal :annealing-rule-signal)
         (let* ((kind     (if (eq (first record) ':annealing-rule-signal) ':rule ':procedure))
                (key      (list kind (getf properties :id)))
                (previous (annealing--find-object key (getf state :objects)))
                (entry    (annealing--entry base workspace key))
                (revision (getf properties :revision))
                (signal   (getf properties :signal))
                (object   (if (equal (getf previous :revision) revision)
                              (copy-list previous)
                              (list :kind kind :id (second key) :revision revision :age 0 :maturity 0
                                    :reviewed-at  (or (annealing--entry-time kind entry)
                                                      (getf properties :time))
                                    :dependencies (and (eq kind ':rule)
                                                       (annealing--dependencies base workspace entry))
                                    :urgent-p     (and previous t)))))
           (unless (and signal (equal signal (getf object :last-signal)))
             (setf (getf object :last-signal) signal)
             (loop for key in '(:success-ids :failure-ids)
                   for ids = (getf properties key)
                   when ids do (setf (getf object key)
                                     (let ((recent (append ids (getf object key))))
                                       (subseq recent 0 (min (length recent) *annealing-rule-signal-limit*)))))
             (incf (getf object :uses 0))
             (incf (getf object :maturity 0) (/ 1 (1+ (getf object :age 0))))
             (when (or (getf properties :failure-ids) (eq (getf properties :outcome) ':failure))
               (incf (getf object :failures 0))
               (setf (getf object :urgent-p) t))
             (when (or (getf properties :success-ids) (eq (getf properties :outcome) ':success))
               (incf (getf object :successes 0)))
             (save-object object))))))
    (setf (gethash workspace (knowledge-base-annealing-table base)) state))
  nil)

(-> annealing-procedure-revision ((option list)) (option string))
(defun annealing-procedure-revision (entry)
  "Return a content revision of procedure ENTRY, including its retirement state."
  (when entry
    (knowledge-digest-identifier #\a (list (getf entry :source) (getf entry :retired-p)
                                          (getf entry :time)))))

(-> annealing-note-use (configuration list boolean) null)
(defun annealing-note-use (configuration entry success-p)
  "Record an actual call to procedure ENTRY and whether it succeeded."
  (when (and (annealing-enabled-p configuration) (knowledge-capture-p configuration))
    (knowledge-transact
     configuration
     (lambda (base)
       (if (not (annealing-enabled-p configuration base))
           (values nil nil nil)
           (values (list (list :annealing-signal :workspace (knowledge--workspace configuration)
                               :id (getf entry :id) :revision (annealing-procedure-revision entry)
                               :outcome          (if success-p ':success ':failure)
                               :time             (get-universal-time)))
                   nil t)))))
  nil)

(-> annealing--new-rule-signals (keyword list list) list)
(defun annealing--new-rule-signals (outcome details seen)
  "Return the bounded set of IDs in DETAILS for OUTCOME that are not in SEEN."
  (let* ((ids (sort (loop for (kind id) in details if (eq kind outcome) collect id) #'string<))
         (top (subseq ids 0 (min (length ids) *annealing-rule-signal-limit*))))
    (remove-if (lambda (id) (member id seen :test #'equal)) top)))

(-> annealing-note-rule-use (configuration knowledge-view list) null)
(defun annealing-note-rule-use (configuration view nodes)
  "Record the workspace rules used to derive NODES and any failures in VIEW."
  (when (and (knowledge-capture-p configuration) (annealing-enabled-p configuration))
    (let ((workspace (knowledge--workspace configuration))
          (signals   (make-hash-table :test #'equal))
          (visited   (make-hash-table :test #'eq)))
      (labels ((note (proof outcome detail)
                 (let ((owner (getf proof :owner)))
                   (when (and (eq (first owner) ':workspace) (equal (second owner) workspace))
                     (pushnew (list outcome detail)
                              (gethash (list (third owner) (getf proof :version)) signals)
                              :test #'equal))))

               (visit (node)
                 (unless (gethash node visited)
                   (setf (gethash node visited) t)
                   (dolist (proof (knowledge-node-justifications node))
                     (note proof (if (knowledge-node-conflicts node) ':failure ':success) (getf proof :id))
                     (dolist (premise (getf proof :premises))
                       (when-let ((parent (knowledge-view-node view premise)))
                         (visit parent)))))))
        (mapc #'visit nodes)
        (dolist (failure (knowledge-view-errors view))
          (note failure ':failure (knowledge-digest-identifier #\a (getf failure :message)))))
      (when (plusp (hash-table-count signals))
        (knowledge-transact
         configuration
         (lambda (base)
           (let* ((state   (annealing--state base workspace))
                  (records
                    (when (and (annealing-enabled-p configuration base)
                               (eq (knowledge-base-graph-token base)
                                   (knowledge-base-graph-token (knowledge-view-base view))))
                      (loop for key being the hash-keys of signals using (hash-value outcomes)
                            for (identifier version) = key
                            for entry = (annealing--entry base workspace (list ':rule identifier))
                            for revision = (annealing--revision ':rule entry)
                            for prior = (annealing--object-state state identifier ':rule)
                            for current-p = (equal revision (getf prior :revision))
                            for successes = (annealing--new-rule-signals
                                             ':success outcomes (and current-p (getf prior :success-ids)))
                            for failures = (annealing--new-rule-signals
                                            ':failure outcomes (and current-p (getf prior :failure-ids)))
                            when (and entry (eql version (getf entry :active)) (or successes failures))
                              collect (list :annealing-rule-signal :workspace workspace :id identifier
                                            :revision revision :time (get-universal-time)
                                            :success-ids successes :failure-ids failures
                                            :outcome (if failures ':failure ':success))))))
             (values records nil (and records t))))))))
  nil)

(-> annealing--pressure (list timestamp) (real 0))
(defun annealing--pressure (object now)
  "Return the use pressure and the pressure from elapsed time for OBJECT at NOW."
  (let ((metadata (getf object :metadata)))
    (+ (getf metadata :maturity 0)
       (/ (max 0 (- now (or (getf metadata :reviewed-at) (getf object :time) now)))
          (* 86400 (1+ (getf metadata :age 0)))))))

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
  "Return true if OBJECT has a failure or a changed definition or dependency."
  (let ((metadata (getf object :metadata)))
    (and metadata
         (or (getf metadata :urgent-p)
             (not (equal (getf object :revision) (getf metadata :revision)))
             (not (equal (getf object :dependencies) (getf metadata :dependencies))))
         t)))

(-> annealing-snapshot (configuration &key (:force-p boolean) (:now timestamp)) (option list))
(defun annealing-snapshot (configuration &key force-p (now (get-universal-time)))
  "Capture pending traces and due objects, or return NIL if no review is due.

FORCE-P bypasses the trace threshold without making immature objects due."
  (unless (knowledge-active-p configuration)
    (return-from annealing-snapshot nil))
  (let* ((base      (knowledge-base-read configuration))
         (workspace (knowledge--workspace configuration))
         (state     (annealing--state base workspace)))
    (unless (annealing-enabled-p configuration base)
      (return-from annealing-snapshot nil))
    (let* ((traces  (sort (loop for key being the hash-keys of (knowledge-base-experience-traces-table base)
                                 using (hash-value trace)
                               when (and (equal (first key) workspace)
                                         (not (member (second key) (getf state :processed) :test #'equal)))
                                 collect trace)
                          (lambda (left right) (annealing--trace-before-p left right state))))
           (entries (annealing--entries base workspace))
           (objects (loop for (kind . entry) in entries
                          when (if (eq kind ':rule) (getf entry :active) (not (getf entry :retired-p)))
                            collect (annealing--object base workspace kind :entry entry :state state)))
           (due     (sort (remove-if-not (lambda (object)
                                          (or (annealing--urgent-p object)
                                              (>= (annealing--pressure object now)
                                                  *annealing-maturity-threshold*)))
                                       objects)
                          (lambda (left right)
                            (if (eq (annealing--urgent-p left) (annealing--urgent-p right))
                                (> (annealing--pressure left now) (annealing--pressure right now))
                                (annealing--urgent-p left))))))
      (when (or (and force-p traces) (>= (length traces) *annealing-trace-threshold*) due)
        (list* :base base
               (copy-tree
                (list :workspace workspace :time now :review-count (getf state :review-count 0)
                      :toggle-count (getf state :toggle-count 0)
                      :traces       (loop for trace in traces
                                          repeat *annealing-trace-limit*
                                          collect (rest (experience-trace->record trace)))
                      :objects      (subseq due 0 (min (length due) *annealing-object-limit*))
                      :observed     (loop for (kind . entry) in entries
                                          collect (cons (list kind (getf entry :id))
                                                        (annealing--revision kind entry)))
                      :catalog      (subseq objects 0 (min (length objects) 32)))))))))


;;;; -- Rule Verification --

(-> annealing--fact-snapshot (list &key (:now timestamp) (:memories list)) list)
(defun annealing--fact-snapshot (snapshot &key (now (getf snapshot :time)) memories)
  "Capture the current, directly established facts from the base in SNAPSHOT."
  (let* ((base  (getf snapshot :base))
         (view  (make-instance 'knowledge-view :base base :workspace (getf snapshot :workspace) :now now))
         (check (evidence-check-create :now now :memories memories)))
    (knowledge--evaluate-stored view check)
    (list :time now :roots
          (sort (loop for node being the hash-values of (knowledge-view-nodes view)
                      for support = (find-if (lambda (item)
                                               (and (eq (getf item :state) ':current)
                                                    (member (getf item :basis) *knowledge-established-bases*)))
                                             (knowledge-node-supports node))
                      when support
                        collect (list (knowledge-node-identifier node) (knowledge-node-proposition node)
                                      (knowledge-node-scope node) (knowledge-node-workspace node)))
                #'string< :key #'first))))

(-> annealing--rule-view (knowledge-base string list &key (:goals list)) knowledge-view)
(defun annealing--rule-view (base workspace facts &key goals)
  "Evaluate GOALS from the facts in FACTS and the active rules in BASE."
  (let ((view (make-instance 'knowledge-view :base base :workspace workspace :now (getf facts :time))))
    (loop for (id proposition scope owner) in (getf facts :roots)
          for node = (knowledge--view-node view id :proposition proposition :scope scope :workspace owner)
          do (push (list :id id :state ':current :basis ':observation) (knowledge-node-supports node))
             (knowledge--add-basis-set node '(:observation))
             (knowledge--index-supported view node))
    (knowledge--evaluate-rules view goals)))

(-> annealing--proof-matches-p (list list integer &key (:premises list)) boolean)
(defun annealing--proof-matches-p (proof owner version &key premises)
  "Return true if PROOF comes from OWNER and VERSION, using PREMISES if supplied."
  (and (equal (getf proof :owner) owner)
       (= (getf proof :version) version)
       (or (null premises) (equal (getf proof :premises) premises))))

(-> annealing--associated-case-p (list list list &key (:allow-opposed-p boolean)) boolean)
(defun annealing--associated-case-p (rule propositions target &key allow-opposed-p)
  "Check that PROPOSITIONS match the atoms of RULE and bind the inputs of TARGET.

If ALLOW-OPPOSED-P is true, accept either polarity for each premise. A computed
output may differ from the value in TARGET."
  (let* ((patterns    (getf (rest rule) :premises))
         (positive    (remove-if #'knowledge-negation-p patterns))
         (negative    (remove-if-not #'knowledge-negation-p patterns))
         (conclusion  (getf (rest rule) :conclusion))
         (environment nil))
    (when (and (= (length patterns) (length propositions))
               (loop for pattern in (append positive negative)
                     for proposition in propositions
                      always (and (or allow-opposed-p
                                      (eq (knowledge-negation-p pattern) (knowledge-negation-p proposition)))
                                  (string= (knowledge-proposition-predicate pattern)
                                           (knowledge-proposition-predicate proposition))
                                 (multiple-value-bind (extended matched-p)
                                     (knowledge--unify (knowledge-proposition-atom pattern)
                                                       proposition environment)
                                   (setf environment extended)
                                   matched-p))))
      (and (eq (knowledge-negation-p conclusion) (knowledge-negation-p target))
           (string= (knowledge-proposition-predicate conclusion) (knowledge-proposition-predicate target))
           (nth-value 1 (knowledge--unify (knowledge-proposition-atom conclusion) target environment))
           t))))

(-> annealing--rule-case-p
    (knowledge-view list &key (:entry list) (:case-data list) (:positive-p boolean)) boolean)
(defun annealing--rule-case-p (view facts &key entry case-data positive-p)
  "Check that ENTRY derives the observed positive case or excludes the negative case."
  (let* ((owner         (knowledge--rule-owner-key entry))
         (version       (getf entry :active))
         (rule          (getf (annealing--rule-definition entry) :rule))
         (roots         (getf facts :roots))
         (expected-id   (getf case-data :expected))
         (expected      (second (assoc expected-id roots :test #'equal)))
         (expected-node (knowledge-view-node view expected-id))
         (ids           (getf case-data :premises))
         (nodes         (mapcar (lambda (id) (knowledge-view-node view id)) ids))
         (target        (if (or positive-p (null expected))
                            expected
                            (if (knowledge-negation-p expected) (second expected) (list :not expected)))))
    (and expected
         expected-node (knowledge-node-admissible-p view expected-node)
         (every (lambda (id node)
                  (and (assoc id roots :test #'equal) node (knowledge-node-admissible-p view node)))
                ids nodes)
         (annealing--associated-case-p rule (mapcar #'knowledge-node-proposition nodes) target
                                        :allow-opposed-p (not positive-p))
         (let ((proofs (loop for node in (knowledge-view-holds view target)
                             append (knowledge-node-justifications node))))
           (if positive-p
               (some (lambda (proof) (annealing--proof-matches-p proof owner version :premises ids)) proofs)
               (notany (lambda (proof) (annealing--proof-matches-p proof owner version)) proofs)))
         t)))

(-> annealing--verify-rule (knowledge-base list &key (:facts list) (:workspace string)) boolean)
(defun annealing--verify-rule (base decision &key facts workspace)
  "Verify the two grounded cases of DECISION against the staged rules in BASE."
  (let* ((entry   (annealing--entry base workspace (annealing--key decision)))
         (rule    (getf (annealing--rule-definition entry) :rule))
         (owner   (knowledge--rule-owner-key entry))
         (version (getf entry :active))
         (view    (annealing--rule-view base workspace facts
                                       :goals (list (knowledge-rule-conclusion-predicate rule))))
         (cases   (getf decision :cases)))
    (unless (and (null (knowledge-view-errors view))
                 (null (knowledge-view-incomplete view))
                 (annealing--rule-case-p view facts :entry entry :case-data (getf cases :positive) :positive-p t)
                 (annealing--rule-case-p view facts :entry entry :case-data (getf cases :negative))
                 (not (loop for node being the hash-values of (knowledge-view-nodes view)
                            thereis (and (knowledge-node-conflicts node)
                                         (some (lambda (proof) (annealing--proof-matches-p proof owner version))
                                               (knowledge-node-justifications node))))))
      (knowledge--fail ':verification-failed (getf decision :id)
                       "Rule ~A did not pass the checks against the observed facts." (getf decision :id)))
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
  "Return records from the rule lifecycle for a workspace rule."
  (let ((action     (getf decision :action))
        (identifier (getf decision :id)))
    (cond
      ((equal action "define")
       (or (knowledge--plan-rule-definition base (list* :id identifier (getf decision :rule))
                                           :scope ':workspace :workspace workspace :viewer workspace
                                            :check-cycle-p nil :now now)
           (knowledge--fail ':invalid-review identifier "The proposed rule is already active.")))
      ((equal action "retire")
       (values (knowledge--plan-rule-retirement base identifier :scope ':workspace
                                                               :workspace workspace :now now))))))

(-> annealing--stage (list list &key (:now timestamp)) (values knowledge-base list))
(defun annealing--stage (snapshot decisions &key now)
  "Return a private base with DECISIONS applied and the records that produce it."
  (let* ((base      (knowledge--copy-base (getf snapshot :base)))
         (workspace (getf snapshot :workspace))
         (records   nil))
    (dolist (decision decisions)
      (dolist (record (annealing--plan-change (annealing--kind decision) base decision
                                             :workspace workspace :now now))
        (knowledge--reduce (knowledge-base-pathname base) base record)
        (push record records)))
    ;; Check the final graph because decisions can remove dependencies as well as add them.
    (unless (or (notany (lambda (decision) (eq (annealing--kind decision) ':rule)) decisions)
                (knowledge-rules-acyclic-p
                 (mapcar #'third (knowledge-base-active-rules base :workspace workspace))))
      (knowledge--fail ':rule-cycle nil "The proposed rules would form a cycle."))
    (values base (nreverse records))))

(-> annealing--reviewed-object
    (knowledge-base list list &key (:workspace string) (:state list) (:now timestamp)) list)
(defun annealing--reviewed-object (base decision snapshot &key workspace state now)
  "Return the review metadata of DECISION after applying it to BASE."
  (let* ((key        (annealing--key decision))
         (kind       (first key))
         (entry      (annealing--entry base workspace key))
         (revision   (annealing--revision kind entry))
         (prior      (annealing--find-object key (getf state :objects)))
         (metadata   (getf (annealing--find-object key (getf snapshot :objects)) :metadata))
         (captured   (and (equal revision (getf metadata :revision)) metadata))
         (retained-p (equal (getf decision :action) "retain"))
         (same-p     (and retained-p (equal revision (getf prior :revision))))
         (object     (if same-p (copy-list prior) (list :uses 0 :successes 0 :failures 0))))
    (setf (getf object :kind) kind
          (getf object :id) (second key)
          (getf object :revision) revision
          (getf object :age) (+ (if same-p (getf prior :age 0) 0)
                                (if (and retained-p (getf decision :supported-p)) 1 0))
          (getf object :maturity) (if same-p
                                      (max 0 (- (getf prior :maturity 0) (getf captured :maturity 0)))
                                      0)
          (getf object :urgent-p) (and same-p (> (getf prior :failures 0) (getf captured :failures 0)))
          (getf object :reviewed-at) now
          (getf object :dependencies) (and (eq kind ':rule)
                                          (annealing--dependencies base workspace entry))
          (getf object :reason) (getf decision :reason)
          (getf object :evidence) (getf decision :evidence)
          (getf object :review-basis) (getf decision :review-basis)
          (getf object :cases) (getf decision :cases)
          (getf object :verified) (getf decision :verified-p))
    object))

(-> annealing--observed-revision (list list) (option string))
(defun annealing--observed-revision (key snapshot)
  "Return the observed revision for KEY in SNAPSHOT."
  (rest (assoc key (getf snapshot :observed) :test #'equal)))

(-> annealing-publish (configuration list list &key (:now timestamp) (:rule-facts (option list))
                                                    (:trace-dispositions list)) keyword)
(defun annealing-publish (configuration snapshot decisions &key (now (get-universal-time)) rule-facts
                                                               trace-dispositions)
  "Publish verified decisions and trace dispositions against SNAPSHOT in one transaction.

Return :PUBLISHED, :CONFLICT or :DISABLED. No trace is consumed if publication fails."
  (setf trace-dispositions (annealing--normalize-dispositions snapshot trace-dispositions))
  (dolist (decision decisions)
    (unless (subsetp (getf decision :evidence) (annealing--reviewed-trace-ids trace-dispositions) :test #'equal)
      (knowledge--fail ':invalid-review (getf decision :id) "Cite only traces explicitly marked reviewed."))
    (when (and (or (equal (getf decision :action) "define")
                   (and (eq (annealing--kind decision) ':rule) (getf decision :supported-p)))
               (not (getf decision :verified-p)))
      (knowledge--fail ':unverified-review (getf decision :id) "Verify the decision before publication.")))
  (let* ((rule-review-p (some (lambda (decision) (eq (annealing--kind decision) ':rule)) decisions))
         (memory-path   (and rule-review-p rule-facts (configuration-memory-path configuration)))
         ;; Memory writes can read knowledge while resolving premises.
         (memory-key    (and memory-path (knowledge-file-status-key memory-path)))
         (memories      (and memory-path (memory-list configuration :visibility ':all))))
    (when (and rule-review-p (null rule-facts)
               (some (lambda (decision)
                       (and (eq (annealing--kind decision) ':rule) (getf decision :verified-p)))
                     decisions))
      (knowledge--fail ':unverified-review nil "Supply the facts used to verify the rules."))
    (multiple-value-bind (staged records) (annealing--stage snapshot decisions :now now)
      (knowledge-transact
       configuration
       (lambda (base)
         (block nil
           (let* ((workspace (getf snapshot :workspace))
                  (state     (annealing--state base workspace))
                  (ids       (mapcar (lambda (entry) (getf entry :id)) trace-dispositions)))
             (unless (annealing-enabled-p configuration base)
               (return (values nil ':disabled nil)))
             (unless (and (equal workspace (knowledge--workspace configuration))
                          (= (getf snapshot :review-count 0) (getf state :review-count 0))
                          (= (getf snapshot :toggle-count 0) (getf state :toggle-count 0))
                          (not (intersection ids (getf state :processed) :test #'equal))
                          (every (lambda (id)
                                   (gethash (list workspace id) (knowledge-base-experience-traces-table base)))
                                 ids)
                          (or (not rule-review-p)
                              (and (eq (knowledge-base-graph-token (getf snapshot :base))
                                       (knowledge-base-graph-token base))
                                   (or (null rule-facts)
                                       (and (equal (getf rule-facts :roots)
                                                   (getf (annealing--fact-snapshot (list* :base base snapshot)
                                                                                  :now      (get-universal-time)
                                                                                  :memories memories)
                                                         :roots))
                                            (equal memory-key (knowledge-file-status-key memory-path))))))
                          (every (lambda (decision)
                                   (let* ((key     (annealing--key decision))
                                          (current (annealing--entry base workspace key)))
                                     (equal (annealing--observed-revision key snapshot)
                                            (annealing--revision (first key) current))))
                                 decisions))
               (return (values nil ':conflict nil)))
             (let* ((objects (loop for decision in decisions
                                   collect (annealing--reviewed-object
                                            staged decision snapshot :workspace workspace :state state :now now)))
                    (rules   (remove ':procedure objects :key #'annealing--kind)))
               (values
                (append records
                        (list (list :annealing-reviewed :workspace workspace :time now
                                    :trace-dispositions trace-dispositions
                                    :objects            (remove ':rule objects :key #'annealing--kind)))
                        (when rules
                          (list (list :annealing-rules-reviewed :workspace workspace :time now :objects rules))))
                ':published t)))))))))
