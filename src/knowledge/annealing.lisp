(in-package #:autolith)

;;;; -- Procedure Review State --

(defparameter *annealing-trace-threshold* 15
  "The pending experience traces that trigger a background review.")

(defparameter *annealing-maturity-threshold* 7
  "The review pressure at which a procedure becomes due.")

(defparameter *annealing-trace-limit* 21
  "The most traces selected for review without splitting a compaction episode.")

(defparameter *annealing-procedure-limit* 8
  "The most due procedures included in one review.")

(-> annealing--trace-count (list) (integer 0))
(defun annealing--trace-count (episodes)
  "Count pending traces in EPISODES, including a single legacy envelope trace."
  (loop for episode in episodes sum (max 1 (length (getf episode :traces)))))

(-> annealing--select-episodes (list) list)
(defun annealing--select-episodes (episodes)
  "Select the oldest complete episode groups within the review trace allowance."
  (loop with count = 0
        for episode in episodes
        for size = (max 1 (length (getf episode :traces)))
        while (<= (+ count size) *annealing-trace-limit*)
        do (incf count size)
        collect episode))

(-> annealing-record-valid-p (list) boolean)
(defun annealing-record-valid-p (record)
  "Return true for a well-formed procedure review or use record."
  (let ((properties (rest record)))
    (and (non-empty-string-p (getf properties :workspace))
         (typep (getf properties :time) 'timestamp)
         (case (first record)
          (:annealing-toggled
           (and (member :enabled-p properties)
                (typep (getf properties :enabled-p) 'boolean)))
          (:annealing-reviewed
           (and (proper-list-p (getf properties :episodes))
                (every #'stringp (getf properties :episodes))
                (proper-list-p (getf properties :objects))
                (every (lambda (object)
                         (and (knowledge--properties-p object)
                              (knowledge-rule-name-p (getf object :id))
                              (typep (getf object :age) '(integer 0))
                              (typep (getf object :maturity) '(real 0))
                              (typep (getf object :reviewed-at) 'timestamp)))
                       (getf properties :objects))))
          (:annealing-signal
           (and (knowledge-rule-name-p (getf properties :id))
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
  "Return the current workspace setting, using locked BASE when supplied."
  (let ((state (annealing--state (or base (knowledge-base-read configuration))
                                (knowledge--workspace configuration))))
    (if (getf state :toggle-count)
        (not (getf state :paused-at))
        (config :annealing-p configuration))))

(-> annealing--object-state (list string) list)
(defun annealing--object-state (state identifier)
  "Return review metadata of IDENTIFIER in STATE, or NIL."
  (find identifier (getf state :objects) :key (lambda (object) (getf object :id))
        :test                                 #'equal))

(-> annealing--resume-objects
    (knowledge-base &key (:workspace string) (:state list) (:now timestamp)) list)
(defun annealing--resume-objects (base &key workspace state now)
  "Return procedure metadata with the paused interval excluded from baseline maturity."
  (loop for entry in (knowledge-base-procedures base workspace)
        for identifier = (getf entry :id)
        for prior = (annealing--object-state state identifier)
        for revision = (annealing-procedure-revision entry)
        for object = (if (equal revision (getf prior :revision))
                         (copy-list prior)
                       (list :id identifier :revision revision :age 0 :maturity 0
                             :urgent-p (and prior t)))
        for baseline = (or (getf object :reviewed-at) (getf entry :time) now)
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
  "Fold RECORD into BASE without modifying previously shared review metadata."
  (let* ((properties (rest record))
         (workspace  (getf properties :workspace))
         (state      (copy-list (annealing--state base workspace))))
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
       (setf (getf state :processed)
             (union (getf properties :episodes) (getf state :processed) :test #'equal))
       (dolist (object (getf properties :objects))
         (setf (getf state :objects)
               (cons object (remove (getf object :id) (getf state :objects)
                                    :key (lambda (entry) (getf entry :id)) :test #'equal))))
       (setf (getf state :last-review) properties))
      (:annealing-signal
       (let* ((identifier (getf properties :id))
              (previous   (annealing--object-state state identifier))
              (entry      (knowledge-base-procedure base workspace identifier))
              (object     (if (equal (getf previous :revision) (getf properties :revision))
                              (copy-list previous)
                              (list :id identifier :revision (getf properties :revision)
                                    :age 0 :maturity 0
                                    :reviewed-at
                                    (or (and (equal (annealing-procedure-revision entry)
                                                    (getf properties :revision))
                                             (getf entry :time))
                                        (getf properties :time))))))
         (incf (getf object :uses 0))
         (incf (getf object :maturity 0) (/ 1 (1+ (getf object :age 0))))
         (if (eq (getf properties :outcome) ':failure)
             (progn (incf (getf object :failures 0))
                    (setf (getf object :urgent-p) t))
             (incf (getf object :successes 0)))
         (setf (getf state :objects)
               (cons object (remove identifier (getf state :objects)
                                    :key (lambda (entry) (getf entry :id)) :test #'equal))))))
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

(-> annealing--pressure (list list timestamp) (real 0))
(defun annealing--pressure (entry metadata now)
  "Return use pressure plus baseline age-adjusted pressure for ENTRY at NOW."
  (+ (getf metadata :maturity 0)
     (/ (max 0 (- now (or (getf metadata :reviewed-at) (getf entry :time) now)))
        (* 86400 (1+ (getf metadata :age 0))))))

(-> annealing-snapshot (configuration &key (:force-p boolean) (:now timestamp)) (option list))
(defun annealing-snapshot (configuration &key force-p (now (get-universal-time)))
  "Capture bounded pending episodes and due procedures, or NIL when review is not due.

FORCE-P bypasses the pending trace threshold, never procedure eligibility."
  (unless (and (annealing-enabled-p configuration) (knowledge-active-p configuration))
    (return-from annealing-snapshot nil))
  (knowledge-call-with-locked-base
   configuration
   (lambda (base)
     (unless (annealing-enabled-p configuration base)
       (return-from annealing-snapshot nil))
     (let* ((workspace   (knowledge--workspace configuration))
            (state       (annealing--state base workspace))
            (episodes    (sort
                          (loop for key being the hash-keys of (knowledge-base-experiences-table base)
                                  using (hash-value episode)
                                when (and (equal (first key) workspace)
                                          (not (member (getf episode :id) (getf state :processed)
                                                       :test #'equal)))
                                  collect episode)
                          #'< :key (lambda (episode) (getf episode :time))))
            (all-entries (knowledge-base-procedures base workspace))
            (entries     (remove-if (lambda (entry) (getf entry :retired-p)) all-entries))
            (due         (loop for entry in entries
                               for metadata = (annealing--object-state state (getf entry :id))
                               when (or (getf metadata :urgent-p)
                                        (and metadata
                                             (not (equal (getf metadata :revision)
                                                         (annealing-procedure-revision entry))))
                                        (>= (annealing--pressure entry metadata now)
                                            *annealing-maturity-threshold*))
                                 collect (list :id       (getf entry :id)
                                               :source   (getf entry :source)
                                               :revision (annealing-procedure-revision entry)
                                               :metadata metadata))))
       (when (or (and force-p episodes)
                (>= (annealing--trace-count episodes) *annealing-trace-threshold*) due)
         (copy-tree
          (list :workspace workspace :time now
                :review-count (getf state :review-count 0)
                :toggle-count (getf state :toggle-count 0)
                :episodes     (annealing--select-episodes episodes)
                :objects      (subseq due 0 (min (length due) *annealing-procedure-limit*))
                :observed     (loop for entry in all-entries
                                    collect (cons (getf entry :id)
                                                  (annealing-procedure-revision entry)))
                :catalog      (subseq entries 0 (min (length entries) 32)))))))))

(-> annealing--decision-record (list string timestamp) (option list))
(defun annealing--decision-record (decision workspace now)
  "Return a definition or retirement record for DECISION, or NIL for retention."
  (let ((action     (getf decision :action))
        (identifier (getf decision :id)))
    (cond
      ((equal action "define")
       (list :lisp-procedure-defined :scope ':workspace :workspace workspace
             :id identifier :source (getf decision :source) :time now))
      ((equal action "retire")
       (list :lisp-procedure-retired :scope ':workspace :workspace workspace
             :id identifier :time now))
      (t
       nil))))

(-> annealing-publish (configuration list list &key (:now timestamp)) keyword)
(defun annealing-publish (configuration snapshot decisions &key (now (get-universal-time)))
  "Atomically publish verified DECISIONS if the observed procedure revisions still match.

Return :PUBLISHED, :CONFLICT or :DISABLED. Unpublished episodes and objects stay pending."
  (dolist (decision decisions)
    (when (and (equal (getf decision :action) "define")
               (not (getf decision :verified-p)))
      (knowledge--fail ':unverified-review (getf decision :id)
                       "A procedure must pass its exercise before publication.")))
  (knowledge-transact
   configuration
   (lambda (base)
     (block nil
       (let* ((workspace (getf snapshot :workspace))
              (state     (annealing--state base workspace))
              (episodes  (mapcar (lambda (episode) (getf episode :id)) (getf snapshot :episodes))))
        (unless (annealing-enabled-p configuration base)
          (return (values nil ':disabled nil)))
        (unless (and (equal workspace (knowledge--workspace configuration))
                     (= (getf snapshot :review-count 0) (getf state :review-count 0))
                    (= (getf snapshot :toggle-count 0) (getf state :toggle-count 0))
                    (not (intersection episodes (getf state :processed) :test #'equal))
                    (every
                     (lambda (decision)
                       (let* ((identifier (getf decision :id))
                              (current    (knowledge-base-procedure base workspace identifier))
                              (observed   (assoc identifier (getf snapshot :observed) :test #'equal)))
                         (and (equal (rest observed) (annealing-procedure-revision current))
                              (let ((prior (find identifier (getf snapshot :objects)
                                                 :key  (lambda (object) (getf object :id))
                                                 :test #'equal)))
                                (or (null prior)
                                    (equal (getf (getf prior :metadata) :reviewed-at)
                                           (getf (annealing--object-state state identifier)
                                                 :reviewed-at)))))))
                     decisions))
          (return (values nil ':conflict nil)))
        (let ((definitions nil) (objects nil))
          (dolist (decision decisions)
            (let* ((identifier (getf decision :id))
                   (current    (knowledge-base-procedure base workspace identifier))
                   (prior      (annealing--object-state state identifier))
                   (captured   (getf (find identifier (getf snapshot :objects)
                                          :key (lambda (object) (getf object :id)) :test #'equal)
                                    :metadata))
                   (definition (annealing--decision-record decision workspace now))
                   (retained-p (equal (getf decision :action) "retain"))
                   (object     (if definition
                                   (list :uses 0 :successes 0 :failures 0)
                                   (copy-list prior))))
              (when definition (push definition definitions))
              (setf (getf object :id) identifier
                    (getf object :revision)
                    (if definition
                        (annealing-procedure-revision
                         (procedure-entry-reduce current definition))
                        (annealing-procedure-revision current))
                    (getf object :age) (if retained-p
                                              (+ (getf prior :age 0)
                                                 (if (getf decision :supported-p) 1 0))
                                              0)
                    (getf object :maturity)
                    (if definition
                        0
                        (max 0 (- (getf prior :maturity 0) (getf captured :maturity 0))))
                    (getf object :urgent-p)
                    (and retained-p (> (getf prior :failures 0) (getf captured :failures 0)))
                    (getf object :reviewed-at) now
                    (getf object :reason) (getf decision :reason)
                    (getf object :evidence) (getf decision :evidence)
                    (getf object :verified) (getf decision :verified-p))
              (push object objects)))
          (values
           (append (nreverse definitions)
                   (list (list :annealing-reviewed :workspace workspace :time now
                               :episodes episodes :objects (nreverse objects))))
           ':published t)))))))
