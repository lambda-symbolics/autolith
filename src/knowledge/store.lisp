(in-package #:autolith)

;;;; -- Knowledge Log --

;;; All facts and structured knowledge are stored in one append-only log.
;;; Records update facts, define schemas, record evidence, assert supports for
;;; claims, and retract supports. Reading folds the log into a KNOWLEDGE-BASE
;;; with indexes; appends extend the cached fold when the log keeps its identity.
;;; Replacing or shortening the log requires a fresh fold.
;;;
;;; A folded base contains all supports, including retracted ones, and the
;;; evidence they cite.

(defparameter *knowledge-excerpt-limit* 400
  "The maximum characters of evidence text retained in the log.")

(defparameter *knowledge-state-write-distance* (* 1024 1024)
  "The number of bytes by which the log grows before the state is saved again.")

(defparameter *knowledge-diagnosis-case-limit* 20
  "The most recent diagnosis cases kept per workspace for listing.")

(deftype knowledge-basis ()
  "Why a support is believed."
  '(member :observation :user-assertion :assumption :model-proposal))

(defvar *knowledge-lock* (make-recursive-lock "Autolith structured knowledge")
  "Serialize same-process knowledge transactions.")

(defvar *knowledge-base-cache* (make-hash-table :test #'equal :synchronized t)
  "(IDENTITY SIZE POSITION BASE INCOMPLETE-P SAVED) of each folded log by namestring.

Entries and their bases are immutable after publication.

IDENTITY and SIZE describe the file BASE reflects, POSITION is where reading
stopped, and INCOMPLETE-P whether an incomplete final record follows it. SAVED is
the position of the state that was last read from the cache or saved there.")

(defclass knowledge-base ()
  ((revision
    :initform      0
    :accessor      knowledge-base-revision
    :type          (integer 0)
    :documentation "The number of records folded from the log.")
   (graph-token
    :initform      (list nil)
    :accessor      knowledge-base-graph-token
    :documentation "An identity for the folded base that excludes annealing bookkeeping.")
   (pathname
    :initarg       :pathname
    :initform      nil
    :accessor      knowledge-base-pathname
    :type          (option pathname)
    :documentation "The log the base was folded from.")
   (schemas
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-schemas
    :type          hash-table
    :documentation "(SCOPE WORKSPACE PREDICATE) to (SCHEMA VERSION).")
   (retired-definition-versions
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-retired-definition-versions
    :type          hash-table
    :documentation "Last version by record kind and scoped identity for retired definitions.")
   (evidence
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-evidence
    :type          hash-table
    :documentation "Evidence records by identifier.")
   (supports
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-supports
    :type          hash-table
    :documentation "Support records by identifier, including retracted ones.")
   (claims
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-claims
    :type          hash-table
    :documentation "Claim plists by identifier: proposition, scope, workspace, supports.")
   (predicate-index
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-predicate-index
    :type          hash-table
    :documentation "Claim identifiers by predicate name.")
   (term-index
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-term-index
    :type          hash-table
    :documentation "Claim identifiers by each string argument, for entity lookup.")
   (evidence-index
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-evidence-index
    :type          hash-table
    :documentation "Support identifiers by the evidence they rest on.")
   (rules
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-rules
    :type          hash-table
    :documentation "Rule entries by (SCOPE WORKSPACE IDENTIFIER): versions and the active one.")
   (contracts
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-contracts-table
    :type          hash-table
    :documentation "Action contract entries by (SCOPE WORKSPACE IDENTIFIER): the latest definition.")
   (experience-traces
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-experience-traces-table
    :type          hash-table
    :documentation "Independent experience traces by (WORKSPACE IDENTIFIER).")
   (annealing
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-annealing-table
    :type          hash-table
    :documentation "Annealing review state by workspace.")
   (procedures
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-procedures-table
    :type          hash-table
    :documentation "The hash table contains procedure entries indexed by (WORKSPACE IDENTIFIER).")
   (diagnoses
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-diagnoses-table
    :type          hash-table
    :documentation "Saved diagnosis entries by (SCOPE WORKSPACE IDENTIFIER): the latest definition.")
   (diagnosis-cases
    :initform      (make-hash-table :test #'equal)
    :reader        knowledge-base-diagnosis-cases-table
    :type          hash-table
    :documentation "Each workspace's recent diagnosis cases, newest first."))
  (:documentation "The folded state of the knowledge log, with lookup indexes."))

(defparameter *knowledge-base-table-readers*
  '(knowledge-base-schemas knowledge-base-retired-definition-versions knowledge-base-evidence
    knowledge-base-supports knowledge-base-claims knowledge-base-predicate-index
    knowledge-base-term-index knowledge-base-evidence-index knowledge-base-rules
    knowledge-base-contracts-table knowledge-base-experience-traces-table
    knowledge-base-annealing-table knowledge-base-procedures-table
    knowledge-base-diagnoses-table knowledge-base-diagnosis-cases-table)
  "The readers of all tables of a knowledge base.")


;;;; -- Activation --

(-> knowledge-active-p ((option configuration)) boolean)
(defun knowledge-active-p (configuration)
  "Return true when facts and rules are offered to the model under CONFIGURATION.

Without a configuration, as in standalone tool registries, knowledge is active."
  (or (null configuration) (eq (config :knowledge-mode configuration) ':active)))

(-> knowledge-capture-p (configuration) boolean)
(defun knowledge-capture-p (configuration)
  "Return true when observations are recorded as facts under CONFIGURATION."
  (and (member (config :knowledge-mode configuration) '(:active :passive)) t))


;;;; -- Record Validation --

(-> knowledge--scope-valid-p (t t) boolean)
(defun knowledge--scope-valid-p (scope workspace)
  "Return true when SCOPE and WORKSPACE describe a global or workspace owner."
  (and (typep scope 'knowledge-scope)
       (if (eq scope ':workspace)
           (non-empty-string-p workspace)
           (null workspace))
       t))

(-> knowledge-evidence-source-p (t) boolean)
(defun knowledge-evidence-source-p (source)
  "Return true when SOURCE is a portable evidence source description."
  (and (consp source)
       (plist-schema-p (rest source) :keyword-keys-p nil :allow-duplicate-keys t)
       (let ((properties (rest source)))
         (flet ((optional-text-p (key limit)
                  (let ((value (getf properties key)))
                    (or (null value) (and (stringp value) (<= (length value) limit))))))
           (case (first source)
             (:file
              (and (non-empty-string-p (getf properties :path))
                   (member (getf properties :relative) '(nil t))
                   (optional-text-p :quote *fact-quote-limit*)))
             (:url
              (and (non-empty-string-p (getf properties :url))
                   (<= (length (getf properties :url)) *fact-source-url-limit*)
                   (optional-text-p :quote *fact-quote-limit*)))
             (:user
              (and (fact-source-quote-p (getf properties :quote))
                   (optional-text-p :conversation 200)))
             (:tool
              (and (non-empty-string-p (getf properties :name))
                   (optional-text-p :conversation 200)
                   (optional-text-p :call 200)
                   (shell-log-evidence-references-p (getf properties :shell-logs))))
             (:fact
              (and (non-empty-string-p (getf properties :id))
                   (fact-source-digest-p (getf properties :digest))))
             ((:mission :skill)
              (and (non-empty-string-p (getf properties :id))
                   (optional-text-p :detail 200)))
             (otherwise
              nil))))
       t))

(-> knowledge--evidence-record-p (list) boolean)
(defun knowledge--evidence-record-p (record)
  "Return true when RECORD is a complete evidence record."
  (let ((properties (rest record)))
    (and (non-empty-string-p (getf properties :id))
         (knowledge-evidence-source-p (getf properties :source))
         (or (null (getf properties :workspace))
             (non-empty-string-p (getf properties :workspace)))
         (or (null (getf properties :digest))
             (fact-source-digest-p (getf properties :digest)))
         (typep (getf properties :observed-at) 'timestamp)
         (or (null (getf properties :valid-until))
             (typep (getf properties :valid-until) 'timestamp))
         (or (null (getf properties :excerpt))
             (and (stringp (getf properties :excerpt))
                  (<= (length (getf properties :excerpt)) *knowledge-excerpt-limit*)))
         (non-empty-string-p (getf properties :adapter))
         t)))

(-> knowledge--fact-place-p (list) boolean)
(defun knowledge--fact-place-p (properties)
  "Return true when a fact has one well-formed scope and owner."
  (let ((scope     (getf properties :scope))
        (workspace (getf properties :workspace))
        (owner     (getf properties :owner)))
    (and (typep scope 'fact-scope)
         (if (eq scope ':workspace) (non-empty-string-p workspace) (null workspace))
         (if (eq scope ':personal) (non-empty-string-p owner) (null owner))
         t)))

(-> knowledge--support-record-p (list) boolean)
(defun knowledge--support-record-p (record)
  "Return true when RECORD is a complete claim assertion record."
  (let ((properties (rest record)))
    (and (non-empty-string-p (getf properties :support))
         (non-empty-string-p (getf properties :claim))
         (knowledge--fact-place-p properties)
         (proper-list-p (getf properties :proposition))
         (or (null (getf properties :evidence))
             (non-empty-string-p (getf properties :evidence)))
         (proper-list-p (getf properties :requirements))
         (every #'non-empty-string-p (getf properties :requirements))
         (typep (getf properties :basis) 'knowledge-basis)
         (or (getf properties :evidence)
             (getf properties :requirements)
             (member (getf properties :basis) '(:assumption :model-proposal)))
         (or (null (getf properties :valid-from))
             (typep (getf properties :valid-from) 'timestamp))
         (or (null (getf properties :valid-until))
             (typep (getf properties :valid-until) 'timestamp))
         (typep (getf properties :time) 'timestamp)
         t)))

(-> knowledge--properties-p (t) boolean)
(defun knowledge--properties-p (properties)
  "Return true for a proper property list with unique keyword names."
  (plist-schema-p properties :keyword-keys-p t))

(-> knowledge--record-valid-p (t) boolean)
(defun knowledge--record-valid-p (record)
  "Return true when RECORD is well formed. Unknown kinds are left to the reducer."
  (and (consp record)
       (keywordp (first record))
       (knowledge--properties-p (rest record))
       (case (first record)
         (:fact-updated
          (let ((properties (rest record)))
            (and (non-empty-string-p (getf properties :id))
                 (knowledge--fact-place-p properties)
                 (typep (getf properties :created-at) 'timestamp)
                 (typep (getf properties :updated-at) 'timestamp)
                 (<= (getf properties :created-at) (getf properties :updated-at))
                 (proper-list-p (getf properties :proposition))
                 (every (lambda (key)
                          (or (null (getf properties key))
                              (non-empty-string-p (getf properties key))))
                        '(:title :content :source-conversation))
                 (proper-list-p (getf properties :tags))
                 (every #'non-empty-string-p (getf properties :tags)))))
         (:fact-forgotten
          (and (non-empty-string-p (getf (rest record) :id))
               (typep (getf (rest record) :time) 'timestamp)))
         (:schema-defined
          (let ((properties (rest record)))
            (and (knowledge--scope-valid-p (getf properties :scope)
                                           (getf properties :workspace))
                 (schema-p (getf properties :schema))
                 (typep (getf properties :time) 'timestamp))))
         (:evidence
          (knowledge--evidence-record-p record))
         (:evidence-renewed
          (let ((properties (rest record)))
            (and (non-empty-string-p (getf properties :id))
                 (typep (getf properties :observed-at) 'timestamp)
                 (or (null (getf properties :valid-until))
                     (typep (getf properties :valid-until) 'timestamp)))))
         (:claim-asserted
          (knowledge--support-record-p record))
         (:support-retracted
          (let ((properties (rest record)))
            (and (non-empty-string-p (getf properties :support))
                 (typep (getf properties :time) 'timestamp)
                 (or (null (getf properties :reason))
                     (and (stringp (getf properties :reason))
                          (<= (length (getf properties :reason))
                              *knowledge-reason-limit*))))))
         (:rule-defined
          (let ((properties (rest record)))
            (and (knowledge--scope-valid-p (getf properties :scope)
                                           (getf properties :workspace))
                 (rule-p (getf properties :rule))
                 (eq (getf properties :activation) ':automatic)
                 (typep (getf properties :time) 'timestamp))))
         (:rule-retired
          (let ((properties (rest record)))
            (and (knowledge--scope-valid-p (getf properties :scope)
                                           (getf properties :workspace))
                 (rule-name-p (getf properties :id))
                 (typep (getf properties :time) 'timestamp))))
         (:contract-defined
          (let ((properties (rest record)))
            (and (knowledge--scope-valid-p (getf properties :scope)
                                           (getf properties :workspace))
                 (knowledge-contract-p (getf properties :contract))
                 (typep (getf properties :contract-version) '(integer 1))
                 (typep (getf properties :time) 'timestamp))))
         (:experience-trace-recorded
          (experience-trace-record-valid-p record))
         ((:annealing-turn :annealing-reviewed :annealing-toggled :annealing-rules-reviewed)
          (annealing-record-valid-p record))
         ((:lisp-procedure-defined :lisp-procedure-retired)
          (procedure-record-valid-p record))
         (:diagnosis-defined
          (let ((properties (rest record)))
            (and (knowledge--scope-valid-p (getf properties :scope)
                                           (getf properties :workspace))
                 (knowledge-diagnosis-p (getf properties :diagnosis))
                 (typep (getf properties :time) 'timestamp))))
         ((:schema-retired :contract-retired :diagnosis-retired)
          (let ((properties (rest record)))
            (and (knowledge--scope-valid-p (getf properties :scope) (getf properties :workspace))
                 (funcall (if (eq (first record) ':schema-retired) #'predicate-name-p #'rule-name-p)
                          (getf properties :id))
                 (typep (getf properties :time) 'timestamp))))
         (:diagnosis-recorded
          (let* ((properties (rest record))
                 (case       (getf properties :case)))
            (and (eq (getf properties :scope) ':workspace)
                 (non-empty-string-p (getf properties :workspace))
                 (plist-schema-p case :keyword-keys-p nil :allow-duplicate-keys t)
                 (stringp (getf case :diagnosis))
                 (proper-list-p (getf case :remaining))
                 (proper-list-p (getf case :eliminated))
                 (typep (getf properties :time) 'timestamp))))
         (:transaction
          (let ((records (getf (rest record) :records)))
            (and (proper-list-p records)
                 records
                 (every (lambda (inner)
                          (and (consp inner)
                               (not (eq (first inner) :transaction))
                               (knowledge--record-valid-p inner)))
                        records))))
         (otherwise
          t))
       t))


;;;; -- Folding --

(-> knowledge--index-add (hash-table t string) null)
(defun knowledge--index-add (index key identifier)
  "Add IDENTIFIER under KEY in INDEX once."
  (pushnew identifier (gethash key index) :test #'string=)
  nil)

(-> knowledge--claim-index (knowledge-base list &key (:remove-p boolean)) null)
(defun knowledge--claim-index (base claim &key remove-p)
  "Add or remove CLAIM's symbolic indexes, leaving unformalized prose unindexed."
  (when-let ((proposition (and (or remove-p (null (getf claim :forgotten-at)))
                              (getf claim :proposition))))
    (flet ((update (index key)
             (if remove-p
                 (let ((ids (remove (getf claim :id) (gethash key index) :test #'string=)))
                   (if ids (setf (gethash key index) ids) (remhash key index)))
                 (knowledge--index-add index key (getf claim :id)))))
      (update (knowledge-base-predicate-index base) (proposition-predicate proposition))
      (dolist (term (proposition-arguments proposition))
        (when (stringp term) (update (knowledge-base-term-index base) term)))))
  nil)

(-> knowledge--reduce (pathname knowledge-base list) knowledge-base)
(defun knowledge--reduce (pathname base record)
  "Fold one validated RECORD into fresh BASE. Records of unknown kinds are skipped."
  (flet ((fail (message)
           (error 'knowledge-error
                  :code    ':corrupt
                  :subject (namestring pathname)
                  :message message)))
    (let ((properties (rest record)))
      (case (first record)
        (:fact-updated
         (let* ((identifier (getf properties :id))
                (previous   (knowledge-base-claim base identifier))
                (entry      (copy-list (or previous (list :id identifier :supports nil)))))
           (when previous (knowledge--claim-index base previous :remove-p t))
           (loop for (key value) on properties by (lambda (tail) (rest (rest tail)))
                 do (setf (getf entry key) (copy-tree value)))
           (setf (getf entry :forgotten-at) nil
                 (gethash identifier (knowledge-base-claims base)) entry)
           (knowledge--claim-index base entry)))
        (:fact-forgotten
         (let* ((identifier (getf properties :id))
                (entry      (copy-list (knowledge-base-claim base identifier))))
           (unless entry (fail (format nil "Forgetting names unknown fact ~A." identifier)))
           (knowledge--claim-index base entry :remove-p t)
           (setf (getf entry :forgotten-at) (getf properties :time)
                 (gethash identifier (knowledge-base-claims base)) entry)))
        (:schema-defined
         (let* ((schema  (getf properties :schema))
                (key     (list (getf properties :scope)
                               (getf properties :workspace)
                               (schema-predicate schema)))
                (version (knowledge--schema-version base key)))
           (setf (gethash key (knowledge-base-schemas base)) (list schema (1+ version)))))
        (:evidence
         (setf (gethash (getf properties :id) (knowledge-base-evidence base))
               (copy-list properties)))
        (:evidence-renewed
         (let ((evidence (copy-list (knowledge-base-evidence-record base (getf properties :id)))))
           (unless evidence
             (fail (format nil "A renewal names unknown evidence ~A." (getf properties :id))))
           (setf (getf evidence :observed-at) (getf properties :observed-at)
                 (getf evidence :valid-until) (getf properties :valid-until)
                 (gethash (getf properties :id) (knowledge-base-evidence base)) evidence)))
        (:claim-asserted
         (let* ((claim    (getf properties :claim))
                (support  (getf properties :support))
                (evidence (knowledge-support-evidence-identifiers properties))
                (entry    (knowledge-base-claim base claim)))
           (dolist (identifier evidence)
             (unless (knowledge-base-evidence-record base identifier)
               (fail (format nil "Support ~A cites unknown evidence ~A." support identifier))))
           (setf (gethash support (knowledge-base-supports base)) (copy-tree properties))
           (unless entry
             (setf entry (list :id claim :proposition (copy-tree (getf properties :proposition))
                               :scope (getf properties :scope) :workspace (getf properties :workspace)
                               :owner (getf properties :owner) :supports nil)))
           (let ((copy (copy-list entry)))
             (setf (getf copy :supports) (adjoin support (getf entry :supports) :test #'string=)
                   (gethash claim (knowledge-base-claims base)) copy)
             (knowledge--claim-index base copy))
           (dolist (identifier evidence)
             (knowledge--index-add (knowledge-base-evidence-index base) identifier support))))
        (:support-retracted
         (let* ((identifier (getf properties :support))
                (support    (copy-list (gethash identifier (knowledge-base-supports base)))))
           (unless support
             (fail (format nil "Retraction names unknown support ~A." identifier)))
           (unless (getf support :retracted-at)
             (setf (getf support :retracted-at) (getf properties :time)
                   (getf support :retraction-reason) (getf properties :reason)
                   (gethash identifier (knowledge-base-supports base)) support))))
        (:rule-defined
         (let* ((rule  (getf properties :rule))
                (key   (list (getf properties :scope) (getf properties :workspace)
                             (getf (rest rule) :id)))
                (entry (or (copy-list (gethash key (knowledge-base-rules base)))
                           (list :id        (getf (rest rule) :id)
                                 :scope     (getf properties :scope)
                                 :workspace (getf properties :workspace)
                                 :versions  nil
                                 :active    nil))))
           (setf (getf entry :versions)
                 (append (getf entry :versions)
                         (list (list :version (1+ (length (getf entry :versions)))
                                     :rule    rule
                                     :time    (getf properties :time)
                                     :source-conversation
                                     (getf properties :source-conversation))))
                 (gethash key (knowledge-base-rules base)) entry)
           (setf (getf entry :active) (length (getf entry :versions)))))
        (:rule-retired
         (let* ((key   (list (getf properties :scope) (getf properties :workspace)
                             (getf properties :id)))
                (entry (copy-list (gethash key (knowledge-base-rules base)))))
           (unless entry
             (fail (format nil "~A names unknown rule ~A." (first record)
                           (getf properties :id))))
           (setf (getf entry :active) nil
                 (gethash key (knowledge-base-rules base)) entry)))
        (:contract-defined
         (let* ((contract (getf properties :contract))
                (key      (list (getf properties :scope) (getf properties :workspace)
                                (getf (rest contract) :id)))
                (previous (gethash key (knowledge-base-contracts-table base)))
                ;; Records imported from an older history cannot decrease the version.
                (version  (max (getf properties :contract-version)
                               (getf previous :contract-version 1)
                               (1+ (gethash (cons ':contract-retired key)
                                            (knowledge-base-retired-definition-versions base) 0)))))
           (setf (gethash key (knowledge-base-contracts-table base))
                 (list :contract contract :contract-version version
                       :scope     (getf properties :scope)
                       :workspace (getf properties :workspace)
                       :time      (getf properties :time)))))
        (:experience-trace-recorded
         (experience-record-apply base record))
        ((:annealing-turn :annealing-reviewed :annealing-toggled :annealing-rules-reviewed)
         (annealing-record-apply base record))
        ((:lisp-procedure-defined :lisp-procedure-retired)
         (let ((key (list (getf properties :workspace) (getf properties :id))))
           (when-let ((entry (procedure-entry-reduce
                              (gethash key (knowledge-base-procedures-table base)) record)))
              (setf (gethash key (knowledge-base-procedures-table base)) entry)
              (when (eq (first record) ':lisp-procedure-defined)
                (annealing-procedure-definition-apply base (first key) entry)))))
        (:diagnosis-defined
         (let ((diagnosis (getf properties :diagnosis)))
           (setf (gethash (list (getf properties :scope) (getf properties :workspace)
                                (getf (rest diagnosis) :id))
                          (knowledge-base-diagnoses-table base))
                 (list :diagnosis diagnosis
                       :scope     (getf properties :scope)
                       :workspace (getf properties :workspace)
                       :time      (getf properties :time)))))
        ((:schema-retired :contract-retired :diagnosis-retired)
         (let* ((kind  (first record))
                (key   (list (getf properties :scope) (getf properties :workspace) (getf properties :id)))
                (table (knowledge--retirement-table base kind))
                (entry (gethash key table)))
           (when entry
             (let ((version (case kind
                              (:schema-retired
                               (second entry))
                              (:contract-retired
                               (getf entry :contract-version)))))
               (when version
                 (setf (gethash (cons kind key) (knowledge-base-retired-definition-versions base)) version)))
             (remhash key table))))
        (:diagnosis-recorded
         (let ((cases (cons (append (getf properties :case)
                                    (list :time         (getf properties :time)
                                          :conversation (getf properties :conversation)))
                            (gethash (getf properties :workspace)
                                     (knowledge-base-diagnosis-cases-table base)))))
           (setf (gethash (getf properties :workspace) (knowledge-base-diagnosis-cases-table base))
                 (subseq cases 0 (min (length cases) *knowledge-diagnosis-case-limit*)))))
        (:transaction
         ;; One atomically appended batch; its records are the revisions.
         (dolist (inner (getf properties :records))
           (knowledge--reduce pathname base inner))
         (decf (knowledge-base-revision base)))
        (otherwise
         nil)))
    (unless (member (first record) '(:transaction :experience-trace-recorded :annealing-turn
                                     :annealing-reviewed :annealing-toggled :annealing-rules-reviewed))
      (setf (knowledge-base-graph-token base) (list nil)))
    (incf (knowledge-base-revision base))
    base))

(-> knowledge--copy-base (knowledge-base) knowledge-base)
(defun knowledge--copy-base (base)
  "Return a new base sharing BASE's entries but not its tables.

The reducer replaces entries instead of modifying them, so folding new records
into the copy leaves BASE, which readers may still be using, unchanged."
  (let ((copy (make-instance 'knowledge-base :pathname (knowledge-base-pathname base))))
    (setf (knowledge-base-revision copy)    (knowledge-base-revision base)
          (knowledge-base-graph-token copy) (knowledge-base-graph-token base))
    (dolist (reader *knowledge-base-table-readers*)
      (let ((into (funcall reader copy)))
        (maphash (lambda (key value) (setf (gethash key into) value))
                 (funcall reader base))))
    copy))

(-> knowledge--header () list)
(defun knowledge--header ()
  "Return the header that starts every fact ledger."
  (list :facts :version *knowledge-format-version*))

(-> knowledge--lock-pathname (configuration) pathname)
(defun knowledge--lock-pathname (configuration)
  "Return the advisory lock serializing writers of the common fact ledger."
  (readable-state-lock-pathname (configuration-fact-path configuration) "facts.lock"))

(defvar *annealing-replay-revisions* nil
  "A table of annealing revisions by entry identity, or NIL outside a fold of the log.")

(defvar *annealing-replay-credits* nil
  "The unpublished base and its table of reusable turn credits by workspace during a fold of the log.")

(-> knowledge--ledger-fail (pathname string &key (:repair-position (option (integer 0))) (:code keyword)) nil)
(defun knowledge--ledger-fail (pathname message &key repair-position (code ':corrupt))
  "Signal a ledger error with PATHNAME and MESSAGE, without any record contents."
  (error 'knowledge-ledger-error
         :code            code
         :pathname        pathname
         :subject         (namestring pathname)
         :repair-position repair-position
         :message         (format nil "Knowledge ledger ~A: ~A" pathname message)))

(-> knowledge--fold-from (pathname knowledge-base integer)
    (values knowledge-base integer boolean))
(defun knowledge--fold-from (pathname base position)
  "Fold PATHNAME's complete records after byte POSITION into BASE.

BASE must not be shared yet. Return BASE, the position after the last complete
record, and whether an incomplete final record remains. Position zero starts
with the header."
  (let* ((header-p                     (zerop position))
         (damaged-position             nil)
         (previous-start               nil)
         (repairable-p                 nil)
         (*annealing-replay-revisions* (make-hash-table :test #'eq :weakness ':key))
         (*annealing-replay-credits*   (cons base (make-hash-table :test #'equal))))
    (multiple-value-bind (next incomplete-p)
        (sexp-store:log-map
         (lambda (form start end)
           (declare (ignore end))
           (when damaged-position
             (knowledge--ledger-fail pathname "A malformed record precedes more records. Manual repair is required."))
           (cond
             (header-p
              (unless (sexp-store:record-check form :tag ':facts :versions (list *knowledge-format-version*))
                (knowledge--ledger-fail pathname "The header is not supported. Manual repair is required."))
              (setf header-p nil))
             ((not (knowledge--record-valid-p form))
              (setf damaged-position start
                    repairable-p (and (not (eql start previous-start))
                                      (not (and (consp form) (eq (first form) ':transaction))))))
             (t
              (knowledge--reduce pathname base form)))
           (setf previous-start start))
         pathname :start-position position :with-positions-p t)
      (when damaged-position
        (knowledge--ledger-fail pathname "A complete knowledge record is malformed."
                              :repair-position (and repairable-p (not incomplete-p) damaged-position)))
      (values base next incomplete-p))))

(-> knowledge--read-current (configuration) (values knowledge-base boolean))
(defun knowledge--read-current (configuration)
  "Return the current base of CONFIGURATION and fold only records added since the last read.

The second value is true if the log ends in an incomplete record. Appends keep
the identity of the file, so the fold continues from the cached base. For a new
or replaced log, the fold continues from the saved state. The complete log is
only read if no saved state matches the log."
  (let* ((pathname (configuration-fact-path configuration))
         (name     (namestring pathname)))
    (with-recursive-lock-held (*knowledge-lock*)
      (let ((status (platform-path-status *platform* pathname :follow-links-p t)))
        (if (null status)
            (values (make-instance 'knowledge-base :pathname pathname) nil)
            (destructuring-bind (&optional identity (size 0) (position 0) base incomplete-p (saved 0))
                (gethash name *knowledge-base-cache*)
              (let ((same-p (and base (equal identity (platform-file-status-identity status)))))
                (if (and same-p (= size (platform-file-status-size status)))
                    (values base incomplete-p)
                    (progn
                      (if (and same-p (< size (platform-file-status-size status)))
                          (setf base (knowledge--copy-base base))
                          (progn
                            (multiple-value-setq (base position) (knowledge-state-read configuration))
                            (setf saved position)))
                      (multiple-value-bind (folded next incomplete-p)
                          (knowledge--fold-from pathname
                                                (or base (make-instance 'knowledge-base :pathname pathname))
                                                position)
                        (when (>= (- next saved) *knowledge-state-write-distance*)
                          (knowledge-state-write configuration folded next)
                          (setf saved next))
                        (setf (gethash name *knowledge-base-cache*)
                              (list (platform-file-status-identity status)
                                    (platform-file-status-size status)
                                    next folded incomplete-p saved))
                        (values folded incomplete-p)))))))))))

(-> knowledge--translate-store-errors (function) t)
(defun knowledge--translate-store-errors (function)
  "Call FUNCTION, reporting storage failures as KNOWLEDGE-ERROR."
  (handler-case (funcall function)
    (sexp-store:store-error (cause)
      (if (typep (sexp-store:store-error-cause cause) 'reader-error)
          (knowledge--ledger-fail (sexp-store:store-error-pathname cause)
                                  "The ledger contains unreadable syntax. Manual repair is required.")
          (knowledge--ledger-fail (sexp-store:store-error-pathname cause)
                                  "Storage could not be read or published. Manual inspection is required."
                                  :code ':storage)))
    (file-error (cause)
      (knowledge--ledger-fail (pathname (file-error-pathname cause))
                              "File access failed. Check the ledger and its directory permissions."
                              :code ':storage))))


;;;; -- Reading and Transactions --

(-> knowledge--check-repair-tail (pathname (integer 0)) null)
(defun knowledge--check-repair-tail (pathname position)
  "Require exactly one malformed nontransaction physical form after POSITION."
  (let ((count     0)
        (invalid-p nil))
    (multiple-value-bind (next incomplete-p)
        (sexp-store:log-map
         (lambda (form)
           (incf count)
           (setf invalid-p (and (not (knowledge--record-valid-p form))
                                (not (and (consp form)
                                          (member (first form) '(:transaction :sexp-store-batch)))))))
         pathname :start-position position :physical-forms-p t)
      (declare (ignore next))
      (unless (and (= count 1) invalid-p (not incomplete-p))
        (knowledge--ledger-fail pathname "The damaged tail contains a transaction or additional data. Manual repair is required."))))
  nil)

(-> knowledge--repair-tail (configuration) null)
(defun knowledge--repair-tail (configuration)
  "Revalidate a malformed final record under the writer lock and quarantine its exact octets before repair."
  (let* ((pathname (configuration-fact-path configuration))
         (octets   (read-file-into-byte-vector pathname)))
    (handler-case
        (knowledge--fold-from pathname (make-instance 'knowledge-base :pathname pathname) 0)
      (knowledge-ledger-error (condition)
        (let ((position (knowledge-ledger-error-repair-position condition)))
          (unless position
            (error condition))
          (knowledge--check-repair-tail pathname position)
          (let ((quarantine (pathname (format nil "~A.damaged-~A" pathname (make-identifier)))))
            (sexp-store:snapshot-write-octets quarantine (subseq octets position) :require-absent t)
            (sexp-store:files-publish
             (list (list :pathname pathname :expected octets :octets (subseq octets 0 position))))))))
    (remhash (namestring pathname) *knowledge-base-cache*))
  nil)

(-> knowledge--read-locked-current (configuration) (values knowledge-base boolean))
(defun knowledge--read-locked-current (configuration)
  "Read CONFIGURATION under its writer lock and recover only a single malformed final record."
  (handler-case (knowledge--read-current configuration)
    (knowledge-ledger-error (condition)
      (unless (knowledge-ledger-error-repair-position condition)
        (error condition))
      (knowledge--repair-tail configuration)
      (knowledge--read-current configuration))))

(-> knowledge-base-read (configuration) knowledge-base)
(defun knowledge-base-read (configuration)
  "Return CONFIGURATION's folded knowledge base, reading only what was appended.

The returned base is shared; callers must not modify it."
  (values
   (knowledge--translate-store-errors
    (lambda ()
      (let ((pathname (configuration-fact-path configuration)))
        (destructuring-bind (&optional identity size position base incomplete-p saved)
            (gethash (namestring pathname) *knowledge-base-cache*)
          (declare (ignore position saved))
          (or (when (and base (not incomplete-p))
                (let ((status (platform-path-status *platform* pathname :follow-links-p t)))
                  (when (and status
                             (equal identity (platform-file-status-identity status))
                             (= size (platform-file-status-size status)))
                    base)))
              (handler-case (knowledge--read-current configuration)
                (knowledge-ledger-error (condition)
                  (unless (knowledge-ledger-error-repair-position condition)
                    (error condition))
                  (knowledge-call-with-locked-base configuration #'identity))))))))))

(-> knowledge-call-with-locked-base (configuration function) t)
(defun knowledge-call-with-locked-base (configuration function)
  "Call FUNCTION with the current base while no other thread or process can write facts."
  (knowledge--translate-store-errors
   (lambda ()
     (with-recursive-lock-held (*knowledge-lock*)
       (call-with-file-lock
        (knowledge--lock-pathname configuration)
        (lambda ()
           (funcall function (knowledge--read-locked-current configuration))))))))

(-> knowledge-transact (configuration function) t)
(defun knowledge-transact (configuration update)
  "Apply UPDATE and append validated records atomically, returning its result.

UPDATE plans RECORDS, RESULT, and WRITE-P from the shared base without mutating
it. No cited shell output is deleted between the check of the references and the
append."
  (let ((pathname (configuration-fact-path configuration)))
    (knowledge--translate-store-errors
     (lambda ()
       (with-recursive-lock-held (*knowledge-lock*)
         (call-with-file-lock
          (knowledge--lock-pathname configuration)
          (lambda ()
            (multiple-value-bind (base incomplete-p) (knowledge--read-locked-current configuration)
              (when incomplete-p
                (sexp-store:log-repair-tail pathname)
                (setf base (knowledge--read-current configuration)))
              (multiple-value-bind (records result write-p) (funcall update base)
                (when (and write-p records)
                  (let ((form (if (rest records)
                                  (list :transaction :version *knowledge-format-version*
                                        :records     records)
                                  (first records))))
                    (unless (knowledge--record-valid-p form)
                      (knowledge--fail ':invalid form "A knowledge record is malformed."))
                    (let ((planned (knowledge--reduce pathname (knowledge--copy-base base) form)))
                      (shell-log-validate-evidence-records configuration planned records))
                    (sexp-store:log-append pathname form
                                           :initial-forms (list (knowledge--header))
                                           :repair-tail-p nil)))
                result)))))))))


;;;; -- Lookup --

(defparameter *knowledge-builtin-schemas*
  (list (knowledge-make-schema
         :predicate   "autolith.mission.status"
         :arguments   '((:name "mission" :type :entity) (:name "status" :type :string))
         :key         '("mission")
         :template    "mission {mission} is {status}"
         :description "The latest status of an Autolith mission.")
        (knowledge-make-schema
         :predicate   "autolith.mission.gate"
         :arguments   '((:name "mission" :type :entity) (:name "gate" :type :string)
                        (:name "status" :type :string))
         :key         '("mission" "gate")
         :template    "gate {gate} of mission {mission} {status}"
         :description "The latest result of one mission acceptance gate."))
  "Global predicates Autolith's own observations use, defined by Autolith itself.

Their names start with autolith. so they never collide with a vocabulary a
person or model defines.")

(-> knowledge-base-schema (knowledge-base string &key (:workspace (option string)))
    (values (option list) (option integer)))
(defun knowledge-base-schema (base predicate &key workspace)
  "Return PREDICATE's schema visible from WORKSPACE and its version, or NIL.

A workspace definition shadows a global one, and Autolith's built-in
predicates, version 0, are visible everywhere."
  (if-let ((entry (or (and workspace
                           (gethash (list ':workspace workspace predicate)
                                    (knowledge-base-schemas base)))
                      (gethash (list ':global nil predicate)
                               (knowledge-base-schemas base)))))
      (values (first entry) (second entry))
      (let ((builtin (find predicate *knowledge-builtin-schemas*
                           :key #'schema-predicate :test #'string=)))
        (values builtin (and builtin 0)))))

(-> knowledge-visible-p
    (fact-scope (option string) (option string) &key (:owner (option string))) boolean)
(defun knowledge-visible-p (scope workspace viewer &key owner)
  "Return true when a fact is visible in VIEWER to the current participant."
  (case scope
    (:personal
     (and *fact-owner* (equal owner *fact-owner*) t))
    (:global
     t)
    (:workspace
     (and (equal workspace viewer) t))))

(-> knowledge-base-claim (knowledge-base string) (option list))
(defun knowledge-base-claim (base identifier)
  "Return claim IDENTIFIER's plist, or NIL."
  (values (gethash identifier (knowledge-base-claims base))))

(-> knowledge--checked-claim-identifier
    (knowledge-base list &key (:scope fact-scope) (:workspace (option string)) (:owner (option string)))
    string)
(defun knowledge--checked-claim-identifier (base proposition &key scope workspace owner)
  "Return the generated ID unless BASE already assigns it to a different fact."
  (let* ((identifier (knowledge-claim-identifier proposition :scope scope :workspace workspace :owner owner))
         (existing   (knowledge-base-claim base identifier)))
    (when (and existing
               (not (and (equal (getf existing :proposition) proposition)
                         (eq (getf existing :scope) scope)
                         (equal (getf existing :workspace) workspace)
                         (equal (getf existing :owner) owner))))
      (knowledge--fail ':identifier-collision identifier "Fact identifier ~A names a different fact." identifier))
    identifier))

(-> knowledge-base-support (knowledge-base string) (option list))
(defun knowledge-base-support (base identifier)
  "Return support IDENTIFIER's plist, retracted or not, or NIL."
  (values (gethash identifier (knowledge-base-supports base))))

(-> knowledge-base-evidence-record (knowledge-base string) (option list))
(defun knowledge-base-evidence-record (base identifier)
  "Return evidence IDENTIFIER's plist, or NIL."
  (values (gethash identifier (knowledge-base-evidence base))))

(-> knowledge-base-claims-with-predicate (knowledge-base string) list)
(defun knowledge-base-claims-with-predicate (base predicate)
  "Return the identifiers of claims about PREDICATE."
  (values (gethash predicate (knowledge-base-predicate-index base))))


;;;; -- Writing --

(-> knowledge--workspace (configuration) string)
(defun knowledge--workspace (configuration)
  "Return CONFIGURATION's workspace identity, as facts record it."
  (namestring (config :working-directory configuration)))

(-> knowledge--owner (configuration knowledge-scope) (option string))
(defun knowledge--owner (configuration scope)
  "Return the workspace owning knowledge in SCOPE, or NIL for global knowledge."
  (and (eq scope ':workspace) (knowledge--workspace configuration)))

(-> knowledge--schema-used-p
    (knowledge-base string &key (:scope knowledge-scope) (:workspace (option string))) boolean)
(defun knowledge--schema-used-p (base predicate &key scope workspace)
  "Return whether claims use PREDICATE in SCOPE and WORKSPACE."
  (some (lambda (identifier)
          (let ((claim (knowledge-base-claim base identifier)))
            (and (eq (getf claim :scope) scope)
                 (equal (getf claim :workspace) workspace))))
        (knowledge-base-claims-with-predicate base predicate)))

(-> knowledge--schema-version (knowledge-base list) (integer 0))
(defun knowledge--schema-version (base key)
  "Return the last assigned schema version at KEY, or zero."
  (or (second (gethash key (knowledge-base-schemas base)))
      (gethash (cons ':schema-retired key) (knowledge-base-retired-definition-versions base) 0)))

(-> knowledge--plan-schema-definition
    (knowledge-base list &key (:scope knowledge-scope) (:workspace (option string))
                             (:source-conversation (option string)))
    (values list list integer boolean))
(defun knowledge--plan-schema-definition (base schema &key scope workspace source-conversation)
  "Return definition records, schema, version, and write-p for SCHEMA against BASE."
  (unless (schema-p schema)
    (knowledge--fail ':invalid-schema schema "The schema is malformed."))
  (let ((predicate (schema-predicate schema)))
    (destructuring-bind (&optional existing version)
        (gethash (list scope workspace predicate) (knowledge-base-schemas base))
      (cond
        ((equal existing schema)
         (values nil existing version nil))
        ((and existing
              (not (equal (schema-arguments existing)
                          (schema-arguments schema)))
              (knowledge--schema-used-p base predicate :scope scope :workspace workspace))
         (knowledge--fail ':schema-in-use predicate
                          "Claims already use ~A; keep its arguments, or define a new predicate."
                          predicate))
        (t
         (values (list (list :schema-defined
                             :version *knowledge-format-version*
                             :scope               scope
                             :workspace           workspace
                             :schema              schema
                             :time                (get-universal-time)
                             :source-conversation source-conversation))
                 schema (1+ (knowledge--schema-version base (list scope workspace predicate))) t))))))

(-> knowledge-define-schema
    (configuration list &key (:scope knowledge-scope) (:source-conversation (option string)))
    (values list integer))
(defun knowledge-define-schema (configuration schema &key (scope ':workspace) source-conversation)
  "Define or redefine predicate SCHEMA in SCOPE and return it and its version.

Redefining an unchanged schema writes nothing. A redefinition may change the
key, template, and description; changing arguments while claims use the
predicate is refused, because those claims would no longer fit."
  (let ((workspace (knowledge--owner configuration scope)))
    (values-list
     (knowledge-transact
      configuration
      (lambda (base)
        (multiple-value-bind (records defined version write-p)
            (knowledge--plan-schema-definition base schema :scope scope :workspace workspace
                                                           :source-conversation source-conversation)
          (values records (list defined version) write-p)))))))

(-> knowledge--retirement-table (knowledge-base keyword) hash-table)
(defun knowledge--retirement-table (base kind)
  "Return the active definition table for retirement record KIND."
  (ecase kind
    (:schema-retired
     (knowledge-base-schemas base))
    (:contract-retired
     (knowledge-base-contracts-table base))
    (:diagnosis-retired
     (knowledge-base-diagnoses-table base))))

(-> knowledge--schema-dependency (knowledge-base list) (option string))
(defun knowledge--schema-dependency (base key)
  "Describe a live reference to the exact scoped predicate at KEY, if any."
  (destructuring-bind (scope workspace predicate) key
    (labels ((uses-schema-p (viewer)
               (if (eq scope ':workspace)
                   (equal viewer workspace)
                   (not (and viewer (gethash (list ':workspace viewer predicate)
                                             (knowledge-base-schemas base))))))

             (pattern-uses-p (pattern)
               (equal predicate (first (rule-premise-atom pattern))))

             (contract-uses-p (contract)
               (let ((properties (rest contract)))
                 (or (some #'pattern-uses-p (getf properties :requires))
                     (some #'pattern-uses-p (getf properties :effects))
                     (find predicate (getf properties :observes) :test #'equal
                           :key                                        (lambda (item) (getf item :predicate)))))))
      (or (loop for id in (knowledge-base-claims-with-predicate base predicate)
                for claim = (gethash id (knowledge-base-claims base))
                when (and claim (not (getf claim :forgotten-at))
                          (uses-schema-p (getf claim :workspace))
                          (some (lambda (support-id)
                                  (let ((support (knowledge-base-support base support-id)))
                                    (and support (null (getf support :retracted-at)))))
                                (getf claim :supports)))
                  return (format nil "fact ~A" id))
          (loop for entry being the hash-values of (knowledge-base-rules base)
                for version = (getf entry :active)
                for rule = (and version (getf (knowledge-rule-entry-version entry version) :rule))
                when (and rule (uses-schema-p (getf entry :workspace))
                          (or (equal predicate (rule-conclusion-predicate rule))
                              (member predicate (rule-premise-predicates rule) :test #'equal)))
                  return (format nil "rule ~A" (getf entry :id)))
          (loop for entry being the hash-values of (knowledge-base-contracts-table base)
                for contract = (getf entry :contract)
                when (and (uses-schema-p (getf entry :workspace)) (contract-uses-p contract))
                  return (format nil "contract ~A" (getf (rest contract) :id)))
          (loop for entry being the hash-values of (knowledge-base-diagnoses-table base)
                for diagnosis = (rest (getf entry :diagnosis))
                when (and (uses-schema-p (getf entry :workspace))
                          (some (lambda (hypothesis) (some #'pattern-uses-p (getf hypothesis :predicts)))
                                (getf diagnosis :hypotheses)))
                  return (format nil "diagnosis ~A" (getf diagnosis :id)))))))

(-> knowledge-retire-definition
    (configuration keyword string &key (:scope knowledge-scope) (:source-conversation (option string)))
    string)
(defun knowledge-retire-definition (configuration kind id &key (scope ':workspace) source-conversation)
  "Retire the definition ID of KIND in SCOPE and return ID."
  (let* ((workspace (knowledge--owner configuration scope))
         (key       (list scope workspace id)))
    (knowledge-transact
     configuration
     (lambda (base)
       (unless (gethash key (knowledge--retirement-table base kind))
         (knowledge--fail ':unknown-definition id "No ~(~A~) definition named ~A exists for ~(~A~)."
                          scope id kind))
       (when (eq kind ':schema-retired)
         (when-let ((dependency (knowledge--schema-dependency base key)))
           (knowledge--fail ':schema-in-use id "Cannot retire predicate ~A: ~A uses it." id dependency)))
       (values (list (list kind :version *knowledge-format-version* :scope scope :workspace workspace
                               :id id :time (get-universal-time) :source-conversation source-conversation))
               id t)))))

(-> knowledge-make-evidence
    (&key (:source list) (:workspace (option string)) (:digest (option string))
          (:observed-at timestamp) (:valid-until (option timestamp))
          (:excerpt (option string)) (:adapter string))
    list)
(defun knowledge-make-evidence
    (&key source workspace digest observed-at valid-until excerpt adapter)
  "Return a validated evidence record for one observation.

The identifier depends on the source, digest, adapter, and workspace, so the
same observation recorded twice is one piece of evidence."
  (when (and (eq (first source) :tool)
             (not (get-properties (rest source) '(:shell-logs))))
    (setf source (append source (list :shell-logs nil))))
  (let ((record (list :evidence
                      :version *knowledge-format-version*
                      :id          (knowledge-digest-identifier
                                    #\e (list source digest adapter workspace))
                      :source      source
                      :workspace   workspace
                      :digest      digest
                      :observed-at observed-at
                      :valid-until valid-until
                      :excerpt     (and excerpt
                                        (subseq excerpt 0 (min (length excerpt)
                                                               *knowledge-excerpt-limit*)))
                      :adapter     adapter)))
    (unless (knowledge--evidence-record-p record)
      (knowledge--fail ':invalid-evidence source "The evidence description is malformed."))
    record))

(-> knowledge--observation-records (knowledge-base (option list)) list)
(defun knowledge--observation-records (base evidence)
  "Return records to retain EVIDENCE or renew a newer observation of its identity."
  (when evidence
    (let* ((properties (rest evidence))
           (identifier (getf properties :id))
           (recorded   (knowledge-base-evidence-record base identifier)))
      (cond
        ((null recorded)
         (list evidence))
        ((> (getf properties :observed-at) (getf recorded :observed-at))
         (list (list :evidence-renewed
                     :id identifier
                     :observed-at (getf properties :observed-at)
                     :valid-until (getf properties :valid-until))))))))

(-> knowledge-assert
    (configuration list
     &key (:scope knowledge-scope) (:evidence (option list)) (:basis knowledge-basis)
          (:valid-from (option timestamp)) (:valid-until (option timestamp))
          (:source-conversation (option string)))
    (values string string))
(defun knowledge-assert
    (configuration proposition
     &key (scope ':workspace) evidence basis valid-from valid-until source-conversation)
  "Support PROPOSITION through the common fact transaction and return its fact and support IDs."
  (unless (typep basis 'knowledge-basis)
    (knowledge--fail ':invalid-claim basis "A support needs an explicit evidence basis."))
  (let* ((fact        (fact-remember configuration :proposition proposition :scope scope
                                                  :evidence (and evidence (list evidence)) :basis basis
                                                  :valid-from valid-from :valid-until valid-until
                                                  :source-conversation source-conversation))
         (evidence-id (and evidence (getf (rest evidence) :id)))
         (support     (find-if (lambda (item)
                                 (and (null (getf item :retracted-at))
                                      (equal evidence-id (getf item :evidence))
                                      (eq basis (getf item :basis))
                                      (eql valid-from (getf item :valid-from))
                                      (eql valid-until (getf item :valid-until))))
                               (fact-supports fact))))
    (values (node-identifier fact) (getf support :support))))

(-> knowledge--source-identity (list) list)
(defun knowledge--source-identity (source)
  "Return SOURCE's stable producer identity, independent of observation details.

Files use their path and relative-path flag; URLs use their address. Tools use
their name, not the conversation or call that recorded an observation. User
statements use their conversation when known, or their quotation otherwise.
Fact, mission, and skill sources use their object ID. Quotations, digests,
and adapter details do not distinguish revisions of an identified source."
  (let ((properties (rest source)))
    (case (first source)
      (:file
       (list ':file (getf properties :path) (getf properties :relative)))
      (:url
       (list ':url (getf properties :url)))
      (:tool
       (list ':tool (getf properties :name)))
      (:user
       (if (getf properties :conversation)
           (list ':user ':conversation (getf properties :conversation))
           (list ':user ':quote (getf properties :quote))))
      ((:fact :mission :skill)
       (list (first source) (getf properties :id)))
      (otherwise
       (knowledge--fail ':invalid-evidence source "The evidence source is malformed.")))))

(-> knowledge-replace-observation
    (configuration list list &key (:scope knowledge-scope) (:source-conversation (option string)))
    string)
(defun knowledge-replace-observation (configuration proposition evidence
                                      &key (scope ':workspace) source-conversation)
  "Record that EVIDENCE observed PROPOSITION, replacing that source's earlier report.

Supports of claims with the same schema key whose evidence came from the same
source are retracted in the same transaction, so an adapter reporting a
mission's new status does not leave its old status standing. Return the claim."
  (let* ((workspace       (knowledge--owner configuration scope))
         (source-identity (knowledge--source-identity (getf (rest evidence) :source))))
    (knowledge-transact
     configuration
     (lambda (base)
       (let* ((claim               (knowledge--checked-claim-identifier base proposition :scope scope :workspace workspace))
              (schema              (or (knowledge-base-schema base (proposition-predicate proposition)
                                                              :workspace (knowledge--workspace configuration))
                                       (knowledge--fail ':unknown-predicate
                                                        (proposition-predicate proposition)
                                                        "Predicate ~A is not defined."
                                                        (proposition-predicate proposition))))
              (key                 (proposition-key proposition schema))
              (time                (get-universal-time))
              (superseded
                (loop for other in (knowledge-base-claims-with-predicate
                                    base (proposition-predicate proposition))
                      for entry = (knowledge-base-claim base other)
                      when (and (string/= other claim)
                                (eq (getf entry :scope) scope)
                                (equal (getf entry :workspace) workspace)
                                key
                                (equal (proposition-key (getf entry :proposition) schema)
                                       key))
                        append (loop for support-identifier in (getf entry :supports)
                                     for support = (knowledge-base-support base support-identifier)
                                     for cited = (and (getf support :evidence)
                                                      (knowledge-base-evidence-record
                                                       base (getf support :evidence)))
                                     when (and (null (getf support :retracted-at))
                                               cited
                                               (equal (knowledge--source-identity
                                                       (getf cited :source))
                                                      source-identity))
                                       collect support-identifier)))
              (active-p
                (some (lambda (support-identifier)
                        (let ((support (knowledge-base-support base support-identifier)))
                          (and (null (getf support :retracted-at))
                               (eq (getf support :basis) ':observation)
                               (null (getf support :valid-from))
                               (null (getf support :valid-until))
                               (equal (getf support :evidence) (getf (rest evidence) :id)))))
                      (getf (knowledge-base-claim base claim) :supports)))
              (observation-records (knowledge--observation-records base evidence)))
         (unless (proposition-valid-p proposition schema)
           (knowledge--fail ':invalid-claim (proposition-predicate proposition)
                            "The observation does not fit the schema of ~A."
                            (proposition-predicate proposition)))
         (values
          (append
           (mapcar (lambda (support)
                     (list :support-retracted
                           :version *knowledge-format-version*
                           :support             support
                           :reason              "superseded by a newer observation from the same source"
                           :time                time
                           :source-conversation source-conversation))
                   superseded)
           observation-records
           (unless active-p
             (list (list :claim-asserted
                         :version *knowledge-format-version*
                         :support             (make-identifier)
                         :claim               claim
                         :scope               scope
                         :workspace           workspace
                         :proposition         proposition
                         :evidence            (getf (rest evidence) :id)
                         :basis               ':observation
                         :valid-from          nil
                         :valid-until         nil
                         :time                time
                         :source-conversation source-conversation))))
          claim
          (or superseded observation-records (not active-p))))))))
