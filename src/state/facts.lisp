(in-package #:autolith)

;;;; -- Persistent Facts --

(defparameter *knowledge-format-version* 1
  "The readable knowledge log format version.")

(defparameter *knowledge-reason-limit* 400
  "The maximum characters of a retraction reason.")

(defparameter *fact-title-limit* 200
  "The maximum characters in one fact title.")

(defparameter *fact-tag-count-limit* 16
  "The maximum tags attached to one fact.")

(defparameter *fact-tag-limit* 80
  "The maximum characters in one fact tag.")

(defparameter *fact-search-term-limit* 24
  "The maximum distinct terms considered by one fact query.")

(defparameter *fact-search-term-punctuation* ".,;:!?\"'`()[]{}<>"
  "Characters stripped from both ends of a fact search term.

Ordinary prose wraps words in punctuation, as in \"how do I deploy?\", while
names such as release-prod or config.toml keep their inner punctuation.")

(defparameter *fact-short-identifier-length* 8
  "The identifier prefix shown to people for one fact.")

(defparameter *fact-owner* nil
  "The durable participant whose personal facts are visible in this operation.")

(defclass fact-match ()
  ((fact
    :initarg       :fact
    :reader        fact-match-fact
    :type          fact
    :documentation "The persistent fact selected by one relevance query.")
   (score
    :initarg       :score
    :reader        fact-match-score
    :type          (integer 1)
    :documentation "The deterministic weighted lexical relevance score.")
   (terms
    :initarg       :terms
    :reader        fact-match-terms
    :type          list
    :documentation "The normalized query terms found in this fact."))
  (:documentation "One ranked persistent-fact search result."))


;;;; -- Validation and Records --

(-> fact--validate-text (t string integer) string)
(defun fact--validate-text (value field limit)
  "Return non-empty string VALUE after validating FIELD and LIMIT."
  (unless (non-empty-string-p value)
    (error 'fact-error
           :message    (format nil "Fact ~A must be a non-empty string." field)
           :pathname   #P"facts.sexp"
           :identifier nil))
  (when (> (length value) limit)
    (error 'fact-error
           :message    (format nil "Fact ~A exceeds the ~:D-character limit."
                               field
                               limit)
           :pathname   #P"facts.sexp"
           :identifier nil))
  value)

(-> fact--validate-tags (t) list)
(defun fact--validate-tags (tags)
  "Return validated, case-insensitively unique fact TAGS."
  (unless (proper-list-p tags)
    (error 'fact-error
           :message    "Fact tags must be a proper, non-circular list of strings."
           :pathname   #P"facts.sexp"
           :identifier nil))
  (when (> (length tags) *fact-tag-count-limit*)
    (error 'fact-error
           :message    (format nil "A fact may have at most ~:D tags."
                               *fact-tag-count-limit*)
           :pathname   #P"facts.sexp"
           :identifier nil))
  (dolist (tag tags)
    (fact--validate-text tag "tag" *fact-tag-limit*))
  (remove-duplicates (copy-list tags) :test #'string-equal :from-end t))

(-> fact--record (fact) list)
(defun fact--record (fact)
  "Return the complete portable value of FACT for snapshots and guarded writes."
  (list :fact                :id (node-identifier fact)
        :created-at (fact-created-at fact) :updated-at (fact-updated-at fact)
        :scope (fact-scope fact) :workspace (fact-workspace fact) :owner (fact-owner fact)
        :title (fact-title fact) :content (fact-content fact) :tags (copy-list (fact-tags fact))
        :proposition         (copy-tree (node-proposition fact))
        :source-conversation (fact-source-conversation fact)
        :sources (copy-tree (fact-sources fact)) :premises (copy-tree (fact-premises fact))
        :supports            (copy-tree (fact-supports fact))))

(-> fact--record->fact (list) fact)
(defun fact--record->fact (record)
  "Decode the complete portable fact RECORD used by snapshots and guarded writes."
  (unless (and (eq (first record) ':fact)
               (plist-schema-p (rest record))
               (non-empty-string-p (getf (rest record) :id))
               (typep (getf (rest record) :scope) 'fact-scope))
    (knowledge--fail ':invalid-fact record "The fact snapshot is malformed."))
  (let ((properties (rest record)))
    (apply #'make-instance 'fact
           :identifier (getf properties :id)
           (loop for key in '(:created-at :updated-at :scope :workspace :owner :title
                              :content :tags :proposition :source-conversation
                              :sources :premises :supports)
                 append (list key (copy-tree (getf properties key)))))))


;;;; -- Selection and Mutation --

(-> fact--accessible-p (fact) boolean)
(defun fact--accessible-p (fact)
  "Return true for shared facts and this operation's own personal facts."
  (or (not (eq (fact-scope fact) ':personal))
      (and *fact-owner* (equal (fact-owner fact) *fact-owner*) t)))

(-> fact--visible-p (fact configuration fact-visibility) boolean)
(defun fact--visible-p (fact configuration visibility)
  "Return true when FACT belongs to this owner and CONFIGURATION under VISIBILITY."
  (and (fact--accessible-p fact)
       (let ((current-workspace (namestring (config :working-directory configuration))))
         (case visibility
           (:all
            t)
           (:personal
            (eq (fact-scope fact) ':personal))
           (:global
            (eq (fact-scope fact) ':global))
           (:workspace
            (and (eq (fact-scope fact) ':workspace)
                 (string= (fact-workspace fact) current-workspace)))
           (:relevant
            (or (member (fact-scope fact) '(:personal :global))
                (and (eq (fact-scope fact) ':workspace)
                     (string= (fact-workspace fact) current-workspace))))))
       t))

(-> fact-list (configuration &key (:visibility fact-visibility) (:base (option knowledge-base))) list)
(defun fact-list (configuration &key (visibility ':relevant) base)
  "Return accessible stored facts from one folded snapshot, newest first."
  (let ((snapshot (or base (knowledge-base-read configuration))))
    (sort (loop for claim being the hash-values of (knowledge-base-claims snapshot)
                for fact = (and (null (getf claim :forgotten-at))
                                (fact--snapshot snapshot claim))
                when (and fact (fact--visible-p fact configuration visibility)) collect fact)
          (lambda (left right)
            (or (> (fact-updated-at left) (fact-updated-at right))
                (and (= (fact-updated-at left) (fact-updated-at right))
                     (string< (node-identifier left) (node-identifier right))))))))

(-> fact-find (configuration string &key (:base (option knowledge-base))) (option fact))
(defun fact-find (configuration identifier &key base)
  "Return accessible stored fact IDENTIFIER from BASE, matching its exact case."
  (let* ((snapshot (or base (knowledge-base-read configuration)))
         (claim    (knowledge-base-claim snapshot identifier))
         (fact     (and claim (null (getf claim :forgotten-at))
                        (fact--snapshot snapshot claim))))
    (and fact (fact--accessible-p fact) fact)))

(-> fact--premise-visible-p (fact fact-scope (option string)) boolean)
(defun fact--premise-visible-p (premise scope workspace)
  "Return true when PREMISE is accessible throughout the target fact's reach."
  (and (fact--accessible-p premise)
       (or (eq (fact-scope premise) ':global)
           (and (eq scope ':personal)
                (eq (fact-scope premise) ':personal))
           (and (eq scope ':workspace)
                (eq (fact-scope premise) ':workspace)
                (equal (fact-workspace premise) workspace)))
       t))

(-> fact--reaches-p (list string string) boolean)
(defun fact--reaches-p (active start target)
  "Return true when fact START depends on TARGET through ACTIVE premises."
  (let ((visited (make-hash-table :test #'equal)))
    (labels ((visit (identifier)
               (cond
                 ((string= identifier target)
                  t)
                 ((gethash identifier visited)
                  nil)
                 (t
                  (setf (gethash identifier visited) t)
                  (let ((fact (find identifier active
                                      :test #'string=
                                      :key  #'node-identifier)))
                    (and fact
                         (some (lambda (premise)
                                 (visit (getf premise :id)))
                               (fact-premises fact))
                         t))))))
      (visit start))))

(-> fact-revision-digest (fact) string)
(defun fact-revision-digest (fact)
  "Return a digest of the prose and proposition in the current revision of FACT."
  (if (node-proposition fact)
      (fact-source-text-digest
       (with-standard-io-syntax
         (prin1-to-string (list (fact-title fact) (fact-content fact) (node-proposition fact)))))
      (fact-content-digest (fact-title fact) (fact-content fact))))

(-> fact--resolve-premises
    (configuration list &key (:identifier (option string)) (:premises list)
                             (:scope fact-scope) (:workspace (option string))
                             (:base (option knowledge-base))) list)
(defun fact--resolve-premises (configuration active &key identifier premises scope workspace base)
  "Record the current revision of each accessible premise, rejecting dependency cycles."
  (unless (and (proper-list-p premises) (every #'non-empty-string-p premises)
               (<= (length premises) *fact-premise-count-limit*))
    (knowledge--fail ':invalid-fact identifier "Premises must be a bounded list of fact identifiers."))
  (let ((view nil))
    (loop for id in (remove-duplicates premises :test #'string= :from-end t)
          for premise = (or (find id active :key #'node-identifier :test #'string=)
                            (view-node
                             (or view (setf view (knowledge-evaluate
                                                  (or base (knowledge-base-read configuration))
                                                  :workspace (knowledge--workspace configuration)
                                                  :check     (evidence-check-create))))
                             id))
          do (unless premise
               (knowledge--fail ':unknown-fact id "Premise ~A does not exist." id))
             (unless (fact--premise-visible-p premise scope workspace)
               (knowledge--fail ':invalid-scope id "Premise ~A is not accessible throughout the target scope." id))
             (when (and identifier (fact--reaches-p active id identifier))
               (knowledge--fail ':invalid-fact id "Premise ~A would create a dependency cycle." id))
          collect (list :id id :digest (fact-revision-digest premise)
                              :text (or (fact-title premise) (fact-content premise))))))

(-> fact--keep-premises
    (configuration list list &key (:scope fact-scope) (:workspace (option string))) list)
(defun fact--keep-premises (configuration active premises &key scope workspace)
  "Retain PREMISES and their digests after checking the scope of accessible targets."
  (declare (ignore configuration))
  (dolist (premise premises)
    (let ((fact (find (getf premise :id) active :key #'node-identifier :test #'string=)))
      (when (and fact (not (fact--premise-visible-p fact scope workspace)))
        (knowledge--fail ':invalid-scope (getf premise :id)
                         "A premise is not accessible throughout the target scope."))))
  (copy-tree premises))

(-> fact--place-sources
    (configuration list &key (:from (option string)) (:to (option string)))
    list)
(defun fact--place-sources (configuration sources &key from to)
  "Return SOURCES with file paths recorded for a fact in workspace TO.

Relative paths are resolved from workspace FROM. A file inside TO becomes
relative to it; every other file path becomes absolute."
  (unless (fact-sources-valid-p sources ':workspace)
    (error 'fact-error
           :message    "Fact sources are invalid."
           :pathname   (configuration-fact-path configuration)
           :identifier nil))
  (mapcar
   (lambda (source)
     (if (eq (first source) :file)
         (let* ((pathname (fact-source-file-pathname source from))
                (relative (and to
                               (uiop:subpathp pathname
                                              (uiop:ensure-directory-pathname to))))
                (placed   (copy-list source)))
           (setf (getf (rest placed) :path)
                 (if relative
                     (uiop:unix-namestring relative)
                     (uiop:native-namestring pathname))
                 (getf (rest placed) :relative)
                 (and relative t))
           placed)
         (copy-tree source)))
   sources))

(-> fact--short-identifier-normalize (string) (option string))
(defun fact--short-identifier-normalize (identifier)
  "Return canonical IDSMALL spelling for IDENTIFIER, or NIL when malformed."
  (handler-case
      (identifier-normalize identifier)
    (identifier-error ()
      nil)))

(-> fact-short-identifier (fact) string)
(defun fact-short-identifier (fact)
  "Return a native display identifier, or the exact non-native fact identity."
  (let* ((identifier (node-identifier fact))
         (native     (fact--short-identifier-normalize identifier)))
    (if native (identifier-display native) identifier)))

(-> fact-resolve (configuration string) (values (option fact) keyword list))
(defun fact-resolve (configuration identifier)
  "Resolve an exact case-sensitive identity before considering unambiguous prefixes."
  (let* ((text    (string-trim '(#\Space #\Tab) identifier))
         (facts   (and (non-empty-string-p text) (fact-current configuration)))
         (exact   (find text facts :key #'node-identifier :test #'string=))
         (matches (and (null exact)
                       (remove-if-not (lambda (fact)
                                        (or (uiop:string-prefix-p text (node-identifier fact))
                                            (string= text (fact-short-identifier fact))))
                                      facts))))
    (cond
      (exact
       (values exact ':found nil))
      ((rest matches)
       (values nil ':ambiguous matches))
      (matches
       (values (first matches) ':found nil))
      (t
       (values nil ':missing nil)))))

(-> fact--disambiguation-reference (fact list) string)
(defun fact--disambiguation-reference (fact matches)
  "Return a short stable reference distinguishing FACT from MATCHES."
  (let ((identifier (node-identifier fact)))
    (or (loop for length from (min 8 (length identifier)) to (length identifier)
              for prefix = (subseq identifier 0 length)
              when (= 1 (count-if
                         (lambda (match)
                           (uiop:string-prefix-p prefix (node-identifier match)))
                         matches))
                return prefix)
        identifier)))

(-> fact--generate-identifier (configuration list) string)
(defun fact--generate-identifier (configuration active)
  "Allocate a native fact identity within the common log namespace."
  (identifier-generate
   :namespace            (namestring (configuration-fact-path configuration))
   :reserved-identifiers (remove nil (mapcar (lambda (fact)
                                               (fact--short-identifier-normalize (node-identifier fact)))
                                             active))))

(-> fact-remember
    (configuration &key (:identifier (option string)) (:title (option string))
                        (:content (option string)) (:scope (option fact-scope)) (:tags list)
                        (:source-conversation (option string)) (:sources list) (:premises list)
                        (:proposition (option list)) (:evidence list) (:basis t)
                        (:valid-from (option timestamp)) (:valid-until (option timestamp))
                        (:guard (option function)) (:contract (option list)))
    fact)
(defun fact-remember
    (configuration &key identifier (title nil title-p) (content nil content-p) scope
                        (tags nil tags-p) source-conversation
                        (sources nil sources-p) (premises nil premises-p)
                        (proposition nil proposition-p) (evidence nil evidence-p) basis
                        (valid-from nil valid-from-p) (valid-until nil valid-until-p) guard contract)
  "Remember or replace one fact atomically, retaining omitted provenance snapshots."
  (knowledge-transact
   configuration
   (lambda (base)
     (when guard (funcall guard base))
     (let* ((active               (fact-list configuration :visibility ':all :base base))
            (existing             (and identifier (fact-find configuration identifier :base base)))
            (selected-scope       (or scope (and existing (fact-scope existing)) ':workspace))
            (workspace            (and (eq selected-scope ':workspace)
                                       (if (and existing (null scope)) (fact-workspace existing)
                                           (knowledge--workspace configuration))))
            (owner                (and (eq selected-scope ':personal) *fact-owner*))
            (selected-proposition (if proposition-p proposition (and existing (node-proposition existing))))
            (same                 (and (null identifier) selected-proposition
                                       (fact--matching-claim base selected-proposition
                                                             :scope selected-scope :workspace workspace :owner owner))))
       (when (and identifier (null existing))
         (knowledge--fail ':unknown-fact identifier "No accessible fact ~A exists." identifier))
       (when (or (not (typep selected-scope 'fact-scope))
                 (and (eq selected-scope ':personal) (null owner))
                 (and existing (not (eq (eq (fact-scope existing) ':personal)
                                       (eq selected-scope ':personal)))))
         (knowledge--fail ':invalid-scope identifier "Personal ownership cannot be introduced or removed by replacement."))
       (when same
        (setf existing (fact--snapshot base same)))
      (when (and identifier selected-proposition)
        (let ((duplicate (fact--matching-claim base selected-proposition :scope selected-scope
                                                                        :workspace workspace :owner owner)))
          (when (and duplicate (not (string= identifier (getf duplicate :id))))
            (knowledge--fail ':duplicate-fact (getf duplicate :id)
                             "This proposition already belongs to fact ~A." (getf duplicate :id)))))
      (when contract
        (unless (member contract (knowledge-base-contracts base (getf (rest contract) :tool)
                                                           :workspace (knowledge--workspace configuration))
                        :test #'equal)
          (knowledge--fail ':invalid-contract (getf (rest contract) :id)
                           "The contract mapping is no longer admitted.")))
      (when selected-proposition
        (let ((schema (knowledge-base-schema base (proposition-predicate selected-proposition)
                                              :workspace (and (not (eq selected-scope ':global))
                                                              (knowledge--workspace configuration)))))
          (unless schema
            (knowledge--fail ':unknown-predicate selected-proposition "Define a predicate before formalizing a fact."))
          (unless (proposition-valid-p selected-proposition schema)
            (knowledge--fail ':invalid-claim selected-proposition "The proposition does not match its predicate."))))
      (let* ((now               (knowledge-now))
             (selected-title    (if title-p title (and existing (fact-title existing))))
             (selected-content  (if content-p content (and existing (fact-content existing))))
             (placed            (when sources-p
                                  (fact--place-sources configuration sources
                                                       :from (knowledge--workspace configuration) :to workspace)))
             (premise-records   (if premises-p
                                    (fact--resolve-premises configuration active :identifier identifier
                                                             :premises premises :scope selected-scope :workspace workspace :base base)
                                    (fact--keep-premises configuration active (and existing (fact-premises existing))
                                                         :scope selected-scope :workspace workspace)))
             (requirements      (mapcar (lambda (premise)
                                          (fact--premise-evidence premise :time now))
                                        premise-records))
             (fact              (make-instance 'fact
                                               :identifier (or identifier (getf same :id)
                                                               (and selected-proposition
                                                                      (knowledge--checked-claim-identifier
                                                                       base selected-proposition :scope selected-scope
                                                                       :workspace workspace :owner owner))
                                                               (fact--generate-identifier configuration active))
                                               :scope selected-scope :workspace workspace :owner owner
                                               :proposition selected-proposition :title selected-title :content selected-content
                                               :tags       (fact--validate-tags (if tags-p tags (and existing (fact-tags existing))))
                                               :created-at (if existing (fact-created-at existing) now)
                                               :updated-at now :source-conversation source-conversation))
             (previous-supports (and existing
                                     (remove-if (lambda (support) (getf support :retracted-at))
                                                (fact-supports existing))))
             (replace-supports  (and identifier existing
                                     (or proposition-p sources-p premises-p evidence-p basis
                                         valid-from-p valid-until-p scope)))
             (observations      (cond
                                  (evidence-p
                                   evidence)
                                  (sources-p
                                   (mapcar (lambda (source)
                                             (fact--source-evidence source :workspace workspace))
                                           placed))
                                  (t
                                   (loop for support in previous-supports
                                         for id = (getf support :evidence)
                                         collect (and id
                                                      (fact--place-observation
                                                       (cons ':evidence (copy-tree (knowledge-base-evidence-record base id)))
                                                       workspace))))))
             (metadata          (fact--metadata-record fact))
             (records           (unless (and existing
                                             (let ((previous (fact--metadata-record existing)))
                                               (loop for key in '(:id :created-at :scope :workspace :owner :title :content :tags
                                                                  :proposition :source-conversation)
                                                     always (equal (getf (rest metadata) key) (getf (rest previous) key)))))
                                  (list metadata))))
       (unless (or selected-proposition selected-content)
         (knowledge--fail ':invalid-fact identifier "A fact needs prose or a formal proposition."))
       (when selected-title (fact--validate-text selected-title "title" *fact-title-limit*))
       (when selected-content (fact--validate-text selected-content "content" *fact-content-limit*))
       (when replace-supports
         (setf records (append records
                               (loop for support in (fact-supports existing)
                                     unless (getf support :retracted-at)
                                       collect (list :support-retracted   :support (getf support :support)
                                                     :time now :reason "Fact replaced"
                                                     :source-conversation source-conversation)))))
       (let ((snapshot (knowledge--copy-base base)))
         (dolist (record records)
           (knowledge--reduce (configuration-fact-path configuration) snapshot record))
         (when (or (null identifier) (null existing) replace-supports)
           (loop for observation in (or observations (list nil))
                 for position from 0
                   for previous = (unless (or evidence-p sources-p)
                                    (nth position previous-supports))
                   for selected-basis = (or (if (listp basis) (nth position basis) basis)
                                            (getf previous :basis)
                                            (and observation
                                                 (case (first (getf (rest observation) :source))
                                                   (:user
                                                    ':user-assertion)
                                                   (otherwise
                                                    ':observation)))
                                            (and requirements ':observation) ':model-proposal)
                   for from = (if valid-from-p valid-from (getf previous :valid-from))
                   for until = (if valid-until-p valid-until (getf previous :valid-until))
                   do (unless (typep selected-basis 'knowledge-basis)
                        (knowledge--fail ':invalid-claim selected-basis "Invalid evidence basis."))
                      (when (and from until (> from until))
                        (knowledge--fail ':invalid-claim identifier "A validity interval cannot end before it starts."))
                      (when (and (null observation) (null requirements)
                                 (not (member selected-basis '(:assumption :model-proposal))))
                        (knowledge--fail ':invalid-claim selected-basis "An observation or user assertion needs evidence."))
                      (let ((planned (fact--plan-support snapshot fact :evidence observation :requirements requirements
                                                                     :basis selected-basis :valid-from from :valid-until until)))
                       (dolist (record planned)
                         (knowledge--reduce (configuration-fact-path configuration) snapshot record))
                       (setf records (append records planned)))))
         (when (and records (not (member metadata records :test #'eq)))
           (push metadata records)
           (knowledge--reduce (configuration-fact-path configuration) snapshot metadata))
         (values records (fact--snapshot snapshot (knowledge-base-claim snapshot (node-identifier fact))) t)))))))

(-> fact-forget
    (configuration string &key (:support (option string)) (:reason (option string))
                               (:source-conversation (option string)) (:guard (option function))) fact)
(defun fact-forget (configuration identifier &key support reason source-conversation guard)
  "Retract SUPPORT or forget the complete stored fact in one guarded transaction."
  (knowledge-transact
   configuration
   (lambda (base)
     (when guard (funcall guard base))
     (let* ((fact    (or (fact-find configuration identifier :base base)
                         (knowledge--fail ':unknown-fact identifier "No accessible stored fact ~A exists." identifier)))
            (targets (remove-if (lambda (item) (getf item :retracted-at))
                                (if support
                                    (list (or (find support (fact-supports fact) :key (lambda (item) (getf item :support))
                                                                                :test #'string=)
                                              (knowledge--fail ':unknown-support support "The support does not belong to this fact.")))
                                    (fact-supports fact))))
            (now     (knowledge-now)))
       (values (append (loop for item in targets
                             collect (list :support-retracted   :support (getf item :support)
                                           :time now :reason (and reason (subseq reason 0 (min (length reason) *knowledge-reason-limit*)))
                                           :source-conversation source-conversation))
                       (unless support
                         (list (list :fact-forgotten :id identifier :time now :source-conversation source-conversation))))
               fact t)))))

(-> fact--search-terms (string) list)
(defun fact--search-terms (query)
  "Return bounded, distinct lowercase whitespace-delimited terms from QUERY.

Punctuation surrounding a term is ignored."
  (unless (non-empty-string-p query)
    (error 'fact-error
           :message    "A fact search query must be non-empty."
           :pathname   #P"facts.sexp"
           :identifier nil))
  (let ((terms
          (remove-duplicates
           (mapcar (lambda (term)
                     (string-downcase
                      (string-trim *fact-search-term-punctuation* term)))
                   (remove-if-not
                    (lambda (term)
                      (non-empty-string-p
                       (string-trim *fact-search-term-punctuation* term)))
                    (serapeum:tokens query)))
           :test     #'string=
           :from-end t)))
    (subseq terms 0 (min *fact-search-term-limit* (length terms)))))

(-> fact--content-matches-p (string fact) boolean)
(defun fact--content-matches-p (term fact)
  "Return true when TERM appears in FACT's prose or rendered proposition."
  (and (or (search term (fact-text fact) :test #'char-equal)
           (and (node-proposition fact)
                (or (search term (proposition-display (node-proposition fact) (node-schema fact))
                            :test #'char-equal)
                    (search term (pattern-display (node-proposition fact)) :test #'char-equal))))
       t))

(-> fact--term-score (string fact) integer)
(defun fact--term-score (term fact)
  "Return the field-weighted relevance of TERM to FACT."
  (let ((proposition (node-proposition fact))
        (schema      (node-schema fact)))
    (+ (if (search term (or (fact-title fact) "") :test #'char-equal) 12 0)
       (if (or (find term (fact-tags fact) :test #'string-equal)
               (and proposition
                    (or (search term (proposition-predicate proposition) :test #'char-equal)
                        (and schema
                             (loop for argument in (proposition-arguments proposition)
                                   for field in (schema-arguments schema)
                                   thereis (and (eq (getf field :type) ':entity)
                                                (search term argument :test #'char-equal)))))))
           9 0)
       (if (fact--content-matches-p term fact) 4 0)
       (if (and (fact-workspace fact)
                (search term (fact-workspace fact) :test #'char-equal))
           1
           0))))

(-> fact--match (fact string list) (option fact-match))
(defun fact--match (fact query terms)
  "Return FACT's ranked match for QUERY and TERMS, or NIL when unrelated."
  (let* ((term-scores
           (mapcar (lambda (term)
                     (cons term (fact--term-score term fact)))
                   terms))
         (matched
           (remove-if-not #'plusp term-scores :key #'rest)))
    (when matched
      (let* ((phrase      (string-trim *line-whitespace* query))
             (all-terms-p (= (length matched) (length terms)))
             (phrase-title-p
               (search phrase (or (fact-title fact) "") :test #'char-equal))
             (phrase-content-p
               (fact--content-matches-p phrase fact))
             (score
               (+ (reduce #'+ matched :key #'rest)
                  (* 3 (length matched))
                  (if all-terms-p 15 0)
                  (if phrase-title-p 18 0)
                  (if phrase-content-p 5 0))))
        (make-instance 'fact-match
                       :fact  fact
                       :score score
                       :terms (mapcar #'first matched))))))

(-> fact--match-before-p (fact-match fact-match) boolean)
(defun fact--match-before-p (left right)
  "Return true when LEFT ranks before RIGHT deterministically."
  (let ((left-fact  (fact-match-fact left))
        (right-fact (fact-match-fact right)))
    (or (> (fact-match-score left) (fact-match-score right))
        (and (= (fact-match-score left) (fact-match-score right))
             (or (> (fact-updated-at left-fact)
                    (fact-updated-at right-fact))
                 (and (= (fact-updated-at left-fact)
                         (fact-updated-at right-fact))
                      (string< (node-identifier left-fact)
                               (node-identifier right-fact))))))))

(-> fact-rank
    (configuration string &key (:visibility fact-visibility) (:facts list)) list)
(defun fact-rank (configuration query &key (visibility ':relevant) (facts nil facts-p))
  "Return weighted lexical matches for QUERY in descending relevance order."
  (let ((terms (fact--search-terms query)))
    (sort
     (remove nil
             (mapcar (lambda (fact)
                       (fact--match fact query terms))
                     (if facts-p facts (fact-current configuration :visibility visibility))))
     #'fact--match-before-p)))

(-> fact-search
    (configuration string &key (:visibility fact-visibility))
    list)
(defun fact-search (configuration query &key (visibility :relevant))
  "Return facts matching QUERY in descending lexical relevance order."
  (mapcar #'fact-match-fact
          (fact-rank configuration query :visibility visibility)))


;;;; -- Presentation --

(-> knowledge-support-evidence-identifiers (list) list)
(defun knowledge-support-evidence-identifiers (support)
  "Return the observation and prerequisite evidence cited by SUPPORT."
  (remove-duplicates (remove nil (cons (getf support :evidence)
                                       (getf support :requirements)))
                     :test #'string=))

(-> fact--snapshot (knowledge-base list) fact)
(defun fact--snapshot (base claim)
  "Return a detached fact view of CLAIM and its common provenance in BASE."
  (let* ((supports    (loop for id in (getf claim :supports)
                            for support = (if (consp id) id (knowledge-base-support base id))
                            when support collect (copy-tree support)))
         (evidence    (loop for id in (remove-duplicates
                                       (loop for support in supports
                                             unless (getf support :retracted-at)
                                               append (knowledge-support-evidence-identifiers support))
                                       :test #'string=)
                            for record = (or (knowledge-base-evidence-record base id)
                                             (and (getf claim :evidence) (gethash id (getf claim :evidence))))
                            when record collect record))
         (proposition (copy-tree (getf claim :proposition)))
         (schema      (and proposition
                           (knowledge-base-schema base (proposition-predicate proposition)
                                                  :workspace (getf claim :workspace))))
         (times       (mapcar (lambda (support) (getf support :time)) supports)))
    (make-instance 'fact
                   :identifier          (getf claim :id)
                   :proposition         proposition
                   :scope               (getf claim :scope)
                   :workspace           (getf claim :workspace)
                   :owner               (getf claim :owner)
                   :created-at          (or (getf claim :created-at) (and times (reduce #'min times)) 0)
                   :updated-at          (or (getf claim :updated-at) (and times (reduce #'max times)) 0)
                   :title               (getf claim :title)
                   :content             (getf claim :content)
                   :tags                (copy-list (getf claim :tags))
                   :source-conversation (getf claim :source-conversation)
                   :schema              schema
                   :supports            supports
                   :sources             (loop for observation in evidence
                                              for source = (getf observation :source)
                                              unless (eq (first source) ':fact)
                                                collect (append (copy-tree source)
                                                                (list :observed-at (getf observation :observed-at)
                                                                      :digest      (getf observation :digest))))
                   :premises            (loop for observation in evidence
                                              for source = (getf observation :source)
                                              when (eq (first source) ':fact)
                                                collect (copy-tree (rest source))))))

(-> fact--metadata-record (fact) list)
(defun fact--metadata-record (fact)
  "Return FACT's metadata update, with provenance retained only by its supports."
  (list :fact-updated        :id (node-identifier fact)
        :created-at (fact-created-at fact) :updated-at (fact-updated-at fact)
        :scope (fact-scope fact) :workspace (fact-workspace fact) :owner (fact-owner fact)
        :title (fact-title fact) :content (fact-content fact) :tags (copy-list (fact-tags fact))
        :proposition         (copy-tree (node-proposition fact))
        :source-conversation (fact-source-conversation fact)))

(-> fact--place-observation (list (option string)) list)
(defun fact--place-observation (evidence workspace)
  "Place recorded file EVIDENCE in WORKSPACE without changing its observation or validity."
  (let* ((properties (rest evidence))
         (source     (getf properties :source)))
    (if (or (not (eq (first source) ':file)) (equal workspace (getf properties :workspace)))
        evidence
        (let* ((placed   (copy-tree source))
               (pathname (fact-source-file-pathname source (getf properties :workspace)))
               (relative (and workspace (uiop:subpathp pathname (uiop:ensure-directory-pathname workspace)))))
          (setf (getf (rest placed) :path) (if relative (uiop:unix-namestring relative) (namestring pathname))
                (getf (rest placed) :relative) (and relative t))
          (knowledge-make-evidence :source placed :workspace workspace
                                   :digest      (getf properties :digest)
                                   :observed-at (getf properties :observed-at)
                                   :valid-until (getf properties :valid-until)
                                   :excerpt     (getf properties :excerpt)
                                   :adapter     (getf properties :adapter))))))

(-> fact--source-evidence (list &key (:workspace (option string))) list)
(defun fact--source-evidence (source &key workspace)
  "Convert a recorded source snapshot into canonical evidence without observing it again."
  (let ((properties (copy-list (rest source))))
    (remf properties :observed-at)
    (remf properties :digest)
    (knowledge-make-evidence :source      (cons (first source) properties)
                             :workspace   workspace
                             :digest      (getf (rest source) :digest)
                             :observed-at (getf (rest source) :observed-at)
                             :excerpt     (getf (rest source) :quote)
                             :adapter     "fact/1")))

(-> fact--premise-evidence (list &key (:time timestamp)) list)
(defun fact--premise-evidence (premise &key time)
  "Return evidence retaining the exact observed revision of PREMISE."
  (knowledge-make-evidence :source (cons ':fact (copy-tree premise))
                           :digest (getf premise :digest)
                           :observed-at time :adapter "fact/1"))

(-> fact--matching-claim
    (knowledge-base list &key (:scope fact-scope) (:workspace (option string)) (:owner (option string)))
    (option list))
(defun fact--matching-claim (base proposition &key scope workspace owner)
  "Find PROPOSITION's stored identity within its exact ownership boundary."
  (loop for claim being the hash-values of (knowledge-base-claims base)
        when (and (eq (getf claim :scope) scope)
                  (equal (getf claim :workspace) workspace)
                  (equal (getf claim :owner) owner)
                  (equal (getf claim :proposition) proposition))
          return claim))

(-> fact--plan-support
    (knowledge-base fact &key (:evidence (option list)) (:requirements list)
                         (:basis knowledge-basis) (:valid-from (option timestamp))
                         (:valid-until (option timestamp)))
    list)
(defun fact--plan-support (base fact &key evidence requirements basis valid-from valid-until)
  "Return records for one support, reusing an identical active assertion."
  (let* ((evidence-id     (and evidence (getf (rest evidence) :id)))
         (requirement-ids (mapcar (lambda (record) (getf (rest record) :id)) requirements))
         (existing        (find-if
                           (lambda (id)
                             (let ((support (knowledge-base-support base id)))
                               (and (null (getf support :retracted-at))
                                    (equal evidence-id (getf support :evidence))
                                    (equal requirement-ids (getf support :requirements))
                                    (eq basis (getf support :basis))
                                    (eql valid-from (getf support :valid-from))
                                    (eql valid-until (getf support :valid-until)))))
                           (getf (knowledge-base-claim base (node-identifier fact)) :supports))))
    (append (loop for record in (remove nil (cons evidence requirements))
                  append (knowledge--observation-records base record))
            (unless existing
              (list (list :claim-asserted      :version *knowledge-format-version*
                          :support (make-identifier) :claim (node-identifier fact)
                          :proposition         (copy-tree (node-proposition fact))
                          :scope (fact-scope fact) :workspace (fact-workspace fact)
                          :owner (fact-owner fact) :evidence evidence-id
                          :requirements requirement-ids :basis basis
                          :valid-from valid-from :valid-until valid-until
                          :time                (fact-updated-at fact)
                          :source-conversation (fact-source-conversation fact)))))))

(-> fact-current
    (configuration &key (:visibility fact-visibility) (:view (option knowledge-view))) list)
(defun fact-current (configuration &key (visibility ':relevant) view)
  "Return stored and derived facts once each from one owner-aware evaluation."
  (let* ((view  (or view (knowledge-view-current configuration)))
         (base  (knowledge-view-base view))
         (facts (make-hash-table :test #'equal)))
    (dolist (fact (fact-list configuration :visibility visibility :base base))
      (setf (gethash (node-identifier fact) facts) fact))
    (maphash
     (lambda (identifier projection)
       (let ((fact (or (gethash identifier facts)
                       (and (node-derived-p projection)
                            (fact--snapshot base
                                            (list :id identifier :proposition (node-proposition projection)
                                                  :scope (fact-scope projection) :workspace (fact-workspace projection)
                                                  :owner (fact-owner projection)))))))
         (when (and fact (fact--visible-p fact configuration visibility))
           (setf (fact-supports fact) (copy-tree (fact-supports projection))
                 (node-justifications fact) (copy-tree (node-justifications projection))
                 (node-bases fact) (copy-tree (node-bases projection))
                 (node-conflicts fact) (copy-list (node-conflicts projection))
                 (gethash identifier facts) fact))))
     (view-nodes view))
    (sort (loop for fact being the hash-values of facts collect fact)
          (lambda (left right)
            (or (> (fact-updated-at left) (fact-updated-at right))
                (and (= (fact-updated-at left) (fact-updated-at right))
                     (string< (node-identifier left) (node-identifier right))))))))
