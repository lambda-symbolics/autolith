(in-package #:autolith)

;;;; -- Unified Fact Store Upgrade --

;;; Remove this module and its startup hooks in 0.74.0, after two release updates.
;;; Only this upgrade reader knows the retired store names and reference spellings.

(-> fact-upgrade--read (pathname keyword) list)
(defun fact-upgrade--read (pathname header)
  "Return the committed records of one retired journal; ignore only a torn tail."
  (let ((first-p t)
        (records nil))
    (labels ((collect-record (record)
               (unless (and (sexp-store:record-finite-p record) (sexp-store:record-shape-p record))
                 (knowledge--fail ':upgrade-corrupt pathname "Malformed retired journal record."))
               (when (member (first record) '(:transaction :sexp-store-batch))
                 (knowledge--fail ':upgrade-corrupt pathname "Nested retired journal transaction."))
               (push record records)))
      (sexp-store:log-map
       (lambda (record)
         (unless (and (sexp-store:record-finite-p record) (sexp-store:record-shape-p record))
           (knowledge--fail ':upgrade-corrupt pathname "Malformed retired journal record."))
         (cond
           (first-p
            (unless (sexp-store:record-check record :tag header :versions '(1))
              (knowledge--fail ':upgrade-corrupt pathname "Unsupported retired journal header."))
            (setf first-p nil))
           ((member (first record) '(:transaction :sexp-store-batch))
            (let ((properties (rest record)))
              (unless (and (plist-schema-p properties :required-keys '(:version :records)
                                                     :allowed-keys   '(:version :records))
                           (eql (getf properties :version) 1)
                           (proper-list-p (getf properties :records)))
                (knowledge--fail ':upgrade-corrupt pathname "Malformed retired journal transaction."))
              (mapc #'collect-record (getf properties :records))))
           (t
            (push record records))))
       pathname :physical-forms-p t))
    (when first-p
      (knowledge--fail ':upgrade-corrupt pathname "The retired journal has no complete header."))
    (nreverse records)))

(-> fact-upgrade--knowledge-record (list) list)
(defun fact-upgrade--knowledge-record (record)
  "Convert a retired evidence source without changing its ID, timestamp or digest."
  (when (and (eq (first record) ':evidence)
             (consp (getf (rest record) :source))
             (eq (first (getf (rest record) :source)) ':memory))
    (let ((source (getf (rest record) :source)))
      (unless (plist-schema-p (rest source))
        (knowledge--fail ':upgrade-corrupt record "Malformed retired memory evidence source."))
      (setf (first source) ':fact
            (getf (rest source) :digest-kind) ':prose)))
  record)

(-> fact-upgrade--prose-evidence (list &key (:workspace (option string))) list)
(defun fact-upgrade--prose-evidence (source &key workspace)
  "Use a recorded prose source snapshot verbatim, without opening the cited source."
  (unless (and (consp source) (plist-schema-p (rest source)))
    (knowledge--fail ':upgrade-corrupt source "Malformed retired prose source."))
  (let* ((properties  (copy-list (rest source)))
         (observed-at (getf properties :observed-at))
         (digest      (getf properties :digest))
         (valid-until (getf properties :valid-until)))
    (remf properties :observed-at)
    (remf properties :digest)
    (remf properties :valid-until)
    ;; Each recorded time is a historical snapshot, not a renewal of earlier evidence.
    (knowledge-make-evidence :source  (cons (first source) properties)
                             :workspace workspace :digest digest
                             :observed-at observed-at :valid-until valid-until
                             :excerpt (getf properties :quote)
                             :adapter (format nil "retired-prose/1/~D/~A" observed-at valid-until))))

(-> fact-upgrade--premise-evidence (list timestamp) list)
(defun fact-upgrade--premise-evidence (premise time)
  "Retain the premise digest and interpret it exactly as the retired store did."
  (unless (and (plist-schema-p premise :required-keys '(:id :digest))
               (member (getf premise :kind) '(nil :claim)))
    (knowledge--fail ':upgrade-corrupt premise "Malformed retired prose premise."))
  (let ((properties (copy-list premise)))
    (setf (getf properties :digest-kind) (if (eq (getf properties :kind) ':claim) ':identity ':prose))
    (remf properties :kind)
    (knowledge-make-evidence :source (cons ':fact properties) :digest (getf properties :digest)
                             :observed-at time :adapter (format nil "retired-prose/1/~D" time))))

(-> fact-upgrade--merge (pathname (option pathname) (option pathname)) list)
(defun fact-upgrade--merge (destination knowledge-path prose-path)
  "Translate both retired journals in order and validate the resulting ledger fold."
  (let ((base             (make-instance 'knowledge-base))
        (structured-facts (make-hash-table :test #'equal))
        (immutable-events (make-hash-table :test #'equal))
        (prose-supports   (make-hash-table :test #'equal))
        (records          nil))
    (labels ((emit (record)
               (unless (knowledge--record-valid-p record)
                 (knowledge--fail ':upgrade-corrupt destination "An upgraded ~S record is malformed." (first record)))
               (when-let ((key (data-transfer--fact-event-key record)))
                 (when-let ((previous (gethash key immutable-events)))
                   (unless (equal previous record)
                     (knowledge--fail ':upgrade-conflict destination "Divergent retired history for ~S." key)))
                 (setf (gethash key immutable-events) record))
               (knowledge--reduce destination base record)
               (push record records)
               record)

             (retain-evidence (record)
               (let ((previous (gethash (data-transfer--fact-event-key record) immutable-events)))
                 (unless (equal previous record)
                   (emit record)))
               (getf (rest record) :id))

             (retract-previous (identifier time conversation)
               (dolist (support (gethash identifier prose-supports))
                 (emit (list :support-retracted :support support :time time
                             :reason "Retired prose revision" :source-conversation conversation)))
               (remhash identifier prose-supports)))
      (when knowledge-path
        (dolist (record (fact-upgrade--read knowledge-path ':knowledge))
          (when-let ((id (data-transfer--record-fact-id record)))
            (setf (gethash id structured-facts) t))
          (emit (fact-upgrade--knowledge-record record))))
      (when prose-path
        (loop for record in (fact-upgrade--read prose-path ':memories)
              for revision from 0
              for properties = (rest record)
              for id = (getf properties :id)
              for conversation = (getf properties :source-conversation)
              do (unless (and (eql (getf properties :version) 1) (non-empty-string-p id))
                   (knowledge--fail ':upgrade-corrupt prose-path "Malformed retired prose record identity."))
                 (when (gethash id structured-facts)
                   (knowledge--fail ':upgrade-conflict id "Both retired journals contain this fact identity."))
                 (case (first record)
                   (:memory
                    (let ((time      (getf properties :updated-at))
                          (workspace (getf properties :workspace))
                          (sources   (getf properties :sources))
                          (premises  (getf properties :premises)))
                      (unless (and (typep time 'timestamp) (non-empty-string-p (getf properties :content))
                                   (proper-list-p sources) (proper-list-p premises))
                        (knowledge--fail ':upgrade-corrupt id "Malformed retired prose revision."))
                      (retract-previous id time conversation)
                      (emit (cons ':fact-updated
                                  (loop for key in '(:id :created-at :updated-at :scope :workspace :owner
                                                     :title :content :tags :source-conversation)
                                        append (list key (getf properties key)))))
                      (let ((requirements (mapcar (lambda (premise)
                                                    (retain-evidence (fact-upgrade--premise-evidence premise time)))
                                                  premises)))
                        (loop for source in (or sources (list nil))
                              for position from 0
                              for observation = (and source (retain-evidence
                                                             (fact-upgrade--prose-evidence source :workspace workspace)))
                              for support = (knowledge-digest-identifier #\s
                                              (list ':retired-prose id revision position))
                              do (emit (list :claim-asserted :claim id :support support
                                             :scope (getf properties :scope) :workspace workspace
                                             :owner (getf properties :owner) :evidence observation
                                             :requirements requirements :time time :source-conversation conversation
                                             :basis (cond
                                                      ((eq (first source) ':user)
                                                       ':user-assertion)
                                                      ((or observation requirements)
                                                       ':observation)
                                                      (t
                                                       ':model-proposal))))
                                 (push support (gethash id prose-supports))))))
                   (:memory-forgotten
                    (let ((time (getf properties :time)))
                      (unless (typep time 'timestamp)
                        (knowledge--fail ':upgrade-corrupt id "Malformed retired prose tombstone."))
                      (retract-previous id time conversation)
                      (emit (list :fact-forgotten :id id :time time :source-conversation conversation))))
                   (otherwise
                    (knowledge--fail ':upgrade-corrupt id "Unsupported retired prose record ~S." (first record)))))))
    (cons (knowledge--header) (nreverse records))))

(-> fact-upgrade--rename-link (list keyword keyword &key (:pathname pathname)) list)
(defun fact-upgrade--rename-link (properties old new &key pathname)
  "Rename one known link field without changing its bare identifiers."
  (when (get-properties properties (list old))
    (when (and (get-properties properties (list new))
               (not (equal (getf properties old) (getf properties new))))
      (knowledge--fail ':upgrade-conflict pathname "Conflicting structured fact links."))
    (setf (getf properties new) (getf properties old))
    (remf properties old))
  properties)

(-> fact-upgrade--state-form (list pathname keyword) list)
(defun fact-upgrade--state-form (form pathname kind)
  "Convert attachment fields only, never text, patterns, bindings or receipt texts."
  (let ((converted (copy-tree form)))
    (ecase kind
      (:agendas
       (dolist (agenda (getf (rest converted) :records))
         (dolist (item (getf (rest agenda) :items))
           (setf (rest item) (fact-upgrade--rename-link (rest item) ':memory-ids ':fact-ids :pathname pathname))))
       (unless (agenda--form-p converted)
         (knowledge--fail ':upgrade-corrupt pathname "Malformed agenda snapshot.")))
      (:plan
       (unless (plan--form-p converted)
         (knowledge--fail ':upgrade-corrupt pathname "Malformed plan snapshot."))
       (dolist (step (getf (rest converted) :steps))
         (when-let ((receipt (getf (rest step) :receipt)))
           (setf (getf (rest step) :receipt) (fact-upgrade--rename-link receipt ':memory-ids ':facts :pathname pathname))))))
    converted))

(-> fact-upgrade--digest ((vector (unsigned-byte 8))) string)
(defun fact-upgrade--digest (octets)
  "Return the lowercase SHA-256 digest of exact OCTETS."
  (ironclad:byte-array-to-hex-string (ironclad:digest-sequence ':sha256 octets)))

(-> fact-upgrade--backup-path (pathname string) pathname)
(defun fact-upgrade--backup-path (pathname digest)
  "Name a permanent backup outside the active plan and journal file patterns."
  (make-pathname :name (format nil "~A.pre-facts.~A" (file-namestring pathname) digest)
                 :type "bak" :defaults pathname))

(-> fact-upgrade--backup (pathname (vector (unsigned-byte 8))) pathname)
(defun fact-upgrade--backup (pathname octets)
  "Keep a verified byte-exact backup of PATHNAME without overwriting an earlier backup."
  (let ((backup (fact-upgrade--backup-path pathname (fact-upgrade--digest octets))))
    (if (probe-file backup)
        (unless (equalp octets (read-file-into-byte-vector backup))
          (knowledge--fail ':upgrade-conflict backup "The pre-upgrade backup has different contents."))
        (sexp-store:files-publish (list (list :pathname backup :octets octets :expected nil))))
    backup))

(-> fact-upgrade--octets (list) (vector (unsigned-byte 8)))
(defun fact-upgrade--octets (records)
  "Serialize restartable upgrade outputs independently of caller printer bindings."
  (with-standard-io-syntax
    (data-transfer--forms-bytes records)))

(-> fact-upgrade--state-write (pathname keyword) (option list))
(defun fact-upgrade--state-write (pathname kind)
  "Back up and plan a mutable snapshot rewrite only when a structured field changed."
  (when (probe-file pathname)
    (let ((octets (read-file-into-byte-vector pathname)))
      (multiple-value-bind (original complete-p) (snapshot-read pathname)
        (unless (and complete-p (sexp-store:record-finite-p original)
                     (sexp-store:record-shape-p original) (eq (first original) kind))
          (knowledge--fail ':upgrade-corrupt pathname "Malformed mutable state snapshot."))
        (let ((converted (fact-upgrade--state-form original pathname kind)))
          (unless (equal original converted)
            (fact-upgrade--backup pathname octets)
            (list :pathname pathname :octets (fact-upgrade--octets (list converted)) :expected octets)))))))

(-> fact-upgrade--manifest (pathname) (option list))
(defun fact-upgrade--manifest (pathname)
  "Read and validate the upgrade phase and hashes. The manifest never supplies paths."
  (when (probe-file pathname)
    (multiple-value-bind (form complete-p) (snapshot-read pathname)
      (unless (and complete-p (sexp-store:record-finite-p form)
                   (sexp-store:record-check form :tag ':fact-upgrade :versions '(1))
                   (plist-schema-p (rest form) :required-keys '(:version :inputs :phase :ledger-digest)
                                              :allowed-keys   '(:version :inputs :phase :ledger-digest))
                   (member (getf (rest form) :phase) '(:prepared :published :complete))
                   (let ((inputs (getf (rest form) :inputs))
                         (digest (getf (rest form) :ledger-digest)))
                     (and (plist-schema-p inputs :allowed-keys '(:knowledge :memories))
                         (loop for (nil hash) on inputs by (lambda (tail) (rest (rest tail)))
                               always (fact-source-digest-p hash))
                         (if inputs (fact-source-digest-p digest) (null digest)))))
        (knowledge--fail ':upgrade-corrupt pathname "Malformed fact upgrade manifest."))
      form)))

(-> fact-upgrade--verify-input (pathname (option string) &key (:retiring-p boolean)) list)
(defun fact-upgrade--verify-input (pathname digest &key retiring-p)
  "Require the recorded bytes, or a verified backup after publication."
  (let ((octets (when (probe-file pathname) (read-file-into-byte-vector pathname))))
    (cond
      (octets
       (unless (and digest (string= digest (fact-upgrade--digest octets)))
         (knowledge--fail ':upgrade-conflict pathname "The retired journal changed after the upgrade began."))
       (fact-upgrade--backup pathname octets)
       (list pathname))
      (digest
       (let ((backup (fact-upgrade--backup-path pathname digest)))
         (unless (and retiring-p (probe-file backup)
                      (string= digest (fact-upgrade--digest (read-file-into-byte-vector backup))))
           (knowledge--fail ':upgrade-conflict pathname "The retired journal is missing without a verified backup.")))
       nil))))

(-> fact-upgrade--run (&key (:destination pathname) (:marker pathname) (:journals list)
                            (:agenda pathname) (:plan-root pathname) (:legacy-plan pathname)) null)
(defun fact-upgrade--run (&key destination marker journals agenda plan-root legacy-plan)
  "Prepare, publish, and retire in restartable phases while holding the publication locks."
  (let* ((manifest (fact-upgrade--manifest marker))
         (phase    (getf (rest manifest) :phase))
         (inputs   (if manifest (getf (rest manifest) :inputs)
                       (loop for (kind . pathname) in journals
                             when (probe-file pathname)
                               append (list kind (fact-upgrade--digest (read-file-into-byte-vector pathname))))))
         (digest   (getf (rest manifest) :ledger-digest)))
    (when (eq phase ':complete)
      (when (some (lambda (entry) (probe-file (rest entry))) journals)
        (knowledge--fail ':upgrade-conflict marker "A retired journal reappeared after the upgrade."))
      (return-from fact-upgrade--run nil))
    (when (and (null manifest) inputs (probe-file destination))
      (knowledge--fail ':upgrade-conflict destination "Canonical and retired journals coexist without an upgrade manifest."))
    (let ((present (loop for (kind . pathname) in journals
                         append (fact-upgrade--verify-input pathname (getf inputs kind) :retiring-p (eq phase ':published)))))
      (unless (eq phase ':published)
        (let* ((ledger (when inputs
                         (fact-upgrade--octets
                          (fact-upgrade--merge destination
                                               (and (getf inputs :knowledge) (rest (assoc ':knowledge journals)))
                                               (and (getf inputs :memories) (rest (assoc ':memories journals)))))))
               (hash   (and ledger (fact-upgrade--digest ledger)))
               (writes (remove nil
                               (cons (fact-upgrade--state-write agenda ':agendas)
                                     (mapcar (lambda (path) (fact-upgrade--state-write path ':plan))
                                             (cons legacy-plan
                                                   (when (uiop:directory-exists-p plan-root)
                                                     (uiop:directory-files plan-root "*.sexp"))))))))
          (if manifest
              (unless (equal digest hash)
                (knowledge--fail ':upgrade-conflict marker "The prepared ledger differs from its manifest."))
              (progn
                (setf digest hash)
                (snapshot-write marker (list :fact-upgrade :version 1 :inputs inputs :phase ':prepared :ledger-digest digest))))
          (when ledger
            (if (probe-file destination)
                (unless (equalp ledger (read-file-into-byte-vector destination))
                  (knowledge--fail ':upgrade-conflict destination "The canonical ledger differs from the prepared upgrade."))
                (push (list :pathname destination :octets ledger :expected nil) writes)))
          (when writes (sexp-store:files-publish writes))
          (snapshot-write marker (list :fact-upgrade :version 1 :inputs inputs :phase ':published :ledger-digest digest))))
      (when (and digest (not (and (probe-file destination)
                                  (string= digest (fact-upgrade--digest (read-file-into-byte-vector destination))))))
        (knowledge--fail ':upgrade-conflict destination "The published ledger is missing or differs from its manifest."))
      (dolist (pathname present) (delete-file pathname))
      (snapshot-write marker (list :fact-upgrade :version 1 :inputs inputs :phase ':complete :ledger-digest digest))))
  nil)

(-> fact-store-upgrade (configuration) null)
(defun fact-store-upgrade (configuration)
  "Upgrade the fact store and active structured links before ordinary state access."
  (let* ((root        (config :data-root configuration))
         (destination (configuration-fact-path configuration))
         (knowledge   (merge-pathnames "knowledge.sexp" root))
         (prose       (merge-pathnames "memories.sexp" root))
         (marker      (merge-pathnames "fact-upgrade-v1.sexp" root))
         (agenda      (configuration-agenda-path configuration))
         (plan-root   (merge-pathnames "plans/" (config :state-root configuration)))
         (legacy-plan (configuration-legacy-plan-path configuration)))
    (when (or (probe-file knowledge) (probe-file prose)
              (if (probe-file marker)
                  (not (eq (getf (rest (fact-upgrade--manifest marker)) :phase) ':complete))
                  (or (probe-file agenda) (probe-file legacy-plan) (uiop:directory-exists-p plan-root))))
      (with-recursive-lock-held (*agenda-lock*)
        (with-recursive-lock-held (*knowledge-lock*)
          (ls-flock:call-with-file-locks
           (list (readable-state-lock-pathname destination "facts.lock")
                 (readable-state-lock-pathname knowledge "knowledge.lock")
                 (readable-state-lock-pathname prose "memories.lock")
                 (readable-state-lock-pathname marker "fact-upgrade.lock")
                 (readable-state-lock-pathname agenda "agendas.lock"))
           (lambda ()
             ;; The public plan lock wrapper itself runs the upgrade before locking.
             (with-recursive-lock-held (*plan-lock*)
               (call-with-file-lock
                (merge-pathnames "plans.lock" (config :state-root configuration))
                (lambda ()
                  (fact-upgrade--run :destination destination :marker marker
                                      :journals (list (cons ':knowledge knowledge) (cons ':memories prose))
                                      :agenda agenda :plan-root plan-root :legacy-plan legacy-plan))))))))))
  nil)
