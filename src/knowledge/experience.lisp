(in-package #:autolith)

;;;; -- Experience Traces --

(defclass experience-trace ()
  ((id
    :initarg       :id
    :reader        experience-trace-id
    :type          non-empty-string
    :documentation "The opaque identifier of the trace in the workspace.")
   (workspace
    :initarg       :workspace
    :reader        experience-trace-workspace
    :type          non-empty-string
    :documentation "The workspace that owns the trace.")
   (time
    :initarg       :time
    :reader        experience-trace-time
    :type          timestamp
    :documentation "The time at which the trace was recorded.")
   (goal
    :initarg       :goal
    :reader        experience-trace-goal
    :type          non-empty-string
    :documentation "The goal of the work described by the trace.")
   (circumstances
    :initarg       :circumstances
    :reader        experience-trace-circumstances
    :type          string
    :documentation "The circumstances that mattered to the work.")
   (approaches
    :initarg       :approaches
    :reader        experience-trace-approaches
    :type          string
    :documentation "The approaches that were tried.")
   (corrections
    :initarg       :corrections
    :reader        experience-trace-corrections
    :type          string
    :documentation "The corrections that were made during the work.")
   (outcomes
    :initarg       :outcomes
    :reader        experience-trace-outcomes
    :type          string
    :documentation "The outcomes that were observed.")
   (uncertainty
    :initarg       :uncertainty
    :reader        experience-trace-uncertainty
    :type          string
    :documentation "The questions that the work did not settle.")
   (sources
    :initarg       :sources
    :reader        experience-trace-sources
    :type          list
    :documentation "The origin range and the individually cited references."))
  (:documentation "An independent, workspace-scoped account of work and the sources that describe it."))

(-> experience-trace--range-source-p (t) boolean)
(defun experience-trace--range-source-p (source)
  "Return true if SOURCE describes an exclusive lower and inclusive upper sequence bound."
  (and (plist-schema-p source :required-keys '(:kind :conversation :after :through)
                              :allowed-keys  '(:kind :conversation :after :through))
       (eq (getf source :kind) ':conversation-range)
       (non-empty-string-p (getf source :conversation))
       (typep (getf source :after) '(integer 0))
       (typep (getf source :through) '(integer 0))
       (<= (getf source :after) (getf source :through))))

(-> experience-trace--reference-source-p (t) boolean)
(defun experience-trace--reference-source-p (source)
  "Return true if SOURCE carries a portable reference from a continuation catalog."
  (and (plist-schema-p source :required-keys '(:kind :reference)
                              :allowed-keys  '(:kind :reference))
       (eq (getf source :kind) ':reference)
       (let ((reference (getf source :reference)))
         (and (plist-schema-p reference :required-keys '(:handle :kind :label))
              (non-empty-string-p (getf reference :handle))
              (keywordp (getf reference :kind))
              (stringp (getf reference :label))
              (loop for (nil value) on reference by (lambda (tail) (rest (rest tail)))
                   always (typep value '(or null string integer keyword (eql t))))
              (or (not (or (getf reference :conversation) (getf reference :sequence)))
                  (and (non-empty-string-p (getf reference :conversation))
                       (typep (getf reference :sequence) '(integer 0))))))
       t))

(-> experience-trace-record-valid-p (t) boolean)
(defun experience-trace-record-valid-p (record)
  "Return true if RECORD contains one bounded trace and the provenance of that trace."
  (and (consp record)
       (eq (first record) ':experience-trace-recorded)
       (let* ((properties (rest record))
              (fields     (append '(:id :workspace :time :sources) *continuation-experience-fields*)))
         (and (plist-schema-p properties :required-keys fields :allowed-keys fields)
              (non-empty-string-p (getf properties :id))
              (non-empty-string-p (getf properties :workspace))
              (typep (getf properties :time) 'timestamp)
              (continuation-experience-p
               (list* :refs nil
                      (loop for field in *continuation-experience-fields*
                            append (list field (getf properties field)))))
              (let ((sources (getf properties :sources)))
                (and (consp sources)
                     (proper-list-p sources)
                     (<= (length sources) (1+ *continuation-maximum-references*))
                     (experience-trace--range-source-p (first sources))
                     (every #'experience-trace--reference-source-p (rest sources))))))
       t))

(-> experience-trace--copy-record (t) t)
(defun experience-trace--copy-record (value)
  "Copy the lists and strings in a validated trace record VALUE."
  (cond
    ((consp value)
     (cons (experience-trace--copy-record (first value))
           (experience-trace--copy-record (rest value))))
    ((stringp value)
     (copy-seq value))
    (t
     value)))

(-> record->experience-trace (t) experience-trace)
(defun record->experience-trace (record)
  "Decode the portable trace RECORD or signal a knowledge error if it is invalid."
  (unless (experience-trace-record-valid-p record)
    (knowledge--fail ':invalid-experience-trace nil "The experience trace record is malformed."))
  (apply #'make-instance 'experience-trace (experience-trace--copy-record (rest record))))

(-> experience-trace->record (experience-trace) list)
(defun experience-trace->record (trace)
  "Return a detached portable record of TRACE."
  (experience-trace--copy-record
   (list :experience-trace-recorded
         :id            (experience-trace-id trace)
         :workspace     (experience-trace-workspace trace)
         :time          (experience-trace-time trace)
         :goal          (experience-trace-goal trace)
         :circumstances (experience-trace-circumstances trace)
         :approaches    (experience-trace-approaches trace)
         :corrections   (experience-trace-corrections trace)
         :outcomes      (experience-trace-outcomes trace)
         :uncertainty   (experience-trace-uncertainty trace)
         :sources       (experience-trace-sources trace))))


;;;; -- Compaction Experience --

(defvar *experience-recovery-positions* (make-hash-table :test #'equal)
  "Conversation log identities and successfully indexed byte positions by workspace and path.")

(-> experience-checkpoint (conversation list (integer 0)) list)
(defun experience-checkpoint (conversation continuation cutoff)
  "Return one durable episode with one to seven fresh bounded experience traces.

Carried checkpoint notes and traces are context, not independent evidence."
  (let* ((identifier    (conversation-identifier conversation))
         (episode-id    (format nil "~A/~D" identifier cutoff))
         (previous      (conversation-continuation conversation))
         (fresh-after   (or (lastcar (conversation-compaction-sequences conversation)) 0))
         (fresh-references
           (remove-if-not
            (lambda (reference)
              (and (equal (getf reference :conversation) identifier)
                   (typep (getf reference :sequence) '(integer 0))
                   (< fresh-after (getf reference :sequence) (1+ cutoff))))
            (getf continuation :references)))
         (fresh-handles (mapcar (lambda (reference) (getf reference :handle)) fresh-references)))
    (flet ((fresh-row-p (row prior)
             (and (> cutoff fresh-after)
                  (not (member row prior :test #'equal))
                  (or (null (getf row :refs))
                      (intersection (getf row :refs) fresh-handles :test #'equal)))))
      (let* ((notes       (remove-if-not (lambda (note) (fresh-row-p note (getf previous :notes)))
                                         (getf continuation :notes)))
             (experiences (remove-if-not
                           (lambda (trace) (fresh-row-p trace (getf previous :experiences)))
                           (getf continuation :experiences)))
             (envelope    (list :id episode-id :conversation identifier :cutoff cutoff
                                :fresh-after  fresh-after
                                :continuation (make-continuation :intent   (getf continuation :intent)
                                                                 :notes    notes
                                                               :references (getf continuation :references))
                                :time         (get-universal-time))))
        (setf (getf envelope :traces)
              (if experiences
                  (loop for trace in experiences
                        for index from 1
                        collect (append (list :id      (format nil "~A/~D" episode-id index)
                                              :episode episode-id)
                                        (copy-tree trace)
                                        (list :references
                                              (remove-if-not
                                               (lambda (reference)
                                                 (member (getf reference :handle) (getf trace :refs)
                                                         :test #'equal))
                                               (getf continuation :references)))))
                  (list (experience--fallback-trace envelope))))
        envelope))))

(-> experience--fallback-trace (list) list)
(defun experience--fallback-trace (episode)
  "Derive one bounded trace for a legacy checkpoint, without claiming a lesson."
  (let* ((continuation (getf episode :continuation))
         (notes        (getf continuation :notes))
         (references   (getf continuation :references)))
    (flet ((note-text (kinds)
             (bounded-string
              (format nil "~{~A~^ ~}"
                      (loop for note in notes
                            when (member (getf note :kind) kinds)
                              collect (getf note :text)))
              :limit 400)))
      (list :id (format nil "~A/1" (getf episode :id)) :episode (getf episode :id)
            :goal          (bounded-string (or (getf continuation :intent) "Continue the conversation.") :limit 512)
            :circumstances "Conversation compaction checkpoint."
            :approaches (note-text '(:decision)) :corrections ""
            :outcomes (note-text '(:completed)) :uncertainty (note-text '(:uncertainty :open))
            :refs          (subseq (mapcar (lambda (reference) (getf reference :handle)) references)
                                   0 (min (length references) *continuation-row-maximum-references*))
            :references    references))))

(-> experience-record-valid-p (t) boolean)
(defun experience-record-valid-p (record)
  "Return true when RECORD contains a bounded, scoped compaction episode."
  (and (consp record)
       (eq (first record) ':experience-recorded)
       (knowledge--properties-p (rest record))
       (let ((episode (rest record)))
         (and (non-empty-string-p (getf episode :id))
              (non-empty-string-p (getf episode :workspace))
              (non-empty-string-p (getf episode :conversation))
              (typep (getf episode :cutoff) '(integer 0))
              (typep (getf episode :time) 'timestamp)
              (continuation-p (getf episode :continuation))
              (or (null (getf episode :traces))
                  (and (proper-list-p (getf episode :traces))
                       (<= 1 (length (getf episode :traces)) *continuation-experience-limit*)
                       (every
                        (lambda (trace)
                          (and (non-empty-string-p (getf trace :id))
                               (equal (getf trace :episode) (getf episode :id))
                               (continuation-experience-p
                                (alexandria:remove-from-plist trace :id :episode :references))))
                        (getf episode :traces))))))
       t))

(-> experience-record-apply (knowledge-base list) null)
(defun experience-record-apply (base record)
  "Fold RECORD into BASE, replacing the same episode instead of counting it twice."
  (let ((episode (copy-tree (rest record))))
    (unless (getf episode :traces)
      (setf (getf episode :traces) (list (experience--fallback-trace episode))))
    (setf (gethash (list (getf episode :workspace) (getf episode :id))
                   (knowledge-base-experiences-table base))
          episode))
  nil)

(-> experience--record (configuration list) list)
(defun experience--record (configuration envelope)
  "Idempotently materialize a durable ENVELOPE in the existing knowledge log."
  (let* ((episode   (copy-tree envelope))
         (workspace (knowledge--workspace configuration)))
    (setf (getf episode :workspace) workspace)
    (unless (getf episode :traces)
      (setf (getf episode :traces) (list (experience--fallback-trace episode))))
    (unless (experience-record-valid-p (cons ':experience-recorded episode))
      (knowledge--fail ':invalid-experience (getf episode :id)
                       "The compaction experience envelope is malformed."))
    (knowledge-transact
     configuration
     (lambda (base)
       (if (annealing-enabled-p configuration base)
           (let ((existing (gethash (list workspace (getf episode :id))
                                    (knowledge-base-experiences-table base))))
             (if existing
                 (values nil (copy-tree existing) nil)
                 (values (list (cons ':experience-recorded episode))
                         (copy-tree episode) t)))
           (values nil nil nil))))))

(-> experience-recover-compactions (configuration conversation) (integer 0))
(defun experience-recover-compactions (configuration conversation)
  "Index durable compaction envelopes and return how many were encountered.

Resume each unchanged log at its last successful byte position. A failed write
leaves that position unchanged, so the next safe request retries it. Replaced
or shortened files restart from zero. Knowledge identities deduplicate replay."
  (with-recursive-lock-held (*knowledge-lock*)
    (unless (annealing-enabled-p configuration)
      (return-from experience-recover-compactions 0))
    (let ((count     0)
          (workspace (knowledge--workspace configuration)))
      (dolist (pathname (conversation-storage-pathnames (conversation-pathname conversation)))
        (let* ((status   (platform-path-status *platform* pathname :follow-links-p t))
               (key      (list (namestring (configuration-knowledge-path configuration))
                               workspace (namestring pathname)))
               (cached   (gethash key *experience-recovery-positions*))
               (identity (and status (platform-file-status-identity status)))
               (size     (and status (platform-file-status-size status)))
               (position (if (and status cached (equal identity (first cached))
                                  (<= (second cached) size))
                             (second cached)
                             0)))
          (when (and status (/= position size))
            (let ((next
                    (sexp-store:log-map
                     (lambda (record)
                       (when (and (consp record) (eq (first record) ':summary)
                                  (getf (rest record) :experience))
                         (experience--record configuration (getf (rest record) :experience))
                         (incf count)))
                     pathname :start-position position)))
              (setf (gethash key *experience-recovery-positions*) (list identity next))))))
      count)))
