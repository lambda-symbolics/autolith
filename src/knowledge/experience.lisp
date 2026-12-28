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

(defvar *experience-recovery-locks* (make-hash-table :test #'equal :weakness ':value)
  "Recovery locks by conversation pathname.")

(-> experience-checkpoint (conversation list &key (:workspace string) (:cutoff (integer 0))) list)
(defun experience-checkpoint (conversation continuation &key workspace cutoff)
  "Encode independent traces newly described by CONTINUATION, with their provenance."
  (let* ((identifier (conversation-identifier conversation))
         (after      (or (lastcar (conversation-compaction-sequences conversation)) 0))
         (previous   (getf (conversation-continuation conversation) :experiences))
         (references (getf continuation :references))
         (time       (get-universal-time)))
    (loop for row in (getf continuation :experiences)
          unless (member row previous :test #'equal)
            collect
            (let* ((sources (cons (list :kind ':conversation-range :conversation identifier
                                        :after after :through cutoff)
                                  (loop for reference in references
                                        when (member (getf reference :handle) (getf row :refs) :test #'equal)
                                          collect (list :kind ':reference :reference reference))))
                   (record  (list* ':experience-trace-recorded :id (make-identifier) :workspace workspace
                                   :time time :sources sources
                                   (loop for field in *continuation-experience-fields*
                                         append (list field (getf row field))))))
              (experience-trace->record (record->experience-trace record))))))

(-> experience-record-apply (knowledge-base list) null)
(defun experience-record-apply (base record)
  "Fold one flat trace into BASE, without counting duplicate publications."
  (let* ((trace (record->experience-trace record))
         (key   (list (experience-trace-workspace trace) (experience-trace-id trace)))
         (table (knowledge-base-experience-traces-table base)))
    (if-let ((prior (gethash key table)))
      (unless (equal (experience-trace->record prior) (experience-trace->record trace))
        (knowledge--fail ':conflicting-experience-trace (second key) "A trace ID names two different records."))
      (setf (gethash key table) trace)))
  nil)

(-> experience--record (configuration list) (integer 0))
(defun experience--record (configuration records)
  "Index the workspace's trace RECORDS atomically, returning the number added."
  (unless (proper-list-p records)
    (knowledge--fail ':invalid-experience-trace nil "The checkpoint trace list is malformed."))
  (knowledge-transact
   configuration
   (lambda (base)
     (let ((fresh     nil)
           (workspace (knowledge--workspace configuration))
           (seen      (make-hash-table :test #'equal))
           (table     (knowledge-base-experience-traces-table base)))
       (when (annealing-enabled-p configuration base)
         (dolist (record records)
           (let* ((trace (record->experience-trace record))
                  (key   (list (experience-trace-workspace trace) (experience-trace-id trace))))
             (when (equal (first key) workspace)
               (let ((prior (or (gethash key table) (gethash key seen))))
                 (cond
                   (prior
                    (unless (equal (experience-trace->record trace) (experience-trace->record prior))
                      (knowledge--fail ':conflicting-experience-trace (second key)
                                       "A trace ID names two different records.")))
                   (t
                    (setf (gethash key seen) trace)
                    (push record fresh))))))))
       (setf fresh (nreverse fresh))
       (values fresh (length fresh) (not (null fresh)))))))

(-> experience--recovery-segments
    (list &key (:recovered-p function) (:credited (option integer)) (:enabled-at (option timestamp)))
    list)
(defun experience--recovery-segments (segments &key recovered-p credited enabled-at)
  "Return the conversation chunks in SEGMENTS that can contain new review inputs.

SEGMENTS and the returned chunks are ordered from the oldest to the newest.
Search from the newest chunk back to the chunk that contains the sequence
CREDITED or to the newest chunk that satisfies RECOVERED-P. Return only the
newest chunk if neither exists. Leave out older chunks that were last written
before ENABLED-AT."
  (let* ((newest-first (reverse segments))
         (recovered    (find-if recovered-p newest-first))
         (boundary     (max (or credited 0)
                            (if recovered (conversation-chunk-start-sequence recovered) 0))))
    (nreverse
     (loop for segment in newest-first
           for newest-p = t then nil
           while (or newest-p (null enabled-at) (>= (file-write-date segment) enabled-at))
           collect segment
           until (or (zerop boundary) (<= (conversation-chunk-start-sequence segment) boundary))))))

(-> experience-recover-compactions (configuration conversation) (integer 0))
(defun experience-recover-compactions (configuration conversation)
  "Index new review inputs in CONVERSATION and return the number of new traces.

Read only the chunks written since the last credited turn. Resume each unchanged
chunk at the last successful byte position. Retry failed or interrupted writes
from that position. Replaced or shortened files restart from zero."
  (unless (knowledge-capture-p configuration)
    (return-from experience-recover-compactions 0))
  (let* ((pathname      (conversation-pathname conversation))
         (name          (namestring pathname))
         (workspace     (knowledge--workspace configuration))
         (ledger        (namestring (configuration-fact-path configuration)))
         (identifier    (conversation-identifier conversation))
         (recovery-lock (with-recursive-lock-held (*knowledge-lock*)
                          (or (gethash name *experience-recovery-locks*)
                              (setf (gethash name *experience-recovery-locks*)
                                    (make-lock "Autolith conversation recovery"))))))
    (with-lock-held (recovery-lock)
      (let ((base  (knowledge-base-read configuration))
            (count 0))
        (unless (annealing-enabled-p configuration base)
          (return-from experience-recover-compactions 0))
        (let* ((state        (annealing--state base workspace))
               (toggle-count (getf state :toggle-count 0)))
          (labels ((position-key (segment)
                     (list ledger workspace (namestring segment)))

                   (recovered-p (segment)
                     (with-recursive-lock-held (*knowledge-lock*)
                       (nth-value 1 (gethash (position-key segment) *experience-recovery-positions*))))

                   (check-enabled ()
                     (let ((current (knowledge-base-read configuration)))
                       (unless (and (knowledge-capture-p configuration)
                                    (annealing-enabled-p configuration current)
                                    (= toggle-count (getf (annealing--state current workspace) :toggle-count 0)))
                         (return-from experience-recover-compactions count))))

                   (recover-record (record)
                     (when (consp record)
                       (let* ((properties (rest record))
                              (turn-p     (and (eq (first record) ':provider)
                                               (getf (getf properties :metadata) :annealing-turn-p)))
                              (traces     (and (eq (first record) ':summary)
                                               (getf properties :experience-traces))))
                         (when (or turn-p traces)
                           (with-recursive-lock-held (*knowledge-lock*)
                             (check-enabled)
                             (when turn-p
                               (annealing-note-turn configuration :conversation identifier
                                                                  :sequence     (getf properties :seq)
                                                                  :now          (getf properties :time)))
                             (when traces
                               (incf count (experience--record configuration traces)))))))))
            (dolist (segment (experience--recovery-segments
                              (conversation-storage-pathnames pathname)
                              :recovered-p #'recovered-p
                              :credited    (rest (assoc identifier (getf state :completed-turns) :test #'equal))
                              :enabled-at  (getf state :enabled-at)))
              (let* ((status   (platform-path-status *platform* segment :follow-links-p t))
                     (key      (position-key segment))
                     (cached   (with-recursive-lock-held (*knowledge-lock*)
                                 (gethash key *experience-recovery-positions*)))
                     (identity (and status (platform-file-status-identity status)))
                     (size     (and status (platform-file-status-size status)))
                     (position (if (and status cached (equal identity (first cached)) (<= (second cached) size))
                                   (second cached)
                                   0)))
                (when (and status (/= position size))
                  (let ((next (log-map #'recover-record segment :start-position position)))
                    (with-recursive-lock-held (*knowledge-lock*)
                      (check-enabled)
                      (setf (gethash key *experience-recovery-positions*) (list identity next)))))))))
        count))))
