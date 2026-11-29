(in-package #:autolith)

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

(-> experience-record-compaction
    (configuration conversation list &key (:cutoff (option (integer 0))))
    (option list))
(defun experience-record-compaction (configuration conversation continuation &key cutoff)
  "Index a successful durable compaction of CONVERSATION, returning its episode.

Only published envelopes are eligible. CONTINUATION and CUTOFF identify the
checkpoint to retry, so retrying after a failed write preserves its exact evidence."
  (unless (annealing-enabled-p configuration)
    (return-from experience-record-compaction nil))
  (experience-recover-compactions configuration conversation)
  (let ((base      (knowledge-base-read configuration))
        (workspace (knowledge--workspace configuration))
        (found     nil))
    (maphash
     (lambda (key episode)
       (when (and (equal (first key) workspace)
                  (equal (getf episode :conversation) (conversation-identifier conversation))
                  (or (null cutoff) (= cutoff (getf episode :cutoff)))
                  (equal (getf (getf episode :continuation) :intent)
                         (getf continuation :intent))
                  (or (null found) (> (getf episode :cutoff) (getf found :cutoff))))
         (setf found episode)))
     (knowledge-base-experiences-table base))
    (copy-tree found)))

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
