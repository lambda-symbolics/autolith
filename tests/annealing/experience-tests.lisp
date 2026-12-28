(in-package #:autolith)

;;;; -- Trace Records --

(-> test-experience-trace-record () null)
(defun test-experience-trace-record ()
  "Test that a trace record preserves the narrative and provenance across conversion."
  (let* ((origin    '(:kind :conversation-range :conversation "builder" :after 5 :through 19))
         (reference '(:kind :reference
                      :reference (:kind :tool-result :handle "proof" :label "The build report"
                                  :conversation "worker" :sequence 11 :call-id "build")))
         (record    (list :experience-trace-recorded :id "opaque/id" :workspace "/workspace/" :time 4010000000
                          :goal "Build the tool." :circumstances "The old cache was warm."
                          :approaches "I ran the incremental build." :corrections "I removed one stale object."
                          :outcomes "The build took 18 seconds." :uncertainty "The clean build was not timed."
                          :sources (list origin reference)))
         (trace     (record->experience-trace record))
         (encoded   (experience-trace->record trace)))
    (test-assert (and (typep trace 'experience-trace) (equal encoded record))
                 "portable conversion retains the trace ID, narrative and cited record")
    (setf (getf (rest encoded) :sources) nil)
    (test-assert (equal (experience-trace->record trace) record)
                 "editing a returned record does not change the trace object")
    (setf (getf (rest encoded) :sources) (list origin))
    (test-assert (equal (experience-trace-sources (record->experience-trace encoded)) (list origin))
                 "the origin alone is valid provenance without a resolved citation")
    (dolist (sources (list nil
                           (list reference)
                           (list '(:kind :conversation-range :conversation "builder" :after 20 :through 19))
                           (list origin '(:kind :reference
                                          :reference (:handle "truncated" :kind :tool-result :label "Missing sequence"
                                                      :conversation "worker")))))
      (setf (getf (rest encoded) :sources) sources)
      (test-assert (and (not (experience-trace-record-valid-p encoded))
                        (handler-case (progn (record->experience-trace encoded) nil)
                          (knowledge-error () t)))
                   "invalid sources are rejected at the portable record boundary")))
  nil)


;;;; -- Durable Compaction Traces --

(-> experience-tests--record (configuration string string &key (:time timestamp)) list)
(defun experience-tests--record (configuration id goal &key (time (get-universal-time)))
  "Return a flat trace fixture scoped to CONFIGURATION."
  (list :experience-trace-recorded :id id :workspace (knowledge--workspace configuration)
        :time time :goal goal :circumstances "" :approaches "" :corrections ""
        :outcomes "" :uncertainty ""
        :sources (list (list :kind ':conversation-range :conversation "fixture" :after 0 :through 1))))

(-> test-experience-recovery-chunks () null)
(defun test-experience-recovery-chunks ()
  "Test that the recovery only reads the chunks written since the last credited turn."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let* ((starts   '(1 50 100 150))
           (segments (loop for start in starts
                           for segment = (conversation-chunk-pathname (merge-pathnames "history" root) start)
                           do (test-write-text segment "chunk")
                           collect segment)))
      (loop for (expected credited recovered enabled-at)
              in (list '((150))
                       '((100 150) 120)
                       '((100 150) 100)
                       '((150) 170)
                       '((50 100 150) nil 50)
                       '((100 150) 60 100)
                       '((1 50 100 150) 10)
                       (list '(150) 10 nil (+ (get-universal-time) 3600)))
            do (test-assert
                (equal expected
                       (mapcar #'conversation-chunk-start-sequence
                               (experience--recovery-segments
                                segments
                                :recovered-p (lambda (segment)
                                               (eql recovered (conversation-chunk-start-sequence segment)))
                                :credited    credited
                                :enabled-at  enabled-at)))
                (format nil "Chunks for the credited turn ~S, the recovered chunk ~S and the start time ~S"
                        credited recovered enabled-at)))))
  nil)

(-> test-experience-compaction-recovery () null)
(defun test-experience-compaction-recovery ()
  "Exercise delayed indexing, failed-write retry, replay deduplication and carried evidence."
  (with-test-configuration (base root)
    (let* ((configuration                   (configuration-copy base :working-directory root :annealing-p t))
           (conversation                    (conversation-create configuration))
           (workspace                       (knowledge--workspace configuration))
           (*experience-recovery-positions* (make-hash-table :test #'equal))
           (*annealing-base-turns*          3)
           (note                            (list :kind ':completed :text "The attempted operation succeeded." :refs nil))
           (continuation                    (make-continuation :intent "Complete the operation." :notes (list note)))
           (records                         nil))
      (conversation-append-user-message conversation "Perform the operation.")
      (let* ((reference  (list :handle "fresh" :kind ':record :label "fresh work"
                               :conversation (conversation-identifier conversation)
                               :sequence     (1- (conversation-next-sequence conversation))))
             (traces     (loop for index from 1 to 7
                               collect (json-object "goal" (format nil "Attempt ~D" index)
                                                    "circumstances" "Fresh task input."
                                                    "approaches" "A bounded attempt." "corrections" ""
                                                    "outcomes" "The operation succeeded." "uncertainty" ""
                                                    "refs" (json-array "fresh"))))
             (submission (json-object "intent" "Complete the operation."
                                      "notes" (json-array (json-object "kind" "completed"
                                                                       "text" (getf note :text) "refs" #()))
                                      "next" "" "next_refs" #()
                                      "experiences" (coerce traces 'vector))))
        (setf continuation (continuation-submission (json-encode submission) (list reference)))
        (test-assert (and continuation (= 7 (length (getf continuation :experiences))))
                     "one compaction submission accepts seven distinct bounded experiences")
        (setf (gethash "experiences" submission) #())
        (let ((empty (continuation-submission (json-encode submission) (list reference))))
          (test-assert (and empty (null (getf empty :experiences)))
                       "an explicit empty submission records no new experience"))
        (dolist (change (list (list "refs" (json-array "unknown"))
                              (list "goal" 42)))
          (let ((invalid (alexandria:copy-hash-table (first traces))))
            (setf (gethash (first change) invalid) (second change)
                  (gethash "experiences" submission) (vector invalid (second traces)))
            (multiple-value-bind (checkpoint problem omissions)
                (continuation-submission (json-encode submission) (list reference))
              (test-assert (and (continuation-p checkpoint) (null problem) omissions
                                (equal (getf checkpoint :notes) (getf continuation :notes))
                                (= 1 (length (getf checkpoint :experiences)))
                                (equal (getf (first (getf checkpoint :experiences)) :goal) "Attempt 2"))
                           "invalid ancillary experience is diagnosed without losing the checkpoint or a valid trace"))))
        (setf (gethash "experiences" submission) (coerce (append traces (list (first traces))) 'vector))
        (multiple-value-bind (checkpoint problem omissions)
            (continuation-submission (json-encode submission) (list reference))
          (test-assert (and (continuation-p checkpoint) (null problem) omissions
                            (= 7 (length (getf checkpoint :experiences))))
                       "the trace count is bounded without rejecting the checkpoint")))
      (conversation-append-provider-metadata conversation '(:response-id "earlier-response"))
      (setf records (getf (rest (conversation-append-summary conversation continuation :workspace workspace))
                          :experience-traces))
      (test-assert (zerop (hash-table-count
                           (knowledge-base-experience-traces-table (knowledge-base-read configuration))))
                   "compaction publication does not depend on a knowledge-log write")
      (test-call-with-function-replacements
       (list (list 'experience--record
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     (error 'simple-error :format-control "Simulated indexing outage."))))
       (lambda ()
         (test-assert
          (handler-case (progn (experience-recover-compactions configuration conversation) nil)
            (simple-error () t))
          "an indexing failure is observable for independent retry")))
      (test-assert (= 7 (experience-recover-compactions configuration conversation))
                   "the durable summary recovers seven traces after the failed write")
      (let* ((snapshot (knowledge-base-read configuration))
             (table    (knowledge-base-experience-traces-table snapshot))
             (revision (knowledge-base-revision snapshot)))
        (test-assert (and (= 7 (length records) (hash-table-count table))
                          (every (lambda (record)
                                   (let* ((key   (list workspace (getf (rest record) :id)))
                                          (trace (gethash key table)))
                                     (and trace (equal record (experience-trace->record trace))
                                          (equal (conversation-identifier conversation)
                                                 (getf (first (experience-trace-sources trace)) :conversation))
                                          (equal "fresh" (getf (getf (second (experience-trace-sources trace))
                                                                     :reference) :handle)))))
                                 records))
                     "the store retains seven separate identities, narratives and references")
        (clrhash *experience-recovery-positions*)
        (test-assert (zerop (experience-recover-compactions configuration
                                                            (conversation-load (conversation-pathname conversation))))
                     "replaying the checkpoint reports no new traces")
        (let ((replayed (knowledge-tests--reread configuration)))
          (test-assert (and (= revision (knowledge-base-revision replayed))
                            (= 7 (hash-table-count (knowledge-base-experience-traces-table replayed))))
                       "replay does not append another record or count the same trace twice"))
        (procedure-define configuration "amount" "(lambda nil \"Return an amount.\" 1)")
        (conversation-append-user-message conversation "Continue the same work.")
        (loop for index from 1 to 3
              do (conversation-append-provider-metadata
                  conversation (list :response-id (format nil "response-~D" index) :annealing-turn-p t)))
        (let ((map-log       (symbol-function 'log-map))
              (interrupted-p nil))
          (flet ((scan (visit pathname &rest arguments)
                   (if (equal pathname (conversation-log-pathname conversation))
                       (apply map-log
                              (lambda (record)
                                (if (and (not interrupted-p) (eq (first record) ':provider)
                                         (getf (getf (rest record) :metadata) :annealing-turn-p))
                                    (progn
                                      (setf interrupted-p t (config :annealing-p configuration) nil)
                                      (annealing-sync configuration)
                                      (unwind-protect
                                           (funcall visit record)
                                        (setf (config :annealing-p configuration) t)
                                        (annealing-sync configuration)))
                                    (funcall visit record)))
                              pathname arguments)
                       (apply map-log visit pathname arguments))))
            (test-call-with-function-replacements
             (list (list 'log-map #'scan))
             (lambda () (experience-recover-compactions configuration conversation))))
          (test-assert interrupted-p "recovery encounters a disable before applying the first provider credit"))
        (experience-recover-compactions configuration conversation)
        (let ((object (first (getf (annealing-snapshot configuration :force-p t) :objects))))
          (test-assert (and (equal "amount" (getf object :id))
                            (= 3 (getf (getf object :metadata) :turns)))
                       "Three model responses make the procedure due before compaction."))
        (conversation-append-provider-metadata conversation '(:response-id "checkpoint" :compaction t))
        (conversation-append-provider-metadata conversation '(:response-id "refused" :annealing-turn-p nil))
        (let ((carried (conversation-append-summary conversation continuation :workspace workspace)))
          (test-assert (and (null (getf (rest carried) :experience-traces))
                            (zerop (experience-recover-compactions configuration conversation)))
                       "A compaction recovers no traces from a summary without experiences."))
        (let* ((object   (first (getf (annealing-snapshot configuration :force-p t) :objects)))
               (revision (knowledge-base-revision (knowledge-base-read configuration))))
          (test-assert (= 3 (getf (getf object :metadata) :turns))
                       "Compaction and refused responses add no credit.")
          (clrhash *experience-recovery-positions*)
          (experience-recover-compactions configuration (conversation-load (conversation-pathname conversation)))
          (test-assert (= revision (knowledge-base-revision (knowledge-tests--reread configuration)))
                       "Replay adds no credit again.")))))
  nil)
