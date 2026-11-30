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


;;;; -- Durable Compaction Episodes --

(-> experience-tests--append-summary (conversation list) string)
(defun experience-tests--append-summary (conversation continuation)
  "Append CONTINUATION and return the expected episode identifier."
  (let ((cutoff (1- (conversation-next-sequence conversation))))
    (conversation-append-summary conversation continuation)
    (format nil "~A/~D" (conversation-identifier conversation) cutoff)))

(-> test-experience-compaction-recovery () null)
(defun test-experience-compaction-recovery ()
  "Exercise delayed indexing, failed-write retry, replay deduplication and carried evidence."
  (with-test-configuration (base root)
    (let* ((configuration                   (configuration-copy base :working-directory root))
           (conversation                    (conversation-create configuration))
           (workspace                       (knowledge--workspace configuration))
           (*experience-recovery-positions* (make-hash-table :test #'equal))
           (note                            (list :kind ':completed :text "The attempted operation succeeded." :refs nil))
           (continuation                    (make-continuation :intent "Complete the operation." :notes (list note)))
           (identifier                      nil))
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
        (dolist (invalid (list #() (coerce (append traces (list (first traces))) 'vector)))
          (setf (gethash "experiences" submission) invalid)
          (test-assert (null (continuation-submission (json-encode submission) (list reference)))
                       "explicit empty or oversized experience arrays are rejected")))
      (setf identifier (experience-tests--append-summary conversation continuation))
      (test-assert (zerop (hash-table-count
                           (knowledge-base-experiences-table (knowledge-base-read configuration))))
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
      (test-assert (= 1 (experience-recover-compactions configuration conversation))
                   "the durable summary recovers the episode after the failed write")
      (let* ((snapshot (knowledge-base-read configuration))
             (key      (list workspace identifier))
             (episode  (gethash key (knowledge-base-experiences-table snapshot)))
             (revision (knowledge-base-revision snapshot)))
        (test-assert (and (equal workspace (getf episode :workspace))
                          (equal (getf episode :conversation) (conversation-identifier conversation))
                          (equal (getf (getf episode :continuation) :notes) (list note)))
                     "the episode retains goal, scope and outcome")
        (test-assert (and (= 7 (length (getf episode :traces)))
                          (every (lambda (trace)
                                   (and (equal identifier (getf trace :episode))
                                        (equal '("fresh") (getf trace :refs))
                                        (= 1 (length (getf trace :references)))))
                                 (getf episode :traces)))
                     "seven traces share one episode identity and retain their supporting passage")
        (clrhash *experience-recovery-positions*)
        (experience-recover-compactions configuration (conversation-load (conversation-pathname conversation)))
        (let* ((replayed (knowledge-tests--reread configuration))
               (episodes (knowledge-base-experiences-table replayed)))
          (test-assert (and (= revision (knowledge-base-revision replayed))
                            (= 1 (hash-table-count episodes))
                            (= 7 (length (getf (gethash key episodes) :traces))))
                       "replay does not append another record or count the same episode twice"))
        (conversation-append-user-message conversation "Continue the same work.")
        (let ((latest-id (experience-tests--append-summary conversation continuation)))
          (experience-recover-compactions configuration conversation)
          (let* ((episodes (knowledge-base-experiences-table (knowledge-tests--reread configuration)))
                 (latest   (gethash (list workspace latest-id) episodes)))
            (test-assert (and (= 2 (hash-table-count episodes))
                              (gethash key episodes)
                              (null (getf (getf latest :continuation) :notes))
                              (= 1 (length (getf latest :traces)))
                              (every (lambda (trace) (equal "" (getf trace :outcomes)))
                                     (getf latest :traces)))
                         "a later checkpoint has its own identity without repeating carried outcomes")
            (test-assert (= 1 (hash-table-count (knowledge-base-experiences-table snapshot)))
                         "new episodes do not mutate an earlier knowledge snapshot"))))))
  nil)
