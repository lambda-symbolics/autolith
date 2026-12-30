(in-package #:autolith)

;;;; -- Annealing Publication Boundaries --

(-> test-annealing-empty-review () null)
(defun test-annealing-empty-review ()
  "Test review triggers and durable publication of pending traces alongside a range."
  (with-test-configuration (configuration)
    (setf (config :annealing-p configuration) t)
    (let ((*annealing-jobs*     (make-hash-table :test #'equal))
          (*annealing-progress* (make-hash-table :test #'equal))
          (conversation         (conversation-create configuration)))
      (test-assert (null (annealing-start configuration :force-p t :conversation conversation))
                   "An empty conversation has no background review to start.")
      (procedure-define configuration "unused" "(lambda nil \"Return a value.\" 1)")
      (conversation-append-user-message conversation "Finish the task.")
      (test-assert (null (annealing-snapshot configuration :conversation conversation))
                   "A lone user message does not trigger an automatic range review.")
      (let ((stale (annealing-snapshot configuration :force-p t :conversation conversation)))
        (experience--record configuration
                            (list (experience-tests--record configuration "manual/1" "Finish the task.")))
        (let* ((pending (annealing-snapshot configuration :force-p t :conversation conversation))
               (range   (getf pending :manual-range))
               (ids     (annealing--selected-trace-ids pending)))
          (test-assert (and range (equal range (getf stale :manual-range))
                            (equal (cons "manual/1" (annealing--selected-trace-ids stale)) ids)
                            (null (getf pending :objects))
                            (eq ':published (annealing-publish configuration pending nil)))
                       "Manual review selects both evidence sources without making immature objects due.")
          (test-assert (eq ':conflict (annealing-publish configuration stale nil))
                       "A concurrent publication prevents a stale range review from publishing.")
          (knowledge-tests--reread configuration)
          (test-assert (null (annealing-snapshot configuration :force-p t :conversation conversation))
                       "The trace and range are both consumed after replay.")
          (conversation-append-user-message conversation "Check the next task.")
          (let ((next (getf (annealing-snapshot configuration :force-p t :conversation conversation) :manual-range)))
            (test-assert (and next (= (getf range :through) (getf next :after))
                              (= (1+ (getf range :through)) (getf next :through)))
                         "The next range starts after the last reviewed sequence."))))))
  (with-test-configuration (configuration)
    (setf (config :annealing-p configuration) t)
    (let ((conversation                            (conversation-create configuration))
          (*annealing-conversation-turn-threshold* 2)
          (*annealing-base-turns*                  1)
          (scheduled                               nil))
      (conversation-append-user-message conversation "Complete the repeated work.")
      (conversation-append-provider-metadata conversation '(:response-id "first" :annealing-turn-p t))
      (experience--record configuration
                          (list (experience-tests--record configuration "discovery/1" "Complete the repeated work.")))
      (test-assert (null (annealing-snapshot configuration :conversation conversation))
                   "One completed model turn is below the discovery threshold.")
      (conversation-append-provider-metadata conversation '(:response-id "second" :annealing-turn-p t))
      (test-call-with-function-replacements
       (list (list 'annealing--submit
                   (lambda (configuration snapshot &key workspace preparation now observer)
                     (declare (ignore configuration workspace preparation now observer))
                     (setf scheduled snapshot)
                     nil)))
       (lambda () (annealing-prepare configuration conversation)))
      (test-assert (and (getf scheduled :manual-range) (null (getf scheduled :objects))
                        (= 2 (length (annealing--selected-trace-ids scheduled)))
                        (eq ':published (annealing-publish configuration scheduled nil)))
                   "Ordinary requests schedule discovery alongside a pending trace below the threshold.")
      (knowledge-tests--reread configuration)
      (test-assert (null (annealing-snapshot configuration :force-p t :conversation conversation))
                   "Both inputs to discovery are consumed after replay.")
      (procedure-define configuration "amount" "(lambda nil \"Return a value.\" 1)")
      (conversation-append-provider-metadata conversation '(:response-id "third" :annealing-turn-p t))
      (experience-recover-compactions configuration conversation)
      (dotimes (index (+ 2 *annealing-object-limit*))
        (procedure-define configuration (format nil "backlog-~D" index) "(lambda nil \"Return a value.\" 1)"))
      (annealing-note-turn configuration :conversation "prior-work" :sequence 1)
      (setf scheduled nil)
      (test-call-with-function-replacements
       (list (list 'annealing--submit
                   (lambda (configuration snapshot &key workspace preparation now observer)
                     (declare (ignore configuration workspace preparation now observer))
                     (setf scheduled snapshot)
                     nil)))
       (lambda ()
         (annealing-prepare configuration conversation)
         (test-assert (null scheduled) "A mature backlog and a one-turn range do not submit a review.")
         (experience--record configuration
                             (list (experience-tests--record configuration "due/1" "Review the completed work.")))
         (annealing-prepare configuration conversation)
         (test-assert (null scheduled) "One stored trace and a one-turn range do not submit a mature backlog.")
         (annealing-start configuration :force-p t :conversation conversation)
         (test-assert (and (getf scheduled :manual-range)
                           (member "due/1" (annealing--selected-trace-ids scheduled) :test #'equal)
                           (= *annealing-object-limit* (length (getf scheduled :objects))))
                      "A forced review can submit the same sparse evidence and mature backlog.")
         (setf scheduled nil)
         (conversation-append-provider-metadata conversation '(:response-id "fourth" :annealing-turn-p t))
         (annealing-prepare configuration conversation)))
      (let* ((snapshot scheduled)
             (evidence (annealing--selected-trace-ids snapshot))
             (decisions
               (annealing--decisions
                `(:object ("decisions" (:array
                                        (:object ("id" "amount") ("kind" "procedure") ("action" "retain")
                                         ("source" "") ("supported" t)
                                          ("reason" "The reviewed turns support retention.")
                                          ("evidence" (:array ,@evidence))))))
                 snapshot)))
        (test-assert (and (getf snapshot :manual-range)
                          (= 2 (length evidence))
                          (equal "amount" (getf (first (getf snapshot :objects)) :id))
                          (= *annealing-object-limit* (length (getf snapshot :objects)))
                          (eq ':published (annealing-publish configuration snapshot decisions)))
                     "At the range threshold the scheduler admits the pending trace and the mature backlog.")
        (test-assert (= 2 (getf (annealing--object-state
                                 (annealing--state (knowledge-tests--reread configuration)
                                                   (knowledge--workspace configuration)) "amount") :age))
                     "Supported range evidence increases procedure age."))))
  nil)

(-> annealing-tests--credit-turns (configuration string (integer 0)) null)
(defun annealing-tests--credit-turns (configuration conversation turns)
  "Credit TURNS model responses in CONVERSATION after the responses credited before."
  (let* ((state     (annealing--state (knowledge-base-read configuration)
                                      (knowledge--workspace configuration)))
         (positions (getf state :completed-turns))
         (last      (or (rest (assoc conversation positions :test #'equal)) 0)))
    (loop for sequence from (1+ last) repeat turns
          do (annealing-note-turn configuration :conversation conversation :sequence sequence)))
  nil)

(-> test-annealing-forced-submission () null)
(defun test-annealing-forced-submission ()
  "Test that a review can gather evidence but only a valid native submission publishes it."
  (with-test-configuration (base root)
    (let* ((configuration
             (configuration-copy base :working-directory root :annealing-p t
                                      :model "gpt-5.6-luna" :reasoning-effort "xhigh"))
           (routes       nil)
           (conversation (conversation-create configuration))
           (identifier   (conversation-identifier conversation))
           (message      "The incremental build finished in 18 seconds.")
           (file-text    "The full build finished in 92 seconds.")
           (record       (nth-value 1 (conversation-append-user-message conversation message)))
           (sequence     (getf (rest record) :seq))
           (uri          (format nil "channel:id/~A" identifier))
           (reference    (continuation--reference ':message "Measured build time"
                                                  (list :conversation identifier :sequence sequence)))
           (trace        (experience-tests--record configuration "build/1" "Review the build timings."))
           (now          (getf (rest trace) :time))
           (arguments    "{\"decisions\":[]}"))
      (setf (getf (rest trace) :sources)
            (list (list :kind ':conversation-range :conversation identifier :after 0 :through sequence)
                  (list :kind ':reference :reference reference)))
      (world-register-conversation configuration conversation)
      (with-open-file (stream (merge-pathnames "build-report.txt" root) :direction :output)
        (write-line file-text stream))
      (experience--record configuration (list trace))
      (procedure-define configuration "timing" "(lambda nil \"Return a measured duration.\" 18)")
      (annealing-tests--credit-turns configuration identifier *annealing-base-turns*)
      (let ((snapshot (annealing-snapshot configuration :force-p t :now now)))
        (labels ((submit (identifier source)
                   (agent-test-direct-call :call-id identifier :namespace "annealing"
                                           :name "submit" :arguments source))

                 (read-evidence (identifier arguments)
                   (agent-test-result
                    identifier
                    (list (agent-test-direct-call :call-id identifier :namespace "resource"
                                                  :name "read" :arguments (json-encode arguments)))
                    :usage (json-object "input_tokens" 15000 "output_tokens" 1)))

                 (review (scripted &optional (selection ""))
                   (let ((stream-turn (symbol-function 'provider-stream-turn)))
                     (setf routes nil)
                     ;; Restricted frame requests still run the background scheduler hook.
                     (test-call-with-function-replacements
                      (list (list 'annealing-start (constantly nil))
                            (list 'rlm--environment
                                  (lambda ()
                                    (error 'rlm-inference-error :message "The review used an ambient provider.")))
                            (list 'rlm--environment-registry
                                  (lambda ()
                                    (error 'rlm-inference-error :message "The review used an ambient tool registry.")))
                            (list 'provider-stream-turn
                                  (lambda (provider conversation &rest arguments)
                                    (let ((route (provider-configuration provider)))
                                      (pushnew (list (provider-registration-name (model-provider-registration provider))
                                                     (config :model route)
                                                     (config :reasoning-effort route))
                                               routes :test #'equal))
                                    (apply stream-turn scripted conversation arguments))))
                      (lambda ()
                        (annealing-review (configuration-copy configuration :annealing-model selection) snapshot)))))

                 (rejected (results)
                   (let* ((failure  (make-condition 'provider-error :message "The scripted review stopped."))
                          (provider (make-instance 'scripted-provider
                                                   :results (append results (list failure))))
                          (failed-p (handler-case (progn (review provider) nil)
                                      (provider-error (condition) (eq condition failure)))))
                     (test-assert failed-p "invalid submissions do not publish a review")
                     (test-assert (annealing-snapshot configuration :force-p t :now now)
                                  "a rejected review leaves the trace pending")
                     provider)))
          (let* ((provider
                   (rejected
                    (list (agent-test-result "plain" (list (agent-test-message arguments)))
                          (agent-test-result "fenced"
                                             (list (agent-test-message (format nil "```json~%~A~%```" arguments))))
                          (agent-test-result "trailing"
                                             (list (submit "not-replayable" (concatenate 'string arguments " {}")))))))
                 (history (first (scripted-provider-input-snapshots provider))))
            (test-assert (and (eq (item-role (first (last history))) ':user)
                              (notany #'function-call-output-item-p history))
                         "a text-only response is followed by a user repair message"))
          (test-assert (equal routes (list (list (configuration-model-provider-name configuration)
                                                "gpt-5.6-luna" "xhigh")))
                       "an unset annealing model uses the main model, provider and effort")
          (let* ((provider
                   (rejected
                    (list (agent-test-result "mixed"
                                             (list (submit "repeated" arguments)
                                                   (agent-test-direct-call :call-id "wrong" :name "submit"
                                                                           :arguments arguments)))
                          (agent-test-result "multiple"
                                             (list (submit "repeated" arguments) (submit "second" arguments)))
                          (agent-test-result "schema"
                                             (list (submit "wrong-type" "{\"decisions\":false}"))))))
                 (history (first (scripted-provider-input-snapshots provider)))
                 (calls   (remove-if-not #'function-call-item-p history))
                 (outputs (remove-if-not #'function-call-output-item-p history)))
            (test-assert
             (and (= 5 (length calls) (length outputs))
                  (equal (mapcar (lambda (call) (json-get call "call_id")) calls)
                         (mapcar (lambda (output) (json-get output "call_id")) outputs))
                  (= 5 (length (remove-duplicates calls :key (lambda (call) (json-get call "call_id"))
                                                       :test #'equal))))
             "rejected calls receive one output each after repeated identifiers are reconciled"))
          (let* ((unfinished       (submit "unfinished" arguments))
                 (read-identifiers (cons "read-citation"
                                         (loop for index below 11
                                               collect (format nil "read-workspace-~D" index))))
                 (mixed-decisions  (json-encode
                                    (json-object
                                     "decisions"
                                     (vector 7
                                             (json-object "id" "timing" "kind" "procedure" "action" "retain"
                                                          "source" 18 "supported" t "reason" "Malformed source."
                                                          "evidence" (vector "build/1"))
                                             (json-object "id" "timing" "kind" "procedure" "action" "retain"
                                                          "source" "" "supported" t "reason" "Reuse the observed timing."
                                                          "evidence" (vector "build/1"))))))
                 (provider
                   (make-instance
                    'scripted-provider
                    :results
                    (append
                     (list (read-evidence "read-citation" (json-object "uri" uri
                                                                      "start-sequence" sequence
                                                                      "record-count" 1)))
                     (loop for identifier in (rest read-identifiers)
                           collect (read-evidence identifier (json-object "uri" "workspace:build-report.txt"
                                                                          "start-line" 1 "line-count" 1)))
                     (list (agent-test-result "unfinished" (list unfinished))
                           (agent-test-result "accepted" (list (submit "accepted" mixed-decisions))))))))
            (setf (gethash "status" unfinished) "incomplete")
            (multiple-value-bind (status accepted)
                (review provider "anthropic/claude-haiku-4-5-20251001")
              (test-assert (and (eq status ':published) (= 1 (length accepted))
                                (equal "timing" (getf (first accepted) :id))
                                (getf (first accepted) :supported-p))
                           "A native submission publishes its valid row despite malformed siblings after twelve evidence reads."))
            (test-assert (equal routes '(("anthropic" "claude-haiku-4-5-20251001" "medium")))
                         "annealing requests use the selected provider and a supported effort")
            (let* ((history (first (scripted-provider-input-snapshots provider)))
                   (calls   (remove-if-not #'function-call-item-p history))
                   (outputs (remove-if-not #'function-call-output-item-p history)))
              (test-assert
               (and (every (lambda (choice) (eq choice ':auto)) (scripted-provider-tool-choices provider))
                    (equal (mapcar (lambda (call) (json-get call "call_id")) calls) read-identifiers)
                    (equal (mapcar (lambda (output) (json-get output "call_id")) outputs) read-identifiers)
                    (search message (json-encode (first outputs)))
                    (search file-text (json-encode (second outputs)))
                    (null (annealing-snapshot configuration :force-p t :now now)))
               "evidence reads reach the reviewer, and only the valid retry consumes the trace")))))))
  nil)

(-> test-annealing-pending-and-conflict () null)
(defun test-annealing-pending-and-conflict ()
  "Exercise bounded trace selection, no-change consumption, and stale-source conflicts."
  (with-test-configuration (base root)
    (let* ((configuration                          (configuration-copy base :working-directory root :annealing-p t))
           (*annealing-trace-threshold*            15)
           (*annealing-cold-start-trace-threshold* 5)
           (*annealing-trace-limit*                14)
           (*annealing-base-turns*                 1)
           (now                                    (get-universal-time)))
      (experience--record configuration
                          (loop for index from 1 to 4
                                collect (experience-tests--record configuration (format nil "trace-~2,'0D" index)
                                                                   "Finish the task." :time now)))
      (test-assert (null (annealing-snapshot configuration :now now))
                   "four pending traces do not trigger a cold-start review")
      (experience--record configuration (list (experience-tests--record configuration "trace-05" "Reuse an approach." :time now)))
      (test-assert (= 5 (length (getf (annealing-snapshot configuration :now now) :traces)))
                   "five pending traces trigger review without active workspace definitions")
      (procedure-define configuration "amount" "(lambda nil \"Return an amount.\" 1)")
      (annealing-note-turn configuration :conversation "prior-work" :sequence 1)
      (test-assert (null (annealing-snapshot configuration :now now))
                   "A mature procedure does not turn a cold-start-sized batch into a regular batch.")
      (experience--record configuration
                          (loop for index from 6 to 14
                                collect (experience-tests--record configuration (format nil "trace-~2,'0D" index)
                                                                   "Finish the task." :time now)))
      (test-assert (null (annealing-snapshot configuration :now now))
                   "fourteen pending traces do not trigger review with an active workspace definition")
      (experience--record configuration (list (experience-tests--record configuration "trace-15" "Another attempt." :time now)))
      (let ((snapshot (annealing-snapshot configuration :now now)))
        (test-assert (and (= 14 (length (getf snapshot :traces)))
                          (equal '((:procedure "amount")) (mapcar #'annealing--key (getf snapshot :objects))))
                     "At the normal trace threshold, the bounded batch includes the mature procedure.")
        (test-assert (eq ':invalid-review
                         (knowledge-tests--error-code
                           (lambda () (annealing-publish configuration snapshot
                                                 '((:id "amount" :kind :procedure :action "retain"
                                                    :evidence ("trace-15")))))))
                     "a decision cannot cite a trace outside the selection")
        (test-assert (eq ':published (annealing-publish configuration snapshot nil :now now))
                     "a review with no decisions publishes successfully")
        (let* ((pending  (annealing-snapshot configuration :force-p t :now now))
               (ids      (mapcar (lambda (item) (getf item :id)) (getf pending :traces)))
               (revision (knowledge-base-revision (knowledge-base-read configuration))))
          (test-assert (and (equal ids '("trace-15"))
                            (eq ':conflict (annealing-publish configuration snapshot nil :now now))
                            (= revision (knowledge-base-revision (knowledge-base-read configuration))))
                       "a no-change review consumes its whole selection and stale review cannot append")))
      (let ((snapshot (annealing-snapshot configuration :force-p t :now now)))
        (procedure-define configuration "amount" "(lambda nil \"Return an amount.\" 2)")
        (test-assert
         (eq ':conflict
             (annealing-publish configuration snapshot
                                '((:id "amount" :kind :procedure :action "retain" :reason "Keep the observed behavior."))
                                :now now))
         "a concurrently changed source revision rejects the stale review")
        (test-assert (equal "trace-15" (getf (first (getf (annealing-snapshot configuration :force-p t :now now)
                                                         :traces)) :id))
                     "conflicting publication preserves the pending trace"))))
  nil)

(-> test-annealing-due-lifecycle () null)
(defun test-annealing-due-lifecycle ()
  "Test that turn credit and redefinition age survive review and replay."
  (with-test-configuration (configuration)
    (let ((workspace (knowledge--workspace configuration))
          (source    "(lambda nil \"Return a value.\" 1)"))
      (flet ((turn (sequence time)
               "Record one response, possibly older than the last definition."
               (list :annealing-turn :workspace workspace :conversation "sample" :sequence sequence :time time))

             (compare-batch (&rest records)
               "Compare the complete ordered review state after an append and a cold replay."
               (let* ((before (annealing--state (knowledge-base-read configuration) workspace))
                      (saved  (copy-tree before)))
                 (knowledge-transact configuration
                                     (lambda (base)
                                       (declare (ignore base))
                                       (values records nil t)))
                 (let ((after (annealing--state (knowledge-base-read configuration) workspace)))
                   (test-assert (equal before saved) "An append leaves the prior snapshot untouched.")
                   (test-assert (equal after (annealing--state (knowledge-tests--reread configuration) workspace))
                                "Cold and incremental credit agree, including object order.")
                   after))))
        (compare-batch (procedure--definition-record workspace "early" source :now 10)
                       (procedure--definition-record workspace "later" source :now 20))
        (compare-batch (turn 1 10) (turn 2 19) (turn 2 20) (turn 3 20) (turn 4 21))
        (let* ((state  (compare-batch (turn 5 15) (turn 6 10)))
               (review (copy-list (annealing--object-state state "later"))))
          (setf (getf review :turns) 0
                (getf review :reviewed-at) 22)
          (compare-batch (list :annealing-reviewed :workspace workspace :time 22
                               :traces nil :objects (list review))
                         (turn 7 15) (turn 8 16)))
        (compare-batch (turn 9 23) (procedure--retirement-record workspace "later" 24)
                       (turn 10 24) (turn 11 25)))))
  (with-test-configuration (base root)
    (let* ((configuration          (configuration-copy base :working-directory root :annealing-p t))
           (workspace              (knowledge--workspace configuration))
           (conversation           (conversation-identifier (conversation-create configuration)))
           (*annealing-base-turns* 7))
      (flet ((credit (turns)
               "Credit TURNS model responses in the fixture conversation."
               (annealing-tests--credit-turns configuration conversation turns))

             (metadata ()
               "Read the procedure review metadata from the durable log."
               (annealing--object-state (annealing--state (knowledge-tests--reread configuration) workspace)
                                        "amount"))

             (retain ()
               "Publish supported retention of the due procedure."
               (test-assert
                (eq ':published
                     (annealing-publish configuration (annealing-snapshot configuration :force-p t)
                                       (list (list :id "amount" :kind ':procedure :action "retain" :supported-p t
                                                   :reason "Observed successful behavior."))))
                "Supported retention publishes the due procedure.")))
        (procedure-define configuration "amount" "(lambda nil \"Return an amount.\" 1)")
        (credit 6)
        (test-assert (null (annealing-snapshot configuration :force-p t)) "Six turns are below the age-one threshold.")
        (credit 1)
        (let ((snapshot (annealing-snapshot configuration :force-p t)))
          (test-assert (and (null (getf snapshot :traces)) (= 1 (length (getf snapshot :objects))))
                       "Manual review can select a mature procedure without traces.")
          (credit 2)
          (test-assert (eq ':published
                           (annealing-publish configuration snapshot
                                              (list (list :id "amount" :kind ':procedure :action "retain" :supported-p t
                                                          :reason "Observed successful behavior."))))
                       "turns during review do not invalidate the snapshot"))
        (let ((object (metadata)))
          (test-assert (and (= 2 (getf object :age)) (= 2 (getf object :turns)))
                       "supported retention increases age and preserves turns added after the snapshot"))
        (credit 11)
        (test-assert (null (annealing-snapshot configuration :force-p t)) "Thirteen turns are below the age-two threshold.")
        (credit 1)
        (test-assert (= 1 (length (getf (annealing-snapshot configuration :force-p t) :objects)))
                     "fourteen turns make the retained procedure due again")
        (retain)
        (credit 21)
        (let ((snapshot (annealing-snapshot configuration :force-p t)))
          (credit 2)
          (test-assert
           (eq ':published
               (annealing-publish configuration snapshot
                                  (list (list :id "amount" :kind ':procedure :action "define" :verified-p t
                                              :source "(lambda nil \"Return an amount.\" 2)"
                                              :reason "Revise the amount operation."))))
           "A verified redefinition publishes after more turns arrive."))
        (let ((object (metadata)))
          (test-assert (and (= 2 (getf object :age)) (zerop (getf object :turns)))
                       "Redefinition reduces age once and clears all old-revision credit."))
        (credit 14)
        (retain)
        (credit 20)
        (loop for value from 3
              for age in '(2 1 1)
              do (procedure-define configuration "amount" (format nil "(lambda nil ~S ~D)" "Return an amount." value))
                 (let ((object (metadata)))
                   (test-assert (and (= age (getf object :age)) (zerop (getf object :turns)))
                                "Consecutive stored revisions reduce age to at least one and reset credit after replay.")))
        (credit 7)
        (let ((object   (first (getf (annealing-snapshot configuration :force-p t) :objects)))
              (replayed (metadata)))
          (test-assert (and (equal "amount" (getf object :id))
                            (= 1 (getf (getf object :metadata) :age))
                            (= 7 (getf (getf object :metadata) :turns))
                            (equal (getf object :revision) (getf replayed :revision))
                            (= 7 (getf replayed :turns)))
                       "Turn credit reaches the review threshold for the new revision, including after replay.")))))
  nil)

(-> test-annealing-worker-verification () null)
(defun test-annealing-worker-verification ()
  "Verify publication of an independent procedure while a failed due revision can be retried."
  (with-test-configuration (base root)
    (let* ((configuration (configuration-copy base :working-directory root :annealing-p t))
           (workspace     (knowledge--workspace configuration))
           (conversation  (conversation-identifier (conversation-create configuration)))
           (old-source    "(lambda nil \"Return an amount.\" 1)")
           (safe-source   "(lambda nil \"Signal an error when called.\" (error \"Procedure called.\"))")
           (safe-p        nil))
      (procedure-define configuration "amount" old-source)
      (annealing-tests--credit-turns configuration conversation *annealing-base-turns*)
      (experience--record configuration
                          (list (experience-tests--record configuration "worker/1" "Reuse an amount operation.")))
      (let ((snapshot (annealing-snapshot configuration :force-p t)))
        (flet ((review (&rest arguments)
                 (declare (ignore arguments))
                 (let ((bad  '(:object ("id" "amount") ("kind" "procedure") ("action" "define")
                               ("source" "(lambda nil \"Return an amount.\" (if))") ("supported" nil)
                               ("reason" "Revise the amount operation.") ("evidence" (:array "worker/1"))))
                       (safe `(:object ("id" "safe") ("kind" "procedure") ("action" "define")
                               ("source" ,safe-source) ("supported" nil)
                               ("reason" "Reuse the error handler.") ("evidence" (:array "worker/1")))))
                   (values `(:object ("decisions" (:array ,bad ,@(when safe-p (list safe))))) "test-trace" 0))))
          (test-call-with-function-replacements
           (list (list 'infer #'review))
           (lambda ()
             (test-assert (eq ':verification-failed
                              (knowledge-tests--error-code (lambda () (annealing-review configuration snapshot))))
                          "A review with only a compilation failure cannot publish.")
             (test-assert (equal '("worker/1") (annealing--selected-trace-ids
                                                (annealing-snapshot configuration :force-p t)))
                         "An all-rejected review leaves its trace pending.")
             (setf safe-p t)
             (multiple-value-bind (status decisions deferred-p) (annealing-review configuration snapshot)
               (test-assert (and (eq status ':published) deferred-p
                                 (equal '("safe") (mapcar (lambda (decision) (getf decision :id)) decisions)))
                            "The independent procedure compiles and publishes without being called."))
             (let* ((base     (knowledge-tests--reread configuration))
                    (state    (annealing--state base workspace))
                    (retry    (annealing-snapshot configuration :force-p t))
                    (due      (first (getf retry :objects)))
                    (metadata (annealing--object-state state "safe")))
               (test-assert (and (equal safe-source (getf (knowledge-base-procedure base workspace "safe") :source))
                                 (getf metadata :verified)
                                 (equal "amount" (getf due :id))
                                 (equal old-source (getf due :source))
                                 (= *annealing-base-turns* (getf (getf due :metadata) :turns))
                                 (null (getf retry :traces)))
                            "The partial publication consumes the trace but preserves the old due revision and its credit."))))))))
  nil)

(-> annealing-tests--cancel-preparation (configuration configuration) (option job))
(defun annealing-tests--cancel-preparation (configuration alternate)
  "Start another workspace and stop this one during snapshot preparation."
  (let ((read-snapshot        (symbol-function 'annealing-snapshot))
        (alternate-snapshot-p nil)
        (job                  nil))
    (flet ((snapshot (current &key force-p conversation)
             (let ((result (funcall read-snapshot current :force-p force-p :conversation conversation)))
               (cond
                 ((eq current configuration)
                  (annealing-start alternate)
                  (annealing-stop configuration))
                 ((eq current alternate)
                  (setf alternate-snapshot-p t)))
               result)))
      (test-call-with-function-replacements
       (list (list 'annealing-snapshot #'snapshot))
       (lambda () (setf job (annealing-start configuration)))))
    (test-assert alternate-snapshot-p "another workspace reaches its snapshot during preparation")
    (test-assert (null job) "stopping a preparation prevents it from submitting a review")
    job))

(-> test-annealing-background-scheduler () null)
(defun test-annealing-background-scheduler ()
  "Exercise real background scheduling, single-flight completion and failure retry backoff."
  (with-test-configuration (base root)
    (let* ((configuration               (configuration-copy base :working-directory root :annealing-p t))
           (conversation                (conversation-create configuration))
           (workspace                   (knowledge--workspace configuration))
           (*annealing-trace-threshold* 1)
           (entered                     (bt:make-semaphore :count 0))
           (release                     (bt:make-semaphore :count 0))
           (request-done                (bt:make-semaphore :count 0))
           (events                      nil)
           (fail-p                      nil)
           (jobs                        nil)
           (request-thread              nil)
           (callback                    (make-instance 'callback-agent-observer
                                                       :status-callback
                                                       (lambda (status details)
                                                         (declare (ignore details))
                                                         (when (eq status ':annealing-completed)
                                                           (push status events)))))
           (observer                    (make-instance 'serialized-agent-observer :delegate callback)))
      (flet ((record (identifier)
               (experience--record configuration
                                   (list (experience-tests--record configuration identifier "Complete the task."))))

             (review (configuration snapshot &key check-function)
               (bt:signal-semaphore entered)
               (unless (bt:wait-on-semaphore release :timeout 10)
                 (error 'simple-error :format-control "The scheduler fixture was not released."))
               (funcall check-function)
               (when fail-p
                 (error 'simple-error :format-control "Simulated background review failure."))
               (values (annealing-publish configuration snapshot nil) nil)))
        (unwind-protect
             (test-call-with-function-replacements
              (list (list 'annealing-review #'review))
              (lambda ()
                (record "scheduled/1")
                (let ((alternate (configuration-copy
                                  configuration
                                  :working-directory (ensure-directories-exist (merge-pathnames "alternate/" root)))))
                  (when-let ((unexpected (annealing-tests--cancel-preparation configuration alternate)))
                    (push unexpected jobs)
                    (return-from test-annealing-background-scheduler nil)))
                (let ((first (annealing-start configuration :observer observer)))
                  (push first jobs)
                  (test-assert (and first (bt:wait-on-semaphore entered :timeout 5))
                               "automatic scheduling starts an actual managed background job")
                  (test-assert (eq first (annealing-start configuration :observer observer))
                               "a workspace has only one concurrent annealing job")
                  (setf request-thread
                        (make-thread
                         (lambda ()
                           (annealing-prepare configuration conversation :observer observer)
                           (bt:signal-semaphore request-done))
                         :name "Annealing ordinary-request fixture"))
                  (test-assert (and (bt:wait-on-semaphore request-done :timeout 5)
                                    (not (job-terminal-p first)))
                               "an ordinary request boundary returns while review is still held")
                  (bt:signal-semaphore release)
                  (multiple-value-bind (snapshot terminal-p) (job-await first :timeout-seconds 5)
                    (test-assert (and terminal-p (eq (getf snapshot :state) ':completed)
                                      (= 1 (length events)))
                                 "Successful completion is presented once.")))
                (record "scheduled/2")
                (setf fail-p t)
                (let ((failed (annealing-start configuration :observer observer)))
                  (push failed jobs)
                  (test-assert (and failed (bt:wait-on-semaphore entered :timeout 5))
                               "successful review does not delay the next eligible trace")
                  (bt:signal-semaphore release)
                  (multiple-value-bind (snapshot terminal-p) (job-await failed :timeout-seconds 5)
                    (test-assert (and terminal-p (eq (getf snapshot :state) ':failed)
                                      (= 2 (length events)))
                                 "Failed completion is presented once.")))
                (let ((state (gethash workspace *annealing-jobs*)))
                  (test-assert (and (annealing-snapshot configuration)
                                    (> (getf state :retry-at 0) (get-universal-time))
                                    (null (annealing-start configuration :observer observer))
                                    (= 2 (length events)))
                               "failure preserves pending experience and backs off automatic retry"))
                (setf fail-p nil)
                (let* ((application (make-instance 'application :configuration configuration))
                       (cancelled   (annealing-start configuration :force-p t :observer observer)))
                  (push cancelled jobs)
                  (test-assert (and cancelled (bt:wait-on-semaphore entered :timeout 5))
                               "a forced retry can start during backoff")
                  (application-apply-setting application ':annealing-p nil)
                  (test-assert (and (job-cancellation-requested-p cancelled)
                                    (null (annealing-start configuration :force-p t :observer observer)))
                               "disabling requests cancellation and prevents forced scheduling")
                  (bt:signal-semaphore release)
                  (multiple-value-bind (snapshot terminal-p) (job-await cancelled :timeout-seconds 5)
                    (test-assert (and terminal-p (not (eq (getf snapshot :state) ':completed))
                                      (eq ':disabled (getf (annealing-progress-snapshot configuration) :status)))
                                 "the disabled review terminates without publication")))))
          (dotimes (index (length jobs))
            (declare (ignorable index))
            (bt:signal-semaphore release))
          (dolist (job jobs)
            (when job (job-await job :timeout-seconds 5)))
          (when request-thread (join-thread request-thread))))))
  nil)

(-> test-annealing-disabled-maturity () null)
(defun test-annealing-disabled-maturity ()
  "Exercise setting and publication boundaries across copied configurations and log replay."
  (with-test-configuration (base root)
    (let* ((configuration (configuration-copy base :working-directory root))
           (application   (make-instance 'application :configuration configuration)))
      (test-assert (config :annealing-p configuration) "Annealing is enabled by default.")
      (application-apply-setting application ':annealing-p t)
      (experience--record configuration
                          (list (experience-tests--record configuration "settings/1" "Finish the task.")))
      (let ((read-base           (symbol-function 'knowledge-base-read))
            (start-configuration (configuration-copy configuration))
            (disable-p           t))
        (test-call-with-function-replacements
         (list (list 'knowledge-base-read
                     (lambda (configuration-to-read)
                       (when (and disable-p (eq configuration-to-read start-configuration))
                         (setf disable-p nil
                               (config :annealing-p configuration) nil)
                         (annealing-sync configuration))
                       (funcall read-base configuration-to-read))))
         (lambda ()
           (test-assert (and (null (annealing-start start-configuration :force-p t))
                             (not disable-p))
                        "a disable committed before the snapshot read prevents dispatch"))))
      (application-apply-setting application ':annealing-p t)
      (let ((snapshot             (annealing-snapshot configuration :force-p t))
            (review-configuration (configuration-copy configuration)))
        (setf (config :knowledge-mode configuration) ':off)
        (application-apply-setting application ':annealing-p nil)
        (setf (config :knowledge-mode configuration) ':active)
        (knowledge-tests--reread configuration)
        (test-assert (and (null (annealing-snapshot review-configuration :force-p t))
                          (null (annealing-start review-configuration :force-p t)))
                     "a copied enabled setting cannot start a review while annealing is disabled")
        (test-assert (eq ':disabled (annealing-publish review-configuration snapshot nil))
                     "a copied enabled setting cannot publish while annealing is disabled")
        (application-apply-setting application ':annealing-p t)
        (test-assert (eq ':conflict (annealing-publish configuration snapshot nil))
                     "a review captured before disabling cannot consume work after re-enabling")
        (let ((disabled-copy (configuration-copy configuration :annealing-p nil)))
          (annealing-prepare disabled-copy (conversation-create configuration))
          (test-assert (annealing-enabled-p disabled-copy)
                       "a stale disabled configuration cannot pause a re-enabled workspace")))))
  nil)


;;;; -- Rule Review --

(-> annealing-tests--observe (configuration list &key (:valid-until (option timestamp))) string)
(defun annealing-tests--observe (configuration proposition &key valid-until)
  "Assert PROPOSITION with optional expiry and return the claim ID."
  (values (knowledge-assert configuration proposition :basis ':user-assertion :valid-until valid-until
                            :evidence (knowledge-tests--statement (prin1-to-string proposition)))))

(-> annealing-tests--trace (configuration integer string) (integer 0))
(defun annealing-tests--trace (configuration number goal)
  "Record one trace for the rule review fixture."
  (experience--record configuration
                      (list (experience-tests--record configuration (format nil "rule-review/~D" number) goal))))

(-> annealing-tests--rule-decision (string &key (:action string) (:source string) (:evidence list)) list)
(defun annealing-tests--rule-decision (id &key (action "define") (source "") evidence)
  "Return the inference object for one rule decision."
  `(:object ("id" ,id) ("kind" "rule") ("action" ,action) ("source" ,source)
    ("supported" nil) ("reason" "The observed examples support this decision.") ("evidence" (:array ,@evidence))))

(-> annealing-tests--review (configuration list &key (:before-result (option function))) keyword)
(defun annealing-tests--review (configuration decisions &key before-result)
  "Review the current snapshot with DECISIONS as the inference result."
  (let ((snapshot (annealing-snapshot configuration :force-p t)))
    (test-call-with-function-replacements
     (list (list 'infer (lambda (&rest arguments)
                          (declare (ignore arguments))
                          (when before-result (funcall before-result))
                          (values `(:object ("decisions" (:array ,@decisions)))
                                  "rule-fixture" 0))))
     (lambda () (values (annealing-review configuration snapshot))))))

(-> test-annealing-rule-boundaries () null)
(defun test-annealing-rule-boundaries ()
  "Test rejection and retry of a proposed rule that conflicts with current facts."
  (with-test-configuration (configuration)
    (setf (config :annealing-p configuration) t)
    (dolist (predicate '("person.eligible" "person.approved"))
      (knowledge-define-schema configuration
                               (knowledge-make-schema :predicate predicate
                                                      :arguments '((:name "person" :type :entity)))))
    (let* ((source  "{\"premises\":[[\"person.eligible\",\"?person\"]],\"conclusion\":[\"person.approved\",\"?person\"]}")
           (dispute (annealing-tests--observe configuration '(:not ("person.approved" "B")))))
      (annealing-tests--observe configuration '("person.eligible" "B"))
      (annealing-tests--trace configuration 1 "Approve eligible people.")
      (flet ((review ()
               (annealing-tests--review
                configuration (list (annealing-tests--rule-decision
                                     "approve" :source source :evidence '("rule-review/1"))))))
        (test-assert (eq ':verification-failed (knowledge-tests--error-code #'review))
                     "A proposed conclusion conflicts with an established opposite fact.")
        (test-knowledge-retract configuration dispute)
        (test-assert (eq ':published (review))
                     "The original trace supports the same rule once the conflict is resolved."))
      (let* ((base  (knowledge-tests--reread configuration))
             (state (annealing--state base (knowledge--workspace configuration))))
        (test-assert (and (view-holds (knowledge-tests--view configuration) '("person.approved" "B"))
                          (= 1 (getf state :review-count))
                          (member "rule-review/1" (getf state :processed) :test #'equal))
                     "Only the successful review publishes the rule and consumes the trace."))))
  nil)

(-> test-annealing-rule-lifecycle () null)
(defun test-annealing-rule-lifecycle ()
  "Test that computed conclusions follow the active revision and disappear on retirement."
  (with-test-configuration (configuration)
    (setf (config :annealing-p configuration) t)
    (dolist (predicate '("item.input" "item.output"))
      (knowledge-define-schema configuration
                               (knowledge-make-schema :predicate predicate
                                                      :arguments '((:name "item" :type :entity)
                                                                   (:name "amount" :type :number)))))
    (let* ((workspace     (knowledge--workspace configuration))
           (conversation  (conversation-create configuration))
           (late-conflict nil)
           (source        "{\"premises\":[[\"item.input\",\"?item\",\"?n\"]],\"guards\":[],\"bindings\":[[\"?result\",[\"*\",\"?n\",~D]]],\"conclusion\":[\"item.output\",\"?item\",\"?result\"]}"))
      (procedure-define configuration "calculate" "(lambda nil \"Return a number.\" 1)")
      (annealing-tests--observe configuration '("item.input" "B" 4))
      (flet ((define-rule (factor trace &optional before-result)
               (annealing-tests--review
                configuration
                (list (annealing-tests--rule-decision "calculate" :source (format nil source factor) :evidence (list trace)))
                :before-result before-result))
             (holds (amount)
               (let ((view (knowledge-tests--view configuration)))
                 (view-holds view (list "item.output" "B" amount)))))
        (annealing-tests--trace configuration 1 "Triple the input amounts.")
        (test-assert (eq ':conflict (define-rule 3 "rule-review/1"
                                                (lambda () (setf late-conflict (annealing-tests--observe configuration '(:not ("item.output" "B" 12)))))))
                     "A new fact that conflicts with live conclusions prevents publication.")
        (test-knowledge-retract configuration late-conflict)
        (test-assert (and (null (holds 12)) (eq ':published (define-rule 3 "rule-review/1")) (holds 12))
                     "The trace can be retried to publish a computed rule.")
        (annealing-tests--trace configuration 2 "Use four times the input amounts instead.")
        (test-assert (and (eq ':published (define-rule 4 "rule-review/2"))
                          (null (holds 12)) (holds 16))
                     "Revising the rule replaces its old conclusions.")
        (annealing-tests--trace configuration 3 "Retire the rule; its computation is no longer needed.")
        (annealing-tests--credit-turns configuration (conversation-identifier conversation) *annealing-base-turns*)
        (conversation-append-provider-metadata conversation '(:response-id "changed-rule" :annealing-turn-p t))
        (knowledge-define-rule configuration
                               '(:id "calculate" :premises (("item.input" "?item" "?n"))
                                 :bindings (("?result" ("*" "?n" 4)))
                                 :conclusion ("item.output" "?item" "?result")
                                 :description "Multiply each input by four."))
        (let* ((before (annealing-snapshot configuration :force-p t :conversation conversation))
               (urgent (annealing-snapshot configuration :conversation conversation)))
          (test-assert (and (equal '((:rule "calculate")) (mapcar #'annealing--key (getf urgent :objects)))
                            (null (getf urgent :traces)) (null (getf urgent :manual-range)))
                       "A tracked rule change triggers review without selecting sparse evidence or mature procedures.")
          (test-assert (eq ':published
                           (annealing-publish configuration urgent
                                              '((:kind :rule :id "calculate" :action "retain"
                                                 :reason "Keep the verified rule revision."))))
                       "The urgent rule revision can be reviewed without experience traces.")
          (knowledge-tests--reread configuration)
          (let ((after (annealing-snapshot configuration :force-p t :conversation conversation)))
            (test-assert (and (getf before :manual-range)
                              (equal (getf before :manual-range) (getf after :manual-range))
                              (equal (annealing--selected-trace-ids before) (annealing--selected-trace-ids after))
                              (member "rule-review/3" (annealing--selected-trace-ids after) :test #'equal)
                              (null (annealing-snapshot configuration :conversation conversation)))
                         "Publishing the urgent review consumes neither the stored trace nor the short range.")))
        (annealing-tests--credit-turns configuration (conversation-identifier conversation) *annealing-base-turns*)
        (test-assert (and (eq ':published
                              (annealing-tests--review configuration
                                                       (list (annealing-tests--rule-decision
                                                              "calculate" :action "retire" :evidence '("rule-review/3"))
                                                             '(:object ("id" "calculate") ("kind" "procedure")
                                                               ("action" "retain") ("source" "")
                                                               ("supported" nil) ("reason" "Keep the procedure.")
                                                               ("evidence" (:array))))))
                          (null (holds 16)))
                     "retiring the due rule withdraws its computed conclusion"))
      (let ((base (knowledge-tests--reread configuration)))
        (test-assert (and (knowledge-base-procedure base workspace "calculate")
                          (not (getf (knowledge-base-procedure base workspace "calculate") :retired-p)))
                     "retiring the rule does not retire the same-ID procedure"))))
  nil)

(-> test-annealing-rule-proposals () null)
(defun test-annealing-rule-proposals ()
  "Test atomic predicate proposals, freshness and isolation of invalid rules."
  (with-test-configuration (configuration)
    (setf (config :annealing-p configuration) t)
    (dolist (predicate '("item.input" "item.other" "unused.schema"))
      (knowledge-define-schema configuration
                               (knowledge-make-schema :predicate predicate
                                                      :arguments '((:name "item" :type :entity)
                                                                   (:name "amount" :type :number)))))
    (annealing-tests--observe configuration '("item.input" "A" 2))
    (annealing-tests--trace configuration 1 "Triple positive item amounts.")
    (let* ((extra  (knowledge-make-schema :predicate "item.annotation"
                                         :arguments  '((:name "item" :type :entity))))
           (source (json-encode
                    (json-object
                     "premises" #(#("item.input" "?item" "?n"))
                     "guards" #(#(">" "?n" 0))
                     "bindings" #(#("?result" #("*" "?n" 3)))
                     "conclusion" #("item.output" "?item" "?result")
                     "predicates" (vector (json-object
                                           "predicate" "item.output"
                                           "arguments" (vector (json-object "name" "item" "type" "entity")
                                                               (json-object "name" "amount" "type" "number"))
                                           "key" #("item"))
                                          (json-object "predicate" "item.annotation"
                                                       "arguments" (vector (json-object "name" "item" "type" "entity"))))))))
      (flet ((review (rule-source trace &optional before-result)
               (annealing-tests--review
                configuration
                (list (annealing-tests--rule-decision "triple" :source rule-source :evidence (list trace)))
                :before-result before-result)))
        (let* ((snapshot    (annealing-snapshot configuration :force-p t))
               (facts       (annealing--fact-snapshot snapshot :facts (fact-list configuration :visibility ':all)))
               (*read-eval* nil)
               (context     (read-from-string (getf (first (annealing--review-context snapshot facts)) :content))))
          (test-assert (find "unused.schema" (getf context :schemas) :test #'equal :key #'schema-predicate)
                       "review includes visible schemas without current facts"))
        (let ((invalid (json-decode source)))
          (setf (gethash "predicates" invalid)
                (concatenate 'vector (gethash "predicates" invalid)
                             (vector (json-object "predicate" "item.input"
                                                  "arguments" (vector (json-object "name" "item" "type" "entity"))))))
          (test-assert (and (eq ':invalid-review
                               (knowledge-tests--error-code (lambda () (review (json-encode invalid) "rule-review/1"))))
                            (null (knowledge-base-schema (knowledge-tests--reread configuration) "item.output"
                                                         :workspace (knowledge--workspace configuration))))
                       "A schema replacement publishes neither the rule nor its other proposed schemas."))
        (test-assert (eq ':conflict
                         (review source "rule-review/1" (lambda () (knowledge-define-schema configuration extra))))
                     "A concurrent write to a proposed schema invalidates publication.")
        (test-assert (and (eq ':published
                              (review source "rule-review/1"
                                      (lambda () (annealing-tests--observe configuration '("item.input" "C" 9)))))
                          (view-holds (knowledge-tests--view configuration) '("item.output" "A" 6)))
                     "A concurrent fact that does not cause a conflict permits publication."))))
  (with-test-configuration (configuration)
    (setf (config :annealing-p configuration) t)
    (dolist (predicate '("signal.state" "signal.ready"))
      (knowledge-define-schema configuration
                               (knowledge-make-schema :predicate predicate
                                                      :arguments '((:name "item" :type :entity)))))
    (annealing-tests--observe configuration '("signal.state" "A"))
    (annealing-tests--trace configuration 1 "Ready signals permit the next step.")
    (let ((bad  "{\"premises\":[[\"signal.absent\",\"?item\"]],\"guards\":[],\"bindings\":[],\"conclusion\":[\"signal.ready\",\"?item\"]}")
          (good "{\"premises\":[[\"signal.state\",\"?item\"]],\"guards\":[],\"bindings\":[],\"conclusion\":[\"signal.ready\",\"?item\"]}"))
      (test-assert (eq ':published
                       (annealing-tests--review
                        configuration
                        (list (annealing-tests--rule-decision "bogus" :source good :evidence '("unselected"))
                              (annealing-tests--rule-decision "ready" :source bad :evidence '("rule-review/1"))
                              (annealing-tests--rule-decision "ready" :source good :evidence '("rule-review/1")))))
                   "An unsupported row and a schema-invalid row do not block a valid rule for the same key.")
      (test-assert (and (view-holds (knowledge-tests--view configuration) '("signal.ready" "A"))
                        (null (annealing-snapshot configuration :force-p t)))
                   "The accepted rule derives its conclusion and the selected trace is consumed.")))
  nil)
