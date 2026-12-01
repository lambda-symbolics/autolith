(in-package #:autolith)

;;;; -- Annealing Publication Boundaries --

(-> test-annealing-empty-review () null)
(defun test-annealing-empty-review ()
  "Test automatic range discovery, manual review precedence and publication cursors."
  (with-test-configuration (configuration)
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
        (let ((pending (annealing-snapshot configuration :force-p t :conversation conversation)))
          (test-assert (and (equal '("manual/1") (annealing--selected-trace-ids pending))
                            (null (getf pending :manual-range)) (null (getf pending :objects))
                            (eq ':published (annealing-publish configuration pending nil)))
                       "Pending traces take precedence over a conversation range and immature procedures are not due."))
        (test-assert (eq ':conflict (annealing-publish configuration stale nil))
                     "A concurrent publication prevents a stale range review from publishing.")
        (let* ((retry (annealing-snapshot configuration :force-p t :conversation conversation))
               (range (getf retry :manual-range)))
          (test-assert (and range (equal range (getf stale :manual-range))
                            (equal (annealing--selected-trace-ids retry) (annealing--selected-trace-ids stale))
                            (eq ':published (annealing-publish configuration retry nil)))
                       "A failed publication leaves the same range available for review.")
          (knowledge-tests--reread configuration)
          (test-assert (null (annealing-snapshot configuration :force-p t :conversation conversation))
                       "A published range is no longer offered after replay.")
          (conversation-append-user-message conversation "Check the next task.")
          (let ((next (getf (annealing-snapshot configuration :force-p t :conversation conversation) :manual-range)))
            (test-assert (and next (= (getf range :through) (getf next :after))
                              (= (1+ (getf range :through)) (getf next :through)))
                         "The next range starts after the last reviewed sequence."))))))
  (with-test-configuration (configuration)
    (let ((conversation (conversation-create configuration))
          (*annealing-conversation-turn-threshold* 2)
          (*annealing-base-turns* 1)
          (scheduled nil))
      (conversation-append-user-message conversation "Complete the repeated work.")
      (conversation-append-provider-metadata conversation '(:response-id "first" :annealing-turn-p t))
      (test-assert (null (annealing-snapshot configuration :conversation conversation))
                   "One completed model turn is below the discovery threshold.")
      (conversation-append-provider-metadata conversation '(:response-id "second" :annealing-turn-p t))
      (test-call-with-function-replacements
       (list (list 'annealing-start
                   (lambda (configuration &key conversation observer)
                     (declare (ignore observer))
                     (setf scheduled (annealing-snapshot configuration :conversation conversation))
                     nil)))
       (lambda () (annealing-prepare configuration conversation)))
      (test-assert (and (getf scheduled :manual-range) (null (getf scheduled :objects))
                        (= 1 (length (annealing--selected-trace-ids scheduled)))
                        (eq ':published (annealing-publish configuration scheduled nil)))
                   "Ordinary requests schedule discovery with a reviewable conversation range.")
      (knowledge-tests--reread configuration)
      (test-assert (null (annealing-snapshot configuration :conversation conversation))
                   "Published discovery does not reuse completed turns after replay.")
      (procedure-define configuration "amount" "(lambda nil \"Return an amount.\" 1)")
      (conversation-append-provider-metadata conversation '(:response-id "third" :annealing-turn-p t))
      (experience-recover-compactions configuration conversation)
      (let* ((snapshot (annealing-snapshot configuration :conversation conversation))
             (evidence (annealing--selected-trace-ids snapshot))
             (decisions
               (annealing--decisions
                `(:object ("decisions" (:array
                                       (:object ("id" "amount") ("kind" "procedure") ("action" "retain")
                                        ("source" "") ("exercise" "") ("supported" t)
                                        ("reason" "The reviewed turn supports retention.")
                                        ("evidence" (:array ,@evidence))))))
                snapshot)))
        (test-assert (and (getf snapshot :manual-range) (= 1 (length evidence))
                          (= 1 (length (getf snapshot :objects)))
                          (eq ':published (annealing-publish configuration snapshot decisions)))
                     "An ordinarily due procedure can cite range evidence for supported retention.")
        (test-assert (= 2 (getf (annealing--object-state
                                (annealing--state (knowledge-tests--reread configuration)
                                                  (knowledge--workspace configuration)) "amount") :age))
                     "Supported range evidence increases procedure age."))))
  nil)

(-> test-annealing-forced-submission () null)
(defun test-annealing-forced-submission ()
  "Test that a review can gather evidence but only a valid native submission publishes it."
  (with-test-configuration (base root)
    (let* ((configuration (configuration-copy base :working-directory root))
           (conversation  (conversation-create configuration))
           (identifier    (conversation-identifier conversation))
           (registry      (make-default-tool-registry :configuration configuration))
           (message       "The incremental build finished in 18 seconds.")
           (file-text     "The full build finished in 92 seconds.")
           (record        (nth-value 1 (conversation-append-user-message conversation message)))
           (sequence      (getf (rest record) :seq))
           (uri           (format nil "channel:id/~A" identifier))
           (reference     (continuation--reference ':message "Measured build time"
                                                   (list :conversation identifier :sequence sequence)))
           (trace         (experience-tests--record configuration "build/1" "Review the build timings."))
           (now           (getf (rest trace) :time))
           (arguments     "{\"decisions\":[]}"))
      (setf (getf (rest trace) :sources)
            (list (list :kind ':conversation-range :conversation identifier :after 0 :through sequence)
                  (list :kind ':reference :reference reference)))
      (world-register-conversation configuration conversation)
      (with-open-file (stream (merge-pathnames "build-report.txt" root) :direction :output)
        (write-line file-text stream))
      (experience--record configuration (list trace))
      (let ((snapshot (annealing-snapshot configuration :force-p t :now now)))
        (labels ((submit (identifier source)
                   (agent-test-call :call-id identifier :namespace "annealing"
                                    :name "submit" :arguments source))

                 (read-evidence (identifier arguments)
                   (agent-test-result
                    identifier
                    (list (agent-test-call :call-id identifier :namespace "resource"
                                           :name "read" :arguments (json-encode arguments)))
                    :usage (json-object "input_tokens" 15000 "output_tokens" 1)))

                 (review (provider)
                   (test-call-with-function-replacements
                    (list (list 'rlm--environment (lambda () (values provider configuration)))
                          (list 'rlm--environment-registry (lambda () registry)))
                    (lambda () (annealing-review configuration snapshot))))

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
          (let* ((provider
                   (rejected
                    (list (agent-test-result "mixed"
                                             (list (submit "repeated" arguments)
                                                   (agent-test-call :call-id "wrong" :name "submit"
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
                           (agent-test-result "accepted" (list (submit "accepted" arguments))))))))
            (setf (gethash "status" unfinished) "incomplete")
            (test-assert (eq (review provider) ':published)
                         "a valid native submission publishes after twelve reads and more than 160,000 tokens")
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
    (let* ((configuration               (configuration-copy base :working-directory root))
           (*annealing-trace-threshold* 15)
           (*annealing-trace-limit*     14)
           (now                         (get-universal-time)))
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
      (experience--record configuration
                          (loop for index from 6 to 14
                                collect (experience-tests--record configuration (format nil "trace-~2,'0D" index)
                                                                   "Finish the task." :time now)))
      (test-assert (null (annealing-snapshot configuration :now now))
                   "fourteen pending traces do not trigger review with an active workspace definition")
      (experience--record configuration (list (experience-tests--record configuration "trace-15" "Another attempt." :time now)))
      (let ((snapshot (annealing-snapshot configuration :now now)))
        (test-assert (= 14 (length (getf snapshot :traces)))
                     "the threshold and selection limit count individual traces")
        (test-assert (eq ':invalid-review
                         (knowledge-tests--error-code
                           (lambda () (annealing-publish configuration snapshot '((:evidence ("trace-15")))))))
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
                                '((:id "amount" :action "retain" :reason "Keep the observed behavior."))
                                :now now))
         "a concurrently changed source revision rejects the stale review")
        (test-assert (equal "trace-15" (getf (first (getf (annealing-snapshot configuration :force-p t :now now)
                                                         :traces)) :id))
                     "conflicting publication preserves the pending trace"))))
  nil)

(-> test-annealing-due-lifecycle () null)
(defun test-annealing-due-lifecycle ()
  "Exercise age-scaled review thresholds, replay and turns arriving during review."
  (with-test-configuration (base root)
    (let* ((configuration         (configuration-copy base :working-directory root))
           (workspace             (knowledge--workspace configuration))
           (conversation          (conversation-identifier (conversation-create configuration)))
           (*annealing-base-turns* 7))
      (flet ((compact (sequence turns)
               "Credit one committed compaction for the fixture conversation."
               (annealing-note-compaction configuration :conversation conversation :sequence sequence :turns turns))
             (metadata ()
               "Read the procedure's review metadata from the durable log."
               (annealing--object-state (annealing--state (knowledge-tests--reread configuration) workspace)
                                        "amount")))
        (procedure-define configuration "amount" "(lambda nil \"Return an amount.\" 1)")
        (compact 1 6)
        (test-assert (null (annealing-snapshot configuration)) "six turns are not enough at age one")
        (compact 2 1)
        (let ((snapshot (annealing-snapshot configuration)))
          (test-assert (and (null (getf snapshot :traces)) (= 1 (length (getf snapshot :objects))))
                       "seven compacted model turns make a procedure due without traces")
          (compact 3 2)
          (test-assert (eq ':published
                           (annealing-publish configuration snapshot
                                              (list (list :id "amount" :action "retain" :supported-p t
                                                          :reason "Observed successful behavior."))))
                       "compaction during review does not invalidate the snapshot"))
        (let ((object (metadata)))
          (test-assert (and (= 2 (getf object :age)) (= 2 (getf object :turns)))
                       "supported retention increases age and preserves turns added after the snapshot"))
        (compact 4 11)
        (test-assert (null (annealing-snapshot configuration)) "thirteen turns are not enough at age two")
        (compact 5 1)
        (test-assert (= 1 (length (getf (annealing-snapshot configuration) :objects)))
                     "fourteen turns make the retained procedure due again"))))
  nil)

(-> test-annealing-worker-verification () null)
(defun test-annealing-worker-verification ()
  "Verify that a real disposable worker checks proposals before durable publication."
  (with-test-configuration (base root)
    (let* ((configuration               (configuration-copy base :working-directory root))
           (*annealing-trace-threshold* 1)
           (source                      "(lambda (&key (amount 0)) \"Increase AMOUNT through a tool.\" (shell.run :command (write-to-string amount)))")
           (good-exercise
             "(lambda (procedure)
                (let ((original (function-binding-snapshot 'shell.run))
                      (stub (lambda (&key command) (1+ (parse-integer command)))))
                  (and (catch 'stopped
                         (call-with-tool-stubs
                          (list (list 'shell.run stub))
                          (lambda ()
                            (assert (= 4 (funcall procedure :amount 3)))
                            (throw 'stopped t))))
                       (equal original (function-binding-snapshot 'shell.run))
                       (call-with-tool-stubs
                        (list (list 'shell.run stub))
                        (lambda () (= 4 (funcall procedure :amount 3))))
                       (equal original (function-binding-snapshot 'shell.run)))))")
           (exercise
             "(lambda (procedure)
                (call-with-tool-stubs
                 (list (list 'shell.run (lambda (&key command) (declare (ignore command)) 0)))
                 (lambda () (= 5 (funcall procedure :amount 3)))))"))
      (test-assert
       (handler-case
           (progn
             (annealing-verify-procedure configuration
                                        (list :id "increment" :source source :exercise good-exercise))
             nil)
         (knowledge-error () t))
       "raw verification requires an explicit current execution grant")
      (experience--record configuration
                          (list (experience-tests--record configuration "worker/1" "Reuse an increment operation.")))
      (let ((snapshot (annealing-snapshot configuration)))
        (flet ((review (&rest arguments)
                 (declare (ignore arguments))
                 (values
                  (list :object
                        (list "decisions"
                              (list :array
                                    (list :object
                                          (list "id" "increment") (list "action" "define")
                                          (list "source" source) (list "exercise" exercise)
                                          (list "supported" t) (list "reason" "Reuse the observed operation.")
                                          (list "evidence" (list :array "worker/1"))))))
                  "test-trace" 0)))
          (test-call-with-function-replacements
           (list (list 'infer #'review))
           (lambda ()
             (test-assert
              (handler-case
                  (progn (annealing-review configuration snapshot :authority-function (constantly t)) nil)
                (knowledge-error () t))
              "a false exercise fails in the worker before publication")
             (test-assert
              (and (null (knowledge-base-procedure (knowledge-base-read configuration)
                                                   (knowledge--workspace configuration) "increment"))
                   (annealing-snapshot configuration))
              "verification failure leaves the procedure absent and the trace pending")
             (setf exercise good-exercise)
             (test-assert (eq ':published
                              (annealing-review configuration snapshot :authority-function (constantly t)))
                          "a behaviorally successful compiled exercise permits publication")
             (let* ((base      (knowledge-tests--reread configuration))
                    (workspace (knowledge--workspace configuration))
                    (entry     (knowledge-base-procedure base workspace "increment"))
                    (metadata  (annealing--object-state (annealing--state base workspace) "increment")))
               (test-assert (and (equal source (getf entry :source)) (getf metadata :verified)
                                 (null (annealing-snapshot configuration)))
                            "verified source and review completion replay from durable knowledge"))))))))
  (dolist (initial-grant-p '(nil t))
    (with-test-configuration (configuration)
      (let* ((conversation (conversation-identifier (conversation-create configuration)))
             (source "(lambda nil \"Return an amount.\" 1)")
             (granted-p initial-grant-p)
             (advertised-p nil))
        (procedure-define configuration "amount" source)
        (annealing-note-compaction configuration :conversation conversation :sequence 1 :turns *annealing-base-turns*)
        (annealing-tests--trace configuration 1 "Keep the observed amount operation.")
        (test-call-with-function-replacements
         (list (list 'infer
                     (lambda (task &rest arguments)
                       (declare (ignore task))
                       (let ((*read-eval* nil))
                         (setf advertised-p
                               (getf (read-from-string
                                      (getf (first (getf arguments :context)) :content))
                                     :procedure-verification-p)))
                       (setf granted-p nil)
                       (values
                        '(:object ("decisions" (:array
                                               (:object ("id" "amount") ("kind" "procedure") ("action" "define")
                                                ("source" "(lambda nil \"Return an amount.\" 2)")
                                                ("exercise" "(lambda (procedure) (= 2 (funcall procedure)))")
                                                ("supported" nil) ("reason" "Reuse the revised amount operation.")
                                                ("evidence" (:array "rule-review/1"))))))
                        "test-trace" 0)))
               (list 'lisp-worker-create
                     (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (error "Unauthorized verification started a worker."))))
         (lambda ()
           (multiple-value-bind (status decisions)
               (annealing-review configuration (annealing-snapshot configuration :force-p t)
                                 :authority-function (lambda () granted-p))
             (let* ((base (knowledge-tests--reread configuration))
                    (entry (knowledge-base-procedure base (knowledge--workspace configuration) "amount"))
                    (metadata (annealing--object-state
                               (annealing--state base (knowledge--workspace configuration)) "amount")))
               (test-assert (and (eq initial-grant-p advertised-p) (eq status ':published)
                                 (equal source (getf entry :source)) (= 1 (getf metadata :age))
                                 (not (getf (first decisions) :supported-p))
                                 (non-empty-string-p (getf (first decisions) :reason))
                                 (null (annealing-snapshot configuration :force-p t)))
                            "Unavailable or revoked authority defers a due revision without execution or repeated review."))))))))
  nil)

(-> test-annealing-background-scheduler () null)
(defun test-annealing-background-scheduler ()
  "Exercise real background scheduling, single-flight completion and failure retry backoff."
  (with-test-configuration (base root)
    (let* ((configuration               (configuration-copy base :working-directory root))
           (conversation                (conversation-create configuration))
           (workspace                   (knowledge--workspace configuration))
           (*annealing-trace-threshold* 1)
           (entered                     (bt:make-semaphore :count 0))
           (release                     (bt:make-semaphore :count 0))
           (request-done                (bt:make-semaphore :count 0))
           (events                      nil)
           (granted-p                   t)
           (seen-grants                 nil)
           (fail-p                      nil)
           (jobs                        nil)
           (request-thread              nil)
           (callback                    (make-instance 'callback-agent-observer
                                                       :annealing-authorization-callback (lambda () granted-p)
                                                       :status-callback
                                                       (lambda (status details)
                                                         (declare (ignore details))
                                                         (when (eq status ':annealing-completed)
                                                           (push status events)))))
           (observer                    (make-instance 'serialized-agent-observer :delegate callback)))
      (flet ((record (identifier)
               (experience--record configuration
                                   (list (experience-tests--record configuration identifier "Complete the task."))))

             (review (configuration snapshot &key check-function authority-function)
               (bt:signal-semaphore entered)
               (unless (bt:wait-on-semaphore release :timeout 10)
                 (error 'simple-error :format-control "The scheduler fixture was not released."))
               (funcall check-function)
               (push (funcall authority-function) seen-grants)
               (when fail-p
                 (error 'simple-error :format-control "Simulated background review failure."))
               (values (annealing-publish configuration snapshot nil) nil)))
        (unwind-protect
             (test-call-with-function-replacements
              (list (list 'annealing-review #'review))
              (lambda ()
                (record "scheduled/1")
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
                  (setf granted-p nil)
                  (bt:signal-semaphore release)
                  (multiple-value-bind (snapshot terminal-p) (job-await first :timeout-seconds 5)
                    (test-assert (and terminal-p (eq (getf snapshot :state) ':completed)
                                      (= 1 (length events)) (equal '(nil) seen-grants))
                                 "completion is presented once and verification observes revoked authority")))
                (record "scheduled/2")
                (setf fail-p t granted-p t)
                (let ((failed (annealing-start configuration :observer observer)))
                  (push failed jobs)
                  (test-assert (and failed (bt:wait-on-semaphore entered :timeout 5))
                               "successful review does not delay the next eligible trace")
                  (bt:signal-semaphore release)
                  (multiple-value-bind (snapshot terminal-p) (job-await failed :timeout-seconds 5)
                    (test-assert (and terminal-p (eq (getf snapshot :state) ':failed)
                                      (= 2 (length events)) (equal '(t nil) seen-grants))
                                 "failed completion is presented once and verification observes restored authority")))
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
      (test-assert (config :annealing-p configuration) "annealing is enabled by default")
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

(-> annealing-tests--rule-decision (string &key (:action string) (:source string) (:exercise string)
                                           (:evidence list)) list)
(defun annealing-tests--rule-decision (id &key (action "define") (source "") (exercise "") evidence)
  "Return the inference object for one rule decision."
  `(:object ("id" ,id) ("kind" "rule") ("action" ,action) ("source" ,source) ("exercise" ,exercise)
    ("supported" nil) ("reason" "The observed examples support this decision.") ("evidence" (:array ,@evidence))))

(-> annealing-tests--cases (string string &key (:premise string) (:excluded-premise string)) string)
(defun annealing-tests--cases (expected excluded &key premise excluded-premise)
  "Return the JSON cases for two observations and their single premises."
  (format nil "{\"positive\":{\"premises\":[~S],\"expected\":~S},\"negative\":{\"premises\":[~S],\"expected\":~S}}"
          premise expected excluded-premise excluded))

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
  "Test that Boolean rules need grounded and undisputed cases."
  (with-test-configuration (configuration)
    (dolist (predicate '("person.eligible" "person.approved"))
      (knowledge-define-schema configuration
                               (knowledge-make-schema :predicate predicate
                                                      :arguments '((:name "person" :type :entity)))))
    (let* ((source   "{\"premises\":[[\"person.eligible\",\"?person\"]],\"guards\":[],\"bindings\":[],\"conclusion\":[\"person.approved\",\"?person\"]}")
           (eligible (annealing-tests--observe configuration '("person.eligible" "A")))
           (approved (annealing-tests--observe configuration '("person.approved" "A")))
           (opposed  (annealing-tests--observe configuration '(:not ("person.eligible" "B"))))
           (excluded (annealing-tests--observe configuration '(:not ("person.approved" "B"))))
           (other    (annealing-tests--observe configuration '(:not ("person.approved" "C"))))
           (dispute  (annealing-tests--observe configuration '("person.approved" "B"))))
      (annealing-tests--observe configuration '("person.eligible" "D"))
      (annealing-tests--trace configuration 1 "Approve the eligible people.")
      (flet ((review (negative)
               (annealing-tests--review
                configuration
                (list (annealing-tests--rule-decision
                       "approve" :source source :evidence '("rule-review/1")
                       :exercise (annealing-tests--cases approved negative :premise             eligible
                                                                              :excluded-premise opposed))))))
        (test-assert (eq ':verification-failed (knowledge-tests--error-code (lambda () (review other))))
                     "an opposed premise for B does not verify an expected result for C")
        (test-assert (eq ':verification-failed (knowledge-tests--error-code (lambda () (review excluded))))
                     "an independent assertion can make the expected observation inadmissible")
        (knowledge-retract configuration dispute)
        (test-assert (eq ':published (review excluded))
                     "observations of ineligibility and nonapproval verify the negative case for B"))
      (let* ((workspace (knowledge--workspace configuration))
             (base      (knowledge-tests--reread configuration))
             (view      (knowledge-tests--view configuration))
             (state     (annealing--state base workspace)))
        (test-assert (and (knowledge-view-holds view '("person.approved" "D"))
                          (null (knowledge-view-holds view '("person.approved" "B")))
                          (= 1 (getf state :review-count))
                          (member "rule-review/1" (getf state :processed) :test #'equal))
                     "only the verified review publishes a rule and consumes the trace"))))
  nil)

(-> test-annealing-rule-lifecycle () null)
(defun test-annealing-rule-lifecycle ()
  "Test that computed conclusions follow the active revision and disappear on retirement."
  (with-test-configuration (configuration)
    (dolist (predicate '("item.input" "item.output"))
      (knowledge-define-schema configuration
                               (knowledge-make-schema :predicate predicate
                                                      :arguments '((:name "item" :type :entity)
                                                                   (:name "amount" :type :number)))))
    (let* ((workspace    (knowledge--workspace configuration))
           (conversation (conversation-identifier (conversation-create configuration)))
           (premise      (annealing-tests--observe configuration '("item.input" "A" 2)))
           (positive     (annealing-tests--observe configuration '("item.output" "A" 6)))
           (negative     (annealing-tests--observe configuration '(:not ("item.output" "B" 25))))
           (boundary     (annealing-tests--observe configuration '("item.input" "B" 4)))
           (late-conflict nil)
           (source       "{\"premises\":[[\"item.input\",\"?item\",\"?n\"]],\"guards\":[],\"bindings\":[[\"?result\",[\"*\",\"?n\",~D]]],\"conclusion\":[\"item.output\",\"?item\",\"?result\"]}"))
      (procedure-define configuration "calculate" "(lambda nil \"Return a number.\" 1)")
      (flet ((define-rule (factor expected trace &optional before-result)
               (annealing-tests--review
                configuration
                (list (annealing-tests--rule-decision
                       "calculate" :source (format nil source factor) :evidence (list trace)
                       :exercise (annealing-tests--cases expected negative :premise             premise
                                                                              :excluded-premise boundary)))
                :before-result before-result))
             (holds (amount)
               (let ((view (knowledge-tests--view configuration)))
                 (knowledge-view-holds view (list "item.output" "B" amount)))))
        (annealing-tests--trace configuration 1 "Triple the input amounts.")
        (test-assert (eq ':conflict (define-rule 3 positive "rule-review/1"
                                                (lambda () (setf late-conflict (annealing-tests--observe configuration '(:not ("item.output" "B" 12)))))))
                     "a new non-case fact that conflicts with live conclusions prevents publication")
        (knowledge-retract configuration late-conflict)
        (test-assert (and (null (holds 12)) (eq ':published (define-rule 3 positive "rule-review/1")) (holds 12))
                     "the trace can be retried to publish a computed rule")
        (knowledge-retract configuration positive)
        (annealing-tests--trace configuration 2 "Use four times the input amounts instead.")
        (let ((revised (annealing-tests--observe configuration '("item.output" "A" 8))))
          (test-assert (and (eq ':published (define-rule 4 revised "rule-review/2"))
                            (null (holds 12)) (holds 16))
                       "revising the rule replaces its old conclusions"))
        (annealing-tests--trace configuration 3 "Retire the rule; its computation is no longer needed.")
        (annealing-note-compaction configuration :conversation conversation :sequence 1 :turns *annealing-base-turns*)
        (test-assert (and (eq ':published
                              (annealing-tests--review configuration
                                                       (list (annealing-tests--rule-decision
                                                              "calculate" :action "retire" :evidence '("rule-review/3"))
                                                             '(:object ("id" "calculate") ("kind" "procedure")
                                                               ("action" "retain") ("source" "") ("exercise" "")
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
  "Test atomic predicate proposals, isolated cases and keyed negative observations."
  (with-test-configuration (configuration)
    (dolist (predicate '("item.input" "item.other" "unused.schema"))
      (knowledge-define-schema configuration
                               (knowledge-make-schema :predicate predicate
                                                      :arguments '((:name "item" :type :entity)
                                                                   (:name "amount" :type :number)))))
    (annealing-tests--observe configuration '("item.input" "A" 2))
    (annealing-tests--trace configuration 1 "Triple positive item amounts.")
    (let* ((extra (knowledge-make-schema :predicate "item.annotation"
                                        :arguments '((:name "item" :type :entity))))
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
      (flet ((exercise (amount)
               "Return isolated positive and guard-boundary cases."
               (json-encode
                (json-object
                 "positive" (json-object "premises" #(#("item.input" "A" 2))
                                         "expected" #("item.output" "A" 6))
                 "negative" (json-object "premises" (vector (vector "item.input" "B" amount))
                                         "expected" (vector "item.output" "B" (* 3 amount))))))
             (review (exercise trace &optional before-result)
               "Review one proposed rule with EXERCISE and supporting TRACE."
               (annealing-tests--review
                configuration
                (list (annealing-tests--rule-decision "triple" :source source :exercise exercise :evidence (list trace)))
                :before-result before-result)))
        (let* ((snapshot (annealing-snapshot configuration :force-p t))
               (facts (annealing--fact-snapshot snapshot :facts (fact-list configuration :visibility ':all)))
               (*read-eval* nil)
               (context (read-from-string (getf (first (annealing--review-context snapshot facts)) :content))))
          (test-assert (find "unused.schema" (getf context :schemas) :test #'equal :key #'knowledge-schema-predicate)
                       "review includes visible schemas without current facts"))
        (test-assert (and (eq ':verification-failed
                             (knowledge-tests--error-code (lambda () (review (exercise 2) "rule-review/1"))))
                          (null (knowledge-base-schema (knowledge-tests--reread configuration) "item.output"
                                                       :workspace (knowledge--workspace configuration))))
                     "a failed negative exercise publishes neither rule nor predicate")
        (test-assert (eq ':conflict
                         (review (exercise 0) "rule-review/1"
                                 (lambda () (knowledge-define-schema configuration extra))))
                     "a concurrent write to a proposed schema invalidates publication")
        (test-assert (and (eq ':published
                              (review (exercise 0) "rule-review/1"
                                      (lambda () (annealing-tests--observe configuration '("item.input" "C" 9)))))
                          (knowledge-view-holds (knowledge-tests--view configuration) '("item.output" "A" 6)))
                     "non-case facts in the same predicate permit publication after live revalidation")
        (let* ((premise (annealing-tests--observe configuration '("item.input" "B" 4) :valid-until 1))
               (positive (annealing-tests--observe configuration '("item.output" "A" 6) :valid-until 1))
               (rival (annealing-tests--observe configuration '("item.output" "B" 12) :valid-until 1))
               (cases (json-encode
                       (json-object
                        "positive" (json-object "premises" (vector (annealing-tests--observe configuration '("item.input" "A" 2)))
                                                "expected" positive)
                        "negative" (json-object "premises" (vector premise) "expected" rival
                                                "excluded" #("item.output" "B" 25))))))
          (annealing-tests--trace configuration 2 "A different keyed result excludes the wrong calculation.")
          (test-assert (eq ':conflict
                           (review cases "rule-review/2" (lambda () (knowledge-retract configuration premise))))
                       "retracting a historical case during review prevents publication")
          (annealing-tests--observe configuration '("item.input" "B" 4) :valid-until 1)
          (test-assert (and (eq ':published (review cases "rule-review/2"))
                            (null (knowledge-view-holds (knowledge-tests--view configuration) '("item.input" "B" 4))))
                       "expired observations verify isolated positive and keyed negative cases")))))
  (dolist (case (list (list ':boolean t (json-false)) (list ':string "ready" "stopped")))
    (destructuring-bind (type literal opposed) case
      (with-test-configuration (configuration)
        (knowledge-define-schema configuration
                                 (knowledge-make-schema :predicate "signal.state"
                                                        :arguments (list (list :name "item" :type ':entity)
                                                                         (list :name "value" :type type))))
        (knowledge-define-schema configuration
                                 (knowledge-make-schema :predicate "signal.ready"
                                                        :arguments '((:name "item" :type :entity))))
        (annealing-tests--trace configuration 1 "Ready signals permit the next step.")
        (let* ((source (json-encode
                        (json-object "premises" (vector (vector "signal.state" "?item" literal))
                                     "guards" #() "bindings" #() "conclusion" #("signal.ready" "?item"))))
               (exercise (json-encode
                          (json-object
                           "positive" (json-object "premises" (vector (vector "signal.state" "A" literal))
                                                   "expected" #("signal.ready" "A"))
                           "negative" (json-object "premises" (vector (vector "signal.state" "B" opposed))
                                                   "expected" #("signal.ready" "B")))))
               (unverified
                 '(:object ("id" "unverified") ("kind" "procedure") ("action" "define")
                   ("source" "(lambda nil \"Return a value.\" 1)")
                   ("exercise" "(lambda (procedure) (= 1 (funcall procedure)))")
                   ("supported" nil) ("reason" "Reuse the observed operation.")
                   ("evidence" (:array "rule-review/1")))))
          (test-assert
           (eq ':published
               (annealing-tests--review
                configuration
                (list unverified (annealing-tests--rule-decision
                                  "ready" :source source :exercise exercise :evidence '("rule-review/1")))))
           "A literal-opposed negative case verifies a rule despite an unauthorized procedure proposal.")
          (test-assert
           (and (null (knowledge-base-procedure (knowledge-tests--reread configuration)
                                                (knowledge--workspace configuration) "unverified"))
                (null (annealing-snapshot configuration :force-p t)))
           "Unauthorized proposals neither execute nor prevent trace consumption and rule publication.")))))
  nil)
