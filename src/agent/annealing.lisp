(in-package #:autolith)

;;;; -- Background Annealing --

(defparameter *annealing-retry-seconds* 600
  "The minimum delay before retrying an automatic review or a deferred due object.")

(defparameter *annealing-review-submission-tool* '("annealing" "submit")
  "The namespace and name of the tool for submitting a review.")

(defparameter *annealing-decision-contract*
  '(:type :object
    :properties (("id" (:type :string))
                 ("kind" (:type :string :enum ("procedure" "rule")))
                 ("action" (:type :string :enum ("retain" "define" "retire")))
                 ("source" (:type :string))
                 ("supported" (:type :boolean))
                 ("reason" (:type :string))
                 ("evidence" (:type :array :items (:type :string))))
    :required ("id" "kind" "action" "source" "supported" "reason" "evidence")
    :additional-properties nil)
  "The shape of an individual review decision.")

(defparameter *annealing-review-contract*
  `(:type :object
    :properties (("decisions" (:type :array :items ,*annealing-decision-contract*)))
    :required ("decisions") :additional-properties nil)
  "The review contract advertised to the provider.")

(defparameter *annealing-review-envelope*
  '(:type :object :properties (("decisions" (:type :array)))
    :required ("decisions") :additional-properties nil)
  "The local submission envelope, validated before salvaging individual rows.")

(-> annealing--review-task () string)
(defun annealing--review-task ()
  "Render the Org review instructions shipped with Autolith."
  (org-templater:render
   :template       (uiop:read-file-string
                    (asdf:system-relative-pathname :autolith #p"docs/annealing-prompt.org"))
   :config         (dict 'eq)
   :output-profile ':prompt))

(defvar *annealing-job-lock* (make-lock "Autolith annealing jobs")
  "Serialize workspace review scheduling.")

(defvar *annealing-jobs* (make-hash-table :test #'equal)
  "Each workspace's latest managed job and automatic retry time.")

(defvar *annealing-preparations* (make-hash-table :test #'equal)
  "Pending preparations by workspace under the job lock.")

(defvar *annealing-pool* nil
  "The lazily created process-local background review pool.")

(-> annealing--field (list string) t)
(defun annealing--field (object name)
  "Return NAME from a native tagged inference OBJECT."
  (second (assoc name (rest object) :test #'equal)))

(-> annealing--json-object (string list) hash-table)
(defun annealing--json-object (text schema)
  "Decode TEXT as a JSON object that satisfies SCHEMA."
  (let ((object (handler-case (json-decode text) (json-error () nil))))
    (unless (cl-llm-provider-api:output-schema-valid-p object schema)
      (knowledge--fail ':invalid-review text "Expected a JSON object with keys ~{~A~^, ~}."
                       (getf schema :required)))
    object))

(-> annealing--rule-source (string) list)
(defun annealing--rule-source (text)
  "Read a rule and any missing predicate definitions from JSON TEXT.

Omitted guards and bindings default to empty arrays."
  (let* ((object
           (annealing--json-object
            text '(:type :object :required ("premises" "conclusion")
                   :additional-properties nil
                   :properties (("premises" nil) ("guards" nil) ("bindings" nil)
                                ("conclusion" nil) ("description" (:type :string))
                                ("predicates" (:type :array :items (:type :object)))))))
         (premises   (gethash "premises" object))
         (guards     (gethash "guards" object #()))
         (bindings   (gethash "bindings" object #()))
         (conclusion (gethash "conclusion" object)))
    (unless (every (lambda (value)
                     (cl-llm-provider-api:output-schema-valid-p value '(:type :array)))
                   (list premises guards bindings conclusion))
      (knowledge--fail ':invalid-review text "Use arrays for rule patterns, guards and bindings."))
    (list :premises premises :guards guards :bindings bindings :conclusion conclusion
          :description (gethash "description" object)
          :schemas     (loop for schema across (gethash "predicates" object #())
                             for key = (gethash "key" schema)
                             unless (or (null key) (and (vectorp key) (not (stringp key))))
                               do (knowledge--fail ':invalid-schema schema "Schema key must be an array.")
                             collect (knowledge-schema-from-json schema)))))

(-> annealing--decision (t list list) list)
(defun annealing--decision (entry snapshot trace-ids)
  "Validate one ENTRY and read any proposed rule source."
  (unless (handler-case
              (cl-llm-provider-api:output-schema-valid-p
               (cl-llm-provider-api:output-sexp->json entry) *annealing-decision-contract*)
            (cl-llm-provider-api:output-value-error () nil))
    (knowledge--fail ':invalid-review entry "The decision does not match the review schema."))
  (let* ((identifier  (annealing--field entry "id"))
         (kind        (if (equal (annealing--field entry "kind") "rule") ':rule ':procedure))
         (object      (annealing--find-object (list kind identifier) (getf snapshot :objects)))
         (metadata    (getf object :metadata))
         (basis       (when (and (eq kind ':rule) (getf metadata :dependencies)
                                 (not (equal (getf object :dependencies) (getf metadata :dependencies))))
                        ':dependency-change))
         (action      (annealing--field entry "action"))
         (evidence    (rest (annealing--field entry "evidence")))
         (source      (annealing--field entry "source"))
         (reason      (annealing--field entry "reason"))
         (retain-p    (equal action "retain"))
         (define-p    (equal action "define"))
         (supported-p (and retain-p (eq (annealing--field entry "supported") t))))
    (unless (and (rule-name-p identifier)
                 (non-empty-string-p reason) (<= (length reason) 2048)
                 (subsetp evidence trace-ids :test #'equal)
                 (or define-p object)
                 (or (and retain-p (not supported-p)) evidence basis)
                 (<= (length source) 16384)
                 (or define-p (zerop (length source))))
      (knowledge--fail ':invalid-review entry "The decision needs a valid target and supporting evidence."))
    (list :id identifier :kind kind :action action :source source
          :rule (when (and (eq kind ':rule) define-p) (annealing--rule-source source))
          :verified-p nil :supported-p supported-p :reason reason
          :evidence evidence :review-basis (and (null evidence) basis))))

(-> annealing--decisions (list list) (values list (option knowledge-error)))
(defun annealing--decisions (value snapshot)
  "Return valid entries in VALUE and the first validation failure, if any."
  (let ((trace-ids (annealing--selected-trace-ids snapshot))
        (failure   nil))
    (values (loop for entry in (rest (annealing--field value "decisions"))
                  for decision = (handler-case (annealing--decision entry snapshot trace-ids)
                                   (knowledge-error (condition)
                                     (unless failure (setf failure condition))
                                     nil))
                  when decision collect decision)
            failure)))

(-> annealing-verify-procedure (configuration list) boolean)
(defun annealing-verify-procedure (configuration decision)
  "Compile a procedure in a disposable worker without calling it."
  (let* ((source (procedure-form (getf decision :source)))
         (worker (lisp-worker-create configuration :name "annealing-verification")))
    (unwind-protect
         (let* ((*package* (find-package '#:autolith))
                (form      (write-to-string
                            `(multiple-value-bind (procedure warnings failure)
                                 (compile nil ',source)
                               (declare (ignore procedure warnings))
                               (assert (not failure))
                               t)))
                (response  (lisp-worker-request worker ':eval
                                                (list :package "AUTOLITH" :forms (list form)))))
           (unless (eq (getf (rest response) :status) ':ok)
             (knowledge--fail ':verification-failed (getf decision :id)
                              "Procedure compilation failed: ~A"
                              (bounded-string (or (getf (rest response) :message) "worker failure")
                                              :limit 1024)))
           t)
      (lisp-worker-stop worker))))

(-> annealing--review-context (list list) list)
(defun annealing--review-context (snapshot facts)
  "Return evidence, definitions, visible schemas and recent established facts for review."
  (let* ((base       (getf snapshot :base))
         (workspace  (getf snapshot :workspace))
         (roots      (getf facts :roots))
         (rules      (knowledge-base-active-rules base :workspace workspace))
         (predicates (remove-duplicates
                      (loop for (nil nil rule) in rules
                            append (cons (rule-conclusion-predicate rule)
                                         (rule-premise-predicates rule))) :test #'equal))
         (references (write-to-string (getf snapshot :traces) :readably t))
         (ranked     (stable-sort (copy-list roots) #'>
                                  :key (lambda (root)
                                         (cond
                                           ((search (first root) references)
                                            2)
                                           ((member (proposition-predicate (second root)) predicates :test #'equal)
                                            1)
                                           (t
                                            0)))))
         (listed     (subseq ranked 0 (min (length ranked) 96)))
         (schemas    (loop for (scope owner predicate) being the hash-keys of (knowledge-base-schemas base)
                           using (hash-value entry)
                           when (and (knowledge-visible-p scope owner workspace)
                                     (eq (first entry) (knowledge-base-schema base predicate :workspace workspace)))
                             collect (first entry)))
         (view       (list :workspace workspace :traces (getf snapshot :traces)
                           :due           (getf snapshot :objects)
                           :workspace-definitions
                           (loop for object in (getf snapshot :catalog)
                                 collect (list :kind (annealing--kind object) :id (getf object :id)
                                               :definition (if (eq (annealing--kind object) ':rule)
                                                               (getf object :source)
                                                               (bounded-string (getf object :source) :limit 512))))
                           :global-rules
                           (loop for (entry nil rule) in rules
                                 when (eq (getf entry :scope) ':global) collect rule into globals
                                 when (>= (length globals) 16) return globals
                                 finally (return globals))
                           :schemas       (sort schemas #'string< :key #'schema-predicate)
                           :facts         (loop for (id proposition) in listed
                                                collect (list id proposition ':current))
                           :omitted-facts (- (length roots) (length listed)))))
    (list (list :label "review snapshot" :content (write-to-string view :readably t)))))

(-> annealing--verify-rules (list list &key (:facts list) (:check-function function))
    (values list (option knowledge-error)))
(defun annealing--verify-rules (snapshot decisions &key facts check-function)
  "Verify staged rules as a batch, salvaging independent decisions if the batch fails."
  (let ((workspace (getf snapshot :workspace)))
    (labels ((validate (candidates)
               (funcall check-function)
               (let ((staged (annealing--stage snapshot candidates :now (getf snapshot :time))))
                 (annealing--check-rule-view
                  staged candidates :workspace workspace :facts facts
                  :predicates (annealing--related-predicates (getf snapshot :base) candidates :workspace workspace)))
               t))
      (cond
        ((null decisions)
         (values nil nil))
        ((and (= (length decisions) (length (remove-duplicates decisions :key #'annealing--key :test #'equal)))
              (handler-case (validate decisions) (knowledge-error () nil)))
         (values decisions nil))
        (t
         (let ((accepted nil)
               (failure  nil))
           (dolist (decision decisions)
             (unless (annealing--find-object (annealing--key decision) accepted)
               (let ((candidates (append accepted (list decision))))
                 (handler-case (progn (validate candidates) (setf accepted candidates))
                   (knowledge-error (condition)
                     (unless failure (setf failure condition)))))))
           (values accepted failure)))))))

(-> annealing-review (configuration list &key (:check-function function)) (values keyword list boolean))
(defun annealing-review (configuration snapshot &key (check-function (constantly nil)))
  "Return SNAPSHOT's publication status, accepted decisions and whether any due object was deferred."
  (annealing-progress-update configuration :phase "review" :completed 0 :total 0)
  (funcall check-function)
  (let* ((facts (annealing--fact-snapshot snapshot :facts (fact-list configuration :visibility ':all)))
         (value
           (multiple-value-bind (model model-provider effort)
               (rlm--purpose-model-route configuration ':annealing-model)
             ;; Create review resources from the workspace configuration instead of session state.
             (let ((registry (make-default-tool-registry :configuration configuration)))
               (unwind-protect
                    (infer (annealing--review-task)
                           :context             (annealing--review-context snapshot facts)
                           :contract            *annealing-review-contract*
                           :submission-tool     *annealing-review-submission-tool*
                           :submission-envelope *annealing-review-envelope*
                           :model               model
                           :model-provider      model-provider
                           :effort              effort
                           :provider            (provider-create configuration)
                           :configuration       configuration
                           :source-registry     registry
                           :capabilities        ':read
                           :budget              nil)
                 (tool-registry-close-runtime-state registry))))))
    (multiple-value-bind (decisions failure) (annealing--decisions value snapshot)
      (let ((procedures nil)
            (rules      nil))
        (loop for decision in decisions
              for index from 0
              for key = (annealing--key decision)
              do (funcall check-function)
                 (annealing-progress-update
                  configuration :phase "verify"
                                :completed (+ 40 (floor (* 45 index) (max 1 (length decisions)))) :total 100)
                 (cond
                   ((eq (first key) ':rule)
                    (push decision rules))
                   ((not (annealing--find-object key procedures))
                    (handler-case
                        (progn
                          (when (equal (getf decision :action) "define")
                            (setf (getf decision :verified-p) (annealing-verify-procedure configuration decision)))
                          (push decision procedures))
                      (knowledge-error (condition)
                        (unless failure (setf failure condition)))))))
        (multiple-value-bind (verified rule-failure)
            (annealing--verify-rules snapshot (nreverse rules) :facts facts :check-function check-function)
          (dolist (decision verified)
            (when (equal (getf decision :action) "define")
              (setf (getf decision :verified-p) t)))
          (let* ((accepted   (remove-if-not (lambda (decision)
                                             (or (member decision procedures :test #'eq)
                                                 (member decision verified :test #'eq))) decisions))
                 (deferred-p (some (lambda (object) (not (annealing--find-object (annealing--key object) accepted)))
                                   (getf snapshot :objects))))
            (funcall check-function)
            (when (and (null accepted) (or failure rule-failure deferred-p))
              (if (or failure rule-failure)
                  (error (or failure rule-failure))
                  (knowledge--fail ':invalid-review nil "No decisions were given for the due objects.")))
            (annealing-progress-update configuration :phase "publish" :completed 90 :total 100)
            (let ((result (annealing-publish configuration snapshot accepted)))
              (annealing-progress-update configuration
                                        :phase (if (eq result ':published) "complete" "conflict")
                                        :completed 100 :total 100 :status result)
              (values result accepted (and deferred-p t)))))))))

(-> annealing--notify
    ((option agent-observer) &key (:snapshot list) (:decisions list) (:result keyword)) null)
(defun annealing--notify (observer &key snapshot decisions result)
  "Send the review result and any published changes to OBSERVER."
  (when observer
    (handler-case
        (agent-observer-status observer ':annealing-completed
                               (annealing-completion-event snapshot decisions result))
      (error () nil)))
  nil)

(-> annealing--run-job (configuration list job &key (:observer (option agent-observer))) keyword)
(defun annealing--run-job (configuration snapshot job &key observer)
  "Review SNAPSHOT, finalize retry timing and report completion on every exit."
  (let ((result     ':failed)
        (decisions  nil)
        (deferred-p nil))
    (unwind-protect
         (progn
           (multiple-value-setq (result decisions deferred-p)
             (annealing-review configuration snapshot :check-function (lambda () (job-check-cancellation job))))
           result)
      (when (eq (job-cancellation-reason job) ':annealing-disabled)
        (setf result ':disabled)
        (annealing-progress-update configuration :phase "disabled" :status ':disabled))
      (when (eq result ':failed)
        (annealing-progress-update configuration :phase "failed" :status ':failed))
      (let ((workspace (knowledge--workspace configuration)))
        (with-lock-held (*annealing-job-lock*)
          (let ((entry (gethash workspace *annealing-jobs*)))
            (when (eq (getf entry :job) job)
              (setf (getf entry :retry-at)
                    (if (or (eq result ':disabled) (and (eq result ':published) (not deferred-p)))
                        0
                        (+ (get-universal-time) *annealing-retry-seconds*)))))))
      (annealing--notify observer :snapshot snapshot :decisions decisions :result result))))

(-> annealing--job-pool () job-pool)
(defun annealing--job-pool ()
  "Return the process-local review pool, creating it on demand."
  (or (with-lock-held (*annealing-job-lock*) *annealing-pool*)
      ;; Concurrent constructors can discard a pool that has never started threads.
      (let ((pool (make-job-pool :name "Autolith annealing" :maximum-concurrency 2
                                 :maximum-live-jobs 32 :maximum-batch-size 1
                                 :terminal-retention-limit 16 :start-threads-p nil)))
        (with-lock-held (*annealing-job-lock*)
          (or *annealing-pool* (setf *annealing-pool* pool))))))

(-> annealing--submit
    (configuration list &key (:workspace string) (:preparation list) (:now timestamp)
     (:observer (option agent-observer)))
  (option job))
(defun annealing--submit (configuration snapshot &key workspace preparation now observer)
  "Start a review only after registering its job against PREPARATION."
  (when (with-lock-held (*annealing-job-lock*) (getf preparation :cancelled-p))
    (return-from annealing--submit nil))
  (let ((configuration (configuration-copy configuration))
        (ready         (bt:make-semaphore :count 0))
        (admitted-p    nil)
        (job           nil))
    (unwind-protect
         (progn
           (setf job (job-pool-submit
                      (annealing--job-pool)
                      (lambda (job)
                        (bt:wait-on-semaphore ready)
                        (if admitted-p
                            (annealing--run-job configuration snapshot job :observer observer)
                            ':disabled))
                      :name "Anneal workspace definitions"))
           (with-lock-held (*annealing-job-lock*)
             (unless (getf preparation :cancelled-p)
               (setf (gethash workspace *annealing-jobs*)
                     (list :job job :retry-at (+ now *annealing-retry-seconds*))
                     admitted-p t)))
           (and admitted-p job))
      (unwind-protect
           (when (and job (not admitted-p))
             (job-cancel job :reason ':annealing-disabled))
        (bt:signal-semaphore ready)))))

(-> annealing-stop (configuration) null)
(defun annealing-stop (configuration)
  "Cancel preparation and review for the workspace without waiting for either."
  (let* ((workspace (knowledge--workspace configuration))
         (job       (with-lock-held (*annealing-job-lock*)
                      (when-let ((preparation (gethash workspace *annealing-preparations*)))
                        (setf (getf preparation :cancelled-p) t))
                      (getf (gethash workspace *annealing-jobs*) :job))))
    (when (and job (not (job-terminal-p job)))
      (job-cancel job :reason ':annealing-disabled)))
  nil)

(-> annealing-start
    (configuration &key (:force-p boolean) (:conversation (option conversation)) (:observer (option agent-observer)))
  (option job))
(defun annealing-start (configuration &key force-p conversation observer)
  "Start one due workspace review or return the job that is already running.

Delay retries after failures, conflicts or deferred due objects. CONVERSATION supplies uncompacted evidence."
  (when (knowledge-active-p configuration)
    (let ((workspace   (knowledge--workspace configuration))
          (now         (get-universal-time))
          (preparation nil)
          (running     nil))
      (unwind-protect
           (progn
             (with-lock-held (*annealing-job-lock*)
               (loop
                 (let* ((previous (gethash workspace *annealing-jobs*))
                        (job      (getf previous :job))
                        (pending  (gethash workspace *annealing-preparations*)))
                   (cond
                     ((and job (not (job-terminal-p job)))
                      (setf running job)
                      (return))
                     ((and (not force-p) (or pending (< now (getf previous :retry-at 0))))
                      (return-from annealing-start nil))
                     (pending
                      (sb-thread:condition-wait (getf pending :wakeup) *annealing-job-lock*))
                     (t
                      (setf preparation (list :wakeup      (sb-thread:make-waitqueue :name "Annealing preparation")
                                              :cancelled-p nil)
                            (gethash workspace *annealing-preparations*) preparation)
                      (return))))))
             (if running
                 (and (annealing-enabled-p configuration) running)
                 (when-let ((snapshot (annealing-snapshot configuration :force-p force-p :conversation conversation)))
                   (annealing--submit configuration snapshot
                                      :workspace   workspace
                                      :preparation preparation
                                      :now         now
                                      :observer    observer))))
        (when preparation
          (with-lock-held (*annealing-job-lock*)
            (remhash workspace *annealing-preparations*)
            (sb-thread:condition-broadcast (getf preparation :wakeup))))))))

(-> annealing-prepare
    (configuration conversation &key (:observer (option agent-observer))) null)
(defun annealing-prepare (configuration conversation &key observer)
  "Recover durable turn credit and traces, then schedule any due review."
  (when (knowledge-capture-p configuration)
    (handler-case
        (when (annealing-enabled-p configuration)
          (experience-recover-compactions configuration conversation)
          (annealing-start configuration :conversation conversation :observer observer))
      (error (condition)
        ;; Review failures are independent of ordinary channel requests.
        (annealing-progress-update configuration
                                   :phase  (bounded-string (safe-condition-report condition)
                                                           :limit 128)
                                   :status ':failed))))
  nil)
