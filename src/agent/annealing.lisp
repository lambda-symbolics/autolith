(in-package #:autolith)

;;;; -- Background Annealing --

(defparameter *annealing-retry-seconds* 300
  "The minimum delay after a failure or conflict in an automatic review.")

(defgeneric annealing-authorized-p (observer)
  (:documentation "Return true when OBSERVER has current background Lisp authority without prompting."))

(defmethod annealing-authorized-p ((observer agent-observer))
  "Withhold background Lisp execution when OBSERVER has no authority callback."
  (declare (ignore observer))
  nil)

(defmethod annealing-authorized-p ((observer callback-agent-observer))
  "Read current authority through the non-interactive callback of OBSERVER."
  (let ((callback (callback-agent-observer-annealing-authorization-callback observer)))
    (and callback (funcall callback) t)))

(defmethod annealing-authorized-p ((observer serialized-agent-observer))
  "Read current authority through the serialized delegate of OBSERVER."
  (with-recursive-lock-held ((serialized-agent-observer-lock observer))
    (annealing-authorized-p (serialized-agent-observer-delegate observer))))

(defparameter *annealing-review-submission-tool* '("annealing" "submit")
  "The namespace and name of the tool for submitting a review.")

(defparameter *annealing-review-contract*
  '(:type :object
    :properties
    (("decisions"
      (:type :array :items
       (:type                   :object
        :properties             (("id" (:type :string))
                                 ("kind" (:type :string :enum ("procedure" "rule")))
                                 ("action" (:type :string :enum ("retain" "define" "retire")))
                                 ("source" (:type :string))
                                 ("exercise" (:type :string))
                                 ("supported" (:type :boolean))
                                 ("reason" (:type :string))
                                 ("evidence" (:type :array :items (:type :string))))
        :required               ("id" "kind" "action" "source" "exercise" "supported" "reason" "evidence")
         :additional-properties nil))))
    :required ("decisions") :additional-properties nil)
  "The schema of a review of traces, procedures and rules.")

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
  "Read a rule and any missing predicate definitions from JSON TEXT."
  (let* ((object
           (annealing--json-object
            text '(:type :object :required ("premises" "guards" "bindings" "conclusion")
                   :additional-properties nil
                   :properties (("premises" nil) ("guards" nil) ("bindings" nil)
                                ("conclusion" nil) ("description" (:type :string))
                                ("predicates" (:type :array :items (:type :object)))))))
         (premises (gethash "premises" object))
         (guards (gethash "guards" object))
         (bindings (gethash "bindings" object))
         (conclusion (gethash "conclusion" object)))
    (unless (every (lambda (value)
                     (cl-llm-provider-api:output-schema-valid-p value '(:type :array)))
                   (list premises guards bindings conclusion))
      (knowledge--fail ':invalid-review text "Use arrays for rule patterns, guards and bindings."))
    (list :premises premises :guards guards :bindings bindings :conclusion conclusion
          :description (gethash "description" object)
          :schemas (map 'list #'knowledge-schema-from-json (gethash "predicates" object #())))))

(-> annealing--rule-cases (string) list)
(defun annealing--rule-cases (text)
  "Read observed or self-contained positive and negative rule cases from JSON TEXT."
  (let ((object
          (annealing--json-object
           text '(:type :object :required ("positive" "negative") :additional-properties nil
                  :properties (("positive" nil) ("negative" nil)))))
        (schema '(:type :object :required ("premises" "expected") :additional-properties nil
                  :properties (("premises" (:type :array :min-items 1))
                               ("expected" nil) ("excluded" (:type :array))))))
    (loop for (key name) in '((:positive "positive") (:negative "negative"))
          for item = (gethash name object)
          unless (cl-llm-provider-api:output-schema-valid-p item schema)
            do (knowledge--fail ':invalid-review text "Each rule case needs premises and an expected fact.")
          append (list key (list :premises (coerce (gethash "premises" item) 'list)
                                 :expected (gethash "expected" item)
                                 :excluded (gethash "excluded" item))))))

(-> annealing--decisions (list list) list)
(defun annealing--decisions (value snapshot)
  "Validate VALUE against SNAPSHOT and its selected trace IDs."
  (let* ((entries   (rest (annealing--field value "decisions")))
         (trace-ids (annealing--selected-trace-ids snapshot))
         (due       (mapcar #'annealing--key (getf snapshot :objects)))
         (seen      nil)
         (decisions nil))
    (unless (<= (length entries) (+ (length due) 4))
      (knowledge--fail ':invalid-review value "The review contains too many decisions."))
    (dolist (entry entries)
      (let* ((identifier  (annealing--field entry "id"))
             (kind        (cond ((equal (annealing--field entry "kind") "rule")
                                 ':rule)
                                ((member (annealing--field entry "kind") '(nil "procedure") :test #'equal)
                                 ':procedure)))
             (key         (list kind identifier))
             (object      (annealing--find-object key (getf snapshot :objects)))
             (metadata    (getf object :metadata))
             (basis       (when (and (eq kind ':rule) (getf metadata :dependencies)
                                     (not (equal (getf object :dependencies) (getf metadata :dependencies))))
                            ':dependency-change))
             (action      (annealing--field entry "action"))
             (evidence    (rest (annealing--field entry "evidence")))
             (source      (annealing--field entry "source"))
             (exercise    (annealing--field entry "exercise"))
             (reason      (annealing--field entry "reason"))
             (retain-p    (equal action "retain"))
             (define-p    (equal action "define"))
             (supported-p (and retain-p (eq (annealing--field entry "supported") t)))
             (rule        nil)
             (cases       nil))
        (unless (and kind (knowledge-rule-name-p identifier)
                     (not (member key seen :test #'equal))
                     (member action '("retain" "define" "retire") :test #'equal)
                     (non-empty-string-p reason) (<= (length reason) 2048)
                     (subsetp evidence trace-ids :test #'equal)
                     (or define-p object)
                     (or retain-p evidence basis)
                     (or (not supported-p) (eq kind ':rule) evidence)
                     (stringp source) (<= (length source) 16384)
                     (stringp exercise) (<= (length exercise) 8192)
                     (or define-p (zerop (length source))))
          (knowledge--fail ':invalid-review entry "The decision needs a valid target and supporting evidence."))
        (cond
          ((and (eq kind ':rule) (or define-p supported-p))
           (when define-p
             (setf rule (annealing--rule-source source)))
           (setf cases (annealing--rule-cases exercise)))
          (define-p
           (procedure-form source)
           (unless (non-empty-string-p exercise)
             (knowledge--fail ':invalid-review entry "Give an exercise for the procedure definition.")))
          ((plusp (length exercise))
           (knowledge--fail ':invalid-review entry "This decision does not take an exercise.")))
        (push key seen)
        (push (list :id identifier :kind kind :action action :source source :exercise exercise
                    :rule rule :cases cases :verified-p nil :supported-p supported-p :reason reason
                    :evidence evidence :review-basis (and (null evidence) basis))
              decisions)))
    (unless (every (lambda (key) (member key seen :test #'equal)) due)
      (knowledge--fail ':invalid-review value "Give a decision for each due procedure and rule."))
    (nreverse decisions)))

(-> call-with-tool-stubs (list function) t)
(defun call-with-tool-stubs (stubs function)
  "Call FUNCTION with temporary global tool STUBS and return all values.

STUBS contains (SYMBOL FUNCTION) pairs for dotted names in package AUTOLITH.
Restore all bindings on normal and nonlocal exits, including unbound names."
  (dolist (stub stubs)
    (unless (and (proper-list-p stub) (= 2 (length stub))
                 (symbolp (first stub))
                 (eq (symbol-package (first stub)) (find-package '#:autolith))
                 (find #\. (symbol-name (first stub)))
                 (functionp (second stub)))
      (knowledge--fail ':invalid-exercise stub "Tool stubs need (AUTOLITH::TOOL.NAME FUNCTION) pairs.")))
  (let ((originals (loop for stub in stubs
                         for name = (first stub)
                         collect (cons name (function-binding-snapshot name)))))
    (unwind-protect
         (progn
           (dolist (stub stubs)
             (setf (symbol-function (first stub)) (second stub)))
           (funcall function))
      (dolist (original originals)
        (function-binding-restore (first original) (rest original))))))

(-> annealing-verify-procedure
    (configuration list &key (:authority-function (option function))) boolean)
(defun annealing-verify-procedure (configuration decision &key authority-function)
  "Compile and exercise a procedure in a disposable worker under current full-access authority."
  (unless (and authority-function (funcall authority-function))
    (knowledge--fail ':verification-authority-required (getf decision :id)
                     "Procedure verification requires the current full-access Lisp execution grant."))
  (let* ((source   (procedure-form (getf decision :source)))
         (exercise (self-read-form (getf decision :exercise) :read-eval nil))
         (worker   (lisp-worker-create configuration :name "annealing-verification")))
    (unless (and (proper-list-p exercise) (eq (first exercise) 'lambda)
                 (proper-list-p (second exercise)) (= (length (second exercise)) 1)
                 (symbolp (first (second exercise))) (>= (length exercise) 3))
      (knowledge--fail ':invalid-review exercise "An exercise must be a lambda of one procedure argument."))
    (unwind-protect
         (let* ((*package* (find-package '#:autolith))
                (form      (write-to-string
                            `(multiple-value-bind (procedure warnings failure)
                                 (compile nil ',source)
                               (declare (ignore warnings))
                               (assert (not failure))
                               (multiple-value-bind (exercise warnings failure)
                                   (compile nil ',exercise)
                                 (declare (ignore warnings))
                                 (assert (not failure))
                                 (assert (funcall exercise procedure)))
                               t)))
                (response  (lisp-worker-request worker ':eval
                                                (list :package "AUTOLITH" :forms (list form)))))
           (unless (eq (getf (rest response) :status) ':ok)
             (knowledge--fail ':verification-failed (getf decision :id)
                              "The procedure exercise failed: ~A"
                              (bounded-string (or (getf (rest response) :message) "worker failure")
                                              :limit 1024)))
           t)
      (lisp-worker-stop worker))))

(-> annealing--review-context (list list &key (:procedure-verification-p boolean)) list)
(defun annealing--review-context (snapshot facts &key procedure-verification-p)
  "Return evidence, definitions, visible schemas and recent established facts for review."
  (let* ((base (getf snapshot :base))
         (workspace (getf snapshot :workspace))
         (roots (or (getf facts :cases) (getf facts :roots)))
         (rules (knowledge-base-active-rules base :workspace workspace))
         (predicates (remove-duplicates
                      (loop for (nil nil rule) in rules
                            append (cons (knowledge-rule-conclusion-predicate rule)
                                         (knowledge-rule-premise-predicates rule))) :test #'equal))
         (references (write-to-string (getf snapshot :traces) :readably t))
         (ranked (stable-sort (copy-list roots) #'>
                              :key (lambda (root)
                                     (cond
                                       ((search (first root) references)
                                        2)
                                       ((member (knowledge-proposition-predicate (second root)) predicates :test #'equal)
                                        1)
                                       (t
                                        0)))))
         (listed (subseq ranked 0 (min (length ranked) 96)))
         (schemas (loop for (scope owner predicate) being the hash-keys of (knowledge-base-schemas base)
                        using (hash-value entry)
                        when (and (knowledge-visible-p scope owner workspace)
                                  (eq (first entry) (knowledge-base-schema base predicate :workspace workspace)))
                          collect (first entry)))
         (view (list :workspace workspace :traces (getf snapshot :traces)
                     :procedure-verification-p procedure-verification-p
                     :due (getf snapshot :objects)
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
                     :schemas (sort schemas #'string< :key #'knowledge-schema-predicate)
                     :facts (loop for (id proposition) in listed
                                  collect (list id proposition (if (assoc id (getf facts :roots) :test #'equal)
                                                                   ':current ':historical)))
                     :omitted-facts (- (length roots) (length listed)))))
    (list (list :label "review snapshot" :content (write-to-string view :readably t)))))

(-> annealing--defer-procedure-definition (list list) (option list))
(defun annealing--defer-procedure-definition (decision snapshot)
  "Passively retain a due procedure when verification is unauthorized; omit a new proposal."
  (when (annealing--find-object (annealing--key decision) (getf snapshot :objects))
    (list :id (getf decision :id) :kind ':procedure :action "retain"
          :source "" :exercise "" :supported-p nil :verified-p nil
          :evidence (getf decision :evidence)
          :reason "Procedure revision deferred because verification requires full-access authority.")))

(-> annealing-review
    (configuration list &key (:check-function function) (:authority-function (option function)))
    (values keyword list))
(defun annealing-review
    (configuration snapshot &key (check-function (constantly nil)) authority-function)
  "Review SNAPSHOT and return publication status and decisions.

Defer unauthorized procedure definitions without discarding independent rule decisions."
  (annealing-progress-update configuration :phase "review" :completed 0 :total 0)
  (funcall check-function)
  (let* ((facts     (annealing--fact-snapshot snapshot :facts (fact-list configuration :visibility ':all)))
         (value     (infer (annealing--review-task)
                           :context         (annealing--review-context
                                             snapshot facts :procedure-verification-p
                                             (and authority-function (funcall authority-function) t))
                           :contract        *annealing-review-contract*
                           :submission-tool *annealing-review-submission-tool*
                           :configuration   configuration
                           :capabilities    ':read
                           :budget          nil))
         (decisions (annealing--decisions value snapshot))
         (staged    (annealing--stage snapshot decisions :now (getf snapshot :time))))
    (setf decisions
          (remove nil
                  (loop for decision in decisions
                        for index from 0
                        do (funcall check-function)
                           (annealing-progress-update
                            configuration :phase "verify"
                                          :completed (+ 40 (floor (* 45 index) (max 1 (length decisions)))) :total 100)
                        collect
                        (cond
                          ((getf decision :cases)
                           (annealing--verify-rule staged decision :facts facts :workspace (getf snapshot :workspace))
                           (setf (getf decision :verified-p) t)
                           decision)
                          ((equal (getf decision :action) "define")
                           (handler-case
                               (progn
                                 (annealing-verify-procedure configuration decision :authority-function authority-function)
                                 (setf (getf decision :verified-p) t)
                                 decision)
                             (knowledge-error (condition)
                               (if (eq (knowledge-error-code condition) ':verification-authority-required)
                                   (annealing--defer-procedure-definition decision snapshot)
                                   (error condition)))))
                          (t
                           decision)))))
    (funcall check-function)
    (annealing-progress-update configuration :phase "publish" :completed 90 :total 100)
    (let ((result (annealing-publish configuration snapshot decisions :rule-facts facts)))
      (annealing-progress-update configuration
                                 :phase (if (eq result ':published) "complete" "conflict")
                                 :completed 100 :total 100 :status result)
      (values result decisions))))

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

(-> annealing--run-job
    (configuration list job &key (:observer (option agent-observer))
                                (:authority-function function)) keyword)
(defun annealing--run-job (configuration snapshot job &key observer authority-function)
  "Review SNAPSHOT, finalize retry timing and report completion on every exit."
  (let ((result    ':failed)
        (decisions nil))
    (unwind-protect
         (progn
           (multiple-value-setq (result decisions)
             (annealing-review configuration snapshot
                               :check-function     (lambda () (job-check-cancellation job))
                               :authority-function authority-function))
           result)
      (when (eq (job-cancellation-reason job) ':annealing-disabled)
        (setf result ':disabled)
        (annealing-progress-update configuration :phase "disabled" :status ':disabled))
      (when (eq result ':failed)
        (annealing-progress-update configuration :phase "failed" :status ':failed))
      (with-lock-held (*annealing-job-lock*)
        (let ((entry (gethash (knowledge--workspace configuration) *annealing-jobs*)))
          (when (eq (getf entry :job) job)
            (setf (getf entry :retry-at)
                  (if (member result '(:disabled :published))
                      0
                      (+ (get-universal-time) *annealing-retry-seconds*))))))
      (annealing--notify observer :snapshot snapshot :decisions decisions :result result))))

(-> annealing-stop (configuration) null)
(defun annealing-stop (configuration)
  "Cancel the current workspace review without waiting for it to finish."
  (let ((job (with-lock-held (*annealing-job-lock*)
               (getf (gethash (knowledge--workspace configuration) *annealing-jobs*) :job))))
    (when (and job (not (job-terminal-p job)))
      (job-cancel job :reason ':annealing-disabled)))
  nil)

(-> annealing-start
    (configuration &key (:force-p boolean) (:conversation (option conversation)) (:observer (option agent-observer)))
    (option job))
(defun annealing-start (configuration &key force-p conversation observer)
  "Start one due workspace review or return the job that is already running.

Delay automatic retries after failures and conflicts. CONVERSATION supplies uncompacted evidence."
  (when (and (annealing-enabled-p configuration) (knowledge-active-p configuration))
    (let ((workspace (knowledge--workspace configuration))
          (now       (get-universal-time)))
      (with-lock-held (*annealing-job-lock*)
        (let* ((previous (gethash workspace *annealing-jobs*))
               (job      (getf previous :job)))
          (cond
            ((and job (not (job-terminal-p job)))
             job)
            ((and (not force-p) (< now (getf previous :retry-at 0)))
             nil)
            (t
             (when-let ((snapshot (annealing-snapshot configuration :force-p force-p :conversation conversation)))
               (unless *annealing-pool*
                 (setf *annealing-pool*
                       (make-job-pool :name "Autolith annealing" :maximum-concurrency 2
                                      :maximum-live-jobs 32 :maximum-batch-size 1
                                      :terminal-retention-limit 16)))
               (let* ((configuration (configuration-copy configuration))
                      (job           (job-pool-submit
                                      *annealing-pool*
                                      (lambda (job)
                                        (annealing--run-job
                                         configuration snapshot job :observer observer
                                         :authority-function
                                         (lambda ()
                                           (and observer (annealing-authorized-p observer)))))
                                      :name "Anneal workspace definitions")))
                 (setf (gethash workspace *annealing-jobs*)
                       (list :job job :retry-at (+ now *annealing-retry-seconds*)))
                 job)))))))))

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
