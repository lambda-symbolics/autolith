(in-package #:autolith)

;;;; -- Local Common Lisp Evaluation --

(deftype application-lisp-evaluation-status ()
  "The terminal outcome of one explicit local Common Lisp evaluation."
  '(member :ok :aborted :error))

(defstruct (application-lisp-evaluation
             (:constructor application-lisp-evaluation-create
                 (&key status output values value-kinds condition restart-names
                       selected-restart-name)))
  "Captured outcome of one explicit active-image Common Lisp evaluation."
  (status ':ok :type application-lisp-evaluation-status)
  (output "" :type string)
  (values nil :type list)
  (value-kinds nil :type list)
  (condition nil :type (option string))
  (restart-names nil :type list)
  (selected-restart-name nil :type (option string)))

(defparameter *application-lisp-value-restart-names*
  '(supply-arguments use-value store-value)
  "Restart names whose ordinary interactive use expects Lisp arguments.")

(-> application-lisp-input-incomplete-p (string) boolean)
(defun application-lisp-input-incomplete-p (source)
  "Return true when SOURCE begins a Common Lisp form that needs more input.

The probe disables read-time evaluation so submission classification cannot run
SOURCE twice. Reader errors other than end of file are complete submissions and
are presented by the evaluator."
  (handler-case
      (progn
        (self-read-form source :read-eval nil)
        nil)
    (end-of-file ()
      t)
    (reader-error ()
      nil)
    (error ()
      nil)))

(-> application-lisp-input-with-text
    ((or string user-message-input) string)
    (or string user-message-input))
(defun application-lisp-input-with-text (input text)
  "Return INPUT with exact replacement TEXT and preserved image attachments."
  (etypecase input
    (string
     (copy-seq text))
    (user-message-input
     (user-message-input-create
      :text            text
      :image-pathnames (user-message-input-image-pathnames input)))))

(-> application-lisp--control-condition-p (condition) boolean)
(defun application-lisp--control-condition-p (condition)
  "Return true when CONDITION belongs to Autolith's own control boundary."
  (typep condition
         '(or application-turn-cancelled
              application-input-failed
              autolith-control-condition
              agent-loop-error
              conversation-invariant-error
              active-image-corruption)))

(defparameter *application-lisp-restart-reports* nil
  "Bounded snapshot reports keyed by live restart identity during one selection.")

(-> application-lisp--restart-report (restart) string)
(defun application-lisp--restart-report (restart)
  "Sanitize RESTART's captured report; an uncaptured restart has no report."
  (let ((entry (assoc restart *application-lisp-restart-reports* :test #'eq)))
    (sanitize-text (if entry (rest entry) "") :single-line-p t)))

(-> application-lisp--restart-arguments (string) list)
(defun application-lisp--restart-arguments (source)
  "Evaluate one Lisp SOURCE form in AUTOLITH and return all restart arguments."
  (let ((*package* (find-package '#:autolith)))
    (multiple-value-list (eval (self-read-form source)))))

(-> application-lisp-call-with-debugger
    (function &key (:application (option application))
                   (:source (option string))
                   (:operation-kind keyword)
                   (:retry-p boolean)
                   (:return-values-p boolean)
                   (:restart-selector (option function))
                   (:debug-condition-p function))
    (values list (member :ok :aborted) (option string) list (option string)))
(defun application-lisp-call-with-debugger
    (function &key application (source "") (operation-kind ':lisp)
      (retry-p t) (return-values-p nil) restart-selector
      (debug-condition-p (constantly t)))
  "Run FUNCTION with Autolith's selection, evaluation, and control policies.

The library owns live restart extent and recovery execution. The selector sees
CONDITION and live RESTARTS; its portable snapshot is bound for the diagnosis UI.
Return values, status, condition report, restart names, and selected restart name."
  (let ((outcome
          (call-with-debugger
           function
           :selector
           (when restart-selector
             (lambda (session)
                (let* ((restarts                        (debug-session-restarts session))
                       (*application-debugger-snapshot* (debug-session-snapshot session))
                       (*application-lisp-restart-reports*
                         (loop for restart in restarts
                               for description in (getf *application-debugger-snapshot* :restarts)
                               collect (cons restart (getf description :report)))))
                  (funcall restart-selector (debug-session-condition session) restarts))))
           :condition-p        debug-condition-p
           :passthrough-p      #'application-lisp--control-condition-p
           :restart-p          (lambda (restart)
                                 (and (restart-name restart)
                                      (not (eq (restart-name restart) 'abort))))
           :evaluate-source    #'application-lisp--restart-arguments
           :observer
           (when application
             (lambda (event payload)
               (when (eq event ':recovery-failed)
                 (application-present
                  application
                  (terminal-failure-line
                   (format nil "recovery failed: ~A"
                           (text-cell-prefix
                            (sanitize-text (getf payload :recovery-condition-report)
                                           :single-line-p t)
                            512)))))))
           :source             (or source "")
           :operation-kind     operation-kind
           :retry-p            retry-p
           :return-values-p    return-values-p
           :abort-restart-name 'abort-user-operation
           :abort-report       "Return to the Autolith prompt.")))
    (values (outcome-values outcome)
            (outcome-status outcome)
            (outcome-condition-report outcome)
            (outcome-restart-names outcome)
            (outcome-selected-restart-name outcome))))

(defvar *application-lisp-submission-function* nil
  "A typed operation to run in place of reading and evaluating submitted Lisp.")

(-> application-lisp-evaluate
    (string &key (:restart-selector (option function))
                 (:application (option application)))
    application-lisp-evaluation)
(defun application-lisp-evaluate (source &key restart-selector application)
  "Evaluate exactly one SOURCE form in the active AUTOLITH package.

RESTART-SELECTOR receives the signaling condition and selectable restart
objects. It returns a selected restart and, optionally, a Lisp source form whose
multiple values become restart arguments. Returning NIL aborts only this local
evaluation. APPLICATION enables its registered command and tool function
bindings. Output and every returned value are captured without mutation
journaling or provider conversation projection."
  (let ((output-stream                   (make-string-output-stream))
        (raw-values                      nil)
        (status                          ':ok)
        (condition-text                  nil)
        (restart-names                   nil)
        (selected-restart-name           nil)
        (*application-lisp-tool-results* (make-hash-table :test #'eq)))
    (handler-case
        (let ((*standard-output*                   output-stream)
              (*error-output*                      output-stream)
              (*trace-output*                      output-stream)
              (*package*                           (find-package '#:autolith))
              (*application-operation-application* application))
          (multiple-value-bind
                (values debugger-status debugger-condition debugger-restart-names
                        debugger-selected-restart-name)
                (application-lisp-call-with-debugger
                 (lambda ()
                     (if *application-lisp-submission-function*
                        (let ((function                               *application-lisp-submission-function*)
                              (*application-lisp-submission-function* nil))
                          (funcall function))
                        (progn
                          (when application
                            (application-operation-install-bindings application))
                          (eval (self-read-form source)))))
                 :application      application
                 :source           source
                 :operation-kind   ':lisp
                 :retry-p          t
                 :return-values-p  t
                 :restart-selector restart-selector)
            (setf raw-values values
                  status debugger-status
                  condition-text debugger-condition
                  restart-names debugger-restart-names
                  selected-restart-name debugger-selected-restart-name)))
      ((or application-turn-cancelled
           application-input-failed
           agent-loop-error
           conversation-invariant-error
           active-image-corruption)
       (condition)
       (error condition))
      (serious-condition (condition)
        (setf status ':error
              condition-text (princ-to-string condition)
              raw-values nil)))
    (let ((*standard-output* output-stream)
          (*error-output*    output-stream)
          (*trace-output*    output-stream)
          (*package*         (find-package '#:autolith)))
      (multiple-value-bind (rendered-values value-kinds)
          (application-lisp--render-values raw-values application)
        (application-lisp-evaluation-create
         :status                status
         :output                (get-output-stream-string output-stream)
         :values rendered-values :value-kinds value-kinds
         :condition             condition-text
         :restart-names         restart-names
         :selected-restart-name selected-restart-name)))))


;;;; -- Local Evaluation Presentation --

(-> application-lisp-code-spans (string) list)
(defun application-lisp-code-spans (source)
  "Return Lisp SOURCE as syntax-highlighted spans, or as plain code when it does not highlight."
  (or (syntax--highlight-spans source
                               :language              *application-common-lisp-language*
                               :rainbow-parentheses-p t)
      (list (terminal-span ':code source))))

(-> application-lisp--source-entry (string) list)
(defun application-lisp--source-entry (source)
  "Return exact submitted SOURCE as one syntax-highlighted local transcript entry."
  (append
   (list (terminal-span ':lisp-prompt "* "))
   (application-lisp-code-spans source)))

(-> application-lisp--output-spans (string) list)
(defun application-lisp--output-spans (output)
  "Return captured OUTPUT as a marked local evaluation section."
  (when (non-empty-string-p output)
    (append
     (list (terminal-span ':notice "· output")
           (terminal-span ':plain (string #\Newline))
           (terminal-span ':plain output))
     (unless (char= (char output (1- (length output))) #\Newline)
       (list (terminal-span ':plain (string #\Newline)))))))

(-> application-lisp--result-entry (application-lisp-evaluation) list)
(defun application-lisp--result-entry (evaluation)
  "Return EVALUATION's output, values, or condition as terminal spans."
  (append
   (application-lisp--output-spans
    (application-lisp-evaluation-output evaluation))
   (case (application-lisp-evaluation-status evaluation)
     (:ok
      (if-let ((values (application-lisp-evaluation-values evaluation)))
          (loop for value in values
                for index from 0
                for kind = (nth index (application-lisp-evaluation-value-kinds evaluation))
                append
                (append
                 (unless (zerop index)
                   (list (terminal-span ':plain (string #\Newline))))
                 (case kind
                   (:handoff
                    value)
                   (:text
                    (list (terminal-span ':success "⇒ ")
                          (terminal-span ':plain value)))
                   (otherwise
                    (cons (terminal-span ':success "⇒ ")
                          (application-lisp--value-spans value))))))
          (list (terminal-span ':success "⇒ ")
                (terminal-span ':dim "no values"))))
     (:aborted
      (append
       (list (terminal-span ':failure "! aborted"))
       (when (application-lisp-evaluation-condition evaluation)
         (list
          (terminal-span
           ':failure
           (format nil ": ~A"
                   (application-lisp-evaluation-condition evaluation)))))))
     (:error
      (list
       (terminal-span ':failure "! error: ")
       (terminal-span
        ':failure
        (or (application-lisp-evaluation-condition evaluation)
            "unknown local evaluation failure")))))))

(-> application-lisp--debugger-choice
    (string string &key (:group string) (:spans list) (:action (option keyword)) (:argument-schema list)) list)
(defun application-lisp--debugger-choice (id label &key group spans action argument-schema)
  "Return a portable debugger row with opaque ID and styled SPANS."
  (append (list :id id :label label :group group
                :description       (terminal--spans-text spans)
                :description-spans (application-transcript--notice spans))
          (when action (list :action action))
          (when argument-schema (list :argument-schema argument-schema))))

(-> application-lisp--restart-items (list) list)
(defun application-lisp--restart-items (restarts)
  "Return numeric, styled choices for the ordered live RESTARTS."
  (loop for restart in restarts
        for index from 0
        for name = (restart-name restart)
        collect (application-lisp--debugger-choice
                 (make-identifier) (format nil "~D" index)
                 :group           "live restarts"
                 :spans           (list (terminal-span (if (eq name 'abort-user-operation) ':failure ':code)
                                                       (format nil "~(~A~)" name))
                                        (terminal-span ':dim (format nil "  ~A" (application-lisp--restart-report restart))))
                 :argument-schema (when (member name *application-lisp-value-restart-names*)
                                    '(:type :string)))))

(-> application-lisp--debugger-condition-entry (condition) list)
(defun application-lisp--debugger-condition-entry (condition)
  "Return the condition report, typed details and source location as terminal spans."
  (let* ((snapshot *application-debugger-snapshot*)
         (metadata (or (getf snapshot :condition-metadata) (condition-metadata condition)))
         (location (getf metadata :location)))
    (flet ((display-text (text)
             "Sanitize one debugger field for terminal presentation."
             (sanitize-text text :single-line-p t)))
      (append
       (list (terminal-span ':failure "! restart debugger")
             (terminal-span ':dim "  ")
             (terminal-span ':code (display-text (or (getf snapshot :condition-type)
                                                     (string-downcase (string (type-of condition))))))
             (terminal-span ':plain (string #\Newline))
             (terminal-span ':notice (format nil "  ~A" (display-text (or (getf snapshot :condition-report)
                                                                         (princ-to-string condition))))))
       (loop for field in (getf metadata :fields)
             append (list (terminal-span ':plain (string #\Newline))
                          (terminal-span ':notice (format nil "~A: " (display-text (getf field :label))))
                          (terminal-span ':code (display-text (getf field :value)))))
       (when location
         (list (terminal-span ':plain (string #\Newline))
               (terminal-span ':notice "location: ")
               (terminal-span ':code
                              (display-text
                               (format nil "~A~A" (or (getf location :pathname) "input")
                                       (cond
                                         ((getf location :line)
                                          (format nil ":~D~@[:~D~]" (getf location :line) (getf location :column)))
                                         ((getf location :position)
                                          (format nil " at stream position ~D" (getf location :position)))
                                         (t
                                          "")))))))))))

(-> application-lisp--read-restart-value (application-interaction) (option string))
(defun application-lisp--read-restart-value (interaction)
  "Ask for a Lisp argument form through INTERACTION and return the submitted source."
  (when (application-interaction-revise
         interaction :content '(:message "enter one Lisp form; its multiple values become restart arguments")
         :actions             '((:id :submit :label "Invoke restart") (:id :cancel :label "Dismiss"))
         :answer-schema       '((:action :submit :schema (:type :string)) (:action :cancel :schema (:type :null)))
         :validate-answer     (lambda (action value) (or (eq action ':cancel) (non-empty-string-p value))))
    (multiple-value-bind (action source) (application-interaction-await interaction)
      (when (eq action ':submit) source))))

(-> application-lisp--preferred-restart-index (list) (integer 0))
(defun application-lisp--preferred-restart-index (restarts)
  "Return the most useful initial selector index for live RESTARTS."
  (or (position-if
       (lambda (restart)
         (member (restart-name restart)
                 *application-lisp-value-restart-names*
                 :test #'eq))
       restarts)
      (position 'abort-user-operation restarts :key #'restart-name :test #'eq)
      0))

(-> application-lisp--select-restart
    (application condition list)
    (values (option (or restart recovery)) (option string)))
(defun application-lisp--select-restart (application condition restarts)
  "Offer live RESTARTS and model recoveries through an owned interaction.
Return the selected restart or recovery and any Lisp argument source, or two NIL values."
  (unless (application-interaction-available-p application ':restart)
    (return-from application-lisp--select-restart (values nil nil)))
  (let* ((live-items      (application-lisp--restart-items restarts))
         (default-id      (getf (nth (application-lisp--preferred-restart-index restarts) live-items) :id))
         (condition-entry (application-transcript--notice (application-lisp--debugger-condition-entry condition)))
         (recovery-ids    (loop repeat (length *application-debugger-recovery-names*) collect (make-identifier)))
         (diagnose-id     (make-identifier))
         (cancel-id       (make-identifier))
         (info-id         (make-identifier))
         (session         (make-instance 'application-debugger-session
                                         :snapshot *application-debugger-snapshot* :application application))
         (interaction     nil))
    (labels ((describe-dialog (diagnosing-p diagnosis-session)
               "Return the content, actions and schemas for the current debugger page."
               (let* ((snapshot  (application-debugger-poll diagnosis-session))
                      (running-p (member (getf snapshot :state) '(:idle :running)))
                      (items
                        (append
                         live-items
                         (list
                          (if diagnosing-p
                              (if running-p
                                  (application-lisp--debugger-choice
                                   cancel-id "cancel-diagnosis" :group "Autolith diagnosis" :action ':cancel-diagnosis
                                   :spans (list (terminal-span ':failure "cancel diagnosis")))
                                  (application-lisp--debugger-choice
                                   info-id "diagnosis" :group "Autolith diagnosis" :action ':back
                                   :spans (list (terminal-span ':notice "diagnosis")
                                                (terminal-span ':dim
                                                               (format nil "  ~A" (or (getf snapshot :failure)
                                                                                      (getf snapshot :explanation)
                                                                                      "Diagnosis completed without an explanation."))))))
                              (application-lisp--debugger-choice
                               diagnose-id "ask-autolith" :group "Autolith diagnosis" :action ':diagnose
                               :spans (list (terminal-span ':brand "Ask Autolith why this failed")))))
                         (when diagnosing-p
                           (loop for proposal in (reverse (getf snapshot :proposals))
                                 for id in recovery-ids
                                 for name in *application-debugger-recovery-names*
                                 collect (application-lisp--debugger-choice
                                          id name :group "Autolith recoveries"
                                          :spans         (list (terminal-span ':success name)
                                                               (terminal-span ':dim (format nil "  ~A" (recovery-report proposal))))))))))
                 (values (list :choices items :default-id default-id :description-spans condition-entry :search-p nil)
                         (append '((:id :choose :label "Choose") (:id :cancel :label "Dismiss"))
                                 (if diagnosing-p
                                     '((:id :cancel-diagnosis :label "Cancel diagnosis") (:id :back :label "Back"))
                                     '((:id :diagnose :label "Ask Autolith"))))
                         (append (list (list :action ':choose :schema
                                            (list :type ':string :enum (loop for item in items
                                                                           unless (getf item :action) collect (getf item :id))))
                                       '(:action :cancel :schema (:type :null)))
                                 (if diagnosing-p
                                     '((:action :cancel-diagnosis :schema (:type :null)) (:action :back :schema (:type :null)))
                                     '((:action :diagnose :schema (:type :null))))))))

             (revise-dialog (diagnosing-p &key pending-p expected-revision (diagnosis-session session))
               "Publish the current debugger page with an optional revision guard."
               (multiple-value-bind (content actions schemas) (describe-dialog diagnosing-p diagnosis-session)
                 (application-interaction-revise interaction :content content :actions actions
                                                 :answer-schema schemas :pending-p pending-p
                                                 :expected-revision expected-revision)))

             (choose (id)
               "Resolve opaque ID to a live restart or a validated recovery."
               (let ((index (position id live-items :key (lambda (item) (getf item :id)) :test #'equal)))
                 (if index
                     (let ((restart (nth index restarts)))
                       (if (getf (nth index live-items) :argument-schema)
                           (let ((source (application-lisp--read-restart-value interaction)))
                             (values (and source restart) source))
                           (values restart nil)))
                     (let ((index (position id recovery-ids :test #'equal)))
                       (values (and index (nth index (reverse (getf (application-debugger-poll session) :proposals)))) nil))))))
      (unwind-protect
           (progn
             (multiple-value-bind (content actions schemas) (describe-dialog nil session)
               (setf interaction (application-interaction-open
                                  application :kind ':restart :title "restart debugger"
                                  :content content :actions actions :answer-schema schemas)))
             (when interaction
               (loop
                 (multiple-value-bind (action id) (application-interaction-await interaction)
                   (case action
                     (:choose
                      (return-from application-lisp--select-restart (choose id)))
                     (:diagnose
                      (setf session (make-instance 'application-debugger-session
                                                   :snapshot *application-debugger-snapshot* :application application))
                      (multiple-value-bind (revised-p revision) (revise-dialog t)
                        (unless revised-p (return))
                        (let ((diagnosis-session  session)
                              (diagnosis-revision revision))
                          (application-debugger-start-diagnosis
                           diagnosis-session (application-configuration application)
                           :changed-function
                           (lambda ()
                             (when (eq session diagnosis-session)
                               (multiple-value-bind (revised-p next-revision)
                                   (revise-dialog t :pending-p t :expected-revision diagnosis-revision
                                                    :diagnosis-session diagnosis-session)
                                 (when revised-p (setf diagnosis-revision next-revision)))))))))
                     ((:cancel-diagnosis :back)
                      (application-debugger-cancel-diagnosis session)
                      (unless (revise-dialog nil) (return)))
                     (otherwise
                      (return)))))))
        (when interaction (application-interaction-close interaction))
        (when (eq (getf (application-debugger-poll session) :state) ':running)
          (application-debugger-cancel-diagnosis session)))))
  (values nil nil))

(-> application-lisp-call-with-ui-debugger
    (application function
     &key (:debug-condition-p function)
          (:source (option string))
          (:operation-kind keyword)
          (:retry-p boolean)
          (:return-values-p boolean))
    (values list (member :ok :aborted) (option string) list (option string)))
(defun application-lisp-call-with-ui-debugger
    (application function
     &key (debug-condition-p (constantly t)) source
       (operation-kind ':command) (retry-p t) (return-values-p nil))
  "Call FUNCTION and use a restart dialog in APPLICATION for eligible conditions.
Return the list of result values, the status, the condition report, the list
of restart names and the selected restart name."
  (let ((effective-source (or source "")))
    (application-lisp-call-with-debugger
     function
     :application       application
     :source            effective-source
     :operation-kind    operation-kind
     :retry-p           retry-p
     :return-values-p   return-values-p
     :restart-selector
     (lambda (condition restarts)
       (application-lisp--select-restart application condition restarts))
     :debug-condition-p debug-condition-p)))

(-> application-lisp--present-source (application string) null)
(defun application-lisp--present-source (application source)
  "Present admitted Lisp SOURCE as one input record."
  (if (application-hosted-p application)
      (application-transcript-local application :kind ':input
                                              :data   (application-transcript--text ':lisp source))
      (application-present application (application-lisp--source-entry source)))
  nil)

(-> application-lisp--publish-output (application application-lisp-evaluation) null)
(defun application-lisp--publish-output (application evaluation)
  "Publish captured output from EVALUATION in the transcript of APPLICATION.
Publish the rendered values on success or the message on failure or cancellation."
  (flet ((output (name format text)
           "Publish TEXT in FORMAT with NAME identifying the part of the evaluation."
           (application-transcript-local
            application :kind ':output :data (application-transcript--text format text :name name))))
    (let ((text (application-lisp-evaluation-output evaluation)))
      (when (non-empty-string-p text)
        (output "stdout" ':plain text)))
    (case (application-lisp-evaluation-status evaluation)
      (:ok
       (let ((values (application-lisp-evaluation-values evaluation)))
         (if values
             (loop for value in values
                   for kind in (application-lisp-evaluation-value-kinds evaluation)
                   do (case kind
                        (:handoff
                         (application-transcript-local
                          application :kind ':output :data (list* :name "handoff" (application-transcript--notice value))))
                        (:text
                         (output "value" ':plain value))
                        (otherwise
                         (output "value" ':lisp value))))
             (output "no-values" ':plain "No values."))))
      (:aborted
       (output "aborted" ':plain (or (application-lisp-evaluation-condition evaluation) "")))
      (:error
       (output "error" ':plain (or (application-lisp-evaluation-condition evaluation) "Evaluation failed.")))))
  nil)

(-> application-lisp--finish-input (application string application-lisp-evaluation) keyword)
(defun application-lisp--finish-input (application source evaluation)
  "Present and durably retain the final outcome of local Lisp SOURCE."
  (let* ((result-entry (application-lisp--result-entry evaluation))
         (status       (application-lisp-evaluation-status evaluation))
         (result       (terminal--spans-text result-entry)))
    (if (application-hosted-p application)
        (application-lisp--publish-output application evaluation)
        (application-present application result-entry))
    (conversation-append-user-operation
     (application-conversation application)
     :kind   ':lisp
     :source source
     :status status
     :result result)
    (case status
      (:ok
       ':continue)
      (:aborted
       ':aborted)
      (:error
       ':failed))))

(-> application-run-lisp-input
    (application string &key (:interactive-p boolean))
    keyword)
(defun application-run-lisp-input (application source &key (interactive-p t))
  "Evaluate local Lisp SOURCE and retain bounded context for later requests.

INTERACTIVE-P permits command pickers and restart selection. Present completed
evaluation results before durable retention so a persistence failure cannot
conceal local side effects. The persistence failure still propagates to the
caller."
  (application-lisp--present-source application source)
  (application-set-local-activity application "evaluating local Lisp")
  (let ((evaluation
          (unwind-protect
               (let ((*application-local-user-evaluation-p*               t)
                     (*application-command-interactive-p*                 interactive-p)
                     (*application-user-operation-recording-suppressed-p* t))
                 (application-lisp-evaluate
                  source
                  :application      application
                  :restart-selector (and interactive-p
                                         (lambda (condition restarts)
                                           (application-lisp--select-restart
                                            application condition restarts)))))
            (application-set-local-activity application nil))))
    (application-lisp--finish-input application source evaluation)))

(-> application-lisp--value-columns ((option application)) (integer 1))
(defun application-lisp--value-columns (application)
  "Return the local result width after reserving its prefix and edge column."
  (if (and application (slot-boundp application 'ui) (application-ui application))
      (max 1 (- (terminal-columns
                 (terminal-ui-terminal (application-ui application))) 3))
      78))

(-> application-lisp--value-spans (string) list)
(defun application-lisp--value-spans (value)
  "Highlight a rendered VALUE, including canonical Common Lisp booleans."
  (if (member value '("NIL" "T") :test #'string-equal)
      (list (terminal-span ':syntax-number value))
      (or (handler-case
              (syntax--highlight-spans value
                                       :language              *application-common-lisp-language*
                                       :rainbow-parentheses-p t)
            (error () nil))
          (list (terminal-span ':code value)))))

(-> application-lisp-value-entry (string t) list)
(defun application-lisp-value-entry (title value)
  "Return VALUE as highlighted Lisp beneath a marked TITLE."
  (cons (terminal-span ':brand (format nil "# ~A~%" title))
        (application-lisp--value-spans (application-lisp-render-value value :columns 16000))))

(-> application-lisp--render-values
    (list (option application)) (values list list))
(defun application-lisp--render-values (values application)
  "Snapshot VALUES for display and return each one's kind beside it.
A :LISP or :TEXT value is display text. A :HANDOFF value is the finished entry
of a background handoff. Use tool presentation only for unambiguous, unchanged
content identities. No raw values or tool objects escape in the returned lists."
  (let ((texts nil)
        (kinds nil))
    (dolist (value values)
      (let ((snapshot (gethash value *application-lisp-tool-results*)))
        (if (and snapshot (string= value (second snapshot)))
            (progn
              (push (first snapshot) texts)
              (push (third snapshot) kinds))
            (progn
              (push (application-lisp--render-value
                     value :columns        (application-lisp--value-columns application)
                           :initial-column 2)
                    texts)
              (push ':lisp kinds)))))
    (values (nreverse texts) (nreverse kinds))))
