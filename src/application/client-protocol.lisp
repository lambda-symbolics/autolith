(in-package #:autolith)

(defparameter *application-client-methods*
    '((:client-state application-client-state)
      (:settings application-client-settings)
      (:models application-client-models)
      (:set-setting application-client-set-setting :mutation)
      (:operations application-client-operations)
      (:invoke application-client-invoke :mutation)
      (:conversations application-client-conversations)
      (:jobs application-client-jobs)
      (:job application-client-job)
      (:job-transcript application-client-job-transcript)
      (:job-cancel application-client-job-cancel :mutation)
      (:resource application-client-resource))
  "Native channel commands, their handlers and which commands can mutate state.")

;;;; -- Portable Client Values --

(define-condition application-client-unavailable (error)
  ((reason :initarg :reason :reader application-client-unavailable-reason
           :documentation "Why the requested headless operation is unavailable."))
  (:report (lambda (condition stream)
             (write-string (application-client-unavailable-reason condition) stream)))
  (:documentation "An extension operation has no admitted headless implementation."))

(define-condition application-client-invalid-argument (autolith-error) ()
  (:documentation "A client argument has an invalid data representation."))

(-> application-client--json-data (t &key (:preserve-nil-p boolean)) t)
(defun application-client--json-data (value &key preserve-nil-p)
  "Project JSON objects and arrays into structured-output lists.
PRESERVE-NIL-P distinguishes native NIL and explicit false at the root."
  (when (and preserve-nil-p (json-false-p value))
    (return-from application-client--json-data (json-false)))
  (portable-value-map
   value
   (lambda (item child)
     (flet ((member-value (member)
              "Project a JSON member and retain an explicit null marker."
              (let ((projected (funcall child member)))
                (if (null member) ':null projected))))
       (typecase item
         (hash-table
          (cons :object (loop for key being the hash-keys of item using (hash-value member)
                              collect (list (if (stringp key)
                                                (funcall child key)
                                                (error 'application-client-unavailable
                                                       :reason "JSON object keys must be strings."))
                                            (member-value member)))))
         (string
          item)
         (vector
          (cons :array (map 'list #'member-value item)))
         (null
          (unless preserve-nil-p ':null))
         (t
          (unless (json-false-p item) item)))))
   :containers-p t :proper-lists-p t
   :maximum-depth 32 :maximum-nodes 16384 :list-node-policy ':container))

(-> application-client--structured-data-p (t) boolean)
(defun application-client--structured-data-p (value)
  "Return true for a tagged structured object or array."
  (and (consp value) (not (null (member (first value) '(:object :array))))))

(-> application-client--command-value (t) t)
(defun application-client--command-value (value)
  "Decode command objects and arrays, including explicit keyword values."
  (labels ((decode (item)
             (cond
               ((or (eq item ':null) (json-false-p item))
                nil)
               ((hash-table-p item)
                (multiple-value-bind (name present-p) (gethash "keyword" item)
                  (cond
                    ((not present-p)
                     (maphash (lambda (key member) (setf (gethash key item) (decode member))) item)
                     item)
                    ((and (= 1 (hash-table-count item)) (non-empty-string-p name))
                     (or (find-symbol (string-upcase name) '#:keyword)
                         (error 'application-client-invalid-argument :message "Unknown keyword value.")))
                    (t
                     (error 'application-client-invalid-argument
                            :message "A keyword value requires exactly one nonempty string member.")))))
               ((and (vectorp item) (not (stringp item)))
                (map 'vector #'decode item))
               (t
                item))))
    (decode (if (application-client--structured-data-p value)
                (cl-llm-provider-api:output-sexp->json value)
                value))))


;;;; -- Server Side --

;;; Semantic requests run against the channel's application in the world server.

(-> application-client--usage (application) list)
(defun application-client--usage (application)
  "Project measured request usage as a native plist without copying history."
  (let* ((conversation  (application-conversation application))
         (hub           (application-client-hub application))
         (usage         (with-lock-held ((client-hub-lock hub))
                          (client-hub-usage hub)))
         (cached-usage
           (with-recursive-lock-held ((conversation-append-lock conversation))
             (copy-tree (conversation-prompt-cache-usage conversation))))
         (input         (conversation--usage-field (or usage cached-usage) "input_tokens"))
         (configuration (application-configuration application)))
    (list :input              input
          :output             (conversation--usage-field usage "output_tokens")
          :cached             (conversation--usage-field (or usage cached-usage) "cached_input_tokens")
          :context-used       input
          :context-limit      (and (configuration-model-selected-p configuration)
                                   (config :context-window configuration))
          :context-measured-p (not (null input)))))

(-> application-client-live-job-count (application) integer)
(defun application-client-live-job-count (application)
  "Count nonterminal owned jobs without copying their potentially large progress."
  (let ((orchestrator (application--task-orchestrator application)))
    (if orchestrator
        (count-if-not #'job-terminal-p
                      (task-orchestrator-list-visible-jobs
                       orchestrator (application-agent application)))
        0)))

(-> application-client--turn-state (application) keyword)
(defun application-client--turn-state (application)
  "Return the channel turn state as a keyword."
  (let ((controller (application-input-controller application)))
    (cond
      ((null controller)
       ':idle)
      ((application-input-controller-turn-cancellation-p controller)
       ':cancelling)
      ((application-input-controller-turn-active-p controller)
       ':running)
      (t
       ':idle))))

(-> application-client--goal (application) list)
(defun application-client--goal (application)
  "Project the current channel goal as native values."
  (let ((goal (application-goal application)))
    (when (mission-goal-p goal)
      (list :objective     (getf goal :objective)
            :status        (getf goal :status)
            :kind          ':mission
            :created-at    (getf goal :created-at)
            :continuations (getf goal :continuations 0)))))

(-> application-client-state (application) list)
(defun application-client-state (application)
  "Return the current channel state as native Lisp values."
  (let ((configuration (application-configuration application))
        (conversation  (application-conversation application)))
    (list :workspace       (namestring (config :working-directory configuration))
          :title           (conversation-title conversation)
          :model           (config :model configuration)
          :effort          (config :reasoning-effort configuration)
          :permission-mode (application-permission-mode application)
          :turn-state      (application-client--turn-state application)
          :usage           (application-client--usage application)
          :live-job-count  (application-client-live-job-count application)
          :goal            (application-client--goal application)
          :plan-present-p  (not (null (plan-load configuration)))
          :health          :ready
          :report          nil)))

(-> application-client--result-unavailable ((option string)) list)
(defun application-client--result-unavailable (delivery)
  "Return the outcome of a mutation that settled without a sendable result."
  (list :outcome ':result-unavailable
        :report  "The request completed, but its result cannot be sent. Do not retry it."
        :value   (when delivery (list :delivery delivery))))

(-> application-client-run (application keyword &rest t) list)
(defun application-client-run (application command &rest arguments)
  "Dispatch native COMMAND with Lisp ARGUMENTS and return its semantic outcome."
  (let ((entry (assoc command *application-client-methods*)))
    (unless entry
      (return-from application-client-run
        (list :outcome :unsupported :report
              (format nil "The world server does not serve ~S." command))))
    (handler-case
        (let ((*active-application* application)
              (*configuration*      (application-configuration application))
              (*default-pathname-defaults*
                (config :working-directory (application-configuration application))))
          (multiple-value-bind (value delivery) (apply (second entry) application arguments)
            (cond
              ((and (or value (not (eq command ':invoke)))
                    (world-terminal-method-data-p value))
               (list :outcome :ok :value value))
              ((eq (third entry) ':mutation)
               (application-client--result-unavailable delivery))
              (t
               (list :outcome :condition :condition-type "result-unavailable"
                     :report "The result cannot be sent.")))))
      (application-client-operation-busy nil
        (list :outcome :busy :report "Another primary operation is active."))
      (application-client-operation-unavailable (condition)
        (list :outcome :unsupported :report (princ-to-string condition)))
      (application-client-unavailable (condition)
        (list :outcome :unsupported :report (application-client-unavailable-reason condition)))
      (application-turn-cancelled nil (list :outcome :cancelled))
      (error (condition)
        (list :outcome :condition :report (bounded-string (princ-to-string condition) :limit 2000) :condition-type
              (string-downcase (symbol-name (type-of condition))))))))
