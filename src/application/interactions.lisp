(in-package #:autolith)

;;;; -- Semantic Interactions --

(defparameter *application-interaction-kinds* '(:picker :approval :restart :form :page :onboarding :fact-manager)
  "The supported semantic interaction kinds for client negotiation.")

(defparameter *application-interaction-wire-keywords*
  '(:interaction-opened :interaction-updated :interaction-settled
    :interaction-id :id :revision :kind :title :content :actions :answer-schema :protected-p
    :picker :approval :restart :form :page :body :body-spans :choices :default-id :label :description :group :entry :message
    :tally :detail :argument :description-spans :hint :hint-spans :search-p :visible-count :query
    :argument-schema :action :status :type :enum :properties :required :items
    :string :integer :boolean :object :array :null :max-length :max-items :minimum :maximum
    :choose :cancel :submit :remove :search :next :previous :diagnose :cancel-diagnosis
    :command :external-tool :channel-deletion :accepted :cancelled :unavailable :preempted
    :disconnected :closed)
  "The wire vocabulary of semantic interaction producers.")

(defparameter *application-interaction-owner* nil
  "The principal for the current operation, :CHANNEL for a shared approval, or NIL if unowned.")

(defparameter *application-interaction-operation-id* nil
  "The operation identifier of the current producer, or NIL.")

(defparameter *application-interaction-picker-token* nil
  "The staging token of a submission picker, or NIL outside a staging claim.")

(defclass application-interaction ()
  ((application :initarg :application :reader application-interaction-application
                :documentation "The application that owns the interaction.")
   (owner :initarg :owner :reader application-interaction-owner
          :documentation "The principal for an owned interaction or :CHANNEL for a shared approval.")
   (route :initarg :route :reader application-interaction-route
          :documentation "The originating route for an owned interaction or NIL for a shared approval.")
   (operation-id :initarg :operation-id :reader application-interaction-operation-id
                 :documentation "The operation that opened the interaction.")
   (picker-token :initform *application-interaction-picker-token* :reader application-interaction-picker-token
                 :documentation "The staging token of a submission picker, if any.")
   (protected-p :initarg :protected-p :reader application-interaction-protected-p
                :documentation "Whether delivery requires a protected connection and excludes replay.")
   (descriptor :initarg :descriptor :accessor application-interaction-descriptor
               :documentation "The public descriptor of the current revision.")
   (validate-answer :initarg :validate-answer :accessor application-interaction-validate-answer
                    :documentation "An optional pure predicate that takes the action and the answer value.")
   (condition-variable :initform      (make-condition-variable :name "Autolith interaction")
                       :reader        application-interaction-condition-variable
                       :documentation "The condition variable used to notify the owner of a transition.")
   (action :initform nil :accessor application-interaction-action
           :documentation "The action that settled this revision, if any.")
   (value :initform nil :accessor application-interaction-value
          :documentation "The admitted answer until the owner takes it.")
   (answer-taken-p :initform nil :accessor application-interaction-answer-taken-p
                   :documentation "Whether the producer has taken the answer to this revision.")
   (reason :initform nil :accessor application-interaction-reason
           :documentation "The reason why the interaction was closed, or NIL while it is live."))
  (:documentation "A revisioned request for an answer from an admitted client."))

(define-condition application-interaction-error (autolith-error)
  ((code :initarg :code :reader application-interaction-error-code
         :documentation "The public error code for the answer.")
   (message :initarg :message :reader application-interaction-error-message
            :documentation "The public message for the answer."))
  (:report (lambda (condition stream)
             (write-string (application-interaction-error-message condition) stream)))
  (:documentation "An error signalled when an answer cannot be admitted to an interaction."))

(-> application-interaction--audience-locked
    (application keyword (or null keyword string) &key (:route t) (:protected-p boolean)) list)
(defun application-interaction--audience-locked (application kind owner &key route protected-p)
  "Return the principals admitted for KIND, OWNER and ROUTE under the hub lock."
  (cond
    ((and (eq owner ':channel) (eq kind ':approval) (not protected-p))
     (application-interaction-principals-locked application kind))
    ((and (stringp owner)
          (member route (client-hub-routes (application-client-hub application)))
          (application-interaction-route-eligible-p route kind :protected-p protected-p)
          (equal owner (world-mux-route-principal route)))
     (list owner))))

(-> application-interaction--audience (application-interaction) list)
(defun application-interaction--audience (interaction)
  "Return the principals admitted for INTERACTION under the hub lock."
  (application-interaction--audience-locked
   (application-interaction-application interaction)
   (getf (application-interaction-descriptor interaction) :kind)
   (application-interaction-owner interaction)
   :route       (application-interaction-route interaction)
   :protected-p (application-interaction-protected-p interaction)))

(-> application-interaction-available-p
    (application keyword &key (:owner (or null keyword string)) (:route t) (:protected-p boolean)) boolean)
(defun application-interaction-available-p
    (application kind &key (owner *application-interaction-owner*) (route *application-client-route*) protected-p)
  "Return true if APPLICATION has an eligible client for KIND and OWNER.
For an owned interaction, test ROUTE. If PROTECTED-P is true, require a
protected connection."
  (with-lock-held ((client-hub-lock (application-client-hub application)))
    (not (null (application-interaction--audience-locked application kind owner
                                                       :route route :protected-p protected-p)))))

(-> application-interaction--publish-locked (application-interaction keyword &key (:status keyword)) t)
(defun application-interaction--publish-locked (interaction topic &key status)
  "Publish the descriptor or settlement of INTERACTION under the hub lock."
  (let* ((application (application-interaction-application interaction))
         (descriptor  (application-interaction-descriptor interaction))
         (audience    (application-interaction--audience interaction)))
    (if audience
        (application-interaction-publish-locked
         application topic (if status
                               (list :id (getf descriptor :id) :revision (getf descriptor :revision)
                                     :status status)
                               descriptor)
         :operation-id     (application-interaction-operation-id interaction)
         :audience         audience
         :interaction-kind (getf descriptor :kind)
         :owner            (application-interaction-owner interaction)
         :route            (application-interaction-route interaction)
         :retain-p         (not (application-interaction-protected-p interaction))
         :protected-p      (application-interaction-protected-p interaction)))))

(-> application-interaction-open
    (application &key (:owner (or null keyword string)) (:route t) (:operation-id (option string))
     (:kind keyword) (:title string) (:content list) (:actions list) (:answer-schema list)
     (:validate-answer (option function)) (:protected-p boolean))
    (option application-interaction))
(defun application-interaction-open
    (application &key (owner *application-interaction-owner*) (route *application-client-route*)
      (operation-id *application-interaction-operation-id*) kind title content actions
      answer-schema validate-answer protected-p)
  "Publish and return a new interaction in APPLICATION.
Return NIL if no client is eligible or the picker claim was cancelled."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (if (and (not (first *application-interaction-picker-token*))
               (application-interaction--audience-locked application kind owner :route route :protected-p protected-p))
          (let* ((identifier  (make-identifier))
                 (descriptor  (append (list :id identifier :revision 1 :kind kind :title title
                                             :content content :actions actions :answer-schema answer-schema)
                                      (when protected-p (list :protected-p t))))
                 (interaction (make-instance 'application-interaction
                                             :application application :owner owner
                                             :route (unless (eq owner ':channel) route)
                                             :operation-id operation-id :descriptor descriptor
                                             :validate-answer validate-answer :protected-p protected-p)))
            (setf (gethash identifier (client-hub-interactions hub)) interaction)
            (application-interaction--publish-locked interaction ':interaction-opened)
            interaction)))))

(-> application-interaction-await (application-interaction) (values (option keyword) t keyword))
(defun application-interaction-await (interaction)
  "Wait for an answer or closure of INTERACTION. Take the action and value once
and return them with :ACCEPTED. Otherwise return NIL twice and the closing
reason, or :SETTLED if the answer was already taken and the interaction is open."
  (let ((lock (client-hub-lock (application-client-hub (application-interaction-application interaction)))))
    (with-lock-held (lock)
      (loop until (or (application-interaction-reason interaction)
                      (application-interaction-action interaction))
            do (condition-wait (application-interaction-condition-variable interaction) lock))
      (cond
        ((and (application-interaction-action interaction)
              (not (application-interaction-answer-taken-p interaction)))
         (setf (application-interaction-answer-taken-p interaction) t)
         (values (application-interaction-action interaction)
                 (shiftf (application-interaction-value interaction) nil)
                 ':accepted))
        (t
         (values nil nil (or (application-interaction-reason interaction) ':settled)))))))

(-> application-interaction-live-p (application-interaction) boolean)
(defun application-interaction-live-p (interaction)
  "Return true if INTERACTION has not closed or been dismissed."
  (with-lock-held ((client-hub-lock (application-client-hub (application-interaction-application interaction))))
    (and (not (application-interaction-reason interaction))
         (not (eq (application-interaction-action interaction) ':cancel)))))

(-> application-interaction-revise
    (application-interaction &key (:title string) (:content list) (:actions list)
     (:answer-schema list) (:validate-answer (option function)) (:pending-p boolean)
     (:expected-revision (option (integer 1))))
    (values boolean (option (integer 1))))
(defun application-interaction-revise
    (interaction &key (title nil title-p) (content nil content-p) (actions nil actions-p)
      (answer-schema nil answer-schema-p) (validate-answer nil validate-answer-p) pending-p expected-revision)
  "Publish a new revision of INTERACTION. Return true and the new revision number on success.
If PENDING-P is true, require an unanswered revision. Otherwise require a
previously taken answer other than cancellation. If EXPECTED-REVISION is
supplied, require that revision number. Return two NIL values if the update fails."
  (let ((hub (application-client-hub (application-interaction-application interaction))))
    (with-lock-held ((client-hub-lock hub))
      (cond
        ((or (application-interaction-reason interaction)
             (and expected-revision
                  (/= expected-revision (getf (application-interaction-descriptor interaction) :revision)))
             (if pending-p
                 (application-interaction-action interaction)
                 (or (not (application-interaction-answer-taken-p interaction))
                     (eq (application-interaction-action interaction) ':cancel))))
         (values nil nil))
        (t
         (let ((descriptor (copy-list (application-interaction-descriptor interaction))))
           (incf (getf descriptor :revision))
           (if title-p (setf (getf descriptor :title) title))
           (if content-p (setf (getf descriptor :content) content))
           (if actions-p (setf (getf descriptor :actions) actions))
           (if answer-schema-p (setf (getf descriptor :answer-schema) answer-schema))
           (if validate-answer-p
               (setf (application-interaction-validate-answer interaction) validate-answer))
           (setf (application-interaction-descriptor interaction) descriptor
                 (application-interaction-action interaction) nil
                 (application-interaction-answer-taken-p interaction) nil
                 (application-interaction-value interaction) nil)
           (application-interaction--publish-locked interaction ':interaction-updated)
           (values t (getf descriptor :revision))))))))

(-> application-interaction-revises-p (list (option keyword)) boolean)
(defun application-interaction-revises-p (descriptor action)
  "Return true if ACTION awaits another revision of DESCRIPTOR."
  (not (null (and action
                  (case (getf descriptor :kind)
                    (:fact-manager
                     (not (eq action ':cancel)))
                    (:onboarding
                     (not (member action '(:cancel :refuse))))
                    (:restart
                     (member action '(:choose :diagnose :cancel-diagnosis :back)))
                    (:picker
                     (member action '(:remove :search :next :previous))))))))

(-> application-interaction--close-locked (application-interaction keyword &key (:preserve-answer-p boolean)) null)
(defun application-interaction--close-locked (interaction reason &key preserve-answer-p)
  "Close INTERACTION under the hub lock and notify the waiter.
Record REASON, or :CANCELLED if a cancellation was accepted. If
PRESERVE-ANSWER-P is false, discard the answer. Return NIL."
  (unless (application-interaction-reason interaction)
    (let* ((descriptor (application-interaction-descriptor interaction))
           (hub        (application-client-hub (application-interaction-application interaction))))
      (setf (application-interaction-reason interaction)
            (if (eq (application-interaction-action interaction) ':cancel) ':cancelled reason))
      (unless preserve-answer-p
        (setf (application-interaction-answer-taken-p interaction) t
              (application-interaction-value interaction) nil))
      (remhash (getf descriptor :id) (client-hub-interactions hub))
      ;; Close clients that still await the revision after an accepted answer.
      (when (or (null (application-interaction-action interaction))
                (application-interaction-revises-p descriptor (application-interaction-action interaction)))
        (application-interaction--publish-locked interaction ':interaction-settled :status reason))
      (condition-notify (application-interaction-condition-variable interaction))))
  nil)

(-> application-interaction-close (application-interaction &optional keyword) keyword)
(defun application-interaction-close (interaction &optional (reason ':closed))
  "Close INTERACTION with REASON and return the recorded closing reason.
Return :CANCELLED if a cancellation was accepted before closure."
  (with-lock-held ((client-hub-lock (application-client-hub (application-interaction-application interaction))))
    (application-interaction--close-locked interaction reason)
    (application-interaction-reason interaction)))

(-> application-interaction--object-p (list t) boolean)
(defun application-interaction--object-p (schema value)
  "Return true if VALUE is a native object that satisfies SCHEMA."
  (and (hash-table-p value)
       (loop with properties = (getf schema :properties)
             for key being the hash-keys of value using (hash-value member)
             always (and (stringp key)
                         (let ((property (assoc key properties :test #'equal)))
                           (or (null properties)
                               (and property (application-interaction--value-p (second property) member t))))))
       (every (lambda (key) (nth-value 1 (gethash key value))) (getf schema :required))))

(-> application-interaction--array-p (list t) boolean)
(defun application-interaction--array-p (schema value)
  "Return true if VALUE is a native array that satisfies SCHEMA."
  (let ((items (getf schema :items)))
    (and (vectorp value) (not (stringp value))
         (<= (length value) (getf schema :max-items (length value)))
         (or (null items)
             (every (lambda (item) (application-interaction--value-p items item t)) value)))))

(-> application-interaction--value-p (list t &optional boolean) boolean)
(defun application-interaction--value-p (schema value &optional structured-p)
  "Return true if VALUE satisfies SCHEMA with distinct collection null and false values."
  (let* ((missing (list nil))
         (enum    (getf schema :enum missing)))
    (and (case (getf schema :type)
           (:null
            (if structured-p (null value) (eq value ':null)))
           (:string
            (and (stringp value) (<= (length value) (getf schema :max-length (length value)))))
           (:integer
            (and (integerp value) (<= (getf schema :minimum value) value (getf schema :maximum value))))
           (:boolean
            (or (eq value t) (json-false-p value) (and (not structured-p) (null value))))
           (:object
            (application-interaction--object-p schema value))
           (:array
            (application-interaction--array-p schema value)))
         (or (eq enum missing)
             (member (cond
                       ((json-false-p value)
                        nil)
                       ((and structured-p (null value))
                        ':null)
                       (t
                        value))
                     enum :test #'equal))
         t)))

(-> application-interaction-answer
    (application string &key (:route t) (:interaction-id t) (:revision t) (:action t) (:value t)) list)
(defun application-interaction-answer
    (application principal &key (route *application-client-route*) interaction-id revision action value)
  "Admit an answer from PRINCIPAL on ROUTE or signal an interaction error. Return the public receipt."
  (unless (and (stringp interaction-id) (typep revision '(integer 1)) (keywordp action))
    (error 'application-interaction-error :code ':invalid-arguments :message "Invalid interaction answer."))
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (let* ((interaction (gethash interaction-id (client-hub-interactions hub)))
             (descriptor  (and interaction (application-interaction-descriptor interaction)))
             (schema      (getf (find action (getf descriptor :answer-schema)
                                      :key (lambda (entry) (getf entry :action))) :schema)))
        (unless (and interaction
                     (member route (client-hub-routes hub))
                     (application-interaction--route-matches-p interaction route principal)
                     (= revision (getf descriptor :revision))
                     (not (application-interaction-action interaction)))
          (error 'application-interaction-error :code ':conflict :message "The interaction revision is unavailable."))
        (let ((validate-answer (application-interaction-validate-answer interaction)))
          (unless (and (find action (getf descriptor :actions) :key (lambda (entry) (getf entry :id)))
                       (application-interaction--value-p schema value)
                       (or (not validate-answer) (funcall validate-answer action value)))
            (error 'application-interaction-error :code ':invalid-arguments :message "Invalid interaction answer.")))
        (setf (application-interaction-action interaction) action
              (application-interaction-value interaction) value)
        (application-interaction--publish-locked interaction ':interaction-settled
                                                 :status (if (eq action ':cancel) ':cancelled ':accepted))
        (condition-notify (application-interaction-condition-variable interaction))
        (list :interaction-id interaction-id :revision revision :status ':accepted)))))

(-> application-interaction--route-matches-p (application-interaction t string) boolean)
(defun application-interaction--route-matches-p (interaction route principal)
  "Return true if ROUTE is eligible for INTERACTION and matches PRINCIPAL.
For owned interactions, also require the original route and owner."
  (let ((owner (application-interaction-owner interaction)))
    (and (application-interaction-route-eligible-p
          route (getf (application-interaction-descriptor interaction) :kind)
          :protected-p (application-interaction-protected-p interaction))
         (equal principal (world-mux-route-principal route))
         (or (eq owner ':channel)
             (and (equal owner principal) (eq route (application-interaction-route interaction)))))))

(-> application-interactions-snapshot-locked (application string &key (:route t)) list)
(defun application-interactions-snapshot-locked (application principal &key route)
  "Return visible, unprotected descriptors, with unanswered dialogs above pending revisions.
The hub lock must be held."
  (let ((interactions
          (loop for interaction being the hash-values of (client-hub-interactions (application-client-hub application))
                for action = (application-interaction-action interaction)
                if (and (not (application-interaction-protected-p interaction))
                        (or (null action)
                            (application-interaction-revises-p (application-interaction-descriptor interaction) action))
                        (application-interaction--route-matches-p interaction route principal))
                  collect interaction)))
    (mapcar #'application-interaction-descriptor
            (stable-sort interactions
                         (lambda (left right)
                           (and (null (application-interaction-action left))
                                (application-interaction-action right) t))))))

(-> application-interactions-admission-changed-locked (application) null)
(defun application-interactions-admission-changed-locked (application)
  "With the hub lock held, close interactions that no admitted client can answer."
  (maphash (lambda (identifier interaction)
             (declare (ignore identifier))
             (unless (application-interaction--audience interaction)
               (let* ((owner (application-interaction-owner interaction))
                      (kind  (getf (application-interaction-descriptor interaction) :kind)))
                 (application-interaction--close-locked
                  interaction (if (eq owner ':channel) ':unavailable ':disconnected)
                  :preserve-answer-p (and (not (application-interaction-protected-p interaction))
                                          (not (member kind '(:picker :restart)))
                                          (not (null (application-interaction-action interaction))))))))
           (client-hub-interactions (application-client-hub application)))
  nil)

(-> application-interactions-cancel
    (application &key (:owner (or string keyword)) (:operation-id string) (:reason keyword) (:picker-token cons)) null)
(defun application-interactions-cancel
    (application &key owner operation-id (reason ':cancelled) picker-token)
  "Close interactions that match the supplied OWNER, OPERATION-ID and PICKER-TOKEN."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (maphash (lambda (identifier interaction)
                 (declare (ignore identifier))
                 (if (and (or (not owner) (equal owner (application-interaction-owner interaction)))
                          (or (not operation-id)
                              (equal operation-id (application-interaction-operation-id interaction)))
                          (or (not picker-token)
                              (eq picker-token (application-interaction-picker-token interaction))))
                     (application-interaction--close-locked interaction reason)))
               (client-hub-interactions hub))))
  nil)
