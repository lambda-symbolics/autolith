(in-package #:autolith)

;;;; -- Native Input Admission --

(defvar *application-client-submit-ledger* nil
  "The operation ledger for the current transport submit, if any.")

(defvar *application-client-submit-handle* nil
  "The reader-admitted handle for the current transport submit, if any.")

(-> application-client--check-fields (list list) null)
(defun application-client--check-fields (fields allowed)
  "Reject any request field outside ALLOWED."
  (unless (loop for key in fields by #'cddr always (member key allowed))
    (world-mux-reject ':invalid-arguments "The request has an unexpected field."))
  nil)

(-> application-client--submission (string keyword) list)
(defun application-client--submission (identifier source)
  "Construct the canonical submission provenance for the scoped caller."
  (list :id identifier :client *application-interaction-owner* :source source))

(-> application-client-call-with-submission-owner (application (option string) function) t)
(defun application-client-call-with-submission-owner (application identifier function)
  "Run FUNCTION with the originating route, principal and operation ID for IDENTIFIER, if known."
  (let* ((hub      (application-client-hub application))
         (metadata (when identifier
                     (with-lock-held ((client-hub-lock hub))
                       (gethash identifier (client-hub-submissions hub))))))
    (if metadata
        (let ((*application-client-route*             (sb-ext:weak-pointer-value (getf metadata :route)))
              (*application-interaction-owner*        (getf metadata :principal))
              (*application-interaction-operation-id* (getf metadata :operation-id)))
          (funcall function))
        (funcall function))))

(-> application-client-note-prompt-receipt (application (or string user-message-input) string) null)
(defun application-client-note-prompt-receipt (application input receipt)
  "Record RECEIPT in the private submission metadata for INPUT."
  (when (typep input 'user-message-input)
    (let ((hub        (application-client-hub application))
          (identifier (getf (user-message-input-submission input) :id)))
      (when identifier
        (with-lock-held ((client-hub-lock hub))
          (when-let ((metadata (gethash identifier (client-hub-submissions hub))))
            (setf (getf metadata :receipt) receipt))))))
  nil)

(-> application-client-transcript-attribution (application (option string)) list)
(defun application-client-transcript-attribution (application receipt)
  "Capture the private scope and operation ID for a durable human receipt."
  (when receipt
    (let ((hub (application-client-hub application)))
      (with-lock-held ((client-hub-lock hub))
        (loop for metadata being the hash-values of (client-hub-submissions hub)
              for scope = (getf metadata :scope)
              for operation-id = (getf metadata :operation-id)
              when (and scope operation-id (equal receipt (getf metadata :receipt)))
                return (cons scope operation-id))))))

(-> application-client--origin-lost-p (list) boolean)
(defun application-client--origin-lost-p (metadata)
  "Return true if cancellation on disconnect is enabled and the physical route in METADATA was lost unexpectedly."
  (when (getf metadata :disconnect-p)
    (when-let ((route (sb-ext:weak-pointer-value (getf metadata :route))))
      (world-mux-route-unexpected-loss-p route))))

(-> application-client--source-cancellation-p
    (application (option string) &key (:claim-p boolean)) boolean)
(defun application-client--source-cancellation-p (application identifier &key claim-p)
  "Return true if cancellation prevents Lisp execution for IDENTIFIER.

If CLAIM-P is true and cancellation does not prevent execution, claim any
pending Lisp execution for IDENTIFIER."
  (when identifier
    (let ((hub (application-client-hub application)))
      (with-lock-held ((client-hub-lock hub))
        (let ((metadata (gethash identifier (client-hub-submissions hub))))
          (when (eq (getf metadata :delivery-status) ':routing)
            (cond
              ((or (getf metadata :cancel-p) (application-client--origin-lost-p metadata))
               t)
              (t
               (when claim-p (setf (getf metadata :delivery-status) nil))
               nil))))))))

(-> application-client--prompt-cancellation-requested-p (application (or string user-message-input)) boolean)
(defun application-client--prompt-cancellation-requested-p (application input)
  "Return true if INPUT was cancelled before handoff to the controller."
  (when-let ((identifier (getf (user-message-input-submission input) :id)))
    (let ((hub (application-client-hub application)))
      (with-lock-held ((client-hub-lock hub))
        (let ((metadata (gethash identifier (client-hub-submissions hub))))
          (or (getf metadata :cancel-p)
              (and (not (getf metadata :visible-p)) (application-client--origin-lost-p metadata))))))))

(-> application-client--note-prompt-visible (application (or string user-message-input)) null)
(defun application-client--note-prompt-visible (application input)
  "Record that the controller can see INPUT even if the durable handoff is later interrupted."
  (when-let ((identifier (getf (user-message-input-submission input) :id)))
    (let ((hub (application-client-hub application)))
      (with-lock-held ((client-hub-lock hub))
        (when-let ((metadata (gethash identifier (client-hub-submissions hub))))
          (setf (getf metadata :visible-p) t)))))
  nil)

(-> application-client--settle-prompt (application (or string user-message-input) keyword) null)
(defun application-client--settle-prompt (application input outcome)
  "Settle the submission for INPUT with OUTCOME without a turn."
  (when-let ((identifier (getf (user-message-input-submission input) :id)))
    (application-client-note-prompt-admission application input :status ':admitted)
    (application-client--settle-submission application identifier outcome))
  nil)

(-> application-client-note-prompt-admission
    (application (or string user-message-input) &key (:status keyword) (:idle-p boolean)) null)
(defun application-client-note-prompt-admission (application input &key status idle-p)
  "Record durable controller handoff for INPUT, including delivery on another thread."
  (when (typep input 'user-message-input)
    (let ((hub        (application-client-hub application))
          (identifier (getf (user-message-input-submission input) :id)))
      (when identifier
        (with-lock-held ((client-hub-lock hub))
          (when-let ((metadata (gethash identifier (client-hub-submissions hub))))
            (setf (getf metadata :delivery-status)
                  (if (and idle-p (eq status ':queued)) ':admitted status)))))))
  nil)

(-> application-client--route-scope (t) (option string))
(defun application-client--route-scope (route)
  "Return the authenticated reconnect scope of ROUTE, if any."
  (when route
    (world-mux-connection-scope (world-mux-route-connection route))))

(-> application-client--submission-position (application string) (option input-queue-position))
(defun application-client--submission-position (application identifier)
  "Return the withdrawn queue position for IDENTIFIER, including during delayed delivery."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (getf (gethash identifier (client-hub-submissions hub)) :queue-position))))

(-> application-client--with-submission
    (application function &key (:source keyword) (:delivery-status (option keyword)) (:recall-id (option string))) list)
(defun application-client--with-submission (application admit &key (source ':prompt) delivery-status recall-id)
  "Register a new submission before calling ADMIT. Reserve the position of RECALL-ID until admission succeeds."
  (unless (non-empty-string-p *application-interaction-operation-id*)
    (world-mux-reject ':invalid-arguments "An operation identity is required."))
  (let* ((hub          (application-client-hub application))
         (identifier   (make-identifier))
         (operation-id *application-interaction-operation-id*)
         (origin       (when *application-client-submit-handle*
                         (world-operation-handle-submit-origin *application-client-submit-handle*)))
         (metadata     (list :route           (sb-ext:make-weak-pointer *application-client-route*)
                             :principal       *application-interaction-owner*
                             :scope           (application-client--route-scope *application-client-route*)
                             :operation-id    operation-id
                             :source          source
                             :queue-position  nil
                             :receipt         nil
                             :deletion        nil
                             :delivery-status delivery-status
                             :disconnect-p    (and origin (eq origin *application-client-route*))
                             :visible-p       nil
                             :cancel-p        nil))
         (draft        nil)
         (cancelled-p  nil)
         (accepted-p   nil))
    (with-lock-held ((client-hub-lock hub))
      (let ((lost-p (and (getf metadata :disconnect-p) (world-mux-route-unexpected-loss-p origin))))
        (when (or (client-hub-closed-p hub)
                  (and (not lost-p) (not (member *application-client-route* (client-hub-routes hub)))))
          (world-mux-reject ':busy "The channel route is not admitting work."))
        (when recall-id
          (setf draft (assoc recall-id (gethash *application-client-route* (client-hub-recalled-positions hub))
                             :test #'equal))
          (unless (rest draft)
            (world-mux-reject ':conflict "The withdrawn queue position is unavailable on this subscription."))
          (setf (getf metadata :queue-position) (shiftf (rest draft) nil)))
        (setf cancelled-p (or (and *application-client-submit-ledger* *application-client-submit-handle*
                                   (world-operation-ledger-transfer-submit-cancellation
                                    *application-client-submit-ledger* *application-client-submit-handle*))
                              lost-p)
              (gethash identifier (client-hub-submissions hub)) metadata)))
    (unwind-protect
         (let ((status (if cancelled-p
                           (progn
                             (application-client--settle-submission application identifier ':cancelled)
                             ':admitted)
                           (funcall admit identifier metadata))))
           (unless status
             (world-mux-reject ':busy "The channel could not admit the submission."))
           (setf accepted-p t)
           (list :operation-id operation-id :submission-id identifier :status status))
      (unless accepted-p
        (with-lock-held ((client-hub-lock hub))
          (when draft
            (setf (rest draft) (getf metadata :queue-position)))
          (remhash identifier (client-hub-submissions hub)))))))

(-> application-client--controller (application) application-input-controller)
(defun application-client--controller (application)
  "Return the channel input controller or reject a request to an inactive channel."
  (or (application-input-controller application)
      (world-mux-reject ':busy "The channel has no active input controller.")))

(-> application-client-submit (application list t) list)
(defun application-client-submit (application fields upload-store)
  "Admit text and uploaded attachments as channel input."
  (application-client--check-fields fields '(:text :uploads :steer-p :source :cancel-on-disconnect-p :operation-id))
  (unless (typep (getf fields :cancel-on-disconnect-p) 'boolean)
    (world-mux-reject ':invalid-arguments ":cancel-on-disconnect-p must be a boolean."))
  (let* ((text      (getf fields :text))
         (uploads   (getf fields :uploads))
         (steer-p   (getf fields :steer-p))
         (source    (getf fields :source))
         (recall-id (when (typep source '(cons (eql :queue) (cons non-empty-string null)))
                      (second source))))
    (when (and (get-properties fields '(:source)) (or steer-p (not (or (eq source ':queue) recall-id))))
      (world-mux-reject ':invalid-arguments "Only non-steering submissions accept :queue or (:queue ID) as the source."))
    (unless (and (stringp text) (proper-list-p uploads) (every #'non-empty-string-p uploads)
                 (typep steer-p 'boolean) (or (non-empty-string-p text) uploads))
      (world-mux-reject ':invalid-arguments "A submission requires text or uploaded attachments."))
    (when (and steer-p (getf fields :cancel-on-disconnect-p))
      (world-mux-reject ':invalid-arguments ":cancel-on-disconnect-p t cannot be combined with :steer-p t."))
    (when (or (input-lisp-p text) (input-async-lisp-p text))
      (when uploads
        (world-mux-reject ':invalid-arguments "Lisp input does not accept uploads."))
      (return-from application-client-submit
        (application-client--admit-source application text :provenance (if source ':queue ':prompt)
                                                           :recall-id  recall-id)))
    (let ((controller (application-client--controller application)))
      (unless (application-input-controller--prompt-storage-ready-p controller)
        (world-mux-reject ':busy "The channel is not ready to accept a prompt."))
      (application-client--with-submission
       application
       (lambda (identifier metadata)
         (application-world-terminal-resume application)
         (application-client-upload-handoff
          upload-store (world-mux-route-channel-id *application-client-route*) uploads
           :function (lambda (entries)
                       (application-world-send
                        application :input             (application-client-upload-input
                                                        (application-configuration application) text entries
                                                        :submission (application-client--submission identifier (getf metadata :source)))
                                    :prefer-steering-p (eq (getf metadata :source) ':steering)
                                    :deliver-p         nil)))
         ;; If this attempt fails, the outbox will retry the durable message.
         (handler-case (application-world-deliver application)
           (error ()
             nil))
         (with-lock-held ((client-hub-lock (application-client-hub application)))
           (getf metadata :delivery-status)))
       :recall-id       recall-id
       :source          (cond (steer-p
                               ':steering)
                              (source
                               ':queue)
                              (t
                               ':prompt))
       :delivery-status ':pending-delivery))))

(-> application-client--admit-source (application string &key (:provenance keyword) (:recall-id (option string))) list)
(defun application-client--admit-source (application source &key (provenance ':prompt) recall-id)
  "Admit explicit Lisp on the canonical local-input path."
  (let ((controller (application-client--controller application)))
    (application-client--with-submission
     application
     (lambda (identifier metadata)
       (declare (ignore metadata))
       (let* ((input  (user-message-input-create :text      source
                                                :submission (application-client--submission identifier provenance)))
              (result (application-input-controller--call-submitted-input
                       controller input
                       (lambda ()
                         (application-input-controller--route-submission controller input)))))
         (case result
           (:deferred
            ':queued)
           (otherwise
            ':admitted))))
     :recall-id       recall-id
     :source          provenance
     :delivery-status (when *application-client-submit-handle* ':routing))))

(-> application-client-evaluate (application list) list)
(defun application-client-evaluate (application fields)
  "Admit explicit Common Lisp source rather than interpreting it as a prompt."
  (application-client--check-fields fields '(:source :operation-id))
  (let ((source (getf fields :source)))
    (unless (non-empty-string-p source)
      (world-mux-reject ':invalid-arguments "Evaluation requires nonempty Lisp source."))
    (application-client--admit-source
     application (if (or (input-lisp-p source) (input-async-lisp-p source))
                     source
                     (concatenate 'string "(progn " source (string #\Newline) ")")))))

(-> application-client-invoke-work (application application-operation t &key (:queue-p boolean)) list)
(defun application-client-invoke-work (application operation decoded &key queue-p)
  "Admit a decoded operation under the same controller policy as local input."
  (let ((controller (application-client--controller application)))
    (application-client--with-submission
     application
     (lambda (identifier metadata)
       (declare (ignore metadata))
       (let* ((submission (application-client--submission identifier ':prompt))
              (input      (user-message-input-create
                           :text       (format nil "(~A)" (application-operation-name operation))
                           :submission submission))
              (work       (list ':client-operation
                                (make-instance 'application-native-work
                                               :operation operation
                                               :arguments decoded
                                               :input     (user-message-input-copy input))))
              (policy     (when queue-p
                            (application-operation-active-turn-action operation decoded))))
          (cond
            ((and (eq policy ':apply)
                  (typep decoded 'application-command-invocation)
                  (application-input-controller--schedule-native-apply controller work))
             ':queued)
            ((application-input-controller-enqueue-work controller work :idle-only-p (not (eq policy ':apply)))
             ':queued)
            ((and (eq policy ':execute)
                  (with-lock-held ((application-input-controller-lock controller))
                    (not (application-input-controller-stopping-p controller))))
             (application-client--start-submission (application-client-hub application) identifier ':client-operation)
             (application-input-controller--execute-native-work
              controller (application-input-controller--native-work work))
             ':admitted)))))))


;;;; -- Targeted Input Controls --

(-> application-client--queued-submission (application-input-controller string &key (:recall-p boolean)) list)
(defun application-client--queued-submission (controller identifier &key recall-p)
  "Find the queue entry and lane for IDENTIFIER."
  (loop for queue in (list (application-input-controller-work-items controller)
                           (application-input-controller-steering-items controller)
                           (application-input-controller-pending-apply-items controller))
        for lane in '(:queued :steering :applying)
        unless (and recall-p (eq lane ':applying))
          do (loop for index below (deque-count queue)
                   for item = (deque-ref queue index)
                   for work = (case lane
                                (:steering
                                 (application-input-controller--steering-work item))
                                (otherwise
                                 item))
                   for input = (application-input-controller--work-input work)
                   for submission = (if (eq lane ':applying)
                                        (user-message-input-submission input)
                                        (application-input-controller--work-submission work))
                   when (and (equal identifier (getf submission :id))
                             (or (not recall-p) (input-work-editable-p work)))
                     do (return-from application-client--queued-submission
                          (list :queue queue :lane lane :index index :item item :input input)))))

(-> application-client--remove-queued (application-input-controller list) null)
(defun application-client--remove-queued (controller entry)
  "Remove ENTRY and adjust the promoted queue prefix."
  (let ((index (getf entry :index)))
    (deque-remove-at (getf entry :queue) index)
    (when (and (eq (getf entry :lane) ':queued)
               (< index (application-input-controller-steering-promotion-prefix-count controller)))
      (decf (application-input-controller-steering-promotion-prefix-count controller))))
  nil)

(-> application-client--persist-queue-locked
    (application-input-controller &key (:generation (option (integer 1)))) boolean)
(defun application-client--persist-queue-locked (controller &key generation)
  "Capture and persist pending input at GENERATION, or allocate the next generation."
  (when-let ((publication (application-input-controller--capture-pending-publication-locked
                           controller (or generation (application-input-controller--next-publication-generation-locked controller))
                           t)))
    (application-input-controller--publish-pending-publication-locked
     controller publication t :controller-locked-p t)))

(-> application-client--commit-queue-removal
    (application-input-controller list) (values (integer 1) list))
(defun application-client--commit-queue-removal (controller entries)
  "Remove FIFO ENTRIES from one lane and return the committed generation and notification.
Persist the removal unless the lane is applying. Restore the queue on failure."
  (let ((prefix       (application-input-controller-steering-promotion-prefix-count controller))
        (snapshot     (application-input-controller-pending-snapshot-identifier controller))
        (captures     (application-input-controller-vault-capture-identifiers controller))
        (generation   (application-input-controller--next-publication-generation-locked controller))
        (notification nil)
        (removed      nil)
        (committed-p  nil))
    ;; The caller holds the publication and controller locks through removal and persistence.
    (unwind-protect
         (progn
           ;; Remove from the back so each index is valid again during rollback from the front.
           (dolist (entry (reverse entries))
             (application-client--remove-queued controller entry)
             (push entry removed))
           (setf notification (application-input-controller--capture-counts-locked controller))
           (unless (or (eq (getf (first entries) :lane) ':applying)
                       (application-client--persist-queue-locked controller :generation generation))
             (world-mux-reject ':busy "Pending input cannot be saved in this channel."))
           (setf committed-p t)
           (sb-thread:condition-broadcast (application-input-controller-condition-variable controller))
           (values generation notification))
      (unless committed-p
        (dolist (entry removed)
          (deque-insert (getf entry :queue) (getf entry :index) (getf entry :item)))
        (setf (application-input-controller-steering-promotion-prefix-count controller) prefix
              (application-input-controller-pending-snapshot-identifier controller)     snapshot
              (application-input-controller-vault-capture-identifiers controller)       captures)
        ;; A vault failure can follow a successful pending snapshot write.
        (application-client--persist-queue-locked controller)))))

(-> application-client--owned-submission-locked
    (client-hub string &key (:id (option string)) (:operation-id (option string))) (option string))
(defun application-client--owned-submission-locked (hub scope &key id operation-id)
  "Find an unsettled submission for SCOPE while holding the hub lock."
  (loop for identifier being the hash-keys of (client-hub-submissions hub) using (hash-value metadata)
        when (and (equal scope (getf metadata :scope))
                  (if id (equal id identifier) (equal operation-id (getf metadata :operation-id))))
          return identifier))

(-> application-client--cancel-target
    (application &key (:id (option string)) (:operation-id (option string)) (:ledger (option world-operation-ledger)))
    (values (option string) boolean))
(defun application-client--cancel-target (application &key id operation-id ledger)
  "Return the ID of the matching owned submission, or NIL if none was found.

Return true as the second value if a cancellation request for OPERATION-ID
was recorded in LEDGER before a submission ID was assigned."
  (let ((hub   (application-client-hub application))
        (scope (application-client--route-scope *application-client-route*)))
    (with-lock-held ((client-hub-lock hub))
      (let ((identifier (when scope
                          (application-client--owned-submission-locked hub scope :id id :operation-id operation-id))))
        (values identifier
                (and (not identifier) scope ledger operation-id
                     (world-operation-ledger-request-submit-cancellation
                      ledger operation-id :scope      scope
                                          :channel-id (world-mux-route-channel-id *application-client-route*))))))))

(-> application-client--request-delivery-cancellation (application string &key (:removed-p boolean)) boolean)
(defun application-client--request-delivery-cancellation (application identifier &key removed-p)
  "Record a cancellation request for IDENTIFIER if delivery is pending.

If the controller has seen the submission, record the request only if REMOVED-P
is true. Return true if the request was recorded."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (let ((metadata (gethash identifier (client-hub-submissions hub))))
        (when (and (eq (getf metadata :delivery-status) ':pending-delivery)
                   (or removed-p (not (getf metadata :visible-p))))
          (setf (getf metadata :cancel-p) t))))))

(-> application-client--delivery-pending-p (application string) boolean)
(defun application-client--delivery-pending-p (application identifier)
  "Return true before IDENTIFIER is durably admitted to the input controller."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (eq (getf (gethash identifier (client-hub-submissions hub)) :delivery-status) ':pending-delivery))))

(-> application-client--request-source-cancellation (application string) boolean)
(defun application-client--request-source-cancellation (application identifier)
  "Request cancellation while Lisp submission IDENTIFIER is still being routed.
Return true if the request was recorded."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (let ((metadata (gethash identifier (client-hub-submissions hub))))
        (when (eq (getf metadata :delivery-status) ':routing)
          (setf (getf metadata :cancel-p) t))))))

(-> application-client--start-submission (client-hub string keyword) null)
(defun application-client--start-submission (hub identifier kind)
  "Publish start with correlation visible only to the submitting operation scope."
  (with-lock-held ((client-hub-lock hub))
    (when-let ((metadata (gethash identifier (client-hub-submissions hub))))
      (client-hub--publish-locked hub ':work-started
                                  (list :submission-id identifier :kind kind :source (getf metadata :source))
                                  :operation-id (getf metadata :operation-id)
                                  :audience     (list :scope (getf metadata :scope)))))
  nil)

(-> application-client--settlement-data (client-hub list &key (:operation-id (option string)) (:audience list)) list)
(defun application-client--settlement-data (hub data &key operation-id audience)
  "Return completion DATA after checking the replay row and authorized event envelopes.
Replace an unencodable result with a public delivery error. Preserve the operation outcome."
  (let ((cursor (1+ (client-hub-cursor hub))))
    (handler-case
        (progn
          (world-frame-size (list :topic ':work-finished :cursor cursor :data data :operation-id operation-id))
          (dolist (route (client-hub-routes hub))
            (when (client-hub--route-receives-p route ':work-finished audience)
              (world-frame-size
               (world-mux--route-event route ':work-finished :cursor cursor :data data :operation-id operation-id))))
          data)
      (world-frame-error ()
        (setf (getf data :result) '(:error (:message "The operation result cannot be sent.")))
        data))))

(-> application-client--settle-submission
    (application string keyword &key (:kind keyword) (:idle-p boolean) (:result t)) null)
(defun application-client--settle-submission (application identifier outcome
                                               &key (kind ':submission) idle-p (result nil result-p))
  "Settle IDENTIFIER once and send the outcome to the submitting client scope.
Include RESULT if supplied and encodable, or a public result delivery error."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (when-let ((metadata (gethash identifier (client-hub-submissions hub))))
        (let* ((operation-id (getf metadata :operation-id))
               (audience     (list :scope (getf metadata :scope)))
               (data         (append (list :submission-id identifier :kind kind :outcome outcome :idle-p idle-p
                                           :source (getf metadata :source))
                                     (when result-p (list :result result)))))
          (when result-p
            (setf data (application-client--settlement-data hub data :operation-id operation-id :audience audience)))
          (remhash identifier (client-hub-submissions hub))
          (client-hub--publish-locked hub ':work-finished data :operation-id operation-id :audience audience)))))
  nil)

(-> application-client-publish-steering-settlement (application (option string)) null)
(defun application-client-publish-steering-settlement (application identifier)
  "Settle the steering submission after persisting the corresponding message."
  (when identifier
    (application-client--settle-submission application identifier ':done :kind ':steering))
  nil)

(-> application-client-cancel (application list &key (:ledger (option world-operation-ledger))) list)
(defun application-client-cancel (application fields &key ledger)
  "Cancel only the identified queued or active work of the authenticated caller."
  (application-client--check-fields fields '(:submission-id :target-operation-id :operation-id))
  (let* ((requested  (getf fields :submission-id))
         (target     (getf fields :target-operation-id))
         (controller (application-client--controller application)))
    (unless (or (and (non-empty-string-p requested) (null target))
                (and (null requested) (non-empty-string-p target)))
      (world-mux-reject ':invalid-arguments "Supply either a submission ID or a target operation ID."))
    (multiple-value-bind (identifier early-p)
        (application-client--cancel-target application :id requested :operation-id target :ledger ledger)
      (when early-p
        (return-from application-client-cancel (list :status ':cancelling)))
      (unless identifier
        (world-mux-reject ':not-found "No pending work matches the requested submission."))
      (list :submission-id identifier :status
            (or (application-client--cancel-submission application controller identifier)
                (world-mux-reject ':conflict "The submission is no longer cancellable."))))))

(-> application-client--cancel-submission (application application-input-controller string) (option keyword))
(defun application-client--cancel-submission (application controller identifier)
  "Cancel exact IDENTIFIER after ownership was checked. Return NIL after the cancellation cut."
  (let ((removed-p    nil)
        (delivery-p   nil)
        (source-p     nil)
        (active       nil)
        (native       nil)
        (generation   nil)
        (notification nil))
    ;; Hold both locks through queue removal and cancellation of pending delivery.
    (with-lock-held ((application-input-controller-publication-lock controller))
      (with-lock-held ((application-input-controller-lock controller))
        (let ((work (application-input-controller-running-message-work controller)))
          (when (equal identifier (getf (application-input-controller--work-submission work) :id))
            (setf active work)))
        (unless active
          (when-let ((entry (application-client--queued-submission controller identifier)))
            (multiple-value-setq (generation notification)
              (application-client--commit-queue-removal controller (list entry)))
            (setf removed-p t
                  native (application-input-controller--native-work (getf entry :item))))
          (setf delivery-p (application-client--request-delivery-cancellation
                            application identifier :removed-p removed-p)))
        (unless (or removed-p delivery-p)
          (setf source-p (application-client--request-source-cancellation application identifier)))))
    (when removed-p
      (unless delivery-p
        (if native
            (application-input-controller--settle-native-work controller native :outcome ':cancelled)
            (application-client--settle-submission application identifier ':cancelled)))
      (handler-case (application-input-controller--publish-counts
                     controller :generation generation :notification notification)
        (error ()
          nil)))
    (cond
      (delivery-p
       ;; A failed acknowledgement may have left no delivery thread to observe the intent.
       (handler-case (application-world-deliver application)
         (error ()
           nil))
       ':cancelling)
      (removed-p
       ':cancelled)
      ((and active
            (application-client-call-with-submission-owner
             application identifier
             (lambda ()
               (when *application-interaction-operation-id*
                 (application-input-controller--request-active-turn-cancellation
                  controller :expected-work           active
                             :evaluation-operation-id *application-interaction-operation-id*)))))
       ':cancelling)
      (source-p
       ':cancelling)
      (t
       nil))))

(-> application-client-cancel-route-submissions (application t) null)
(defun application-client-cancel-route-submissions (application route)
  "Cancel unsettled opt-in work from this exact physical route on unexpected loss."
  (when-let ((controller (and (world-mux-route-unexpected-loss-p route)
                             (application-input-controller application))))
    (let* ((hub         (application-client-hub application))
           (identifiers (with-lock-held ((client-hub-lock hub))
                          (loop for identifier being the hash-keys of (client-hub-submissions hub)
                                using (hash-value metadata)
                                when (and (getf metadata :disconnect-p)
                                          (eq route (sb-ext:weak-pointer-value (getf metadata :route))))
                                  collect identifier))))
      (dolist (identifier identifiers)
        (handler-case (application-client--cancel-submission application controller identifier)
          (world-mux-request-error ()
            nil)
          (error (cause)
            (warn 'world-session-warning
                  :pathname (configuration-world-path (application-configuration application))
                  :cause    cause))))))
  nil)

(-> application-client--remember-position (client-hub string input-queue-position) null)
(defun application-client--remember-position (hub identifier position)
  "Keep positions for the composer and the draft withdrawn during a cycle on this route."
  (with-lock-held ((client-hub-lock hub))
    (let* ((positions (client-hub-recalled-positions hub))
           (previous  (first (gethash *application-client-route* positions))))
      (setf (gethash *application-client-route* positions)
            (cons (cons identifier position) (when previous (list previous))))))
  nil)

(-> application-client--steering-entries-locked (application-input-controller client-hub string) list)
(defun application-client--steering-entries-locked (controller hub scope)
  "Return editable steering entries for SCOPE in FIFO order. Hold the controller and hub locks."
  (let ((queue (application-input-controller-steering-items controller)))
    (loop for index below (deque-count queue)
          for item = (deque-ref queue index)
          for work = (application-input-controller--steering-work item)
          for id = (getf (application-input-controller--work-submission work) :id)
          when (and id (input-work-editable-p work)
                    (equal scope (getf (gethash id (client-hub-submissions hub)) :scope)))
            collect (list :queue queue :lane ':steering :index index :item item :input (second work) :submission-id id))))

(-> application-client--recall-entries-locked (application-input-controller list &key (:steering-p boolean)) list)
(defun application-client--recall-entries-locked (controller identifiers &key steering-p)
  "Resolve one pending input or the complete steering list under the controller lock."
  (let ((hub   (application-client-hub (application-input-controller-application controller)))
        (scope (unless (world-mux-route-watches-p *application-client-route*)
                 (application-client--route-scope *application-client-route*))))
    (with-lock-held ((client-hub-lock hub))
      (dolist (id identifiers)
        (let ((metadata (gethash id (client-hub-submissions hub))))
          (unless (and scope (equal scope (getf metadata :scope)))
            (world-mux-reject ':not-found "No pending work matches the requested input."))
          (when (eq (getf metadata :delivery-status) ':pending-delivery)
            (world-mux-reject ':busy "The outbox has not delivered this input yet."))))
      (if steering-p
          (let ((entries (application-client--steering-entries-locked controller hub scope)))
            (unless (equal identifiers (mapcar (lambda (entry) (getf entry :submission-id)) entries))
              (world-mux-reject ':conflict "The pending steering messages have changed."))
            entries)
          (list (or (application-client--queued-submission controller (first identifiers) :recall-p t)
                    (world-mux-reject ':conflict "The submission is no longer recallable.")))))))

(-> application-client-cancel-input (application list t &key (:request-id (option (integer 1 #xffffffffffffffff)))) list)
(defun application-client-cancel-input (application fields upload-store &key request-id)
  "Cancel one pending input or withdraw all waiting steers as a single draft.
Use the largest request ID if REQUEST-ID is absent."
  (application-client--check-fields fields '(:submission-id :operation-id :return-draft-p))
  (let* ((target      (getf fields :submission-id))
         (steering-p  (consp target))
         (identifiers (if steering-p target (list target)))
         (draft-p     (getf fields :return-draft-p))
         (controller  (application-client--controller application))
         (channel-id  (world-mux-route-channel-id *application-client-route*)))
    (unless (and (typep draft-p 'boolean) (or (not steering-p) draft-p)
                 (proper-list-p identifiers) (every #'non-empty-string-p identifiers))
      (world-mux-reject ':invalid-arguments "Supply one submission ID or a list of steering IDs for draft recall."))
    (let* ((entries      (with-lock-held ((application-input-controller-lock controller))
                           (application-client--recall-entries-locked controller identifiers :steering-p steering-p)))
           (uploads      nil)
           (reply        (list :submission-id target :status ':cancelled))
           (removed-p    nil)
           (generation   nil)
           (notification nil))
      (unwind-protect
           (progn
             (when draft-p
               (when (eq (getf (first entries) :lane) ':queued)
                 (setf (getf reply :source) (list ':queue target)))
               (let* ((inputs (mapcar (lambda (entry) (getf entry :input)) entries))
                      (paths  (loop for input in inputs append (user-message-input-image-pathnames input))))
                 (setf uploads (application-client-upload-reinstate-pathnames
                                upload-store channel-id paths :configuration (application-configuration application))
                       (getf reply :text)    (format nil "~{~A~^~%~%~}" (mapcar #'user-message-input-text inputs))
                       (getf reply :uploads) uploads)))
             (handler-case
                 (world-frame-size (list :reply :id (or request-id #xffffffffffffffff) :result reply))
               (world-frame-error ()
                 (world-mux-reject ':frame-limit "The withdrawn draft exceeds the frame limits.")))
             ;; The model takes waiting steers under the same controller lock.
             (with-lock-held ((application-input-controller-publication-lock controller))
               (with-lock-held ((application-input-controller-lock controller))
                 (let ((current (application-client--recall-entries-locked controller identifiers :steering-p steering-p)))
                   (unless (every (lambda (now then) (eq (getf now :item) (getf then :item))) current entries)
                     (world-mux-reject ':conflict "The input moved while it was being recalled."))
                   (let ((position (when (getf reply :source)
                                     (application-input-controller--recall-position-locked
                                      controller (getf (first current) :index)))))
                     (multiple-value-setq (generation notification)
                       (application-client--commit-queue-removal controller current))
                     (setf removed-p t)
                     (when position
                       (application-client--remember-position (application-client-hub application) target position))))))
             (dolist (id identifiers)
               (application-client--settle-submission application id ':cancelled))
             (handler-case (application-input-controller--publish-counts
                            controller :generation generation :notification notification)
               (error ()
                 nil))
             reply)
        (unless removed-p
          (application-client-upload-drop upload-store channel-id uploads))))))
