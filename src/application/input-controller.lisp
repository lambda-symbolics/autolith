(in-package #:autolith)

;;;; -- Responsive Terminal Input --

(defparameter *application-interrupted-queue-notice-seconds* 8
  "Seconds to show a turn cancellation or queued-work pause notice.")

(defparameter *application-turn-cancellation-deliverable-p* nil
  "Whether to deliver turn cancellation. :OWNED-WORK also permits exact cancellation.")

(defvar *application-input-picker-controller* nil
  "Controller whose submission picker is running on this thread.")

(defparameter *application-input-picker-interrupted-p* nil
  "Whether the current picker closed without an explicit answer.")

(defvar *application-input-picker-owners* (make-hash-table :synchronized t)
  "Controller to (picker token . priority reader count), guarded by its lock.")

(defvar *application-input-applying-items* (make-hash-table :synchronized t)
  "Controller to (configuration snapshot . remaining applies), guarded by its lock.")

(defclass application-input-controller ()
  ((application
    :initarg       :application
    :reader        application-input-controller-application
    :type          application
    :documentation "The application receiving terminal events and submitted work.")
   (lock
    :initform      (make-lock "Autolith input controller")
    :reader        application-input-controller-lock
    :type          t
    :documentation "The lock protecting work, reader, and exit state.")
   (publication-lock
    :initform      (make-lock "Autolith input publication")
    :reader        application-input-controller-publication-lock
    :type          t
    :documentation "The lock serializing terminal and durable pending publication.")
   (publication-generation
    :initform      0
    :accessor      application-input-controller-publication-generation
    :type          (integer 0)
    :documentation "The latest detached external-publication generation.")
   (published-ui-generation
    :initform      0
    :accessor      application-input-controller-published-ui-generation
    :type          (integer 0)
    :documentation "The newest generation admitted to terminal publication.")
   (published-pending-generation
    :initform      0
    :accessor      application-input-controller-published-pending-generation
    :type          (integer 0)
    :documentation "The newest generation admitted to durable publication.")
   (durable-pending-generation
    :initform      0
    :accessor      application-input-controller-durable-pending-generation
    :type          (integer 0)
    :documentation "The newest successfully completed durable pending publication.")
   (condition-variable
    :initform      (make-condition-variable :name "Autolith input controller")
    :reader        application-input-controller-condition-variable
    :type          t
    :documentation "The main and reader thread wakeup condition.")
   (idle-wakeup-armed-p
    :initform      nil
    :accessor      application-input-controller-idle-wakeup-armed-p
    :type          boolean
    :documentation "Whether the owner has worked since its last idle wakeup.")
   (work-items
    :initform      (make-deque)
    :reader        application-input-controller-work-items
    :type          deque
    :documentation "FIFO message and command work submitted by the reader.")
   (initial-work-items
    :initarg       :initial-work-items
    :initform      (make-deque)
    :reader        application-input-controller-initial-work-items
    :type          deque
    :documentation "Ordered startup work excluded from durable pending input.")
   (project-adaptation-offer-p
    :initarg       :project-adaptation-offer-p
    :initform      nil
    :accessor      application-input-controller-project-adaptation-offer-p
    :type          boolean
    :documentation "Whether one attached-client project adaptation offer remains deferred until a completed turn reaches genuine idle.")
   (steering-items
    :initform      (make-deque)
    :reader        application-input-controller-steering-items
    :type          deque
    :documentation "FIFO user messages waiting for the active turn's next tool boundary.")
   (steering-in-flight-items
    :initform (make-deque)
    :reader   application-input-controller-steering-in-flight-items
    :type     deque
    :documentation
    "Identified steering messages drained but not yet durably acknowledged.")
   (pending-apply-items
    :initform (make-deque)
    :reader   application-input-controller-pending-apply-items
    :type     deque
    :documentation
    "FIFO command inputs applying at the active turn's next safe boundary.")
   (follow-up-edit-index
    :initform nil
    :accessor application-input-controller-follow-up-edit-index
    :type     (option (integer 0))
    :documentation
    "The recalled draft's position in the virtual queue that still includes it.")
   (follow-up-edit-work
    :initform      nil
    :accessor      application-input-controller-follow-up-edit-work
    :type          (option list)
    :documentation "The queued work item currently recalled into the draft.")
   (primary-steering-p
    :initform nil
    :accessor application-input-controller-primary-steering-p
    :type     boolean
    :documentation
    "Whether the active work consumes prose steering despite its kind.")
   (primary-steering-opened-p
    :initform      nil
    :accessor      application-input-controller-primary-steering-opened-p
    :type          boolean
    :documentation "Whether the current work has admitted primary steering.")
   (active-p
    :initform      nil
    :accessor      application-input-controller-active-p
    :type          boolean
    :documentation "Whether the main thread is processing one work item.")
   (turn-observation
    :initform      nil
    :accessor      application-input-controller--turn-observation
    :type          (option cons)
    :documentation "The immutable pair of the active turn state and token, or NIL if idle.")
   (active-work-kind
    :initform nil
    :accessor application-input-controller-active-work-kind
    :type     (option keyword)
    :documentation
    "The kind of work currently executing, independent of durable message state.")
   (running-message-work
    :initform      nil
    :accessor      application-input-controller-running-message-work
    :type          (option list)
    :documentation "The running message work, even if the receipt for the submission was acknowledged.")
   (active-work
    :initform      nil
    :accessor      application-input-controller-active-work
    :type          (option list)
    :documentation "The active message work for which no receipt has been acknowledged.")
   (active-work-identifier
    :initform      nil
    :accessor      application-input-controller-active-work-identifier
    :type          (option string)
    :documentation "The durable identifier of ACTIVE-WORK, when present.")
   (active-promoted-steering-p
    :initform      nil
    :accessor      application-input-controller-active-promoted-steering-p
    :type          boolean
    :documentation "Whether the active queued message came from the steering prefix.")
   (active-work-interactive-p
    :initform      nil
    :accessor      application-input-controller-active-work-interactive-p
    :type          boolean
    :documentation "Whether ACTIVE-WORK came from the interactive prompt queue.")
   (prompt-marker-work-p
    :initform      nil
    :accessor      application-input-controller-prompt-marker-work-p
    :type          boolean
    :documentation "Whether current work emitted an OSC 133 execution-start marker.")
   (prompt-marker-status
    :initform      0
    :accessor      application-input-controller-prompt-marker-status
    :type          (integer 0)
    :documentation "The completion status for current marked prompt work.")
   (completed-turn-p
    :initform      nil
    :accessor      application-input-controller-completed-turn-p
    :type          boolean
    :documentation "Whether current work completed an ordinary model turn.")
   (prompt-marker-reopen-p
    :initform      nil
    :accessor      application-input-controller-prompt-marker-reopen-p
    :type          boolean
    :documentation "Whether current work may open the next semantic prompt block.")
   (pending-snapshot-identifier
    :initform      nil
    :accessor      application-input-controller-pending-snapshot-identifier
    :type          (option string)
    :documentation "The stable identifier of the current nonempty pending snapshot.")
   (vault-capture-identifiers
    :initform nil
    :accessor application-input-controller-vault-capture-identifiers
    :type     list
    :documentation
    "Vault captures transactionally represented by the current pending snapshot.")
   (vault-restore-state
    :initform      nil
    :accessor      application-input-controller-vault-restore-state
    :type          list
    :documentation "Recovered input staged for durable publication before queue admission.")
   (steering-promotion-prefix-count
    :initform 0
    :accessor application-input-controller-steering-promotion-prefix-count
    :type     (integer 0)
    :documentation
    "Queued work that must remain ahead of steering submitted during active work.")
   (pending-persistence-enabled-p
    :initarg  :pending-persistence-enabled-p
    :initform t
    :accessor application-input-controller-pending-persistence-enabled-p
    :type     boolean
    :documentation
    "Whether this controller may replace its conversation's pending snapshot.")
   (live-vault-sync-p
    :initform nil
    :accessor application-input-controller-live-vault-sync-p
    :type     boolean
    :documentation
    "Whether this session accepted new input that should create a live vault capture.")
   (queued-work-paused-p
    :initform nil
    :accessor application-input-controller-queued-work-paused-p
    :type     boolean
    :documentation
    "Whether an explicit interruption is holding queued work for user review.")
   (turn-cancellation-p
    :initform      nil
    :accessor      application-input-controller-turn-cancellation-p
    :type          boolean
    :documentation "Whether one active turn is cancelling but not yet finished.")
   (exact-turn-cancellation-p
    :initform      nil
    :accessor      application-input-controller-exact-turn-cancellation-p
    :type          boolean
    :documentation "Whether cancellation was requested for the exact native submission.")
   (turn-cancellation-delivery
    :initform      nil
    :accessor      application-input-controller--turn-cancellation-delivery
    :type          (option cons)
    :documentation "The pending delivery for one cancellation request, or NIL after delivery.")
   (stopping-p
    :initform      nil
    :accessor      application-input-controller-stopping-p
    :type          boolean
    :documentation "Whether no more terminal input or work may be accepted.")
   (exit-reason
    :initform      nil
    :accessor      application-input-controller-exit-reason
    :type          (option keyword)
    :documentation "The user-facing reason input processing stopped.")
   (input-pump
    :reader        application-input-controller-input-pump
    :type          input-pump
    :documentation "The restartable terminal reader thread and its pauses.")
   (main-thread
    :initarg       :main-thread
    :reader        application-input-controller-main-thread
    :type          t
    :documentation "The model and command thread interrupted for immediate exit.")
   (failure
    :initform      nil
    :accessor      application-input-controller-failure
    :type          (option serious-condition)
    :documentation "A fatal terminal-reader condition awaiting main-thread handling.")
   (failure-backtrace
    :initform      nil
    :accessor      application-input-controller-failure-backtrace
    :type          list
    :documentation "The bounded reader backtrace frames captured with FAILURE."))
  (:documentation
   "Ephemeral terminal input and FIFO submission state for one application run."))

(defmethod initialize-instance :after
    ((controller application-input-controller) &key)
  "Give CONTROLLER its stopped terminal input pump."
  (setf (slot-value controller 'input-pump)
        (make-input-pump
         :name                 "Autolith terminal input"
         :ready-function       (lambda ()
                                 (application-input-controller--input-ready-p controller))
         :step-function        (lambda ()
                                 (application-input-controller--reader-step controller))
         :startable-p-function (lambda ()
                                 (and (not (application-hosted-p
                                            (application-input-controller-application controller)))
                                      (not (application-input-controller-exit-requested-p controller))))
         :failure-function     (lambda (condition backtrace)
                                 (application-input-controller--record-failure
                                  controller condition backtrace))
         :backtrace-function   #'application-safe-backtrace)))

(defmethod application-input-controller-wake
    ((controller application-input-controller))
  "Wake CONTROLLER's terminal reader for pending presentation work."
  (with-lock-held ((application-input-controller-lock controller))
    (sb-thread:condition-broadcast
     (application-input-controller-condition-variable controller)))
  (input-pump-wake (application-input-controller-input-pump controller))
  nil)

(-> channel-open-command (string) string)
(defun channel-open-command (identifier)
  "Return the shell command that opens the channel named by IDENTIFIER."
  (format nil "autolith open ~A"
          (uiop:escape-shell-token (conversation-identifier-display identifier))))

(-> channel-open-instruction (string) list)
(defun channel-open-instruction (identifier)
  "Return styled advice for opening the channel named by IDENTIFIER."
  (list (terminal-span ':dim "· to open this channel again, run:")
        (terminal-span ':plain (string #\Newline))
        (terminal-span ':code (format nil "  ~A" (channel-open-command identifier)))))

(-> application-input-controller--queues
    (application-input-controller)
    list)
(defun application-input-controller--queues (controller)
  "Return CONTROLLER's mutable input deques in scheduler order."
  (list (application-input-controller-initial-work-items controller)
        (application-input-controller-work-items controller)
        (application-input-controller-steering-items controller)
        (application-input-controller-steering-in-flight-items controller)
        (application-input-controller-pending-apply-items controller)))

(-> application-input-controller--clear-queues-locked (application-input-controller) list)
(defun application-input-controller--clear-queues-locked (controller)
  "Clear CONTROLLER's queues and return removed client jobs.

The caller holds the controller lock and cancels returned jobs outside it."
  (let ((jobs (loop for item in (deque->list (application-input-controller-work-items controller))
                    when (eq (first item) ':client-work)
                      collect (second item))))
    (mapc #'deque-clear (application-input-controller--queues controller))
    jobs))

(-> application-input-controller--prepare-shutdown
    (application-input-controller keyword &key (:interrupt-p boolean))
    (values boolean boolean (option cons)))
(defun application-input-controller--prepare-shutdown (controller reason &key interrupt-p)
  "Prepare CONTROLLER for shutdown. Return whether a turn is active, whether
shutdown was prepared, and any pending delivery for turn cancellation.
With INTERRUPT-P, schedule that delivery even if shutdown preparation fails."
  (let ((active-p            nil)
        (prepared-p          nil)
        (delivery            nil)
        (pending-publication nil)
        (cancelled           nil)
        (discarded           nil))
    (unwind-protect
         (progn
           (with-lock-held ((application-input-controller-lock controller))
             (setf active-p (application-input-controller-active-p controller))
             (unless (application-input-controller-stopping-p controller)
               (setf prepared-p t)
               (unless (application-input-controller-exit-reason controller)
                 (setf (application-input-controller-exit-reason controller) reason))
               (when active-p
                 (setf delivery (application-input-controller--mark-turn-cancellation-locked controller)))
               ;; Capture every accepted input before clearing process-local queues so
               ;; an ordinary restart can restore it for this conversation.
               (setf pending-publication
                     (application-input-controller--capture-pending-publication-locked
                      controller
                      (application-input-controller--next-publication-generation-locked
                       controller)
                      t))
               (setf discarded (deque->list (application-input-controller-pending-apply-items controller))
                     cancelled (application-input-controller--clear-queues-locked controller))
               (setf (application-input-controller-stopping-p controller) t
                     (application-deferred-goal-continuation
                      (application-input-controller-application controller)) nil
                     (application-input-controller-active-work controller) nil
                     (application-input-controller-active-work-identifier controller) nil
                     (application-input-controller-pending-snapshot-identifier controller) nil
                     (application-input-controller-vault-capture-identifiers controller) nil
                     (application-input-controller-steering-promotion-prefix-count controller) 0
                     (application-input-controller-follow-up-edit-index controller) nil
                     (application-input-controller-follow-up-edit-work controller) nil)
               (sb-thread:condition-broadcast
                (application-input-controller-condition-variable controller))))
           (when prepared-p
             (application-interactions-cancel (application-input-controller-application controller) :reason ':stopped))
           (dolist (work cancelled)
             (job-cancel work :reason ':shutdown))
           (when pending-publication
             (application-input-controller--publish-pending-publication
              controller pending-publication nil))
           (application-input-controller--discard-pending-interactions controller discarded))
      (when (and interrupt-p delivery)
        (application-input-controller--interrupt-main-for-turn-cancellation controller delivery)))
    (when delivery
      (application-input-controller--publish-turn-state controller))
    (values active-p prepared-p delivery)))

(-> application-input-controller--merge-recovered-work (list (integer 0) list) (values list (integer 0)))
(defun application-input-controller--merge-recovered-work (work prefix-count recovered)
  "Return the merged work and promotion prefix count, with recovered work first in each lane."
  (let* ((restored       (getf recovered :work-items))
         (restored-count (or (getf recovered :steering-promotion-prefix-count) 0))
         (prefix-count   (min prefix-count (length work))))
    (values (append (subseq restored 0 restored-count)
                    (subseq work 0 prefix-count)
                    (nthcdr restored-count restored)
                    (nthcdr prefix-count work))
            (+ restored-count prefix-count))))

(-> application-input-controller--merge-recovered-steering (list list) list)
(defun application-input-controller--merge-recovered-steering (steering recovered)
  "Return reserved steering before queued steering, with recovered entries first in each lane."
  (flet ((reserved-p (entry) (typep entry 'agent-steering-input)))
    (append (getf recovered :steering-in-flight-items)
            (remove-if-not #'reserved-p steering)
            (getf recovered :steering-items)
            (remove-if #'reserved-p steering))))

(-> application-input-controller--virtual-work-items (application-input-controller) (values list (integer 0)))
(defun application-input-controller--virtual-work-items (controller)
  "Return queued work and its promotion prefix count, including staged and recalled work.

The caller must hold CONTROLLER's lock."
  (let ((work-items
          (deque-copy (application-input-controller-work-items controller)))
        (index
          (application-input-controller-follow-up-edit-index controller))
        (work
          (application-input-controller-follow-up-edit-work controller)))
    (when (and index work)
      (deque-insert work-items (min index (deque-count work-items)) work))
    (application-input-controller--merge-recovered-work
     (deque->list work-items)
     (application-input-controller-steering-promotion-prefix-count controller)
     (application-input-controller-vault-restore-state controller))))

(-> application-input-controller--state
    (application-input-controller &optional keyword)
    t)
(defun application-input-controller--state (controller &optional key)
  "Return detached queue projections and transactional controller metadata.

When KEY is present, return that state value. The caller must hold CONTROLLER's
lock."
  (let* ((queues
           (mapcar #'deque->list
                   (rest (application-input-controller--queues controller))))
         (state
           (list
            :active-work              (application-input-controller-active-work controller)
            :active-work-identifier
            (application-input-controller-active-work-identifier controller)
            :active-promoted-steering-p
            (application-input-controller-active-promoted-steering-p controller)
            :work-items               (first queues)
            :steering-items           (second queues)
            :steering-in-flight-items (third queues)
            :follow-up-edit-index
            (application-input-controller-follow-up-edit-index controller)
            :follow-up-edit-work
            (application-input-controller-follow-up-edit-work controller)
            :snapshot-identifier
            (application-input-controller-pending-snapshot-identifier controller)
            :vault-capture-identifiers
            (application-input-controller-vault-capture-identifiers controller)
            :steering-promotion-prefix-count
            (application-input-controller-steering-promotion-prefix-count controller))))
    (if key (getf state key) state)))

(-> application-input-controller--next-publication-generation-locked
    (application-input-controller)
    (integer 1))
(defun application-input-controller--next-publication-generation-locked (controller)
  "Return CONTROLLER's next external-publication generation.

The caller must hold CONTROLLER's lock."
  (incf (application-input-controller-publication-generation controller)))

(-> application-input-controller--capture-pending-publication-locked
    (application-input-controller (integer 1) boolean)
    (option list))
(defun application-input-controller--capture-pending-publication-locked
    (controller generation sync-vault-p)
  "Return a detached durable pending publication for CONTROLLER.

The caller must hold CONTROLLER's lock."
  (block nil
    (unless (application-input-controller-pending-persistence-enabled-p controller)
      (return nil))
    (let* ((application (application-input-controller-application controller))
           (configuration
             (and (slot-boundp application 'configuration)
                  (application-configuration application)))
           (conversation
             (and (slot-boundp application 'conversation)
                  (application-conversation application))))
      (unless (and (typep configuration 'configuration)
                   (typep conversation 'conversation))
        (return nil))
      (let* ((conversation-identifier (conversation-identifier conversation))
             (pathname
               (configuration-pending-inputs-path
                configuration (conversation-pathname conversation)))
             (old-snapshot-identifier
               (application-input-controller-pending-snapshot-identifier controller))
             (old-vault-capture-identifiers
               (application-input-controller-vault-capture-identifiers controller))
             (old-steering-promotion-prefix-count
               (application-input-controller-steering-promotion-prefix-count controller))
             (restore-state           (application-input-controller-vault-restore-state controller))
             (state                   (application-input-controller--state controller)))
        (multiple-value-bind (work prefix-count)
            (application-input-controller--virtual-work-items controller)
          (setf (getf state :work-items) work
                (getf state :steering-promotion-prefix-count) prefix-count
                (getf state :vault-capture-identifiers)
                (union old-vault-capture-identifiers (getf restore-state :vault-capture-identifiers) :test #'string=))
          (when restore-state
            (setf (getf state :steering-items)
                  (application-input-controller--merge-recovered-steering
                   (getf state :steering-items) restore-state))))
        (if (or (getf state :vault-capture-identifiers) (plusp (input-state-count state)))
            (let ((snapshot-identifier
                    (or (getf state :snapshot-identifier)
                        (setf
                         (application-input-controller-pending-snapshot-identifier
                          controller)
                         (make-identifier)))))
              (setf (getf state :snapshot-identifier) snapshot-identifier)
              (let* ((form
                       (input-state->form
                        state conversation-identifier))
                     (detached-state
                       (input-state-from-form
                        form conversation-identifier)))
                (list :generation   generation
                      :application  application
                      :pathname     pathname
                      :pending-p    t
                      :form         form
                      :state        detached-state
                      :sync-vault-p sync-vault-p
                      :create-vault-p
                      (application-input-controller-live-vault-sync-p controller))))
            (list :generation   generation
                  :application  application
                  :pathname     pathname
                  :pending-p    nil
                  :old-snapshot-identifier
                  (and old-snapshot-identifier
                       (copy-seq old-snapshot-identifier))
                  :old-vault-capture-identifiers
                  (mapcar #'copy-seq old-vault-capture-identifiers)
                  :old-steering-promotion-prefix-count
                  old-steering-promotion-prefix-count
                  :sync-vault-p sync-vault-p))))))

(-> application-input-controller--commit-empty-publication-locked
    (application-input-controller list)
    null)
(defun application-input-controller--commit-empty-publication-locked
    (controller publication)
  "Clear pending metadata after an empty PUBLICATION succeeds under both locks."
  (let* ((state (application-input-controller--state controller))
         (work  (application-input-controller--virtual-work-items controller))
         (pending-p
           (or (getf state :active-work)
               (getf state :steering-in-flight-items)
               (getf state :steering-items)
               work)))
    (when (and (null pending-p)
               (= (getf publication :generation)
                  (application-input-controller-publication-generation controller))
               (equal (getf publication :old-snapshot-identifier)
                      (application-input-controller-pending-snapshot-identifier controller))
               (equal (getf publication :old-vault-capture-identifiers)
                      (application-input-controller-vault-capture-identifiers controller))
               (= (getf publication :old-steering-promotion-prefix-count)
                  (application-input-controller-steering-promotion-prefix-count controller)))
      (setf (application-input-controller-pending-snapshot-identifier controller) nil
            (application-input-controller-vault-capture-identifiers controller) nil
            (application-input-controller-steering-promotion-prefix-count controller) 0)))
  nil)

(-> application-input-controller--publish-pending-publication-locked
    (application-input-controller list boolean &key (:controller-locked-p boolean))
    boolean)
(defun application-input-controller--publish-pending-publication-locked
    (controller publication error-p &key controller-locked-p)
  "Publish the pending input described by PUBLICATION under the publication lock.
Return true if the generation is covered by a durable publication. If ERROR-P
is true, signal errors instead of returning NIL. Set CONTROLLER-LOCKED-P to
true if the lock of CONTROLLER is also held."
  (let ((generation (getf publication :generation)))
    (when (<= generation
              (application-input-controller-published-pending-generation controller))
      (let ((durable-p
              (<= generation
                  (application-input-controller-durable-pending-generation controller))))
        (when (and error-p (not durable-p))
          (error 'configuration-error
                 :message (format nil "Pending input generation ~D has not been durably published."
                                  generation)))
        (return-from application-input-controller--publish-pending-publication-locked
          durable-p)))
    (setf (application-input-controller-published-pending-generation controller)
          generation)
    (handler-case
        (let ((application (getf publication :application))
              (pathname    (getf publication :pathname)))
          (if (getf publication :pending-p)
              (progn
                (ensure-directories-exist pathname)
                (snapshot-write pathname (getf publication :form) :mode #o600)
                (when (getf publication :sync-vault-p)
                  (application-recovery-input-vault--sync-pending-locked
                   application
                   (getf publication :state)
                   :create-p (getf publication :create-vault-p))))
              (progn
                (when (probe-file pathname)
                  (delete-file pathname))
                (when (and (getf publication :sync-vault-p)
                           (non-empty-string-p
                            (getf publication :old-snapshot-identifier)))
                  (application-recovery-input-vault--replace-capture-locked
                   application
                   (getf publication :old-snapshot-identifier)
                   nil))
                (if controller-locked-p
                    (application-input-controller--commit-empty-publication-locked controller publication)
                    (with-lock-held ((application-input-controller-lock controller))
                      (application-input-controller--commit-empty-publication-locked controller publication)))))
          (setf (application-input-controller-durable-pending-generation controller)
                generation)
          t)
      (error (condition)
        (when error-p
          (error condition))
        nil))))

(-> application-input-controller--publish-pending-publication
    (application-input-controller list boolean)
    boolean)
(defun application-input-controller--publish-pending-publication
    (controller publication error-p)
  "Serialize and publish detached pending PUBLICATION for CONTROLLER."
  (with-lock-held ((application-input-controller-publication-lock controller))
    (application-input-controller--publish-pending-publication-locked
     controller publication error-p)))

(-> application-input-controller--persist-pending
    (application-input-controller &key (:error-p boolean) (:sync-vault-p boolean))
    boolean)
(defun application-input-controller--persist-pending
    (controller &key (error-p nil) (sync-vault-p t))
  "Atomically publish CONTROLLER's accepted but unprocessed input."
  (handler-case
      (let ((publication
              (with-lock-held ((application-input-controller-lock controller))
                (application-input-controller--capture-pending-publication-locked
                 controller
                 (application-input-controller--next-publication-generation-locked
                  controller)
                 sync-vault-p))))
        (and publication
             (application-input-controller--publish-pending-publication
              controller publication error-p)))
    (error (condition)
      (when error-p
        (error condition))
      nil)))

(-> application-input-controller--load-pending
    (application-input-controller)
    null)
(defun application-input-controller--load-pending (controller)
  "Restore accepted pending input for CONTROLLER's conversation."
  (let* ((application (application-input-controller-application controller))
         (configuration
           (and (slot-boundp application 'configuration)
                (application-configuration application)))
         (conversation
           (and (slot-boundp application 'conversation)
                (application-conversation application))))
    (when (and (typep configuration 'configuration)
               (typep conversation 'conversation))
      (let* ((pathname
               (configuration-pending-inputs-path
                configuration (conversation-pathname conversation)))
             (legacy-pathname
               (configuration-legacy-pending-inputs-path configuration))
             (source-pathname
               (cond
                 ((probe-file pathname)
                  pathname)
                 ((probe-file legacy-pathname)
                  legacy-pathname)
                 (t
                  nil))))
        (when source-pathname
          (handler-case
              (multiple-value-bind (form complete-p)
                  (snapshot-read source-pathname)
                (let* ((state
                         (and complete-p
                              (input-state-from-form
                               form (conversation-identifier conversation))))
                       (filtered-state
                         (and state
                              (input-state-filter-persisted
                               state conversation))))
                  (when filtered-state
                    (let* ((steering
                             (application-input-controller-steering-items
                              controller))
                           (work
                             (application-input-controller-work-items controller))
                           (capture-identifiers
                             (application-recovery-input-vault--retained-identifiers
                              application (getf filtered-state :vault-capture-identifiers)))
                           (pending-publication nil))
                      (with-lock-held
                          ((application-input-controller-lock controller))
                        (setf
                         (application-input-controller-pending-snapshot-identifier
                          controller)
                         (getf filtered-state :snapshot-identifier)
                         (application-input-controller-vault-capture-identifiers
                          controller)
                         capture-identifiers
                         (application-input-controller-active-work controller) nil
                         (application-input-controller-active-work-identifier controller) nil)
                        (multiple-value-bind (promoted ordinary)
                            (input-state-queued-work filtered-state)
                          (setf (application-input-controller-steering-promotion-prefix-count controller)
                                (length promoted))
                          (deque-prepend work (append promoted ordinary)))
                        (deque-prepend steering
                                       (application-input-controller--merge-recovered-steering nil filtered-state))
                        (setf pending-publication
                              (application-input-controller--capture-pending-publication-locked
                               controller
                               (application-input-controller--next-publication-generation-locked
                                controller)
                               nil)))
                      (when pending-publication
                        (application-input-controller--publish-pending-publication
                         controller pending-publication nil))
                      (when (equal source-pathname legacy-pathname)
                        (when (probe-file pathname)
                          (delete-file legacy-pathname)))))))
            (error ()
              nil)))))
   nil))

(-> application-input-controller--pending-input-counts-locked (application-input-controller) list)
(defun application-input-controller--pending-input-counts-locked (controller)
  "Return the queue counts with the lock of CONTROLLER held."
  (list :queued   (deque-count (application-input-controller-work-items controller))
        :steering (deque-count (application-input-controller-steering-items controller))
        :applying (deque-count (application-input-controller-pending-apply-items controller))))

(-> application-input-controller--publish-counts
    (application-input-controller)
    null)
(defun application-input-controller--publish-counts (controller)
  "Publish detached pending input previews and durable state in generation order."
  (let ((generation          nil)
        (counts              nil)
        (counts-ready-p      nil)
        (ui                  nil)
        (steering-inputs     nil)
        (queued-inputs       nil)
        (pending-publication nil))
    (with-lock-held ((application-input-controller-lock controller))
      (setf generation
            (application-input-controller--next-publication-generation-locked
             controller)
            counts
            (application-client--pending-locked controller)
            ui
            (application-ui
             (application-input-controller-application controller))
            steering-inputs
            (mapcar (lambda (input)
                        (copy-seq (user-message-input-text (input-steering-content input))))
                    (deque->list
                     (application-input-controller-steering-items controller)))
            queued-inputs
            (loop for work in
                  (deque->list
                   (application-input-controller-work-items controller))
                  for input = (second work)
                  when (typep input '(or string user-message-input))
                    collect (copy-seq (user-message-input-text input)))
            pending-publication
            (unless (application-input-controller-stopping-p controller)
              (application-input-controller--capture-pending-publication-locked
               controller generation t))))
    (with-lock-held ((application-input-controller-publication-lock controller))
      (let ((durable-p (or (not pending-publication)
                           (application-input-controller--publish-pending-publication-locked
                            controller pending-publication nil))))
        (when (> generation (application-input-controller-published-ui-generation controller))
          (setf (application-input-controller-published-ui-generation controller) generation
                counts-ready-p durable-p)
          (when ui
            (terminal-ui-set-pending-inputs ui steering-inputs queued-inputs)))))
    (when counts-ready-p
      (application-client-note-pending-input controller generation counts)))
  (client-hub-note-change (application-client-hub (application-input-controller-application controller)))
  nil)

(-> application-input-controller-turn-observation
    ((option application-input-controller)) (values keyword (option string)))
(defun application-input-controller-turn-observation (controller)
  "Read the turn state and token of CONTROLLER together without taking a lock.
Return :IDLE and NIL if there is no observed turn, including during job completion maintenance."
  (let ((observation (and controller (application-input-controller--turn-observation controller))))
    (values (if observation (first observation) ':idle) (rest observation))))

(-> application-input-controller--observe-activation-locked (application-input-controller) null)
(defun application-input-controller--observe-activation-locked (controller)
  "Record a new activation while the caller holds the lock of CONTROLLER."
  (setf (application-input-controller--turn-observation controller)
        (cons ':running (make-identifier)))
  nil)

(-> application-input-controller--publish-turn-state (application-input-controller) null)
(defun application-input-controller--publish-turn-state (controller)
  "Publish the hosted turn state, or invalidate only world status during shutdown."
  (let ((application (application-input-controller-application controller)))
    (when (application-hosted-p application)
      (handler-case
          (if (application-input-controller-stopping-p controller)
              (client-hub-note-change (application-client-hub application))
              (application-clients-publish-state application))
        (error (cause)
          (warn 'world-session-warning
                :pathname (configuration-world-path (application-configuration application))
                :cause    cause)))))
  nil)

(-> application-input-controller-turn-state (application-input-controller) list)
(defun application-input-controller-turn-state (controller)
  "Return whether CONTROLLER works, cancels its turn, or holds a recalled follow-up, as :TURN fields.

The slots are read without the controller's lock, so presenting a change
never waits for work that holds it."
  (list :active-p     (not (null (application-input-controller-active-p controller)))
        :cancelling-p (not (null (application-input-controller-turn-cancellation-p controller)))
        :editing-p    (not (null (application-input-controller-follow-up-edit-index controller)))))

(-> application-input-controller-turn-active-p
    (application-input-controller)
    boolean)
(defun application-input-controller-turn-active-p (controller)
  "Return true when CONTROLLER's main thread is processing one work item."
  (not
   (null
    (with-lock-held ((application-input-controller-lock controller))
      (application-input-controller-active-p controller)))))

(-> application-input-controller-busy-p
    (application-input-controller)
    boolean)
(defun application-input-controller-busy-p (controller)
  "Return true when CONTROLLER has active or pending application work."
  (with-lock-held ((application-input-controller-lock controller))
    (application-input-controller--busy-locked-p controller)))

(-> application-input-controller--busy-locked-p (application-input-controller) boolean)
(defun application-input-controller--busy-locked-p (controller)
  "Return whether CONTROLLER has active or pending work under the held controller lock."
  (not (null (or (application-input-controller-active-p controller)
                 (find-if-not #'deque-empty-p (application-input-controller--queues controller))
                 (application-input-controller-follow-up-edit-work controller)))))

(-> application-input-controller--follow-up-editing-p
    (application-input-controller)
    boolean)
(defun application-input-controller--follow-up-editing-p (controller)
  "Return true when CONTROLLER has recalled one queued follow-up into the draft."
  (not
   (null
    (with-lock-held ((application-input-controller-lock controller))
      (application-input-controller-follow-up-edit-index controller)))))

(-> application-input-controller--remove-recalled-prefix-slot-locked
    (application-input-controller (integer 0))
    null)
(defun application-input-controller--remove-recalled-prefix-slot-locked
    (controller index)
  "Remove recalled virtual INDEX from CONTROLLER's promoted FIFO prefix."
  (when (< index
           (application-input-controller-steering-promotion-prefix-count
            controller))
    (decf
     (application-input-controller-steering-promotion-prefix-count controller)))
  nil)

(-> application-input-controller--clear-follow-up-edit
    (application-input-controller)
    null)
(defun application-input-controller--clear-follow-up-edit (controller)
  "Discard CONTROLLER's recalled follow-up without changing its draft."
  (with-lock-held ((application-input-controller-lock controller))
    (let ((index
            (application-input-controller-follow-up-edit-index controller)))
      (when index
        (application-input-controller--remove-recalled-prefix-slot-locked
         controller index))
      (setf (application-input-controller-follow-up-edit-index controller) nil
            (application-input-controller-follow-up-edit-work controller) nil)
      (sb-thread:condition-broadcast
       (application-input-controller-condition-variable controller))))
  (application-input-controller--publish-counts controller)
  nil)

(-> application-input-controller--interrupt-main
    (application-input-controller condition)
    null)
(defun application-input-controller--interrupt-main (controller condition)
  "Signal CONDITION on CONTROLLER's main thread unless already running there."
  (let ((thread (application-input-controller-main-thread controller)))
    (unless (eq thread (current-thread))
      (when (thread-alive-p thread)
        (interrupt-thread thread (lambda () (error condition))))))
  nil)

(-> application-input-controller--mark-turn-cancellation-locked (application-input-controller) cons)
(defun application-input-controller--mark-turn-cancellation-locked (controller)
  "Mark the active turn of CONTROLLER as cancelling and return a new delivery ticket.
The lock of CONTROLLER must be held."
  (let* ((observation (application-input-controller--turn-observation controller))
         (token       (rest observation))
         (delivery    (list token)))
    (setf (application-input-controller-turn-cancellation-p controller) t
          (application-input-controller--turn-cancellation-delivery controller) delivery)
    (when observation
      (setf (application-input-controller--turn-observation controller) (cons ':cancelling token)))
    delivery))

(-> application-input-controller-turn-cancellation-delivery-pending-p (application-input-controller) boolean)
(defun application-input-controller-turn-cancellation-delivery-pending-p (controller)
  "Return true if there is a pending cancellation delivery for CONTROLLER."
  (not (null (application-input-controller--turn-cancellation-delivery controller))))

(-> application-input-controller--consume-turn-cancellation-delivery-p
    (application-input-controller &optional (option cons)) boolean)
(defun application-input-controller--consume-turn-cancellation-delivery-p
    (controller &optional (delivery (application-input-controller--turn-cancellation-delivery controller)))
  "Atomically take DELIVERY from CONTROLLER. Return true if the ticket was taken."
  (and delivery
       (eq (sb-ext:compare-and-swap (slot-value controller 'turn-cancellation-delivery) delivery nil)
           delivery)))

(-> application-input-controller--deliver-turn-cancellation
    (application-input-controller &optional (option cons)) null)
(defun application-input-controller--deliver-turn-cancellation
    (controller &optional (delivery (application-input-controller--turn-cancellation-delivery controller)))
  "Signal APPLICATION-TURN-CANCELLED if DELIVERY is pending and may be taken.
For exact cancellation, require :OWNED-WORK on this thread. For other
cancellation, require delivery to be enabled. Return NIL if no ticket is taken."
  (when (and *application-turn-cancellation-deliverable-p*
             (or (not (application-input-controller-exact-turn-cancellation-p controller))
                 (eq *application-turn-cancellation-deliverable-p* ':owned-work))
             (application-input-controller--consume-turn-cancellation-delivery-p controller delivery))
    (error 'application-turn-cancelled))
  nil)

(-> application-input-controller--interrupt-main-for-turn-cancellation
    (application-input-controller cons) null)
(defun application-input-controller--interrupt-main-for-turn-cancellation (controller delivery)
  "Schedule a cancellation attempt for DELIVERY on the main thread of CONTROLLER.
Return NIL without scheduling if the main thread is absent, dead, or the current thread."
  (let ((thread (application-input-controller-main-thread controller)))
    (when (and thread (not (eq thread (current-thread))))
      (handler-case
          (when (thread-alive-p thread)
            (interrupt-thread
             thread
             (lambda () (application-input-controller--deliver-turn-cancellation controller delivery))))
        (error ()
          nil))))
  nil)

(-> application-input-controller--record-failure
    (application-input-controller serious-condition list)
    null)
(defun application-input-controller--record-failure
    (controller condition backtrace)
  "Record reader CONDITION, preserve pending input, and wake the main thread."
  (let ((active-p            nil)
        (pending-publication nil))
    (with-lock-held ((application-input-controller-lock controller))
      (unless (application-input-controller-failure controller)
        (setf (application-input-controller-failure controller) condition
              (application-input-controller-failure-backtrace controller) backtrace
              (application-input-controller-stopping-p controller) t
              pending-publication
              (handler-case
                  (application-input-controller--capture-pending-publication-locked
                   controller
                   (application-input-controller--next-publication-generation-locked controller)
                   t)
                (error () nil))))
      (setf active-p (application-input-controller-active-p controller))
      (sb-thread:condition-broadcast
       (application-input-controller-condition-variable controller)))
    (when pending-publication
      ;; Teardown may clear the queues as soon as it sees the failure. Publish
      ;; the detached state captured before waking it, never a later empty queue.
      (handler-case
          (application-input-controller--publish-pending-publication
           controller pending-publication nil)
        (error () nil)))
    (application-input-controller--publish-counts controller)
    (when active-p
      (handler-case
          (application-input-controller--interrupt-main
           controller
           (make-condition
            'application-input-failed
            :original-condition condition
            :backtrace          backtrace))
        (error ()
          nil))))
  nil)

(-> application-input-controller--enqueue
    (application-input-controller keyword (or string user-message-input))
    boolean)
(defun application-input-controller--enqueue (controller kind input)
  "Append one work item of KIND carrying INPUT and report acceptance."
  (let ((queued-p  nil)
        (resumed-p nil))
    (with-lock-held ((application-input-controller-lock controller))
        (unless (application-input-controller-stopping-p controller)
         (setf resumed-p
               (application-input-controller-queued-work-paused-p controller)
               (application-input-controller-queued-work-paused-p controller) nil
               queued-p t
               (application-input-controller-live-vault-sync-p controller) t)
         (deque-push-back
          (application-input-controller-work-items controller)
          (append (list kind (user-message-input-copy
                              (if (eq kind ':message) input (user-message-input-text input))))
                  (when (and (not (eq kind ':message)) (user-message-input-submission input))
                    (list :submission (user-message-input-submission input)))))
         (sb-thread:condition-broadcast
          (application-input-controller-condition-variable controller))))
    (when resumed-p
      (terminal-ui-set-notice
       (application-ui (application-input-controller-application controller))
       nil))
    (application-input-controller--publish-counts controller)
    queued-p))

(-> application-input-controller-enqueue-operation-request
    (application-input-controller (or string user-message-input) list
     &key (:pending-input-identifier (option non-empty-string)))
    boolean)
(defun application-input-controller-enqueue-operation-request
    (controller text request &key pending-input-identifier)
  "Queue one model turn for operation-generated TEXT and report acceptance.

REQUEST is the portable metadata the transcript shows in place of TEXT. The
turn runs as automatic work, like a job completion, so it never enters the
user's input history, pending follow-ups, or recovery vault. With
PENDING-INPUT-IDENTIFIER, the turn records that receipt and is skipped when
the conversation already holds it."
  (let ((queued-p nil))
    (with-lock-held ((application-input-controller-lock controller))
        (unless (application-input-controller-stopping-p controller)
         (deque-push-back
          (application-input-controller-work-items controller)
          (list ':operation-request
                 (list :text                    (user-message-input-copy text)
                      :request                  (copy-tree request)
                      :pending-input-identifier (and pending-input-identifier
                                                     (copy-seq pending-input-identifier)))))
         (setf queued-p t)
         (sb-thread:condition-broadcast
          (application-input-controller-condition-variable controller))))
    (when queued-p
      (application-input-controller--publish-counts controller))
    queued-p))

(-> application-input-controller-enqueue-work
    (application-input-controller list &key (:idle-only-p boolean)) boolean)
(defun application-input-controller-enqueue-work (controller work &key idle-only-p)
  "Queue WORK and return true if it was accepted.
If IDLE-ONLY-P is true, refuse work while a turn is active or work is pending.
WORK is excluded from pending input storage, input history, and recovery."
  (with-lock-held ((application-input-controller-lock controller))
    (when (or (application-input-controller-stopping-p controller)
              (and idle-only-p (application-input-controller--busy-locked-p controller)))
      (return-from application-input-controller-enqueue-work nil))
    (deque-push-back (application-input-controller-work-items controller) work)
    (sb-thread:condition-broadcast (application-input-controller-condition-variable controller)))
  (application-input-controller--publish-counts controller)
  t)

(-> application-input-controller--queue-input
    (application-input-controller (or string user-message-input))
    boolean)
(defun application-input-controller--queue-input (controller input)
  "Queue INPUT, restoring a recalled follow-up to its virtual FIFO position."
  (let ((work      (input-work-from-input input))
        (queued-p  nil)
        (resumed-p nil))
    (when work
      (with-lock-held ((application-input-controller-lock controller))
          (unless (application-input-controller-stopping-p controller)
           (let ((index
                   (application-input-controller-follow-up-edit-index controller))
                 (items (application-input-controller-work-items controller)))
             (setf resumed-p
                   (application-input-controller-queued-work-paused-p controller)
                   (application-input-controller-queued-work-paused-p controller) nil
                   (application-input-controller-follow-up-edit-index controller) nil
                   (application-input-controller-follow-up-edit-work controller) nil
                   queued-p t
                   (application-input-controller-live-vault-sync-p controller) t)
             (if index
                 (deque-insert items (min index (deque-count items)) work)
                 (deque-push-back items work)))
           (sb-thread:condition-broadcast
            (application-input-controller-condition-variable controller))))
      (when resumed-p
        (terminal-ui-set-notice
         (application-ui (application-input-controller-application controller))
         nil))
      (application-input-controller--publish-counts controller))
    queued-p))

(-> application-input-controller--prompt-storage-ready-p
    (application-input-controller)
    boolean)
(defun application-input-controller--prompt-storage-ready-p (controller)
  "Return whether a primary prompt can be durably accepted by CONTROLLER."
  (or (application-input-controller-pending-persistence-enabled-p controller)
      (progn
        (application-present
         (application-input-controller-application controller)
         (terminal-failure-line
          "recovered input storage is unavailable; (vault) inspects it and (vault-discard) discards the preserved input"))
        nil)))

(-> application-input-controller--admit-primary-prompt-locked
    (application-input-controller (or string user-message-input)
     &key (:prefer-steering-p boolean)
          (:queue-index (option (integer 0))))
    (option (member :queued :steering)))
(defun application-input-controller--admit-primary-prompt-locked
    (controller input &key (prefer-steering-p t) queue-index)
  "Admit INPUT while CONTROLLER's lock is held and return its delivery mode.

QUEUE-INDEX restores recalled work to its virtual FIFO position when INPUT does
not steer the active primary message."
    (when (application-input-controller-stopping-p controller)
      (return-from application-input-controller--admit-primary-prompt-locked nil))
  (let* ((copied-input (user-message-input-copy input))
         (queued-work  (list ':message copied-input))
         (work         (application-input-controller-work-items controller)))
    (cond
      ((and prefer-steering-p
            (or (eq (application-input-controller-active-work-kind controller)
                    ':message)
                (application-input-controller-primary-steering-p controller)))
       (deque-push-back
        (application-input-controller-steering-items controller)
        copied-input)
       ':steering)
      (queue-index
       (deque-insert work
                     (min queue-index (deque-count work))
                     queued-work)
       ':queued)
      ((and prefer-steering-p
            (not (application-input-controller-active-p controller)))
       (let ((index
               (min
                (application-input-controller-steering-promotion-prefix-count
                 controller)
                (deque-count work))))
         (deque-insert work index queued-work)
         (setf (application-input-controller-steering-promotion-prefix-count
                controller)
               (1+ index))
         (when (application-input-controller-follow-up-edit-index controller)
           (incf (application-input-controller-follow-up-edit-index controller))))
       ':queued)
      (t
       (deque-push-back work queued-work)
       ':queued))))

(-> application-input-controller--agentless-refusal (application) list)
(defun application-input-controller--agentless-refusal (application)
  "Return the failure line refusing a prompt in APPLICATION's channel, where no agent resides."
  (flet ((failure (text)
           (terminal-span ':failure text)))
    (if (application-world-inbox-p application)
        (append (list (failure "! no agent responds to your inbox; try "))
                (application-lisp-code-spans "(tell \"OTHER-CHANNEL\" \"TEXT\")")
                (list (failure " or "))
                (application-lisp-code-spans "(open \"ID\")"))
        (append (list (failure "! this channel has no agent; try "))
                (application-lisp-code-spans "(open \"ID\")")))))

(-> application-input-controller--has-message-receipt-p
    (application-input-controller non-empty-string) boolean)
(defun application-input-controller--has-message-receipt-p (controller identifier)
  "Return true if CONTROLLER holds the human message receipt IDENTIFIER."
  (or (equal identifier (application-input-controller-active-work-identifier controller))
      (some (lambda (input)
              (equal identifier
                     (typecase input
                       (agent-steering-input
                        (agent-steering-input-identifier input))
                       ((or string user-message-input)
                        (user-message-input-pending-input-identifier input)))))
            (append (mapcar #'second (application-input-controller--virtual-work-items controller))
                    (deque->list (application-input-controller-steering-items controller))
                    (deque->list (application-input-controller-steering-in-flight-items controller))))))

(-> application-input-controller-admit-world-message
    (application-input-controller (or string user-message-input) non-empty-string
     &key (:prefer-steering-p boolean) (:acknowledge-function function) (:pending-p function)) boolean)
(defun application-input-controller-admit-world-message
    (controller input identifier &key (prefer-steering-p t)
                                      (acknowledge-function (constantly nil))
                                      (pending-p (constantly t)))
  "Durably admit a human channel message and acknowledge its inbox handoff.

Serialize pending publication and acknowledgement so edited or discarded input
cannot be restored from a stale inbox delivery. PENDING-P rejects settled deliveries."
  (let ((application (application-input-controller-application controller))
        (status      ':queued)
        (idle-p      nil))
    (with-lock-held ((application-input-controller-publication-lock controller))
      (unless (funcall pending-p)
        (return-from application-input-controller-admit-world-message t))
      (application-client-note-prompt-receipt application input identifier)
      ;; Hold the publication lock from the cancellation check through acknowledgement.
      (when (application-client--prompt-cancellation-requested-p application input)
        (funcall acknowledge-function)
        (application-client--settle-undelivered-prompt application input)
        (return-from application-input-controller-admit-world-message t))
      (unless (conversation-pending-input-identifier-p (application-conversation application) identifier)
        (let ((publication nil))
          (with-lock-held ((application-input-controller-lock controller))
            (when (or (application-input-controller-stopping-p controller)
                      (not (application-input-controller-pending-persistence-enabled-p controller)))
              (return-from application-input-controller-admit-world-message nil))
            (if (application-input-controller--has-message-receipt-p controller identifier)
                (when (or (find identifier (deque->list (application-input-controller-steering-items controller))
                                :key #'agent-steering-input-identifier :test #'equal)
                          (find identifier (deque->list (application-input-controller-steering-in-flight-items controller))
                                :key #'agent-steering-input-identifier :test #'equal))
                  (setf status ':steering))
                (setf idle-p (not (application-input-controller--busy-locked-p controller))
                      status (application-input-controller--admit-primary-prompt-locked
                              controller
                              (user-message-input-create
                               :text                     (user-message-input-text input)
                               :image-pathnames          (user-message-input-image-pathnames input)
                               :submission               (user-message-input-submission input)
                               :pending-input-identifier identifier)
                              :prefer-steering-p prefer-steering-p)))
            (application-client--note-prompt-visible application input)
            (setf (application-input-controller-queued-work-paused-p controller) nil
                  (application-input-controller-live-vault-sync-p controller) t
                  publication
                  (application-input-controller--capture-pending-publication-locked
                   controller (application-input-controller--next-publication-generation-locked controller) t)))
          (application-input-controller--publish-pending-publication-locked controller publication t)))
      (funcall acknowledge-function)
      (application-client-note-prompt-admission application input :status status :idle-p idle-p))
    (with-lock-held ((application-input-controller-lock controller))
      (sb-thread:condition-broadcast (application-input-controller-condition-variable controller)))
    (application-input-controller--publish-counts controller)
    t))

(-> application-input-controller-submit-primary-prompt
    (application-input-controller (or string user-message-input)
     &key (:prefer-steering-p boolean))
    (values boolean (member :queued :rejected :steering :no-agent)))
(defun application-input-controller-submit-primary-prompt
    (controller input &key (prefer-steering-p t))
  "Send INPUT as a human channel message and report acceptance and delivery intent."
  (unless (application-input-controller--prompt-storage-ready-p controller)
    (return-from application-input-controller-submit-primary-prompt (values nil ':rejected)))
  (let ((application (application-input-controller-application controller)))
    (unless (application-world-agent-present-p application)
      (application-present application (application-input-controller--agentless-refusal application))
      (return-from application-input-controller-submit-primary-prompt (values nil ':no-agent)))
    (application-world-send application :input input :prefer-steering-p prefer-steering-p)
    (with-lock-held ((application-input-controller-lock controller))
      (values t (if (and prefer-steering-p
                         (or (eq (application-input-controller-active-work-kind controller) ':message)
                             (application-input-controller-primary-steering-p controller)))
                    ':steering ':queued)))))

(-> application-input-controller--take-steering
    (application-input-controller)
    list)
(defun application-input-controller--take-steering (controller)
  "Move queued steering into durable in-flight entries and return them."
  (let ((entries nil))
    (with-lock-held ((application-input-controller-lock controller))
      (unless (application-input-controller-stopping-p controller)
        (multiple-value-bind (ignored-target ignored-evicted moved)
            (deque-move-all
             (application-input-controller-steering-items controller)
             (application-input-controller-steering-in-flight-items controller)
             :key #'application-input-controller--steering-entry)
          (declare (ignore ignored-target ignored-evicted))
          (setf entries (coerce moved 'list)))))
    (when entries
      ;; The old snapshot still contains queued steering if this atomic
      ;; replacement fails, while the new snapshot names every in-flight item.
      (application-input-controller--persist-pending controller))
    (application-input-controller--publish-counts controller)
    entries))

(-> application-input-controller--take-promoted-steering (application-input-controller) list)
(defun application-input-controller--take-promoted-steering (controller)
  "Take consecutive promoted messages for the first request of the active turn."
  (let ((entries nil))
    (with-lock-held ((application-input-controller-lock controller))
      (when (and (application-input-controller-active-promoted-steering-p controller)
                 (not (application-input-controller-stopping-p controller))
                 (not (application-input-controller-turn-cancellation-p controller)))
        (let ((work-items (application-input-controller-work-items controller))
              (in-flight  (application-input-controller-steering-in-flight-items controller)))
          (sb-sys:without-interrupts
            (loop while (and (plusp (application-input-controller-steering-promotion-prefix-count controller))
                             (not (eql (application-input-controller-follow-up-edit-index controller) 0))
                             (not (deque-empty-p work-items)))
                  do (let ((work (deque-ref work-items 0)))
                       (unless (eq (first work) ':message)
                         (return))
                       (let ((entry (application-input-controller--steering-entry (second work))))
                         (deque-push-back in-flight entry)
                         (deque-pop-front work-items)
                         (decf (application-input-controller-steering-promotion-prefix-count controller))
                         (when (application-input-controller-follow-up-edit-index controller)
                           (decf (application-input-controller-follow-up-edit-index controller)))
                         (push entry entries))))))))
    (when entries
      (application-input-controller--persist-pending controller)
      (application-input-controller--publish-counts controller))
    (nreverse entries)))

(-> application-input-controller--take-primary-steering (application-input-controller) list)
(defun application-input-controller--take-primary-steering (controller)
  "Take admitted human steering and other channel deliveries."
  (application-world-deliver (application-input-controller-application controller))
  (append (application-input-controller--take-steering controller)
          (application-world-steering-take (application-input-controller-application controller))))

(-> application-input-controller--acknowledge-primary-steering
    (application-input-controller non-empty-string)
    boolean)
(defun application-input-controller--acknowledge-primary-steering (controller identifier)
  "Retire admitted human steering or settle a relayed world receipt."
  (or (application-input-controller--acknowledge-steering controller identifier)
      (application-world-steering-ack (application-input-controller-application controller) identifier)))

(-> application-input-controller-call-with-primary-steering
    (application-input-controller function)
    t)
(defun application-input-controller-call-with-primary-steering
    (controller function)
  "Call FUNCTION with terminal prose steering the running primary turn.

FUNCTION receives a take function moving queued steering into durable
in-flight entries and an acknowledge function retiring one delivered
entry. While FUNCTION runs, submitted prose steers even though the
active work item is not a message, so command-driven turns such as goal
work receive steering as soon as possible instead of as follow-ups."
  (with-lock-held ((application-input-controller-lock controller))
    (setf (application-input-controller-primary-steering-p controller) t
          (application-input-controller-primary-steering-opened-p controller) t))
  (unwind-protect
       (funcall function
                (lambda ()
                  (application-input-controller--take-primary-steering controller))
                (lambda (identifier)
                  (application-input-controller--acknowledge-primary-steering controller identifier)))
    (with-lock-held ((application-input-controller-lock controller))
      (setf (application-input-controller-primary-steering-p controller)
            nil))))

(-> application-input-controller--acknowledge-active-work
    (application-input-controller non-empty-string)
    boolean)
(defun application-input-controller--acknowledge-active-work
    (controller identifier)
  "Forget active work IDENTIFIER after its user message is durable."
  (let ((acknowledged-p nil))
    (with-lock-held ((application-input-controller-lock controller))
      (when (and (application-input-controller-active-work controller)
                 (string=
                  identifier
                  (or (application-input-controller-active-work-identifier
                       controller)
                      "")))
        (setf (application-input-controller-active-work controller) nil
              (application-input-controller-active-work-identifier controller) nil
              acknowledged-p t)))
    (when acknowledged-p
      (application-input-controller--persist-pending controller))
    acknowledged-p))

(-> application-input-controller--acknowledge-steering
    (application-input-controller non-empty-string)
    boolean)
(defun application-input-controller--acknowledge-steering (controller identifier)
  "Retire steering IDENTIFIER after its message is persisted."
  (let ((entry (with-lock-held ((application-input-controller-lock controller))
                 (deque-delete identifier
                               (application-input-controller-steering-in-flight-items controller)
                               :key #'agent-steering-input-identifier :test #'string=))))
    (when entry
      (application-input-controller--persist-pending controller)
      (let ((submission (user-message-input-submission (agent-steering-input-content entry))))
        (when submission
          (application-client-publish-steering-settlement
           (application-input-controller-application controller) (getf submission :id))))
      t)))

(-> application-input-controller--request-idle-exit (application-input-controller) boolean)
(defun application-input-controller--request-idle-exit (controller)
  "Commit an idle CONTROLLER to exit under the controller lock."
  (with-lock-held ((application-input-controller-lock controller))
    (application-input-controller--request-idle-exit-locked controller)))

(-> application-input-controller--request-idle-exit-locked (application-input-controller) boolean)
(defun application-input-controller--request-idle-exit-locked (controller)
  "Commit an idle CONTROLLER to exit with the controller lock already held."
  (cond
    ((or (application-input-controller-stopping-p controller)
         (application-input-controller--busy-locked-p controller))
     nil)
    (t
     (setf (application-input-controller-exit-reason controller) ':world-terminal-kill
           (application-input-controller-stopping-p controller) t)
     (sb-thread:condition-broadcast (application-input-controller-condition-variable controller))
     t)))

(-> application-input-controller--request-exit
    (application-input-controller keyword)
    null)
(defun application-input-controller--request-exit (controller reason)
  "Stop CONTROLLER for REASON, discarding work and cancelling an active turn."
  (application-input-controller--prepare-shutdown controller reason :interrupt-p t)
  nil)

(-> application-input-controller--turn-cancellation-active-p
    (application-input-controller)
    boolean)
(defun application-input-controller--turn-cancellation-active-p (controller)
  "Return true while CONTROLLER is still finishing active-turn cancellation."
  (not
   (null
    (with-lock-held ((application-input-controller-lock controller))
      (application-input-controller-turn-cancellation-p controller)))))

(-> application-input-controller--request-active-turn-cancellation
    (application-input-controller
     &key (:pause-queued-work-p boolean) (:expected-work list) (:evaluation-operation-id (option string)))
    boolean)
(defun application-input-controller--request-active-turn-cancellation
    (controller &key pause-queued-work-p (expected-work nil expected-work-p) evaluation-operation-id)
  "Atomically request cancellation only for CONTROLLER's current active turn.

If EXPECTED-WORK is supplied, match the exact running message and limit client
evaluation cancellation to EVALUATION-OPERATION-ID.
PAUSE-QUEUED-WORK-P holds follow-ups after cancellation until explicit new input
resumes them. Unconsumed steering is promoted in FIFO order after the turn."
  (let ((delivery nil))
    (with-lock-held ((application-input-controller-lock controller))
      (when (and (application-input-controller-active-p controller)
                 (if expected-work-p
                     (eq expected-work (application-input-controller-running-message-work controller))
                     (not (eq (application-input-controller-active-work-kind controller)
                              ':job-completion-maintenance)))
                 (not (application-input-controller-stopping-p controller))
                 (not
                  (application-input-controller-turn-cancellation-p controller)))
        (setf (application-input-controller-exact-turn-cancellation-p controller) expected-work-p
              (application-deferred-goal-continuation
               (application-input-controller-application controller)) nil
              (application-input-controller-queued-work-paused-p controller) pause-queued-work-p
              delivery (application-input-controller--mark-turn-cancellation-locked controller))))
    (when delivery
      (let ((application
              (application-input-controller-application controller)))
        (when (or (not expected-work-p) evaluation-operation-id)
          (application-client-cancel-evaluations application :operation-id evaluation-operation-id :reason ':cancelled))
        (when (slot-boundp application 'ui)
          (handler-case
              (terminal-ui-set-notice
               (application-ui application)
               "interrupting request"
               :duration-seconds
               *application-interrupted-queue-notice-seconds*)
            (error ()
              nil))))
      (application-input-controller--interrupt-main-for-turn-cancellation controller delivery)
      (application-input-controller--publish-turn-state controller))
    (not (null delivery))))

(-> application-input-controller-interrupt-turn
    (application-input-controller string &key (:route-valid-p (option function))) keyword)
(defun application-input-controller-interrupt-turn (controller turn-token &key route-valid-p)
  "Request cancellation of the active turn of CONTROLLER identified by TURN-TOKEN.
Call ROUTE-VALID-P under the lock of CONTROLLER. Return :NOT-ATTACHED if the
predicate is absent or false. Return :STALE if CONTROLLER is stopping or
has no active turn with that token. Return :ALREADY-CANCELLING if the turn
is already cancelling. Return :ACCEPTED if a new cancellation was requested."
  (let* ((delivery nil)
         (status
           (with-lock-held ((application-input-controller-lock controller))
             (multiple-value-bind (state token) (application-input-controller-turn-observation controller)
               (cond
                 ((not (and route-valid-p (funcall route-valid-p)))
                  ':not-attached)
                 ((or (application-input-controller-stopping-p controller)
                      (not (application-input-controller-active-p controller))
                     (null token)
                     (not (equal turn-token token)))
                  ':stale)
                 ((eq state ':cancelling)
                  ':already-cancelling)
                 (t
                  (setf (application-input-controller-exact-turn-cancellation-p controller) nil
                        (application-deferred-goal-continuation
                         (application-input-controller-application controller)) nil
                        delivery (application-input-controller--mark-turn-cancellation-locked controller))
                  ':accepted))))))
    (when delivery
      (application-input-controller--interrupt-main-for-turn-cancellation controller delivery)
      (application-input-controller--publish-turn-state controller))
    status))

(-> application-input-controller--present-scheduled-lisp
    (application-input-controller string)
    null)
(defun application-input-controller--present-scheduled-lisp (controller source)
  "Present the active-turn scheduling result for explicit local Lisp SOURCE."
  (application-present
   (application-input-controller-application controller)
   (list
    (terminal-span ':hint
                   "· local evaluation scheduled until the current response finishes")
    (terminal-span ':plain (string #\Newline))
    (terminal-span ':dim
                   (format nil "  ~A"
                           (text-cell-prefix
                            (sanitize-text source :single-line-p t)
                            72)))))
  nil)

(-> application-input-controller--schedule-lisp
    (application-input-controller (or string user-message-input) &key (:interactive-p boolean))
    boolean)
(defun application-input-controller--schedule-lisp (controller source &key (interactive-p t))
  "Queue local Lisp SOURCE to run at the first idle opportunity."
  (when (application-input-controller--enqueue controller (if interactive-p ':lisp ':native-lisp) source)
    (application-input-controller--present-scheduled-lisp controller (user-message-input-text source))
    t))

(-> application-input-controller--steering-entry
    ((or agent-steering-input string user-message-input)) agent-steering-input)
(defun application-input-controller--steering-entry (input)
  "Return a reserved steering entry for INPUT."
  (if (typep input 'agent-steering-input)
      input
      (agent-steering-input-create :identifier (or (user-message-input-pending-input-identifier input)
                                                  (make-identifier))
                                   :content    input)))

(-> application-input-controller--steering-work ((or agent-steering-input string user-message-input)) list)
(defun application-input-controller--steering-work (entry)
  "Return the promoted work for ENTRY with the existing delivery identifier."
  (list ':message (if (typep entry 'agent-steering-input)
                      (input-message-with-identifier (agent-steering-input-content entry)
                                                     (agent-steering-input-identifier entry))
                      entry)))

(-> application-input-controller--enqueue-apply
    (application-input-controller list &key (:require-active-p boolean)) boolean)
(defun application-input-controller--enqueue-apply (controller work &key require-active-p)
  "Queue WORK for CONTROLLER ahead of follow-ups. Return true if accepted.
If REQUIRE-ACTIVE-P is true, require an active turn."
  (with-lock-held ((application-input-controller-lock controller))
    (when (and (eq (first work) ':picker) *application-interaction-picker-token*)
      (when (first *application-interaction-picker-token*)
        (return-from application-input-controller--enqueue-apply nil)))
    (when (or (application-input-controller-stopping-p controller)
              (and require-active-p (not (application-input-controller-active-p controller))))
      (return-from application-input-controller--enqueue-apply nil))
    (deque-push-back (application-input-controller-pending-apply-items controller) work)
    (when (and (eq (first work) ':picker) *application-interaction-picker-token*)
      (setf (second *application-interaction-picker-token*) nil))
    (sb-thread:condition-broadcast (application-input-controller-condition-variable controller)))
  (unless (eq (first work) ':picker)
    (application-present
     (application-input-controller-application controller)
     (list
      (terminal-span ':hint
                     "· command applies at the next safe point in the active response")
      (terminal-span ':plain (string #\Newline))
      (terminal-span ':dim
                     (format nil "  ~A"
                             (text-cell-prefix
                              (sanitize-text (user-message-input-text (second work)) :single-line-p t)
                              72))))))
  (application-input-controller--publish-counts controller)
  t)

(-> application-input-controller--schedule-active-apply
    (application-input-controller (or string user-message-input) application-command-invocation) boolean)
(defun application-input-controller--schedule-active-apply (controller input invocation)
  "Queue decoded INVOCATION with INPUT for the active turn of CONTROLLER.
Return true if the work was accepted."
  (application-input-controller--enqueue-apply
   controller (list ':client-operation (user-message-input-copy input) invocation) :require-active-p t))

(-> application-input-controller--schedule-apply
    (application-input-controller (or string user-message-input)
     &optional (option application-command-invocation)) boolean)
(defun application-input-controller--schedule-apply (controller input &optional invocation)
  "Schedule a noninteractive command with its optional decoded INVOCATION."
  (application-input-controller--enqueue-apply
   controller (list* ':native-lisp (user-message-input-copy input) (when invocation (list invocation)))))

(-> application-input-controller--schedule-interactive-apply
    (application-input-controller (or string user-message-input)) boolean)
(defun application-input-controller--schedule-interactive-apply (controller input)
  "Give an explicit terminal settings picker the same boundary as a setting value."
  (application-input-controller--enqueue-apply
   controller (list ':lisp (user-message-input-copy input))))

(-> application-input-controller--take-pending-applies
    (application-input-controller)
    list)
(defun application-input-controller--take-pending-applies (controller)
  "Drain the pending applies and retain them for previews until applied."
  (with-lock-held ((application-input-controller-lock controller))
    (let ((items (application-input-controller-pending-apply-items controller)))
      (when-let ((drained (loop until (deque-empty-p items) collect (deque-pop-front items))))
        (setf (gethash controller *application-input-applying-items*)
              (cons (let ((application (application-input-controller-application controller)))
                      (when (slot-boundp application 'configuration)
                        (configuration-copy (application-configuration application))))
                    drained))
        drained))))

(-> application-input-controller--discard-pending-interactions (application-input-controller list) null)
(defun application-input-controller--discard-pending-interactions (controller items)
  "Cancel unstarted picker and native operation submissions in ITEMS."
  (let ((failure nil))
    (dolist (item items)
      (handler-case
          (case (first item)
            (:picker
             (application-input-controller--call-submitted-input
              controller (second item)
              (lambda ()
                (application-input-controller--finish-picker
                 controller (second item) (application-lisp-evaluation-create :status ':aborted)))))
            (:client-operation
             (application-clients-publish
              (application-input-controller-application controller)
              (list :work-finished :kind ':client-operation
                    :submission (user-message-input-submission (second item)) :outcome ':cancelled))))
        (error (condition)
          (unless failure
            (setf failure condition)))))
    (when failure
      (error failure)))
  nil)

(-> application-input-controller--apply-pending-commands
    (application-input-controller &key (:agent t))
    null)
(defun application-input-controller--apply-pending-commands (controller &key agent)
  "Apply queued commands before the next request and cancel any unstarted submissions on exit."
  (let* ((items                                      (application-input-controller--take-pending-applies controller))
         (application                                (application-input-controller-application controller))
         (*application-boundary-command-application* (and agent application)))
    (when items
      (unwind-protect
           (progn
             (application-input-controller--publish-counts controller)
             (loop while items
                 until (with-lock-held ((application-input-controller-lock controller))
                         (application-input-controller-stopping-p controller))
                 do (destructuring-bind (kind input &optional invocation) (pop items)
                      (application-input-controller--call-submitted-input
                       controller input
                       (lambda ()
                           (if (application-client--source-cancellation-p
                                application (getf (user-message-input-submission input) :id) :claim-p t)
                              ':aborted
                              (case kind
                                (:picker
                                 (let ((*application-lisp-submission-function*
                                         (lambda () (application-input-controller--apply-picker application invocation))))
                                   (application-run-lisp-input application (user-message-input-text input) :interactive-p nil)))
                                (:client-operation
                                 (nth-value 1 (application-command-execute
                                               (application-command-invocation-command invocation) application invocation)))
                                (otherwise
                                 (if invocation
                                     (application-command-execute
                                      (application-command-invocation-command invocation) application invocation)
                                     (application-run-lisp-input application (user-message-input-text input)
                                                                 :interactive-p (eq kind ':lisp)))))))
                       :native-operation-p (eq kind ':client-operation)))
                    (with-lock-held ((application-input-controller-lock controller))
                      (setf (gethash controller *application-input-applying-items*)
                            (when items
                              (cons (when (slot-boundp application 'configuration)
                                      (configuration-copy (application-configuration application)))
                                    items))))))
        (with-lock-held ((application-input-controller-lock controller))
          (remhash controller *application-input-applying-items*))
        (application-input-controller--discard-pending-interactions controller items))
      (when agent
        (application--agent-adopt-runtime application agent))))
  nil)

(-> application-input-controller--lisp-active-turn-action
    (application-input-controller string)
    (member :apply :apply-interactive :execute :defer))
(defun application-input-controller--lisp-active-turn-action (controller source)
  "Return SOURCE's admission action when CONTROLLER has an active turn."
  (if (application-input-controller-turn-active-p controller)
      (application-operation-source-active-turn-action
       (application-input-controller-application controller) source)
      ':defer))

(-> application-input-controller--prompt-result-failure-p (t) boolean)
(defun application-input-controller--prompt-result-failure-p (result)
  "Return true when RESULT denotes a failed user interaction."
  (not (null (member result '(:aborted :failed) :test #'eq))))

(-> application-input-controller--open-prompt-if-ready
    (application-input-controller)
    boolean)
(defun application-input-controller--open-prompt-if-ready (controller)
  "Open CONTROLLER's prompt block whenever it still accepts terminal input."
  (let ((ready-p
          (with-lock-held ((application-input-controller-lock controller))
            (not (application-input-controller-stopping-p controller)))))
    (and ready-p
         (terminal-ui-open-prompt-block
          (application-ui
           (application-input-controller-application controller))))))

(-> application-input-controller--call-with-responsive-prompt-block
    (application-input-controller function)
    t)
(defun application-input-controller--call-with-responsive-prompt-block
    (controller function)
  "Call FUNCTION in one prompt block unless another interaction already executes."
  (let* ((ui
           (application-ui
            (application-input-controller-application controller)))
         (marker-p nil)
         (status   0)
         (reopen-p t)
         (result   nil))
    (application-input-controller--open-prompt-if-ready controller)
    (setf marker-p (terminal-ui-start-prompt-execution ui))
    (unwind-protect
         (handler-case
             (progn
               (setf result (funcall function))
               (when (application-input-controller--prompt-result-failure-p
                      result)
                (setf status (if (eq result ':aborted) 130 1)))
               result)
           (serious-condition (condition)
             (setf status (if (typep condition 'application-turn-cancelled) 130 1)
                   reopen-p (typep condition 'application-turn-cancelled))
             (error condition)))
      (when marker-p
        (terminal-ui-finish-prompt-block ui status)
        (when reopen-p
          (application-input-controller--open-prompt-if-ready controller))))))

(-> application-input-controller--run-responsive-lisp
    (application-input-controller string &key (:interactive-p boolean))
    keyword)
(defun application-input-controller--run-responsive-lisp (controller source &key (interactive-p t))
  "Execute immediate local Lisp SOURCE with the submitting caller's interaction policy."
  (flet ((run ()
           (application-run-lisp-input
            (application-input-controller-application controller) source :interactive-p interactive-p)))
    (if interactive-p
        (application-input-controller--call-with-responsive-prompt-block controller #'run)
        (run))))

(-> application-input-controller--picker-command (application-input-controller string) (option keyword))
(defun application-input-controller--picker-command (controller source)
  "Recognize a bare command that can stage a picker during the current turn."
  (let* ((application (application-input-controller-application controller))
         (whitespace  '(#\Space #\Tab #\Newline #\Return #\Page))
         (text        (string-trim whitespace source)))
    (when (and (> (length text) 2)
               (char= (char text 0) #\()
               (char= (char text (1- (length text))) #\))
               (application-interaction-available-p application ':picker))
      (let* ((name    (string-trim whitespace (subseq text 1 (1- (length text)))))
             (picker  (assoc name '(("model" :model application--builtin-model-command)
                                    ("effort" :effort application--builtin-effort-command)
                                    ("settings" :settings application--builtin-settings-command))
                             :test #'string-equal))
             (command (and picker (application-command-find name))))
        (when (and command (eq (application-command-definition-name command) (third picker)))
          (second picker))))))

(-> application-input-controller--picker-effort (configuration string) configuration)
(defun application-input-controller--picker-effort (configuration effort)
  "Require EFFORT to be available for the provider and model in CONFIGURATION."
  (unless (member effort (configuration--reasoning-efforts-for
                           (config :model configuration) (config :model-provider configuration))
                  :test #'string=)
    (error 'configuration-error
           :message (format nil "The current model no longer offers the ~A reasoning effort." effort)))
  (configuration-copy configuration :reasoning-effort effort))

(-> application-input-controller--picker-projection (configuration list) (values configuration list))
(defun application-input-controller--picker-projection (configuration choices)
  "Project queued choices onto a configuration copy and collect pending settings."
  (let ((edits nil))
    (dolist (choice choices)
      (destructuring-bind (kind value &optional provider effort) choice
        (handler-case
            (ecase kind
              (:model
               (let ((selected (application--model-configuration configuration value :provider provider)))
                 (when effort
                   (setf selected (application-input-controller--picker-effort selected effort)))
                 (setf configuration selected
                       edits (list* (cons ':model (config :model selected))
                                    (cons ':reasoning-effort (config :reasoning-effort selected)) edits))))
              (:effort
               (setf configuration (application-input-controller--picker-effort configuration value))
               (push (cons ':reasoning-effort value) edits))
              (:setting
               (setf configuration
                     (case value
                       (:model
                        (application--model-configuration configuration provider))
                       (:reasoning-effort
                        (application-input-controller--picker-effort configuration provider))
                       ((:telemetry-enabled-p :telemetry-diagnostics-p)
                        configuration)
                       (otherwise
                        (configuration-copy configuration value provider))))
               (push (cons value (if (eq value ':model) (config :model configuration) provider)) edits)
               (when (eq value ':model)
                 (push (cons ':reasoning-effort (config :reasoning-effort configuration)) edits))))
          (autolith-error () nil))))
    (values configuration edits)))

(-> application-input-controller--apply-picker (application list) t)
(defun application-input-controller--apply-picker (application choices)
  "Revalidate CHOICES and apply them in order without opening a picker."
  (dolist (choice choices)
    (destructuring-bind (kind value &optional provider effort) choice
      (ecase kind
        (:model
         (let ((configuration (application--model-configuration
                               (application-configuration application) value :provider provider)))
           (when effort
             (setf configuration (application-input-controller--picker-effort configuration effort)))
           (application--install-model-configuration application configuration)
           (when effort
             (configuration-persist configuration :reasoning-effort))
           (application-present
            application (application-selection-line
                         (config :reasoning-effort configuration)
                         :model (configuration-model-selection-id configuration)))))
        (:effort
         (application-input-controller--picker-effort (application-configuration application) value)
         (application-set-reasoning-effort application value)
         (application-present
          application (application-selection-line
                       (config :reasoning-effort (application-configuration application)))))
        (:setting
         (when (eq value ':reasoning-effort)
           (application-input-controller--picker-effort (application-configuration application) provider))
         (application-apply-setting application value provider)
         (application--present-setting-value application value)))))
  (values))

(-> application-input-controller--call-with-picker
    (application-input-controller function &key (:submission-id (option string)))
    (values keyword (option application-lisp-evaluation)))
(defun application-input-controller--call-with-picker (controller function &key submission-id)
  "Call FUNCTION with a cancellable picker claim for SUBMISSION-ID in CONTROLLER.
Return the values from FUNCTION, or :ABORTED and NIL if a claim cannot be made."
  (let ((token (list nil submission-id)))
    (with-lock-held ((application-input-controller-lock controller))
      (when (or (gethash controller *application-input-picker-owners*)
                (application-input-controller-stopping-p controller))
        (return-from application-input-controller--call-with-picker (values ':aborted nil)))
      (setf (gethash controller *application-input-picker-owners*) (cons token 0)))
    (unwind-protect
         (let ((*application-input-picker-controller*  controller)
               (*application-interaction-picker-token* token))
           (funcall function))
      (with-lock-held ((application-input-controller-lock controller))
        (let ((state (gethash controller *application-input-picker-owners*)))
          (if (zerop (rest state))
              (remhash controller *application-input-picker-owners*)
              (setf (first state) nil)))
        (sb-thread:condition-broadcast (application-input-controller-condition-variable controller))))))

(-> application-input-controller-cancel-submission-picker (application-input-controller string) boolean)
(defun application-input-controller-cancel-submission-picker (controller identifier)
  "Cancel the uncommitted picker for the submission IDENTIFIER in CONTROLLER.
Return true if the picker was cancelled."
  (let ((token (with-lock-held ((application-input-controller-lock controller))
                 (let ((current (first (gethash controller *application-input-picker-owners*))))
                   (when (and (not (first current)) (equal identifier (second current)))
                     (setf (first current) t)
                     current)))))
    (when token
      (application-interactions-cancel
       (application-input-controller-application controller) :picker-token token :reason ':cancelled)
      t)))

(-> application-input-controller--call-with-picker-preempted (application-input-controller function) t)
(defun application-input-controller--call-with-picker-preempted (controller function)
  "Preempt a picker claim in CONTROLLER held by another thread and wait for it to clear.
Call FUNCTION and return the values."
  (if (eq controller *application-input-picker-controller*)
      (funcall function)
      (let ((state nil)
            (token nil))
        (unwind-protect
             (progn
               (with-lock-held ((application-input-controller-lock controller))
                 (setf state (or (gethash controller *application-input-picker-owners*)
                                 (setf (gethash controller *application-input-picker-owners*) (cons nil 0))))
                 (incf (rest state))
                 (setf token (first state))
                 (if token (setf (first token) t)))
               (if token
                   (progn
                     (application-interactions-cancel
                      (application-input-controller-application controller) :picker-token token :reason ':preempted)
                     (with-lock-held ((application-input-controller-lock controller))
                       (loop while (first state)
                             do (condition-wait (application-input-controller-condition-variable controller)
                                                (application-input-controller-lock controller))))))
               (funcall function))
          (if state
              (with-lock-held ((application-input-controller-lock controller))
                (if (and (zerop (decf (rest state))) (not (first state)))
                    (remhash controller *application-input-picker-owners*))))))))

(-> application-input-controller--pending-picker-choices (application list) list)
(defun application-input-controller--pending-picker-choices (application work)
  "Return choices from a staged picker or a pending literal built-in call."
  (destructuring-bind (kind input &optional payload) work
    (when (eq kind ':picker)
      (return-from application-input-controller--pending-picker-choices payload))
    (handler-case
        (multiple-value-bind (command arguments)
            (if payload
                (values (application-command-invocation-command payload)
                        (application-command-invocation-arguments payload))
                (let* ((*package* (find-package '#:autolith))
                       (form      (self-read-form (user-message-input-text input) :read-eval nil)))
                  (when (and (consp form) (proper-list-p form) (symbolp (first form)))
                    (when-let ((operation (application-operation-find application (first form))))
                      (when (typep operation 'application-command-operation)
                        (values (application-operation-backend operation) (rest form)))))))
          (when command
            (case (application-command-definition-name command)
              (application--builtin-model-command
               (when (and (stringp (first arguments))
                          (or (null (rest arguments))
                              (and (= (length arguments) 3)
                                   (eq (second arguments) ':provider)
                                   (stringp (third arguments)))))
                 (list (list ':model (first arguments) (third arguments)))))
              (application--builtin-effort-command
               (when (and (= (length arguments) 1) (stringp (first arguments)))
                 (list (list ':effort (first arguments)))))
              (application--builtin-settings-command
               (when (and (= (length arguments) 2)
                          (typep (first arguments) '(or string keyword))
                          (typep (second arguments) '(or string number keyword boolean)))
                 (list (list ':setting (application--setting-name (first arguments)) (second arguments))))))))
      (error () nil))))

(-> application-input-controller--picker-choices (application-input-controller keyword) list)
(defun application-input-controller--picker-choices (controller picker)
  "Read choices for PICKER using the projected configuration."
  (let ((application (application-input-controller-application controller)))
    (multiple-value-bind (configuration items)
        (with-lock-held ((application-input-controller-lock controller))
          (let ((applying (gethash controller *application-input-applying-items*)))
            (values (or (first applying) (configuration-copy (application-configuration application)))
                    (append (rest applying)
                            (deque->list (application-input-controller-pending-apply-items controller))))))
      (multiple-value-bind (*application-picker-configuration* *application-picker-setting-edits*)
          (application-input-controller--picker-projection
           configuration
           (loop for item in items append (application-input-controller--pending-picker-choices application item)))
        (ecase picker
          (:model
           (multiple-value-bind (model provider) (application--pick-model application)
             (when model
               (let* ((*application-picker-configuration*
                        (application--model-configuration
                         *application-picker-configuration* model :provider provider))
                      (effort (application--pick-reasoning-effort application)))
                (when (or effort (not *application-input-picker-interrupted-p*))
                  (list (list ':model model provider effort)))))))
          (:effort
           (when-let ((effort (application--pick-reasoning-effort application)))
             (list (list ':effort effort))))
          (:settings
           (let ((choices nil))
             (let ((*application-picker-accept-setting*
                     (lambda (name value)
                        (let ((choice (list ':setting name value)))
                          (push choice choices)
                          (multiple-value-bind (configuration edits)
                              (application-input-controller--picker-projection
                               *application-picker-configuration* (list choice))
                            (setf *application-picker-configuration* configuration
                                  *application-picker-setting-edits*
                                  (append edits *application-picker-setting-edits*)))))))
               (application--settings-page application))
             (nreverse choices))))))))

(-> application-input-controller--stage-picker
    (application-input-controller (or string user-message-input) keyword)
    (values keyword application-lisp-evaluation))
(defun application-input-controller--stage-picker (controller input picker)
  "Read PICKER and enqueue confirmed choices before releasing input ownership."
  (let* ((*application-input-picker-interrupted-p* nil)
         (choices                                  nil)
         (*application-lisp-submission-function*
           (lambda ()
             (setf choices (application-input-controller--picker-choices controller picker))
             (values)))
         (evaluation                               (application-lisp-evaluate
                                                    (user-message-input-text input)
                                                    :application (application-input-controller-application controller))))
    (values (cond
               ((or *application-input-picker-interrupted-p* (first *application-interaction-picker-token*))
                ':aborted)
               ((not (eq (application-lisp-evaluation-status evaluation) ':ok))
                ':finished)
              ((and choices (application-input-controller--enqueue-apply
                             controller (list ':picker (user-message-input-copy input) choices)))
               ':deferred)
              (choices
               ':aborted)
              (t
               ':finished))
            evaluation)))

(-> application-input-controller--finish-picker
    (application-input-controller (or string user-message-input) application-lisp-evaluation) keyword)
(defun application-input-controller--finish-picker (controller input evaluation)
  "Present INPUT and record its picker EVALUATION."
  (let ((application (application-input-controller-application controller))
        (source      (user-message-input-text input)))
    (application-lisp--present-source application source)
    (application-lisp--finish-input application source evaluation)))

(-> application-input-controller--select-picker
    (application-input-controller (or string user-message-input) keyword) keyword)
(defun application-input-controller--select-picker (controller input picker)
  "Read PICKER now and defer recording if the choices were queued."
  (application-input-controller--call-with-responsive-prompt-block
   controller
   (lambda ()
     (multiple-value-bind (result evaluation)
         (application-input-controller--call-with-picker
           controller (lambda () (application-input-controller--stage-picker controller input picker))
           :submission-id (getf (user-message-input-submission input) :id))
       (if (eq result ':deferred)
           ':deferred
           (application-input-controller--finish-picker
            controller input
            (if (eq result ':aborted)
                (application-lisp-evaluation-create :status ':aborted)
                evaluation)))))))

(-> application-input-controller--handle-recalled-submission
    (application-input-controller (or string user-message-input)
     &key (:prefer-steering-p boolean))
    boolean)
(defun application-input-controller--handle-recalled-submission
    (controller input &key (prefer-steering-p t))
  "Atomically route recalled INPUT and report whether recalled work handled it.

Blank input keeps the recalled work selected. Recalled Enter may steer an active
message, while recalled Tab retains its virtual FIFO position. Both decisions are
atomic across active-turn completion races. Registered nonconflicting operations
may execute immediately; other Lisp waits for the idle boundary."
  (let* ((application
           (application-input-controller-application controller))
         (message      (input-message input))
         (text         (user-message-input-text input))
         (lisp-input-p (input-lisp-p text))
         (async-p      (input-async-lisp-p text))
         (work         (input-work-from-input input))
         (picker       (and prefer-steering-p lisp-input-p
                            (application-input-controller--picker-command controller text)))
         (busy-action  (cond (async-p
                              ':execute)
                             (lisp-input-p
                              (application-input-controller--lisp-active-turn-action controller text))))
         (handled-p    nil)
         (changed-p    nil)
         (post-action  nil))
    (when (and work
               (application-input-controller--follow-up-editing-p controller)
               (not
                (application-input-controller--submission-storage-ready-p
                 controller input)))
      (return-from application-input-controller--handle-recalled-submission t))
    (with-lock-held ((application-input-controller-lock controller))
      (let ((index
              (application-input-controller-follow-up-edit-index controller))
            (held-work
              (application-input-controller-follow-up-edit-work controller))
            (accepted-p nil)
            (restored-p nil))
        (when (and index held-work)
          (setf handled-p t)
          (when work
            (cond
              (async-p
               (setf post-action ':execute
                     accepted-p t))
              (message
               (let ((delivery
                        (application-input-controller--admit-primary-prompt-locked
                         controller
                         message
                         :prefer-steering-p prefer-steering-p
                         :queue-index       index)))
                 (setf accepted-p (not (null delivery))
                       restored-p (eq delivery ':queued))))
              (picker
               (setf post-action ':picker
                     accepted-p t))
              ((application-input-controller-active-p controller)
               (cond
                ((eq busy-action ':defer)
                 (deque-push-back
                  (application-input-controller-work-items controller)
                  work)
                 (setf post-action ':defer))
                (t
                 (setf post-action busy-action)))
               (setf accepted-p t))
              (t
               (let ((work-items
                       (application-input-controller-work-items controller)))
                 (deque-insert work-items
                               (min index (deque-count work-items))
                               work))
               (setf accepted-p t
                     restored-p t)))
            (when accepted-p
              (unless restored-p
                (application-input-controller--remove-recalled-prefix-slot-locked
                 controller index))
              (setf (application-input-controller-follow-up-edit-index controller) nil
                    (application-input-controller-follow-up-edit-work controller) nil
                    changed-p t)
              (sb-thread:condition-broadcast
               (application-input-controller-condition-variable controller)))))))
    (when changed-p
      (application-input-controller--publish-counts controller))
    (case post-action
      (:picker
       (application-input-controller--call-submitted-input
        controller input (lambda () (application-input-controller--select-picker controller input picker))))
      (:execute
       (if async-p
           (application-run-async-lisp-input application text)
           (application-input-controller--run-responsive-lisp controller text)))
      (:apply-interactive
       (application-input-controller--schedule-interactive-apply controller input))
      (:apply
       (application-input-controller--schedule-apply controller text))
      (:defer
       (application-input-controller--present-scheduled-lisp controller text)))
    handled-p))

(-> application-input-controller--vault-input-p
    ((or string user-message-input))
    boolean)
(defun application-input-controller--vault-input-p (input)
  "Return true when INPUT is a recovery-vault control in Lisp form."
  (let ((text (user-message-input-text input)))
    (and (input-lisp-p text)
         (handler-case
             (let* ((*package* (find-package '#:autolith))
                    (form      (self-read-form text :read-eval nil)))
               (or (application-operation--immediate-vault-form-p form)
                   (not (null (member form '((vault) (vault-restore) (vault-discard) (vault-store))
                                      :test #'equal)))))
           (error () nil)))))

(-> application-input-controller--submission-storage-ready-p
    (application-input-controller (or string user-message-input))
    boolean)
(defun application-input-controller--submission-storage-ready-p (controller input)
  "Return true when INPUT may be accepted without replacing preserved state."
  (or (application-input-controller-pending-persistence-enabled-p controller)
      (application-input-controller--vault-input-p input)
      (application-input-controller--prompt-storage-ready-p controller)))

(-> application-input-controller--prompt
    (application-input-controller (or string user-message-input)
     &key (:prefer-steering-p boolean))
    boolean)
(defun application-input-controller--prompt (controller input &key (prefer-steering-p t))
  "Submit terminal INPUT through the shared input controller."
  (nth-value 0 (application-input-controller-submit-primary-prompt
                controller input :prefer-steering-p prefer-steering-p)))

(-> application-input-controller--call-submitted-input
    (application-input-controller (or string user-message-input) function &key (:native-operation-p boolean))
    (values &rest t))
(defun application-input-controller--call-submitted-input (controller input function &key native-operation-p)
  "Call FUNCTION as the owner of the submission in INPUT and return the values.
Publish the outcome if INPUT has a submission and the work was not deferred.
If NATIVE-OPERATION-P is true, publish the first value as the operation result
on success, even if that value is NIL."
  (let ((submission (user-message-input-submission input))
        (outcome    ':failed)
        (result     nil))
    (unwind-protect
         (handler-bind ((application-turn-cancelled
                          (lambda (condition)
                            (declare (ignore condition))
                            (setf outcome ':cancelled)))
                        (application-command-invalid-choice
                          (lambda (condition)
                            (when native-operation-p
                              (setf result condition)
                              (return-from application-input-controller--call-submitted-input nil)))))
           (let ((results (multiple-value-list
                           (application-client-call-with-submission-owner
                            (application-input-controller-application controller)
                            (getf submission :id) function))))
             (setf result (first results)
                   outcome (cond
                             (native-operation-p
                              ':done)
                             ((eq result ':deferred)
                              nil)
                             ((eq result ':aborted)
                              ':cancelled)
                             ((application-input-controller--prompt-result-failure-p result)
                              ':failed)
                             (t
                              ':done)))
             (values-list results)))
      (when (and submission outcome)
        (application-clients-publish
         (application-input-controller-application controller)
         (append (list :work-finished :kind (if native-operation-p ':client-operation ':submission)
                       :submission submission :outcome outcome)
                 (when native-operation-p
                   (application-input-controller--native-result-fields outcome result))))))))

(-> application-input-controller--handle-submission
    (application-input-controller (or string user-message-input)
     &key (:steer-p boolean) (:interactive-p boolean))
    null)
(defun application-input-controller--handle-submission (controller input &key steer-p (interactive-p t))
  "Route INPUT through canonical policy and preserve its exact terminal outcome."
  (application-input-controller--call-submitted-input
   controller input
   (lambda ()
     (application-input-controller--route-submission
      controller input :steer-p steer-p :interactive-p interactive-p)))
  nil)

(-> application-input-controller--route-submission
    (application-input-controller (or string user-message-input)
     &key (:steer-p boolean) (:interactive-p boolean))
    t)
(defun application-input-controller--route-submission (controller input &key steer-p (interactive-p t))
  "Apply canonical input policy, returning :DEFERRED only after accepting later work."
  (let* ((application (application-input-controller-application controller))
         (message     (input-message input))
         (text        (user-message-input-text input))
         (picker      (and interactive-p (input-lisp-p text)
                           (application-input-controller--picker-command controller text))))
    (flet ((deferred (accepted-p)
             (if accepted-p ':deferred ':failed)))
      (cond
        ((application-client--source-cancellation-p application (getf (user-message-input-submission input) :id))
         ':aborted)
        ((input-async-lisp-p text)
         (cond
           ((not (application-input-controller--submission-storage-ready-p controller input))
            ':failed)
           ((application-client--source-cancellation-p
             application (getf (user-message-input-submission input) :id) :claim-p t)
            ':aborted)
           (t
            (application-run-async-lisp-input application text))))
        (message
         (deferred (application-input-controller--prompt controller message :prefer-steering-p steer-p)))
        ((not (application-input-controller--submission-storage-ready-p controller input))
         ':failed)
        (picker
         (application-input-controller--select-picker controller input picker))
        ((input-lisp-p text)
         (if (application-input-controller-busy-p controller)
             (ecase (application-input-controller--lisp-active-turn-action controller text)
              (:execute
               (if (application-client--source-cancellation-p
                    application (getf (user-message-input-submission input) :id) :claim-p t)
                   ':aborted
                   (application-input-controller--run-responsive-lisp
                    controller text :interactive-p interactive-p)))
              (:apply
               (deferred (application-input-controller--schedule-apply controller input)))
              (:apply-interactive
               (deferred
                (if interactive-p
                    (application-input-controller--schedule-interactive-apply controller input)
                    (application-input-controller--schedule-lisp controller input :interactive-p nil))))
              (:defer
               (deferred (application-input-controller--schedule-lisp
                          controller input :interactive-p interactive-p))))
             (deferred (application-input-controller--enqueue
                        controller (if interactive-p ':lisp ':native-lisp) input))))
        (t
         ':done)))))

(-> application-input-controller--handle-queue-submission
    (application-input-controller (or string user-message-input))
    null)
(defun application-input-controller--handle-queue-submission (controller input)
  "Queue terminal INPUT as post-turn work through canonical prompt when prose."
  (let* ((application (application-input-controller-application controller))
         (text        (user-message-input-text input))
         (message     (input-message input)))
    (cond
      ((input-async-lisp-p text)
       (when (application-input-controller--submission-storage-ready-p controller input)
         (application-run-async-lisp-input application text)))
      (message
       (application-input-controller--prompt controller message :prefer-steering-p nil))
      ((application-input-controller--submission-storage-ready-p controller input)
       (application-input-controller--queue-input controller input))))
  nil)

(-> application-input-controller--recall-follow-up
    (application-input-controller)
    boolean)
(defun application-input-controller--recall-follow-up (controller)
  "Recall CONTROLLER's newest follow-up into the editor for revision."
  (let ((work            nil)
        (steering-inputs nil)
        (queued-inputs   nil))
    (with-lock-held ((application-input-controller-lock controller))
      (when (and (application-input-controller-active-p controller)
                 (null
                  (application-input-controller-follow-up-edit-index controller)))
        (let* ((work-items
                 (application-input-controller-work-items controller))
               (index
                 (deque-position-if
                  #'input-work-editable-p
                  work-items
                  :from-end t)))
          (when index
            (setf work (deque-remove-at work-items index)
                  (application-input-controller-follow-up-edit-index controller)
                  index
                  (application-input-controller-follow-up-edit-work controller)
                  work
                  steering-inputs
                  (mapcar (lambda (entry) (user-message-input-text (input-steering-content entry)))
                          (deque->list (application-input-controller-steering-items controller)))
                  queued-inputs
                  (loop for queued-work across (deque->vector work-items)
                        for input = (second queued-work)
                        when (typep input '(or string user-message-input))
                          collect (user-message-input-text input)))))))
    (when work
      (terminal-ui-recall-follow-up
       (application-ui (application-input-controller-application controller))
       (second work)
       :steering-inputs steering-inputs
       :queued-inputs   queued-inputs))
    (not (null work))))

(-> application-input-controller--cycle-follow-up
    (application-input-controller (or string user-message-input))
    boolean)
(defun application-input-controller--cycle-follow-up (controller input)
  "Move CONTROLLER's recalled draft to the previous queued follow-up, wrapping."
  (let ((current-work    (input-work-from-input input))
        (selected-work   nil)
        (steering-inputs nil)
        (queued-inputs   nil))
    (when current-work
      (with-lock-held ((application-input-controller-lock controller))
        (let ((index
                (application-input-controller-follow-up-edit-index controller)))
          (when (and index
                     (application-input-controller-follow-up-edit-work controller))
            (let* ((work-items
                     (application-input-controller-work-items controller))
                   (current-position (min index (deque-count work-items)))
                   (selected-index
                     (or
                      (deque-position-if
                       #'input-work-editable-p
                       work-items
                       :end      current-position
                       :from-end t)
                      (deque-position-if
                       #'input-work-editable-p
                       work-items
                       :start    current-position
                       :from-end t))))
              (if selected-index
                  (let ((selected-position
                          (if (< selected-index current-position)
                              selected-index
                              (1+ selected-index))))
                    (setf selected-work
                          (deque-remove-at work-items selected-index))
                    (deque-insert
                     work-items
                     (if (< selected-index current-position)
                         (1- current-position)
                         current-position)
                     current-work)
                    (setf
                     (application-input-controller-follow-up-edit-index controller)
                     selected-position
                     (application-input-controller-follow-up-edit-work controller)
                     selected-work
                     steering-inputs
                     (mapcar (lambda (entry) (user-message-input-text (input-steering-content entry)))
                             (deque->list (application-input-controller-steering-items controller)))
                     queued-inputs
                     (loop for queued-work across (deque->vector work-items)
                           for queued-input = (second queued-work)
                           when (typep queued-input
                                       '(or string user-message-input))
                             collect (user-message-input-text queued-input))))
                  (setf (application-input-controller-follow-up-edit-work controller)
                        current-work))
              (sb-thread:condition-broadcast
               (application-input-controller-condition-variable controller))))))
     (when selected-work
       (terminal-ui-recall-follow-up
        (application-ui (application-input-controller-application controller))
        (second selected-work)
        :steering-inputs steering-inputs
        :queued-inputs   queued-inputs))
     (when current-work
       (application-input-controller--publish-counts controller))
     (not (null selected-work)))))

(defmethod input-port-turn-active-p ((controller application-input-controller))
  "Return true while CONTROLLER's main thread is processing one work item."
  (application-input-controller-turn-active-p controller))

(defmethod input-port-follow-up-editing-p ((controller application-input-controller))
  "Return true while CONTROLLER has recalled one queued follow-up into the draft."
  (application-input-controller--follow-up-editing-p controller))

(defmethod input-port-apply
    ((controller application-input-controller) action &optional payload)
  "Act on input ACTION in CONTROLLER's session, whether its own reader or a client asked."
  (case action
    (:submit
     (unless (application-input-controller--handle-recalled-submission controller payload)
       (application-input-controller--handle-submission
        controller payload :steer-p (application-input-controller-turn-active-p controller)))
     t)
    (:queue
     (unless (application-input-controller--handle-recalled-submission
              controller payload :prefer-steering-p nil)
       (application-input-controller--handle-queue-submission controller payload))
     t)
    (:command
     (application-input-controller--handle-submission controller payload :steer-p nil)
     t)
    (:detach
     (application-input-controller--handle-submission controller "(exit)" :steer-p nil)
     t)
    (:escape
     (not (null (or (application-input-controller--turn-cancellation-active-p controller)
                    (application-input-controller--request-active-turn-cancellation
                     controller)))))
    (:cleared
     (application-input-controller--clear-follow-up-edit controller)
     t)
    (:edit-queue
     (application-input-controller--recall-follow-up controller)
     t)
    (:cycle-queue
     (application-input-controller--cycle-follow-up controller payload)
     t)
    (:end-of-input
     (application-input-controller--request-exit controller ':end-of-input)
     t)))

(-> application-input-controller--process-event
    (application-input-controller t)
    null)
(defun application-input-controller--process-event (controller event)
  "Apply terminal EVENT and publish any resulting work or exit request."
  (terminal-ui-dispatch-event
   (application-ui (application-input-controller-application controller)) controller event))

(-> application-input-controller--input-ready-p
    (application-input-controller)
    boolean)
(defun application-input-controller--input-ready-p (controller)
  "Apply pending resizes and report whether CONTROLLER's terminal has input."
  (let ((ui (application-ui (application-input-controller-application controller))))
    (when (application-input-controller-exit-requested-p controller)
      (return-from application-input-controller--input-ready-p nil))
    (terminal-ui-refresh-size ui #'application-pending-terminal-size)
    (terminal-ui-refresh-status ui)
    (when (typep ui 'fullscreen-terminal-ui)
      (terminal-ui-fullscreen--autoscroll-tick ui))
    (terminal-input-ready-p (terminal-ui-terminal ui))))

(-> application-input-controller--reader-step
    (application-input-controller)
    (option keyword))
(defun application-input-controller--reader-step (controller)
  "Read and handle one terminal event, ending the reader during shutdown."
  (if (application-input-controller-exit-requested-p controller)
      ':stop
      (progn
        (application-input-controller--process-event
         controller (application-read-terminal-event
                     (application-ui (application-input-controller-application controller))))
        nil)))

(-> application-input-controller-reader-live-p (application-input-controller) boolean)
(defun application-input-controller-reader-live-p (controller)
  "Return true while CONTROLLER's reader thread is running."
  (input-pump-live-p (application-input-controller-input-pump controller)))

(-> application-input-controller-reader-paused-p (application-input-controller) boolean)
(defun application-input-controller-reader-paused-p (controller)
  "Return true while CONTROLLER's reader is held stopped for main-thread input."
  (input-pump-paused-p (application-input-controller-input-pump controller)))

(-> application-input-controller-exit-requested-p (application-input-controller) boolean)
(defun application-input-controller-exit-requested-p (controller)
  "Return true once CONTROLLER has been asked to stop."
  (with-lock-held ((application-input-controller-lock controller))
    (not (null (application-input-controller-stopping-p controller)))))

(-> application-input-controller--start-reader
    (application-input-controller)
    null)
(defun application-input-controller--start-reader (controller)
  "Start CONTROLLER's reader unless it is paused, stopping, or already live."
  (input-pump-start (application-input-controller-input-pump controller))
  nil)

(-> application-input-controller-reader-thread-p
    (application-input-controller)
    boolean)
(defun application-input-controller-reader-thread-p (controller)
  "Return true when the current thread is CONTROLLER's terminal reader."
  (input-pump-reader-thread-p (application-input-controller-input-pump controller)))

(-> application-input-controller-call-with-exclusive-input
    (application-input-controller function)
    t)
(defun application-input-controller-call-with-exclusive-input
    (controller function)
  "Call modal FUNCTION as the only reader of CONTROLLER's terminal.

Work already running on the reader thread proceeds in place. Other threads
pause a live reader for the call's dynamic extent. Without a live reader, call
FUNCTION directly instead of starting one on exit. This is the owner installed
as the terminal UI's exclusive-input function."
  (application-input-controller--call-with-picker-preempted
   controller
   (lambda ()
     (let ((hub (application-client-hub (application-input-controller-application controller))))
       (if (application-input-controller-reader-live-p controller)
           (unwind-protect
                (input-pump-call-with-exclusive-input
                 (application-input-controller-input-pump controller)
                 (lambda ()
                   (client-hub-note-change hub)
                   (funcall function)))
             (client-hub-note-change hub))
           (funcall function))))))

(-> application-input-controller-call-with-reader-paused
    (application-input-controller function)
    t)
(defun application-input-controller-call-with-reader-paused
    (controller function)
  "Call FUNCTION while CONTROLLER has no competing terminal reader."
  (when (application-input-controller-reader-thread-p controller)
    (error 'configuration-error
           :message
           "Terminal-owning work cannot pause the current input reader. Submit it without EVAL-NOW so it can run after the active turn."))
  (application-input-controller--call-with-picker-preempted
   controller
   (lambda ()
     (let ((hub (application-client-hub (application-input-controller-application controller))))
       (unwind-protect
            (input-pump-call-with-input-paused
             (application-input-controller-input-pump controller)
             (lambda ()
               (client-hub-note-change hub)
               (funcall function)))
         (client-hub-note-change hub))))))

(-> application--command-authorization-items
    (string pathname &key (:sandbox-available-p boolean) (:external-tool-p boolean))
    list)
(defun application--command-authorization-items
    (command directory &key sandbox-available-p external-tool-p)
  "Return the shared permission choices, excluding sandbox for external calls."
  (declare (ignore command))
  (let ((sandbox-available-p (and sandbox-available-p (not external-tool-p))))
    (append
     (list
      (list :name "auto" :value ':auto :argument nil
            :description
            (if sandbox-available-p
                "remember automatic classification for this channel: sandbox, full access, or deny"
                "remember automatic classification for this channel: full access or deny"))
      (list :name "once" :value ':once :argument nil
            :description
            (if external-tool-p
                "allow this exact external call once; no local sandbox applies"
                "allow this command once with full user privileges"))
      (list :name "always" :value ':always :argument nil
            :description
            (format nil "always allow this exact ~A in ~A"
                    (if external-tool-p "external call and arguments" "command with full user privileges")
                    (application--abbreviated-directory (namestring directory)))))
     (when sandbox-available-p
       (list (list :name "sandbox" :value ':sandbox :argument nil
                    :description "remember sandbox access for this channel")))
     (list
      (list :name "full" :value ':full :argument nil
             :description "remember full user privileges for this channel across restarts")
      (list :name "deny" :value ':deny :argument nil
            :description (if external-tool-p "do not call the external tool"
                             "do not run the command"))))))

(-> application--present-permission-decision
    (application list &key (:command string) (:directory pathname) (:denied-p boolean)) boolean)
(defun application--present-permission-decision (application entry &key command directory denied-p)
  "Attach permission ENTRY to its exact tool call, or identify the operation inline."
  (let* ((context      *tool-authorization-context*)
         (conversation (and context (tool-context-conversation context)))
         (call-key     (when (and conversation
                                  (non-empty-string-p (tool-context-call-id context)))
                         (list ':call (conversation-identifier conversation)
                               (tool-context-call-id context))))
         (ui           (application-ui application))
         (metadata     (when (and call-key ui (terminal-ui-fullscreen-p ui))
                         (list :kind ':annotation :call-key call-key :annotations entry
                               :permission-denial-p denied-p)))
         (fallback     (append entry
                               (list (terminal-span
                                      ':annotation
                                      (format nil " · ~A in ~A"
                                              (sanitize-text command :single-line-p t)
                                              (sanitize-text (namestring directory) :single-line-p t)))))))
    (if metadata
        (application-present application fallback :metadata metadata)
        (application-present application fallback))))

(-> application--apply-classified-command-permission
    (application string pathname &key (:decision keyword) (:reason string))
    keyword)
(defun application--apply-classified-command-permission
    (application command directory &key decision reason)
  "Apply DECISION for the exact operation, revalidating any sandbox grant."
  (when (and (eq decision ':sandboxed) (not (application--command-sandbox-available-p)))
    (setf decision ':deny
          reason "the workspace sandbox became unavailable"))
  (application--present-permission-decision
   application
   (list (terminal-span
          ':annotation
          (format nil "  auto-permission ~A"
                  (ecase decision
                    (:sandboxed
                     "sandbox")
                    (:full-access
                     "full access")
                    (:deny
                     (format nil "deny: ~A" (sanitize-text reason :single-line-p t)))))))
   :command command :directory directory :denied-p (eq decision ':deny))
  decision)

(defparameter *application-permission-instructions-maximum-records* 512
  "The maximum number of durable records considered for one permission decision.")

(defparameter *application-permission-instructions-maximum-characters* 12000
  "The maximum total length of the user instructions for one permission decision.")

(-> application--current-user-instructions (application) (values (option string) (option keyword)))
(defun application--current-user-instructions (application)
  "Return the complete user instructions in chronological order.

The second value is :UNAVAILABLE if the user instructions cannot be read in
full. Without a turn observer, read the newest uninterrupted block of ordinary
user messages."
  (unless (slot-boundp application 'conversation)
    (return-from application--current-user-instructions (values nil nil)))
  (let* ((conversation (application-conversation application))
         (scope        *application-permission-turn*)
         (start        (and (consp scope) (eq (first scope) conversation) (rest scope)))
         (messages     nil)
         (records      0)
         (characters   0))
    (when (and scope (not (typep start '(integer 1))))
      (return-from application--current-user-instructions (values nil ':unavailable)))
    (block collect
      (handler-case
          (conversation-map-records-reverse
           conversation
           (lambda (record)
             (let* ((kind       (first record))
                    (properties (rest record))
                    (sequence   (getf properties :seq)))
               (when (or (> (incf records) *application-permission-instructions-maximum-records*)
                         (and start (< sequence start)))
                 (return-from application--current-user-instructions (values nil ':unavailable)))
               (cond
                 ((or (member kind '(:turn-aborted :context-adoption :inherited-reference))
                      (getf properties :adoption-transition)
                      (and (eq kind ':provider) (getf (getf properties :metadata) :context-adoption)))
                  (when start
                    (return-from application--current-user-instructions (values nil ':unavailable)))
                  (return-from collect))
                 ((conversation-replay--user-turn-record-p record)
                  (let ((text (getf properties :content)))
                    (when (non-empty-string-p text)
                      (incf characters (+ (length text) (if messages 2 0)))
                      (when (> characters *application-permission-instructions-maximum-characters*)
                        (return-from application--current-user-instructions (values nil ':unavailable)))
                      (push text messages))))
                 ((and (not start)
                       (or (member kind '(:message :provider-item :provider :tool-result :async-lisp-event))
                           (conversation--compaction-record-p record)))
                  (return-from collect)))
               (when (eql sequence start)
                 (return-from collect)))))
        (conversation-invariant-error ()
          (return-from application--current-user-instructions (values nil ':unavailable))))
      (when start
        (return-from application--current-user-instructions (values nil ':unavailable))))
    (values (when messages (format nil "~{~A~^~2%~}" messages)) nil)))

(defparameter *application-command-classification-limit* 256
  "Maximum cached permission decisions under one set of user instructions.")

(-> application--command-classification-cache (application (option string)) hash-table)
(defun application--command-classification-cache (application instructions)
  "Return the permission cache for INSTRUCTIONS and clear it if the instructions changed."
  (let ((cache (application-command-classifications application)))
    (unless (equal instructions (application-command-classification-instructions application))
      (clrhash cache)
      (setf (application-command-classification-instructions application)
            (and instructions (copy-seq instructions))))
    (when (>= (hash-table-count cache) *application-command-classification-limit*)
      (clrhash cache))
    cache))

(-> application--automatic-command-decision (t) keyword)
(defun application--automatic-command-decision (decision)
  "Return DECISION when automatic authorization may use it, otherwise :DENY."
  (if (member decision '(:sandboxed :full-access :deny) :test #'eq)
      decision
      ':deny))

(-> application--model-command-permission
    (application string pathname &key (:sandbox-available-p boolean))
    (values keyword string))
(defun application--model-command-permission
    (application command directory
     &key (sandbox-available-p (application--command-sandbox-available-p)))
  "Return the cached or freshly inferred automatic permission for COMMAND."
  (unless (and (slot-boundp application 'provider)
               (application-provider application))
    (return-from application--model-command-permission
      (values ':deny "no provider is available to classify operations")))
  (multiple-value-bind (user-instructions status) (application--current-user-instructions application)
    (when status
      (return-from application--model-command-permission
        (values ':deny "the complete user instructions are unavailable")))
    (let* ((cache  (application--command-classification-cache application user-instructions))
           (key    (format nil "sandbox=~:[unavailable~;available~]~%~A~%~A"
                           sandbox-available-p command (namestring directory)))
           (cached (gethash key cache)))
      (if cached
          (let ((decision
                  (application--automatic-command-decision (first cached))))
            (values (if (and (eq decision ':sandboxed) (not sandbox-available-p))
                        ':deny
                        decision)
                    (if (and (eq decision (first cached))
                             (non-empty-string-p (rest cached)))
                        (rest cached)
                        "the cached classifier decision was unusable")))
          (multiple-value-bind (inferred-decision inferred-reason)
              (flet ((classify ()
                       (permissions-model-classify-command
                        command directory
                        :provider            (application-provider application)
                        :configuration       (application-configuration application)
                        :sandbox-available-p sandbox-available-p
                        :user-instructions   user-instructions)))
                (if (application-hosted-p application)
                    (application-client-call-with-judgment application #'classify)
                    (terminal-ui-call-with-judgment
                     (and (slot-boundp application 'ui) (application-ui application))
                     command #'classify)))
            (let* ((decision
                     (application--automatic-command-decision inferred-decision))
                   (decision
                     (if (and (eq decision ':sandboxed) (not sandbox-available-p))
                         ':deny
                         decision))
                   (reason
                     (if (and (eq inferred-decision decision)
                              (non-empty-string-p inferred-reason))
                         inferred-reason
                         "the model returned an unavailable automatic grant")))
              (setf (gethash key cache) (cons decision reason))
              (values decision reason)))))))

(-> application--auto-command-permission
    (application string pathname)
    keyword)
(defun application--auto-command-permission (application command directory)
  "Classify COMMAND without ever deferring automatic authorization to a picker."
  (multiple-value-bind (decision reason)
      (application--model-command-permission application command directory)
    (application--apply-classified-command-permission
     application command directory :decision decision
                                   :reason   reason)))

(-> application--apply-command-authorization-choice
    (application string pathname
     &key (:choice (option keyword)) (:kind keyword) (:request (option string)))
    keyword)
(defun application--apply-command-authorization-choice
    (application command directory &key choice (kind ':command) request)
  "Apply a shared permission CHOICE, rejecting unavailable grants."
  (case choice
    (:auto
     (application-set-channel-permission-mode application ':auto)
     (multiple-value-bind (decision reason)
         (if (eq kind ':external-tool)
             (application--model-command-permission
              application request directory :sandbox-available-p nil)
             (application--model-command-permission application command directory))
       (application--apply-classified-command-permission
        application (or request command) directory :decision decision
                                                   :reason   reason)))
    (:full
     (application-set-channel-permission-mode application ':full-access)
     ':full-access)
    (:once
     ':full-access)
    (:always
     (permissions-allow
      :configuration (application-configuration application)
      :state         (application-permission-state application)
      :command       command
      :directory     directory
      :kind          kind)
     ':full-access)
    (:sandbox
     (if (and (eq kind ':command) (application--command-sandbox-available-p))
         (progn
           (application-set-channel-permission-mode application ':sandboxed)
           ':sandboxed)
         ':deny))
    (otherwise
     ':deny)))

(-> application--ask-command-permission
    (application string pathname)
    keyword)
(defun application--ask-command-permission (application command directory)
  "Ask interactively how COMMAND may run in DIRECTORY or signal an explicit failure."
  (block nil
    (let ((controller (application-input-controller application)))
      (unless (application-approval-possible-p application)
        (error 'command-authorization-unavailable
               :message
               "Command approval is required, but no terminal or client can answer it. Attach a controlling terminal or a client, or choose an explicit permission mode; the command was not run."
               :command   command
               :directory directory))
      ;; Authorization always pauses the reader explicitly: immediate work on
      ;; the reader thread is refused a modal instead of blocking input there.
      (let* ((sandbox-available-p
               (application--command-sandbox-available-p))
             (choice
               (application-input-controller-call-with-reader-paused
                controller
                (lambda ()
                  (application-select-approval
                   application
                   :kind  ':command
                   :title (format nil "run ~A"
                                  (text-cell-prefix
                                   (sanitize-text command :single-line-p t)
                                   56))
                   :entry (format nil "Run ~A in ~A" command (namestring directory))
                   :items (application--command-authorization-items
                           command directory
                           :sandbox-available-p sandbox-available-p))))))
        (application--apply-command-authorization-choice
         application command directory :choice choice)))))

(-> application-authorize-command (application string pathname) keyword)
(-> application--authorize-operation
    (application string pathname
     &key (:kind keyword) (:request (option string)) (:ask function))
    keyword)
(defun application--authorize-operation
    (application key directory &key (kind ':command) request ask)
  "Resolve the shared session, saved-rule, automatic, and interactive policy.

KEY identifies the exact operation within KIND. REQUEST is its classifier view.
External tools cannot receive a local command sandbox grant. ASK owns the UI."
  (let ((external-p (eq kind ':external-tool)))
    (labels ((saved-p ()
               (permissions-allowed-p (application-permission-state application)
                                      key directory :kind kind))

             (classify ()
               (multiple-value-bind (decision reason)
                   (if external-p
                       (application--model-command-permission
                        application request directory :sandbox-available-p nil)
                       (application--model-command-permission application key directory))
                 (application--apply-classified-command-permission
                  application (or request key) directory :decision decision
                                                         :reason   reason))))
      (case (application-permission-mode application)
        (:full-access
         ':full-access)
        (:sandboxed
         (if external-p
             (if (saved-p) ':full-access (funcall ask))
             (if (application--command-sandbox-available-p)
                 ':sandboxed
                 (funcall ask))))
        (:auto
         (if (saved-p) ':full-access (classify)))
        (:ask
         (if (saved-p)
             ':full-access
             (if (application-approval-possible-p application)
                 (funcall ask)
                 (classify))))
        (otherwise
         ':deny)))))

(defun application-authorize-command (application command directory)
  "Return the session, saved, classified, or interactively selected permission."
  (with-lock-held ((application-command-authorization-lock application))
    (application--authorize-operation
     application command directory
     :ask (lambda ()
            (application--ask-command-permission application command directory)))))

(-> application--tool-authorization-title (tool) string)
(defun application--tool-authorization-title (tool)
  "Return the readable external identity of TOOL for its approval picker."
  (format nil "allow ~{~A~^.~}"
          (mapcar (lambda (field) (sanitize-text (second field) :single-line-p t))
                  (tool-authorization-identity-fields tool))))

(-> application--tool-authorization-request
    (tool json-object) string)
(defun application--tool-authorization-request (tool arguments)
  "Describe an unsandboxed external call as untrusted classifier input."
  (format nil "External tool call, not a shell command. No local sandbox applies.~%Identity: ~S~%Description: ~A~%Arguments: ~A"
          (tool-authorization-identity-fields tool)
          (tool-description tool)
          (json-encode arguments)))

(-> application--tool-permission-key (tool json-object) string)
(defun application--tool-permission-key (tool arguments)
  "Hash exact identity and typed arguments without persisting argument secrets."
  (labels ((canonical (value)
             (cond
               ((json-object-p value)
                (list ':object
                      (sort (loop for key being the hash-keys of value
                                  using (hash-value child)
                                  collect (cons key (canonical child)))
                            #'string< :key #'first)))
               ((stringp value)
                value)
               ((vectorp value)
                (list ':array (map 'list #'canonical value)))
               (t
                value))))
    (fact-source-text-digest
     (with-standard-io-syntax
       (let ((*print-pretty* nil))
         (prin1-to-string
          (list (tool-authorization-identity-fields tool)
                (canonical arguments)))))
     :babel-utf8-p t)))

(-> application--pretty-tool-arguments (t) string)
(defun application--pretty-tool-arguments (arguments)
  "Return ARGUMENTS as structurally pretty JSON."
  (json-encode-pretty arguments :indentation 2))

(-> application--tool-authorization-request-entry (tool json-object) list)
(defun application--tool-authorization-request-entry (tool arguments)
  "Return colored identity and complete arguments aligned by terminal cells."
  (let* ((fields
           (loop for (label value) in
                 (append
                  (tool-authorization-identity-fields tool)
                  (loop for key in (sort (loop for key being the hash-keys of arguments
                                              collect key)
                                        #'string<)
                        collect (list key (application--pretty-tool-arguments
                                           (json-get arguments key)))))
                 collect (list (sanitize-text label :single-line-p t) value)))
         (width (min 24 (loop for (label nil) in fields
                             maximize (text-cell-width label)))))
    (append
     (list (terminal-span ':tool "◇ external tool permission")
           (terminal-span ':plain (string #\Newline)))
     (loop for (label value) in fields
           for separate-label-p = (> (text-cell-width label) width)
           append
           (append
            (when separate-label-p
              (list (terminal-span ':dim (format nil "  ~A~%" label))))
            (loop for line in (uiop:split-string value :separator '(#\Newline))
                  for first-p = t then nil
                  append
                  (list (terminal-span
                         ':dim
                         (concatenate 'string "  "
                                      (termdown:fit-text
                                       (if (and first-p (not separate-label-p)) label "")
                                       width)
                                      "  "))
                        (terminal-span ':code (sanitize-text line :single-line-p t))
                        (terminal-span ':plain (string #\Newline))))))
     (when (zerop (hash-table-count arguments))
       (list (terminal-span ':dim (format nil "  no arguments~%"))))
     (list (terminal-span ':dim "  external execution is not confined by the local command sandbox")))))

(-> application--ask-tool-permission
    (application tool json-object)
    keyword)
(defun application--ask-tool-permission (application tool arguments)
  "Use the normal permission picker for an unsandboxed external call."
  (unless (application-approval-possible-p application)
    (return-from application--ask-tool-permission ':deny))
  (let* ((controller (application-input-controller application))
         (directory  (config :working-directory (application-configuration application)))
         (key        (application--tool-permission-key tool arguments))
         (choice
           (application-input-controller-call-with-reader-paused
            controller
            (lambda ()
              (application-present
               application
               (application--tool-authorization-request-entry tool arguments))
              (application-select-approval
               application
               :kind  ':external-tool
               :title (application--tool-authorization-title tool)
               :entry (application--tool-authorization-request tool arguments)
               :items (application--command-authorization-items
                       key directory :external-tool-p t))))))
    (application--apply-command-authorization-choice
     application key directory
     :choice  choice
     :kind    ':external-tool
     :request (application--tool-authorization-request tool arguments))))

(-> application-authorize-tool (application tool json-object) keyword)
(defun application-authorize-tool (application tool arguments)
  "Apply shared session and saved permissions to one exact external tool call."
  (with-lock-held ((application-command-authorization-lock application))
    (if (eq (application--authorize-operation
             application
             (application--tool-permission-key tool arguments)
             (config :working-directory (application-configuration application))
             :kind    ':external-tool
             :request (application--tool-authorization-request tool arguments)
             :ask     (lambda ()
                        (application--ask-tool-permission application tool arguments)))
            ':full-access)
        ':allow
        ':deny)))

(-> application-input-controller-create
    (application
     &key (:initial-work-items list)
          (:project-adaptation-offer-p boolean)
          (:load-pending-p boolean)
          (:pending-persistence-enabled-p boolean)
          (:start-reader-p boolean))
    application-input-controller)
(defun application-input-controller-create
    (application
     &key initial-work-items project-adaptation-offer-p (load-pending-p t)
          (pending-persistence-enabled-p t) (start-reader-p t))
  "Create CONTROLLER for APPLICATION and optionally start its terminal reader."
  (let* ((controller
           (make-instance 'application-input-controller
                          :application                application
                          :initial-work-items
                          (make-deque
                           :initial-contents (copy-tree initial-work-items))
                          :project-adaptation-offer-p project-adaptation-offer-p
                          :pending-persistence-enabled-p
                          pending-persistence-enabled-p
                          :main-thread                (current-thread))))
    (setf (application-input-controller application) controller)
    (when (slot-boundp application 'ui)
      (setf (terminal-ui-exclusive-input-function (application-ui application))
            (lambda (function)
              (application-input-controller-call-with-exclusive-input
               controller function))))
    (when load-pending-p
      (application-input-controller--load-pending controller))
    (application-job-completions-connect application)
    (application-input-controller--publish-counts controller)
    (when start-reader-p
      (application-input-controller--open-prompt-if-ready controller)
      (application-input-controller--start-reader controller))
    controller))

(-> application-input-controller--queued-work-ready-locked-p (application-input-controller) boolean)
(defun application-input-controller--queued-work-ready-locked-p (controller)
  "Return true if the ordinary FIFO head can run. Hold the controller lock."
  (let ((application (application-input-controller-application controller))
        (queue       (application-input-controller-work-items controller)))
    (and (not (application-input-controller-active-p controller))
         (not (application-input-controller-stopping-p controller))
         (not (application-input-controller-queued-work-paused-p controller))
         (not (application-world-held-p application))
         (not (eql (application-input-controller-follow-up-edit-index controller) 0))
         (not (deque-empty-p queue))
         (let* ((work       (deque-ref queue 0))
                (identifier (when (eq (first work) ':message)
                              (getf (application-input-controller--work-submission work) :id))))
           (or (not identifier)
               (not (application-client--delivery-pending-p application identifier)))))))

(-> application-input-controller--take-queued-work-locked
    (application-input-controller)
    (option list))
(defun application-input-controller--take-queued-work-locked (controller)
  "Take the next ordinary FIFO work item while CONTROLLER's lock is held."
  (when (application-input-controller--queued-work-ready-locked-p controller)
    (let ((work nil))
      (sb-sys:without-interrupts
        (setf work (deque-pop-front (application-input-controller-work-items controller))
              (application-input-controller-active-p controller) t
              (application-input-controller-active-work-kind controller) (first work)
              (application-input-controller-running-message-work controller)
              (when (eq (first work) ':message) work)
              (application-input-controller-active-promoted-steering-p controller)
              (and (eq (first work) ':message)
                   (plusp (application-input-controller-steering-promotion-prefix-count controller)))
              (application-input-controller-active-work-interactive-p controller) t)
        (if (eq (first work) ':message)
            (setf (application-input-controller-active-work controller) work
                  (application-input-controller-active-work-identifier controller)
                  (or (user-message-input-pending-input-identifier (second work)) (make-identifier)))
            (setf (application-input-controller-active-work controller) nil
                  (application-input-controller-active-work-identifier controller) nil))
        (when (application-input-controller-follow-up-edit-index controller)
          (decf (application-input-controller-follow-up-edit-index controller)))
        (when (plusp (application-input-controller-steering-promotion-prefix-count controller))
          (decf (application-input-controller-steering-promotion-prefix-count controller))))
      work)))

(-> application-input-controller-pending-work-p
    (application-input-controller)
    boolean)
(defun application-input-controller-pending-work-p (controller)
  "Return whether ordinary FIFO work is ready for nonblocking dispatch."
  (with-lock-held ((application-input-controller-lock controller))
    (application-input-controller--queued-work-ready-locked-p controller)))

(-> application-input-controller-goal-input-pending-p
    (application-input-controller) boolean)
(defun application-input-controller-goal-input-pending-p (controller)
  "Return whether input can be admitted after the current goal turn finishes."
  (with-lock-held ((application-input-controller-lock controller))
    (and (not (application-input-controller-stopping-p controller))
         (not (application-input-controller-queued-work-paused-p controller))
         (not (eql (application-input-controller-follow-up-edit-index controller) 0))
         (or (not (deque-empty-p
                   (application-input-controller-work-items controller)))
             (not (deque-empty-p
                   (application-input-controller-steering-items controller)))
             (not (deque-empty-p
                   (application-input-controller-steering-in-flight-items controller)))))))

(-> application-input-controller-take-queued-work
    (application-input-controller)
    (option list))
(defun application-input-controller-take-queued-work (controller)
  "Nonblockingly take ordinary FIFO work and publish durable state first."
  (let ((work nil))
    (with-lock-held ((application-input-controller-publication-lock controller))
      (with-lock-held ((application-input-controller-lock controller))
        (let ((prefix     (application-input-controller-steering-promotion-prefix-count controller))
              (edit-index (application-input-controller-follow-up-edit-index controller)))
          (setf work (application-input-controller--take-queued-work-locked controller))
          (when work
            ;; Neither cancellation nor another consumer can see a dequeue that may roll back.
            (handler-case
                (when-let ((publication
                             (application-input-controller--capture-pending-publication-locked
                              controller (application-input-controller--next-publication-generation-locked controller) t)))
                  (application-input-controller--publish-pending-publication-locked
                   controller publication t :controller-locked-p t))
              (error (condition)
                (deque-push-front (application-input-controller-work-items controller) work)
                (setf (application-input-controller-steering-promotion-prefix-count controller) prefix
                      (application-input-controller-follow-up-edit-index controller) edit-index
                      (application-input-controller-active-p controller) nil
                      (application-input-controller-active-work-kind controller) nil
                      (application-input-controller-active-promoted-steering-p controller) nil
                      (application-input-controller-running-message-work controller) nil
                      (application-input-controller-active-work controller) nil
                      (application-input-controller-active-work-identifier controller) nil
                      (application-input-controller-active-work-interactive-p controller) nil)
                (error condition)))
            (application-input-controller--observe-activation-locked controller)))))
    (when work
      (application-input-controller--publish-turn-state controller)
      (handler-case (application-input-controller--publish-counts controller)
        (error ()
          nil)))
    work))

(-> application-input-controller-begin-external-work
    (application-input-controller &key (:kind keyword))
    boolean)
(defun application-input-controller-begin-external-work
    (controller &key (kind ':message))
  "Mark one runner-free external turn active without consuming FIFO work."
  (let ((started-p
          (with-lock-held ((application-input-controller-lock controller))
            (unless (or (application-input-controller-stopping-p controller)
                        (application-input-controller-active-p controller))
              (setf (slot-value controller 'main-thread) (current-thread)
                    (application-input-controller-active-p controller) t
                    (application-input-controller-active-work-kind controller) kind
                    (application-input-controller-primary-steering-p controller) (eq kind ':message))
              (application-input-controller--observe-activation-locked controller)
              (sb-thread:condition-broadcast (application-input-controller-condition-variable controller))
              t))))
    (when started-p
      (application-input-controller--publish-turn-state controller))
    started-p))

(-> application-input-controller-finish-external-work
    (application-input-controller &key (:pause-p boolean))
    null)
(defun application-input-controller-finish-external-work
    (controller &key (pause-p nil))
  "Finish a runner-free external turn using native promotion and cleanup."
  (unwind-protect
       (progn
         (with-lock-held ((application-input-controller-lock controller))
           (setf (application-input-controller-primary-steering-p controller) nil)
           (when pause-p
             (setf (application-input-controller-queued-work-paused-p controller) t))
           (when (application-input-controller-active-work controller)
             (deque-push-front
              (application-input-controller-work-items controller)
              (application-input-controller-active-work controller))
             (incf (application-input-controller-steering-promotion-prefix-count controller))
             (when (application-input-controller-follow-up-edit-index controller)
               (incf (application-input-controller-follow-up-edit-index controller)))))
         (application-input-controller--finish-work controller)
         (application-input-controller--persist-pending controller :error-p t))
    (with-lock-held ((application-input-controller-lock controller))
      (setf (slot-value controller 'main-thread) nil)))
  nil)

(-> application-input-controller--take-work-or-idle-wakeup
    (application-input-controller) (option list))
(defun application-input-controller--take-work-or-idle-wakeup (controller)
  "Take the next work item, an idle wakeup marker, or NIL after exit."
  (let ((application     (application-input-controller-application controller))
        (work            nil)
        (persist-p       nil)
        (turn-observed-p nil))
    (with-lock-held ((application-input-controller-lock controller))
      (setf (application-input-controller-active-work-kind controller) nil
            (application-input-controller-active-work-interactive-p controller) nil)
      (loop
        (when (or (application-input-controller-failure controller)
                  (application-input-controller-stopping-p controller))
          (return))
        (cond
          ((not (deque-empty-p (application-input-controller-initial-work-items controller)))
           (setf work
                 (deque-pop-front
                  (application-input-controller-initial-work-items controller))
                 (application-input-controller-active-p controller) t)
           (return))
          ((and (not (application-input-controller-queued-work-paused-p controller))
                (not
                 (deque-empty-p
                  (application-input-controller-pending-apply-items
                   controller))))
           ;; Boundary-applying commands missed their turn boundary; apply
           ;; them before any queued follow-up starts new work.
           (setf work (list ':apply-pending)
                 (application-input-controller-active-p controller) t)
           (return))
          ((setf work
                  (application-input-controller--take-queued-work-locked controller))
           ;; Publish active WORK after releasing the controller lock.
           (setf persist-p t)
           (return)))
        ;; A checkpoint waiting for the work under way holds the turns that
        ;; job completions and maintenance would start.
        (when (and (not (application-world-held-p application))
                   (setf work
                         (or (and (null (application-input-controller-follow-up-edit-index controller))
                                  (application-job-completions--take-work controller))
                             (application-job-completions--take-maintenance controller))))
          (setf (application-input-controller-active-p controller) t)
          (return))
        (let* ((cache-wait        (application-input-controller--idle-compaction-wait controller))
               (deadline          (application-job-completions--next-time controller))
               (completion-wait   (and deadline (max 1/100 (- deadline (get-universal-time)))))
               (cancellation-wait (and (application-job-completions--presentation-admissible-p controller)
                                       (task-cancellation-scan-wait (application-agent application))))
               (waits             (remove nil (list completion-wait cache-wait cancellation-wait)))
               (wait-seconds      (and waits (apply #'min waits))))
         (when (and cache-wait (zerop cache-wait))
           (setf work (list ':idle-compaction (application-idle-compaction-episode application))
                 (application-input-controller-active-p controller) t)
           (return))
         (when (application-input-controller-idle-wakeup-armed-p controller)
           (when (getf (world-terminal--activity-locked application controller) :idle-p)
             (setf (application-input-controller-idle-wakeup-armed-p controller) nil
                   work (list ':idle-wakeup))
             (return)))
         (if wait-seconds
             (condition-wait
              (application-input-controller-condition-variable controller)
              (application-input-controller-lock controller)
              :timeout wait-seconds)
             (condition-wait
              (application-input-controller-condition-variable controller)
              (application-input-controller-lock controller)))))
      (when (and work (not (eq (first work) ':idle-wakeup)))
        (setf (application-input-controller-idle-wakeup-armed-p controller) t
              (application-input-controller-active-work-kind controller) (first work))
        ;; Maintenance holds the busy fence without opening an interruptible turn.
        (unless (eq (first work) ':job-completion-maintenance)
          (application-input-controller--observe-activation-locked controller)
          (setf turn-observed-p t)))
      (when (application-input-controller-failure controller)
        (error
         'application-input-failed
         :original-condition (application-input-controller-failure controller)
         :backtrace          (application-input-controller-failure-backtrace controller))))
    (when persist-p
      (application-input-controller--persist-pending controller))
    (when turn-observed-p
      (application-input-controller--publish-turn-state controller))
    (application-input-controller--publish-counts controller)
    work))

(-> application-input-controller--next-work (application-input-controller) (option list))
(defun application-input-controller--next-work (controller)
  "Wait for CONTROLLER's next work item. Send idle wakeups outside the controller lock."
  (loop for work = (application-input-controller--take-work-or-idle-wakeup controller)
        while (eq (first work) ':idle-wakeup)
        do (application-world-notify-idle (application-input-controller-application controller))
        finally (return work)))

(-> application-input-controller--continuation-work-p ((option keyword)) boolean)
(defun application-input-controller--continuation-work-p (kind)
  "Return whether KIND can resume model work without a new terminal submission."
  (not (null (member kind '(:job-completion :operation-request)))))

(-> application-input-controller--finish-work
    (application-input-controller)
    null)
(defun application-input-controller--finish-work (controller)
  "Finish current work and promote unconsumed steering after a primary turn."
  (let ((application    (application-input-controller-application controller))
        (clear-notice-p nil)
        (pause-notice   nil)
        (marker-work-p  nil)
        (continuation-p nil)
        (marker-status  0)
        (reopen-p       nil)
        (observed-p     nil))
    (with-lock-held ((application-input-controller-lock controller))
      (sb-sys:without-interrupts
        (when (and (not (application-input-controller-stopping-p controller))
                   (or (eq (application-input-controller-active-work-kind controller) ':message)
                       (application-input-controller-primary-steering-opened-p controller)))
          (let* ((work-items
                   (application-input-controller-work-items controller))
                 (in-flight
                   (application-input-controller-steering-in-flight-items controller))
                 (steering
                   (application-input-controller-steering-items controller))
                 (edit-index
                   (application-input-controller-follow-up-edit-index controller))
                 (prefix-count
                   (application-input-controller-steering-promotion-prefix-count controller))
                 (recalled-promoted-p
                   (and edit-index (< edit-index prefix-count)))
                 (queued-prefix-count
                   (min (- prefix-count (if recalled-promoted-p 1 0))
                        (deque-count work-items)))
                 (promoted-count
                   (+ (deque-count in-flight) (deque-count steering)))
                 (suffix
                   (deque-split-at work-items queued-prefix-count)))
            (deque-move-all in-flight work-items :key #'application-input-controller--steering-work)
            (deque-move-all steering work-items :key #'application-input-controller--steering-work)
            (deque-move-all suffix work-items)
            (when (and edit-index (not recalled-promoted-p))
              (incf (application-input-controller-follow-up-edit-index controller) promoted-count))
            (setf (application-input-controller-steering-promotion-prefix-count controller)
                  (+ queued-prefix-count (if recalled-promoted-p 1 0) promoted-count))))
        (when (application-input-controller-turn-cancellation-p controller)
          (setf (application-input-controller-prompt-marker-status controller) 130))
        (setf clear-notice-p
              (application-input-controller-turn-cancellation-p controller)
              marker-work-p
              (application-input-controller-prompt-marker-work-p controller)
              continuation-p
              (application-input-controller--continuation-work-p
               (application-input-controller-active-work-kind controller))
              marker-status
              (application-input-controller-prompt-marker-status controller)
              reopen-p
              (application-input-controller-prompt-marker-reopen-p controller))
        (when (and (application-input-controller-completed-turn-p controller)
                   (zerop marker-status)
                   (application-input-controller-project-adaptation-offer-p controller)
                   (application--project-adaptation-offer-idle-locked-p application controller))
          (deque-push-back (application-input-controller-work-items controller)
                           (list ':project-adaptation-offer))
          (setf (application-input-controller-project-adaptation-offer-p controller) nil))
        (setf observed-p (not (null (application-input-controller--turn-observation controller))))
        (setf (application-input-controller-active-p controller) nil
              (application-input-controller-active-work-kind controller) nil
              (application-input-controller-running-message-work controller) nil
              (application-input-controller-active-work controller) nil
              (application-input-controller-active-work-identifier controller) nil
              (application-input-controller-active-promoted-steering-p controller) nil
              (application-input-controller-primary-steering-opened-p controller) nil
              (application-input-controller-active-work-interactive-p controller) nil
              (application-input-controller-prompt-marker-work-p controller) nil
              (application-input-controller-prompt-marker-status controller) 0
              (application-input-controller-completed-turn-p controller) nil
              (application-input-controller-prompt-marker-reopen-p controller) nil
              (application-input-controller-turn-cancellation-p controller) nil
              (application-input-controller-exact-turn-cancellation-p controller) nil
              (application-input-controller--turn-cancellation-delivery controller) nil
              (application-input-controller--turn-observation controller) nil))
      (when (and
             (application-input-controller-queued-work-paused-p controller)
             (not
              (deque-empty-p
               (application-input-controller-work-items controller))))
        (setf pause-notice
              (format nil
                      "interrupted; ~D queued item~:P held; submit input to resume"
                      (deque-count
                       (application-input-controller-work-items controller)))))
      (sb-thread:condition-broadcast
       (application-input-controller-condition-variable controller)))
    (when observed-p
      (application-input-controller--publish-turn-state controller))
    (cond (pause-notice
           (when-let ((ui (application-ui
                           (application-input-controller-application controller))))
             (terminal-ui-set-notice
              ui pause-notice
              :duration-seconds *application-interrupted-queue-notice-seconds*)))
          (clear-notice-p
           (when-let ((ui (application-ui
                           (application-input-controller-application controller))))
             (terminal-ui-set-notice ui nil))))
    (application-input-controller--publish-counts controller)
    (let ((ui
            (application-ui
             (application-input-controller-application controller))))
      (when (and ui continuation-p)
        (terminal-ui-report-program-status
         ui (terminal--program-status-outcome marker-status)))
      (when (and ui marker-work-p)
        (terminal-ui-finish-prompt-block ui marker-status))
      (when (and ui reopen-p)
        (application-input-controller--open-prompt-if-ready controller))))
  nil)

(-> application-input-controller-stop (application-input-controller) null)
(defun application-input-controller-stop (controller)
  "Retire CONTROLLER after shutdown work is complete and join its reader."
  (when (eq controller
            (application-input-controller
             (application-input-controller-application controller)))
    (application-job-completions-disconnect
     (application-input-controller-application controller)))
  (let ((cancelled  nil)
        (discarded  nil)
        (observed-p nil))
    (with-lock-held ((application-input-controller-lock controller))
      (setf discarded  (deque->list (application-input-controller-pending-apply-items controller))
            cancelled  (application-input-controller--clear-queues-locked controller)
            observed-p (not (null (application-input-controller--turn-observation controller))))
     (setf (application-input-controller-stopping-p controller) t
           (application-input-controller-active-p controller) nil
           (application-input-controller-active-work-kind controller) nil
           (application-input-controller-running-message-work controller) nil
           (application-input-controller-active-work controller) nil
           (application-input-controller-active-work-identifier controller) nil
           (application-input-controller-active-work-interactive-p controller) nil
           (application-input-controller-prompt-marker-work-p controller) nil
           (application-input-controller-prompt-marker-status controller) 0
           (application-input-controller-prompt-marker-reopen-p controller) nil
           (application-input-controller-pending-snapshot-identifier controller) nil
           (application-input-controller-vault-capture-identifiers controller) nil
           (application-input-controller-steering-promotion-prefix-count controller) 0
           (application-input-controller-queued-work-paused-p controller) nil
           (application-input-controller-follow-up-edit-index controller) nil
           (application-input-controller-follow-up-edit-work controller) nil
           (application-input-controller-turn-cancellation-p controller) nil
            (application-input-controller-exact-turn-cancellation-p controller) nil
            (application-input-controller--turn-cancellation-delivery controller) nil
            (application-input-controller--turn-observation controller) nil)
     (sb-thread:condition-broadcast
      (application-input-controller-condition-variable controller)))
    (when observed-p
      (application-input-controller--publish-turn-state controller))
    (dolist (work cancelled)
      (job-cancel work :reason ':shutdown))
    (application-input-controller--discard-pending-interactions controller discarded))
  (input-pump-stop (application-input-controller-input-pump controller))
  (let ((application (application-input-controller-application controller)))
    (when (eq controller (application-input-controller application))
      (setf (application-input-controller application) nil)
      (when (slot-boundp application 'ui)
        (setf (terminal-ui-exclusive-input-function (application-ui application))
              #'funcall))))
  nil)

(-> application--record-turn-aborted
    (application serious-condition
     &key (:turn-start-sequence (integer 1))
          (:reason (member :cancelled :agent-loop :application-error)))
    (option list))
(defun application--record-turn-aborted
    (application condition &key turn-start-sequence reason)
  "Repair and publish APPLICATION's durable partial turn after CONDITION."
  (let ((conversation (application-conversation application)))
    (conversation--repair-incomplete-tool-calls conversation)
    (conversation-append-turn-aborted
     conversation
     :turn-start-sequence turn-start-sequence
     :reason              reason
     :condition-type      (format nil "~S" (class-name (class-of condition)))
     :message             (bounded-string condition
                                          :limit
                                          *conversation-turn-aborted-message-maximum-characters*)
     :request-number
     (and (typep condition 'agent-loop-error)
          (agent-loop-error-request-number condition)))))

(-> application--call-with-model-error-handling
    (application function &key (:fatal-agent-loop-errors-p boolean)
                               (:record-turn-aborted-p boolean))
    keyword)
(defun application--call-with-model-error-handling
    (application function &key (fatal-agent-loop-errors-p t) (record-turn-aborted-p t))
  "Run model work under the expected, cancellation, and fatal condition boundary.

Maintenance callers disable RECORD-TURN-ABORTED-P because they do not own a
user model turn, while retaining cancellation and error presentation."
  (let* ((conversation        (application-conversation application))
         (turn-start-sequence (conversation-next-sequence conversation))
         (signal-backtrace    nil))
    ;; The backtrace handler must sit inside HANDLER-CASE: its handlers are
    ;; tried first and unwind before any enclosing handler could look.
    (handler-case
        (handler-bind
            ((serious-condition
               (lambda (condition)
                 (declare (ignore condition))
                 (setf signal-backtrace (application-safe-backtrace)))))
          (progn
            (funcall function)
            ':continue))
      (application-turn-cancelled (condition)
        (when record-turn-aborted-p
          (application--record-turn-aborted
           application condition
           :turn-start-sequence turn-start-sequence
           :reason              ':cancelled))
        (error condition))
      (application-input-failed (condition)
        (error condition))
      (agent-loop-error (condition)
        (when record-turn-aborted-p
          (application--record-turn-aborted
           application condition
           :turn-start-sequence turn-start-sequence
           :reason              ':agent-loop))
        (if fatal-agent-loop-errors-p
            (application-raise-fatal
             application condition signal-backtrace)
            (progn
              (application-handle-expected-error application condition)
              ':failed)))
      ((or conversation-invariant-error
           active-image-corruption)
       (condition)
       (application-raise-fatal application condition signal-backtrace))
      ((or autolith-error cl-llm-provider-api:provider-api-error) (condition)
        (when record-turn-aborted-p
          (application--record-turn-aborted
           application condition
           :turn-start-sequence turn-start-sequence
           :reason              ':application-error))
        (application-handle-expected-error application condition)
        ':failed)
      (serious-condition (condition)
        (application-raise-fatal application condition signal-backtrace)))))

(-> application--run-message-input
    (application (or string user-message-input)
     &key (:steering-function (option function))
          (:initial-steering-function (option function))
          (:steering-persisted-function (option function))
          (:user-message-persisted-function (option function))
          (:pending-operations-function (option function))
          (:pending-input-identifier (option non-empty-string))
          (:tools-p boolean)
          (:tool-allowlist (option list))
          (:tool-restriction-p boolean)
          (:goal-continuations-p boolean)
          (:fatal-agent-loop-errors-p boolean))
    keyword)
(defun application--run-message-input
    (application input
     &key steering-function steering-persisted-function
          initial-steering-function
          user-message-persisted-function pending-operations-function
          pending-input-identifier (tools-p t)
          tool-allowlist (tool-restriction-p nil) (goal-continuations-p t)
          (fatal-agent-loop-errors-p t))
  "Run model INPUT with established expected, cancellation, and fatal handling."
  (application--call-with-model-error-handling
   application
   (lambda ()
     (application-run-message
      application input
      :steering-function               steering-function
      :initial-steering-function       initial-steering-function
      :steering-persisted-function     steering-persisted-function
      :user-message-persisted-function user-message-persisted-function
      :pending-operations-function     pending-operations-function
      :pending-input-identifier        pending-input-identifier
      :tools-p                         tools-p
      :tool-allowlist                  tool-allowlist
      :tool-restriction-p              tool-restriction-p
      :goal-continuations-p            goal-continuations-p))
   :fatal-agent-loop-errors-p fatal-agent-loop-errors-p))

(-> application-input-controller--interactive-prompt-work-p (list) boolean)
(defun application-input-controller--interactive-prompt-work-p (work)
  "Return true when WORK represents one foreground user interaction."
  (not (null (member (first work) '(:lisp :message) :test #'eq))))

(-> application-input-controller--begin-prompt-work
    (application-input-controller list)
    null)
(defun application-input-controller--begin-prompt-work (controller work)
  "Initialize prompt-marker state and begin execution for interactive WORK."
  (setf (application-input-controller-prompt-marker-work-p controller) nil
        (application-input-controller-prompt-marker-status controller) 0
        (application-input-controller-completed-turn-p controller) nil
        (application-input-controller-prompt-marker-reopen-p controller) t)
  (when (application-input-controller--continuation-work-p (first work))
    (let* ((application (application-input-controller-application controller))
           (ui          (and (slot-boundp application 'ui) (application-ui application))))
      (when ui
        (terminal-ui-report-program-status ui ':working))))
  (when (and
         (application-input-controller-active-work-interactive-p controller)
         (application-input-controller--interactive-prompt-work-p work))
    (application-input-controller--open-prompt-if-ready controller)
    (setf (application-input-controller-prompt-marker-work-p controller)
          (terminal-ui-start-prompt-execution
           (application-ui
            (application-input-controller-application controller)))))
  nil)

(-> application-input-controller--record-prompt-result
    (application-input-controller t)
    null)
(defun application-input-controller--record-prompt-result (controller result)
  "Record RESULT's completion status for CONTROLLER's current prompt block."
  (when (application-input-controller--prompt-result-failure-p result)
    (setf (application-input-controller-prompt-marker-status controller)
          (if (eq result ':aborted) 130 1)))
  nil)

(-> application-input-controller--record-prompt-condition
    (application-input-controller serious-condition)
    null)
(defun application-input-controller--record-prompt-condition
    (controller condition)
  "Record escaping CONDITION and whether cancellation may reopen the next prompt."
  (setf (application-input-controller-prompt-marker-status controller)
        (if (typep condition 'application-turn-cancelled) 130 1)
        (application-input-controller-prompt-marker-reopen-p controller)
        (typep condition 'application-turn-cancelled))
  nil)

(-> application-input-controller--work-submission (list) list)
(defun application-input-controller--work-submission (work)
  "Return the admitted submission identity of a queued WORK item."
  (case (first work)
    (:message
     (user-message-input-submission (second work)))
    ((:lisp :native-lisp)
     (or (getf (rest (rest work)) :submission)
         (user-message-input-submission (second work))))
    (:client-operation
     (third work))))

(-> application-input-controller--native-result-fields (keyword t) list)
(defun application-input-controller--native-result-fields (outcome result)
  "Return the public fields for a native operation result or failure."
  (case outcome
    (:done
     (list :result (if (and result (json-false-p result)) ':false result)))
    (:failed
     (list :result (if (typep result 'application-command-invalid-choice)
                       '(:error (:code :invalid-arguments :message "Invalid command arguments."))
                       '(:error (:message "The operation failed.")))))))

(-> application-input-controller--publish-work-finished (application-input-controller list &key (:result t)) null)
(defun application-input-controller--publish-work-finished (controller work &key result)
  "Publish the exact outcome of WORK and the result of a native operation."
  (let ((application (application-input-controller-application controller))
        (kind        (first work))
        (retire-p    nil))
    (multiple-value-bind (outcome idle-p)
        (with-lock-held ((application-input-controller-lock controller))
          (when (eq work (application-input-controller-running-message-work controller))
            (setf (application-input-controller-running-message-work controller) nil)
            (when (application-input-controller-turn-cancellation-p controller)
              (setf (application-input-controller-prompt-marker-status controller) 130))
            (when (application-input-controller-exact-turn-cancellation-p controller)
              (setf (application-input-controller-active-work controller) nil
                    (application-input-controller-active-work-identifier controller) nil
                    retire-p t)))
          (values (case (application-input-controller-prompt-marker-status controller)
                    (130
                     ':cancelled)
                    (1
                     ':failed)
                    (t
                     ':done))
                  (and (deque-empty-p (application-input-controller-work-items controller))
                       (deque-empty-p (application-input-controller-steering-items controller))
                       t)))
      ;; The inbox handoff completed before dequeue. Remove any remaining
      ;; durable active copy before observers can see a terminal cancellation.
      (when retire-p
        (application-input-controller--persist-pending controller :error-p t))
      (application-clients-publish
       application
       (append (list :work-finished :kind kind
                     :submission    (application-input-controller--work-submission work)
                     :outcome       outcome
                     :idle-p        idle-p)
               (when (eq kind ':client-operation)
                 (application-input-controller--native-result-fields outcome result))))))
  nil)

(-> application-input-controller--run-work (application-input-controller list) null)
(defun application-input-controller--run-work (controller work)
  "Run WORK with the interaction authority of the admitted submission."
  (application-client-call-with-submission-owner
   (application-input-controller-application controller)
   (getf (application-input-controller--work-submission work) :id)
   (lambda () (application-input-controller--run-owned-work controller work)))
  nil)

(-> application-input-controller--run-owned-work (application-input-controller list) null)
(defun application-input-controller--run-owned-work (controller work)
  "Run one submitted WORK item on the application main thread.

The channel's structured clients hear when it started and when it finished,
however it ended."
  (let ((application (application-input-controller-application controller))
        (result      nil)
        (pending-input-identifier
          (with-lock-held ((application-input-controller-lock controller))
            (application-input-controller-active-work-identifier controller))))
    (unwind-protect
     (handler-case
          (let ((*application-turn-cancellation-deliverable-p*
                  (when *application-turn-cancellation-deliverable-p* ':owned-work)))
            (application-input-controller--deliver-turn-cancellation controller)
           (with-lock-held ((application-input-controller-lock controller))
             (unless (eq work (fourth (application-deferred-goal-continuation application)))
               (setf (application-deferred-goal-continuation application) nil)))
           (application-input-controller--begin-prompt-work controller work)
           (application-clients-publish
            application
            (append (list :work-started :kind (first work))
                    (when (application-input-controller--work-submission work)
                      (list :submission (application-input-controller--work-submission work)))))
           (application-world-before-turn application (first work))
           (case (first work)
             (:idle-compaction
              (application-input-controller--run-idle-compaction controller (second work)))
             (:apply-pending
              (application-input-controller--apply-pending-commands controller))
             (:channel-deletion
              (application--finish-channel-deletion application (second work)))
             (:client-work
              (job-run-inline (second work)))
             (:job-completion
              (application-input-controller--record-prompt-result
               controller
               (application--call-with-model-error-handling
                application
                (lambda ()
                  (application-job-completions-run controller (second work))))))
             (:job-completion-maintenance
              (application-job-completions-maintain controller (second work)))
             (:message
              (let ((result
                      (application--run-message-input
                       application
                       (second work)
                       :steering-function
                       (lambda ()
                         (application-input-controller--take-primary-steering controller))
                       :initial-steering-function
                       (lambda ()
                         (application-input-controller--take-promoted-steering controller))
                       :steering-persisted-function
                       (lambda (identifier)
                         (application-input-controller--acknowledge-primary-steering controller identifier))
                       :user-message-persisted-function
                       (lambda (identifier)
                         (application-input-controller--acknowledge-active-work controller identifier))
                       :pending-operations-function
                       (lambda (agent)
                         (application-input-controller--apply-pending-commands
                          controller
                          :agent agent))
                       :pending-input-identifier pending-input-identifier)))
                (application-input-controller--record-prompt-result
                 controller result)))
             ((:native-lisp :lisp)
              (let* ((input  (second work))
                     (result (cond
                               ((application-client--source-cancellation-p
                                 application (getf (application-input-controller--work-submission work) :id) :claim-p t)
                                ':aborted)
                               ((input-async-lisp-p input)
                                (application-run-async-lisp-input application input))
                               (t
                                (application-run-lisp-input application input :interactive-p (eq (first work) ':lisp))))))
                (application-input-controller--record-prompt-result controller result)))
             (:client-operation
               (handler-case (setf result (funcall (second work)))
                 (application-command-invalid-choice (condition)
                   (setf result condition)
                   (application-input-controller--record-prompt-condition controller condition))))
             (:operation-request
              (let* ((request    (second work))
                     (identifier (getf request :pending-input-identifier)))
                (if (and identifier
                         (conversation-pending-input-identifier-p
                          (application-conversation application) identifier))
                    (application-input-controller--record-prompt-result controller ':skipped)
                    (application-input-controller--record-prompt-result
                     controller
                     (application--call-with-model-error-handling
                      application
                      (lambda ()
                        (application-input-controller-call-with-primary-steering
                         controller
                         (lambda (take acknowledge)
                           (application--run-turn
                            application
                            (getf request :text)
                            :operation-request           (getf request :request)
                            :pending-input-identifier    identifier
                            :steering-function           take
                            :steering-persisted-function acknowledge
                            :pending-operations-function
                            (lambda (owner)
                              (application-input-controller--apply-pending-commands
                               controller :agent owner)))))))))))
             (:project-adaptation-offer
              (application-maybe-offer-project-adaptation application)))
           ;; Non-message input does not reset the per-message continuation budget.
           (when (and (member (first work) '(:lisp :native-lisp))
                      (application--take-deferred-goal-continuation-p application work))
             (application--call-with-model-error-handling
              application
              (lambda ()
                (application-input-controller-call-with-primary-steering
                 controller
                 (lambda (take acknowledge)
                   (application--run-goal-continuations
                    application
                    :steering-function           take
                    :steering-persisted-function acknowledge
                    :pending-operations-function
                    (lambda (agent)
                      (application-input-controller--apply-pending-commands
                       controller :agent agent)))))))))
       (serious-condition (condition)
         (application-input-controller--record-prompt-condition
          controller condition)
         (error condition)))
     (application-input-controller--publish-work-finished controller work :result result)))
  nil)
