(in-package #:autolith)

;;;; -- Channel Event Hub --

(defclass client-hub ()
  ((lock
    :initform      (make-lock "Autolith channel subscriptions")
    :reader        client-hub-lock
    :documentation "Serializes the subscription cut, publication and interaction admission.")
   (routes
    :initform      nil
    :accessor      client-hub-routes
    :documentation "Committed routes, newest first.")
   (closed-p
    :initform      nil
    :accessor      client-hub-closed-p
    :documentation "Whether this hub can no longer admit any routes.")
   (epoch
    :initform      (make-identifier)
    :accessor      client-hub-epoch
    :documentation "Opaque identity of this in-memory event history.")
   (cursor
    :initform      0
    :accessor      client-hub-cursor
    :documentation "Last allocated event cursor.")
   (replay-floor
    :initform      0
    :accessor      client-hub-replay-floor
    :documentation "Least cursor from which retained events can be replayed completely.")
   (journal
    :initform      (make-deque)
    :reader        client-hub-journal
    :documentation "Chronological replay rows, their byte costs and audience restrictions.")
   (journal-bytes
    :initform      0
    :accessor      client-hub-journal-bytes
    :documentation "Total serialized size of retained rows.")
   (interactions
    :initform      (make-hash-table :test #'equal)
    :reader        client-hub-interactions
    :documentation "Interaction descriptors and waiters, guarded by the hub lock.")
   (evaluations
    :initform      nil
    :accessor      client-hub-evaluations
    :documentation "Pending evaluator requests, guarded by the hub lock.")
   (submissions
    :initform      (make-hash-table :test #'equal)
    :reader        client-hub-submissions
    :documentation "Owner and operation metadata for unsettled submissions.")
   (onboarding-route
    :initform      nil
    :accessor      client-hub-onboarding-route
    :documentation "Exact route claiming the asynchronous startup tour.")
   (change-function
    :initform      nil
    :accessor      client-hub-change-function
    :documentation "World semantic-state invalidation callback, if hosted.")
   (pending-input-publication
    :initform      nil
    :accessor      client-hub-pending-input-publication
    :documentation "The latest controller, generation and private input snapshot under the hub lock.")
   (activity-publication
    :initform      nil
    :accessor      client-hub-activity-publication
    :documentation "Latest published activity replacement, guarded by the hub lock.")
   (activity-published-at
    :initform      0
    :accessor      client-hub-activity-published-at
    :documentation "Monotonic time of the last activity publication, guarded by the hub lock.")
   (sign-ins
    :initform      (make-hash-table :test #'equal)
    :reader        client-hub-sign-ins
    :documentation "Private sign-in attempts by identifier under the hub lock.")
   (judgments
    :initform      (make-hash-table :test #'eq)
    :reader        client-hub-judgments
    :documentation "Active judgment IDs and start times by exact route, guarded by the hub lock.")
   (usage
    :initform      nil
    :accessor      client-hub-usage
    :documentation "Latest provider usage, as an immutable list of (NAME COUNT) pairs.")
   (keybinds-snapshot
    :initform      nil
    :accessor      client-hub-keybinds-snapshot
    :documentation "The latest immutable keybinding snapshot for channel state.")
   (verified-models
    :initform      (make-hash-table :test #'equal :synchronized t)
    :reader        client-hub-verified-models
    :documentation "Recent successful requests by provider and exact model identity."))
  (:documentation "Semantic delivery and request ownership for one loaded channel."))

(defvar *application-client-route* nil
  "The exact admitted subscription for the current client operation, if any.")

(defparameter *application-client-replay-count* 64
  "Maximum retained channel events.")

(defparameter *application-client-replay-bytes* (* 256 1024)
  "Maximum serialized byte cost of retained channel events.")

(defparameter *application-interaction-topics*
  '(:interaction-opened :interaction-updated :interaction-settled)
  "Topics required to follow a live interaction from admission through settlement.")

(-> client-hub-note-change (client-hub &optional list) null)
(defun client-hub-note-change (hub &optional (domains '(:status)))
  "Invalidate DOMAINS of the hosting world's observation after a semantic change."
  (when-let ((function (client-hub-change-function hub)))
    (funcall function domains))
  nil)

(-> application-clients-attached-p (application) boolean)
(defun application-clients-attached-p (application)
  "Return true while any route follows APPLICATION's channel."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (not (null (client-hub-routes hub))))))

(-> application-client-interactive-p (t) boolean)
(defun application-client-interactive-p (route)
  "Return true for an open terminal view that accepts input and displays the transcript."
  (let ((connection (world-mux-route-connection route))
        (topics     (world-mux-route-topics route)))
    (and (member ':detach topics) (member ':transcript topics)
         (not (world-mux-route-watches-p route))
         (with-lock-held ((world-mux-connection-lock connection))
           (and (world-mux-route-ready-p route)
                (not (world-mux-route-close-reason route))
                (not (world-mux-connection-draining-p connection)))))))

(-> application-clients-interactive-p (application) boolean)
(defun application-clients-interactive-p (application)
  "Return true while someone has an interactive view of APPLICATION."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (some #'application-client-interactive-p (client-hub-routes hub)))))

(-> client-hub--route-receives-p (t keyword t) boolean)
(defun client-hub--route-receives-p (route topic audience)
  "Check ROUTE's topic and the event's authorized audience."
  (and (not (null (member topic (world-mux-route-topics route))))
       (cond
         ((eq audience t)
          t)
         ((eq (first audience) ':scope)
          (and (second audience) (equal (second audience) (application-client--route-scope route))))
         (t
          (not (null (member (world-mux-route-principal route) audience :test #'equal)))))))

(-> client-hub--drop-oldest (client-hub) null)
(defun client-hub--drop-oldest (hub)
  "Discard the oldest replay row and advance the replay floor."
  (destructuring-bind (row size audience attribution) (deque-pop-front (client-hub-journal hub))
    (declare (ignore audience attribution))
    (decf (client-hub-journal-bytes hub) size)
    (setf (client-hub-replay-floor hub) (getf row :cursor)))
  nil)

(-> client-hub--retain-event (client-hub list t &key (:attribution list)) null)
(defun client-hub--retain-event (hub row audience &key attribution)
  "Retain ROW if it fits. An oversized or unencodable row clears replay through its cursor."
  (let* ((journal (client-hub-journal hub))
         (size    (handler-case (world-frame-size (append row (rest attribution)))
                    (world-frame-error ()
                      nil))))
    (if (and size (<= size *application-client-replay-bytes*))
        (progn
          (deque-push-back journal (list row size audience attribution))
          (incf (client-hub-journal-bytes hub) size)
          (loop while (or (> (deque-count journal) *application-client-replay-count*)
                          (> (client-hub-journal-bytes hub) *application-client-replay-bytes*))
                do (client-hub--drop-oldest hub)))
        (progn
          (loop until (zerop (deque-count journal))
                do (client-hub--drop-oldest hub))
          (setf (client-hub-replay-floor hub) (getf row :cursor)))))
  nil)

(-> client-hub--protected-route-p (t) boolean)
(defun client-hub--protected-route-p (route)
  "Return true if ROUTE has negotiated private interaction delivery."
  (not (null (member ':protected-interactions
                     (world-mux-connection-capabilities (world-mux-route-connection route))))))

(-> client-hub--publish-locked
    (client-hub keyword t &key (:operation-id (option string)) (:operation-scope (option string)) (:audience t)
                (:retain-p boolean) (:protected-p boolean) (:route-data (option function))
                (:route-fallback (option function))) null)
(defun client-hub--publish-locked (hub topic data &key operation-id operation-scope (audience t) (retain-p t)
                                                     protected-p route-data route-fallback)
  "Allocate one cursor and enqueue authorized delivery while holding HUB's lock."
  (unless (client-hub-closed-p hub)
    (let ((cursor      (incf (client-hub-cursor hub)))
          (attribution (when (and operation-id operation-scope)
                         (list operation-scope :operation-id operation-id))))
      (when (and retain-p (not protected-p))
        (client-hub--retain-event
         hub (append (list :topic topic :cursor cursor :data data)
                     (when (and operation-id (null operation-scope)) (list :operation-id operation-id)))
         audience :attribution attribution))
      (dolist (route (client-hub-routes hub))
        (when (and (client-hub--route-receives-p route topic audience)
                   (or (not protected-p) (client-hub--protected-route-p route)))
          (world-mux-route-publish
           route topic :cursor                 cursor
                       :data                   (if route-data (funcall route-data route) data)
                       :fallback-data-function (when route-fallback
                                                 (lambda () (funcall route-fallback route)))
                       :operation-id           (when (or (null operation-scope)
                                                         (equal operation-scope (application-client--route-scope route)))
                                                 operation-id))))))
  nil)

(-> application-interaction-route-eligible-p (t keyword &key (:protected-p boolean)) boolean)
(defun application-interaction-route-eligible-p (route kind &key protected-p)
  "Return true if ROUTE can receive and answer interactions of KIND."
  (when route
    (let ((capabilities (world-mux-connection-capabilities (world-mux-route-connection route))))
      (and (not (world-mux-route-watches-p route))
           (subsetp *application-interaction-topics* (world-mux-route-topics route))
           (if (eq kind ':approval)
               (and (world-mux-route-approves-p route)
                    (or (member ':approvals capabilities) (member ':interactions capabilities)))
               (member ':interactions capabilities))
           (or (not protected-p) (client-hub--protected-route-p route))
           t))))

(-> application-interaction-principals-locked (application keyword &key (:protected-p boolean)) list)
(defun application-interaction-principals-locked (application kind &key protected-p)
  "Return principals admitted for interaction KIND under the hub lock."
  (remove-duplicates
   (loop for route in (client-hub-routes (application-client-hub application))
          when (application-interaction-route-eligible-p route kind :protected-p protected-p)
           collect (world-mux-route-principal route))
   :test #'equal))

(-> application-interaction-publish-locked
    (application keyword t &key (:operation-id (option string)) (:audience list)
                  (:interaction-kind keyword) (:owner (or string keyword)) (:route t)
                  (:retain-p boolean) (:protected-p boolean))
    null)
(defun application-interaction-publish-locked (application topic data
                                                &key operation-id audience interaction-kind owner route
                                                  (retain-p t) protected-p)
  "Deliver current interaction data only to eligible exact routes."
  (declare (ignore retain-p))
  (let ((hub (application-client-hub application)))
    (unless (client-hub-closed-p hub)
      (let ((cursor (incf (client-hub-cursor hub))))
        (dolist (candidate (client-hub-routes hub))
          (when (and (client-hub--route-receives-p candidate topic audience)
                     (application-interaction-route-eligible-p candidate interaction-kind :protected-p protected-p)
                     (or (eq owner ':channel) (eq candidate route)))
            (world-mux-route-publish candidate topic :cursor       cursor
                                                     :data         data
                                                     :operation-id (when (eq candidate route) operation-id)))))))
  nil)

(-> client-hub--activity-publication-matches-p (client-hub list) boolean)
(defun client-hub--activity-publication-matches-p (hub state)
  "Compare activity content and job count, excluding elapsed display fields."
  (let ((prior (client-hub-activity-publication hub)))
    (and (eql (getf state :live-job-count) (getf prior :live-job-count))
         (application-client--activities-equal-p (getf state :activities) (getf prior :activities)))))

(-> client-hub--note-state-activities-locked (client-hub list) null)
(defun client-hub--note-state-activities-locked (hub state)
  "Require another activity replacement if STATE can diverge from the live baseline."
  (unless (client-hub--activity-publication-matches-p hub state)
    (setf (client-hub-activity-publication hub) nil))
  nil)

(-> application-client-publish-activities (application &key (:progress-p boolean)) null)
(defun application-client-publish-activities (application &key progress-p)
  "Publish a non-retained replacement when activities change or make progress."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (when (and (not (client-hub-closed-p hub)) (client-hub-routes hub))
        (let* ((activities (application-client--activities application))
               (data       (list :activities activities :live-job-count (application-client-live-job-count application)))
               (now        (get-internal-real-time)))
          (when (or (not (client-hub--activity-publication-matches-p hub data))
                    (and progress-p activities
                         (>= (- now (client-hub-activity-published-at hub)) internal-time-units-per-second)))
            (setf (client-hub-activity-publication hub)  data
                  (client-hub-activity-published-at hub) now)
            (client-hub--publish-locked hub ':activities data :retain-p nil))))))
  nil)

(-> client-hub--judgment-route-p (t) boolean)
(defun client-hub--judgment-route-p (route)
  "Check the private display opt-in of one exact non-watch route."
  (and route
       (not (world-mux-route-close-reason route))
       (not (world-mux-route-watches-p route))
       (member ':judgments (world-mux-route-topics route))
       (client-hub--protected-route-p route)))

(-> client-hub--route-judgments-locked (client-hub t) list)
(defun client-hub--route-judgments-locked (hub route)
  "Project only judgments started by this exact physical route."
  (when (client-hub--judgment-route-p route)
    (let ((now (get-internal-real-time)))
      (loop for (identifier . started) in (gethash route (client-hub-judgments hub))
            collect (list :id         identifier
                          :label      "shell command"
                          :elapsed-ms (floor (* 1000 (- now started)) internal-time-units-per-second))))))

(-> client-hub--publish-judgments-locked (client-hub t) null)
(defun client-hub--publish-judgments-locked (hub route)
  "Send the replacement directly to ROUTE, never to the journal."
  (when (and (not (client-hub-closed-p hub))
             (member route (client-hub-routes hub))
             (client-hub--judgment-route-p route))
    (world-mux-route-publish route ':judgments :cursor (incf (client-hub-cursor hub))
                                              :data    (client-hub--route-judgments-locked hub route)))
  nil)

(-> application-client-call-with-judgment (application function) (values &rest t))
(defun application-client-call-with-judgment (application function)
  "Call FUNCTION with optional live classifier status for its originating route."
  (let ((hub   (application-client-hub application))
        (route *application-client-route*)
        (entry nil))
    (unwind-protect
         (progn
           (when route
             (with-lock-held ((client-hub-lock hub))
               (when (and (not (client-hub-closed-p hub))
                          (member route (client-hub-routes hub))
                          (client-hub--judgment-route-p route))
                 (setf entry (cons (make-identifier) (get-internal-real-time)))
                 (push entry (gethash route (client-hub-judgments hub)))
                 (client-hub--publish-judgments-locked hub route))))
           (funcall function))
      (when entry
        (with-lock-held ((client-hub-lock hub))
          (let* ((judgments (client-hub-judgments hub))
                 (entries   (gethash route judgments)))
            (when entries
              (if-let ((remaining (remove entry entries)))
                (setf (gethash route judgments) remaining)
                (remhash route judgments))
              (client-hub--publish-judgments-locked hub route))))))))

(-> application-client-note-pending-input (application-input-controller (integer 0) list) null)
(defun application-client-note-pending-input (controller generation pending)
  "Publish private previews to writable subscribers. Retain only the counts for replay."
  (let* ((application (application-input-controller-application controller))
         (hub         (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (let ((prior (client-hub-pending-input-publication hub)))
        (when (and (eq controller (application-input-controller application))
                   (>= generation (application-input-controller-published-pending-generation controller))
                   (or (not (eq controller (first prior))) (> generation (second prior))))
          (setf (client-hub-pending-input-publication hub) (list controller generation pending (make-identifier)))
          (let ((counts (copy-list pending)))
            (remf counts :entries)
            (remf counts :active-submission-id)
            (client-hub--publish-locked
             hub ':pending-input counts
             :route-data     (lambda (route) (application-client--route-pending hub route pending))
             :route-fallback (lambda (route) (application-client--compact-pending-locked application route))))))))
  nil)

(-> application-client-publish-attributed-transcript
    (application list &key (:record-sequence (option integer)) (:attribution list)) null)
(defun application-client-publish-attributed-transcript (application data &key record-sequence attribution)
  "Publish canonical transcript data, annotating it only for the submitting scope."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (client-hub--publish-locked hub ':transcript data :operation-id  (rest attribution)
                                                      :operation-scope (first attribution)))
    (when record-sequence
      (client-hub-note-change hub '(:history :status))))
  nil)

(-> application-clients-publish
    (application list &key (:record-sequence (option integer)) (:operation-id (option string)))
    null)
(defun application-clients-publish (application event &key record-sequence
                                                          operation-id)
  "Publish a semantic EVENT. A durable append invalidates the world's cached history and status."
  (declare (ignore operation-id))
  (let ((hub (application-client-hub application)))
    (case (first event)
      (:work-started
       (let* ((data       (rest event))
              (identifier (getf (getf data :submission) :id)))
         (when identifier
           (application-client--start-submission hub identifier (getf data :kind)))))
      (:work-finished
       (let* ((data       (rest event))
              (identifier (getf (getf data :submission) :id))
              (result     (nth-value 2 (get-properties data '(:result)))))
         (when identifier
           (apply #'application-client--settle-submission application identifier (getf data :outcome)
                  :kind   (getf data :kind)
                  :idle-p (getf data :idle-p)
                  (when result (list :result (second result)))))))
      (:ui
       nil)
      ((:navigate :detach :prefill)
       (when *application-client-route*
         (application-client-route-event application *application-client-route* (first event)
                                         :data (getf (rest event) :data (rest event)))))
      (otherwise
       (with-lock-held ((client-hub-lock hub))
         (client-hub--publish-locked hub (first event) (getf (rest event) :data (rest event))))))
    (cond
      (record-sequence
       (client-hub-note-change hub '(:history :status)))
      ((member (first event) '(:state :status :work-finished))
       (client-hub-note-change hub))))
  nil)

(-> application-clients--follow-conversation (application) null)
(defun application-clients--follow-conversation (application)
  "Feed raw appends from APPLICATION's current conversation to the transcript."
  (when (slot-boundp application 'conversation)
    (when-let ((conversation (application-conversation application)))
      (setf (conversation-record-preparer conversation)
            (lambda (record)
              (application-transcript-source-prepare-append (application-client-history--scope conversation) record))
            (conversation-record-listener conversation)
            (lambda (record)
              (application-transcript-record application record)))))
  nil)

(defstruct client-sign-in
  "A sign-in belongs to one physical route. Only the provider wait can be interrupted."
  route
  (ready (make-condition-variable :name "Autolith sign-in"))
  challenge
  result
  cancel)

(-> client-sign-in--cancel-locked (client-sign-in) null)
(defun client-sign-in--cancel-locked (attempt)
  "Cancel an outstanding provider wait under the hub lock."
  (when-let ((cancel (shiftf (client-sign-in-cancel attempt) nil)))
    (setf (client-sign-in-result attempt) (list :status ':cancelled))
    (funcall cancel))
  nil)

(-> client-sign-in--forget-locked (client-hub t) null)
(defun client-sign-in--forget-locked (hub route)
  "Cancel and remove the sign-ins of ROUTE under the hub lock."
  (loop for identifier being the hash-keys of (client-hub-sign-ins hub) using (hash-value attempt)
        when (eq route (client-sign-in-route attempt))
          do (client-sign-in--cancel-locked attempt)
             (remhash identifier (client-hub-sign-ins hub)))
  nil)
(-> application-client-hub-close (application keyword &key (:data list)) null)
(defun application-client-hub-close (application reason &key data)
  "Retire this channel's routes without closing their physical connections."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (unless (client-hub-closed-p hub)
        (setf (client-hub-closed-p hub) t)
        (clrhash (client-hub-judgments hub))
        (dolist (route (shiftf (client-hub-routes hub) nil))
          (client-sign-in--forget-locked hub route)
          (world-mux-route-retire route reason :cursor (client-hub-cursor hub)
                                              :data    data))
        (client-evaluation--cancel-locked hub :reason ':client-left)
        (application-interactions-admission-changed-locked application))))
  (when (slot-boundp application 'conversation)
    (when-let ((conversation (application-conversation application)))
      (application-transcript-source-forget-pending (application-client-history--scope conversation))))
  nil)

(-> application-client-hub-reopen (application) null)
(defun application-client-hub-reopen (application)
  "Reopen a quiesced hub with a fresh epoch when its event history was interrupted."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (when (client-hub-closed-p hub)
        (deque-clear (client-hub-journal hub))
        (setf (client-hub-epoch hub)                 (make-identifier)
              (client-hub-cursor hub)                0
              (client-hub-replay-floor hub)          0
              (client-hub-journal-bytes hub)         0
              (client-hub-activity-publication hub) nil
              (client-hub-closed-p hub)              nil))))
  nil)

(-> application-client-route-attached-p (application t) boolean)
(defun application-client-route-attached-p (application route)
  "Return whether this exact route is registered on APPLICATION."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (not (null (member route (client-hub-routes hub)))))))

(-> client-hub--interrupt-route-p (client-hub t) boolean)
(defun client-hub--interrupt-route-p (hub route)
  "Return true if ROUTE is registered in HUB and open for input."
  (with-lock-held ((client-hub-lock hub))
    (when (and (member route (client-hub-routes hub)) (not (world-mux-route-watches-p route)))
      (let ((connection (world-mux-route-connection route)))
        (with-lock-held ((world-mux-connection-lock connection))
          (and (world-mux-route-ready-p route)
               (not (world-mux-route-close-reason route))
               (not (world-mux-connection-draining-p connection))))))))

(-> application-client-interrupt-turn (application t string) keyword)
(defun application-client-interrupt-turn (application route turn-token)
  "Request cancellation of TURN-TOKEN from the exact attached ROUTE."
  (if-let ((controller (application-input-controller application)))
    (let* ((hub    (application-client-hub application))
           (status (application-input-controller-interrupt-turn
                    controller turn-token :route-valid-p (lambda () (client-hub--interrupt-route-p hub route)))))
      (when (eq status ':accepted)
        (with-lock-held ((client-hub-lock hub))
          (client-evaluation--cancel-locked hub :turn-token turn-token :reason ':cancelled :notify-p t)))
      status)
    ':stale))

(-> application-client-route-event (application t keyword &key (:data list)) boolean)
(defun application-client-route-event (application route topic &key data)
  "Send a live navigation, draft or detach event to one exact interactive route."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (and (member topic '(:navigate :prefill :detach))
           (member route (client-hub-routes hub))
           (not (world-mux-route-watches-p route))
           (member topic (world-mux-route-topics route))
           (not (null (world-mux-route-publish route topic :cursor (incf (client-hub-cursor hub))
                                                          :data    data)))))))

(-> application-client-route-navigate (application t string) boolean)
(defun application-client-route-navigate (application route destination)
  "Request movement of ROUTE alone, without changing any other subscription."
  (application-client-route-event application route ':navigate :data (list :channel-id destination)))


;;;; -- Subscription Cut --

(-> client-hub--route-cleanup (application t keyword) null)
(defun client-hub--route-cleanup (application route reason)
  "Unregister ROUTE and wake callers awaiting evaluation on ROUTE before recomputing interaction admission."
  (declare (ignore reason))
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (setf (client-hub-routes hub) (remove route (client-hub-routes hub)))
      (remhash route (client-hub-judgments hub))
      (client-sign-in--forget-locked hub route)
      (unless (client-hub-routes hub)
        (setf (client-hub-activity-publication hub) nil))
      (client-evaluation--cancel-locked hub :route route :reason ':client-left)
      (application-interactions-admission-changed-locked application))
    (client-hub-note-change hub))
  nil)

(-> client-hub--replay (client-hub t integer) list)
(defun client-hub--replay (hub route cursor)
  "Collect journal rows after CURSOR that ROUTE may receive."
  (loop for (row nil audience attribution) in (deque->list (client-hub-journal hub))
        when (and (> (getf row :cursor) cursor)
                  (client-hub--route-receives-p route (getf row :topic) audience))
          collect (if (and attribution (equal (first attribution) (application-client--route-scope route)))
                      (append row (rest attribution))
                      row)))

(-> application-client--route-interactions-locked (application t) list)
(defun application-client--route-interactions-locked (application route)
  "Project open descriptors for this exact route, excluding protected interactions."
  (when (or (application-interaction-route-eligible-p route ':picker)
            (application-interaction-route-eligible-p route ':approval))
    (application-interactions-snapshot-locked application (world-mux-route-principal route) :route route)))

(-> application-client--route-state-locked (application t list) list)
(defun application-client--route-state-locked (application route pending-input)
  "Project state with the interaction descriptors authorized for ROUTE."
  (application-client-state application :pending-input pending-input
                                        :interactions  (application-client--route-interactions-locked application route)))

(-> application-client--subscribe-locked
    (application &key (:route t) (:epoch t) (:cursor t) (:pending-input list) (:world (option world))
                      (:commit-function function)) boolean)
(defun application-client--subscribe-locked (application &key route epoch cursor pending-input world commit-function)
  "Admit ROUTE after enqueuing the subscription reply, optional replay, and ready event."
  (let ((hub (application-client-hub application)))
    (when (client-hub-closed-p hub)
      (world-mux-reject ':busy "The channel is shutting down."))
    (let* ((watermark (client-hub-cursor hub))
           (resumed-p (and (equal epoch (client-hub-epoch hub)) (typep cursor '(integer 0))
                           (<= (client-hub-replay-floor hub) cursor watermark)))
           (status    (cond
                        (resumed-p
                         ':resumed)
                        ((or epoch cursor)
                         ':reset-required)
                        (t
                         ':fresh)))
           ;; Read replay under the hub lock used to capture WATERMARK.
           (replay    (when resumed-p (client-hub--replay hub route cursor)))
           (state     (application-client--route-state-locked application route pending-input)))
      (let ((cut         nil)
            (reference   nil)
            (committed-p nil))
        (labels ((make-cut (history record-sequence)
                   "Construct the cut from the captured state and selected history."
                   (append (list :status          status
                                 :epoch           (client-hub-epoch hub)
                                 :cursor          (if resumed-p cursor watermark)
                                 :snapshot        (unless resumed-p (list* :state state history))
                                 :record-sequence record-sequence
                                 :judgments       (client-hub--route-judgments-locked hub route))
                           (when resumed-p
                             (let ((resume-state (copy-list state)))
                               (remf resume-state :interactions)
                               (list :state resume-state :interactions (getf state :interactions))))
                           (when reference (list :payload-reference reference))))

                 (frame (snapshot through)
                   "Construct the complete reply envelope for the selected snapshot."
                   (setf cut (make-cut snapshot through))
                   (list :reply :id (world-mux-route-request-id route) :result cut))

                 (select-cut ()
                   "Select history within the complete subscription reply."
                   (if resumed-p
                       (progn
                         (setf cut (make-cut nil (application-transcript--through application)))
                         (world-frame-size (list :reply :id (world-mux-route-request-id route) :result cut)))
                       (apply #'application-client-history-snapshot application :world world :frame-function #'frame
                              :sources-p (getf (world-mux-route-fields route) :sources-p)
                              (when reference '(:streams nil))))))
          (unwind-protect
               (progn
                 (handler-case
                     (handler-case (select-cut)
                       (world-frame-error (condition)
                         (unless (and cut (getf pending-input :entries) (client-hub-pending-input-publication hub)
                                      (member (world-frame-error-reason condition) '(:size :structure)))
                           (error condition))
                         (setf (getf state :pending-input) (application-client--compact-pending-locked application route))
                         (select-cut)))
                   (world-frame-error (condition)
                     (let ((streams      (getf (getf cut :snapshot) :streams))
                           (interactions (getf state :interactions)))
                       (unless (and cut (or streams interactions)
                                    (member ':payload-hydration
                                            (world-mux-connection-capabilities (world-mux-route-connection route)))
                                    (member (world-frame-error-reason condition) '(:size :structure)))
                         (error condition))
                       (setf reference (world-mux-payload-capture route (list :streams streams :interactions interactions))
                             (getf state :interactions) nil)
                       (select-cut))))
                 (unless (funcall commit-function
                                  (lambda ()
                                    (world-mux-route-commit
                                     route cut :replay                   replay
                                               :ready-cursor             watermark
                                               :unexpected-loss-function (lambda ()
                                                                           (application-client-cancel-route-submissions
                                                                            application route))
                                               :cleanup-function         (lambda (reason)
                                                                           (client-hub--route-cleanup application route reason)))))
                   (return-from application-client--subscribe-locked nil))
                 (setf committed-p t)
                 (client-hub--note-state-activities-locked hub state)
                 (push route (client-hub-routes hub))
                 (application-interactions-admission-changed-locked application)
                 t)
            (when (and reference (not committed-p))
              (world-mux-payload-discard route :identifier (getf reference :payload-id)))))))))

(-> application-client-subscribe
    (application &key (:route t) (:epoch t) (:cursor t) (:commit-function function)) boolean)
(defun application-client-subscribe (application &key route epoch cursor (commit-function #'funcall))
  "Subscribe ROUTE with a snapshot taken at the same point as the replay watermark."
  (let* ((hub   (application-client-hub application))
         (world (application-transcript--mention-world application))
         (committed-p
           (with-recursive-lock-held ((application-render-lock application))
             (with-recursive-lock-held ((conversation-append-lock (application-conversation application)))
               (with-recursive-lock-held ((application-transcript-lock application))
                 (with-lock-held ((client-hub-lock hub))
                   (application-clients--follow-conversation application)
                   (let* ((published (client-hub-pending-input-publication hub))
                          (pending   (if (and published (eq (first published) (application-input-controller application)))
                                         (application-client--route-pending hub route (third published))
                                         (list :queued 0 :steering 0 :applying 0))))
                     (application-client--subscribe-locked application :route         route
                                                                     :epoch           epoch
                                                                     :cursor          cursor
                                                                     :world           world
                                                                     :pending-input   pending
                                                                     :commit-function commit-function))))))))
    (when committed-p
      (client-hub-note-change hub))
    committed-p))

(-> application-client-start-onboarding (application t) list)
(defun application-client-start-onboarding (application route)
  "Claim one asynchronous startup tour for an eligible admitted route."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (when (and (null (client-hub-onboarding-route hub))
                 (member route (client-hub-routes hub))
                 (application-interaction-route-eligible-p route ':onboarding))
        (setf (client-hub-onboarding-route hub) route)
        (flet ((release ()
                 (with-lock-held ((client-hub-lock hub))
                   (setf (client-hub-onboarding-route hub) nil))))
          (handler-case
              (make-thread (lambda ()
                             (unwind-protect
                                  (let ((*application-client-route* route))
                                    (application-onboarding-startup application :owner (world-mux-route-principal route)))
                               (release)))
                           :name "Autolith channel onboarding")
            (error (condition)
              (setf (client-hub-onboarding-route hub) nil)
              (error condition))))
        (return-from application-client-start-onboarding (list :status ':started))))
    (list :status ':unavailable)))

(-> application-clients-publish-state (application) null)
(defun application-clients-publish-state (application)
  "Publish channel state without principal-specific interaction descriptors."
  (let ((hub (application-client-hub application)))
    ;; State projection reads usage under the append lock. Match the subscription lock order.
    (with-recursive-lock-held ((conversation-append-lock (application-conversation application)))
      (with-lock-held ((client-hub-lock hub))
        (let ((controller (application-input-controller application)))
          (unless (or (client-hub-closed-p hub)
                      (and controller (application-input-controller-stopping-p controller)))
            (let ((state (application-client-state application)))
              (client-hub--note-state-activities-locked hub state)
              (client-hub--publish-locked hub ':state state))))))
    (client-hub-note-change hub))
  nil)


;;;; -- Work for Clients --

(defclass client-work (job)
  ((failure
    :initform      nil
    :accessor      client-work-failure
    :type          (option error)
    :documentation "The original local condition, beyond the job's portable report."))
  (:documentation "An inline job whose channel thread runs a client's operation."))

(defmethod job-interrupt-on-cancellation-p ((work client-work))
  "Never interrupt the shared channel thread when its waiting client leaves."
  nil)

(defparameter *client-work-poll-seconds* 0.25
  "How often a client waiting for its work checks that the channel still runs.")

(-> application-clients-call-as-work (application function) t)
(defun application-clients-call-as-work (application function)
  "Run FUNCTION between turns on APPLICATION's channel, returning all its values.

Re-signal the original local error. Refuse work when the channel stops. The
waiting caller owns the pool; cancellation never interrupts the channel thread."
  (let ((controller (application-input-controller application))
        (pool       (make-job-pool :name                         "Autolith client work"
                                   :job-class                    'client-work
                                   :maximum-concurrency          1
                                   :maximum-runtime-milliseconds 0
                                   :terminal-retention-limit     1
                                   :start-threads-p              nil)))
    (unwind-protect
         (let ((work (job-pool-submit
                      pool
                      (lambda (work)
                        (handler-case (multiple-value-list (funcall function))
                          (error (condition)
                            (setf (client-work-failure work) condition)
                            (error condition))))
                      :inline-only-p t)))
           (unless (and controller (application-input-controller-enqueue-work controller (list :client-work work)))
             (error 'world-terminal-error :message "The channel does not accept work now." :operation ':client))
           (let ((snapshot
                   (loop
                     (multiple-value-bind (snapshot terminal-p)
                         (job-await work :timeout-seconds *client-work-poll-seconds*)
                       (when terminal-p
                         (return snapshot)))
                     (when (application-input-controller-stopping-p controller)
                       (error 'world-terminal-error
                              :message   "The channel stopped before it ran the work."
                              :operation ':client)))))
             (when (client-work-failure work)
               (error (client-work-failure work)))
             (case (getf snapshot :state)
               (:completed
                (values-list (getf snapshot :result)))
               (:aborted
                (let ((reason (getf snapshot :cancellation-reason)))
                  (error 'client-work-cancelled
                         :message   (format nil "The queued editor operation was cancelled: ~(~A~)." reason)
                         :operation ':client
                         :reason    reason)))
               (otherwise
                (error 'world-terminal-error
                       :message   (or (getf snapshot :condition-report) "The client operation did not finish.")
                       :operation ':client)))))
      (job-pool-close pool))))

(define-condition client-work-cancelled (world-terminal-error)
  ((reason
    :initarg       :reason
    :reader        client-work-cancelled-reason
    :type          keyword
    :documentation "Why movement or shutdown cancelled the operation."))
  (:documentation "A client operation was cancelled through its inline job lifecycle."))


;;;; -- Measurements --

(-> application-clients-note-usage (application t &key (:verified-model (option cons))) null)
(defun application-clients-note-usage (application usage &key verified-model)
  "Keep the completed request's USAGE and mark its exact model if accepted."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (setf (client-hub-usage hub)
            (loop for name in '("input_tokens" "output_tokens" "cached_input_tokens")
                  collect (list name (conversation--usage-field usage name)))))
    (when verified-model
      (setf (gethash verified-model (client-hub-verified-models hub)) (get-universal-time))))
  nil)
