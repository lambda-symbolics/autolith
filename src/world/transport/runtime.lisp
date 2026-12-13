(in-package #:autolith)

(defclass channel-endpoint ()
  ((application :initarg       :application
                :reader        channel-endpoint-application
                :type          application
                :documentation "The application served by this channel runtime.")
   (lock :initform      (make-lock "Autolith channel runtime")
         :reader        channel-endpoint-lock
         :documentation "Protects pause and attachment admission.")
   (paused-p :initform      nil
             :accessor      channel-endpoint-paused-p
             :type          boolean
             :documentation "Whether queued primary work must wait for input.")
   (closing-p :initform      nil
              :accessor      channel-endpoint-closing-p
              :type          boolean
              :documentation "Whether the channel has committed to close.")
   (created-at :initform      (get-universal-time)
               :reader        channel-endpoint-created-at
               :documentation "The creation time of this channel runtime.")
   (owner-thread :initform      (current-thread)
                 :reader        channel-endpoint-owner-thread
                 :documentation "The thread serving the application."))
  (:documentation "The in-process lifecycle state of a hosted channel."))

(-> world-endpoint-directory (configuration) pathname)
(defun world-endpoint-directory (configuration)
  "Return the ephemeral endpoint directory for this image selection.

Durable catalogues and channel writer leases are shared across selections."
  (world--endpoint-directory (config :state-root configuration)))

(-> world--endpoint-directory (pathname) pathname)
(defun world--endpoint-directory (state-root)
  "Return this image selection's ephemeral endpoint directory below STATE-ROOT."
  (let ((root (merge-pathnames "world/endpoints/" state-root)))
    (if *world-image-selection*
        (progn
          (conversation-identifier-validate-path-component *world-image-selection*)
          (merge-pathnames (format nil "~A/" *world-image-selection*) root))
        root)))

(-> application-world-terminal-sync-conversation (application) null)
(defun application-world-terminal-sync-conversation (application)
  "Notify the host of a change to the active conversation for APPLICATION."
  (application-mission-schedules-notify application)
  (when-let ((server (application-world-server application)))
    (world-server-note-child-activities server))
  nil)

(-> application-world-terminal-paused-p (application) boolean)
(defun application-world-terminal-paused-p (application)
  "Return true when APPLICATION is deliberately holding queued work."
  (let ((session (application-channel-endpoint application)))
    (and session
         (not
          (null
           (with-lock-held ((channel-endpoint-lock session))
             (channel-endpoint-paused-p session)))))))

(-> application-world-terminal-resume (application) boolean)
(defun application-world-terminal-resume (application)
  "Resume APPLICATION's queued work and report whether it had been paused."
  (let ((session (application-channel-endpoint application)) (resumed-p nil))
    (when session
      (with-lock-held ((channel-endpoint-lock session))
        (setf resumed-p (channel-endpoint-paused-p session)
              (channel-endpoint-paused-p session) nil))
      (when resumed-p
        (when-let ((controller (application-input-controller application)))
          (with-lock-held ((application-input-controller-lock controller))
            (sb-thread:condition-broadcast
             (application-input-controller-condition-variable controller))))))
    (not (null resumed-p))))

(-> application-world-terminal-pause (application) boolean)
(defun application-world-terminal-pause (application)
  "Hold queued work before requesting active-turn cancellation."
  (let ((session    (application-channel-endpoint application))
        (controller (application-input-controller application)))
    (unless (and session controller) (return-from application-world-terminal-pause nil))
    (with-lock-held ((channel-endpoint-lock session))
      (setf (channel-endpoint-paused-p session) t))
    (application-input-controller--request-active-turn-cancellation controller)
    (with-lock-held ((application-input-controller-lock controller))
      (sb-thread:condition-broadcast
       (application-input-controller-condition-variable controller)))
    t))

(-> world-terminal--live-job-count (application) (integer 0))
(defun world-terminal--live-job-count (application)
  "Return the number of live jobs for APPLICATION."
  (if-let ((orchestrator (application-task-presentation-orchestrator application)))
      (with-lock-held ((task-orchestrator-lock orchestrator))
        (task-orchestrator-session-live-count orchestrator))
      0))

(-> application-terminal-attached-p (application) boolean)
(defun application-terminal-attached-p (application)
  "Return true if a terminal or a structured client is attached to APPLICATION."
  (or (application-clients-attached-p application)
      (let ((terminal (and (slot-boundp application 'ui)
                           (application-ui application)
                           (terminal-ui-terminal (application-ui application)))))
        (and terminal (terminal-interactive-p terminal) t))))

(-> world-terminal-working-state-p (keyword) boolean)
(defun world-terminal-working-state-p (state)
  "Return whether STATE shows a working orb in the sidebar."
  (not (null (member state '(:active :working :cancelling)))))

(-> world-terminal--activity-locked (application (option application-input-controller)) list)
(defun world-terminal--activity-locked (application controller)
  "Return APPLICATION's activity fields. The caller holds CONTROLLER's lock when present."
  (let ((paused-p        (application-world-terminal-paused-p application))
        (active-p        nil)
        (queued-count    0)
        (steering-count  0)
        (recalled-p      nil)
        (stopping-p      t)
        (cancelling-p    nil)
        (reader-paused-p nil)
        (failed-p        nil))
    (when controller
        (setf active-p (application-input-controller-active-p controller)
              queued-count
                (deque-count (application-input-controller-work-items controller))
              steering-count
                (deque-count (application-input-controller-steering-items controller))
              recalled-p
                (not
                 (null (application-input-controller-follow-up-edit-work controller)))
              stopping-p (application-input-controller-stopping-p controller)
              cancelling-p (application-input-controller-turn-cancellation-p controller)
              reader-paused-p (application-input-controller-reader-paused-p controller)
              failed-p (not (null (application-input-controller-failure controller)))))
    (let* ((maintenance-p
             (and active-p
                  (eq (application-input-controller-active-work-kind controller) ':job-completion-maintenance)))
           (active-turn-p  (and active-p (not maintenance-p)))
           (job-live-count (world-terminal--live-job-count application))
           (waiting-for-input-p
             (and controller (not active-p) (zerop queued-count) (zerop steering-count)
                  (not recalled-p) (not stopping-p) (not cancelling-p)
                  (not reader-paused-p) (not failed-p)))
           (waiting-for-jobs-p
             (or (plusp job-live-count)
                 (and (or waiting-for-input-p maintenance-p) (not paused-p)
                      (application-job-completions--controller-admissible-p controller)
                      (application-job-completions-awaited-p application :include-terminal-p t))))
           (idle-p         (and waiting-for-input-p (not paused-p) (not waiting-for-jobs-p)))
           (state
            (cond (stopping-p
                   ':stopping)
                  (failed-p
                   ':failed)
                  (paused-p
                   ':paused)
                  (cancelling-p
                   ':cancelling)
                  (active-turn-p
                   ':active)
                  ((or maintenance-p waiting-for-jobs-p recalled-p
                       (plusp queued-count) (plusp steering-count))
                   ':working)
                  (idle-p
                   ':idle)
                  (t
                   ':starting))))
      (list :state state :idle-p (not (null idle-p))
            :waiting-for-input-p (not (null waiting-for-input-p))
            :waiting-for-jobs-p  (not (null waiting-for-jobs-p))
            :paused-p            (not (null paused-p))
            :active-turn-p       (not (null active-turn-p))
            :queued-input-count queued-count :steering-input-count steering-count
            :recalled-input-p (not (null recalled-p)) :turn-cancelling-p (not (null cancelling-p))
            :reader-paused-p (not (null reader-paused-p)) :job-live-count job-live-count))))

(-> world-terminal--client-pids (application) list)
(defun world-terminal--client-pids (application)
  "Return distinct informational PIDs for admitted interactive clients."
  (let* ((hub    (application-client-hub application))
         (routes (with-lock-held ((client-hub-lock hub))
                   (copy-list (client-hub-routes hub))))
         (pids   nil))
    (dolist (route routes)
      (when (application-client-interactive-p route)
        (when-let ((pid (world-mux-connection-client-pid (world-mux-route-connection route))))
          (pushnew pid pids))))
    (sort pids #'<)))

(-> world-terminal-status-snapshot (channel-endpoint) list)
(defun world-terminal-status-snapshot (session)
  "Return a portable, internally consistent status snapshot for SESSION."
  (let* ((application   (channel-endpoint-application session))
         (configuration (application-configuration application))
         (conversation  (application-conversation application))
         (controller    (application-input-controller application))
         (activity      (if controller
                            (with-lock-held ((application-input-controller-lock controller))
                              (world-terminal--activity-locked application controller))
                            (world-terminal--activity-locked application nil))))
    (list* :session-id
           (conversation-identifier conversation) :cwd
            (namestring (config :working-directory configuration)) :conversation-id
            (conversation-identifier conversation) :conversation-display-id
            (conversation-identifier-display (conversation-identifier conversation))
            :conversation-title   (conversation-title conversation)
            :conversation-persisted-p
            (not (null (conversation-persisted-p conversation))) :model
            (config :model configuration) :reasoning-effort
            (config :reasoning-effort configuration) :permission-mode
            (application-permission-mode application)
            :message-count        (conversation-message-count conversation)
            :mention-count
            (if-let ((person (application-world-human-identifier application)))
                (gethash person (conversation-channel-mention-counts conversation) 0)
                0)
            :terminal-attached-p  (application-terminal-attached-p application)
            :terminal-client-pids (world-terminal--client-pids application)
            :created-at           (channel-endpoint-created-at session) activity)))

;;;; -- World-Terminal Terminal Ownership --


(-> channel-endpoint-endpoint-live-p (channel-endpoint) boolean)
(defun channel-endpoint-endpoint-live-p (session)
  "Return true if SESSION can accept channel requests."
  (with-lock-held ((channel-endpoint-lock session))
    (channel-endpoint-admits-attachment-p session)))

(-> channel-endpoint-serving-p (channel-endpoint) boolean)
(defun channel-endpoint-serving-p (session)
  "Return whether SESSION's owner and input controller can serve it.

Call with the runtime lock held; do not acquire the controller or world server
lock. Controller callbacks take the runtime lock while holding their own lock.
Sample its monotonic stopping flag alongside its failure state instead."
  (let* ((application (channel-endpoint-application session))
         (controller  (application-input-controller application))
         (owner       (channel-endpoint-owner-thread session)))
    (and owner (thread-alive-p owner)
         controller (null (application-input-controller-failure controller))
         (not (application-input-controller-stopping-p controller)) t)))

(-> channel-endpoint-admits-attachment-p (channel-endpoint) boolean)
(defun channel-endpoint-admits-attachment-p (session)
  "Return true while SESSION admits a new terminal: it is neither stopping nor committed to close.

Call it with SESSION's runtime lock held, the lock a committed close takes
before it checks for a controlling terminal, so no terminal is admitted
between that check and the close."
  (and (not (channel-endpoint-closing-p session))
       (channel-endpoint-serving-p session)))

(-> world-terminal-finish-attachments
    ((option application) &key (:status (option (integer 0 255))) (:message (option string)) (:details list))
    boolean)
(defun world-terminal-finish-attachments (application &key status message details)
  "Close the channel subscriptions with the status for the outer launcher."
  (when (and application (application-clients-attached-p application))
    (application-client-hub-close application ':channel-exit
                                  :data (list :status status :message message :details details))
    t))

(-> world-terminal-start (application) channel-endpoint)
(defun world-terminal-start (application)
  "Install the in-process channel runtime for APPLICATION."
  (let ((session (make-instance 'channel-endpoint :application application)))
    (when-let ((previous (application-channel-endpoint application)))
      (with-lock-held ((channel-endpoint-lock previous))
        (setf (channel-endpoint-paused-p session) (channel-endpoint-paused-p previous))))
    (application-client-hub-reopen application)
    (setf (application-channel-endpoint application) session)
    (when-let ((server (application-world-server application)))
      (application-mission-schedules-host application server))
    session))

(-> world-terminal-stop (application) null)
(defun world-terminal-stop (application)
  "Close logical attachments and release the channel runtime for APPLICATION."
  (when-let ((session (application-channel-endpoint application)))
    (with-lock-held ((channel-endpoint-lock session))
      (setf (channel-endpoint-closing-p session) t))
    (application-client-hub-close application ':channel-closed)
    (setf (application-channel-endpoint application) nil))
  nil)
