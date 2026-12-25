(in-package #:autolith)

;;;; -- Channel Deletion --

(-> application-client--deletion-route-live-p (world-mux-route) boolean)
(defun application-client--deletion-route-live-p (route)
  "Return true if ROUTE can receive its result. Hold the connection lock."
  (let ((connection (world-mux-route-connection route)))
    (and (world-mux-route-ready-p route)
         (not (world-mux-route-close-reason route))
         (not (world-mux-connection-reason connection))
         (not (world-mux-connection-draining-p connection))
         t)))

(-> application-client--authorize-deletion (application world-mux-route) null)
(defun application-client--authorize-deletion (application route)
  "Require a live, writable route with an authenticated principal."
  (unless (and (world-mux-route-principal route)
               (equal *application-interaction-owner* (world-mux-route-principal route))
               (not (world-mux-route-watches-p route)))
    (world-mux-reject ':permission-denied "This subscription cannot delete channels."))
  (unless (and (application-client-route-attached-p application route)
               (with-lock-held ((world-mux-connection-lock (world-mux-route-connection route)))
                 (application-client--deletion-route-live-p route)))
    (world-mux-reject ':conflict "The subscription is no longer admitted."))
  nil)

(-> application-client--deletion-source-live-p (application string) boolean)
(defun application-client--deletion-source-live-p (application source)
  "Return true if SOURCE is the live host of APPLICATION."
  (let* ((server (application-world-server application))
         (host   (and server (world-server--find-host server source))))
    (and host (eq application (world-host-application host)) (world-host-live-p host))))

(-> application-client-resolve-deletion (application world-mux-route (option string)) list)
(defun application-client-resolve-deletion (application route designator)
  "Resolve DESIGNATOR from ROUTE and return the exact subtree for display."
  (let* ((server       (application-world-server application))
         (source       (world-mux-route-channel-id route))
         (target       (if (or (null designator) (equal designator source))
                           source
                           (getf (world-catalogue-resolve (world-server-catalogue server) designator :channel-id source)
                                 :channel-id)))
         (world        (world-load (application-configuration application)))
         (row          (world-channel-find world target))
         (conversation (application-conversation application)))
    (cond
      (row
       (when (channel-inbox-p row)
         (world-mux-reject ':permission-denied "The inbox cannot be deleted."))
       (append (list :source source :target target :channels (channel--subtree world target))
               (when-let ((title (channel-title row)))
                 (list :title title))))
      ((and (equal target source) (application-client--deletion-source-live-p application source))
       (when (conversation-inbox-p conversation)
         (world-mux-reject ':permission-denied "The inbox cannot be deleted."))
       (append (list :source source :target source :channels (list source))
               (when-let ((title (conversation-title conversation)))
                 (list :title title))))
      (t
       (world-mux-reject ':not-found "The target is not a recorded channel.")))))

(-> application-client--prepare-fresh-deletion (application string &key (:target string) (:scope list)) null)
(defun application-client--prepare-fresh-deletion (application source &key target scope)
  "Register an unrecorded SOURCE after confirming its exact singleton SCOPE.
A later refusal retains the registration. A registration failure may leave the conversation persisted."
  (let ((configuration (application-configuration application))
        (conversation  (application-conversation application)))
    (when (and (equal source target) (equal scope (list source))
               (not (world-channel-find (world-load configuration) source)))
      (unless (and (application-client--deletion-source-live-p application source)
                   (not (conversation-inbox-p conversation)))
        (world-mux-reject ':conflict "The deletion source is no longer available."))
      (unless (world-inbox-channel (world-load configuration))
        (world-mux-reject ':conflict "There is no inbox to move to. Nothing was deleted."))
      (with-recursive-lock-held ((conversation-append-lock conversation))
        (unless (conversation-persisted-p conversation)
          (conversation-append-record
           conversation
           (cons ':configuration
                 (list :model            (conversation-model conversation)
                       :model-provider   (conversation-model-provider conversation)
                       :reasoning-effort (conversation-reasoning-effort conversation))))))
      (world-register-conversation configuration conversation)))
  nil)

(-> application-client--quiesce-deletion-source (application world-mux-route string) null)
(defun application-client--quiesce-deletion-source (application route operation)
  "Retire the invoking route and wait for its exact host to release its lease."
  (let* ((server (application-world-server application))
         (source (world-mux-route-channel-id route))
         (host   (world-server--find-host server source)))
    (unless (and host (eq application (world-host-application host)))
      (world-mux-reject ':stale-incarnation "The subscribed channel is unavailable."))
    (let ((state (world-server--commit-idle-close host :route route :operation-id operation)))
      (case state
        (:closing
         (let ((thread (world-host-thread host)))
           (when (and thread (not (eq thread (current-thread))))
             (sb-thread:join-thread thread :default nil)))
         (when (world-host-reserved-p host)
           (channel--busy source "(delete)" :state ':hosted)))
        (:stale
         (world-mux-reject ':conflict "The subscription is no longer admitted."))
        (otherwise
         (channel--busy source "(delete)" :state state)))))
  nil)

(-> application-client-delete-channel (application world-mux-route list) list)
(defun application-client-delete-channel (application route fields)
  "Delete exactly the channels listed in FIELDS and return the physical receipt."
  (application-client--authorize-deletion application route)
  (let* ((configuration (application-configuration application))
         (source        (world-mux-route-channel-id route))
         (target        (getf fields :target))
         (scope         (getf fields :channels))
         (operation     *application-interaction-operation-id*)
         (current-p     (member source scope :test #'equal))
         (destination   nil)
         (committed-p   nil))
    (unless (equal source (getf fields :source))
      (world-mux-reject ':invalid-arguments "The deletion source must match the subscription."))
    (handler-case
        (progn
          (application-client--prepare-fresh-deletion application source :target target :scope scope)
          (channel-remove
           configuration (list target) :tool-name "(delete)" :expected-scope scope
           :quiesce-function
           (lambda (channels)
             (let ((inbox (when current-p (world-inbox-channel (world-load configuration)))))
               (when (and current-p (not inbox))
                 (world-mux-reject ':conflict "There is no inbox to move to. Nothing was deleted."))
               (setf destination (and inbox (channel-identifier inbox))))
             (channel--quiesce configuration (remove source channels :test #'equal) "(delete)")
             (application-client--authorize-deletion application route)
             (when current-p
               (application-client--quiesce-deletion-source application route operation)))
           :on-commit (lambda () (setf committed-p t))))
      (error (condition)
        (cond
          (committed-p
           (autolith-protocol::world-mux--report-failure "After channel deletion committed" condition))
          ((typep condition '(or autolith-error file-error))
           (world-mux-reject ':conflict
                              (if (typep condition 'channel-removal-refusal)
                                  (autolith-error-message condition)
                                  "Channel removal did not complete.")
                              (list :operation-id operation :source source
                                    :source-available-p
                                     (or (handler-case
                                             (not (null (world-channel-find (world-load configuration) source)))
                                           ((or autolith-error file-error) () nil))
                                         (application-client--deletion-source-live-p application source)))))
          (t
           (error condition)))))
    (append (list :status ':deleted :source source :target target :operation-id operation)
            (when destination
              (list :destination destination)))))

(define-application-command application--builtin-delete-command
    (:name              "delete"
     :argument          "[TARGET]"
     :description       "delete an idle channel and its nested channels"
     :tip               "A channel name, path or ID selects another channel."
     :busy-behavior     :execute
     :terminal-behavior :shared)
    (application &optional target)
  (declare (ignore application target))
  (error 'configuration-error :message "Delete channels in the client."))
