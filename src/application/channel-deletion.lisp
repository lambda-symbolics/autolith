(in-package #:autolith)

;;;; -- Channel Deletion --

(defparameter *application-delete-confirmation-message* "Confirm and submit Delete in your client."
  "The refusal presented when Delete has no local confirmation path.")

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

(-> application-client-resolve-deletion (application world-mux-route (option string)) list)
(defun application-client-resolve-deletion (application route designator)
  "Resolve DESIGNATOR from ROUTE and return the exact durable subtree for display."
  (let* ((server (application-world-server application))
         (source (world-mux-route-channel-id route))
         (target (if designator
                     (getf (world-catalogue-resolve (world-server-catalogue server) designator :channel-id source)
                           :channel-id)
                     source))
         (world  (world-load (application-configuration application)))
         (row    (world-channel-find world target)))
    (unless row
      (world-mux-reject ':not-found "The target is not a recorded channel."))
    (when (channel-inbox-p row)
      (world-mux-reject ':permission-denied "The inbox cannot be deleted."))
    (append (list :source source :target target :channels (channel--subtree world target))
            (when-let ((title (channel-title row)))
              (list :title title)))))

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
  "Delete exactly the confirmed scope in FIELDS and return the physical receipt."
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
         :on-commit (lambda () (setf committed-p t)))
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
                                    (handler-case
                                        (not (null (world-channel-find (world-load configuration) source)))
                                      ((or autolith-error file-error) () nil)))))
          (t
           (error condition)))))
    (append (list :status ':deleted :source source :target target :operation-id operation)
            (when destination
              (list :destination destination)))))

(define-application-command application--builtin-delete-command
    (:name              "delete"
     :argument          "[TARGET]"
     :description       "delete an idle channel and its nested channels after confirmation"
     :tip               "A channel name, path or ID selects another channel. Confirm Delete in your client."
     :busy-behavior     :execute
     :terminal-behavior :shared)
    (application &optional target)
  (declare (ignore target))
  (application-present-document application (document-line *application-delete-confirmation-message* :level ':error)))
