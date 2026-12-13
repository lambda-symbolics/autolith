(in-package #:autolith)

;;;; -- Channel Deletion --

(-> application--delete-channel
    (application string &key (:tool-name string) (:allow-unrecorded-p boolean)) null)
(defun application--delete-channel (application identifier &key (tool-name "(delete)") (allow-unrecorded-p t))
  "Remove IDENTIFIER through the durable removal boundary and present its outcome.

When ALLOW-UNRECORDED-P is true, an idle host with no durable channel may also
be released. Otherwise, a missing channel is reported as an error."
  (let* ((configuration (application-configuration application))
         (removed       (if (or (not allow-unrecorded-p)
                                (world-channel-find (world-load configuration) identifier)
                                (progn
                                  (channel--quiesce configuration (list identifier) tool-name)
                                  ;; Its final work may have persisted it before quiescence.
                                  (world-channel-find (world-load configuration) identifier)))
                            (channel-remove configuration (list identifier) :tool-name tool-name)
                            1)))
    (application-present
     application
     (terminal-notice-line
      (format nil "deleted channel ~A and ~D nested channel~:P"
              (conversation-identifier-display identifier) (1- removed)))))
  nil)

(-> application--channel-deletion-ready-p (list) boolean)
(defun application--channel-deletion-ready-p (request)
  "Return whether REQUEST's invoking command and terminal attachment have left."
  (let* ((source     (getf request :source))
         (controller (application-input-controller source)))
    (and (or (null controller)
             (null (getf request :work))
             (with-lock-held ((application-input-controller-lock controller))
               (not (eq (application-input-controller-active-work controller)
                        (getf request :work)))))
         (not (application-client-route-attached-p source (getf request :route))))))

(-> application--finish-channel-deletion (application list) null)
(defun application--finish-channel-deletion (application request)
  "Finish a confirmed REQUEST on the destination channel, outside its former host.

Wait for the initiating work and attachment unless the destination is stopping.
Fresh removal validation refuses other attached clients, new work, descendants
in use, and competing leases."
  (let ((controller (application-input-controller application)))
    (handler-case
        (loop until (application-input-controller-exit-requested-p controller)
              when (application--channel-deletion-ready-p request)
                do (return (application--delete-channel application (getf request :target)))
              do (sleep 0.01))
      (autolith-error (condition)
        (application-present application
                             (terminal-failure-line (autolith-error-message condition))))))
  nil)

(-> application--handoff-channel-deletion (application string string) null)
(defun application--handoff-channel-deletion (application identifier destination)
  "Move only the invoking route to DESTINATION and queue deletion after it leaves."
  (let ((server     (application-world-server application))
        (controller (application-input-controller application))
        (route      *application-client-route*))
    (unless (and server controller (application-client-route-attached-p application route))
      (error 'configuration-error :message "The client is no longer subscribed to this channel."))
    (world-server-open server (list :channel destination))
    (let* ((host    (world-server--find-host server destination))
           (target  (and host (application-input-controller (world-host-application host))))
           (work    (with-lock-held ((application-input-controller-lock controller))
                      (application-input-controller-active-work controller)))
           (request (list :source application :target identifier :work work :route route)))
      (unless target
        (error 'configuration-error :message "The destination channel is not ready; nothing was deleted."))
      (unless (application-client-route-navigate application route destination)
        (error 'configuration-error :message "Could not switch to the destination channel. No channel was deleted."))
      (unless (application-input-controller-enqueue-work target (list :channel-deletion request))
        (error 'configuration-error :message "The destination channel stopped; nothing was deleted."))
      ;; Do not interrupt the source turn unless the handoff was accepted.
      (application-input-controller--request-active-turn-cancellation controller :pause-queued-work-p t)))
  nil)

(-> application--standalone-deletion-ready-p (application) boolean)
(defun application--standalone-deletion-ready-p (application)
  "Return whether replacing APPLICATION's runtime would leave no unrelated work.

Permit the invoking local command on its own main thread, but refuse a provider
turn, external work on another thread, pending input, and live asynchronous jobs."
  (let ((controller   (application-input-controller application))
        (orchestrator (application--task-orchestrator application)))
    (and (or (null orchestrator)
             (zerop (task-orchestrator-session-live-count orchestrator)))
         (or (null controller)
             (with-lock-held ((application-input-controller-lock controller))
               (and (every #'deque-empty-p (application-input-controller--queues controller))
                    (null (application-input-controller-follow-up-edit-work controller))
                    (or (not (application-input-controller-active-p controller))
                        (and (eq (current-thread) (application-input-controller-main-thread controller))
                             (member (application-input-controller-active-work-kind controller)
                                     '(:lisp :native-lisp :client-work))
                             t))))))))

(-> application--resume-deletion-inbox (application string) application)
(defun application--resume-deletion-inbox (application identifier)
  "Claim the inbox identified by IDENTIFIER and install it in APPLICATION."
  (multiple-value-bind (conversation lease acquired-p)
      (application--conversation-load-owned
       application (application-configuration application) identifier)
    (let ((completed-p nil))
      (unwind-protect
           (prog1
               (application--install-owned-conversation
                application conversation :conversation-lease lease :deletion-inbox-p t)
             (setf completed-p t))
        (unless completed-p
          (when acquired-p
            (conversation-lease-release lease)))))))

(-> application--delete-current-channel (application string) null)
(defun application--delete-current-channel (application identifier)
  "Move the invoking client outside IDENTIFIER's subtree, then remove it safely."
  (let* ((world       (application-world application))
         (inbox       (world-inbox-channel world))
         (destination (and inbox (channel-identifier inbox))))
    (unless destination
      (error 'configuration-error :message "There is no inbox to move to; nothing was deleted."))
    (cond
      (*application-client-route*
       (application--handoff-channel-deletion application identifier destination))
      ((application-clients-attached-p application)
       (channel--busy identifier "(delete)" :state ':attached))
      ((not (application--standalone-deletion-ready-p application))
       (channel--busy identifier "(delete)" :state ':running))
      (t
       ;; Claim the inbox before retiring the previous runtime.
       (application--resume-deletion-inbox application destination)
       (application-render-records application)
       (application--delete-channel application identifier))))
  nil)

(define-application-command application--builtin-delete-command
    (:name              "delete"
     :argument          "[ID]"
     :description       "delete a channel and its nested channels after confirmation"
     :tip               "deletes this channel by default, stopping its turn once confirmed; a channel ID or an agent's name selects another."
     :busy-behavior     :execute
     :terminal-behavior :exclusive)
    (application &optional (identifier nil identifier-p))
  (let* ((world   (application-world application))
         (current (conversation-identifier (application-conversation application)))
         (target  (if identifier-p
                      (and identifier
                           (application--channel-or-ask application (princ-to-string identifier)
                                                        :title "delete which channel?"
                                                        :usage "Usage: (delete \"NAME-OR-PATH\")"))
                      current))
         (channel (and target (world-channel-find world target))))
    (unless target
      (return-from application--builtin-delete-command ':continue))
    (unless channel
      (application-present application (terminal-failure-line "That channel no longer exists. Nothing was deleted."))
      (return-from application--builtin-delete-command ':continue))
    (when (channel-inbox-p channel)
      (error 'configuration-error :message "The inbox cannot be deleted."))
    (when (eq ':remove
              (application-select-approval
               application
               :kind  ':channel-deletion
               :title "Delete channel?"
               :entry (format nil "Delete channel ~A and every channel nested in it."
                              (conversation-identifier-display target))
               :items (reverse
                       (application--channel-remove-confirm-items
                        (list :name (or (channel-title channel)
                                        (conversation-identifier-display target)))))))
      ;; Nothing, including client movement, precedes explicit confirmation.
      (if (member current (channel--subtree world target) :test #'string=)
          (application--delete-current-channel application target)
          (application--delete-channel application target))))
  ':continue)
