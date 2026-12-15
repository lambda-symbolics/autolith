(in-package #:autolith)

;;;; -- Channel Deletion Tests --

(-> channel-deletion-tests--call (function) null)
(defun channel-deletion-tests--call (function)
  "Call FUNCTION with a standalone application holding its real conversation lease."
  (multiple-value-bind (application root terminal tool)
      (application-operation-tests--application)
    (declare (ignore terminal tool))
    (unwind-protect
         (let* ((configuration (application-configuration application))
                (conversation  (application-conversation application)))
           (conversation-append-user-message conversation "delete command fixture")
           (world-register-conversation configuration conversation)
           (setf (application-conversation-lease application)
                 (conversation-lease-acquire configuration (conversation-identifier conversation)))
           (funcall function application configuration))
      (application-release-conversation-lease application)
      (tool-registry-close-runtime-state (application-tool-registry application))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> channel-deletion-tests--choose ((member nil :keep :remove) function) t)
(defun channel-deletion-tests--choose (choice function)
  "Call FUNCTION with CHOICE as the answer to the deletion approval."
  (test-call-with-function-replacements
   (list (list 'application-select-approval
               (lambda (application &key kind title entry items)
                 (declare (ignore application title entry))
                 (test-assert (and (eq kind ':channel-deletion) (equal (getf (first items) :name) "keep"))
                              "The first choice is to keep the channel.")
                 choice)))
   function))

(-> test-delete-channel-targets () null)
(defun test-delete-channel-targets ()
  "Test that deletion resolves unique prefixes and protects unresolved targets and the inbox."
  (channel-deletion-tests--call
   (lambda (application configuration)
     (let* ((current         (application-conversation application))
            (identifier      (conversation-identifier current))
            (lease           (application-conversation-lease application))
            (original-delete (fdefinition 'cl:delete)))
       (world-tests--persisted-conversation configuration "delete-other-one" 1000)
       (world-tests--persisted-conversation configuration "delete-other-two" 1001)
       (application-operation-install-bindings application)
       (test-assert (and (not (eq 'delete 'cl:delete))
                         (application-operation-find application 'delete)
                         (find "(delete" (application-operation-completion-entries application)
                               :key (lambda (item) (getf item :name)) :test #'equal))
                    "delete has a canonical project binding and completion")
       (dolist (choice '(nil :keep))
         (channel-deletion-tests--choose
          choice
          (lambda () (application-operation-call application "delete")))
         (test-assert (and (eq current (application-conversation application))
                           (eq lease (application-conversation-lease application))
                           (conversation-lease-busy-p configuration identifier)
                           (world-channel-find (world-load configuration) identifier))
                      "canceling leaves the attachment, lease and channel untouched"))
       (test-call-with-function-replacements
        (list
         (list 'application-select-approval
               (lambda (&rest arguments)
                 (declare (ignore arguments))
                 (error "An unresolved target reached deletion approval.")))
         (list 'channel-remove
               (lambda (&rest arguments)
                 (declare (ignore arguments))
                 (error "An unresolved target reached channel removal."))))
        (lambda ()
          (dolist (designator '("delete-other" "not-a-channel"))
            (application-operation-call application "delete" designator)
            (let ((world (world-load configuration)))
              (test-assert (and (world-channel-find world identifier)
                                (world-channel-find world "delete-other-one")
                                (world-channel-find world "delete-other-two"))
                           "All channels are present after an unresolved deletion request.")))))
       (test-assert
        (handler-case (progn (application-operation-call application "delete" "inbox") nil)
          (configuration-error () t))
        "the inbox is protected before confirmation")
       (channel-deletion-tests--choose
        ':remove
        (lambda ()
          (test-assert (eq (application-lisp-evaluation-status
                            (application-lisp-evaluate "(delete \"delete-other-o\")" :application application))
                           ':ok)
                       "the canonical Lisp command accepts a unique prefix")))
       (let ((world (world-load configuration)))
         (test-assert (and (null (world-channel-find world "delete-other-one"))
                           (world-channel-find world "delete-other-two")
                           (eq current (application-conversation application))
                           (eq original-delete (fdefinition 'cl:delete)))
                      "only the selected other channel is removed and CL:DELETE is untouched")))))
  nil)

(-> channel-deletion-tests--set-routes (application list) null)
(defun channel-deletion-tests--set-routes (application routes)
  "Set the test ROUTES of APPLICATION without opening a transport."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (setf (client-hub-routes hub) routes)))
  nil)

(-> channel-deletion-tests--invoke (application world-mux-route (member nil :keep :remove)
                                    &key (:target (option string))) t)
(defun channel-deletion-tests--invoke (application route choice &key target)
  "Invoke deletion of TARGET as ROUTE with CHOICE as the approval answer."
  (channel-deletion-tests--choose
   choice
   (lambda ()
     (application-clients-call-as-work
      application
      (lambda ()
        (let ((*application-client-route* route))
          (if target
              (application-operation-call application "delete" target)
              (application-operation-call application "delete"))))))))

(-> test-delete-channel-hosted () null)
(defun test-delete-channel-hosted ()
  "Test that confirmed removal waits for the invoking route to leave the channel."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests--persisted-conversation configuration "delete-root" 1000)
     (world-tests--child-conversation configuration "delete-child" :root "delete-root"
                                      :parent "delete-root" :name "delete-helper"
                                      :created-at                        1001)
     (world-server-open server (list :channel "delete-child"))
     (let* ((source    (world-host-application (world-server--find-host server "delete-child")))
            (inbox     (channel-identifier (world-inbox-channel (world-load configuration))))
            (route     (make-world-mux-route :channel-id "delete-child" :topics '(:navigate)))
            (publish-p nil)
            (notices   nil))
       (channel-deletion-tests--set-routes source (list route))
       (unwind-protect
            (test-call-with-function-replacements
             (list (list 'world-mux-route-publish
                         (lambda (recipient topic &key cursor data operation-id)
                           (declare (ignore cursor operation-id))
                           (push (list recipient topic data) notices)
                           publish-p)))
             (lambda ()
               (channel-deletion-tests--invoke source route nil)
               (test-assert (and (null notices) (null (world-server--find-host server inbox)))
                            "Dismissing the approval does not start navigation.")
               (let ((cancelled-p nil))
                 (test-call-with-function-replacements
                  (list (list 'application-input-controller--request-active-turn-cancellation
                              (lambda (controller &key pause-queued-work-p)
                                (declare (ignore controller pause-queued-work-p))
                                (setf cancelled-p t))))
                  (lambda ()
                    (test-call-with-function-replacements
                     (list (list 'world-server-open
                                 (lambda (server arguments)
                                   (declare (ignore server arguments))
                                   (error 'configuration-error :message "Destination unavailable."))))
                     (lambda ()
                       (test-assert (handler-case
                                        (progn (channel-deletion-tests--invoke source route ':remove) nil)
                                      (configuration-error () t))
                                    "Deletion is refused if the destination cannot be opened.")))
                    (test-assert (null notices) "No navigation is sent if the destination failed to open.")
                    (test-assert (handler-case
                                     (progn (channel-deletion-tests--invoke source route ':remove) nil)
                                   (configuration-error () t))
                                 "Deletion is refused if navigation fails.")))
                 (test-assert (and (not cancelled-p)
                                   (application-client-route-attached-p source route))
                              "A failed handoff leaves the source work and subscription in place."))
               (setf notices nil publish-p t)
               (channel-deletion-tests--invoke source route ':remove :target "delete-root")
               (test-assert (equal notices (list (list route ':navigate (list :channel-id inbox))))
                            "Only the invoking route receives navigation to the inbox.")
               (test-assert (world-channel-find (world-load configuration) "delete-child")
                            "The channel is not removed before the route leaves.")
               (channel-deletion-tests--set-routes source nil)
               (test-assert (task-tests--wait-until
                             (lambda () (not (world-channel-find (world-load configuration) "delete-root"))) 30)
                            "The selected ancestor is removed after the route leaves.")
               (test-assert (and (null (world-channel-find (world-load configuration) "delete-child"))
                                 (null (world-server--find-host server "delete-child"))
                                 (world-host-live-p (world-server--find-host server inbox)))
                            "Removal releases the child host and leaves a live inbox.")))
         (channel-deletion-tests--set-routes source nil)))))
  nil)

(-> test-delete-channel-hosted-refusals () null)
(defun test-delete-channel-hosted-refusals ()
  "Test that removal refuses another attached route, running work and queued execution."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (dolist (mode '(:observer :running :execution))
       (let ((identifier (format nil "delete-~(~A~)" mode)))
         (world-tests--persisted-conversation configuration identifier 1000)
         (world-server-open server (list :channel identifier))
         (let* ((source         (world-host-application (world-server--find-host server identifier)))
                (controller     (application-input-controller source))
                (route          (make-world-mux-route :channel-id identifier :topics '(:navigate)))
                (observer       (when (eq mode ':observer) (make-world-mux-route :channel-id identifier)))
                (refused        (sb-thread:make-semaphore))
                (busy           (fdefinition 'channel--busy))
                (observed-state nil)
                (queued-job     nil)
                (external-p     nil))
           (channel-deletion-tests--set-routes source (if observer (list route observer) (list route)))
           (unwind-protect
                (test-call-with-function-replacements
                 (list (list 'world-mux-route-publish
                             (lambda (recipient topic &key cursor data operation-id)
                               (declare (ignore cursor data operation-id))
                               (test-assert (and (eq recipient route) (eq topic ':navigate))
                                            "Navigation is sent to the invoking route.")
                               t))
                       (list 'channel--busy
                             (lambda (channel tool-name &key (state ':leased))
                               (when (equal channel identifier)
                                  (setf observed-state state)
                                  (sb-thread:signal-semaphore refused))
                               (funcall busy channel tool-name :state state))))
                 (lambda ()
                   (channel-deletion-tests--invoke source route ':remove)
                   (when (eq mode ':running)
                     (test-assert (task-tests--wait-until
                                   (lambda () (not (application-input-controller-busy-p controller))) 5)
                                  "The deletion command finishes before unrelated work starts.")
                     (application-input-controller-begin-external-work controller)
                     (setf external-p t))
                   (when (eq mode ':execution)
                     (let ((orchestrator (application--task-orchestrator source)))
                       (setf queued-job
                             (job-pool-submit (task-orchestrator-execution-pool orchestrator)
                                              (lambda (job) (declare (ignore job)) nil)
                                              :inline-only-p t))))
                   (channel-deletion-tests--set-routes source (when observer (list observer)))
                   (test-assert (sb-thread:wait-on-semaphore refused :timeout 15)
                                "Removal is refused after the invoking route leaves.")
                   (test-assert (and (eq observed-state (if observer ':attached ':running))
                                     (world-channel-find (world-load configuration) identifier))
                                "Removal is refused for the current channel state.")))
             (when queued-job
               (job-cancel queued-job)
               (job-await queued-job :timeout-seconds 5))
             (when external-p
               (application-input-controller-finish-external-work controller))
             (channel-deletion-tests--set-routes source nil)))))))
  nil)
