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
     (let ((metadata *application-client-submission*))
       (application-clients-call-as-work
        application
        (lambda ()
          (let ((*application-client-route*      route)
                (*application-client-submission* metadata))
            (if target
                (application-operation-call application "delete" target)
                (application-operation-call application "delete")))))))))

(-> channel-deletion-tests--check-handoff-refusals (application) null)
(defun channel-deletion-tests--check-handoff-refusals (source)
  "Test that failure to open the destination or report the result leaves SOURCE attached."
  (let ((route                           (make-world-mux-route :channel-id (conversation-identifier (application-conversation source))))
        (*application-client-submission* (list :deletion nil))
        (cancelled-p                     nil))
    (channel-deletion-tests--set-routes source (list route))
    (unwind-protect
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
            (test-assert (handler-case
                             (progn (channel-deletion-tests--invoke source route ':remove) nil)
                           (configuration-error () t))
                         "Deletion requires a route subscribed to the result.")
            (test-assert (and (not cancelled-p)
                              (application-client-route-attached-p source route))
                         "A failed handoff leaves the source work and subscription in place.")))
      (channel-deletion-tests--set-routes source nil)))
  nil)

(-> channel-deletion-tests--answer (world-mux-route list &key (:action keyword) (:value t)) keyword)
(defun channel-deletion-tests--answer (route descriptor &key action value)
  "Return the status or error code for ROUTE's answer to DESCRIPTOR."
  (handler-case
      (getf (world-mux-call (world-mux-route-connection route) ':answer-interaction
                            :route      route
                            :channel-id (world-mux-route-channel-id route)
                            :fields     (list :interaction-id (getf descriptor :id)
                                          :revision           (getf descriptor :revision)
                                          :action             action
                                          :value              value))
            :status)
    (world-mux-request-error (condition)
      (world-mux-request-error-code condition))))

(-> test-delete-channel-hosted () null)
(defun test-delete-channel-hosted ()
  "Test that native deletion requires the owner's approval and waits for the source route to leave."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests--persisted-conversation configuration "delete-root" 1000)
     (world-tests--child-conversation configuration "delete-child" :root "delete-root"
                                      :parent "delete-root" :name "delete-helper"
                                      :created-at                        1001)
     (world-server-open server (list :channel "delete-child"))
     (let ((inbox  (channel-identifier (world-inbox-channel (world-load configuration))))
           (topics '(:work-finished :interaction-opened :interaction-updated :interaction-settled)))
       (labels ((retained-p ()
                 "Return whether both channels that the command would delete are present."
                 (let ((world (world-load configuration)))
                   (and (world-channel-find world "delete-root")
                        (world-channel-find world "delete-child"))))

                (exercise (connection approve-p)
                  "Submit Delete and check the approval and settlement received by the submitting route."
                  (let ((available (sb-thread:make-semaphore))
                        (events    (make-deque))
                        (lock      (make-lock "Native delete events")))
                    (flet ((receive (event)
                             "Record the opening or completion of one invocation."
                             (let ((fields (rest event)))
                               (when (member (getf fields :topic) '(:interaction-opened :work-finished))
                                 (with-lock-held (lock)
                                   (deque-push-back events fields))
                                 (sb-thread:signal-semaphore available))))

                           (next-event (topic)
                             "Return the data of the next event and require TOPIC."
                             (sb-thread:wait-on-semaphore available)
                             (with-lock-held (lock)
                               (let ((fields (deque-pop-front events)))
                                 (test-assert (eq (getf fields :topic) topic)
                                              "Delete publishes an approval only when the owner can answer it.")
                                 (getf fields :data)))))
                      (let ((owner       (world-mux-subscribe connection :channel-id "delete-child"
                                                             :topics                 (if approve-p topics '(:work-finished))
                                                             :fields                 (when approve-p '(:approves-p t))
                                                             :event-function         #'receive))
                            (destination nil))
                        (dolist (confirm-p (if approve-p '(nil t) '(nil)))
                          (let* ((receipt  (world-mux-call connection ':invoke :channel-id "delete-child"
                                                          :route                           owner
                                                          :fields                          '(:operation "delete" :arguments ("delete-root"))))
                                 (identity (getf receipt :submission-id)))
                            (test-assert (non-empty-string-p identity) "The native Delete invocation is admitted.")
                            (when approve-p
                              (let ((approval (next-event ':interaction-opened)))
                                (test-assert (and (eq (getf approval :kind) ':approval)
                                                  (eq (getf (getf approval :content) :kind) ':channel-deletion))
                                             "The owner receives a channel deletion approval.")
                                (when confirm-p
                                  (let ((sibling (world-mux-subscribe connection :channel-id "delete-child"
                                                                      :topics topics :fields '(:approves-p t))))
                                    (unwind-protect
                                         (test-assert (eq ':conflict
                                                          (channel-deletion-tests--answer sibling approval
                                                                                          :action ':choose :value "remove"))
                                                      "A sibling on the same connection cannot approve Delete.")
                                      (world-mux-unsubscribe sibling))))
                                (test-assert (eq ':accepted
                                                 (if confirm-p
                                                     (channel-deletion-tests--answer owner approval :action ':choose :value "remove")
                                                     (channel-deletion-tests--answer owner approval :action ':cancel :value ':null)))
                                             "The submitting route can cancel or confirm its approval.")))
                            (let ((finished (next-event ':work-finished)))
                              (test-assert (equal (getf finished :submission-id) identity)
                                           "The owner receives the completion of its invocation.")
                              (if confirm-p
                                  (let ((result (getf finished :result)))
                                    (test-assert (and (eq (getf finished :kind) ':channel-deletion)
                                                      (equal result (list :deletion ':accepted :destination inbox)))
                                                 "The confirmed completion identifies the navigation destination.")
                                    (setf destination (getf result :destination)))
                                  (test-assert (and (not (eq (getf finished :kind) ':channel-deletion))
                                                    (retained-p)
                                                    (null (world-server--find-host server inbox)))
                                               "Without confirmation, both channels are present and no handoff starts.")))))
                        (values owner destination))))))
         (world-server-tests--call-with-mux
          server
          (lambda (connection)
            (world-mux-unsubscribe (exercise connection nil))))
         (world-server-tests--call-with-mux
          server
          (lambda (connection)
            (multiple-value-bind (source destination) (exercise connection t)
              (let ((route (world-mux-subscribe connection :channel-id destination :topics '(:state))))
                (test-assert (retained-p) "The channels are present before the invoking route leaves.")
                (world-mux-unsubscribe source)
                (test-assert (task-tests--wait-until
                              (lambda () (not (world-channel-find (world-load configuration) "delete-root"))) 30)
                             "The selected ancestor is removed after the source route leaves.")
                (test-assert (and (null (world-channel-find (world-load configuration) "delete-child"))
                                  (null (world-server--find-host server "delete-child"))
                                  (equal (getf (world-mux-call connection ':state :channel-id destination :route route)
                                               :session-id)
                                         destination))
                             "The child is removed and the client can use the destination."))))
          :capabilities '(:approvals))
         (world-tests--persisted-conversation configuration "delete-refusals" 1002)
         (world-server-open server (list :channel "delete-refusals"))
         (channel-deletion-tests--check-handoff-refusals
          (world-host-application (world-server--find-host server "delete-refusals")))))))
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
                (route          (make-world-mux-route :channel-id identifier :topics '(:work-finished)))
                (observer       (when (eq mode ':observer) (make-world-mux-route :channel-id identifier)))
                (refused        (sb-thread:make-semaphore))
                (busy           (fdefinition 'channel--busy))
                (observed-state nil)
                (queued-job     nil)
                (external-p     nil))
           (channel-deletion-tests--set-routes source (if observer (list route observer) (list route)))
           (unwind-protect
                (test-call-with-function-replacements
                 (list (list 'channel--busy
                             (lambda (channel tool-name &key (state ':leased))
                               (when (equal channel identifier)
                                  (setf observed-state state)
                                  (sb-thread:signal-semaphore refused))
                               (funcall busy channel tool-name :state state))))
                 (lambda ()
                   (let ((*application-client-submission* (list :deletion nil)))
                     (channel-deletion-tests--invoke source route ':remove))
                   (when (eq mode ':running)
                     (test-assert (task-tests--wait-until
                                   (lambda () (not (application-input-controller-busy-p controller))) 5)
                                  "The deletion command finishes before unrelated work starts.")
                     (test-input-controller-begin-external-work controller)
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
               (test-input-controller-finish-external-work controller))
             (channel-deletion-tests--set-routes source nil)))))))
  nil)
