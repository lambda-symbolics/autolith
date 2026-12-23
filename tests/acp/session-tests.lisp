(in-package #:autolith)

;;;; -- ACP Session Wire Tests --

(defclass acp-session-test-client (agentcomms:acp-client)
  ((updates           :initform      nil
                      :accessor      acp-session-test-updates
                      :documentation "Session updates received from the agent, newest first.")
   (wire-events       :initform      nil
                      :accessor      acp-session-test-wire-events
                      :documentation "Chronological boundary, stream and permission evidence, newest first.")
   (permission-gate   :initform      nil
                      :accessor      acp-session-test-permission-gate
                      :documentation "An optional callback before the client selects its permission option.")
   (delete-confirmation :initform nil :accessor acp-session-test-delete-confirmation
                        :documentation "An optional function that answers Delete confirmation requests."))
  (:documentation "A deterministic ACP client for session lifecycle tests."))

(defmethod agentcomms:client-session-update
    ((client acp-session-test-client) session-id update &key params)
  "Record UPDATE as both a received update and an ordered wire event."
  (declare (ignore session-id params))
  (push update (acp-session-test-updates client))
  (push (cons ':update update) (acp-session-test-wire-events client))
  nil)

(defmethod agentcomms:client-extension-notification
    ((client acp-session-test-client) method params)
  "Retain typed lifecycle notifications in their wire arrival order."
  (when (equal method "_autolith/event")
    (push (cons ':extension params) (acp-session-test-wire-events client)))
  nil)

(defmethod agentcomms:client-extension-request ((client acp-session-test-client) method params)
  "Return the test editor's Delete decision if it implements confirmation."
  (if (and (equal method "_autolith/confirmDelete") (acp-session-test-delete-confirmation client))
      (funcall (acp-session-test-delete-confirmation client) params)
      (call-next-method)))

(-> acp-session-test-turn-events (acp-session-test-client) list)
(defun acp-session-test-turn-events (client)
  "Return ordered turn boundary payloads received by CLIENT."
  (loop for (kind . params) in (reverse (acp-session-test-wire-events client))
        when (and (eq kind ':extension) (equal "turn" (agentcomms:json-get params "kind")))
          collect (agentcomms:json-get params "data")))

(-> acp-session-test-check-turns (acp-session-test-client list list) null)
(defun acp-session-test-check-turns (client sources outcomes)
  "Check ordered epoch ownership around streamed updates and permission callbacks."
  (let ((active nil) (seen-sources nil) (seen-outcomes nil) (last-epoch -1))
    (dolist (event (reverse (acp-session-test-wire-events client)))
      (let ((kind (first event)) (params (rest event)))
        (cond
          ((and (eq kind ':extension) (equal "turn" (agentcomms:json-get params "kind")))
           (let* ((data  (agentcomms:json-get params "data"))
                  (epoch (agentcomms:json-get data "epoch")))
             (if (equal "running" (agentcomms:json-get data "state"))
                 (progn
                   (test-assert (and (null active) (> epoch last-epoch))
                                "each running boundary owns a fresh nonoverlapping epoch")
                   (setf active data last-epoch epoch))
                 (progn
                   (test-assert (and active (= epoch (agentcomms:json-get active "epoch")))
                                "idle closes the exact active epoch")
                   (push (agentcomms:json-get data "source") seen-sources)
                   (push (agentcomms:json-get data "outcome") seen-outcomes)
                   (setf active nil)))))
          ((or (eq kind ':permission)
               (and (eq kind ':update)
                    (member (agentcomms:acp-update-kind params)
                            '(:user-message-chunk :agent-thought-chunk :tool-call :tool-call-update))))
           (test-assert active "User input, thoughts, tools, and permissions belong to an open turn.")))))
    (test-assert (null active) "all observed turns finish")
    (test-assert (equal sources (nreverse seen-sources)) "turn sources retain their admission order")
    (test-assert (equal outcomes (nreverse seen-outcomes)) "turn outcomes preserve cancellation and failure"))
  nil)

(defmethod agentcomms:client-request-permission
    ((client acp-session-test-client) session-id tool-call &key options params)
  "Record the permission request for TOOL-CALL and allow it once."
  (declare (ignore session-id options params))
  (push (cons ':permission tool-call) (acp-session-test-wire-events client))
  (when-let ((gate (acp-session-test-permission-gate client)))
    (funcall gate))
  (values ':selected "once"))

(-> acp-session-test-connect (agentcomms:acp-agent acp-session-test-client) acp-session-test-client)
(defun acp-session-test-connect (service client)
  "Connect CLIENT to SERVICE over an in-memory ACP channel pair."
  (multiple-value-bind (server client-channel) (agentcomms:make-acp-channel-pair)
    (agentcomms:acp-agent-connect service server)
    (agentcomms:acp-client-connect client client-channel)
    (agentcomms:client-initialize client)
    client))

(-> acp-session-test-text-result (string) provider-result)
(defun acp-session-test-text-result (text)
  "Return a deterministic provider result containing TEXT."
  (agent-test-result "acp-test-response" (list (agent-test-message text))))

(defvar *acp-session-test-server* nil
  "The world server hosting the channels of the ACP test running now.")

(-> acp-session-test--application (acp-session) application)
(defun acp-session-test--application (session)
  "Return the application of the channel SESSION follows, as the test's world server hosts it."
  (world-host-application
   (or (world-server--find-host *acp-session-test-server* (channel-subscription-identifier session))
       (error "Channel ~A is not hosted." (channel-subscription-identifier session)))))

(-> acp-session-test--call-with-client
    (configuration function &key (:results list) (:provider (option model-provider))) t)
(defun acp-session-test--call-with-client (configuration function &key results provider)
  "Run FUNCTION with a served ACP endpoint whose channels a world server in this process hosts with a scripted provider."
  (let* ((provider (or provider (make-instance 'scripted-provider
                                               :configuration configuration :results results)))
         (service  nil)
         (client   (make-instance 'acp-session-test-client))
         (failure  nil))
    (test-call-with-function-replacements
     (list (list 'provider-create (lambda (ignored &rest options)
                                    (declare (ignore ignored options)) provider)))
     (lambda ()
       (world-server-tests--call-with-server
        configuration
        (lambda (server)
          (let ((*acp-session-test-server* server))
            (setf service (make-instance 'acp-service
                                         :connection (world-mux-connect (world-server-locator server)
                                                                        :capabilities '(:approvals))))
            (multiple-value-bind (endpoint client-channel) (agentcomms:make-acp-channel-pair)
              (let ((owner (make-thread
                            (lambda ()
                              (handler-case (acp-service-serve service endpoint)
                                (serious-condition (condition) (setf failure condition))))
                            :name "ACP test service")))
                (unwind-protect
                     (progn
                       (agentcomms:acp-client-connect client client-channel)
                       (agentcomms:client-initialize client)
                       (funcall function service client))
                  (when (agentcomms:acp-client-connection client)
                    (agentcomms:connection-close (agentcomms:acp-client-connection client)))
                  (agentcomms:channel-close endpoint)
                  (join-thread owner))
                (when failure (error failure))))))
        :permission-mode ':ask)))))

(defclass acp-session-test-gated-provider (scripted-provider)
  ((lock       :initform      (make-lock "ACP gated provider")
               :reader        acp-session-test-gated-lock
               :documentation "Lock guarding the gate state.")
   (condition  :initform      (make-condition-variable :name "ACP gated provider")
               :reader        acp-session-test-gated-condition
               :documentation "Condition variable signaled when the gate state changes.")
   (entered-p  :initform      nil
               :accessor      acp-session-test-gated-entered-p
               :documentation "True once the first provider request has reached the gate.")
   (released-p :initform      nil
               :accessor      acp-session-test-gated-released-p
               :documentation "True once the test has released the gated request."))
  (:documentation "A provider that waits at a deterministic cancellation boundary."))

(defmethod provider-stream-turn :around
    ((provider acp-session-test-gated-provider) conversation &rest options)
  "Hold the first provider request until the test releases its gate."
  (with-lock-held ((acp-session-test-gated-lock provider))
    (unless (acp-session-test-gated-entered-p provider)
      (setf (acp-session-test-gated-entered-p provider) t)
      (condition-notify (acp-session-test-gated-condition provider))
      (loop until (acp-session-test-gated-released-p provider)
            do (condition-wait (acp-session-test-gated-condition provider)
                               (acp-session-test-gated-lock provider)))))
  (apply #'call-next-method provider conversation options))

(-> acp-session-test-gated-wait (acp-session-test-gated-provider) null)
(defun acp-session-test-gated-wait (provider)
  "Wait until PROVIDER has entered its blocking request."
  (with-lock-held ((acp-session-test-gated-lock provider))
    (loop until (acp-session-test-gated-entered-p provider)
          do (condition-wait (acp-session-test-gated-condition provider)
                             (acp-session-test-gated-lock provider)))))

(-> acp-session-test-gated-release (acp-session-test-gated-provider) null)
(defun acp-session-test-gated-release (provider)
  "Release PROVIDER's blocking request."
  (with-lock-held ((acp-session-test-gated-lock provider))
    (setf (acp-session-test-gated-released-p provider) t)
    (condition-notify (acp-session-test-gated-condition provider)))
  nil)

(defclass acp-session-test-nonstreaming-provider (scripted-provider) ()
  (:documentation "A scripted provider that returns its result without streaming events."))

(defmethod provider-stream-turn :around
    ((provider acp-session-test-nonstreaming-provider) conversation
     &key tool-namespaces event-callback goal-context compaction-p)
  "Return the scripted result without delivering incremental provider events."
  (declare (ignore event-callback))
  (call-next-method provider conversation
                    :tool-namespaces tool-namespaces
                    :event-callback  (constantly nil)
                    :goal-context    goal-context
                    :compaction-p    compaction-p))

(-> test-acp-session-wire-new-prompt-replay-close () null)
(defun test-acp-session-wire-new-prompt-replay-close ()
  "Exercise durable prompt history, ordered replay, close, and conversation lease reuse."
  (with-test-configuration (configuration root)
    (let ((identifier nil))
      (acp-session-test--call-with-client
       configuration
       (lambda (service client)
         (setf identifier (agentcomms:client-new-session client (namestring root)))
         (let* ((other  (agentcomms:client-new-session client (namestring root)))
                (first  (acp-service--session service identifier))
                (second (acp-service--session service other)))
           (test-assert (eq (channel-subscription-connection first) (channel-subscription-connection second))
                        "two editor sessions share one world connection")
           (agentcomms:client-close-session client other)
           (test-assert (channel-subscription-call first ':state) "detaching one route leaves the other usable"))
         (setf (acp-session-test-updates client) nil)
         (agentcomms:client-prompt client identifier (list (agentcomms:acp-text-content "hello")))
         (test-assert (zerop (count ':user-message-chunk (acp-session-test-updates client)
                                   :key #'agentcomms:acp-update-kind))
                      "the editor's prompt is not echoed during its live turn")
         (test-assert (equal '("replayed")
                             (loop for update in (acp-session-test-updates client)
                                   when (eq (agentcomms:acp-update-kind update) ':agent-message-chunk)
                                     collect (agentcomms:acp-content-text (agentcomms:json-get update "content"))))
                      "The nonstreamed reply is presented exactly once.")
         (agentcomms:client-close-session client identifier))
       :provider (make-instance 'acp-session-test-nonstreaming-provider
                                :configuration configuration
                                :results       (list (acp-session-test-text-result "replayed"))))
      (acp-session-test--call-with-client
       configuration
       (lambda (service client)
         (agentcomms:client-load-session client identifier (namestring root))
         (let ((history (reverse (acp-session-test-updates client))))
           (test-assert (equal '(:user-message-chunk :agent-message-chunk :plan)
                               (mapcar #'agentcomms:acp-update-kind history))
                        "load replays chronological messages followed by the current plan")
           (test-assert (equal "replayed" (agentcomms:acp-content-text
                                           (agentcomms:json-get (second history) "content")))
                        "load returns the durable assistant response"))
         (let ((session (acp-service--session service identifier)))
           (agentcomms:client-close-session client identifier)
           (test-assert (channel-subscription-closed-p session) "close detaches the route")
           (test-assert (world-server--find-host *acp-session-test-server* identifier)
                        "detaching an editor does not close its channel"))))))
  nil)

(-> test-acp-session-cancel-blocked-provider-and-reuse () null)
(defun test-acp-session-cancel-blocked-provider-and-reuse ()
  "Cancel a blocked real-channel prompt and prove the next prompt is admitted."
  (with-test-configuration (configuration root)
    (let ((provider (make-instance 'acp-session-test-gated-provider
                                   :configuration configuration
                                    ;; Cancellation may arrive after the first response is consumed.
                                    :results      (list (acp-session-test-text-result "first")
                                                        (acp-session-test-text-result "second")))))
      (acp-session-test--call-with-client
       configuration
       (lambda (service client)
         (let* ((identifier (agentcomms:client-new-session client (namestring root)))
                (result     nil)
                (thread     (make-thread
                             (lambda ()
                               (setf result
                                     (handler-case
                                         (agentcomms:client-prompt
                                          client identifier
                                          (list (agentcomms:acp-text-content "blocked")))
                                       (agentcomms:acp-error (condition)
                                         condition)))))))
            (acp-session-test-gated-wait provider)
           (unwind-protect
                 (let ((begin  (symbol-function 'world-mux-begin-call))
                       (queued (sb-thread:make-semaphore))
                       (ticket nil))
                   (test-call-with-function-replacements
                    (list (list 'world-mux-begin-call
                                (lambda (connection method &rest arguments)
                                  (let ((result (apply begin connection method arguments)))
                                    (when (eq method ':cancel)
                                      (setf ticket result)
                                      (sb-thread:signal-semaphore queued))
                                    result))))
                    (lambda ()
                      (agentcomms:client-cancel client identifier)
                      (test-assert (sb-thread:wait-on-semaphore queued :timeout 5)
                                   "ACP enqueues exact native cancellation")
                      (world-mux-await-call (acp-service-connection service) ticket))))
             (acp-session-test-gated-release provider))
           (join-thread thread)
           (test-assert (eq result ':cancelled) "The blocked prompt returns cancellation.")
           (test-assert (equal "cancelled" (agentcomms:json-get
                                            (first (last (acp-session-test-turn-events client))) "outcome"))
                        "The channel presents the terminal cancellation before the prompt reply.")
           (test-assert (eq ':end-turn
                            (agentcomms:client-prompt
                             client identifier
                             (list (agentcomms:acp-text-content "after cancel"))))
                        "a cancelled session admits the next prompt")))
       :provider provider))))

(-> test-acp-session-cancel-before-native-admission () null)
(defun test-acp-session-cancel-before-native-admission ()
  "Test that an editor cancellation before native admission never sends the prompt."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
       (declare (ignore service))
       (let ((identifier  (agentcomms:client-new-session client (namestring root)))
             (entered     (sb-thread:make-semaphore))
             (release     (sb-thread:make-semaphore))
             (prompt      (symbol-function 'acp-session-prompt))
             (begin       (symbol-function 'world-mux-begin-call))
             (submitted-p nil))
         (test-call-with-function-replacements
          (list (list 'acp-session-prompt
                      (lambda (session text)
                        (sb-thread:signal-semaphore entered)
                        (sb-thread:wait-on-semaphore release)
                        (funcall prompt session text)))
                (list 'world-mux-begin-call
                      (lambda (connection method &rest arguments)
                        (when (eq method ':submit) (setf submitted-p t))
                        (apply begin connection method arguments))))
          (lambda ()
            (let* ((result nil)
                   (thread (make-thread
                            (lambda ()
                              (setf result (agentcomms:client-prompt
                                            client identifier (list (agentcomms:acp-text-content "discard"))))))))
              (unwind-protect
                   (progn
                     (test-assert (sb-thread:wait-on-semaphore entered :timeout 5)
                                  "The ACP prompt reaches its admission boundary.")
                     (agentcomms:client-cancel client identifier)
                     (agentcomms:client-agent-request client "_autolith/capabilities" (agentcomms:json-object)))
                (sb-thread:signal-semaphore release)
                (join-thread thread))
              (test-assert (and (eq result ':cancelled) (not submitted-p))
                           "The marked editor prompt stops before native submission."))))))))
  nil)

(-> test-acp-session-approval-withdrawal () null)
(defun test-acp-session-approval-withdrawal ()
  "Test that settlement and editor close release an unanswered approval without sending a native answer."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
       (let* ((identifier (agentcomms:client-new-session client (namestring root)))
              (session    (acp-service--session service identifier))
              (entered    (sb-thread:make-semaphore))
              (release    (sb-thread:make-semaphore))
              (finished   (sb-thread:make-semaphore))
              (approve    (symbol-function 'acp-session--approve))
              (begin      (symbol-function 'world-mux-begin-call))
              (answers    nil))
         (setf (acp-session-test-permission-gate client)
               (lambda ()
                 (sb-thread:signal-semaphore entered)
                 (sb-thread:wait-on-semaphore release)))
         (test-call-with-function-replacements
          (list (list 'acp-session--approve
                      (lambda (recipient approval &rest arguments)
                        (unwind-protect (apply approve recipient approval arguments)
                          (sb-thread:signal-semaphore finished))))
                (list 'world-mux-begin-call
                      (lambda (connection method &rest arguments)
                        (when (eq method ':answer-interaction) (push arguments answers))
                        (apply begin connection method arguments))))
          (lambda ()
            (unwind-protect
                 (loop for attempt in '(1 2)
                       for interaction = (application-interaction-open
                                          (acp-session-test--application session) :owner ':channel
                                          :kind ':approval :title "Allow?"
                                          :content                                       (list :entry (make-string 8192 :initial-element #\x)
                                                                                          :choices    '((:id "once" :label "Allow once")))
                                          :actions                                       '((:id :choose :label "Choose"))
                                          :answer-schema                                 '((:action :choose :schema (:type :string :enum ("once")))))
                       do (test-assert (sb-thread:wait-on-semaphore entered :timeout 5)
                                       "The editor receives the approval request.")
                          (let* ((permission (rest (find ':permission (acp-session-test-wire-events client) :key #'first)))
                                 (request    (agentcomms:json-get (agentcomms:json-get permission "rawInput") "request")))
                            (test-assert (and (stringp request) (search (make-string 8192 :initial-element #\x) request))
                                         "The editor receives the full request through the native detail read."))
                          (case attempt
                            (1
                             (application-interaction-close interaction))
                            (2
                             (agentcomms:channel-close
                              (agentcomms::acp-connection-channel (agentcomms:acp-client-connection client)))))
                          (test-assert (sb-thread:wait-on-semaphore finished :timeout 5)
                                       "The approval worker exits while the editor has not answered.")
                          (application-interaction-close interaction)
                          (sb-thread:signal-semaphore release))
              (sb-thread:signal-semaphore release))
            (test-assert (null answers) "Withdrawal and editor close send no native answer.")))))))
  nil)

(-> test-acp-session-cwd-mode-and-unsupported-content () null)
(defun test-acp-session-cwd-mode-and-unsupported-content ()
  "Exercise session-local cwd, mode changes, and unsupported prompt rejection."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
       (let* ((identifier        (agentcomms:client-new-session client (namestring root)))
              (session           (acp-service--session service identifier))
              (working-directory (config :working-directory
                                         (application-configuration
                                          (acp-session-test--application session)))))
         (test-assert (equal (platform-truename *platform* root)
                             (platform-truename *platform* working-directory))
                      "new sessions retain their own working directory")
         (agentcomms:client-set-mode client identifier "full-access")
         (test-assert (task-tests--wait-until (lambda () (eq (acp-session-mode session) ':full-access)) 5)
                      "the editor observes the applied mode")
         (test-assert
          (handler-case
              (progn (agentcomms:client-prompt
                      client identifier
                      (list (agentcomms:acp-image-content "AA==" "image/png")))
                     nil)
            (agentcomms:acp-error () t))
          "unsupported binary prompt content is rejected on the wire"))))))

(-> test-acp-session-disconnect-releases-lease () null)
(defun test-acp-session-disconnect-releases-lease ()
  "Test that editor disconnect detaches the route and world shutdown releases the channel lease."
  (with-test-configuration (configuration root)
    (let ((identifier nil)
          (session    nil))
      (acp-session-test--call-with-client
       configuration
       (lambda (service client)
         (setf identifier (agentcomms:client-new-session client (namestring root))
               session (acp-service--session service identifier))
         (agentcomms:connection-close (agentcomms:acp-client-connection client))))
      (test-assert (channel-subscription-closed-p session) "disconnect completes session cleanup")
      (let ((lease (conversation-lease-acquire configuration identifier)))
        (unwind-protect
             (test-assert lease "the world shutdown releases the durable conversation lease")
          (conversation-lease-release lease)))))
  nil)

(-> acp-session-test--tool-identifiers (list keyword) list)
(defun acp-session-test--tool-identifiers (updates kind)
  "Return chronological tool identities from updates of KIND."
  (mapcar (lambda (update) (agentcomms:json-get update "toolCallId"))
          (remove-if-not (lambda (update) (eq kind (agentcomms:acp-update-kind update)))
                         (reverse updates))))

(-> test-acp-session-live-and-replayed-tool-identities () null)
(defun test-acp-session-live-and-replayed-tool-identities ()
  "Compare live and durable replay identities across two actual tool turns."
  (with-test-configuration (configuration root)
    (let ((identifier nil)
          (live       nil)
          (titles     nil))
      (acp-session-test--call-with-client
       configuration
       (lambda (service client)
         (declare (ignore service))
         (setf identifier (agentcomms:client-new-session client (namestring root)))
         (dolist (text '("first" "second"))
           (agentcomms:client-prompt client identifier (list (agentcomms:acp-text-content text))))
         (setf live (acp-session-test--tool-identifiers (acp-session-test-updates client) ':tool-call))
         (test-assert (= 2 (length live)) "both live turns emit a tool declaration")
         (test-assert (= 2 (length (remove-duplicates live :test #'equal)))
                      "live tool identities are distinct across turns")
         (setf titles
               (loop for update in (reverse (acp-session-test-updates client))
                     when (eq ':tool-call (agentcomms:acp-update-kind update))
                       collect (agentcomms:json-get update "title")))
         (test-assert (every (lambda (title) (search "workspace:." title)) titles)
                      "live tool titles identify the resource being read")
         (test-assert
          (equal live (acp-session-test--tool-identifiers (acp-session-test-updates client)
                                                          ':tool-call-update))
          "live completions reference their declared calls")
         (agentcomms:client-close-session client identifier))
       :results (loop for number from 1 to 2 append
                      (list (agent-test-result
                             (format nil "tool-response-~D" number)
                             (list (agent-test-call :call-id   (format nil "call-~D" number)
                                                    :namespace "resource" :name "read"
                                                    :arguments "{\"uri\":\"workspace:.\"}")))
                            (acp-session-test-text-result "done"))))
      (acp-session-test--call-with-client
       configuration
       (lambda (service client)
         (declare (ignore service))
         (agentcomms:client-load-session client identifier (namestring root))
         (test-assert
          (equal live (acp-session-test--tool-identifiers (acp-session-test-updates client) ':tool-call))
          "replayed tool declarations reuse live identities")
         (test-assert
          (equal titles
                 (loop for update in (reverse (acp-session-test-updates client))
                       when (eq ':tool-call (agentcomms:acp-update-kind update))
                         collect (agentcomms:json-get update "title")))
          "replayed tool titles use their persisted arguments")
         (test-assert
          (equal live (acp-session-test--tool-identifiers (acp-session-test-updates client)
                                                          ':tool-call-update))
          "replayed results reference their original calls")))))
  nil)

(-> test-acp-session-flushes-thoughts-on-prompt-exit () null)
(defun test-acp-session-flushes-thoughts-on-prompt-exit ()
  "Deliver pending thoughts before a success or error reply."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
       (declare (ignore service))
       (let ((identifier (agentcomms:client-new-session client (namestring root)))
             (run-turn   (symbol-function 'agent-run-user-turn)))
         (dolist (outcome '(:success :error))
          (setf (acp-session-test-updates client) nil
                (acp-session-test-wire-events client) nil)
          (test-call-with-function-replacements
           (list
            (list 'agent-run-user-turn
                  (lambda (agent text &rest options &key observer &allow-other-keys)
                    (agent-observer-reasoning observer "pending ")
                    (agent-observer-reasoning observer "thought")
                    (if (eq outcome ':error)
                       (error 'autolith-error :message "Original turn failure")
                       (apply run-turn agent text options)))))
           (lambda ()
             (if (eq outcome ':error)
                 (test-assert
                  (handler-case
                      (progn
                        (agentcomms:client-prompt client identifier
                                                 (list (agentcomms:acp-text-content "turn")))
                        nil)
                   (agentcomms:acp-remote-error (condition)
                     (and (= -32603 (agentcomms:acp-method-error-code condition))
                          (equal "condition"
                                 (agentcomms:json-get
                                  (first (last (acp-session-test-turn-events client)))
                                  "outcome")))))
                  "a failed turn delivers its terminal boundary before the protocol error")
                 (test-assert
                  (eq ':end-turn
                      (agentcomms:client-prompt client identifier
                                               (list (agentcomms:acp-text-content "turn"))))
                  "the prompt returns its terminal outcome"))))
          (let ((thoughts (remove ':agent-thought-chunk (reverse (acp-session-test-updates client))
                                  :key #'agentcomms:acp-update-kind :test-not #'eq)))
            (test-assert
             (and (= 1 (length thoughts))
                  (equal "pending thought"
                         (agentcomms:acp-content-text
                          (agentcomms:json-get (first thoughts) "content"))))
             (format nil "the editor has the final thought batch before the ~(~A~) reply" outcome))))))
     :results (list (acp-session-test-text-result "done"))))
  nil)

(-> test-acp-session-replay-metadata-and-tool-statuses () null)
(defun test-acp-session-replay-metadata-and-tool-statuses ()
  "Exercise replay filtering at the ACP update boundary, including tool outcomes."
  (with-test-configuration (configuration root)
    (let ((identifier nil))
      (acp-session-test--call-with-client
       configuration
       (lambda (service client)
         (setf identifier (agentcomms:client-new-session client (namestring root)))
         (let ((conversation
                 (application-conversation
                  (acp-session-test--application (acp-service--session service identifier)))))
           (dolist (record
                     (list
                      (list :message :role ':user
                            :content "literal (:message :automatic-p t)")
                      (list :message :role ':user :automatic-p t
                            :content "(:message :automatic-p t)")
                      (list :provider-item
                            :wire-json
                            "{\"type\":\"function_call\",\"call_id\":\"ok-call\",\"name\":\"resource.read\",\"arguments\":\"{}\"}")
                      (list :provider-item
                            :wire-json
                            "{\"type\":\"function_call\",\"call_id\":\"legacy-call\",\"name\":\"resource.read\",\"arguments\":\"{}\"}")
                      (list :provider-item
                            :wire-json
                            "{\"type\":\"function_call\",\"call_id\":\"bad-call\",\"name\":\"shell.run\",\"arguments\":\"{}\"}")
                      (list :tool-result :call-id "ok-call" :tool "resource.read" :status ':ok
                            :output "completed output")
                      (list :tool-result :call-id "legacy-call" :tool "resource.read" :status ':success
                            :output "legacy output")
                      (list :tool-result :call-id "bad-call" :tool "shell.run" :status ':failure
                            :output "failed output")))
             (conversation-append-record
              conversation
              (if (eq (first record) ':tool-result)
                  (append record
                          (list :wire-json
                                (json-encode
                                 (function-call-output-item
                                  (getf (rest record) :call-id) (getf (rest record) :output)))))
                  record))))
         (world-channel-register configuration identifier :workspace (world-workspace-name root))
         (agentcomms:client-close-session client identifier))
       :results nil)
      (acp-session-test--call-with-client
       configuration
       (lambda (service client)
         (declare (ignore service))
         (agentcomms:client-load-session client identifier (namestring root))
         (let* ((updates  (reverse (acp-session-test-updates client)))
                (user-messages
                  (loop for update in updates
                        when (eq ':user-message-chunk (agentcomms:acp-update-kind update))
                          collect (agentcomms:acp-content-text
                                   (agentcomms:json-get update "content"))))
                (call-ids (acp-session-test--tool-identifiers (reverse updates) ':tool-call))
                (tool-updates
                  (remove-if-not
                   (lambda (update)
                     (eq ':tool-call-update (agentcomms:acp-update-kind update)))
                   updates)))
           (test-assert (equal '("literal (:message :automatic-p t)") user-messages)
                        "metadata, not internal-looking text, suppresses automatic messages")
           (test-assert (and (= 3 (length call-ids))
                             (every #'non-empty-string-p call-ids)
                             (= 3 (length (remove-duplicates call-ids :test #'equal))))
                        "The three declarations have distinct opaque identities.")
           (test-assert (equal call-ids (mapcar (lambda (update) (agentcomms:json-get update "toolCallId"))
                                               tool-updates))
                        "Each result references its declared call.")
           (test-assert (equal '(("completed" "completed output")
                                 ("completed" "legacy output")
                                 ("failed" "failed output"))
                               (mapcar (lambda (update)
                                         (list (agentcomms:json-get update "status")
                                               (agentcomms:json-get update "rawOutput")))
                                       tool-updates))
                        "Current and historical tool statuses and outputs survive replay.")))
       :results nil))))

(-> test-acp-session-submission-sources () null)
(defun test-acp-session-submission-sources ()
  "Preserve queue and steering provenance through the channel and durable history."
  (with-test-configuration (configuration root)
    (let ((provider (make-instance 'acp-session-test-gated-provider
                                   :configuration configuration
                                   :results       (list (agent-test-result "acp-test-follow-up"
                                                                          (list (agent-test-message "working"))
                                                                          :turn-completion ':continue)
                                                        (acp-session-test-text-result "prompt answer")
                                                        (acp-session-test-text-result "queue answer")))))
      (acp-session-test--call-with-client
       configuration
       (lambda (service client)
         (let* ((identifier (agentcomms:client-new-session client (namestring root)))
                (session    (acp-service--session service identifier))
                (result     nil)
                (thread     (make-thread
                             (lambda ()
                               (setf result
                                     (handler-case
                                         (agentcomms:client-prompt
                                          client identifier (list (agentcomms:acp-text-content "prompt")))
                                       (error (condition) condition))))
                             :name "ACP provenance prompt")))
           (unwind-protect
                (progn
                  (acp-session-test-gated-wait provider)
                  (loop for (method text delivery) in '(("_autolith/queue" "queued input" "queued")
                                                        ("_autolith/steer" "steering input" "steering"))
                        for reply = (agentcomms:client-agent-request
                                     client method (agentcomms:json-object "sessionId" identifier "text" text))
                        for value = (agentcomms:json-get reply "value")
                        do (test-assert (and (equal "ok" (agentcomms:json-get reply "outcome"))
                                             (hash-table-p value)
                                             (equal delivery (agentcomms:json-get value "delivery")))
                                        (format nil "The native delivery mode for ~A is ~A." method delivery))))
             (acp-session-test-gated-release provider)
             (join-thread thread))
           (test-assert (eq result ':end-turn) "the prompt completes with its own submission")
           (test-assert
            (task-tests--wait-until
             (lambda ()
               (some (lambda (event)
                       (and (equal "queue" (agentcomms:json-get event "source"))
                            (equal "idle" (agentcomms:json-get event "state"))))
                     (acp-session-test-turn-events client)))
             5)
            "The editor receives a turn event with source queue and state idle.")
           (let* ((conversation (application-conversation (acp-session-test--application session)))
                  (records      nil))
             (conversation--map-storage-records
              (conversation-pathname conversation)
              (lambda (record)
                (when (and (eq (first record) ':message)
                           (eq (getf (rest record) :role) ':user))
                  (push record records))))
             (setf records (nreverse records))
             (test-assert (equal '(:prompt :steering :queue)
                                 (mapcar (lambda (record)
                                           (getf (getf (rest record) :submission) :source))
                                         records))
                          "Durable records retain source across steering and follow-up queues."))
           (test-assert
            (equal '("steering input" "queued input")
                   (loop for update in (reverse (acp-session-test-updates client))
                         when (eq ':user-message-chunk (agentcomms:acp-update-kind update))
                           collect (agentcomms:acp-content-text (agentcomms:json-get update "content"))))
            "The editor receives the steering and queued text in delivery order, without its prompt echo.")
           (acp-session-test-check-turns
            client '("prompt" "queue") '("end-turn" "end-turn"))))
       :provider provider)))
  nil)

(-> test-acp-session-nonprose-prompts () null)
(defun test-acp-session-nonprose-prompts ()
  "Settle blank, command and Lisp prompts using their admitted outcomes."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
       (declare (ignore service))
       (let ((identifier (agentcomms:client-new-session client (namestring root))))
         (dolist (case '(("" :end-turn)
                         ("(status)" :end-turn)
                         ("(+ 1 2)" :end-turn)
                         ("(error \"local evaluation failed\")" :cancelled)))
           (destructuring-bind (text expected) case
             (let ((result (handler-case
                               (agentcomms:client-prompt client identifier
                                                        (list (agentcomms:acp-text-content text)))
                             (agentcomms:acp-remote-error () ':condition))))
               (test-assert (eq expected result)
                            (format nil "~S returns ~S, expected ~S" text result expected)))))))))
  nil)

(-> test-acp-session-literal-presentations () null)
(defun test-acp-session-literal-presentations ()
  "Protect literal Lisp output and side statuses at the live and replayed ACP boundary."
  (labels ((agent-texts (client)
             (loop for update in (reverse (acp-session-test-updates client))
                   when (eq ':agent-message-chunk (agentcomms:acp-update-kind update))
                     collect (agentcomms:acp-content-text
                              (agentcomms:json-get update "content"))))

           (literal-body (text)
             (let* ((start   (position #\` text))
                    (end     (and start (position-if-not (lambda (character) (char= character #\`))
                                                        text :start start)))
                    (fence   (and end (subseq text start end)))
                    (newline (and end (position #\Newline text :start end)))
                    (closing (and fence (search (format nil "~%~A~2%" fence) text :from-end t)))
                    (body    (and newline closing (< newline closing)
                                  (subseq text (1+ newline) (1+ closing)))))
               (test-assert (and (uiop:string-prefix-p (format nil "~2%") text)
                                fence (>= (length fence) 3) body
                                (not (search fence body)))
                            "literal ACP output has a separated code fence that its body cannot close")
               body)))
    (with-test-configuration (configuration root)
      (let ((identifier nil)
            (source     "(progn (write-line \"```\") (list \"a*b*c\" \"*lonely*\" \"x * y\" '*package*))")
            (status     (format nil "side: *earmuffed*~%```~%a*b*c~%")))
        (acp-session-test--call-with-client
         configuration
         (lambda (service client)
           (setf identifier (agentcomms:client-new-session client (namestring root)))
           (test-assert
            (eq ':end-turn
                (agentcomms:client-prompt client identifier (list (agentcomms:acp-text-content source))))
            "the Lisp form evaluates successfully")
           (let ((bodies (mapcar #'literal-body (agent-texts client))))
             (test-assert (some (lambda (body) (search source body)) bodies)
                          "the submitted Lisp form is displayed literally")
             (test-assert (some (lambda (body) (search "(\"a*b*c\" \"*lonely*\" \"x * y\" *PACKAGE*)" body))
                               bodies)
                          "the evaluated strings and earmuffed symbol are displayed literally")
             (test-assert (some (lambda (body) (member "```" (uiop:split-string body :separator '(#\Newline))
                                                     :test #'equal))
                               bodies)
                          "a printed backtick fence is inside the literal output"))
           (application-side-status-present
            (acp-session-test--application (acp-service--session service identifier))
            "literal output" (document-line status))
           (test-assert (task-tests--wait-until
                         (lambda () (some (lambda (text) (search status text)) (agent-texts client))) 5)
                        "the live side status reaches the editor")
           (test-assert (equal status (literal-body (find-if (lambda (text) (search status text))
                                                           (agent-texts client))))
                        "the live side status is literal")
           (world-channel-register configuration identifier :workspace (world-workspace-name root))
           (agentcomms:client-close-session client identifier)))
        (acp-session-test--call-with-client
         configuration
         (lambda (service client)
           (declare (ignore service))
           (agentcomms:client-load-session client identifier (namestring root))
           (let ((text (find-if (lambda (text) (search status text)) (agent-texts client))))
             (test-assert text "the durable side status is replayed")
             (test-assert (equal status (literal-body text))
                          "the replayed side status is literal")))))))
  nil)

(-> test-acp-session-busy-nonprose-prompts () null)
(defun test-acp-session-busy-nonprose-prompts ()
  "Test that responsive input completes immediately and queued input completes after execution."
  (dolist (case '(("" :inline) ("(status)" :inline)
                  ("(mission :status)" :apply) ("(+ 1 2)" :defer)))
    (destructuring-bind (text action) case
      (with-test-configuration (configuration root)
        (let ((provider (make-instance 'acp-session-test-gated-provider
                                       :configuration configuration
                                       :results       (list (acp-session-test-text-result "background answer")))))
          (acp-session-test--call-with-client
           configuration
           (lambda (service client)
             (let* ((identifier  (agentcomms:client-new-session client (namestring root)))
                    (session     (acp-service--session service identifier))
                    (scheduled   (sb-thread:make-semaphore))
                    (enqueue     (symbol-function 'application-input-controller--enqueue))
                    (apply-input (symbol-function 'application-input-controller--schedule-apply))
                    (result      nil)
                    (thread      nil))
                (channel-subscription-submit session "background")
               (acp-session-test-gated-wait provider)
               (unwind-protect
                    (test-call-with-function-replacements
                     (list
                      (list 'application-input-controller--enqueue
                            (lambda (controller kind input)
                              (prog1 (funcall enqueue controller kind input)
                                (when (equal text (user-message-input-text input))
                                  (sb-thread:signal-semaphore scheduled)))))
                      (list 'application-input-controller--schedule-apply
                            (lambda (controller input)
                              (prog1 (funcall apply-input controller input)
                                (sb-thread:signal-semaphore scheduled)))))
                     (lambda ()
                       (setf thread
                             (make-thread
                              (lambda ()
                                (setf result
                                      (handler-case
                                          (agentcomms:client-prompt client identifier
                                                                   (list (agentcomms:acp-text-content text)))
                                        (error (condition) condition))))
                              :name "ACP nonprose prompt"))
                       (unless (eq action ':inline)
                         (test-assert (sb-thread:wait-on-semaphore scheduled :timeout 5)
                                      "the input reaches its canonical deferred queue")
                         (test-assert (null result) "acceptance alone does not complete deferred input")
                         (acp-session-test-gated-release provider))
                       (test-assert (not (eq ':unfinished
                                            (sb-thread:join-thread thread :timeout 60 :default ':unfinished)))
                                    (format nil "~S reaches completion; queued ~S, pending ~S" text
                                            (application-input-controller--state
                                             (application-input-controller (acp-session-test--application session)) :work-items)
                                            (deque->list (application-input-controller-pending-apply-items
                                                          (application-input-controller (acp-session-test--application session))))))
                       (test-assert (eq result ':end-turn)
                                    (format nil "~S receives its own outcome, got ~S" text result))))
                 (acp-session-test-gated-release provider)
                 (when (and thread (sb-thread:thread-alive-p thread))
                   (channel-subscription-close session)
                   (sb-thread:join-thread thread :timeout 5 :default nil)))))
           :provider provider)))))
  nil)

(-> test-acp-session-disconnected-updates () null)
(defun test-acp-session-disconnected-updates ()
  "Handle editor closure between the service-state check and an update or flush."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
       (let* ((identifier (agentcomms:client-new-session client (namestring root)))
              (session    (acp-service--session service identifier)))
         (test-assert (not (acp-service-closed-p service))
                      "the transport can close before service shutdown is observed")
         (test-call-with-function-replacements
          (list (list 'agentcomms:update-buffer-send
                      (lambda (buffer update)
                        (declare (ignore buffer update))
                        (error 'agentcomms:acp-connection-closed)))
                (list 'agentcomms:update-buffer-flush
                      (lambda (buffer)
                        (declare (ignore buffer))
                        (error 'agentcomms:acp-connection-closed))))
          (lambda ()
             (test-assert (null (acp-session--send session (agentcomms:acp-update-agent-message
                                                            (agentcomms:acp-text-content "late delta"))))
                          "late stream delivery tolerates editor disconnection")
            (test-assert (null (acp-session-flush session))
                         "pending thought flush tolerates editor disconnection")))))))
  nil)

(-> test-acp-session-disconnect-cancels-active-submission () null)
(defun test-acp-session-disconnect-cancels-active-submission ()
  "Test that editor EOF cancels only the opted-in prompt through native route loss."
  (with-test-configuration (configuration root)
    (let ((provider (make-instance 'acp-session-test-gated-provider
                                   :configuration configuration
                                   :results       (list (acp-session-test-text-result "interrupted")))))
      (acp-session-test--call-with-client
       configuration
       (lambda (service client)
         (let* ((identifier (agentcomms:client-new-session client (namestring root)))
                (idle-id    (agentcomms:client-new-session client (namestring root)))
                (session    (acp-service--session service identifier))
                (hub        (application-client-hub (acp-session-test--application session)))
                (submission nil)
                (prompt     nil))
           (unwind-protect
                (progn
                  (setf prompt (make-thread
                                (lambda ()
                                  (handler-case (agentcomms:client-prompt
                                                 client identifier (list (agentcomms:acp-text-content "blocked")))
                                    (agentcomms:acp-error () nil)))
                                :name "ACP disconnected prompt"))
                  (acp-session-test-gated-wait provider)
                  (with-lock-held ((client-hub-lock hub))
                    (setf submission
                          (loop for (row) in (deque->list (client-hub-journal hub))
                                when (and (eq (getf row :topic) ':work-started)
                                          (eq (getf (getf row :data) :source) ':prompt))
                                  return (getf (getf row :data) :submission-id))))
                  (test-assert (non-empty-string-p submission) "The gated prompt has a native submission ID.")
                  (agentcomms:connection-close (agentcomms:acp-client-connection client))
                  (test-assert (task-tests--wait-until
                                (lambda () (and (acp-service-closed-p service)
                                                (channel-subscription-closed-p session)))
                                5)
                               "Editor admission and delivery stop without waiting for the provider.")
                  (test-assert
                   (task-tests--wait-until
                    (lambda ()
                      (with-lock-held ((client-hub-lock hub))
                        (loop for (row) in (deque->list (client-hub-journal hub))
                              for data = (getf row :data)
                              thereis (and submission (eq (getf row :topic) ':work-finished)
                                           (equal submission (getf data :submission-id))
                                           (eq (getf data :outcome) ':cancelled)))))
                    5)
                   "The world settles the exact opted-in submission as cancelled before release.")
                  (dolist (id (list identifier idle-id))
                    (test-assert (world-server--find-host *acp-session-test-server* id)
                                 "The world still hosts both channels after editor disconnect.")))
             (acp-session-test-gated-release provider)
             (when prompt (sb-thread:join-thread prompt :timeout 5 :default nil)))))
       :provider provider)))
  nil)

(-> test-acp-session-scheduled-mode-follows-state () null)
(defun test-acp-session-scheduled-mode-follows-state ()
  "Test that ACP waits for the mode change and reports the observed mode."
  (let* ((service     (make-instance 'acp-service))
         (session     (make-instance 'acp-session :service service :identifier "channel" :mode ':ask))
         (updates     nil)
         (requests    nil)
         (committed-p nil))
    (setf (gethash "channel" (acp-service-sessions service)) session
          (acp-session-modes session) '(:ask :full-access)
          (acp-session-update-buffer session) (agentcomms:make-agent-update-buffer service "channel"))
    (test-call-with-function-replacements
     (list (list 'channel-subscription-await-operation
                 (lambda (recipient command &key fields)
                   (test-assert (eq recipient session) "mode admission uses the selected session")
                   (push (cons command fields) requests)
                   (if committed-p
                       (progn
                         (channel-subscription-event
                          session '(:event :topic :state :data (:permission-mode :full-access)))
                         '(:outcome :done :result nil))
                       '(:outcome :failed))))
           (list 'channel-subscription-call
                 (lambda (recipient command &rest fields)
                   (test-assert (and committed-p (eq recipient session) (eq command ':state) (null fields))
                                "the exact channel's state is read after a committed invocation")
                   '(:permission-mode :full-access)))
           (list 'acp-session--send
                 (lambda (recipient update)
                   (declare (ignore recipient))
                   (push update updates)))
           (list 'acp-extension-notify
                 (lambda (&rest arguments) (declare (ignore arguments)) nil)))
     (lambda ()
       (test-assert (handler-case (progn (agentcomms:agent-set-mode service "channel" "full-access") nil)
                      (agentcomms:acp-state-error () t))
                    "ACP reports the failed mode invocation as an error.")
       (test-assert (and (eq ':ask (acp-session-mode session)) (null updates))
                    "A failed invocation does not report the requested mode.")
       (setf committed-p t)
       (agentcomms:agent-set-mode service "channel" "full-access")
       (test-assert (equal '((:invoke :operation "permissions" :arguments (:full))
                             (:invoke :operation "permissions" :arguments (:full))) requests)
                    "each request awaits its native invocation")
       (test-assert (and (eq ':full-access (acp-session-mode session))
                         (= 1 (length updates))
                         (equal "full-access" (agentcomms:json-get (first updates) "currentModeId")))
                    "the committed state yields the editor update"))))
  nil)
