(in-package #:autolith)

;;;; -- Independent Client Tests --

(-> independent-client-tests--browse (function string) string)
(defun independent-client-tests--browse (request channel)
  "Use REQUEST to find CHANNEL in the catalogue and page through its unloaded history."
  (let* ((catalogue (funcall request ':catalogue))
         (records   (getf catalogue :records))
         (resident  (find-if (lambda (record)
                               (and (eq (getf record :kind) ':participant)
                                    (eq (getf record :participant-kind) ':agent)
                                    (equal (getf record :channel-id) channel)))
                             records)))
    (test-assert (and (eq (getf catalogue :kind) ':full)
                      (some (lambda (record)
                              (and (eq (getf record :kind) ':channel)
                                   (equal (getf record :channel-id) channel)))
                            records)
                      (notany (lambda (record)
                                (and (eq (getf record :kind) ':status)
                                     (equal (getf record :channel-id) channel)
                                     (getf record :state)))
                              records))
                 "The catalogue includes the unloaded channel.")
    (let* ((target (funcall request ':resolve :participant-id (getf resident :participant-id)))
           (id     (getf target :channel-id))
           (newer  (funcall request ':history :channel-id id :limit 1))
           (cursor (getf newer :next-cursor))
           (older  (funcall request ':history :channel-id id :limit 1 :before cursor)))
      (test-assert (and (equal id channel) (non-empty-string-p (getf target :path)))
                   "Resolving the agent's participant ID returns the unloaded channel and a navigation path.")
      (flet ((texts (page)
               "Return the record texts in PAGE."
               (mapcar (lambda (record) (getf (getf record :data) :text)) (getf page :records))))
        (test-assert (and (equal (texts newer) '("The second message."))
                          (getf newer :more-p)
                          cursor
                          (equal (texts older) (list (format nil "hello from ~A" channel)))
                          (not (getf older :more-p)))
                     "The exclusive cursor gives the preceding record of the unloaded channel."))
      id)))

(-> independent-client-tests--exchange (stream string) null)
(defun independent-client-tests--exchange (stream channel)
  "Browse, open and submit to CHANNEL on binary STREAM."
  (let ((request-id 0)
        (events     nil))
    (labels ((receive ()
               "Read a packet and retain the fields of any event."
               (let ((packet (or (world-frame-read stream) (error "The world connection closed."))))
                 (when (eq (first packet) ':event)
                   (push (rest packet) events))
                 packet))

             (request (method &rest fields)
               "Send METHOD with FIELDS and return the result of the matching reply."
               (world-frame-write stream (list* method :id (incf request-id) fields))
               (loop for packet = (receive)
                     for reply = (rest packet)
                     unless (eq (first packet) ':event)
                     do (unless (and (eq (first packet) ':reply) (eql (getf reply :id) request-id))
                          (error "Unexpected reply to ~S." method))
                        (when (getf reply :error)
                          (error "The world refused ~S with ~S." method (getf (getf reply :error) :code)))
                        (return (getf reply :result))))

             (event-topic (fields)
               "Return the topic from the event FIELDS."
               (getf fields :topic))

             (await-topic (topic &optional terminal-topic)
               "Return the fields of TOPIC before subscription closure or TERMINAL-TOPIC."
               (loop
                 ;; Check wire order even if REQUEST received both events before its reply.
                 (when-let ((event (find-if (lambda (fields)
                                              (let ((kind (event-topic fields)))
                                                (or (eq kind topic)
                                                    (eq kind ':subscription-closed)
                                                    (eq kind terminal-topic))))
                                            events :from-end t)))
                   (unless (eq (event-topic event) topic)
                     (error "Event delivery ended before ~S." topic))
                   (return event))
                 (unless (eq (first (receive)) ':event)
                   (error "Expected an event for ~S." topic))))

             (approve-command (id scope)
               "Approve a shell call and read its completed result from channel history."
               (setf events nil)
               (let* ((admission  (request ':submit :channel-id id :subscription-id "1"
                                                    :operation-id (format nil "~A:4" scope)
                                                    :text         "Run the test command."))
                      (descriptor (getf (await-topic ':interaction-opened ':work-finished) :data)))
                 (test-assert (eq (getf descriptor :kind) ':approval) "The shell call asks for approval.")
                 (let ((answer (request ':answer-interaction
                                        :channel-id      id
                                        :subscription-id "1"
                                        :operation-id    (format nil "~A:5" scope)
                                        :interaction-id  (getf descriptor :id)
                                        :revision        (getf descriptor :revision)
                                        :action          ':choose
                                        :value           "once")))
                   (test-assert (eq (getf answer :status) ':accepted) "The client can approve the shell call."))
                 (let ((finished (getf (await-topic ':work-finished) :data)))
                   (test-assert (and (equal (getf finished :submission-id) (getf admission :submission-id))
                                     (eq (getf finished :outcome) ':done))
                                "The approved turn finishes before the client detaches."))
                 (let ((history (request ':history :channel-id id)))
                   (test-assert
                    (some (lambda (record)
                            (let ((data (getf record :data)))
                              (and (eq (getf record :kind) ':tool-result)
                                   (equal (getf data :name) "shell.run")
                                   (eq (getf data :status) ':ok)
                                   (search "approved shell output" (getf data :text "")))))
                          (getf history :records))
                    "Channel history includes the approved shell output.")))))
      (let* ((hello       (request ':hello :versions '(2) :capabilities '(:debugger :approvals)))
             (scope       (getf hello :operation-scope))
             (id          (independent-client-tests--browse #'request channel))
             (opened      (request ':open :channel id :operation-id (format nil "~A:1" scope)))
             (incarnation (getf opened :incarnation))
             (cut         (request ':subscribe
                                   :channel-id      id
                                   :subscription-id "1"
                                   :incarnation     incarnation
                                   :approves-p      t
                                   :topics          '(:work-finished :interaction-opened
                                                      :interaction-updated :interaction-settled)))
             (ready       (await-topic ':subscription-ready))
             (settings    (request ':settings :channel-id id :subscription-id "1"))
             (operation   (format nil "~A:2" scope)))
        (test-assert (and (= 2 (getf hello :version)) (member ':debugger (getf hello :capabilities))
                          (member ':approvals (getf hello :capabilities))
                          (member ':approval (getf hello :interaction-types)))
                     "Hello admits debugger and approvals and advertises the approval kind.")
        (test-assert (and (equal (getf opened :channel-id) id) (getf opened :started-p)
                          (non-empty-string-p incarnation))
                     "The unloaded channel was opened with a new incarnation on the same connection.")
        (test-assert (and (eq (getf cut :status) ':fresh)
                          (getf (getf cut :snapshot) :state)
                          (equal (getf ready :epoch) (getf cut :epoch))
                          (eql (getf ready :cursor) (getf cut :cursor)))
                     "The subscription became ready at the fresh snapshot cut.")
        (let ((onboarding (find "onboarding-p" (getf settings :items) :test #'equal
                                :key                                        (lambda (item) (getf item :name)))))
          (test-assert (and (non-empty-string-p (getf onboarding :revision))
                            (null (getf onboarding :value t)))
                       "The settings read confirms that onboarding is disabled in this session."))
        (let* ((command     "echo local-lisp-approval")
               (source      (format nil
                                    "(handler-case (shell.run :command ~S)
                                       (shell-command-error (failure)
                                         (unless (tool-result-denied-p (shell-command-error-result failure))
                                           (error failure))))"
                                    command))
               (admission   (request ':submit :channel-id id :subscription-id "1"
                                              :operation-id operation :text source))
               (submission  (getf admission :submission-id))
               (interaction (await-topic ':interaction-opened ':work-finished))
               (descriptor  (getf interaction :data))
               (identity    (getf descriptor :id))
               (revision    (getf descriptor :revision))
               (state       (request ':state :channel-id id :subscription-id "1")))
          (test-assert (and (equal (getf interaction :channel-id) id)
                            (equal (getf interaction :subscription-id) "1")
                            (equal (getf interaction :operation-id) operation)
                            (eq (getf descriptor :kind) ':approval)
                            (non-empty-string-p identity)
                            (typep revision '(integer 1))
                            (getf (getf descriptor :content) :choices)
                            (find (list :name "command" :value command)
                                  (getf (getf descriptor :content) :fields) :test #'equal)
                            (member descriptor (getf state :interactions) :test #'equal))
                       "The routed state includes the approval opened by the Lisp submission.")
          (let* ((answer     (request ':answer-interaction :channel-id id :subscription-id "1"
                                                          :operation-id (format nil "~A:3" scope)
                                                          :interaction-id identity :revision revision
                                                          :action ':cancel :value ':null))
                 (settled    (await-topic ':interaction-settled ':work-finished))
                 (settlement (getf settled :data))
                 (finished   (await-topic ':work-finished))
                 (data       (getf finished :data)))
            (test-assert (and (equal (getf answer :interaction-id) identity)
                              (eql (getf answer :revision) revision)
                              (eq (getf answer :status) ':accepted)
                              (equal (getf settled :channel-id) id)
                              (equal (getf settled :subscription-id) "1")
                              (equal (getf settled :operation-id) operation)
                              (equal (getf settlement :id) identity)
                              (eql (getf settlement :revision) revision)
                              (eq (getf settlement :status) ':cancelled)
                              (= 1 (count ':interaction-settled events :key #'event-topic)))
                         "The answer cancels that approval revision and produces one correlated settlement.")
            (test-assert (and (member (getf admission :status) '(:admitted :queued))
                              (equal (getf admission :operation-id) operation)
                              (non-empty-string-p submission)
                              (equal (getf finished :subscription-id) "1")
                              (equal (getf finished :channel-id) id)
                              (equal (getf finished :operation-id) operation)
                              (equal (getf data :submission-id) submission)
                              (eq (getf data :kind) ':lisp)
                              (eq (getf data :outcome) ':done)
                              (= 1 (count ':work-finished events :key #'event-topic)))
                         "The local Lisp submission produced one correlated settlement before detachment.")))
        (approve-command id scope)
        (let* ((state   (request ':onboarding-state :channel-id id :subscription-id "1"))
               (lesson  (first (getf state :pending)))
               (updated (request ':onboarding-record :channel-id id :subscription-id "1"
                                                      :operation-id (format nil "~A:6" scope)
                                                      :lessons (list lesson) :status ':completed)))
          (test-assert (and (not (getf state :enabled-p t)) (stringp lesson)
                            (member lesson (getf updated :completed) :test #'equal)
                            (not (member lesson (getf updated :pending) :test #'equal))
                            (equal updated (request ':onboarding-state :channel-id id :subscription-id "1")))
                       "Users can complete lessons during replay even if automatic onboarding is disabled."))
        (request ':unsubscribe :subscription-id "1")
        (let ((closed (await-topic ':subscription-closed)))
          (test-assert (eq (getf (getf closed :data) :reason) ':unsubscribed)
                       "The subscription closes on unsubscribe.")))))
  nil)

(-> test-independent-client-loopback () null)
(defun test-independent-client-loopback ()
  "Test that a TCP client can browse history and answer approvals for Lisp and agent tool calls."
  (with-test-configuration (configuration root)
    (let* ((configuration (configuration-copy configuration :working-directory root :session-title-generation-p nil))
           (channel       "independent-client")
           (conversation  (world-tests--persisted-conversation configuration channel 1000))
           (call          (agent-test-call :call-id   "shell"
                                           :namespace "shell"
                                           :name      "run"
                                           :arguments (json-encode (json-object "command" "echo 'approved shell output'"))))
           (provider      (make-instance 'scripted-provider
                                         :configuration configuration
                                         :results       (list (agent-test-result "shell-call" (list call))
                                                              (agent-test-result "done" (list (agent-test-message "Done.")))))))
      (conversation-append-user-message conversation "The second message.")
      (world-tests--persisted-conversation configuration "independent-target" 1001)
      (test-call-with-function-replacements
       (list (list 'provider-create (lambda (&rest arguments)
                                      (declare (ignore arguments))
                                      provider)))
       (lambda ()
         (world-server-tests--call-with-server
          configuration
          (lambda (server)
            (let ((locator (world-server-locator server))
                  (socket  (make-instance 'sb-bsd-sockets:inet-socket :type ':stream :protocol ':tcp)))
              (unwind-protect
                   (progn
                     (sb-bsd-sockets:socket-connect socket
                                                    (sb-bsd-sockets:make-inet-address (getf locator :host))
                                                    (getf locator :port))
                     (independent-client-tests--exchange
                      (sb-bsd-sockets:socket-make-stream socket :input        t
                                                                :output       t
                                                                :element-type '(unsigned-byte 8)
                                                                :buffering    ':full)
                      channel))
                (sb-bsd-sockets:socket-close socket))))
          :permission-mode ':ask)))))
  nil)
