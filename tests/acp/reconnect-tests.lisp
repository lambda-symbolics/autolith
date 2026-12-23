(in-package #:autolith)

;;;; -- ACP Disconnection --

(-> test-acp-session-setup-disconnection () null)
(defun test-acp-session-setup-disconnection ()
  "Test that loss before ACP registration does not leave a dead session."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
        (let ((register   (symbol-function 'agentcomms::agent--register-session))
              (injected-p nil))
         (test-call-with-function-replacements
          (list (list 'agentcomms::agent--register-session
                      (lambda (&rest arguments)
                        (let ((session (acp-service--session service (second arguments))))
                          (world-mux-close (acp-service-connection service))
                          (setf injected-p t)
                          (test-assert (task-tests--wait-until
                                        (lambda () (channel-subscription-closed-p session)) 2)
                                       "the route observes terminal loss before ACP registration"))
                        (apply register arguments))))
          (lambda ()
            (test-assert (handler-case (progn (agentcomms:client-new-session client (namestring root)) nil)
                           (agentcomms:acp-remote-error () t))
                         "new reports failure after terminal connection loss")
            (test-assert injected-p "The route reached the registration boundary before failing.")
            (test-assert (zerop (hash-table-count (acp-service-sessions service)))
                         "the dead route is absent from the service")
            (test-assert (null (agentcomms:acp-agent-session-ids service))
                         "the dead route is absent from the editor protocol registry")))))))
  nil)

(-> test-acp-request-interrupted-wire-data () null)
(defun test-acp-request-interrupted-wire-data ()
  "Preserve unknown execution and request identity through the ACP wire error."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
       (declare (ignore service))
       (let ((identifier  (agentcomms:client-new-session client (namestring root)))
             (original    (symbol-function 'world-mux-await-call))
             (interrupted nil))
         (test-call-with-function-replacements
          (list (list 'world-mux-await-call
                      (lambda (connection ticket)
                        (when (eq (world-mux-ticket-method ticket) ':submit)
                          (setf interrupted ticket)
                          (error 'world-mux-interrupted
                                 :message             "Injected lost reply."
                                 :identifier          (autolith-protocol::world-mux-ticket-identifier ticket)
                                 :method              (world-mux-ticket-method ticket)
                                 :operation-id        (world-mux-ticket-operation-id ticket)
                                 :possibly-executed-p t))
                        (funcall original connection ticket))))
          (lambda ()
            (let* ((failure (handler-case
                                (progn
                                  (agentcomms:client-prompt
                                   client identifier (list (agentcomms:acp-text-content "submit")))
                                  nil)
                              (agentcomms:acp-remote-error (condition) condition)))
                   (data    (and failure (agentcomms:acp-method-error-data failure))))
              (test-assert failure "the lost reply is an ACP request error")
              (let ((operation-id (and interrupted (world-mux-ticket-operation-id interrupted))))
                (test-assert
                 (and data operation-id
                      (equal "interrupted" (agentcomms:json-get data "outcome"))
                      (equal "unknown" (agentcomms:json-get data "executionOutcome"))
                      (eql (autolith-protocol::world-mux-ticket-identifier interrupted)
                           (agentcomms:json-get data "requestId"))
                      (equal operation-id (agentcomms:json-get data "operationId"))
                      (equal "submit" (agentcomms:json-get data "command")))
                 "wire error data retains the transmitted request's uncertain execution and identity")))))))))
  nil)

(-> test-acp-session-close-preserves-replacement () null)
(defun test-acp-session-close-preserves-replacement ()
  "Do not remove a replacement registration while an older close returns."
  (let* ((service     (make-instance 'acp-service))
         (identifier  (make-identifier))
         (previous    (make-instance 'acp-session :service service :identifier identifier :connection nil))
         (replacement (make-instance 'acp-session :service service :identifier identifier :connection nil))
         (original    (symbol-function 'channel-subscription-close)))
      (setf (gethash identifier (acp-service-sessions service)) previous)
      (test-call-with-function-replacements
       (list (list 'channel-subscription-close
                   (lambda (session)
                     (setf (gethash identifier (acp-service-sessions service)) replacement)
                     (funcall original session))))
       (lambda () (agentcomms:agent-close-session service identifier nil)))
      (test-assert (eq replacement (gethash identifier (acp-service-sessions service)))
                   "a returning older close cannot erase the new registration")
    (funcall original replacement))
  nil)
