(in-package #:autolith)

;;;; -- ACP Checkpoint Recovery --

(-> acp-reconnect-test--texts (acp-session-test-client) list)
(defun acp-reconnect-test--texts (client)
  "Return the assistant text chunks CLIENT received, oldest first."
  (loop for update in (reverse (acp-session-test-updates client))
        when (eq (agentcomms:acp-update-kind update) ':agent-message-chunk)
          collect (agentcomms:acp-content-text (agentcomms:json-get update "content"))))

(-> test-acp-session-checkpoint-reconnect () null)
(defun test-acp-session-checkpoint-reconnect ()
  "Test that a shared connection retains the editor's routes through a planned checkpoint."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
       (let* ((identifier  (agentcomms:client-new-session client (namestring root)))
              (other-id    (agentcomms:client-new-session client (namestring root)))
              (session     (acp-service--session service identifier))
              (other       (acp-service--session service other-id))
              (connection  (acp-service-connection service))
              (application (acp-session-test--application session)))
         (world-server-call-quiesced
          *acp-session-test-server* application
          (lambda () (funcall *checkpoint-thread-quiescer* (lambda () nil))))
         (test-assert (channel-subscription-call session ':state)
                      "the route answers a read after planned recovery")
         (test-assert (eq ':end-turn
                          (agentcomms:client-prompt client identifier (list (agentcomms:acp-text-content "continue"))))
                      "the same editor session completes a prompt after recovery")
         (test-assert (and (eq connection (channel-subscription-connection session))
                           (eq connection (channel-subscription-connection other))
                           (channel-subscription-call other ':state))
                      "both editor routes remain usable on the same connection")
         (test-assert (= 1 (count "delta" (acp-reconnect-test--texts client) :test #'equal))
                      "the editor receives the completed prompt's text once")))
     :results (list (acp-session-test-text-result "delta"))))
  nil)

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
       (let ((identifier (agentcomms:client-new-session client (namestring root)))
             (original   (symbol-function 'world-mux-await-call)))
         (test-call-with-function-replacements
          (list (list 'world-mux-await-call
                      (lambda (connection ticket)
                        (when (eq (world-mux-ticket-method ticket) ':submit)
                          (error 'world-mux-interrupted :message      "Injected lost reply."
                                                        :identifier 7 :method ':submit
                                                        :reconnect-id "checkpoint-test"))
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
              (test-assert
               (and data
                    (equal "interrupted" (agentcomms:json-get data "outcome"))
                    (equal "unknown" (agentcomms:json-get data "executionOutcome"))
                    (eql 7 (agentcomms:json-get data "requestId"))
                    (equal "submit" (agentcomms:json-get data "command"))
                    (equal "checkpoint-test" (agentcomms:json-get data "reconnectId")))
               "wire error data retains the transmitted request's uncertain execution"))))))))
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
