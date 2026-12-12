(in-package #:autolith)

;;;; -- ACP Conversation Extension Tests --

(-> acp-conversations-test--make (configuration string string) conversation)
(defun acp-conversations-test--make (configuration identifier text)
  "Create and persist one conversation with a user message."
  (let ((conversation (conversation-create
                       configuration
                       :identifier   identifier
                       :storage-root (configuration-conversation-root configuration))))
    (conversation-append-user-message conversation text)
    (world-channel-register configuration identifier
                            :workspace (world-workspace-name (config :working-directory configuration)))
    conversation))

(-> test-acp-extension-conversations-paging-and-fields () null)
(defun test-acp-extension-conversations-paging-and-fields ()
  "Page through matching conversations after the catalogue's leading non-conversation row."
  (with-test-configuration (configuration root)
      (acp-conversations-test--make configuration "conversation-one" "first user message")
      (acp-conversations-test--make configuration "conversation-two" "second user message")
      (acp-conversations-test--make configuration "conversation-three" "third user message")
      (acp-session-test--call-with-client
       configuration
       (lambda (service client)
         (declare (ignore service))
         (let* ((identifier (agentcomms:client-new-session client (namestring root)))
                (cwd        (namestring (config :working-directory configuration)))
                (wanted     '("conversation-one" "conversation-two" "conversation-three"))
                (seen       nil)
                (cursor     nil))
           ;; The catalogue emits a workspace row before its channels.
           (loop for response = (agentcomms:client-agent-request
                                 client "_autolith/conversations"
                                  (agentcomms:json-object "sessionId" identifier "cwd" cwd "cursor" cursor "limit" 1))
                 for page = (agentcomms:json-get response "value")
                 for rows = (agentcomms:json-get page "items")
                 repeat 100
                 do (test-assert (equal "ok" (agentcomms:json-get response "outcome"))
                                 "The page request succeeds using its cursor.")
                    (test-assert (and (vectorp rows) (= (length rows) 1))
                                 "Each page contains one matching conversation.")
                    (loop for row across rows
                          do (test-assert (stringp (gethash "displayId" row)) "a channel row has a display id")
                             (test-assert (equal cwd (namestring (uiop:ensure-directory-pathname (gethash "directory" row))))
                                          "cwd matches the stored workspace")
                             (when (member (gethash "id" row) wanted :test #'equal)
                               (test-assert (stringp (gethash "preview" row)) "the durable row includes a preview")
                               (test-assert (eql 1 (gethash "userTurnCount" row)) "the row counts user turns")
                               (test-assert (argo:json-false-p (gethash "live" row)) "an unhosted channel is not live")
                               (test-assert (and (integerp (gethash "createdAt" row))
                                                 (integerp (gethash "lastActivityAt" row)))
                                            "the row includes catalogue timestamps"))
                             (push (gethash "id" row) seen))
                    (setf cursor (gethash "nextCursor" page))
                    (unless cursor (return))
                    (test-assert (stringp cursor) "the continuation is an opaque string"))
           (test-assert (null cursor) "paging terminates")
           (test-assert (equal (sort (copy-list wanted) #'string<) (sort seen #'string<))
                        "Paging through filtered rows visits each matching channel once.")))))
  nil)

(-> test-acp-extension-conversations-invalid-bounds () null)
(defun test-acp-extension-conversations-invalid-bounds ()
  "Reject malformed cursors and limits outside the bounded page range."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
       (let* ((identifier (agentcomms:client-new-session client (namestring root)))
              (session    (acp-service--session service identifier)))
         (dolist (params (list (agentcomms:json-object "limit" 0)
                               (agentcomms:json-object "limit" 101)
                               (agentcomms:json-object "cursor" "not-an-integer")
                               (agentcomms:json-object "cursor" (format nil "~D:1" most-positive-fixnum))))
            (setf (gethash "sessionId" params) (channel-subscription-identifier session))
            (test-assert (equal "condition" (agentcomms:json-get
                                             (agentcomms:client-agent-request client "_autolith/conversations" params)
                                             "outcome"))
                         "invalid conversation paging parameters are rejected"))))))
  nil)

(-> test-acp-extension-conversations-live-tool-result () null)
(defun test-acp-extension-conversations-live-tool-result ()
  "List an owned conversation mid-tool, then persist and reload its real result."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
         (declare (ignore service))
         (let ((identifier (agentcomms:client-new-session client (namestring root))))
          (dolist (cwd (list nil (namestring (config :working-directory configuration))))
            (let* ((owner (acp-conversations-test--make configuration (make-identifier) "Run a tool."))
                   (lease (conversation-lease-acquire configuration (conversation-identifier owner))))
              (unwind-protect
                   (progn
                     (conversation-append-provider-item
                      owner (json-object "type" "function_call" "call_id" "live-call"
                                         "name" "run" "namespace" "shell" "arguments" "{}"))
                     (let ((reply (agentcomms:client-agent-request
                                   client "_autolith/conversations"
                                   (agentcomms:json-object "sessionId" identifier "cwd" cwd))))
                       (test-assert (equal "ok" (agentcomms:json-get reply "outcome"))
                                    "a catalogue query succeeds during an outstanding tool call"))
                     (conversation-append-tool-result owner "live-call" :tool-name "shell.run"
                                                      :output                      "The real result.")
                     (let* ((loaded  (conversation-load (conversation-pathname owner)))
                            (outputs (remove-if-not
                                      (lambda (item)
                                        (equal (json-get item "type") "function_call_output"))
                                      (conversation-input-items loaded))))
                       (test-assert
                        (and (= 1 (length outputs))
                             (equal (json-get (first outputs) "output") "The real result."))
                        "the owner records its real result in a reloadable conversation")))
                (conversation-lease-release lease))))))))
  nil)
