(in-package #:autolith)

;;;; -- Operation Extension Boundary Tests --

(-> test-acp-extension-operations-and-invoke () null)
(defun test-acp-extension-operations-and-invoke ()
  "Invoke native command arguments and tool objects through the ACP boundary."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
       (let* ((identifier  (agentcomms:client-new-session client (namestring root)))
              (session     (acp-service--session service identifier))
              (application (acp-session-test--application session))
              (parameters  (tool-object-schema
                            (json-object "text"   (tool-string-property "Text to echo.")
                                         "nested" (json-object "type" "object"))
                            '("text" "nested")))
              (tool        (make-instance 'application-operation-test-tool
                                          :namespace "acp-test" :name "echo"
                                          :description "Exercise headless tool authority."
                                          :parameters  parameters))
              (arguments   (agentcomms:json-object
                            "text" "approved" "nested" (agentcomms:json-object
                                                        "CamelCase" ':null "false" (argo:json-false)))))
         (tool-registry-register (application-tool-registry application) tool)
         (let* ((catalog   (agentcomms:client-agent-request
                            client "_autolith/operations" (agentcomms:json-object "sessionId" identifier)))
                (items     (agentcomms:json-get (agentcomms:json-get catalog "value") "items"))
                (supported (find (tool-canonical-name tool) items :test #'equal
                                 :key                                   (lambda (row) (agentcomms:json-get row "name"))))
                (settings  (find "settings" items :test #'equal
                                 :key                   (lambda (row) (agentcomms:json-get row "name")))))
           (test-assert (equal "ok" (agentcomms:json-get catalog "outcome")) "the catalog is readable")
           (test-assert (eq t (agentcomms:json-get supported "admitted")) "idle tools are admitted")
           (test-assert (argo:json-false-p (gethash "terminalOwning" supported)) "tools do not own the terminal")
           (test-assert (eq t (agentcomms:json-get settings "terminalWithoutArguments"))
                        "the settings picker needs arguments for headless use")
           (test-assert (equal "array" (agentcomms:json-get
                                           (agentcomms:json-get settings "argumentSchema") "type"))
                        "command arguments are arrays"))
         (agentcomms:client-set-mode client identifier "full-access")
         (setf (acp-session-test-wire-events client) nil)
         (agentcomms:client-cancel client identifier)
         (let* ((response (agentcomms:client-agent-request
                           client "_autolith/invoke"
                           (agentcomms:json-object "sessionId" identifier
                                                  "operation" (tool-canonical-name tool) "arguments" arguments)))
                (outcome  (agentcomms:json-get response "outcome"))
                (decoded  (application-operation-test-tool-arguments tool)))
           (test-assert (equal "ok" outcome)
                        (format nil "The invocation after cancellation succeeds (outcome ~S, condition type ~S)."
                                outcome (agentcomms:json-get response "conditionType")))
           (when (equal "ok" outcome)
             (test-assert (equal "full-access allow: approved"
                                 (agentcomms:json-get (agentcomms:json-get response "value") "result"))
                          "The tool uses the mode selected by the editor.")
             (test-assert (eq (application-agent application)
                              (tool-context-agent (application-operation-test-tool-context tool)))
                          "The tool retains the session agent.")
             (test-assert (nth-value 1 (gethash "CamelCase" (gethash "nested" decoded)))
                          "Object member names retain their case.")
             (test-assert (null (gethash "CamelCase" (gethash "nested" decoded))) "Tool null is not false.")
             (test-assert (json-false-p (gethash "false" (gethash "nested" decoded))) "Tool false is distinct.")))
         (dolist (request (list
                           (agentcomms:json-object "operation" "settings"
                                                   "arguments" (vector (agentcomms:json-object "keyword" "cache-miss-notices-p") t))
                           (agentcomms:json-object "operation" "permissions"
                                                  "arguments" (vector (agentcomms:json-object "keyword" "auto")))))
           (setf (gethash "sessionId" request) identifier)
           (let* ((response (agentcomms:client-agent-request client "_autolith/invoke" request))
                  (outcome  (agentcomms:json-get response "outcome"))
                  (value    (agentcomms:json-get response "value")))
             (test-assert (equal "ok" outcome)
                          (format nil "The native command succeeds (~S): ~A"
                                  outcome (agentcomms:json-get response "report")))
             (test-assert (and (hash-table-p value)
                               (nth-value 1 (gethash "result" value))
                               (null (gethash "result" value)))
                          "The command result is present and null.")))
         (test-assert (config :cache-miss-notices-p (application-configuration application))
                      "The command applies the keyword setting and boolean value.")
         (acp-session-test-check-turns client '("invoke" "invoke" "invoke")
                                      '("end-turn" "end-turn" "end-turn"))
         (let ((execute (symbol-function 'application-command-execute))
               (path    (namestring root))
               (result  (json-false)))
           (test-call-with-function-replacements
            (list (list 'application-command-execute
                        (lambda (command application invocation)
                          (values (funcall execute command application invocation) result))))
            (lambda ()
              (flet ((invoke ()
                       (let ((response (agentcomms:client-agent-request
                                        client "_autolith/invoke"
                                        (agentcomms:json-object "sessionId" identifier "operation" "settings"
                                                               "arguments" (vector "Extra-Skill-Roots" (vector path))))))
                         (test-assert (equal "ok" (gethash "outcome" response)) "settings invocation succeeds")
                         (gethash "result" (gethash "value" response)))))
                (test-assert (json-false-p (invoke)) "an explicit scalar false command result encodes as false")
                (setf result (vector (agentcomms:json-object "CamelCase" path "false" (json-false) "null" ':null)
                                     (json-false)))
                (let ((value (invoke)))
                  (test-assert (and (vectorp value)
                                    (equal path (gethash "CamelCase" (aref value 0)))
                                    (json-false-p (gethash "false" (aref value 0)))
                                    (null (gethash "null" (aref value 0) ':missing))
                                    (json-false-p (aref value 1)))
                               "structured results retain arrays, member name case, null and false"))
                (test-assert (equal (list path) (config :extra-skill-roots (application-configuration application)))
                             "the settings command accepts a mixed-case name and an array of roots")))))
         (dolist (request (list
                           (agentcomms:json-object "operation" "settings" "arguments" (agentcomms:json-object))
                           (agentcomms:json-object "operation" (tool-canonical-name tool) "arguments" #())
                           (agentcomms:json-object "operation" "permissions" "arguments"
                                                  (vector (agentcomms:json-object "keyword" 7)))
                           (agentcomms:json-object "operation" "permissions" "arguments"
                                                  (vector (agentcomms:json-object "keyword" "full" "extra" t)))))
           (setf (gethash "sessionId" request) identifier)
           (test-assert (equal "condition" (agentcomms:json-get
                                              (agentcomms:client-agent-request client "_autolith/invoke" request) "outcome"))
                        "invalid containers and keyword tags fail before execution"))
         (let ((response (agentcomms:client-agent-request
                          client "_autolith/invoke"
                          (agentcomms:json-object "sessionId" identifier "operation" "permissions"
                                                 "arguments" #("auto")))))
           (test-assert (and (equal "condition" (agentcomms:json-get response "outcome"))
                             (equal "invalid-arguments" (agentcomms:json-get response "conditionType")))
                        (format nil "The native command rejects a string where it expects a keyword: ~A"
                                (agentcomms:json-encode response))))
         (dolist (operation '("settings" "missing-operation"))
            (let ((response (agentcomms:client-agent-request
                             client "_autolith/invoke"
                             (agentcomms:json-object "sessionId" identifier "operation" operation))))
              (test-assert (equal "unsupported" (agentcomms:json-get response "outcome"))
                           (format nil "The same session reports ~S as unsupported: ~A"
                                   operation (agentcomms:json-encode response)))))
         (test-assert (= 1 (application-operation-test-tool-calls tool)) "the tool executes exactly once")))))
  nil)

(-> test-acp-extension-delete-confirmation () null)
(defun test-acp-extension-delete-confirmation ()
  "Test explicit Delete consent and receipt ordering over ACP."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
         (let* ((source          (agentcomms:client-new-session client (namestring root)))
                (session         (acp-service--session service source))
                (route           (channel-subscription-route session))
                (channels        (list "parent" source))
                (scope           (list :source source :target "parent" :channels channels))
                (identifier      "delete-test:1")
                (invocation      (agentcomms:json-object "sessionId" source "operation" "DELETE" "arguments" #("parent-name")))
                (begin           (symbol-function 'world-mux-begin-call))
                (await           (symbol-function 'world-mux-await-call))
                (bridge          (symbol-function 'acp-mux-interrupted))
                (interrupted     nil)
                (submissions     0)
                (delete-receipts 0)
                (choice          nil))
          (test-call-with-function-replacements
           (list
            (list 'world-mux-begin-call
                  (lambda (connection method &rest arguments)
                    (case method
                      ((:resolve-channel-deletion :delete-channel)
                       (test-assert (and (eq route (getf arguments :route))
                                         (equal source (getf arguments :channel-id)))
                                    "Resolve and submit Delete on the same route.")
                       (if (eq method ':delete-channel)
                           (progn
                             (incf submissions)
                             (test-assert (equal scope (getf arguments :fields)) "Submit the exact resolved scope."))
                           (test-assert (equal '(:target "parent-name") (getf arguments :fields))
                                        "Resolve the requested designator."))
                       (make-world-mux-ticket :identifier 1 :method method :operation-id identifier))
                      (otherwise
                       (apply begin connection method arguments)))))
            (list 'world-mux-await-call
                  (lambda (connection ticket)
                    (case (world-mux-ticket-method ticket)
                      (:resolve-channel-deletion
                       scope)
                      (:delete-channel
                       (incf delete-receipts)
                       (if (= 1 delete-receipts)
                           (list :status ':deleted :source source :target "wrong-parent"
                                 :operation-id identifier :destination "inbox")
                           (progn
                             (autolith-protocol::channel-subscription--close
                              session :wire-p t :reason (list :reason ':deletion-pending
                                                              :data   (list :operation-id identifier)))
                             (test-assert (eq session (acp-service--session service source))
                                          "The provisional close does not unregister the ACP session.")
                             (list :status ':deleted :source source :target "parent"
                                   :operation-id identifier :destination "inbox"))))
                      (otherwise
                         (funcall await connection ticket)))))
            (list 'acp-mux-interrupted
                  (lambda (condition)
                    (setf interrupted condition)
                    (funcall bridge condition))))
           (lambda ()
             (flet ((submit ()
                      "Return the response to the editor invocation."
                      (agentcomms:client-agent-request client "_autolith/invoke" invocation)))
               (test-assert (equal "unsupported" (agentcomms:json-get (submit) "outcome"))
                            "An editor without the dedicated confirmation cannot submit Delete.")
               (setf (acp-session-test-delete-confirmation client)
                     (lambda (request)
                       (test-assert (and (equal source (agentcomms:json-get request "sessionId"))
                                         (equal source (agentcomms:json-get request "source"))
                                         (equal "parent" (agentcomms:json-get request "target"))
                                         (equalp (coerce channels 'vector) (agentcomms:json-get request "channels")))
                                    "The editor receives the server's exact deletion scope.")
                       (agentcomms:json-object "confirmed" choice)))
               (dolist (answer (list (argo:json-false) "true"))
                 (setf choice answer)
                 (test-assert (equal "cancelled" (agentcomms:json-get (submit) "outcome"))
                              "Only JSON true confirms Delete."))
               (test-assert (zerop submissions) "A declined or unsupported confirmation never submits a mutation.")
               (setf choice t)
               (let ((remote-error
                       (handler-case (submit)
                         (agentcomms:acp-remote-error (condition)
                           (test-assert (equal "_autolith/invoke"
                                               (agentcomms:acp-remote-error-method condition))
                                        "The mismatch is bridged as the invocation's remote error.")
                           condition))))
                 (test-assert (and (typep interrupted 'world-mux-interrupted)
                                   (= 1 (world-mux-interrupted-identifier interrupted))
                                   (eq ':delete-channel (world-mux-interrupted-method interrupted))
                                   (equal identifier (world-mux-interrupted-operation-id interrupted))
                                   (world-mux-interrupted-possibly-executed-p interrupted))
                              "A mismatched receipt retains typed correlation details.")
                 (test-assert (typep remote-error 'agentcomms:acp-remote-error)
                              "A mismatched receipt becomes a typed ACP remote error.")
                 (test-assert (= 1 submissions) "A mismatched receipt records one physical submission.")
                 (test-assert (eq session (acp-service--session service source))
                              "A mismatched receipt does not unregister the ACP session.")
                 (test-assert (null (acp-session-deletion-ticket session))
                              "The bridged mismatch clears the pending deletion ticket."))
               (let* ((response (submit))
                      (result   (agentcomms:json-get (agentcomms:json-get response "value") "result")))
                 (test-assert (and (= 2 submissions) (equal "ok" (agentcomms:json-get response "outcome"))
                                   (equal "deleted" (agentcomms:json-get result "status"))
                                   (equal identifier (agentcomms:json-get result "operationId"))
                                   (equal "inbox" (agentcomms:json-get result "destination")))
                              "Return the destination with the durable receipt."))
               (test-assert (not (gethash source (acp-service-sessions service)))
                            "Unregister the deleted source after completion."))))))))
  nil)
