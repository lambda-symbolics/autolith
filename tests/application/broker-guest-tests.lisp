(in-package #:autolith)

(-> test-broker-guest--grant-turns (application function) null)
(defun test-broker-guest--grant-turns (application request)
  "Test that the authority server classifies each request against its own turn."
  (let ((conversation (application-conversation application))
        (instructions nil))
    (test-call-with-function-replacements
     (list (list 'permissions-model-classify-grant
                 (lambda (grant &key provider configuration user-instructions)
                   (declare (ignore grant provider configuration))
                   (push user-instructions instructions)
                   ':allow)))
     (lambda ()
       (setf (application-permission-mode application) ':auto)
       (unwind-protect
            (dolist (text '("Build the library." "Build the tests."))
              (let* ((record (nth-value 1 (conversation-append-user-message conversation text)))
                     (*application-permission-turn* (cons conversation (getf (rest record) :seq))))
                (conversation-append-provider-item conversation (agent-test-message "Starting the build."))
                (funcall request '(:request (:allow-metadata-write (".git") :scope :once :reason "Build.")))))
         (setf (application-permission-mode application) ':sandboxed))))
    (test-assert (equal instructions '("Build the tests." "Build the library."))
                 "The same server sees each current user instruction across intervening provider output."))
  nil)

(-> test-broker-guest () null)
(defun test-broker-guest ()
  "Test that a guest can use the broker but cannot borrow its filesystem or environment."
  (test-broker--call
   (lambda (broker channel private)
     (let* ((application   (authority-broker-application broker))
            (configuration (application-configuration application))
            (workspace     (config :working-directory configuration))
            (credential    (configuration-api-keys-path configuration))
            (cleanup       (symbol-function 'cl-exec-sandbox:sandbox-plan-cleanup))
            (cleaned       0)
            (provider      (make-instance 'scripted-provider :configuration configuration
                                                             :results (list (agent-test-result
                                                                             "answer" (list (agent-test-message "hello")))))))
       (test-write-text credential "private fixture")
       (setf (application-provider application) provider)
       (with-test-environment (("OPENAI_API_KEY" "fixture") ("CL_SOURCE_REGISTRY" "fixture"))
         (test-call-with-function-replacements
          (list (list 'cl-exec-sandbox:sandbox-plan-cleanup
                      (lambda (plan)
                        (multiple-value-prog1 (funcall cleanup plan) (incf cleaned))))
                (list 'application-approval-possible-p (constantly t))
                (list 'application-select-approval (constantly ':once)))
          (lambda ()
            (broker-guest-call
             broker channel
             (lambda (request)
               (flet ((evaluate (form)
                        (first (funcall request (list :eval (list form))))))
                 (test-assert (eq (funcall request '(:mode)) ':sandboxed)
                              "The guest can query its channel over the inherited socket.")
                 (test-assert (equal "T" (evaluate "(notany #'uiop:getenv '(\"OPENAI_API_KEY\" \"CL_SOURCE_REGISTRY\" \"AUTOLITH_BROKER_FD\"))"))
                              "The guest has neither host settings nor an exported broker descriptor.")
                 (dolist (path (list credential (merge-pathnames "secret" private)))
                   (test-assert (equal ":DENIED" (evaluate (format nil "(handler-case (with-open-file (s ~S) (read-byte s nil)) (file-error () :denied))" path)))
                                "The guest cannot open a host credential or blacklisted file."))
                 (test-assert (equal ":DENIED" (evaluate "(handler-case (with-open-file (s \"direct\" :direction :output) :written) (file-error () :denied))"))
                              "The guest cannot write the workspace directly.")
                 (test-assert (eq (getf (funcall request '(:request (:read-roots nil :write-roots nil
                                                                     :network nil :allow-metadata-write (".git")
                                                                     :unrestricted-p nil :scope :once :reason "Run a build.")))
                                        :scope)
                                  ':once)
                              "The broker approves a guest permission request.")
                 (let ((result (funcall request '(:shell "printf output > artifact && cat artifact"))))
                   (test-assert (and (first result) (search "output" (second result))
                                     (probe-file (merge-pathnames "artifact" workspace))
                                     (null (authority-broker-grants broker channel)))
                                "The broker claims the grant and hands off the workspace command."))
                 (test-assert (and (equal (funcall request '(:turn "Greet me.")) "hello")
                                   (null (scripted-provider-results provider)))
                              "The guest completes a turn using the provider in the host.")
                 (funcall request '(:eval ("(in-package #:autolith)"
                                           "(let* ((context *broker-guest-context*)
                                                   (broker (agent-observer-authority-broker (tool-context-observer context)))
                                                   (channel (conversation-identifier (tool-context-conversation context))))
                                              (multiple-value-bind (handle pipes)
                                                  (authority-broker-spawn-command broker channel \"/bin/sh\" '(\"-c\" \"exec sleep 30\"))
                                                (declare (ignore handle))
                                                (broker--close-descriptors pipes)))")))
                 (test-broker-guest--grant-turns application request)
                 (test-assert (= 1 (hash-table-count (authority-broker-processes broker)))
                              "One command is outstanding at shutdown."))))
            (test-assert (and (= cleaned 3) (zerop (hash-table-count (authority-broker-processes broker))))
                         "Shutdown cancels the last command and releases all three plans."))))))))

(-> test-application-guest-selection () null)
(defun test-application-guest-selection ()
  "Test that automatic mode falls back and required mode fails closed."
  (let ((*broker-guest-startup-seconds* 0.05))
    (test-call-with-function-replacements
     (list (list 'broker-guest--request
                 (lambda (process request)
                   (declare (ignore process request))
                   (sleep 1)
                   ':ready)))
     (lambda ()
       (test-assert (handler-case (broker-guest--handshake (broker-guest-create) "test")
                      (broker-protocol-error (condition)
                        (eq (broker-protocol-error-operation condition) ':startup-timeout)))
                    "The startup deadline interrupts a stalled handshake."))))
  (with-test-configuration (configuration)
    (let ((application (make-instance 'application :configuration configuration)))
      (setf (application-permission-mode application) ':sandboxed)
      (test-assert (not (application--guest-active-p application))
                   "Test applications opt out of guest execution by default.")
      (test-call-with-function-replacements
       (list (list 'active-image-current-core (constantly nil)))
       (lambda ()
         (setf (config :sandbox-guest-mode configuration) ':auto)
         (test-assert (not (application--guest-active-p application))
                      "Automatic mode falls back without a matching core.")
         (setf (config :sandbox-guest-mode configuration) ':required)
         (test-assert (handler-case (progn (application--guest-active-p application) nil)
                        (configuration-error ()
                          t))
                      "Required mode fails closed without a matching core.")))))
  nil)

(-> test-guest--turn-results (application) list)
(defun test-guest--turn-results (application)
  "Return scripted calls that read and create a file before invoking the shell and Lisp."
  (flet ((call (namespace name arguments)
           (let ((identifier (format nil "~A-~A" namespace name)))
             (agent-test-result identifier
                                (list (agent-test-call :call-id identifier :namespace namespace
                                                       :name name :arguments (json-encode arguments)))))))
    (list (call "resource" "read" (json-object "uri" "workspace:note"))
          (call "resource" "edit"
                (json-object "uri" "workspace:note"
                             "base-revision"
                             (test-resource-field
                              (tool-result-content
                               (test-resource-call (application-tool-registry application)
                                                   (application-tool-context application)
                                                   :namespace "resource" :name "read"
                                                   :arguments '("uri" "workspace:note")))
                              "Revision: ")
                             "operations" (vector (json-object "op" "replace-empty" "content" "edited"))))
          (call "shell" "run" (json-object "command" "cat note > shell-result"))
          (call "lisp" "eval"
                (json-object "forms" (vector "(with-open-file (s \"lisp-result\" :direction :output) (write-string \"computed\" s))")))
          (agent-test-result "finished" (list (agent-test-message "Finished.")))
          (agent-test-result "again" (list (agent-test-message "Again."))))))

(-> test-application-guest-turn () null)
(defun test-application-guest-turn ()
  "Test that two application turns share a guest and use broker tools and streaming."
  (test-broker--call
   (lambda (broker channel private)
     (declare (ignore channel private))
     (let* ((application   (authority-broker-application broker))
            (configuration (application-configuration application))
            (*configuration* configuration)
            (workspace     (config :working-directory))
            (provider      (make-instance 'scripted-provider :configuration configuration
                                                             :results (test-guest--turn-results application)))
            (deltas        nil)
            (completed     nil)
            (observer      (make-instance 'callback-agent-observer
                                          :text-callback (lambda (text) (push text deltas))
                                          :status-callback
                                          (lambda (status details)
                                            (when (eq status ':tool-call-completed)
                                              (push (getf details :call-id) completed)))
                                          :authority-broker broker
                                          :command-authorization-callback (constantly ':sandboxed)))
            (worker        (lisp-worker-pool-create configuration)))
       (unwind-protect
            (progn
              (setf (config :sandbox-guest-mode configuration) ':auto)
              (setf (application-permission-mode application) ':full-access)
              (test-assert (not (application--guest-active-p application))
                           "Full access uses the host in automatic mode.")
              (setf (application-permission-mode application) ':sandboxed
                    (application-authority-broker application) broker
                    (application-provider application) provider
                    (application-worker application) worker
                    (application-agent application)
                    (agent-create :configuration configuration :provider provider
                                  :conversation (application-conversation application)
                                  :tool-registry (application-tool-registry application) :worker worker))
              (test-assert (application--guest-active-p application)
                           "Automatic mode selects the guest with a matching core and sandbox.")
              (application--run-agent-turn application "Use the tools." :observer observer)
              (let* ((guest   (application-guest application))
                     (process (broker-guest-process guest))
                     (plan    (broker-guest-plan guest))
                     (cleanup (symbol-function 'cl-exec-sandbox:sandbox-plan-cleanup))
                     (cleaned nil))
                (test-assert (and (equal (reverse completed)
                                         '("resource-read" "resource-edit" "shell-run" "lisp-eval"))
                                  (= 5 (count "delta" deltas :test #'equal))
                                  (equal "edited" (uiop:read-file-string (merge-pathnames "note" workspace)))
                                  (equal "edited" (uiop:read-file-string (merge-pathnames "shell-result" workspace)))
                                  (equal "computed" (uiop:read-file-string (merge-pathnames "lisp-result" workspace))))
                             "The host receives deltas and the broker performs all workspace writes.")
                (application-guest-call
                 application
                 (lambda (request)
                   (test-assert
                    (handler-case
                        (progn (funcall request '(:start)) nil)
                      (broker-operation-error ()
                        t))
                    "The Guest reports a failed operation without losing synchronization.")
                   (test-assert
                    (handler-case
                        (application-guest-call
                         application
                         (lambda (nested-request)
                           (broker-lode-load application '(("missing-lode" "/missing-lode.asd"))
                                             nested-request :mode ':activate))
                         :exclusive-p t)
                      (lode-operation-error ()
                        t))
                    "The nested activation reports its failure to the caller.")
                   (test-assert (and (eq guest (application-guest application))
                                     (eq (broker-guest-state guest) ':ready)
                                     (eq (funcall request '(:mode)) ':sandboxed))
                                "The original turn can continue after a nested lode failure.")
                   (test-assert
                    (equal '(":DENIED")
                           (funcall request '(:eval ("(handler-case (with-open-file (s \"direct\" :direction :output) :written) (file-error () :denied))"))))
                    "The same guest cannot write the workspace directly.")))
                (application--run-agent-turn application "Again." :observer observer)
                (test-assert (and (eq guest (application-guest application))
                                  (uiop:process-alive-p process)
                                  (null (scripted-provider-results provider)))
                             "The next application turn reuses the process.")
                (test-call-with-function-replacements
                 (list (list 'cl-exec-sandbox:sandbox-plan-cleanup
                             (lambda (candidate)
                               (multiple-value-prog1 (funcall cleanup candidate)
                                 (when (eq candidate plan)
                                   (setf cleaned t))))))
                 (lambda () (application-shutdown application)))
                (test-assert (and cleaned (null (application-guest application))
                                  (eq (broker-guest-state guest) ':stopped)
                                  (zerop (uiop:wait-process process))
                                  (not (uiop:process-alive-p process))
                                  (not (probe-file (broker-guest-scratch guest))))
                             "Shutdown reaps the guest and releases its sandbox and scratch directory.")))
         (unwind-protect (application-shutdown application)
           (lisp-worker-manager-stop worker)))))))