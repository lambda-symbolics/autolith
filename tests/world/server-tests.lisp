(in-package #:autolith)

;;;; -- World Server Tests --

(define-condition world-server-test-interruption (serious-condition)
  ((report-failure-p
    :initarg       :report-failure-p
    :initform      nil
    :reader        world-server-test-report-failure-p
    :documentation "True if printing this condition signals another interruption."))
  (:documentation "A non-error serious condition injected into an owned world operation.")
  (:report (lambda (condition stream)
             (if (world-server-test-report-failure-p condition)
                 (error 'world-server-test-interruption)
                 (write-string "Synthetic world interruption." stream)))))

(-> world-server-tests/stubs () list)
(defun world-server-tests/stubs ()
  "Return the loader replacements keeping a test world server off private state."
  (flet ((none (&rest arguments)
           "Load nothing."
           (declare (ignore arguments))
           nil))
    (list (list 'image-state-load #'none)
          (list 'mcp-configuration-load #'none)
          (list 'user-init-load #'none))))

(-> world-server-tests/call (function) null)
(defun world-server-tests/call (function)
  "Call FUNCTION with a served test world server, its configuration and root, then stop it."
  (with-test-configuration (configuration root)
    (world-server-tests/call-with-server
     configuration
     (lambda (server)
       (funcall function server configuration root))))
  nil)

(-> world-server-tests/call-with-server (configuration function &key (:permission-mode keyword)) null)
(defun world-server-tests/call-with-server (configuration function &key (permission-mode ':auto))
  "Call FUNCTION with a world server served for CONFIGURATION in this process, then stop it."
  (configuration-ensure-directories configuration)
  (test-call-with-function-replacements
   (world-server-tests/stubs)
   (lambda ()
      (let* ((server        (world-server-create configuration :permission-mode permission-mode))
             (sweep-seconds *world-server-sweep-seconds*)
             (main          (make-thread
                              (lambda ()
                                (let ((*world-server-sweep-seconds* sweep-seconds))
                                  (unwind-protect (world-server-serve server)
                                    (world-server/shutdown server))))
                              :name "Autolith world server test main")))
       (unwind-protect
            (funcall function server)
         (unless (world-server-stopping-p server)
           (world-server-stop server))
         (let ((result (sb-thread:join-thread main :default ':unfinished :timeout 30)))
           (when (thread-alive-p main) (image-daemon:daemon-stop-thread main))
           (test-assert (not (eq result ':unfinished)) "the world server finishes shutdown"))))))
  nil)

(-> world-server-tests/call-with-mux (world-server function &key (:capabilities list)) t)
(defun world-server-tests/call-with-mux (server function &key capabilities)
  "Call FUNCTION with a connection to SERVER, and close it on exit."
  (let ((connection (world-mux-connect (world-server-locator server) :capabilities capabilities)))
    (unwind-protect (funcall function connection)
      (world-mux-close connection))))

(-> test-world-server-ledger-errors () null)
(defun test-world-server-ledger-errors ()
  "Test that an unsafe ledger failure reaches an opening client with its path but no record contents."
  (world-server-tests/call
   (lambda (server configuration root)
     (knowledge-define-schema configuration (knowledge-tests/event-schema))
     (let ((pathname (configuration-fact-path configuration)))
       (with-open-file (stream pathname :direction ':output :if-exists ':append)
         (write-string "(:claim-asserted :private \"secret tail\") (:future-kind :version 9)" stream))
       (let ((before (read-file-into-byte-vector pathname)))
         (world-server-tests/call-with-mux
          server
          (lambda (connection)
            (let ((condition (handler-case (world-client-open connection :directory root)
                               (world-mux-request-error (condition) condition))))
              (test-assert (and (typep condition 'world-mux-request-error)
                                (eq ':unavailable (world-mux-request-error-code condition))
                                (search (namestring pathname) (princ-to-string condition))
                                (not (search "secret tail" (princ-to-string condition))))
                           "The client receives a path-bearing ledger failure without private contents."))))
         (test-assert (equalp before (read-file-into-byte-vector pathname))
                      "A client startup failure leaves interior corruption untouched.")))))
  nil)

(-> test-world-independent-client-launch () null)
(defun test-world-independent-client-launch ()
  "Test that the client CLI can require an immutable world before it launches the client."
  (with-test-configuration (configuration root)
    (let ((program (merge-pathnames "independent-client.lisp" root)))
      (with-open-file (stream program :direction ':output :if-exists ':error)
        (write
         '(handler-case
              (let* ((stdin (loop for stream = *standard-input* then (symbol-value (synonym-stream-symbol stream))
                                  until (not (typep stream 'synonym-stream))
                                  finally (return stream)))
                     (input (sb-sys:make-fd-stream (sb-sys:fd-stream-fd stdin)
                                                   :input t :element-type '(unsigned-byte 8)))
                     (size  (loop with value = 0
                                  repeat 4
                                  do (setf value (+ (ash value 8) (read-byte input)))
                                  finally (return value))))
                (unless (<= 1 size 4096) (sb-ext:exit :code 11))
                (let ((data (make-array size :element-type '(unsigned-byte 8))))
                  (unless (and (= size (read-sequence data input)) (eq :eof (read-byte input nil :eof)))
                    (sb-ext:exit :code 11))
                  (let* ((*read-eval* nil)
                         (frame       (read-from-string (sb-ext:octets-to-string data :external-format :utf-8)))
                         (endpoint    (rest frame)))
                    (sb-ext:exit
                     :code (if (and (equal (rest sb-ext:*posix-argv*)
                                           '("two words" "literal;arg" "--immutable"))
                                    (eq (first frame) :endpoint)
                                    (= (length endpoint) 8)
                                    (equal (getf endpoint :host) "127.0.0.1")
                                    (typep (getf endpoint :port) '(integer 1 65535))
                                    (= (getf endpoint :version) 1)
                                    (plusp (length (getf endpoint :server-id))))
                               75
                               12)))))
            (error () (sb-ext:exit :code 13)))
         :stream stream :readably t))
      (flet ((run-client (configuration &rest options)
               "Run the client CLI for CONFIGURATION and return the exit code."
               (catch 'client-exit
                 (test-call-with-function-replacements
                  (list (list 'main/world-configuration (lambda () configuration))
                        (list 'uiop:quit (lambda (status &key urgent)
                                           (declare (ignore urgent))
                                           (throw 'client-exit status))))
                  (lambda ()
                    (main-dispatch
                     (append '("client") options
                             (list "--" (namestring sb-ext:*runtime-pathname*) "--script" (namestring program)
                                   "two words" "literal;arg" "--immutable"))))))))
        (test-assert
         (eq t (catch 'cold-start
                 (test-call-with-function-replacements
                  (list (list 'world-startup-spawn-fresh
                              (lambda (configuration &key immutable-p permission-mode pristine-p)
                                (declare (ignore configuration permission-mode pristine-p))
                                (throw 'cold-start immutable-p))))
                  (lambda () (run-client configuration "--immutable")))))
         "An explicit immutable request starts a new world in immutable mode.")
        (world-server-tests/call-with-server
         configuration
         (lambda (server)
           (test-assert (= 75 (run-client configuration))
                        "The child received the endpoint frame, EOF and exact arguments.")
           (test-assert (handler-case (progn (run-client configuration "--immutable") nil)
                          (configuration-error () t))
                        "An explicit immutable request rejects a running mutable world.")
           (test-assert (world-server-running-p (world-server-configuration server))
                        "The independently launched client leaves the world running.")))
        (let ((immutable (configuration-copy configuration :immutable-p t)))
          (world-server-tests/call-with-server
           immutable
           (lambda (server)
             (test-assert (= 75 (run-client configuration "--immutable"))
                          "A client can join a world that was started in immutable mode.")
             (let ((locator (world-server-locator server)))
               (remf locator :immutable-p)
               (image-daemon:handoff-ticket-write (world-startup/locator-pathname immutable) locator))
             (test-assert (handler-case (progn (run-client configuration "--immutable") nil)
                            (configuration-error () t))
                          "An explicit immutable request rejects a locator without a mode.")))))))
  nil)

(-> test-world-server-endpoint-recovery () null)
(defun test-world-server-endpoint-recovery ()
  "Test that a listener failure preserves the world address and accepted connections."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (let* ((locator    (world-startup-locator configuration))
            (connection (world-mux-connect locator)))
       (unwind-protect
            (let* ((status   (world-mux-call connection ':status))
                   (endpoint (world-server-runtime server))
                   (listener (world-endpoint-thread endpoint))
                   (accept   (symbol-function 'world-mux-accept)))
              (test-call-with-function-replacements
               (list (list 'world-mux-accept
                           (lambda (mux socket)
                             (if (eq (current-thread) listener)
                                 (progn
                                   (sb-bsd-sockets:socket-close socket)
                                   (error "Injected failure in the world listener."))
                                 (funcall accept mux socket)))))
               (lambda ()
                 (let ((socket (make-instance 'sb-bsd-sockets:inet-socket
                                             :type ':stream :protocol ':tcp)))
                   (unwind-protect
                        (sb-bsd-sockets:socket-connect
                         socket (sb-bsd-sockets:make-inet-address (getf locator :host))
                         (getf locator :port))
                     (sb-bsd-sockets:socket-close socket)))
                 (test-assert
                  (task-tests/wait-until
                   (lambda ()
                     (let ((replacement (world-endpoint-thread endpoint)))
                       (and replacement
                            (not (eq replacement listener))
                            (thread-alive-p replacement))))
                   10)
                  "A new listener is started after the injected failure.")))
              (test-assert (and (non-empty-string-p (getf status :server-id))
                                (equal (getf status :server-id) (getf locator :server-id))
                                (equal (world-startup-locator configuration) locator))
                           "The same world is published at the original address with the original credential.")
              (test-assert (equal (world-mux-call connection ':status) status)
                           "The original connection can still query the same world.")
              (let ((replacement (world-mux-connect locator)))
                (unwind-protect
                     (test-assert (equal (world-mux-call replacement ':status) status)
                                  "A new connection can query the same world at the original address.")
                  (world-mux-close replacement))))
         (world-mux-close connection)))))
  nil)

(-> test-world-server-cold-channels () null)
(defun test-world-server-cold-channels ()
  "Test a channel nobody uses unloads after the idle minutes, and stays while it is in use."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore configuration))
     (let* ((opened     (world-server-open server (list :directory (world-tests/workspace root "cold"))))
            (identifier (getf opened :channel-id))
            (host       (world-server/find-host server identifier))
            (minute     (* 60 internal-time-units-per-second)))
       (test-assert (task-tests/wait-until (lambda () (world-server/host-idle-p host)) 30)
                    "a served channel nobody watches is idle")
       (world-server/unload-cold-hosts server :now 0)
       (world-server/unload-cold-hosts server :now (* 29 minute))
       (test-assert (eq (world-server/find-host server identifier) host)
                    "a channel idle for less than the idle minutes stays loaded")
       (world-server/unload-cold-hosts server :now (* 31 minute))
       (test-assert (task-tests/wait-until
                     (lambda () (null (world-server/find-host server identifier))) 30)
                    "a channel idle past the idle minutes is unloaded"))))
  nil)

(-> test-world-server-channel-permission-modes () null)
(defun test-world-server-channel-permission-modes ()
  "Restore independent channel modes on cold open and after replacing the server."
  (with-test-configuration (configuration root)
    (let ((channels nil))
      (labels ((open-channel (server identifier &optional launch)
                 "Open IDENTIFIER using a caller default that cannot override a channel choice."
                 (world-server-open server (list :channel identifier :launch launch :permission-mode ':auto)))

               (application-for (server identifier)
                 "Find the owner of a channel after its open completed."
                 (world-host-application (world-server/find-host server identifier)))

               (check-modes (server)
                 "Open and verify every mode from a newly constructed application."
                 (dolist (entry channels)
                   (open-channel server (first entry))
                   (test-assert (eq (application-permission-mode (application-for server (first entry)))
                                    (rest entry))
                                "cold channel restores its own mode over the caller default"))))
        (world-server-tests/call-with-server
         configuration
         (lambda (server)
           (test-call-with-function-replacements
            (list (list 'application/command-sandbox-available-p (constantly t)))
            (lambda ()
              (dolist (entry '((:ask . :ask) (:auto . :auto) (:sandbox . :sandboxed) (:full . :full-access)))
                (let* ((workspace (world-tests/workspace root (string-downcase (symbol-name (first entry)))))
                       (response  (world-server-open server (list :directory workspace :new-p t)))
                       (id        (getf response :channel-id))
                       (owner     (application-for server id)))
                  (application-clients-call-as-work
                   owner (lambda ()
                           (conversation-append-user-message (application-conversation owner) "saved channel")
                           (application-permissions-command owner (first entry))))
                  (world-channel-register configuration id :workspace workspace)
                  (push (cons id (rest entry)) channels)))))
           (let ((minute (* 60 internal-time-units-per-second)))
             (world-server/unload-cold-hosts server :now 0)
             (world-server/unload-cold-hosts server :now (* 31 minute)))
           (test-assert (task-tests/wait-until (lambda () (null (world-server/hosts server))) 30)
                        "selected permissions alone do not keep hosts loaded")
           (check-modes server)
           (let* ((entry (first channels))
                  (id    (first entry)))
               (open-channel server id '(:permission-mode :ask))
             (setf (rest entry) ':ask)
             (test-assert (eq (application-permission-mode (application-for server id)) ':ask)
                          "an explicit open replaces the saved full mode"))))
        (world-server-tests/call-with-server configuration #'check-modes))))
  nil)

(-> test-world-server-child-maintenance () null)
(defun test-world-server-child-maintenance ()
  "Test maintenance releases visited idle children and refuses attached or running hosts."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (let* ((parent (world-tests/persisted-conversation configuration "bmaint11" 1000))
            (context
             (make-instance 'tool-context :configuration configuration :conversation
                            parent :worker nil :agent nil :registry
                             (make-instance 'tool-registry))))
       (world-tests/child-conversation configuration "bmaintkid" :root "bmaint11"
                                        :parent "bmaint11" :name "helper" :created-at
                                        1500)
       (flet ((visit ()
                "Open the child and wait until its host is idle."
                (world-server-open server (list :channel "bmaintkid" :switch-p t))
                (let ((host (world-server/find-host server "bmaintkid")))
                  (test-assert
                   (task-tests/wait-until (lambda () (world-server/host-idle-p host))
                                          30)
                   "the visited finished child has an idle host")
                  host)))
         (visit)
         (test-assert (conversation-lease-busy-p configuration "bmaintkid")
                      "visiting holds the child's conversation lease")
         (let ((called nil))
           (task-child/call-with-lease context "bmaintkid"
                                        (lambda ()
                                          (setf called t)
                                          (test-assert
                                           (null
                                            (world-server/find-host server "bmaintkid"))
                                           "maintenance waits until the idle host has ended")
                                          (test-assert
                                           (conversation-lease-busy-p configuration
                                                                      "bmaintkid")
                                           "maintenance holds the child's lease")))
           (test-assert called "compaction can operate on a visited child"))
         (let* ((host        (visit))
                (application (world-host-application host))
                (controller  (application-input-controller application)))
            (world-server-tests/call-with-mux
             server
             (lambda (connection)
               (world-mux-subscribe connection :channel-id "bmaintkid" :topics '(:state))
               (test-assert
                (handler-case (progn (channel-remove configuration '("bmaintkid")) nil)
                  (task-error (condition)
                    (search "terminal" (autolith-error-message condition))))
                "removing an attached child refuses with an attachment-specific reason")))
           (test-assert
            (task-tests/wait-until (lambda () (not (world-host-attached-p host))) 10)
            "the terminal that left no longer shows the child")
           (with-lock-held ((application-input-controller-lock controller))
             (setf (application-input-controller-active-p controller) t))
           (unwind-protect
               (test-assert
                (handler-case (progn (channel-remove configuration '("bmaintkid")) nil)
                              (task-error (condition)
                               (search "running" (autolith-error-message condition))))
                "removing a running child refuses without cancelling it")
             (with-lock-held ((application-input-controller-lock controller))
               (setf (application-input-controller-active-p controller) nil)))
           (test-assert (world-host-live-p host)
                        "refused maintenance keeps the host alive"))
         (test-assert (= 1 (channel-remove configuration '("bmaintkid")))
                      "an idle visited child can be removed immediately")
         (test-assert (null (world-channel-find (world-load configuration) "bmaintkid"))
                      "removal deletes the visited child's world channel")))))
  nil)

(-> test-world-server-hosted-child-update () null)
(defun test-world-server-hosted-child-update ()
  "Test that a hosted child applies valid settings after its current turn and before queued input."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (let* ((parent-id "bupdateparent")
            (child-id  "bupdatechild")
            (entered   (sb-thread:make-semaphore))
            (release   (sb-thread:make-semaphore))
            (finished  (sb-thread:make-semaphore))
            (seen      nil)
            (run       (symbol-function 'application/run-turn))
            (fatal     (symbol-function 'application-raise-fatal))
            (failure   nil))
       (world-tests/persisted-conversation configuration parent-id 1000)
       (world-tests/child-conversation configuration child-id :root parent-id :parent parent-id
                                        :name "helper" :created-at 1500)
       (world-server-open server (list :channel parent-id :switch-p t))
       (world-server-open server (list :channel child-id :switch-p t))
       (let* ((parent       (world-host-application (world-server/find-host server parent-id)))
              (host         (world-server/find-host server child-id))
              (child        (world-host-application host))
              (agent        (application-agent parent))
              (registry     (make-instance 'tool-registry))
              (runtime      (task-orchestrator-create))
              (context      (make-instance 'tool-context :configuration configuration
                                           :conversation                (application-conversation parent)
                                           :agent agent :registry registry :worker nil))
              (tool         (make-instance 'child-update-tool :orchestrator runtime
                                           :namespace "child" :name "update"))
              (sender       (participant-identifier (world-human-participant (world-load configuration))))
              (parent-model (task-child/model-selection (application-configuration parent))))
          (application-set-channel-permission-mode parent ':auto :publish-p nil)
         (unwind-protect
              (test-call-with-function-replacements
                (list (list 'application-raise-fatal
                            (lambda (application condition backtrace)
                              (when (eq application child)
                                (setf failure condition)
                                (sb-thread:signal-semaphore entered))
                              (funcall fatal application condition backtrace)))
                      (list 'application/run-turn
                            (lambda (application input &rest arguments)
                              (if (equal child-id (application-world/served-channel application))
                                  (let ((text (user-message-input-text input)))
                                     (push (list text (application-permission-mode application)
                                                 (task-child/model-selection (application-configuration application))) seen)
                                    (cond
                                      ((string= text "hold")
                                       (sb-thread:signal-semaphore entered)
                                       (sb-thread:wait-on-semaphore release))
                                      (t
                                       (sb-thread:signal-semaphore finished)))
                                    ':continue)
                                  (apply run application input arguments)))))
               (lambda ()
                 (flet ((submit (&rest options)
                          "Invoke child.update from the parent agent."
                          (tool-execute tool context (apply #'json-object "child" "helper" options)))

                        (send (text)
                          "Send one input through normal world delivery."
                          (world-message-send configuration :sender sender :channel child-id :text text)))
                   (test-assert (task-tests/wait-until (lambda () (world-server/host-idle-p host)) 10)
                                "The child is idle before the synchronous update.")
                   (let ((result (submit "permissions" "ask")))
                     (test-assert (and (tool-result-success-p result)
                                       (eq (application-permission-mode child) ':ask))
                                  "The idle call completes with the setting installed."))
                   (send "hold")
                   (unless (and (sb-thread:wait-on-semaphore entered :timeout 10) (null failure))
                     (error 'task-error
                                        :message (format nil "Fixture turn did not start: ~A" failure)))
                   (send "next")
                   (dolist (options '(("permissions" "full-access") ("model" "unknown-fixture-model")
                                      ("effort" "unknown-fixture-effort") ("compact" t)))
                     (test-assert (handler-case (progn (apply #'submit options) nil) (task-error () t))
                                  "The running child rejects invalid options and compaction."))
                   (test-assert (null (task-orchestrator-list-jobs runtime)) "Rejected requests start no job.")
                   (let* ((model  (if (equal (config :model (application-configuration child)) "gpt-5.6-terra")
                                      "gpt-5.6-sol"
                                      "gpt-5.6-terra"))
                          (before (rest (first seen)))
                          (result (submit "model" model "permissions" "auto" "effort" "high"))
                          (jobs   (task-orchestrator-list-jobs runtime))
                          (job    (first jobs)))
                     (test-assert (and (tool-result-success-p result) (= (length jobs) 1) job
                                       (search "pending" (tool-result-content result)))
                                  "The result reports one inspectable pending update.")
                     (test-assert (and (equal before (list (application-permission-mode child)
                                                           (task-child/model-selection (application-configuration child))))
                                       (null (sb-thread:try-semaphore finished)))
                                  "The invalid and pending updates do not change or interrupt the held turn.")
                    (sb-thread:signal-semaphore release)
                    (test-assert (sb-thread:wait-on-semaphore finished :timeout 10) "The queued turn runs.")
                    (destructuring-bind (text mode selection) (first seen)
                      (test-assert (and (equal text "next") (eq mode ':auto)
                                        (equal (getf selection :model) model)
                                        (equal (getf selection :reasoning-effort) "high"))
                                   "The next turn sees the new model, effort and permissions."))
                    (test-assert (and (nth-value 1 (session-job-await job 10))
                                      (tool-result-success-p (tool-execution-job-result->tool-result job)))
                                 "The parent job reports completion.")
                    (test-assert (equal (task-child/model-selection (application-configuration parent)) parent-model)
                                 "The parent model selection is unchanged.")
                    (let ((saved (conversation-load-by-id configuration child-id)))
                      (test-assert (and (equal model (conversation-model saved))
                                        (equal "high" (conversation-reasoning-effort saved)))
                                   "The child model and effort are durable.")))
                   (let* ((baseline (rest (first seen)))
                          (model    (if (equal (getf (second baseline) :model) "gpt-5.6-terra")
                                        "gpt-5.6-sol"
                                        "gpt-5.6-terra")))
                     (flet ((hold-turn ()
                             "Hold another real turn before admitting one update."
                             (send "hold")
                             (unless (and (sb-thread:wait-on-semaphore entered :timeout 10) (null failure))
                               (error 'task-error :message "Fixture turn did not start.")))

                            (update-job (permissions)
                              "Return the parent job for an update that requests all settings."
                              (let ((previous (task-orchestrator-list-jobs runtime)))
                                (submit "model" model "effort" "low" "permissions" permissions)
                                (first (set-difference (task-orchestrator-list-jobs runtime) previous))))

                            (result-state (job)
                              "Wait for JOB and return its terminal state."
                              (multiple-value-bind (snapshot terminal-p) (session-job-await job 10)
                                (and terminal-p (getf snapshot :state))))

                            (set-parent (identifier)
                              "Record the fixture's current channel membership."
                              (world/transact
                               configuration
                               (lambda (world)
                                 (list (world/channel-record
                                        (world/copy-channel (world-channel-find world child-id) :parent identifier)))))))
                      (hold-turn)
                      (let ((job (update-job "auto")))
                       (application-set-channel-permission-mode parent ':ask :publish-p nil)
                       (sb-thread:signal-semaphore release)
                       (test-assert (eq (result-state job) ':failed) "A parent downgrade fails the admitted update.")
                       (test-assert (equal baseline (list (application-permission-mode child)
                                                          (task-child/model-selection (application-configuration child))))
                                    "An authority failure changes no live option."))
                      (hold-turn)
                      (let ((job (update-job "ask")))
                       (set-parent nil)
                       (sb-thread:signal-semaphore release)
                       (test-assert (eq (result-state job) ':failed) "Lost direct membership fails the admitted update.")
                       (set-parent parent-id))
                      (hold-turn)
                      (let ((job (update-job "ask")))
                       (test-assert (session-job-cancel job ':user) "The parent can cancel the pending update.")
                       (test-assert (eq (result-state job) ':aborted) "The parent job reports cancellation.")
                       (send "next")
                       (sb-thread:signal-semaphore release)
                       (test-assert (and (sb-thread:wait-on-semaphore finished :timeout 10)
                                         (equal (first seen) (cons "next" baseline)))
                                    "The next turn sees no settings from the failed or cancelled updates."))
                      (hold-turn)
                      (let ((job (update-job "ask")))
                       (world-server/close-host host)
                       (sb-thread:signal-semaphore release)
                       (test-assert (eq (result-state job) ':failed) "Host close resolves the queued update as cancelled.")
                       (let ((saved (conversation-load-by-id configuration child-id)))
                         (test-assert (and (equal (getf (second baseline) :model) (conversation-model saved))
                                           (equal "high" (conversation-reasoning-effort saved))
                                           (eq (permissions-channel-mode configuration (conversation-pathname saved)
                                                                         (conversation-created-at saved)) ':auto))
                                      "Failed, cancelled and closed jobs change no saved option."))))))))
           (sb-thread:signal-semaphore release)
           (task-orchestrator-close runtime))))))
  nil)

(-> world-server-tests/child-update-idle-stop (boolean) null)
(defun world-server-tests/child-update-idle-stop (stop-world-p)
  "Check the fate of a dequeued update when its host closes or its world stops."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (let* ((parent-id "bidlecloseparent")
            (child-id  "bidleclosechild")
            (parent    (world-tests/persisted-conversation configuration parent-id 1000))
            (taken     (sb-thread:make-semaphore))
            (release   (sb-thread:make-semaphore))
            (run       (symbol-function 'application-input-controller/run-work)))
       (world-tests/child-conversation configuration child-id :root parent-id :parent parent-id
                                        :name "helper" :created-at 1500)
       (world-server-open server (list :channel child-id :switch-p t))
       (let* ((host    (world-server/find-host server child-id))
              (child   (world-host-application host))
              (before  (application-permission-mode child))
              (context (make-instance 'tool-context :configuration configuration :conversation parent
                                      :agent nil :registry (make-instance 'tool-registry) :worker nil))
              (runtime (task-orchestrator-create)))
         (unwind-protect
              (test-call-with-function-replacements
               (list (list 'application-input-controller/run-work
                           (lambda (controller work)
                             (when (and (eq controller (application-input-controller child))
                                        (eq (first work) ':boundary-work))
                               (sb-thread:signal-semaphore taken)
                               (sb-thread:wait-on-semaphore release))
                             (funcall run controller work))))
               (lambda ()
                 (let ((caller (make-thread
                                (lambda ()
                                  (handler-case
                                      (tool-execute
                                       (make-instance 'child-update-tool :orchestrator runtime
                                                       :namespace "child" :name "update")
                                       context (json-object "child" "helper" "permissions" "ask"))
                                    (task-error (condition) (tool-error-code condition))))
                                :name "Idle child.update caller")))
                   (unwind-protect
                        (progn
                          (test-assert (sb-thread:wait-on-semaphore taken :timeout 10)
                                       "The idle caller admits work and the host reaches application.")
                          (if stop-world-p
                              (world-server-stop server)
                              (world-server/close-host host)))
                      (sb-thread:signal-semaphore release))
                   (let ((result (sb-thread:join-thread caller :default ':unfinished :timeout 10)))
                     (test-assert (or (eq result ':cancelled) (and stop-world-p (eq result ':unavailable)))
                                  "The idle caller receives cancellation or loses the stopping listener."))
                   (when stop-world-p
                     (test-assert (task-tests/wait-until
                                   (lambda () (and (not (world-server-runtime server))
                                                   (not (world-server-child-update-digest server))))
                                   10)
                                  "World drain retires the listener and clears its capability digest.")
                     (test-assert (task-tests/wait-until
                                   (lambda () (not (conversation-lease-busy-p configuration child-id))) 10)
                                  "World drain releases the stopped child's lease."))
                   (test-assert (eq before (application-permission-mode child))
                                "Work taken before shutdown does not change settings."))))
           (task-orchestrator-close runtime))))))
  nil)

(-> test-world-server-child-update-idle-close () null)
(defun test-world-server-child-update-idle-close ()
  "Test that closing a host resolves an idle caller before any setting is applied."
  (world-server-tests/child-update-idle-stop nil))

(-> test-world-server-child-update-world-stop () null)
(defun test-world-server-child-update-world-stop ()
  "Test that whole-world drain fences a dequeued update and retires its credential."
  (world-server-tests/child-update-idle-stop t))

(-> test-child-update-lease-authority () null)
(defun test-child-update-lease-authority ()
  "Test that settings and compaction check authority after acquiring the child's lease."
  (with-test-configuration (configuration)
    (let* ((parent-id "bleaseparent")
           (child-id  "bleasechild")
           (parent    (world-tests/persisted-conversation configuration parent-id 1000))
           (runtime   (task-orchestrator-create))
           (context   (make-instance 'tool-context :configuration configuration :conversation parent
                                     :agent nil :registry (make-instance 'tool-registry) :worker nil))
           (tool      (make-instance 'child-update-tool :orchestrator runtime :namespace "child" :name "update"))
           (acquire   (symbol-function 'conversation-lease-acquire)))
      (world-tests/child-conversation configuration child-id :root parent-id :parent parent-id
                                       :name "helper" :created-at 1500)
      (unwind-protect
           (dolist (compact-p '(t nil))
             (permissions-save-channel-mode configuration (conversation-pathname parent)
                                            (conversation-created-at parent) :mode ':auto)
             (let* ((child     (conversation-load-by-id configuration child-id))
                    (path      (conversation-pathname child))
                    (before    (test-conversation-records path))
                    (arguments (json-object "child" "helper" "model" "gpt-5.6-sol" "effort" "high" "permissions" "auto")))
               (when compact-p
                 (setf (gethash "compact" arguments) t))
               (test-call-with-function-replacements
                (list (list 'conversation-lease-acquire
                            (lambda (configuration identifier &rest arguments)
                              (let ((lease (apply acquire configuration identifier arguments)))
                                (when (equal identifier child-id)
                                  (if compact-p
                                      (permissions-save-channel-mode configuration (conversation-pathname parent)
                                                                     (conversation-created-at parent) :mode ':ask)
                                      (world/transact
                                       configuration
                                       (lambda (world)
                                         (list (world/channel-record
                                                (world/copy-channel (world-channel-find world child-id) :parent nil)))))))
                                lease))))
                (lambda ()
                  (test-assert (eq ':authority
                                   (handler-case (tool-execute tool context arguments)
                                     (task-error (condition) (tool-error-code condition))))
                               "A change during lease acquisition rejects the whole update.")))
               (test-assert (and (equal before (test-conversation-records path))
                                 (null (permissions-channel-mode configuration path (conversation-created-at child))))
                            "The rejected update writes no child history, model, effort or permissions.")))
        (task-orchestrator-close runtime))))
  nil)

(-> test-world-server-child-update-remote () null)
(defun test-world-server-child-update-remote ()
  "Test that only the private locator capability authorizes updates from a separate process."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (let* ((parent-id "bremoteparent")
            (child-id  "bremotechild")
            (parent    (world-tests/persisted-conversation configuration parent-id 1000))
            (path      (conversation-pathname parent))
            (worker    nil))
       (world-tests/child-conversation configuration child-id :root parent-id :parent parent-id
                                        :name "helper" :created-at 1500)
       (permissions-save-channel-mode configuration (conversation-pathname parent)
                                      (conversation-created-at parent) :mode ':auto)
       (world-server-open server (list :channel child-id :switch-p t))
       (test-assert (null (world-server/find-host server parent-id))
                    "The parent is unhosted, so the server reads its saved authority.")
       (conversation-append-provider-item
        parent (json-object "type" "function_call" "status" "completed" "arguments" "{}"
                            "call_id" "pending-parent-tool" "name" "job" "namespace" "child"))
       (let ((path (world-startup/locator-pathname configuration)))
         (test-assert (and (= #o600 (logand #o777 (platform-file-permissions *platform* path)))
                           (= #o700 (logand #o777 (platform-file-permissions
                                                    *platform* (uiop:pathname-directory-pathname path)))))
                      "Only the owner can access the locator and its containing directory."))
       (let ((child (world-host-application (world-server/find-host server child-id))))
         (let ((before         (application-permission-mode child))
               (parent-records (test-conversation-records path)))
            (unwind-protect
                 (let ((form (format nil
                                     "(let* ((configuration ~A)
                                             (locator (world-startup-locator configuration))
                                             (fields '(:action :submit-idle :channel-id ~S :parent-channel-id ~S
                                                       :participant-id ~S :permissions \"ask\")))
                                        (assert (null (world-server-local configuration)))
                                        (assert (equal (asdf:system-source-file :autolith-protocol) #P~S))
                                        (assert (null (getf locator :child-update-credential)))
                                        ~A)"
                                     (test-conversation/child-configuration-form configuration)
                                     child-id parent-id child-id
                                     (namestring (asdf:system-source-file :autolith-protocol)) "~A")))
                   (multiple-value-bind (values process)
                       (test-conversation/worker-eval
                        configuration
                        (format nil form
                                 "(let ((client (world-mux-connect locator))
                                        (bearer (getf (world-startup-locator configuration :child-update-p t)
                                                      :child-update-credential)))
                                    (unwind-protect
                                         (and (non-empty-string-p bearer)
                                              (not (search bearer (prin1-to-string (world-mux-connection-hello client))))
                                              (handler-case
                                                  (world-mux-call client :child-update
                                                                  :fields (list* :credential \"wrong\" fields))
                                                (world-mux-request-error (condition)
                                                  (and (eq :unauthorized (world-mux-request-error-code condition))
                                                       (not (search bearer (princ-to-string condition)))
                                                       (not (search \"wrong\" (princ-to-string condition)))))))
                                      (world-mux-close client)))"))
                     (setf worker process)
                     (test-assert (and (equal values '("T"))
                                       (eq before (application-permission-mode child))
                                       (null (job-pool-list-jobs (world-server-child-update-pool server))))
                                  "The rejected remote submission admits no work and changes no child option."))
                   (let ((response
                           (lisp-worker-request
                            worker ':eval
                            (list :forms
                                  (list (format nil form
                                                "(multiple-value-bind (reply identity)
                                                     (world-child-update-call configuration fields)
                                                   (assert (eq :idle (getf reply :admission)))
                                                   (eq :completed (getf (world-child-update-await configuration identity
                                                                                                 (getf reply :work-id)) :status)))"))))))
                     (test-assert (and (eq (getf (rest response) :status) ':ok)
                                       (equal (getf (rest response) :values) '("T"))
                                       (not (eq before ':ask))
                                       (eq (application-permission-mode child) ':ask))
                                  "The authenticated remote submission applies to the live child."))
                   (test-assert (equal parent-records (test-conversation-records path))
                                "Reading unhosted parent authority does not repair its pending tool call."))
              (when worker (lisp-worker-stop worker))))))))
  nil)

(-> test-world-server-child-message-activity () null)
(defun test-world-server-child-message-activity ()
  "Show a reactivated child to its parent during messages from any sender."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests/persisted-conversation configuration "bactivityparent" 1000)
     (world-tests/persisted-conversation configuration "bactivitypeer" 2000)
     (world-tests/child-conversation configuration "bactivitykid" :root
                                      "bactivityparent" :parent "bactivityparent" :name
                                      "helper" :created-at 1500)
     (world-server-open server (list :channel "bactivityparent" :switch-p t))
     (let* ((parent
              (world-host-application (world-server/find-host server "bactivityparent")))
            (human   (world-human-participant (world-load configuration)))
            (entered (sb-thread:make-semaphore))
            (release (sb-thread:make-semaphore))
            (run     (symbol-function 'application/run-turn)))
       (flet ((activities ()
                "Read the parent's projected child activities."
                (with-lock-held ((application-task-presentation-lock parent))
                  (application-world-child-activities parent))))
         (test-call-with-function-replacements
          (list
           (list 'application/run-turn
                 (lambda (application text &rest arguments)
                   (if (equal "bactivitykid"
                              (application-world/served-channel application))
                       (progn
                        (application-world-note-child-progress application
                                                               ':provider-request-started
                                                               (list :request-number 1))
                        (application-world-note-child-progress application
                                                               ':tool-call-started
                                                               (list :tool
                                                                     "example.first"))
                        (application-world-note-child-progress application
                                                               ':tool-call-completed
                                                               (list :tool
                                                                     "example.first"))
                        (application-world-note-child-progress application
                                                               ':tool-call-started
                                                               (list :tool
                                                                     "example.current"))
                        (sb-thread:signal-semaphore entered)
                        (sb-thread:wait-on-semaphore release :timeout 20)
                        ':continue)
                       (apply run application text arguments)))))
          (lambda ()
            (dolist
                (sender
                 (list (participant-identifier human) "bactivityparent" "bactivitypeer"))
              (test-assert (null (activities)) "An idle child has no activity row.")
              (unwind-protect
                  (progn
                   (world-message-send configuration :sender sender :channel
                                       "bactivitykid" :text "check child activity")
                   (test-assert (sb-thread:wait-on-semaphore entered :timeout 20)
                                "The existing child starts the delivered turn.")
                   (test-assert
                    (task-tests/wait-until
                     (lambda ()
                       (let ((rows (activities)))
                         (let ((row (first rows)))
                           (and (= (length rows) 1) (equal (getf row :agent) "helper")
                                (eq (getf row :state) ':running)
                                (eql (getf row :request-count) 1)
                                (equal (getf row :recent-tools) '("example.first"))
                                (equal (getf row :current-tool) "example.current")
                                (typep (getf row :current-tool-duration-ms) '(integer 0))
                                (<= (getf row :current-tool-duration-ms)
                                    (getf row :duration-ms))))))
                     10)
                    "The parent receives one running child row without a spawn job."))
                (sb-thread:signal-semaphore release))
              (test-assert (task-tests/wait-until (lambda () (null (activities))) 10)
                           "The row clears when the child finishes its turn."))))))))
  nil)

(-> test-world-server-idle-wakeup () null)
(defun test-world-server-idle-wakeup ()
  "Wake a subscriber only after detached execution and its completion turn finish."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests/persisted-conversation configuration "bwatched" 1000)
     (world-tests/persisted-conversation configuration "bwatcher" 2000)
     (world-participant-subscribe configuration "bwatcher" "bwatched")
     (world-server-open server (list :channel "bwatched"))
     (let* ((application     (world-host-application (world-server/find-host server "bwatched")))
            (endpoint        (application-channel-endpoint application))
            (controller      (application-input-controller application))
            (agent           (application-agent application))
            (release-job     (sb-thread:make-semaphore))
            (publishing      (sb-thread:make-semaphore))
            (release-publish (sb-thread:make-semaphore))
            (snapshot        (symbol-function 'task-completion/snapshot))
            (resumed         (sb-thread:make-semaphore))
            (release-turn    (sb-thread:make-semaphore))
            (human           (world-human-participant (world-load configuration)))
            (run             (symbol-function 'application/run-turn)))
       (flet ((status ()
                "Read the same activity snapshot as the sidebar."
                (world-terminal-status-snapshot endpoint))
              (deliveries ()
                "Read the subscriber's durable inbox without opening its channel."
                (world-inbox-deliveries configuration "bwatcher")))
         (test-assert (and (getf (status) :idle-p) (null (deliveries)))
                      "starting an idle channel does not wake its subscriber")
         (test-call-with-function-replacements
          (list (list 'task-completion/snapshot
                      (lambda (job state &rest arguments)
                        (when (equal (session-job-completion-owner-conversation job) "bwatched")
                          (sb-thread:signal-semaphore publishing)
                          (sb-thread:wait-on-semaphore release-publish :timeout 20))
                        (apply snapshot job state arguments)))
                (list 'application/run-turn
                      (lambda (owner text &rest arguments)
                        (cond
                          ((not (eq owner application))
                           (apply run owner text arguments))
                          ((getf arguments :continuation-p)
                           (sb-thread:signal-semaphore resumed)
                           (sb-thread:wait-on-semaphore release-turn :timeout 20)
                           (values nil ':continue))
                          (t
                           (let ((job (task-orchestrator-start-execution-job
                                       (application/task-orchestrator owner) agent :tool-name "shell.run"
                                       :summary "idle wakeup test" :detached-p t
                                       :operation-function
                                       (lambda ()
                                         (sb-thread:wait-on-semaphore release-job :timeout 20)
                                         (make-instance 'tool-result :content "done")))))
                             (task-completion-watch job agent))
                           (values nil ':continue))))))
          (lambda ()
            (unwind-protect
                 (progn
                   (world-message-send configuration :sender (participant-identifier human)
                                       :channel "bwatched" :text "Start a detached job.")
                   (test-assert
                    (task-tests/wait-until
                     (lambda ()
                       (let ((activity (status)))
                         (and (getf activity :waiting-for-input-p)
                              (getf activity :waiting-for-jobs-p)
                              (world-terminal-working-state-p (getf activity :state))
                              (application-job-completions-awaited-p application))))
                     10)
                    "a detached job with continuation authority keeps the sidebar working")
                   (test-assert (null (deliveries)) "waiting for the job is not an idle transition")
                   (sb-thread:signal-semaphore release-job)
                   (test-assert (sb-thread:wait-on-semaphore publishing :timeout 15)
                                "the detached job settles before its completion is queued")
                   (multiple-value-bind (activity turn-state turn-token)
                       (with-lock-held ((application-input-controller-lock controller))
                         (multiple-value-bind (state token)
                             (application-input-controller-turn-observation controller)
                           (values (world-terminal/activity-locked application controller) state token)))
                     (test-assert (and (zerop (getf activity :job-live-count))
                                       (getf activity :waiting-for-jobs-p)
                                       (eq (getf activity :state) ':working)
                                       (not (getf activity :idle-p))
                                       (null (deliveries)))
                                  "No idle gap before completion delivery.")
                     (test-assert (and (not (getf activity :active-turn-p))
                                       (eq turn-state ':idle)
                                       (null turn-token))
                                  "No interruptible turn before completion delivery."))
                   (sb-thread:signal-semaphore release-publish)
                   (test-assert (sb-thread:wait-on-semaphore resumed :timeout 15)
                                "settling the job wakes the watched channel")
                   (test-assert (null (deliveries)) "the completion turn still has work to do")
                   (sb-thread:signal-semaphore release-turn)
                   (test-assert (task-tests/wait-until (lambda () (and (getf (status) :idle-p) (deliveries))) 10)
                                "the subscriber is woken once the channel is genuinely idle")
                   (dotimes (index 3)
                     (application/wake-input-controller application)
                     (test-assert (and (getf (status) :idle-p) (= (length (deliveries)) 1))
                                  "rechecking an idle channel does not send another wakeup")))
              (sb-thread:signal-semaphore release-job)
              (sb-thread:signal-semaphore release-publish)
              (sb-thread:signal-semaphore release-turn))))))))
  nil)

(-> test-world-server-wake-channel () null)
(defun test-world-server-wake-channel ()
  "Test a message serves the unserved channel its agent resides in, and nothing else."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests/persisted-conversation configuration "bwake11" 1000)
     (world-server/reconcile configuration)
     (let ((started nil))
       (test-call-with-function-replacements
        (list (list 'world-server/start-host
                    (lambda (candidate &key conversation-id directory arguments)
                      (declare (ignore candidate directory))
                      (push (list conversation-id (getf arguments :switch-p))
                            started)
                      nil)))
        (lambda ()
          (flet ((wake (identifier)
                   "Wake IDENTIFIER and wait until the server's main thread has acted on it.

The main thread runs its jobs in order, so a job queued after the wake has
run once the wake has."
                   (let ((done-p nil))
                     (setf started nil)
                     (world-server-wake-channel server identifier)
                     (world-server/enqueue server (lambda () (setf done-p t)))
                     (task-tests/wait-until (lambda () done-p) 10))))
            (wake "bwake11")
            (test-assert (equal started '(("bwake11" t)))
                         "a message to an agent's unserved channel serves it without a boot screen")
            (wake (world-tests/inbox configuration))
            (test-assert (null started) "a message for the person in the inbox serves nothing")
            (wake "bnone11")
            (test-assert (null started) "an unknown channel serves nothing")
            (let ((lease (conversation-lease-acquire configuration "bwake11")))
              (unwind-protect
                   (progn
                     (wake "bwake11")
                     (test-assert (null started)
                                  "a channel whose conversation another holder leases, as a running child does, is left to that holder"))
                (conversation-lease-release lease)))))))))
  nil)

(-> test-world-server-stop-reason () null)
(defun test-world-server-stop-reason ()
  "Report shutdown to an attached terminal when a channel invokes (stop-server)."
  (world-server-tests/call
   (lambda (server configuration root)
     (let* ((opened      (world-server-open server (list :directory (world-tests/workspace root "stop"))))
            (identifier  (getf opened :channel-id))
            (application (world-host-application (world-server/find-host server identifier))))
       (world-server-tests/call-with-terminal-client
        configuration identifier
        (lambda (type-event await view)
          (declare (ignore type-event view))
          (test-assert (application-operation-find application 'stop-server)
                       "the server stop command is a callable operation")
          (test-assert (find "(stop-server)" (application-operation-completion-entries application)
                             :key (lambda (entry) (getf entry :name)) :test #'string=)
                       "the stop operation participates in command completion")
          (application-operation-call application 'stop-server)
          (multiple-value-bind (exit ended-p) (funcall await)
            (test-assert (and ended-p (eql (getf exit :status) 0)
                              (equal (getf exit :message) "World server stopped."))
                         "the terminal receives the world shutdown reason")))))))
  nil)

(-> world-server-tests/call-with-terminal-client
    (configuration string function &key (:read-only-p boolean) (:client-version (option string))
                                       (:update-notice (option string)))
    null)
(defun world-server-tests/call-with-terminal-client
    (configuration identifier function &key read-only-p client-version update-notice)
  "Run a terminal client's view of channel IDENTIFIER on a thread while FUNCTION drives it.

FUNCTION is called once the channel accepted the view, with a function that
types one terminal event at the client, a function that waits for the view
to end, and the view. The waiting function returns why the view ended, which
is NIL after a detach, and as a second value whether it ended in time. The
keys come from a test terminal. Everything else is the real view: it
attaches as a client that presents, applies what the channel publishes, and
acts on the keys. With READ-ONLY-P the view only watches. CLIENT-VERSION is
the version the client says it is, when it says one."
  (let* ((terminal   (make-instance 'queued-recording-terminal :rows 31 :columns 91))
         (screen     (world-terminal-screen-create :terminal terminal))
         (connection (world-startup-connect configuration
                                            :capabilities '(:approvals :debugger :evaluation)))
         (view       (channel-view-create connection identifier screen :read-only-p read-only-p))
         (attached   (sb-thread:make-semaphore))
         (exit       nil)
         (failure    nil)
         (ended-p    nil)
         (thread     nil))
    (test-call-with-function-replacements
     (list (list 'terminal/terminal-mode-or-nil
                 (lambda (candidate)
                   (declare (ignore candidate))
                   t))
           (list 'platform-watch-terminal-resize
                 (lambda (&rest arguments)
                   (declare (ignore arguments))
                   nil)))
     (lambda ()
       (setf thread
             (make-thread
              (lambda ()
                 (let ((*configuration* configuration))
                   (unwind-protect
                        (handler-case
                          (setf exit
                                (channel-view-run view
                                                  :client-version    client-version
                                                  :update-notice     update-notice
                                                  :attached-function (lambda ()
                                                                       (sb-thread:signal-semaphore attached))))
                         (error (condition)
                           (setf failure condition)))
                     (setf ended-p t)
                     (sb-thread:signal-semaphore attached))))
              :name "Autolith test terminal client"))
       (unwind-protect
            (progn
               (let ((signalled-p (sb-thread:wait-on-semaphore attached :timeout 20)))
                 (when failure (error failure))
                 (unless (and signalled-p (not ended-p))
                   (error "The terminal client did not attach to its channel.")))
               (funcall function
                        (lambda (event)
                          (queued-recording-terminal-enqueue terminal event))
                        (lambda ()
                          (sb-thread:join-thread thread :default nil :timeout 10)
                          (when failure (error failure))
                          (values exit ended-p))
                        view))
         ;; A view that still runs ends at the detach key.
         (queued-recording-terminal-enqueue terminal ':detach)
         (sb-thread:join-thread thread :default nil :timeout 10)
        (world-mux-close connection)
        (world-terminal-client-screen-release screen)))))
  nil)

(-> test-world-server-client-exit () null)
(defun test-world-server-client-exit ()
  "Leave a channel through (exit), Ctrl-C or Ctrl-Z while its work completes."
  (world-server-tests/call
   (lambda (server configuration root)
     (let* ((opened      (world-server-open server (list :directory (world-tests/workspace root "detach"))))
            (identifier  (getf opened :channel-id))
            (host        (world-server/find-host server identifier))
            (application (world-host-application host))
            (controller  (application-input-controller application)))
       (dolist (events (list '((:insert "(exit)") :submit)
                             (list (terminal/decode-editing-event (make-string-input-stream (string (code-char 3)))))
                            (list (terminal/decode-editing-event (make-string-input-stream (string (code-char 26)))))
                            (list (terminal/decode-editing-event (make-string-input-stream (format nil "~C[122;5u" #\Escape))))))
         (let ((gate      (sb-thread:make-semaphore :count 0))
               (started   (sb-thread:make-semaphore :count 0))
               (completed (sb-thread:make-semaphore :count 0))
               (runner    nil)
               (run-input (symbol-function 'application-run-lisp-input))
               (source    "(world-server-detach-test-work)"))
           (unwind-protect
                (test-call-with-function-replacements
                 (list
                  (list 'application-run-lisp-input
                        (lambda (candidate input &rest arguments)
                          (if (and (eq candidate application) (string= input source))
                              (progn
                                (setf runner sb-thread:*current-thread*)
                                (sb-thread:signal-semaphore started)
                                (sb-thread:wait-on-semaphore gate)
                                (conversation-append-user-message
                                 (application-conversation application) "completed after detach")
                                (sb-thread:signal-semaphore completed)
                                :continue)
                              (apply run-input candidate input arguments)))))
                 (lambda ()
                   (world-server-tests/call-with-terminal-client
                    configuration identifier
                    (lambda (type await-exit view)
                       (let ((terminal (world-terminal-screen-terminal (channel-view-screen view))))
                         (test-assert
                          (task-tests/wait-until
                           (lambda ()
                             (let ((output (recording-terminal-output terminal)))
                               (and (search "99.0.0" output) (search "autolith update" output))))
                           5)
                          "the transcript shows the cached release and update command if boot is skipped"))
                      (test-assert (world-host-attached-p host)
                                   "the terminal client shows the channel")
                      ;; Compile cold native highlighting before timing the detach event.
                      (test-input-controller-submit controller "(values)" :steer-p nil)
                      (test-assert (task-tests/wait-until
                                    (lambda () (not (application-input-controller-busy-p controller))) 60)
                                   "the host completes its initial Lisp presentation before timed input")
                      (test-input-controller-submit controller source :steer-p nil)
                      (test-assert (sb-thread:wait-on-semaphore started :timeout 5)
                                   "the host runner starts the queued work")
                      (dolist (event events) (funcall type event))
                      (multiple-value-bind (exit ended-p) (funcall await-exit)
                        (test-assert (and ended-p (null exit))
                                     (format nil "Exit returns the terminal client to the shell (exit ~S, ended-p ~S)."
                                             exit ended-p)))
                      (test-assert (task-tests/wait-until
                                    (lambda () (not (world-host-attached-p host))) 5)
                                   "Exit releases its client.")
                      (test-assert (and runner (thread-alive-p runner)
                                        (application-input-controller-busy-p controller)
                                        (not (world-server-stopping-p server))
                                        (eq host (world-server/find-host server identifier)))
                                   "detachment does not cancel ongoing work or close its channel")
                      (sb-thread:signal-semaphore gate)
                      (test-assert (sb-thread:wait-on-semaphore completed :timeout 5)
                                   "the same work completes after its client detached")
                      (test-assert (task-tests/wait-until
                                    (lambda () (not (application-input-controller-busy-p controller))) 5)
                                   "the host runner returns to idle after completing its work"))
                    :update-notice (update-availability-notice
                                    (make-instance 'update-availability :tag "v99.0.0" :method ':release)))))
             (sb-thread:signal-semaphore gate)))))))
  nil)

(-> test-world-server-startup-context () null)
(defun test-world-server-startup-context ()
  "Test that startup context queries use server metadata without changing the model or opening a channel."
  (unwind-protect
       (progn
         (loop for (name window) in '(("welcome-context-a" 500000) ("welcome-context-b" 1200000))
               do (register-provider
                   name
                   :models  (list (list :name "welcome-model" :context-window window))
                   :factory (lambda (configuration &key reasoning-summaries-p)
                              (declare (ignore configuration reasoning-summaries-p))
                              (error "A context query must not construct a model provider."))))
         (world-server-tests/call
          (lambda (server configuration root)
            (declare (ignore root))
            (world-server-tests/call-with-mux
             server
             (lambda (connection)
               (let ((original-model (config :model (world-server-configuration server))))
                 (loop for (provider window) in '(("welcome-context-a" 500000) ("welcome-context-b" 1200000))
                       for selected = (configuration-copy
                                       configuration :model "welcome-model" :model-provider provider)
                       for usage = (main/welcome-context-usage connection selected)
                       do (test-assert (and (= 0 (getf usage :used)) (= window (getf usage :window))
                                            (= (configuration-compaction-token-limit selected)
                                               (getf usage :compaction-limit)))
                                       "The server returns limits for the requested provider of a shared model name."))
                 (dolist (fields '((:provider "welcome-context-a") (:model 5)
                                   (:model "welcome-model" :provider 7)
                                   (:model "welcome-model" :provider "missing-welcome-provider")))
                   (test-assert
                    (handler-case
                        (progn (world-mux-call connection ':status :fields fields) nil)
                      (world-mux-request-error (condition)
                        (eq (world-mux-request-error-code condition) ':invalid-arguments)))
                    "The server rejects an invalid or unavailable selection."))
                 (test-assert
                  (null (main/welcome-context-usage
                         connection
                         (configuration-copy
                          configuration
                          :model                 "welcome-model"
                          :model-provider        "missing-welcome-provider"
                          :provider-validation-p nil)))
                  "Unavailable model metadata is omitted from the welcome context.")
                 (test-assert
                  (null (main/welcome-context-usage
                         nil (configuration-copy configuration :model "" :model-provider ""
                                                 :provider-validation-p nil)))
                  "An empty selection does not require a connection.")
                 (test-assert (and (equal original-model (config :model (world-server-configuration server)))
                                   (null (world-server/hosts server)))
                              "A startup query does not change the server model or open a channel.")))))))
    (unregister-provider "welcome-context-a")
    (unregister-provider "welcome-context-b"))
  nil)

(-> test-world-server-status-line () null)
(defun test-world-server-status-line ()
  "Test that status renders hosted channels and start renders the server identity."
  (world-server-tests/call
   (lambda (server configuration root)
     (let* ((identifier (getf (world-server-open server (list :directory (namestring root))) :channel-id))
            (host       (world-server/find-host server identifier))
            (session    (application-channel-endpoint (world-host-application host)))
            (connection (make-world-mux-connection :client-pid 123))
            (second     (make-world-mux-connection :client-pid 456))
            (watcher    (make-world-mux-connection :client-pid 789))
            (hub        (application-client-hub (world-host-application host))))
       (with-lock-held ((client-hub-lock hub))
         (setf (client-hub-routes hub)
               (list (make-world-mux-route :connection connection :ready-p t :topics '(:evaluation :transcript))
                     (make-world-mux-route :connection connection :ready-p t :topics '(:evaluation :transcript))
                     (make-world-mux-route :connection second :ready-p t :topics '(:evaluation :transcript))
                     (make-world-mux-route :connection watcher :ready-p t :topics '(:evaluation :transcript)
                                           :fields '(:watches-p t)))))
       (client-hub-note-change hub)
       (unwind-protect
            (test-call-with-function-replacements
             (list (list 'main/world-configuration (lambda () configuration))
                   (list 'world-terminal/status-output-columns (lambda (stream) (declare (ignore stream)) 160)))
             (lambda ()
               (test-assert (equal (world-terminal/client-pids (world-host-application host)) '(123 456))
                            "Interactive PIDs are distinct and sorted.")
               (let ((output (with-output-to-string (*standard-output*) (main-dispatch '("status")))))
                 (test-assert
                  (and (search (conversation-identifier-display identifier) output)
                       (search "123,456" output)
                       (search (world-terminal/status-activity-text (world-terminal-status-snapshot session)) output))
                  "Status renders the hosted channel, interactive PIDs and observed activity."))
               (let ((output (with-output-to-string (*standard-output*) (main-dispatch '("start")))))
                 (test-assert (and (search (princ-to-string (current-process-id)) output)
                                   (search *autolith-version* output))
                              "Start renders the observed server identity."))))
         (with-lock-held ((client-hub-lock hub))
           (setf (client-hub-routes hub) nil))
         (client-hub-note-change hub)))))
  nil)

(-> test-world-client-stop-outcomes () null)
(defun test-world-client-stop-outcomes ()
  "Test that stop succeeds for both an absent world and a running world."
  (with-test-configuration (configuration)
    (test-call-with-function-replacements
     (list (list 'main/world-configuration (lambda () configuration)))
     (lambda ()
        (flet ((invoke ()
                 "Run the stop command with its report directed to a private stream."
                 (with-open-stream (*standard-output* (make-broadcast-stream))
                   (main-dispatch '("stop")))))
          (test-assert (null (invoke)) "Stop completes successfully when no world is running.")
          (world-server-tests/call-with-server
           configuration
           (lambda (server)
             (invoke)
             (test-assert (world-server-stopping-p server) "The running world is stopping.")))))))
  nil)

(-> test-world-server-new-channel () null)
(defun test-world-server-new-channel ()
  "Test that a fresh channel opens in the same workspace with the default model."
  (world-server-tests/call
   (lambda (server configuration root)
     (let* ((workspace (world-tests/workspace root "new"))
            (first-id  (getf (world-server-open server (list :directory workspace)) :channel-id))
            (first     (world-server/find-host server first-id))
            (current   (world-host-application first)))
       (application-operation-call current "settings" :model "gpt-5.6-terra")
       (application-operation-call current "model" "gpt-5.6-luna")
       (world-server-tests/call-with-terminal-client
        configuration first-id
        (lambda (type-event await-exit view)
          (declare (ignore view))
          (funcall type-event '(:insert "(new)"))
          (funcall type-event ':submit)
          (multiple-value-bind (exit ended-p) (funcall await-exit)
            (let* ((second-id (getf (rest exit) :session-id))
                   (second    (and second-id (world-server/find-host server second-id))))
              (test-assert (and ended-p (eq (first exit) ':switch) second
                                (not (equal first-id second-id))
                                (string= (world-host-workspace first) (world-host-workspace second)))
                           "the originating view receives the fresh channel in the same workspace")
              (test-assert (and (equal (config :model (application-configuration current)) "gpt-5.6-luna")
                                (equal (config :model (application-configuration (world-host-application second)))
                                       "gpt-5.6-terra"))
                           "The first channel has the selected model. The new channel has the saved default.")
              (test-assert (and (eq first (world-server/find-host server first-id))
                                (world-host-live-p first))
                           "opening a new channel does not close the previous one"))))))))
  nil)

(-> test-world-client-new-command () null)
(defun test-world-client-new-command ()
  "Test that detached channels take launch options and support sole and explicit CLI targets."
  (world-server-tests/call
   (lambda (server configuration root)
     (test-call-with-function-replacements
      (list (list 'main/world-configuration (lambda () configuration)))
      (lambda ()
        (flet ((invoke (arguments)
                 "Invoke the CLI handler and capture the output."
                 (with-output-to-string (*standard-output*)
                   (let ((command (parse-command-line (main/top-level-command) arguments)))
                     (funcall (command-handler command) command)))))
          (let ((identifiers nil))
            (dolist (name '("pause" "detach"))
              (test-assert (test-caught-error 'configuration-error (lambda () (invoke (list name))))
                           "An omitted target requires a hosted channel."))
            (dolist (options '(("-d")
                               ("--detached" "--permissions" "full" "--model" "gpt-5.6-luna" "--immutable")))
              (let* ((output (invoke (append '("new") options (list (namestring root)))))
                     (host   (find-if-not (lambda (host)
                                            (member (world-host-channel host) identifiers :test #'equal))
                                          (world-server/hosts server))))
                (test-assert host "each invocation hosts a fresh channel in the same workspace")
                (let ((identifier (world-host-channel host)))
                  (push identifier identifiers)
                  (test-assert (search (channel-open-command identifier) output)
                               "new prints a usable open command for the channel it created")
                  (test-assert (and (string= (world-host-workspace host) (world-workspace-name root))
                                    (not (world-host-attached-p host)))
                               "the created channel serves the requested directory without a client")
                  (when (rest options)
                    (let* ((application   (world-host-application host))
                           (configuration (application-configuration application)))
                      (test-assert (and (eq (application-permission-mode application) ':full-access)
                                        (string= (config :model configuration) "gpt-5.6-luna")
                                        (config :immutable-p configuration))
                                   "the created channel has the permission mode, model and immutability from the command line")))
                  (world-server-tests/call-with-terminal-client
                   configuration identifier
                   (lambda (type-event await-exit view)
                     (declare (ignore type-event view))
                     (dolist (name '("pause" "detach"))
                       (if (rest identifiers)
                           (progn
                             (test-assert (test-caught-error 'configuration-error (lambda () (invoke (list name))))
                                          "Several hosted channels require an explicit target.")
                             (invoke (list name (conversation-identifier-display identifier))))
                           (invoke (list name))))
                     (multiple-value-bind (exit ended-p) (funcall await-exit)
                       (test-assert (and ended-p (null exit)) "Detach ends the interactive subscription."))))
                  (test-assert (application-world-terminal-paused-p (world-host-application host))
                               "Pause selects the sole host or the explicit channel."))))))))))
  nil)

(-> world-server-tests/tell (string string) string)
(defun world-server-tests/tell (selector text)
  "Run the tell command with SELECTOR and TEXT and return its output."
  (with-output-to-string (*standard-output*)
    (let ((command (parse-command-line (main/top-level-command) (list "tell" selector text))))
      (funcall (command-handler command) command))))

(-> test-world-server-tell () null)
(defun test-world-server-tell ()
  "Test that a tell submits prose to the designated channel and that a message from another channel schedules a cold recipient."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests/persisted-conversation configuration "btell11" 1000)
     (world-tests/persisted-conversation configuration "btell22" 2000)
     (world-server/reconcile configuration)
     (world-participant-rename configuration "btell11" "receiver")
     (test-call-with-function-replacements
      (list (list 'main/world-configuration (lambda () configuration)))
      (lambda ()
        (test-call-with-function-replacements
         (list (list 'world-startup-connect
                     (lambda (candidate &key start-p &allow-other-keys)
                       (declare (ignore candidate))
                       (test-assert (not start-p) "Tell connects to an existing world.")
                       nil)))
         (lambda ()
           (test-assert (test-caught-error 'configuration-error
                                           (lambda () (world-server-tests/tell "receiver" "absent")))
                        "Tell reports an absent world.")))
        (let ((started nil))
          (test-call-with-function-replacements
           (list (list 'world-server/start-host
                       (lambda (candidate &key conversation-id directory arguments)
                         (declare (ignore candidate directory arguments))
                         (push conversation-id started)
                         nil)))
           (lambda ()
             (dolist (case '(("receiver" "from another channel" :post)
                             ("btell22" "@receiver please review" :mention)))
               (destructuring-bind (channel text kind) case
                 (setf started nil)
                 (world-message-send configuration :sender "btell22" :channel channel :text text)
                 (let ((done-p nil))
                   (world-server/enqueue server (lambda () (setf done-p t)))
                   (test-assert (task-tests/wait-until (lambda () done-p) 10)
                                "message wakeups complete on the server's main thread"))
                 (let ((delivery (find text (world-inbox-deliveries configuration "btell11")
                                       :key #'world-delivery-text :test #'string=)))
                   (test-assert (and (equal started '("btell11"))
                                     delivery
                                     (eq (world-delivery-sender-kind delivery) ':agent)
                                     (eq (world-delivery-kind delivery) kind))
                                "a direct message or mention from another channel schedules its cold recipient")))))))
        (let ((turns nil)
              (lock  (make-lock "Autolith tell test turns")))
          (test-call-with-function-replacements
           (list (list 'application/run-turn
                       (lambda (application content &rest arguments)
                         (declare (ignore arguments))
                         (with-lock-held (lock)
                           (push (list (application-world/served-channel application)
                                       (user-message-input-text content))
                                 turns))
                         ':continue)))
           (lambda ()
             (loop for selector in '("btell11" "b-tell11" "tell11" "receiver" "@RECEIVER")
                   for index from 1
                   for text = (format nil "from CLI ~D" index)
                   do (let ((output (world-server-tests/tell selector text)))
                        (test-assert (search (conversation-identifier-display "btell11") output)
                                     "tell acknowledges the designated channel")
                        (test-assert
                         (task-tests/wait-until
                          (lambda ()
                            (with-lock-held (lock)
                              (loop for (channel content) in turns
                                    thereis (and (equal channel "btell11") (search text content)))))
                          20)
                         "CLI IDs and agent designators submit the prose to the agent of the channel"))))))))))
  nil)

(-> test-world-server-tell-lisp () null)
(defun test-world-server-tell-lisp ()
  "Test cold Lisp evaluation and explicit local confirmation in the tell command."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests/persisted-conversation configuration "btell31" 1000)
     (world-tests/persisted-conversation configuration "btell32" 2000)
     (world-server/reconcile configuration)
     (world-participant-rename configuration "btell31" "cli-receiver")
     (test-call-with-function-replacements
      (list (list 'main/world-configuration (lambda () configuration)))
      (lambda ()
        (flet ((operation (source)
                 "Return the durable record of SOURCE in the recipient."
                 (find source (conversation-user-operation-snapshot
                               (application-conversation
                                (world-host-application (world-server/find-host server "btell31"))))
                       :key  (lambda (item) (getf (rest item) :source))
                       :test #'string=)))
          (let* ((source "(format t \"hello from autolith tell\")")
                 (output (world-server-tests/tell "@CLI-RECEIVER" source))
                 (record (operation source)))
            (test-assert (and (eq (getf (rest record) :status) ':ok)
                              (search "hello from autolith tell" (getf (rest record) :result)))
                         "a tell to a cold channel evaluates Lisp before it returns")
            (test-assert (and (search (conversation-identifier-display "btell31") output)
                              (not (search "hello from autolith tell" output)))
                         "tell acknowledges the channel and does not print the output of the evaluation"))
          (let ((*query-io* (make-two-way-stream (make-string-input-stream "Delete") (make-string-output-stream))))
            (test-assert (test-caught-error 'configuration-error
                                            (lambda () (world-server-tests/tell "btell31" "(delete \"btell32\")")))
                         "Input from a noninteractive stream cannot confirm Delete."))
          (flet ((tell-delete (target text answer)
                   "Run the CLI with ANSWER on a simulated terminal and return its prompt and output."
                   (let* ((prompt (make-string-output-stream))
                          (stream (make-two-way-stream (make-string-input-stream answer) prompt)))
                     (test-call-with-function-replacements
                      (list (list 'main/world-delete-terminal (lambda () stream)))
                      (lambda ()
                        (let ((output (world-server-tests/tell target text)))
                          (values (get-output-stream-string prompt) output)))))))
            (multiple-value-bind (prompt output) (tell-delete "btell31" "(delete \"btell32\")" "")
              (test-assert (and (search "btell32" prompt) (search "cancelled" output)
                                (world-channel-find (world-load configuration) "btell32"))
                           "The CLI shows the resolved channel and treats EOF as cancellation."))
            (multiple-value-bind (prompt output) (tell-delete "btell31" "(delete \"btell32\")" "Delete")
              (declare (ignore prompt))
              (test-assert (and (search (conversation-identifier-display "btell32") output)
                                (not (world-channel-find (world-load configuration) "btell32"))
                                (world-channel-find (world-load configuration) "btell31"))
                           "Explicit confirmation deletes the selected channel and reports that channel."))
            (tell-delete "tell31" "(delete)" "Delete")
            (test-assert (not (world-channel-find (world-load configuration) "btell31"))
                         "Explicit confirmation of bare Delete removes the channel receiving tell.")))))))
  nil)

(-> test-world-server-hosting () null)
(defun test-world-server-hosting ()
  "Exercise hosted startup and reopening."
  (world-server-tests/hosting-lifecycle)
  (world-server-tests/host-failure)
  nil)

(-> world-server-tests/host-failure () null)
(defun world-server-tests/host-failure ()
  "Contain failures during serving and reporting while another channel answers requests."
  (dolist (report-failure-p '(nil t))
    (world-server-tests/call
     (lambda (server configuration root)
       (declare (ignore configuration))
       (world-server-tests/call-with-mux
        server
        (lambda (connection)
          (let* ((other-id    (getf (world-mux-call connection ':open
                                                   :fields (list :directory (world-tests/workspace root "healthy")))
                                   :channel-id))
                 (workspace   (uiop:ensure-directory-pathname (world-tests/workspace root "interrupted")))
                 (failure     (make-condition 'world-server-test-interruption :report-failure-p report-failure-p))
                 (serve       (symbol-function 'application-serve))
                 (failed-host nil)
                 (lease       nil))
            (test-call-with-function-replacements
             (list (list 'application-serve
                         (lambda (application &rest arguments)
                           (if (equal workspace (config :working-directory
                                                        (application-configuration application)))
                               (progn
                                 (setf failed-host (world-server/find-host
                                                    server (conversation-identifier (application-conversation application)))
                                       lease       (application-conversation-lease application))
                                 (error failure))
                               (apply serve application arguments)))))
             (lambda ()
               (test-assert
                (handler-case (progn (world-mux-call connection ':open :fields (list :directory (namestring workspace))) nil)
                  (world-mux-request-error (condition)
                    (non-empty-string-p (autolith-error-message condition))))
                "the client receives an error reply even if the original interruption cannot be printed")))
            (test-assert (and failed-host
                              (task-tests/wait-until
                               (lambda () (eq (world-host-state failed-host) ':retired)) 20)
                              (eq (world-host-failure failed-host) failure)
                              (not (conversation-lease-held-p lease))
                              (zerop (world-server-open-count server)))
                         "the world retires the failed host, releases its lease and completes open admission")
            (test-assert (get-properties (world-mux-call connection ':history :channel-id other-id) '(:records))
                         "another channel answers through the same connection")))))))
  nil)

(-> world-server-tests/hosting-lifecycle () null)
(defun world-server-tests/hosting-lifecycle ()
  "Open a workspace, release its controlling view, and reopen its durable channel."
  (world-server-tests/call
   (lambda (server configuration root)
     (world-server-tests/call-with-mux
      server
      (lambda (connection)
        (let* ((workspace    (world-tests/workspace root "project"))
               (fields       (list :directory workspace))
               (opened       (world-mux-call connection ':open :fields fields))
               (identifier   (getf opened :channel-id))
               (host         (world-server/find-host server identifier))
               (conversation (application-conversation (world-host-application host))))
          (test-assert (and (getf opened :started-p) (string= workspace (world-host-workspace host)))
                       "the first open starts a channel in the requested workspace")
          (conversation-append-user-message conversation "keep this channel")
          (world-register-conversation (application-configuration (world-host-application host)) conversation)
          (let ((joined (world-mux-call connection ':open :fields fields)))
            (test-assert (and (equal (getf joined :channel-id) identifier) (not (getf joined :started-p)))
                         "the next open reuses the unattended channel"))
          (world-server-tests/call-with-terminal-client
           configuration identifier
           (lambda (type-event await-exit view)
             (declare (ignore type-event await-exit))
             (test-assert (world-host-attached-p host) "the view attaches to the host")
             (let* ((other    (world-mux-call connection ':open :fields fields))
                    (other-id (getf other :channel-id)))
               (test-assert (and (getf other :started-p) (not (equal other-id identifier)))
                            "an open in a controlled workspace starts a second channel")
               (let ((ui (channel-view-ui view)))
                 (application/builtin-rename-command
                  (world-host-application (world-server/find-host server other-id))
                  (with-terminal-ui-locked (ui) (getf (channel-view-state view) :agent-name))
                  "renamed-agent")
                 (test-assert
                  (task-tests/wait-until
                   (lambda ()
                     (with-terminal-ui-locked (ui)
                       (find "@renamed-agent" (terminal-ui-idle-status-details ui)
                             :key #'terminal-span-text :test #'equal)))
                   5)
                  "The attached idle channel shows the name assigned from another channel."))
               (world-mux-call connection ':close :channel-id other-id)
               (test-assert (task-tests/wait-until
                             (lambda () (not (world-server/find-host server other-id))) 20)
                            "closing the second channel retires its host"))))
          (test-assert (task-tests/wait-until (lambda () (not (world-host-attached-p host))) 5)
                       "leaving the view releases its attachment")
          (test-assert (world-host-live-p host) "the channel outlives its view")
          (world-mux-call connection ':close :channel-id identifier)
          (test-assert (task-tests/wait-until (lambda () (null (world-server/hosts server))) 20)
                       "closing the last channel leaves the world without a host")
          (test-assert (getf (world-mux-call connection ':status) :autolith-version)
                       "the world answers with no channel open")
          (let ((reopened (world-mux-call connection ':open :fields fields)))
            (test-assert (and (getf reopened :started-p) (equal (getf reopened :channel-id) identifier))
                         "opening the workspace resumes its durable channel"))
          (world-server-tests/call-with-terminal-client
           configuration identifier
           (lambda (type-event await-exit view)
             (declare (ignore await-exit))
             (let* ((ui     (channel-view-ui view))
                    (editor (terminal-ui-editor ui)))
               (test-assert (task-tests/wait-until
                             (lambda ()
                               (with-terminal-ui-locked (ui)
                                 (find "keep this channel" (line-editor-history editor) :test #'equal))) 10)
                            "the reopened channel supplies its durable input history")
               (with-terminal-ui-locked (ui)
                 (line-editor-set-text editor "draft" :cursor 2))
               (funcall type-event ':history-previous)
               (test-assert (task-tests/wait-until
                             (lambda ()
                               (with-terminal-ui-locked (ui)
                                 (string= "keep this channel" (line-editor-text editor)))) 10)
                            "the composer recalls the durable input")
               (funcall type-event ':history-next)
               (test-assert (task-tests/wait-until
                             (lambda ()
                               (with-terminal-ui-locked (ui)
                                 (and (string= "draft" (line-editor-text editor))
                                      (= 2 (line-editor-cursor editor))))) 10)
                            "leaving recall restores the draft and cursor"))))
          (world-mux-call connection ':close :channel-id identifier)
          (test-assert (task-tests/wait-until (lambda () (null (world-server/hosts server))) 20)
                       "the reopened channel closes")
          (let ((lease (conversation-lease-acquire configuration identifier)))
            (unwind-protect
                 (let ((fresh (world-mux-call connection ':open :fields fields)))
                   (test-assert (and (getf fresh :started-p) (not (equal (getf fresh :channel-id) identifier)))
                                "opening the workspace skips a channel whose conversation already has a lease"))
              (conversation-lease-release lease))))))))
  nil)

(-> test-world-server-switch () null)
(defun test-world-server-switch ()
  "Test that the terminal can search and cancel a picker before switching channels."
  (world-server-tests/call
   (lambda (server configuration root)
     (let* ((*configuration* configuration)
            (id-a            (getf (world-server-open server (list :directory (world-tests/workspace root "a"))) :channel-id))
            (id-b            (getf (world-server-open server (list :directory (world-tests/workspace root "b"))) :channel-id))
            (view            nil)
            (query           nil)
            (terminal
              (make-instance 'scripted-terminal :rows 31 :columns 91
                             :events (list '(:insert "(settings)") ':submit '(:insert "anne") '(:insert "aling")
                                           ':escape (list ':insert (format nil "(open ~S)" (conversation-identifier-display id-b)))
                                           ':submit ':detach)
                             :read-callback
                             (lambda ()
                               (when-let ((entry (channel-view-interactions-local-picker (channel-view-interactions view))))
                                 (when-let ((picker (channel-view-interaction-picker entry)))
                                   (setf query (copy-seq (clinedi:selection-session-query picker))))))))
            (screen          (world-terminal-screen-create :terminal terminal))
            (connection      (world-startup-connect configuration
                                               :capabilities '(:approvals :debugger :evaluation))))
       (unwind-protect
            (test-call-with-function-replacements
             (list (list 'terminal/terminal-mode-or-nil (constantly t))
                   (list 'platform-watch-terminal-resize (constantly nil)))
             (lambda ()
               (setf view (channel-view-create connection id-a screen))
               (let ((exit (channel-view-run view)))
                 (test-assert (equal query "annealing") "Both input chunks appear in the visible picker query before cancellation.")
                 (test-assert (and (eq (first exit) ':switch) (equal (getf (rest exit) :session-id) id-b))
                              "The view receives the resolved destination."))))
         (world-mux-close connection)
         (world-terminal-client-screen-release screen)))))
  nil)

(-> test-world-server-startup-reservations () null)
(defun test-world-server-startup-reservations ()
  "Exercise shared construction, unrelated admission and status."
  (world-server-tests/call
   (lambda (server configuration root)
     (let* ((workspace-a  (world-tests/workspace root "reservation-a"))
            (workspace-b  (world-tests/workspace root "reservation-b"))
            (ready        (world-server-open server (list :directory workspace-b)))
            (identifier-b (getf ready :channel-id))
            (build        (symbol-function 'application/build))
            (lease        (symbol-function 'conversation-lease-acquire))
            (load         (symbol-function 'conversation-load))
            (await        (symbol-function 'world-server/wait-startup))
            (entered      (sb-thread:make-semaphore))
            (waiting      (sb-thread:make-semaphore))
            (release      (sb-thread:make-semaphore))
            (b-ready      (sb-thread:make-semaphore))
            (threads      nil)
            (results      (make-array 3 :initial-element nil))
            (builds 0) (leases 0) (loads 0))
       (test-call-with-function-replacements
        (list
         (list 'application/build
               (lambda (candidate &rest arguments)
                 (when (equal (config :working-directory candidate)
                              (uiop:ensure-directory-pathname workspace-a))
                   (incf builds)
                   (sb-thread:signal-semaphore entered)
                   (sb-thread:wait-on-semaphore release))
                 (apply build candidate arguments)))
         (list 'conversation-lease-acquire
               (lambda (candidate identifier)
                 (when (equal (config :working-directory candidate)
                              (uiop:ensure-directory-pathname workspace-a))
                   (incf leases))
                 (funcall lease candidate identifier)))
         (list 'conversation-load
               (lambda (&rest arguments)
                 (incf loads)
                 (apply load arguments)))
         (list 'world-server/wait-startup
               (lambda (candidate startup)
                 (sb-thread:signal-semaphore waiting)
                 (funcall await candidate startup))))
        (lambda ()
          (labels ((open-on-thread (index arguments &optional done)
                     "Start an independent waiter and retain its response or failure."
                     (let ((thread (make-thread
                                    (lambda ()
                                      (setf (aref results index)
                                            (handler-case (world-server-open server arguments)
                                              (error (condition) condition)))
                                      (when done (sb-thread:signal-semaphore done)))
                                    :name "Autolith reservation test waiter")))
                       (push thread threads))))
            (unwind-protect
                 (progn
                   (open-on-thread 0 (list :directory workspace-a))
                   (test-assert (sb-thread:wait-on-semaphore entered :timeout 20)
                                "Channel A reaches the construction latch.")
                   (open-on-thread 1 (list :directory workspace-a))
                   (test-assert (and (sb-thread:wait-on-semaphore waiting :timeout 20)
                                     (sb-thread:wait-on-semaphore waiting :timeout 20))
                                "Both opens of channel A wait for construction.")
                   (open-on-thread 2 (list :channel identifier-b) b-ready)
                   (test-assert (and (sb-thread:wait-on-semaphore b-ready :timeout 20)
                                     (consp (aref results 2))
                                     (equal identifier-b (getf (aref results 2) :channel-id))
                                     (not (getf (aref results 2) :started-p))
                                     (= builds 1) (zerop loads))
                                "Channel B reopens without loading history while A is under construction.")
                   (with-lock-held ((world-server-lock server))
                     (test-assert (and (= 2 (world-server-open-count server))
                                       (= 1 (count ':building (world-server-startups server)
                                                   :key #'world-startup-phase)))
                                  "The two pending opens share one construction."))
                   (test-assert (stringp (getf (world-server-status server) :server-id))
                                "The world reports its identity while construction is blocked."))
              (sb-thread:signal-semaphore release)
              (dolist (thread threads) (join-thread thread)))
            (let* ((first      (aref results 0))
                   (second     (aref results 1))
                   (identifier (and (consp first) (getf first :channel-id)))
                   (host       (and identifier (world-server/find-host server identifier))))
              (test-assert (and host (consp second)
                                (equal identifier (getf second :channel-id))
                                (equal (getf first :incarnation) (getf second :incarnation))
                                (not (eq (getf first :started-p) (getf second :started-p)))
                               (= builds 1) (= leases 1)
                               (= 1 (count identifier (world-server/hosts server) :key #'world-host-channel :test #'equal))
                               (conversation-lease-held-p (application-conversation-lease (world-host-application host))))
                          "all A waiters settle on one host, one construction owner and one live lease"))))))
     (world-server-tests/startup-failure server configuration root)))
  nil)

(-> world-server-tests/startup-failure (world-server configuration pathname) null)
(defun world-server-tests/startup-failure (server configuration root)
  "Settle shared construction and spawn failures while an existing channel responds."
  (let* ((workspace  (uiop:ensure-directory-pathname
                      (world-tests/workspace root "failed-construction")))
         (other      (first (world-server/hosts server)))
         (connection (world-startup-connect configuration))
         (failure    (make-condition 'world-server-test-interruption))
         (build      (symbol-function 'application/build))
         (await      (symbol-function 'world-server/wait-startup))
         (entered    (sb-thread:make-semaphore))
         (release    (sb-thread:make-semaphore))
         (waiting    (sb-thread:make-semaphore))
         (results    (make-array 2 :initial-element nil))
         (threads    nil)
         (flights    nil)
         (builds     0))
    (unwind-protect
         (progn
           (test-call-with-function-replacements
            (list
             (list 'application/build
                   (lambda (candidate &rest arguments)
                     (when (equal workspace (config :working-directory candidate))
                       (incf builds)
                       (sb-thread:signal-semaphore entered)
                       (sb-thread:wait-on-semaphore release)
                       (error failure))
                     (apply build candidate arguments)))
             (list 'world-server/wait-startup
                   (lambda (candidate startup)
                    (with-lock-held ((world-server-lock server))
                      (push startup flights))
                    (sb-thread:signal-semaphore waiting)
                    (funcall await candidate startup))))
            (lambda ()
              (labels ((open-on-thread (index)
                         "Retain the settled construction result of one opener."
                         (push (make-thread
                                (lambda ()
                                  (setf (aref results index)
                                        (handler-case (world-server-open server (list :directory (namestring workspace)))
                                          (serious-condition (condition) condition))))
                                :name "Autolith interrupted startup waiter") threads)))
                (unwind-protect
                     (progn
                       (open-on-thread 0)
                       (test-assert (sb-thread:wait-on-semaphore entered :timeout 20)
                                    "construction reaches the interruption latch")
                       (open-on-thread 1)
                       (test-assert (and (sb-thread:wait-on-semaphore waiting :timeout 20)
                                         (sb-thread:wait-on-semaphore waiting :timeout 20))
                                    "both openers wait on the reserved construction"))
                  (sb-thread:signal-semaphore release)
                  (dolist (thread threads) (join-thread thread)))
                (let ((startup (first flights)))
                  (join-thread (world-startup-thread startup))
                  (test-assert (and (= builds 1) (= (length flights) 2)
                                    (eq startup (second flights))
                                    (every (lambda (result) (eq result failure)) results)
                                    (eq (world-startup-failure startup) failure)
                                    (eq (world-startup-phase startup) ':failed))
                               "all construction waiters receive the original non-error interruption")))))
           (let ((spawn    (symbol-function 'make-thread))
                 (owner    (current-thread))
                 (observed nil))
             (test-call-with-function-replacements
              (list (list 'make-thread
                          (lambda (function &rest arguments)
                            (when (eq (current-thread) owner) (error failure))
                            (apply spawn function arguments))))
              (lambda ()
                (handler-case
                    (world-server-open server (list :directory (world-tests/workspace root "failed-spawn")))
                  (serious-condition (condition) (setf observed condition)))))
             (let ((startup (first (world-server-startups server))))
               (test-assert (and (eq observed failure)
                                 (eq (world-startup-failure startup) failure)
                                 (eq (world-startup-phase startup) ':failed))
                            "a thread-spawn interruption is published as the original startup failure")))
           (test-assert (and (world-host-live-p other)
                             (get-properties (world-mux-call connection ':history :channel-id (world-host-channel other))
                                             '(:records))
                             (getf (world-mux-call connection ':status) :server-id))
                        "Another channel and the world endpoint respond after startup interruptions."))
      (world-mux-close connection)))
  nil)

(-> test-world-server-starting-host () null)
(defun test-world-server-starting-host ()
  "Test that explicit and workspace opens select the same starting host."
  (world-server-tests/call
   (lambda (server configuration root)
     (let* ((workspace (world-tests/workspace root "a"))
            (local     (configuration-copy configuration :working-directory workspace))
            (channel   (world-tests/persisted-conversation local "bstart1" 1000))
            (starting  (make-instance 'world-host :application
                                      (make-instance 'application :configuration local :conversation channel)))
            (selected  nil)
            (starts    0))
       (unwind-protect
            (test-call-with-function-replacements
             (list (list 'world-server/start-host
                         (lambda (candidate &rest arguments)
                           (declare (ignore candidate arguments))
                           (incf starts)
                           (values starting t)))
                   (list 'world-server/wait-ready
                         (lambda (candidate host)
                           (declare (ignore candidate))
                           (setf selected host))))
             (lambda ()
               (with-lock-held ((world-server-lock server))
                 (push starting (world-server-hosts server)))
               (dolist (arguments (list '(:channel "bstart1") (list :directory workspace)))
                 (setf selected nil)
                 (let ((result (world-server-open server arguments)))
                   (test-assert (and (eq selected starting)
                                     (equal (getf result :channel-id) "bstart1")
                                     (not (getf result :started-p))
                                     (zerop starts))
                                "The open waits for the reserved host instead of starting another.")))
               (with-lock-held ((world-server-lock server))
                 (setf (world-host-failure starting) (make-condition 'error)
                       (world-host-state starting) ':retired))
               (test-assert (and (getf (world-server-open server '(:channel "bstart1")) :started-p)
                                 (= 1 starts))
                            "A retired host no longer holds the channel.")))
         (with-lock-held ((world-server-lock server))
           (setf (world-server-hosts server) (remove starting (world-server-hosts server))))))))
  nil)

(-> test-world-server-launch-options () null)
(defun test-world-server-launch-options ()
  "Test launch options for new channels and compatibility checks for open channels."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore configuration))
     (let* ((workspace   (world-tests/workspace root "a"))
            (arguments   (list :directory workspace :launch '(:immutable-p t)))
            (identifier  (getf (world-server-open server arguments) :channel-id))
            (host        (world-server/find-host server identifier))
            (application (world-host-application host)))
       (test-assert (config :immutable-p (application-configuration application))
                    "A new channel uses the requested immutable mode.")
       (test-assert (equal (getf (world-server-open server arguments) :channel-id) identifier)
                    "A compatible open reuses the channel.")
       (test-assert (and (equal (getf (world-server-open server
                                                        (list :channel identifier
                                                              :launch  '(:permission-mode :full-access)))
                                      :channel-id)
                                identifier)
                         (eq (application-permission-mode application) ':full-access))
                    "An explicit permission mode takes effect on an unattended channel.")
       (test-call-with-function-replacements
        (list (list 'world-host-jobs-live-p (lambda (candidate) (eq candidate host))))
        (lambda ()
          (test-assert (and (handler-case
                                (progn
                                  (world-server-open server (list :channel identifier :launch '(:permission-mode :ask)))
                                  nil)
                              (world-error (condition)
                                (search "while it is working" (autolith-error-message condition))))
                            (eq (application-permission-mode application) ':full-access))
                       "A channel running a job refuses to change permission mode.")))
       (test-assert (handler-case
                        (progn
                          (world-server-open server (list :directory (world-tests/workspace root "b")
                                                          :launch    '(:provider "other")))
                          nil)
                      (world-error (condition)
                        (search "--provider" (autolith-error-message condition))))
                    "A new channel requires a model when a provider is supplied.")
       (let* ((workspace (world-tests/workspace root "immutable"))
              (original  (getf (world-server-open server (list :directory workspace)) :channel-id))
              (result    (world-server-open server (list :directory workspace :launch '(:immutable-p t))))
              (other     (getf result :channel-id)))
         (test-assert (and (getf result :started-p) (not (equal other original))
                           (config :immutable-p
                                   (application-configuration
                                    (world-host-application (world-server/find-host server other)))))
                      "A workspace open starts another channel when the available host cannot take an option.")))))
  nil)

(-> test-world-server-resume-order () null)
(defun test-world-server-resume-order ()
  "Test a workspace opens its latest touched conversation, not its newest channel record."
  (with-test-configuration (configuration)
    (world-tests/persisted-conversation configuration "bolder1" 1000)
    (world-tests/persisted-conversation configuration "bnewer2" 2000)
    (world-channel-update configuration "bolder1" :title "Older work" :now 3500)
    (world-channel-update configuration "bnewer2" :title "Newer work" :now 3600)
    (let* ((world     (world-load configuration))
           (workspace (channel-workspace (world-channel-find world "bolder1")))
           (server    (make-instance 'world-server
                                     :configuration            configuration
                                     :permission-mode          ':ask
                                     :mutation-replay-failures nil))
           (dates     (list (cons "bolder1" 5000) (cons "bnewer2" 4000))))
      (test-call-with-function-replacements
       (list (list 'conversation-storage-write-date
                   (lambda (pathname)
                     (or (rest (assoc (pathname-name pathname) dates :test #'string=)) 0))))
       (lambda ()
         (test-assert (equal (world-server/latest-candidates server workspace)
                             '(("bolder1") ("bnewer2")))
                      "the conversation written last comes first whatever its channel's record says")
         (test-assert (null (world-server/latest-candidates server "/nowhere/"))
                      "another workspace has no candidates")))))
  nil)

(-> test-world-server-open-latest-touched () null)
(defun test-world-server-open-latest-touched ()
  "Test latest channel selection across hosted, cold and attached channels."
  (world-server-tests/call
   (lambda (server configuration root)
     (let* ((workspace (world-tests/workspace root "a"))
            (hosted    (getf (world-server-open server (list :directory workspace)) :channel-id))
            (dates     (list (cons hosted 6000) (cons "blater1" 5000))))
       (world-tests/persisted-conversation
        (configuration-copy configuration :working-directory workspace) "blater1" 1000)
       (world-server/reconcile configuration)
       (test-call-with-function-replacements
        (list (list 'conversation-storage-write-date
                    (lambda (pathname)
                      (or (rest (assoc (pathname-name pathname) dates :test #'string=)) 0))))
        (lambda ()
          (let ((steps nil))
            (flet ((open-latest (&key latest-p)
                     "Open a channel in the workspace and record loading progress."
                     (setf steps nil)
                     (handler-bind ((channel-loading-progress
                                      (lambda (progress)
                                        (push (channel-loading-progress-step progress) steps))))
                       (world-server-open server (list :directory workspace :latest-p latest-p)))))
              (let ((result (open-latest)))
                (test-assert (and (equal (getf result :channel-id) hosted) (not (getf result :started-p)))
                             "The newest unattended host takes precedence over a cold channel.")
                (test-assert (and (member 5 steps) (not (intersection '(3 4) steps)))
                             "Reopening skips history loading and initialization."))
              (setf (rest (assoc hosted dates :test #'string=)) 1000)
              (let ((result (open-latest)))
                (test-assert (and (getf result :started-p) (equal (getf result :channel-id) "blater1"))
                             "A newer cold channel takes precedence over the existing host.")
                (test-assert (member 4 (rest (member 5 steps)))
                             "The cold open reports initialization before starting the channel."))
              (let ((result (open-latest :latest-p t)))
                (test-assert (and (equal (getf result :channel-id) "blater1") (not (getf result :started-p)))
                             "An explicit latest open reuses the now-hosted channel."))
              (let ((connection (world-startup-connect configuration)))
                (unwind-protect
                     (progn
                       (world-mux-subscribe connection :channel-id "blater1" :topics '(:state))
                       (let ((result (open-latest :latest-p t)))
                         (test-assert (and (equal (getf result :channel-id) "blater1") (not (getf result :started-p)))
                                      "An explicit latest open can select an attached channel."))
                       (let ((result (open-latest)))
                         (test-assert (and (equal (getf result :channel-id) hosted) (not (getf result :started-p)))
                                      "An ordinary directory open selects the newest unattended host.")))
                  (world-mux-close connection))))))))))
  nil)

(-> test-world-server-startup-inbox () null)
(defun test-world-server-startup-inbox ()
  "Open a new inbox, reuse it and open a separate workspace channel."
  (world-server-tests/call
   (lambda (server configuration root)
     (let ((workspace (world-tests/workspace root "launch")))
       (test-assert (null (world-inbox-channel (world-load configuration)))
                    "The world has no inbox before the first open.")
       (let* ((inbox      (world-server-open server '(:inbox-p t)))
              (identifier (getf inbox :channel-id)))
         (test-assert (and (getf inbox :started-p)
                           (equal identifier (channel-identifier (world-inbox-channel (world-load configuration)))))
                      "The first inbox open starts the durable inbox.")
         (let ((warm (world-server-open server '(:inbox-p t))))
           (test-assert (and (equal (getf warm :channel-id) identifier) (not (getf warm :started-p)))
                        "A second inbox open reuses the host."))
         (let* ((arguments   (list :directory workspace :latest-p t))
                (result      (world-server-open server arguments))
                (new         (getf result :channel-id))
                (host        (world-server/find-host server new))
                (application (world-host-application host)))
           (test-assert (and (getf result :started-p) (not (equal identifier new))
                             (string= (world-host-workspace host) (world-workspace-name workspace)))
                        "An open without a local top-level channel starts one in the workspace.")
           (let ((reopened (world-server-open server arguments)))
             (test-assert (and (equal new (getf reopened :channel-id)) (not (getf reopened :started-p)))
                          "A workspace reopen finds the host before its first message."))
           (conversation-append-user-message (application-conversation application) "keep this channel")
           (application-world-sync application)
           (let* ((world   (world-load configuration))
                  (channel (world-channel-find world new)))
             (test-assert (and channel (world-channel-top-level-p world channel)
                               (string= (channel-workspace channel) (world-workspace-name workspace)))
                          "The first message makes the workspace channel durable.")))
         (test-assert (equal identifier (getf (world-server-open server (list :channel identifier :latest-p t
                                                                           :directory workspace))
                                              :channel-id))
                      "An explicit channel ID takes precedence over a workspace selector.")))))
  nil)

(-> test-world-server-open-passes-damage () null)
(defun test-world-server-open-passes-damage ()
  "Test a workspace open passes over a channel whose conversation cannot be loaded, and names it."
  (world-server-tests/call
   (lambda (server configuration root)
     (let* ((workspace (world-tests/workspace root "a"))
            (local     (configuration-copy configuration :working-directory workspace))
            (broken    (world-tests/persisted-conversation local "bbroken1" 1000)))
       (world-tests/persisted-conversation local "bgood1" 1000)
       (world-server/reconcile configuration)
       (with-open-file (stream (conversation-log-pathname broken)
                               :direction :output :if-exists :supersede)
         (write-line "(:not-a-conversation-header)" stream))
       (let ((dates '(("bbroken1" . 5000) ("bgood1" . 1000))))
         (test-call-with-function-replacements
          (list (list 'conversation-storage-write-date
                      (lambda (pathname)
                        (or (rest (assoc (pathname-name pathname) dates :test #'string=)) 0))))
          (lambda ()
            (multiple-value-bind (host started-p skipped)
                (world-server/host-for server (list :directory workspace))
              (test-assert (and started-p (string= (world-host-channel host) "bgood1"))
                           "the damaged newest channel is passed over for the next one")
              (test-assert (equal (mapcar #'first skipped) '("bbroken1"))
                           "the open names the channel it passed over"))))))))
  nil)

(-> test-world-server-open-constraints () null)
(defun test-world-server-open-constraints ()
  "Test an explicit fresh open bypasses a running channel and MCP settings cannot replace its tools."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore configuration))
     (let* ((workspace (world-tests/workspace root "a"))
            (opened    (getf (world-server-open server (list :directory workspace)) :channel-id))
            (fresh     (world-server-open server (list :directory workspace :new-p t))))
       (test-assert (and (getf fresh :started-p) (not (equal (getf fresh :channel-id) opened)))
                    "An explicit fresh open starts a different channel in the same workspace.")
       (test-assert (handler-case
                        (progn
                          (world-server-open server (list :channel opened :mcp-servers '((:object "name" "editor"))))
                          nil)
                      (world-error (condition)
                        (search "cannot take the editor's MCP servers" (autolith-error-message condition))))
                    "A running channel refuses launch-time MCP servers."))))
  nil)

(-> test-world-client-removed-installation () null)
(defun test-world-client-removed-installation ()
  "Test that clients can open channels after the server installation is removed."
  (with-test-configuration (configuration root)
    (let* ((installation (merge-pathnames "installation/" root))
           (workspace    (world-tests/workspace root "workspace"))
           (helper       (merge-pathnames "bin/autolith-search-worker" installation)))
      (ensure-directories-exist helper)
      (uiop:copy-file (merge-pathnames "bin/autolith-search-worker"
                                      (config :source-root configuration))
                      helper)
      (world-server-tests/call-with-server
       (configuration-copy configuration :source-root installation)
       (lambda (server)
         (let ((identifier  nil)
               (incarnation nil))
           (world-server-tests/call-with-mux
            server
            (lambda (connection)
              (multiple-value-bind (channel started-p identity)
                  (world-client-open connection :directory workspace)
                (test-assert started-p "The first client starts a channel.")
                (setf identifier channel
                      incarnation identity))))
           (platform-delete-directory-tree *platform* installation :validate t)
           (world-server-tests/call-with-mux
            server
            (lambda (connection)
              (multiple-value-bind (channel started-p identity)
                  (world-client-open connection :channel identifier)
                (test-assert (and (equal channel identifier)
                                  (not started-p)
                                  (equal identity incarnation))
                             "A new client attaches to the same running channel."))
              (multiple-value-bind (channel started-p identity)
                  (world-client-open connection :directory workspace :new-p t)
                (test-assert (and started-p (not (equal channel identifier))
                                  (non-empty-string-p identity))
                             "A new client starts a channel after installation removal.")
                (let ((output (make-string-output-stream)))
                  (world-client-run-script connection :conversation-id channel
                                                      :input           (make-string-input-stream "(+ 20 22)")
                                                      :output          output)
                  (test-assert (search "42" (get-output-stream-string output))
                               "The new channel evaluates Lisp in the running server."))))))))))
  nil)

(-> test-world-client-script () null)
(defun test-world-client-script ()
  "Test that a script echoes each submission once and distinguishes Lisp output from values."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore configuration))
     (world-server-tests/call-with-mux
      server
      (lambda (connection)
        (let ((output (make-string-output-stream))
              (input  (format nil "(status)~%~%(status)~%(progn (princ 17) (values 23 29))~%")))
          (world-client-run-script connection :directory (world-tests/workspace root "a")
                                              :input     (make-string-input-stream input)
                                              :output    output)
          (let ((text (get-output-stream-string output)))
            (test-assert (and (= 2 (test-substring-count "› (status)" text))
                              (= 2 (test-substring-count "conversation" text))
                              (= 1 (test-substring-count "› (progn" text))
                              (= 1 (test-substring-count "* (progn" text))
                              (search (format nil "· output~%17~%⇒ 23~%⇒ 29") text))
                         "The script echoes all three submissions and prints the captured output before both values.")))))))
  nil)

(-> test-world-server-close-unattached () null)
(defun test-world-server-close-unattached ()
  "Test that an attached channel is spared when parking an idle channel."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore configuration))
     (world-server-tests/call-with-mux
      server
      (lambda (connection)
        (multiple-value-bind (attached started-p incarnation)
            (world-client-open connection :directory (world-tests/workspace root "attached"))
          (declare (ignore started-p))
          (let* ((idle  (world-client-open connection :directory (world-tests/workspace root "idle")))
                 (host  (world-server/find-host server idle))
                 (route (world-mux-subscribe connection :channel-id attached :topics '(:state)
                                                        :fields (list :incarnation incarnation))))
            (unwind-protect
                 (progn
                   (test-assert (and (null (getf (world-mux-call connection ':park :channel-id attached) :closed-p))
                                     (getf (world-mux-call connection ':state :channel-id attached :route route)
                                           :workspace))
                                "The attached channel can still be read after the park request.")
                   (test-assert (getf (world-mux-call connection ':park :channel-id idle) :closed-p)
                                "The unattached channel is committed to close.")
                   (test-assert (task-tests/wait-until (lambda () (eq (world-host-state host) ':retired)) 30)
                                "The unattached channel is retired."))
              (world-mux-unsubscribe route))))))))
  nil)

(-> test-world-server-annealing-progress () null)
(defun test-world-server-annealing-progress ()
  "Test that annealing progress reaches and then leaves the state of a channel in its workspace."
  (world-server-tests/call
   (lambda (server configuration root)
     (world-server-tests/call-with-mux
      server
      (lambda (connection)
        (let* ((*annealing-progress* (make-hash-table :test #'equal))
               (workspace            (world-tests/workspace root "annealing"))
               (channel              (world-client-open connection :directory workspace))
               (reviewing            (configuration-copy configuration :working-directory workspace))
               (lock                 (make-lock "annealing state"))
               (progress             ':unset)
               (route                (world-mux-subscribe
                                      connection :channel-id channel :topics '(:state)
                                      :event-function
                                      (lambda (event)
                                        (let ((data (getf (rest event) :data)))
                                          (when (and (eq (getf (rest event) :topic) ':state)
                                                     (get-properties data '(:annealing-progress)))
                                            (with-lock-held (lock)
                                              (setf progress (getf data :annealing-progress)))))))))
          (flet ((progress-reaches-p (predicate)
                   "Return true when the published progress satisfies PREDICATE within ten seconds."
                   (task-tests/wait-until (lambda ()
                                             (with-lock-held (lock)
                                               (funcall predicate progress)))
                                          10)))
            (unwind-protect
                 (progn
                   (annealing-progress-update reviewing :phase "verify" :completed 40 :total 100)
                   (test-assert (progress-reaches-p (lambda (snapshot)
                                                      (and (consp snapshot)
                                                           (equal (getf snapshot :phase) "verify")
                                                           (eql (getf snapshot :completed) 40))))
                                "A running review reaches the channel state as soon as its progress changes.")
                   (annealing-progress-update reviewing :phase "complete" :completed 100 :total 100
                                                        :status ':published)
                   (test-assert (progress-reaches-p #'null)
                                "A completed review removes the progress from the channel state."))
              (world-mux-unsubscribe route))))))))
  nil)

(-> test-world-server-closing-reservation () null)
(defun test-world-server-closing-reservation ()
  "Test that a channel can be reopened only after the lease of the old host is released."
  (world-server-tests/call
   (lambda (server configuration root)
     (let* ((workspace   (world-tests/workspace root "closing-owned"))
            (identifier  (getf (world-server-open server (list :directory workspace)) :channel-id))
            (host        (world-server/find-host server identifier))
            (application (world-host-application host))
            (lease       (application-conversation-lease application))
            (releasing   (sb-thread:make-semaphore))
            (release     (sb-thread:make-semaphore))
            (original    (symbol-function 'conversation-lease-release))
            (build       (symbol-function 'application/build))
            (builds      0))
       (conversation-append-user-message (application-conversation application) "Persist before close.")
       (world-channel-register configuration identifier :workspace workspace)
       (test-call-with-function-replacements
        (list (list 'conversation-lease-release
                    (lambda (candidate)
                      (when (eq candidate lease)
                        (sb-thread:signal-semaphore releasing)
                        (sb-thread:wait-on-semaphore release))
                      (funcall original candidate)))
              (list 'application/build (lambda (&rest arguments) (incf builds) (apply build arguments))))
        (lambda ()
          (unwind-protect
               (progn
                 (world-server-close server identifier)
                 (unless (sb-thread:wait-on-semaphore releasing :timeout 20)
                   (error "The host did not reach lease release."))
                 (test-assert (and (eq host (world-server/find-host server identifier))
                                   (eq (world-host-state host) ':closing)
                                   (eq lease (application-conversation-lease application))
                                   (conversation-lease-held-p lease))
                              "The closing host still owns the channel and the lease.")
                 (dolist (arguments (list (list :channel identifier) (list :directory workspace)))
                   (test-assert
                    (handler-case (progn (world-server-open server arguments) nil)
                      (world-error (condition)
                        (and (eq (world-error-operation condition) ':closing)
                             (equal identifier (world-error-identifier condition)))))
                    "An open by channel or by workspace reports that the channel is closing."))
                 (test-assert (zerop builds) "No competing application was built during cleanup."))
            (sb-thread:signal-semaphore release))
          (join-thread (world-host-thread host))
          (test-assert (and (eq (world-host-state host) ':retired)
                            (null (world-server/find-host server identifier))
                            (not (conversation-lease-held-p lease)))
                       "The host is retired after the lease is released.")
          (let* ((opened  (world-server-open server (list :channel identifier)))
                 (resumed (world-server-open server (list :directory workspace))))
            (test-assert (and (= builds 1) (getf opened :started-p)
                              (equal identifier (getf opened :channel-id))
                              (equal identifier (getf resumed :channel-id))
                              (equal (getf opened :incarnation) (getf resumed :incarnation))
                              (not (getf resumed :started-p)))
                         "The channel and workspace opens use the same replacement host.")))))))
  nil)

(-> test-world-server-close-without-search-rebuild () null)
(defun test-world-server-close-without-search-rebuild ()
  "Test that retirement can be retried after a cleanup interruption without reading the archive."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore configuration))
     (world-server-tests/call-with-mux
      server
      (lambda (connection)
        (let* ((identifier   (world-client-open connection :directory (world-tests/workspace root "close-search")))
               (host         (world-server/find-host server identifier))
               (application  (world-host-application host))
               (conversation (application-conversation application))
               (lease        (application-conversation-lease application))
               (other        (world-client-open connection :directory (world-tests/workspace root "close-other")))
               (route        (world-mux-subscribe connection :channel-id other :topics '(:state)))
               (failure      (make-condition 'world-server-test-interruption))
               (original     (symbol-function 'conversation-lease-release))
               (map-records  (symbol-function 'conversation/map-storage-records-reverse))
               (retry-p      nil)
               (scans        0))
          (dotimes (index 128)
            (conversation-append-user-message conversation
                                              (format nil "~D ~A" index (make-string 1024 :initial-element #\x))))
          (unwind-protect
               (test-call-with-function-replacements
                (list (list 'conversation-lease-release
                            (lambda (candidate)
                              (when (and (eq candidate lease) (not retry-p)) (error failure))
                              (funcall original candidate)))
                      (list 'conversation/map-storage-records-reverse
                            (lambda (&rest arguments) (incf scans) (apply map-records arguments))))
                (lambda ()
                  (world-server-close server identifier)
                  (join-thread (world-host-thread host))
                  (test-assert (and (eq lease (application-conversation-lease application))
                                    (conversation-lease-held-p lease)
                                    (eq (world-host-state host) ':closing)
                                    (eq (world-host-failure host) failure))
                               "The host still owns the lease after the cleanup interruption.")
                  (test-assert (getf (world-mux-call connection ':state :channel-id other :route route) :workspace)
                               "The other channel can be read while retirement is pending.")
                  (setf retry-p t)
                  (world-server-close server identifier)
                  (test-assert (and (zerop scans)
                                    (not (conversation-lease-held-p lease))
                                    (eq (world-host-state host) ':retired))
                               "The host is retired without an archive scan.")))
            (world-mux-unsubscribe route)))))))
  nil)

(-> test-world-server-home-message () null)
(defun test-world-server-home-message ()
  "Test that a message in the home channel is recorded there and sent to the mentioned agents only."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests/persisted-conversation configuration "bfirst1" 1000)
     (world-tests/persisted-conversation configuration "bsecnd2" 2000)
     (let ((agent (nth-value 1 (world-tests/agents configuration))))
       (test-call-with-function-replacements
        (list (list 'world-message-notify (constantly nil)))
        (lambda ()
          (world-server-tests/call-with-mux
           server
           (lambda (connection)
             (let* ((home     (world-client-open connection :inbox-p t))
                    (lock     (make-lock "home events"))
                    (texts    nil)
                    (finished nil)
                    (messages (list "Remember the milk." (format nil "@~A check the build" (participant-name agent))))
                    (route    (world-mux-subscribe
                               connection :channel-id home :topics '(:state :transcript :work-finished)
                               :event-function
                               (lambda (event)
                                 (let ((data (getf (rest event) :data)))
                                   (with-lock-held (lock)
                                     (case (getf (rest event) :topic)
                                       (:transcript
                                        (dolist (record (getf data :records))
                                          (when (eq (getf record :kind) ':message)
                                            (push (getf (getf record :data) :text) texts))))
                                       (:work-finished
                                        (push (getf data :outcome) finished)))))))))
               (dolist (message messages)
                 (test-assert (eq ':admitted
                                  (getf (world-mux-call connection ':submit :route route :channel-id home
                                                        :fields (list :text message))
                                        :status))
                              "The home channel accepts the message."))
               (test-assert (task-tests/wait-until
                             (lambda ()
                               (with-lock-held (lock)
                                 (and (equal (reverse texts) messages) (equal finished '(:done :done)))))
                             10)
                            "Both messages appear in the home channel and are finished without a turn.")
               (let ((deliveries (world-inbox-deliveries configuration "bfirst1")))
                 (test-assert (and (= (length deliveries) 1)
                                   (eq (world-delivery-kind (first deliveries)) ':mention)
                                   (equal (world-delivery-text (first deliveries)) (second messages))
                                   (equal (world-delivery-source (first deliveries)) home)
                                   (null (world-inbox-deliveries configuration "bsecnd2")))
                              "Only the mentioned agent receives a copy."))
               (test-assert (zerop (world-person-unread configuration))
                            "Messages of the person are not unread.")
               (world-mux-unsubscribe route)))))))))
  nil)

(-> test-world-server-person-unread () null)
(defun test-world-server-person-unread ()
  "Test that only an interactive visit to the inbox clears unread notices in all channels."
  (world-server-tests/call
   (lambda (server configuration root)
     (world-tests/persisted-conversation configuration "bfirst1" 1000)
     (world-tests/persisted-conversation configuration "bsecnd2" 2000)
     (multiple-value-bind (human first-agent second-agent) (world-tests/agents configuration)
       (declare (ignore first-agent))
       (world-server-tests/call-with-mux
        server
        (lambda (connection)
          (let* ((inbox    (world-client-open connection :inbox-p t))
                 (first    (world-client-open connection :directory (world-tests/workspace root "unread-a")))
                 (topics   '(:state :transcript :evaluation))
                 (messages (loop for color in '("green" "red")
                                 collect (format nil "@~A the build is ~A" (participant-name human) color))))
            (flet ((unread (id)
                     (application-world-inbox-unread
                      (world-channel-target-application (world-server-channel-target server id))))

                   (texts (records)
                     (loop for record in records
                           when (eq (getf record :kind) ':message) collect (getf (getf record :data) :text))))
              (let ((watch  (world-mux-subscribe connection :channel-id inbox :topics topics :fields '(:watches-p t)))
                    (reader (world-mux-subscribe connection :channel-id inbox :topics '(:transcript))))
                (dolist (message messages)
                  (world-message-send configuration :sender  (participant-identifier second-agent)
                                                    :channel "bsecnd2"
                                                    :text    message))
                (test-assert (= 2 (unread first) (world-person-unread configuration))
                             "Watching the inbox and following the transcript leave both messages unread.")
                (world-mux-unsubscribe watch)
                (world-mux-unsubscribe reader))
              (let ((second (world-client-open connection :directory (world-tests/workspace root "unread-b")))
                    (lock   (make-lock "inbox events"))
                    (live   nil)
                    (count  nil))
                (multiple-value-bind (active cut)
                    (world-mux-subscribe
                     connection :channel-id second :topics topics
                     :event-function (lambda (event)
                                       (when (eq (getf (rest event) :topic) ':state)
                                         (with-lock-held (lock)
                                           (setf count (getf (getf (rest event) :data) :inbox-unread))))))
                  (test-assert (= 2 (getf (getf (getf cut :snapshot) :state) :inbox-unread))
                               "The first modeline in a new channel includes both unread notices.")
                  (let ((route (world-mux-subscribe
                                connection :channel-id inbox :topics topics
                                :event-function (lambda (event)
                                                  (when (eq (getf (rest event) :topic) ':transcript)
                                                    (with-lock-held (lock)
                                                      (let ((records (getf (getf (rest event) :data) :records)))
                                                        (setf live (append live (texts records))))))))))
                    (test-assert (task-tests/wait-until
                                  (lambda ()
                                    (with-lock-held (lock)
                                      (and (eql count 0) (equal messages live))))
                                  10)
                                 "Opening the inbox shows both notices and clears the other modeline.")
                    (test-assert (= 0 (unread first) (unread second) (world-person-unread configuration))
                                 "Both channels reflect the settled notices.")
                    (world-mux-unsubscribe route))
                  (multiple-value-bind (reopened snapshot)
                      (world-mux-subscribe connection :channel-id inbox :topics (cons ':history topics))
                    (test-assert (equal messages (texts (getf (getf (getf snapshot :snapshot) :history) :records)))
                                 "The inbox contains each notice once after reopening.")
                    (world-mux-unsubscribe reopened))
                  (world-mux-unsubscribe active))))))
        :capabilities '(:evaluation)))))
  nil)

(-> world-server-tests/resume-open (world-server string) null)
(defun world-server-tests/resume-open (server workspace)
  "Test that a client can recover the receipt if the connection closes before the open reply."
  (let* ((locator    (world-server-locator server))
         (resumption (make-world-mux-resumption))
         (connection (world-mux-connect locator :resumption resumption))
         (scope      (getf (world-mux-connection-hello connection) :operation-scope))
         (settle     (symbol-function 'autolith-protocol::world-mux--settle-server))
         (settled    (sb-thread:make-semaphore))
         (release    (sb-thread:make-semaphore))
         (peer       nil)
         (opened     nil))
    (unwind-protect
         (test-call-with-function-replacements
          (list (list 'autolith-protocol::world-mux--settle-server
                      (lambda (wire handle outcome)
                        (funcall settle wire handle outcome)
                        (when (and handle (not peer))
                          (setf peer wire opened (getf outcome :result))
                          (sb-thread:signal-semaphore settled)
                          (sb-thread:wait-on-semaphore release))
                        nil)))
          (lambda ()
            (let* ((ticket (world-mux-begin-call connection ':open :fields (list :directory workspace)))
                   (id     (world-mux-ticket-operation-id ticket)))
              (sb-thread:wait-on-semaphore settled)
              ;; Issue another ID. The server cannot admit a pause without a channel.
              (let ((pause (world-mux-begin-call connection ':pause)))
                (test-assert (handler-case (progn (world-mux-await-call connection pause) nil)
                               (world-mux-request-error (condition)
                                 (eq (world-mux-request-error-code condition) ':invalid-arguments)))
                             "The second operation was refused before admission.")
                (autolith-protocol::world-mux--stop peer ':disconnected)
                (test-assert (handler-case (progn (world-mux-await-call connection ticket) nil)
                               (world-mux-interrupted (condition)
                                 (and (equal id (world-mux-interrupted-operation-id condition)))))
                             "The interrupted open has an operation ID and no checkpoint transition.")
                (world-mux-await-closed connection)
                (test-assert (handler-case (world-mux-close (world-mux-connect locator :resumption resumption))
                               (world-mux-request-error (condition)
                                 (eq (world-mux-request-error-code condition) ':busy)))
                             "The scope is busy until the server releases the old connection.")
                (sb-thread:signal-semaphore release)
                (world-mux-await-closed peer)
                (let ((other (copy-list locator)))
                  (setf (getf other :server-id) "another-world")
                  (test-assert (handler-case (world-mux-close (world-mux-connect other :resumption resumption))
                                 (world-mux-request-error (condition)
                                   (eq (world-mux-request-error-code condition) ':invalid-arguments)))
                               "Resumption was rejected for a different world."))
                (setf connection (world-mux-connect locator :resumption resumption))
                (let* ((hello   (world-mux-connection-hello connection))
                       (receipt (world-mux-call connection ':operation-status :fields (list :operation-id id)))
                       (next    (world-mux-begin-call connection ':park :channel-id (getf opened :channel-id))))
                  (test-assert (and (equal (getf hello :operation-scope) scope)
                                    (eq (getf receipt :status) ':settled) opened
                                    (equal (getf (getf receipt :outcome) :result) opened))
                               "The client recovered the original scope and receipt.")
                  (test-assert (and (not (equal (world-mux-ticket-operation-id next)
                                                (world-mux-ticket-operation-id pause)))
                                    (getf (world-mux-await-call connection next) :closed-p))
                               "The next mutation uses a new ID even if the previous one was never admitted."))))))
      (sb-thread:signal-semaphore release)
      (world-mux-close connection)))
  nil)

(-> test-world-server-open-receipt-after-disconnect () null)
(defun test-world-server-open-receipt-after-disconnect ()
  "Test that clients can recover open receipts after a disconnect."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore configuration))
     (world-server-tests/resume-open server (world-workspace-name (world-tests/workspace root "resume")))))
  nil)

(-> test-world-client-startup-reuses-world () null)
(defun test-world-client-startup-reuses-world ()
  "Test that a start request joins the running world through its locator."
  (with-test-configuration (configuration)
    (let ((locator     '(:host "127.0.0.1" :port 12345 :server-id "world" :launch-id "fixture-launch"))
          (connection  (list :connection))
          (running-p   nil)
          (launches    0)
          (connections nil))
      (world-startup-publish-endpoint configuration locator)
      (test-call-with-function-replacements
       (list (list 'world-server-running-p (lambda (candidate)
                                             (declare (ignore candidate))
                                             running-p))
             (list 'world-mux-connect
                   (lambda (address &key capabilities)
                     (push (list address capabilities) connections)
                     connection))
             (list 'world-startup-spawn-fresh
                   (lambda (candidate &rest arguments)
                     (declare (ignore candidate arguments))
                     (incf launches)
                     locator)))
       (lambda ()
         (test-assert (null (world-startup-connect configuration))
                      "A connection without a start request ignores a stale locator.")
         (setf running-p t)
         (test-assert (eq (world-startup-connect configuration :start-p t :capabilities '(:approvals))
                          connection)
                      "A start request connects to the running world.")))
      (test-assert (and (zerop launches) (equal connections (list (list locator '(:approvals)))))
                   "Only the running locator is used, with the requested capabilities.")))
  nil)

(-> test-world-client-switch-navigates () null)
(defun test-world-client-switch-navigates ()
  "Test that a switch commits on acknowledgment and restores the source on failure."
  (with-test-configuration (configuration)
    (dolist (outcome '(:attached :open-refused :open-cancelled :attach-refused :attach-cancelled :source-lost))
      (let* ((connection  (list :connection))
             (panel       (world-sidebar-create (constantly nil)))
             (screen      (world-terminal-screen-create
                           :terminal (make-instance 'recording-terminal :columns 80 :rows 24) :panel panel))
             (launch      '(:model "other"))
             (input       '(:payload "continue"))
             (exit        '(:status 77 :message "Channel closed."))
             (opens       nil)
             (attachments nil)
             (parks       nil)
             (lifecycle   nil)
             (reports     nil)
             (target-p    (eq outcome ':attached))
             (started-p   (not (null (member outcome '(:attach-cancelled :source-lost))))))
        (test-assert
         (eql
          (catch 'client-exit
            (test-call-with-function-replacements
             (list
              (list 'world-startup-connect
                    (lambda (candidate &key start-p permission-mode immutable-p capabilities)
                      (declare (ignore immutable-p capabilities))
                      (test-assert (and (eq candidate configuration) start-p (eq permission-mode ':full-access))
                                   "The terminal asks to start or join the world.")
                      (push ':connect lifecycle)
                      connection))
              (list 'world-client-sidebar
                    (lambda (candidate)
                      (test-assert (eq candidate connection) "The sidebar uses the terminal's connection.")
                      (values panel nil)))
              (list 'world-terminal-client-screen-create (constantly screen))
              (list 'world-terminal-screen-show-loading (constantly nil))
              (list 'terminal/terminal-mode-or-nil (constantly nil))
              (list 'main/call-with-channel-wait
                    (lambda (candidate function &key startup-p)
                      (declare (ignore candidate startup-p))
                      (funcall function)))
              (list 'world-client-open
                    (lambda (candidate &rest arguments)
                      (push (cons candidate arguments) opens)
                      (if (getf arguments :switch-p)
                          (case outcome
                            (:open-refused
                             (world-mux-reject ':unavailable "Target cannot open."))
                            (:open-cancelled
                             (error 'world-terminal-client-cancelled :operation ':switch :message "Cancelled."))
                            (otherwise
                             (values "bsecnd2" started-p "target-epoch")))
                          (values "bfirst1" nil "source-epoch"))))
              (list 'main/attach-world-channel
                    (lambda (candidate identifier mode &key screen notice client-version attached-function
                                                         wait-p initial-input update-notice incarnation)
                      (declare (ignore screen update-notice))
                      (push (list candidate identifier incarnation wait-p initial-input client-version) attachments)
                      (test-assert (eq mode ':control) "The terminal keeps its attachment mode.")
                      (cond
                        ((null (rest attachments))
                         (funcall attached-function)
                         (list :switch :session-id "bsecnd2" :initial-input input))
                        ((string= identifier "bsecnd2")
                         (test-assert (equal (world-sidebar-current panel) "bfirst1")
                                      "An unacknowledged target does not replace the source in the sidebar.")
                         (case outcome
                           (:attached
                            (funcall attached-function)
                            exit)
                           (:attach-cancelled
                            (error 'world-terminal-client-cancelled :operation ':switch :message "Cancelled."))
                           (otherwise
                            (world-mux-reject ':unavailable "Target cannot attach."))))
                        (t
                         (test-assert notice "The restored source has a switch failure notice.")
                         (when (eq outcome ':source-lost)
                           (world-mux-reject ':unavailable "Source cannot attach."))
                         (funcall attached-function)
                         exit))))
              (list 'world-mux-call
                    (lambda (candidate method &key channel-id)
                      (push (list candidate method channel-id) parks)))
              (list 'world-terminal-client-screen-release
                    (lambda (candidate)
                      (push (cons ':release candidate) lifecycle)
                      nil))
              (list 'world-mux-close
                    (lambda (candidate)
                      (push (cons ':close candidate) lifecycle)
                      nil))
              (list 'world-sidebar-stop
                    (lambda (candidate)
                      (push (cons ':stop candidate) lifecycle)
                      nil))
              (list 'world-terminal-relay-exit
                    (lambda (fields mode &key session-id)
                      (push (list session-id mode fields) reports)
                      (push ':report lifecycle)
                      (throw 'client-exit (getf fields :status)))))
             (lambda ()
               (main/run-world-client configuration :permission-mode ':full-access :launch launch))))
          (if (eq outcome ':source-lost) 1 77))
         "The terminal relays the exit status.")
        (destructuring-bind ((initial-connection &rest initial) (switch-connection &rest switch)) (reverse opens)
          (test-assert (and (eq initial-connection connection) (eq switch-connection connection)
                            (equal (getf initial :launch) launch)
                            (getf switch :switch-p)
                            (equal (getf switch :channel) "bsecnd2")
                            (null (getf switch :launch)))
                       "The switch opens the target on the same connection without the initial launch options."))
        (test-assert
         (and (every (lambda (attachment) (eq (first attachment) connection)) attachments)
              (equal (mapcar #'rest (reverse attachments))
                     (append (list (list "bfirst1" "source-epoch" nil nil *autolith-version*))
                             (unless (member outcome '(:open-refused :open-cancelled))
                               (list (list "bsecnd2" "target-epoch" t input nil)))
                             (unless target-p
                               '(("bfirst1" "source-epoch" nil nil nil))))))
         "Every attachment uses the original connection and the incarnation for the requested channel.")
        (test-assert (equal parks (when started-p (list (list connection ':park "bsecnd2"))))
                     "The terminal only parks a target that it started and failed to attach.")
        (destructuring-bind ((session-id mode fields)) reports
          (test-assert (and (eq mode ':control)
                            (case outcome
                              (:source-lost
                               (and (null session-id) (eql (getf fields :status) 1)))
                              (otherwise
                               (and (equal session-id (if target-p "bsecnd2" "bfirst1")) (equal fields exit)))))
                       "Report the final attachment's exit, or status 1 without a channel ID if the source is lost."))
        (test-assert (equal (reverse lifecycle)
                            (list ':connect (cons ':release screen) (cons ':close connection) (cons ':stop panel) ':report))
                     "The terminal releases the screen, connection, and sidebar before it reports its exit."))))
  nil)

(-> test-world-client-switch-wait () null)
(defun test-world-client-switch-wait ()
  "Test completion, resize, cancellation and ordered input handoff at a switch wait."
  (dolist (mode '(:finish :resize :cancel :interrupt :late-cancel :primary-failure :pump-failure :retired-key))
    (let* ((terminal                    (make-instance 'recording-terminal :columns 80 :rows 24))
           (screen                      (world-terminal-screen-create :terminal terminal))
           (interrupt                   (symbol-function 'interrupt-thread))
           (wait                        (symbol-function 'condition-wait))
           (notify                      (symbol-function 'condition-notify))
           (waiting                     (sb-thread:make-semaphore))
           (resized                     (sb-thread:make-semaphore))
           (queued                      (sb-thread:make-semaphore))
           (retired                     (sb-thread:make-semaphore))
           (primary                     (make-condition 'simple-error :format-control "Open failed."))
           (paints 0) (released-p nil) (cleaned-p nil) (late-resize-p nil)
           (resize nil) (deferred nil) (result nil)
           (physical-rows               31)
           (*terminal-resize-pending-p* nil))
      (test-call-with-function-replacements
       (list
        (list 'platform-watch-terminal-resize
                (lambda (platform function)
                  (declare (ignore platform))
                  (setf resize function)
                  ':watch))
        (list 'condition-wait
              (lambda (changed lock &key timeout)
                (if (and (member mode '(:finish :resize)) (eql timeout 0.025))
                    (progn
                      (sb-thread:signal-semaphore waiting)
                      (funcall wait changed lock))
                    (funcall wait changed lock :timeout timeout))))
        (list 'condition-notify
              (lambda (changed)
                (when (eq mode ':retired-key)
                  (sb-thread:signal-semaphore retired))
                (funcall notify changed)))
        (list 'terminal-current-size (lambda () (values physical-rows 92)))
        (list 'world-terminal-screen-resized
              (lambda (candidate)
                (declare (ignore candidate))
                (sb-thread:signal-semaphore resized)
                nil))
        (list 'platform-unwatch-terminal-resize
               (lambda (platform token)
                 (declare (ignore platform token))
                 (when (eq mode ':finish)
                   (funcall resize)
                   (setf late-resize-p *terminal-resize-pending-p*))
                 (setf released-p t)))
        (list 'world-terminal-screen-tick
              (lambda (candidate)
                (declare (ignore candidate))
                (incf paints)
                (when (and (eq mode ':pump-failure) (= paints 2))
                  (error "Injected terminal pump failure."))))
        (list 'clinedi:terminal-try-read-event
              (lambda (candidate)
                (declare (ignore candidate))
               (cond
                 ((eq mode ':retired-key)
                  (sb-thread:signal-semaphore waiting)
                  (sb-thread:wait-on-semaphore retired)
                  (values ':escape t))
                 ((and (eq mode ':cancel) (= paints 1))
                  (values '(:insert "before Escape") t))
                 ((and (member mode '(:cancel :interrupt :late-cancel :primary-failure)) (>= paints 2))
                  (values (if (eq mode ':interrupt) ':interrupt ':escape) t))
                 (t
                  (values nil nil)))))
        (list 'interrupt-thread
              (lambda (thread function &rest arguments)
                  (if (member mode '(:late-cancel :primary-failure))
                      (progn
                        (setf deferred function)
                        (sb-thread:signal-semaphore queued))
                    (apply interrupt thread function arguments)))))
       (lambda ()
         (setf result
               (handler-case
                   (sb-sys:with-deadline (:seconds 1)
                     (multiple-value-list
                      (main/call-with-channel-wait
                       screen
                       (lambda ()
                         (unwind-protect
                              (progn
                                (case mode
                                  ((:finish :retired-key)
                                   (sb-thread:wait-on-semaphore waiting))
                                  (:resize
                                   (sb-thread:wait-on-semaphore waiting)
                                   (funcall resize)
                                   (sb-thread:wait-on-semaphore resized)
                                   (sb-thread:wait-on-semaphore waiting))
                                  ((:late-cancel :primary-failure)
                                   (sb-thread:wait-on-semaphore queued)
                                   (when (eq mode ':primary-failure)
                                     (error primary)))
                                  (otherwise
                                   (loop until (or (>= paints 3)
                                                   (funcall *world-terminal-client-cancellation*))
                                         do (sleep 0.01))))
                                (values ':ready t))
                          (setf cleaned-p t))))))
                  (world-terminal-client-cancelled () ':cancelled)
                  (simple-error (condition) (if (eq condition primary) ':primary-failed ':pump-failed))))
         (when deferred (funcall deferred))
         (when (eq mode ':resize)
           (test-assert (and (= (terminal-rows terminal) 31) (= (terminal-columns terminal) 92))
                        "Resize wakes the pump without a readiness tick")
           ;; No callback ran in the gap between watches.
           (setf physical-rows 32)
           (test-assert
            (main/call-with-channel-wait screen
              (lambda ()
                (sb-thread:wait-on-semaphore resized :timeout 1)))
            "The next wait notices a size change that arrived without a watch")
           (test-assert (= (terminal-rows terminal) 32)
                        "The new wait uses the measured terminal height"))))
      (test-assert (and released-p cleaned-p)
                   "request and resize-watch cleanup complete before return")
      (when (eq mode ':finish)
        (test-assert late-resize-p "A resize during unwatch requests remeasurement by the next owner"))
      (when (eq mode ':cancel)
        (test-assert (equal (world-terminal-screen-read-event screen) '(:insert "before Escape"))
                     "Cancelling the switch keeps the preceding text for the returning reader"))
      (when (eq mode ':retired-key)
        (test-assert (and (world-terminal-screen-input-ready-p screen)
                          (eq (world-terminal-screen-read-event screen) ':escape))
                     "Escape read after wait retirement goes to the ordinary reader"))
      (test-assert (equal result (case mode
                                  ((:finish :resize :retired-key)
                                   '(:ready t))
                                  (:pump-failure
                                   ':pump-failed)
                                  (:primary-failure
                                   ':primary-failed)
                                  (otherwise
                                   ':cancelled)))
                   "completion, cancellation and terminal failure settle the wait once")))
  (let* ((terminal                                (stream-terminal-create
                                                   :input-stream (make-string-input-stream (format nil "~C[D~Ctwo~%lines" #\Escape (code-char 22)))
                                                   :output-stream (make-broadcast-stream) :input-file-descriptor -1))
         (screen                                  (world-terminal-screen-create :terminal terminal))
         (pane                                    (pane-terminal-create screen))
         (*terminal-control-v-paste-idle-seconds* 0))
    (setf (terminal-interactive-p terminal) t)
    (world-terminal-screen-buffer-input screen)
    (world-terminal-screen-buffer-input screen)
    (world-terminal-screen-buffer-input screen)
    (test-assert (and (terminal-input-ready-p pane) (eq (terminal-read-event pane) ':left)
                      (terminal-input-ready-p pane)
                      (equal (terminal-read-event pane) (list ':paste (format nil "two~%lines"))))
                 "The modal reader gets the decoded key, then resumes the application's deferred Ctrl-V paste")
    (test-assert (eq (handler-case
                         (sb-sys:with-deadline (:seconds 1)
                           (main/call-with-channel-wait screen (lambda () (sleep 2))))
                       (world-terminal-client-cancelled () ':cancelled))
                     ':cancelled)
                 "Physical stream end cancels an active wait")
    (test-assert (and (terminal-input-ready-p pane) (eq (terminal-read-event pane) ':stream-end)
                      (not (terminal-input-ready-p pane)))
                 "The wait passes physical stream end to the ordinary reader once"))
  (dolist (limit '(:events :characters))
    (let* ((terminal                                     (make-instance 'scripted-terminal :columns 80 :rows 24))
           (screen                                       (world-terminal-screen-create :terminal terminal))
           (events                                       '((:insert "ab") (:insert "cd") :submit))
           (*world-terminal-screen-wait-event-limit*     (if (eq limit ':events) 2 256))
           (*world-terminal-screen-wait-character-limit* (if (eq limit ':characters) 3 1000000)))
      (setf (scripted-terminal-events terminal) (copy-list events))
      (test-call-with-function-replacements
       (list (list 'clinedi:terminal-try-read-event (lambda (candidate) (values (terminal-read-event candidate) t))))
       (lambda ()
         (dotimes (attempt 3)
           (world-terminal-screen-buffer-input screen))))
      (test-assert (and (equal (scripted-terminal-events terminal) '(:submit))
                        (equal (loop repeat 3 collect (world-terminal-screen-read-event screen)) events))
                   "Both switch queue limits stop reads, including after a text event crosses the character threshold")))
  nil)

(-> test-world-client-startup-wait () null)
(defun test-world-client-startup-wait ()
  "Test that one startup reader drains input through partial reports and hands off in order."
  (dolist (ending '(nil :interrupt :detach :stream-end :open-failure))
    (let* ((terminal                                     (make-instance 'scripted-terminal :columns 80 :rows 24))
           (screen                                       (world-terminal-screen-create :terminal terminal))
           (owner                                        (current-thread))
           (waiting                                      (sb-thread:make-semaphore))
           (reading                                      (sb-thread:make-semaphore))
           (proceed                                      (sb-thread:make-semaphore))
           (retired                                      (sb-thread:make-semaphore))
           (failure                                      (make-condition 'simple-error :format-control "Injected open failure."))
           (queued                                       `((:insert "abcdef") :escape (:paste ,(format nil "one~%two")) (:insert "last")))
           (events                                       (copy-list queued))
           (reader                                       nil)
           (attempts                                     0)
           (result                                       nil)
           (*world-terminal-screen-wait-event-limit*     2)
           (*world-terminal-screen-wait-character-limit* 4)
           (*terminal-resize-pending-p*                  nil))
      (test-call-with-function-replacements
       (list
        (list 'platform-watch-terminal-resize (constantly t))
        (list 'platform-unwatch-terminal-resize
              (lambda (platform watch)
                (declare (ignore platform watch))
                (test-assert (and reader (not (sb-thread:thread-alive-p reader)))
                             "The resize watch is released after the input reader joins")))
        (list 'terminal-current-size (lambda () (values 24 80)))
        (list 'condition-notify
              (let ((notify (symbol-function 'condition-notify)))
                (lambda (condition)
                  (when (eq owner (current-thread))
                    (sb-thread:signal-semaphore retired))
                  (funcall notify condition))))
        (list 'clinedi:terminal-try-read-event
              (lambda (candidate &key resumable-p)
                (test-assert (and (eq terminal candidate) resumable-p
                                  (not (eq owner (current-thread)))
                                  (or (null reader) (eq reader (current-thread))))
                             "Only the same startup pump reads with resumable decoding")
                (setf reader (current-thread))
                (cond
                  (events
                   (values (pop events) t))
                  ((= 1 (incf attempts))
                   (sb-thread:signal-semaphore waiting)
                   (values nil nil))
                  ((= attempts 2)
                   (sb-thread:signal-semaphore reading)
                   (sb-thread:wait-on-semaphore proceed)
                   (case ending
                     ((:interrupt :detach :stream-end)
                      (values ending t))
                     (otherwise
                      (sb-thread:wait-on-semaphore retired)
                      (values :escape t))))
                  (t
                   (values nil nil))))))
       (lambda ()
         (setf result
               (handler-case
                   (sb-sys:with-deadline (:seconds 2)
                     (main/call-with-channel-wait
                      screen
                      (lambda ()
                        (sb-thread:wait-on-semaphore waiting)
                        (sb-thread:wait-on-semaphore reading)
                        (sb-thread:signal-semaphore proceed)
                        (case ending
                          ((:interrupt :detach :stream-end)
                           (sb-thread:wait-on-semaphore retired))
                          (:open-failure
                           (error failure))
                          (otherwise
                           ':opened)))
                      :startup-p t))
                 (world-terminal-client-cancelled (condition)
                   (autolith-protocol:world-terminal-error-operation condition))
                 (simple-error (condition)
                   (if (eq condition failure) ':failed (error condition)))))))
      (test-assert (eq result (case ending
                               ((:interrupt :detach :stream-end)
                                ':open)
                               (:open-failure
                                ':failed)
                               (otherwise
                                ':opened)))
                   "Startup cancellation or failure returns after joining the pump")
      (test-assert (equal (loop repeat (length queued) collect (world-terminal-screen-read-event screen)) queued)
                   "Initial typing, Escape and paste cross both switch bounds in FIFO order")
      (case ending
        (:stream-end
         (test-assert (eq ':stream-end (world-terminal-screen-read-event screen))
                      "Physical EOF reaches the next reader"))
        ((nil :open-failure)
         (test-assert (eq ':escape (world-terminal-screen-read-event screen))
                      "The key already in flight at retirement reaches the next reader")))))
  nil)

(defclass startup-report-input (trivial-gray-streams:fundamental-character-input-stream)
  ((characters :initform nil :accessor startup-report-input-characters
               :documentation "The unread characters of the current input packet."))
  (:documentation "A nonblocking input stream that pauses between test packets."))

(defmethod trivial-gray-streams:stream-read-char-no-hang ((stream startup-report-input))
  "Return the next character, or NIL between packets."
  (pop (startup-report-input-characters stream)))

(defmethod trivial-gray-streams:stream-read-char ((stream startup-report-input))
  "Return the next character, or EOF if the ordinary reader reaches the end of the fixture."
  (or (trivial-gray-streams:stream-read-char-no-hang stream) ':eof))

(defmethod trivial-gray-streams:stream-listen ((stream startup-report-input))
  "Return true when a character is available in the current packet."
  (not (null (startup-report-input-characters stream))))

(defmethod trivial-gray-streams:stream-unread-char ((stream startup-report-input) character)
  "Return CHARACTER to the input packet."
  (push character (startup-report-input-characters stream))
  nil)

(-> test-world-client-startup-reports () null)
(defun test-world-client-startup-reports ()
  "Test that the joined startup reader advances split terminal reports and handles client exit."
  (dolist (outcome '(:active :unreported :unknown :unconfirmed :unsupported :interrupt :detach))
    (let* ((input                       (make-instance 'startup-report-input))
           (output                      (make-string-output-stream))
           (terminal                    (stream-terminal-create :input-stream input :output-stream output :input-file-descriptor -1))
           (screen                      (world-terminal-screen-create :terminal terminal))
           (drained                     (sb-thread:make-semaphore))
           (reader                      (symbol-function 'clinedi:terminal-try-read-event))
           (restored                    nil)
           (*terminal-resize-pending-p* nil)
           (*error-output*              (make-string-output-stream)))
      (let ((packets
              (case outcome
                ((:interrupt :detach)
                 (list (format nil "~C[?62" #\Escape)
                       (format nil ";4c~C" (code-char (if (eq outcome ':interrupt) 3 26)))))
                (:unreported
                 (list (format nil "~C[?62;4c~C[?62;4c~C[D" #\Escape #\Escape #\Escape)))
                (:unknown
                 (list (format nil "~C[?62;4c~C[?1049;0$y~C[?62;4c~C[D" #\Escape #\Escape #\Escape #\Escape)))
                (otherwise
                 (list (format nil "~C[?62" #\Escape) ";4c"
                       (format nil "~C[?1049;" #\Escape)
                       (format nil "~D$y~C[?62;4c" (if (eq outcome ':unsupported) 4 2) #\Escape)
                       (if (eq outcome ':unconfirmed)
                           (format nil "~C[?62;4c~C[D" #\Escape #\Escape)
                           (format nil "~C[?1049;1$y~C[?62;4c~C[D" #\Escape #\Escape #\Escape))))))
            (active-p (not (member outcome '(:unsupported :interrupt :detach)))))
        (test-call-with-function-replacements
         (list (list 'clinedi:terminal-capture-input-mode (constantly ':native))
               (list 'clinedi:terminal-activate-input-mode (constantly nil))
               (list 'clinedi:terminal-restore-input-mode
                     (lambda (candidate mode)
                       (setf restored (and (eq candidate terminal) (eq mode ':native)))))
               (list 'platform-watch-terminal-resize (constantly nil))
               (list 'clinedi:terminal-try-read-event
                     (lambda (candidate &key resumable-p)
                       (multiple-value-bind (event advanced-p) (funcall reader candidate :resumable-p resumable-p)
                         (unless advanced-p
                           (if packets
                               (setf (startup-report-input-characters input) (coerce (pop packets) 'list))
                               (sb-thread:signal-semaphore drained)))
                         (values event advanced-p)))))
         (lambda ()
           (unwind-protect
                (progn
                  (test-assert
                   (eq (handler-case
                           (sb-sys:with-deadline (:seconds 2)
                             (main/call-with-channel-loading
                              screen "Opening channel"
                              (lambda (progress)
                                (funcall progress 4 "Waiting for channel")
                                (sb-thread:wait-on-semaphore drained)
                                ':active)
                              :start-p t :boot-p t))
                         (terminal-fullscreen-unavailable () ':unsupported)
                         (world-terminal-client-cancelled () ':open))
                       (case outcome
                         ((:interrupt :detach)
                          ':open)
                         (:unsupported
                          ':unsupported)
                         (otherwise
                          ':active)))
                   (format nil "The decoder handles startup outcome ~A" outcome))
                 (when active-p
                   (test-assert (eq (world-terminal-screen-read-event screen) ':left)
                               "The ordinary reader receives the key queued during acquisition")))
             (world-terminal-screen-close screen))
           (let ((text (get-output-stream-string output)))
             (test-assert (and restored (not (terminal-started-p terminal))
                               (eq active-p (not (null (search "Waiting for channel" text))))
                               (eq active-p (not (null (search (alternate-screen-leave-sequence) text)))))
                          "The client paints and restores each acquired screen")))))))
  nil)

(-> test-conversation-maintenance-admission-probe () null)
(defun test-conversation-maintenance-admission-probe ()
  "Test that only stored conversations with a damaged input index start a repair."
  (with-test-configuration (configuration)
    (dolist (case '((nil nil nil) (nil t nil) (t nil nil) (t t t)))
      (destructuring-bind (persisted-p input-pending-p expected-job-p) case
        (let* ((conversation (conversation-create configuration))
               (application  (make-instance 'application :configuration configuration :conversation conversation))
               (runs         0))
          (when persisted-p (conversation-append-user-message conversation "persisted admission fixture"))
          (setf (conversation-input-history-repair-pending-p conversation) input-pending-p)
          (unwind-protect
               (let ((job (application-conversation-maintenance-start
                           application
                           :run-function (lambda (candidate &key check-function)
                                           (declare (ignore candidate)) (incf runs) (funcall check-function)
                                           (list :input-complete-p t)))))
                 (if expected-job-p
                     (test-assert (and job (eq (getf (job-await job :timeout-seconds 3) :state) ':completed)
                                       (= runs 1))
                                  "a damaged input index of a stored conversation is repaired by one job")
                     (test-assert (and (null job) (null (application-conversation-maintenance-pool application))
                                       (zerop runs))
                                  "no job starts for a new conversation or a valid index")))
            (application-conversation-maintenance-stop application))))))
  nil)

(-> test-application-conversation-maintenance () null)
(defun test-application-conversation-maintenance ()
  "Exercise nonblocking admission and retained shutdown ownership."
  (with-test-configuration (configuration)
   (dolist (scenario '(:close :complete))
     (let* ((conversation (conversation-create configuration))
            (lease
             (conversation-lease-acquire configuration
                                         (conversation-identifier
                                          conversation)))
            (application
             (make-instance 'application :configuration configuration
                            :conversation conversation :conversation-lease
                            lease))
            (ready        (sb-thread:make-semaphore))
            (gate         (sb-thread:make-semaphore)))
       (conversation-append-user-message conversation "pending repair fixture")
       (setf (conversation-input-history-repair-pending-p conversation) t)
       (unwind-protect
           (let* ((job
                   (application-conversation-maintenance-start application
                    :run-function
                    (lambda (candidate &key check-function)
                      (test-assert (eq candidate conversation)
                       "maintenance owns the admitted conversation")
                      (sb-thread:signal-semaphore ready)
                      (sb-thread:wait-on-semaphore gate)
                      (funcall check-function)
                      '(:input-complete-p t))))
                  (pool
                   (application-conversation-maintenance-pool application)))
             (test-assert (sb-thread:wait-on-semaphore ready :timeout 3)
              "the managed job starts without blocking its caller")
             (test-assert
              (and
               (eq job
                   (application-conversation-maintenance-start application))
               (member
                (getf (application-conversation-maintenance-status application)
                      :state)
                '(:running :aborted)))
              "repeated admission returns one queryable job while archive work is blocked")
             (case scenario
               (:close
                (let ((close (symbol-function 'job-pool-close)))
                  (test-call-with-function-replacements
                   (list
                    (list 'job-pool-close
                          (lambda (candidate)
                            (if (eq candidate pool)
                                nil
                                (funcall close candidate)))))
                   (lambda ()
                     (test-assert
                      (handler-case
                       (progn
                        (application-release-conversation-lease application)
                        nil)
                       (conversation-maintenance-stop-error nil t))
                      "unfinished managed shutdown refuses actual lease release")
                     (test-assert
                      (and
                       (eq pool
                           (application-conversation-maintenance-pool
                            application))
                       (eq lease (application-conversation-lease application))
                       (conversation-lease-held-p lease))
                      "a failed join retains the pool and actual owned lease for retry"))))
                (application-release-conversation-lease application)
                (test-assert
                 (and (eq (getf (job-snapshot job) :state) ':aborted)
                      (null
                       (application-conversation-maintenance-pool application))
                      (not (conversation-lease-held-p lease)))
                 "retry cancels and joins archive work before releasing ownership"))
               (:complete
                (sb-thread:signal-semaphore gate)
                (test-assert
                 (eq (getf (job-await job :timeout-seconds 3) :state)
                     ':completed)
                 "the managed job publishes its repair result")
                (application-conversation-maintenance-stop application)
                (test-assert
                 (and (conversation-lease-held-p lease)
                      (null
                       (application-conversation-maintenance-start
                        application)))
                 "a stop closes its pool, retains the lease and prevents an accidental restart"))))
         (application-release-conversation-lease application)))))
  nil)

(-> test-world-client-refusal-ends-start () null)
(defun test-world-client-refusal-ends-start ()
  "Test that terminal startup propagates refusal, connection failure and launch failure."
  (with-test-configuration (configuration)
    (dolist (stage '(:open :connect :spawn))
      (let* ((connection (list :connection))
             (screen     (world-terminal-screen-create
                          :terminal (stream-terminal-create :input-stream  (make-string-input-stream "")
                                                            :output-stream (make-broadcast-stream))))
             (closed     nil)
             (failure    (ecase stage
                           (:open
                            (make-condition 'world-mux-request-error :code  ':not-found
                                                                   :message "The requested channel does not exist."))
                           (:connect
                            (make-condition 'world-terminal-error :operation ':connect
                                                                 :message    "The world endpoint closed during negotiation."))
                           (:spawn
                            (make-condition 'world-terminal-error :operation ':spawn
                                                                 :message    "The world server ended before publishing an endpoint.")))))
        (test-call-with-function-replacements
         (list (list 'world-startup-connect
                     (lambda (candidate &key start-p permission-mode immutable-p capabilities)
                       (declare (ignore candidate permission-mode immutable-p capabilities))
                       (test-assert start-p "A terminal start requests a running world.")
                       (unless (eq stage ':open) (error failure))
                       connection))
               (list 'world-client-sidebar (constantly nil))
               (list 'world-terminal-client-screen-create (constantly screen))
               (list 'world-terminal-screen-show-loading (constantly nil))
               (list 'terminal/terminal-mode-or-nil (constantly nil))
               (list 'world-terminal-client-screen-release (constantly nil))
               (list 'world-mux-close (lambda (candidate) (setf closed candidate) nil))
               (list 'world-client-open
                     (lambda (candidate &rest arguments)
                       (declare (ignore arguments))
                       (test-assert (eq candidate connection) "Open uses the connected world.")
                       (error failure)))
               (list 'main/attach-world-channel
                     (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (test-assert nil "A failed start cannot attach a channel."))))
         (lambda ()
           (test-assert (eq failure (handler-case (progn (main/run-world-client configuration) nil)
                                      (world-protocol-error (condition) condition)))
                        "The terminal start reports the original failure.")))
        (test-assert (eq closed (when (eq stage ':open) connection))
                     "A refusal closes the connection that was opened for the start."))))
  nil)

(-> test-world-server-stop () null)
(defun test-world-server-stop ()
  "Test that stop reports busy during a write and succeeds on retry."
  (with-test-configuration (configuration root)
    (world-server-tests/call-with-server
     configuration
     (lambda (server)
       (let* ((opened   (world-server-open server (list :directory (world-tests/workspace root "project"))))
              (channel  (getf opened :channel-id))
              (locator  (world-server-locator server))
              (output   (symbol-function 'autolith-protocol::world-mux--output-item))
              (dispatch (symbol-function 'autolith-protocol::world-mux--run-server-request))
              (writing  (sb-thread:make-semaphore))
              (release  (sb-thread:make-semaphore))
              (handled  (sb-thread:make-semaphore))
              (drained  (sb-thread:make-semaphore)))
         (test-assert (and channel (conversation-lease-busy-p configuration channel))
                      "The channel holds a lease before stopping.")
         (unwind-protect
              (test-call-with-function-replacements
               (list (list 'autolith-protocol::world-mux--output-item
                           (lambda (packet &optional after)
                             (case (getf (rest packet) :id)
                               (2
                                 (let ((item (funcall output packet after)))
                                   ;; The writer prepares the FIFO head before writing and keeps it through flush.
                                   (setf (autolith-protocol::world-mux-item-prepare item)
                                         (lambda ()
                                           (sb-thread:signal-semaphore writing)
                                           (sb-thread:wait-on-semaphore release)
                                           item))
                                   item))
                               (3
                                (funcall output packet
                                         (lambda ()
                                           (when after (funcall after))
                                           (sb-thread:signal-semaphore drained))))
                               (otherwise
                                (funcall output packet after)))))
                     (list 'autolith-protocol::world-mux--run-server-request
                           (lambda (connection request)
                             (unwind-protect (funcall dispatch connection request)
                               (when (eql (first request) 3)
                                 (sb-thread:signal-semaphore handled))))))
               (lambda ()
                 (with-open-stream (stream (autolith-protocol::world-mux--socket-stream
                                            (autolith-protocol::world-mux--connect-socket (getf locator :host) (getf locator :port))))
                   (world-frame-write stream (list :hello :id 1
                                                  :versions '(2) :capabilities nil))
                   (let* ((hello   (getf (rest (world-frame-read stream)) :result))
                          (scope   (getf hello :operation-scope))
                          (counter (getf hello :operation-counter)))
                     (check-type scope string)
                     (check-type counter (integer 0))
                     ;; Hold the status reply in the writer until the first stop has run.
                     (world-frame-write stream '(:status :id 2))
                     (sb-thread:wait-on-semaphore writing)
                     (world-frame-write stream (list :stop :id 3 :operation-id (format nil "~A:~D" scope (1+ counter))))
                     (sb-thread:wait-on-semaphore handled)
                     (sb-thread:signal-semaphore release)
                     (let ((status (world-frame-read stream)))
                       (test-assert (and (eq (first status) ':reply) (eql (getf (rest status) :id) 2)
                                         (getf (getf (rest status) :result) :server-id))
                                    "The in-flight status reply arrives first."))
                     (let* ((refusal (world-frame-read stream))
                            (busy-p  (and (eq (first refusal) ':reply) (eql (getf (rest refusal) :id) 3)
                                          (eq (getf (getf (rest refusal) :error) :code) ':busy))))
                       (test-assert busy-p "Stop is busy while the status reply is in flight.")
                       (test-assert (and (not (world-server-stopping-p server))
                                         (conversation-lease-busy-p configuration channel))
                                    "A busy stop does not start shutdown.")
                       (when busy-p
                         ;; Wait until the writer has retired the busy reply before retrying.
                         (sb-thread:wait-on-semaphore drained)
                         (world-frame-write stream (list :stop :id 4 :operation-id (format nil "~A:~D" scope (+ counter 2))))
                         (let ((stopped-p (equal (world-frame-read stream) '(:reply :id 4 :result (:status :stopped)))))
                           (test-assert stopped-p "A fresh stop operation succeeds on the idle connection.")
                           (when stopped-p
                             (test-assert (and (null (world-server/hosts server))
                                               (not (conversation-lease-busy-p configuration channel)))
                                          "The server replies after it retires the host and releases the conversation lease.")
                             (let ((lease (lease-acquire (world-server-lock-pathname configuration))))
                               (lease-release lease))
                             (test-assert (null (world-frame-read stream))
                                          "The server closes the stream after the stop reply.")))))))))
           (sb-thread:signal-semaphore release)))))
    (test-assert (null (world-startup-connect configuration))
                 "No world answers after shutdown."))
  nil)

(-> test-world-user-operation () null)
(defun test-world-user-operation ()
  "Test that the server shows and stores a command that a client reports as run locally."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore configuration))
     (let* ((id      (getf (world-server-open server (list :directory (namestring (world-tests/workspace root "a"))))
                           :channel-id))
            (lock    (make-lock "User operation events"))
            (records nil))
       (world-server-tests/call-with-mux
        server
        (lambda (connection)
          (let ((route (world-mux-subscribe
                        connection :channel-id id :topics '(:state :transcript)
                        :event-function
                        (lambda (event)
                          (when (eq (getf (rest event) :topic) ':transcript)
                            (with-lock-held (lock)
                              (dolist (record (getf (getf (rest event) :data) :records))
                                (when (member (getf record :kind) '(:input :output))
                                  (push (list (getf record :kind) (getf (getf record :data) :text))
                                        records)))))))))
            (world-mux-call connection ':user-operation :channel-id id :route route :fields '(:source "(model)"))
            (world-mux-call connection ':user-operation
                            :channel-id id :route route
                            :fields     '(:source "(model)" :status :aborted :text "no model"))
            (test-assert (task-tests/wait-until
                          (lambda ()
                            (with-lock-held (lock)
                              (equal (reverse records) '((:input "(model)") (:output "no model")))))
                          10)
                         "The subscriber receives the source and the outcome as transcript records.")
            (let ((operation (first (conversation-user-operation-snapshot
                                     (application-conversation
                                      (world-host-application (world-server/find-host server id)))))))
              (test-assert (and (equal (getf (rest operation) :source) "(model)")
                                (eq (getf (rest operation) :status) ':aborted))
                           "The conversation retains the reported command as a user operation."))))))))
  nil)

(-> test-world-native-fresh-channel-rename () null)
(defun test-world-native-fresh-channel-rename ()
  "Test that a fresh channel can be renamed through a native subscription."
  (world-server-tests/call
   (lambda (server configuration root)
     (world-server-tests/call-with-mux
      server
      (lambda (connection)
        (world-ensure-inbox configuration)
        (multiple-value-bind (identifier started-p incarnation)
            (world-client-open connection
                               :directory (world-tests/workspace root "native-rename")
                               :new-p     t)
          (declare (ignore started-p))
          (let* ((application  (world-host-application (world-server/find-host server identifier)))
                 (conversation (application-conversation application))
                 (human        (world-human-participant (world-load configuration)))
                 (client       (make-instance 'client-subscription-test-client
                                              :identifier identifier
                                              :connection connection
                                              :fields     (list :incarnation incarnation)
                                              :topics     '(:state :transcript :work-finished
                                                            :interaction-opened :interaction-updated :interaction-settled))))
            (unwind-protect
                 (progn
                   (channel-subscription-attach client)
                   (flet ((invoke (input)
                            "Invoke INPUT and await its matching settlement."
                            (channel-subscription-await-operation client ':invoke :fields (list :input input)))
                          (check-channel-id ()
                            "Check that the subscription can still invoke a command."
                            (let ((result (channel-subscription-await-operation
                                           client ':invoke :fields '(:input "(channel-id)"))))
                              (test-assert (and (eq (getf result :outcome) ':done)
                                                (equal (getf result :result) identifier))
                                           "The subscription can still retrieve its channel ID."))))
                     (test-assert (and human (not (conversation-persisted-p conversation)))
                                  "The new channel begins without persisted conversation records.")
                     (dolist (name (list "bad name" *world-parent-handle* (participant-name human)))
                       (let ((result (invoke (format nil "(rename ~S)" name))))
                         (test-assert (and (eq (getf result :outcome) ':failed)
                                           (eq (getf (second (getf result :result)) :code) ':invalid-arguments)
                                           (not (conversation-persisted-p conversation)))
                                      "An invalid fresh name is rejected before persistence."))
                       (check-channel-id))
                     (let ((result (invoke "(rename \"probe-agent\")")))
                       (test-assert (eq (getf result :outcome) ':done)
                                    "A valid name is accepted on the fresh channel."))
                     (let* ((world  (world-load configuration))
                            (agent  (world-participant-find world identifier))
                            (loaded (conversation-load (conversation-pathname conversation))))
                       (test-assert (and (conversation-persisted-p conversation)
                                         (world-channel-find world identifier)
                                         agent
                                         (equal (participant-name agent) "probe-agent")
                                         (eq (participant-name-source agent) ':explicit)
                                         (equal (conversation-identifier loaded) identifier)
                                         (equal (conversation-model loaded) (conversation-model conversation))
                                         (equal (conversation-model-provider loaded) (conversation-model-provider conversation))
                                         (equal (conversation-reasoning-effort loaded)
                                                (conversation-reasoning-effort conversation)))
                                    "The channel and its name and configuration survive reload."))
                     (dolist (input (list (format nil "(rename ~S)" (participant-name human))
                                          "(rename \"missing-person\" \"name\")"))
                       (let ((result (invoke input)))
                         (test-assert (and (eq (getf result :outcome) ':failed)
                                           (eq (getf (second (getf result :result)) :code) ':invalid-arguments))
                                      "An invalid rename of an existing channel is nonfatal."))
                       (check-channel-id))))
              (channel-subscription-close client)))))
      :capabilities '(:approvals))))
  nil)

(-> test-world-channel-command-admission () null)
(defun test-world-channel-command-admission ()
  "Test that a native route returns status during an active turn."
  (world-server-tests/call
   (lambda (server configuration root)
     (let* ((channel      (getf (world-server-open server (list :directory (world-tests/workspace root "admission")))
                                :channel-id))
            (application  (world-host-application (world-server/find-host server channel)))
            (conversation (application-conversation application))
            (controller   (application-input-controller application))
            (event-lock   (make-lock "Command admission events"))
            (events       nil))
       (conversation-append-user-message conversation "working")
       (world-register-conversation configuration conversation)
       (world-server-tests/call-with-mux
        server
        (lambda (connection)
          (let ((route (world-mux-subscribe
                        connection :channel-id channel
                                   :topics     '(:state :work-finished)
                                   :event-function
                                   (lambda (event)
                                     (with-lock-held (event-lock)
                                       (push (rest event) events))))))
            (test-input-controller-begin-external-work controller)
            (unwind-protect
                 (let* ((reply      (world-mux-call connection ':invoke :channel-id channel
                                                    :route route :fields '(:input "(status)")))
                        (identifier (getf reply :submission-id)))
                   (test-assert (eq (getf reply :status) ':admitted)
                                "Status is admitted without queuing behind the turn.")
                   (test-assert (task-tests/wait-until
                                 (lambda ()
                                   (with-lock-held (event-lock)
                                     (some (lambda (event)
                                             (let ((data (getf event :data)))
                                               (and (eq (getf event :topic) ':work-finished)
                                                    (equal identifier (getf data :submission-id))
                                                    (eq (getf data :kind) ':client-operation)
                                                    (eq (getf data :outcome) ':done)
                                                    (get-properties data '(:result)))))
                                           events))) 10)
                                "The route receives the result of Status before the turn finishes.")
                   (test-assert (and (application-input-controller-turn-active-p controller)
                                     (deque-empty-p (application-input-controller-work-items controller)))
                                "Status finished without running the FIFO."))
              (test-input-controller-finish-external-work controller))))))))
  nil)

(-> test-world-channel-queue-editing () null)
(defun test-world-channel-queue-editing ()
  "Test that a merged steering edit and each queued edit survive cycling without loss or duplication."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore configuration))
     (let* ((directory   (world-tests/workspace root "queue-editing"))
            (channel     (getf (world-server-open server (list :directory directory)) :channel-id))
            (application (world-host-application (world-server/find-host server channel)))
            (controller  (application-input-controller application)))
       (world-server-tests/call-with-mux
        server
        (lambda (connection)
          (let* ((terminal (make-instance 'queued-recording-terminal :rows 24 :columns 80))
                 (screen   (world-terminal-screen-create :terminal terminal))
                 (view     (channel-view-create connection channel screen))
                 (ui       (channel-view-ui view)))
            (flet ((entries ()
                     "Read the current queue on the writable subscription."
                     (getf (getf (channel-subscription-call view ':state) :queue) :entries)))
              (assert (test-input-controller-begin-external-work controller))
              (unwind-protect
                   (progn
                     (channel-subscription-attach view)
                     (dolist (text '("one" "(values 2)" "three"))
                       (terminal-ui-set-input ui text)
                       (terminal-ui-dispatch-event ui view ':complete))
                     (let ((queued (entries)))
                       (dolist (text '("first steer" "second steer"))
                         (channel-subscription-submit view text :steer-p t))
                       (terminal-ui-dispatch-event ui view ':complete)
                       (test-assert (equal queued (entries))
                                    "Only the follow-ups are pending while the steering draft is open.")
                       (terminal-ui-set-input ui (format nil "edited ~A" (line-editor-text (terminal-ui-editor ui))))
                       (terminal-ui-dispatch-event ui view ':complete-previous))
                     (loop for text = (line-editor-text (terminal-ui-editor ui))
                           repeat 3
                           do (terminal-ui-set-input ui (format nil "edited ~A" text))
                              (terminal-ui-dispatch-event ui view ':complete-previous))
                     (channel-subscription-submit view "later" :source ':queue)
                     (let ((source (getf (channel-view-recalled-input view) :source)))
                       (terminal-ui-dispatch-event ui view ':complete)
                       (let ((texts (mapcar (lambda (entry) (getf entry :text)) (entries))))
                         (test-assert (and (equal "" (line-editor-text (terminal-ui-editor ui)))
                                           (equal texts (list "edited one" "edited (values 2)" "edited three" "later"
                                                              (format nil "edited first steer~%~%second steer"))))
                                      (format nil "After editing the pending inputs once, the queue contains ~S." texts)))
                       (test-assert
                        (handler-case
                            (progn (channel-subscription-call view ':submit :text "duplicate" :source source) nil)
                          (world-mux-request-error (condition)
                            (eq (world-mux-request-error-code condition) ':conflict)))
                        "A second submission cannot reuse a withdrawn position."))
                     (let ((pending (entries)))
                       (loop repeat (length pending)
                             do (terminal-ui-dispatch-event ui view ':complete)
                                (setf pending (remove (line-editor-text (terminal-ui-editor ui)) pending
                                                      :key (lambda (entry) (getf entry :text)) :test #'equal :count 1))
                                (terminal-ui-dispatch-event ui view ':kill-line))
                       (test-assert (and (null pending) (null (entries)))
                                    "After each clear, Tab recalls another draft without requeuing the cleared one.")))
                (when (channel-subscription-route view)
                  (dolist (entry (entries))
                    (channel-subscription-call view ':cancel-input :submission-id (getf entry :submission-id))))
                (channel-subscription-close view)
                (world-terminal-screen-close screen)
                (test-input-controller-finish-external-work controller)))))
        :capabilities '(:approvals :debugger :evaluation)))))
  nil)

(-> test-world-channel-interrupt-turn () null)
(defun test-world-channel-interrupt-turn ()
  "Check turn interruption and scoped recall state over native transport."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore configuration))
     (let* ((directory   (world-tests/workspace root "interrupt"))
            (channel     (getf (world-server-open server (list :directory directory)) :channel-id))
            (application (world-host-application (world-server/find-host server channel)))
            (controller  (application-input-controller application))
            (first-token nil))
       (world-server-tests/call-with-mux
        server
        (lambda (connection)
          (let ((input (world-mux-subscribe connection :channel-id channel :topics '(:state)))
                (watch (world-mux-subscribe connection :channel-id channel :topics '(:state)
                                                      :fields     '(:watches-p t))))
            (flet ((interrupt-turn (route token)
                     "Send TOKEN using the route identifier, even if ROUTE has been retired locally."
                     (handler-case
                         (world-mux-call connection ':interrupt-turn :channel-id channel
                          :fields                                                (list :subscription-id (world-mux-route-identifier route) :turn-token token))
                       (world-mux-request-error (condition)
                         (world-mux-request-error-code condition))))

                   (state (&optional (route watch))
                     "Read state from ROUTE, defaulting to the watch subscription."
                     (world-mux-call (world-mux-route-connection route) ':state :channel-id channel :route route))

                   (call-with-turn (function)
                     "Hold an unowned turn active until FUNCTION exits."
                     (assert (test-input-controller-begin-external-work controller))
                     (unwind-protect (funcall function)
                       (test-input-controller-finish-external-work controller))))
              (call-with-turn
               (lambda ()
                 (setf first-token (getf (state) :turn-token))
                 (test-assert (non-empty-string-p first-token) "The active turn has an observed token.")
                 (test-assert (eq (interrupt-turn watch first-token) ':permission-denied)
                              "A watch subscription cannot interrupt the turn.")
                 (test-assert (eq (interrupt-turn input "") ':invalid-arguments) "An empty token is invalid.")
                 (world-server-tests/call-with-mux
                  server
                  (lambda (foreign-connection)
                    (let* ((foreign     (world-mux-subscribe foreign-connection :channel-id channel :topics '(:state)))
                           (queue       (application-input-controller-work-items controller))
                           (before      (getf (getf (state) :queue) :queued))
                           (prefix-size 64)
                           (delivered   (sb-thread:make-semaphore)))
                      (multiple-value-bind (route cut)
                          (world-mux-subscribe
                           connection :channel-id channel :topics '(:state)
                                      :event-function
                                      (lambda (event)
                                        (when (getf (getf (getf (rest event) :data) :queue) :entries)
                                          (sb-thread:signal-semaphore delivered))))
                        (let* ((reply   (world-mux-call connection ':submit :route input :channel-id channel
                                                       :fields '(:steer-p t :text "change course")))
                               (id      (getf reply :submission-id))
                               (pending (getf (state input) :queue))
                               (replay  nil))
                          (test-assert (and (eq (getf reply :status) ':steering)
                                            (sb-thread:wait-on-semaphore delivered :timeout 10)
                                            (equal (getf pending :entries)
                                                   (list (list :submission-id id :status ':steering :text "change course")))
                                            (null (getf (getf (state watch) :queue) :entries))
                                            (null (getf (getf (state foreign) :queue) :entries)))
                                       "Only the submitting scope sees the steering preview.")
                          (world-mux-unsubscribe route)
                          (multiple-value-bind (resumed current)
                              (world-mux-subscribe connection :channel-id channel :topics '(:state)
                                                   :epoch (getf cut :epoch) :cursor (getf cut :cursor)
                                                   :event-function (lambda (event) (push (getf (rest event) :data) replay)))
                            (test-assert (and (every (lambda (row) (null (getf (getf row :queue) :entries))) replay)
                                              (equal pending (getf (getf current :state) :queue)))
                                         "Resume restores private entries only from the cut.")
                            (world-mux-unsubscribe resumed))
                          (world-mux-call connection ':cancel-input :route input :channel-id channel :fields (list :submission-id id))
                          (test-assert (null (getf (getf (state input) :queue) :entries))
                                       "Recall removes the only preview.")))
                      (flet ((queue-source (route source)
                               "Queue Lisp without ending the active turn."
                               (let ((reply (world-mux-call (world-mux-route-connection route) ':evaluate
                                                             :route route :fields (list :channel-id channel :source source))))
                                 (test-assert (eq (getf reply :status) ':queued) "Lisp is queued behind the turn.")
                                 (getf reply :submission-id))))
                        (with-lock-held ((application-input-controller-lock controller))
                          (loop repeat prefix-size do (deque-push-front queue (list ':lisp "(values)"))))
                        (unwind-protect
                             (let* ((other-id  (queue-source foreign "(values 1)"))
                                    (first-id  (queue-source input "(values 2)"))
                                    (second-id (queue-source input "(values 3)")))
                               (loop for route in (list watch foreign input)
                                     for ids in (list nil (list other-id) (list first-id second-id))
                                     for texts in '(nil ("(values 1)") ("(values 2)" "(values 3)"))
                                     for pending = (getf (state route) :queue)
                                     do (test-assert (= (getf pending :queued) (+ before 3))
                                                     "Every route counts only client submissions.")
                                        (test-assert (equal (getf pending :entries)
                                                            (loop for id in ids for text in texts
                                                                  collect (list :submission-id id :status ':queued :text text)))
                                                     "Only owned recall candidates appear, in FIFO order after the local prefix."))
                               (loop for route in (list foreign input input)
                                     for id in (list other-id first-id second-id)
                                     do (world-mux-call (world-mux-route-connection route) ':cancel-input
                                                         :route route :fields (list :channel-id channel :submission-id id))))
                          (with-lock-held ((application-input-controller-lock controller))
                            (loop repeat prefix-size do (deque-pop-front queue))))))))
                 (loop repeat 2
                       do (test-assert (equal (interrupt-turn input first-token) '(:status :cancelling))
                                       "The input subscription can interrupt the same turn again."))
                 (test-assert (eq (getf (state) :turn-state) ':cancelling) "The turn is cancelling.")))
              (call-with-turn
               (lambda ()
                 (let ((token (getf (state) :turn-token)))
                   (test-assert (and (non-empty-string-p token) (not (equal token first-token)))
                                "The successor has a new token.")
                   (test-assert (eq (interrupt-turn input first-token) ':conflict)
                                "The old token cannot interrupt the successor.")
                   (world-mux-unsubscribe input)
                   (test-assert (eq (interrupt-turn input token) ':conflict)
                                "A retired route cannot interrupt a turn.")
                   (test-assert (eq (getf (state) :turn-state) ':running) "The successor is still running.")))))))))))
  nil)
