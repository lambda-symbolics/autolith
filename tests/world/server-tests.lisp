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

(-> world-server-tests--stubs () list)
(defun world-server-tests--stubs ()
  "Return the loader replacements keeping a test world server off private state."
  (flet ((none (&rest arguments)
           "Load nothing."
           (declare (ignore arguments))
           nil))
    (list (list 'image-state-load #'none)
          (list 'durable-mutations-load #'none)
          (list 'mcp-configuration-load #'none)
          (list 'user-init-load #'none))))

(-> world-server-tests--call (function) null)
(defun world-server-tests--call (function)
  "Call FUNCTION with a served test world server, its configuration and root, then stop it."
  (with-test-configuration (configuration root)
    (world-server-tests--call-with-server
     configuration
     (lambda (server)
       (funcall function server configuration root))))
  nil)

(-> world-server-tests--call-with-server (configuration function &key (:permission-mode keyword)) null)
(defun world-server-tests--call-with-server (configuration function &key (permission-mode ':auto))
  "Call FUNCTION with a world server served for CONFIGURATION in this process, then stop it."
  (configuration-ensure-directories configuration)
  (test-call-with-function-replacements
   (world-server-tests--stubs)
   (lambda ()
      (let* ((server        (world-server-create configuration :permission-mode permission-mode))
             (sweep-seconds *world-server-sweep-seconds*)
             (main          (make-thread
                             (lambda ()
                               (let ((*world-server-sweep-seconds* sweep-seconds))
                                 (world-server-serve server)))
                             :name "Autolith world server test main")))
       (unwind-protect
            (funcall function server)
         (world-server-stop server)
         (test-assert (task-tests--wait-until
                       (lambda () (not (thread-alive-p main))) 30)
                      "a stopped world server ends once its channels ended")
         (image-daemon:daemon-stop-thread main)
         (world-server--shutdown server)))))
  nil)

(-> world-server-tests--open (cons string &rest t) list)
(defun world-server-tests--open (entry workspace &rest arguments)
  "Open a channel for WORKSPACE through the world ENTRY with ARGUMENTS and return the response."
  (world-terminal-query-record entry ':open
                           (append (list :directory workspace
                                         :rows      30
                                         :columns   90
                                         :styled-p  nil)
                                   arguments)))

(-> world-server-tests--session (world-server string) channel-endpoint)
(defun world-server-tests--session (server identifier)
  "Return the world-terminal session of channel IDENTIFIER hosted by SERVER."
  (let ((host (world-server--find-host server identifier)))
    (unless host
      (error "Channel ~A is not hosted." identifier))
    (or (application-channel-endpoint (world-host-application host))
        (error "Channel ~A has no session." identifier))))

(-> world-server-tests--call-with-endpoint-failure
    (image-daemon:daemon-runtime (option serious-condition) function) null)
(defun world-server-tests--call-with-endpoint-failure (runtime failure function)
  "Call FUNCTION with an injector that signals FAILURE or closes the listener."
  (let ((thread    (image-daemon:daemon-runtime-server-thread runtime))
        (connected (sb-thread:make-semaphore))
        (wait      (symbol-function 'image-daemon::daemon-runtime--wait-for-client)))
    (test-call-with-function-replacements
     (list (list 'image-daemon::daemon-runtime--wait-for-client
                 (lambda (candidate)
                   (if (and (eq candidate runtime) (eq (current-thread) thread))
                       (progn
                         (unless (sb-thread:wait-on-semaphore connected :timeout 10)
                           (error "The failure injection connection was not established."))
                         (if failure
                             (error failure)
                             (progn
                              (sb-bsd-sockets:socket-close
                               (image-daemon:daemon-runtime-listener candidate))
                              (funcall wait candidate))))
                       (funcall wait candidate)))))
     (lambda ()
       (flet ((inject ()
                "Wake the listener and release the synchronous failure after socket cleanup."
                (unwind-protect
                     (multiple-value-bind (socket stream)
                         (daemon-connect (image-daemon:daemon-runtime-port runtime))
                       (unwind-protect (close stream)
                         (sb-bsd-sockets:socket-close socket)))
                  (sb-thread:signal-semaphore connected))))
         (unwind-protect (funcall function #'inject)
           (sb-thread:signal-semaphore connected)
           (test-assert
            (task-tests--wait-until (lambda () (not (thread-alive-p thread))) 10)
            "the failed accept thread exits without cancelling a healthy listener"))))))
  nil)

(-> test-world-server-endpoint-recovery () null)
(defun test-world-server-endpoint-recovery ()
  "Test that repeated failures are repaired without losing accepted clients."
  (let ((*world-server-sweep-seconds* 1/100))
    (world-server-tests--call
     (lambda (server configuration root)
       (declare (ignore root))
       (let* ((runtime    (world-server-runtime server))
              (thread     (image-daemon:daemon-runtime-server-thread runtime))
              (token      (image-daemon:daemon-runtime-token runtime))
              (created-at (image-daemon:daemon-runtime-created-at runtime))
              (hook       (image-daemon:daemon-runtime-error-function runtime))
              (entered    (sb-thread:make-semaphore))
              (release    (sb-thread:make-semaphore))
              (barrier    (sb-thread:make-semaphore))
              (failure    (make-condition 'simple-error :format-control "Injected accept failure.")))
         (test-call-with-function-replacements
          (list (list 'image-daemon:daemon-runtime-error-function
                      (let ((reader (symbol-function 'image-daemon:daemon-runtime-error-function)))
                        (lambda (candidate)
                          (if (eq candidate runtime)
                              (lambda (condition)
                                (funcall hook condition)
                                (when (eq (current-thread) thread)
                                  (funcall hook condition)
                                  (sb-thread:signal-semaphore entered)
                                  (sb-thread:wait-on-semaphore release)))
                              (funcall reader candidate))))))
          (lambda ()
            (multiple-value-bind (socket stream)
                (daemon-connect (image-daemon:daemon-runtime-port runtime))
              (unwind-protect
                   (progn
                     (test-assert
                      (task-tests--wait-until
                       (lambda () (image-daemon:daemon-runtime-client-sockets runtime)) 10)
                      "a request connection is accepted before the listener fails")
                     (world-server-tests--call-with-endpoint-failure
                      runtime failure
                      (lambda (inject)
                        (unwind-protect
                             (progn
                               (funcall inject)
                               (test-assert (sb-thread:wait-on-semaphore entered :timeout 10)
                                            "the real accept thread enters its installed owner failure hook")
                               (world-server--enqueue server (lambda () (sb-thread:signal-semaphore barrier)))
                               (test-assert (sb-thread:wait-on-semaphore barrier :timeout 10)
                                            "an exiting handler does not block unrelated owner jobs")
                               (test-assert
                                (and (thread-alive-p thread)
                                     (eq thread (image-daemon:daemon-runtime-server-thread runtime))
                                     (eq (world-endpoint-failure runtime) failure))
                                "duplicate reports coalesce and repair waits for the old handler to exit"))
                          (sb-thread:signal-semaphore release))))
                     (test-assert
                      (task-tests--wait-until
                       (lambda ()
                         (let ((replacement (image-daemon:daemon-runtime-server-thread runtime)))
                           (and (not (eq thread replacement))
                                (thread-alive-p replacement)))) 10)
                      "the owner starts a replacement listener after the handler exits")
                     (test-assert
                      (and (eq runtime (world-server-runtime server))
                           (equal token (image-daemon:daemon-runtime-token runtime))
                           (eql created-at (image-daemon:daemon-runtime-created-at runtime))
                           (world-client-entry configuration))
                      "repair preserves runtime identity and discoverability")
                     (daemon-write-packet
                      stream (list :world-terminal-request :version *daemon-protocol-version*
                                   :token token :operation ':status :arguments nil))
                     (test-assert (eq (first (test-world-terminal--read-packet stream)) ':ok)
                                  "a previously accepted connection completes after listener repair")
                     (test-assert
                      (eq (first (world-terminal-query-record (world-client-entry configuration) ':status)) ':ok)
                      "new authenticated connections reach the repaired endpoint")
                     (loop for previous = (image-daemon:daemon-runtime-server-thread runtime)
                           repeat 2
                           do (world-server-tests--call-with-endpoint-failure
                               runtime nil (lambda (inject) (funcall inject)))
                              (test-assert
                               (task-tests--wait-until
                                (lambda ()
                                  (and (not (eq previous (image-daemon:daemon-runtime-server-thread runtime)))
                                       (image-daemon:daemon-runtime-live-p runtime))) 10)
                               "each closed listener is replaced")
                              (test-assert
                               (eq (first (world-terminal-query-record
                                           (world-client-entry configuration) ':status)) ':ok)
                               "each replacement serves authenticated requests")))
                (close stream)
                (sb-bsd-sockets:socket-close socket)))))))))
  nil)

(-> world-server-tests--fail-endpoint (image-daemon:daemon-runtime serious-condition) null)
(defun world-server-tests--fail-endpoint (runtime failure)
  "Fail the captured accept thread through its installed owner hook and await exit."
  (let ((thread (image-daemon:daemon-runtime-server-thread runtime)))
    (world-server-tests--call-with-endpoint-failure
     runtime failure (lambda (inject) (funcall inject)))
    (test-assert (and (eq (world-endpoint-failure-thread runtime) thread)
                      (eq (world-endpoint-failure runtime) failure))
                 "the installed owner hook captures the actual endpoint failure"))
  nil)

(-> test-world-server-endpoint-precedence () null)
(defun test-world-server-endpoint-precedence ()
  "Exercise stop, checkpoint deferral and superseded-runtime precedence over repair."
  (with-test-configuration (configuration)
    (test-call-with-function-replacements
     (world-server-tests--stubs)
     (lambda ()
       (let* ((server  (world-server-create configuration :permission-mode ':auto))
              (runtime (world-server-runtime server))
              (thread  (image-daemon:daemon-runtime-server-thread runtime))
              (failure (make-condition 'simple-error :format-control "Deferred accept failure."))
              (starts  0))
         (unwind-protect
              (progn
                (world-server-tests--fail-endpoint runtime failure)
                (test-call-with-function-replacements
                 (list (list 'image-daemon:daemon-runtime-start
                             (lambda (candidate)
                               (test-assert (eq candidate runtime) "only the captured runtime is repaired")
                               (incf starts)
                               candidate)))
                 (lambda ()
                   (flet ((pending ()
                            "Install the captured failure of the now-dead accept thread."
                            (setf (world-endpoint-failure-thread runtime) thread
                                  (world-endpoint-failure runtime) failure)))
                     (dolist (state '(:holding :checkpointing))
                       (pending)
                       (setf (world-server-holding-p server) (eq state ':holding)
                             (world-server-checkpointing-p server) (eq state ':checkpointing))
                       (world-server--recover-endpoint server runtime)
                       (test-assert (and (zerop starts) (eq failure (world-endpoint-failure runtime)))
                                    "checkpoint ownership defers rather than loses the pending failure"))
                     (setf (world-server-holding-p server) nil
                           (world-server-checkpointing-p server) nil)
                     (world-server--recover-endpoint server runtime)
                     (test-assert (= starts 1) "cancelling a drain permits the deferred repair")
                     (pending)
                     (setf (world-server-runtime server) nil)
                     (world-server--recover-endpoint server runtime)
                     (test-assert (and (= starts 1) (null (world-endpoint-failure runtime))
                                       (not (world-server-stopping-p server)))
                                  "a checkpoint-superseded runtime cannot repair or stop its owner")
                     (setf (world-server-runtime server) runtime)
                     (pending)
                     (world-server-stop server)
                     (world-server--recover-endpoint server runtime)
                     (test-assert (and (= starts 1) (null (world-endpoint-failure runtime)))
                                  "STOP wins over a queued recovery")))))
           (setf (world-server-runtime server) runtime)
           (world-server--shutdown server))))))
  nil)

(-> test-world-server-endpoint-escalation () null)
(defun test-world-server-endpoint-escalation ()
  "Test that timer and replacement failures stop the world and release its lease."
  (dolist (mode '(:timer :repair))
    (with-test-configuration (configuration root)
      (let ((timer-calls 0))
        (world-server-tests--call-with-server
         configuration
         (lambda (server)
           (let* ((runtime (world-server-runtime server))
                  (thread  (image-daemon:daemon-runtime-server-thread runtime))
                  (identifier
                    (getf (rest (world-server-tests--open
                                 (world-client-entry configuration)
                                 (world-tests--workspace root "endpoint-failure"))) :session-id))
                  (starts  0)
                  (done    (sb-thread:make-semaphore)))
             (multiple-value-bind (connection seen await)
                 (test-world-terminal--present (world-server-tests--session server identifier))
               (declare (ignore seen))
               (unwind-protect
                    (test-call-with-function-replacements
                     (list (list 'image-daemon:daemon-runtime-start
                                 (lambda (candidate)
                                   (declare (ignore candidate))
                                   (incf starts)
                                   (error "Injected transport repair failure."))))
                     (lambda ()
                       (setf (world-server-checkpointing-p server) t)
                       (if (eq mode ':timer)
                           (progn
                             (image-daemon:daemon-runtime-set-timer
                              runtime
                              :next-deadline-function (lambda (candidate)
                                                        (declare (ignore candidate))
                                                        (get-universal-time))
                              :wake-function          (lambda (candidate)
                                                       (declare (ignore candidate))
                                                       (incf timer-calls)
                                                       (error 'image-daemon:daemon-error
                                                              :message   "Injected timer failure."
                                                              :operation ':timer)))
                             (test-assert
                              (task-tests--wait-until (lambda () (not (thread-alive-p thread))) 10)
                              "a due callback fails on the real endpoint thread"))
                           (world-server-tests--fail-endpoint
                            runtime (make-condition 'image-daemon:daemon-error
                                                    :message   "Injected endpoint failure."
                                                    :operation ':accept)))
                       (world-server--enqueue
                        server (lambda ()
                                 (unwind-protect
                                      (progn
                                        (setf (world-server-checkpointing-p server) nil)
                                        (world-server--recover-endpoint server runtime))
                                   (sb-thread:signal-semaphore done))))
                       (test-assert (sb-thread:wait-on-semaphore done :timeout 10)
                                    "escalation returns through the normal owner job boundary")
                       (test-assert (and (world-server-stopping-p server)
                                         (= starts (if (eq mode ':repair) 1 0))
                                         (= timer-calls (if (eq mode ':timer) 1 0))
                                         (funcall await ':exit
                                                  (lambda (event)
                                                    (non-empty-string-p (getf (rest event) :message)))))
                                    "unrepairable failure stops normally and tells attached terminals why")))
                 (setf (world-server-checkpointing-p server) nil)
                 (world-terminal-client-close connection))))))
        (test-assert (and (not (world-server-running-p configuration))
                          (null (world-client-entry configuration)))
                     "normal final shutdown releases the lease and unpublishes discovery"))))
  nil)

(-> test-world-server-cold-channels () null)
(defun test-world-server-cold-channels ()
  "Test a channel nobody uses unloads after the idle minutes, and stays while it is in use."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry      (world-client-entry configuration))
            (identifier (getf (rest (world-server-tests--open entry (world-tests--workspace root "cold")))
                              :session-id))
            (host       (world-server--find-host server identifier))
            (minute     (* 60 internal-time-units-per-second)))
       (test-assert (task-tests--wait-until (lambda () (world-server--host-idle-p host)) 30)
                    "a served channel nobody watches is idle")
       (world-server--unload-cold-hosts server :now 0)
       (world-server--unload-cold-hosts server :now (* 29 minute))
       (test-assert (eq (world-server--find-host server identifier) host)
                    "a channel idle for less than the idle minutes stays loaded")
       (world-server--unload-cold-hosts server :now (* 31 minute))
       (test-assert (task-tests--wait-until
                     (lambda () (null (world-server--find-host server identifier))) 30)
                    "a channel idle past the idle minutes is unloaded"))))
  nil)

(-> test-world-server-channel-permission-modes () null)
(defun test-world-server-channel-permission-modes ()
  "Restore independent channel modes on cold open and after replacing the server."
  (with-test-configuration (configuration root)
    (let ((channels nil))
      (labels ((open-channel (identifier &optional launch)
                 "Open IDENTIFIER using a caller default that cannot override a channel choice."
                 (world-terminal-query-record
                  (world-client-entry configuration) ':open
                  (list :channel identifier :launch launch :permission-mode ':auto
                        :rows 30 :columns 90 :styled-p nil)))

               (application-for (server identifier)
                 "Find the owner of a channel after its open completed."
                 (world-host-application (world-server--find-host server identifier)))

               (check-modes (server)
                 "Open and verify every mode from a newly constructed application."
                 (dolist (entry channels)
                   (open-channel (first entry))
                   (test-assert (eq (application-permission-mode (application-for server (first entry)))
                                    (rest entry))
                                "cold channel restores its own mode over the caller default"))))
        (world-server-tests--call-with-server
         configuration
         (lambda (server)
           (test-call-with-function-replacements
            (list (list 'application--command-sandbox-available-p (constantly t)))
            (lambda ()
              (dolist (entry '((:ask . :ask) (:auto . :auto) (:sandbox . :sandboxed) (:full . :full-access)))
                (let* ((workspace (world-tests--workspace root (string-downcase (symbol-name (first entry)))))
                       (response  (world-server-tests--open (world-client-entry configuration) workspace :new-p t))
                       (id        (getf (rest response) :session-id))
                       (owner     (application-for server id)))
                  (application-clients-call-as-work
                   owner (lambda ()
                           (conversation-append-user-message (application-conversation owner) "saved channel")
                           (application-permissions-command owner (first entry))))
                  (world-channel-register configuration id :workspace workspace)
                  (push (cons id (rest entry)) channels)))))
           (let ((minute (* 60 internal-time-units-per-second)))
             (world-server--unload-cold-hosts server :now 0)
             (world-server--unload-cold-hosts server :now (* 31 minute)))
           (test-assert (task-tests--wait-until (lambda () (null (world-server--hosts server))) 30)
                        "selected permissions alone do not keep hosts loaded")
           (check-modes server)
           (let* ((entry (first channels))
                  (id    (first entry)))
             (open-channel id '(:permission-mode :ask))
             (setf (rest entry) ':ask)
             (test-assert (eq (application-permission-mode (application-for server id)) ':ask)
                          "an explicit open replaces the saved full mode"))))
        (world-server-tests--call-with-server configuration #'check-modes))))
  nil)

(-> test-world-server-child-maintenance () null)
(defun test-world-server-child-maintenance ()
  "Test maintenance releases visited idle children and refuses attached or running hosts."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (let* ((parent (world-tests--persisted-conversation configuration "bmaint11" 1000))
            (context
             (make-instance 'tool-context :configuration configuration :conversation
                            parent :worker nil :agent nil :registry
                            (make-instance 'tool-registry)))
            (entry  (world-client-entry configuration)))
       (world-tests--child-conversation configuration "bmaintkid" :root "bmaint11"
                                        :parent "bmaint11" :name "helper" :created-at
                                        1500)
       (flet ((visit ()
                "Open the child and wait until its host is idle."
                (world-terminal-query-record entry ':open
                                             (list :channel "bmaintkid" :switch-p t))
                (let ((host (world-server--find-host server "bmaintkid")))
                  (test-assert
                   (task-tests--wait-until (lambda () (world-server--host-idle-p host))
                                           30)
                   "the visited finished child has an idle host")
                  host)))
         (visit)
         (test-assert (conversation-lease-busy-p configuration "bmaintkid")
                      "visiting holds the child's conversation lease")
         (let ((called nil))
           (task-child--call-with-lease context "bmaintkid"
                                        (lambda ()
                                          (setf called t)
                                          (test-assert
                                           (null
                                            (world-server--find-host server "bmaintkid"))
                                           "maintenance waits until the idle host has ended")
                                          (test-assert
                                           (conversation-lease-busy-p configuration
                                                                      "bmaintkid")
                                           "maintenance holds the child's lease"))
                                        :tool-name "child.update")
           (test-assert called "compaction can operate on a visited child"))
         (let* ((host        (visit))
                (application (world-host-application host))
                (controller  (application-input-controller application))
                (connection
                 (test-world-terminal--present
                  (world-server-tests--session server "bmaintkid"))))
           (unwind-protect
               (test-assert
                (handler-case (progn (channel-remove configuration '("bmaintkid")) nil)
                              (task-error (condition)
                               (search "terminal" (autolith-error-message condition))))
                "removing an attached child refuses with an attachment-specific reason")
             (world-terminal-client-close connection))
           (test-assert
            (task-tests--wait-until (lambda () (not (world-host-attached-p host))) 10)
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

(-> test-world-server-child-message-activity () null)
(defun test-world-server-child-message-activity ()
  "Show a reactivated child to its parent during messages from any sender."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests--persisted-conversation configuration "bactivityparent" 1000)
     (world-tests--persisted-conversation configuration "bactivitypeer" 2000)
     (world-tests--child-conversation configuration "bactivitykid" :root
                                      "bactivityparent" :parent "bactivityparent" :name
                                      "helper" :created-at 1500)
     (world-terminal-query-record (world-client-entry configuration) ':open
                                  (list :channel "bactivityparent" :switch-p t))
     (let* ((parent
             (world-host-application (world-server--find-host server "bactivityparent")))
            (ui      (application-presentation parent))
            (human   (world-human-participant (world-load configuration)))
            (entered (sb-thread:make-semaphore))
            (release (sb-thread:make-semaphore))
            (run     (symbol-function 'application--run-turn)))
       (flet ((activities ()
                "Read the agent rows sent to presenting terminals."
                (with-terminal-ui-locked (ui)
                  (getf (channel-presentation-state ui ':agent-activities) :activities))))
         (test-call-with-function-replacements
          (list
           (list 'application--run-turn
                 (lambda (application text &rest arguments)
                   (if (equal "bactivitykid"
                              (application-world--served-channel application))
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
                    (task-tests--wait-until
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
              (test-assert (task-tests--wait-until (lambda () (null (activities))) 10)
                           "The row clears when the child finishes its turn."))))))))
  nil)

(-> test-world-server-idle-wakeup () null)
(defun test-world-server-idle-wakeup ()
  "Wake a subscriber only after detached execution and its completion turn finish."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests--persisted-conversation configuration "bwatched" 1000)
     (world-tests--persisted-conversation configuration "bwatcher" 2000)
     (world-participant-subscribe configuration "bwatcher" "bwatched")
     (world-server-open server (list :channel "bwatched"))
     (let* ((application     (world-host-application (world-server--find-host server "bwatched")))
            (endpoint        (application-channel-endpoint application))
            (agent           (application-agent application))
            (release-job     (sb-thread:make-semaphore))
            (publishing      (sb-thread:make-semaphore))
            (release-publish (sb-thread:make-semaphore))
            (snapshot        (symbol-function 'task-completion--snapshot))
            (resumed         (sb-thread:make-semaphore))
            (release-turn    (sb-thread:make-semaphore))
            (human           (world-human-participant (world-load configuration)))
            (run             (symbol-function 'application--run-turn)))
       (flet ((status ()
                "Read the same activity snapshot as the sidebar."
                (rest (world-terminal-status-snapshot endpoint)))
              (deliveries ()
                "Read the subscriber's durable inbox without opening its channel."
                (world-inbox-deliveries configuration "bwatcher")))
         (test-assert (and (getf (status) :idle-p) (null (deliveries)))
                      "starting an idle channel does not wake its subscriber")
         (test-call-with-function-replacements
          (list (list 'task-completion--snapshot
                      (lambda (job state &rest arguments)
                        (when (equal (session-job-completion-owner-conversation job) "bwatched")
                          (sb-thread:signal-semaphore publishing)
                          (sb-thread:wait-on-semaphore release-publish :timeout 20))
                        (apply snapshot job state arguments)))
                (list 'application--run-turn
                      (lambda (owner text &rest arguments)
                        (cond
                          ((not (eq owner application))
                           (apply run owner text arguments))
                          ((getf arguments :continuation-p)
                           (sb-thread:signal-semaphore resumed)
                           (sb-thread:wait-on-semaphore release-turn :timeout 20)
                           ':continue)
                          (t
                           (let ((job (task-orchestrator-start-execution-job
                                       (application--task-orchestrator owner) agent :tool-name "shell.run"
                                       :summary "idle wakeup test" :detached-p t
                                       :operation-function
                                       (lambda ()
                                         (sb-thread:wait-on-semaphore release-job :timeout 20)
                                         (make-instance 'tool-result :content "done")))))
                             (task-completion-watch job agent))
                           ':continue)))))
          (lambda ()
            (unwind-protect
                 (progn
                   (world-message-send configuration :sender (participant-identifier human)
                                       :channel "bwatched" :text "Start a detached job.")
                   (test-assert
                    (task-tests--wait-until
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
                   (let ((activity (status)))
                     (test-assert (and (zerop (getf activity :job-live-count))
                                       (getf activity :waiting-for-jobs-p)
                                       (eq (getf activity :state) ':working)
                                       (null (deliveries)))
                                  "publication does not expose an idle gap before completion delivery"))
                   (sb-thread:signal-semaphore release-publish)
                   (test-assert (sb-thread:wait-on-semaphore resumed :timeout 15)
                                "settling the job wakes the watched channel")
                   (test-assert (null (deliveries)) "the completion turn still has work to do")
                   (sb-thread:signal-semaphore release-turn)
                   (test-assert (task-tests--wait-until (lambda () (and (getf (status) :idle-p) (deliveries))) 10)
                                "the subscriber is woken once the channel is genuinely idle")
                   (dotimes (index 3)
                     (application--wake-input-controller application)
                     (test-assert (and (getf (status) :idle-p) (= (length (deliveries)) 1))
                                  "rechecking an idle channel does not send another wakeup")))
              (sb-thread:signal-semaphore release-job)
              (sb-thread:signal-semaphore release-publish)
              (sb-thread:signal-semaphore release-turn))))))))
  nil)

(-> test-world-server-wake-channel () null)
(defun test-world-server-wake-channel ()
  "Test a message serves the unserved channel its agent resides in, and nothing else."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests--persisted-conversation configuration "bwake11" 1000)
     (world-server--reconcile configuration)
     (let ((started nil))
       (test-call-with-function-replacements
        (list (list 'world-server--start-host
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
                     (funcall *world-message-unserved-function* identifier)
                     (world-server--enqueue server (lambda () (setf done-p t)))
                     (task-tests--wait-until (lambda () done-p) 10))))
            (wake "bwake11")
            (test-assert (equal started '(("bwake11" t)))
                         "a message to an agent's unserved channel serves it without a boot screen")
            (wake (world-tests--inbox configuration))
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
  "Test stopping the server tells each attached terminal why before it lets go."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry       (world-client-entry configuration))
            (identifier  (getf (rest (world-server-tests--open entry (world-tests--workspace root "stop")))
                               :session-id))
            (application (world-host-application (world-server--find-host server identifier))))
       (multiple-value-bind (connection seen await)
           (test-world-terminal--present (world-server-tests--session server identifier))
         (declare (ignore seen))
         (unwind-protect
              (progn
                (test-assert (application-operation-find application 'stop-server)
                             "the server stop command is a callable operation")
                (test-assert (find "(stop-server)" (application-operation-completion-entries application)
                                   :key (lambda (entry) (getf entry :name)) :test #'string=)
                             "the stop operation participates in command completion")
                (application-operation-call application 'stop-server)
                (test-assert (world-server-stopping-p server)
                             "the interactive stop operation uses the established server shutdown")
                (test-assert (funcall await ':exit
                                      (lambda (event)
                                        (let ((message (getf (rest event) :message)))
                                          (and (stringp message)
                                               (search "world server stopped by autolith stop"
                                                       message)))))
                             "the attached terminal is told the server was stopped by autolith stop"))
           (world-terminal-client-close connection))))))
  nil)

(-> world-server-tests--call-with-terminal-client
    (configuration string function &key (:read-only-p boolean) (:client-version (option string))
                                       (:update-notice (option string)))
    null)
(defun world-server-tests--call-with-terminal-client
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
  (let* ((terminal (make-instance 'queued-recording-terminal :rows 31 :columns 91))
         (screen   (world-terminal-screen-create :terminal terminal))
         (view     (channel-view-create configuration identifier screen :read-only-p read-only-p))
         (attached (sb-thread:make-semaphore))
         (exit     nil)
         (ended-p  nil)
         (thread   nil))
    (test-call-with-function-replacements
     (list (list 'terminal--terminal-mode-or-nil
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
                (setf exit
                      (handler-case
                          (channel-view-run view
                                            :client-version    client-version
                                            :update-notice     update-notice
                                            :attached-function (lambda ()
                                                                 (sb-thread:signal-semaphore attached)))
                        (error (condition)
                          (sb-thread:signal-semaphore attached)
                          (list ':failed :message (princ-to-string condition))))
                      ended-p t))
              :name "Autolith test terminal client"))
       (unwind-protect
            (progn
              (test-assert (and (sb-thread:wait-on-semaphore attached :timeout 20)
                                (not ended-p))
                           "the terminal client attaches to its channel")
              (funcall function
                       (lambda (event)
                         (queued-recording-terminal-enqueue terminal event))
                       (lambda ()
                         (sb-thread:join-thread thread :default nil :timeout 10)
                         (values exit ended-p))
                       view))
         ;; A view that still runs ends at the detach key.
         (queued-recording-terminal-enqueue terminal ':detach)
         (sb-thread:join-thread thread :default nil :timeout 10)
         (world-terminal-client-screen-release screen)))))
  nil)

(-> test-world-server-client-exit () null)
(defun test-world-server-client-exit ()
  "Leave a channel through (exit), Ctrl-C or Ctrl-Z while its work completes."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry       (world-client-entry configuration))
            (identifier  (getf (rest (world-server-tests--open
                                      entry (world-tests--workspace root "detach")))
                               :session-id))
            (host        (world-server--find-host server identifier))
            (application (world-host-application host))
            (controller  (application-input-controller application)))
       (dolist (events (list '((:insert "(exit)") :submit)
                             (list (terminal--decode-editing-event (make-string-input-stream (string (code-char 3)))))
                            (list (terminal--decode-editing-event (make-string-input-stream (string (code-char 26)))))
                            (list (terminal--decode-editing-event (make-string-input-stream (format nil "~C[122;5u" #\Escape))))))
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
                   (world-server-tests--call-with-terminal-client
                    configuration identifier
                    (lambda (type await-exit view)
                       (let ((terminal (world-terminal-screen-terminal (channel-view-screen view))))
                         (test-assert
                          (task-tests--wait-until
                           (lambda ()
                             (let ((output (recording-terminal-output terminal)))
                               (and (search "99.0.0" output) (search "(update)" output))))
                           5)
                          "the transcript shows the cached release and update command if boot is skipped"))
                      (test-assert (world-host-attached-p host)
                                   "the terminal client shows the channel")
                      ;; Compile cold native highlighting before timing the detach event.
                      (application-input-controller--handle-submission controller "(values)" :steer-p nil)
                      (test-assert (task-tests--wait-until
                                    (lambda () (not (application-input-controller-busy-p controller))) 60)
                                   "the host completes its initial Lisp presentation before timed input")
                      (application-input-controller--handle-submission controller source :steer-p nil)
                      (test-assert (sb-thread:wait-on-semaphore started :timeout 5)
                                   "the host runner starts the queued work")
                      (dolist (event events) (funcall type event))
                      (test-assert (multiple-value-bind (exit ended-p) (funcall await-exit)
                                     (and ended-p (null exit)))
                                   "Exit returns the terminal client to the shell.")
                      (test-assert (task-tests--wait-until
                                    (lambda () (not (world-host-attached-p host))) 5)
                                   "Exit releases its client.")
                      (test-assert (and runner (thread-alive-p runner)
                                        (application-input-controller-busy-p controller)
                                        (not (world-server-stopping-p server))
                                        (eq host (world-server--find-host server identifier)))
                                   "detachment does not cancel ongoing work or close its channel")
                      (sb-thread:signal-semaphore gate)
                      (test-assert (sb-thread:wait-on-semaphore completed :timeout 5)
                                   "the same work completes after its client detached")
                      (test-assert (task-tests--wait-until
                                    (lambda () (not (application-input-controller-busy-p controller))) 5)
                                   "the host runner returns to idle after completing its work"))
                    :update-notice (update-availability-notice
                                    (make-instance 'update-availability :tag "v99.0.0" :method ':release)))))
             (sb-thread:signal-semaphore gate)))))))
  nil)

(-> test-world-server-status-line () null)
(defun test-world-server-status-line ()
  "Test status leads with the world server's process and version while a server runs."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore server root))
     (let ((output (test-call-with-function-replacements
                    (list (list 'world-terminal--client-configuration (lambda () configuration)))
                    (lambda ()
                      (with-output-to-string (*standard-output*)
                         (let ((command (parse-command-line (main--top-level-command) '("status"))))
                           (funcall (command-handler command) command)))))))
       (test-assert (and (search "· world server PID" output)
                         (search (princ-to-string (current-process-id)) output))
                    "status names the world server's process first"))))
  nil)

(-> test-world-client-stop-outcomes () null)
(defun test-world-client-stop-outcomes ()
  "Exercise stop CLI acknowledgement, exit observation, styling and failure statuses."
  (with-test-configuration (configuration)
    (let ((pid                         42)
          (present-p                   t)
          (reply                       ':ok)
          (states                      '(:dead))
          (probes                      nil)
          (styles                      nil)
          (styled-p                    t)
          (*world-client-stop-timeout* 0)
          (write-line                  (symbol-function 'world-terminal--write-styled-line))
          (*standard-output*           (make-string-output-stream))
          (*error-output*              (make-string-output-stream)))
      (test-call-with-function-replacements
       (list
        (list 'uiop:quit
              (lambda (status &optional finish-output-p)
                (declare (ignore finish-output-p))
                (throw 'stop-cli-exit status)))
        (list 'world-terminal--client-configuration (lambda () configuration))
        (list 'world-client-entry
              (lambda (client)
                (declare (ignore client))
                (when present-p
                  (cons #P"unused.sexp"
                        (image-daemon:daemon-registry-record :identifier "world" :token "test" :port 1234 :pid pid)))))
        (list 'world-terminal-call
              (lambda (port token operation &key arguments)
                (declare (ignore port token arguments))
                (test-assert (eq operation ':stop) "stop sends one shutdown request")
                (if (eq reply ':transport-error)
                    (error "Transport failed.")
                    (list reply :operation operation :message "Rejected."))))
        (list 'world-terminal--record-stale-p
              (lambda (record condition) (declare (ignore record condition)) nil))
        (list 'world-terminal--status-output-styled-p
              (lambda (stream) (declare (ignore stream)) styled-p))
        (list 'world-terminal--write-styled-line
              (lambda (stream spans enabled-p)
                (push (mapcar #'terminal-span-style spans) styles)
                (funcall write-line stream spans enabled-p)))
        (list 'ls-compat.posix:process-state
              (lambda (actual-pid)
                (test-assert (notany (lambda (line) (member ':success line)) styles)
                             "acknowledgement never reports success before exit")
                (push actual-pid probes)
                (let ((state (if (rest states) (pop states) (first states))))
                  (if (eq state ':error) (error "Inspection failed.") state)))))
       (lambda ()
         (labels ((invoke ()
                    "Return the actual CLI status without exiting the worker."
                    (catch 'stop-cli-exit
                      (main '("stop"))
                      0)))
           (dolist (case '((42 (:dead) :ok t 0)
                           (42 (:alive) :ok t 64)
                           (42 (:unknown) :ok t 64)
                           (42 (:error) :ok t 64)
                           (nil (:dead) :ok t 64)
                           (0 (:dead) :ok t 64)
                           (-1 (:dead) :ok t 64)
                           (42 (:dead) :error t 64)
                           (42 (:dead) :transport-error t 64)
                           (42 (:dead) :ok nil 0)))
             (setf pid       (first case)
                   states    (copy-list (second case))
                   reply     (third case)
                   present-p (fourth case)
                   probes    nil
                   styles    nil)
             (test-assert (= (fifth case) (invoke))
                          "stop succeeds only on confirmed exit or an absent server")
             (test-assert (equal probes (and present-p (eq reply ':ok)
                                             (typep pid '(integer 1 *)) (list pid)))
                          "only an accepted request's positive recorded PID is observed")
             (test-assert (eq (not (null (some (lambda (line) (member ':success line)) styles)))
                              (and present-p (zerop (fifth case))))
                          "only confirmed shutdown receives success styling")
             (when (and present-p (eq reply ':ok))
               (test-assert (some (lambda (line) (member ':notice line)) styles)
                            "the pending shutdown is highlighted as a notice"))
             (get-output-stream-string *standard-output*))
           (let ((*world-client-stop-timeout* 1))
             (setf pid 42 present-p t reply ':ok states '(:alive :unknown :dead)
                   probes nil styles nil)
             (test-assert (zerop (invoke)) "stop waits through a delayed process exit")
             (test-assert (equal probes '(42 42 42))
                          "the process is observed until confirmed absence")
             (test-assert (search (terminal-style-sequence ':success)
                                  (get-output-stream-string *standard-output*))
                          "interactive confirmation emits its trusted success style"))
           (setf states '(:dead) styles nil probes nil styled-p nil)
           (test-assert (zerop (invoke)) "plain output observes the same shutdown lifecycle")
           (test-assert (not (find #\Escape (get-output-stream-string *standard-output*)))
                        "redirected output contains no terminal styles"))))))
  nil)

(-> test-world-client-exit-observation () null)
(defun test-world-client-exit-observation ()
  "Observe bounded PID snapshots without inferring identity or treating errors as exit."
  (let ((calls                       0)
        (state                       ':alive)
        (*world-client-stop-timeout* 0))
    (test-call-with-function-replacements
     (list (list 'ls-compat.posix:process-state
                 (lambda (pid)
                   (test-assert (= pid 42) "only the positive recorded PID is probed")
                   (incf calls)
                   (cond
                     ((eq state ':error)
                      (error "Inspection failed."))
                     ((eq state ':exiting)
                      (if (< calls 3) ':unknown ':dead))
                     (t
                      state)))))
     (lambda ()
       (dolist (pid '(nil 0 -1 "42" 1/2))
         (test-assert (eq ':unknown (world-client--observe-exit pid))
                      "invalid PIDs yield uncertainty"))
       (test-assert (zerop calls) "invalid PIDs never reach the process probe")
       (dolist (case '((:alive :alive) (:dead :dead) (:unknown :unknown)
                       (:error :unknown)))
         (setf state (first case) calls 0)
         (test-assert (eq (second case) (world-client--observe-exit 42))
                      "zero budget returns one immediate observation, including uncertainty")
         (test-assert (= 1 calls) "zero budget never polls again"))
       (let ((*world-client-stop-timeout* 1)
             (start                       (get-internal-real-time)))
         (setf state ':dead calls 0)
         (test-assert (eq ':dead (world-client--observe-exit 42))
                      "confirmed exit completes immediately")
         (test-assert (and (= calls 1)
                           (< (/ (- (get-internal-real-time) start)
                                 internal-time-units-per-second) 0.5))
                      "confirmed exit does not consume the observation budget"))
       (let ((*world-client-stop-timeout* 1))
         (setf state ':exiting calls 0)
         (test-assert (eq ':dead (world-client--observe-exit 42))
                      "uncertain observations may resolve to confirmed absence")
         (test-assert (= calls 3) "observation stops at the first confirmed absence"))
       (let ((*world-client-stop-timeout* 0.02)
             (start                       (get-internal-real-time)))
         (setf state ':alive calls 0)
         (test-assert (eq ':alive (world-client--observe-exit 42))
                      "a live PID remains a snapshot, including possible PID reuse")
         (test-assert (>= calls 2) "the PID is observed again at the deadline")
         (test-assert (< (/ (- (get-internal-real-time) start)
                            internal-time-units-per-second) 0.5)
                      "a short budget caps sleep rather than using a full default interval")))))
  nil)

(-> test-world-server-new-channel () null)
(defun test-world-server-new-channel ()
  "Test (new) lays the new channel out for the current terminal and shows it what was presented before it attached."
  (dolist (presentation '((nil nil 30 90) (t nil 31 97) (t t 37 109)))
    (destructuring-bind (attached-p styled-p rows columns) presentation
      (world-server-tests--call
       (lambda (server configuration root)
         (let* ((entry       (world-client-entry configuration))
                (first-id    (getf (rest (world-server-tests--open
                                          entry (world-tests--workspace root "new")))
                                  :session-id))
                (application (world-host-application (world-server--find-host server first-id)))
                (ui          (application-ui application))
                (terminal    (terminal-ui-terminal ui)))
           (multiple-value-bind (connection seen await)
               (if attached-p
                   (test-world-terminal--present (world-server-tests--session server first-id)
                                             :rows rows :columns columns :styled-p styled-p)
                   (values nil nil nil))
             (declare (ignore seen))
             (unwind-protect
                  (progn
                    (when attached-p
                      (with-terminal-ui-locked (ui)
                        (test-assert (and (= rows (terminal-rows terminal))
                                          (= columns (terminal-columns terminal))
                                          (eq styled-p (not (null (terminal-styled-p terminal)))))
                                     "the current channel is laid out for the terminal client that presents it")))
                    (application--builtin-new-command application)
                    (let* ((hosts  (mapcar #'world-host-channel (world-server--hosts server)))
                           (second (find-if-not (lambda (identifier) (string= identifier first-id)) hosts)))
                      (test-assert (and (= (length hosts) 2)
                                        (string= (conversation-identifier (application-conversation application))
                                                 first-id))
                                   "the old channel keeps its conversation while the new channel runs beside it")
                      (when attached-p
                        (test-assert (and second
                                          (funcall await ':switch
                                                   (lambda (event)
                                                     (equal (getf (rest event) :session-id) second))))
                                     "the terminal is sent to the new channel"))
                      (let* ((next-application (world-host-application (world-server--find-host server second)))
                             (next-ui          (application-ui next-application))
                             (next-terminal    (terminal-ui-terminal next-ui)))
                        (with-terminal-ui-locked (next-ui)
                          (test-assert (and (= rows (terminal-rows next-terminal))
                                            (= columns (terminal-columns next-terminal)))
                                       "the new channel is laid out at the current channel's dimensions before a terminal attaches"))
                        (application-present next-application
                                             (list (terminal-span ':brand "new-channel presentation")))
                        (multiple-value-bind (next-connection next-seen next-await)
                            (test-world-terminal--present (world-server-tests--session server second)
                                                      :rows rows :columns columns :styled-p styled-p)
                          (declare (ignore next-seen))
                          (unwind-protect
                               (test-assert
                                (funcall next-await ':append
                                         (lambda (event)
                                           (let ((entry (getf (rest event) :entry)))
                                             (and (listp entry)
                                                  (find '(:brand "new-channel presentation") entry
                                                        :test #'equal)))))
                                "the terminal that attaches is shown what the new channel presented before, with its style")
                            (world-terminal-client-close next-connection))))))
               (when connection
                 (world-terminal-client-close connection)))))))))
  nil)

(-> test-world-client-new-command () null)
(defun test-world-client-new-command ()
  "Create two distinct unattached channels in the requested workspace through the CLI."
  (world-server-tests--call
   (lambda (server configuration root)
     (test-call-with-function-replacements
      (list (list 'world-terminal--client-configuration (lambda () configuration)))
      (lambda ()
        (let ((identifiers nil))
          (dolist (flag '("-d" "--detached"))
            (let* ((output
                     (with-output-to-string (*standard-output*)
                       (let ((command (parse-command-line (main--top-level-command)
                                                          (list "new" flag (namestring root)))))
                         (funcall (command-handler command) command))))
                   (host (find-if-not (lambda (host)
                                        (member (world-host-channel host) identifiers :test #'equal))
                                      (world-server--hosts server))))
              (test-assert host "each invocation hosts a fresh channel in the same workspace")
              (let* ((identifier (world-host-channel host))
                     (session    (world-server-tests--session server identifier))
                     (status     (rest (world-terminal-status-snapshot session))))
                (push identifier identifiers)
                (test-assert (search (channel-open-command identifier) output)
                             "new prints a usable open command for the channel it created")
                (test-assert (and (equal (getf status :cwd) (world-workspace-name root))
                                  (not (getf status :terminal-client-pid)))
                             "the created channel serves the requested directory without a client")))))))))
  nil)

(-> test-world-server-tell () null)
(defun test-world-server-tell ()
  "Exercise CLI tells and interchannel messages through durable delivery and cold-host scheduling."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests--persisted-conversation configuration "btell11" 1000)
     (world-tests--persisted-conversation configuration "btell22" 2000)
     (world-server--reconcile configuration)
     (world-participant-rename configuration "btell11" "receiver")
     (let ((started nil))
       (test-call-with-function-replacements
        (list (list 'world-terminal--client-configuration (lambda () configuration))
              (list 'world-server--start-host
                    (lambda (candidate &key conversation-id directory arguments)
                      (declare (ignore candidate directory arguments))
                      (push conversation-id started)
                      nil)))
        (lambda ()
          (labels ((drain-wakeups ()
                     "Wait for the server's main thread to finish the queued wakeups."
                     (let ((done-p nil))
                       (world-server--enqueue server (lambda () (setf done-p t)))
                       (test-assert (task-tests--wait-until (lambda () done-p) 10)
                                    "message wakeups complete on the server's main thread")))

                   (delivery (text)
                     "Return the receiver's durable copy of TEXT."
                     (find text (world-inbox-deliveries configuration "btell11")
                           :key #'world-delivery-text :test #'string=)))
            (loop for selector in '("btell11" "b-tell11" "tell11" "receiver" "@RECEIVER")
                  for index from 1
                  for text = (format nil "from CLI ~D" index)
                  do (setf started nil)
                     (let ((output
                             (with-output-to-string (*standard-output*)
                               (let ((command (parse-command-line
                                               (main--top-level-command)
                                               (list "tell" selector text))))
                                 (funcall (command-handler command) command)))))
                       (drain-wakeups)
                       (test-assert
                        (and (equal started '("btell11"))
                             (search (conversation-identifier-display "btell11") output)
                             (delivery text)
                             (eq (world-delivery-sender-kind (delivery text)) ':human))
                        "CLI IDs and agent designators deliver as the person and schedule the cold recipient")))
            (dolist (case '(("receiver" "from another channel" :post)
                            ("btell22" "@receiver please review" :mention)))
              (destructuring-bind (channel text kind) case
                (setf started nil)
                (world-message-send configuration :sender "btell22" :channel channel :text text)
                (drain-wakeups)
                (test-assert (and (equal started '("btell11"))
                                  (delivery text)
                                  (eq (world-delivery-sender-kind (delivery text)) ':agent)
                                  (eq (world-delivery-kind (delivery text)) kind))
                             "a direct message or mention from another channel schedules its cold recipient")))))))))
  nil)

(-> test-world-server-tell-input-dispatch () null)
(defun test-world-server-tell-input-dispatch ()
  "Dispatch CLI Lisp in cold and busy channels without sending it to a model or opening approvals."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests--persisted-conversation configuration "btell31" 1000)
     (world-server--reconcile configuration)
     (world-participant-rename configuration "btell31" "cli-receiver")
     (let ((application nil)
           (picks       0))
       (test-call-with-function-replacements
        (list (list 'world-terminal--client-configuration (lambda () configuration))
              (list 'terminal-ui-select
                    (lambda (&rest arguments)
                      (declare (ignore arguments))
                      (incf picks)
                      nil)))
        (lambda ()
          (labels ((send (selector source)
                     "Submit SOURCE through the CLI and return its acknowledgment."
                     (with-output-to-string (*standard-output*)
                       (let ((command (parse-command-line (main--top-level-command)
                                                          (list "tell" selector source))))
                         (funcall (command-handler command) command))))

                   (operations ()
                     "Return the recipient's durable local evaluations."
                     (conversation-user-operation-snapshot (application-conversation application)))

                   (await-operation (source count)
                     "Wait for the exact SOURCE after COUNT earlier evaluations and return its record."
                     (let ((record nil))
                       (test-assert
                        (task-tests--wait-until
                         (lambda ()
                           (setf record (find source (nthcdr count (operations))
                                              :key  (lambda (item) (getf (rest item) :source))
                                              :test #'string=)))
                         30)
                        (format nil "~S completes in its destination; operations: ~S; turn: ~S"
                                source (operations)
                                (application-input-controller-turn-state
                                 (application-input-controller application))))
                       record)))
            (let* ((source "(format t \"hello from autolith tell\")")
                   (output (send "@CLI-RECEIVER" source)))
              (setf application (world-host-application (world-server--find-host server "btell31")))
              (let ((record (await-operation source 0)))
                (test-assert (and (eq (getf (rest record) :status) ':ok)
                                  (search "hello from autolith tell" (getf (rest record) :result)))
                             "a tell to a cold channel evaluates Lisp and retains captured output"))
              (test-assert (and (search (conversation-identifier-display "btell31") output)
                                (not (search "hello from autolith tell" output)))
                           "tell acknowledges routing without forwarding destination evaluation output"))
            (let* ((source "(permissions :auto)")
                   (count  (length (operations))))
              (send "btell31" source)
              (test-assert (eq (getf (rest (await-operation source count)) :status) ':ok)
                           "an explicit authorized action executes without an interactive choice"))
            (let* ((source "(delete)")
                   (count  (length (operations))))
              (send "tell31" source)
              (let ((record (await-operation source count)))
                (test-assert (and (eq (getf (rest record) :status) ':aborted)
                                  (non-empty-string-p (getf (rest record) :result)))
                             (format nil "bare delete aborts with a refusal explanation: ~S" record))))
            (let* ((controller (application-input-controller application))
                   (source     "(format t \"queued CLI Lisp\")")
                   (count      (length (operations))))
              (test-assert (task-tests--wait-until
                            (lambda () (not (application-input-controller-busy-p controller))) 10)
                           "earlier work finishes before the busy fixture takes ownership")
              (application-input-controller-begin-external-work controller)
              (test-assert (application-input-controller-turn-active-p controller)
                           "the busy fixture owns an active turn")
              (unwind-protect
                   (progn
                     (send "btell31" source)
                     (test-assert (= (length (operations)) count)
                                  "ordinary Lisp waits for the busy channel's idle boundary")
                     (let ((before (length (operations))))
                       (send "btell31" "(delete)")
                       (let ((record (await-operation "(delete)" before)))
                         (test-assert (and (eq (getf (rest record) :status) ':aborted)
                                           (non-empty-string-p (getf (rest record) :result)))
                                      (format nil "busy delete aborts with a refusal explanation: ~S" record)))))
                (application-input-controller-finish-external-work controller))
              (test-assert (eq (getf (rest (await-operation source (1+ count))) :status) ':ok)
                           "deferred CLI Lisp executes through the ordinary work queue"))
            (test-assert (and (zerop picks)
                              (world-channel-find (world-load configuration) "btell31")
                              (null (world-inbox-deliveries configuration "btell31")))
                         "Lisp opens no picker, deletes nothing without confirmation, and never enters message delivery")))))))
  nil)

(-> test-world-server-checkpoint-cancel () null)
(defun test-world-server-checkpoint-cancel ()
  "Test a checkpoint waiting for running work can be cancelled, and the channels go on without it."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry       (world-client-entry configuration))
            (identifier  (getf (rest (world-server-tests--open entry (world-tests--workspace root "c")))
                               :session-id))
            (application (world-host-application (world-server--find-host server identifier)))
            (controller  (application-input-controller application))
            (ran-p       nil)
            (thread      nil))
       (test-assert (not (world-server-cancel-checkpoint server))
                    "with no checkpoint waiting there is nothing to cancel")
       (application-input-controller-begin-external-work controller)
       (unwind-protect
            (progn
              (setf thread (make-thread
                            (lambda ()
                              (world-server-call-quiesced server application
                                                          (lambda () (setf ran-p t))))
                            :name "Autolith world server test cancelled checkpoint"))
              (test-assert (task-tests--wait-until (lambda () (application-world-held-p application)) 10)
                           "the checkpoint holds the channel while its work runs")
              (test-assert (world-server-cancel-checkpoint server)
                           "a waiting checkpoint can be cancelled")
              (sb-thread:join-thread thread :default nil :timeout 30)
              (test-assert (and (not ran-p)
                                (not (application-world-held-p application))
                                (not (world-server-checkpointing-p server)))
                           "the cancelled checkpoint never saves, and the channel goes on"))
         (application-input-controller-finish-external-work controller)))))
  nil)

(-> test-world-server-hosting () null)
(defun test-world-server-hosting ()
  "Exercise hosted startup and reopening."
  (world-server-tests--hosting-lifecycle)
  (world-server-tests--host-failure)
  nil)

(-> world-server-tests--host-failure () null)
(defun world-server-tests--host-failure ()
  "Contain serving and reporting interruptions while another channel responds."
  (dolist (report-failure-p '(nil t))
    (world-server-tests--call
     (lambda (server configuration root)
       (let* ((entry       (world-client-entry configuration))
              (other-id    (getf (rest (world-server-tests--open
                                        entry (world-tests--workspace root "healthy"))) :session-id))
              (workspace   (uiop:ensure-directory-pathname
                            (world-tests--workspace root "interrupted")))
              (failure     (make-condition 'world-server-test-interruption
                                           :report-failure-p report-failure-p))
              (serve       (symbol-function 'application-serve))
              (failed-host nil)
              (lease       nil)
              (observed    nil)
              (connection  (test-world-terminal--present
                            (world-server-tests--session server other-id))))
         (unwind-protect
              (progn
                (test-call-with-function-replacements
                 (list (list 'application-serve
                             (lambda (application &rest arguments)
                               (if (equal workspace (config :working-directory
                                                            (application-configuration application)))
                                   (progn
                                     (setf failed-host (world-server--find-host
                                                        server (conversation-identifier
                                                                (application-conversation application)))
                                           lease       (application-conversation-lease application))
                                     (error failure))
                                   (apply serve application arguments)))))
                 (lambda ()
                   (handler-case (world-server-open server (list :directory (namestring workspace)))
                     (serious-condition (condition) (setf observed condition)))
                   (test-assert (and failed-host
                                     (task-tests--wait-until
                                      (lambda () (eq (world-host-state failed-host) ':retired)) 20)
                                     (eq (world-host-failure failed-host) failure)
                                     (typep observed 'world-error)
                                     (not (conversation-lease-held-p lease)))
                                "the original serving interruption is available after cleanup releases the lease")))
                (let ((output       (make-string-output-stream))
                      (dispatch     (symbol-function 'world-server--dispatch))
                      (write-packet (symbol-function 'daemon-write-packet)))
                  (test-call-with-function-replacements
                   (list (list 'world-server--dispatch
                               (lambda (candidate operation arguments)
                                 (if (and (eq candidate server) (eq operation ':open))
                                     (error failure)
                                     (funcall dispatch candidate operation arguments))))
                         (list 'daemon-write-packet
                               (lambda (stream packet)
                                 (if (eq stream output)
                                     (write packet :stream stream :readably t)
                                     (funcall write-packet stream packet)))))
                   (lambda ()
                     (world-server--handle-request
                      (world-server-runtime server)
                      '(:world-terminal-request :operation :open :arguments nil)
                      :stream output)))
                  (let* ((*read-eval* nil)
                         (reply       (read-from-string (get-output-stream-string output))))
                    (test-assert (and (eq (first reply) ':error)
                                      (stringp (getf (rest reply) :message))
                                      (zerop (world-server-open-count server)))
                                 "a dispatch interruption produces an error reply and releases open admission")))
                (test-assert (and (getf (world-terminal-client-call connection ':state) :state)
                                  (member other-id (world-server--channels-of entry) :test #'equal))
                             "another hosted channel responds after serving and request failures"))
           (world-terminal-client-close connection))))))
  nil)

(-> world-server-tests--hosting-lifecycle () null)
(defun world-server-tests--hosting-lifecycle ()
  "Test opening, sharing, closing and resuming channels through a world server."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((workspace (world-tests--workspace root "project"))
            (entry     (world-client-entry configuration))
            (opened    (world-server-tests--open entry workspace))
            (first-id  (getf (rest opened) :session-id)))
       (test-assert (and entry
                         (non-empty-string-p first-id)
                         (getf (rest opened) :started-p))
                    "the first open of a directory starts a channel there")
       (test-assert (eql (getf (rest (rest (world-terminal--find-record configuration first-id))) :pid)
                         (current-process-id))
                    "the opened channel publishes its own endpoint from the server")
       (test-assert (string= workspace
                             (world-host-workspace (world-server--find-host server first-id)))
                    "the channel works in the opened directory")
       (test-assert (equal (world-server--channels-of entry) (list first-id))
                    "the server lists the channel it hosts")
       ;; An empty conversation never reaches disk, so give the channel a
       ;; history the world can find again after it closes.
       (conversation-append-user-message
        (application-conversation
         (world-host-application (world-server--find-host server first-id)))
        "keep this channel")
       (let ((joined (world-server-tests--open entry workspace)))
         (test-assert (and (string= (getf (rest joined) :session-id) first-id)
                           (not (getf (rest joined) :started-p)))
                      "a second open of the directory joins the uncontrolled channel"))
       (let ((session (world-server-tests--session server first-id)))
         (test-assert (and (eq (first (world-terminal-call (image-daemon:daemon-runtime-port session)
                                                   (image-daemon:daemon-runtime-token session)
                                                   ':attach
                                                   :arguments (list :mode ':control :rows 31 :columns 91)))
                               ':error)
                           (not (world-host-attached-p (world-server--find-host server first-id))))
                      "a hosted channel answers the attach operation of an older terminal client with an error"))
       (multiple-value-bind (connection seen await)
           (test-world-terminal--present (world-server-tests--session server first-id) :client-pid 424242)
         (declare (ignore seen))
         (unwind-protect
              (let* ((host       (world-server--find-host server first-id))
                     (other      (world-server-tests--open entry workspace))
                     (other-id   (getf (rest other) :session-id))
                     (other-host (world-server--find-host server other-id)))
                (test-assert (and (eq (first (world-terminal-client-connection-attached connection))
                                      ':attached)
                                  (funcall await ':reset)
                                  (world-host-attached-p host))
                             "a terminal attaches to the hosted channel as a client that presents it")
                (let ((status (rest (getf (world-terminal-client-call connection ':state) :state))))
                  (test-assert (and (getf status :terminal-attached-p)
                                    (eql (getf status :terminal-client-pid) 424242))
                               "the channel's status says a terminal shows it and names its process"))
                (test-assert (and (getf (rest other) :started-p)
                                  (not (string= other-id first-id))
                                  other-host
                                  (string= workspace (world-host-workspace other-host)))
                             "opening the directory of a controlled channel starts another channel")
                (test-assert (equal (sort (world-server--channels-of entry) #'string<)
                                    (sort (list first-id other-id) #'string<))
                             "the server lists both channels")
                (world-terminal-query-record entry ':close (list :channel other-id))
                ;; The host leaves the server only after its session released
                ;; every resource, including the endpoint record.
                (test-assert (task-tests--wait-until
                              (lambda () (not (member other-host (world-server--hosts server))))
                              20)
                             "closing a channel ends its session")
                (test-assert (and (null (world-server--find-host server other-id))
                                  (null (world-terminal--find-record-or-nil configuration other-id)))
                             "a closed channel unpublishes its endpoint"))
           (world-terminal-client-close connection)))
       (test-assert (task-tests--wait-until
                     (lambda ()
                       (not (world-host-attached-p (world-server--find-host server first-id))))
                     5)
                    "the terminal's departure releases the channel")
       (test-assert (world-host-live-p (world-server--find-host server first-id))
                    "a channel outlives the terminal that left without detaching")
       (world-terminal-query-record entry ':close (list :channel first-id))
       (test-assert (task-tests--wait-until
                     (lambda () (null (world-server--hosts server)))
                     20)
                    "closing the last channel leaves the server running without channels")
       (test-assert (getf (rest (world-terminal-query-record entry ':status)) :status)
                    "the server answers with no channels open")
       (let ((resumed (world-server-tests--open entry workspace)))
         (test-assert (and (getf (rest resumed) :started-p)
                           (string= (getf (rest resumed) :session-id) first-id))
                      "opening the directory again resumes its latest channel")
         ;; The composer is the terminal client's, so the client's view recalls the input.
         (world-server-tests--call-with-terminal-client
          configuration first-id
          (lambda (type await-exit view)
            (declare (ignore await-exit))
            (let* ((ui     (channel-view-ui view))
                   (editor (terminal-ui-editor ui)))
              (flet ((composer-p (text)
                       "Wait until the terminal's composer holds TEXT and return whether it does."
                       (task-tests--wait-until
                        (lambda () (string= text (line-editor-text editor))) 10)))
                (let ((given-p (task-tests--wait-until
                                (lambda ()
                                  (find "keep this channel" (line-editor-history editor)
                                        :test #'equal))
                                10)))
                  (test-assert given-p
                               "the terminal that attaches to a reopened channel is given its durable input")
                  (when given-p
                    (with-terminal-ui-locked (ui)
                      (line-editor-set-text editor "draft" :cursor 2))
                    (funcall type ':history-previous)
                    (test-assert (composer-p "keep this channel")
                                 "a reopened channel immediately recalls its durable input")
                    (funcall type ':history-next)
                    (test-assert (and (composer-p "draft")
                                      (= 2 (line-editor-cursor editor)))
                                 "the reopened channel restores its draft after recall"))))))))
       (world-terminal-query-record entry ':close (list :channel first-id))
       (test-assert (task-tests--wait-until
                     (lambda () (null (world-server--hosts server)))
                     20)
                    "the resumed channel closes again")
       (let ((lease (conversation-lease-acquire configuration first-id)))
         (unwind-protect
              (let ((fresh (world-server-tests--open entry workspace)))
                (test-assert (and (getf (rest fresh) :started-p)
                                  (not (string= (getf (rest fresh) :session-id) first-id)))
                             "a channel whose conversation another process holds is skipped"))
           (conversation-lease-release lease)))
       (test-assert (handler-case
                        (progn
                          (world-terminal-query-record entry ':open (list :directory "/nonexistent/autolith"))
                          nil)
                      (world-terminal-error (condition)
                        (search "does not exist" (autolith-error-message condition))))
                    "opening a missing directory is refused")
       (test-assert (handler-case
                        (progn
                          (world-terminal-query-record entry ':close (list :channel "nosuch1"))
                          nil)
                      (world-terminal-error (condition)
                        (search "not open" (autolith-error-message condition))))
                    "closing an unknown channel is refused"))))
  nil)

(-> test-world-server-switch () null)
(defun test-world-server-switch ()
  "Test (open) asking the controlling terminal to move to another channel."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry       (world-client-entry configuration))
            (workspace-a (world-tests--workspace root "a"))
            (workspace-b (world-tests--workspace root "b"))
            (id-a        (getf (rest (world-server-tests--open entry workspace-a)) :session-id))
            (id-b        (getf (rest (world-server-tests--open entry workspace-b)) :session-id))
            (application (world-host-application (world-server--find-host server id-a)))
            (presented   nil))
       (test-call-with-function-replacements
        (list (list 'application-present
                    (lambda (application entry &key identifier)
                      (declare (ignore application identifier))
                      (push entry presented))))
        (lambda ()
          (application--builtin-open-command application id-a)
          (test-assert (search "already" (terminal--spans-text (first presented)))
                       "switching to the channel the terminal is in changes nothing")
          (application--builtin-open-command application (conversation-identifier-display id-b))
          (test-assert (search "no terminal controls" (terminal--spans-text (first presented)))
                       "without a controller there is no terminal to move")
          (multiple-value-bind (connection seen await)
              (test-world-terminal--present (world-server-tests--session server id-a))
            (declare (ignore seen))
            (unwind-protect
                 (progn
                   (test-assert (application-controlling-client application)
                                "the terminal client that attached controls the channel")
                   (setf presented nil)
                   (application--builtin-open-command application (conversation-identifier-display id-b))
                   (test-assert (null presented)
                                "a controlled channel switches without a line about it")
                   (test-assert (funcall await ':switch
                                         (lambda (event)
                                           (equal (getf (rest event) :session-id) id-b)))
                                "the controller is sent the switch request naming the channel"))
              (world-terminal-client-close connection)))
          (setf presented nil)
          (test-assert (and (eq (application--builtin-open-command application "zzzzzzz") ':continue)
                            (= 1 (length presented))
                            (search "zzzzzzz" (terminal--spans-text (first presented))))
                       "an unknown channel is identified in one presented line, not signaled"))))))
  nil)

(-> test-world-server-startup-reservations () null)
(defun test-world-server-startup-reservations ()
  "Exercise shared construction, unrelated admission, status and checkpoint cancellation."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((workspace-a  (world-tests--workspace root "reservation-a"))
            (workspace-b  (world-tests--workspace root "reservation-b"))
            (entry        (world-client-entry configuration))
            (ready        (world-server-tests--open entry workspace-b))
            (identifier-b (getf (rest ready) :session-id))
            (build        (symbol-function 'application--build))
            (lease        (symbol-function 'conversation-lease-acquire))
            (load         (symbol-function 'conversation-load))
            (entered      (sb-thread:make-semaphore))
            (release      (sb-thread:make-semaphore))
            (b-ready      (sb-thread:make-semaphore))
            (threads      nil)
            (results      (make-array 3 :initial-element nil))
            (builds 0) (leases 0) (loads 0)
            (checkpoint nil) (checkpoint-ran-p nil))
       (test-call-with-function-replacements
        (list
         (list 'application--build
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
                 (apply load arguments))))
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
                                "A construction reaches its deterministic latch")
                   (open-on-thread 1 (list :directory workspace-a))
                   (open-on-thread 2 (list :channel identifier-b) b-ready)
                   (test-assert (and (sb-thread:wait-on-semaphore b-ready :timeout 20)
                                     (eq (first (aref results 2)) ':ok)
                                     (= builds 1) (zerop loads))
                                "ready B opens with no transcript loads while A construction is blocked")
                   (let* ((status  (world-server-status server))
                          (startup (find ':building (getf (rest status) :startups)
                                         :key (lambda (state) (getf state :phase)))))
                     (test-assert (and startup
                                       (getf startup :pending-p)
                                       (null (aref results 0))
                                       (null (aref results 1))
                                       (<= (getf (getf startup :timings) :reserved-at)
                                           (getf (getf startup :timings) :build-started-at))
                                       (>= (getf (getf startup :timings) :lock-wait) 0)
                                       (= builds 1))
                                  "status identifies one owned construction and both pending waiters"))
                   (setf checkpoint
                         (make-thread
                          (lambda ()
                            (world-server--call-with-quiescer
                             server :application (world-host-application (world-server--find-host server identifier-b))
                             :reconnect-id       "reservation-test"
                             :function           (lambda () (setf checkpoint-ran-p t))))
                          :name "Autolith reservation test checkpoint"))
                   (test-assert (and (task-tests--wait-until (lambda () (world-server-holding-p server)) 10)
                                     (not (world-server-checkpointing-p server))
                                     (world-server-cancel-checkpoint server))
                                "checkpoint admission waits for construction while status and cancellation remain available")
                   (join-thread checkpoint)
                   (setf checkpoint nil)
                   (test-assert (not checkpoint-ran-p) "cancellation prevents entry into the save boundary"))
              (sb-thread:signal-semaphore release)
              (when checkpoint (world-server-cancel-checkpoint server) (join-thread checkpoint))
              (dolist (thread threads) (join-thread thread)))
            (let* ((first (aref results 0)) (second (aref results 1))
                   (identifier (and (listp first) (getf (rest first) :session-id)))
                   (host       (and identifier (world-server--find-host server identifier))))
              (test-assert (and host (listp second)
                                (equal identifier (getf (rest second) :session-id))
                                (not (eq (getf (rest first) :started-p) (getf (rest second) :started-p)))
                                (= builds 1) (= leases 1)
                                (= 1 (count identifier (world-server--hosts server) :key #'world-host-channel :test #'equal))
                                (conversation-lease-held-p (application-conversation-lease (world-host-application host))))
                           "all A waiters settle on one host, one construction owner and one live lease"))))))
     (world-server-tests--startup-failure server configuration root)))
  nil)

(-> world-server-tests--startup-failure (world-server configuration pathname) null)
(defun world-server-tests--startup-failure (server configuration root)
  "Settle shared construction and spawn failures while an existing channel responds."
  (let* ((workspace  (uiop:ensure-directory-pathname
                      (world-tests--workspace root "failed-construction")))
         (other      (first (world-server--hosts server)))
         (connection (test-world-terminal--present
                      (world-server-tests--session server (world-host-channel other))))
         (failure    (make-condition 'world-server-test-interruption))
         (build      (symbol-function 'application--build))
         (await      (symbol-function 'world-server--wait-startup))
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
             (list 'application--build
                   (lambda (candidate &rest arguments)
                     (when (equal workspace (config :working-directory candidate))
                       (incf builds)
                       (sb-thread:signal-semaphore entered)
                       (sb-thread:wait-on-semaphore release)
                       (error failure))
                     (apply build candidate arguments)))
             (list 'world-server--wait-startup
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
                    (world-server-open server (list :directory (world-tests--workspace root "failed-spawn")))
                  (serious-condition (condition) (setf observed condition)))))
             (let ((startup (first (world-server-startups server))))
               (test-assert (and (eq observed failure)
                                 (eq (world-startup-failure startup) failure)
                                 (eq (world-startup-phase startup) ':failed))
                            "a thread-spawn interruption is published as the original startup failure")))
           (test-assert (and (getf (world-terminal-client-call connection ':state) :state)
                             (world-host-live-p other)
                             (world-client-entry configuration))
                        "another channel and the world endpoint respond after startup interruptions"))
      (world-terminal-client-close connection)))
  nil)

(-> test-world-server-starting-host () null)
(defun test-world-server-starting-host ()
  "Test an open joins a host that is still starting instead of starting another."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((workspace (world-tests--workspace root "a"))
            (channel
             (conversation-create
              (configuration-copy configuration :working-directory workspace)
              :identifier "bstart1"))
            (terminal  (make-instance 'recording-terminal :columns 80))
            (starting
             (make-instance 'world-host :application
                            (make-instance 'application :configuration
                                           (configuration-copy configuration
                                                               :working-directory
                                                               workspace)
                                           :conversation channel :ui
                                           (terminal-ui-create :terminal
                                                               terminal))))
            (started   nil))
       (unwind-protect
           (test-call-with-function-replacements
            (list
             (list 'world-server--start-host
                   (lambda (candidate &rest arguments)
                     (declare (ignore candidate))
                     (push arguments started)
                     (values starting t))))
            (lambda ()
              (with-lock-held ((world-server-lock server))
                (push starting (world-server-hosts server)))
              (multiple-value-bind (host started-p)
                  (world-server--host-for server (list :channel "bstart1"))
                (test-assert
                 (and (eq host starting) (not started-p) (null started))
                 "an open of a starting channel waits for its host"))
              (multiple-value-bind (host started-p)
                  (world-server--host-for server (list :directory workspace))
                (test-assert
                 (and (eq host starting) (not started-p) (null started))
                 "an open of its workspace joins the starting host nobody controls"))
              (setf (world-host-failure starting) (make-condition 'error)
                    (world-host-state starting) ':retired)
              (world-channel-register configuration "bstart1" :workspace workspace)
              (multiple-value-bind (host started-p)
                  (world-server--host-for server (list :channel "bstart1"))
                (test-assert
                 (and (eq host starting) started-p (= (length started) 1))
                 "a host that failed to start no longer holds its channel"))))
         (with-lock-held ((world-server-lock server))
           (setf (world-server-hosts server)
                 (remove starting (world-server-hosts server))))))))
  nil)

(-> test-world-server-launch-options () null)
(defun test-world-server-launch-options ()
  "Test a new channel takes the launch options stated, and a running one refuses those it cannot change."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry     (world-client-entry configuration))
            (workspace (world-tests--workspace root "a"))
            (id        (getf (rest (world-server-tests--open entry workspace
                                                             :launch '(:immutable-p t)))
                             :session-id))
            (host      (world-server--find-host server id))
            (built     (application-configuration (world-host-application host))))
       (test-assert (config :immutable-p built)
                    "a new channel is built with the immutable mode the open states")
       (test-assert (string= (getf (rest (world-server-tests--open
                                          entry workspace :launch '(:immutable-p t)))
                                   :session-id)
                             id)
                    "an open stating what the channel already runs joins it")
       (test-assert (and (string= (getf (rest (world-terminal-query-record
                                               entry ':open
                                               (list :channel id
                                                     :launch  '(:permission-mode :full-access)
                                                     :rows 30 :columns 90 :styled-p nil)))
                                        :session-id)
                                  id)
                         (eq (application-permission-mode (world-host-application host))
                             ':full-access))
                    "a permission mode stated explicitly takes effect on a channel nobody controls")
       (test-call-with-function-replacements
         (list (list 'world-terminal--live-job-count
                     (lambda (application)
                       (declare (ignore application))
                       1)))
        (lambda ()
          (test-assert (and (handler-case
                                (progn (world-terminal-query-record
                                        entry ':open
                                        (list :channel id
                                              :launch  '(:permission-mode :ask)
                                              :rows 30 :columns 90 :styled-p nil))
                                       nil)
                              (autolith-error (condition)
                                (search "while it is working" (autolith-error-message condition))))
                            (eq (application-permission-mode (world-host-application host))
                                ':full-access))
                       "a channel running a job keeps its permission mode and refuses the open that would change it")))
       (test-assert (handler-case
                        (progn (world-server-tests--open entry (world-tests--workspace root "b")
                                                         :launch '(:provider "other"))
                               nil)
                      (autolith-error (condition)
                        (search "--provider" (autolith-error-message condition))))
                    "a provider without a model is refused for a new channel, as on the command line")
       (let* ((workspace (world-tests--workspace root "immutable"))
              (original  (getf (rest (world-server-tests--open entry workspace))
                               :session-id))
              (other     (getf (rest (world-server-tests--open entry workspace
                                                             :launch '(:immutable-p t)))
                               :session-id)))
         (test-assert (and other (not (string= other original))
                           (config :immutable-p
                                   (application-configuration
                                    (world-host-application
                                     (world-server--find-host server other)))))
                      "a workspace open with a conflicting option gets another channel that takes it")))))
  nil)

(-> test-world-server-resume-order () null)
(defun test-world-server-resume-order ()
  "Test a workspace opens its latest touched conversation, not its newest channel record."
  (with-test-configuration (configuration)
    (world-tests--persisted-conversation configuration "bolder1" 1000)
    (world-tests--persisted-conversation configuration "bnewer2" 2000)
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
         (test-assert (equal (world-server--latest-candidates server workspace)
                             '(("bolder1") ("bnewer2")))
                      "the conversation written last comes first whatever its channel's record says")
         (test-assert (null (world-server--latest-candidates server "/nowhere/"))
                      "another workspace has no candidates")))))
  nil)

(-> test-world-server-open-latest-touched () null)
(defun test-world-server-open-latest-touched ()
  "Open the newest unattached channel across hosted and cold candidates, streaming real milestones."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry     (world-client-entry configuration))
            (workspace (world-tests--workspace root "a"))
            (hosted    (getf (rest (world-server-tests--open entry workspace)) :session-id)))
       (world-tests--persisted-conversation
        (configuration-copy configuration :working-directory workspace) "blater1" 1000)
       (world-server--reconcile configuration)
       (let ((dates (list (cons hosted 6000) (cons "blater1" 5000)))
             (steps nil))
         (test-call-with-function-replacements
          (list (list 'conversation-storage-write-date
                      (lambda (pathname)
                        (or (rest (assoc (pathname-name pathname) dates :test #'string=)) 0))))
          (lambda ()
            (flet ((open-latest (&key latest-p)
                     "Open through the client transport and record its loading notifications."
                     (setf steps nil)
                     (handler-bind ((channel-loading-progress
                                      (lambda (progress)
                                        (push (channel-loading-progress-step progress) steps))))
                       (world-client-open configuration :directory workspace :switch-p t :latest-p latest-p))))
              (multiple-value-bind (identifier started-p) (open-latest)
                (test-assert (and (string= identifier hosted) (not started-p))
                             "the newest unattended hosted channel wins over a cold channel")
                (test-assert (equal (reverse steps) '(1 2 5 6))
                             "reuse skips history and initialization milestones"))
              (setf (rest (assoc hosted dates :test #'string=)) 1000)
              (multiple-value-bind (identifier started-p) (open-latest :latest-p t)
                (test-assert (and started-p (string= identifier "blater1"))
                             "a newer cold channel wins over the hosted channel")
                (test-assert (equal (reverse steps) '(1 2 3 4 5 6))
                             "cold loading streams its milestones before the final response"))
              (multiple-value-bind (identifier started-p) (open-latest :latest-p t)
                (test-assert (and (string= identifier "blater1") (not started-p))
                             "the next open reuses the loaded newest channel"))
              (let ((connection (test-world-terminal--present
                                 (world-server-tests--session server "blater1"))))
                (unwind-protect
                     (progn
                       (multiple-value-bind (identifier started-p) (open-latest :latest-p t)
                         (test-assert (and (string= identifier "blater1") (not started-p))
                                      "CLI latest selection does not change when a terminal attaches"))
                       (multiple-value-bind (identifier started-p) (open-latest)
                         (test-assert (and (string= identifier hosted) (not started-p))
                                      "other directory opens still seek an unattended host")))
                  (world-terminal-client-close connection))))))))))
  nil)

(-> test-world-server-startup-inbox () null)
(defun test-world-server-startup-inbox ()
  "Open an empty world's inbox, reuse it, then create a separate workspace channel."
  (world-server-tests--call
   (lambda (server configuration root)
     (let ((workspace (world-tests--workspace root "launch")))
       (test-assert (null (world-inbox-channel (world-load configuration)))
                    "the cold world has no inbox yet")
       (multiple-value-bind (identifier started-p)
           (world-client-open configuration :inbox-p t :switch-p t)
         (test-assert (and started-p
                           (equal identifier (channel-identifier (world-ensure-inbox configuration))))
                      "the first startup opens the durable inbox")
         (multiple-value-bind (warm reused-started-p)
             (world-client-open configuration :inbox-p t :switch-p t)
           (test-assert (and (equal warm identifier) (not reused-started-p))
                        "a warm startup reuses the same inbox"))
         (multiple-value-bind (new new-started-p)
             (world-client-open configuration :directory workspace :latest-p t :switch-p t)
            (let* ((host        (world-server--find-host server new))
                   (application (world-host-application host)))
              (test-assert (and new-started-p (not (equal identifier new))
                                (string= (world-host-workspace host) (world-workspace-name workspace)))
                           "open without a local top-level channel starts one in the workspace")
              (multiple-value-bind (reopened restarted-p)
                  (world-client-open configuration :directory workspace :latest-p t :switch-p t)
                (test-assert (and (equal new reopened) (not restarted-p))
                             "reopen also finds the workspace channel before its first message"))
              (conversation-append-user-message (application-conversation application) "keep this channel")
              (application-world-sync application)
              (let* ((world   (world-load configuration))
                     (channel (world-channel-find world new)))
                (test-assert (and channel (world-channel-top-level-p world channel)
                                  (string= (channel-workspace channel) (world-workspace-name workspace)))
                             "the workspace channel enters the world after its first message"))))
         (test-assert (equal identifier (world-client-open configuration :channel identifier :latest-p t
                                                                        :directory workspace :switch-p t))
                      "an explicit ID takes precedence over the workspace selector")))))
  nil)

(-> test-world-server-generation-warning-once () null)
(defun test-world-server-generation-warning-once ()
  "Test the checkpoint warning shows in the first channel a world server opens, not in each."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore configuration root))
     (test-assert (and (world-server-take-generation-warning server)
                       (not (world-server-take-generation-warning server))
                       (not (world-server-take-generation-warning server)))
                  "only the first channel takes the warning")))
  nil)

(-> test-world-server-open-passes-damage () null)
(defun test-world-server-open-passes-damage ()
  "Test a workspace open passes over a channel whose conversation cannot be loaded, and names it."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((workspace (world-tests--workspace root "a"))
            (local     (configuration-copy configuration :working-directory workspace))
            (broken    (world-tests--persisted-conversation local "bbroken1" 1000)))
       (world-tests--persisted-conversation local "bgood1" 1000)
       (world-server--reconcile configuration)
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
                (world-server--host-for server (list :directory workspace))
              (test-assert (and started-p (string= (world-host-channel host) "bgood1"))
                           "the damaged newest channel is passed over for the next one")
              (test-assert (equal (mapcar #'first skipped) '("bbroken1"))
                           "the open names the channel it passed over"))))))))
  nil)

(-> test-world-server-open-constraints () null)
(defun test-world-server-open-constraints ()
  "Test an explicit fresh open bypasses a running channel and MCP settings cannot replace its tools."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore server))
     (let* ((entry     (world-client-entry configuration))
            (workspace (world-tests--workspace root "a"))
            (opened    (getf (rest (world-server-tests--open entry workspace)) :session-id))
            (fresh     (getf (rest (world-server-tests--open entry workspace :new-p t)) :session-id)))
       (test-assert (and (stringp fresh) (not (equal fresh opened)))
                    "an explicit fresh open bypasses a running channel in the same workspace")
       (test-assert (handler-case
                        (progn (world-server-tests--open entry workspace
                                                         :channel     opened
                                                         :mcp-servers '((:object "name" "editor")))
                               nil)
                      (world-terminal-error (condition)
                        (search "cannot take the editor's MCP servers"
                                (autolith-error-message condition))))
                    "a running channel refuses launch-time MCP servers"))))
  nil)

(-> test-world-client-script-submissions () null)
(defun test-world-client-script-submissions ()
  "Test piped input splits into submissions: a line each, a Lisp form until it closes, blank lines skipped."
  (loop for (input expected) in
        '(("one~%~%two~%" ("one" "two"))
          ("(+ 1~%   2)~%next" ("(+ 1
   2)" "next"))
          ("(print \")\")~%after" ("(print \")\")" "after"))
          ("(list ; a comment )~%  3)" ("(list ; a comment )
  3)"))
          ("(list #| ) #| nested |# |#~%  3)~%next"
           ("(list #| ) #| nested |# |#
  3)" "next"))
          ("(list |)|~%  3)~%next" ("(list |)|
  3)" "next"))
          ("two forms (on one line)~%next" ("two forms (on one line)" "next"))
          ("(one) (two)~%next" ("(one) (two)" "next"))
          (")~%next" (")" "next"))
          ("#.(error \"Read-time evaluation\")~%next"
           ("#.(error \"Read-time evaluation\")" "next"))
          ("(unfinished~%" ("(unfinished")))
        do (let ((stream (make-string-input-stream (format nil input)))
                 (found  nil))
             (loop for submission = (world-client--next-submission stream)
                   while submission
                   do (push submission found))
             (test-assert (equal (nreverse found) expected)
                          (format nil "~S splits into ~S" input expected))))
  nil)

(-> test-world-client-script () null)
(defun test-world-client-script ()
  "Test piped input runs in a new channel of the world server, one submission after another, then closes it."
  (world-server-tests--call
   (lambda (server configuration root)
     (let ((output (make-string-output-stream)))
       (world-client-run-script
        (configuration-copy configuration :working-directory (world-tests--workspace root "a"))
        :input  (make-string-input-stream (format nil "(status)~%~%(status)~%"))
        :output output)
       (let ((text (get-output-stream-string output)))
          (test-assert (and (= 2 (test-substring-count "› (status)" text))
                           (= 2 (test-substring-count "conversation" text)))
                      (format nil "each submission is echoed and followed by its output: ~A" text)))
       (test-assert (task-tests--wait-until
                     (lambda ()
                       (null (with-lock-held ((world-server-lock server))
                               (copy-list (world-server-hosts server)))))
                     10)
                    "the channel started for the script closes after it"))))
  nil)

(-> test-world-client-foreign-server () null)
(defun test-world-client-foreign-server ()
  "Test that a client keeps a server of another installation that hosts a channel and replaces one without channels.

The first client has another source root. The second client has another
Autolith version."
  (with-test-configuration (configuration root)
    (configuration-ensure-directories configuration)
    (test-call-with-function-replacements
     (world-server-tests--stubs)
     (lambda ()
       (let* ((server   (world-server-create configuration :permission-mode ':auto))
              (main     (make-thread (lambda () (world-server-serve server))
                                     :name "Autolith world server installation test"))
              (exited-p nil)
              (started  nil))
         (flet ((exit-server ()
                  "End the server as its process ends: after its main thread returns, shut it down once."
                  (unless exited-p
                    (setf exited-p t)
                    (world-server-stop server)
                    (test-assert (task-tests--wait-until (lambda () (not (thread-alive-p main))) 30)
                                 "the main thread of the stopped server returns")
                    (image-daemon:daemon-stop-thread main)
                    (world-server--shutdown server))))
           (unwind-protect
                (let* ((entry   (world-client-entry configuration))
                       (channel (getf (rest (world-server-tests--open entry (world-tests--workspace root "a")))
                                      :session-id)))
                  (test-assert
                   (handler-case
                       (progn
                         (world-client--entry (configuration-copy configuration :source-root root))
                         nil)
                     (world-server-installation-error (condition)
                       (= 1 (world-server-installation-error-channel-count condition))))
                   "a client of another source root refuses a server that hosts a channel")
                  (test-assert (not (world-server-stopping-p server))
                               "the refused server keeps serving its channel")
                  (world-terminal-query-record entry ':close (list :channel channel))
                  (test-assert (task-tests--wait-until (lambda () (null (world-server--hosts server))) 10)
                               "the closed channel leaves the server")
                  (test-call-with-function-replacements
                   (list (list 'world-client--observe-exit
                               (lambda (pid)
                                 (declare (ignore pid))
                                 ;; The test server shares this process, so its end stands for the exit.
                                 (exit-server)
                                 ':dead))
                         (list 'world-client-start-server
                               (lambda (configuration &rest arguments)
                                 (declare (ignore arguments))
                                 (push configuration started)
                                 (list ':replacement))))
                   (lambda ()
                     (let ((*autolith-version* "0.0.0-other"))
                       (test-assert (equal (world-client--entry configuration) '(:replacement))
                                    "a client of another version starts its own server"))))
                  (test-assert (and exited-p (= 1 (length started)))
                               "the client stops the server without channels before it starts its own"))
             (exit-server)))))))
  nil)

(-> world-server--channels-of (cons) list)
(defun world-server--channels-of (entry)
  "Return the channel identifiers the world ENTRY reports."
  (getf (rest (getf (rest (world-terminal-query-record entry ':status)) :status)) :channels))

(-> world-terminal--find-record-or-nil (configuration string) (option cons))
(defun world-terminal--find-record-or-nil (configuration identifier)
  "Return the endpoint entry of IDENTIFIER, or NIL when none is published."
  (handler-case
      (world-terminal--find-record configuration identifier)
    (world-terminal-error ()
      nil)))

(-> world-server-tests--session-lock-order () null)
(defun world-server-tests--session-lock-order ()
  "Exercise admission from a controller callback without acquiring its mutex again."
  (let* ((application (make-instance 'application))
         (controller  (make-instance 'application-input-controller :application application))
         (session     (make-instance 'channel-endpoint :application application))
         (failure     (make-condition 'simple-error :format-control "Session test failure.")))
    (setf (application-input-controller application) controller)
    (with-lock-held ((application-input-controller-lock controller))
      (with-lock-held ((image-daemon:daemon-runtime-lock session))
        (dolist (state '(:healthy :stopping :closing :failed-runtime :failed-controller
                         :stopped-controller))
          (setf (image-daemon:daemon-runtime-stopping-p session) (eq state ':stopping)
                (channel-endpoint-closing-p session) (eq state ':closing)
                (image-daemon:daemon-runtime-failure session)
                (when (eq state ':failed-runtime) failure)
                (application-input-controller-failure controller)
                (when (eq state ':failed-controller) failure)
                (application-input-controller-stopping-p controller)
                (eq state ':stopped-controller))
          (test-assert (eq (channel-endpoint-admits-attachment-p session)
                           (eq state ':healthy))
                       (format nil "admission observes ~S without reversing controller/runtime lock order"
                               state))))))
  nil)

(-> test-world-server-checkpoint-quiescence () null)
(defun test-world-server-checkpoint-quiescence ()
  "Test a checkpoint waits for the work under way, pauses every channel until only the server's thread lives, then serves them again."
  (world-server-tests--session-lock-order)
  (let ((baseline (sb-thread:list-all-threads)))
    (world-server-tests--call
     (lambda (server configuration root)
       (let* ((entry       (world-client-entry configuration))
              (workspace-a (world-tests--workspace root "a"))
              (workspace-b (world-tests--workspace root "b"))
              (id-a        (getf (rest (world-server-tests--open entry workspace-a)) :session-id))
              (id-b        (getf (rest (world-server-tests--open entry workspace-b)) :session-id))
              (host-a      (world-server--find-host server id-a))
              (host-b      (world-server--find-host server id-b))
              (application (world-host-application host-a))
              (other       (world-host-application host-b))
              (session-a   (world-server-tests--session server id-a))
              (observed    nil))
         (multiple-value-bind (connection seen) (test-world-terminal--present session-a)
           (unwind-protect
                (progn
                  ;; A job run in B leaves its pool's reusable workers waiting.
                  (test-assert (eql 42 (world-server-tests--run-job other))
                               "a job runs in the other channel before the checkpoint")
                  (setf observed
                        (world-server-call-quiesced
                         server application
                         (lambda ()
                           (funcall *checkpoint-thread-quiescer*
                                    (lambda ()
                                      ;; The test's own terminal client reads until the pause closes its connection.
                                      (task-tests--wait-until
                                       (lambda ()
                                         (not (thread-alive-p
                                               (world-terminal-client-connection-reader-thread connection))))
                                       10)
                                      (list (eq *active-application* application)
                                            (remove-if-not #'thread-alive-p
                                                           (set-difference (sb-thread:list-all-threads)
                                                                           baseline))
                                            (world-server-runtime server)
                                            (application-channel-endpoint application)
                                            (world-host-paused-p host-a)
                                            (world-host-paused-p host-b)
                                            (sb-thread:thread-name (current-thread))))))))
                  (destructuring-bind (active-p threads runtime session paused-a paused-b name) observed
                    (test-assert (and active-p (null runtime) (null session) paused-a paused-b
                                      (string= name "Autolith world server test main"))
                                 "inside the fork boundary every channel is paused and the endpoints are stopped")
                    (test-assert (and (= (length threads) 1)
                                      (string= (sb-thread:thread-name (first threads))
                                               "Autolith world server test main"))
                                 (format nil "only the server's own thread outlives the pause: ~S"
                                         (mapcar #'sb-thread:thread-name threads))))
                  (test-assert (find ':checkpoint-reconnect (funcall seen) :key #'first)
                               "an attached terminal is told to reconnect"))
             (world-terminal-client-close connection)))
         (test-assert (task-tests--wait-until
                       (lambda () (and (world-host-live-p host-a) (world-host-live-p host-b))) 30)
                      "both channels are served again")
         (test-assert (and (null *active-application*)
                           (world-server-runtime server)
                           (not (world-server-checkpointing-p server))
                           (world-client-entry configuration))
                      "the active application is cleared and the endpoint answers again")
         (let ((restarted-a (world-server-tests--session server id-a)))
           (test-assert (and (not (eq restarted-a session-a))
                             (string= (image-daemon:daemon-runtime-token restarted-a)
                                      (image-daemon:daemon-runtime-token session-a)))

                        "every endpoint restarts under its token and keeps lingering"))
         (test-assert (eql 42 (world-server-tests--run-job other))
                      "the other channel's jobs run again after the checkpoint")
         (let* ((controller (application-input-controller other))
                (outcome    nil)
                (thread     nil))
           (application-input-controller-begin-external-work controller)
           (unwind-protect
                (progn
                  (setf thread (make-thread
                                (lambda ()
                                  (setf outcome
                                        (world-server-call-quiesced
                                         server application
                                         (lambda ()
                                           (funcall *checkpoint-thread-quiescer* (lambda () ':saved))))))
                                :name "Autolith world server test checkpoint"))
                  (test-assert (task-tests--wait-until
                                (lambda () (application-world-held-p (world-host-application host-a)))
                                10)
                               "a checkpoint holds every channel's new turns while it waits")
                  (sleep 0.5)
                  (test-assert (and (null outcome)
                                    (world-host-live-p host-b)
                                    (not (world-server-checkpointing-p server)))
                               "a checkpoint waits for a working channel instead of refusing"))
             (application-input-controller-finish-external-work controller))
           (test-assert (and (eq (sb-thread:join-thread thread :default ':timeout :timeout 30) ':saved)
                             (eq outcome ':saved))
                        "the waiting checkpoint saves once the channel's work is done")
           (test-assert (and (task-tests--wait-until
                              (lambda () (and (world-host-live-p host-a) (world-host-live-p host-b)))
                              30)
                             (not (application-world-held-p (world-host-application host-a))))
                        "the channels serve again and their held turns may start"))
         (setf (world-server-checkpointing-p server) t)
         (test-assert (handler-case
                          (progn (world-server-tests--open (world-client-entry configuration)
                                                           workspace-a)
                                 nil)
                        (world-terminal-error (condition)
                          (world-terminal-error-retry-p condition)))
                      "an open during a checkpoint is told to come back")
         (setf (world-server-checkpointing-p server) nil)
         (test-call-with-function-replacements
           (list (list 'platform-supports-p
                       (let ((supports (symbol-function 'platform-supports-p)))
                         (lambda (platform capability)
                           ;; This synthetic fork backend never saves an image.
                           (and (not (eq capability ':restartable-image-saver))
                                (funcall supports platform capability)))))
                 (list 'checkpoint-backend-create
                       (lambda (&rest arguments)
                         (declare (ignore arguments))
                         ':test-backend))
                (list 'checkpoint-create
                      (lambda (backend)
                        (declare (ignore backend))
                        (funcall *checkpoint-thread-quiescer* (lambda () nil))
                        (error 'checkpoint-error
                               :message  "synthetic fork failure"
                               :stage    ':fork
                               :pathname nil))))
          (lambda ()
            (application-checkpoint application)
            (test-assert (search "checkpoint scheduled" (test-world-terminal--presented-text application))
                         "the channel is told its checkpoint is scheduled")
            (test-assert (task-tests--wait-until
                          (lambda ()
                            (and (search "! checkpoint failed: synthetic fork failure"
                                         (test-world-terminal--presented-text application))
                                 (search "! world server checkpoint failed"
                                         (test-world-terminal--presented-text other))))
                          30)
                         "each channel learns the outcome once it is served again")
            (test-assert (task-tests--wait-until
                          (lambda () (and (world-host-live-p host-a) (world-host-live-p host-b)))
                          30)
                        "both channels serve again after a failed checkpoint")
           (dolist (hosted (list application other))
             (let ((text (test-world-terminal--presented-text hosted)))
               (test-assert
                (= 1 (loop for start = 0 then (+ position (length "failed: synthetic fork failure"))
                           for position = (search "failed: synthetic fork failure" text :start2 start)
                           while position count position))
                "each resumed channel presents the checkpoint failure exactly once")))))))))
  nil)

(-> world-server-tests--run-job (application) t)
(defun world-server-tests--run-job (application)
  "Run one job in APPLICATION's tool job pool, wait for it and return its result."
  (let* ((orchestrator (application-task-presentation-orchestrator application))
         (job          (first (job-pool-submit-batch
                               (task-orchestrator-execution-pool orchestrator)
                               (list (list :name     "probe"
                                           :function (lambda (job)
                                                       (declare (ignore job))
                                                       42)))))))
    (job-await job)
    (job-result job)))

(-> test-world-server-close-unattached () null)
(defun test-world-server-close-unattached ()
  "Test a close meant for an idle channel spares one a terminal controls."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry      (world-client-entry configuration))
            (id-a       (getf (rest (world-server-tests--open entry (world-tests--workspace root "a")))
                              :session-id))
            (id-b       (getf (rest (world-server-tests--open entry (world-tests--workspace root "b")))
                              :session-id))
            (host-a     (world-server--find-host server id-a))
            (host-b     (world-server--find-host server id-b))
            (session-a  (world-server-tests--session server id-a))
            (session-b  (world-server-tests--session server id-b))
            (connection (test-world-terminal--present session-a)))
       (unwind-protect
            (let ((answer (world-terminal-query-record entry ':close
                                                   (list :channel id-a :unattached-only-p t))))
              (test-assert (and (null (getf (rest answer) :closed-p))
                                (world-host-live-p host-a)
                                (channel-endpoint-admits-attachment-p session-a)
                                (not (world-terminal-client-connection-closed-p connection)))
                           "a channel another terminal controls survives a close meant for an idle one"))
         (world-terminal-client-close connection))
       (let ((answer (world-terminal-query-record entry ':close
                                              (list :channel id-b :unattached-only-p t))))
         (test-assert (and (getf (rest answer) :closed-p)
                           (not (channel-endpoint-admits-attachment-p session-b)))
                      "a channel nobody controls is committed to close and admits no terminal from then on")
         (test-assert (task-tests--wait-until (lambda () (not (world-host-live-p host-b))) 30)
                      "the committed close ends the channel")))))
  nil)

(-> test-world-server-closing-reservation () null)
(defun test-world-server-closing-reservation ()
  "Retain routing and lease ownership through blocked cleanup, then reopen exactly once."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry       (world-client-entry configuration))
            (workspace   (world-tests--workspace root "closing-owned"))
            (identifier  (getf (rest (world-server-tests--open entry workspace)) :session-id))
            (host        (world-server--find-host server identifier))
            (application (world-host-application host))
            (lease       (application-conversation-lease application))
            (releasing   (sb-thread:make-semaphore))
            (release     (sb-thread:make-semaphore))
            (original    (symbol-function 'conversation-lease-release))
            (build       (symbol-function 'application--build))
            (builds      0))
       (conversation-append-user-message (application-conversation application) "persist before close")
       (world-channel-register configuration identifier :workspace workspace)
       (test-call-with-function-replacements
        (list
         (list 'conversation-lease-release
               (lambda (candidate)
                 (when (eq candidate lease)
                   (sb-thread:signal-semaphore releasing)
                   (sb-thread:wait-on-semaphore release))
                 (funcall original candidate)))
         (list 'application--build (lambda (&rest arguments) (incf builds) (apply build arguments))))
        (lambda ()
          (unwind-protect
               (progn
                 (world-terminal-query-record entry ':close (list :channel identifier))
                 (test-assert (sb-thread:wait-on-semaphore releasing :timeout 20)
                              "cleanup reaches its deterministic lease-release latch")
                 (test-assert (and (eq host (world-server--find-host server identifier))
                                   (eq (world-host-state host) ':closing)
                                   (eq lease (application-conversation-lease application))
                                   (conversation-lease-held-p lease))
                              "closing routing and the actual lease handle retain the same owner")
                 (dolist (arguments (list (list :channel identifier) (list :directory workspace)))
                   (test-assert
                    (handler-case (progn (world-server-open server arguments) nil)
                      (world-error (condition)
                        (and (eq (world-error-operation condition) ':closing)
                             (equal identifier (world-error-identifier condition)))))
                    "named and workspace opens accurately report closing without choosing another conversation"))
                 (test-assert (and (zerop builds) (world-server-status server))
                              "blocked cleanup starts no competing application and leaves global admission available"))
            (sb-thread:signal-semaphore release))
          (join-thread (world-host-thread host))
          (test-assert (and (eq (world-host-state host) ':retired)
                            (null (world-server--find-host server identifier))
                            (not (conversation-lease-held-p lease)))
                       "host retirement follows real lease release")
          (let* ((opened  (world-server-open server (list :channel identifier)))
                 (resumed (world-server-open server (list :directory workspace))))
            (test-assert (and (= builds 1) (getf (rest opened) :started-p)
                              (equal identifier (getf (rest opened) :session-id))
                              (equal identifier (getf (rest resumed) :session-id))
                              (not (getf (rest resumed) :started-p)))
                         "retirement permits exactly one usable replacement shared with workspace resume")))))))
  nil)

(-> test-world-server-close-without-search-rebuild () null)
(defun test-world-server-close-without-search-rebuild ()
  "Retain ownership after a cleanup interruption and retry without archive work."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry        (world-client-entry configuration))
            (identifier   (getf (rest (world-server-tests--open entry (world-tests--workspace root "close-search"))) :session-id))
            (host         (world-server--find-host server identifier))
            (application  (world-host-application host))
            (conversation (application-conversation application))
            (lease        (application-conversation-lease application))
            (other-id     (getf (rest (world-server-tests--open entry (world-tests--workspace root "close-other"))) :session-id))
            (connection   (test-world-terminal--present (world-server-tests--session server other-id)))
            (failure      (make-condition 'world-server-test-interruption))
            (original     (symbol-function 'conversation-lease-release))
            (find-index   (symbol-function 'conversation-picker-search-find))
            (map-records  (symbol-function 'conversation--map-storage-records))
            (retry-p nil) (queries 0) (scans 0))
       (dotimes (index 128)
         (conversation-append-user-message conversation (format nil "~D ~A" index (make-string 1024 :initial-element #\x))))
       (conversation-picker-search-find (conversation-pathname conversation))
       (conversation-append-user-message conversation "invalidate the prewarmed search sidecar")
       (unwind-protect
            (test-call-with-function-replacements
             (list (list 'conversation-lease-release
                         (lambda (candidate)
                           (when (and (eq candidate lease) (not retry-p)) (error failure))
                           (funcall original candidate)))
                   (list 'conversation-picker-search-find
                         (lambda (pathname) (incf queries) (funcall find-index pathname)))
                   (list 'conversation--map-storage-records
                         (lambda (&rest arguments) (incf scans) (apply map-records arguments))))
             (lambda ()
               (world-server-close server identifier)
               (join-thread (world-host-thread host))
               (test-assert (and (eq lease (application-conversation-lease application))
                                 (conversation-lease-held-p lease)
                                 (eq (world-host-state host) ':closing)
                                 (eq (world-host-failure host) failure))
                            "failed host cleanup retains its original condition and actual lease for retry")
               (test-assert (and (getf (world-terminal-client-call connection ':state) :state)
                                 (world-client-entry configuration))
                            "another channel responds while the failed owner awaits retirement")
               (setf retry-p t)
               (world-server--close-host host)
               (test-assert (and (zerop queries) (zerop scans)
                                 (not (conversation-lease-held-p lease))
                                 (eq (world-host-state host) ':retired))
                            "retirement retries without search queries or archive scans and releases ownership")))
         (setf retry-p t)
         (world-terminal-client-close connection)))))
  nil)

(-> test-world-server-attachment-moves-nobody () null)
(defun test-world-server-attachment-moves-nobody ()
  "Test a terminal taking control of a hosted channel maps its channel and leaves the person in the inbox."
  (world-server-tests--call
   (lambda (server configuration root)
     (world-tests--persisted-conversation configuration "bhome11" 1000)
     (let* ((entry  (world-client-entry configuration))
            (id     (getf (rest (world-server-tests--open entry (world-tests--workspace root "a")))
                          :session-id))
            (hosted (world-host-application (world-server--find-host server id)))
            (inbox  (world-tests--inbox configuration)))
       (flet ((residence ()
                "Return the channel the person lives in."
                (participant-residence (world-human-participant (world-load configuration)))))
         (test-assert (string= (residence) inbox)
                      "opening a channel in the server moves nobody")
         (conversation-append-user-message (application-conversation hosted) "first words")
         (application-world-attached hosted)
         (test-assert (and (world-channel-find (world-load configuration) id)
                           (string= (residence) inbox))
                      "a control attachment maps the channel and the person stays in the inbox")))))
  nil)

(-> test-world-server-person-unread () null)
(defun test-world-server-person-unread ()
  "Test a message for the person shows its unread count on the modeline of every served channel."
  (world-server-tests--call
   (lambda (server configuration root)
     (world-tests--persisted-conversation configuration "bfirst1" 1000)
     (world-tests--persisted-conversation configuration "bsecnd2" 2000)
     (multiple-value-bind (human first-agent second-agent) (world-tests--agents configuration)
       (declare (ignore first-agent))
       (let* ((entry  (world-client-entry configuration))
              (id     (getf (rest (world-server-tests--open entry (world-tests--workspace root "a")))
                            :session-id))
              (hosted (world-host-application (world-server--find-host server id))))
         (flet ((modeline ()
                  "Return the hosted channel's idle modeline text."
                  (format nil "~{~A~}"
                          (mapcar #'terminal-span-text
                                  (terminal-ui-idle-status-details (application-ui hosted))))))
           (test-assert (not (search "unread" (modeline)))
                        "a channel shows no unread marker while the inbox is empty")
           (world-message-send configuration
                               :sender  (participant-identifier second-agent)
                               :channel "bsecnd2"
                               :text    (format nil "@~A the build is green" (participant-name human)))
           (test-assert (task-tests--wait-until (lambda () (search "1 unread" (modeline))) 10)
                        "a message for the person shows as unread on the modeline of a served channel")
           (world-inbox-settle configuration (world-tests--inbox configuration)
                               (mapcar #'world-delivery-identifier
                                       (world-inbox-deliveries configuration
                                                               (world-tests--inbox configuration))))
           (world-terminal-query-record entry ':person-unread)
           (test-assert (not (search "unread" (modeline)))
                        "the marker leaves once nothing waits in the inbox"))))))
  nil)

(-> test-world-server-open-before-checkpoint () null)
(defun test-world-server-open-before-checkpoint ()
  "Test a checkpoint preserves an admitted open through host readiness and its flushed response."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry               (world-client-entry configuration))
            (id-a                (getf (rest (world-server-tests--open entry (world-tests--workspace root "a")))
                                       :session-id))
            (host-a              (world-server--find-host server id-a))
            (started             (sb-thread:make-semaphore))
            (release             (sb-thread:make-semaphore))
            (response-ready      (sb-thread:make-semaphore))
            (send-response       (sb-thread:make-semaphore))
            (start               (symbol-function 'world-server--start-host))
            (dispatch            (symbol-function 'world-server--dispatch))
            (write-packet        (symbol-function 'daemon-write-packet))
            (pause               (symbol-function 'world-server--pause-channels))
            (pending             nil)
            (sent-p              nil)
            (sent-before-pause-p nil)
            (opened              nil)
            (observed            nil))
       (test-call-with-function-replacements
        (list (list 'world-server--start-host
                    (lambda (candidate &rest arguments)
                      (sb-thread:signal-semaphore started)
                      (sb-thread:wait-on-semaphore release :timeout 30)
                      (apply start candidate arguments)))
              (list 'world-server--dispatch
                    (lambda (candidate operation arguments)
                      (let ((response (funcall dispatch candidate operation arguments)))
                        (when (eq operation ':open)
                          (setf pending response))
                        response)))
              (list 'daemon-write-packet
                    (lambda (stream packet)
                      (if (eq packet pending)
                          (progn
                            (sb-thread:signal-semaphore response-ready)
                            (sb-thread:wait-on-semaphore send-response :timeout 30)
                            (prog1 (funcall write-packet stream packet)
                              (setf sent-p t)))
                          (funcall write-packet stream packet))))
              (list 'world-server--pause-channels
                    (lambda (candidate application reconnect-id)
                      (setf sent-before-pause-p sent-p)
                      (funcall pause candidate application reconnect-id))))
        (lambda ()
          (let ((opener     nil)
                (checkpoint nil))
            (unwind-protect
                 (progn
                   (setf opener
                         (make-thread
                          (lambda ()
                            (setf opened
                                  (handler-case
                                      (world-server-tests--open entry (world-tests--workspace root "b"))
                                    (serious-condition (condition) condition))))
                          :name "Autolith test opener"))
                   (test-assert (sb-thread:wait-on-semaphore started :timeout 30)
                                "the open is admitted and starts its host")
                   (setf checkpoint
                         (make-thread
                          (lambda ()
                            (setf observed
                                  (handler-case
                                      (world-server-call-quiesced
                                       server (world-host-application host-a)
                                       (lambda ()
                                         (funcall *checkpoint-thread-quiescer*
                                                  (lambda ()
                                                    (mapcar #'world-host-paused-p
                                                            (world-server--hosts server))))))
                                    (serious-condition (condition) condition))))
                          :name "Autolith test checkpoint"))
                   (test-assert (task-tests--wait-until
                                 (lambda () (world-server-holding-p server)) 30)
                                "the checkpoint starts draining while the admitted host starts")
                   (test-assert (and (thread-alive-p checkpoint)
                                     (not (world-server-checkpointing-p server)))
                                "a checkpoint waits for the admitted open instead of declaring itself")
                   (sb-thread:signal-semaphore release)
                   (test-assert (sb-thread:wait-on-semaphore response-ready :timeout 30)
                                "the ready host's open response reaches publication")
                   (test-assert (not (world-server-checkpointing-p server))
                                "the checkpoint also waits for the admitted open's response")
                   (sb-thread:signal-semaphore send-response)
                   (join-thread opener)
                   (join-thread checkpoint)
                   (test-assert (and (listp opened) (eq (first opened) ':ok)
                                     (listp observed) (= (length observed) 2)
                                     (every #'identity observed)
                                     sent-before-pause-p)
                                (format nil "the open answers before both hosts pause: open ~S, checkpoint ~S"
                                        opened observed)))
              (sb-thread:signal-semaphore release)
              (sb-thread:signal-semaphore send-response)
              (when opener (join-thread opener))
              (when checkpoint (join-thread checkpoint))))))
       (test-assert (task-tests--wait-until
                     (lambda ()
                       (every #'world-host-live-p (world-server--hosts server)))
                     30)
                    "both channels are served again after the checkpoint"))))
  nil)

(-> test-world-client-joins-winner () null)
(defun test-world-client-joins-winner ()
  "Test a client whose own server launch lost the world's lease joins the server that won it."
  (with-test-configuration (configuration)
    (let ((polls   0)
          (winner  (cons "world" (list :session-id "world")))
          (running nil)
          (events  nil))
      (test-call-with-function-replacements
       (list (list 'world-client-entry
                   (lambda (candidate)
                     (declare (ignore candidate))
                     (incf polls)
                     (and (>= polls 3) winner)))
             (list 'world-server-running-p
                   (lambda (candidate)
                     (declare (ignore candidate))
                     running))
             (list 'world-client-start-server
                   (lambda (candidate &rest arguments)
                     (declare (ignore candidate arguments))
                     (push ':spawn events)
                     (setf running t)
                     (error 'world-terminal-error
                             :message  "The detached world server lost the world lease."
                            :operation ':spawn))))
       (lambda ()
         (handler-bind ((channel-loading-progress
                          (lambda (progress)
                            (push (channel-loading-progress-step progress) events))))
            (test-assert (eq (world-client--entry configuration)
                            winner)
                        "a lost launch race ends at the winning server's endpoint, not in an error")
           (test-assert (equal (reverse events) '(1 :spawn))
                        "cold startup reports preparation before waiting for the world process")
           (setf polls 0 running nil events nil)
           (test-assert (handler-case
                            (progn
                              (test-call-with-function-replacements
                               (list (list 'world-server-running-p
                                           (lambda (candidate)
                                             (declare (ignore candidate))
                                             nil)))
                               (lambda ()
                                  (world-client--entry configuration)))
                              nil)
                          (world-terminal-error () t))
                        "a launch that fails while nobody holds the world still fails")
           (test-assert (equal (reverse events) '(1 :spawn))
                        "a failed cold launch reports preparation before spawning"))))))
  nil)

(-> test-world-client-switch-navigates () null)
(defun test-world-client-switch-navigates ()
  "Test switch refusals preserve the current channel and final reporting follows terminal cleanup."
  (with-test-configuration (configuration)
   (let ((opens           nil)
         (attaches        nil)
         (client-versions nil)
         (refuse-p        nil)
         (rejects-p       nil)
         (quit-p          nil)
         (notices         nil)
         (loading         nil)
         (reports         nil)
         (lifecycle       nil)
         (release         (symbol-function 'world-terminal-client-screen-release)))
     (flet ((run (expected-channel)
              "Run one switch and check its sole final report names EXPECTED-CHANNEL."
              (setf opens nil
                    attaches nil
                    loading nil
                    client-versions nil
                    notices nil
                    reports nil
                    lifecycle nil)
              (let ((calls 0))
                (multiple-value-prog1
                    (test-call-with-function-replacements
                     (list
                      (list 'main--open-world-channel
                            (lambda (candidate &rest arguments)
                              (declare (ignore candidate arguments))
                              (values "bfirst1" nil)))
                      (list 'channel-view-run
                            (lambda (view &key attached-function notice client-version boot-p wait-function
                                               initial-input update-notice endpoint)
                               (declare (ignore boot-p wait-function initial-input update-notice endpoint))
                              (let ((identifier (channel-subscription-identifier view)))
                                (push identifier attaches)
                                (push client-version client-versions)
                                (when notice (push notice notices))
                                (cond
                                  ((= (incf calls) 1)
                                   (when attached-function
                                     (funcall attached-function))
                                   (list ':switch :session-id "bsecnd2"))
                                  ((and rejects-p (equal identifier "bsecnd2"))
                                   (error 'world-terminal-client-rejected
                                          :message   "Channel b-secnd2 is closing."
                                          :operation ':client))
                                  (t
                                   (when attached-function
                                     (funcall attached-function))
                                   ;; A channel that exited returns its fields; a detach returns nothing.
                                   (when quit-p
                                     (list :status 77 :message "Channel closed.")))))))
                      (list 'world-sidebar-start
                            (lambda (panel)
                              (declare (ignore panel))
                              (push ':start lifecycle)))
                      (list 'world-sidebar-stop
                            (lambda (panel)
                              (declare (ignore panel))
                              (push ':stop lifecycle)))
                      (list 'world-terminal-client-screen-release
                            (lambda (screen)
                              (push ':release lifecycle)
                              (funcall release screen)))
                      (list 'world-terminal-relay-exit
                             (lambda (exit mode &key session-id)
                              (push (list session-id exit mode) reports)
                              (push ':report lifecycle)
                              (when quit-p
                                (throw 'client-exit (getf exit :status)))))
                      (list 'world-terminal-screen-show-loading
                            (lambda (screen text &rest arguments)
                              (declare (ignore screen))
                              (push (list text (getf arguments :agent-name)) loading)))
                      (list 'world-client-open
                            (lambda (candidate &rest arguments)
                              (declare (ignore candidate))
                              (test-assert (equal (first loading) '("Loading channel" "Ada"))
                                           "Loading names the resident before the blocking channel open")
                              (channel-loading-report 4 "Initializing channel")
                              (test-assert (equal (second loading) (first loading))
                                           "The switch progress keeps its agent name")
                              (push arguments opens)
                              (if refuse-p
                                  (error 'world-terminal-error :message
                                         "Channel b-secnd2 cannot take that."
                                         :operation ':open)
                                  (values (getf arguments :channel) nil)))))
                     (lambda ()
                       (catch 'client-exit
                         (let ((*error-output* (make-broadcast-stream)))
                           (main--run-world-client configuration
                                                   :permission-mode
                                                   ':full-access :launch
                                                   '(:model "other"
                                                     :permission-mode
                                                     :full-access))))))
                  (test-assert
                   (equal reports
                          (list
                           (list expected-channel
                                 (when quit-p
                                   (list :status 77 :message
                                         "Channel closed."))
                                 ':control)))
                   "Only the final successful attachment is reported, with its exit and mode")
                  (let ((events (reverse lifecycle)))
                    (test-assert
                     (and (= 1 (count ':release events))
                          (= 1 (count ':stop events))
                          (= 1 (count ':report events))
                          (< (position ':release events)
                             (position ':report events))
                          (< (position ':stop events)
                             (position ':report events)))
                     "Screen release and sidebar shutdown each happen once before the final report"))))))
       (world-tests--persisted-conversation configuration "bsecnd2" 1000)
       (world-participant-rename configuration "bsecnd2" "Ada")
       (run "bsecnd2")
       (test-assert
        (and (= (length opens) 1) (null (getf (first opens) :launch))
             (equal (getf (first opens) :channel) "bsecnd2")
             (getf (first opens) :switch-p))
        "A switch opens the other channel without this start's launch options")
       (test-assert (equal (reverse attaches) '("bfirst1" "bsecnd2"))
        "The terminal attaches to the channel it switched to")
       (test-assert
        (equal (reverse client-versions) (list *autolith-version* nil))
        "Only the initially loaded channel receives this client's version")
       (setf refuse-p t)
       (run "bfirst1")
       (test-assert
        (and (equal (reverse attaches) '("bfirst1" "bfirst1"))
             (search "could not switch to b-secnd2" (first notices)))
        "An open refusal returns the terminal to its current channel with a notice")
       (setf refuse-p nil
             rejects-p t)
       (run "bfirst1")
       (test-assert
        (and (equal (reverse attaches) '("bfirst1" "bsecnd2" "bfirst1"))
             (search "is closing" (first notices)))
        "An attachment refusal returns the terminal to its current channel with a notice")
       (setf quit-p t)
       (test-assert (eql (run "bfirst1") 77)
        "A nonlocal exit from the final report propagates after cleanup")
       (setf rejects-p nil)
       (test-assert (eql (run "bsecnd2") 77)
        "A switched channel's nonlocal final report follows the same single cleanup"))))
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
                      (main--call-with-channel-wait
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
                                                   (funcall *world-terminal-client-cancelled-p*))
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
            (main--call-with-channel-wait screen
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
                           (main--call-with-channel-wait screen (lambda () (sleep 2))))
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

(-> test-world-client-open-wait () null)
(defun test-world-client-open-wait ()
  "Retry opens only after explicit rejection, and attach through the handoff or discovery."
  (with-test-configuration (configuration)
    (dolist (mode '(:ordinary :retry :ambiguous :cancel))
      (let ((calls 0) (cancelled-p nil) (result nil))
        (test-call-with-function-replacements
         (list
          (list 'world-client--entry
                 (lambda (candidate &rest arguments)
                   (declare (ignore candidate arguments))
                   '("world")))
          (list 'terminal-current-size (lambda () (values 24 80)))
          (list 'world-terminal-query-record
                (lambda (entry operation arguments)
                  (declare (ignore entry operation arguments))
                  (incf calls)
                  (when (= calls 1)
                    (case mode
                      (:ambiguous
                       (error 'world-terminal-error :operation ':open :message "Lost reply."
                                               :cause (make-condition 'simple-error :format-control "Lost reply.")))
                      ((:retry :cancel)
                       (setf cancelled-p (eq mode ':cancel))
                       (error 'world-terminal-error :operation ':open :message "Checkpoint busy." :retry-p t))))
                  '(:ok :session-id "bsecnd2"))))
         (lambda ()
           (let ((*world-terminal-client-cancelled-p*
                    (unless (eq mode ':ordinary) (lambda () cancelled-p))))
             (setf result (handler-case (world-client-open configuration :channel "bsecnd2")
                            (world-terminal-client-cancelled () ':cancelled)
                            (world-terminal-error () ':ambiguous))))))
        (test-assert (and (= calls (if (eq mode ':retry) 2 1))
                          (equal result (case mode
                                          (:cancel
                                           ':cancelled)
                                          (:ambiguous
                                           ':ambiguous)
                                          (otherwise
                                           "bsecnd2"))))
                     "explicit rejection permits retry; cancellation and ambiguous opens do not"))))
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((directory (world-tests--workspace root "handoff"))
            (query     (symbol-function 'world-terminal-query-record))
            (discover  (symbol-function 'world-terminal--find-record))
            (connect   (symbol-function 'world-terminal-client-connect)))
       (dolist (mode '(:current :legacy :malformed :wrong-channel :stale :incarnation-mismatch :replaced))
         (let ((discoveries 0) (attempts 0))
           (test-call-with-function-replacements
            (list (list 'world-terminal-query-record
                        (lambda (entry operation &optional arguments)
                          (let ((response (funcall query entry operation arguments)))
                            (when (eq operation ':open)
                              (let ((record (getf (rest response) :endpoint)))
                                (ecase mode
                                  ((:current :replaced)
                                   nil)
                                  (:legacy
                                   (remf (rest response) :endpoint))
                                  (:malformed
                                   (setf (getf (rest record) :port) "invalid"))
                                  (:wrong-channel
                                   (setf (getf (rest record) :session-id) "another-channel"))
                                  (:stale
                                   (setf (getf (rest record) :token) (make-identifier)))
                                  (:incarnation-mismatch
                                   (incf (getf (rest record) :created-at))))))
                            response)))
                  (list 'world-terminal--find-record
                        (lambda (candidate identifier)
                          (incf discoveries)
                          (funcall discover candidate identifier)))
                  (list 'world-terminal-client-connect
                        (lambda (entry &rest arguments)
                          (incf attempts)
                          (apply connect entry arguments))))
            (lambda ()
              (multiple-value-bind (identifier started-p endpoint)
                  (world-client-open configuration :directory directory :endpoint-handoff-p t)
                (declare (ignore started-p))
                (let* ((replacement
                         (when (eq mode ':replaced)
                           (let* ((host        (world-server--find-host server identifier))
                                  (application (world-host-application host))
                                  (world       (world-client-entry configuration)))
                             (conversation-append-user-message
                              (application-conversation application) "Persist before closing the endpoint.")
                             (world-channel-register configuration identifier :workspace directory)
                             (funcall query world ':close (list :channel identifier))
                             (join-thread (world-host-thread host))
                             (let* ((opened (funcall query world ':open
                                                     (list :channel identifier :switch-p t :endpoint-handoff-p t)))
                                    (record (getf (rest opened) :endpoint)))
                               (test-assert (and endpoint record (getf (rest opened) :started-p)
                                                 (eq (world-host-state host) ':retired)
                                                 (not (equal (rest endpoint) record)))
                                            "Reopening the channel after retirement publishes a different endpoint.")
                               record))))
                       (screen (world-terminal-screen-create
                                :terminal (make-instance 'scripted-terminal :columns 80)))
                       (view   (channel-view-create configuration identifier screen :read-only-p t)))
                  (unwind-protect
                       (progn
                         (channel-subscription-attach view :endpoint endpoint)
                         (let* ((state      (getf (channel-subscription-call view ':state) :state))
                                (connection (channel-subscription-connection view)))
                           (test-assert
                            (and (equal (getf (rest state) :session-id) identifier)
                                 (= discoveries (if (eq mode ':current) 0 1))
                                 (= attempts (if (member mode '(:stale :incarnation-mismatch :replaced)) 2 1))
                                 (or (not (eq mode ':replaced))
                                     (and (equal (rest (world-terminal-client-connection-entry connection)) replacement)
                                          (eql (getf (rest state) :created-at) (getf (rest replacement) :created-at)))))
                            (format nil "The ~A reply attaches to the opened channel with the expected discovery and retry." mode))))
                    (channel-subscription-close view)
                    (world-terminal-screen-close screen)))))))))))
  nil)

(-> test-world-client-switch-failures () null)
(defun test-world-client-switch-failures ()
  "Exercise discovery and pre-acknowledgment failures, source loss, and guarded unattached cleanup."
  (with-test-configuration (configuration)
    (dolist (failure '(:discover :target-dies :source-dies :transport-error :cancel-open :cancel-attach))
      (let ((attaches nil)
            (reported nil)
            (current  nil)
            (closed   nil)
            (left-p   nil)
            (source   (list :source))
            (target   (list :target))
            (release  (symbol-function 'world-terminal-client-screen-release)))
        (test-call-with-function-replacements
         (list
          (list 'main--open-world-channel
                (lambda (&rest arguments)
                  (declare (ignore arguments))
                  (values "bfirst1" nil source)))
          (list 'world-client-open
                (lambda (&rest arguments)
                  (declare (ignore arguments))
                  (when (eq failure ':cancel-open)
                    (error 'world-terminal-client-cancelled :operation ':switch :message "Cancelled."))
                  (values "bsecnd2" (eq failure ':source-dies) target)))
          (list 'world-client-entry
                (lambda (&rest arguments)
                  (declare (ignore arguments))
                  '("world")))
          (list 'world-terminal-query-record
                (lambda (entry operation arguments)
                  (declare (ignore entry))
                  (push (list operation arguments) closed)
                  '(:ok)))
          (list 'world-sidebar-start (lambda (panel) (declare (ignore panel))))
          (list 'world-sidebar-stop
                (lambda (panel) (setf current (world-sidebar-current panel))))
          (list 'world-terminal-client-screen-release
                (lambda (screen) (funcall release screen)))
          (list 'channel-view-run
                (lambda (view &key attached-function notice client-version boot-p wait-function
                                   initial-input update-notice endpoint)
                  (declare (ignore client-version boot-p wait-function initial-input update-notice))
                  (let ((identifier (channel-subscription-identifier view))
                        (panel      (world-terminal-screen-panel (channel-view-screen view))))
                    (push identifier attaches)
                    (test-assert (eq endpoint (cond ((string= identifier "bsecnd2")
                                                     target)
                                                    ((not left-p)
                                                     source)))
                                 "The terminal uses the endpoint from the current open and rediscovers the source on return.")
                    (when (and (string= identifier "bsecnd2") (eq failure ':cancel-attach))
                      (error 'world-terminal-client-cancelled :operation ':switch :message "Cancelled."))
                    (when (or (and left-p (string= identifier "bfirst1")
                                   (eq failure ':source-dies))
                              (and (string= identifier "bsecnd2")
                                   (member failure '(:discover :source-dies))))
                      (error 'world-terminal-error :operation ':discover
                                              :message        "Endpoint disappeared."))
                    (when (string= identifier "bsecnd2")
                      (test-assert (string= (world-sidebar-current panel) "bfirst1")
                                   "the navigator commits no unacknowledged target")
                      (if (eq failure ':transport-error)
                          (error "Injected transport failure.")
                          (error 'world-terminal-error :operation ':connect
                                                  :message        "Target died before acknowledgment.")))
                    (funcall attached-function)
                    (cond
                      (left-p
                       (test-assert notice "the restored source receives the switch failure")
                       nil)
                      (t
                       (setf left-p t)
                       (list ':switch :session-id "bsecnd2"))))))
          (list 'world-terminal-relay-exit
                 (lambda (exit mode &key session-id)
                   (declare (ignore mode))
                  (setf reported (list session-id exit)))))
         (lambda ()
           (let ((*error-output* (make-broadcast-stream)))
             (main--run-world-client configuration))))
        (if (eq failure ':source-dies)
            (test-assert
             (and (null current) (null (first reported))
                  (= (getf (second reported) :status) 1)
                  (search "Disconnected" (getf (second reported) :message))
                  (equal closed
                         '((:close (:channel "bsecnd2" :unattached-only-p t)))))
             "a vanished source clears navigation, reports disconnected, and cleans only the newly started unattached target")
            (test-assert
             (and (equal current "bfirst1") (equal reported '("bfirst1" nil))
                  (null closed) (= (count "bfirst1" attaches :test #'equal) 2))
             "every pre-acknowledgment failure restores the live source without closing an existing target"))))
    (let ((discoveries 0)
          (attempts    nil)
          (screen      (world-terminal-screen-create
                        :terminal (make-instance 'recording-terminal :columns 80))))
      (unwind-protect
           (test-call-with-function-replacements
            (list
             (list 'terminal--terminal-mode-or-nil
                   (lambda (terminal)
                     (declare (ignore terminal))
                     t))
             (list 'world-terminal--find-record
                   (lambda (candidate identifier)
                     (declare (ignore candidate identifier))
                     (list (incf discoveries))))
             (list 'world-terminal-client-connect
                   (lambda (entry &rest arguments)
                     (declare (ignore arguments))
                     (push entry attempts)
                     (error 'world-terminal-error
                            :operation ':connect
                            :message   (if (= (first entry) 1)
                                           "Endpoint was replaced."
                                           "The replacement endpoint was reached.")))))
            (lambda ()
              ;; Neither endpoint accepts the client; only the attempts matter here.
              (handler-case
                  (main--attach-world-channel configuration "bsecnd2" ':control :screen screen)
                (world-terminal-error ()
                  nil))))
        (world-terminal-client-screen-release screen))
      (test-assert
       (and (= discoveries 2) (equal (reverse attempts) '((1) (2))))
       "one changed endpoint is discovered again and tried once before acknowledgment")))
  nil)

(-> test-conversation-maintenance-admission-probe () null)
(defun test-conversation-maintenance-admission-probe ()
  "Admit only persisted conversations with actual projection repair pending."
  (with-test-configuration (configuration)
    (dolist (case '((nil nil nil nil) (nil t t nil) (t nil nil nil) (t t nil t) (t nil t t)))
      (destructuring-bind (persisted-p input-pending-p image-pending-p expected-job-p) case
        (let* ((conversation (conversation-create configuration))
               (application  (make-instance 'application :configuration configuration :conversation conversation))
               (runs 0) (callbacks 0))
          (when persisted-p (conversation-append-user-message conversation "persisted admission fixture"))
          (setf (conversation-input-history-repair-pending-p conversation) input-pending-p
                (conversation-image-artifact-repair-pending-p conversation) image-pending-p)
          (unwind-protect
               (let ((job (application-conversation-maintenance-start
                           application
                           :run-function      (lambda (candidate &key check-function)
                                                (declare (ignore candidate)) (incf runs) (funcall check-function)
                                                (list :input-complete-p input-pending-p :images-complete-p image-pending-p))
                           :complete-function (lambda (&rest arguments) (declare (ignore arguments)) (incf callbacks)))))
                 (if expected-job-p
                     (test-assert (and job (eq (getf (job-await job :timeout-seconds 3) :state) ':completed)
                                       (= runs 1) (= callbacks (if input-pending-p 1 0)))
                                  "persisted dirty input or image projections receive one managed repair")
                     (test-assert (and (null job) (null (application-conversation-maintenance-pool application))
                                       (zerop runs) (zerop callbacks))
                                  "fresh and valid projections admit no job, pool, archive scan, or completion work")))
            (application-conversation-maintenance-stop application))))))
  nil)

(-> test-application-conversation-maintenance () null)
(defun test-application-conversation-maintenance ()
  "Exercise nonblocking admission, retained shutdown ownership, timeout, and checkpoint resume."
  (with-test-configuration (configuration)
   (dolist (scenario '(:close :complete :timeout))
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
            (gate         (sb-thread:make-semaphore))
            (completed    0)
            (*conversation-maintenance-runtime-milliseconds*
             (if (eq scenario ':timeout)
                 30
                 30000)))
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
                      '(:input-complete-p t :images-complete-p t))
                    :complete-function
                    (lambda (candidate admitted result)
                      (test-assert
                       (and (eq candidate application)
                            (eq admitted conversation)
                            (getf result :input-complete-p))
                       "completion carries the original owner and completeness")
                      (incf completed))))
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
                      (zerop completed)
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
                 (and (= completed 1) (conversation-lease-held-p lease)
                      (null
                       (application-conversation-maintenance-start
                        application)))
                 "checkpoint pause stops its pool but retains the lease and prevents accidental restart")
                (let ((resumed
                       (application-conversation-maintenance-start application
                        :resume-p t :run-function
                        (lambda (candidate &key check-function)
                          (declare (ignore candidate))
                          (funcall check-function)
                          '(:input-complete-p nil :images-complete-p t))
                        :complete-function
                        (lambda (&rest arguments)
                          (declare (ignore arguments))
                          (incf completed)))))
                  (test-assert
                   (and (not (eq resumed job))
                        (eq
                         (getf (job-await resumed :timeout-seconds 3) :state)
                         ':completed)
                        (= completed 1))
                   "resumed readiness admits one fresh job only after closed-pool pause, without publishing incomplete input history")))
               (:timeout
                (let ((snapshot (job-await job :timeout-seconds 3)))
                  (test-assert
                   (and (eq (getf snapshot :state) ':aborted)
                        (eq (getf snapshot :cancellation-reason) ':timeout)
                        (zerop completed) (conversation-lease-held-p lease))
                   "bounded maintenance times out without releasing its conversation owner")))))
         (application-release-conversation-lease application)))))
  nil)

(-> test-world-client-refusal-ends-start () null)
(defun test-world-client-refusal-ends-start ()
  "Test a start ends with the reason when the world server refuses it, cannot be reached, or cannot be started."
  (with-test-configuration (configuration)
    (flet ((open-with (condition)
             "Open this terminal's channel while the client open signals CONDITION; return the message the start ends with."
             (test-call-with-function-replacements
              (list (list 'world-client-open
                          (lambda (&rest arguments)
                            (declare (ignore arguments))
                            (error condition))))
              (lambda ()
                (handler-case (progn (main--open-world-channel configuration) nil)
                  (world-terminal-error (failure)
                    (autolith-error-message failure)))))))
      (test-assert (search "cannot take --immutable"
                           (open-with (make-condition 'world-terminal-error
                                                      :message   "Channel b-first1 is already running and cannot take --immutable."
                                                      :operation ':open)))
                   "a refusal the server answered ends the start with its reason")
      (test-assert (search "The world server is not available: World-Terminal session world is unavailable."
                           (open-with (make-condition 'world-terminal-error
                                                      :message   "World-Terminal session world is unavailable."
                                                      :operation ':open
                                                      :cause     (make-condition 'simple-error
                                                                                 :format-control "refused"))))
                   "a server that cannot be reached ends the start instead of running it in this process")
      (test-assert (search "did not start within 1 seconds"
                           (open-with (make-condition 'world-terminal-error
                                                      :message   "The detached world server did not start within 1 seconds."
                                                      :operation ':spawn)))
                   "a server that cannot be started ends the start with the reason")))
  nil)

(-> test-world-server-stop () null)
(defun test-world-server-stop ()
  "Test that the stop reply is flushed before the server starts to shut down."
  (with-test-configuration (configuration root)
    (configuration-ensure-directories configuration)
    (test-call-with-function-replacements
     (world-server-tests--stubs)
     (lambda ()
       (let* ((server (world-server-create configuration :permission-mode ':auto))
              (main   (make-thread (lambda () (world-server-serve server))
                                   :name "Autolith world server stop test")))
         (unwind-protect
              (let* ((workspace (world-tests--workspace root "project"))
                     (entry     (world-client-entry configuration))
                     (opened    (world-server-tests--open entry workspace)))
                (test-assert (getf (rest opened) :session-id)
                             "a channel opens before the stop")
               (let ((stopping-at-reply ':unobserved)
                     (write-packet      (symbol-function 'daemon-write-packet)))
                 (test-call-with-function-replacements
                  (list (list 'daemon-write-packet
                              (lambda (stream packet)
                                (funcall write-packet stream packet)
                                (when (and (eq (first packet) ':ok) (eq (getf (rest packet) :operation) ':stop))
                                  (setf stopping-at-reply (world-server-stopping-p server))))))
                  (lambda ()
                    (world-terminal--print-response (world-terminal-query-record entry ':stop)
                                                    (make-string-output-stream))))
                 (test-assert (task-tests--wait-until
                               (lambda () (not (thread-alive-p main))) 30)
                              "a stop request ends every channel and the main thread")
                 (test-assert (null stopping-at-reply) "the stop reply is flushed before shutdown begins"))
               (test-assert (and (null (world-server--hosts server))
                                 (null (world-terminal-endpoint-records configuration))
                                 (null (join-thread main)))
                            "the stopped server leaves no channel endpoints and no exit status")
               (test-assert (handler-case
                                (progn
                                  (world-server-tests--open entry workspace)
                                  nil)
                              (world-terminal-error (condition)
                                (search "stopping" (autolith-error-message condition))))
                            "a stopping server opens no channel"))
           (image-daemon:daemon-stop-thread main)
           (world-server--shutdown server)
           (test-assert (null (world-client-entry configuration))
                        "shutdown unpublishes the world endpoint"))))))
  nil)

(-> test-world-channel-command-admission () null)
(defun test-world-channel-command-admission ()
  "Execute navigation and messaging through the reader while another channel works."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry        (world-client-entry configuration))
            (id-a         (getf (rest (world-server-tests--open entry (world-tests--workspace root "a"))) :session-id))
            (id-b         (getf (rest (world-server-tests--open entry (world-tests--workspace root "b"))) :session-id))
            (app-a        (world-host-application (world-server--find-host server id-a)))
            (app-b        (world-host-application (world-server--find-host server id-b)))
            (conversation (application-conversation app-a))
            (controller   (application-input-controller app-a))
            (picks        nil))
       (dolist (application (list app-a app-b))
         (let ((conversation (application-conversation application)))
           (conversation-append-user-message conversation "working")
           (world-register-conversation configuration conversation)))
       (multiple-value-bind (connection seen await)
           (test-world-terminal--present (world-server-tests--session server id-a) :columns 100)
           (application-input-controller-begin-external-work controller)
           (unwind-protect
                (test-call-with-function-replacements
                  (list (list 'world-message-notify
                              (lambda (candidate identifiers)
                                (declare (ignore candidate identifiers))
                               nil))
                       (list 'application--pick-channel
                             (lambda (application)
                               (declare (ignore application))
                               (push ':switch picks)
                               id-b))
                       (list 'application--pick-identifier
                             (lambda (application &key title items hint initial-value search-p usage empty-notice)
                               (declare (ignore application title hint initial-value search-p usage empty-notice))
                               (push ':channel picks)
                               (test-assert (find id-b items :key (lambda (item) (getf item :value)) :test #'equal)
                                            "the picker can select channel B")
                               id-b)))
                 (lambda ()
                   (labels ((submit (source)
                              "Submit SOURCE through the live busy controller and check it never queues."
                              (application-input-controller--handle-submission controller source)
                              (test-assert (and (application-input-controller-turn-active-p controller)
                                                (deque-empty-p (application-input-controller-work-items controller))
                                                (deque-empty-p (application-input-controller-pending-apply-items controller))
                                                (eq (application-conversation app-a) conversation))
                                           (format nil "~A executes while A keeps working" source)))

                            (switches ()
                              "Return how often the terminal client was asked to move to channel B."
                              (count-if (lambda (event)
                                          (and (eq (first event) ':ui)
                                               (eq (getf (rest event) :operation) ':switch)
                                               (equal (getf (rest event) :session-id) id-b)))
                                        (funcall seen))))
                      (let ((before (length (world-server--hosts server))))
                        (submit "(new)")
                        (test-assert (= (length (world-server--hosts server)) (1+ before))
                                     "new opens another hosted channel before A finishes"))
                      (let ((before (switches)))
                        (submit (format nil "(open ~S)" id-b))
                        (test-assert (task-tests--wait-until (lambda () (= (switches) (1+ before))) 10)
                                     "typed switch asks the terminal client to move while A works"))
                      (submit (format nil "(tell ~S ~S)" id-b "busy message"))
                      (test-assert (some (lambda (delivery) (string= (world-delivery-text delivery) "busy message"))
                                         (world-inbox-deliveries configuration id-b))
                                   "tell reaches B's durable inbox before A finishes")
                     (submit "(open)")
                     (submit "(tell)")
                     (test-assert (funcall await ':input
                                           (lambda (event)
                                             (let ((text (getf (rest event) :text)))
                                               (and (stringp text) (search id-b text)))))
                                  "tell's picker prefills the terminal client's composer during inference")
                     (test-assert (and (member ':switch picks) (member ':channel picks))
                                  "argument-free channel commands reach their pickers while A works"))))
             (application-input-controller-finish-external-work controller)
            (world-terminal-client-close connection))))))
  nil)
