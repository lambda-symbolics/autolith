(in-package #:autolith)

;;;; -- World Server --

;;; One process serves a world. Each open channel has an application and an
;;; owner thread. Every client uses the world listener for all of its channels.

(define-condition world-session-warning (warning)
  ((pathname
    :initarg       :pathname
    :reader        world-session-warning-pathname
    :type          pathname
    :documentation "The world catalogue or channel state pathname involved.")
   (cause
    :initarg       :cause
    :reader        world-session-warning-cause
    :type          t
    :documentation "The failure encountered while updating world state."))
  (:report (lambda (condition stream)
             (format stream "World operation at ~A failed: ~A"
                     (world-session-warning-pathname condition)
                     (world-session-warning-cause condition))))
  (:documentation "An optional world state operation failed."))

(defparameter *world-server-identifier* "world"
  "The endpoint identifier under which a world server answers.")

(defparameter *world-server-status-version* 1
  "The world status wire version.")

(defparameter *world-server-sweep-seconds* 60
  "How often the server looks for channels gone cold.")

(defclass world-host nil
          ((retirement-lock :initform (make-lock "Autolith host retirement")
            :reader world-host-retirement-lock :documentation
            "Serialize final lease release and retries after cleanup failures.")
           (application :initarg :application :reader world-host-application
            :type application :documentation
            "The hosted application serving one channel.")
           (activity-origin :initform '(0 0) :accessor world-host-activity-origin :type list
            :documentation "The counts of messages and mentions in the loaded conversation minus the counts at the last retirement.")
           (state :initform ':starting :accessor world-host-state :type
            (member :starting :ready :closing :paused :retired) :documentation
            "The owned lifecycle through mandatory cleanup and lease release.")
           (thread :initform nil :accessor world-host-thread :type t
            :documentation "The thread serving the application.")
           (ready-p :initform nil :accessor world-host-ready-p :type boolean
            :documentation
            "Whether the channel's endpoint has been published.")
           (failure :initform nil :accessor world-host-failure :type
            (option condition) :documentation
            "The condition that ended the session, or NIL.")
           (exit-reason :initform nil :accessor world-host-exit-reason :type
            (option keyword) :documentation
            "The session's exit reason once it ended, or NIL while it runs.")
           (paused-p :initform nil :accessor world-host-paused-p :type boolean
            :documentation
            "Whether the session ended for a checkpoint and waits to be served again.")
           (incarnation :initform (make-identifier) :reader world-host-incarnation :type string
                        :documentation "The identity of this host across thread replacement.")
           (quiesced-tools :initform nil :accessor world-host-quiesced-tools
            :type list :documentation
            "The tool runtimes a checkpoint closed in this channel, restarted when it is served again.")
           (idle-since :initform nil :accessor world-host-idle-since :type
            (option real) :documentation
            "The internal real time the server first found the channel idle, or NIL while it is in use."))
          (:documentation "One channel's application and the thread serving it.

A host paused for a checkpoint keeps its application; its thread ended so
the process could fork, and a new thread serves the application again."))

(defclass world-startup ()
  ((cancelled-p
    :initform      nil
    :accessor      world-startup-cancelled-p
    :type          boolean
    :documentation "Whether an explicit close or server stop cancelled construction.")
   (key
    :initarg       :key
    :reader        world-startup-key
    :type          list
    :documentation "The channel or workspace reservation key.")
   (identifier
    :initarg       :identifier
    :reader        world-startup-identifier
    :type          string
    :documentation "The queryable identity of this owned startup.")
   (thread
    :initform      nil
    :accessor      world-startup-thread
    :type          t
    :documentation "The owned construction thread.")
   (host
    :initform      nil
    :accessor      world-startup-host
    :type          (option world-host)
    :documentation "The constructed host, once publication completes.")
   (failure
    :initform      nil
    :accessor      world-startup-failure
    :type          (option condition)
    :documentation "The settled construction failure, when any.")
   (phase
    :initform      ':reserved
    :accessor      world-startup-phase
    :type          keyword
    :documentation "The latest construction phase.")
   (progress
    :initform      nil
    :accessor      world-startup-progress
    :type          list
    :documentation "The latest loading step and description for every waiter.")
   (timings
    :initarg       :timings
    :accessor      world-startup-timings
    :type          list
    :documentation "Monotonic reservation, build and endpoint ticks and admission wait."))

  (:documentation "One owned channel construction shared by concurrent open callers."))

(defclass world-server ()
                       ((configuration
                         :initarg       :configuration
                         :reader        world-server-configuration
                         :type          configuration
                         :documentation "The bootstrapped configuration hosted applications derive from.")
                        (mcp-pool
                         :initform      (mcp-manager-pool-create)
                         :reader        world-server-mcp-pool
                         :type          mcp-manager-pool
                         :documentation "The shared MCP connections of this world, partitioned by effective workspace settings.")
                        (permission-mode
                         :initarg       :permission-mode
                         :reader        world-server-permission-mode
                         :type          (member :ask :auto :sandboxed :full-access)
                         :documentation "The permission mode a channel opens with unless its client chooses one.")
                        (mutation-replay-failures
                         :initarg       :mutation-replay-failures
                         :reader        world-server-mutation-replay-failures
                         :type          list
                         :documentation "The private image replay failures every hosted application reports.")
                        (checkpointing-p
                         :initform      nil
                         :accessor      world-server-checkpointing-p
                         :type          boolean
                         :documentation "Whether a checkpoint pauses the channels; opens are refused until it is over.")
                        (holding-p
                         :initform      nil
                         :accessor      world-server-holding-p
                         :type          boolean
                         :documentation "Whether a checkpoint waits for the work under way; no channel starts a new turn meanwhile.")
                        (generation-warning-taken-p
                         :initform      nil
                         :accessor      world-server--generation-warning-taken-p
                         :type          boolean
                         :documentation "Whether a channel already presented the checkpoint health warning.")
                        (checkpoint-cancel-p
                         :initform      nil
                         :accessor      world-server-checkpoint-cancel-p
                         :type          boolean
                         :documentation "Whether someone cancelled the checkpoint that is waiting for the work under way.")
                        (lease
                         :initform      nil
                         :accessor      world-server-lease
                         :type          t
                         :documentation "The process lease on the world, held while this server runs.")
                        (created-at
                         :initform      nil
                         :accessor      world-server-created-at
                         :type          (option integer)
                         :documentation "The endpoint creation time clients know, kept when the endpoint is published again.")
                        (lock
                         :initform      (make-lock "Autolith world server")
                         :reader        world-server-lock
                         :type          t
                         :documentation "Protects the hosts, the jobs and the stop flag.")
                        (open-lock
                         :initform      (make-lock "Autolith world server opens")
                         :reader        world-server-open-lock
                         :type          t
                         :documentation "Protects admission transitions, never construction, endpoint I/O or joins.")
                        (open-count
                         :initform      0
                         :accessor      world-server-open-count
                         :type          (integer 0)
                         :documentation "Admitted open operations and responses not yet completed.")
                        (startups
                         :initform      nil
                         :accessor      world-server-startups
                         :type          list
                         :documentation "Owned channel constructions, including their published outcomes.")
                        (condition-variable
                         :initform      (make-condition-variable :name "Autolith world server")
                         :reader        world-server-condition-variable
                         :type          t
                         :documentation "Wakes the main thread for jobs and waiters for readiness and exits.")
                        (unread-revision
                         :initform      0
                         :accessor      world-server-unread-revision
                         :type          (integer 0)
                         :documentation "Number of completed inbox counts under the server lock.")
                        (schedule-revision
                         :initform      0
                         :accessor      world-server-schedule-revision
                         :type          (integer 0)
                         :documentation "Changes to schedule deadlines or the set of ready hosts.")
                        (change-feed
                         :initform      (make-instance 'world-change-feed)
                         :reader        world-server-change-feed
                         :documentation "The world's reactive sidebar subscriptions and shared snapshots.")
                        (operation-ledger
                         :initform      (world-operation-ledger-create)
                         :reader        world-server-operation-ledger
                         :documentation "Retained results of identified world operations.")
                        (catalogue
                         :initform      nil
                         :accessor      world-server-catalogue
                         :documentation "The catalogue of durable and live channels.")
                        (hosts
                         :initform      nil
                         :accessor      world-server-hosts
                         :type          list
                         :documentation "The hosts of every open channel, newest first.")
                        (retired-activity
                         :initform      (make-hash-table :test #'equal)
                         :reader        world-server-retired-activity
                         :type          hash-table
                         :documentation "The counts of messages and mentions for each channel at the last retirement. Access requires the server lock.")
                        (jobs
                         :initform      (make-deque)
                         :accessor      world-server-jobs
                         :type          deque
                         :documentation "Thunks waiting for the main thread, oldest first.")
                        (child-activity-refresh-pending-p
                         :initform      nil
                         :accessor      world-server-child-activity-refresh-pending-p
                         :type          boolean
                         :documentation "Whether one child-activity refresh is queued.")
                        (stopping-p
                         :initform      nil
                         :accessor      world-server-stopping-p
                         :type          boolean
                         :documentation "Whether the server is closing its channels to exit.")
                        (stop-reason
                         :initform      nil
                         :accessor      world-server-stop-reason
                         :type          (option string)
                         :documentation "The local shutdown notice for attached terminals.")
                        (exit-status
                         :initform      nil
                         :accessor      world-server-exit-status
                         :type          (option integer)
                         :documentation "The launcher status a hosted session asked the process to exit with.")
                        (runtime
                         :initform      nil
                         :accessor      world-server-runtime
                         :type          t
                         :documentation "The published world endpoint, or NIL before start and after stop.")
                        (change-registration
                         :initform      nil
                         :accessor      world-server-change-registration
                         :documentation "The listener that connects world changes to the catalogue and mux.")
                        (annealing-registration
                         :initform      nil
                         :accessor      world-server-annealing-registration
                         :documentation "The listener that publishes annealing progress to the channels of its workspace.")
                        (port
                         :initform      nil
                         :accessor      world-server-port
                         :documentation "The listener port used across checkpoints and listener recovery.")
                        (identity
                         :initform      (make-identifier)
                         :reader        world-server-identity
                         :documentation "The identity of this world process lineage.")
                        (transition-id
                         :initform      nil
                         :accessor      world-server-transition-id
                         :documentation "The planned transition that produced the current listener.")
                        (stop-connection
                         :initform      nil
                         :accessor      world-server-stop-connection
                         :documentation "The connection entitled to the final stop response.")
                        (stop-result
                         :initform      nil
                         :accessor      world-server-stop-result
                         :documentation "The result of draining host services and releasing the lease.")
                        (management-repl-endpoint
                         :initform      nil
                         :accessor      world-server-management-repl-endpoint
                         :type          t
                         :documentation "The process's management evaluation endpoint, when enabled."))
                       (:documentation "The process hosting every open channel of one world."))

(defclass world-endpoint ()
  ((mux :initarg       :mux
        :reader        world-endpoint-mux
        :documentation "The owner of accepted connections.")
   (listener :initform      nil
             :accessor      world-endpoint-listener
             :documentation "The loopback socket that accepts world connections.")
   (thread :initform      nil
           :accessor      world-endpoint-thread
           :documentation "The thread that accepts sockets from the listener.")
   (stopping-p :initform      nil
               :accessor      world-endpoint-stopping-p
               :documentation "Whether listener shutdown was requested.")
   (failure :initform      nil
            :accessor      world-endpoint-failure
            :documentation "The pending listener failure, protected by the server lock."))
  (:documentation "The listener and connection mux for one world."))

(defmethod management-repl-owner-configuration ((owner world-server))
  "The server configures the endpoint from its base configuration."
  (world-server-configuration owner))

(defmethod management-repl-owner-endpoint ((owner world-server))
  "The server keeps the process's endpoint in its own slot."
  (world-server-management-repl-endpoint owner))

(defmethod (setf management-repl-owner-endpoint) (endpoint (owner world-server))
  "The server keeps the process's endpoint in its own slot."
  (setf (world-server-management-repl-endpoint owner) endpoint))


;;;; -- Lifecycle --

(defvar *world-local-servers* nil
  "Servers owned by this process, keyed by selected endpoint directory.")

(defvar *world-local-servers-lock* (make-lock "Autolith local worlds")
  "Protects the process-local world server registry.")

(-> world-server-local (configuration) (option world-server))
(defun world-server-local (configuration)
  "Return the in-process server for the endpoint selected by CONFIGURATION, if registered."
  (with-lock-held (*world-local-servers-lock*)
    (rest (assoc (world-endpoint-directory configuration) *world-local-servers* :test #'equal))))

(-> world-server--register-local (world-server) null)
(defun world-server--register-local (server)
  "Register SERVER after acquiring the world lease."
  (with-lock-held (*world-local-servers-lock*)
    (push (cons (world-endpoint-directory (world-server-configuration server)) server)
          *world-local-servers*))
  nil)

(-> world-server--unregister-local (world-server) null)
(defun world-server--unregister-local (server)
  "Remove SERVER from the process-local registry."
  (with-lock-held (*world-local-servers-lock*)
    (setf *world-local-servers* (remove server *world-local-servers* :key #'rest :test #'eq)))
  nil)

(-> world-server--fresh-catalogue (world-server) world-catalogue)
(defun world-server--fresh-catalogue (server)
  "Install an empty catalogue at the revision after the last requested revision."
  (let ((previous (world-server-catalogue server)))
    (setf (world-server-catalogue server)
          (world-catalogue-create (world-server-configuration server)
                                  :statuses-function (lambda () (world-server--catalogue-statuses server))
                                  :revision          (if previous (1+ (world-catalogue-revision previous)) 1)))))

(-> world-server-create
    (configuration &key (:permission-mode (member :ask :auto :sandboxed :full-access))
                        (:launch-id (option string)) (:created-at (option integer)))
    world-server)
(defun world-server-create
    (configuration &key (permission-mode ':ask) launch-id created-at)
  "Prepare this process as the world server for CONFIGURATION and publish the endpoint.

LAUNCH-ID identifies this startup in the locator. CREATED-AT is the startup time.
Fresh values are generated if these arguments are omitted. The management REPL
and Slynk start with the server. Pristine and retained images use separate
endpoint namespaces."
  (let* ((pristine-p   (equal *world-image-selection* "pristine"))
         (failures     (if *checkpoint-boot-generation*
                           (application--prepare-process configuration
                                                         :pristine-p            pristine-p
                                                         :image-replay-failures nil)
                           (application--prepare-process configuration
                                                         :pristine-p pristine-p)))
         (bootstrapped (with-extension-registry-transaction
                         (application--load-extension-configuration
                          configuration :pristine-p pristine-p)
                         (provider-bootstrap-configuration configuration)))
         (server       (make-instance 'world-server
                                      :configuration            bootstrapped
                                      :permission-mode          permission-mode
                                      :mutation-replay-failures failures))
         (completed-p  nil))
    (unwind-protect
         (progn
           (setf (world-server-lease server) (world-server--lease-acquire bootstrapped))
           (application-client-upload-reap bootstrapped)
           (world-server--fresh-catalogue server)
           (setf (world-server-change-registration server)
                 (world-change-listen bootstrapped
                                      (lambda (domains) (world-server--publish server domains))))
           (setf (world-server-annealing-registration server)
                 (annealing-progress-listen
                  (lambda (workspace) (world-server--publish-annealing server workspace))))
           (world-compact-when-grown bootstrapped)
           (world-server--reconcile bootstrapped)
           (world-server--register-local server)
           (world-startup-assert-startup-active)
           (world-server--runtime-start server :launch-id launch-id :created-at created-at)
           (world-startup-finish-startup)
           (management-repl-start server)
           (slynk-start bootstrapped :background-p t)
           (setf completed-p t)
           server)
      (unless completed-p
        (world-server--shutdown server)))))

(-> world-server--reconcile (configuration) null)
(defun world-server--reconcile (configuration)
  "Recover interrupted channel removals and require canonical catalogue identities."
  ;; Removal recovery can do filesystem work. Keep it out of presentation locks.
  (handler-case (channel-remove-recover configuration)
    (error (cause)
      (warn 'world-session-warning
            :pathname (channel--removal-root configuration)
            :cause    cause)))
  nil)

(-> world-server-lock-pathname (configuration) pathname)
(defun world-server-lock-pathname (configuration)
  "Return the file whose process lease says a world server runs for CONFIGURATION's data root."
  (merge-pathnames "server.lock" (world-endpoint-directory configuration)))

(-> world-server--lease-acquire (configuration &key (:restart list)) t)
(defun world-server--lease-acquire (configuration &key restart)
  "Acquire the world lease of CONFIGURATION for a new server or matching RESTART."
  (let* ((pathname    (world-server-lock-pathname configuration))
         (lease
           (handler-case (lease-acquire pathname)
             (file-lock-busy ()
               (error 'world-error
                      :message   "Another world server already runs for this data root."
                      :pathname  pathname
                      :operation ':start))))
         (completed-p nil))
    (unwind-protect
         (progn
           (when (world-server-restarting-p configuration)
             (let ((marker (world-server--restart-mark-read
                            (world-server-restart-pathname configuration))))
               (unless (and restart
                            (eql (getf restart :launcher-pid) (getf marker :launcher-pid))
                            (equal (getf restart :generation-id) (getf marker :generation-id)))
                 (error 'world-error
                        :message   "The world server is restarting from its saved heap."
                        :pathname  pathname
                        :operation ':start))))
           (unless restart
             (world-server--restart-unmark configuration))
           (setf completed-p t)
           lease)
      (unless completed-p
        (lease-release lease)))))

(-> world-server-running-p (configuration) boolean)
(defun world-server-running-p (configuration)
  "Return true while a world server runs, whether or not its endpoint answers.

A server runs while a process holds the world's lease, and while it restarts
from its saved heap with the lease free. It publishes its endpoint again after
a checkpoint, so a client that finds it running waits for the endpoint
instead of starting a second server."
  (let ((pathname (world-server-lock-pathname configuration)))
    (or (ls-flock:file-lock-busy-p pathname)
        (world-server-restarting-p configuration))))

(-> world-server--open-listener (integer) (values sb-bsd-sockets:socket integer))
(defun world-server--open-listener (port)
  "Bind a loopback listener at PORT and return the socket and bound port."
  (let ((socket    (make-instance 'sb-bsd-sockets:inet-socket :type ':stream :protocol ':tcp))
        (started-p nil))
    (unwind-protect
         (progn
           (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
           (sb-bsd-sockets:socket-bind socket (sb-bsd-sockets:make-inet-address "127.0.0.1") port)
           (sb-bsd-sockets:socket-listen socket 16)
           (multiple-value-bind (address bound-port) (sb-bsd-sockets:socket-name socket)
             (declare (ignore address))
             (setf started-p t)
             (values socket bound-port)))
      (unless started-p
        (sb-bsd-sockets:socket-close socket)))))

(-> world-server--accept (world-server world-endpoint) null)
(defun world-server--accept (server endpoint)
  "Pass accepted sockets to the mux until the listener stops."
  (unwind-protect
       (handler-case
           (loop until (world-endpoint-stopping-p endpoint)
                 do (let ((socket (sb-bsd-sockets:socket-accept (world-endpoint-listener endpoint))))
                      (if (world-endpoint-stopping-p endpoint)
                          (sb-bsd-sockets:socket-close socket)
                          (world-mux-accept (world-endpoint-mux endpoint) socket))))
         (serious-condition (condition)
           (with-lock-held ((world-server-lock server))
             (unless (world-endpoint-stopping-p endpoint)
               (setf (world-endpoint-failure endpoint) condition)
               (sb-thread:condition-broadcast (world-server-condition-variable server))))))
    (sb-bsd-sockets:socket-close (world-endpoint-listener endpoint)))
  nil)

(-> world-server--listener-start (world-server world-endpoint) null)
(defun world-server--listener-start (server endpoint)
  "Start the listener at the world port, or allocate the initial port."
  (multiple-value-bind (socket port) (world-server--open-listener (or (world-server-port server) 0))
    (let ((started-p nil))
      (unwind-protect
           (setf (world-server-port server)            port
                 (world-endpoint-listener endpoint)   socket
                 (world-endpoint-stopping-p endpoint) nil
                 (world-endpoint-thread endpoint)
                 (make-thread (lambda () (world-server--accept server endpoint))
                              :name "Autolith world listener")
                 started-p t)
        (unless started-p
          (sb-bsd-sockets:socket-close socket)))))
  nil)

(-> world-server--listener-stop (world-server world-endpoint) null)
(defun world-server--listener-stop (server endpoint)
  "Stop and join the listener without closing accepted connections."
  (setf (world-endpoint-stopping-p endpoint) t)
  (when-let ((thread (shiftf (world-endpoint-thread endpoint) nil)))
    (when (thread-alive-p thread)
      (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type ':stream :protocol ':tcp)))
        (unwind-protect
             (handler-case
                 (sb-bsd-sockets:socket-connect socket (sb-bsd-sockets:make-inet-address "127.0.0.1")
                                               (world-server-port server))
               (sb-bsd-sockets:socket-error () nil))
          (sb-bsd-sockets:socket-close socket))))
    (sb-thread:join-thread thread :default nil))
  nil)

(-> world-server--runtime-stop
    (world-server &key (:reconnect-id (option string)) (:except t) (:function (option function)))
    null)
(defun world-server--runtime-stop (server &key reconnect-id except function)
  "Stop accepting connections and start sending GOAWAY before calling FUNCTION.

Cut off pending checkpoint output and join the mux even if FUNCTION fails."
  (let ((runtime     (world-server-runtime server))
        (connections nil))
    (unwind-protect
         (progn
           (when runtime
             (world-server--listener-stop server runtime)
             (setf connections (world-mux-quiesce (world-endpoint-mux runtime) :reconnect-id reconnect-id
                                                                                :except      except)))
           (when function (funcall function)))
      (when reconnect-id
        (dolist (connection connections)
          (world-mux--finish-checkpoint-output connection)))
      (dolist (connection connections)
        (world-mux-await-closed connection))
      (when runtime (setf (world-server-runtime server) nil))))
  nil)

(-> world-server--runtime-start
    (world-server &key (:launch-id (option string)) (:created-at (option integer)))
    null)
(defun world-server--runtime-start (server &key launch-id created-at)
  "Bind the world address and publish the local rendezvous."
  (let* ((launch  (or launch-id (if (world-server-port server)
                                  (getf (world-server-locator server) :launch-id)
                                  (daemon-random-nonce))))
         (runtime (make-instance 'world-endpoint
                                 :mux (world-mux-server-create
                                       server :identity (world-server-mux-identity server)))))
    (setf (world-server-created-at server) (or created-at (world-server-created-at server) (get-universal-time)))
    (setf (world-server-runtime server) runtime)
    (world-server--listener-start server runtime)
    (world-startup-publish-endpoint (world-server-configuration server)
                                    (list :host "127.0.0.1" :port (world-server-port server)
                                          :launch-id launch :server-id (world-server-identity server)
                                          :immutable-p (config :immutable-p (world-server-configuration server)))))
  nil)

(-> world-server-mux-identity (world-server) list)
(defun world-server-mux-identity (server)
  "Return the world identity and the planned transition for the mux greeting."
  (let ((transition (world-server-transition-id server))
        (identity   (world-server-identity server)))
    (list :pid           (current-process-id)
          :server-id     identity
          :generation    (or transition identity)
          :transition-id transition)))

(-> world-server-locator (world-server) list)
(defun world-server-locator (server)
  "Read the private locator and verify that the port and identity match SERVER."
  (let* ((configuration (world-server-configuration server))
         (locator       (world-startup-locator configuration)))
    (unless (and locator (eql (getf locator :port) (world-server-port server))
                 (equal (getf locator :server-id) (world-server-identity server)))
      (error 'world-error :operation ':rendezvous
                          :message   "The private locator does not identify this world server."))
    locator))

(-> world-server--recover-endpoint (world-server world-endpoint) null)
(defun world-server--recover-endpoint (server runtime)
  "Rebind a failed listener at the same address without replacing the mux."
  (unless (or (world-server-stopping-p server) (not (eq runtime (world-server-runtime server))))
    (handler-case
        (progn
          (world-server--listener-stop server runtime)
          (setf (world-endpoint-failure runtime) nil)
          (world-server--listener-start server runtime))
      (serious-condition (condition)
        (format *error-output* "~&World listener could not restart: ~A~%" (condition--report-text condition))
        (world-server-stop server :reason "The world listener could not restart."))))
  nil)

(-> world-server--schedule-deadline (list) (values (option integer) (option application)))
(defun world-server--schedule-deadline (hosts)
  "Return the earliest scheduled deadline and the application with that deadline outside the server lock."
  (let ((earliest nil) (application nil))
    (dolist (host hosts)
      (when (world-host-live-p host)
        (let* ((candidate  (world-host-application host))
               (controller (application-input-controller candidate))
               (deadline   (when (and controller (not (application-input-controller-stopping-p controller)))
                             (application-mission-schedules-next-time candidate))))
          (when (and deadline (or (null earliest) (< deadline earliest)))
            (setf earliest deadline application candidate)))))
    (values earliest application)))

(-> world-server-schedule-changed (world-server) null)
(defun world-server-schedule-changed (server)
  "Wake the main thread to recompute the wait after a schedule changes."
  (with-lock-held ((world-server-lock server))
    (incf (world-server-schedule-revision server))
    (sb-thread:condition-broadcast (world-server-condition-variable server)))
  nil)

(-> world-server--wake-schedule (application) null)
(defun world-server--wake-schedule (application)
  "Admit due mission work or report the scheduler failure to the controller."
  (handler-case
      (application-mission-schedules-wake application)
    (serious-condition (condition)
      (when-let ((controller (application-input-controller application)))
        (application-input-controller--record-failure controller condition (application-safe-backtrace)))))
  nil)

(-> world-server-run
    (configuration &key (:permission-mode (member :ask :auto :sandboxed :full-access)))
    (option integer))
(defun world-server-run (configuration &key (permission-mode ':ask))
  "Serve the world for CONFIGURATION until it is stopped.
Return the requested launcher exit status, or NIL."
  (let ((server (world-server-create configuration :permission-mode permission-mode
                                                  :launch-id        (getf (rest *world-startup-record*) :launch-id)
                                                  :created-at       (getf (rest *world-startup-record*) :created-at))))
    (unwind-protect
         (world-server-serve server)
      (world-server--shutdown server))))

(-> world-server-serve (world-server) (option integer))
(defun world-server-serve (server)
  "Run SERVER's main-thread jobs until it is stopped and its last channel has ended.

Return the launcher status a hosted session asked for, or NIL."
  (let* ((lock (world-server-lock server))
         (interval
          (* *world-server-sweep-seconds* internal-time-units-per-second))
         (due  (+ (get-internal-real-time) interval))
         (sweep
          (lambda ()
            (world-server--retire-unhealthy-hosts server)
            (world-server--unload-cold-hosts server)
            (world-server--maintain-shell-logs server)
            (setf due (+ (get-internal-real-time) interval)))))
    (loop
      (multiple-value-bind (hosts revision)
          (with-lock-held (lock)
            (values (unless (or (world-server-stopping-p server) (world-server-checkpointing-p server))
                      (copy-list (world-server-hosts server)))
                    (world-server-schedule-revision server)))
        (multiple-value-bind (deadline application) (world-server--schedule-deadline hosts)
          (let ((job
                  (with-lock-held (lock)
                    (let ((left    (- due (get-internal-real-time)))
                          (runtime (world-server-runtime server))
                          (wait    (and deadline (- deadline (get-universal-time)))))
                      (cond
                        ((not (deque-empty-p (world-server-jobs server)))
                         (deque-pop-front (world-server-jobs server)))
                        ((world-server-stopping-p server)
                         (return (world-server-exit-status server)))
                        ((and runtime (world-endpoint-failure runtime))
                         (lambda () (world-server--recover-endpoint server runtime)))
                        ((<= left 0)
                         sweep)
                        ((/= revision (world-server-schedule-revision server))
                         nil)
                        ((and wait (<= wait 0))
                         (lambda () (world-server--wake-schedule application)))
                        (t
                         (let ((seconds (/ left internal-time-units-per-second)))
                           (condition-wait (world-server-condition-variable server) lock
                                           :timeout (if wait (min seconds wait) seconds)))
                         nil))))))
            (when job (funcall job))))))))

(-> world-server--maintain-shell-logs (world-server) null)
(defun world-server--maintain-shell-logs (server)
  "Run one retention batch on the world thread and yield to other server jobs."
  (unless (or (world-server-stopping-p server) (world-server-checkpointing-p server))
    (handler-case
        (when (shell-log-maintenance-step (world-server-configuration server))
          (world-server--enqueue server (lambda () (world-server--maintain-shell-logs server))))
      (serious-condition (condition)
        (handler-case
            (format *error-output* "~&Shell log maintenance failed: ~A~%"
                    (condition--report-text condition))
          (serious-condition ()
            nil)))))
  nil)

(-> world-server-deliver-channel (world-server string) boolean)
(defun world-server-deliver-channel (server identifier)
  "Deliver to a ready channel or enqueue an attempt to load the agent for that channel."
  (let ((host (world-server--find-host server identifier)))
    (cond
      ((and host (world-host-live-p host))
       (application-world-deliver (world-host-application host))
       t)
      (t
       (world-server-wake-channel server identifier)
       nil))))

(-> world-server-wake-channel (world-server string) null)
(defun world-server-wake-channel (server identifier)
  "Serve channel IDENTIFIER without a terminal, so its agent reads the message that just reached it.

Nothing happens when nobody resides there, when it is the person's inbox, or
when a host serves it already. Nothing happens either while another holder
leases its conversation, as a running child does: that holder reads the
message. The channel goes cold again once it has been idle long enough. A
channel that cannot be served keeps its message waiting."
  (world-server--enqueue server
                         (lambda ()
                           (handler-case
                            (let* ((configuration
                                    (world-server-configuration server))
                                   (world (world-load configuration))
                                   (channel
                                    (world-channel-find world identifier)))
                              (when
                                  (and channel (not (channel-inbox-p channel))
                                       (find ':agent
                                             (world-channel-residents world
                                                                      identifier)
                                             :key #'participant-kind)
                                       (null
                                        (world-server--find-host server
                                                                 identifier))
                                       (not
                                        (conversation-lease-busy-p
                                         configuration identifier))
                                       (not (world-server-stopping-p server))
                                       (not
                                        (world-server-checkpointing-p server)))
                                (world-server--start-host server
                                                          :conversation-id
                                                          identifier :directory
                                                          (channel-workspace
                                                           channel)
                                                          :arguments
                                                          (list :switch-p t))))
                            (serious-condition (condition)
                              (handler-case
                                  (format *error-output*
                                          "~&World server could not serve channel ~A for its message: ~A~%"
                                          (conversation-identifier-display identifier)
                                          (condition--report-text condition))
                                (serious-condition ()
                                  nil))))))
  nil)

(-> world-server--host-idle-p (world-host) boolean)
(defun world-server--host-idle-p (host)
  "Return true while HOST's channel is served, no terminal shows it, and nothing runs or waits in it."
  (if-let ((controller (application-input-controller (world-host-application host))))
    (with-lock-held ((application-input-controller-lock controller))
      (world-server--host-idle-locked-p host (world-host-attached-p host)))
    (world-server--host-idle-locked-p host (world-host-attached-p host))))

(-> world-server--host-idle-locked-p (world-host boolean) boolean)
(defun world-server--host-idle-locked-p (host attached-p)
  "Return whether HOST is idle given ATTACHED-P. Hold the controller lock if present."
  (let* ((application  (world-host-application host))
         (controller   (application-input-controller application))
         (orchestrator (application--task-orchestrator application)))
    (and (world-host-ready-p host)
         (not (world-host-paused-p host))
         (null (world-host-exit-reason host))
         (not attached-p)
         (not (and controller (application-input-controller--busy-locked-p controller)))
         (not (and orchestrator (plusp (task-orchestrator-session-live-count orchestrator)))))))

(-> world-server--commit-idle-close (world-host) keyword)
(defun world-server--commit-idle-close (host)
  "Commit an idle HOST to close, or return the state that prevented closure."
  (let* ((application (world-host-application host))
         (session     (application-channel-endpoint application))
         (controller  (application-input-controller application))
         (hub         (application-client-hub application)))
    (if (and session controller)
        (with-lock-held ((application-input-controller-lock controller))
          (with-lock-held ((client-hub-lock hub))
            (with-lock-held ((channel-endpoint-lock session))
              (cond
                ((client-hub-routes hub)
                 ':attached)
                ((or (channel-endpoint-paused-p session)
                     (not (world-server--host-idle-locked-p host nil)))
                 ':running)
                ((application-input-controller--request-idle-exit-locked controller)
                 (setf (channel-endpoint-closing-p session) t
                       (world-host-state host) ':closing)
                 ':closing)
                (t
                 ':hosted)))))
        ':hosted)))

(-> world-server--retire-unhealthy-hosts (world-server) null)
(defun world-server--retire-unhealthy-hosts (server)
  "Request exit or retry cleanup of failed owners without releasing reservations early."
  (unless (world-server-checkpointing-p server)
    (dolist (host (world-server--hosts server))
      (when (world-host-closing-p host)
        (handler-case (world-server--close-host host)
          (serious-condition (condition)
            (unless (world-host-failure host)
              (setf (world-host-failure host) condition)))))))
  nil)

(-> world-server--unload-cold-hosts (world-server &key (:now real)) null)
(defun world-server--unload-cold-hosts (server &key (now (get-internal-real-time)))
  "Close every channel of SERVER that stayed idle the configured minutes, and note those just gone idle.

A closed channel leaves memory with its history; opening it, or a message to
its agent, serves it again. Nothing is unloaded while a checkpoint runs."
  (unless (world-server-checkpointing-p server)
    (let ((limit (* 60 (config :channel-idle-minutes (world-server-configuration server))
                    internal-time-units-per-second)))
      (dolist (host (world-server--hosts server))
        (if (and (world-host-live-p host) (world-server--host-idle-p host))
            (let ((since (world-host-idle-since host)))
              (cond
                ((null since)
                 (setf (world-host-idle-since host) now))
                ((>= (- now since) limit)
                 (unless (eq (world-server--commit-idle-close host) ':closing)
                   (setf (world-host-idle-since host) nil)))))
            (setf (world-host-idle-since host) nil)))))
  nil)

(-> world-server-stop (world-server &key (:reason (option string))) null)
(defun world-server-stop (server &key reason)
  "Request shutdown on the world thread, optionally with a notice for attached terminals."
  (with-lock-held ((world-server-lock server))
    (when (and reason (not (world-server-stop-reason server)))
      (setf (world-server-stop-reason server) reason))
    (setf (world-server-stopping-p server) t
          (world-server-checkpoint-cancel-p server) t)
    (dolist (startup (world-server-startups server))
      (setf (world-startup-cancelled-p startup) t))
    (sb-thread:condition-broadcast (world-server-condition-variable server)))
  nil)

(-> world-server--tell-attached (world-host string) null)
(defun world-server--tell-attached (host reason)
  "Close the routes for HOST with a launcher exit notice."
  (world-terminal-finish-attachments (world-host-application host) :status 0 :message reason)
  nil)

(-> world-server--shutdown (world-server) null)
(defun world-server--shutdown (server)
  "Drain the world before acknowledging an explicit stop."
  (world-server-stop server)
  (let ((connection (world-server-stop-connection server))
        (failure    nil))
    (flet ((attempt (function)
             "Perform one shutdown step, retaining the first failure."
             (handler-case (funcall function)
               (serious-condition (condition)
                 (unless failure (setf failure condition))))))
      (let ((reason (if connection "World server stopped." (world-server-stop-reason server)))
            (hosts  (world-server--hosts server)))
        (when reason
          (dolist (host hosts)
            (attempt (lambda () (world-server--tell-attached host reason)))))
        (dolist (host hosts)
          (attempt (lambda () (world-server--close-host host)))))
      (attempt (lambda () (world-server--runtime-stop server :except connection)))
      (when-let ((registration (shiftf (world-server-change-registration server) nil)))
        (attempt (lambda () (world-change-unlisten registration))))
      (when-let ((registration (shiftf (world-server-annealing-registration server) nil)))
        (attempt (lambda () (annealing-progress-unlisten registration))))
      (attempt (lambda () (world-change-feed-close (world-server-change-feed server))))
      (dolist (startup (with-lock-held ((world-server-lock server))
                         (copy-list (world-server-startups server))))
        (when-let ((thread (world-startup-thread startup)))
          (unless (eq thread (current-thread))
            (attempt (lambda () (join-thread thread))))))
      (dolist (host (world-server--hosts server))
        (when-let ((thread (world-host-thread host)))
          (unless (eq thread (current-thread))
            (attempt (lambda () (join-thread thread)))))
        (when (world-host-reserved-p host)
          (attempt (lambda () (world-server--close-host host)))))
      (attempt (lambda () (mcp-manager-pool-close (world-server-mcp-pool server))))
      (attempt (lambda () (management-repl-stop server)))
      (attempt #'slynk-stop)
      (attempt #'rlm-environment-pool-flush)
      (attempt (lambda () (telemetry--call-safely #'telemetry-shutdown)))
      (attempt (lambda () (world-server--unregister-local server)))
      (when-let ((lease (shiftf (world-server-lease server) nil)))
        (attempt (lambda () (lease-release lease)))))
    (when connection
      (with-lock-held ((world-server-lock server))
        (setf (world-server-stop-result server)
              (if failure
                  (make-condition 'world-mux-request-error :code ':unavailable
                                  :message                       "The world could not complete shutdown.")
                  (list :status ':stopped)))
        (sb-thread:condition-broadcast (world-server-condition-variable server)))
      (world-mux-await-closed connection))
    (when failure (error failure)))
  nil)

(-> world-server--hosts (world-server) list)
(defun world-server--hosts (server)
  "Return a snapshot of SERVER's hosts, newest first."
  (with-lock-held ((world-server-lock server))
    (copy-list (world-server-hosts server))))

(-> world-server--refresh-child-activities (world-server) null)
(defun world-server--refresh-child-activities (server)
  "Publish current child-channel turns to their parent channels."
  (let* ((hosts (remove-if-not #'world-host-live-p (world-server--hosts server)))
         (world (when hosts (world-load (world-server-configuration server))))
         (rows  (make-hash-table :test #'equal)))
    (dolist (host hosts)
      (let ((channel (world-host-channel host)))
        (when (application-world--agent-turn-active-p (world-host-application host))
          (let* ((agent  (find ':agent (world-channel-residents world channel) :key #'participant-kind))
                 (parent (and agent (participant-parent agent))))
            (when parent
              (push (append (list :channel    channel
                                  :id         (conversation-identifier-display channel)
                                  :agent      (participant-name agent)
                                  :index      most-positive-fixnum
                                  :state      ':running
                                  :assignment ""
                                  :detached   t)
                            (or (application-world-child-progress (world-host-application host))
                                '(:request-count 0)))
                    (gethash parent rows)))))))
    (dolist (host hosts)
      (let ((agent (find ':agent (world-channel-residents world (world-host-channel host))
                         :key #'participant-kind)))
        (application-set-world-child-activities
         (world-host-application host)
         (when agent (sort (gethash (participant-identifier agent) rows) #'string<
                           :key (lambda (activity) (getf activity :channel))))))))
  nil)

(-> world-server-note-child-activities (world-server) null)
(defun world-server-note-child-activities (server)
  "Coalesce child-activity updates into one queued refresh on SERVER."
  (with-lock-held ((world-server-lock server))
    (unless (world-server-child-activity-refresh-pending-p server)
      (world-server--enqueue-locked
       server
       (lambda ()
         (with-lock-held ((world-server-lock server))
           (setf (world-server-child-activity-refresh-pending-p server) nil))
         (handler-case (world-server--refresh-child-activities server)
           (world-error (cause)
             (warn 'world-session-warning
                   :pathname (configuration-world-path (world-server-configuration server))
                   :cause    cause)))))
      (setf (world-server-child-activity-refresh-pending-p server) t)))
  nil)

(-> world-server--wake (world-server) null)
(defun world-server--wake (server)
  "Wake SERVER's main thread and every waiter."
  (with-lock-held ((world-server-lock server))
    (sb-thread:condition-broadcast (world-server-condition-variable server)))
  nil)


;;;; -- Requests --

(-> world-server--publish (world-server list) null)
(defun world-server--publish (server domains)
  "Invalidate the catalogue before publishing the corresponding change."
  (world-catalogue-invalidate (world-server-catalogue server) domains :channel-id *world-change-channel-id*)
  (world-change-feed-publish (world-server-change-feed server) domains :channel-id *world-change-channel-id*)
  (when (and *world-change-channel-id* (member ':agent-name domains))
    ;; Avoid taking another channel's append lock on the caller's thread.
    (let ((channel *world-change-channel-id*))
      (world-server--enqueue server (lambda () (world-server--publish-agent-name server channel)))))
  nil)

(-> world-server--publish-agent-name (world-server string) null)
(defun world-server--publish-agent-name (server channel)
  "Publish the current resident name to attached clients if SERVER hosts CHANNEL."
  (when-let ((host (world-server--find-host server channel)))
    (when (world-host-live-p host)
      (handler-case (application-clients-publish-state (world-host-application host))
        (error (cause)
          (warn 'world-session-warning
                :pathname (configuration-world-path (world-server-configuration server))
                :cause    cause)))))
  nil)

(-> world-server--request-stop (world-server t) (values (or condition list) boolean))
(defun world-server--request-stop (server connection)
  "Reserve an idle connection for the final reply before starting shutdown."
  (with-lock-held ((world-server-lock server))
    (when (or (world-server-stopping-p server) (world-server-checkpointing-p server))
      (world-mux-reject ':busy "The world is already stopping or saving a checkpoint."))
    (world-mux-begin-stop-reply connection)
    (setf (world-server-stop-connection server) connection
          (world-server-stopping-p server) t
          (world-server-checkpoint-cancel-p server) t)
    (sb-thread:condition-broadcast (world-server-condition-variable server))
    (loop until (world-server-stop-result server)
          do (condition-wait (world-server-condition-variable server) (world-server-lock server)))
    (values (world-server-stop-result server) t)))

(-> world-server-request
    (world-server keyword list &key (:connection t) (:request-id (option (unsigned-byte 64)))) (values t &optional t))
(defun world-server-request (server method fields &key connection request-id)
  "Dispatch one request and return the result.

The second value marks a reserved stop result as terminal or supplies a
checkpoint publisher to call once after attempting to queue the reply."
  (let ((channel   (getf fields :channel-id))
        (catalogue (world-server-catalogue server)))
    (case method
      (:status
       (world-server-status server))
      (:open
       (handler-bind ((channel-loading-progress
                       (lambda (progress)
                         (world-change-feed-event (world-server-change-feed server) ':open-progress
                                                  :data         (list :step        (channel-loading-progress-step progress)
                                                                      :description (channel-loading-progress-description progress))
                                                  :operation-id (getf fields :operation-id)))))
         (world-server-open server fields)))
      (:catalogue
       (world-catalogue-page catalogue :revision          (getf fields :revision)
                                       :topology-revision (getf fields :topology-revision)
                                        :offset (getf fields :offset 0) :limit (getf fields :limit 64)
                                        :status-only-p    (getf fields :status-only-p)
                                        :details-p        (getf fields :details-p)
                                        :runtime-p        (getf fields :runtime-p)
                                        :request-id       (or request-id 0)))
      (:resolve
       (world-catalogue-resolve catalogue (getf fields :designator)
                                :channel-id channel :participant-id (getf fields :participant-id)))
      (:history
       (when (getf fields :sources-p)
         (unless (and (eq t (getf fields :sources-p)) connection
                      (member ':transcript-sources (world-mux-connection-capabilities connection)))
           (world-mux-reject ':permission-denied "Negotiate transcript sources before requesting source references.")))
       (world-server--request-history server fields :request-id request-id))
      (:source-read
       (unless (and connection (member ':transcript-sources (world-mux-connection-capabilities connection)))
         (world-mux-reject ':permission-denied "Negotiate transcript sources before reading source windows."))
       (world-server--request-source server fields))
      (:changed
       (world-change-notify (world-server-configuration server) :relay-p    nil
                                                                :domains    (getf fields :domains)
                                                                :channel-id channel)
       nil)
      (:wake-channel
       (world-server-deliver-channel server channel))
      ((:close :park)
       (world-server-close server channel :unattached-only-p (eq method ':park)))
      (:detach
       (world-mux-detach-channel (world-endpoint-mux (world-server-runtime server)) channel))
      (:pause
       (let ((host (world-server--find-host server channel)))
         (unless (and host (world-host-live-p host))
           (world-mux-reject ':not-found "No such hosted channel."))
         (application-world-terminal-pause (world-host-application host))))
      (:checkpoint
       (let* ((host        (if channel (world-server--find-host server channel)
                                      (find-if #'world-host-live-p (world-server--hosts server))))
              (application (and host (world-host-live-p host) (world-host-application host))))
         (unless application
           (world-mux-reject ':not-found "No such hosted channel."))
         (multiple-value-bind (message publish)
             (world-server--prepare-checkpoint
              application
              (checkpoint-backend-create (application-configuration application)
                                         (application-worker application)
                                         :tool-registry (application-tool-registry application)))
           (values (list :message message) publish))))
      (:resume
       (let ((result (world-server-open server (list :channel channel :switch-p t))))
         (when-let ((host (world-server--find-host server channel)))
           (application-world-terminal-resume (world-host-application host)))
         result))
      (:quiesce
       (world-server-quiesce server (getf fields :channels)))
      (:person-unread
       (world-server-person-unread-changed server))
      (:tell
       (world-server-tell server (or channel (getf fields :channel)) (getf fields :text)))
      (:stop
       (world-server--request-stop server connection))
      (otherwise
       (world-mux-reject ':unsupported-method "Unknown world method.")))))

(-> world-server--request-history (world-server list &key (:request-id (option (unsigned-byte 64)))) list)
(defun world-server--request-history (server fields &key request-id)
  "Read semantic records for an authorized channel, whether loaded or unloaded."
  (let* ((channel     (getf fields :channel-id))
         (catalogue   (world-server-catalogue server))
         (host        (and (stringp channel) (world-server--find-host server channel)))
         (application (and host (world-host-live-p host) (world-host-application host)))
         (limit       (getf fields :limit 64)))
    (unless (and (stringp channel) (typep limit '(integer 1 128)))
      (world-mux-reject ':invalid-arguments "History requires a channel and a bounded record limit."))
    (when (and (get-properties fields '(:before)) (get-properties fields '(:after)))
      (world-mux-reject ':invalid-arguments "History accepts either :before or :after."))
    (unless (or application (equal channel (getf (world-catalogue-resolve catalogue channel) :channel-id)))
      (world-mux-reject ':not-found "Unknown channel."))
    (let* ((identity     (conversation-pathname-for-id (world-catalogue-configuration catalogue) channel))
           (conversation (if application
                             (application-conversation application)
                             (conversation-replay-load-identity identity))))
      (unless (and (equal channel (conversation-identifier conversation))
                   (equal identity (conversation-pathname conversation)))
        (world-mux-reject ':not-found "No history matches that channel."))
      (apply #'application-client-history-load conversation :application application :limit limit
             :world (world-catalogue-mention-world catalogue) :request-id request-id
             (loop for (key value) on fields by #'cddr
                   when (member key '(:before :after :through-record-sequence :sources-p))
                     append (list key value))))))

(-> world-server--request-source (world-server list) list)
(defun world-server--request-source (server fields)
  "Read a cached source window for an authorized channel without loading the durable body."
  (let* ((channel   (getf fields :channel-id))
         (source    (getf fields :source-id))
         (cursor    (getf fields :record-cursor))
         (catalogue (world-server-catalogue server)))
    (unless (and (non-empty-string-p channel) (non-empty-string-p source) (proper-list-p cursor))
      (world-mux-reject ':invalid-arguments "Source reads require a channel, source identifier and record cursor."))
    (unless (equal channel (getf (world-catalogue-resolve catalogue channel) :channel-id))
      (world-mux-reject ':not-found "Unknown channel."))
    (apply #'application-transcript-source-read
           (application-client-history--pathname-scope
            (conversation-pathname-for-id (world-catalogue-configuration catalogue) channel))
           source cursor
           (loop for (key value) on fields by #'cddr
                 when (member key '(:before :after :limit)) append (list key value)))))

(-> world-server-tell (world-server t t) list)
(defun world-server-tell (server channel text)
  "Send prose as the person, or submit Lisp to CHANNEL's input controller."
  (unless (and (stringp channel) (stringp text))
    (error 'world-error :message "A tell names the channel and the message." :operation ':tell))
  (let* ((configuration (world-server-configuration server))
         (target        (world-channel-designated (world-load configuration) channel))
         (identifier    (channel-identifier target)))
    (if (input-lisp-p text)
        (let* ((host        (world-server--start-host
                             server :conversation-id identifier
                                    :directory       (channel-workspace target)
                                    :arguments       (list :switch-p t)))
               (application (world-host-application (world-server--wait-ready server host))))
          (application-input-controller--handle-submission
           (application-input-controller application) text :interactive-p nil))
        (world-message-send-human configuration :channel identifier :input text))
    (list :channel-id identifier)))

(-> world-server-status (world-server) list)
(defun world-server-status (server)
  "Return the identity, version and stop state of SERVER."
  (append (world-server-mux-identity server)
          (list :autolith-version *autolith-version* :created-at (world-server-created-at server)
                :stopping-p (world-server-stopping-p server))))

(-> world-server--channel-snapshots (world-server &optional list) list)
(defun world-server--channel-snapshots (server &optional (hosts (world-server--hosts server)))
  "Collect hosted state once after a semantic world or runtime change."
  (loop for host in hosts
        for health = (world-host-health host)
        for session = (application-channel-endpoint (world-host-application host))
        collect (if (and session (eq health ':ready))
                    (append (world-terminal-status-snapshot session) (list :host-health health))
                    (append (list :session-id (world-host-channel host) :cwd (world-host-workspace host)
                                  :state health :host-health health :terminal-attached-p nil)
                            (when session (list :created-at (channel-endpoint-created-at session)))))))

(-> world-server-awaited-agent-count (world-server string) (integer 0))
(defun world-server-awaited-agent-count (server channel)
  "Count working agents directly subscribed to by the resident in CHANNEL."
  (let* ((world  (world-catalogue-mention-world (world-server-catalogue server)))
         (agents (and world (world-catalogue--resident-agents world)))
         (agent  (and agents (gethash channel agents)))
         (by-id  (make-hash-table :test #'equal))
         (hosts  (and agent
                      (with-lock-held ((world-server-lock server))
                        (remove-if-not (lambda (host)
                                         (and (not (equal (world-host-channel host) channel))
                                              (member (world-host-channel host) (participant-subscriptions agent)
                                                      :test #'equal)))
                                       (world-server-hosts server))))))
    ;; Only subscribed hosts are sampled, after releasing the server lock.
    (dolist (status (world-server--channel-snapshots server hosts))
      (setf (gethash (getf status :session-id) by-id) status))
    (if agent (world-catalogue--awaited-agent-count agent agents by-id) 0)))

(-> world-host--activity (world-host) list)
(defun world-host--activity (host)
  "Subtract the origin of HOST from the counts of messages and mentions of the human participant."
  (let* ((application  (world-host-application host))
         (conversation (application-conversation application))
         (person       (application-world-human-identifier application)))
    (with-recursive-lock-held ((conversation-append-lock conversation))
      (mapcar #'- (list (conversation-message-count conversation)
                        (if person (gethash person (conversation-channel-mention-counts conversation) 0) 0))
              (world-host-activity-origin host)))))

(-> world-server--catalogue-statuses (world-server) (values list hash-table))
(defun world-server--catalogue-statuses (server)
  "Return the statuses of open channels and the counts for all channels hosted since SERVER started."
  (multiple-value-bind (hosts activity)
      (with-lock-held ((world-server-lock server))
        (values (copy-list (world-server-hosts server))
                (alexandria:copy-hash-table (world-server-retired-activity server))))
    (dolist (host hosts)
      (setf (gethash (world-host-channel host) activity) (world-host--activity host)))
    (values (world-server--channel-snapshots server hosts) activity)))

(defmethod (setf world-host-state) :after (value (host world-host))
  "Invalidate hosted status and catalogue projection when HOST changes lifecycle state."
  (declare (ignore value))
  (world-change-notify (application-configuration (world-host-application host))
                       :domains '(:catalogue :status) :channel-id (world-host-channel host)))

(-> world-server--publish-annealing (world-server string) null)
(defun world-server--publish-annealing (server workspace)
  "Publish client state to every channel of SERVER in WORKSPACE after its annealing progress changed."
  (dolist (host (world-server--hosts server))
    (let ((application (world-host-application host)))
      (when (string= workspace (annealing-progress-workspace-key (application-configuration application)))
        (application-clients-publish-state application))))
  nil)

(-> world-server-person-unread-changed (world-server) null)
(defun world-server-person-unread-changed (server)
  "Refresh the unread count in every channel. Retry if another count finished during the read."
  (let ((changed
          (loop for revision = (with-lock-held ((world-server-lock server)) (world-server-unread-revision server))
                for unread = (handler-case (world-person-unread (world-server-configuration server))
                               (autolith-error ()
                                 (return nil)))
                do (with-lock-held ((world-server-lock server))
                     (when (= revision (world-server-unread-revision server))
                       (incf (world-server-unread-revision server))
                       (return (loop for host in (world-server-hosts server)
                                     for application = (world-host-application host)
                                     unless (= unread (application-world-inbox-unread application))
                                       do (setf (application-world-inbox-unread application) unread)
                                       and collect application)))))))
    (mapc #'application-world-show-person-unread changed))
  nil)

(-> world-server--call-with-open-admission (world-server function &key (:check-p boolean)) t)
(defun world-server--call-with-open-admission (server function &key (check-p t))
  "Count an admitted operation through its result or response publication, without holding admission while it runs."
  (with-lock-held ((world-server-open-lock server))
    (with-lock-held ((world-server-lock server))
      (when check-p
        (world-server--check-open-admission server))
      (incf (world-server-open-count server))))
  (unwind-protect (funcall function)
    (with-lock-held ((world-server-lock server))
      (decf (world-server-open-count server))
      (sb-thread:condition-broadcast (world-server-condition-variable server)))))

(-> world-server--check-open-admission (world-server) null)
(defun world-server--check-open-admission (server)
  "Reject a new open after stop or checkpoint admission; the caller holds admission."
  (when (world-server-stopping-p server)
    (error 'world-error :message "The world server is stopping." :operation ':open))
  (when (world-server-checkpointing-p server)
    (error 'world-error :message  "The world server is checkpointing; retry after it resumes."
                       :operation ':checkpointing))
  nil)

(-> world-server--startup-active-p (world-startup) boolean)
(defun world-server--startup-active-p (startup)
  "Return true until STARTUP has settled and its construction thread has exited."
  (not (null (or (member (world-startup-phase startup) '(:reserved :building))
                 (let ((thread (world-startup-thread startup)))
                   (and thread (thread-alive-p thread)))))))

(-> world-server-open (world-server list) list)
(defun world-server-open (server arguments)
  "Load the selected channel and return the channel ID, incarnation and creation flag."
  (world-server--call-with-open-admission server
   (lambda ()
     (multiple-value-bind (host started-p skipped)
         (world-server--host-for server arguments)
       (channel-loading-report 5 "Starting channel")
       (world-server--wait-ready server host)
       (unless started-p
         (world-server--reconcile-launch server host (getf arguments :launch)))
       (loop for (identifier . message) in skipped
             do (application-present (world-host-application host)
                                     (terminal-failure-line
                                      (format nil
                                              "channel ~A could not open: ~A"
                                              (conversation-identifier-display identifier)
                                              message))))
       (list :channel-id (world-host-channel host) :incarnation (world-host-incarnation host)
             :started-p (not (null started-p)))))))

(-> world-server--cancel-startup (world-server string) (option string))
(defun world-server--cancel-startup (server channel)
  "Cancel an explicitly closed construction without abandoning its eventual cleanup."
  (with-lock-held ((world-server-lock server))
    (when-let ((startup (find-if (lambda (candidate)
                                   (and (equal (world-startup-key candidate) (list ':channel channel))
                                        (world-server--startup-active-p candidate)))
                                 (world-server-startups server))))
      (setf (world-startup-cancelled-p startup) t)
      (sb-thread:condition-broadcast (world-server-condition-variable server))
      (world-startup-identifier startup))))

(-> world-server-close (world-server t &key (:unattached-only-p boolean)) list)
(defun world-server-close (server channel &key unattached-only-p)
  "End the session of CHANNEL and answer once its end is requested.

With UNATTACHED-ONLY-P the channel is closed only while no terminal controls
it, and the answer says whether it was: a client cleaning up a channel it
started must not end one another terminal attached to since."
  (unless (stringp channel)
    (error 'world-error :message "A close names the channel to close."
           :operation            ':close))
  (let ((host (world-server--find-host server channel)))
    (unless host
      (when-let ((startup (world-server--cancel-startup server channel)))
        (return-from world-server-close
            (list :channel-id channel :closed-p t
                :startup startup :pending-p t)))
      (error 'world-error :message
             (format nil "Channel ~A is not open in this world server."
                     (conversation-identifier-display channel))
             :operation ':close :identifier channel))
    (let* ((application (world-host-application host))
           (session     (application-channel-endpoint application))
           (hub         (application-client-hub application)))
      (flet ((close-host ()
               "Close HOST and answer that it was."
               (world-server--close-host host)
               (list :channel-id (world-host-channel host) :closed-p t)))
        (cond ((not unattached-only-p)
               (close-host))
              ((null session)
               (close-host))
              (t
               (if-let ((committed-p
                           (with-lock-held ((client-hub-lock hub))
                             (with-lock-held ((channel-endpoint-lock session))
                               (unless (client-hub-routes hub)
                                 (setf (channel-endpoint-closing-p session) t))))))
                   (close-host)
                   (list :channel-id (world-host-channel host) :closed-p nil))))))))

(-> world-server-quiesce (world-server list) list)
(defun world-server-quiesce (server channels)
  "Close the hosted channels in CHANNELS if all are idle and unattached.
Wait for lease release outside admission locks. Return channel/state pairs for the hosts found."
  (progn
   (with-lock-held ((world-server-open-lock server))
     (when (world-server-checkpointing-p server)
       (error 'world-error :message
              "The world is checkpointing; retry after it resumes." :operation
              ':checkpointing)))
   (let* ((hosts
           (loop for channel in channels
                 for host = (world-server--find-host server channel)
                 when host
                 collect host))
          (states
           (mapcar
            (lambda (host)
              (cons (world-host-channel host)
                    (cond ((world-host-attached-p host)
                           ':attached)
                          ((world-server--host-idle-p host)
                           ':idle)
                          (t
                           ':running))))
            hosts)))
     (when (every (lambda (state) (eq (rest state) ':idle)) states)
        (dolist (host hosts)
          (setf (rest (assoc (world-host-channel host) states :test #'string=))
                (world-server--commit-idle-close host)))
       (dolist (host hosts)
         (let ((state (assoc (world-host-channel host) states :test #'string=)))
           (when (eq (rest state) ':closing)
             (let ((thread (world-host-thread host)))
                 (when (and thread (not (eq thread (current-thread))))
                   (sb-thread:join-thread thread :default nil))
                 (setf (rest state)
                       (if (world-host-reserved-p host)
                           ':hosted
                           ':closed)))))))
     (list :states (mapcar (lambda (state) (list (first state) (rest state))) states)))))


;;;; -- Hosting --

(-> world-host-channel (world-host) string)
(defun world-host-channel (host)
  "Return the identifier of the channel HOST serves."
  (conversation-identifier
   (application-conversation (world-host-application host))))

(-> world-host-workspace (world-host) string)
(defun world-host-workspace (host)
  "Return the canonical workspace of the channel HOST serves."
  (world-workspace-name
   (config :working-directory
           (application-configuration (world-host-application host)))))

(-> world-host-attached-p (world-host) boolean)
(defun world-host-attached-p (host)
  "Return true while a client follows HOST: a terminal that controls or watches it, or another structured client."
  (application-clients-attached-p (world-host-application host)))

(-> world-host-health (world-host) keyword)
(defun world-host-health (host)
  "Return HOST's availability without changing its reservation or lease."
  (let* ((application (world-host-application host))
         (thread      (world-host-thread host))
         (controller  (application-input-controller application))
         (session     (application-channel-endpoint application)))
    (cond
      ((eq (world-host-state host) ':retired)
       ':retired)
      ((eq (world-host-state host) ':closing)
       ':closing)
      ((world-host-failure host)
       ':failed)
      ((or (world-host-paused-p host) (eq (world-host-exit-reason host) ':checkpoint))
       ':paused)
      ((world-host-exit-reason host)
       ':closing)
      ((and thread (not (thread-alive-p thread)))
       ':failed)
      ((or (eq (world-host-state host) ':starting) (null thread))
       ':starting)
      ((and (world-host-ready-p host) controller
            (not (application-input-controller-exit-requested-p controller))
            (null (application-input-controller-failure controller))
            session (channel-endpoint-endpoint-live-p session))
       ':ready)
      (t
       ':failed))))

(-> world-host-live-p (world-host) boolean)
(defun world-host-live-p (host)
  "Return true when HOST is available for attachment."
  (eq (world-host-health host) ':ready))

(-> world-host-closing-p (world-host) boolean)
(defun world-host-closing-p (host)
  "Return true while unavailable HOST retains mandatory cleanup ownership."
  (not (null (member (world-host-health host) '(:closing :failed)))))

(-> world-server--check-host-opening (world-host) null)
(defun world-server--check-host-opening (host)
  "Refuse unavailable retained owners instead of constructing competitors."
  (let ((health (world-host-health host)))
    (when (member health '(:closing :failed :retired :paused :recovering))
      (error 'world-error :operation (case health
                                       (:paused
                                        ':checkpointing)
                                       (:recovering
                                        ':recovering)
                                       (otherwise
                                        ':closing))
                         :identifier (world-host-channel host)
                         :message    (format nil "Channel ~A is ~A; retry after its owner finishes the transition."
                                             (conversation-identifier-display (world-host-channel host))
                                             (string-downcase (symbol-name health))))))
  nil)

(-> world-host-reserved-p (world-host) boolean)
(defun world-host-reserved-p (host)
  "Return true until HOST retires after mandatory cleanup and actual lease release."
  (not (eq (world-host-state host) ':retired)))

(-> world-server--find-host (world-server string) (option world-host))
(defun world-server--find-host (server identifier)
  "Return SERVER's host holding channel IDENTIFIER, starting or serving, or NIL."
  (find-if (lambda (host)
             (and (world-host-reserved-p host)
                  (string= identifier (world-host-channel host))))
           (world-server--hosts server)))

(defclass world-channel-target ()
  ((application :initarg :application :reader world-channel-target-application
                :documentation "The hosted application that owns the channel.")
   (incarnation :initarg :incarnation :reader world-channel-target-incarnation
                :documentation "The identity of this hosted incarnation.")
   (lock :initarg :lock :reader world-channel-target-lock
         :documentation "The lock shared by final route admission and channel closure.")
   (admit-p :initarg :admit-p :reader world-channel-target-admit-p
            :documentation "A predicate to call with LOCK held immediately before committing admission."))
  (:documentation "A candidate channel with a predicate to recheck admission."))

(-> world-server-channel-target (world-server string &key (:incarnation (option string))) (option world-channel-target))
(defun world-server-channel-target (server channel-id &key incarnation)
  "Find the live incarnation for CHANNEL-ID and provide a predicate for final admission."
  (when-let ((host (world-server--find-host server channel-id)))
    (let ((application (world-host-application host))
          (current     (world-host-incarnation host)))
      (when-let ((session (application-channel-endpoint application)))
        (when (and (or (null incarnation) (equal current incarnation)) (world-host-live-p host))
          (make-instance 'world-channel-target :application application :incarnation current
                         :lock    (channel-endpoint-lock session)
                         :admit-p (lambda ()
                                    (and (eq (world-host-state host) ':ready)
                                         (eq (application-channel-endpoint application) session)
                                         (not (world-server-stopping-p server))
                                         (not (world-server-checkpointing-p server))
                                         (channel-endpoint-admits-attachment-p session)))))))))

(-> world-server--host-for (world-server list) (values world-host boolean &optional list))
(defun world-server--host-for (server arguments)
  "Return the host selected by ARGUMENTS, whether it was started now, and the channels passed over.

For a named channel or :INBOX-P, reuse its host or start one for a registered
channel. With :LATEST-P, select the directory's latest durable top-level
channel and open it by name.
Before the first message makes a new channel durable, reuse an available
workspace host. Other directory opens try available channels by latest activity.
Create a channel if none qualifies, or at once with :NEW-P.
The channels passed over are (IDENTIFIER . MESSAGE) pairs for workspace
channels whose conversation could not be loaded."
  (let* ((configuration (world-server-configuration server))
         (channel       (or (getf arguments :channel)
                           (when (getf arguments :inbox-p)
                             (channel-identifier (world-ensure-inbox configuration)))))
         (directory     (getf arguments :directory)))
    (cond
     ((stringp channel)
      (let* ((identifier (or (and (world-server--find-host server channel) channel)
                             (getf (world-catalogue-resolve (world-server-catalogue server) channel) :channel-id)))
             (host       (and identifier (world-server--find-host server identifier))))
       (if host
           (progn
            (world-server--check-host-opening host)
            (when (getf arguments :mcp-servers)
              (error 'world-error :message
                     (format nil
                             "Channel ~A is already running, so its tools cannot take the editor's MCP servers. Open it without them, or close it elsewhere first."
                             (conversation-identifier-display identifier))
                     :operation ':open :identifier identifier))
            (values host nil))
           (let ((registered (when identifier (world-channel-find (world-load configuration) identifier))))
             (unless registered
               (error 'world-error :message (format nil "Unknown channel ~A." channel)
                      :operation ':open :identifier identifier))
             (world-server--start-host server :conversation-id identifier
                                       :directory              (channel-workspace registered)
                                       :arguments              arguments)))))
     ((stringp directory)
      (unless (uiop/filesystem:directory-exists-p directory)
        (error 'world-error :message
               (format nil "The directory ~A does not exist." directory)
               :operation ':open))
      (let ((workspace (world-workspace-name directory)))
         (when (and (getf arguments :latest-p) (not (getf arguments :new-p)))
           (when-let ((latest (world-channel-latest-top-level configuration workspace)))
             (return-from world-server--host-for
               (world-server--host-for server (list* :channel latest arguments)))))
        (multiple-value-bind (host started-p skipped)
            (if (getf arguments :new-p)
                (values nil nil nil)
                (world-server--latest-host server workspace arguments))
          (if host
              (values host started-p skipped)
              (multiple-value-bind (host started-p)
                  (world-server--start-host server :directory workspace
                                            :arguments        arguments)
                (values host started-p skipped))))))
     (t
      (error 'world-error :message "An open names a channel or a directory."
             :operation            ':open)))))

(-> world-server-take-generation-warning (world-server) boolean)
(defun world-server-take-generation-warning (server)
  "Return true the first time a channel of SERVER asks to present the checkpoint health warning."
  (with-lock-held ((world-server-lock server))
    (not (shiftf (world-server--generation-warning-taken-p server) t))))

(-> world-server--latest-candidates (world-server string) list)
(defun world-server--latest-candidates (server workspace)
  "Return (IDENTIFIER . HOST) for WORKSPACE's top-level channels, the latest touched first.

HOST is the server's host of the channel, starting or serving, or NIL. Latest
touched is the newest write of the channel's conversation file; a hosted
channel with no file yet was started just now and counts as the newest. The
person's inbox is never a candidate: it is opened only by name."
  (let* ((configuration (world-server-configuration server))
         (world         (world-load configuration))
         (hosts         (remove-if-not (lambda (host)
                                         (and (world-host-reserved-p host)
                                              (string= workspace (world-host-workspace host))))
                                       (world-server--hosts server)))
         (candidates    nil))
    (dolist (channel (world-channels world))
      (when (and (world-channel-top-level-p world channel)
                 (string= workspace (channel-workspace channel)))
        (push (cons (channel-identifier channel)
                    (find (channel-identifier channel) hosts
                          :key #'world-host-channel :test #'string=))
              candidates)))
    (dolist (host hosts)
      (unless (or (assoc (world-host-channel host) candidates :test #'string=)
                  (world-channel-find world (world-host-channel host)))
        (push (cons (world-host-channel host) host) candidates)))
    (flet ((touched (candidate)
             (let ((written (conversation-storage-write-date
                             (conversation-pathname-for-id configuration (first candidate)))))
               (if (and (zerop written) (rest candidate))
                   (get-universal-time)
                   written))))
      (mapcar #'rest
              (stable-sort (mapcar (lambda (candidate) (cons (touched candidate) candidate))
                                   candidates)
                           #'> :key #'first)))))

(-> world-server--workspace-host-suitable-p (world-host list) boolean)
(defun world-server--workspace-host-suitable-p (host arguments)
  "Return whether HOST can accept a workspace open with ARGUMENTS."
  (not (or (world-host-attached-p host)
           (getf arguments :mcp-servers)
           (world-server--launch-conflict host (getf arguments :launch)))))

(-> world-server--latest-host (world-server string list) (values (option world-host) boolean list))
(defun world-server--latest-host (server workspace arguments)
  "Return the host of WORKSPACE's latest touched free channel, whether it was started now, and the channels passed over.

A hosted channel serves when no client controls it, the launch options of
ARGUMENTS can apply to it and they bring no MCP servers its tools would need;
an unhosted one starts when its conversation is free and loads. A channel
whose conversation cannot be loaded is passed over, as an (IDENTIFIER .
MESSAGE) pair, so one damaged conversation never keeps the workspace from
opening. Return NIL for the host when no channel qualifies."
  (let ((skipped nil))
    (dolist
        (candidate (world-server--latest-candidates server workspace)
                   (values nil nil (nreverse skipped)))
      (destructuring-bind
          (identifier . host)
          candidate
        (cond
         (host
          (world-server--check-host-opening host)
          (when (world-server--workspace-host-suitable-p host arguments)
             (return (values host nil (nreverse skipped)))))
         (t
          (handler-case
           (return
            (multiple-value-bind (host started-p)
                (world-server--start-host server :conversation-id identifier
                                          :directory workspace :arguments
                                          arguments)
              (values host started-p (nreverse skipped))))
           (conversation-in-use nil nil)
           (conversation-error (condition)
            (push (cons identifier (autolith-error-message condition))
                  skipped)))))))))

(-> world-server--launch-conflict (world-host list) (option string))
(defun world-server--launch-conflict (host launch)
  "Return the option of LAUNCH that channel HOST runs differently and cannot change, or NIL.

The model, provider and immutable mode are fixed when a channel's
application is built. The permission mode changes only while the channel
is not working: a turn or a job already
running keeps the mode it started under."
  (let* ((application   (world-host-application host))
         (configuration (application-configuration application))
         (model         (getf launch :model))
         (provider      (getf launch :provider))
         (mode          (getf launch :permission-mode)))
    (cond
      ((and mode
            (not (eq mode (application-permission-mode application)))
            (world-host-working-p host))
       (format nil "--permissions ~(~A~) while it is working" mode))
      ((and model (not (equal model (config :model configuration))))
       (format nil "--model ~A; it runs ~A" model (config :model configuration)))
      ((and provider (not (equal provider (config :model-provider configuration))))
       (format nil "--provider ~A" provider))
      ((and (getf launch :immutable-p) (not (config :immutable-p configuration)))
       "--immutable")
      (t
       nil))))

(-> world-server--reconcile-launch (world-server world-host list) null)
(defun world-server--reconcile-launch (server host launch)
  "Apply compatible LAUNCH options at the channel boundary or signal a conflict."
  (let* ((conflict    (world-server--launch-conflict host launch))
         (display     (conversation-identifier-display (world-host-channel host)))
         (application (world-host-application host))
         (requested   (getf launch :permission-mode)))
    (when conflict
      (error 'world-error
             :message    (format nil "Channel ~A is already running and cannot take ~A. Open it without that option, or open another channel."
                                 display conflict)
             :operation  ':open
             :identifier (world-host-channel host)))
    (when requested
      (let ((mode (world-server--permission-mode server requested))
            (hub  (application-client-hub application)))
        (flet ((may-select-mode-p ()
                   "Reject permission mode changes while a client controls the channel or a job is running.
The hub lock must be held."
                   (unless (eq mode (application-permission-mode application))
                     (let ((reason (cond ((find-if-not #'world-mux-route-watches-p (client-hub-routes hub))
                                          "controlled by another client")
                                         ((world-host-jobs-live-p host)
                                          "running a job"))))
                       (when reason
                         (error 'world-error
                                :message    (format nil "Cannot change the permission mode of channel ~A while it is ~A. Current mode: ~(~A~)."
                                                    display reason (application-permission-mode application))
                                :operation  ':open
                                :identifier (world-host-channel host)))
                       t))))
          (when (with-lock-held ((client-hub-lock hub)) (may-select-mode-p))
            (application-clients-call-as-work
             application
             (lambda ()
                (when (with-lock-held ((client-hub-lock hub))
                        (when (may-select-mode-p)
                          (application-set-channel-permission-mode application mode :publish-p nil)
                          t))
                  (application-present application
                                       (format nil "permission mode changed to ~(~A~)" mode))
                  (application-clients-publish-state application)))))))))
  nil)

(-> world-host-working-p (world-host) boolean)
(defun world-host-working-p (host)
  "Return true while HOST's channel runs a turn or a job."
  (let* ((application (world-host-application host))
         (controller  (application-input-controller application)))
    (or (and controller (application-input-controller-turn-active-p controller))
        (world-host-jobs-live-p host))))

(-> world-host-jobs-live-p (world-host) boolean)
(defun world-host-jobs-live-p (host)
  "Return true while HOST owns a child or session job."
  (plusp (world-terminal--live-job-count (world-host-application host))))

(-> world-server--permission-mode (world-server t) keyword)
(defun world-server--permission-mode (server value)
  "Return the permission mode VALUE selects, or SERVER's default."
  (cond
    ((null value)
     (world-server-permission-mode server))
    ((member value '(:ask :auto :sandboxed :full-access))
     value)
    (t
     (error 'world-error
            :message   (format nil "Unknown permission mode ~S." value)
            :operation ':open))))

(-> world-server--wait-startup (world-server world-startup) world-host)
(defun world-server--wait-startup (server startup)
  "Await the shared construction and report progress until its outcome is available."
  (let ((last-progress nil))
    (loop
     (let ((host nil) (failure nil) (progress nil))
       (with-lock-held ((world-server-lock server))
         (setf host (world-startup-host startup)
               failure (world-startup-failure startup)
               progress (world-startup-progress startup))
         (unless (or host failure (not (equal last-progress progress)))
           (condition-wait (world-server-condition-variable server)
                           (world-server-lock server))))
       (when (and progress (not (equal last-progress progress)))
         (setf last-progress progress)
         (apply #'channel-loading-report progress))
       (when failure (error failure))
       (when host (return host))))))

(-> world-server--construct-startup (world-server world-startup function) null)
(defun world-server--construct-startup (server startup function)
  "Construct STARTUP once and publish either its host or its original failure to all waiters."
  (with-lock-held ((world-server-lock server))
    (setf (world-startup-phase startup) ':building
          (getf (world-startup-timings startup) :build-started-at)
          (get-internal-real-time)))
  (unwind-protect
      (handler-case
       (handler-bind ((channel-loading-progress
                       (lambda (progress)
                         (with-lock-held ((world-server-lock server))
                           (setf (world-startup-progress startup)
                                 (list
                                  (channel-loading-progress-step progress)
                                  (channel-loading-progress-description
                                   progress)))
                           (sb-thread:condition-broadcast
                            (world-server-condition-variable server))))))
         (let ((host (funcall function)))
           (with-lock-held ((world-server-lock server))
             (progn
              (setf (world-startup-host startup) host
                    (world-startup-phase startup) ':constructed
                    (getf (world-startup-timings startup) :constructed-at)
                    (get-internal-real-time))
              (when (world-host-ready-p host)
                (setf (getf (world-startup-timings startup) :endpoint-ready-at)
                      (get-internal-real-time)))))))
       (serious-condition (condition)
              (with-lock-held ((world-server-lock server))
                (setf (world-startup-failure startup) condition
                      (world-startup-phase startup) ':failed))))
    (with-lock-held ((world-server-lock server))
      (unless (or (world-startup-host startup) (world-startup-failure startup))
        (setf (world-startup-failure startup)
              (make-condition 'world-error :operation ':open :identifier
                              (world-startup-identifier startup) :message
                              "The channel construction exited without an outcome.")
              (world-startup-phase startup) ':failed))
      (sb-thread:condition-broadcast
       (world-server-condition-variable server))))
  nil)

(-> world-server--start-host
    (world-server &key (:conversation-id (option string)) (:directory string) (:arguments list))
    (values world-host boolean &optional))
(defun world-server--start-host
       (server &key conversation-id directory arguments)
  "Reserve one channel before constructing it off the admission path; return its host and whether this caller owns the new admission."
  (let* ((key
          (if conversation-id
              (list ':channel conversation-id)
              (if (getf arguments :new-p)
                  (list ':new (make-identifier))
                  (list ':workspace directory))))
         (startup    nil)
         (existing   nil)
         (owner-p    nil)
         (waiting-at (get-internal-real-time)))
    (with-lock-held ((world-server-open-lock server))
      (world-server--check-open-admission server)
      (setf existing
              (and conversation-id
                   (world-server--find-host server conversation-id)))
      (progn
       (when existing (world-server--check-host-opening existing))
       (unless existing
         (with-lock-held ((world-server-lock server))
           (setf (world-server-startups server)
                 (remove-if
                  (lambda (candidate)
                    (and (not (world-server--startup-active-p candidate))
                         (let ((host (world-startup-host candidate)))
                           (or (null host)
                               (not (world-host-reserved-p host))))))
                  (world-server-startups server)))
           (setf startup
                   (find-if
                    (lambda (candidate)
                      (and (equal key (world-startup-key candidate))
                           (if-let ((host (world-startup-host candidate)))
                               (and (world-host-reserved-p host)
                                    (or conversation-id
                                        (world-server--workspace-host-suitable-p
                                         host arguments)))
                               (world-server--startup-active-p candidate))))
                    (world-server-startups server)))
           (unless startup
             (setf startup
                     (make-instance 'world-startup :key key :identifier
                                    (symbol-name (gensym "startup-")) :timings
                                    (list :reserved-at (get-internal-real-time)
                                          :lock-wait
                                          (- (get-internal-real-time)
                                             waiting-at)))
                   owner-p t)
             (push startup (world-server-startups server))))
         (when owner-p
           (handler-case
            (setf (world-startup-thread startup)
                  (make-thread
                   (lambda ()
                     (world-server--construct-startup server startup
                      (lambda ()
                        (world-server--build-host server :conversation-id
                         conversation-id :directory directory :arguments
                         arguments :startup startup))))
                   :name
                   (format nil "Autolith ~A"
                           (world-startup-identifier startup))))
            (serious-condition (condition)
                   (with-lock-held ((world-server-lock server))
                     (setf (world-startup-failure startup) condition
                           (world-startup-phase startup) ':failed)
                     (sb-thread:condition-broadcast
                      (world-server-condition-variable server)))))))))
    (values (or existing (world-server--wait-startup server startup)) owner-p)))

(-> world-server--build-host
    (world-server &key (:conversation-id (option string)) (:directory string)
     (:arguments list) (:startup (option world-startup)))
    world-host)
(defun world-server--build-host
       (server &key conversation-id directory arguments startup)
  "Build the application of CONVERSATION-ID, or a new one, in DIRECTORY and serve it.

ARGUMENTS carry the opening client's choices, among them the :LAUNCH options
it stated explicitly, which the new channel takes, and an editor's
:MCP-SERVERS, which its tools include. The host is listed before
its thread starts, so a second open of the same channel waits for it, and is
forgotten again when no thread could start."
  (let ((launch (getf arguments :launch)))
    (when (and (getf launch :provider) (null (getf launch :model)))
      (error 'world-error :message
             "--provider requires --model MODEL; a channel cannot take a provider alone."
             :operation ':open)))
  (let* ((base    (world-server-configuration server))
         (launch  (getf arguments :launch))
         (configuration
          (apply #'configuration-copy base :working-directory
                 (uiop/pathname:ensure-directory-pathname directory)
                 (append
                  (when (getf launch :model)
                    (list :model (getf launch :model) :model-provider
                          (or (getf launch :provider) "")
                          :model-selection-override-p t))
                  (when (getf launch :immutable-p) (list :immutable-p t)))))
         (timings nil)
         (application
          (application--build configuration :conversation-id conversation-id
                              :mcp-pool                      (world-server-mcp-pool server)
                              :pristine-p                    (equal *world-image-selection* "pristine")
                              :permission-mode
                              (world-server--permission-mode server (getf arguments :permission-mode))
                              :explicit-permission-mode
                              (when (getf launch :permission-mode)
                                (world-server--permission-mode server (getf launch :permission-mode)))
                              :mutation-replay-failures
                              (world-server-mutation-replay-failures server)
                              :client-pane
                              (list :rows    (getf arguments :rows)
                                    :columns (getf arguments :columns))
                              :mark
                              (lambda (key)
                                (setf (getf timings key) (get-internal-real-time)))
                              :tool-registry-function
                              (when-let ((servers (getf arguments :mcp-servers)))
                                (lambda (configuration conversation)
                                  (declare (ignore conversation))
                                  (acp-mcp-create-tool-registry
                                     configuration (mapcar #'acp-extension-value servers))))))
         (host    (make-instance 'world-host :application application))
         (counts  (world-host--activity host)))
    (setf (application-world-server application) server)
    (with-lock-held ((world-server-lock server))
      (when startup
        (setf (world-startup-timings startup) (append timings (world-startup-timings startup))))
      ;; The resumed chunk can contain fewer messages than the previous one.
      (let ((prior (gethash (world-host-channel host) (world-server-retired-activity server) '(0 0))))
        (setf (world-host-activity-origin host) (mapcar #'- counts prior)))
      (push host (world-server-hosts server)))
    (handler-case
     (progn
      (when
          (or (world-server-stopping-p server)
              (and startup (world-startup-cancelled-p startup)))
        (error 'world-error :operation ':open-cancelled :identifier
               (world-host-channel host) :message
               "The owned channel startup was cancelled."))
      (world-server--serve-host server host
                               :initial-command    (and (getf arguments :pick-channel-p) "(open)")
                               :adaptation-offer-p t))
     (serious-condition (condition)
            (unwind-protect
                (application--discard-connection-resources application
                                                           (application-tool-registry
                                                            application)
                                                           (application-worker
                                                            application))
              (setf (world-host-failure host) condition)
              (world-server--release-host server host))
            (error condition)))
    host))

(-> world-server--serve-host
           (world-server world-host &key (:initial-command (option string))
                                         (:adaptation-offer-p boolean)
                                         (:resume-p boolean)
                                         (:notice (or null string list)))
           null)
(defun world-server--serve-host (server host &key initial-command adaptation-offer-p resume-p notice)
  "Start the channel owner thread for HOST. Use RESUME-P to resume after a checkpoint."
  (let ((application (world-host-application host))
        (channel     (world-host-channel host)))
    (setf (client-hub-change-function (application-client-hub application))
          (lambda (domains)
            (world-change-notify (application-configuration application) :domains domains :channel-id channel))))
  (setf (world-host-thread host)
        (make-thread
         (lambda ()
           (world-server--host server host
                               :initial-command    initial-command
                               :adaptation-offer-p adaptation-offer-p
                               :resume-p           resume-p
                                :notice            notice))
         :name (format nil "Autolith channel ~A"
                       (conversation-identifier-display (world-host-channel host)))))
  nil)

(-> world-server--thread-bindings (application) list)
(defun world-server--thread-bindings (application)
  "Return the special bindings threads serving APPLICATION start with.

Threads inherit no dynamic bindings, so the hosting thread's APPLICATION
reaches endpoint, tool and job threads through this alist, which names
itself so that threads those threads start inherit it too."
  (let* ((inherited (cons 'bordeaux-threads:*default-special-bindings* nil))
         (bindings  (list (cons '*active-application* (list 'quote application))
                          (cons '*world-startup-record* nil)
                          inherited)))
    (setf (rest inherited) (list 'quote bindings))
    bindings))

(-> world-server--host
    (world-server world-host &key (:initial-command (option string))
                                  (:adaptation-offer-p boolean)
                                  (:resume-p boolean)
                                  (:notice (or null string list)))
  null)
(defun world-server--host (server host &key initial-command adaptation-offer-p resume-p notice)
  "Serve HOST's application on this thread until its session ends.

Report the launcher exit status to attached clients. An update or rollback
stops the shared server. A fatal error ends only this channel. A checkpoint
pauses HOST so it can resume on another thread with RESUME-P and NOTICE."
  (let* ((application            (world-host-application host))
         (configuration          (application-configuration application))
         (bordeaux-threads:*default-special-bindings*
          (world-server--thread-bindings application))
         (*active-application*   application)
         (*world-startup-record* nil)
         (*default-pathname-defaults*
          (config :working-directory configuration)))
    (unwind-protect
        (handler-case
         (handler-bind ((main-launcher-exit-condition
                         (lambda (condition)
                           (multiple-value-bind (status message details)
                               (main--launcher-exit-text condition)
                             (world-terminal-finish-attachments application :status
                                                            status :message
                                                            message :details
                                                            details)))))
           (setf (world-host-exit-reason host)
                 (or
                  (application-serve application :initial-command
                                     initial-command :adaptation-offer-p
                                     adaptation-offer-p :resume-p
                                     resume-p :notice notice
                                     :quiescer
                                     (lambda (function)
                                       (declare (ignore function))
                                       (error 'checkpoint-error :message
                                              "A hosted channel checkpoints through its world server."
                                              :stage ':validation :pathname
                                              nil))
                                     :ready-function
                                     (lambda (served)
                                       (declare (ignore served))
                                       (world-server--note-ready server
                                                                 host)))
                  ':finished)))
         (main-launcher-exit-condition (condition)
          (world-server--note-launcher-exit server host condition))
         (serious-condition (condition)
                (world-server--note-failure server host condition)))
      (if (eq (world-host-exit-reason host) ':checkpoint)
          (with-lock-held ((world-server-lock server))
            (setf (world-host-paused-p host) t
                  (world-host-state host) ':paused)
            (sb-thread:condition-broadcast
             (world-server-condition-variable server)))
          (handler-case (world-server--release-host server host)
            (serious-condition (condition)
              (world-server--note-failure server host condition))))))
  nil)

(-> world-server--note-ready (world-server world-host) null)
(defun world-server--note-ready (server host)
  "Record endpoint readiness without surrendering a close already requested."
  (let ((closing-p nil))
    (with-lock-held ((world-server-lock server))
      (setf closing-p (or (world-server-stopping-p server)
                         (eq (world-host-state host) ':closing))
            (world-host-ready-p host) t
            (world-host-state host) (if closing-p ':closing ':ready))
      (dolist (startup (world-server-startups server))
        (when (eq (world-startup-host startup) host)
          (setf (getf (world-startup-timings startup) :endpoint-ready-at) (get-internal-real-time))))
      (incf (world-server-schedule-revision server))
      (sb-thread:condition-broadcast (world-server-condition-variable server)))
    (if closing-p
        (world-server--close-host host)
        (world-server-note-child-activities server)))
  nil)

(-> world-server--note-failure (world-server world-host condition) null)
(defun world-server--note-failure (server host condition)
  "Record CONDITION as what ended HOST's session, so an opener learns why."
  (with-lock-held ((world-server-lock server))
    (unless (world-host-failure host)
      (setf (world-host-failure host) condition))
    (setf (world-host-exit-reason host) ':failed)
    (sb-thread:condition-broadcast (world-server-condition-variable server)))
  (handler-case
      (format *error-output* "~&Channel ~A ended: ~A~%"
              (conversation-identifier-display (world-host-channel host))
              (condition--report-text condition))
    (serious-condition ()
      nil))
  nil)

(-> world-server--note-launcher-exit (world-server world-host condition) null)
(defun world-server--note-launcher-exit (server host condition)
  "End HOST for launcher exit CONDITION, stopping SERVER for an update or rollback."
  (with-lock-held ((world-server-lock server))
    (setf (world-host-exit-reason host) ':launcher-exit)
    (unless (typep condition 'fatal-control-path-error)
      (setf (world-server-exit-status server)
            (values (main--launcher-exit condition)))))
  (if (typep condition 'fatal-control-path-error)
      (progn
        (multiple-value-bind (status message) (main--launcher-exit condition)
          (declare (ignore status))
          (format *error-output* "~&~A~%" message)
          (finish-output *error-output*))
        (world-server--wake server))
      (world-server-stop server))
  nil)

(-> world-server--release-host (world-server world-host) null)
(defun world-server--release-host (server host)
  "Forget HOST after its session ended, drop the editor credentials its MCP servers held, and wake whoever waits for it."
  (with-lock-held ((world-host-retirement-lock host))
    (unless (eq (world-host-state host) ':retired)
      (setf (world-host-state host) ':closing)
      (let ((application (world-host-application host))
            (failures    nil))
        (flet ((attempt (function)
                 (handler-case (funcall function)
                   (serious-condition (condition) (push condition failures)))))
          (attempt (lambda () (world-terminal-stop application)))
         (attempt (lambda () (tool-registry-close-runtime-state (application-tool-registry application))))
         (attempt (lambda () (application-disconnect-task-presentation application)))
         (attempt (lambda ()
                    (when (application-worker application)
                      (lisp-worker-manager-stop (application-worker application)))))
         (attempt (lambda ()
                    (acp-mcp-release-credentials
                     (mcp-tool-registry-manager (application-tool-registry application))))))
        (when failures
          (unless (world-host-failure host)
            (setf (world-host-failure host) (first (last failures))))
          (error 'world-error :operation ':closing :identifier (world-host-channel host)
                             :message "Channel cleanup is incomplete; its owner retains the conversation lease.")))
      (let ((activity (world-host--activity host)))
        (application-release-conversation-lease (world-host-application host))
        (with-lock-held ((world-server-lock server))
          (setf (gethash (world-host-channel host) (world-server-retired-activity server)) activity
                (world-server-hosts server) (remove host (world-server-hosts server))
                (world-server-startups server)
                (remove host (world-server-startups server) :key #'world-startup-host)
                (world-host-state host) ':retired)
          (unless (or (world-host-ready-p host) (world-host-failure host))
            (setf (world-host-failure host)
                  (make-condition 'world-error :message
                                  "The channel's session ended before its endpoint was published."
                                  :operation ':open :identifier
                                  (world-host-channel host))))
          (sb-thread:condition-broadcast
           (world-server-condition-variable server))))
      nil)))

(-> world-server--wait-ready (world-server world-host) world-host)
(defun world-server--wait-ready (server host)
  "Wait for HOST's endpoint or signal its session failure."
  (let ((lock (world-server-lock server)))
    (with-lock-held (lock)
      (loop
       (cond
        ((world-host-failure host)
         (error 'world-error :message
                (format nil "The channel failed: ~A"
                        (condition--report-text (world-host-failure host) :limit 400))
                :operation ':open :identifier (world-host-channel host)))
        ((world-host-live-p host)
         (return host))
        ((world-host-closing-p host)
         (world-server--check-host-opening host))
        (t
         (condition-wait (world-server-condition-variable server) lock :timeout
                         0.5)))))))

(-> world-server--close-host (world-host) null)
(defun world-server--close-host (host)
  "Request exit while retaining ownership, or retry retirement after serving ended."
  (unless (eq (world-host-state host) ':retired)
    (setf (world-host-state host) ':closing)
    (let* ((application (world-host-application host))
           (controller  (application-input-controller application))
           (thread      (world-host-thread host)))
      (if (or (and thread (not (thread-alive-p thread)))
              (and (null thread) (world-host-failure host)))
          (world-server--release-host (application-world-server application) host)
          (when controller
            (application-input-controller--request-exit controller ':world-terminal-kill)))))
  nil)


;;;; -- Checkpoints --

;;; A fork checkpoint needs the forking thread to be the only live thread.
;;; The server's main thread takes it. First it holds every channel's new
;;; turns and waits, however long that takes, until no turn runs and no job
;;; is live: work already under way finishes, with any jobs it starts and
;;; waits for. Then every channel's session ends, its clients told to
;;; reconnect, its thread joined, its tool runtimes and job pools closed, and
;;; the endpoints, the management REPL and Slynk stop around the fork. Every
;;; channel is then served again on a new thread and the held turns start.
;;; A channel asks for a checkpoint and lets its turn end, since its own
;;; thread is among those that must end.

(defparameter *world-server-checkpoint-poll-seconds* 0.05
  "How often a waiting checkpoint looks again for work under way.")

(-> world-server--check-checkpoint-credentials (world-server) null)
(defun world-server--check-checkpoint-credentials (server)
  "Refuse to save SERVER while any hosted tool registry holds literal client credentials."
  (when (some (lambda (host)
                (acp-mcp-literal-credentials-p
                 (application-tool-registry (world-host-application host))))
              (world-server--hosts server))
    (world-mux-reject ':busy "Close channels with client-supplied MCP credentials before checkpointing."))
  nil)

(-> world-server-checkpoint (application t) string)
(defun world-server-checkpoint (application backend)
  "Schedule a checkpoint of the world server hosting APPLICATION with BACKEND, and say so.

The checkpoint runs on the server's main thread once this channel's turn has
ended, pausing every channel; the outcome is presented in each channel when
it is served again. Where the host cannot fork, the server saves its exact
heap and restarts from it instead."
  (multiple-value-bind (message publish)
      (world-server--prepare-checkpoint application backend)
    (funcall publish)
    message))

(-> world-server--prepare-checkpoint (application t) (values string function))
(defun world-server--prepare-checkpoint (application backend)
  "Validate the checkpoint and return the message and a publisher to call once."
  (let ((server       (application-world-server application))
        (reconnect-id (make-identifier))
        (restart-p    (platform-supports-p *platform* ':restartable-image-saver)))
    (unless (typep server 'world-server)
      (error 'checkpoint-error
             :message  "This session is not hosted by a world server."
             :stage    ':validation
             :pathname nil))
    (world-server--check-checkpoint-credentials server)
    (values (if restart-p
                "checkpoint scheduled: every channel will be paused while a checkpoint is saving, then resumed after the world server restarts from it"
                "checkpoint scheduled: every channel will be paused while a checkpoint is saving, then resumed")
            (lambda ()
              (world-server--enqueue server
                                     (lambda ()
                                       (funcall (if restart-p
                                                    #'world-server--restart-job
                                                    #'world-server--checkpoint-job)
                                                server
                                                :application  application
                                                :backend      backend
                                                :reconnect-id reconnect-id)))))))

(-> world-server--enqueue (world-server function) null)
(defun world-server--enqueue (server job)
  "Run JOB on SERVER's main thread after the jobs before it."
  (with-lock-held ((world-server-lock server))
    (world-server--enqueue-locked server job))
  nil)

(-> world-server--enqueue-locked (world-server function) null)
(defun world-server--enqueue-locked (server job)
  "Queue JOB under the held lock of SERVER and wake the main thread."
  (deque-push-back (world-server-jobs server) job)
  (sb-thread:condition-broadcast (world-server-condition-variable server))
  nil)

(-> world-server-call-quiesced (world-server application function) t)
(defun world-server-call-quiesced (server application function)
  "Run FUNCTION on SERVER's main thread with APPLICATION's checkpoint quiescer bound, and return its values.

FUNCTION may call the quiescer with a thunk, which then runs with every
channel paused and the process services stopped, as a checkpoint backend
does; the channels are served again once FUNCTION returns. The caller must
not be a channel's thread, which could not end for the pause."
  (let ((lock    (world-server-lock server))
        (done-p  nil)
        (results nil)
        (failure nil))
    (world-server--enqueue
     server
     (lambda ()
       (handler-case
           (setf results
                 (multiple-value-list
                  (world-server--call-with-quiescer server
                                                    :application  application
                                                    :function     function
                                                    :reconnect-id (make-identifier))))
         (serious-condition (condition)
           (setf failure condition)))
       (with-lock-held (lock)
         (setf done-p t)
         (sb-thread:condition-broadcast (world-server-condition-variable server)))))
    (with-lock-held (lock)
      (loop until done-p
            do (condition-wait (world-server-condition-variable server) lock)))
    (if failure
        (error failure)
        (values-list results))))

(-> world-server--checkpoint-job
    (world-server &key (:application application) (:backend t) (:reconnect-id string))
    null)
(defun world-server--checkpoint-job (server &key application backend reconnect-id)
  "Take the checkpoint APPLICATION asked for with BACKEND, pausing every channel for the fork."
  (let ((outcome nil))
    (flet ((notice (served)
             "Return what channel SERVED is told about the outcome."
             (cond
               ((typep outcome 'condition)
                (terminal-failure-line
                 (format nil "~:[world server checkpoint~;checkpoint~] failed: ~A"
                         (eq served application)
                         (bounded-string (princ-to-string outcome) :limit 400))))
               ((eq served application)
                (terminal-notice-line
                 (format nil "checkpoint ~A is publishing in process ~D"
                         (generation-identifier outcome)
                         (generation-coordinator-pid outcome))))
               (t
                (terminal-notice-line
                 (format nil "world server saved checkpoint ~A"
                         (generation-identifier outcome)))))))
      (world-server--call-with-quiescer
       server
       :application     application
       :function        (lambda ()
                          (handler-case
                              (setf outcome (checkpoint-create backend))
                            (serious-condition (condition)
                              (setf outcome condition))))
       :reconnect-id    reconnect-id
       :notice-function #'notice
       :cancel-function (lambda ()
                          (setf outcome (world-server--cancelled-condition))))))
  nil)

(-> world-server--cancelled-condition () checkpoint-error)
(defun world-server--cancelled-condition ()
  "Return the condition a checkpoint cancelled while it waited ends with."
  (make-condition 'checkpoint-error
                  :message  "cancelled while it waited for the work under way"
                  :stage    ':validation
                  :pathname nil))

(-> world-server--call-with-quiescer
    (world-server &key (:application application) (:function function) (:reconnect-id string)
                       (:notice-function (option function)) (:cancel-function (option function)))
    t)
(defun world-server--call-with-quiescer
       (server
        &key application function reconnect-id notice-function cancel-function)
  "Call FUNCTION with the checkpoint quiescer bound, then serve every paused channel again.

The quiescer pauses the channels, telling their clients to reconnect under
RECONNECT-ID, and stops the process services around its thunk. The process
saves its heap with APPLICATION as the active application, so a rollback
into the checkpoint resumes that channel. NOTICE-FUNCTION, given an
application, returns what its channel is told once served again. A
checkpoint cancelled while it waits for the work under way calls
CANCEL-FUNCTION instead of FUNCTION."
  (unwind-protect
      (if (not (world-server--drain server))
          (when cancel-function (funcall cancel-function))
          (progn
           (setf *active-application* application)
           (let ((*checkpoint-thread-quiescer*
                  (lambda (thunk)
                       ;; Drain has sealed admission and settled admitted opens.
                       (world-server--check-checkpoint-credentials server)
                      (world-server--call-with-services-stopped
                       server :reconnect-id reconnect-id
                              :pause        (lambda ()
                                              (world-server--pause-channels server application)
                                              (mcp-manager-pool-drain (world-server-mcp-pool server)))
                              :thunk        thunk))))
             (funcall function))))
    (setf *active-application* nil)
    (unless (world-server-stopping-p server)
      (world-server--resume-channels server application :notice-function notice-function)
      (unless (world-server-runtime server)
        (handler-case (world-server--runtime-start server)
          (serious-condition (condition)
            (world-server-stop server :reason "The world listener could not resume.")
            (error condition)))))))

(-> world-server--drain (world-server) boolean)
(defun world-server--drain (server)
  "Hold new turns, then admit a checkpoint after construction and open responses finish; cancellation returns NIL."
  (with-lock-held ((world-server-lock server))
    (setf (world-server-holding-p server) t
          (world-server-checkpoint-cancel-p server) nil))
  (loop
    (when (or (world-server-checkpoint-cancel-p server) (world-server-stopping-p server))
      (return nil))
    (let ((hosts (world-server--hosts server)))
      (unless (some #'world-server--host-busy-p hosts)
        (when (with-lock-held ((world-server-open-lock server))
                (with-lock-held ((world-server-lock server))
                  (when (and (equal hosts (world-server-hosts server))
                             (zerop (world-server-open-count server))
                             (notany #'world-server--startup-active-p (world-server-startups server))
                             (not (world-server-checkpoint-cancel-p server))
                             (not (world-server-stopping-p server)))
                    (setf (world-server-checkpointing-p server) t))))
          (return t))))
    (sleep *world-server-checkpoint-poll-seconds*)))

(-> world-server-cancel-checkpoint (world-server) boolean)
(defun world-server-cancel-checkpoint (server)
  "Cancel SERVER's checkpoint while it waits for the work under way, and return whether one was waiting.

Once the checkpoint pauses the channels to save, it can no longer be cancelled."
  (with-lock-held ((world-server-lock server))
    (and (world-server-holding-p server)
         (not (world-server-checkpointing-p server))
         (setf (world-server-checkpoint-cancel-p server) t))))

(-> world-server--host-busy-p (world-host) boolean)
(defun world-server--host-busy-p (host)
  "Return true while HOST is starting, runs a turn, or has a live job."
  (let* ((application (world-host-application host))
         (controller  (application-input-controller application))
         (orchestrator
          (application-task-presentation-orchestrator application)))
    (cond ((or (world-host-failure host) (world-host-exit-reason host))
           nil)
          ((not (world-host-ready-p host))
           t)
          ((null controller)
           t)
          ((application-input-controller-turn-active-p controller)
           t)
          ((and orchestrator
                (plusp (task-orchestrator-session-live-count orchestrator)))
           t)
          (t
           nil))))

(-> application-world-held-p (application) boolean)
(defun application-world-held-p (application)
  "Return true while APPLICATION's world server holds new turns for a checkpoint.

The input controller asks under its own lock, so the flag is read without the
server's lock; a turn that slips past a stale read is one the checkpoint then
waits for."
  (let ((server (application-world-server application)))
    (and (typep server 'world-server)
         (world-server-holding-p server)
         t)))

(-> world-server--pause-channels (world-server application) null)
(defun world-server--pause-channels (server application)
  "End channel owner threads and quiesce channel tools for a checkpoint."
  (let* ((hosts   (world-server--hosts server))
         (pausing (remove-if-not (lambda (host)
                                   (and (application-input-controller (world-host-application host))
                                        (null (world-host-exit-reason host))))
                                 hosts)))
    (dolist (host pausing)
      (application-input-controller--request-exit (application-input-controller (world-host-application host))
                                                  ':checkpoint))
    (dolist (host pausing)
      (when-let ((thread (world-host-thread host)))
        (join-thread thread)))
    (dolist (host pausing)
      (when (and (world-host-paused-p host) (not (eq (world-host-application host) application)))
        (world-server--quiesce-host-tools host))))
  nil)

(-> world-server--quiesce-host-tools (world-host) null)
(defun world-server--quiesce-host-tools (host)
  "Close HOST's tool runtimes for a checkpoint and keep them on HOST to restart."
  (multiple-value-bind (quiesced failure)
      (tool-registry-quiesce-runtime-state
       (application-tool-registry (world-host-application host)))
    (setf (world-host-quiesced-tools host) quiesced)
    (when failure
      (error 'checkpoint-error
             :message  (format nil "Channel ~A could not stop its tools: ~A"
                               (conversation-identifier-display (world-host-channel host))
                               (bounded-string (princ-to-string failure) :limit 400))
             :stage    ':fork
             :pathname nil)))
  nil)

(-> world-server--call-with-services-stopped
    (world-server &key (:reconnect-id string) (:pause function) (:thunk function)) t)
(defun world-server--call-with-services-stopped (server &key reconnect-id pause thunk)
  "Announce the transition, pause the channels, and quiesce the remaining process services."
  (setf (world-server-transition-id server) reconnect-id)
  (world-server--runtime-stop server :reconnect-id reconnect-id :function pause)
  (management-repl-call-quiesced server (lambda () (slynk-call-quiesced thunk))))

(-> world-server--resume-channels
    (world-server application &key (:notice-function (option function)))
    null)
(defun world-server--resume-channels (server application &key notice-function)
  "Resume the paused channels of SERVER and clear the checkpoint admission flags.

Record resume failures on the affected hosts and continue with the other channels."
  (unwind-protect
       (dolist (host (world-server--hosts server))
         (handler-case
             (world-server--resume-host server host :application    application
                                                   :notice-function notice-function)
           (serious-condition (condition)
             (with-lock-held ((world-server-lock server))
               (let* ((thread   (world-host-thread host))
                      (paused-p (not (and thread (thread-alive-p thread)))))
                 (setf (world-host-ready-p host) nil
                       (world-host-paused-p host) paused-p
                       (world-host-state host) (if paused-p ':paused ':closing))))
             ;; The condition is recorded before diagnostics are written.
             (handler-case (world-server--note-failure server host condition)
               (error () nil)))))
    (with-lock-held ((world-server-lock server))
      (setf (world-server-checkpointing-p server) nil
            (world-server-holding-p server) nil)
      (sb-thread:condition-broadcast (world-server-condition-variable server)))
    (dolist (host (world-server--hosts server))
      (when-let ((controller
                  (application-input-controller (world-host-application host))))
        (with-lock-held ((application-input-controller-lock controller))
          (sb-thread:condition-broadcast
           (application-input-controller-condition-variable controller))))))
  nil)

(-> world-server--resume-host
    (world-server world-host &key (:application application) (:notice-function (option function)))
    null)
(defun world-server--resume-host (server host &key application notice-function)
  "Restart quiesced tools and resume HOST if paused.

Report tool restart failures to the channel. Present the notice directly to
APPLICATION if the channel did not pause."
  (let ((served (world-host-application host))
        (tools  (shiftf (world-host-quiesced-tools host) nil)))
    (when tools
      (handler-case
          (tool-registry-resume-runtime-state (application-tool-registry served) :tools tools)
        (serious-condition (condition)
          (application-present
           served
           (terminal-failure-line
            (format nil "some tools did not restart after the checkpoint: ~A"
                    (bounded-string (princ-to-string condition) :limit 400)))))))
    (cond
      ((world-host-paused-p host)
       (with-lock-held ((world-server-lock server))
         (setf (world-host-paused-p host) nil
               (world-host-ready-p host) nil
               (world-host-exit-reason host) nil
               (world-host-state host) ':starting))
       (world-server--serve-host server host :resume-p t
                                            :notice    (and notice-function
                                                            (funcall notice-function served))))
      ((and notice-function (eq served application))
       (application-present served (funcall notice-function served)))))
  nil)
