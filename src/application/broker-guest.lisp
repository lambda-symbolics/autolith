(in-package #:autolith)

;;;; -- Guest Lifetime --

(defstruct (broker-guest (:constructor broker-guest-create))
  "The process, authority server and sandbox resources for one channel scope."
  scope scratch plan process thread registry
  (request-lock (bt:make-lock "Guest request and reply"))
  (permission-lock (bt:make-lock "Guest permission scope"))
  permission-turn
  (state ':starting :type (member :starting :ready :stopping :stopped :failed)))

(-> broker-guest--command (configuration) list)
(defun broker-guest--command (configuration)
  "Return a direct SBCL launch from a matching clean build, without a loader environment."
  (let ((core (active-image-current-core configuration)))
    (unless core
      (error 'configuration-error :message "Build a matching active core before starting a broker guest."))
    (list (uiop:native-namestring sb-ext:*runtime-pathname*) "--noinform" "--core"
          (uiop:native-namestring core) "--end-runtime-options"
          (uiop:native-namestring (config :source-root configuration)) "--guest")))

(-> broker-guest--scope (in-process-authority-broker string) list)
(defun broker-guest--scope (broker channel)
  "Return the channel and filesystem settings that determine guest isolation."
  (let ((*configuration* (application-configuration (authority-broker-application broker))))
    (list broker (copy-seq channel) *configuration*
          (canonical-pathname (config :working-directory))
          (lode-declaration-list)
          (platform-command-sandbox-deny-roots *platform*))))

(defparameter *broker-guest-startup-seconds* 30
  "The maximum wait in seconds for the initial Guest reply.")

(defparameter *broker-guest-shutdown-seconds* 5
  "The grace period in seconds for the last request, shutdown reply and process exit.")

(-> broker-guest--handshake (broker-guest string) null)
(defun broker-guest--handshake (guest channel)
  "Wait for GUEST to acknowledge CHANNEL within the startup deadline."
  (handler-case
      (sb-sys:with-deadline (:seconds *broker-guest-startup-seconds*)
        (unless (eq (broker-guest--request (broker-guest-process guest) (list :start channel)) ':ready)
          (error 'broker-protocol-error :operation ':start)))
    (sb-sys:deadline-timeout ()
      (error 'broker-protocol-error :operation ':startup-timeout)))
  nil)

(-> broker-guest--shutdown (broker-guest) null)
(defun broker-guest--shutdown (guest)
  "Wait for normal exit if GUEST has a synchronized request stream."
  (let ((process (broker-guest-process guest))
        (*broker-guest-event-function* nil))
    (handler-case
        (sb-sys:with-deadline (:seconds *broker-guest-shutdown-seconds*)
          (with-lock-held ((broker-guest-request-lock guest))
            (when (eq (shiftf (broker-guest-state guest) ':stopping) ':ready)
              (when (and (uiop:process-alive-p process)
                         (eq (broker-guest--request process '(:shutdown)) ':stopping))
                (loop while (uiop:process-alive-p process) do (sleep 0.01))))))
      ;; The owner reaps the process group even after an orderly exit.
      ((or sb-sys:deadline-timeout error) ()
        (setf (broker-guest-state guest) ':failed))))
  nil)

(-> broker-guest--stop (broker-guest) null)
(defun broker-guest--stop (guest)
  "Retire GUEST under exclusive ownership and release its resources."
  (let ((process (broker-guest-process guest))
        (thread  (broker-guest-thread guest)))
    (unwind-protect
         (unwind-protect
              (unwind-protect (broker-guest--shutdown guest)
                (when process
                  (unwind-protect
                       (sb-sys:with-deadline (:seconds *broker-guest-shutdown-seconds*)
                         (broker-process--reap process))
                    (supervised-process--close-streams process))))
           (when thread
             (sb-sys:with-deadline (:seconds *broker-guest-shutdown-seconds*)
               (when-let ((failure (bt:join-thread thread)))
                 (error failure)))))
      (unwind-protect
           (when-let ((registry (broker-guest-registry guest)))
             (broker-lode-unpublish registry))
        (broker-process--release (broker-guest-plan guest) (broker-guest-scratch guest)))))
  (setf (broker-guest-state guest) ':stopped)
  nil)

(-> broker-guest--start (in-process-authority-broker string list) broker-guest)
(defun broker-guest--start (broker channel scope)
  "Start a guest for CHANNEL and release all resources if its handshake fails."
  (authority-broker-permission-mode broker channel)
  (let* ((application   (authority-broker-application broker))
         (configuration (application-configuration application))
         (entries       (broker-lode-checkouts application))
         (checkouts     (if *broker-lode-explicit-entry*
                            (cons *broker-lode-explicit-entry* entries)
                            entries))
         (command       (broker-guest--command configuration))
         (blacklist     (copy-list *tool-path-blacklist*))
         (guest         (broker-guest-create :scope scope))
         (server        nil)
         (client        nil)
         (ready         nil))
    (unwind-protect
         (progn
           (setf (broker-guest-scratch guest)
                 (platform-make-temporary-directory *platform* (uiop:temporary-directory) "autolith-guest-"))
           (multiple-value-setq (server client) (platform-socketpair *platform*))
           (setf (broker-guest-plan guest)
                 (platform-guest-plan :configuration configuration :command command
                                      :read-roots (mapcar #'broker-lode-root checkouts)
                                      :scratch (broker-guest-scratch guest) :fd client)
                 (broker-guest-process guest)
                 (platform-launch-guest *platform* (broker-guest-plan guest) client))
           (platform-close-fd *platform* (shiftf client nil))
           (setf (broker-guest-thread guest)
                 (make-thread
                  (lambda ()
                    (let ((*tool-path-blacklist* blacklist)
                          (*configuration*       configuration))
                       (handler-case
                           (authority-broker-serve
                            broker channel server
                            :permission-turn-function
                            (lambda ()
                              (with-lock-held ((broker-guest-permission-lock guest))
                                (broker-guest-permission-turn guest))))
                         (error (condition)
                           condition))))
                  :name "Guest authority server"))
           (broker-guest--handshake guest channel)
           (setf (broker-guest-registry guest) (application-tool-registry application))
           (broker-lode-load application entries
                             (lambda (request)
                               (broker-guest--request (broker-guest-process guest) request)))
           (setf (broker-guest-state guest) ':ready
                 ready t)
           guest)
      (unless ready
        (setf (broker-guest-state guest) ':failed)
        (unwind-protect
             (unwind-protect
                  (when client
                    (platform-close-fd *platform* client))
               (when (and server (not (broker-guest-thread guest)))
                 (platform-close-fd *platform* server)))
          (broker-guest--stop guest))))))

(-> broker-guest--exchange (broker-guest list) t)
(defun broker-guest--exchange (guest message)
  "Exchange MESSAGE under the request lock. A negative reply also completes an exchange."
  (unless (eq (broker-guest-state guest) ':ready)
    (error 'broker-protocol-error :operation ':guest))
  (let ((complete nil))
    (unwind-protect
         (progn
           ;; The authority thread must not take the request lock while the Guest waits for approval.
           (with-lock-held ((broker-guest-permission-lock guest))
             (setf (broker-guest-permission-turn guest) *application-permission-turn*))
           (handler-case
               (multiple-value-prog1 (broker-guest--request (broker-guest-process guest) message)
                 (setf complete t))
             (broker-operation-error (condition)
               (setf complete t)
               (error condition))))
      (with-lock-held ((broker-guest-permission-lock guest))
        (setf (broker-guest-permission-turn guest) nil))
      (unless complete
        (sb-ext:compare-and-swap (broker-guest-state guest) ':ready ':failed)))))

(-> broker-guest--call (broker-guest function &key (:exclusive-p boolean)) t)
(defun broker-guest--call (guest function &key exclusive-p)
  "Serialize each exchange or the entire callback if it changes published registrations."
  (flet ((exchange (message)
           (broker-guest--exchange guest message)))
    (if exclusive-p
        (with-lock-held ((broker-guest-request-lock guest))
          (funcall function #'exchange))
        (funcall function (lambda (message)
                            (with-lock-held ((broker-guest-request-lock guest))
                              (exchange message)))))))

(-> broker-guest-call (in-process-authority-broker string function) t)
(defun broker-guest-call (broker channel function)
  "Call FUNCTION with a request function for a temporary CHANNEL guest."
  (let ((guest (broker-guest--start broker channel (broker-guest--scope broker channel))))
    (unwind-protect (broker-guest--call guest function)
      (broker-guest--stop guest))))

(-> application-guest-stop (application) null)
(defun application-guest-stop (application)
  "Detach and stop the current guest of APPLICATION, if present."
  (with-lock-held ((application-guest-lock application))
    (when-let ((guest (shiftf (application-guest application) nil)))
      (broker-guest--stop guest)))
  nil)

(-> application-guest--ensure (application) broker-guest)
(defun application-guest--ensure (application)
  "Reuse a live guest or replace it when the channel or filesystem scope changes."
  (with-lock-held ((application-guest-lock application))
    (let* ((broker  (application-ensure-authority-broker application))
           (channel (conversation-identifier (application-conversation application)))
           (scope   (broker-guest--scope broker channel))
           (guest   (application-guest application)))
      (when (and guest
                 (not (and (eq (broker-guest-state guest) ':ready)
                           (equal (broker-guest-scope guest) scope)
                           (uiop:process-alive-p (broker-guest-process guest))
                           (bt:thread-alive-p (broker-guest-thread guest)))))
        (setf (application-guest application) nil)
        (broker-guest--stop guest))
      (or (application-guest application)
          (setf (application-guest application) (broker-guest--start broker channel scope))))))

(-> application-guest-call (application function &key (:exclusive-p boolean)) t)
(defun application-guest-call (application function &key exclusive-p)
  "Call FUNCTION with a channel request function. Retire only interrupted or invalid transports."
  (let ((guest (application-guest--ensure application)))
    (unwind-protect
         (handler-case (broker-guest--call guest function :exclusive-p exclusive-p)
           (broker-protocol-error (condition)
             (sb-ext:compare-and-swap (broker-guest-state guest) ':ready ':failed)
             (error condition)))
      (when (eq (broker-guest-state guest) ':failed)
        (with-lock-held ((application-guest-lock application))
          (when (eq guest (application-guest application))
            (setf (application-guest application) nil)
            (broker-guest--stop guest)))))))


;;;; -- Guest Request Loop --

(defvar *broker-guest-context* nil
  "The current guest tool context during a host request.")

(-> broker-guest--dispatch (tool-context list &key (:input stream) (:output stream)) t)
(defun broker-guest--dispatch (context request &key input output)
  "Run a host REQUEST against the guest agent in CONTEXT."
  (let* ((*broker-guest-context* context)
         (observer               (tool-context-observer context))
         (broker                 (agent-observer-authority-broker observer))
         (channel                (conversation-identifier (tool-context-conversation context)))
         (argument               (second request))
         (send-event             (lambda (frame)
                                   (handler-case (broker-guest--send output (list :event frame))
                                     (error ()
                                       (error 'broker-protocol-error :operation ':event)))))
         (receive-frame          (lambda ()
                                   (handler-case (broker-guest--receive input)
                                     (error ()
                                       (error 'broker-protocol-error :operation ':event))))))
    (ecase (first request)
      (:shutdown
       ':stopping)
      (:lodes
       (broker-lode-guest-load context argument))
      (:remove-lode
       (broker-lode-guest-remove context argument))
      (:provider-turn
       (broker-guest-provider-request context send-event receive-frame))
      (:tool
       (let ((call (json-decode argument)))
         (broker-tool-result-encode
          (if (broker-guest-tool-p call)
              (broker-guest-tool-call call send-event receive-frame)
              (tool-registry-execute-call (tool-context-registry context) call context)))))
      (:mode
       (authority-broker-permission-mode broker channel))
      (:request
       (authority-broker-request broker channel argument))
      (:shell
       (let ((result (tool-execute (tool-registry-find (tool-context-registry context) "shell" "run")
                                   context (json-object "command" argument))))
         (list (tool-result-success-p result) (tool-result-content result))))
      (:turn
       (provider-result-assistant-text
        (agent-run-user-turn (tool-context-agent context) argument :observer observer
                                                                  :tool-restriction-p t
                                                                  :tool-allowlist '("shell.run" "permission.request"))))
      (:eval
       (let ((reply (rest (sbcl-workers:sbcl-worker-handle-request
                           (list :request :id 1 :operation ':eval :arguments (list :forms argument))))))
         (unless (eq (getf reply :status) ':ok)
           (error 'tool-error :tool-name "lisp.eval" :message "The Guest evaluation failed."))
         (getf reply :values))))))

(-> broker-guest--run (remote-authority-broker stream stream) null)
(defun broker-guest--run (broker input output)
  "Build guest-only state and process requests until the host closes INPUT."
  (destructuring-bind (operation channel) (broker-guest--receive input)
    (unless (eq operation ':start)
      (error 'broker-protocol-error :operation ':start))
    (authority-broker-permission-mode broker channel)
    (let* ((*configuration* (configuration-ensure-directories
                             (configuration-create :working-directory (uiop:getcwd) :telemetry-enabled-p nil)))
           (*lode-guest-p*  t)
           (*broker-lode-runs* nil)
           (provider        (make-instance 'broker-model-provider :broker broker :channel channel
                                                                  :configuration *configuration*))
           (conversation    (conversation-create *configuration* :identifier channel))
           (registry        (make-default-tool-registry :configuration *configuration*))
           (agent           (agent-create :configuration *configuration* :provider provider
                                          :conversation conversation :tool-registry registry))
           (authorize       (constantly ':sandboxed))
           (observer        (make-instance 'callback-agent-observer :authority-broker broker
                                                                     :command-authorization-callback authorize))
           (context         (make-instance 'tool-context :agent agent :configuration *configuration*
                                                         :conversation conversation :observer observer
                                                         :command-authorization-function authorize
                                                         :worker nil :registry registry)))
      (unwind-protect
           (progn
             ;; A saved host cache location is not writable in this image.
             (asdf:initialize-output-translations
              `(:output-translations (t ,(config :cache-root)) :ignore-inherited-configuration))
             (broker-guest--send output '(:ok :ready))
             (loop for request = (broker-guest--receive input)
                   do (broker-guest--write-frame
                       output (broker-operation-reply
                               (lambda ()
                                 (broker-guest--dispatch context request :input input :output output))))
                  until (eq (first request) ':shutdown)))
        (unwind-protect (broker-lode-guest-shutdown registry)
          (tool-registry-close-runtime-state registry))))))

(-> broker-guest-main () null)
(defun broker-guest-main ()
  "Enter the internal guest loop with the inherited broker connection."
  (let ((broker (make-instance 'remote-authority-broker :socket (platform-guest-fd *platform*)))
        (*standard-output* *error-output*))
    (unwind-protect
         (with-open-stream (input (platform-fd-stream *platform* 0 ':input))
           (with-open-stream (output (platform-fd-stream *platform* 1 ':output))
             (handler-case (broker-guest--run broker input output)
               (end-of-file ()
                 nil))))
      (remote-authority-broker-close broker)))
  nil)
