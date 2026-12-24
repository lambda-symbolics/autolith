(in-package #:autolith)

;;;; -- Guest Lifetime --

(defstruct (broker-guest (:constructor broker-guest-create))
  "The process, authority server and sandbox resources for one channel scope."
  scope scratch plan process thread registry
  (request-lock (bt:make-lock "Guest request and reply"))
  (usable-p t))

(-> broker-guest--command (configuration) list)
(defun broker-guest--command (configuration)
  "Return a direct SBCL launch from a matching clean build, without a loader environment."
  (let ((core (active-image-current-core configuration)))
    (unless core
      (error 'configuration-error :message "Build a matching active core before starting a broker guest."))
    (list (uiop:native-namestring sb-ext:*runtime-pathname*) "--noinform" "--core"
          (uiop:native-namestring core) "--end-runtime-options"
          (uiop:native-namestring (config :source-root configuration)) "--guest")))

(-> broker-guest--send (stream t) null)
(defun broker-guest--send (stream object)
  "Write a bounded control object to the guest request or reply pipe."
  (let ((bytes (platform--frame-encode object)))
    (loop for shift downfrom 24 to 0 by 8 do (write-byte (ldb (byte 8 shift) (length bytes)) stream))
    (write-sequence bytes stream)
    (finish-output stream)))

(-> broker-guest--receive (stream) t)
(defun broker-guest--receive (stream)
  "Read one bounded message from STREAM without evaluating reader forms."
  (let ((size 0))
    (loop repeat 4 do (setf size (+ (ash size 8) (read-byte stream))))
    (unless (<= 1 size *platform-frame-byte-limit*)
      (error 'broker-protocol-error :operation ':guest))
    (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
      (unless (= size (read-sequence bytes stream))
        (error 'broker-protocol-error :operation ':guest))
      (platform--frame-decode bytes))))

(-> broker-guest--request (t list) t)
(defun broker-guest--request (process request)
  "Exchange one REQUEST with PROCESS and return the guest result."
  (flet ((send (frame)
           (broker-guest--send (uiop:process-info-input process) frame))

         (receive ()
           (broker-guest--receive (uiop:process-info-output process))))
    (send request)
    (loop for reply = (receive)
          do (unless (and (proper-list-p reply) (= (length reply) 2))
               (error 'broker-protocol-error :operation (first request)))
             (cond
               ((eq (first reply) ':ok)
                (return (second reply)))
               ((and (eq (first reply) ':event) *broker-guest-event-function*)
                (funcall *broker-guest-event-function* (second reply) #'send #'receive))
               (t
                (error 'broker-protocol-error :operation (first request)))))))

(-> broker-guest--scope (in-process-authority-broker string) list)
(defun broker-guest--scope (broker channel)
  "Return the channel and filesystem settings that determine guest isolation."
  (let ((*configuration* (application-configuration (authority-broker-application broker))))
    (list broker (copy-seq channel) *configuration*
          (canonical-pathname (config :working-directory))
          (lode-declaration-list)
          (platform-command-sandbox-deny-roots *platform*))))

(-> broker-guest--stop (broker-guest) null)
(defun broker-guest--stop (guest)
  "Reap GUEST before joining its server and releasing the sandbox and scratch directory."
  (when-let ((registry (broker-guest-registry guest)))
    (broker-lode-unpublish registry))
  (let ((process (broker-guest-process guest))
        (thread  (broker-guest-thread guest)))
    (unwind-protect
         (unwind-protect
              (when process
                (unwind-protect (broker-process--reap process)
                  (supervised-process--close-streams process)))
           (when thread
             (when-let ((failure (bt:join-thread thread)))
               (error failure))))
      (broker-process--release (broker-guest-plan guest) (broker-guest-scratch guest))))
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
                      (handler-case (authority-broker-serve broker channel server)
                        (error (condition)
                          condition))))
                  :name "Guest authority server"))
           (unless (eq (broker-guest--request (broker-guest-process guest) (list :start channel)) ':ready)
             (error 'broker-protocol-error :operation ':start))
           (setf (broker-guest-registry guest) (application-tool-registry application))
           (broker-lode-load application entries
                             (lambda (request)
                               (broker-guest--request (broker-guest-process guest) request)))
           (setf ready t)
           guest)
      (unless ready
        (unwind-protect
             (unwind-protect
                  (when client
                    (platform-close-fd *platform* client))
               (when (and server (not (broker-guest-thread guest)))
                 (platform-close-fd *platform* server)))
          (broker-guest--stop guest))))))

(-> broker-guest--call (broker-guest function) t)
(defun broker-guest--call (guest function)
  "Call FUNCTION with a serialized request function. Invalidate GUEST on interrupted exchanges."
  (flet ((request (message)
           (with-lock-held ((broker-guest-request-lock guest))
             (unless (broker-guest-usable-p guest)
               (error 'broker-protocol-error :operation ':guest))
             (setf (broker-guest-usable-p guest) nil)
             (multiple-value-prog1 (broker-guest--request (broker-guest-process guest) message)
               (setf (broker-guest-usable-p guest) t)))))
    (funcall function #'request)))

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
                 (not (and (equal (broker-guest-scope guest) scope)
                           (uiop:process-alive-p (broker-guest-process guest))
                           (bt:thread-alive-p (broker-guest-thread guest)))))
        (setf (application-guest application) nil)
        (broker-guest--stop guest))
      (or (application-guest application)
          (setf (application-guest application) (broker-guest--start broker channel scope))))))

(-> application-guest-call (application function) t)
(defun application-guest-call (application function)
  "Call FUNCTION with the channel request function. Never replay a failed request."
  (let ((guest (application-guest--ensure application))
        (done  nil))
    (unwind-protect
         (multiple-value-prog1 (broker-guest--call guest function)
           (setf done t))
      (unless done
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
         (send-event             (lambda (frame) (broker-guest--send output (list :event frame))))
         (receive-frame          (lambda () (broker-guest--receive input))))
    (ecase (first request)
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
       (let ((reply (rest (sbcl-worker-handle-request
                           (list :request :id 1 :operation ':eval :arguments (list :forms argument))))))
         (unless (eq (getf reply :status) ':ok)
           (error 'broker-protocol-error :operation ':eval))
         (getf reply :values))))))

(-> broker-guest--run (remote-authority-broker stream stream) null)
(defun broker-guest--run (broker input output)
  "Build guest-only state and process requests until the host closes INPUT."
  (destructuring-bind (operation channel) (broker-guest--receive input)
    (unless (eq operation ':start)
      (error 'broker-protocol-error :operation ':start))
    (authority-broker-permission-mode broker channel)
    (let* ((*configuration* (configuration-ensure-directories
                             (make-configuration :working-directory (uiop:getcwd) :telemetry-enabled-p nil
                                                 :provider-validation-p nil)))
           (*lode-guest-p*  t)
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
                   do (broker-guest--send output
                                          (handler-case
                                              (list :ok (broker-guest--dispatch context request
                                                                                :input input :output output))
                                            (error ()
                                              '(:failed))))))
        (tool-registry-close-runtime-state registry)))))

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
