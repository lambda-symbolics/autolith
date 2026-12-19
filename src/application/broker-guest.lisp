(in-package #:autolith)

;;;; -- Guest Lifetime --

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
  (broker-guest--send (uiop:process-info-input process) request)
  (let ((reply (broker-guest--receive (uiop:process-info-output process))))
    (unless (and (proper-list-p reply) (= (length reply) 2) (eq (first reply) ':ok))
      (error 'broker-protocol-error :operation (first request)))
    (second reply)))

(-> broker-guest-call (in-process-authority-broker string function) t)
(defun broker-guest-call (broker channel function)
  "Run FUNCTION with a synchronous guest request function for CHANNEL.
The guest accepts (:turn text), (:shell command), (:request grant), (:mode)
and (:eval forms). Only the supervising host writes the request pipe."
  (authority-broker-permission-mode broker channel)
  (let* ((configuration (application-configuration (authority-broker-application broker)))
         (command       (broker-guest--command configuration))
         (blacklist     *tool-path-blacklist*)
         (scratch       (platform-make-temporary-directory *platform* (uiop:temporary-directory) "autolith-guest-"))
         (server        nil)
         (client        nil)
         (plan          nil)
         (process       nil)
         (thread        nil))
    (unwind-protect
         (progn
           (multiple-value-setq (server client) (platform-socketpair *platform*))
           (setf plan    (platform-guest-plan :configuration configuration :command command
                                              :scratch scratch :fd client)
                 process (platform-launch-guest *platform* plan client))
           (platform-close-fd *platform* client)
           (setf client nil
                 thread (make-thread
                         (lambda ()
                           (let ((*tool-path-blacklist* blacklist)
                                 (*configuration* configuration))
                             (handler-case (authority-broker-serve broker channel server)
                               (error (condition)
                                 condition))))
                         :name "Guest authority server"))
           (flet ((request (message)
                    (broker-guest--request process message)))
             (unless (eq (request (list :start channel)) ':ready)
               (error 'broker-protocol-error :operation ':start))
             (funcall function #'request)))
      (unwind-protect
           (unwind-protect
                (when process
                  (unwind-protect (broker-process--reap process)
                    (supervised-process--close-streams process)))
             (when client
               (platform-close-fd *platform* client))
             (cond
               (thread
                (when-let ((failure (bt:join-thread thread)))
                  (error failure)))
               (server
                (platform-close-fd *platform* server))))
        (broker-process--release plan scratch)))))


;;;; -- Guest Request Loop --

(defvar *broker-guest-context* nil
  "The current guest tool context during a host request.")

(-> broker-guest--dispatch (tool-context list) t)
(defun broker-guest--dispatch (context request)
  "Run a host REQUEST against the guest agent in CONTEXT."
  (let* ((*broker-guest-context* context)
         (observer               (tool-context-observer context))
         (broker                 (agent-observer-authority-broker observer))
         (channel                (conversation-identifier (tool-context-conversation context)))
         (argument               (second request)))
    (ecase (first request)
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
             (broker-guest--send output '(:ok :ready))
             (loop for request = (broker-guest--receive input)
                   do (broker-guest--send output
                                          (handler-case (list :ok (broker-guest--dispatch context request))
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
