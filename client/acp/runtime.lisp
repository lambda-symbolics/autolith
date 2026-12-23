(in-package #:autolith)

;;;; -- ACP Agent Methods --

(defmethod agentcomms:agent-implementation ((service acp-service))
  "Identify the loaded Autolith source version."
  (declare (ignore service))
  (agentcomms:acp-implementation "autolith" *autolith-version*))

(defmethod agentcomms:agent-capabilities ((service acp-service))
  "Advertise durable loading, text context, HTTP MCP, and session cleanup."
  (declare (ignore service))
  (agentcomms:acp-agent-capabilities :load-session t :embedded-context t :mcp-http t :close t))

(-> acp-service--modes (acp-session) hash-table)
(defun acp-service--modes (session)
  "Advertise currently available permission modes for SESSION."
  (agentcomms:json-object
   "modes"
   (agentcomms:acp-session-mode-state
    (string-downcase (symbol-name (acp-session-mode session)))
    (loop for mode in (acp-session-modes session)
         for identifier = (string-downcase (symbol-name mode))
         collect (agentcomms:acp-session-mode
                  identifier (string-capitalize (substitute #\Space #\- identifier)))))))

(-> acp-service--open-session
    (acp-service &key (:cwd string) (:identifier (option string)) (:mcp-servers t)) acp-session)
(defun acp-service--open-session (service &key cwd identifier mcp-servers)
  "Open a channel for CWD and return the attached ACP session."
  (with-lock-held ((acp-service-lock service))
    (when (acp-service-closed-p service)
      (error 'agentcomms:acp-connection-closed))
    (when (>= (hash-table-count (acp-service-sessions service)) *acp-session-maximum-count*)
      (error 'agentcomms:acp-state-error :message "The live session limit is reached."))
    (when (and identifier (gethash identifier (acp-service-sessions service)))
      (agentcomms:acp-invalid-params "Session ~A is already open." identifier)))
  (agentcomms:acp-validate-absolute-path cwd "cwd")
  (let* ((connection  (acp-service-connection service))
         (opened      (handler-case
                          (world-mux-call connection ':open
                                          :fields (list :directory cwd :channel identifier :new-p (null identifier)
                                                        :permission-mode (acp-service-permission-mode service)
                                                         :mcp-servers    (map 'list #'acp-json->native mcp-servers)))
                        (world-mux-request-error (condition)
                          (error 'agentcomms:acp-state-error :message (autolith-error-message condition)))
                        (world-mux-interrupted (condition)
                          (acp-mux-interrupted condition))))
         (channel     (getf opened :channel-id))
         (session     (make-instance 'acp-session :service service :identifier channel :connection connection
                                     :topics    '(:transcript :state :work-started :work-finished
                                                  :interaction-opened :interaction-updated :interaction-settled)
                                      :fields   (list :incarnation (getf opened :incarnation) :approves-p t)
                                      :loaded-p (not (null identifier))
                                      :mode     (acp-service-permission-mode service)))
         (completed-p nil))
    (setf (acp-session-update-buffer session) (agentcomms:make-agent-update-buffer service channel))
    (unwind-protect
         (progn
           (when (and identifier (not (equal identifier channel)))
             (agentcomms:acp-invalid-params "Use the canonical conversation identifier."))
           (handler-case
               (if identifier
                   (acp-session--attach-load session)
                   (channel-subscription-attach session))
             (world-mux-interrupted (condition)
               (acp-mux-interrupted condition))
             (world-mux-request-error (condition)
               (error 'agentcomms:acp-state-error :message (autolith-error-message condition)))
             (channel-subscription-unavailable (condition)
               (error 'agentcomms:acp-state-error :message (autolith-error-message condition))))
           (acp-session-flush session)
           (with-lock-held ((acp-service-lock service))
             (when (or (acp-service-closed-p service) (channel-subscription-closed-p session))
               (error 'agentcomms:acp-connection-closed))
             (setf (gethash channel (acp-service-sessions service)) session
                   completed-p t))
           session)
      (unless completed-p (channel-subscription-close session)))))

(-> acp-session--attach-load (acp-session) list)
(defun acp-session--attach-load (session)
  "Capture a cut and finish durable replay before attaching the live route."
  (multiple-value-bind (route cut)
      (world-mux-subscribe (channel-subscription-connection session)
                           :channel-id (channel-subscription-identifier session)
                           :topics     nil
                           :fields     (list :incarnation (getf (channel-subscription-fields session) :incarnation)))
    (world-mux-unsubscribe route)
    (acp-session--replay-through session (getf cut :record-sequence))
    (setf (acp-session-load-cut session) cut)
    (channel-subscription-attach session :epoch (getf cut :epoch) :cursor (getf cut :cursor))))

(defmethod agentcomms:agent-new-session
    ((service acp-service) &key cwd mcp-servers additional-directories params)
  "Open a new channel for CWD, with the editor's MCP servers among its tools."
  (declare (ignore params))
  (when additional-directories
    (agentcomms:acp-invalid-params "Additional directories are not supported."))
  (let ((session (acp-service--open-session service :cwd cwd :mcp-servers mcp-servers)))
    (values (channel-subscription-identifier session) (acp-service--modes session))))

(defmethod agentcomms:agent-load-session
    ((service acp-service) &key session-id cwd mcp-servers additional-directories params)
  "Open the channel SESSION-ID and replay its history before answering."
  (declare (ignore params))
  (when additional-directories
    (agentcomms:acp-invalid-params "Additional directories are not supported."))
  (acp-service--modes
   (acp-service--open-session service :cwd cwd :identifier session-id :mcp-servers mcp-servers)))

(-> acp-prompt->text (list) string)
(defun acp-prompt->text (blocks)
  "Preserve ordered text and embedded text context, rejecting unsupported content."
  (with-output-to-string (stream)
    (loop for block in blocks for first-p = t then nil
          for type = (agentcomms:acp-content-type block)
          do (unless first-p (terpri stream))
          (case type
            (:text
             (write-string (agentcomms:acp-content-text block) stream))
            (:resource-link
             (format stream "Resource ~A: ~A" (agentcomms:json-get block "name")
                     (agentcomms:json-get block "uri")))
            (:resource
             (let* ((resource (agentcomms:json-get block "resource"))
                    (text     (agentcomms:json-get resource "text")))
               (unless (stringp text)
                 (agentcomms:acp-invalid-params "Binary embedded context is not supported."))
               (format stream "Resource ~A:~%~A" (agentcomms:json-get resource "uri") text)))
            (otherwise
             (agentcomms:acp-invalid-params "Unsupported prompt content: ~A." type))))))

(-> acp-session-prompt (acp-session string) keyword)
(defun acp-session-prompt (session text)
  "Submit TEXT and await this client's fully delivered terminal outcome."
  (when (zerop (length (string-trim *line-whitespace* text)))
    (return-from acp-session-prompt ':end-turn))
  (handler-case
      (let ((fields (channel-subscription-await-submission session text :cancel-on-disconnect-p t)))
        (acp-session-flush session)
        (case (getf fields :outcome)
          (:cancelled
           ':cancelled)
          (:failed
           (error 'agentcomms:acp-method-error
                  :code    -32603
                  :message "The turn failed. See the channel transcript for details."))
          (t
           ':end-turn)))
    (world-mux-interrupted (condition)
      (acp-mux-interrupted condition))
    (channel-subscription-unavailable (condition)
      (error 'agentcomms:acp-state-error :message (autolith-error-message condition)))
    (world-mux-request-error (condition)
      (error 'agentcomms:acp-state-error :message (autolith-error-message condition)))))

(defmethod channel-subscription-check-prompt-admission ((session acp-session))
  "Reject a cancelled prompt before enqueuing the native operation."
  (agentcomms:agent-check-cancelled (acp-session-service session) (channel-subscription-identifier session)))

(defmethod agentcomms:agent-prompt ((service acp-service) session-id prompt &key params)
  "Run one editor prompt in the session's channel."
  (declare (ignore params))
  (acp-session-prompt (acp-service--session service session-id) (acp-prompt->text prompt)))

(defmethod agentcomms:agent-cancel ((service acp-service) session-id)
  "Enqueue exact cancellation without waiting in the ACP notification reader."
  (let ((session (with-lock-held ((acp-service-lock service))
                   (unless (acp-service-closed-p service)
                     (gethash session-id (acp-service-sessions service))))))
    (when session (acp-session-begin-cancel session)))
  nil)

(defmethod agentcomms:agent-set-mode ((service acp-service) session-id mode-id &key params)
  "Request a permission mode through channel admission; follow actual state events."
  (declare (ignore params))
  (let* ((session (acp-service--session service session-id))
         (mode    (find mode-id (acp-session-modes session) :test #'string-equal :key #'symbol-name)))
    (unless mode
      (agentcomms:acp-invalid-params "Unknown mode ~A." mode-id))
    (handler-case
        (let ((result (acp-session-await-invocation
                       session (list :operation "permissions" :arguments
                                     (list (case mode
                                             (:sandboxed
                                              ':sandbox)
                                             (:full-access
                                              ':full)
                                             (otherwise
                                              mode)))))))
          (unless (and (eq (getf result :outcome) ':done)
                       (eq mode (getf (channel-subscription-call session ':state) :permission-mode)))
            (error 'agentcomms:acp-state-error :message "The requested permission mode was not applied.")))
      (world-mux-request-error (condition)
        (error 'agentcomms:acp-state-error :message (autolith-error-message condition)))))
  nil)

(defmethod agentcomms:agent-close-session ((service acp-service) session-id params)
  "Leave the session's channel."
  (declare (ignore params))
  (acp-session-close (acp-service--session service session-id)))

(defmethod agentcomms:peer-connection-closed :before ((service acp-service) connection reason)
  "Stop ACP admission and interrupt native I/O before the library joins handlers."
  (declare (ignore connection reason))
  (with-lock-held ((acp-service-lock service))
    (setf (acp-service-closed-p service) t))
  (world-mux-begin-close (acp-service-connection service)))

(defmethod channel-subscription-forget ((session acp-session) &key wire-p reason)
  "Remove SESSION from both registries unless REASON marks a pending Delete."
  (declare (ignore wire-p))
  (acp-session--withdraw-approvals session)
  (when (and (consp reason) (eq (getf reason :reason) ':deletion-pending)
             (with-lock-held ((channel-subscription-lock session))
               (when-let ((ticket (acp-session-deletion-ticket session)))
                 (equal (getf (getf reason :data) :operation-id) (world-mux-ticket-operation-id ticket)))))
    (return-from channel-subscription-forget nil))
  (let ((service    (acp-session-service session))
        (identifier (channel-subscription-identifier session)))
    (with-lock-held ((acp-service-lock service))
      (when (eq session (gethash identifier (acp-service-sessions service)))
        (remhash identifier (acp-service-sessions service))
        (agentcomms:acp-agent-forget-session service identifier))))
  nil)

(defmethod agentcomms:agent-extension-request ((service acp-service) method params)
  "Run the editor's extension METHOD: in the ACP process, or in the session's channel.

A request for a missing, malformed or foreign session, or one that fails on
its way, answers with a typed :CONDITION outcome; a closed service refuses."
  (let ((entry (assoc method *acp-extension-methods* :test #'string=)))
    (cond
      ((string= method "_autolith/capabilities")
       (acp-extension-result ':ok :value (acp-extension-capabilities)))
      ((null entry)
       (call-next-method))
      ((acp-service-closed-p service)
       (error 'agentcomms:acp-connection-closed))
      (t
       (handler-case
           (let ((session (acp-service--session
                           service (agentcomms:acp-field params "sessionId" :type ':string :required-p t))))
              (if (eq (third entry) ':client)
                  (acp-extension-result ':ok :value (funcall (second entry) session params))
                  (acp-extension-call session (second entry) params)))
          (acp-extension-unavailable (condition)
            (acp-extension-result ':unsupported :report (acp-extension-unavailable-reason condition)))
          (world-mux-request-error (condition)
            (acp-extension-rpc-error condition))
          (acp-request-interrupted (condition)
            (error condition))
          (agentcomms:acp-error (condition)
            (acp-extension-result ':condition :report (princ-to-string condition))))))))

(defmethod agentcomms:peer-handle-request :around ((service acp-service) connection method &key params)
  "Keep diagnostics off stdout and reconcile transport failure during session setup."
  (let* ((*standard-output* *error-output*) (*trace-output* *error-output*)
         (*standard-input* (make-string-input-stream ""))
         (*terminal-io*    (make-two-way-stream *standard-input* *error-output*))
         (*query-io* *terminal-io*) (*debug-io* *terminal-io*)
         (opening-p        (member method '("session/new" "session/load") :test #'string=)))
    (flet ((handle-request ()
             (handler-case
                 (let ((response (call-next-method)))
                   (when opening-p
                     (let ((identifier (agentcomms:json-get
                                        (if (string= method "session/new") response params) "sessionId")))
                       (with-lock-held ((acp-service-lock service))
                         (let ((session (gethash identifier (acp-service-sessions service))))
                           (unless (and session (not (channel-subscription-closed-p session))
                                        (not (acp-service-closed-p service)))
                             ;; Setup may have lost its socket before the library registered it.
                              (agentcomms:acp-agent-forget-session service identifier)
                             (error 'agentcomms:acp-connection-closed))))))
                   response)
               (authentication-error ()
                 (error 'agentcomms:acp-method-error :code -32000
                        :message                           "Provider authentication required. Configure credentials before starting ACP.")))))
      (if opening-p
          (with-lock-held ((acp-service-open-lock service)) (handle-request))
          (handle-request)))))

(-> acp-service-close (acp-service) null)
(defun acp-service-close (service)
  "Stop admission, close native I/O and join delivery outside the ACP reader."
  (with-lock-held ((acp-service-lock service))
    (setf (acp-service-closed-p service) t))
  (world-mux-close (acp-service-connection service)))

(-> acp-service-serve (acp-service agentcomms:acp-channel) null)
(defun acp-service-serve (service channel)
  "Own SERVICE and its channel through disconnect and session cleanup."
  (unwind-protect
       (agentcomms:acp-agent-serve service channel :name "Autolith ACP"
                                   :log-function         #'agentcomms:acp-standard-error-log)
    (unwind-protect (acp-service-close service)
      (agentcomms:channel-close channel)))
  nil)

(-> acp-run (list &key (:permission-mode keyword) (:remote-endpoint (or null acp-endpoint))) null)
(defun acp-run (endpoint &key (permission-mode ':ask) remote-endpoint)
  "Serve editors over standard I/O or REMOTE-ENDPOINT. Connect to the world at ENDPOINT."
  (let* ((channel           (unless remote-endpoint (agentcomms:acp-standard-io-channel)))
         (*standard-output* *error-output*)
         (*trace-output*    *error-output*)
         (*standard-input*  (make-string-input-stream ""))
         (*terminal-io*     (make-two-way-stream *standard-input* *error-output*))
         (*query-io*        *terminal-io*)
         (*debug-io*        *terminal-io*))
    (unwind-protect
         (flet ((serve (client-channel)
                  (acp-service-serve (make-instance 'acp-service
                                                    :connection     (world-mux-connect endpoint :capabilities
                                                                                       '(:approvals :transcript-sources))
                                                   :permission-mode permission-mode)
                                     client-channel)))
           (if remote-endpoint
               (acp-serve-remote remote-endpoint #'serve)
               (serve channel)))
      (when channel (agentcomms:channel-close channel))))
  nil)
