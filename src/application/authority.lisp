(in-package #:autolith)

;;;; -- Channel Authority --

(deftype sandbox-grant ()
  "A portable description of one change to the command sandbox."
  '(satisfies sandbox-grant-p))

(defclass authority-broker ()
  ((sandbox-backend
    :initarg       :sandbox-backend
    :initform      nil
    :reader        authority-broker-sandbox-backend
    :documentation "The optional command sandbox backend selection."))
  (:documentation "An endpoint for requests to widen the command sandbox."))

(defclass in-process-authority-broker (authority-broker)
  ((application
    :initarg       :application
    :reader        authority-broker-application
    :type          application
    :documentation "The local owner of the approval interface and permission mode.")
   (ledger
    :initform      (make-hash-table :test #'equal)
    :reader        authority-broker-ledger
    :documentation "The grants by channel identifier for this session.")
   (proxies
    :initform      (make-hash-table :test #'equal)
    :reader        authority-broker-proxies
    :documentation "The live domain proxy for each channel.")
   (closed-p
    :initform      nil
    :accessor      authority-broker-closed-p
    :documentation "True after the broker has retired its listeners.")
   (processes
    :initform      (make-hash-table :test #'equal)
    :reader        authority-broker-processes
    :documentation "The supervised commands indexed by opaque handle.")
   (lock
    :initform      (make-lock "Sandbox grant ledger")
    :reader        authority-broker-lock
    :documentation "The lock for atomic grant publication and consumption."))
  (:documentation "A local broker with a volatile ledger."))

(defclass permission-request-tool (tool) ()
  (:documentation "Request a change to the command sandbox for this channel."))

(defgeneric authority-broker-request (broker channel grant)
  (:documentation "Authorize a plain GRANT for CHANNEL. Return the approved grant or NIL."))

(defgeneric authority-broker-grants (broker channel &key consume-once-p)
  (:documentation "Return a snapshot for CHANNEL. With CONSUME-ONCE-P claim all one-shot grants atomically."))

(defgeneric authority-broker-clear-grants (broker channel)
  (:documentation "Remove all active grants for CHANNEL and return their count."))

(defgeneric authority-broker-permission-mode (broker channel)
  (:documentation "Return the current mode for CHANNEL or reject a stale channel binding."))

(defmethod authority-broker-permission-mode ((broker in-process-authority-broker) channel)
  (let ((application (authority-broker-application broker)))
    (unless (equal channel (conversation-identifier (application-conversation application)))
      (error 'tool-authority-denied :tool-name "lisp.worker" :message "The worker channel is no longer active."))
    (application-permission-mode application)))

(defgeneric agent-observer-authority-broker (observer)
  (:documentation "Return the broker bound to OBSERVER, or NIL without a channel owner."))

(defmethod agent-observer-authority-broker (observer)
  nil)

(defmethod agent-observer-authority-broker ((observer callback-agent-observer))
  (callback-agent-observer-authority-broker observer))

(defmethod agent-observer-authority-broker ((observer serialized-agent-observer))
  (agent-observer-authority-broker (serialized-agent-observer-delegate observer)))

(defmethod authority-broker-clear-grants ((broker in-process-authority-broker) (channel string))
  (with-lock-held ((authority-broker-lock broker))
    (let ((ledger (authority-broker-ledger broker)))
      (prog1 (length (gethash channel ledger))
        (remhash channel ledger)))))

(defmethod authority-broker-grants ((broker in-process-authority-broker) (channel string)
                                  &key consume-once-p)
  (with-lock-held ((authority-broker-lock broker))
    (let ((grants (gethash channel (authority-broker-ledger broker))))
      (when (and grants consume-once-p)
        (setf (gethash channel (authority-broker-ledger broker))
              (remove ':once grants :key (lambda (grant) (getf grant :scope)))))
      (mapcar #'sandbox-grant--copy grants))))

(defmethod authority-broker-request ((broker in-process-authority-broker) (channel string) grant)
  (values (sandbox-grant--request broker channel grant)))

(-> sandbox-inline-request (tool-context json-object string) (values sandbox-grant (option cons)))
(defun sandbox-inline-request (context permissions command)
  "Return the grant for COMMAND and its interactive approval, if any."
  (let* ((broker  (agent-observer-authority-broker (tool-context-observer context)))
         (channel (conversation-identifier (tool-context-conversation context)))
         (request (sandbox-grant--parse permissions :command command)))
    (when (typep broker 'in-process-authority-broker)
      (multiple-value-bind (grant interactive-p)
          (sandbox-grant--request broker channel request :inline-p t)
        (when grant
          (return-from sandbox-inline-request
            (values grant (when interactive-p (cons (authority-broker-application broker) command)))))))
    (error 'tool-authority-denied :tool-name "shell.run"
                                  :message "The sandbox request for this command was not approved.")))

(-> sandbox-grant--request
    (in-process-authority-broker string list &key (:inline-p boolean))
    (values (option sandbox-grant) &optional boolean))
(defun sandbox-grant--request (broker channel grant &key inline-p)
  "Validate and approve GRANT. Return the grant and whether the user approved it interactively."
  (let ((application (authority-broker-application broker)))
    (with-lock-held ((application-command-authorization-lock application))
      (unless (equal channel (conversation-identifier (application-conversation application)))
        (return-from sandbox-grant--request nil))
      (let* ((*configuration* (application-configuration application))
             (request         (sandbox-grant--normalize grant *configuration*)))
        (platform-check-command-sandbox (list request)
                                        :approved-grants (authority-broker-grants broker channel)
                                        :backend         (authority-broker-sandbox-backend broker))
        (multiple-value-bind (scope interactive-p)
            (sandbox-grant--authorize application request :inline-p inline-p)
          (when scope
            (when (eq scope ':always)
              (permissions-allow-sandbox :configuration *configuration*
                                         :state         (application-permission-state application)
                                         :grant         request
                                         :directory     (config :working-directory))
              (setf scope ':session))
            (setf (getf request :scope) scope)
            (unless (and inline-p (eq scope ':once))
              (with-lock-held ((authority-broker-lock broker))
                (let ((ledger (authority-broker-ledger broker)))
                  (if (eq scope ':once)
                      (push (sandbox-grant--copy request) (gethash channel ledger))
                      (pushnew (sandbox-grant--copy request) (gethash channel ledger)
                               :test #'equal :key #'sandbox-grant--session-key)))))
            (values request interactive-p)))))))

(-> sandbox-grant--session-key (sandbox-grant) (option string))
(defun sandbox-grant--session-key (grant)
  "Compare session privileges independently of the command and reason for each request."
  (when (eq (getf grant :scope) ':session)
    (if (getf grant :unrestricted-p)
        "unrestricted"
        (permissions--sandbox-key grant))))

(defmethod tool-execute ((tool permission-request-tool) (context tool-context) arguments)
  (let* ((broker (agent-observer-authority-broker (tool-context-observer context)))
         (grant  (and broker
                      (authority-broker-request
                       broker (conversation-identifier (tool-context-conversation context))
                       (sandbox-grant--parse arguments)))))
    (unless grant
      (error 'tool-authority-denied :tool-name "permission.request"
                                   :message "The sandbox request was not approved."))
    (tool-success (format nil "Granted: ~S" grant) :details grant)))

(-> application-ensure-authority-broker (application) authority-broker)
(defun application-ensure-authority-broker (application)
  "Return the shared broker for APPLICATION. Create one on first use."
  (with-lock-held ((application-command-authorization-lock application))
    (or (application-authority-broker application)
        (setf (application-authority-broker application)
              (make-instance 'in-process-authority-broker :application application)))))

(-> sandbox-proxy-port (in-process-authority-broker string) (integer 1 65535))
(defun sandbox-proxy-port (broker channel)
  "Return the loopback port of the shared proxy for CHANNEL. Start it on first use."
  (authority-broker-permission-mode broker channel)
  (with-lock-held ((authority-broker-lock broker))
    (when (authority-broker-closed-p broker)
      (error 'tool-authority-denied :tool-name "permission.request" :message "The channel is closed."))
    (let ((key     (copy-seq channel))
          (proxies (authority-broker-proxies broker)))
      (broker-proxy-port
       (or (gethash key proxies)
           (setf (gethash key proxies)
                 (broker-proxy-start (lambda () (sandbox-proxy--domains broker key)))))))))

(-> sandbox-proxy--domains (in-process-authority-broker string) list)
(defun sandbox-proxy--domains (broker channel)
  "Read current defaults and session grants for each new proxy request."
  (let ((application (authority-broker-application broker)))
    (with-lock-held ((authority-broker-lock broker))
      (when (and (not (authority-broker-closed-p broker))
                 (equal channel (conversation-identifier (application-conversation application))))
        (append (config :sandbox-default-domains (application-configuration application))
                (loop for grant in (gethash channel (authority-broker-ledger broker))
                      append (getf grant :network-domains)))))))

(-> authority-broker-shutdown (in-process-authority-broker) null)
(defun authority-broker-shutdown (broker)
  "Detach all listeners before joining clients that may be reading the grant ledger."
  (let ((listeners
          (with-lock-held ((authority-broker-lock broker))
            (setf (authority-broker-closed-p broker) t)
            (prog1 (loop for proxy being the hash-values of (authority-broker-proxies broker)
                         collect proxy)
              (clrhash (authority-broker-proxies broker))))))
    (mapc #'broker-proxy-stop listeners))
  nil)

(-> sandbox-active-grants (tool-context &key (:consume-once-p boolean)) list)
(defun sandbox-active-grants (context &key consume-once-p)
  "Return grants for CONTEXT and claim one-shot grants if CONSUME-ONCE-P is true."
  (when-let ((broker (agent-observer-authority-broker (tool-context-observer context))))
    (authority-broker-grants broker (conversation-identifier (tool-context-conversation context))
                             :consume-once-p consume-once-p)))

(-> sandbox-active-backend (tool-context) t)
(defun sandbox-active-backend (context)
  "Return the optional sandbox backend for CONTEXT."
  (when-let ((broker (agent-observer-authority-broker (tool-context-observer context))))
    (authority-broker-sandbox-backend broker)))


;;;; -- Grant Data --

(-> sandbox-grant-p (t) boolean)
(defun sandbox-grant-p (grant)
  "Return true for a complete serializable grant with at least one requested change."
  (and (proper-list-p grant)
       (member (loop for key in grant by #'cddr collect key)
               '((:read-roots :write-roots :network :allow-metadata-write :unrestricted-p :scope :reason)
                 (:read-roots :write-roots :network :network-domains :allow-metadata-write :unrestricted-p :scope :reason)
                 (:read-roots :write-roots :network :network-domains :allow-metadata-write :unrestricted-p :scope :reason
                  :intended-command))
               :test #'equal)
       (evenp (length grant))
       (typep (getf grant :intended-command) '(option non-empty-string))
       (let ((domains (getf grant :network-domains)))
         (or (null domains)
             (and (proper-list-p domains) (every #'sandbox-domain-pattern-p domains)
                  (eq (getf grant :scope) ':session)
                  (not (or (getf grant :network) (getf grant :unrestricted-p))))))
       (every (lambda (key)
                (let ((paths (getf grant key)))
                  (and (proper-list-p paths) (every #'non-empty-string-p paths))))
              '(:read-roots :write-roots :allow-metadata-write))
       (subsetp (getf grant :allow-metadata-write) '(".git" ".agents" ".codex") :test #'equal)
       (member (getf grant :network) '(nil :isolated :enabled))
       (typep (getf grant :unrestricted-p) 'boolean)
       (member (getf grant :scope) '(:once :session))
       (some (lambda (key) (getf grant key))
             '(:read-roots :write-roots :network :network-domains :allow-metadata-write :unrestricted-p))
       (non-empty-string-p (getf grant :reason))))

(-> sandbox-grant--copy (sandbox-grant) sandbox-grant)
(defun sandbox-grant--copy (grant)
  "Copy GRANT without sharing mutable lists or strings with the caller."
  (mapcar (lambda (value)
            (typecase value
              (string (copy-seq value))
              (list (mapcar #'copy-seq value))
              (t value)))
          grant))

(-> sandbox-grant--parse (json-object &key (:command (option string))) list)
(defun sandbox-grant--parse (arguments &key command)
  "Convert tool ARGUMENTS to the plain broker request format."
  (flet ((strings (name)
           (let ((items (tool-argument arguments name)))
             (unless (or (null items) (and (vectorp items) (not (stringp items))))
               (error 'tool-error :tool-name "permission.request" :message "Expected an array of strings."))
             (coerce items 'list))))
    (let ((scope   (if command
                       (if (tool-argument arguments "domains") "session" "once")
                       (gethash "scope" arguments "session")))
          (network (tool-argument arguments "network")))
      (list :read-roots (strings "read-paths") :write-roots (strings "write-paths")
            :network (and network (if (equal network "enabled") ':enabled ':invalid))
            :network-domains (strings "domains")
            :allow-metadata-write (strings "allow-metadata-write")
            :unrestricted-p (tool-boolean-argument arguments "unrestricted" :tool-name "permission.request")
            :scope (cond
                     ((equal scope "session")
                      ':session)
                     ((equal scope "once")
                      ':once))
            :reason (tool-argument arguments "reason" :required t)
            :intended-command (or command (tool-argument arguments "intended-command"))))))

(-> sandbox-grant--normalize (t configuration) sandbox-grant)
(defun sandbox-grant--normalize (grant configuration)
  "Validate GRANT and resolve every root against the workspace before approval."
  (unless (sandbox-grant-p grant)
    (error 'tool-error :tool-name "permission.request" :message "Specify a valid sandbox change, scope and reason."))
  (let ((request (sandbox-grant--copy grant)))
    (flet ((resolve (name)
             (let* ((expanded (configuration--expanded-working-directory name))
                    (path     (uiop:merge-pathnames* (if (stringp expanded)
                                                         (uiop:parse-native-namestring expanded)
                                                         expanded)
                                                     (config :working-directory configuration))))
               (uiop:native-namestring
                (tool-path-blacklist-check path :tool-name "permission.request" :recursive-p t)))))
      (dolist (key '(:read-roots :write-roots))
        (setf (getf request key) (mapcar #'resolve (getf request key)))))
    (when (and (getf request :unrestricted-p) (not (config :sandbox-allow-unrestricted-p configuration)))
      (error 'tool-authority-denied :tool-name "permission.request"
                                    :message "Unrestricted sandbox grants are disabled by configuration."))
    (when (and (or (getf request :unrestricted-p) (eq (getf request :network) ':enabled))
               (not (config :sandbox-allow-full-network-p configuration)))
      (error 'tool-authority-denied :tool-name "permission.request"
                                    :message "Full network access is disabled. Request specific domains instead."))
    (when-let ((domains (getf request :network-domains)))
      (setf (getf request :network-domains)
            (remove-duplicates (mapcar #'string-downcase domains) :test #'equal :from-end t)))
    request))


;;;; -- Approval --

(-> sandbox-grant--authorize (application sandbox-grant &key (:inline-p boolean))
    (values (option keyword) boolean))
(defun sandbox-grant--authorize (application grant &key inline-p)
  "Return the approved scope and whether the user explicitly chose it for this request."
  (let ((mode (application-permission-mode application)))
    (cond
      ((and (not (getf grant :unrestricted-p))
            (permissions-sandbox-allowed-p (application-permission-state application) grant
                                           (config :working-directory (application-configuration application))))
       (values ':session nil))
      ((or (eq mode ':full-access)
           (and (eq mode ':auto) (not (getf grant :unrestricted-p))
                (sandbox-grant--classified-p application grant)))
       (values (getf grant :scope) nil))
      ((application-approval-possible-p application)
       (let ((controller (application-input-controller application)))
         (values (if controller
                     (application-input-controller-call-with-exclusive-input
                      controller (lambda () (sandbox-grant--prompt application grant :inline-p inline-p)))
                     (sandbox-grant--prompt application grant :inline-p inline-p))
                 t)))
      (t
       (values nil nil)))))

(-> sandbox-grant--classified-p (application sandbox-grant) boolean)
(defun sandbox-grant--classified-p (application grant)
  "Return true only for explicit classifier approval under complete instructions."
  (when (and (slot-boundp application 'provider) (application-provider application))
    (multiple-value-bind (instructions status) (application--current-user-instructions application)
      (when (and (not status) (non-empty-string-p instructions))
        (eq ':allow
            (application-client-call-with-judgment
             application
             (lambda ()
               (permissions-model-classify-grant grant :provider (application-provider application)
                                                       :configuration (application-configuration application)
                                                       :user-instructions instructions))))))))

(-> sandbox-grant--summary (list) string)
(defun sandbox-grant--summary (values)
  "List up to two VALUES and report the remaining count for an approval title."
  (if (cddr values)
      (format nil "~A, ~A and ~D more" (first values) (second values) (length (cddr values)))
      (format nil "~{~A~^, ~}" values)))

(-> sandbox-grant--short-path (string) string)
(defun sandbox-grant--short-path (path)
  "Abbreviate the home directory in PATH for the title only."
  (let ((home (uiop:native-namestring (user-homedir-pathname))))
    (if (uiop:string-prefix-p home path)
        (concatenate 'string "~/" (subseq path (length home)))
        path)))

(-> sandbox-grant--presentation (sandbox-grant &key (:inline-p boolean)) (values string list))
(defun sandbox-grant--presentation (grant &key inline-p)
  "Return a concise title and complete display fields for GRANT."
  (let ((changes nil)
        (fields  nil))
    (flet ((field (name value)
             (push (list :name name :value value) fields)))
      (when-let ((command (getf grant :intended-command)))
        (field "Command" command))
      (when-let ((paths (getf grant :write-roots)))
        (push (format nil "read & write access to ~A"
                      (sandbox-grant--summary (mapcar #'sandbox-grant--short-path paths))) changes)
        (field "Read & write" (format nil "~{~A~^~%~}" paths)))
      (when-let ((paths (getf grant :read-roots)))
        (push (format nil "read-only access to ~A"
                      (sandbox-grant--summary (mapcar #'sandbox-grant--short-path paths))) changes)
        (field "Read only" (format nil "~{~A~^~%~}" paths)))
      (when-let ((names (getf grant :allow-metadata-write)))
        (push (format nil "writing to ~A metadata" (sandbox-grant--summary names)) changes)
        (field "Metadata writes" (format nil "~{~A~^, ~}" names)))
      (when-let ((domains (getf grant :network-domains)))
        (push (format nil "network access to ~A" (sandbox-grant--summary domains)) changes)
        (field "Domains (proxy)" (format nil "~{~A~^, ~}" domains)))
      (cond
        ((or (getf grant :unrestricted-p) (eq (getf grant :network) ':enabled))
         (push "unrestricted network access" changes)
         (field "Network (unrestricted)" "Any host and port are reachable."))
        ((eq (getf grant :network) ':isolated)
         (push "network isolation" changes)
         (field "Network" "Isolated")))
      (when (getf grant :unrestricted-p)
        (field "Filesystem" "Allow writes outside the workspace, including protected metadata. Mandatory denies apply."))
      (field "Scope" (if (eq (getf grant :scope) ':once)
                         (if inline-p "This command" "Next command")
                         "This session"))
      (field "Reason" (getf grant :reason))
      (values (if (getf grant :unrestricted-p)
                  "Disable sandbox restrictions?"
                  (format nil "Allow ~{~A~^ and ~}?" (nreverse changes)))
              (nreverse fields)))))

(-> sandbox-grant--prompt (application sandbox-grant &key (:inline-p boolean)) (option keyword))
(defun sandbox-grant--prompt (application grant &key inline-p)
  "Show the exact change in GRANT and return the selected scope or NIL."
  (multiple-value-bind (title fields) (sandbox-grant--presentation grant :inline-p inline-p)
    (let* ((entry  (with-output-to-string (stream)
                     (dolist (field fields)
                       (format stream "~A: ~A~%" (getf field :name) (getf field :value)))))
           (items  (append '((:name "Deny" :value :deny :description "Decline this request."))
                           (unless (getf grant :network-domains)
                             '((:name "Allow once" :value :once
                                :description "Grant access for one sandboxed command.")))
                           '((:name "Allow for this session" :value :session
                              :description "Grant access until this channel closes."))
                           (unless (getf grant :unrestricted-p)
                             '((:name "Allow always" :value :always
                                :description "Save this access for matching requests in this workspace.")))))
           (choice (application-select-approval
                    application :kind ':sandbox-grant :title title
                    :tool-name (if inline-p "shell.run" "permission.request")
                    :entry entry :fields fields :items items)))
      (when (and (member choice '(:once :session :always))
                 (find choice items :key (lambda (item) (getf item :value))))
        choice))))
