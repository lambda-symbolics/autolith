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

(defmethod authority-broker-grants ((broker in-process-authority-broker) (channel string)
                                  &key consume-once-p)
  (with-lock-held ((authority-broker-lock broker))
    (let ((grants (gethash channel (authority-broker-ledger broker))))
      (when (and grants consume-once-p)
        (setf (gethash channel (authority-broker-ledger broker))
              (remove ':once grants :key (lambda (grant) (getf grant :scope)))))
      (mapcar #'sandbox-grant--copy grants))))

(defmethod authority-broker-request ((broker in-process-authority-broker) (channel string) grant)
  (let ((application (authority-broker-application broker)))
    (with-lock-held ((application-command-authorization-lock application))
      (unless (equal channel (conversation-identifier (application-conversation application)))
        (return-from authority-broker-request nil))
      (let* ((*configuration* (application-configuration application))
             (request         (sandbox-grant--normalize grant *configuration*)))
        (platform-check-command-sandbox (cons request (authority-broker-grants broker channel))
                                        :backend (authority-broker-sandbox-backend broker))
        (when-let ((scope (sandbox-grant--authorize application request)))
          (setf (getf request :scope) scope)
          (with-lock-held ((authority-broker-lock broker))
            (push (sandbox-grant--copy request) (gethash channel (authority-broker-ledger broker))))
          request)))))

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
                 (:read-roots :write-roots :network :network-domains :allow-metadata-write :unrestricted-p :scope :reason))
               :test #'equal)
       (evenp (length grant))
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

(-> sandbox-grant--parse (json-object) list)
(defun sandbox-grant--parse (arguments)
  "Convert tool ARGUMENTS to the plain broker request format."
  (flet ((strings (name)
           (let ((items (tool-argument arguments name)))
             (unless (or (null items) (and (vectorp items) (not (stringp items))))
               (error 'tool-error :tool-name "permission.request" :message "Expected an array of strings."))
             (coerce items 'list))))
    (let ((scope   (gethash "scope" arguments "session"))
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
            :reason (tool-argument arguments "reason" :required t)))))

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

(-> sandbox-grant--authorize (application sandbox-grant) (option keyword))
(defun sandbox-grant--authorize (application grant)
  "Return the approved scope for GRANT or NIL if no approval was obtained."
  (let ((mode (application-permission-mode application)))
    (if (or (eq mode ':full-access)
            (and (eq mode ':auto) (not (getf grant :unrestricted-p))
                 (sandbox-grant--classified-p application grant)))
        (getf grant :scope)
        (when (application-approval-possible-p application)
          (let ((controller (application-input-controller application)))
            (if controller
                (application-input-controller-call-with-exclusive-input
                 controller (lambda () (sandbox-grant--prompt application grant)))
                (sandbox-grant--prompt application grant)))))))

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

(-> sandbox-grant--presentation (sandbox-grant) (values string list))
(defun sandbox-grant--presentation (grant)
  "Return a concise title and complete display fields for GRANT."
  (let ((changes nil)
        (fields  nil))
    (flet ((field (name value)
             (push (list :name name :value value) fields)))
      (when-let ((paths (getf grant :write-roots)))
        (push (format nil "writing to ~A" (sandbox-grant--summary (mapcar #'sandbox-grant--short-path paths))) changes)
        (field "Write" (format nil "~{~A~^~%~}" paths)))
      (when-let ((paths (getf grant :read-roots)))
        (push (format nil "reading ~A" (sandbox-grant--summary (mapcar #'sandbox-grant--short-path paths))) changes)
        (field "Read" (format nil "~{~A~^~%~}" paths)))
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
      (field "Scope" (if (eq (getf grant :scope) ':once) "Next command" "This session"))
      (field "Reason" (getf grant :reason))
      (values (if (getf grant :unrestricted-p)
                  "Disable sandbox restrictions?"
                  (format nil "Allow ~{~A~^ and ~}?" (nreverse changes)))
              (nreverse fields)))))

(-> sandbox-grant--prompt (application sandbox-grant) (option keyword))
(defun sandbox-grant--prompt (application grant)
  "Show the exact change in GRANT and return the selected scope or NIL."
  (multiple-value-bind (title fields) (sandbox-grant--presentation grant)
    (let* ((entry  (with-output-to-string (stream)
                     (dolist (field fields)
                       (format stream "~A: ~A~%" (getf field :name) (getf field :value)))))
           (items  (append '((:name "Deny" :value :deny))
                           (unless (getf grant :network-domains)
                             '((:name "Allow once" :value :once)))
                           '((:name "Allow for this session" :value :session))))
           (choice (application-select-approval
                    application :kind ':sandbox-grant :title title
                    :tool-name "permission.request" :entry entry :fields fields :items items)))
      (when (and (member choice '(:once :session)) (find choice items :key (lambda (item) (getf item :value))))
        choice))))
