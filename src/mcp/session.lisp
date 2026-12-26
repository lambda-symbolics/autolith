(in-package #:autolith)

;;;; -- Session MCP Servers --

(defclass acp-mcp-stdio-transport-configuration
    (mcp-stdio-transport-configuration)
  ((environment-values
    :initarg       :environment-values
    :accessor      acp-mcp-environment-values
    :documentation "Client-supplied literal (NAME . VALUE) environment pairs."))
  (:documentation
   "A stdio MCP transport carrying literal ACP client environment credentials."))

(defclass acp-mcp-http-transport-configuration
    (mcp-http-transport-configuration)
  ((header-values
    :initarg       :header-values
    :accessor      acp-mcp-header-values
    :documentation "Client-supplied literal (NAME . VALUE) HTTP header pairs."))
  (:documentation
   "An HTTP MCP transport carrying literal ACP client header credentials."))

(-> acp-mcp--credential-scope (list function) t)
(defun acp-mcp--credential-scope (values function)
  "Call FUNCTION with literal ACP credentials dynamically scoped and redacted."
  (let ((credentials (remove-duplicates (mapcar #'rest values) :test #'string=)))
    (let ((*mcp-active-credential-values* credentials)
          (*mcp-active-credential-redaction-marker*
           (safe-redaction-marker *mcp-credential-redaction-marker*
                                  credentials)))
      (funcall function))))

(-> acp-mcp--project-ingress (t t) t)
(defun acp-mcp--project-ingress (kind value)
  "Redact server-controlled VALUE while an ACP credential scope is active."
  (declare (ignore kind))
  (mcp-tools--sanitize-value value))

(defmethod mcp-transport-configuration--materialize
    ((transport acp-mcp-stdio-transport-configuration)
     (server-configuration mcp-server-configuration)
     (configuration configuration)
     &key notification-handler exchange-scope-function)
  "Materialize a stdio transport whose environment carries ACP literal credentials."
  (declare (ignore exchange-scope-function))
  (make-mcp-stdio-transport
   (mcp-stdio-configuration-command transport)
   :arguments            (mcp-stdio-configuration-arguments transport)
   :directory            (lambda ()
                           (mcp-tools--stdio-directory
                            server-configuration configuration transport))
   :environment-function
   (lambda ()
     (acp-mcp--credential-scope
      (acp-mcp-environment-values transport)
      (lambda ()
        (cons "AUTOLITH_MCP=1"
              (mapcar (lambda (entry)
                        (format nil "~A=~A" (first entry) (rest entry)))
                      (acp-mcp-environment-values transport))))))
   :notification-handler notification-handler
   :ingress-projector
   (lambda (kind value)
     (acp-mcp--credential-scope
      (acp-mcp-environment-values transport)
      (lambda () (acp-mcp--project-ingress kind value))))))

(defmethod mcp-transport-configuration--materialize
    ((transport acp-mcp-http-transport-configuration)
     (server-configuration mcp-server-configuration)
     (configuration configuration)
     &key notification-handler exchange-scope-function)
  "Materialize an HTTP transport whose headers and exchanges carry ACP literal credentials."
  (make-mcp-streamable-http-transport
   (mcp-http-configuration-url transport)
   :headers-function
   (lambda ()
     (acp-mcp--credential-scope
      (acp-mcp-header-values transport)
      (lambda () (copy-tree (acp-mcp-header-values transport)))))
   :exchange-scope-function
   (lambda (function)
     (if exchange-scope-function
         (funcall exchange-scope-function function)
         (mcp-tools--http-exchange-scope server-configuration function)))
   :listener-failure-projector
   (lambda (condition)
     (mcp-tools--project-http-listener-failure server-configuration condition))
   :notification-handler notification-handler
   :connect-timeout
   (mcp-http-configuration-connect-timeout-seconds transport)))

(-> acp-mcp--kind (hash-table) keyword)
(defun acp-mcp--kind (server)
  "Return the declared transport. A missing type denotes standard I/O."
  (let ((type (json-get server "type")))
    (cond
      ((or (null type) (equal type "stdio"))
       ':stdio)
      ((equal type "http")
       ':http)
      ((equal type "sse")
       ':sse)
      (t
       (mcp-configuration--error "Unknown MCP transport." :field ':type)))))

(-> acp-mcp--validate (list) list)
(defun acp-mcp--validate (servers)
  "Check every declaration before applying transport policy to any server."
  (dolist (server servers servers)
    (unless (and (hash-table-p server) (stringp (json-get server "name")))
      (mcp-configuration--error "Each MCP server needs a name." :field ':name))
    (case (acp-mcp--kind server)
      (:stdio
       (unless (stringp (json-get server "command"))
         (mcp-configuration--error "Missing MCP command." :field ':command))
       (unless (typep (json-get server "args") '(and vector (not string)))
         (mcp-configuration--error "Expected an array of MCP arguments." :field ':arguments)))
      ((:http :sse)
       (unless (stringp (json-get server "url"))
         (mcp-configuration--error "Missing MCP URL." :field ':url))))))

(-> acp-mcp--bindings (t) list)
(defun acp-mcp--bindings (entries)
  "Copy the literal bindings without putting their contents in diagnostics."
  (unless (or (alexandria:proper-list-p entries) (typep entries '(and vector (not string))))
    (mcp-configuration--error "Expected a collection of MCP bindings."))
  (loop for entry in (coerce entries 'list)
        for name = (and (hash-table-p entry) (json-get entry "name"))
        for value = (and name (json-get entry "value"))
        unless (and (stringp name) (plusp (length name)) (stringp value))
          do (mcp-configuration--error "Invalid MCP binding.")
        collect (cons (copy-seq name) (copy-seq value))))

(-> acp-mcp--server (hash-table) mcp-server-configuration)
(defun acp-mcp--server (server)
  "Attach ephemeral literal bindings to native policy for a validated declaration."
  (let* ((name (json-get server "name"))
         (kind (acp-mcp--kind server))
         (policy
          (case kind
            (:stdio
             (list :type ':stdio :command (json-get server "command")
                   :arguments (coerce (json-get server "args") 'list)
                   :directory ':workspace :environment nil))
            (:http
             (list :type ':http :url (json-get server "url") :headers nil))
            (otherwise
             (mcp-configuration--error "Unsupported MCP transport." :field ':type)))))
    (handler-case
        (let* ((configuration (mcp-server-configuration-create
                               :name name :transport policy :approval ':prompt :required-p t))
               (transport     (mcp-server-configuration-transport configuration)))
          (if (eq kind ':stdio)
              (change-class transport 'acp-mcp-stdio-transport-configuration
                            :environment-values
                            (acp-mcp--bindings (json-get server "env")))
              (change-class transport 'acp-mcp-http-transport-configuration
                            :header-values
                            (acp-mcp--bindings (json-get server "headers"))))
          configuration)
      (mcp-configuration-error ()
        (mcp-configuration--error "Invalid MCP configuration." :server-name name)))))

(defmethod acp-mcp--transport-values ((transport acp-mcp-stdio-transport-configuration))
  "Return the client-supplied environment values."
  (acp-mcp-environment-values transport))

(defmethod acp-mcp--transport-values ((transport acp-mcp-http-transport-configuration))
  "Return the client-supplied header values."
  (acp-mcp-header-values transport))

(-> acp-mcp-create-tool-registry (configuration list) tool-registry)
(defun acp-mcp-create-tool-registry (configuration declarations)
  "Build the native registry with session-local client servers and no global mutation.

ACP validates its wire requests separately. World :OPEN arguments may come
from local calls or IPC, so check the whole list here before applying native
transport policy or decoding literal credentials."
  (let* ((servers                    (mapcar #'acp-mcp--server (acp-mcp--validate declarations)))
         (*mcp-server-registrations* (mcp-server-registrations))
         (names                      (make-hash-table :test #'equal)))
    (dolist (registration *mcp-server-registrations*)
      (setf (gethash (mcp-server-configuration-name
                      (mcp-server-registration-configuration registration)) names) t))
    (dolist (server servers)
      (let ((name (mcp-server-configuration-name server)))
        (when (gethash name names)
          (mcp-configuration--error "Duplicate MCP server name." :server-name name))
        (setf (gethash name names) t)
        (register-mcp-server server :source ':runtime)))
    (application--create-tool-registry configuration (mcp-manager-pool-create))))

(-> acp-mcp-release-credentials ((option mcp-manager)) null)
(defun acp-mcp-release-credentials (manager)
  "Clear the literal client values of MANAGER after the released connections are closed."
  (when manager
    (when-let ((transports
                (loop for runtime in (mcp-manager-runtimes manager)
                      for transport = (mcp-server-configuration-transport
                                       (mcp-server-runtime-configuration runtime))
                      when (typep transport '(or acp-mcp-stdio-transport-configuration
                                                 acp-mcp-http-transport-configuration))
                        collect transport)))
      (mcp-manager-pool-drain (mcp-discovery-pool (mcp-manager-discovery manager)))
      (dolist (transport transports)
        (etypecase transport
          (acp-mcp-stdio-transport-configuration
           (setf (acp-mcp-environment-values transport) nil))
          (acp-mcp-http-transport-configuration
           (setf (acp-mcp-header-values transport) nil))))))
  nil)
