(in-package #:autolith)

;;;; -- Provider Registry --

(defparameter *provider-registration-sources*
   '(:builtin :plugin :site :user :runtime)
  "The provider registration sources ordered from lowest to highest precedence.")

(defvar *provider-registry*
  (provider-registry-create
   :sources                   *provider-registration-sources*
   :default-context-window    *default-context-window*
   :default-reasoning-efforts *supported-reasoning-efforts*
   :cache-read-function       (lambda (configuration)
                                (provider/read-model-cache configuration))
   :cache-write-function      (lambda (configuration form)
                                (provider/write-model-cache configuration form)))
  "This image's provider registry and model metadata.")

(setf *provider-registry-error-class* 'provider-registry-configuration-error)

(defvar *provider-registration-provenance* (make-hash-table :test #'equal)
  "Provider registration layers mapped to the source that supplied them.

Each key is a provider name paired with a layer keyword. The provider registry
records keyword layers only, so this table keeps each layer's registration
source for source-scoped removal and rollback.")


;;;; -- Registration --

(-> register-provider
    (string &key
            (:description (option string))
            (:family (option keyword))
            (:models (option list))
            (:factory function)
            (:authenticator (option function))
            (:protocol keyword)
            (:endpoint (option string))
            (:model-discovery (option function))
            (:model-discovery-endpoint (option string))
            (:model-discovery-endpoint-resolver (option function))
            (:source registration-source-designator))
    string)
(defun register-provider
    (name &key description family models factory authenticator
      (protocol ':custom) endpoint model-discovery model-discovery-endpoint
      model-discovery-endpoint-resolver
      (source (current-registration-source)))
  "Register a provider and its model metadata.

FACTORY receives CONFIGURATION and the keyword REASONING-SUMMARIES-P and must
return a MODEL-PROVIDER. MODEL-DISCOVERY, when supplied, receives CONFIGURATION
and returns model strings or metadata property lists. The optional endpoint
resolver returns the current model-discovery cache identity. AUTHENTICATOR, when
supplied, receives the provider and the keyword arguments STREAM and
OPEN-BROWSER-P. Site, user, and live runtime registrations replace only the
same source and shadow lower-precedence registrations with the same name."
  (let ((source (registration-source-coerce source)))
    (provider-registry-register
     *provider-registry* (provider/canonical-name name)
     :description                       description
     :family                            family
     :models                            models
     :factory                           factory
     :authenticator                     authenticator
     :protocol                          protocol
     :endpoint                          endpoint
     :model-discovery                   model-discovery
     :model-discovery-endpoint          model-discovery-endpoint
     :model-discovery-endpoint-resolver model-discovery-endpoint-resolver
     :source                            (registration-source-layer source))
    (provider/record-registration name source)
    name))

(-> unregister-provider (string &key (:source registration-source-designator)) boolean)
(defun unregister-provider (name &key (source (current-registration-source)))
  "Remove NAME from one provider registration SOURCE layer."
  (let ((source (registration-source-coerce source)))
    (prog1 (provider-registry-unregister *provider-registry* (provider/canonical-name name)
                                      :source (registration-source-layer source))
      (provider/forget-registration name source))))

(-> provider/current-registration-source () registration-source-designator)
(defun provider/current-registration-source ()
  "Return the registration source appropriate to the current load context."
  (current-registration-source))

(-> provider/canonical-name (string) string)
(defun provider/canonical-name (name)
  "Return NAME normalized for provider registry lookup."
  (string-downcase name))


;;;; -- Discovery and Cache --

(-> provider-load-model-cache (configuration) null)
(defun provider-load-model-cache (configuration)
  "Load successful dynamic model metadata from CONFIGURATION's private cache."
  ;; The catalog structure is defined after this file, so its reader is not inlined.
  (declare (notinline model-catalog-providers))
  (provider-registry-load-model-cache *provider-registry* configuration)
  (let ((catalog (provider-catalog-load configuration)))
    (when (model-catalog-providers catalog)
      (dolist (registration (provider-registrations))
        ; mallet:suppress no-ignore-errors -- cached metadata that fails to install keeps the built-in fallback
        (ignore-errors (provider-catalog/install catalog registration)))))
  nil)

(-> provider-refresh-models
    (configuration &key (:provider-name (option string)))
    list)
(defun provider-refresh-models (configuration &key provider-name)
  "Refresh public model catalog metadata and account-specific discovery; return failures.

When PROVIDER-NAME is supplied, refresh only that effective registration. Static
registrations use the public model catalog when mapped. Failures retain the last successful list."
  (let* ((registrations (if provider-name
                            (list (or (provider-registration-find provider-name)
                                      (error 'configuration-error :message "Unknown provider.")))
                            (provider-registrations)))
         (catalog       (provider-catalog-load configuration))
         (failures      nil))
    (when (some #'provider-catalog/source registrations)
      (provider-catalog-refresh catalog))
    (dolist (registration registrations)
      (if (provider-catalog/source registration)
          (handler-case (provider-catalog/install catalog registration)
            (error (cause)
              (push (make-condition 'provider-model-discovery-error
                                    :message       "Could not load provider models from the public model catalog."
                                    :provider-name (provider-registration-name registration)
                                    :cause         cause)
                    failures)))
          (setf failures
                (append
                 (reverse
                  (mapcar
                   (lambda (failure)
                     (make-condition
                      'provider-model-discovery-error
                      :message (cl-llm-provider-api:provider-api-error-message failure)
                      :provider-name
                      (cl-llm-provider-api:provider-model-discovery-error-provider-name failure)
                      :cause   (cl-llm-provider-api:provider-model-discovery-error-cause failure)))
                   (provider-registry-refresh-models
                    *provider-registry* configuration
                    :provider-name (provider-registration-name registration))))
                 failures))))
    (nreverse failures)))

(-> provider-bootstrap-configuration
    (configuration &key (:refresh-p boolean))
    configuration)
(defun provider-bootstrap-configuration (configuration &key refresh-p)
  "Load local provider metadata and validate CONFIGURATION.

When REFRESH-P is true, also perform the explicit synchronous discovery operation.
The default startup path never performs remote model discovery. Launch overrides
are normalized after executable init and cache loading establish their provider."
  (provider-load-model-cache configuration)
  (when refresh-p
    (provider-refresh-models configuration))
  (when (config :model-selection-override-p configuration)
    (setf configuration
          (configuration-copy configuration
                              :model                 (config :model configuration)
                              :model-provider        (config :model-provider configuration)
                              :provider-validation-p nil)))
  (let ((saved-model     (config :model configuration))
        (saved-provider  (config :model-provider configuration))
        (model-source    (configuration-setting-source configuration :model))
        (provider-source (configuration-setting-source configuration :model-provider)))
    ;; Reconcile the whole saved pair before dropping a model to its default:
    ;; a registered saved provider need not serve that default either.
    (when (and (non-empty-string-p saved-model)
               (eq provider-source ':durable)
               (member model-source '(nil :durable))
               (non-empty-string-p saved-provider)
               (configuration/model-problem saved-model configuration))
      (configuration-unset configuration :model-provider))
    (configuration-validate-deferred configuration)
    ;; Dropping a durable model exposes its default without validating that
    ;; default against an explicit provider. Reject an unusable final pair.
    (when (configuration-model-selected-p configuration)
      (setting-validate (configuration-setting configuration :model)
                        (config :model configuration) configuration))
    (when (or (and (eq model-source ':durable)
                   (not (equal saved-model (config :model configuration))))
              (and (eq provider-source ':durable)
                   (not (equal saved-provider (config :model-provider configuration)))))
      (setf (config :saved-model-selection-notice configuration)
            (format nil "Saved model selection ~A~A is no longer available. ~A"
                    (if (non-empty-string-p saved-provider)
                        (concatenate 'string saved-provider "/") "")
                    saved-model
                    (if (configuration-model-selected-p configuration)
                        (format nil "Using ~A." (config :model configuration))
                        "No model is selected."))))
    configuration))

(-> provider/model-cache-store (configuration) sexp-store:snapshot-store)
(defun provider/model-cache-store (configuration)
  "Return the transactional store for provider model metadata."
  (let ((pathname (configuration-provider-model-cache-path configuration)))
    (make-instance 'sexp-store:snapshot-store
                   :pathname           pathname
                   :lock-pathname      (make-pathname :type "lock" :defaults pathname)
                   :initial-state      #'list
                   :validator          #'listp
                   :decoder            #'identity
                   :encoder            #'identity
                   :recover-read-error (constantly nil))))

(-> provider/read-model-cache (configuration) t)
(defun provider/read-model-cache (configuration)
  "Read the cache-root copy of provider metadata."
  (let ((pathname (configuration-provider-model-cache-path configuration)))
    (when (probe-file pathname)
      (read-portable-form pathname))))

(-> provider/write-model-cache (configuration list) null)
(defun provider/write-model-cache (configuration form)
  "Atomically replace CONFIGURATION's private model cache file with FORM."
  (configuration-ensure-root-directory configuration ':cache-root)
  (sexp-store:store-transact
   (provider/model-cache-store configuration)
   (lambda (current)
     (declare (ignore current))
     (values form nil t)))
  nil)


;;;; -- Effective Registry Views --

(-> provider-registrations () list)
(defun provider-registrations ()
  "Return the effective provider registrations in stable display order."
  (provider-registry-registrations *provider-registry*))

(-> provider-registration-sign-in-methods (provider-registration) list)
(defun provider-registration-sign-in-methods (registration)
  "Return the sign-in methods in default order, or NIL for external sign-in."
  (cond
    ((provider-registration-authenticator registration)
     '(:api-key))
    ((eq (provider-registration-protocol registration) ':cli)
     nil)
    ((member (provider-registration-name registration) '("vertex-gemini" "vertex-anthropic") :test #'equal)
     '(:adc))
    (t
     (case (provider-registration-family registration)
       (:codex
        '(:browser :device-code))
       ((:grok :nous :copilot :kimi-code)
        '(:device-code))
       (otherwise
        '(:api-key))))))

(-> provider-registration-find (string) (option provider-registration))
(defun provider-registration-find (name)
  "Return the effective provider registration named NAME."
  (provider-registry-find *provider-registry* (provider/canonical-name name)))

(-> provider-credential-status (configuration provider-registration &key (:refresh-p boolean)) keyword)
(defun provider-credential-status (configuration registration &key refresh-p)
  "Report :available, :missing, :external, :unconfigured or :failed without exposing credentials.

With REFRESH-P, acquire request credentials, which may refresh them. Otherwise
inspect only local sources. Availability in that mode does not verify a token."
  (unless (provider-registration-sign-in-methods registration)
    (return-from provider-credential-status ':external))
  (handler-case
      (let* ((provider (funcall (provider-registration-factory registration) configuration))
             (manager  (provider-credential-manager provider)))
        (if refresh-p
            (call-with-credentials manager (constantly ':available))
            (credential-manager-local-status manager)))
    (credentials-unavailable ()
      ':missing)
    (configuration-error ()
      ':unconfigured)
    (authentication-error ()
      ':failed)
    (file-error ()
      ':failed)
    (reader-error ()
      ':failed)))

(-> provider/selection-error
    (string (option string) &key (:reason keyword) (:message string)) nil)
(defun provider/selection-error (model provider &key reason message)
  "Signal a structured selection failure with actionable MESSAGE."
  (error 'model-selection-error :model model :provider provider
         :reason reason :message message))

(-> provider/registration-model (provider-registration string) (option provider-model))
(defun provider/registration-model (registration model)
  "Find the exact MODEL in REGISTRATION, including slash-containing identifiers."
  (find model (provider-registration-models registration)
        :key #'provider-model-name :test #'string=))

(-> provider-resolve-model
    ((option string) &key (:provider (option string)))
    (values (option string) (option provider-registration)))
(defun provider-resolve-model (model &key provider)
  "Return the registry model ID and provider registration for MODEL.

Use registry order for bare IDs. To specify a provider, use a registered
provider prefix or pass PROVIDER. If PROVIDER is supplied, look for the exact
ID in that provider first. Return two NIL values if MODEL is NIL or empty."
  (unless (non-empty-string-p model)
    (return-from provider-resolve-model (values nil nil)))
  (let* ((requested (and provider (provider/canonical-name provider)))
         (selected  (and requested (provider-registration-find requested)))
         (slash     (position #\/ model))
         (prefix    (and slash (subseq model 0 slash)))
         (prefixed  (and prefix (provider-registration-find prefix)))
         (suffix    (and slash (subseq model (1+ slash))))
         (exact     (provider-registry-for-model *provider-registry* model)))
    (when (and requested (null selected))
      (provider/selection-error
       model provider :reason ':unknown-provider
       :message               (format nil "Unknown provider ~S. Registered providers: ~{~A~^, ~}."
                                      provider (mapcar #'provider-registration-name (provider-registrations)))))
    (when selected
      (cond
        ((provider/registration-model selected model)
         (return-from provider-resolve-model (values model selected)))
        ((and prefixed (not (eq selected prefixed)))
         (provider/selection-error
          model provider :reason ':provider-mismatch
          :message               (format nil "Model ~S names provider ~A, not ~A. Select its exact model ID with :provider ~S."
                                         model (provider-registration-name prefixed) requested requested)))
        ((and prefixed (provider/registration-model selected suffix))
         (return-from provider-resolve-model (values suffix selected)))
        (t
         (provider/selection-error
          model provider :reason ':unsupported-model
          :message               (format nil "Provider ~A does not serve model ~S. Use (models :provider ~S) to list its models."
                                         requested model requested)))))
    (let ((qualified (and prefixed (provider/registration-model prefixed suffix))))
      (when (and exact qualified (not (eq exact prefixed)))
        (provider/selection-error
         model nil :reason ':ambiguous-model
         :message          (format nil "Model ~S is both a catalog ID and a provider-qualified ID. Select explicitly with :provider."
                                   model)))
      (cond
        (qualified
         (values suffix prefixed))
        (exact
         (values model exact))
        (prefixed
         (provider/selection-error
          model prefix :reason ':unsupported-model
          :message             (format nil "Provider ~A does not serve model ~S." prefix suffix)))
        (t
         (values model nil))))))

(-> provider-model-selection-id (string provider-registration) string)
(defun provider-model-selection-id (model registration)
  "Return a provider-qualified selection, preserving legacy namespaced catalog IDs."
  (let ((prefix (format nil "~A/" (provider-registration-name registration))))
    (if (and (uiop:string-prefix-p prefix model)
             (null (provider/registration-model registration (subseq model (length prefix)))))
        model
        (concatenate 'string prefix model))))

(-> configuration-model-selection-id (configuration) (option string))
(defun configuration-model-selection-id (configuration)
  "Return the provider-qualified display ID for the model in CONFIGURATION.

Return NIL if no model is selected."
  (let ((registration (configuration-model-registration configuration))
        (model        (config :model configuration)))
    (if registration (provider-model-selection-id model registration) model)))

(-> configuration-model-registration (configuration) (option provider-registration))
(defun configuration-model-registration (configuration)
  "Resolve CONFIGURATION's selected provider without discarding its identity."
  (let ((provider (config :model-provider configuration)))
    (nth-value 1 (provider-resolve-model
                  (config :model configuration)
                  :provider (and (non-empty-string-p provider) provider)))))

(-> configuration-model-provider-name (configuration) (option string))
(defun configuration-model-provider-name (configuration)
  "Return the selected provider name, including legacy bare-model resolution."
  (let ((registration (configuration-model-registration configuration)))
    (and registration (provider-registration-name registration))))

(-> provider-model-selections (&key (:provider (option string))) list)
(defun provider-model-selections (&key provider)
  "Return every model as a qualified ID, optionally restricted to PROVIDER."
  (let ((registrations
          (if provider
              (list (or (provider-registration-find (provider/canonical-name provider))
                        (provider/selection-error
                         "" provider :reason ':unknown-provider
                         :message            (format nil "Unknown provider ~S." provider))))
              (provider-registrations))))
    (loop for registration in registrations
          append (loop for metadata in (provider-registration-models registration)
                       collect (provider-model-selection-id
                                (provider-model-name metadata) registration)))))

(-> provider-registration-for-model (string) (option provider-registration))
(defun provider-registration-for-model (model)
  "Return the provider for a bare or provider-qualified MODEL selection."
  (nth-value 1 (provider-resolve-model model)))

(-> provider/resolve-model-metadata
    (string &key (:provider (option string)))
    (values string (option provider-registration)))
(defun provider/resolve-model-metadata (model &key provider)
  "Resolve metadata without requiring a populated model catalog.

Concrete adapters and deferred configurations may name models before discovery.
Keep selection validation in PROVIDER-RESOLVE-MODEL; metadata callers use their
normal defaults when no exact model metadata exists. Ambiguous selections and
contradictory provider prefixes still signal their selection errors. An empty
PROVIDER means that no provider is selected."
  (let ((provider (when (non-empty-string-p provider) provider)))
    (handler-case (provider-resolve-model model :provider provider)
      (model-selection-error (condition)
        (unless (member (model-selection-error-reason condition)
                        '(:unsupported-model :unknown-provider))
          (error condition))
        (let* ((slash        (position #\/ model))
               (name         (or provider (and slash (subseq model 0 slash))))
               (registration (and name
                                  (provider-registration-find
                                   (provider/canonical-name name)))))
          (values model registration))))))

(-> provider-model-for (string &key (:provider (option string))) (option provider-model))
(defun provider-model-for (model &key provider)
  "Return available metadata for MODEL without validating catalog membership."
  (multiple-value-bind (identifier registration)
      (provider/resolve-model-metadata model :provider provider)
    (and registration (provider/registration-model registration identifier))))

(-> provider-model-identifiers () list)
(defun provider-model-identifiers ()
  "Return unique model identifiers exposed by effective providers."
  (provider-registry-model-identifiers *provider-registry*))

(-> provider-model-family (string &key (:provider (option string))) (option keyword))
(defun provider-model-family (model &key provider)
  "Return MODEL's selected provider family, even before model discovery."
  (let ((registration (nth-value 1 (provider/resolve-model-metadata model :provider provider))))
    (and registration (provider-registration-family registration))))

(-> provider-model-endpoint (string &key (:provider (option string))) (option string))
(defun provider-model-endpoint (model &key provider)
  "Return MODEL's selected provider endpoint, even before model discovery."
  (let ((registration (nth-value 1 (provider/resolve-model-metadata model :provider provider))))
    (and registration (provider-registration-endpoint registration))))

(-> provider-model-context-window-for (string &key (:provider (option string))) (option integer))
(defun provider-model-context-window-for (model &key provider)
  "Return MODEL's context window from the selected provider."
  (let ((metadata (provider-model-for model :provider provider)))
    (and metadata (provider-model-context-window metadata))))

(-> provider-model-output-limit-for (string &key (:provider (option string))) (option (integer 1)))
(defun provider-model-output-limit-for (model &key provider)
  "Return the output limit of MODEL from the selected provider, or NIL if it is unknown."
  (let ((metadata (provider-model-for model :provider provider)))
    (and metadata (provider-model-output-limit metadata))))

(-> provider-model-reasoning-efforts-for (string &key (:provider (option string))) (option list))
(defun provider-model-reasoning-efforts-for (model &key provider)
  "Return MODEL's reasoning efforts from the selected provider."
  (let ((metadata (provider-model-for model :provider provider)))
    (and metadata (copy-list (provider-model-reasoning-efforts metadata)))))

(-> provider-model-provider-name (string) (option string))
(defun provider-model-provider-name (model)
  "Return the display name of the provider serving MODEL, when known."
  (let ((registration (provider-registration-for-model model)))
    (and registration (provider-registration-name registration))))


;;;; -- Registry State --

(-> provider/record-registration (string registration-source-designator) null)
(defun provider/record-registration (name source)
  "Record SOURCE as the supplier of NAME's provider registry layer."
  (setf (gethash (cons (provider/canonical-name name)
                       (registration-source-layer source))
                 *provider-registration-provenance*)
        source)
  nil)

(-> provider/forget-registration (string registration-source-designator) null)
(defun provider/forget-registration (name source)
  "Forget NAME's provider registry layer when SOURCE supplied it."
  (let* ((source (registration-source-coerce source))
         (key    (cons (provider/canonical-name name)
                       (registration-source-layer source))))
    (when (eq (gethash key *provider-registration-provenance*) source)
      (remhash key *provider-registration-provenance*)))
  nil)

(-> provider/forget-registration-layer (keyword) null)
(defun provider/forget-registration-layer (layer)
  "Forget every provider registry layer attributed to LAYER."
  (let ((keys nil))
    (maphash (lambda (key source)
               (declare (ignore source))
               (when (eq (rest key) layer)
                 (push key keys)))
             *provider-registration-provenance*)
    (dolist (key keys)
      (remhash key *provider-registration-provenance*)))
  nil)

(-> provider/remove-registration-source (registration-source-designator) null)
(defun provider/remove-registration-source (source)
  "Remove all provider registrations supplied by SOURCE."
  (let* ((source (registration-source-coerce source))
         (layer  (registration-source-layer source)))
    (if (registration-source-plugin-p source)
        (let ((names nil))
          (maphash (lambda (key recorded)
                     (when (and (eq layer (rest key)) (eq source recorded))
                       (push (first key) names)))
                   *provider-registration-provenance*)
          (dolist (name names)
            (provider-registry-unregister *provider-registry* name :source layer)
            (remhash (cons name layer) *provider-registration-provenance*)))
        (progn
          (provider-registry-remove-source *provider-registry* layer)
          (provider/forget-registration-layer layer))))
  nil)

(-> provider/copy-provenance (hash-table) list)
(defun provider/copy-provenance (provenance)
  "Return a detached, deterministic alist of the provider registration provenance."
  (let (entries)
    (maphash (lambda (key source)
               (push (cons key source) entries))
             provenance)
    (sort entries
          (lambda (left right)
            (let ((left-key  (first left))
                  (right-key (first right)))
              (or (string< (first left-key) (first right-key))
                  (and (string= (first left-key) (first right-key))
                       (string< (symbol-name (rest left-key))
                                (symbol-name (rest right-key))))))))))

(-> provider/registry-snapshot () list)
(defun provider/registry-snapshot ()
  "Return an exact snapshot of provider registration layers and model state."
  (list :registry   (provider-registry-snapshot *provider-registry*)
        :provenance (provider/copy-provenance *provider-registration-provenance*)))

(-> provider/registry-restore (list) null)
(defun provider/registry-restore (snapshot)
  "Restore provider registration layers and model state from SNAPSHOT."
  (unless (and (proper-list-p snapshot)
               (getf snapshot :registry)
               (proper-list-p (getf snapshot :provenance)))
    (error 'configuration-error
           :message "A provider registry snapshot is invalid."))
  (provider-registry-restore *provider-registry* (getf snapshot :registry))
  (let ((provenance (getf snapshot :provenance)))
    (clrhash *provider-registration-provenance*)
    (dolist (entry provenance)
      (setf (gethash (first entry) *provider-registration-provenance*)
            (rest entry))))
  nil)
