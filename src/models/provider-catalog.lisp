(in-package #:autolith)

;;;; -- Provider Models from models.dev --

(defparameter *provider-catalog-sources*
  '(("chatgpt" "openai" "")
    ("grok" "xai" "")
    ("anthropic" "anthropic" "")
    ("opencode-go" "opencode-go" "opencode/")
    ("opencode-zen" "opencode" "opencode-zen/")
    ("openrouter" "openrouter" "openrouter/")
    ("mistral" "mistral" ""))
  "Built-in transport names, public catalog keys and user-visible model prefixes.
Account-specific Copilot routing and providers absent from models.dev retain discovery.")

(defvar *provider-catalog-loaded* nil
  "The last catalog that PROVIDER-CATALOG-LOAD read, as (PATH IDENTITY CATALOG).")

(defvar *provider-catalog-lock* (bt:make-lock "provider catalog")
  "The lock that guards *PROVIDER-CATALOG-LOADED*.")

(defclass provider-catalog-context ()
  ()
  (:documentation "An explicit model-refresh request, independent of telemetry consent."))

(defmethod model-catalog-context-active-p ((context provider-catalog-context))
  "Authorize the synchronous user-requested catalog operation."
  (declare (ignore context))
  t)

(defmethod model-catalog-context-fetch ((context provider-catalog-context) source)
  "Fetch SOURCE without provider credentials."
  (declare (ignore context))
  (model-catalog--worker-fetch source))

(-> provider-catalog--source (provider-registration) list)
(defun provider-catalog--source (registration)
  "Resolve a built-in public source without overriding extensions or custom endpoints."
  (when (and (eq (provider-registration-source registration) ':builtin)
             (let ((resolver (provider-registration-model-discovery-endpoint-resolver registration)))
               (or (null resolver)
                   (equal (funcall resolver)
                          (provider-registration-model-discovery-endpoint registration)))))
    (assoc (provider-registration-name registration) *provider-catalog-sources* :test #'string=)))

(-> provider-catalog--efforts (hash-table) list)
(defun provider-catalog--efforts (record)
  "Return advertised effort choices, or the protocol default for reasoning models."
  (let ((options (json-get record "reasoning_options")))
    (or (when (vectorp options)
          (loop for option across options
                when (and (hash-table-p option) (equal (json-get option "type") "effort"))
                  return (let ((values (json-get option "values")))
                           (unless (and (vectorp values) (plusp (length values))
                                        (every #'non-empty-string-p values))
                             (model-catalog--reject "invalid reasoning efforts"))
                           (coerce values 'list))))
        (if (json-true-p (json-get record "reasoning"))
            (copy-list *supported-reasoning-efforts*)
            (list "none")))))

(-> provider-catalog--models
    (model-catalog list &key (:allowed-models (option list)) (:subscription-p boolean)) list)
(defun provider-catalog--models (catalog source &key allowed-models subscription-p)
  "Project tool-capable text models to registry metadata, keeping exact wire IDs."
  (destructuring-bind (name key prefix) source
    (declare (ignore name))
    (let* ((providers (model-catalog-providers catalog))
           (provider  (and providers (gethash key providers)))
           (models    (and provider (json-get provider "models")))
           (result    nil))
      (unless (hash-table-p models) (model-catalog--reject "provider absent"))
      (maphash
       (lambda (identifier record)
         (let ((output (json-get (json-get record "modalities") "output"))
               (window (json-get (json-get record "limit") "context")))
           (when (and (or (null allowed-models) (member identifier allowed-models :test #'string=))
                      (json-true-p (json-get record "tool_call"))
                      (vectorp output) (find "text" output :test #'equal)
                      (not (equal (json-get record "status") "deprecated")))
             (unless (typep window '(integer 1))
               (model-catalog--reject "invalid context window"))
             (let ((description (or (json-get record "description") (json-get record "name"))))
               (unless (or (null description) (stringp description))
                 (model-catalog--reject "invalid model description"))
               (push (list :name              (concatenate 'string prefix identifier)
                           :description       description
                           :context-window    window
                           :reasoning-efforts (unless subscription-p (provider-catalog--efforts record)))
                     result)))))
       models)
      (unless (or result subscription-p) (model-catalog--reject "no usable provider models"))
      (sort result #'string< :key (lambda (spec) (getf spec :name))))))

(-> provider-catalog--codex-models (model-catalog list list) list)
(defun provider-catalog--codex-models (catalog source models)
  "Add public descriptions and context windows to matching subscription MODELS."
  (let ((public (provider-catalog--models
                 catalog source :allowed-models (mapcar #'provider-model-name models)
                                :subscription-p t)))
    (loop for model in models
          for name = (provider-model-name model)
          for match = (find name public :key (lambda (entry) (getf entry :name)) :test #'equal)
          collect (list :name              name
                        :description       (or (getf match :description) (provider-model-description model))
                        :context-window    (or (getf match :context-window) (provider-model-context-window model))
                        :reasoning-efforts (provider-model-reasoning-efforts model)))))

(-> provider-catalog--install (model-catalog provider-registration) null)
(defun provider-catalog--install (catalog registration)
  "Install public model metadata for the built-in transport in REGISTRATION."
  (when-let ((source (provider-catalog--source registration)))
    (let* ((name    (first source))
           (current (provider-registration-models registration))
           (models  (if (equal name "chatgpt")
                        (provider-catalog--codex-models catalog source current)
                        (provider-catalog--models
                         catalog source :allowed-models (when (equal name "grok")
                                                          (mapcar #'provider-model-name current))))))
      (register-provider
       (provider-registration-name registration)
       :description              (provider-registration-description registration)
       :family                   (provider-registration-family registration)
       :models                   models
       :factory                  (provider-registration-factory registration)
       :authenticator            (provider-registration-authenticator registration)
       :protocol                 (provider-registration-protocol registration)
       :endpoint                 (provider-registration-endpoint registration)
       :model-discovery          (provider-registration-model-discovery registration)
       :model-discovery-endpoint (provider-registration-model-discovery-endpoint registration)
       :model-discovery-endpoint-resolver
       (provider-registration-model-discovery-endpoint-resolver registration)
       :source                   ':builtin)))
  nil)

(-> provider-catalog-load (configuration) model-catalog)
(defun provider-catalog-load (configuration)
  "Load shared last-good public metadata locally, without starting network work or timers.
Return the catalog of the previous call while its cache file is unchanged."
  (let* ((catalog  (model-catalog-create
                    :cache-root         (config :cache-root configuration)
                    :retained-providers (mapcar #'second *provider-catalog-sources*)))
         (path     (namestring (model-catalog--path catalog)))
         (identity (provider-catalog--file-identity path)))
    (bt:with-lock-held (*provider-catalog-lock*)
      (destructuring-bind (&optional loaded-path loaded-identity loaded-catalog)
          *provider-catalog-loaded*
        (if (and identity (equal path loaded-path) (equal identity loaded-identity))
            loaded-catalog
            (progn
              (model-catalog--load catalog)
              (setf *provider-catalog-loaded* (list path identity catalog))
              catalog))))))

(-> provider-catalog--file-identity (string) list)
(defun provider-catalog--file-identity (path)
  "Return the write date and size of the cache file at PATH, or NIL if it is absent."
  ; mallet:suppress no-ignore-errors -- an absent or unreadable cache has no identity
  (ignore-errors
    (with-open-file (stream path :element-type '(unsigned-byte 8))
      (list (file-write-date path) (file-length stream)))))

(-> provider-catalog-refresh (model-catalog) null)
(defun provider-catalog-refresh (catalog)
  "Refresh once on explicit model discovery; failures preserve the last-good snapshot."
  (model-catalog--refresh catalog (make-instance 'provider-catalog-context)
                          *model-catalog-fetch-function*)
  ;; The refresh publishes the cache file from which CATALOG already holds the data.
  (bt:with-lock-held (*provider-catalog-lock*)
    (destructuring-bind (&optional path identity loaded) *provider-catalog-loaded*
      (declare (ignore identity))
      (when (eq loaded catalog)
        (setf *provider-catalog-loaded*
              (list path (provider-catalog--file-identity path) catalog)))))
  nil)
