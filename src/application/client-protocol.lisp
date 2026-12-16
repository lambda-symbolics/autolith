(in-package #:autolith)

(defparameter *application-client-methods*
  '((:state () () nil (:lane :query :input-required-p nil))
    (:settings () () nil (:lane :query :input-required-p nil))
    (:models () () nil (:lane :query :input-required-p nil))
    (:interaction-detail (:interaction-id :revision) (:offset :limit :field-index :entry-only-p) nil
                         (:lane :query :input-required-p nil))
    (:facts () (:scope :query :offset :limit) nil (:lane :query :input-required-p nil))
    (:fact-get (:fact-id) () nil (:lane :query :input-required-p nil))
    (:fact-save () (:fact-id :revision :scope :title :tags :content) t)
    (:fact-forget (:fact-id :revision) () t)
    (:set-setting (:name :value) (:revision) t)
    (:operations () (:topic) nil (:lane :query :input-required-p nil))
    (:complete (:kind :query) (:limit) nil (:lane :query :input-required-p nil))
    (:invoke () (:operation :arguments :input :subscription-id) t)
    (:jobs () (:cursor :limit) nil (:lane :query :input-required-p nil))
    (:job (:job-id) () nil (:lane :query :input-required-p nil))
    (:job-transcript (:job-id) (:output :offset :before :limit) nil (:lane :query :input-required-p nil))
    (:job-cancel (:job-id) () t (:lane :control :server-control-p t :ledger-control-p t))
    (:resource (:uri) (:start-line :line-count :byte-offset :byte-count :revision) nil (:lane :query :input-required-p nil))
    (:upload (:content) (:name :mime :resource-id :offset :more-p) t (:sensitive-p t)))
  "Application method declarations in the same format as *WORLD-MUX-WORLD-METHODS*.")

;;;; -- Portable Client Values --

(define-condition application-client-unavailable (error)
  ((reason :initarg :reason :reader application-client-unavailable-reason
           :documentation "Why the requested operation or resource is unavailable."))
  (:report (lambda (condition stream)
             (write-string (application-client-unavailable-reason condition) stream)))
  (:documentation "The requested headless operation or resource is unavailable."))

(define-condition application-client-invalid-argument (autolith-error) ()
  (:documentation "A client argument has an invalid data representation."))

(-> application-client--json-scalar (t) t)
(defun application-client--json-scalar (value)
  "Encode standalone JSON null and false with the native scalar conventions."
  (cond
    ((null value)
     ':null)
    ((json-false-p value)
     nil)
    (t
     value)))

(-> application-client--json-data (t &key (:owned-p boolean)) t)
(defun application-client--json-data (value &key owned-p)
  "Return native JSON values within physical traversal bounds. Normalize owned collections in place."
  (application-client--json-scalar
   (portable-value-map
    value
    (lambda (item child)
      (cond
        ((or (null item) (eq item ':null))
         nil)
        ((or (eq item t) (json-false-p item))
         item)
        ((stringp item)
         (when (> (length item) (world-frame--octet-limit))
           (world-frame--fail ':size))
         (if owned-p item (copy-seq item)))
        ((hash-table-p item)
         (let* ((reuse-p (and owned-p (eq (hash-table-test item) 'equal)))
                (object  (if reuse-p item (make-hash-table :test #'equal))))
           (maphash (lambda (key member)
                      (unless (and (stringp key) (or reuse-p (not (nth-value 1 (gethash key object)))))
                        (error 'application-client-invalid-argument :message "JSON object keys must be unique strings."))
                      (setf (gethash (funcall child key) object) (funcall child member)))
                    item)
           object))
        ((vectorp item)
         (if owned-p
             (progn
               (dotimes (index (length item))
                 (setf (aref item index) (funcall child (aref item index))))
               item)
             (map 'vector child item)))
        ((or (and (integerp item) (<= (integer-length item) 256))
             (and (floatp item) (world-frame--finite-float-p item)))
         item)
        (t
         (error 'application-client-invalid-argument :message "The value has no JSON representation."))))
    :containers-p t :proper-lists-p t
    :list             (lambda (items)
                        (declare (ignore items))
                        (error 'application-client-invalid-argument :message "JSON collections must be hashes or vectors."))
    :maximum-depth *world-frame-depth-limit* :maximum-nodes *world-frame-value-limit*
    :list-node-policy ':container)))

(-> application-client--command-value (t) t)
(defun application-client--command-value (value)
  "Return native command values with the scalar null marker decoded."
  (if (eq value ':null) nil value))


;;;; -- Application Dispatch --

(-> application-client--validate-fields (keyword list) null)
(defun application-client--validate-fields (method fields)
  "Check the declared fields of METHOD and common routing metadata in FIELDS."
  (let* ((declaration  (assoc method *application-client-methods*))
         (known-fields (append '(:operation-id :subscription-id)
                               (second declaration) (third declaration))))
    (loop for (name value) on fields by #'cddr
          for type = (case name
                       ((:operation :job-id :uri :name :operation-id :subscription-id :resource-id :fact-id :interaction-id)
                        'non-empty-string)
                       (:title
                        '(option string))
                       (:scope
                        (if (eq method ':facts) '(member :all :workspace :global :personal) 'fact-scope))
                       (:tags
                        '(satisfies proper-list-p))
                       ((:input :query :topic)
                        'string)
                       (:content
                        (if (eq method ':fact-save) '(option string) 'string))
                       (:revision
                        (if (eq method ':interaction-detail) '(integer 1) '(option string)))
                       (:mime
                        '(option non-empty-string))
                       (:entry-only-p
                        'boolean)
                       (:field-index
                        '(integer 0))
                       ((:cursor :limit :offset :start-line :line-count :byte-offset :byte-count)
                        (if (eq method ':facts) 'integer '(option integer)))
                       ((:arguments :before)
                        '(satisfies proper-list-p))
                       (:kind
                        'keyword)
                       (:more-p
                        'boolean)
                       (:output
                        '(member :text :structured))
                       (otherwise
                        t))
          when (and (member name known-fields) (not (typep value type)))
            do (world-mux-reject ':invalid-arguments
                                 (format nil "Invalid ~A field for ~A." name method))))
  nil)

(-> application-client-auth-providers (application) list)
(defun application-client-auth-providers (application)
  "Return the active provider and registered sign-in choices without opening credential stores."
  (list :current (configuration-model-provider-name (application-configuration application))
        :items   (loop for registration in (provider-registrations)
                       for name = (provider-registration-name registration)
                       for methods = (provider-registration-sign-in-methods registration)
                       for provider = (when (member ':api-key methods)
                                        (provider-authentication-provider (application-configuration application) name))
                       for manager = (when provider (provider-credential-manager provider))
                       collect (list :name        name
                                     :description (provider-registration-description registration)
                                     :methods     methods
                                     :label       (when provider
                                                    (if (provider-registration-authenticator registration)
                                                        (provider-account-label provider)
                                                        (credential-manager-provider-label manager)))
                                     :note        (when (and (typep manager 'api-key-credential-manager)
                                                             (not (provider-registration-authenticator registration)))
                                                    (api-key-login-note manager))))))

(-> application-client--authenticate (application string &key (:key (option string)) (:method (option keyword)) (:challenge (option function))) list)
(defun application-client--authenticate (application name &key key method challenge)
  "Authenticate NAME privately and return the provider and default model on success."
  (let* ((configuration (application-configuration application))
         (input         (make-string-input-stream ""))
         (output        (make-broadcast-stream))
         (io            (make-two-way-stream input output))
         (*standard-input*  input)
         (*standard-output* output)
         (*error-output*    output)
         (*trace-output*    output)
         (*terminal-io*     io)
         (*query-io*        io)
         (*debug-io*        io)
         (*provider-authentication-read-key-function* (constantly key))
         (*provider-authentication-challenge-function* challenge))
    (handler-case
        (let ((provider (provider-authentication-provider
                         configuration name :reasoning-summaries-p (application-reasoning-traces-p application))))
          (provider-authenticate-with-method provider method :stream output :open-browser-p nil)
          (let ((model (provider-authenticated-model configuration provider)))
            (when model
              (application-set-model application model :provider name))
            (list :status ':authenticated :provider name :model model)))
      (error ()
        (list :status ':failed)))))

(-> client-sign-in--wait (&key (:hub client-hub) (:attempt client-sign-in) (:challenge list)
                              (:wait function) (:exit symbol)) t)
(defun client-sign-in--wait (&key hub attempt challenge wait exit)
  "Publish CHALLENGE privately. Resolve cancellation before returning the values of WAIT."
  (sb-sys:without-interrupts
    (let ((target    (current-thread))
          (waiting-p t))
      (unwind-protect
           (progn
             (with-lock-held ((client-hub-lock hub))
               (unless (member (client-sign-in-route attempt) (client-hub-routes hub))
                 (throw exit (list :status ':cancelled)))
               (setf (client-sign-in-challenge attempt) challenge
                     (client-sign-in-cancel attempt)
                     (lambda ()
                       (interrupt-thread target (lambda ()
                                                  (when waiting-p
                                                    (throw exit (list :status ':cancelled)))))))
               (condition-notify (client-sign-in-ready attempt)))
             (sb-sys:with-local-interrupts (funcall wait)))
        (setf waiting-p nil)
        (with-lock-held ((client-hub-lock hub))
          (setf (client-sign-in-cancel attempt) nil)
          (when (client-sign-in-result attempt)
            (throw exit (client-sign-in-result attempt))))))))

(-> client-sign-in--run (&key (:application application) (:attempt client-sign-in) (:name string)
                             (:method (option keyword))) null)
(defun client-sign-in--run (&key application attempt name method)
  "Authenticate NAME and wake the caller even if the provider fails before a challenge."
  (let* ((*active-application*        application)
         (*configuration*             (application-configuration application))
         (*default-pathname-defaults* (config :working-directory *configuration*))
         (hub                         (application-client-hub application))
         (exit                        (gensym))
         (result                      nil))
    (unwind-protect
         (setf result
               (catch exit
                 (application-client--authenticate
                  application name :method method
                  :challenge (lambda (challenge wait)
                               (client-sign-in--wait :hub hub :attempt attempt :challenge challenge
                                                     :wait wait :exit exit)))))
      (with-lock-held ((client-hub-lock hub))
        (setf (client-sign-in-result attempt) (or result (list :status ':failed)))
        (condition-notify (client-sign-in-ready attempt)))))
  nil)

(-> application-client-auth-start (application t t) list)
(defun application-client-auth-start (application name method)
  "Return a private challenge or the immediate result of signing in to NAME."
  (let* ((registration (and (non-empty-string-p name) (provider-registration-find name)))
         (hub          (application-client-hub application))
         (attempt      (make-client-sign-in :route *application-client-route*))
         (identifier   (make-identifier)))
    (unless (and registration (not (eq method ':api-key))
                 (member method (provider-registration-sign-in-methods registration)))
      (world-mux-reject ':invalid-arguments "Select a supported sign-in method."))
    (with-lock-held ((client-hub-lock hub))
      (unless (member *application-client-route* (client-hub-routes hub))
        (world-mux-reject ':conflict "The sign-in subscription has closed."))
      (make-thread
       (lambda ()
         (client-sign-in--run :application application :attempt attempt
                              :name (provider-registration-name registration)
                              :method (when (eq (provider-registration-family registration) ':codex) method)))
       :name "Autolith provider sign-in")
      (setf (gethash identifier (client-hub-sign-ins hub)) attempt)
      (loop until (or (client-sign-in-challenge attempt) (client-sign-in-result attempt))
            do (condition-wait (client-sign-in-ready attempt) (client-hub-lock hub)))
      (cond
        ((client-sign-in-result attempt)
         (remhash identifier (client-hub-sign-ins hub))
         (client-sign-in-result attempt))
        (t
         (list* :status ':pending :auth-id identifier (client-sign-in-challenge attempt)))))))

(-> application-client-auth-status (application t &key (:cancel-p boolean)) list)
(defun application-client-auth-status (application identifier &key cancel-p)
  "Return the status to the initiating subscription and retire a completed attempt."
  (let ((hub (application-client-hub application)))
    (with-lock-held ((client-hub-lock hub))
      (let ((attempt (gethash identifier (client-hub-sign-ins hub))))
        (unless (and attempt (eq *application-client-route* (client-sign-in-route attempt)))
          (world-mux-reject ':not-found "No such sign-in on this subscription."))
        (when cancel-p
          (client-sign-in--cancel-locked attempt))
        (when (client-sign-in-result attempt)
          (remhash identifier (client-hub-sign-ins hub)))
        (or (client-sign-in-result attempt) (list :status ':pending))))))
(-> application-client-auth-set-key (application t t) list)
(defun application-client-auth-set-key (application name key)
  "Supply KEY only to a registered API key provider."
  (let ((registration (and (non-empty-string-p name) (provider-registration-find name))))
    (unless (and registration (member ':api-key (provider-registration-sign-in-methods registration))
                 (non-empty-string-p key))
      (world-mux-reject ':invalid-arguments "Choose an API key provider and supply a key."))
    (application-client--authenticate application (provider-registration-name registration) :key key)))
(-> application-client-dispatch
    (application keyword list &key (:channel-id (option string)) (:interactions list)
                                  (:upload-store t) (:admit-function (option function))
                                  (:request-id (option (integer 1 #xffffffffffffffff)))) t)
(defun application-client-dispatch
    (application method fields &key channel-id interactions upload-store admit-function request-id)
  "Return the result of an admitted semantic channel method."
  (application-client--validate-fields method fields)
  (let* ((*active-application*        application)
         (*configuration*             (application-configuration application))
         (*default-pathname-defaults* (config :working-directory *configuration*))
         (arguments                   (copy-list fields)))
    (remf arguments :operation-id)
    (remf arguments :subscription-id)
    (handler-case
        (case method
          (:state
           (application-client-state application :interactions  interactions
                                                 :queue (application-client-pending-input application)))
          (:settings
           (application-client-settings application))
          (:auth-providers
           (application-client-auth-providers application))
          (:auth-set-key
           (application-client-auth-set-key application (getf arguments :provider) (getf arguments :key)))
          (:auth-start
           (application-client-auth-start application (getf arguments :provider) (getf arguments :method)))
          ((:auth-status :auth-cancel)
           (application-client-auth-status application (getf arguments :auth-id) :cancel-p (eq method ':auth-cancel)))
          (:models
           (application-client-models application))
          (:interaction-detail
           (apply #'application-client-interaction-detail application arguments))
          (:set-setting
           (apply #'application-client-set-setting application arguments))
          (:facts
           (apply #'application-client-facts application :request-id request-id arguments))
          (:fact-get
           (apply #'application-client-fact-get application arguments))
          (:fact-save
           (apply #'application-client-fact-save application arguments))
          (:fact-forget
           (apply #'application-client-fact-forget application arguments))
          (:operations
           (let ((topic (getf arguments :topic)))
             (append (when topic
                       (list :help (application-operation-help application (unless (string= topic "") topic))))
                     (application-client-operations application))))
          (:complete
           (apply #'application-client-complete application arguments))
          (:invoke
           (apply #'application-client-invoke application :admit-function admit-function arguments))
          (:jobs
           (apply #'application-client-jobs application arguments))
          (:job
           (apply #'application-client-job application arguments))
          (:job-transcript
           (apply #'application-client-job-transcript application :request-id request-id arguments))
          (:job-cancel
           (apply #'application-client-job-cancel application arguments))
          (:resource
           (apply #'application-client-resource application arguments))
          (:upload
           (apply #'application-client-upload application upload-store channel-id arguments))
          (otherwise
           (world-mux-reject ':unsupported "This channel method is unavailable.")))
      (application-client-operation-busy ()
        (world-mux-reject ':busy "Another primary operation is active."))
      (application-client-operation-unavailable ()
        (world-mux-reject ':unsupported "This operation is unavailable on the channel."))
      (application-client-invalid-argument (condition)
        (world-mux-reject ':invalid-arguments (autolith-error-message condition)))
      (application-client-unavailable (condition)
        (world-mux-reject ':unsupported (application-client-unavailable-reason condition)))
      (application-turn-cancelled ()
        (world-mux-reject ':cancelled "The channel work was cancelled.")))))
