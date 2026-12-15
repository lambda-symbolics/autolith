(in-package #:autolith)

(defparameter *application-client-methods*
  '((:state () () nil (:lane :query :input-required-p nil))
    (:settings () () nil (:lane :query :input-required-p nil))
    (:models () () nil (:lane :query :input-required-p nil))
    (:set-setting (:name :value) (:revision) t)
    (:operations () () nil (:lane :query :input-required-p nil))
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
  "Check the types of known fields in FIELDS."
  (loop for (name value) on fields by #'cddr
        for type = (case name
                     ((:operation :job-id :uri :name :operation-id :subscription-id :resource-id)
                      'non-empty-string)
                     ((:input :content :query)
                      'string)
                     (:revision
                      '(option string))
                     (:mime
                      '(option non-empty-string))
                     ((:cursor :limit :offset :start-line :line-count :byte-offset :byte-count)
                      '(option integer))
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
        unless (typep value type)
          do (world-mux-reject ':invalid-arguments
                               (format nil "Invalid ~A field for ~A." name method)))
  nil)

(-> application-client-auth-providers (application) list)
(defun application-client-auth-providers (application)
  "Return the active provider and registered sign-in choices without opening credential stores."
  (list :current (configuration-model-provider-name (application-configuration application))
        :items   (loop for registration in (provider-registrations)
                       for name = (provider-registration-name registration)
                       collect (list :name        name
                                     :description (provider-registration-description registration)
                                     :methods     (provider-registration-sign-in-methods registration)))))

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
                                                 :pending-input (application-client-pending-input application)))
          (:settings
           (application-client-settings application))
          (:auth-providers
           (application-client-auth-providers application))
          (:auth-set-key
           (application-client-auth-set-key application (getf arguments :provider) (getf arguments :key)))
          (:models
           (application-client-models application))
          (:set-setting
           (apply #'application-client-set-setting application arguments))
          (:operations
           (application-client-operations application))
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
