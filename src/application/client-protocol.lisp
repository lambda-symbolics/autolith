(in-package #:autolith)

(defparameter *application-client-methods*
  '((:state () ())
    (:settings () ())
    (:models () ())
    (:set-setting (:name :value) (:revision) t)
    (:operations () ())
    (:complete (:input) (:cursor :kind :offset))
    (:input-complete-type (:input) ())
    (:invoke () (:operation :arguments :input :subscription-id) t)
    (:jobs () (:cursor :limit))
    (:job (:job-id) ())
    (:job-transcript (:job-id) (:output :offset :before :limit))
    (:job-cancel (:job-id) () t)
    (:resource (:uri) (:start-line :line-count :byte-offset :byte-count :revision))
    (:upload (:content) (:name :mime :resource-id :offset :more-p) t))
  "Application method declarations, including required fields, optional fields and mutation flags.")

(defparameter *application-client-wire-keywords*
  (append
   '(:workspace :title :provider :model :effort :permission-mode :permission-modes
     :keybinds :default :terminal-theme :compacting-p :completion-revision
     :inbox-unread :fast-mode-p :git-branch :session-id :worked-seconds :compaction-limit :preview
     :ask :auto :sandboxed :full-access :sandbox :full :turn-state :idle :cancelling
     :running :usage :input :output :cached :context-used :context-limit :context-measured-p
     :live-job-count :goal :objective :mission :created-at :continuations :active :paused
     :verified :blocked :exhausted :failed :complete :cancelled :plan :explanation :updated-at
     :steps :text :pending :doing :done :pending-input :queued :steering :applying
     :activities :interactions :child :working :job :items :name :label :documentation
     :index :duration-ms :activity-age-ms :agent :assignment :request-count :current-tool
     :current-tool-duration-ms :recent-tools :judgments :elapsed-ms
     :group :options :value :source :scope :adjustable-p :reason :revision :type :state
     :credential-stored-p :recently-verified-p :context-window :id :kind :description
     :argument-schema :admitted-p :argument-hint :help :choices :aliases :list :any
     :object :array :null :command :tool :lisp :empty :message :complete-p :primary :argument
     :path :mention :parent-id :role :elapsed-seconds :artifacts :activity :conversation
     :result :shell-logs :next-cursor :structured :total :next-offset :accepted :aborted
     :completed :descendant-ids :encoding :mime :content :window :lines :bytes :uri
     :total-lines :start-line :line-count :next-line :truncated-p :byte-offset :byte-count
     :total-bytes :next-byte-offset :resource-id :size :accepts-empty-p :operation :records
     :more-p :offset :active-submission-id :entries :submission-id :status
     :start :stop :clear :reload :refresh :scheduled :starting :stopping :finished :turn-sequence)
   (loop for setting in (settings-list)
         when (setting-visible-p setting)
           collect (setting-name setting)))
  "Wire keywords for application records and public setting names.")

;;;; -- Portable Client Values --

(define-condition application-client-unavailable (error)
  ((reason :initarg :reason :reader application-client-unavailable-reason
           :documentation "Why the requested operation or resource is unavailable."))
  (:report (lambda (condition stream)
             (write-string (application-client-unavailable-reason condition) stream)))
  (:documentation "The requested headless operation or resource is unavailable."))

(define-condition application-client-invalid-argument (autolith-error) ()
  (:documentation "A client argument has an invalid data representation."))

(-> application-client--json-data (t) t)
(defun application-client--json-data (value)
  "Project JSON objects and arrays into tagged native values."
  (portable-value-map
   value
   (lambda (item child)
     (flet ((member-value (member)
              "Project a JSON member and retain an explicit null marker."
              (let ((projected (funcall child member)))
                (if (null member) ':null projected))))
       (typecase item
         (hash-table
          (cons :object (loop for key being the hash-keys of item using (hash-value member)
                              collect (list (if (stringp key)
                                                (funcall child key)
                                                (error 'application-client-unavailable
                                                       :reason "JSON object keys must be strings."))
                                            (member-value member)))))
         (string
          item)
         (vector
          (cons :array (map 'list #'member-value item)))
         (null
          ':null)
         (t
          (unless (json-false-p item) item)))))
   :containers-p t :proper-lists-p t
   :maximum-depth 32 :maximum-nodes 16384 :list-node-policy ':container))

(-> application-client--structured-data-p (t) boolean)
(defun application-client--structured-data-p (value)
  "Return true for a tagged structured object or array."
  (and (consp value) (not (null (member (first value) '(:object :array))))))

(-> application-client--structured-value (t) t)
(defun application-client--structured-value (value)
  "Decode the wire representation or reject a malformed structured argument."
  (handler-case (cl-llm-provider-api:output-sexp->json value)
    (error ()
      (error 'application-client-invalid-argument :message "Invalid structured argument."))))

(-> application-client--command-value (t) t)
(defun application-client--command-value (value)
  "Convert tagged native arguments to the objects used by command handlers."
  (cond
    ((eq value ':null)
     nil)
    ((application-client--structured-data-p value)
     (application-client--structured-value value))
    (t
     value)))


;;;; -- Application Dispatch --

(-> application-client--validate-fields (keyword list) null)
(defun application-client--validate-fields (method fields)
  "Check the types of known fields in FIELDS and the length of :INPUT."
  (loop for (name value) on fields by #'cddr
        for type = (case name
                     ((:operation :job-id :uri :name :operation-id :subscription-id :resource-id)
                      'non-empty-string)
                     ((:input :content)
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
                      '(member nil :operation :path :mention))
                     (:more-p
                      'boolean)
                     (:output
                      '(member :text :structured))
                     (otherwise
                      t))
        unless (and (typep value type)
                    (or (not (eq name ':input)) (<= (length value) 65536)))
          do (world-mux-reject ':invalid-arguments
                               (format nil "Invalid ~A field for ~A." name method)))
  nil)

(-> application-client-dispatch
    (application keyword list &key (:channel-id (option string)) (:interactions list)
                                   (:upload-store t) (:admit-function (option function))) t)
(defun application-client-dispatch (application method fields &key channel-id interactions upload-store admit-function)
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
          (:models
           (application-client-models application))
          (:set-setting
           (apply #'application-client-set-setting application arguments))
          (:operations
           (application-client-operations application))
          (:complete
           (apply #'application-client-complete application arguments))
          (:input-complete-type
           (application-client-input-complete-type application (getf arguments :input)))
          (:invoke
           (apply #'application-client-invoke application :admit-function admit-function arguments))
          (:jobs
           (apply #'application-client-jobs application arguments))
          (:job
           (apply #'application-client-job application arguments))
          (:job-transcript
           (apply #'application-client-job-transcript application arguments))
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
