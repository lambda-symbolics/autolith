(in-package #:autolith)

;;;; -- World Protocol --

(defvar *world-startup-record* nil
  "The validated detached-process handoff record active during startup.")

(define-condition world-terminal-error (image-daemon:daemon-error autolith-error)
  ()
  (:documentation "A failure opening or communicating with the world endpoint."))

(define-condition world-mux-request-error (autolith-error)
  ((code    :initarg       :code
            :reader        world-mux-request-error-code
            :documentation "The stable protocol error code.")
   (details :initarg       :details
            :initform      nil
            :reader        world-mux-request-error-details
            :documentation "Public recovery data, if supplied."))
  (:documentation "An acknowledged refusal of a world request."))

(define-condition world-mux-interrupted (autolith-error)
  ((identifier          :initarg       :identifier
                        :reader        world-mux-interrupted-identifier
                        :documentation "The interrupted request identifier.")
   (method              :initarg       :method
                        :reader        world-mux-interrupted-method
                        :documentation "The request method.")
   (operation-id        :initarg       :operation-id
                        :reader        world-mux-interrupted-operation-id
                        :documentation "The mutation identity to look up, if any.")
   (reconnect-id        :initarg       :reconnect-id
                        :reader        world-mux-interrupted-reconnect-id
                        :documentation "The planned checkpoint identity, if any.")
   (possibly-executed-p :initarg       :possibly-executed-p
                        :initform      t
                        :reader        world-mux-interrupted-possibly-executed-p
                        :documentation "False only when the request could not have executed."))
  (:documentation "A world request interrupted without a reply."))

(-> world-mux-reject (keyword string &optional t) nil)
(defun world-mux-reject (code message &optional details)
  "Refuse a request with a stable code and public recovery data."
  (error 'world-mux-request-error :code code :message message :details details))

(-> world-mux--error-outcome (world-mux-request-error) list)
(defun world-mux--error-outcome (condition)
  "Return the public wire outcome for CONDITION."
  (list :error (list :code    (world-mux-request-error-code condition)
                     :message (autolith-error-message condition)
                     :details (world-mux-request-error-details condition))))


;;;; -- Wire Vocabulary --

(defvar *application-client-methods* nil
  "Application method rows installed by the application service.")

(defvar *application-client-wire-keywords* nil
  "Literal application payload keywords admitted by the wire codec.")

(defvar *world-server-wire-keywords* nil
  "Literal host payload keywords admitted by the wire codec.")

(defvar *world-channel-wire-keywords* nil
  "Literal channel payload keywords admitted by the wire codec.")

(defvar *client-history-wire-keywords* nil
  "Literal history payload keywords admitted by the wire codec.")

(defvar *world-catalogue-wire-keywords* nil
  "Literal catalogue payload keywords admitted by the wire codec.")

(defparameter *world-mux-world-methods*
  '((:hello (:token :versions :capabilities) (:operation-scope :resume-token :client-pid))
    (:subscribe (:subscription-id :topics) (:channel-id :epoch :cursor :incarnation :evaluates-p :watches-p :approves-p))
    (:unsubscribe (:subscription-id) ())
    (:operation-status (:operation-id) ())
    (:open () (:directory :channel :permission-mode :pick-channel-p :launch :new-p
               :mcp-servers :inbox-p :latest-p :switch-p) t)
    (:status () ())
    (:close (:channel-id) () t)
    (:pause (:channel-id) () t)
    (:resume (:channel-id) () t)
    (:park (:channel-id) () t)
    (:detach (:channel-id) () t)
    (:tell (:text) (:channel-id :channel) t)
    (:catalogue () (:revision :topology-revision :offset :limit :status-only-p :details-p :runtime-p))
    (:resolve () (:participant-id :designator :channel-id))
    (:quiesce () (:channels) t)
    (:changed (:domains) (:channel-id))
    (:history (:channel-id) (:before :after :through-record-sequence :limit))
    (:wake-channel (:channel-id) ())
    (:person-unread () ())
    (:stop () () t)
    (:checkpoint () (:channel-id) t))
  "A list of world and session methods. Each entry specifies required fields,
optional fields, and whether the method can change state.")

(defparameter *world-mux-channel-methods*
  '((:submit (:text) (:uploads :steer-p :source :subscription-id :cancel-on-disconnect-p) t)
    (:cancel () (:submission-id :target-operation-id :subscription-id) t)
    (:interrupt-turn (:turn-token :subscription-id) () t)
    (:recall-input (:input-id) (:subscription-id) t)
    (:input-history (:subscription-id) (:start :limit))
    (:evaluate (:source) (:subscription-id) t)
    (:evaluated (:evaluation :succeeded-p :text) (:sections :subscription-id))
    (:start-onboarding (:subscription-id) ())
    (:answer-interaction (:interaction-id :revision :action) (:value :subscription-id) t))
  "Channel methods whose routing and admission are owned by the channel hub.")

(defparameter *world-mux-keywords*
  '(:id :channel-id :operation-id :subscription-id :version :server-id :connection-id
    :endpoint :host :port
    :operation-scope :operation-counter :methods :interaction-types :limits :frame-octets
    :frame-values :frame-depth :queued-octets :queued-frames :pending-requests :subscriptions
    :reply :result :error :code :message :details :diagnostic-id
    :event :epoch :cursor :topic :data :snapshot :record-sequence :subscription-ready
    :subscription-closed :reason :goaway :reconnect-id :checkpoint-id
    :fresh :resumed :reset-required :ready :closed :disconnected :slow-consumer :unsubscribed
    :checkpoint :world :world-changed :open-progress :progress :step :description
    :state :history :inbox :streams :revision :incarnation :started-p :status :outcome
    :pending :settled :unavailable :busy :stopped :conflict :cancelled :protocol-error
    :invalid-arguments :not-found :permission-denied :stale-cursor :unsupported
    :unsupported-capability :internal-error :authentication-failed :version-mismatch
    :object :array :null :presentation :evaluation :evaluation-cancel :interactions
    :interaction-opened :interaction-updated :interaction-settled
    :choice :form :confirmation :approval :page :restart :secret :value
    :kind :title :content :actions :answer-schema :choices :default-id :entry :group
    :label :argument-schema :action :schema :type :enum :max-length :picker
    :choose :search :next :previous :submit :cancel :diagnose :cancel-diagnosis
    :string :integer :boolean :command :external-tool :channel-deletion :preempted
    :fact-manager :choice-action :form-action :initial-value :multiline-p :inspect
    :new :refresh :all :workspace :global :personal :edit :forget :back :save :confirm :input :fields
    :mode :browse :scopes :focus :current :supported :stale :conflicted :expired :unverified
    :failure :emphasis :link :syntax-keyword :syntax-number :timestamp-time
    :approvals :protected-interactions :callback-failed :resync-required
    :server-version :scope-expired :navigate :remove :stale-incarnation
    :required :properties :channel-exit :transition-mismatch
    :prefill :detached
    :started :unsupported-method
    :pid :generation :transition-id :world-activity :shutdown :server-stopping
    :channel-state :work-finished :submission-id :accepted :queued :steering)
  "Envelope, negotiation and shared domain keywords in version one.")

(defparameter *world-mux-capabilities*
  '(:evaluation :evaluation-cancel :interactions :approvals :protected-interactions)
  "Optional capabilities negotiated in hello.")

(-> world-mux--method-row (keyword) list)
(defun world-mux--method-row (method)
  "Return the declarative wire row for METHOD, or NIL."
  (or (assoc method *world-mux-world-methods*)
      (assoc method *world-mux-channel-methods*)
      (assoc method *application-client-methods*)))

(defstruct world-mux-wire-cache
  "A shared vocabulary and the declarations used to build it."
  (keyword-lists nil :read-only t)
  (method-lists  nil :read-only t)
  (table         nil :read-only t))

(defparameter *world-mux-wire-cache* nil
  "The most recent shared vocabulary snapshot.")

(defvar *world-mux-wire-cache-lock* (make-lock "Autolith world wire vocabulary")
  "The mutex for lookup and replacement of the shared vocabulary snapshot.")

(-> world-mux--build-wire-table (list list) hash-table)
(defun world-mux--build-wire-table (keyword-lists method-lists)
  "Index the declared version-one keywords by case-insensitive wire spelling."
  (let ((table (make-hash-table :test 'equalp)))
    (flet ((index-keyword (keyword)
             "Index one declared KEYWORD."
             (setf (gethash (symbol-name keyword) table) keyword)))
      (dolist (keywords keyword-lists)
        (mapc #'index-keyword keywords))
      (let ((methods (apply #'append method-lists)))
        (dolist (row methods)
          (index-keyword (first row)))
        (dolist (row methods)
          (mapc #'index-keyword (second row)))
        (dolist (row methods)
          (mapc #'index-keyword (third row)))))
    table))

(-> world-mux--wire-table (&key (:shared-p boolean)) hash-table)
(defun world-mux--wire-table (&key shared-p)
  "Return a fresh wire table, or a read-only snapshot if SHARED-P is true."
  (let ((keyword-lists (list *world-mux-keywords* *application-client-wire-keywords*
                             *world-server-wire-keywords* *world-channel-wire-keywords*
                             *client-history-wire-keywords* *world-catalogue-wire-keywords*))
        (method-lists  (list *world-mux-world-methods* *world-mux-channel-methods* *application-client-methods*)))
    (declare (dynamic-extent keyword-lists method-lists))
    (if shared-p
        (with-lock-held (*world-mux-wire-cache-lock*)
          ;; Loading a declaration replaces the whole list. Keep old tables read-only.
          (let ((cache *world-mux-wire-cache*))
            (unless (and cache
                         (every #'eq keyword-lists (world-mux-wire-cache-keyword-lists cache))
                         (every #'eq method-lists (world-mux-wire-cache-method-lists cache)))
              (setf cache (make-world-mux-wire-cache :keyword-lists (copy-list keyword-lists)
                                                     :method-lists  (copy-list method-lists)
                                                     :table         (world-mux--build-wire-table keyword-lists method-lists))
                    *world-mux-wire-cache* cache))
            (world-mux-wire-cache-table cache)))
        (world-mux--build-wire-table keyword-lists method-lists))))

(-> world-mux--record-p (t list list) boolean)
(defun world-mux--record-p (fields required optional)
  "Recognize a record with every REQUIRED key and no keys outside OPTIONAL and REQUIRED."
  (and (plist-schema-p fields :keyword-keys-p t)
       (loop for key in required always (get-properties fields (list key)))
       (loop for (key) on fields by #'cddr
             always (or (member key required) (member key optional)))))

(-> world-mux--request-id (list) (option (integer 1 #xffffffffffffffff)))
(defun world-mux--request-id (packet)
  "Extract a uniquely attributable positive request ID even from a malformed request."
  (when (and (eq (second packet) ':id)
             (typep (third packet) '(integer 1 #xffffffffffffffff))
             (loop for (key) on (nthcdr 3 packet) by #'cddr never (eq key ':id)))
    (third packet)))

(-> world-mux--request-fields (list) (values keyword list))
(defun world-mux--request-fields (packet)
  "Validate the request envelope and return the method and argument record."
  (let* ((method (first packet))
         (row    (and (keywordp method) (world-mux--method-row method)))
         (fields (nthcdr 3 packet)))
    (unless row
      (world-mux-reject ':unsupported "Unsupported world method."))
    (destructuring-bind (name required optional &optional mutation-p) row
      (declare (ignore name))
      (let ((required (append (when mutation-p (list ':operation-id))
                              (unless (assoc method *world-mux-world-methods*) (list ':channel-id))
                              required))
            (optional (if (or (assoc method *application-client-methods*)
                              (assoc method *world-mux-channel-methods*))
                          (adjoin ':subscription-id optional)
                          optional)))
        (unless (and (world-mux--record-p fields required optional)
                     (or (not (get-properties fields '(:channel-id)))
                         (and (stringp (getf fields :channel-id))
                              (plusp (length (getf fields :channel-id)))))
                     (or (not (get-properties fields '(:subscription-id)))
                         (non-empty-string-p (getf fields :subscription-id)))
                     (or (not (eq method ':interrupt-turn))
                         (let ((token (getf fields :turn-token)))
                           (and (stringp token) (<= 1 (length token) 64))))
                     (or (not mutation-p) (stringp (getf fields :operation-id))))
          (world-mux-reject ':invalid-arguments "Invalid world request fields."))))
    (values method fields)))

(-> world-mux--reply-p (list) boolean)
(defun world-mux--reply-p (packet)
  "Recognize a reply with exactly one outcome."
  (let ((fields (rest packet)))
    (and (eq (first packet) ':reply)
         (world-mux--request-id packet)
         (or (world-mux--record-p fields '(:id :result) nil)
             (and (world-mux--record-p fields '(:id :error) nil)
                  (let ((failure (getf fields :error)))
                    (and (world-mux--record-p failure '(:code :message) '(:details))
                         (keywordp (getf failure :code))
                         (stringp (getf failure :message)))))))))

(-> world-mux--event-p (list) boolean)
(defun world-mux--event-p (packet)
  "Recognize an event routed by subscription identity."
  (let ((fields (rest packet)))
    (and (eq (first packet) ':event)
         (world-mux--record-p fields '(:subscription-id :epoch :cursor :topic :data)
                              '(:channel-id :operation-id))
         (stringp (getf fields :subscription-id))
         (stringp (getf fields :epoch))
         (typep (getf fields :cursor) '(integer 0 #xffffffffffffffff))
         (keywordp (getf fields :topic))
         (or (not (get-properties fields '(:channel-id))) (stringp (getf fields :channel-id)))
         (or (not (get-properties fields '(:operation-id))) (stringp (getf fields :operation-id))))))
