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
   (possibly-executed-p :initarg       :possibly-executed-p
                        :initform      t
                        :reader        world-mux-interrupted-possibly-executed-p
                        :documentation "False only when the request could not have executed."))
  (:documentation "A world request interrupted without a reply."))

(-> world-mux-reject (symbol string &optional t) nil)
(defun world-mux-reject (code message &optional details)
  "Refuse a request with a stable code and public recovery data."
  (error 'world-mux-request-error :code code :message message :details details))

(-> world-mux--error-outcome (world-mux-request-error) list)
(defun world-mux--error-outcome (condition)
  "Return the public wire outcome for CONDITION."
  (list :error (list :code    (world-mux-request-error-code condition)
                     :message (autolith-error-message condition)
                     :details (world-mux-request-error-details condition))))


;;;; -- Methods and Validation --

(defvar *application-client-methods* nil
  "Application method rows installed by the application service.")

(defparameter *world-mux-world-methods*
  '((:hello (:versions :capabilities) (:operation-scope :client-pid))
    (:subscribe (:subscription-id :topics) (:channel-id :epoch :cursor :incarnation :evaluates-p :watches-p :approves-p :sources-p))
    (:unsubscribe (:subscription-id) () nil (:lane :control :server-control-p t :client-control-p t))
    (:operation-status (:operation-id) () nil (:lane :control))
    (:open () (:directory :channel :permission-mode :pick-channel-p :launch :new-p
               :mcp-servers :inbox-p :latest-p :switch-p) t (:sensitive-p t))
    (:status () () nil (:lane :query))
    (:close (:channel-id) () t)
    (:pause (:channel-id) () t)
    (:resume (:channel-id) () t)
    (:park (:channel-id) () t)
    (:detach (:channel-id) () t)
    (:catalogue () (:revision :topology-revision :offset :limit :status-only-p :details-p :runtime-p) nil (:lane :query))
    (:resolve () (:participant-id :designator :channel-id) nil (:lane :query))
    (:quiesce () (:channels) t)
    (:changed (:domains) (:channel-id))
    (:history (:channel-id) (:before :after :through-record-sequence :limit :sources-p) nil (:lane :query))
    (:source-read (:channel-id :source-id :record-cursor) (:before :after :limit) nil
     (:lane :query :sensitive-p t))
    (:wake-channel (:channel-id) ())
    (:person-unread () ())
    (:stop () () t (:lane :control :server-control-p t :ledger-control-p t)))
  "World and session method declarations.
Rows contain the method, required fields, optional fields, mutation flag and an
optional policy plist. Policies are independent of mutation and table membership.")

(defparameter *world-mux-channel-methods*
  '((:submit (:text) (:uploads :steer-p :source :subscription-id :cancel-on-disconnect-p) t)
    (:cancel () (:submission-id :target-operation-id :subscription-id) t
     (:lane :control :server-control-p t :ledger-control-p t))
    (:interrupt-turn (:turn-token :subscription-id) () t (:lane :control :server-control-p t :ledger-control-p t))
    (:recall-input (:input-id) (:subscription-id :publication) t (:lane :control :sensitive-p t))
    (:input-history (:subscription-id) (:start :before :limit))
    (:pending-input (:publication :subscription-id) (:input-id :offset :limit) nil (:lane :query :sensitive-p t))
    (:payload-read (:payload-id :offset :subscription-id) (:release-p) nil
     (:lane :query :input-required-p nil :sensitive-p t))
    (:auth-providers (:subscription-id) () nil (:lane :query))
    (:auth-set-key (:subscription-id :provider :key) () t (:sensitive-p t))
    (:auth-start (:subscription-id :provider :method) () t (:sensitive-p t))
    (:auth-status (:subscription-id :auth-id) () nil (:lane :query :sensitive-p t))
    (:auth-cancel (:subscription-id :auth-id) () t (:lane :control :sensitive-p t))
    (:evaluate (:source) (:subscription-id) t (:sensitive-p t))
    (:evaluated (:evaluation :succeeded-p :text) (:sections :subscription-id) nil (:lane :control :server-control-p t))
    (:onboarding-state () (:subscription-id))
    (:onboarding-record (:lessons :status) (:subscription-id) t)
    (:answer-interaction (:interaction-id :revision :action) (:value :subscription-id) t
     (:lane :control :server-control-p t :ledger-control-p t :sensitive-p t)))
  "Channel method declarations in the same format as *WORLD-MUX-WORLD-METHODS*.")

(defparameter *world-mux-capabilities*
  '(:evaluation :evaluation-cancel :interactions :approvals :protected-interactions
     :payload-hydration :payload-events :transcript-sources :transcript-source-events)
  "Optional capabilities negotiated in hello.")

(-> world-mux--method-row (keyword) list)
(defun world-mux--method-row (method)
  "Return the declarative wire row for METHOD, or NIL."
  (or (assoc method *world-mux-world-methods*)
      (assoc method *world-mux-channel-methods*)
      (assoc method *application-client-methods*)))

(-> world-mux--method-policy (keyword keyword &optional t) t)
(defun world-mux--method-policy (method policy &optional default)
  "Return POLICY from METHOD, or DEFAULT if the policy is absent."
  (getf (fifth (world-mux--method-row method)) policy default))

(-> world-mux--record-p (t list list) boolean)
(defun world-mux--record-p (fields required optional)
  "Recognize a record with every REQUIRED key and no keys outside OPTIONAL and REQUIRED."
  (and (plist-schema-p fields :keyword-keys-p t)
       (loop for key in required always (get-properties fields (list key)))
       (loop for (key) on fields by #'cddr
             always (or (member key required) (member key optional)))))

(-> world-mux--response-record-p (t list) boolean)
(defun world-mux--response-record-p (fields required)
  "Recognize extensible records with unique wire names and every REQUIRED key."
  (and (proper-list-p fields)
       (evenp (length fields))
       (let ((seen (make-hash-table :test #'equal)))
         (loop for (key) on fields by #'cddr
               always (and (world-frame-name-p key)
                           (not (gethash (symbol-name key) seen))
                           (setf (gethash (symbol-name key) seen) t))))
       (loop for key in required always (not (null (get-properties fields (list key)))))))

(-> world-mux--extension-p (list) boolean)
(defun world-mux--extension-p (packet)
  "Recognize unsupported packets with well-formed record fields."
  (and (world-frame-name-p (first packet))
       (not (member (first packet) '(:reply :event)))
       (world-mux--response-record-p (rest packet) nil)))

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
      (unless (and (world-frame-name-p method)
                   (world-mux--response-record-p fields nil))
        (world-mux-reject ':invalid-arguments "Invalid world request fields."))
      (world-mux-reject ':unsupported "Unsupported world method."))
    (destructuring-bind (name required optional &optional mutation-p policies) row
      (declare (ignore name policies))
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
  "Recognize extensible replies with exactly one outcome."
  (let ((fields (rest packet)))
    (and (eq (first packet) ':reply)
         (world-mux--response-record-p fields '(:id))
         (typep (getf fields :id) '(integer 1 #xffffffffffffffff))
         (let ((result-p (not (null (get-properties fields '(:result)))))
               (error-p  (not (null (get-properties fields '(:error))))))
           (and (not (eq result-p error-p))
                (or result-p
                    (let ((failure (getf fields :error)))
                      (and (world-mux--response-record-p failure '(:code :message))
                           (world-frame-name-p (getf failure :code))
                           (stringp (getf failure :message))))))))))

(-> world-mux--event-p (list) boolean)
(defun world-mux--event-p (packet)
  "Recognize extensible events routed by subscription identity."
  (let ((fields (rest packet)))
    (and (eq (first packet) ':event)
         (world-mux--response-record-p fields '(:subscription-id :epoch :cursor :topic :data))
         (stringp (getf fields :subscription-id))
         (stringp (getf fields :epoch))
         (typep (getf fields :cursor) '(integer 0 #xffffffffffffffff))
         (world-frame-name-p (getf fields :topic))
         (or (not (get-properties fields '(:channel-id))) (stringp (getf fields :channel-id)))
         (or (not (get-properties fields '(:operation-id))) (stringp (getf fields :operation-id))))))
