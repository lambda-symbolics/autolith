(in-package #:autolith)

(defclass channel-subscription ()
  ((identifier :initarg :identifier :reader channel-subscription-identifier :type string
               :documentation "The canonical channel identifier.")
   (connection :initarg :connection :reader channel-subscription-connection
               :documentation "The shared world connection owned by the frontend.")
   (topics :initarg :topics :reader channel-subscription-topics :type list
           :documentation "The requested event topics.")
   (fields :initarg :fields :initform nil :reader channel-subscription-fields :type list
           :documentation "Additional fields for the subscription request.")
   (route :initform nil :accessor channel-subscription-route
          :documentation "The installed route on the connection.")
   (attachment :initform nil :accessor channel-subscription-attachment
               :documentation "The identity of the route, including while it attaches.")
   (connection-id :initform nil :accessor channel-subscription-connection-id :type (option string)
                  :documentation "The physical connection on which the route reached the ready boundary.")
   (attachment-lock :initform      (make-lock "Autolith subscription attachment")
                    :reader        channel-subscription-attachment-lock
                    :documentation "The lock used to serialize attach and refresh calls.")
   (presentation-lock :initform      (make-lock "Autolith subscription presentation")
                      :reader        channel-subscription-presentation-lock
                      :documentation "The lock used to drain presentation from a withdrawn route.")
   (lock :initform (make-lock "Autolith channel subscription") :reader channel-subscription-lock
         :documentation "The lock used for closure and submission settlement.")
   (condition-variable :initform      (make-condition-variable :name "Autolith channel subscription")
                       :reader        channel-subscription-condition-variable
                       :documentation "The condition variable used to wait for settlement or loss.")
   (operation-id :initform nil :accessor channel-subscription-operation-id :type (option string)
                 :documentation "The prompt operation that this client can cancel.")
   (settlements :initform (make-hash-table :test #'equal) :reader channel-subscription-settlements
                :documentation "The outcomes awaited by callers, keyed by operation identifier.")
   (closing-p :initform nil :accessor channel-subscription-closing-p :type boolean
              :documentation "Whether deliberate teardown has stopped request admission.")
   (closed-p :initform nil :accessor channel-subscription-closed-p :type boolean
             :documentation "Whether the route is no longer available."))
  (:documentation "A frontend subscription to a channel on a shared world connection."))

(defgeneric channel-subscription-prepare-attachment (subscription cut &key replay-p)
  (:documentation "Apply CUT before the ordered events for SUBSCRIPTION. REPLAY-P requests initial history."))

(defgeneric channel-subscription-attachment-ready (subscription cut connection-id)
  (:documentation "Present CUT after replay and before live events on CONNECTION-ID."))

(defgeneric channel-subscription-present-event (subscription event)
  (:documentation "Apply the event envelope to SUBSCRIPTION before acknowledging delivery."))

(defgeneric channel-subscription-forget (subscription &key wire-p reason)
  (:documentation "Release registration. WIRE-P and REASON describe closure of the route."))

(defgeneric channel-subscription-call (subscription method &rest fields)
  (:documentation "Call METHOD for SUBSCRIPTION with FIELDS. Return the plain result."))

(defgeneric channel-subscription-check-prompt-admission (subscription)
  (:documentation "Check frontend cancellation before admitting a prompt. Hold CHANNEL-SUBSCRIPTION-LOCK."))

(defmethod channel-subscription-check-prompt-admission ((subscription channel-subscription))
  "Return NIL when no frontend cancellation check is needed."
  (declare (ignore subscription))
  nil)

(defmethod channel-subscription-prepare-attachment ((subscription channel-subscription) cut &key replay-p)
  "Return NIL for frontends that do not present a snapshot."
  (declare (ignore subscription cut replay-p))
  nil)

(defmethod channel-subscription-attachment-ready ((subscription channel-subscription) cut connection-id)
  "Return NIL for frontends that need no presentation after replay."
  (declare (ignore subscription cut connection-id))
  nil)

(defmethod channel-subscription-forget ((subscription channel-subscription) &key wire-p reason)
  "Return NIL for frontends without an additional registration."
  (declare (ignore subscription wire-p reason))
  nil)

(defmethod channel-subscription-call ((subscription channel-subscription) method &rest fields)
  "Send METHOD on the shared connection and use the installed route unless FIELDS names one."
  (let ((route (with-lock-held ((channel-subscription-lock subscription))
                 (channel-subscription--check-open subscription)
                 (unless (get-properties fields '(:subscription-id))
                   (channel-subscription-route subscription)))))
    (world-mux-call (channel-subscription-connection subscription) method
                    :channel-id (channel-subscription-identifier subscription)
                    :route route :fields fields)))

(-> channel-subscription-attach
    (channel-subscription &key (:replay-p boolean) (:epoch (option string)) (:cursor (option integer))) list)
(defun channel-subscription-attach (subscription &key replay-p epoch cursor)
  "Wait for presentation of the initial snapshot and any requested replay. Return the subscription cut."
  (with-lock-held ((channel-subscription-attachment-lock subscription))
    (channel-subscription--attach subscription :replay-p replay-p :epoch epoch :cursor cursor)))

(-> channel-subscription-refresh (channel-subscription &key (:replay-p boolean)) list)
(defun channel-subscription-refresh (subscription &key replay-p)
  "Withdraw the current route of SUBSCRIPTION and return a fresh cut.

Do not call this from a presentation callback for SUBSCRIPTION."
  (with-lock-held ((channel-subscription-attachment-lock subscription))
    (let ((route      (with-lock-held ((channel-subscription-lock subscription))
                         (setf (channel-subscription-attachment subscription) nil
                               (channel-subscription-connection-id subscription) nil)
                        (channel-subscription--lose-settlement subscription)
                        (shiftf (channel-subscription-route subscription) nil)))
          (attached-p nil))
      (unwind-protect
           (progn
             (with-lock-held ((channel-subscription-presentation-lock subscription)) nil)
             (when route (world-mux-unsubscribe route))
             (prog1 (channel-subscription--attach subscription :replay-p replay-p)
               (setf attached-p t)))
        (unless attached-p (channel-subscription--close subscription :wire-p t))))))

(-> channel-subscription--attach
    (channel-subscription &key (:replay-p boolean) (:epoch (option string)) (:cursor (option integer))) list)
(defun channel-subscription--attach (subscription &key replay-p epoch cursor)
  "Install a route of SUBSCRIPTION. Hold CHANNEL-SUBSCRIPTION-ATTACHMENT-LOCK."
  (let ((attachment  (list nil))
        (installed-p nil))
    (with-lock-held ((channel-subscription-lock subscription))
      (when (or (channel-subscription-closed-p subscription)
                (channel-subscription-attachment subscription))
        (error 'channel-subscription-unavailable :message "The subscription cannot attach another route."))
      (setf (channel-subscription-attachment subscription) attachment))
    (unwind-protect
         (multiple-value-bind (route cut)
             (world-mux-subscribe
              (channel-subscription-connection subscription)
              :channel-id       (channel-subscription-identifier subscription)
              :topics           (channel-subscription-topics subscription)
              :fields           (channel-subscription-fields subscription)
              :epoch epoch :cursor cursor
              :prepare-function (lambda (cut)
                                  (channel-subscription--deliver
                                   subscription attachment
                                   (lambda ()
                                     (with-lock-held ((channel-subscription-lock subscription))
                                       (setf (channel-subscription-connection-id subscription) nil))
                                     (channel-subscription--prepare subscription cut replay-p))))
              :ready-function   (lambda (route cut connection-id)
                                  (channel-subscription--deliver
                                   subscription attachment
                                   (lambda ()
                                     (with-lock-held ((channel-subscription-lock subscription))
                                     (setf (channel-subscription-route subscription) route
                                           (channel-subscription-connection-id subscription) connection-id))
                                     (channel-subscription-attachment-ready subscription cut connection-id))))
              :event-function   (lambda (event)
                                  (channel-subscription--deliver
                                   subscription attachment
                                   (lambda () (channel-subscription-event subscription event))))
              :close-function   (lambda (reason)
                                  (channel-subscription--close subscription :wire-p t :reason reason
                                                               :attachment attachment)))
           (with-lock-held ((channel-subscription-lock subscription))
             (when (eq attachment (channel-subscription-attachment subscription))
               (setf (channel-subscription-route subscription) route
                     installed-p t)))
           (unless installed-p
             (world-mux-unsubscribe route)
             (error 'channel-subscription-unavailable :message "The subscription closed during attachment."))
           cut)
      (unless installed-p
        (with-lock-held ((channel-subscription-lock subscription))
          (when (eq attachment (channel-subscription-attachment subscription))
            (setf (channel-subscription-attachment subscription) nil
                  (channel-subscription-route subscription) nil
                  (channel-subscription-connection-id subscription) nil)))))))

(-> channel-subscription--deliver (channel-subscription list function) null)
(defun channel-subscription--deliver (subscription attachment function)
  "Call FUNCTION only while ATTACHMENT identifies the current route."
  (with-lock-held ((channel-subscription-presentation-lock subscription))
    (when (with-lock-held ((channel-subscription-lock subscription))
            (eq attachment (channel-subscription-attachment subscription)))
      (funcall function)))
  nil)

(-> channel-subscription-submit
    (channel-subscription string &key (:steer-p boolean) (:source (option keyword))
                                      (:uploads list) (:connection-id (option string))
                                      (:await-function (option function))) list)
(defun channel-subscription-submit (subscription text &key steer-p source uploads connection-id await-function)
  "Submit TEXT and UPLOADS with optional SOURCE. If supplied, require the physical connection named by CONNECTION-ID.
To handle interactions before admission, pass AWAIT-FUNCTION. It receives SUBSCRIPTION and the ticket
and must return the reply."
  (let ((fields (append (list :text text :steer-p steer-p)
                        (when source (list :source source))
                        (when uploads (list :uploads uploads)))))
    (if (or connection-id await-function)
        (let* ((connection (channel-subscription-connection subscription))
               (route      (with-lock-held ((channel-subscription-lock subscription))
                             (channel-subscription--check-open subscription)
                             (channel-subscription-route subscription)))
               (ticket     (world-mux-begin-call
                            connection ':submit
                            :channel-id    (channel-subscription-identifier subscription)
                            :route         route
                            :fields        fields
                            :connection-id connection-id)))
          (if await-function
              (funcall await-function subscription ticket)
              (world-mux-await-call connection ticket)))
        (apply #'channel-subscription-call subscription ':submit fields))))

(-> channel-subscription-await-submission (channel-subscription string &key (:cancel-on-disconnect-p boolean)) list)
(defun channel-subscription-await-submission (subscription text &key cancel-on-disconnect-p)
  "Submit TEXT and return the outcome after the matching completion is presented."
  (channel-subscription-await-operation subscription ':submit
                                        :fields   (list* :text text (when cancel-on-disconnect-p
                                                                      (list :cancel-on-disconnect-p t)))
                                        :prompt-p t))

(-> channel-subscription-await-operation
    (channel-subscription keyword &key (:fields list) (:prompt-p boolean) (:await-function (option function))) list)
(defun channel-subscription-await-operation (subscription method &key fields prompt-p await-function)
  "Call METHOD and return the presented completion for that call.
If PROMPT-P is true, track the operation for editor cancellation.
If supplied, AWAIT-FUNCTION processes dialogs until admission and settlement."
  (let* ((connection (channel-subscription-connection subscription))
         (cell       (list nil))
         (ticket     (with-lock-held ((channel-subscription-lock subscription))
                       (channel-subscription--check-open subscription)
                       (when (and prompt-p (channel-subscription-operation-id subscription))
                         (error 'channel-subscription-unavailable :message "A submission is already running in this client."))
                       (when prompt-p (channel-subscription-check-prompt-admission subscription))
                       (let* ((ticket    (world-mux-begin-call connection method
                                                              :channel-id (channel-subscription-identifier subscription)
                                                              :route      (channel-subscription-route subscription)
                                                              :fields fields))
                              (operation (world-mux-ticket-operation-id ticket)))
                         (setf (gethash operation (channel-subscription-settlements subscription)) cell)
                         (when prompt-p (setf (channel-subscription-operation-id subscription) operation))
                         ticket))))
    (unwind-protect
         (progn
           (if await-function
               (funcall await-function subscription ticket
                        (lambda ()
                          (with-lock-held ((channel-subscription-lock subscription))
                            (or (first cell) (channel-subscription-closed-p subscription)))))
               (world-mux-await-call connection ticket))
           (with-lock-held ((channel-subscription-lock subscription))
             (loop until (or (first cell) (channel-subscription-closed-p subscription))
                   do (condition-wait (channel-subscription-condition-variable subscription)
                                      (channel-subscription-lock subscription)))
             (if (consp (first cell))
                 (first cell)
                 (error 'channel-subscription-unavailable :message "The outcome of the submission is unknown."))))
      (with-lock-held ((channel-subscription-lock subscription))
        (remhash (world-mux-ticket-operation-id ticket) (channel-subscription-settlements subscription))
        (when prompt-p (setf (channel-subscription-operation-id subscription) nil))))))

(-> channel-subscription-close (channel-subscription) null)
(defun channel-subscription-close (subscription)
  "Unsubscribe without closing the channel or the world connection."
  (channel-subscription--close subscription))

(-> channel-subscription-event (channel-subscription list) null)
(defun channel-subscription-event (subscription event)
  "Present one ordered EVENT and settle the matching submission after presentation."
  (unless (with-lock-held ((channel-subscription-lock subscription))
            (channel-subscription-closed-p subscription))
    (channel-subscription-present-event subscription event)
    (let ((fields (rest event)))
      (when (eq (getf fields :topic) ':work-finished)
        (with-lock-held ((channel-subscription-lock subscription))
          (let ((cell (gethash (getf fields :operation-id) (channel-subscription-settlements subscription))))
            (when (and cell (not (first cell)))
              (setf (first cell) (getf fields :data))
              (sb-thread:condition-broadcast (channel-subscription-condition-variable subscription))))))))
  nil)

(-> channel-subscription--check-open (channel-subscription) null)
(defun channel-subscription--check-open (subscription)
  "Signal unavailability if SUBSCRIPTION is closing. Hold CHANNEL-SUBSCRIPTION-LOCK."
  (when (or (channel-subscription-closing-p subscription) (channel-subscription-closed-p subscription))
    (error 'channel-subscription-unavailable :message "The subscription is closed."))
  nil)

(-> channel-subscription--prepare (channel-subscription list boolean) null)
(defun channel-subscription--prepare (subscription cut replay-p)
  "Apply CUT and report any loss of the awaited settlement."
  (when (eq (getf cut :status) ':reset-required)
    (with-lock-held ((channel-subscription-lock subscription))
      (channel-subscription--lose-settlement subscription)))
  (unless (with-lock-held ((channel-subscription-lock subscription))
            (channel-subscription-closed-p subscription))
    (channel-subscription-prepare-attachment subscription cut :replay-p replay-p))
  nil)

(-> channel-subscription--lose-settlement (channel-subscription) null)
(defun channel-subscription--lose-settlement (subscription)
  "Wake submission waiters whose events may have been lost. Hold CHANNEL-SUBSCRIPTION-LOCK."
  (loop for cell being the hash-values of (channel-subscription-settlements subscription)
        unless (first cell) do (setf (first cell) ':lost))
  (sb-thread:condition-broadcast (channel-subscription-condition-variable subscription))
  nil)

(-> channel-subscription--close (channel-subscription &key (:wire-p boolean) (:attachment list) (:reason t)) null)
(defun channel-subscription--close (subscription &key wire-p attachment reason)
  "Release waiters and registration once. Ignore a close from a withdrawn ATTACHMENT."
  (let ((route nil))
    (with-lock-held ((channel-subscription-lock subscription))
      (when (or (channel-subscription-closed-p subscription)
                (and attachment (not (eq attachment (channel-subscription-attachment subscription)))))
        (return-from channel-subscription--close nil))
      (setf (channel-subscription-closed-p subscription) t
            (channel-subscription-attachment subscription) nil
              (channel-subscription-connection-id subscription) nil
            route (shiftf (channel-subscription-route subscription) nil))
      (sb-thread:condition-broadcast (channel-subscription-condition-variable subscription)))
    (unwind-protect
         (channel-subscription-forget subscription :wire-p wire-p :reason reason)
      (when (and route (not wire-p)) (world-mux-unsubscribe route))))
  nil)

(define-condition channel-subscription-unavailable (autolith-error)
  ()
  (:documentation "A channel subscription cannot admit or complete a request."))


(-> channel-subscription-interaction-detail
    (channel-subscription list &key (:field-index (option (integer 0))) (:entry-only-p boolean)) (or string list))
(defun channel-subscription-interaction-detail (subscription descriptor &key field-index entry-only-p)
  "Return the report, request text or a named field at the exact revision in DESCRIPTOR."
  (let ((id       (getf descriptor :id))
        (revision (getf descriptor :revision))
        (offset   0)
        (stream   (make-string-output-stream)))
      (loop
        (let* ((window (apply #'channel-subscription-call subscription ':interaction-detail
                              :interaction-id id :revision revision :offset offset
                              (cond
                                (field-index
                                 (list :field-index field-index))
                                (entry-only-p
                                 '(:entry-only-p t)))))
               (text (getf window :text))
               (end (getf window :end))
               (next (getf window :next)))
          (unless (and (equal id (getf window :interaction-id)) (eql revision (getf window :revision))
                       (eql offset (getf window :start)) (stringp text)
                       (eql end (+ offset (length text)))
                       (typep (getf window :length) '(integer 0))
                       (<= end (getf window :length))
                       (if next (and (eql next end) (> next offset)) (= end (getf window :length))))
            (error 'channel-subscription-unavailable :message "The interaction detail window is invalid."))
          (write-string text stream)
          (unless next
            (let ((full (get-output-stream-string stream))
                  (end  (getf window :name-end)))
              (unless field-index
                (return full))
              (unless (and (integerp end) (<= 0 end (length full)))
                (error 'channel-subscription-unavailable :message "The request field is incomplete."))
              (return (list :name (subseq full 0 end) :value (subseq full end)))))
          (setf offset next)))))
