(in-package #:autolith)

;;;; -- Channel Messages --

;;; A message to a channel goes into that channel's inbox, a small snapshot
;;; beside the world log. The process serving the channel drains the inbox
;;; into the channel's history and wakes its residents. Mentioned participants
;;; elsewhere get the message in their own inbox. Subscribers receive a separate
;;; notice when the channel becomes idle. A delivery is settled once the serving
;;; conversation records its receipt, so a crash between the two never
;;; repeats or loses a message.

(defparameter *world-inbox-version* 1
  "The readable inbox format version.")

(defparameter *world-message-text-limit* 131072
  "The maximum characters in one channel message.")

(defparameter *world-inbox-limit* 256
  "The most undelivered messages one channel inbox holds.")

(defparameter *world-outbox-version* 1
  "The readable outbox format version.")

(defvar *world-message-unserved-function* nil
  "A function called with each channel a message reached that no process serves, or NIL.

The world server sets it while it runs, so a message wakes the agent it is for.")

(deftype world-delivery-kind ()
  "The reason for delivery. The reader accepts :SUBSCRIPTION from older inboxes."
  '(member :post :subscription :mention :notice))

(defclass world-delivery ()
  ((identifier
    :initarg       :identifier
    :reader        world-delivery-identifier
    :type          non-empty-string
    :documentation "The stable delivery identifier, shared by every copy of one message.")
   (time
    :initarg       :time
    :reader        world-delivery-time
    :type          timestamp
    :documentation "When the message was sent.")
   (sender
    :initarg       :sender
    :reader        world-delivery-sender
    :type          non-empty-string
    :documentation "The sending participant's identifier.")
   (sender-name
    :initarg       :sender-name
    :reader        world-delivery-sender-name
    :type          non-empty-string
    :documentation "The sending participant's name when the message was sent.")
   (sender-kind
    :initarg       :sender-kind
    :initform      nil
    :reader        world-delivery-sender-kind
    :type          (option participant-kind)
    :documentation "Whether the sender is the person or an agent, or NIL in a copy an unreleased build wrote before deliveries recorded it; that allowance goes at 0.68.0.")
   (source
    :initarg       :source
    :reader        world-delivery-source
    :type          non-empty-string
    :documentation "The channel the message was sent from, by default the sender's residence.")
   (target
    :initarg       :target
    :reader        world-delivery-target
    :type          non-empty-string
    :documentation "The channel the message was addressed to.")
   (text
    :initarg       :text
    :reader        world-delivery-text
    :type          string
    :documentation "The message text.")
   (images
    :initarg       :images
    :initform      nil
    :reader        world-delivery-images
    :type          list
    :documentation "Validated image pathnames carried by every copy of this message.")
   (mentions
    :initarg       :mentions
    :initform      nil
    :reader        world-delivery-mentions
    :type          list
    :documentation "The identifiers of the participants the message mentions.")
   (intent
    :initarg       :intent
    :initform      nil
    :reader        world-delivery-intent
    :type          (member nil :queue :steering)
    :documentation "Whether the person queued this post or preferred steering; NIL uses the default.")
   (submission
    :initarg       :submission
    :initform      nil
    :reader        world-delivery-submission
    :type          list
    :documentation "Portable client submission provenance for the addressed human post only.")
   (event
    :initarg       :event
    :initform      nil
    :reader        world-delivery-event
    :type          (member nil :idle-subscription)
    :documentation "The runtime lifecycle event, or NIL for an authored message.")
   (kind
    :initarg       :kind
    :reader        world-delivery-kind
    :type          world-delivery-kind
    :documentation "Why this copy reached the inbox it sits in."))
  (:documentation "One copy of a channel message waiting in a channel inbox."))


;;;; -- Inbox Store --

(-> world-inbox-pathname (configuration string) pathname)
(defun world-inbox-pathname (configuration channel-identifier)
  "Return the inbox snapshot of channel CHANNEL-IDENTIFIER."
  (merge-pathnames (make-pathname :name channel-identifier :type "sexp")
                   (merge-pathnames "world/inbox/" (config :data-root configuration))))

(-> world-delivery--copy-submission (list) list)
(defun world-delivery--copy-submission (submission)
  "Return a detached portable copy of SUBMISSION, or NIL."
  (when submission
    (list :id     (world-portable-string (getf submission :id))
          :client (world-portable-string (getf submission :client))
          :source (user-message-submission-source submission))))

(defparameter *world-delivery-fields*
  (flet ((field (indicator reader validate &key (required t) (initarg indicator)
                                             (encode 'identity) (decode 'identity))
           "Describe one stored field, its validation and its explicit wire codecs."
           (list :indicator indicator :reader reader :validate validate
                 :required required :initarg initarg :encode encode :decode decode)))
    (list
     (field ':id 'world-delivery-identifier 'non-empty-string-p
            :initarg ':identifier :encode 'world-portable-string)
     (field ':time 'world-delivery-time (lambda (value) (typep value 'timestamp)))
     (field ':sender 'world-delivery-sender 'non-empty-string-p :encode 'world-portable-string)
     (field ':sender-name 'world-delivery-sender-name 'world--name-p :encode 'world-portable-string)
     ;; Missing sender kind is accepted for pre-kind copies until 0.68.0.
     (field ':sender-kind 'world-delivery-sender-kind
            (lambda (value) (typep value '(option participant-kind))) :required nil)
     (field ':source 'world-delivery-source 'non-empty-string-p :encode 'world-portable-string)
     (field ':target 'world-delivery-target 'non-empty-string-p :encode 'world-portable-string)
     (field ':text 'world-delivery-text
            (lambda (value) (and (stringp value) (<= (length value) *world-message-text-limit*)))
            :encode 'world-portable-string)
     (field ':images 'world-delivery-images
            (lambda (value) (and (proper-list-p value) (every #'stringp value)))
            :required nil :encode 'copy-list :decode 'copy-list)
     (field ':mentions 'world-delivery-mentions 'world--identifier-list-p
            :encode (lambda (value) (mapcar #'world-portable-string value)) :decode 'copy-list)
     (field ':kind 'world-delivery-kind (lambda (value) (typep value 'world-delivery-kind)))
     (field ':event 'world-delivery-event
            (lambda (value) (typep value '(member nil :idle-subscription))) :required nil)
     (field ':intent 'world-delivery-intent
            (lambda (value) (typep value '(member nil :queue :steering))) :required nil)
     (field ':submission 'world-delivery-submission
            (lambda (value) (or (null value) (user-message-submission-p value))) :required nil
            :encode 'world-delivery--copy-submission :decode 'world-delivery--copy-submission)))
  "Ordered delivery field schema and explicit wire codecs; the class defines the domain object.")

(-> world-delivery--record (world-delivery) list)
(defun world-delivery--record (delivery)
  "Return DELIVERY as one portable readable record."
  (cons ':delivery
        (loop for field in *world-delivery-fields*
              for indicator = (getf field :indicator)
              for value = (funcall (getf field :reader) delivery)
              unless (and (null value) (member indicator '(:event :intent :submission)))
                append (list indicator (funcall (getf field :encode) value)))))

(-> world-delivery--record-p (t) boolean)
(defun world-delivery--record-p (form)
  "Return true when FORM is one valid delivery record."
  (and (sexp-store:record-check form :tag ':delivery :fields *world-delivery-fields*
                                     :allow-other-keys nil :keyword-keys-p t)
       (let ((fields (rest form)))
         (and (or (non-empty-string-p (getf fields :text)) (not (null (getf fields :images))))
              (or (and (not (getf fields :intent)) (not (getf fields :submission)))
                  (and (eq (getf fields :kind) ':post) (eq (getf fields :sender-kind) ':human)))))))

(-> world-delivery--record->delivery (list) world-delivery)
(defun world-delivery--record->delivery (record)
  "Return the delivery validated RECORD describes."
  (apply #'make-instance 'world-delivery
         (loop for field in *world-delivery-fields*
               append (list (getf field :initarg)
                            (funcall (getf field :decode)
                                     (getf (rest record) (getf field :indicator)))))))

(-> world-inbox--form-p (t) boolean)
(defun world-inbox--form-p (form)
  "Return true when FORM is a complete inbox snapshot."
  (and (listp form)
       (eq (first form) ':inbox)
       (sexp-store:plist-schema-p (rest form)
                                 :required-keys  '(:version :deliveries)
                                 :allowed-keys   '(:version :deliveries)
                                 :keyword-keys-p t)
       (eql (getf (rest form) :version) *world-inbox-version*)
       (let ((deliveries (getf (rest form) :deliveries)))
         (and (proper-list-p deliveries)
              (every #'world-delivery--record-p deliveries)
              t))))

(-> world-inbox--store (configuration string) sexp-store:snapshot-store)
(defun world-inbox--store (configuration channel-identifier)
  "Describe channel CHANNEL-IDENTIFIER's inbox snapshot and its paths."
  (let ((pathname (world-inbox-pathname configuration channel-identifier)))
    (ensure-directories-exist pathname)
    (make-instance
     'sexp-store:snapshot-store
     :pathname      pathname
     :lock-pathname (readable-state-lock-pathname
                     pathname (format nil "~A.lock" channel-identifier))
     :initial-state (lambda () nil)
     :validator     #'world-inbox--form-p
     :decoder       (lambda (form)
                      (mapcar #'world-delivery--record->delivery
                              (getf (rest form) :deliveries)))
     :encoder       (lambda (deliveries)
                      (list :inbox
                            :version    *world-inbox-version*
                            :deliveries (mapcar #'world-delivery--record deliveries))))))

(-> world-inbox--transact (configuration string function) t)
(defun world-inbox--transact (configuration channel-identifier update)
  "Apply UPDATE to CHANNEL-IDENTIFIER's fresh inbox and return its result.

UPDATE receives the deliveries and returns the replacement list, a result and
whether to write."
  (let ((changed-p nil))
    (multiple-value-prog1
        (handler-case
            (sexp-store:store-transact
             (world-inbox--store configuration channel-identifier)
             (lambda (deliveries)
               (multiple-value-bind (replacement result write-p) (funcall update deliveries)
                 (setf changed-p (not (null write-p)))
                 (values replacement result write-p))))
          (sexp-store:store-error (cause)
            (world--store-error cause)))
      (when changed-p
        (world-change-notify configuration :domains '(:inbox :status))))))

(-> world-inbox-deliveries (configuration string) list)
(defun world-inbox-deliveries (configuration channel-identifier)
  "Return the undelivered messages of channel CHANNEL-IDENTIFIER, oldest first."
  (handler-case
      (sexp-store:store-read (world-inbox--store configuration channel-identifier))
    (sexp-store:store-error (cause)
      (world--store-error cause))))

(-> world-person-unread (configuration) (integer 0))
(defun world-person-unread (configuration)
  "Return how many messages wait unread in the person's inbox, none before the inbox exists."
  (if-let ((inbox (world-inbox-channel (world-load configuration))))
      (length (world-inbox-deliveries configuration (channel-identifier inbox)))
      0))

(-> world-inbox-append (configuration string list) null)
(defun world-inbox-append (configuration channel-identifier deliveries)
  "Add DELIVERIES to channel CHANNEL-IDENTIFIER's inbox, ignoring identifiers already present in that inbox."
  (world-inbox--transact
   configuration channel-identifier
   (lambda (current)
     (let ((added (remove-if (lambda (delivery)
                               (find (world-delivery-identifier delivery) current
                                     :key #'world-delivery-identifier :test #'string=))
                             deliveries)))
       (when (> (+ (length current) (length added)) *world-inbox-limit*)
         (error 'world-error
                :message    (format nil "Channel ~A's inbox holds ~D undelivered messages; the new deliveries would exceed its limit."
                                    (conversation-identifier-display channel-identifier)
                                    (length current))
                :pathname   (world-inbox-pathname configuration channel-identifier)
                :operation  ':send
                :identifier channel-identifier))
       (values (append current added) nil (not (null added))))))
  nil)

(-> world-inbox-settle (configuration string list) null)
(defun world-inbox-settle (configuration channel-identifier identifiers)
  "Remove the deliveries named by IDENTIFIERS from channel CHANNEL-IDENTIFIER's inbox."
  (when identifiers
    (world-inbox--transact
     configuration channel-identifier
     (lambda (current)
       (let ((kept (remove-if (lambda (delivery)
                                (member (world-delivery-identifier delivery) identifiers
                                        :test #'string=))
                              current)))
         (values kept nil (< (length kept) (length current)))))))
  nil)

(-> world-inbox-delete (configuration string) null)
(defun world-inbox-delete (configuration channel-identifier)
  "Delete channel CHANNEL-IDENTIFIER's inbox with any messages still in it, as when the channel goes."
  (let ((pathname (world-inbox-pathname configuration channel-identifier)))
    (when (probe-file pathname)
      (delete-file pathname)))
  nil)

(defparameter *world-delivery-receipt-prefix* "channel:"
  "What begins the pending-input identifier of a channel delivery's receipt.")

(-> world-delivery-receipt (string) string)
(defun world-delivery-receipt (identifier)
  "Return the pending-input identifier whose durable receipt settles delivery IDENTIFIER."
  (concatenate 'string *world-delivery-receipt-prefix* identifier))

(-> world-delivery-receipt-delivery (string) string)
(defun world-delivery-receipt-delivery (receipt)
  "Return the delivery identifier channel delivery RECEIPT settles."
  (subseq receipt (length *world-delivery-receipt-prefix*)))

(-> world-delivery-pending-identifier (world-delivery) string)
(defun world-delivery-pending-identifier (delivery)
  "Return the pending-input identifier whose durable receipt settles DELIVERY."
  (world-delivery-receipt (world-delivery-identifier delivery)))

(-> world-delivery-pending-identifier-p (t) boolean)
(defun world-delivery-pending-identifier-p (identifier)
  "Return true when IDENTIFIER is the receipt of a channel delivery."
  (and (stringp identifier)
       (uiop:string-prefix-p *world-delivery-receipt-prefix* identifier)
       t))

(-> world-inbox-unsettled (configuration string conversation) (values list list))
(defun world-inbox-unsettled (configuration channel-identifier conversation)
  "Return CHANNEL-IDENTIFIER's deliveries CONVERSATION has not received, and the settled identifiers."
  (let ((pending nil) (settled nil))
    (dolist (delivery (world-inbox-deliveries configuration channel-identifier))
      (if (conversation-pending-input-identifier-p
           conversation (world-delivery-pending-identifier delivery))
          (push (world-delivery-identifier delivery) settled)
          (push delivery pending)))
    (values (nreverse pending) (nreverse settled))))


;;;; -- Outbox Store --

;;; A send is recorded, with its identifier and every inbox it must reach,
;;; before any inbox is written. Each copy leaves the record once it is in
;;; its inbox, and the record goes once every copy is. A copy an inbox
;;; refused, or a crash between two inboxes, leaves the record to be resumed
;;; under the same identifier, which inboxes use to reject copies they still hold.

(-> world-outbox-pathname (configuration string) pathname)
(defun world-outbox-pathname (configuration identifier)
  "Return the outbox snapshot of the send IDENTIFIER."
  (merge-pathnames (make-pathname :name identifier :type "sexp")
                   (merge-pathnames "world/outbox/" (config :data-root configuration))))

(-> world-outbox--form-p (t) boolean)
(defun world-outbox--form-p (form)
  "Return true when FORM is a complete outbox snapshot: a send's copies not yet in their inboxes."
  (and (listp form)
       (eq (first form) ':outbox)
       (sexp-store:plist-schema-p (rest form)
                                 :required-keys  '(:version :id :pending)
                                 :allowed-keys   '(:version :id :pending)
                                 :keyword-keys-p t)
       (eql (getf (rest form) :version) *world-outbox-version*)
       (non-empty-string-p (getf (rest form) :id))
       (let ((pending (getf (rest form) :pending)))
         (and (proper-list-p pending)
              (every (lambda (entry)
                       (and (consp entry)
                            (non-empty-string-p (first entry))
                            (world-delivery--record-p (rest entry))))
                     pending)
              t))))

(-> world-outbox--store (configuration string) sexp-store:snapshot-store)
(defun world-outbox--store (configuration identifier)
  "Describe the outbox snapshot of the send IDENTIFIER and its paths."
  (let ((pathname (world-outbox-pathname configuration identifier)))
    (ensure-directories-exist pathname)
    (make-instance
     'sexp-store:snapshot-store
     :pathname      pathname
     :lock-pathname (readable-state-lock-pathname pathname (format nil "~A.lock" identifier))
     :initial-state (lambda () nil)
     :validator     #'world-outbox--form-p
     :decoder       (lambda (form)
                      (mapcar (lambda (entry)
                                (cons (first entry)
                                      (world-delivery--record->delivery (rest entry))))
                              (getf (rest form) :pending)))
     :encoder       (lambda (pairs)
                      (list :outbox
                            :version *world-outbox-version*
                            :id      identifier
                            :pending (mapcar (lambda (pair)
                                               (cons (first pair)
                                                     (world-delivery--record (rest pair))))
                                             pairs))))))

(-> world-outbox--transact
    (configuration string function &key (:publish (option function))) t)
(defun world-outbox--transact (configuration identifier update &key publish)
  "Apply UPDATE to send IDENTIFIER's fresh pending copies, then PUBLISH under the same lock."
  (handler-case
      (sexp-store:store-transact (world-outbox--store configuration identifier) update
                                 :publish publish)
    (sexp-store:store-error (cause)
      (world--store-error cause))))

(-> world-outbox-write (configuration string list) null)
(defun world-outbox-write (configuration identifier pairs)
  "Record the send IDENTIFIER with PAIRS, its (CHANNEL-ID . DELIVERY) copies still to deliver."
  (world-outbox--transact configuration identifier
                          (lambda (current)
                            (declare (ignore current))
                            (values pairs nil t)))
  nil)

(-> world-outbox-pending (configuration string) list)
(defun world-outbox-pending (configuration identifier)
  "Return the (CHANNEL-ID . DELIVERY) copies of send IDENTIFIER not yet in their inboxes."
  (handler-case
      (values (sexp-store:store-read (world-outbox--store configuration identifier)))
    (sexp-store:store-error (cause)
      (world--store-error cause))))

(-> world-outbox-identifiers (configuration) list)
(defun world-outbox-identifiers (configuration)
  "Return the send identifiers with outbox snapshot files."
  (let ((directory (merge-pathnames "world/outbox/" (config :data-root configuration))))
    (if (uiop:directory-exists-p directory)
        (mapcar #'pathname-name (uiop:directory-files directory "*.sexp"))
        nil)))

(-> world-message--deliver (configuration string) (values list list))
(defun world-message--deliver (configuration identifier)
  "Deliver send IDENTIFIER's pending copies under its outbox lock.

Return the reached channels and (CHANNEL-ID . CONDITION) pairs for refused
inbox appends. Retain refused copies for retry. Always read pending copies
under the lock, so a stale resumer cannot repeat a completed send.
The lock order is outbox then inbox; receipt handlers release the inbox
lock before resuming sends."
  (destructuring-bind (delivered refused)
      (world-outbox--transact
       configuration identifier
       (lambda (pending)
         (let ((delivered nil)
               (refused   nil)
               (kept      nil))
           (dolist (pair pending)
             (handler-case
                 (progn
                   (world-inbox-append configuration (first pair) (list (rest pair)))
                   (push (first pair) delivered))
               (world-error (condition)
                 (push pair kept)
                 (push (cons (first pair) condition) refused))))
           (values (nreverse kept)
                   (list (nreverse delivered) (nreverse refused))
                   (not (null delivered)))))
       :publish (lambda (pending)
                  (unless pending
                    (uiop:delete-file-if-exists (world-outbox-pathname configuration identifier)))))
    (values delivered refused)))

(-> world-message-resume (configuration &key (:notify-p boolean) (:local-channel (option string))) list)
(defun world-message-resume (configuration &key (notify-p t) local-channel)
  "Deliver the copies earlier sends left in the outbox and return the channels that received one.

With NOTIFY-P, notify their hosts except LOCAL-CHANNEL, which the caller serves."
  (let ((reached (loop for identifier in (world-outbox-identifiers configuration)
                       append (world-message--deliver configuration identifier))))
    (when (and notify-p reached)
      (world-message-notify configuration (remove local-channel reached :test #'equal)))
    reached))


;;;; -- Model-Facing Text --

(-> world-delivery-label (world-delivery) string)
(defun world-delivery-label (delivery)
  "Return DELIVERY as a lifecycle notice or a labeled, quoted message."
  (if (eq (world-delivery-event delivery) ':idle-subscription)
      (format nil "[Agent lifecycle: @~A finished working in channel ~A.]"
              (world-delivery-sender-name delivery)
              (conversation-identifier-display (world-delivery-source delivery)))
      (format nil "[Message from ~A ~A]~%~{> ~A~^~%~}"
              (if (eq (world-delivery-sender-kind delivery) ':human)
                  "the person"
                  (format nil "@~A (~A)"
                          (world-delivery-sender-name delivery)
                          (conversation-identifier-display (world-delivery-sender delivery))))
              (let ((target (conversation-identifier-display (world-delivery-target delivery))))
                (ecase (world-delivery-kind delivery)
                  (:post
                   (format nil "to channel ~A, where you reside" target))
                  (:subscription
                   (format nil "to channel ~A, which you subscribe to" target))
                  (:mention
                   (format nil "to channel ~A, mentioning you" target))
                  (:notice
                   (format nil "to channel ~A, for the person" target))))
              (uiop:split-string (world-delivery-text delivery) :separator '(#\Newline)))))

(-> world-delivery-human-post-p (world-delivery) boolean)
(defun world-delivery-human-post-p (delivery)
  "Return true for a post addressed directly to its channel by the person."
  (and (eq (world-delivery-kind delivery) ':post)
       (eq (world-delivery-sender-kind delivery) ':human)))

(-> world-delivery-input (world-delivery) (or string user-message-input))
(defun world-delivery-input (delivery)
  "Return the person's direct input or labeled relayed text, with any attachments."
  (let ((text       (if (world-delivery-human-post-p delivery)
                        (world-delivery-text delivery)
                        (world-delivery-label delivery)))
        (images     (world-delivery-images delivery))
        (submission (world-delivery-submission delivery)))
    (if (or images submission)
        (user-message-input-create :text            text
                                   :image-pathnames (mapcar #'pathname images)
                                   :submission      submission)
        text)))

(-> world-delivery-steering-input (world-delivery) (values agent-steering-input &optional))
(defun world-delivery-steering-input (delivery)
  "Return DELIVERY as steering input that records the same request as a delivery between turns."
  (agent-steering-input-create :identifier        (world-delivery-pending-identifier delivery)
                               :content           (world-delivery-input delivery)
                               :operation-request (world-delivery-request delivery)))

(-> world-delivery-request (world-delivery) list)
(defun world-delivery-request (delivery)
  "Return the portable operation-request metadata the transcript shows for DELIVERY."
  (let ((message (list :id          (world-delivery-identifier delivery)
                       :sender      (world-delivery-sender delivery)
                       :sender-name (world-delivery-sender-name delivery)
                       :source      (world-delivery-source delivery)
                       :target      (world-delivery-target delivery)
                       :kind        (world-delivery-kind delivery)
                       :mentions    (copy-list (world-delivery-mentions delivery)))))
    (when (world-delivery-event delivery)
      (setf (getf message :event) (world-delivery-event delivery)))
    (list :operation "channel"
          :summary   (world-delivery-text delivery)
          :message   message)))


;;;; -- Mentions --

(-> world-message-participant
    (world string &key (:sender (option participant)) (:name-first-p boolean)) (option participant))
(defun world-message-participant (world designator &key sender name-first-p)
  "Return the participant DESIGNATOR names by identifier, display identifier or unique name.

With NAME-FIRST-P, an explicit @name takes precedence over a matching ID.
With SENDER, @parent names the participant its message to its parent
reaches; see `world-message-parent-recipient'."
  (let ((canonical (handler-case (identifier-normalize designator)
                     (identifier-error ()
                       nil))))
    (or (and sender
             (world-handle-reserved-p designator)
             (world-message-parent-recipient world sender))
        (and name-first-p (world--participant-name-target world designator))
        (let ((participant (or (world-participant-find world designator)
                               (and canonical (world-participant-find world canonical)))))
          (and participant (participant-residence participant) participant))
        (and (not name-first-p) (world--participant-name-target world designator)))))

(-> world-message-parent-recipient (world participant) (option participant))
(defun world-message-parent-recipient (world sender)
  "Return the participant a message from SENDER to @parent reaches.

Follow the recorded ancestry to the first active participant, or the person."
  (let ((current (let ((parent (participant-parent sender)))
                   (and parent (world-participant-find world parent)))))
    (loop while current
          do (if (participant-residence current)
                 (return current)
                 (setf current (let ((parent (participant-parent current)))
                                 (and parent (world-participant-find world parent)))))
          finally (return (world-human-participant world)))))

(-> world-mention-boundary-p (string (integer 0)) boolean)
(defun world-mention-boundary-p (text at)
  "Return true when the @ at index AT of TEXT begins a mention rather than continuing a word.

A mention starts the text or follows a character other than a letter,
digit, period, hyphen, underscore, plus sign, slash or backslash.
For example, alice@bob.com is not a mention."
  (or (zerop at)
      (let ((before (char text (1- at))))
        (not (or (alphanumericp before)
                 (member before '(#\. #\- #\_ #\+ #\/ #\\)))))))

(-> world-mention-end (string (integer 0)) (integer 0))
(defun world-mention-end (text at)
  "Return the index after the designator of the mention beginning with the @ at AT in TEXT."
  (or (position-if-not (lambda (character)
                         (or (alphanumericp character)
                             (member character '(#\- #\_))))
                       text :start (1+ at))
      (length text)))

(-> world-message--to-child-p (world participant string) boolean)
(defun world-message--to-child-p (world sender channel-identifier)
  "Return true when a child of SENDER resides in CHANNEL-IDENTIFIER."
  (not (null (find (participant-identifier sender)
                   (world-channel-residents world channel-identifier)
                   :key #'participant-parent :test #'equal))))

(-> world-message-mentions
    (world string &key (:sender (option participant)) (:channel (option string))) list)
(defun world-message-mentions (world text &key sender channel)
  "Return the identifiers of the participants TEXT mentions as @name or @identifier.

An @ immediately after a letter or digit, as in alice@bob.com, mentions
nobody. With SENDER, @parent mentions the participant its message to its
parent reaches. Said in CHANNEL where a child of SENDER resides, @parent
mentions nobody: the child reads it as SENDER's own name, as in an instruction
to report to @parent, so it must not reach SENDER's parent or the person."
  (let ((mentions   nil)
        (start      0)
        (to-child-p (and sender channel (world-message--to-child-p world sender channel))))
    (loop
      (let ((at (position #\@ text :start start)))
        (unless at (return))
        (let* ((end         (world-mention-end text at))
               (designator  (subseq text (1+ at) end))
               (participant (and (world-mention-boundary-p text at)
                                 (plusp (length designator))
                                 (not (and to-child-p (world-handle-reserved-p designator)))
                                 (world-message-participant world designator :sender sender :name-first-p t))))
          (when (and participant
                     (not (member (participant-identifier participant) mentions
                                  :test #'string=)))
            (push (participant-identifier participant) mentions))
          (setf start (max end (1+ at))))))
    (nreverse mentions)))


;;;; -- Sending --

(-> world-message--text (t &key (:images-p boolean)) string)
(defun world-message--text (text &key images-p)
  "Return bounded TEXT, allowing an empty body when the message has images."
  (unless (and (stringp text) (<= (length text) *world-message-text-limit*)
               (or images-p (non-empty-string-p text)))
    (error 'world-error
           :message   (format nil "A channel message requires text (up to ~D characters) or an image."
                              *world-message-text-limit*)
           :pathname  nil
           :operation ':send))
  text)

(-> world-message-plan
    (world &key (:sender participant) (:channel channel) (:text string) (:mentions list)
                (:identifier string) (:now timestamp) (:post-p boolean)
                (:source (option string)) (:images list) (:submission list)
                (:intent (member nil :queue :steering)))
    list)
(defun world-message-plan (world &key sender channel text mentions identifier
                                      (now (get-universal-time)) (post-p t) source images submission intent)
  "Return the deliveries one message from SENDER to CHANNEL produces, as (CHANNEL-ID . DELIVERY) pairs.

The channel itself gets a post for its residents. Except for the sender, each
mentioned participant residing elsewhere gets a copy in its residence channel,
one per channel. Without POST-P the channel gets nothing because the message
was said there already. SOURCE is the channel the message was said from, the
sender's residence unless given: the person resides in the inbox but speaks
in the channel on screen. Only the addressed human post carries submission
provenance and steering intent."
  (let ((target  (channel-identifier channel))
        (pairs   nil)
        (covered (unless post-p (list (channel-identifier channel)))))
    (labels ((deliver (destination kind)
               "Plan one copy of KIND for DESTINATION unless it has one already."
               (unless (member destination covered :test #'string=)
                 (push destination covered)
                 (let ((human-post-p (and (eq kind ':post) (eq (participant-kind sender) ':human))))
                   (push (cons destination
                               (make-instance 'world-delivery
                                              :identifier  identifier
                                              :time        now
                                              :sender      (participant-identifier sender)
                                              :sender-name (participant-name sender)
                                              :sender-kind (participant-kind sender)
                                              :source      (or source (participant-residence sender))
                                              :target      target
                                              :text        text
                                              :images      images
                                              :mentions    mentions
                                              :kind        kind
                                              :submission  (and human-post-p submission)
                                              :intent      (and human-post-p intent)))
                         pairs)))))
      ;; A participant speaking in its own residence does not read it back.
      (when (and post-p (not (equal target (participant-residence sender))))
        (deliver target ':post))
      (dolist (mention mentions)
        (let ((mentioned (world-participant-find world mention)))
          (when (and mentioned
                     (participant-residence mentioned)
                     (not (string= mention (participant-identifier sender))))
            ;; Deliver a copy for the person to the inbox, not to an agent.
            (deliver (participant-residence mentioned)
                     (if (eq (participant-kind mentioned) ':human) ':notice ':mention))))))
    (nreverse pairs)))

(-> world-message-notify (configuration list) list)
(defun world-message-notify (configuration channel-identifiers)
  "Tell the live process serving each of CHANNEL-IDENTIFIERS to read its inbox.

Returns the identifiers that were reached. A channel nobody serves keeps its
inbox until a process installs its conversation. When one of them is the
person's inbox, every channel the world server serves shows the new unread
count."
  (let ((records (handler-case (world-terminal-endpoint-records configuration)
                   (error ()
                     nil)))
        (reached nil))
    (dolist (channel-identifier channel-identifiers)
      (when-let ((record (find channel-identifier records
                               :key  (lambda (entry) (getf (rest (rest entry)) :session-id))
                               :test #'equal)))
        (handler-case
            (progn
              (image-daemon:daemon-message-call (rest record)
                                                :request-tag ':world-terminal-request
                                                :action      ':channel
                                                :id          channel-identifier
                                                :sender      channel-identifier
                                                :receiver    channel-identifier
                                                :payload     nil
                                                :timeout     2)
              (push channel-identifier reached))
          (error ()
            nil))))
    (when (world-message--person-inbox-among-p configuration channel-identifiers)
      (application-world-notify-person configuration))
    (when *world-message-unserved-function*
      (dolist (channel-identifier channel-identifiers)
        (unless (member channel-identifier reached :test #'string=)
          (funcall *world-message-unserved-function* channel-identifier))))
    (nreverse reached)))

(-> world-message--person-inbox-among-p (configuration list) boolean)
(defun world-message--person-inbox-among-p (configuration channel-identifiers)
  "Return true when the person's inbox is one of CHANNEL-IDENTIFIERS, false when the world cannot be read."
  (let ((inbox (handler-case (world-inbox-channel (world-load configuration))
                 (autolith-error ()
                   nil))))
    (and inbox
         (member (channel-identifier inbox) channel-identifiers :test #'string=)
         t)))

(-> world-message-send
    (configuration &key (:sender string) (:channel string) (:text string) (:mentions list)
                        (:notify-p boolean) (:now timestamp) (:post-p boolean)
                        (:source (option string)) (:images list) (:submission list)
                        (:intent (member nil :queue :steering)) (:local-channel (option string)))
    list)
(defun world-message-send (configuration &key sender channel text mentions (notify-p t)
                                             (now (get-universal-time)) (post-p t) source images
                                             submission intent local-channel)
  "Send TEXT from participant SENDER to CHANNEL and return :ID, :CHANNELS, :PENDING and :NOTIFIED.

The outbox records each send before delivery. A copy an inbox refuses, or a
crash skips, resumes under the same ID. MENTIONS adds to the @mentions in TEXT.
Without POST-P the target gets no post. LOCAL-CHANNEL is serviced by the caller
and needs no notification."
  (world-message-resume configuration :notify-p notify-p :local-channel local-channel)
  (let* ((world       (world-load configuration))
         (participant (world--require-active-participant world sender ':send))
         (target      (world-channel-designated world channel))
         (text        (world-message--text
                       (if (and images (not (eq (participant-kind participant) ':human)))
                           (format nil "~{[Image #~D] ~}~A"
                                   (loop for n from 1 to (length images) collect n) text)
                           text)
                       :images-p (not (null images))))
         (paths       (mapcar #'image-input-validate-pathname images))
         (identifier  (make-identifier))
         (mentioned   (append (world-message-mentions world text
                                                      :sender  participant
                                                      :channel (channel-identifier target))
                              (loop for designator in mentions
                                    for found = (world-message-participant world designator
                                                                          :sender participant)
                                    do (unless found
                                         (error 'world-error
                                                :message    (format nil "No participant is named ~A." designator)
                                                :pathname   nil
                                                :operation  ':send
                                                :identifier designator))
                                    collect (participant-identifier found))))
         (attachments nil)
         (published-p nil))
    (unwind-protect
         (progn
           (dolist (path paths)
             (push (image-input-prepare
                    path (merge-pathnames "world/images/" (config :data-root configuration)))
                   attachments))
           (when-let ((pairs (world-message-plan
                              world
                              :sender     participant
                              :channel    target
                              :text       text
                              :images     (mapcar (lambda (attachment)
                                                    (namestring (image-attachment-pathname attachment)))
                                                  (reverse attachments))
                              :mentions   (remove-duplicates mentioned :test #'string= :from-end t)
                              :identifier identifier
                              :now        now
                              :post-p     post-p
                              :source     source
                              :submission submission
                              :intent     intent)))
             (world-outbox-write configuration identifier pairs)
             (setf published-p t))
           (multiple-value-bind (delivered refused)
               (world-message--deliver configuration identifier)
             (list :id       identifier
                   :channels delivered
                   :pending  (mapcar #'first refused)
                   :notified (and notify-p (world-message-notify
                                            configuration (remove local-channel delivered :test #'equal))))))
      (unless published-p
        (conversation--delete-image-attachments attachments)))))

(-> world-message-send-human
    (configuration &key (:channel string) (:input (or string user-message-input)) (:mentions list)
                        (:source (option string)) (:prefer-steering-p boolean) (:local-channel (option string)))
    list)
(defun world-message-send-human (configuration &key channel input mentions source (prefer-steering-p t) local-channel)
  "Send the person's INPUT through the channel outbox, preserving its attachments and submission."
  (let ((person (world-human-participant (world-load configuration))))
    (unless person
      (error 'world-error :message "No person is in the world yet." :operation ':send))
    (world-message-send configuration :sender        (participant-identifier person)
                                      :channel       channel
                                      :text          (user-message-input-text input)
                                      :images        (user-message-input-image-pathnames input)
                                      :submission    (user-message-input-submission input)
                                      :intent        (if prefer-steering-p ':steering ':queue)
                                      :mentions      mentions
                                      :source        source
                                      :local-channel local-channel)))

(-> world-message-idle-wakeups (configuration string) null)
(defun world-message-idle-wakeups (configuration channel)
  "Record and deliver one idle wakeup per subscribing residence outside CHANNEL."
  (let* ((world (world-load configuration))
         (agent (find ':agent (world-channel-residents world channel) :key #'participant-kind)))
    (when agent
      (let* ((identifier (make-identifier))
             (now        (get-universal-time))
             (pairs      nil))
        (dolist (subscriber (world-channel-subscribers world channel))
          (let ((target (participant-residence subscriber)))
            (unless (or (equal target channel) (assoc target pairs :test #'string=))
              (push (cons target
                          (make-instance 'world-delivery
                                         :identifier  identifier
                                         :time        now
                                         :sender      (participant-identifier agent)
                                         :sender-name (participant-name agent)
                                         :sender-kind ':agent
                                         :source      channel
                                         :target      target
                                         :kind        (if (eq (participant-kind subscriber) ':human) ':notice ':post)
                                         :event       ':idle-subscription
                                         :text        (format nil "@~A finished working"
                                                              (participant-name agent))))
                    pairs))))
        (when pairs
          (world-outbox-write configuration identifier pairs)
          (world-message-notify configuration (world-message--deliver configuration identifier))))))
  nil)


;;;; -- Steering Delivery --

(-> world-inbox-steering-take
    (configuration &key (:channel string) (:conversation conversation) (:taken hash-table))
    list)
(defun world-inbox-steering-take (configuration &key channel conversation taken)
  "Return unread relay messages as labeled steering input for CONVERSATION.

TAKEN remembers what this process took, so each message is taken once.
Deliveries CONVERSATION already recorded are settled on the way. Direct human
posts use the controller's steering lane instead; notices never steer."
  (multiple-value-bind (pending settled)
      (world-inbox-unsettled configuration channel conversation)
    (when settled
      (world-inbox-settle configuration channel settled)
      (dolist (identifier settled)
        (remhash (world-delivery-receipt identifier) taken)))
    (loop for delivery in pending
          for identifier = (world-delivery-pending-identifier delivery)
          unless (or (eq (gethash identifier taken) ':taken)
                     (eq (world-delivery-kind delivery) ':notice)
                     (world-delivery-human-post-p delivery))
            collect (progn
                      (setf (gethash identifier taken) ':taken)
                      (world-delivery-steering-input delivery)))))

(-> world-inbox-steering-ack
    (configuration &key (:channel string) (:identifier string) (:taken hash-table))
    boolean)
(defun world-inbox-steering-ack (configuration &key channel identifier taken)
  "Settle the delivery IDENTIFIER names in CHANNEL's inbox, or return NIL for other input.

Settling makes room in the inbox, so a send that found it full is resumed
at once."
  (when (world-delivery-pending-identifier-p identifier)
    (world-inbox-settle configuration channel
                        (list (world-delivery-receipt-delivery identifier)))
    (remhash identifier taken)
    (world-message-resume configuration)
    t))
