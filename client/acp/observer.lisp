(in-package #:autolith)

;;;; -- ACP Presentation of Channel Events --

(defstruct acp-approval-offer
  "One approval revision offered on a physical world connection."
  revision connection-id editor-connection editor-request-id)

(-> acp-tool-identifier (t) string)
(defun acp-tool-identifier (identifier)
  "Return a printable ACP identity for an opaque tool call identifier."
  (if (stringp identifier)
      identifier
      (with-standard-io-syntax (prin1-to-string identifier))))

(-> acp-tool-kind (string) keyword)
(defun acp-tool-kind (name)
  "Map a native tool's operation to an ACP presentation category."
  (cond
    ((string= name "resource.read")
     ':read)
    ((string= name "resource.edit")
     ':edit)
    ((string= name "shell.run")
     ':execute)
    ((uiop:string-prefix-p "search." name)
     ':search)
    ((string= name "web.run")
     ':search)
    ((string= name "web_extra.gist")
     ':fetch)
    ((string= name "plan.update")
     ':think)
    (t
     ':other)))

(-> acp-tool--argument-preview (t) string)
(defun acp-tool--argument-preview (value)
  "Render a bounded argument summary before sanitizing or measuring display cells."
  (let ((text (cond
                ((stringp value)
                 (take 192 value))
                ((hash-table-p value)
                 (format nil "{~D fields}" (hash-table-count value)))
                ((and (vectorp value) (plusp (length value)) (every #'stringp value))
                 (let ((joined (format nil "~{~A~^ ~}"
                                       (map 'list
                                            (lambda (item)
                                              (take 192 item))
                                            (take 4 value)))))
                   (take 192 joined)))
                ((vectorp value)
                 (format nil "[~D items]" (length value)))
                ((and (integerp value) (> (integer-length value) 64))
                 "<integer>")
                (t
                 (json-encode value)))))
    (text-cell-prefix (sanitize-text text :single-line-p t) 48)))

(-> acp-tool-title (string t) string)
(defun acp-tool-title (name arguments)
  "Return NAME with a bounded, single-line preview of its principal argument."
  (let* ((key     (when (json-object-p arguments)
                    (or (find-if (lambda (key) (nth-value 1 (gethash key arguments)))
                                 '("forms" "form" "command" "uri" "query" "patterns" "path"
                                   "url" "system" "name" "task" "text"))
                        (first (sort (loop for key being the hash-keys of arguments
                                          collect key)
                                     #'string<)))))
         (preview (when key
                    (acp-tool--argument-preview (gethash key arguments)))))
    (if (non-empty-string-p preview)
        (format nil "~A · ~A" name preview)
        name)))


;;;; -- Sending --

(-> acp-plain-text->markdown (string) string)
(defun acp-plain-text->markdown (text)
  "Fence literal terminal TEXT for Markdown clients, including adjacent chunks."
  (let ((run          0)
        (fence-length 3))
    (loop for character across text
          do (setf run (if (char= character #\`) (1+ run) 0)
                   fence-length (max fence-length (1+ run))))
    (let ((fence (make-string fence-length :initial-element #\`)))
      (format nil "~2%~Atext~%~A~&~A~2%" fence text fence))))

(-> acp-session--send (acp-session hash-table) null)
(defun acp-session--send (session update)
  "Send one session UPDATE to the editor, coalescing thoughts."
  (unless (acp-service-closed-p (acp-session-service session))
    (with-lock-held ((acp-session-update-lock session))
      (handler-case
          (agentcomms:update-buffer-send (acp-session-update-buffer session) update)
        (agentcomms:acp-connection-closed ()
          nil))))
  nil)

(-> acp-session-flush (acp-session) null)
(defun acp-session-flush (session)
  "Deliver pending thoughts before a permission request or a prompt's answer."
  (unless (acp-service-closed-p (acp-session-service session))
    (with-lock-held ((acp-session-update-lock session))
      (handler-case
          (agentcomms:update-buffer-flush (acp-session-update-buffer session))
        (agentcomms:acp-connection-closed ()
          nil))))
  nil)

(-> acp-extension-notify (acp-session string &optional t) null)
(defun acp-extension-notify (session kind &optional data)
  "Send an ordered extension event, ignoring a connection that is gone."
  (with-lock-held ((acp-session-extension-lock session))
    (unless (acp-service-closed-p (acp-session-service session))
      (handler-case
          (agentcomms:agent-client-notify
           (acp-session-service session) "_autolith/event"
           (agentcomms:json-object
            "sessionId" (channel-subscription-identifier session)
            "sequence" (incf (acp-session-extension-sequence session))
            "kind" kind "data" (if data (acp-extension-value data) (agentcomms:json-object))))
        (agentcomms:acp-error ()
          nil))))
  nil)

(-> acp-record-update (list &key (:skip (integer 0)) (:job-p boolean)) (option hash-table))
(defun acp-record-update (record &key (skip 0) job-p)
  "Convert RECORD to an ACP update. Skip SKIP characters already sent. Use job transcript presentation if JOB-P."
  (let* ((data (getf record :data))
         (kind (getf record :kind))
         (text (application-client-data-text data)))
    (case kind
      (:tool-call
       (let* ((name      (getf data :name))
              (arguments (acp-extension-value (getf data :arguments))))
         (agentcomms:acp-update-tool-call
          (agentcomms:acp-tool-call
           (acp-tool-identifier (getf data :call-id)) (acp-tool-title name arguments)
            :name name :kind (acp-tool-kind name)
            :status (if job-p ':pending ':in-progress) :raw-input arguments))))
      (:tool-result
       (let ((output (or text "")))
         (agentcomms:acp-update-tool-call-progress
          (agentcomms:acp-tool-call-update
           (acp-tool-identifier (getf data :call-id))
           :status     (if (member (getf data :status) '(:ok :success :completed)) ':completed ':failed)
           :raw-output output
           :content    (list (agentcomms:acp-tool-call-content (agentcomms:acp-text-content output)))))))
      ((:message :thought :input :output :notice :compaction)
       (when (and (stringp text) (or job-p (< skip (length text))) (not (getf data :automatic-p)))
         (let* ((suffix  (subseq text skip))
                (content (agentcomms:acp-text-content
                          (if (member kind '(:input :output :notice :compaction))
                              (acp-plain-text->markdown suffix)
                              suffix))))
           (case kind
             (:thought
              (agentcomms:acp-update-agent-thought content))
             (:message
              (if (eq (getf data :role) ':user)
                  (agentcomms:acp-update-user-message content)
                  (agentcomms:acp-update-agent-message content)))
             (otherwise
              (agentcomms:acp-update-agent-message content)))))))))

(-> acp-session--source-record (acp-session list (integer 0)) null)
(defun acp-session--source-record (session record skip)
  "Present source windows in order after the already presented SKIP characters."
  (let* ((data      (getf record :data))
         (reference (getf data :source-reference))
         (source    (getf reference :source-id))
         (cursor    (getf record :cursor))
         (length    (getf reference :length))
         (revision  (getf reference :revision)))
    (unless (and (stringp source) (stringp revision) (equal cursor (getf reference :cursor))
                 (typep length '(integer 0)) (eql 0 (getf data :start))
                 (eql length (getf data :end)) (not (getf data :active-p)))
      (acp-session--recovery-gap session))
    (loop with offset = (min length skip)
          while (< offset length)
          do (let* ((page (channel-subscription-call session ':source-read :source-id source
                                                      :record-cursor cursor :after offset
                                                      :limit                          (application-transcript-source-window-limit)))
                    (text (getf page :text))
                    (end  (getf page :end)))
               (unless (and (equal source (getf page :source-id)) (equal cursor (getf page :cursor))
                            (equal revision (getf page :revision))
                            (eql length (getf page :length)) (eql offset (getf page :start))
                            (stringp text) (typep end '(integer 0)) (< offset end)
                            (<= end length) (= (length text) (- end offset)))
                 (acp-session--recovery-gap session))
               (let ((chunk (copy-list record))
                     (body  (copy-list data)))
                 (remf body :source-reference)
                 (setf (getf body :text) text (getf body :start) offset (getf body :end) end
                       (getf chunk :data) body)
                 (when-let ((update (acp-record-update chunk)))
                   (acp-session--send session update)
                   (when (eq (getf record :kind) ':thought)
                     (acp-session-flush session))))
               (setf offset end
                     (acp-session-source-progress session) (list cursor revision end))))
    (setf (acp-session-source-progress session) nil))
  nil)

(-> acp-session--record (acp-session list &key (:skip (integer 0)) (:own-p boolean)) null)
(defun acp-session--record (session record &key (skip 0) own-p)
  "Present RECORD once and track the durable cursor and active stream offsets."
  (destructuring-bind (sequence ordinal) (getf record :order)
    (let* ((data       (getf record :data))
           (kind       (getf record :kind))
           (identifier (getf record :id))
           (active-p   (getf data :active-p))
           (durable-p  (zerop ordinal))
           (stream     (when active-p (gethash identifier (acp-session-streams session)))))
      (when (and durable-p (<= sequence (acp-session-record-sequence session)))
        (return-from acp-session--record nil))
      (when (and (acp-session-source-progress session)
                 (or durable-p (equal (getf record :cursor) (first (acp-session-source-progress session)))))
        (destructuring-bind (cursor revision offset) (acp-session-source-progress session)
          (unless (and (equal cursor (getf record :cursor))
                       (equal revision
                              (or (getf (getf data :source-reference) :revision)
                                  (when (stringp (getf data :text))
                                    (application-transcript-source--revision (getf data :text))))))
            (acp-session--recovery-gap session))
          (setf skip (max skip offset))))
      (when stream
        (let ((end   (getf stream :end))
              (start (getf data :start)))
          (when (< end start)
            (acp-session--recovery-gap session))
          (setf skip (max skip (- end start)))))
      (case kind
        (:tool-call
         (setf (acp-session-tool-call session) (acp-tool-identifier (getf data :call-id))))
        (:tool-result
         (when (equal (acp-session-tool-call session) (acp-tool-identifier (getf data :call-id)))
           (setf (acp-session-tool-call session) nil))))
      (unless (and own-p (eq kind ':message) (eq (getf data :role) ':user))
        (if (getf data :source-reference)
            (acp-session--source-record session record skip)
            (when-let ((update (acp-record-update record :skip skip)))
              (acp-session--send session update))))
      (when active-p
        (setf (gethash identifier (acp-session-streams session))
              (list :kind kind :role (getf data :role)
                    :end (max (getf stream :end 0) (getf data :end)))))
      (when durable-p
        (setf (acp-session-record-cursor session) (getf record :cursor)
              (acp-session-record-sequence session) sequence
              (acp-session-source-progress session) nil))))
  nil)

(-> acp-session--recovery-gap (acp-session) nil)
(defun acp-session--recovery-gap (session)
  "Tell the editor when live transcript recovery cannot continue, then signal failure."
  (let ((message "Could not recover the live transcript. Reload the session to read saved history."))
    (acp-session--send session (agentcomms:acp-update-agent-message (agentcomms:acp-text-content message)))
    (error 'channel-subscription-unavailable :message message)))

(-> acp-session--append (acp-session list) null)
(defun acp-session--append (session data)
  "Present the portion of a transcript append not already delivered."
  (let* ((stream (gethash (getf data :id) (acp-session-streams session)))
         (offset (getf data :offset))
         (text   (getf data :text)))
    (unless stream
      (acp-session--recovery-gap session))
    (let* ((end  (getf stream :end))
           (skip (max 0 (- end offset))))
      (when (< end offset)
        (acp-session--recovery-gap session))
      (when-let ((update (acp-record-update
                          (list :kind (getf stream :kind)
                                :data (list :role (getf stream :role) :text text))
                          :skip skip)))
        (acp-session--send session update))
      (setf (getf stream :end) (max end (+ offset (length text))))))
  nil)

(-> acp-session--replace-records (acp-session list boolean) null)
(defun acp-session--replace-records (session data own-p)
  "Apply canonical records and skip the streamed prefix of each replacement."
  (let ((seen    (make-hash-table :test #'equal))
        (records (getf data :records)))
    (dolist (association (getf data :streams))
      (let ((end (getf (gethash (getf association :id) (acp-session-streams session)) :end 0)))
        (dolist (identifier (getf association :records))
          (let* ((record (find identifier records :test #'equal :key (lambda (item) (getf item :id))))
                 (data   (getf record :data))
                 (text   (application-client-data-text data)))
            (when (stringp text)
              (setf (gethash identifier seen) (max 0 (- end (getf data :start 0))))
              (decf end (getf data :end (length text))))))))
    (dolist (identifier (getf data :remove-ids))
      (remhash identifier (acp-session-streams session)))
    (dolist (record records)
      (acp-session--record session record :own-p own-p :skip (gethash (getf record :id) seen 0))))
  nil)

(-> acp-session--replay-through (acp-session (integer 0) &key (:single-page-p boolean)) null)
(defun acp-session--replay-through (session sequence &key single-page-p)
  "Present the durable history through SEQUENCE. If SINGLE-PAGE-P is true, require it to fit one page."
  (when (< (acp-session-record-sequence session) sequence)
    (loop with cursor = (acp-session-record-cursor session)
          for page = (channel-subscription-call session ':history :after cursor :limit 64
                                                :through-record-sequence sequence)
          for records = (getf page :records)
          for more-p = (getf page :more-p)
          for next = (getf page :next-cursor)
          do (loop with previous = (acp-session-record-sequence session)
                   for record in records
                   for (number ordinal) = (getf record :order)
                   unless (and (integerp number) (eql ordinal 0) (< previous number)
                               (<= number sequence) (getf record :cursor))
                     do (acp-session--recovery-gap session)
                   do (setf previous number))
             (unless (if more-p
                         (and (not single-page-p) next (not (equal cursor next))
                              (equal next (getf (first (last records)) :cursor)))
                         (eql sequence (getf page :through-record-sequence)))
               (acp-session--recovery-gap session))
             (dolist (record records) (acp-session--record session record))
          while more-p
          do (setf cursor next))
    (setf (acp-session-record-sequence session) sequence))
  nil)

(defmethod channel-subscription-prepare-attachment ((session acp-session) cut &key replay-p)
  "Present history and stream records from CUT before retained events."
  (declare (ignore replay-p))
  (acp-session--withdraw-approvals session)
  (let* ((status    (getf cut :status))
         (captured  (shiftf (acp-session-load-cut session) nil))
         (initial-p (or captured (eq status ':fresh)))
         (snapshot  (getf (if (eq status ':resumed) captured cut) :snapshot))
         (streams   (getf snapshot :streams)))
    (when (eq status ':reset-required)
      ;; The cut does not identify a running turn or prove how it ended.
      (unless (zerop (hash-table-count (acp-session-turn-epochs session)))
        (acp-session--recovery-gap session))
      (maphash (lambda (id stream)
                 (when (and (plusp (getf stream :end))
                            (not (find id streams :test #'equal :key (lambda (record) (getf record :id)))))
                   (acp-session--recovery-gap session)))
               (acp-session-streams session))
      (dolist (record streams)
        (when (and (not captured) (plusp (getf (getf record :data) :start 0))
                   (not (gethash (getf record :id) (acp-session-streams session))))
          (acp-session--recovery-gap session)))
      (acp-session--replay-through session (getf cut :record-sequence)
                                   :single-page-p (not (acp-session-loaded-p session))))
    (when snapshot
      (when (and (eq status ':fresh) (not (acp-session-loaded-p session)))
        (dolist (record (getf (getf snapshot :history) :records)) (acp-session--record session record))
        (setf (acp-session-record-sequence session) (getf cut :record-sequence)))
      (dolist (record streams) (acp-session--record session record))
      (acp-session--state session (getf snapshot :state) :initial-p (not (null initial-p)))))
  nil)

(defmethod channel-subscription-attachment-ready ((session acp-session) cut connection-id)
  "Offer approvals from CUT after retained transcript events supply the tool context."
  (dolist (approval (if (eq (getf cut :status) ':resumed)
                        (getf cut :interactions)
                        (getf (getf (getf cut :snapshot) :state) :interactions)))
    (acp-session--offer-approval session approval connection-id))
  nil)

(-> acp-session--state (acp-session list &key (:initial-p boolean)) null)
(defun acp-session--state (session state &key initial-p)
  "Present the permission mode and any plan change in STATE."
  (let ((mode (getf state :permission-mode))
        (plan (getf state :plan)))
    (when (getf state :permission-modes)
      (setf (acp-session-modes session) (getf state :permission-modes)))
    (when (and mode (not (eq mode (acp-session-mode session))))
      (setf (acp-session-mode session) mode)
      (unless initial-p
        (acp-session--send session (agentcomms:acp-update-current-mode (string-downcase (symbol-name mode))))))
    (when (or initial-p (not (equal plan (acp-session-plan session))))
      (setf (acp-session-plan session) plan)
      (acp-session--send
       session
       (agentcomms:acp-update-plan
        (mapcar (lambda (step)
                  (agentcomms:acp-plan-entry (getf step :text)
                                             :status (ecase (getf step :status)
                                                        (:pending
                                                         ':pending)
                                                        (:doing
                                                         ':in-progress)
                                                        (:done
                                                         ':completed))))
                (getf plan :steps))))))
  nil)

(-> acp-session--present-work (acp-session keyword list) null)
(defun acp-session--present-work (session topic fields)
  "Present matching turn boundaries without assigning a concurrent epoch to an inline completion."
  (let* ((data       (getf fields :data))
         (key        (or (getf data :submission-id) (getf fields :operation-id)))
         (epochs     (acp-session-turn-epochs session))
         (epoch      (gethash key epochs))
         (finished-p (eq topic ':work-finished))
         (source     (case (getf data :kind)
                       ((:client-operation :client-work)
                        ':invoke)
                       (:job-completion
                        ':completion)
                       (otherwise
                        (or (getf data :source) ':prompt)))))
    (when (and (not epoch) (zerop (hash-table-count epochs)))
      (setf epoch (incf (acp-session-turn-sequence session)))
      (unless finished-p (setf (gethash key epochs) epoch))
      (acp-extension-notify session "turn"
                            (list :state ':running :operation-id (getf fields :operation-id)
                                  :epoch epoch :source source :outcome ':null)))
    (when finished-p
      (acp-session-flush session)
      (when epoch
        (remhash key epochs)
        (acp-extension-notify session "turn"
                              (list :state ':idle :operation-id (getf fields :operation-id)
                                    :epoch epoch :source source
                                    :outcome (case (getf data :outcome)
                                               (:done
                                                ':end-turn)
                                               (:failed
                                                ':condition)
                                               (otherwise
                                                (getf data :outcome)))))))
    (acp-extension-notify session "state"))
  nil)

(defmethod channel-subscription-present-event ((session acp-session) event)
  "Convert semantic channel events to ACP updates in delivery order."
  (let* ((fields (rest event))
         (topic  (getf fields :topic))
         (data   (getf fields :data)))
    (case topic
      (:transcript
       (let ((own-p (with-lock-held ((channel-subscription-lock session))
                      (and (channel-subscription-operation-id session)
                           (equal (getf fields :operation-id) (channel-subscription-operation-id session))))))
         (ecase (getf data :op)
           (:insert
            (dolist (record (getf data :records)) (acp-session--record session record :own-p own-p)))
           (:append
            (acp-session--append session data))
           (:replace
            (acp-session--replace-records session data own-p)))))
      (:state
       (acp-session--state session data)
       (acp-extension-notify session "state"))
      ((:work-started :work-finished)
       (acp-session--present-work session topic fields))
      ((:interaction-opened :interaction-updated)
       (let ((connection-id (with-lock-held ((channel-subscription-lock session))
                              (channel-subscription-connection-id session))))
         (when connection-id
           (acp-session--offer-approval session data connection-id))))
      (:interaction-settled
       (acp-session--withdraw-approvals session (getf data :id)))))
  nil)

(-> acp-session--offer-approval (acp-session list string) null)
(defun acp-session--offer-approval (session approval connection-id)
  "Schedule one editor request per approval revision on CONNECTION-ID."
  (when (eq (getf approval :kind) ':approval)
    (let* ((id        (getf approval :id))
           (revision  (getf approval :revision))
           (tool-call (acp-session-tool-call session))
           (offer     (with-lock-held ((channel-subscription-lock session))
                        (let* ((approvals (acp-session-approvals session))
                               (previous  (gethash id approvals)))
                          (when (and (equal connection-id (channel-subscription-connection-id session))
                                     (not (or (channel-subscription-closed-p session)
                                              (channel-subscription-closing-p session)))
                                     (or (not previous) (< (acp-approval-offer-revision previous) revision)))
                            ;; Cancel and replace the old offer under the same lock.
                            (when previous (acp-approval--cancel-request previous))
                            (setf (gethash id approvals)
                                  (make-acp-approval-offer :revision revision :connection-id connection-id)))))))
      (when offer
        (make-thread (lambda () (acp-session--approve session approval :tool-call tool-call :offer offer))
                     :name "Autolith ACP approval"))))
  nil)

(-> acp-session--withdraw-approvals (acp-session &optional (option string)) null)
(defun acp-session--withdraw-approvals (session &optional id)
  "Withdraw approval ID, or all approvals if ID is NIL, and wake any editor request waiters."
  ;; Serialize withdrawal with request registration so neither misses the other.
  (with-lock-held ((channel-subscription-lock session))
    (let ((approvals (acp-session-approvals session)))
      (if id
          (when-let ((offer (gethash id approvals)))
            (remhash id approvals)
            (acp-approval--cancel-request offer))
          (progn
            (maphash (lambda (id offer)
                       (declare (ignore id))
                       (acp-approval--cancel-request offer))
                     approvals)
            (clrhash approvals)))))
  nil)

(-> acp-approval--cancel-request (acp-approval-offer) null)
(defun acp-approval--cancel-request (offer)
  "Wake the outgoing editor request waiter for OFFER."
  ;; The public cancellation call only notifies the peer. Wake the local waiter
  ;; independently because the peer can ignore that notification.
  (when-let ((connection (acp-approval-offer-editor-connection offer)))
    (with-lock-held ((agentcomms::acp-connection-lock connection))
      (when-let ((request (gethash (acp-approval-offer-editor-request-id offer)
                                  (agentcomms::acp-connection-pending connection))))
        (unless (agentcomms::acp-pending-request-done-p request)
          (remhash (acp-approval-offer-editor-request-id offer) (agentcomms::acp-connection-pending connection))
          (setf (agentcomms::acp-pending-request-failure request) (make-condition 'agentcomms:acp-request-cancelled)
                (agentcomms::acp-pending-request-done-p request) t)
          (condition-notify (agentcomms::acp-pending-request-condition request))))))
  nil)

(-> acp-session--approval-route (acp-session string acp-approval-offer) (option world-mux-route))
(defun acp-session--approval-route (session id offer)
  "Return the route if OFFER is current for ID."
  (when (and (eq offer (gethash id (acp-session-approvals session)))
             (equal (acp-approval-offer-connection-id offer) (channel-subscription-connection-id session))
             (not (or (channel-subscription-closed-p session)
                      (channel-subscription-closing-p session)
                      (acp-service-closed-p (acp-session-service session)))))
    (channel-subscription-route session)))

(-> acp-session--permission-option (list) hash-table)
(defun acp-session--permission-option (choice)
  "Return the ACP permission option for CHOICE."
  (let ((id (getf choice :id)))
    (agentcomms:acp-permission-option
     id (getf choice :label)
     (cond
       ((member id '("once" "allow-once") :test #'equal)
        ':allow-once)
       ((member id '("deny" "reject-once") :test #'equal)
        ':reject-once)
       (t
        ':allow-always)))))

(-> acp-session--approve (acp-session list &key (:tool-call (option string)) (:offer acp-approval-offer)) null)
(defun acp-session--approve (session approval &key tool-call offer)
  "Ask the editor to decide APPROVAL and answer only while OFFER is current."
  (let* ((id            (getf approval :id))
         (connection    (channel-subscription-connection session))
         (connection-id (acp-approval-offer-connection-id offer))
         (content       (getf approval :content))
         (choices       (getf content :choices))
         (title         (getf approval :title))
         (report        (agentcomms:acp-tool-call
                         (or tool-call (format nil "approval:~A" id)) title
                         :name title :kind (if (eq (getf content :kind) ':command) ':execute ':other)
                         :status ':pending :raw-input (agentcomms:json-object "request" (getf content :entry)))))
    ;; Wait until the route is installed.
    (with-lock-held ((channel-subscription-attachment-lock session)) nil)
    (acp-session-flush session)
    ;; Hold the subscription lock while checking that the offer is current.
    (unless (with-lock-held ((channel-subscription-lock session))
              (when-let ((route (acp-session--approval-route session id offer)))
                (with-lock-held ((world-mux-connection-lock connection))
                  (and (not (world-mux-connection-reason connection))
                       (world-mux-route-ready-p route)
                       (not (world-mux-route-close-reason route))
                       (equal connection-id (getf (world-mux-connection-hello connection) :connection-id))))))
      (return-from acp-session--approve nil))
    (handler-case
        (progn
          (when (getf approval :detail-available-p)
            (setf (gethash "rawInput" report)
                  (agentcomms:json-object
                   "request" (channel-subscription-interaction-detail session approval :entry-only-p t))))
          (when (channel-view--approval-card-p content)
            (let ((request (channel-view--complete-request session approval)))
              (unless request
                (return-from acp-session--approve nil))
              (acp-session--send
               session
               (agentcomms:acp-update-agent-message
                (agentcomms:acp-text-content
                 (acp-plain-text->markdown
                   (acp-session--external-approval-text (getf request :content))))))
              (acp-session-flush session))))
      (world-mux-request-error (condition)
        (unless (eq (world-mux-request-error-code condition) ':conflict)
          (error condition))
        (return-from acp-session--approve nil))
      ((or channel-subscription-unavailable world-mux-interrupted) ()
        (return-from acp-session--approve nil)))
    (multiple-value-bind (action choice)
        (acp-session--request-approval session :id id :offer offer :report report :choices choices)
      (when action
        (handler-case
            ;; Check the offer and enqueue the answer under the same lock.
            (let ((ticket (with-lock-held ((channel-subscription-lock session))
                            (when-let ((route (acp-session--approval-route session id offer)))
                              (world-mux-begin-call
                               connection ':answer-interaction
                               :channel-id (channel-subscription-identifier session) :route route
                               :connection-id connection-id
                               :fields        (list :interaction-id id :revision (acp-approval-offer-revision offer)
                                               :action action :value (or choice ':null)))))))
              (when ticket (world-mux-await-call connection ticket)))
          (world-mux-request-error () nil)
          (world-mux-interrupted () nil)))))
  nil)

(-> acp-session--external-approval-text (list) string)
(defun acp-session--external-approval-text (content)
  "Return the permission header, fields, and any warning from approval CONTENT."
  (with-output-to-string (output)
    (write-line (if (eq (getf content :kind) ':sandbox-grant)
                    "Sandbox permission"
                    "External tool permission")
                output)
    (if-let ((fields (getf content :fields)))
      (dolist (field fields)
        (format output "~A: ~A~%"
                (sanitize-text (getf field :name) :single-line-p t)
                (sanitize-text (getf field :value))))
      (write-line (sanitize-text (or (getf content :entry) "")) output))
    (when (eq (getf content :kind) ':external-tool)
      (write-string "External execution is not confined by the local command sandbox." output))))

(-> acp-session--request-approval
    (acp-session &key (:id string) (:offer acp-approval-offer) (:report hash-table) (:choices list))
    (values (member nil :choose :cancel) (option string)))
(defun acp-session--request-approval (session &key id offer report choices)
  "Return the explicit editor action and selected choice, or two NILs if no answer is available."
  (let ((connection (agentcomms:acp-agent-connection (acp-session-service session)))
        (request-id nil))
    (unless connection
      (return-from acp-session--request-approval (values nil nil)))
    (handler-case
        (handler-case
            (let* ((result   (agentcomms:connection-request
                              connection "session/request_permission"
                              (agentcomms:json-object
                               "sessionId" (channel-subscription-identifier session)
                               "toolCall" report
                               "options" (map 'vector #'acp-session--permission-option choices))
                              :timeout nil
                              :on-sent (lambda (identifier)
                                         (setf request-id identifier)
                                          ;; Check and register the offer under one lock.
                                         (with-lock-held ((channel-subscription-lock session))
                                           (unless (acp-session--approval-route session id offer)
                                              (return-from acp-session--request-approval (values nil nil)))
                                           (setf (acp-approval-offer-editor-connection offer) connection
                                                 (acp-approval-offer-editor-request-id offer) identifier)))))
                   (outcome  (agentcomms:json-get result "outcome"))
                   (kind     (agentcomms:json-get outcome "outcome"))
                   (selected (agentcomms:json-get outcome "optionId")))
              (cond
                ((and (equal kind "selected") (stringp selected)
                      (find selected choices :key (lambda (row) (getf row :id)) :test #'equal))
                 (values ':choose selected))
                ((and (equal kind "cancelled") (null selected))
                 (values ':cancel nil))
                (t
                 (values nil nil))))
          (agentcomms:acp-request-cancelled ()
            (agentcomms:connection-cancel-request connection request-id)
            (values nil nil)))
      (agentcomms:acp-error () (values nil nil)))))
