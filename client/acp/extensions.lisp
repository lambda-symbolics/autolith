(in-package #:autolith)

(define-condition acp-extension-unavailable (error)
  ((reason :initarg :reason :reader acp-extension-unavailable-reason :type string
           :documentation "The reason the editor operation is unavailable."))
  (:documentation "An ACP frontend operation is unavailable."))

(-> acp-json->native (t) t)
(defun acp-json->native (value)
  "Return bounded native JSON values or signal invalid ACP parameters."
  (handler-case (application-client--json-data value)
    (application-client-invalid-argument (condition)
      (agentcomms:acp-invalid-params (autolith-error-message condition)))
    (portable-value-error ()
      (agentcomms:acp-invalid-params "The JSON value exceeds its structural limit."))))

(-> acp-extension--copy (t) t)
(defun acp-extension--copy (value)
  "Copy a bounded boundary value before interpreting its native or JSON shape."
  (handler-case
      (portable-value-map
       value
       (lambda (item child)
         (typecase item
           (null
            nil)
           ((satisfies argo:json-false-p)
            (argo:json-false))
           (string
            (when (> (length item) 262144)
              (error 'acp-extension-unavailable :reason "The extension string exceeds its character limit."))
            (copy-seq item))
           ((or symbol rational float character pathname)
            item)
           (hash-table
            (let ((copy (make-hash-table :test #'equal)))
              (maphash (lambda (key member)
                         (unless (or (stringp key) (symbolp key))
                           (error 'acp-extension-unavailable :reason "An extension object key is invalid."))
                         (setf (gethash (funcall child key) copy) (funcall child member)))
                       item)
              copy))
           (vector
            (map 'vector child item))
           (t
            (error 'acp-extension-unavailable :reason "The value has no extension representation."))))
       :containers-p t :proper-lists-p t :list #'identity
       :maximum-depth 32 :maximum-nodes 16384 :list-node-policy ':container)
    (portable-value-error ()
      (error 'acp-extension-unavailable :reason "The extension value exceeds its structural limit."))))

(-> acp-extension--key (symbol) string)
(defun acp-extension--key (key)
  "Spell a native field as an ACP camelCase member, omitting a predicate suffix."
  (let* ((name (string-downcase (symbol-name key)))
         (end  (if (uiop:string-suffix-p name "-p") (- (length name) 2) (length name))))
    (with-output-to-string (stream)
      (loop with uppercase-p = nil
            for character across (subseq name 0 end)
            do (if (char= character #\-)
                   (setf uppercase-p t)
                   (progn
                     (write-char (if uppercase-p (char-upcase character) character) stream)
                     (setf uppercase-p nil)))))))

(-> acp-extension-value (t) t)
(defun acp-extension-value (value)
  "Encode bounded native values, retaining ACP arrays, false booleans and nulls."
  (labels ((plist-p (item)
             (and (consp item) (evenp (length item))
                   (loop for key in item by (partial #'nthcdr 2) always (keywordp key))))

           (encode (item &optional field parent)
             (cond
               ((or (and field (uiop:string-suffix-p (string-downcase (symbol-name field)) "-p"))
                    (member field '(:accepted :complete :truncated))
                    (and (eq field ':value) (equal (getf parent :type) "boolean")))
                (if (and item (not (argo:json-false-p item))) t (argo:json-false)))
               ((and (eq field ':argument-schema) (member (getf parent :kind) '(:tool :command)))
                (if (eq (getf parent :kind) ':tool)
                    (encode item)
                    (agentcomms:json-object "type" "array" "items" (agentcomms:json-object))))
               ((and (eq field ':updates) (equal (getf parent :format) "acp-session-update"))
                (map 'vector #'encode item))
               ((and (eq field ':source) (getf parent :name) (getf parent :type))
                (cond
                  ((equal item "override")
                   "explicit")
                  ((equal item "durable")
                   "saved")
                  (t
                   (encode item))))
               ((or (member field '(:items :options :choices :aliases :descendant-ids :shell-logs
                                    :records :permission-modes :interactions :steps :activities))
                    (and (eq field ':value) (equal (getf parent :name) "extra-skill-roots")))
                (map 'vector (lambda (member)
                               (if (and (eq field ':options) (equal (getf parent :type) "boolean"))
                                   (if member t (argo:json-false))
                                   (encode member)))
                     item))
               ((and (eq field ':next-offset) (eq item ':null))
                ':null)
               ((null item)
                nil)
               ((argo:json-false-p item)
                (argo:json-false))
               ((eq item ':null)
                nil)
               ((eq item t)
                t)
               ((stringp item)
                item)
               ((and (eq field ':state) (symbolp item))
                (case item
                  (:queued
                   "pending")
                  (:finalizing
                   "running")
                  (:success
                   "completed")
                  (:aborted
                   "cancelled")
                  (otherwise
                   (string-downcase (symbol-name item)))))
               ((and (eq field ':next-cursor) (integerp item))
                (princ-to-string item))
               ((symbolp item)
                (string-downcase (symbol-name item)))
               ((and (realp item) (not (or (integerp item) (floatp item))))
                (princ-to-string item))
               ((pathnamep item)
                (namestring item))
               ((characterp item)
                (string item))
               ((hash-table-p item)
                (let ((object (agentcomms:json-object)))
                  (maphash (lambda (key member)
                             (setf (gethash (if (symbolp key) (acp-extension--key key) key) object)
                                   (encode member)))
                           item)
                  object))
               ((plist-p item)
                (let ((object (agentcomms:json-object)))
                 (loop for (key member) on item by (partial #'nthcdr 2)
                       do (setf (gethash (acp-extension--key key) object)
                                (encode member key item)))
                 object))
               ((or (consp item) (vectorp item))
                (map 'vector #'encode item))
               (t
                 item))))
    (encode (acp-extension--copy value))))

(-> acp-extension-result (keyword &key (:value t) (:report (option string))
                                     (:condition-type (option string))) hash-table)
(defun acp-extension-result (outcome &key value report condition-type)
  "Construct a typed ACP outcome without retaining a condition or executable form."
  (agentcomms:json-object
   "outcome" (string-downcase (symbol-name outcome))
   "value" (when (member outcome '(:ok :result-unavailable)) (acp-extension-value value))
   "report" (when report (subseq report 0 (min 2000 (length report))))
   "conditionType" condition-type))

(-> acp-extension-rpc-error (world-mux-request-error) hash-table)
(defun acp-extension-rpc-error (condition)
  "Return the ACP outcome for a public native error."
  (let ((code (world-mux-request-error-code condition)))
    (acp-extension-result (case code
                            ((:unsupported :unavailable)
                             ':unsupported)
                            (:result-unavailable
                             ':result-unavailable)
                            (otherwise
                             ':condition))
                          :value          (when (eq code ':result-unavailable)
                                            (world-mux-request-error-details condition))
                          :report         (autolith-error-message condition)
                          :condition-type (string-downcase (symbol-name code)))))

(-> acp-extension--offset (t) (integer 0))
(defun acp-extension--offset (cursor)
  "Decode a nonnegative offset from a JSON integer or decimal string."
  (let ((offset (typecase cursor
                  (null
                   0)
                  (integer
                   cursor)
                  (string
                   (parse-integer cursor :junk-allowed t)))))
    (unless (and (typep offset '(integer 0))
                 (or (not (stringp cursor)) (string= cursor (princ-to-string offset))))
      (agentcomms:acp-invalid-params "The offset must be a nonnegative integer."))
    offset))

(-> acp-extension--catalogue-position (t) (values (option integer) integer))
(defun acp-extension--catalogue-position (cursor)
  "Return the revision and offset of a catalogue continuation, or NIL and zero."
  (unless cursor
    (return-from acp-extension--catalogue-position (values nil 0)))
  (let* ((separator (and (stringp cursor) (position #\: cursor)))
         (revision  (when separator (parse-integer cursor :end separator :junk-allowed t)))
         (offset    (when separator (parse-integer cursor :start (1+ separator) :junk-allowed t))))
    (unless (and (typep revision '(and fixnum (integer 1)))
                 (typep offset '(and fixnum (integer 1)))
                 (string= cursor (format nil "~D:~D" revision offset)))
      (agentcomms:acp-invalid-params "Invalid conversation cursor."))
    (values revision offset)))

(-> acp-extension-conversations (acp-session hash-table) list)
(defun acp-extension-conversations (session params)
  "Return a page of matching ACP conversations from one catalogue revision."
  (multiple-value-bind (revision offset)
      (acp-extension--catalogue-position (agentcomms:acp-field params "cursor"))
    (let* ((cwd        (agentcomms:acp-field params "cwd" :type ':string))
           (directory  (when cwd (namestring (uiop:ensure-directory-pathname cwd))))
           (limit      (or (agentcomms:acp-field params "limit" :type ':integer) 50))
           (remaining  limit)
           (items      nil)
           (connection (channel-subscription-connection session)))
      (unless (<= 1 limit 100)
        (agentcomms:acp-invalid-params "The conversation page limit must be between 1 and 100."))
      (let ((next
              (loop named scan
                    for page = (handler-case
                                   (world-mux-call connection ':catalogue
                                                   :fields (list* :offset offset :limit 100 :details-p t
                                                                  (when revision (list :revision revision))))
                                 (world-mux-interrupted (condition)
                                   (acp-mux-interrupted condition)))
                    do (when (getf page :stale-p)
                         (agentcomms:acp-invalid-params
                          "The conversation cursor expired. Request the first page without a cursor."))
                       (setf revision (getf page :revision))
                       (loop for row in (getf page :records)
                             for position from offset
                             for workspace = (getf row :workspace)
                             when (and (eq (getf row :kind) ':channel)
                                       (or (null directory)
                                           (and workspace
                                                (string= directory (namestring (uiop:ensure-directory-pathname workspace))))))
                               ;; Resume at the next match so the last page needs no empty follow-up.
                               do (when (zerop remaining)
                                    (return-from scan position))
                                  (decf remaining)
                                  (push (list :id (getf row :channel-id) :title (getf row :title)
                                              :display-id (getf row :display-id) :directory workspace
                                              :preview (getf row :preview) :user-turn-count (getf row :user-turn-count)
                                              :live-p (getf row :live-p) :model (getf row :model)
                                              :created-at (getf row :created-at) :last-activity-at (getf row :last-activity-at))
                                        items))
                       (setf offset (getf page :next-offset))
                    while offset)))
        (list :items       (nreverse items)
              :next-cursor (when next (format nil "~D:~D" revision next)))))))

(-> acp-extension--command-argument (t) t)
(defun acp-extension--command-argument (argument)
  "Decode the ACP keyword wrapper or an ordinary JSON argument."
  (if (and (hash-table-p argument) (= 1 (hash-table-count argument))
           (nth-value 1 (gethash "keyword" argument)))
      (let ((name (gethash "keyword" argument)))
        (unless (non-empty-string-p name)
          (agentcomms:acp-invalid-params "Invalid command keyword."))
        (or (find-symbol (string-upcase name) '#:keyword)
            (agentcomms:acp-invalid-params "Unknown command keyword.")))
      (acp-json->native argument)))

(-> acp-extension--arguments (keyword hash-table &optional (option keyword)) list)
(defun acp-extension--arguments (command params &optional operation-kind)
  "Decode extension parameters as named native arguments."
  (flet ((field (name &optional type required-p)
           (if type
               (agentcomms:acp-field params name :type type :required-p required-p)
               (agentcomms:acp-field params name :required-p required-p)))

         (identifier ()
           (agentcomms:acp-field params "jobId" :type ':string :required-p t)))
    (case command
      ((:state :settings :models :operations)
       nil)
      (:set-setting
       (let ((revision (field "revision" ':string)))
         (append (list :name  (field "name" ':string t)
                       :value (acp-json->native (field "value" nil t)))
                 (when revision (list :revision revision)))))
      (:invoke
       (let ((name      (field "operation" ':string t))
             (arguments (field "arguments")))
         (list :operation name :arguments
               (ecase operation-kind
                 (:command
                  (unless (or (null arguments) (and (vectorp arguments) (not (stringp arguments))))
                    (agentcomms:acp-invalid-params "Command arguments must be an array."))
                  (map 'list #'acp-extension--command-argument arguments))
                 (:tool
                  (unless (or (null arguments) (hash-table-p arguments))
                    (agentcomms:acp-invalid-params "Tool arguments must be an object."))
                  (if arguments
                      (loop for key being the hash-keys of (acp-json->native arguments) using (hash-value value)
                            append (list key (application-client--json-scalar value)))
                      nil))))))
      (:jobs
       (list :cursor (acp-extension--offset (field "cursor")) :limit (field "limit" ':integer)))
      ((:job :job-cancel)
       (list :job-id (identifier)))
      (:job-transcript
       (let* ((output (or (field "output" ':string) "text"))
              (kind   (cond
                        ((string= output "text")
                         ':text)
                        ((string= output "structured")
                         ':structured)
                        (t
                         (agentcomms:acp-invalid-params "Transcript output must be text or structured."))))
              (offset (or (field "offset" ':integer) 0)))
         (list :job-id (identifier) :output kind :offset offset :limit (field "limit" ':integer))))
      (:resource
       (list :uri (field "uri" ':string t)
             :start-line (field "startLine" ':integer) :line-count (field "lineCount" ':integer)
             :byte-offset (field "byteOffset" ':integer) :byte-count (field "byteCount" ':integer))))))

(-> acp-extension--invocation-outcome (list) hash-table)
(defun acp-extension--invocation-outcome (completion)
  "Return the editor outcome of a completed native invocation."
  (let* ((missing (gensym))
         (result  (getf completion :result missing)))
    (case (getf completion :outcome)
      (:done
       (if (eq result missing)
           (acp-extension-result ':result-unavailable :report "The invocation finished without a result.")
         (acp-extension-result ':ok :value (list :result (if (eq result ':false) (argo:json-false) result)))))
      (:cancelled
       (acp-extension-result ':cancelled))
      (otherwise
       (let* ((failure (when (listp result) (getf result :error)))
              (code    (getf failure :code)))
         (acp-extension-result ':condition
                               :report         (or (getf failure :message) "The invocation failed.")
                               :condition-type (when (keywordp code)
                                                 (string-downcase (symbol-name code)))))))))

(-> acp-extension--operation-catalogue (list) list)
(defun acp-extension--operation-catalogue (catalogue)
  "Restore the terminal metadata expected by editors for headless operations."
  (list :items (loop for row in (getf catalogue :items)
                     collect (list* :terminal-owning-p            nil
                                    :terminal-without-arguments-p (and (eq (getf row :kind) ':command)
                                                                      (not (getf row :accepts-empty-p)))
                                    row))))

(-> acp-extension--confirm-delete (acp-session list) boolean)
(defun acp-extension--confirm-delete (session scope)
  "Ask the editor to confirm the exact resolved SCOPE. Only JSON true authorizes submission."
  (let ((connection (agentcomms:acp-agent-connection (acp-session-service session))))
    (unless connection
      (error 'agentcomms:acp-connection-closed))
    (let ((answer (handler-case
                      (agentcomms:connection-request
                       connection "_autolith/confirmDelete"
                       (agentcomms:json-object
                        "sessionId" (channel-subscription-identifier session)
                        "source" (getf scope :source) "target" (getf scope :target)
                        "channels" (coerce (getf scope :channels) 'vector) "title" (getf scope :title)))
                    (agentcomms:acp-remote-error ()
                      (error 'acp-extension-unavailable :reason "The editor did not provide Delete confirmation.")))))
      (eq t (agentcomms:json-get answer "confirmed")))))

(-> acp-extension--delete-route (acp-session) world-mux-route)
(defun acp-extension--delete-route (session)
  "Return the route eligible for a new Delete. Hold the subscription lock."
  (unless (and (not (acp-service-closed-p (acp-session-service session)))
               (not (acp-session-deletion-ticket session))
               (channel-subscription-connection-id session)
               (not (channel-subscription-closing-p session))
               (not (channel-subscription-closed-p session))
               (channel-subscription-route session))
    (error 'agentcomms:acp-state-error :message "The ACP session cannot submit Delete."))
  (channel-subscription-route session))

(-> acp-extension--await-delete (acp-session world-mux-ticket list) list)
(defun acp-extension--await-delete (session ticket scope)
  "Wait for the physical receipt and close SESSION only when that receipt removes its source."
  (let* ((receipt (world-mux-await-call (channel-subscription-connection session) ticket))
         (source  (getf scope :source))
         (removed (member source (getf scope :channels) :test #'equal))
         (id      (world-mux-ticket-operation-id ticket)))
    (unless (and (eq (getf receipt :status) ':deleted)
                 (equal source (getf receipt :source))
                 (equal (getf scope :target) (getf receipt :target))
                 (equal id (getf receipt :operation-id))
                 (eq (not (null removed)) (not (null (getf receipt :destination)))))
      (error 'world-mux-interrupted :message             "The Delete receipt did not match the confirmed scope."
                                    :identifier          (autolith-protocol::world-mux-ticket-identifier ticket)
                                    :method              ':delete-channel
                                    :operation-id        id
                                    :possibly-executed-p t))
    (when removed (channel-subscription-close session))
    receipt))

(-> acp-extension--delete (acp-session list) hash-table)
(defun acp-extension--delete (session arguments)
  "Resolve, confirm and submit one Delete. A request that loses its reply is never resent."
  (when (rest arguments)
    (agentcomms:acp-invalid-params "Delete takes at most one target."))
  (let ((target (first arguments)))
    (when (and arguments (not (and (stringp target) (plusp (length target)))))
      (agentcomms:acp-invalid-params "The Delete target must be a nonempty string."))
    (let* ((source     (channel-subscription-identifier session))
           (connection (channel-subscription-connection session))
           (route      (with-lock-held ((channel-subscription-lock session))
                         (acp-extension--delete-route session)))
           (ticket     nil))
      (handler-case
          (let ((scope (world-mux-call connection ':resolve-channel-deletion :channel-id source :route route
                                                                             :fields (when target (list :target target)))))
            (unless (equal source (getf scope :source))
              (error 'agentcomms:acp-state-error :message "The Delete scope did not match the session."))
            (unless (acp-extension--confirm-delete session scope)
              (return-from acp-extension--delete (acp-extension-result ':cancelled)))
            (unwind-protect
                 (progn
                   (with-lock-held ((channel-subscription-lock session))
                     (unless (eq route (acp-extension--delete-route session))
                       (error 'agentcomms:acp-state-error :message "The channel route changed during Delete confirmation."))
                     (setf ticket (world-mux-begin-call
                                   connection ':delete-channel :channel-id source :route route
                                   :fields   (list :source source :target (getf scope :target)
                                                   :channels (getf scope :channels)))
                           (acp-session-deletion-ticket session) ticket))
                   (acp-extension-result ':ok :value (list :result (acp-extension--await-delete session ticket scope))))
              (when ticket
                (when (with-lock-held ((channel-subscription-lock session))
                        (setf (acp-session-deletion-ticket session) nil)
                        (channel-subscription-closed-p session))
                  (channel-subscription-forget session)))))
        (world-mux-interrupted (condition)
          (acp-mux-interrupted condition))))))

(-> acp-extension-call (acp-session keyword hash-table) hash-table)
(defun acp-extension-call (session command params)
  "Translate ACP parameters and encode a plain native result as an ACP outcome."
  (when (eq command ':conversations)
    (return-from acp-extension-call
      (acp-extension-result ':ok :value (acp-extension-conversations session params))))
  (let ((operation-kind nil)
        (delete-p       nil))
    (when (eq command ':invoke)
      (let* ((name    (agentcomms:acp-field params "operation" :type ':string :required-p t))
             (catalog (channel-subscription-call session ':operations))
             (row     (find-if (lambda (item)
                                 (or (string-equal name (getf item :name))
                                     (member name (getf item :aliases) :test #'string-equal)))
                               (getf catalog :items))))
        (unless row
          (error 'acp-extension-unavailable :reason "The requested operation does not exist."))
        (setf operation-kind (getf row :kind)
              delete-p       (and (eq operation-kind ':command) (string-equal "delete" (getf row :name))))))
    (let ((arguments (acp-extension--arguments command params operation-kind)))
      (if (eq command ':invoke)
          (if delete-p
              (acp-extension--delete session (getf arguments :arguments))
              (acp-extension--invocation-outcome (acp-session-await-invocation session arguments)))
          (let ((result (handler-case (apply #'channel-subscription-call session command arguments)
                          (world-mux-request-error (condition)
                            (if (and (eq command ':set-setting)
                                     (member (world-mux-request-error-code condition) '(:permission-denied :not-found)))
                                (error 'acp-extension-unavailable :reason (autolith-error-message condition))
                                (error condition))))))
            (acp-extension-result
             ':ok :value (case command
                           (:state
                            ;; For ACP, use the observed input count instead of the modeline estimate.
                            (let* ((usage (getf result :usage))
                                   (input (getf usage :input)))
                              (setf (getf usage :context-used) input
                                    (getf usage :context-measured-p) (not (null input))))
                            (list* :plan-present-p (not (null (getf result :plan))) result))
                           (:operations
                            (acp-extension--operation-catalogue result))
                           (:job-transcript
                            (if (eq (getf arguments :output) ':structured)
                                (acp-extension-job-structured-page result)
                                result))
                           (otherwise
                            result))))))))

(defparameter *acp-extension-methods*
  '(("_autolith/state" :state :server)
    ("_autolith/settings" :settings :server)
    ("_autolith/models" :models :server)
    ("_autolith/set-setting" :set-setting :server)
    ("_autolith/operations" :operations :server)
    ("_autolith/invoke" :invoke :server)
    ("_autolith/conversations" :conversations :server)
    ("_autolith/jobs" :jobs :server)
    ("_autolith/job" :job :server)
    ("_autolith/job-transcript" :job-transcript :server)
    ("_autolith/job-cancel" :job-cancel :server)
    ("_autolith/resource" :resource :server)
    ("_autolith/steer" acp-extension-steer :client)
    ("_autolith/queue" acp-extension-queue :client))
  "ACP wire methods and their native commands or local handlers.")

(-> acp-extension-capabilities () hash-table)
(defun acp-extension-capabilities ()
  "Describe the installed ACP wire handlers."
  (agentcomms:json-object
   "schemaVersion" 1
   "methods" (coerce (cons "_autolith/capabilities"
                            (loop for (name handler kind) in *acp-extension-methods*
                                  when (or (eq kind ':server) (fboundp handler))
                                    collect name))
                     'vector)
   "features" (agentcomms:json-object
                "events" t "sessionScoped" t
                "turnEvents" t
                "deleteConfirmation" "_autolith/confirmDelete"
                "resourceSchemes" (vector "workspace" "shell-log")
                "automaticContinuation" t)))
