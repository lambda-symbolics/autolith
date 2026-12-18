(in-package #:autolith)

;;;; -- Client Transcript History --

(defparameter *application-client-page-byte-target* (* 8 1024 1024)
  "The batching target for transcript pages and deltas. Larger whole records are permitted.")

(defparameter *application-transcript-local-byte-limit* (* 1024 1024)
  "The byte target for settled volatile records. The newest whole record is retained above this target.")

(defstruct (application-transcript-stream
            (:constructor application-transcript--make-stream (record buffer)))
  "An active transcript seed with immutable record metadata and a private growable buffer."
  (record nil :type list :read-only t)
  (buffer (text-buffer-create) :type string :read-only t)
  (end 0 :type (integer 0)))

(-> application-client-history--pathname-scope (pathname) string)
(defun application-client-history--pathname-scope (pathname)
  "Identify the canonical storage root without revealing PATHNAME."
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence
    ':sha256
    (utf8-string-to-octets
     (namestring (conversation-storage-identity-pathname pathname))))))

(-> application-client-history--scope (conversation) string)
(defun application-client-history--scope (conversation)
  "Return the storage scope of CONVERSATION."
  (application-client-history--pathname-scope (conversation-pathname conversation)))

(-> application-transcript--call-id (string string) list)
(defun application-transcript--call-id (scope identifier)
  "Return a bounded identity shared by a tool call and its result."
  (list scope
        (if (<= (length identifier) 256)
            identifier
            (list (ironclad:byte-array-to-hex-string
                   (ironclad:digest-sequence ':sha256 (utf8-string-to-octets identifier)))))))

(-> application-client-history--cursor (string list &optional (option string)) list)
(defun application-client-history--cursor (scope order &optional generation)
  "Name a transcript position in SCOPE and, for volatile positions, GENERATION."
  (if generation
      (list ':volatile scope generation (first order) (second order))
      (list ':durable scope (first order))))

(-> application-client-history--position (t string) (values list (option string)))
(defun application-client-history--position (cursor scope)
  "Return the order and volatile generation of a cursor scoped to SCOPE."
  (cond
    ((and (typep cursor '(cons (eql :durable) (cons string (cons (integer 1) null))))
          (string= (second cursor) scope))
     (values (list (third cursor) 0) nil))
    ((and (typep cursor '(cons (eql :volatile)
                              (cons string (cons string (cons (integer 0) (cons (integer 1) null))))))
          (string= (second cursor) scope))
     (values (list (fourth cursor) (fifth cursor)) (third cursor)))
    (t
     (error 'application-client-invalid-argument :message "Invalid transcript cursor."))))

(-> application-client-history--order< (list list) boolean)
(defun application-client-history--order< (left right)
  "Return true when LEFT precedes RIGHT in transcript order."
  (or (< (first left) (first right))
      (and (= (first left) (first right)) (< (second left) (second right)))))

(-> application-transcript--text (keyword string &rest t) list)
(defun application-transcript--text (format text &rest fields)
  "Build complete text data with character offsets."
  (append (list :format format :text (copy-seq text) :start 0 :end (length text)) fields))

(-> application-transcript--notice (list) list)
(defun application-transcript--notice (spans)
  "Return plain text with semantic ranges and links at character offsets in SPANS."
  (let ((offset 0) (ranges nil) (links nil) (level ':info))
    (let ((text
            (with-output-to-string (stream)
              (dolist (span spans)
                (let* ((style  (terminal-span-style span))
                       (kind   (or (second (assoc style *application-notice-kinds*))
                                   (when (member style *application-notice-roles*) style)))
                       (part   (terminal--spans-text (list span)))
                       (end    (+ offset (length part)))
                       (action (when (termdown:widget-p span)
                                 (application-spans--action style (termdown:widget-action span))))
                       (target (case (first action)
                                 (:insert
                                   ':insert-text)
                                 (:copy
                                   ':copy-text)
                                 (:open-url
                                   ':url))))
                  (case kind
                    (:failure
                      (setf level ':error))
                    (:success
                      (when (eq level ':info) (setf level ':success))))
                  (when (or kind target)
                    (push (list :start offset :end end :kind (or kind ':text)) ranges))
                  (when target
                    (push (list :start offset :end end target (second action)) links))
                  (write-string part stream)
                  (setf offset end))))))
      (append (list :format ':plain :text text :level level)
              (when ranges (list :ranges (nreverse ranges)))
              (when links (list :links (nreverse links)))))))

(-> application-transcript--record (string &key (:order list) (:kind keyword)
                                           (:time (option integer)) (:data list)
                                           (:generation (option string))) list)
(defun application-transcript--record (scope &key order kind time data generation)
  "Build a semantic record whose identifier and exclusive cursor are stable."
  (let ((cursor (application-client-history--cursor scope order generation)))
    (list :id cursor :cursor cursor :order order :kind kind :time time :data data)))

(-> application-transcript--arguments (t) t)
(defun application-transcript--arguments (arguments)
  "Project provider JSON arguments. Return :NULL for malformed provider JSON syntax."
  (handler-case
      (application-client--json-data
       (cond
         ((or (null arguments) (equal arguments ""))
          (json-object))
         ((stringp arguments)
          (json-decode arguments))
         (t
          arguments))
       :owned-p (stringp arguments))
    ((or argo:json-limit-exceeded portable-value-error) ()
      (world-frame--fail ':structure))
    (argo:json-syntax-error () ':null)))

(-> application-transcript--provider (string list (option application)) (values (option keyword) list))
(defun application-transcript--provider (scope properties application)
  "Project the visible content of a provider item without copying its envelope.

Tool namespaces have the display names of APPLICATION if given."
  (let* ((wire (getf properties :wire-json))
         (item (and (stringp wire) (json-decode wire))))
    (when (json-object-p item)
      (let ((type (json-get item "type")))
        (cond
          ((and (equal type "message") (eq (item-role item) ':assistant))
           (let ((text (application--visible-assistant-text item)))
             (when text
               (values ':message (application-transcript--text ':markdown text :role ':assistant)))))
          ((equal type "reasoning")
           (let ((text (response-item-reasoning-summary item)))
             (when text
               (values ':thought (application-transcript--text ':markdown text)))))
          ((member type '("function_call" "web_search_call") :test #'equal)
           (let ((id (or (provider-item-call-identifier item) (json-get item "id"))))
             (when (stringp id)
               (let ((call-id (application-transcript--call-id scope id)))
                 (values ':tool-call
                         (if (equal type "web_search_call")
                             (application-transcript--text ':plain (web-search-call-detail item)
                                                           :name "web_search" :call-id call-id :arguments (json-object))
                             (list :call-id   call-id
                                   :name      (or (function-call-canonical-name item) "tool")
                                   :arguments (application-transcript--arguments (json-get item "arguments")))))))))
          ((equal type "tool_search_output")
           (when-let ((names (if application
                                 (application--tool-search-display-names application item)
                                 (application--tool-search-namespaces item))))
             (values ':notice (application-transcript--text ':plain "" :name "tool-schemas" :names names)))))))))

(-> application-transcript--delivery (list) list)
(defun application-transcript--delivery (message)
  "Return the delivery kind, the channels and the mentioned participants of channel MESSAGE as record data."
  (append (when-let ((kind (getf message :kind)))
            (list :delivery kind))
          (when-let ((target (getf message :target)))
            (list :channel-id target))
          (when-let ((source (getf message :source)))
            (list :source-channel-id source))
          (when-let ((mentions (getf message :mentions)))
            (list :mentioned (mapcar (lambda (identifier) (list :participant-id identifier)) mentions)))))

(-> application-transcript--operation-request (list) (values keyword list))
(defun application-transcript--operation-request (request)
  "Project the visible summary of REQUEST instead of its model-facing wrapper."
  (let* ((message (getf request :message))
         (summary (getf request :summary))
         (text    (if (stringp summary) summary "")))
    (if message
        (let ((author (getf message :sender-name))
              (sender (getf message :sender))
              (idle-p (eq (getf message :event) ':idle-subscription)))
          (values (if idle-p ':notice ':message)
                  (append (if idle-p
                              (application-transcript--text ':plain text :name "idle-subscription")
                              (application-transcript--text ':markdown text :role ':user))
                          (when (stringp author)
                            (list :author author))
                          (when (stringp sender)
                            (list :participant-id sender))
                          (unless idle-p
                            (application-transcript--delivery message)))))
        (let ((label (getf request :operation)))
          (values ':notice
                  (application-transcript--text
                   ':plain text :name "operation"
                   :label             (if (stringp label) label "Operation")))))))

(-> application-transcript--detail (t keyword &optional t) t)
(defun application-transcript--detail (fields key &optional default)
  "Return the value of KEY in FIELDS or DEFAULT for missing or malformed details."
  (if (and (proper-list-p fields) (evenp (length fields)))
      (getf fields key default)
      default))

(-> application-tool-result-display-shell-p (t &optional string) boolean)
(defun application-tool-result-display-shell-p (sections &optional text)
  "Recognize shell stream samples that match TEXT if it is supplied."
  (and (proper-list-p sections) (<= 1 (length sections) 2)
       (loop for section in sections
             for stream in (if (rest sections) '(:stdout :stderr) '(:combined))
             for head = (application-transcript--detail section ':head)
             for tail = (application-transcript--detail section ':tail)
             for omitted = (application-transcript--detail section ':omitted-bytes)
             always (and (eq stream (application-transcript--detail section ':stream))
                         (stringp head) (stringp tail)
                         (typep omitted '(unsigned-byte 64))))
       (or (null text) (string= text (shell-output--text sections)))))

(-> application-transcript--shell-streams (t &optional string) (option list))
(defun application-transcript--shell-streams (sections &optional text)
  "Return the public stream samples. If TEXT is supplied, require an exact match."
  (when (if text
            (application-tool-result-display-shell-p sections text)
            (application-tool-result-display-shell-p sections))
    (list :output-streams
          (loop for section in sections
                collect (list :stream (getf section :stream) :head (getf section :head)
                              :tail (getf section :tail) :omitted-bytes (getf section :omitted-bytes))))))

(-> application-tool-result-display--plist-p (t list) boolean)
(defun application-tool-result-display--plist-p (fields keys)
  "Return true if FIELDS is a proper plist of distinct keys from KEYS."
  (and (proper-list-p fields) (evenp (length fields))
       (loop with seen = nil
             for key in fields by #'cddr
             always (and (member key keys) (not (member key seen)))
             do (push key seen))))

(-> application-tool-result-display-evaluation-p (t) boolean)
(defun application-tool-result-display-evaluation-p (sections)
  "Recognize evaluation strings and restart pairs in public display data."
  (and (consp sections)
       (application-tool-result-display--plist-p sections '(:condition :output :backtrace :restarts :retry :values))
       (loop for (key value) on sections by #'cddr
             always (if (eq key ':restarts)
                        (and (proper-list-p value)
                             (every (lambda (pair) (typep pair '(cons string (cons string null)))) value))
                        (stringp value)))
       (cond
         ((getf sections :condition)
          (not (member ':values sections)))
         ((member ':values sections)
          (not (or (getf sections :restarts) (getf sections :retry) (getf sections :backtrace))))
         (t
          (and (= (length sections) 2) (non-empty-string-p (getf sections :backtrace)))))))

(-> application-tool-result-display-details-p (t) boolean)
(defun application-tool-result-display-details-p (details)
  "Recognize the outer pair of the public result display contract."
  (and (proper-list-p details) (= (length details) 2)
       (not (null (member (first details) '(:evaluation :output-streams :resource-edit))))))

(-> application-tool-result-display--evaluation-text-p (string string list) boolean)
(defun application-tool-result-display--evaluation-text-p (name text sections)
  "Return true if TEXT matches canonical evaluation text or the output of BOUNDED-STRING for NAME."
  (labels ((text-p (expected)
             (or (string= text expected)
                 (string= text (bounded-string expected))
                 ;; The overflow URI is the final token of the producer notice.
                 ;; Rebuild that notice and compare the entire string.
                 (let ((space (position #\Space text :from-end t)))
                   (and space
                        (string= text
                                 (bounded-string
                                  expected :overflow-uri-function
                                  (lambda (complete)
                                    (declare (ignore complete))
                                    (subseq text (1+ space)))))))))

           (failure-text-p (expected)
             (or (text-p expected) (text-p (format nil "~A failed: ~A" name expected)))))
    (cond
      ((getf sections :condition)
       (if (or (getf sections :restarts) (getf sections :retry))
           (and (getf sections :retry)
                (not (getf sections :output)) (not (getf sections :backtrace))
                (failure-text-p (self--correctable-message sections)))
           (failure-text-p (evaluation-failure-text sections))))
      ((member ':values sections)
       (text-p (evaluation-text sections)))
      (t
       (uiop:string-suffix-p text (getf sections :backtrace))))))

(-> application-tool-result-display--evaluation (list t) (option list))
(defun application-tool-result-display--evaluation (data fields)
  "Select public evaluation sections that match the visible text in DATA."
  (when (and (proper-list-p fields) (evenp (length fields)))
    (let ((sections (loop for key in '(:condition :output :backtrace :restarts :retry :values)
                          for value = (getf fields key ':missing)
                          unless (eq value ':missing)
                            append (list key value))))
      (let ((public (cond
                      ((and (application-tool-result-display-evaluation-p sections)
                            (application-tool-result-display--evaluation-text-p
                             (getf data :name) (getf data :text) sections))
                       sections)
                      ((non-empty-string-p (getf sections :backtrace))
                       (let ((trace (list :backtrace (getf sections :backtrace))))
                         (when (application-tool-result-display--evaluation-text-p
                                (getf data :name) (getf data :text) trace)
                           trace))))))
        (when public
          (list :evaluation public))))))

(-> application-tool-result-display-details (list t) (option list))
(defun application-tool-result-display-details (data details)
  "Project stored DETAILS to the public display contract for DATA.
The contract contains one evaluation plist, shell stream samples or an edit warning.
Evaluation fields contain strings and restart pairs. Execution metadata is private."
  (let ((name   (getf data :name))
        (status (getf data :status))
        (text   (getf data :text)))
    (cond
      ((and (equal name "shell.run") (member status '(:ok :error)) (not (getf data :truncated-p)))
       (application-transcript--shell-streams (application-transcript--detail details ':output-streams) text))
      ((and (equal name "resource.edit") (eq status ':ok))
       (let* ((edit    (application-transcript--detail details ':resource-edit))
              (warning (application-transcript--detail edit ':delimiter-warning-p ':missing)))
         (when (typep warning 'boolean)
           (list :resource-edit (list :delimiter-warning-p warning)))))
      ((and (stringp name) (stringp text) (member status '(:ok :error)) (not (getf data :truncated-p))
            (or (uiop:string-prefix-p "lisp." name) (uiop:string-prefix-p "self." name)
                (equal name "procedure.run")))
       (application-tool-result-display--evaluation
        data (application-transcript--detail details ':evaluation))))))

(-> application-transcript--tool-result (string list) (option list))
(defun application-transcript--tool-result (scope record)
  "Return the visible result of a tool call in SCOPE from RECORD."
  (let* ((fields (rest record))
         (id     (getf fields :call-id))
         (name   (getf fields :tool))
         (job    (getf (rest (application--tool-execution-handoff record)) :job))
         (status (case (getf fields :status)
                   ((:ok :success)
                    ':ok)
                   ((:error :failure :mechanics)
                    ':error)
                   (otherwise
                    ':none))))
    (when (and (stringp id) (stringp name))
      (let ((data (application-transcript--text
                   ':plain (or (getf fields :output) "")
                   :call-id (application-transcript--call-id scope id) :name name :status status)))
        (if job
            (setf (getf data :job-id) (getf job :id))
            (when-let ((details (application-tool-result-display-details data (getf fields :details))))
              (setf (getf data :details) details)))
        data))))

(defparameter *application-transcript-job-outcomes*
  '(:success :failure :cancelled :aborted :cancellation-pending)
  "Job outcomes that have a transcript presentation.")

(-> application-transcript--completion (list) list)
(defun application-transcript--completion (fields)
  "Project the job outcome and the output intended for the transcript. Omit the model message."
  (let* ((job      (getf fields :job-completion))
         (id       (getf job :job-id))
         (outcome  (getf job :outcome))
         (shell    (getf job :transcript-shell))
         (details  (application-transcript--detail shell ':details))
         (sections (application-transcript--detail details ':output-streams))
         (streams  (application-transcript--shell-streams sections))
         (summary  (getf job :summary))
         (text     (cond
                     (streams
                      (shell-output--text sections))
                     ((and (not shell) (stringp summary)
                           (member outcome '(:failure :cancelled :aborted :cancellation-pending)))
                      summary)
                     (t
                      "")))
         (data     (application-transcript--text ':plain text :name "job-completion")))
    (append data
            (when (non-empty-string-p id) (list :job-id id))
            (when (member outcome *application-transcript-job-outcomes*)
              (list :status (string-downcase outcome)))
            (when shell (list :label "shell.run"))
            (when (and streams (not (getf data :truncated-p))) (list :details streams)))))

(-> application-transcript--durable (string list &optional (option application)) (option list))
(defun application-transcript--durable (scope record &optional application)
  "Project RECORD without reference to a terminal, its geometry or display policy.

Tool namespaces have the display names of APPLICATION if given."
  (let ((fields   (rest record))
        (sequence (application--record-sequence record)))
    (unless (and sequence (plusp sequence))
      (return-from application-transcript--durable nil))
    (multiple-value-bind (kind data)
        (case (first record)
          (:message
           (let ((role (getf fields :role))
                 (text (getf fields :content)))
             (cond
               ((getf fields :operation-request)
                (application-transcript--operation-request (getf fields :operation-request)))
               ((or (getf fields :job-completion) (application--job-completion-message-p fields))
                (values ':notice (application-transcript--completion fields)))
               ((or (getf fields :automatic-p) (and (stringp text) (application--goal-continuation-message-p text)))
                ;; Only the goal and job prompts have public labels. A scheduled
                ;; wakeup has no marker that distinguishes it from private input.
                (let ((prompt (cond
                                ((equal text *application-goal-continuation-prompt*)
                                 text)
                                ((or (equal text *application-job-completion-continuation-prompt*)
                                     (equal text *application-job-cancellation-continuation-prompt*))
                                 *application-job-completion-continuation-prompt*))))
                  (when prompt
                    (values ':notice (application-transcript--text
                                      ':plain (application--continuation-label prompt)
                                      :name "continuation")))))
               ((and (member role '(:user :assistant)) (stringp text))
                (values ':message (application-transcript--text ':markdown text :role role))))))
          (:provider-item
           (application-transcript--provider scope fields application))
          (:tool-result
           (when-let ((data (application-transcript--tool-result scope record)))
             (values ':tool-result data)))
          (:side-status
           (if (getf fields :document)
               (values ':notice (copy-tree (getf fields :document)))
               (let* ((spans (getf fields :spans))
                      (data  (application-transcript--notice spans)))
                 ;; Cache notices have a failure marker followed by the notice itself.
                 (when (and (second spans)
                            (eq (terminal-span-style (first spans)) ':failure)
                            (eq (terminal-span-style (second spans)) ':notice))
                   (setf (getf data :level) ':warning))
                 (values ':notice data))))
          (:assistant-yield
           (let ((jobs   (getf fields :job-count))
                 (agents (getf fields :agent-count)))
             (when (or (typep jobs '(integer 1)) (typep agents '(integer 1)))
               (values ':notice
                       (apply #'application-transcript--text
                              ':plain "" :name "yield"
                              (append (when (getf fields :author) (list :author (getf fields :author)))
                                      (when (typep jobs '(integer 1)) (list :live-job-count jobs))
                                      (when (typep agents '(integer 1)) (list :live-agent-count agents))))))))
          (:summary
           (when-let ((notice (compaction-recovery-notice (getf fields :recovery))))
             (values ':compaction (application-transcript--text ':plain notice)))))
      (when kind
        (when (and (member kind '(:tool-call :tool-result)) (non-empty-string-p (getf fields :tool-label)))
          (setf (getf data :label) (getf fields :tool-label)))
        (application-transcript--record scope :order (list sequence 0) :kind kind
                                              :time (getf fields :time) :data data)))))

(-> application-client-history--page (list boolean boolean) list)
(defun application-client-history--page (records more-p forward-p)
  "Build the page of chronological RECORDS and its exclusive continuation."
  (list :records records :more-p more-p
        :next-cursor (when more-p
                       (getf (if forward-p (first (last records)) (first records)) :cursor))))

(-> application-client-history--frame-size (list) (option integer))
(defun application-client-history--frame-size (packet)
  "Return the encoded frame size, or NIL when PACKET exceeds the framing bounds."
  (handler-case (world-frame-size packet)
    (world-frame-error (condition)
      (unless (member (world-frame-error-reason condition) '(:size :structure :number))
        (error condition))
      nil)))

(-> application-client-history--record-charge (list) (values (integer 0) (integer 0)))
(defun application-client-history--record-charge (record)
  "Return the validated UTF-8 payload size and value count of the complete RECORD."
  (world-frame-size record :header-p nil))

(-> application-transcript--mention-world (application) (option world))
(defun application-transcript--mention-world (application)
  "Return the participant snapshot for one hosted transcript page or publication."
  (when-let ((server (application-world-server application)))
    (when-let ((catalogue (world-server-catalogue server)))
      (world-catalogue-mention-world catalogue))))

(-> application-transcript--mention-resolver (world) function)
(defun application-transcript--mention-resolver (world)
  "Return a name-first participant resolver with a lazy active-name index."
  (let ((name-index nil))
    (lambda (name)
      (world-message-participant
       world name :name-first-p t
       :name-index              (or name-index (setf name-index (world--participant-name-index world)))))))

(-> application-transcript--mentions (world string &key (:resolve function)) list)
(defun application-transcript--mentions (world text &key (resolve (application-transcript--mention-resolver world)))
  "Bind distinct labels in TEXT to current participants. Renderers locate prose occurrences."
  (let ((seen     (make-hash-table :test #'equal))
        (bindings nil))
    (loop for at = (position #\@ text) then (position #\@ text :start end)
          while at
          for end = (world-mention-end text at)
          when (and (world-mention-boundary-p text at) (> end (1+ at)))
            do (let ((label (subseq text at end)))
                 (unless (gethash label seen)
                   (setf (gethash label seen) t)
                   (when-let ((participant (handler-case (funcall resolve (subseq label 1))
                                            (world-error () nil))))
                     (push (list :label label :participant-id (copy-seq (participant-identifier participant)))
                           bindings)))))
    (nreverse bindings)))

(-> application-transcript--mention-text (list) (option string))
(defun application-transcript--mention-text (record)
  "Return text with possible mentions in a settled Markdown message."
  (let* ((data (getf record :data))
         (text (getf data :text)))
    (when (and (eq (getf record :kind) ':message) (eq (getf data :format) ':markdown)
               (not (getf data :active-p)) (stringp text) (find #\@ text))
      text)))

(-> application-transcript--mentioned (world list) list)
(defun application-transcript--mentioned (world mentioned)
  "Return MENTIONED with the label and the kind of all participants that WORLD contains."
  (loop for mention in mentioned
        for participant = (world-participant-find world (getf mention :participant-id))
        collect (if participant
                    (list* :label (format nil "@~A" (participant-name participant))
                           :kind  (participant-kind participant)
                           mention)
                    mention)))

(-> application-transcript--annotate (list &key (:world (option world)) (:channel string)) list)
(defun application-transcript--annotate (packet &key world channel)
  "Add participant names and mentions from one world snapshot."
  (when world
    (let ((changed nil)
          (person  (world-human-participant world))
          (agent   (find ':agent (world-channel-residents world channel) :key #'participant-kind))
          (resolve (application-transcript--mention-resolver world))
          (copy    (copy-list packet)))
      (setf (getf copy :records)
            (loop for record in (getf packet :records)
                  for text = (application-transcript--mention-text record)
                  for data = (getf record :data)
                  for mentions = (and text (not (getf data :mentions))
                                      (application-transcript--mentions world text :resolve resolve))
                  for mentioned = (application-transcript--mentioned world (getf data :mentioned))
                  for author = (when (and (not (getf data :author))
                                          (or (eq (getf record :kind) ':message)
                                              (and (eq (getf record :kind) ':notice) (equal (getf data :name) "yield"))))
                                 (if (eq (getf data :role) ':user) person agent))
                  collect (if (or mentions mentioned author)
                              (let ((annotated (copy-list record)))
                                (setf changed t
                                      (getf annotated :data)
                                      (append (when author (list :author (participant-name author)))
                                              (when mentions (list :mentions mentions))
                                              (when mentioned (list :mentioned mentioned)) data))
                                annotated)
                              record)))
      (when changed
        (return-from application-transcript--annotate copy))))
  packet)

(-> application-client-history--collect
    (function &key (:limit (integer 1)) (:world (option world)) (:channel string)
                   (:forward-p boolean) (:older-cursor list) (:empty-cursor list)
                   (:request-id (option (unsigned-byte 64))) (:frame-function (option function))
                   (:page-function (option function)) (:allow-empty-p boolean) (:sources-p boolean)
                   (:deferred-sources-p boolean) (:conversation (option conversation))
                   (:application (option application))) list)
(defun application-client-history--collect
    (visit &key limit world channel forward-p older-cursor empty-cursor request-id
                 frame-function page-function allow-empty-p sources-p deferred-sources-p conversation application)
  "Select adjacent whole records from VISIT and validate the complete reply envelope."
  (let ((selected nil)
        (count    0)
        (charged  0)
        (source-p nil)
        (more-p   (not (null older-cursor))))
    (block collect-page
      (funcall visit
               (lambda (record &optional retained-charge)
                 (when (or (>= count limit) source-p)
                   (setf more-p t)
                   (return-from collect-page nil))
                 (handler-case
                     (progn
                        (when deferred-sources-p
                          (setf record (application-transcript-source-live-record
                                        record :conversation conversation :application application
                                               :lock (when application (application-transcript-lock application)))
                                retained-charge nil))
                        (when (getf (getf record :data) :source-reference)
                          (setf retained-charge nil)
                          (unless (or sources-p deferred-sources-p)
                            (setf record (application-transcript-source-inline-record record))))
                       (when world
                         (setf record (first (getf (application-transcript--annotate
                                                    (list :records (list record)) :world world :channel channel)
                                                  :records))
                               retained-charge nil))
                       (when sources-p
                          (when (handler-case
                                    (let* ((page (application-client-history--page (list record) nil forward-p))
                                           (page (if page-function (funcall page-function page) page)))
                                      (> (world-frame-size
                                          (if frame-function (funcall frame-function page)
                                              (list :reply :id (or request-id #xffffffffffffffff) :result page)))
                                         (+ 4 *application-client-page-byte-target*)))
                                  (world-frame-error (condition)
                                    (unless (eq (world-frame-error-reason condition) ':size)
                                      (error condition))
                                    t))
                            (let ((compact (application-transcript-source-record record :conversation conversation)))
                              (unless (eq compact record)
                                (setf record compact retained-charge nil source-p t)))))
                       (let ((charge (or retained-charge (application-client-history--record-charge record))))
                         (when (and selected (> (+ charged charge 1) *application-client-page-byte-target*))
                           (setf more-p t)
                           (return-from collect-page nil))
                         (incf charged (1+ charge))
                         (push record selected)
                         (incf count)))
                   (world-frame-error (condition)
                     (unless (and selected (member (world-frame-error-reason condition) '(:size :structure :number)))
                       (error condition))
                     (setf more-p t)
                     (return-from collect-page nil))))))
    (flet ((candidate (records &optional required-p)
             "Return the candidate size, page and frame. Propagate framing errors if REQUIRED-P is true."
             (let* ((page  (application-client-history--page (if forward-p (reverse records) records)
                                                             more-p forward-p))
                    (page  (progn
                             (when (and more-p (null (getf page :next-cursor)))
                               (setf (getf page :next-cursor) (or empty-cursor older-cursor)))
                             (if page-function (funcall page-function page) page)))
                    (frame (if frame-function
                               (funcall frame-function page)
                               (list :reply :id (or request-id #xffffffffffffffff) :result page))))
               (values (if required-p
                           (world-frame-size frame)
                           (application-client-history--frame-size frame))
                       page frame))))
      (multiple-value-bind (size page frame) (candidate selected)
        (if size
            page
            (progn
              (when (or (null selected) (and (null (rest selected)) (not allow-empty-p)))
                (world-frame-size frame))
              (setf more-p t)
              (let ((low  (if allow-empty-p 0 1))
                    (high count))
                ;; Check the actual minimum envelope before searching for retained history.
                (candidate (nthcdr (- count low) selected) t)
                ;; Removing the last visited records preserves adjacency in either direction.
                (loop for middle = (floor (+ low high) 2)
                      while (< (1+ low) high)
                      do (if (candidate (nthcdr (- count middle) selected))
                             (setf low middle)
                             (setf high middle)))
                ;; Rebuild the final page so callback state matches the returned selection.
                (nth-value 1 (candidate (nthcdr (- count low) selected) t)))))))))

(-> application-transcript--emit-locals (list function (integer 0)) list)
(defun application-transcript--emit-locals (entries emit minimum)
  "Emit charged entries down to and including sequence MINIMUM. Return the older entries."
  (loop for tail on entries
        for (record . charge) = (first tail)
        when (< (first (getf record :order)) minimum) return tail
        do (funcall emit record charge)))

(-> application-client-history-load (conversation &key (:application (option application))
                                                      (:world (option world))
                                                      (:before t) (:after t)
                                                      (:through-record-sequence (option (integer 0)))
                                                      (:limit (integer 1))
                                                      (:request-id (option (unsigned-byte 64)))
                                                      (:sources-p boolean)) list)
(defun application-client-history-load
    (conversation &key application (world (when application (application-transcript--mention-world application)))
                     (before nil before-p) (after nil forward-p) through-record-sequence (limit 64) request-id sources-p)
  "Return chronological semantic records from authorized CONVERSATION.
BEFORE selects earlier records. Supplying AFTER selects forward durable paging,
including if its value is NIL. THROUGH-RECORD-SEQUENCE is inclusive. A terminal
forward page reports the highest sequence that was verified within the cut."
  (when (and before-p forward-p)
    (error 'application-client-invalid-argument :message "History accepts either before or after."))
  (let ((scope  (application-client-history--scope conversation))
        (cursor (if forward-p after before)))
    (multiple-value-bind (position generation)
        (if cursor (application-client-history--position cursor scope) (values nil nil))
      (when (and forward-p generation)
        (error 'application-client-invalid-argument :message "Forward history requires a durable cursor."))
      (multiple-value-bind (locals loss-p cut)
          (with-recursive-lock-held ((conversation-append-lock conversation))
            (application-transcript--page-locals application scope :position position
                                                                 :generation generation
                                                                 :through    through-record-sequence
                                                                 :limit      (min 128 limit)
                                                                 :forward-p  forward-p))
        (let* ((before-sequence  (when (and position (not forward-p))
                                   (if (plusp (second position)) (first position) (1- (first position)))))
               (bounds           (remove nil (list cut through-record-sequence before-sequence)))
               (verified-through 0))
          (application-client-history--collect
           (lambda (emit)
             (setf verified-through
                   (conversation--map-record-window
                    conversation
                    (lambda (raw)
                      ;; Local ordinals follow the durable record at the same sequence.
                      (setf locals (application-transcript--emit-locals
                                    locals emit (application--record-sequence raw)))
                      (when-let ((record (application-transcript--durable scope raw application)))
                        (funcall emit record)))
                    :forward-p forward-p
                    :low       (if (and forward-p position) (1+ (first position)) 1)
                    :high      (when bounds (reduce #'min bounds))))
             (application-transcript--emit-locals locals emit 0))
           :limit (min 128 limit) :world world :channel (conversation-identifier conversation)
            :forward-p forward-p :request-id request-id :sources-p sources-p :conversation conversation
           :page-function (lambda (page)
                            (when loss-p
                              (setf (getf page :volatile-loss-p) t))
                            (when (and forward-p (not (getf page :more-p)))
                              (setf (getf page :through-record-sequence) verified-through))
                            page)))))))


;;;; -- Live Transcript --

(-> application-transcript--event (application list &key (:attribution list)) list)
(defun application-transcript--event (application data &key attribution)
  "Build the complete transcript envelope with maximum transport identifiers."
  (append (list :event      :subscription-id "18446744073709551615"
                :epoch      (client-hub-epoch (application-client-hub application))
                :cursor #xffffffffffffffff :topic ':transcript
                :channel-id (conversation-identifier (application-conversation application)))
          (when attribution (list :operation-id (rest attribution)))
          (list :data data)))

(-> application-transcript--prepare
    (application list &key (:attribution list) (:sources-prepared-p boolean)) list)
(defun application-transcript--prepare (application data &key attribution sources-prepared-p)
  "Annotate DATA and validate the complete live event before publication."
  (let* ((data    (copy-list data))
         (records (if sources-prepared-p
                      (getf data :records)
                      (mapcar (lambda (record)
                                (application-transcript-source-live-record
                                 record :conversation (application-conversation application)
                                        :lock (application-transcript-lock application) :application application))
                              (getf data :records)))))
    (when records
      (setf (getf data :records) records))
    (setf data (application-transcript--annotate
                data :world   (application-transcript--mention-world application)
                     :channel (conversation-identifier (application-conversation application))))
    (world-frame-size (application-transcript--event application data :attribution attribution))
    data))

(-> application-transcript--frame-charge (list) (integer 0))
(defun application-transcript--frame-charge (frame)
  "Return the validated UTF-8 payload size of FRAME."
  (values (world-frame-size frame :header-p nil)))

(-> application-transcript--publish
    (application list &key (:sequence (option integer)) (:attribution list) (:prepared-p boolean)) null)
(defun application-transcript--publish (application data &key sequence attribution prepared-p)
  "Publish one complete, preflighted transcript event."
  (unless prepared-p
    (setf data (application-transcript--prepare application data :attribution attribution)))
  (if attribution
      (application-client-publish-attributed-transcript application data :record-sequence sequence :attribution attribution)
      (application-clients-publish application (list ':transcript :data data) :record-sequence sequence)))

(-> application-transcript--volatile (application keyword list) list)
(defun application-transcript--volatile (application kind data)
  "Allocate one volatile record under the conversation append and transcript locks."
  (let* ((conversation (application-conversation application))
         (sequence     (1- (conversation-next-sequence conversation))))
    (application-transcript--record
     (application-client-history--scope conversation)
     :order      (list sequence (incf (application-transcript-ordinal application)))
     :kind kind :time (get-universal-time) :data data
     :generation (application-transcript-generation application))))

(-> application-transcript--local-index (deque list) (integer 0))
(defun application-transcript--local-index (records order)
  "Find the first entry at or after ORDER. New records normally follow the last entry."
  (let ((low  0)
        (high (deque-count records)))
    (flet ((earlier-p (index)
             (application-client-history--order< (getf (first (deque-ref records index)) :order) order)))
      (when (and (plusp high) (earlier-p (1- high)))
        (return-from application-transcript--local-index high))
      (loop for middle = (ash (+ low high) -1)
            while (< low high)
            do (if (earlier-p middle)
                   (setf low (1+ middle))
                   (setf high middle))))
    low))

(-> application-transcript--retain (application list &key (:charge (option (integer 0)))) list)
(defun application-transcript--retain (application record &key charge)
  "Retain whole records in cursor order. Keep the newest record above the byte target."
  (let* ((charge  (or charge (+ (application-client-history--record-charge record)
                               (application-transcript-source-owned-weight (getf record :cursor)))))
         (records (or (application-transcript-local-records application)
                      (setf (application-transcript-local-records application)
                            (make-deque :weight-function #'rest))))
         (index   (application-transcript--local-index records (getf record :order))))
    (deque-insert records index (cons record charge))
    (loop while (and (> (deque-count records) 1)
                     (> (deque-total-weight records) *application-transcript-local-byte-limit*))
          for evicted = (first (deque-pop-front records))
          for order = (getf evicted :order)
          for prior = (application-transcript-loss-order application)
          do (application-transcript-source-forget (getf evicted :cursor))
             (when (or (null prior) (application-client-history--order< prior order))
               (setf (application-transcript-loss-order application) order))))
  record)

(-> application-transcript--through (application) (integer 0))
(defun application-transcript--through (application)
  "Return the last durable sequence before the stage, or the end of the log."
  (let ((oldest (first (last (application-transcript-staged-records application)))))
    (1- (if oldest
            (first (getf oldest :order))
            (conversation-next-sequence (application-conversation application))))))

(-> application-transcript--page-locals
    ((option application) string &key (:position list) (:generation (option string))
                                   (:through (option integer)) (:limit (integer 1))
                                   (:forward-p boolean)) (values list boolean (option (integer 0))))
(defun application-transcript--page-locals (application scope &key position generation through (limit 64) forward-p)
  "Return up to LIMIT plus one charged entries, a loss flag, and the last visible durable sequence.

Return the records newest first. If SCOPE does not identify the resident channel,
return no records or sequence. If GENERATION no longer matches, set the loss flag
and omit the records. Forward pages omit all volatile records."
  (when (null application)
    (return-from application-transcript--page-locals (values nil (not (null generation)) nil)))
  (with-recursive-lock-held ((application-transcript-lock application))
    (if (or (not (slot-boundp application 'conversation))
            (not (string= scope (application-client-history--scope (application-conversation application)))))
        (values nil (not (null generation)) nil)
        (let ((evicted (application-transcript-loss-order application))
              (cut     (application-transcript--through application)))
          (if (or forward-p
                  (and generation (not (string= generation (application-transcript-generation application)))))
              (values nil (not (null generation)) cut)
              (let* ((records (application-transcript-local-records application))
                     (before  (if (and through (or (null position) (< through (first position))))
                                  (list (1+ through) 0)
                                  position))
                     (end     (cond
                                ((null records)
                                 0)
                                (before
                                 (application-transcript--local-index records before))
                                (t
                                 (deque-count records)))))
                (values (loop for index downfrom (1- end) to 0
                              repeat (1+ limit) collect (deque-ref records index))
                        (and evicted (not (and position (application-client-history--order< position evicted))))
                        cut)))))))

(-> application-transcript-reset (application) null)
(defun application-transcript-reset (application)
  "Start an empty volatile transcript when the application changes conversation."
  (with-recursive-lock-held ((application-transcript-lock application))
    (when (slot-boundp application 'conversation)
      (application-transcript-source-forget-generation
       (application-client-history--scope (application-conversation application))
       (application-transcript-generation application)))
    (setf (application-transcript-generation application) (make-identifier)
          (application-transcript-ordinal application) 0
          (application-transcript-local-records application) nil
          (application-transcript-loss-order application) nil
          (application-transcript-streams application) nil
          (application-transcript-staged-records application) nil
          (application-transcript-staged-bytes application) 0))
  nil)

(-> application-transcript-local (application &key (:kind keyword) (:data list)) null)
(defun application-transcript-local (application &key kind data)
  "Store and publish a local semantic record independently of subscriptions."
  (when (and (slot-boundp application 'conversation) (application-conversation application))
    (with-recursive-lock-held ((conversation-append-lock (application-conversation application)))
      (with-recursive-lock-held ((application-transcript-lock application))
        (let* ((record (application-transcript--volatile application kind data))
               (packet (application-transcript--prepare application (list :op ':insert :records (list record)))))
          (application-transcript--retain application (first (getf packet :records)))
          (application-transcript--publish application packet :prepared-p t)))))
  nil)

(-> application-transcript--stream-write (application-transcript-stream string) null)
(defun application-transcript--stream-write (stream chunk)
  "Append CHUNK to the private growable text buffer."
  (text-buffer-append (application-transcript-stream-buffer stream) chunk)
  (incf (application-transcript-stream-end stream) (length chunk))
  nil)

(-> application-transcript--stream-record
    (application-transcript-stream &key (:active-p boolean) (:owned-p boolean)) list)
(defun application-transcript--stream-record (stream &key active-p owned-p)
  "Return the complete stream record with detached text or transferred buffer ownership."
  (let* ((record (copy-list (application-transcript-stream-record stream)))
         (text   (if owned-p (application-transcript-stream-buffer stream)
                     (text-buffer-string (application-transcript-stream-buffer stream))))
         (data   (list :format :markdown :text text :start 0 :end (application-transcript-stream-end stream))))
    (when active-p
      (setf data (nconc data (list :active-p t))))
    (when (eq (getf record :kind) ':message)
      (setf data (nconc data (list :role :assistant))))
    (setf (getf record :data) data)
    record))

(-> application-transcript-delta (application keyword string) null)
(defun application-transcript-delta (application kind delta)
  "Publish incremental assistant or reasoning text and retain the complete active seed."
  (when (and (plusp (length delta)) (slot-boundp application 'conversation)
             (application-conversation application))
    (with-recursive-lock-held ((conversation-append-lock (application-conversation application)))
      (with-recursive-lock-held ((application-transcript-lock application))
        (let* ((stream     (getf (application-transcript-streams application) kind))
               (record     (if stream
                               (application-transcript-stream-record stream)
                               (application-transcript--volatile application kind nil)))
               (empty      (if stream
                               (list :op ':append :id (getf record :id)
                                     :offset #xffffffffffffffff :text "" :retain-from 0)
                               (let ((seed (application-transcript--stream-record
                                            (application-transcript--make-stream record (text-buffer-create)) :active-p t)))
                                 (setf (getf (getf seed :data) :end) #xffffffffffffffff)
                                 (list :op ':insert :records (list seed)))))
               (overhead   (world-frame-size
                            (application-transcript--event application (application-transcript--prepare application empty))
                            :header-p nil))
               ;; UTF-8 and escaped characters require at most four octets per character.
               (chunk-size (max 1 (floor (- *application-client-page-byte-target* overhead) 4))))
          (loop for start from 0 below (length delta) by chunk-size
                for chunk = (subseq delta start (min (length delta) (+ start chunk-size)))
                do (if stream
                       (let* ((offset (application-transcript-stream-end stream))
                              (packet (application-transcript--prepare
                                       application (list :op ':append :id (getf record :id)
                                                         :offset offset :text chunk :retain-from 0))))
                         (application-transcript--stream-write stream chunk)
                         (application-transcript--publish application packet :prepared-p t))
                       (let* ((candidate (application-transcript--make-stream record (text-buffer-create)))
                              (packet    (progn
                                           (application-transcript--stream-write candidate chunk)
                                           (application-transcript--prepare
                                            application (list :op ':insert :records
                                                              (list (application-transcript--stream-record candidate :active-p t)))))))
                         (setf stream candidate
                               (getf (application-transcript-streams application) kind) candidate)
                         (application-transcript--publish application packet :prepared-p t))))))))
  nil)

(-> application-transcript--stream-kind (list) (option keyword))
(defun application-transcript--stream-kind (record)
  "Return the kind of RECORD that can settle provider text."
  (case (getf record :kind)
    (:thought
     ':thought)
    (:message
     (when (eq (getf (getf record :data) :role) ':assistant)
       ':message))))

(-> application-transcript--settled-stream-record (application application-transcript-stream) list)
(defun application-transcript--settled-stream-record (application stream)
  "Return a settled record inline within the page target, or refer to an owned source."
  (let* ((record     (application-transcript--stream-record stream :owned-p t))
         (text       (getf (getf record :data) :text))
         (identifier (getf record :id)))
    (if (<= (length text) (application-transcript-source-window-limit))
        (application-transcript--stream-record stream)
        (let ((data (when (<= (length text) *application-client-page-byte-target*)
                      (application-transcript--annotate
                       (list :op ':replace :remove-ids (list identifier) :records (list record)
                             :streams (list (list :id identifier :records (list identifier))))
                       :world   (application-transcript--mention-world application)
                       :channel (conversation-identifier (application-conversation application))))))
          (if (and data
                   (let ((size (application-client-history--frame-size (application-transcript--event application data))))
                     (and size (<= size (+ 4 *application-client-page-byte-target*)))))
              (let ((inline (first (getf data :records))))
                (setf (getf (getf inline :data) :text) (copy-seq text))
                inline)
              (application-transcript-source-live-record
               record :lock (application-transcript-lock application) :application application))))))

(-> application-transcript--settle (application &key (:finish-p boolean)) null)
(defun application-transcript--settle (application &key (finish-p t))
  "Publish staged records and settle unmatched seeds if FINISH-P is true."
  (let ((records (reverse (application-transcript-staged-records application)))
        (streams nil)
        (active  nil)
        (settled nil)
        (packets nil))
    (loop for (kind stream) on (application-transcript-streams application) by #'cddr
          for id = (getf (application-transcript-stream-record stream) :id)
          for canonical = (loop for record in records
                                when (eq kind (application-transcript--stream-kind record))
                                  collect (getf record :id))
          do (cond
               (canonical
                (push (list :id id :records canonical) streams))
               (finish-p
                (push (application-transcript--settled-stream-record application stream) settled)
                (push (list :id id :records (list id)) streams))
               (t
                (setf (getf active kind) stream))))
    (when (or streams records)
      (flet ((packet (rows links)
               (list :op ':replace :remove-ids (mapcar (lambda (link) (getf link :id)) links)
                     :records rows :streams links)))
        (let* ((ordered (sort (append settled records nil) #'application-client-history--order<
                              :key (lambda (record) (getf record :order))))
               (data    (application-transcript--annotate
                         (packet ordered streams) :world   (application-transcript--mention-world application)
                                                  :channel (conversation-identifier (application-conversation application)))))
          (if (application-client-history--frame-size (application-transcript--event application data))
              (setf packets (list data))
              (progn
                ;; Keep all canonical mappings in one packet. Unmatched seeds can settle separately.
                (when records
                  (let ((links (remove-if (lambda (link)
                                            (find (getf link :id) settled :test #'equal
                                                                        :key    (lambda (row) (getf row :id))))
                                          streams)))
                    (push (application-transcript--prepare application (packet records links) :sources-prepared-p t) packets)))
                (dolist (record (remove-if-not (lambda (row) (member row settled :test #'eq)) ordered))
                  (let ((link (find (getf record :id) streams :test #'equal :key (lambda (item) (getf item :id)))))
                    (push (application-transcript--prepare application (packet (list record) (list link)) :sources-prepared-p t) packets)))
                (setf packets (nreverse packets)))))))
    ;; Complete all physical preflights before eviction or clearing any staged state.
    (let ((cut (when records (first (getf (first (last records)) :order)))))
      (dolist (data packets)
        (application-transcript--publish application data :sequence cut :prepared-p t)))
    (dolist (record settled)
      (application-transcript--retain application record))
    (setf (application-transcript-streams application) active
          (application-transcript-staged-records application) nil
          (application-transcript-staged-bytes application) 0))
  nil)

(-> application-transcript-finish (application) null)
(defun application-transcript-finish (application)
  "Finish the current provider streams, including one with no canonical record."
  (with-recursive-lock-held ((application-transcript-lock application))
    (application-transcript--settle application)))

(-> application-transcript--stage-limit (application) integer)
(defun application-transcript--stage-limit (application)
  "Return the staging allowance after the complete replacement envelope."
  (let* ((links (loop for (nil stream) on (application-transcript-streams application) by #'cddr
                      collect (list :id (getf (application-transcript-stream-record stream) :id) :records nil)))
         (data  (list :op ':replace :remove-ids (mapcar (lambda (link) (getf link :id)) links)
                      :records nil :streams links)))
    (- *application-client-page-byte-target*
       (application-transcript--frame-charge (application-transcript--event application data)))))

(-> application-transcript--appended-record (application list) (values (option list) list))
(defun application-transcript--appended-record (application raw)
  "Return the durable projection and preparation associated with the exact append of RAW."
  (let* ((conversation (application-conversation application))
         (scope        (application-client-history--scope conversation))
         (binding      *conversation-append-preparation*)
         (preparation  (when (and (eq conversation (first binding))
                                  (eq (first raw) (first (second binding)))
                                  (eq (nthcdr 5 raw) (rest (second binding))))
                         (third binding)))
         (prototype    (getf preparation :record)))
    (values (if prototype
                (application-transcript--record scope :order (list (application--record-sequence raw) 0)
                                                     :kind (getf prototype :kind) :time (getf (rest raw) :time)
                                                     :data   (getf prototype :data))
                (application-transcript--durable scope raw application))
            preparation)))

(-> application-transcript-record (application list) null)
(defun application-transcript-record (application raw)
  "Project a durable append and stage complete streamed records until settlement."
  (with-recursive-lock-held ((application-transcript-lock application))
    (multiple-value-bind (record preparation) (application-transcript--appended-record application raw)
      (when record
        (setf record (application-transcript-source-live-record
                      record :conversation (application-conversation application) :preparation preparation))
       (let* ((record      (first (getf (application-transcript--annotate
                                         (list :records (list record))
                                         :world   (application-transcript--mention-world application)
                                         :channel (conversation-identifier (application-conversation application))) :records)))
              (kind        (application-transcript--stream-kind record))
              (sequence    (first (getf record :order)))
              (receipt     (when (and (eq (first raw) ':message) (eq (getf (rest raw) :role) ':user))
                             (getf (rest raw) :pending-input-identifier)))
              (attribution (when receipt (application-client-transcript-attribution application receipt)))
              (charge      (+ 2 (application-transcript--frame-charge record)
                               (application-transcript--frame-charge (getf record :id))))
              (stage-limit (application-transcript--stage-limit application)))
         (when (or (> charge stage-limit)
                   (and (application-transcript-staged-records application)
                        (or attribution (> (+ (application-transcript-staged-bytes application) charge) stage-limit))))
           ;; Validate the new singleton before flushing any earlier canonical records.
           (let* ((stream (and kind (getf (application-transcript-streams application) kind)))
                  (id     (when stream (getf (application-transcript-stream-record stream) :id)))
                  (data   (if id
                              (list :op ':replace :remove-ids (list id) :records (list record)
                                    :streams (list (list :id id :records (list (getf record :id)))))
                              (list :op ':insert :records (list record)))))
             (application-transcript--prepare application data :attribution attribution)))
         (when (and (application-transcript-staged-records application)
                    (or attribution (> (+ (application-transcript-staged-bytes application) charge) stage-limit)))
           (application-transcript--settle application :finish-p nil))
         (cond
           (attribution
            (application-transcript--publish application (list :op ':insert :records (list record))
                                             :sequence sequence :attribution attribution))
           ((or (application-transcript-staged-records application)
                (and kind (getf (application-transcript-streams application) kind)))
            (push record (application-transcript-staged-records application))
            (incf (application-transcript-staged-bytes application) charge)
            (when (> charge (application-transcript--stage-limit application))
              (application-transcript--settle application :finish-p nil)))
           (t
            (application-transcript--publish application (list :op ':insert :records (list record)) :sequence sequence)))))))
  nil)

(-> application-transcript--stream-seed (application application-transcript-stream (option world-mux-route)) list)
(defun application-transcript--stream-seed (application stream route)
  "Return an active record with either detached text or a fixed prefix of the append-only buffer."
  (if (and route (> (application-transcript-stream-end stream) (application-transcript-source-window-limit)))
      (let* ((record (application-transcript--stream-record stream :active-p t :owned-p t))
             (data   (getf record :data))
             (scope  (second (getf record :cursor)))
             (cursor (list :volatile scope (make-identifier))))
        (setf (getf data :source-reference)
              (application-transcript-source-own scope cursor (getf data :text)
                                                 :lock (application-transcript-lock application) :route route)
              (getf data :text) ""
              (getf record :data) data)
        record)
      (application-transcript--stream-record stream :active-p t)))

(-> application-client-history-snapshot
    (application &key (:world (option world)) (:frame-function (option function))
                 (:stream-route (option world-mux-route)) (:sources-p boolean))
    (values list (integer 0)))
(defun application-client-history-snapshot (application &key world frame-function stream-route sources-p)
  "Return a whole-record snapshot within the complete envelope from FRAME-FUNCTION."
  (let* ((conversation (application-conversation application))
         (scope        (application-client-history--scope conversation))
         (tail         (conversation-transcript-tail conversation))
         (through      (application-transcript--through application))
         (seeds        (sort (loop for (nil stream) on (application-transcript-streams application) by #'cddr
                                   collect (application-transcript--stream-seed application stream stream-route))
                             #'application-client-history--order< :key (lambda (record) (getf record :order))))
         (streams      (getf (application-transcript--annotate
                              (list :records seeds) :world world :channel (conversation-identifier conversation))
                             :records)))
    (multiple-value-bind (locals loss-p) (application-transcript--page-locals application scope)
      (let* ((tail-floor (if (zerop (deque-count tail))
                            (1+ through)
                            (min (1+ through) (application--record-sequence (first (deque-ref tail 0))))))
             (page       (application-client-history--collect
                          (lambda (emit)
                            (loop for index downfrom (1- (deque-count tail)) to 0
                                  for raw = (first (deque-ref tail index))
                                  for sequence = (application--record-sequence raw)
                                  do (setf locals (application-transcript--emit-locals locals emit sequence))
                                     (when (<= sequence through)
                                       (when-let ((record (or (application-transcript-source-projection scope raw)
                                                             (application-transcript--durable scope raw application))))
                                         (funcall emit record))))
                            (application-transcript--emit-locals locals emit (1- tail-floor)))
                          :limit          64
                          :world          world
                          :channel        (conversation-identifier conversation)
                          :sources-p sources-p :deferred-sources-p t :conversation conversation :application application
                          :allow-empty-p  t
                          :empty-cursor   (application-client-history--cursor scope (list (1+ through) 0))
                          :older-cursor   (when (and (plusp through) (> tail-floor 1))
                                            (application-client-history--cursor scope (list tail-floor 0)))
                          :page-function  (lambda (page)
                                            (when loss-p
                                              (setf (getf page :volatile-loss-p) t))
                                            page)
                          :frame-function (lambda (page)
                                            (let ((snapshot (list :history page :streams streams)))
                                              (if frame-function
                                                  (funcall frame-function snapshot through)
                                                  (list :reply :id #xffffffffffffffff :result snapshot)))))))
        (values (list :history page :streams streams) through)))))
