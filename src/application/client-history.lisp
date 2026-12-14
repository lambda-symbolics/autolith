(in-package #:autolith)

;;;; -- Client Transcript History --

(defparameter *client-history-wire-keywords*
  '(:active-p :actions :append :arguments :array :assistant :author :backtrace :call-id
    :combined :compaction :condition :cursor :data :delimiter-warning-p :details :durable :end :error :evaluation
    :format :head :history :id :info :input :insert :job-id :kind :label :lisp :live-job-count :live-agent-count
    :markdown :mentions :message :more-p :name :next-cursor :none :notice :null :object :offset :ok
    :omitted-bytes :op :order :output :output-streams :participant-id :plain :records :remove-ids
    :replace :resource-edit :restarts :retain-from :retry :role :severity :start :status :stderr :stdout :stream
    :streams :tail :text :thought :through-record-sequence :time :tool-call :tool-result
    :truncated-p :user :values :volatile :volatile-loss-p :warning)
  "The keywords emitted by the transcript service, including nested values.")

(defparameter *application-client-history-frame-limit* (* 1024 1024)
  "The maximum encoded size of a history reply, including its envelope.")

(defparameter *application-transcript-text-limit* 16384
  "The maximum number of characters carried in individual transcript text.")

(defparameter *application-transcript-local-byte-limit* (* 1024 1024)
  "Maximum total frame charge of settled volatile records per application.")

(defstruct (application-transcript-stream
            (:constructor application-transcript--make-stream (record buffer)))
  "An active transcript seed with immutable record metadata and a private circular buffer."
  (record nil :type list :read-only t)
  (buffer "" :type simple-string :read-only t)
  (end 0 :type (integer 0)))

(-> application-client-history--scope (conversation) string)
(defun application-client-history--scope (conversation)
  "Identify the canonical storage root without revealing its pathname."
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence
    ':sha256
    (utf8-string-to-octets
     (namestring (conversation-storage-identity-pathname (conversation-pathname conversation)))))))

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
  "Build text data with character offsets and an explicit omitted-suffix flag."
  (let ((end (min (length text) *application-transcript-text-limit*)))
    (append (list :format format :text (subseq text 0 end) :start 0 :end end)
            (when (< end (length text)) (list :truncated-p t))
            fields)))

(-> application-transcript--notice (list &key (:fact-ids list)) list)
(defun application-transcript--notice (spans &key fact-ids)
  "Return visible text, semantic styles, public code copies and fact identifiers from SPANS."
  (let* ((text   (terminal--spans-text spans))
         (limit  (length text))
         (end    0)
         (styles nil)
         (copies nil))
    (dolist (span spans)
      (let ((size (length (terminal--spans-text (list span)))))
        (incf end size)
        (when (or fact-ids (plusp size))
          (push (list end (string-downcase (terminal-span-style span))) styles))
        (when (and (plusp size) (termdown:widget-p span)
                   (eq (terminal-span-style span) ':code-copy)
                   (typep (termdown:widget-action span) '(cons (eql :copy) (cons string null))))
          (push (list end (second (termdown:widget-action span))) copies))
        (when (or fact-ids (>= end limit))
          (return))))
    (list :format ':plain :text text :start 0 :end limit
          :details (append (list (list "styles" (nreverse styles)))
                           (when copies (list (list "code-copies" (nreverse copies))))
                           (when fact-ids (list (list "fact-ids" (copy-list fact-ids))))))))

(-> application-transcript--record (string &key (:order list) (:kind keyword)
                                           (:time (option integer)) (:data list)
                                           (:generation (option string))) list)
(defun application-transcript--record (scope &key order kind time data generation)
  "Build a semantic record whose identifier and exclusive cursor are stable."
  (let ((cursor (application-client-history--cursor scope order generation)))
    (list :id cursor :cursor cursor :order order :kind kind :time time :data data)))

(-> application-transcript--arguments (t) t)
(defun application-transcript--arguments (arguments)
  "Project provider JSON arguments without exposing provider objects."
  (handler-case
      (application-client--json-data (cond
                                       ((or (null arguments) (equal arguments ""))
                                        (json-object))
                                       ((stringp arguments)
                                        (json-decode arguments))
                                       (t
                                        arguments))
                                     :owned-p (stringp arguments))
    (error () ':null)))

(-> application-transcript--provider (string list) (values (option keyword) list))
(defun application-transcript--provider (scope properties)
  "Project the visible content of a provider item without copying its envelope."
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
                                   :arguments (application-transcript--arguments (json-get item "arguments"))))))))))))))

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
                            (list :participant-id sender)))))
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
                         (<= (+ (length head) (length tail)) *application-transcript-text-limit*)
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

(-> application-transcript--durable (string list) (option list))
(defun application-transcript--durable (scope record)
  "Project RECORD without reference to a terminal, its geometry or display policy."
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
           (application-transcript--provider scope fields))
          (:tool-result
           (when-let ((data (application-transcript--tool-result scope record)))
             (values ':tool-result data)))
          (:side-status
           (let* ((spans (getf fields :spans))
                  (data  (application-transcript--notice spans)))
             ;; Cache notices have a failure marker followed by the notice itself.
             (when (and (second spans)
                        (eq (terminal-span-style (first spans)) ':failure)
                        (eq (terminal-span-style (second spans)) ':notice))
               (setf (getf data :severity) ':warning))
             (values ':notice data)))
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

(-> application-client-history--record-charge (list) (option integer))
(defun application-client-history--record-charge (record)
  "Return a conservative charge for adding RECORD to a history or transcript frame."
  ;; Count a complete singleton reply. This includes the record, a duplicate of its
  ;; cursor for continuation or stream mapping, list separators and envelope overhead.
  (application-client-history--frame-size
   (list ':reply :id     (1- (ash 1 256))
                 :result (application-client-history--page (list record) t nil))))

(-> application-transcript--bounded-record (list) (values list (integer 1)))
(defun application-transcript--bounded-record (record)
  "Return RECORD and its charge. Omit oversized arguments and display fields before text."
  (let* ((limit (min (- *application-client-history-frame-limit* 512)
                     (- *application-client-replay-bytes* 512)))
         (size  (application-client-history--record-charge record)))
    (if (and size (<= size limit))
        (values record size)
        (let* ((copy (copy-list record))
               (data (copy-list (getf record :data))))
          (case (getf record :kind)
            (:tool-call
             (setf (getf data :arguments) ':null))
            ((:tool-result :notice :output)
             (remf data :details)))
          (setf (getf data :truncated-p) t
                (getf copy :data) data)
          (let ((size (application-client-history--record-charge copy)))
            (if (and size (<= size limit))
                (values copy size)
                (let* ((minimal (list :truncated-p t))
                       (call-id (getf data :call-id)))
                  (when call-id
                    (setf (getf minimal :call-id) call-id
                          (getf minimal :name) "tool"))
                  (case (getf copy :kind)
                    (:tool-call
                     (setf (getf minimal :arguments) ':null))
                    (:tool-result
                     (setf minimal (append (application-transcript--text ':plain "" :status (getf data :status))
                                           minimal)))
                    (otherwise
                     (setf minimal (append (application-transcript--text (getf data :format ':plain) "")
                                           (when (getf data :role) (list :role (getf data :role)))
                                           minimal))))
                  (setf (getf copy :data) minimal)
                  (values copy (application-client-history--record-charge copy)))))))))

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

(-> application-transcript--annotate (list &key (:world (option world)) (:channel string) (:limit integer)) list)
(defun application-transcript--annotate (packet &key world channel limit)
  "Add participant names and mentions from one world snapshot within the frame budget."
  (when world
    (let ((changed nil)
          (person  (world-human-participant world))
          (agent   (find ':agent (world-channel-residents world channel) :key #'participant-kind))
          (resolve (application-transcript--mention-resolver world))
          (copy    (copy-list packet)))
      (setf (getf copy :records)
            (loop for record in (getf packet :records)
                  for text = (application-transcript--mention-text record)
                  for mentions = (and text (application-transcript--mentions world text :resolve resolve))
                  for data = (getf record :data)
                  for author = (when (and (not (getf data :author))
                                          (or (eq (getf record :kind) ':message)
                                              (and (eq (getf record :kind) ':notice) (equal (getf data :name) "yield"))))
                                 (if (eq (getf data :role) ':user) person agent))
                  collect (if (or mentions author)
                              (let ((annotated (copy-list record)))
                                (setf changed t
                                      (getf annotated :data)
                                      (append (when author (list :author (participant-name author)))
                                              (when mentions (list :mentions mentions)) data))
                                annotated)
                              record)))
      (when changed
        (when-let ((size (application-client-history--frame-size copy)))
          (when (<= size limit)
            (return-from application-transcript--annotate copy))))))
  packet)

(-> application-client-history--collect (function &key (:limit (integer 1))
                                                       (:world (option world))
                                                       (:channel string)
                                                       (:forward-p boolean)
                                                       (:older-cursor list)) list)
(defun application-client-history--collect (visit &key limit world channel forward-p older-cursor)
  "Select one bounded page from VISIT in the requested traversal order."
  (let ((selected nil)
        (count    0)
        ;; A form with N encoded values uses at least 2N-1 octets. This
        ;; also leaves space in the framing value budget for the reply envelope.
        (budget   (- (min *application-client-history-frame-limit* (* 2 *world-frame-value-limit*)) 512))
        (charged  0)
        (more-p   (not (null older-cursor))))
    (block collect-page
      (funcall visit
               (lambda (record &optional retained-charge)
                 (when (>= count limit)
                   (setf more-p t)
                   (return-from collect-page nil))
                 (multiple-value-bind (record charge)
                     (if retained-charge
                         (values record retained-charge)
                         (application-transcript--bounded-record record))
                   (when (> (+ charge charged) budget)
                     (setf more-p t)
                     (return-from collect-page nil))
                   (incf charged charge)
                   (push record selected)
                   (incf count)))))
    (let ((page (application-client-history--page (if forward-p (nreverse selected) selected)
                                                 more-p forward-p)))
      (when (and more-p (null (getf page :next-cursor)))
        (setf (getf page :next-cursor) older-cursor))
      (application-transcript--annotate page :world world :channel channel :limit budget))))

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
                                                      (:limit (integer 1))) list)
(defun application-client-history-load
    (conversation &key application (world (when application (application-transcript--mention-world application)))
                    (before nil before-p) (after nil forward-p) through-record-sequence (limit 64))
  "Return chronological semantic records from authorized CONVERSATION.
BEFORE selects earlier records. Supplying AFTER selects forward durable paging,
including when its value is NIL. THROUGH-RECORD-SEQUENCE is inclusive. A terminal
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
               (verified-through 0)
               (page
                (application-client-history--collect
                 (lambda (emit)
                   (setf verified-through
                         (conversation--map-record-window
                          conversation
                          (lambda (raw)
                            ;; Local ordinals follow the durable record at the same sequence.
                            (setf locals (application-transcript--emit-locals
                                          locals emit (application--record-sequence raw)))
                            (when-let ((record (application-transcript--durable scope raw)))
                              (funcall emit record)))
                          :forward-p forward-p
                          :low       (if (and forward-p position) (1+ (first position)) 1)
                          :high      (when bounds (reduce #'min bounds))))
                   (application-transcript--emit-locals locals emit 0))
                 :limit (min 128 limit) :world world :channel (conversation-identifier conversation)
                 :forward-p forward-p)))
          (when loss-p
            (setf (getf page :volatile-loss-p) t))
          (when (and forward-p (not (getf page :more-p)))
            (setf (getf page :through-record-sequence) verified-through))
          page)))))


;;;; -- Live Transcript --

(-> application-transcript--publish (application list &key (:sequence (option integer)) (:attribution list)) null)
(defun application-transcript--publish (application data &key sequence attribution)
  "Publish one transcript change after updating the resident transcript."
  (when (find ':message (getf data :records) :key (lambda (record) (getf record :kind)))
    (setf data (application-transcript--annotate
                data :world   (application-transcript--mention-world application)
                     :channel (conversation-identifier (application-conversation application))
                     :limit   (- *application-client-replay-bytes* 512))))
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

(-> application-transcript--retain (application list) list)
(defun application-transcript--retain (application record)
  "Insert RECORD in cursor order, even when a stream settles late. Return its bounded form."
  (let ((records (or (application-transcript-local-records application)
                     (setf (application-transcript-local-records application)
                           (make-deque :maximum-weight  *application-transcript-local-byte-limit*
                                       :weight-function #'rest)))))
    (multiple-value-bind (bounded charge) (application-transcript--bounded-record record)
      (let* ((index   (application-transcript--local-index records (getf bounded :order)))
             (evicted (nth-value 1 (deque-insert records index (cons bounded charge)))))
        (when (plusp (length evicted))
          (let ((order (getf (first (aref evicted (1- (length evicted)))) :order))
                (prior (application-transcript-loss-order application)))
            (when (or (null prior) (application-client-history--order< prior order))
              (setf (application-transcript-loss-order application) order)))))
      bounded)))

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
        (let ((record (application-transcript--retain
                       application (application-transcript--volatile application kind data))))
          (application-transcript--publish application (list :op ':insert :records (list record)))))))
  nil)

(-> application-transcript--stream-start (application-transcript-stream) (integer 0))
(defun application-transcript--stream-start (stream)
  "Return the absolute offset of the oldest retained character."
  (max 0 (- (application-transcript-stream-end stream)
            (length (application-transcript-stream-buffer stream)))))

(-> application-transcript--stream-write (application-transcript-stream string) null)
(defun application-transcript--stream-write (stream chunk)
  "Append CHUNK, which fits in the buffer, and overwrite the oldest text as needed."
  (let* ((buffer   (application-transcript-stream-buffer stream))
         (capacity (length buffer))
         (offset   (mod (application-transcript-stream-end stream) capacity))
         (split    (min (length chunk) (- capacity offset))))
    (replace buffer chunk :start1 offset :end2 split)
    (when (< split (length chunk))
      (replace buffer chunk :start2 split))
    (incf (application-transcript-stream-end stream) (length chunk)))
  nil)

(-> application-transcript--stream-record (application-transcript-stream &key (:active-p boolean)) list)
(defun application-transcript--stream-record (stream &key active-p)
  "Return a record holding a fresh copy of the retained text in STREAM."
  (let* ((record (copy-list (application-transcript-stream-record stream)))
         (buffer (application-transcript-stream-buffer stream))
         (start  (application-transcript--stream-start stream))
         (end    (application-transcript-stream-end stream))
         (text   (make-string (- end start)))
         (offset (mod start (length buffer)))
         (split  (min (length text) (- (length buffer) offset)))
         (data   (list :format :markdown :text text :start start :end end)))
    (replace text buffer :start2 offset :end2 (+ offset split))
    (when (< split (length text))
      (replace text buffer :start1 split))
    (when active-p
      (setf data (nconc data (list :active-p t))))
    (when (eq (getf record :kind) ':message)
      (setf data (nconc data (list :role :assistant))))
    (when (and (not active-p) (plusp start))
      (setf data (nconc data (list :truncated-p t))))
    (setf (getf record :data) data)
    record))

(-> application-transcript-delta (application keyword string) null)
(defun application-transcript-delta (application kind delta)
  "Publish incremental assistant or reasoning text and retain its bounded active seed."
  (when (and (plusp (length delta)) (slot-boundp application 'conversation)
             (application-conversation application))
    (with-recursive-lock-held ((conversation-append-lock (application-conversation application)))
      (with-recursive-lock-held ((application-transcript-lock application))
        (let* ((stream (getf (application-transcript-streams application) kind))
               (limit  (if stream
                           (length (application-transcript-stream-buffer stream))
                           *application-transcript-text-limit*))
               (start  0))
          (unless stream
            (setf start (min (length delta) limit)
                  stream (application-transcript--make-stream
                          (application-transcript--volatile application kind nil) (make-string limit))
                  (getf (application-transcript-streams application) kind) stream)
            (application-transcript--stream-write stream (subseq delta 0 start))
            (application-transcript--publish
             application (list :op ':insert :records (list (application-transcript--stream-record stream :active-p t)))))
          (loop for index from start below (length delta) by limit
                for chunk = (subseq delta index (min (length delta) (+ index limit)))
                for offset = (application-transcript-stream-end stream)
                do (application-transcript--stream-write stream chunk)
                   (application-transcript--publish
                     application
                     (list :op ':append :id (getf (application-transcript-stream-record stream) :id)
                           :offset offset :text chunk
                           :retain-from (application-transcript--stream-start stream))))))))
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

(-> application-transcript--settle (application &key (:finish-p boolean)) null)
(defun application-transcript--settle (application &key (finish-p t))
  "Publish the staged records atomically. If FINISH-P is true, settle unmatched seeds as volatile records."
  (let ((records    (reverse (application-transcript-staged-records application)))
        (streams    nil)
        (active     nil)
        (remove-ids nil)
        (settled    nil))
    (loop for (kind stream) on (application-transcript-streams application) by #'cddr
          for id = (getf (application-transcript-stream-record stream) :id)
          for canonical = (loop for record in records
                                when (eq kind (application-transcript--stream-kind record))
                                  collect (getf record :id))
          do (cond
               (canonical
                (push id remove-ids)
                (push (list :id id :records canonical) streams))
               (finish-p
                (let ((record (application-transcript--retain
                               application (application-transcript--stream-record stream))))
                  (push record settled)
                  (push id remove-ids)
                  (push (list :id id :records (list id)) streams)))
               (t
                 (setf (getf active kind) stream))))
    (setf (application-transcript-streams application) active
          (application-transcript-staged-records application) nil
          (application-transcript-staged-bytes application) 0)
    (when (or streams records)
      (application-transcript--publish
       application (list :op ':replace :remove-ids remove-ids
                         :records (sort (append settled records) #'application-client-history--order<
                                        :key (lambda (record) (getf record :order)))
                         :streams streams)
       :sequence (when records (first (getf (first (last records)) :order)))))
    nil))

(-> application-transcript-finish (application) null)
(defun application-transcript-finish (application)
  "Finish the current provider streams, including one with no canonical record."
  (with-recursive-lock-held ((application-transcript-lock application))
    (application-transcript--settle application)))

(-> application-transcript--stage-limit () integer)
(defun application-transcript--stage-limit ()
  "Reserve replay space for two UTF-8 seeds and for the replacement envelope."
  (- *application-client-replay-bytes* (* 2 4 *application-transcript-text-limit*) 4096))

(-> application-transcript-record (application list) null)
(defun application-transcript-record (application raw)
  "Project a durable append. Stage streamed output until settlement or a bounded flush."
  (with-recursive-lock-held ((application-transcript-lock application))
    (when-let ((record (application-transcript--durable
                        (application-client-history--scope (application-conversation application)) raw)))
      (multiple-value-bind (record charge) (application-transcript--bounded-record record)
        (let* ((kind        (application-transcript--stream-kind record))
               (sequence    (first (getf record :order)))
               (receipt     (when (and (eq (first raw) ':message) (eq (getf (rest raw) :role) ':user))
                              (getf (rest raw) :pending-input-identifier)))
               (attribution (when receipt
                              (application-client-transcript-attribution application receipt))))
          (when (and (application-transcript-staged-records application)
                     (or attribution
                         (> (+ (application-transcript-staged-bytes application) charge)
                            (application-transcript--stage-limit))
                         (>= (length (application-transcript-staged-records application)) 128)))
            (application-transcript--settle application :finish-p nil))
          (cond
            (attribution
             (application-transcript--publish application (list :op ':insert :records (list record))
                                              :sequence sequence :attribution attribution))
            ((or (application-transcript-staged-records application)
                 (and kind (getf (application-transcript-streams application) kind)))
             (push record (application-transcript-staged-records application))
             (incf (application-transcript-staged-bytes application) charge)
             (when (> charge (application-transcript--stage-limit))
               ;; This singleton fits with its matching stream mapping.
               (application-transcript--settle application :finish-p nil)))
            (t
             (application-transcript--publish application (list :op ':insert :records (list record))
                                              :sequence sequence)))))))
  nil)

(-> application-client-history-snapshot (application &key (:world (option world))) (values list (integer 0)))
(defun application-client-history-snapshot (application &key world)
  "Return a bounded in-memory snapshot while holding the append and transcript locks."
  (let* ((conversation (application-conversation application))
         (scope        (application-client-history--scope conversation))
         (tail         (conversation-transcript-tail conversation))
         (through      (application-transcript--through application))
         (streams      (sort (loop for (nil stream) on (application-transcript-streams application) by #'cddr
                                   collect (application-transcript--stream-record stream :active-p t))
                             #'application-client-history--order< :key (lambda (record) (getf record :order)))))
    (multiple-value-bind (locals loss-p) (application-transcript--page-locals application scope)
      (let* ((tail-floor (if (zerop (deque-count tail))
                             (1+ through)
                             (min (1+ through)
                                  (application--record-sequence (first (deque-ref tail 0))))))
             (page       (application-client-history--collect
                          (lambda (emit)
                            (loop for index downfrom (1- (deque-count tail)) to 0
                                  for raw = (first (deque-ref tail index))
                                  for sequence = (application--record-sequence raw)
                                  do (setf locals (application-transcript--emit-locals locals emit sequence))
                                     (when (<= sequence through)
                                       (when-let ((record (application-transcript--durable scope raw)))
                                         (funcall emit record))))
                            (application-transcript--emit-locals locals emit (1- tail-floor)))
                          :limit        64
                          :world        world
                          :channel      (conversation-identifier conversation)
                          :older-cursor (when (and (plusp through) (> tail-floor 1))
                                          (application-client-history--cursor scope (list tail-floor 0))))))
        (when loss-p
          (setf (getf page :volatile-loss-p) t))
        (when streams
          (setf streams (getf (application-transcript--annotate
                               (list :records streams) :world world :channel (conversation-identifier conversation)
                               :limit *application-client-history-frame-limit*)
                              :records)))
        (values (list :history page :streams streams) through)))))
