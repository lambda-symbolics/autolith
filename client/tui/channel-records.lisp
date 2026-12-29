(in-package #:autolith)

(defclass terminal-transcript-presenter (transcript-presenter)
  ((ui :initarg :ui :reader application-ui :type terminal-ui
       :documentation "The terminal that displays the transcript.")
   (turn-timestamps-p
    :initform      (setting-default-value (find-setting ':turn-timestamps-p) nil)
    :accessor      transcript-presenter-turn-timestamps-p
    :type          boolean
    :documentation "Whether the server enables timestamps in turn headers."))
  (:documentation "The client context for terminal transcript layout."))

(defmethod transcript-presenter-directory ((presenter terminal-transcript-presenter))
  "Resolve links relative to the completion root of the terminal."
  (terminal-ui--completion-root (application-ui presenter)))

(defmethod application--transcript-columns ((presenter terminal-transcript-presenter))
  "Use the requested layout width or the width of the terminal."
  (or *application-transcript-layout-columns*
      (max 1 (terminal-columns (terminal-ui-terminal (application-ui presenter))))))

(-> terminal-notice--action (list) (option cons))
(defun terminal-notice--action (link)
  "Return the terminal action for a supported notice LINK."
  (cond
    ((stringp (getf link :copy-text))
     (list :copy (getf link :copy-text)))
    ((stringp (getf link :insert-text))
     (list :insert (getf link :insert-text)))
    ((stringp (getf link :url))
     (list :open-url (getf link :url)))
    ((stringp (getf link :channel-id))
     (list :insert (format nil "(open ~S)" (getf link :channel-id))))))

(-> terminal-notice-entry (list) list)
(defun terminal-notice-entry (data)
  "Render the text of DATA with its ordered semantic ranges and optional links."
  (let ((text   (getf data :text))
        (links  (make-hash-table :test #'equal))
        (offset 0)
        (entry  nil))
    (dolist (link (getf data :links))
      (setf (gethash (cons (getf link :start) (getf link :end)) links) (terminal-notice--action link)))
    (flet ((plain (end)
             (when (< offset end)
               (push (terminal-span ':plain (sanitize-text (subseq text offset end))) entry))))
      (dolist (range (getf data :ranges))
        (let ((start (getf range :start))
              (end   (getf range :end))
              (kind  (getf range :kind)))
          (when (and (integerp start) (integerp end) (<= offset start end (length text)))
            (plain start)
            (let* ((style  (or (first (find kind *application-notice-kinds* :key #'second))
                               (when (member kind *application-notice-roles*) kind) ':plain))
                   (part   (sanitize-text (subseq text start end)))
                   (action (application-spans--action style (gethash (cons start end) links))))
              (push (if action (termdown:make-widget style part action) (terminal-span style part)) entry))
            (setf offset end))))
      (plain (length text)))
    (nreverse entry)))

(defstruct terminal-channel-block
  "The owned semantic record and retained rendering state for one transcript block."
  (record nil :type list)
  (layout nil :type list)
  (preview-layout nil :type list)
  (buffer nil :type (option string))
  (metadata-characters 0 :type (integer 0))
  (head 0 :type (integer 0))
  (sanitized-buffer nil :type (option string)))

(-> terminal-channel-records--text-buffer (string &key (:end (integer 0))) string)
(defun terminal-channel-records--text-buffer (source &key (end (length source)))
  "Return an adjustable character buffer containing SOURCE before END."
  (let ((buffer (make-array (max 64 end) :element-type 'character :adjustable t :fill-pointer end)))
    (replace buffer source :end2 end)
    buffer))

(-> terminal-channel-records--text-view (string &key (:start (integer 0))) string)
(defun terminal-channel-records--text-view (buffer &key (start 0))
  "Return a fixed-length view of BUFFER from START."
  (make-array (- (length buffer) start) :element-type 'character
                                      :displaced-to buffer :displaced-index-offset start))

(-> terminal-channel-records--extend-text (string string &key (:start (integer 0))) string)
(defun terminal-channel-records--extend-text (buffer text &key (start 0))
  "Append TEXT from START to BUFFER with geometric capacity growth."
  (let* ((position (length buffer))
         (end      (+ position (- (length text) start))))
    (when (> end (array-total-size buffer))
      (adjust-array buffer (max end (* 2 (array-total-size buffer)))))
    (setf (fill-pointer buffer) end)
    (replace buffer text :start1 position :start2 start)
    buffer))

(-> terminal-channel-records--reset-display-source (terminal-channel-block) null)
(defun terminal-channel-records--reset-display-source (block)
  "Reset the sanitized buffer from the retained raw source in BLOCK."
  (let* ((source (terminal-channel-records--text (terminal-channel-block-record block)))
         (safe   (sanitize-text source)))
    (setf (terminal-channel-block-sanitized-buffer block)
          (unless (string= source safe)
            (terminal-channel-records--text-buffer safe))))
  nil)

(-> terminal-channel-records--append-display-source (terminal-channel-block string &key (:previous-return-p boolean)) null)
(defun terminal-channel-records--append-display-source (block text &key previous-return-p)
  "Sanitize raw TEXT and append the display text to BLOCK.
Collapse LF after a previous raw CR."
  (let* ((safe   (sanitize-text text))
         (buffer (terminal-channel-block-sanitized-buffer block))
         (start  (if (and previous-return-p (plusp (length text)) (char= (char text 0) #\Newline)) 1 0)))
    (cond
      (buffer
       (terminal-channel-records--extend-text buffer safe :start start))
      ((not (string= text safe))
       (let* ((source (terminal-channel-records--text (terminal-channel-block-record block)))
              (prefix (- (length source) (length text)))
              (buffer (terminal-channel-records--text-buffer source :end prefix)))
         (terminal-channel-records--extend-text buffer safe)
         (setf (terminal-channel-block-sanitized-buffer block) buffer)))))
  nil)

(-> terminal-channel-records--display-source (terminal-channel-block) string)
(defun terminal-channel-records--display-source (block)
  "Return terminal-safe text from BLOCK."
  (let ((source (terminal-channel-records--text (terminal-channel-block-record block))))
    (cond
      ((terminal-channel-block-sanitized-buffer block)
       (terminal-channel-records--text-view (terminal-channel-block-sanitized-buffer block)))
      ((terminal-channel-block-buffer block)
       source)
      (t
       (sanitize-text source)))))

(-> terminal-channel-records--append-source (terminal-channel-block list) null)
(defun terminal-channel-records--append-source (block delta)
  "Extend the owned source in BLOCK and trim amortized storage by source offset."
  (let* ((record            (terminal-channel-block-record block))
         (data              (getf record :data))
         (buffer            (terminal-channel-block-buffer block))
         (text              (getf delta :text))
         (offset            (getf delta :offset))
         (retain            (getf delta :retain-from))
         (start             (getf data :start))
         (previous-return-p (and (> (length buffer) (terminal-channel-block-head block))
                                 (char= (char buffer (1- (length buffer))) #\Return)))
         (head              (+ (terminal-channel-block-head block) (min (- retain start) (- offset start)))))
    (unless (= start retain)
      (setf (terminal-channel-block-layout block) nil))
    (when (>= head (max 1024 (- (length buffer) head)))
      (replace buffer buffer :start2 head)
      (decf (fill-pointer buffer) head)
      (setf head 0))
    (terminal-channel-records--extend-text buffer text :start (max 0 (- retain offset)))
    (setf (terminal-channel-block-head block) head
          (getf data :text) (terminal-channel-records--text-view buffer :start head)
          (getf data :start) retain
          (getf data :end) (+ offset (length text)))
    (if (= start retain)
        (terminal-channel-records--append-display-source block text :previous-return-p previous-return-p)
        (terminal-channel-records--reset-display-source block)))
  nil)

(defstruct (terminal-channel-records (:constructor terminal-channel-records-create
                                          (ui &key (presenter (make-instance 'terminal-transcript-presenter :ui ui)))))
  "The transcript rendering state for one channel on a fullscreen UI.

Callers hold the lock of UI while they read or update this state. Older pages
use a separate viewport and share the live transcript presenter."
  (ui nil :type terminal-ui :read-only t)
  (presenter nil :type terminal-transcript-presenter :read-only t)
  (unmatched nil :type list)
  (resident (make-hash-table :test #'equal) :type hash-table :read-only t)
  (streams (make-hash-table :test #'equal) :type hash-table :read-only t)
  (preview nil :type (option terminal-channel-block))
  (older-evicted-p nil :type boolean))

(-> terminal-channel-records--earlier-p (list list) boolean)
(defun terminal-channel-records--earlier-p (left right)
  "Return true when LEFT precedes RIGHT in semantic transcript order."
  (destructuring-bind (sequence ordinal) (getf left :order)
    (destructuring-bind (other-sequence other-ordinal) (getf right :order)
      (or (< sequence other-sequence)
          (and (= sequence other-sequence) (< ordinal other-ordinal))))))

(-> terminal-channel-records--text (list) string)
(defun terminal-channel-records--text (record)
  "Return the source text of RECORD."
  (or (application-client-data-text (getf record :data)) ""))

(-> terminal-channel-records--shell-fallback-details (string) list)
(defun terminal-channel-records--shell-fallback-details (text)
  "Return a combined shell output stream containing the canonical TEXT."
  (list :output-streams
        (list (list :stream ':combined :head text :tail "" :omitted-bytes 0))))

(-> terminal-channel-records--result-details (list) list)
(defun terminal-channel-records--result-details (data)
  "Return the projected display plist with locally derived presentation fields."
  (let* ((public  (getf data :details))
         (name    (getf data :name))
         (details (and (application-tool-result-display-details-p public)
                       (or (equal name "resource.edit") (not (getf data :truncated-p)))
                       public))
         (edit    (getf details :resource-edit))
         (job     (and (getf data :call-id) (getf data :job-id))))
    (cond
      (job
       (list :tool-execution :handed-off-p t :job (list :id job :state ':running)))
      ((equal name "resource.edit")
       (when (and (application-tool-result-display--plist-p edit '(:delimiter-warning-p))
                  (= (length edit) 2) (typep (getf edit :delimiter-warning-p) 'boolean))
         (list :resource-edit (list* :summary (application--first-line-summary (getf data :text)) edit))))
      ((equal name "shell.run")
       (if (application-tool-result-display-shell-p (getf details :output-streams) (getf data :text))
           details
           (if (eq (getf data :status) ':error)
               (list :shell-invocation-diagnostic-p t)
               (terminal-channel-records--shell-fallback-details (getf data :text)))))
      (t
       (application-tool-result-display-details data details)))))

(-> terminal-channel-records--tool (list) list)
(defun terminal-channel-records--tool (record)
  "Return a schema row for a lookup or a native call or result for the transcript."
  (let* ((data    (getf record :data))
         (name    (getf data :name))
         (learn-p (equal name "learn")))
    (cond
      ((eq (getf record :kind) ':tool-result)
       ;; A merged schema row has no single call to update. Show failures separately.
       (list :tool-result :tool name :tool-label (getf data :label)
             :call-id (unless learn-p (getf data :call-id))
             :status (getf data :status) :output (getf data :text)
             :details (terminal-channel-records--result-details data)))
      (learn-p
       (let* ((arguments (getf data :arguments))
              (namespace (and (json-object-p arguments) (json-get arguments "namespace")))
              (label     (and (stringp namespace) (sanitize-text namespace :single-line-p t))))
         (list :tool-schemas :names (when (non-empty-string-p label) (list label)))))
      (t
       (let ((call (copy-list data)))
         (when (eq (getf call :arguments) ':null)
           (setf (getf call :arguments) nil))
         (cons ':tool-call call))))))

(-> terminal-channel-records--mention-bindings (t) list)
(defun terminal-channel-records--mention-bindings (mentions)
  "Return Markdown bindings for MENTIONS, ignoring delivery identifiers."
  (when (proper-list-p mentions)
    (loop for mention in mentions
          when (plist-schema-p mention :keyword-keys-p t)
            append (let ((label          (getf mention :label))
                         (participant-id (getf mention :participant-id)))
                     (when (and (stringp label) (> (length label) 1) (char= (char label 0) #\@)
                                (non-empty-string-p participant-id)
                                (not (uiop:string-prefix-p "@" participant-id)))
                       (list (list (subseq label 1) ':legend-accent participant-id)))))))

(-> terminal-channel-records-lisp-entry (transcript-presenter list string) list)
(defun terminal-channel-records-lisp-entry (presenter record text)
  "Return the local Lisp presentation of sanitized TEXT from one input or output RECORD.
PRESENTER describes the tools of background handoffs."
  (let* ((data   (getf record :data))
         (name   (getf data :name))
         (lisp-p (eq (getf data :format) ':lisp)))
    (cond
      ((eq (getf record :kind) ':input)
       (when lisp-p
         (application-lisp--source-entry text :prompt (if (getf data :async-p) "? " "* "))))
      ((equal name "stdout")
       (application-lisp--output-spans
        text :header (if-let ((identifier (getf data :submission-id)))
                       (format nil "? output ~A" identifier)
                       "· output")))
      ((equal name "handoff")
       (application-lisp--handoff-entry presenter data))
      ((equal name "async-result")
       (terminal-channel-records--async-lisp-result presenter data text))
      ((or (equal name "value") lisp-p)
       (application-lisp--result-entry
        presenter
        (application-lisp-evaluation-create :status ':ok :output "" :values (list text)
                                            :value-kinds (list (if lisp-p ':lisp ':text)))))
      ((equal name "no-values")
       (application-lisp--result-entry presenter (application-lisp-evaluation-create :status ':ok :output "")))
      ((member name '("aborted" "error") :test #'equal)
       (application-lisp--result-entry
        presenter
        (application-lisp-evaluation-create :status (if (equal name "aborted") ':aborted ':error)
                                            :output "" :condition (when (plusp (length text)) text)))))))

(-> terminal-channel-records--async-lisp-result (transcript-presenter list string) list)
(defun terminal-channel-records--async-lisp-result (presenter data text)
  "Return the outcome of one background Lisp evaluation in DATA below the identifier of the job.
DATA contains the evaluation if the job finished it. Otherwise the sanitized
TEXT contains the report of the job."
  (flet ((sanitize (value)
           "Return VALUE sanitized if it is a string."
           (if (stringp value) (sanitize-text value) value)))
    (cons (terminal-span ':notice (format nil "? ~A~%" (getf data :job-id)))
          (if (typep (getf data :status) 'application-lisp-evaluation-status)
              (application-lisp--result-entry
               presenter
               (application-lisp-evaluation-create :status      (getf data :status)
                                                   :output      ""
                                                   :values      (mapcar #'sanitize (getf data :values))
                                                   :value-kinds (getf data :value-kinds)
                                                   :condition   (sanitize (getf data :condition))))
              (list (terminal-span (if (eq (getf data :state) ':completed) ':success ':failure) text))))))

(-> terminal-channel-records--entry
    (transcript-presenter terminal-channel-block integer
     &key (:collapsed-p boolean) (:toggle-action (option list)))
    list)
(defun terminal-channel-records--entry (application block width &key collapsed-p toggle-action)
  "Lay out a message, reasoning summary or notice at WIDTH."
  (let* ((*application-transcript-layout-columns* width)
         (record                                  (terminal-channel-block-record block))
         (data                                    (getf record :data))
         (source                                  (terminal-channel-records--display-source block)))
    (case (getf record :kind)
      ((:input :output)
       (or (terminal-channel-records-lisp-entry application record source) (list (terminal-span ':plain source))))
      (:thought
       (application--reasoning-summary-entry application source
                                             :collapsed-p   collapsed-p
                                             :toggle-action toggle-action))
      (:message
       (let ((mentions (terminal-channel-records--mention-bindings (getf data :mentions))))
         (if (getf data :delivery)
             (application--channel-message-entry
              application
              (list :summary source
                    :message (list :kind        (getf data :delivery)
                                   :sender      (getf data :participant-id)
                                   :sender-name (getf data :author)
                                   :target      (getf data :channel-id)
                                   :source      (getf data :source-channel-id)
                                   :mentioned   (getf data :mentioned)))
              (getf record :time)
              :mentions mentions)
             (application--render-message
              application source
              (application--message-header application :role      (getf data :role)
                                                       :author    (getf data :author)
                                                       :timestamp (getf record :time))
              :mentions mentions))))
      (:compaction
       (terminal-notice-line source))
      (:notice
       (or (and (eq (getf data :format) ':lisp)
                (syntax--highlight-spans source :language *application-common-lisp-language*))
           (list (terminal-span (case (getf data :severity)
                                  (:error
                                   ':failure)
                                  (:warning
                                   ':notice)
                                  (otherwise
                                   ':plain)) source))))
      (otherwise
       (terminal-form-entry record)))))

(-> terminal-channel-records--notice (transcript-presenter list) (option list))
(defun terminal-channel-records--notice (presenter record)
  "Return a conversation record for a notice with a native presentation for PRESENTER."
  (let* ((data   (getf record :data))
         (name   (getf data :name))
         (text   (getf data :text))
         (fields (list :time (getf record :time))))
    (cond
      ((or (typep (getf data :live-job-count) '(integer 1))
           (typep (getf data :live-agent-count) '(integer 1)))
       (list* :assistant-yield :job-count (getf data :live-job-count)
              :agent-count (getf data :live-agent-count) :author (getf data :author) fields))
      ((equal name "operation")
       (list* :operation-request :operation (sanitize-text (getf data :label) :single-line-p t)
              :summary           (sanitize-text text) fields))
      ((equal name "idle-subscription")
       (list* :operation-request :message (list :event      ':idle-subscription
                                               :sender      (getf data :participant-id)
                                               :sender-name (getf data :author))
              fields))
      ((equal name "job-completion")
       (let* ((outcome (find (getf data :status) *application-transcript-job-outcomes*
                             :key #'string-downcase :test #'equal))
              (details (getf data :details))
              (shell   (when (equal (getf data :label) "shell.run")
                         (list :details
                               (if (and (not (getf data :truncated-p))
                                        (application-tool-result-display-details-p details)
                                        (application-tool-result-display-shell-p (getf details :output-streams) text))
                                   details
                                   (terminal-channel-records--shell-fallback-details text))))))
         (list* :job-completion :job-id (getf data :job-id) :outcome outcome
                :summary text :transcript-shell shell
                :reason (when-let ((reason (getf data :reason))) (sanitize-text reason))
                fields)))
      ((equal name "continuation")
       (list* :side-status :spans (application--continuation-entry (sanitize-text text)) fields))
      ((equal name "tool-schemas")
       (list* :tool-schemas :names (getf data :names) fields))
      ((document-p data)
       (list* :side-status :spans (terminal-document-entry presenter data) fields))
      ((getf data :level)
       (list* :side-status :spans (terminal-notice-entry data) fields)))))

(-> terminal-channel-records--value-characters (t) (integer 0))
(defun terminal-channel-records--value-characters (value)
  "Return a character charge for VALUE, with a minimum of eight per retained value.
Walk containers iteratively and only traverse shared contents once."
  (let ((pending    (list value))
        (seen       (make-hash-table :test #'eq))
        (characters 0))
    (loop while pending
          for item = (pop pending)
          do (typecase item
               (string
                (incf characters (max 8 (length item))))
               ((or cons hash-table vector)
                (incf characters 8)
                (unless (gethash item seen)
                  (setf (gethash item seen) t)
                  (typecase item
                    (cons
                     (push (rest item) pending)
                     (push (first item) pending))
                    (hash-table
                     (maphash (lambda (key entry)
                                (push key pending)
                                (push entry pending)) item))
                    (vector
                     (loop for entry across item do (push entry pending))))))
               (t
                (incf characters 8))))
    characters))

(-> terminal-channel-records--metadata-characters (list) (integer 0))
(defun terminal-channel-records--metadata-characters (record)
  "Return the charge for the native data of tool calls, tool results and notices.
The text, the ranges and the links are not charged."
  (if (member (getf record :kind) '(:tool-call :tool-result :notice))
      (terminal-channel-records--value-characters
       (loop for (key value) on (getf record :data) by #'cddr
             unless (member key '(:text :ranges :links)) append (list key value)))
      0))

(-> terminal-channel-records--source-characters (terminal-channel-block &key (:cache list)) (integer 0))
(defun terminal-channel-records--source-characters (block &key (cache (terminal-channel-block-layout block)))
  "Return the charge for sources and parser storage separate from viewport output."
  (+ (length (terminal-channel-records--text (terminal-channel-block-record block)))
     (terminal-channel-block-metadata-characters block)
     (length (or (terminal-channel-block-sanitized-buffer block) ""))
     (length (when-let ((stream (getf (getf cache :state) :stream)))
               (termdown:markdown-stream-pending stream)))))

(-> terminal-channel-records--message-header (transcript-presenter list) list)
(defun terminal-channel-records--message-header (application record)
  "Return the effective message header for RECORD."
  (let ((data (getf record :data)))
    (application--message-header application :role (getf data :role) :author (getf data :author)
                                            :timestamp (getf record :time))))

(-> terminal-channel-records--header-key (list) list)
(defun terminal-channel-records--header-key (header)
  "Snapshot header roles, text and actions independently of mutable metadata."
  (mapcar (lambda (item)
            (list (terminal-span-style item) (copy-seq (termdown:item-text item))
                  (when (termdown:widget-p item) (copy-tree (termdown:widget-action item)))))
          header))

(-> terminal-channel-records--stream-context (terminal-ui) list)
(defun terminal-channel-records--stream-context (ui)
  "Snapshot the serializers and effective controls used for resident streamed rows."
  (list #'terminal--render-spans #'terminal-ui--stream-output #'sanitize-text #'ansi-link-urls
        (terminal-styled-p (terminal-ui-terminal ui))
        (copy-seq *terminal-style-reset*)
        (mapcar #'terminal-style-sequence *terminal-style-names*)))

(-> terminal-channel-records--stream-render
    (terminal-channel-records terminal-channel-block integer &key (:prefix string) (:cache list))
    (values string string list (option (integer 0)) list))
(defun terminal-channel-records--stream-render (renderer block width &key (prefix "") cache)
  "Return plain and styled output, regions, an optional plain cut and the next publication state."
  (let* ((*application-transcript-layout-columns* width)
         (application                             (terminal-channel-records-presenter renderer))
         (ui                                      (terminal-channel-records-ui renderer))
         (record                                  (terminal-channel-block-record block))
         (data                                    (getf record :data))
         (header                                  (terminal-channel-records--message-header application record))
         (header-key                              (terminal-channel-records--header-key header))
         (context                                 (terminal-channel-records--stream-context ui))
         (publication                             (list :source        (terminal-channel-records--display-source block)
                                                        :stream-p      t
                                                        :finished-p    nil
                                                        :append-only-p t
                                                        :mentions      (terminal-channel-records--mention-bindings
                                                                        (getf data :mentions)))))
    (multiple-value-bind (rows tail state reuse-p retained)
        (terminal-ui--markdown-advance publication width :state         (when (and (equal prefix (getf cache :prefix))
                                                                                 (equal header-key (getf cache :header))
                                                                                 (equal context (getf cache :context)))
                                                                          (getf cache :state))
                                                        :base-directory (terminal-ui--completion-root ui))
      (let* ((committed-end (if reuse-p (getf cache :text-end) 0))
             (start         (when reuse-p
                              (if (zerop retained)
                                  committed-end
                                  ;; Only the previous replacement can contain newly retained rows.
                                  (+ (getf cache :preview-start)
                                     (nth (- retained (getf cache :preview-retained))
                                          (getf cache :preview-offsets))))))
             (head-text     (if reuse-p "" (concatenate 'string prefix (terminal--spans-text header))))
             (head-display  (if reuse-p "" (concatenate 'string prefix
                                                          (terminal--render-spans (terminal-ui-terminal ui) header))))
             (head-regions  (unless reuse-p
                              (termdown:shift-regions (termdown:widget-regions header) (length prefix)))))
        (multiple-value-bind (text display regions) (terminal-ui--stream-output (terminal-ui-terminal ui) rows)
          (multiple-value-bind (tail-text tail-display tail-regions tail-ends)
              (terminal-ui--stream-output (terminal-ui-terminal ui) tail :row-ends-p t)
            (let* ((offset        (+ (length head-text) (length text)))
                   (preview-start (+ (or start 0) offset)))
              (values (concatenate 'string head-text text tail-text)
                      (concatenate 'string head-display display tail-display)
                      (append head-regions (termdown:shift-regions regions (length head-text))
                              (termdown:shift-regions tail-regions offset))
                      start
                      (list :state state :prefix prefix :text-end (if (zerop retained) preview-start committed-end)
                            :preview-start preview-start :preview-retained retained :preview-offsets (cons 0 tail-ends)
                            :raw-end (getf data :end) :role (getf data :role)
                            :header header-key :context context)))))))))

(-> terminal-channel-records--stream-content
    (terminal-channel-records terminal-channel-block integer &key (:prefix string)) (values string string list))
(defun terminal-channel-records--stream-content (renderer block width &key (prefix ""))
  "Return the full Markdown layout from the source in BLOCK at WIDTH."
  (setf (terminal-channel-block-layout block) nil)
  (multiple-value-bind (text display regions)
      (terminal-channel-records--stream-render renderer block width :prefix prefix)
    (values text display regions)))

(-> terminal-channel-records--stream-update (terminal-channel-records terminal-channel-block list) boolean)
(defun terminal-channel-records--stream-update (renderer block record)
  "Publish the Markdown suffix of BLOCK in the chunk for RECORD.
Commit parser offsets after successful replacement."
  (let* ((ui       (terminal-channel-records-ui renderer))
         (viewport (terminal-ui-viewport ui)))
    (multiple-value-bind (text display regions start cache)
        (terminal-channel-records--stream-render
         renderer block (clinedi:transcript-viewport-width viewport)
         :prefix (getf record :prefix "") :cache (terminal-channel-block-layout block))
      (when (clinedi:transcript-viewport-replace
             viewport (getf record :tag) :text text :display display :regions regions :start start
             :layout-function   (terminal-ui-fullscreen--record-layout-function ui record)
             :source-characters (terminal-channel-records--source-characters block :cache cache))
        (setf (terminal-channel-block-layout block) cache)
        t))))

(-> terminal-channel-records--presentation-metadata (terminal-channel-records terminal-channel-block) list)
(defun terminal-channel-records--presentation-metadata (renderer block)
  "Construct source-backed presentation callbacks without an eager initial layout."
  (let ((application (terminal-channel-records-presenter renderer))
        (record      (terminal-channel-block-record block)))
    (cond
      ((and (eq (getf record :kind) ':message) (getf (getf record :data) :active-p))
       (list :content-layout (lambda (width prefix)
                               (terminal-channel-records--stream-content renderer block width :prefix prefix))
             :source-characters (lambda () (terminal-channel-records--source-characters block)) :group ':stream))
      ((eq (getf record :kind) ':thought)
       (let ((toggle-action (list ':toggle-reasoning (getf record :id))))
         (list :entry-layout
               (lambda (width)
                 (terminal-channel-records--entry application block width
                   :collapsed-p t :toggle-action toggle-action))
               :expanded-entry-layout
               (lambda (width)
                 (terminal-channel-records--entry application block width
                   :collapsed-p nil :toggle-action toggle-action))
               :source-characters (lambda () (terminal-channel-records--source-characters block)))))
      (t
       (list :entry-layout      (lambda (width) (terminal-channel-records--entry application block width))
             :source-characters (lambda () (terminal-channel-records--source-characters block)))))))

(-> terminal-channel-records--presentation (terminal-channel-records terminal-channel-block) list)
(defun terminal-channel-records--presentation (renderer block)
  "Translate one block for the shared transcript presenter."
  (let* ((application (terminal-channel-records-presenter renderer))
         (record      (terminal-channel-block-record block))
         (data        (getf record :data))
         (id          (getf record :id))
         (source      (case (getf record :kind)
                        ((:tool-call :tool-result)
                         (terminal-channel-records--tool record))
                        (:notice
                         (terminal-channel-records--notice application record)))))
    (cond
      ((and (eq (getf record :kind) ':notice) (getf data :call-id))
       (let ((entry (list (terminal-span ':annotation
                                         (format nil "  ~A" (sanitize-text (document-text data) :single-line-p t))))))
         (list id entry
               (list :kind                       ':annotation
                     :call-key                   (application--tool-outcome-key ':call (getf data :call-id))
                     :annotations entry :permission-denial-p (getf data :permission-denial-p)
                     :retained-source-characters (terminal-channel-records--source-characters block)))))
      (source
       (when-let ((presentation (application--record-presentation application source id)))
         (setf (getf (third presentation) :retained-source-characters)
               (terminal-channel-records--source-characters block))
         presentation))
      (t
       (let* ((metadata (terminal-channel-records--presentation-metadata renderer block))
              (layout   (getf metadata :entry-layout)))
         (list id (if layout (funcall layout (application--transcript-columns application))
                      (list (terminal-span ':plain "")))
               metadata))))))

(-> terminal-channel-records--forget (terminal-channel-records list) null)
(defun terminal-channel-records--forget (renderer identifiers)
  "Release semantic records along with their resident presentation."
  (let* ((ui    (terminal-channel-records-ui renderer))
         (index (terminal-ui-presentation-records ui)))
    (dolist (id identifiers)
      (dolist (key (or (getf (gethash id index) :identifiers) (list id)))
        (remhash key (terminal-channel-records-resident renderer))))
    (setf (terminal-channel-records-older-evicted-p renderer) t)
    (terminal-ui-fullscreen--forget-evicted ui identifiers)))

(-> terminal-channel-records--track (terminal-channel-records list) terminal-channel-block)
(defun terminal-channel-records--track (renderer record)
  "Make an owned block for RECORD and retain active stream buffers."
  (let* ((active (getf (getf record :data) :active-p))
         (owned  (if active (copy-list record) record))
         (source (terminal-channel-records--text record))
         (buffer (when active (terminal-channel-records--text-buffer source)))
         (block  (make-terminal-channel-block
                  :record owned :buffer buffer
                  :metadata-characters (terminal-channel-records--metadata-characters record))))
    (when active
      (setf (getf owned :data) (copy-list (getf record :data))
            (getf (getf owned :data) :text) (terminal-channel-records--text-view buffer)
            (gethash (getf owned :id) (terminal-channel-records-streams renderer)) block)
      (terminal-channel-records--reset-display-source block))
    block))

(-> terminal-channel-records--flush-preview (terminal-channel-records) null)
(defun terminal-channel-records--flush-preview (renderer)
  "Place the current reasoning summary in the transcript before the first reply."
  (when-let ((block (shiftf (terminal-channel-records-preview renderer) nil)))
    (let ((ui (terminal-channel-records-ui renderer))
          (id (getf (terminal-channel-block-record block) :id)))
      (setf (terminal-ui-preview-rows ui) nil
            (terminal-channel-block-preview-layout block) nil)
      (setf (gethash id (terminal-channel-records-resident renderer)) block)
      (terminal-ui-fullscreen--apply-presentations
       ui (list (terminal-channel-records--presentation renderer block)))))
  nil)

(-> terminal-channel-records--insert (terminal-channel-records list) null)
(defun terminal-channel-records--insert (renderer records)
  "Insert ordered, previously unseen RECORDS into the fullscreen viewport."
  (let ((ui       (terminal-channel-records-ui renderer))
        (resident (terminal-channel-records-resident renderer)))
    (dolist (record records)
      (let ((id (getf record :id)))
        (unless (or (gethash id resident) (gethash id (terminal-channel-records-streams renderer)))
          (let ((block (terminal-channel-records--track renderer record)))
            (cond
              ((and (eq (getf record :kind) ':thought) (getf (getf record :data) :active-p))
               (setf (terminal-channel-records-preview renderer) block))
              (t
               (when (eq (application-transcript--stream-kind record) ':message)
                 (terminal-channel-records--flush-preview renderer))
               (when-let ((presentation (terminal-channel-records--presentation renderer block)))
                 (let ((key (getf (third presentation) :call-key)))
                   (if (and key (eq (getf record :kind) ':tool-result)
                            (not (gethash key (terminal-ui-presentation-records ui))))
                       ;; Defer a result at a page boundary until its call arrives.
                       (push record (terminal-channel-records-unmatched renderer))
                       (progn
                         (setf (gethash id resident) block)
                         (terminal-ui-fullscreen--apply-presentations ui (list presentation)))))))))))))
  nil)

(-> terminal-channel-records--append (terminal-channel-records list) (member :applied :resync))
(defun terminal-channel-records--append (renderer delta)
  "Apply DELTA if it begins at the current end of the associated active stream."
  (let* ((id     (getf delta :id))
         (block  (gethash id (terminal-channel-records-streams renderer)))
         (record (and block (terminal-channel-block-record block)))
         (data   (getf record :data))
         (offset (getf delta :offset))
         (text   (getf delta :text))
         (start  (getf data :start))
         (retain (getf delta :retain-from)))
    (if (and block (integerp offset) (integerp retain) (stringp text)
             (eql offset (getf data :end)) (<= start retain (+ offset (length text))))
        (let ((ui (terminal-channel-records-ui renderer)))
          (terminal-channel-records--append-source block delta)
          (when (gethash id (terminal-channel-records-resident renderer))
            (let ((entry (gethash id (terminal-ui-presentation-records ui))))
              (when entry
                (if (getf entry :content-layout)
                    (terminal-channel-records--stream-update renderer block entry)
                    (terminal-ui-fullscreen--publish-replacement ui entry id)))))
          ':applied)
        ':resync)))

(-> terminal-channel-records--reset-viewport (terminal-channel-records (option (integer 1))) null)
(defun terminal-channel-records--reset-viewport (renderer width)
  "Start an empty native transcript at WIDTH or the terminal width. Release the previous page's identities."
  (let ((ui (terminal-channel-records-ui renderer)))
    (terminal-ui--clear-finalized ui)
    (clrhash (terminal-ui-presentation-records ui))
    (setf (terminal-ui-viewport ui)
          (clinedi:make-transcript-viewport
           :width           (or width (max 1 (terminal-columns (terminal-ui-terminal ui))))
           :character-limit *fullscreen-transcript-character-limit*
           :evict-function  (lambda (ids) (terminal-channel-records--forget renderer ids)))
          (terminal-ui-compact-tail-group ui) nil))
  nil)

(-> terminal-channel-records--chunk-record (terminal-channel-records list) list)
(defun terminal-channel-records--chunk-record (renderer identifiers)
  "Return the earliest semantic record associated with a resident chunk."
  (let ((earliest nil))
    (dolist (id identifiers)
      (when-let ((block (gethash id (terminal-channel-records-resident renderer))))
        (let ((record (terminal-channel-block-record block)))
          (when (or (null earliest) (terminal-channel-records--earlier-p record earliest))
            (setf earliest record)))))
    earliest))

(-> terminal-channel-records--settlement-candidate (terminal-channel-records list list) list)
(defun terminal-channel-records--settlement-candidate (renderer event removed)
  "Capture a complete one-to-one newest message before settlement forgets its identities."
  (let* ((ui       (terminal-channel-records-ui renderer))
         (viewport (terminal-ui-viewport ui))
         (records  (getf event :records))
         (links    (getf event :streams))
         (link     (first links))
         (id       (getf link :id))
         (record   (first records))
         (next-id  (getf record :id))
         (block    (gethash id (terminal-channel-records-streams renderer)))
         (old      (when block (terminal-channel-block-record block)))
         (data     (getf record :data))
         (old-data (getf old :data))
         (cache    (when block (terminal-channel-block-layout block)))
         (state    (getf cache :state))
         (entry    (gethash id (terminal-ui-presentation-records ui)))
         (width    (clinedi:transcript-viewport-width viewport)))
    (unless (and (= 1 (length records) (length links))
                 (equal (getf link :records) (list next-id))
                 (member id removed :test #'equal)
                 (every (lambda (key) (member key (list id next-id) :test #'equal)) removed)
                 block (eq block (gethash id (terminal-channel-records-resident renderer)))
                 (or (equal id next-id)
                     (and (not (gethash next-id (terminal-channel-records-resident renderer)))
                          (not (gethash next-id (terminal-channel-records-streams renderer)))
                          (not (gethash next-id (terminal-ui-presentation-records ui)))))
                 (eq (getf old :kind) ':message) (eq (getf record :kind) ':message)
                 (getf old-data :active-p) (not (getf data :active-p))
                 (eq (getf data :format) (getf old-data :format))
                 (member (getf data :format) '(:plain :markdown))
                 (eq (getf old-data :role) (getf cache :role))
                 (eq (getf data :role) (getf cache :role))
                 (eql 0 (getf old-data :start)) (eql 0 (getf data :start))
                 (eql (getf cache :raw-end) (getf old-data :end))
                 (eql (getf old-data :end) (length (terminal-channel-records--text old)))
                 (eql (getf data :end) (length (terminal-channel-records--text record)))
                 (string= (terminal-channel-records--text old) (terminal-channel-records--text record))
                 (eq (getf entry :group) ':stream)
                 (equal (getf entry :identifiers) (list id))
                 (equal (getf entry :tag) (list id))
                 (equal (clinedi:transcript-viewport-last-tag viewport) (list id))
                 (typep (getf cache :text-end) '(integer 0))
                 (equal (getf entry :prefix "") (getf cache :prefix))
                 (terminal-ui--markdown-compatible-p
                  state width :mentions       (terminal-channel-records--mention-bindings (getf data :mentions))
                              :base-directory (terminal-ui--completion-root ui))
                 (equal (getf cache :context) (terminal-channel-records--stream-context ui))
                 (or (not (terminal-styled-p (terminal-ui-terminal ui))) (null (terminal-style-sequence ':plain))))
      (return-from terminal-channel-records--settlement-candidate nil))
    (let* ((*application-transcript-layout-columns* width)
           (source                                  (terminal-channel-records--display-source block)))
      ;; SOURCE can alias a growing buffer. Its live length is not a publication receipt.
      (when (and (eql (getf state :source-length) (length (getf state :source)))
                 (eql (getf state :source-length) (length source))
                 (string= source (getf state :source))
                 (equal (getf cache :header)
                        (terminal-channel-records--header-key
                         (terminal-channel-records--message-header (terminal-channel-records-presenter renderer) record))))
        (list :block block :record record :tag (getf entry :tag) :source source :cache cache)))))

(-> terminal-channel-records--adopt-settled-prefix (terminal-channel-records list) boolean)
(defun terminal-channel-records--adopt-settled-prefix (renderer candidate)
  "Seal a proven message tail and install canonical callbacks without rebuilding committed rows."
  (let* ((ui       (terminal-channel-records-ui renderer))
         (viewport (terminal-ui-viewport ui))
         (record   (getf candidate :record))
         (id       (getf record :id))
         (tag      (getf candidate :tag))
         (cache    (getf candidate :cache))
         (block    (make-terminal-channel-block :record record))
         (next     (terminal-ui-fullscreen--entry-record
                    ui id (terminal-channel-records--presentation-metadata renderer block))))
    (unless (and (equal tag (clinedi:transcript-viewport-last-tag viewport))
                 (equal (getf next :prefix) (getf cache :prefix)))
      (return-from terminal-channel-records--adopt-settled-prefix nil))
    (setf (terminal-channel-block-layout (getf candidate :block)) nil)
    (multiple-value-bind (rows supported-p)
        (handler-case (terminal-ui--markdown-seal (getf cache :state) (getf candidate :source))
          (error () (values nil nil)))
      (unless supported-p
        (return-from terminal-channel-records--adopt-settled-prefix nil))
      (multiple-value-bind (text display regions) (terminal-ui--stream-output (terminal-ui-terminal ui) rows)
        (let ((suffix (string #\Newline)))
          (unless (handler-case
                      (clinedi:transcript-viewport-replace
                       viewport tag :start (getf cache :text-end)
                       :text (concatenate 'string text suffix) :display (concatenate 'string display suffix)
                       :regions            regions
                       :layout-function    (terminal-ui-fullscreen--record-layout-function ui next)
                       :source-characters  (terminal-ui-fullscreen--record-source-characters next))
                    (clinedi::viewport-suffix-boundary-error () nil))
            (return-from terminal-channel-records--adopt-settled-prefix nil))))
      ;; Replacement can evict the chunk. Never retag an unrelated surviving chunk.
      (when (equal tag (clinedi:transcript-viewport-last-tag viewport))
        (setf (clinedi:transcript-viewport-last-tag viewport) (getf next :tag)
              (gethash id (terminal-channel-records-resident renderer)) block)
        (terminal-ui-fullscreen--index-record ui next)
        (terminal-ui--remember-finalized ui (list id) :note-output-p nil))
      (setf (terminal-ui-compact-tail-group ui) nil)
      t)))

(-> terminal-channel-records--splice-before
    (terminal-channel-records list &key (:gap-count (integer 0)) (:suffix-count (integer 0)) (:candidate list)) null)
(defun terminal-channel-records--splice-before (renderer records &key (gap-count 0) (suffix-count 0) candidate)
  "Splice RECORDS over the retained gap before the unprocessed original suffix.
GAP-COUNT and SUFFIX-COUNT count the original chunks in the gap and suffix."
  (let* ((ui          (terminal-channel-records-ui renderer))
         (viewport    (terminal-ui-viewport ui))
         (chunk-count (clinedi:transcript-viewport-chunk-count viewport))
         (count       (min gap-count (max 0 (- chunk-count suffix-count))))
         (position    (- chunk-count suffix-count count))
         (target      (when (< -1 position chunk-count)
                        (clinedi:transcript-viewport-chunk-tag viewport position))))
    (unless target
      (terminal-channel-records--insert renderer records)
      (return-from terminal-channel-records--splice-before nil))
    (when (and candidate (= count 1) (zerop suffix-count)
               (equal target (getf candidate :tag))
               (equal records (list (getf candidate :record)))
               (terminal-channel-records--adopt-settled-prefix renderer candidate))
      (return-from terminal-channel-records--splice-before nil))
    (let* ((width                                   (clinedi:transcript-viewport-width viewport))
           (*fullscreen-transcript-character-limit* nil)
           (*application-transcript-layout-columns* width)
           (page                                    (terminal-ui-create :terminal (terminal-ui-terminal ui)))
           (blocks                                  nil))
      (clinedi:transcript-viewport-resize (terminal-ui-viewport page) width)
      (setf (terminal-ui-compact-tail-group page) (terminal-ui-compact-tail-group ui))
      (dolist (record records)
        (let* ((block        (terminal-channel-records--track renderer record))
               (presentation (terminal-channel-records--presentation renderer block)))
          (when presentation
            (push block blocks)
            (terminal-ui-fullscreen--apply-presentations page (list presentation)))))
      (maphash (lambda (key record)
                 (setf (gethash key (terminal-ui-presentation-records ui)) record))
               (terminal-ui-presentation-records page))
      (dolist (block blocks)
        (let ((id (getf (terminal-channel-block-record block) :id)))
          (when (terminal-ui--finalized-p page id)
            (setf (gethash id (terminal-channel-records-resident renderer)) block)
            (terminal-ui--remember-finalized ui (list id) :note-output-p nil))))
      (clinedi:transcript-viewport-splice viewport target (terminal-ui-viewport page) :count count)
      (setf (terminal-ui-compact-tail-group ui) (terminal-ui-compact-tail-group page))))
  nil)

(-> terminal-channel-records--settle (terminal-channel-records list list &key (:candidate list)) null)
(defun terminal-channel-records--settle (renderer records removed &key candidate)
  "Splice removed streams and place ordered canonical RECORDS around resident anchors."
  (let* ((ui           (terminal-channel-records-ui renderer))
         (viewport     (terminal-ui-viewport ui))
         (index        (terminal-ui-presentation-records ui))
         (resident     (terminal-channel-records-resident renderer))
         (affected     (make-hash-table :test #'equal))
         (chunks       (loop for position below (clinedi:transcript-viewport-chunk-count viewport)
                             collect (clinedi:transcript-viewport-chunk-tag viewport position)))
         (pending      nil)
         (outcomes     nil)
         (gap-count    0)
         (suffix-count (length chunks)))
    (dolist (id removed)
      (when-let ((entry (gethash id index)))
        (setf (gethash (getf entry :tag) affected) t)))
    (dolist (record records)
      (if (or (eq (getf record :kind) ':tool-result)
              (and (eq (getf record :kind) ':notice)
                   (equal (getf (getf record :data) :name) "job-completion")))
          (push record outcomes)
          (push record pending)))
    (setf pending (nreverse pending))
    (dolist (tag chunks)
      ;; Remove reserved separators through the same gaps as replaced streams.
      (when-let ((entry (loop for id in tag thereis (gethash id index))))
        (when (getf entry :history-separator)
          (setf (gethash tag affected) t)))
      (when (gethash tag affected)
        (dolist (id (terminal-ui-fullscreen--identifiers ui tag))
          (remhash id resident))
        (terminal-ui-fullscreen--forget-evicted ui tag)))
    (setf (terminal-ui-compact-tail-group ui) nil)
    ;; New chunks are before the unprocessed original chunks, even after front eviction.
    (dolist (tag chunks)
      (decf suffix-count)
      (if (gethash tag affected)
          (incf gap-count)
          (let* ((anchor (terminal-channel-records--chunk-record renderer tag))
                 (before (when anchor
                           (loop while (and pending (terminal-channel-records--earlier-p (first pending) anchor))
                                 collect (pop pending)))))
            (when (or (plusp gap-count) before)
              (terminal-channel-records--splice-before renderer before
                                                       :gap-count gap-count :suffix-count (1+ suffix-count))
              (setf gap-count 0))
            (when-let ((entry (loop for id in tag thereis (gethash id index))))
              (let ((prefix (if (terminal-ui--separated-p (terminal-ui-compact-tail-group ui)
                                                        (getf entry :group))
                                (string #\Newline) "")))
                (unless (equal prefix (getf entry :prefix ""))
                  (setf (getf entry :prefix) prefix)
                  (terminal-ui-fullscreen--publish-replacement ui entry (getf entry :identifier))))
              (unless (eq (getf entry :group) ':attached)
                (setf (terminal-ui-compact-tail-group ui) (getf entry :group)))))))
    (if (plusp gap-count)
        (terminal-channel-records--splice-before renderer pending :gap-count gap-count :candidate candidate)
        (terminal-channel-records--insert renderer pending))
    ;; Publish outcomes after their calls so paired results replace the call chunk in place.
    (terminal-channel-records--insert renderer (nreverse outcomes)))
  nil)

(-> terminal-channel-records--replace (terminal-channel-records list) null)
(defun terminal-channel-records--replace (renderer event)
  "Apply the removals and replacement records in EVENT."
  (let* ((ui        (terminal-channel-records-ui renderer))
         (streams   (terminal-channel-records-streams renderer))
         (records   (getf event :records))
         (removed   (remove-duplicates (append (getf event :remove-ids) (mapcar (lambda (record) (getf record :id)) records))
                                       :test #'equal))
         (candidate (terminal-channel-records--settlement-candidate renderer event removed)))
    (dolist (id removed)
      (when (and (terminal-channel-records-preview renderer)
                 (eq (gethash id streams) (terminal-channel-records-preview renderer)))
        (setf (terminal-channel-records-preview renderer) nil
              (terminal-ui-preview-rows ui) nil))
      (remhash id streams))
    (terminal-channel-records--settle renderer records removed :candidate candidate))
  nil)

(-> terminal-channel-records--preview-rows (terminal-channel-records terminal-channel-block) list)
(defun terminal-channel-records--preview-rows (renderer block)
  "Return the preview of BLOCK at the current source offsets and width."
  (let* ((presenter (terminal-channel-records-presenter renderer))
         (record    (terminal-channel-block-record block))
         (data      (getf record :data))
         (key       (list (getf data :start) (getf data :end)
                          (application--transcript-columns presenter) *application-reasoning-preview-row-limit*))
         (cache     (terminal-channel-block-preview-layout block)))
    (if (equal key (getf cache :key))
        (getf cache :rows)
        (let ((rows (application--reasoning-preview-rows presenter (terminal-channel-records--text record))))
          (setf (terminal-channel-block-preview-layout block) (list :key key :rows rows))
          rows))))

(-> terminal-channel-records--publish (terminal-channel-records) null)
(defun terminal-channel-records--publish (renderer)
  "Paint the updated transcript of an active fullscreen view."
  (let ((ui (terminal-channel-records-ui renderer)))
    (if-let ((block (terminal-channel-records-preview renderer)))
      (setf (terminal-ui-preview-function ui)
            (lambda () (terminal-channel-records--preview-rows renderer block)))
      (setf (terminal-ui-preview-rows ui) nil))
    (when (terminal-ui-started-p ui)
      (terminal-ui--paint-live ui)))
  nil)

(-> terminal-channel-records-set-turn-timestamps (terminal-channel-records boolean &key (:refresh-p boolean)) boolean)
(defun terminal-channel-records-set-turn-timestamps (renderer enabled-p &key (refresh-p t))
  "Set the turn timestamp policy. Relayout resident headers if REFRESH-P and the policy changed."
  (let ((presenter (terminal-channel-records-presenter renderer)))
    (unless (eq enabled-p (transcript-presenter-turn-timestamps-p presenter))
      (setf (transcript-presenter-turn-timestamps-p presenter) enabled-p)
      (when refresh-p
        (terminal-channel-records--refresh-turn-headers renderer))
      t)))

(-> terminal-channel-records--refresh-turn-headers (terminal-channel-records) null)
(defun terminal-channel-records--refresh-turn-headers (renderer)
  "Relayout timestamped turn messages at the current width and repaint. Hold the UI lock."
  (let* ((ui       (terminal-channel-records-ui renderer))
         (viewport (terminal-ui-viewport ui))
         (index    (terminal-ui-presentation-records ui))
         (resident (terminal-channel-records-resident renderer))
         (width    (clinedi:transcript-viewport-width viewport)))
    ;; Replacement can evict older chunks and remove their entries from RESIDENT.
    (dolist (id (loop for id being the hash-keys of resident using (hash-value block)
                      for record = (terminal-channel-block-record block)
                      when (and (eq (getf record :kind) ':message) (getf record :time)
                                (not (getf (getf record :data) :delivery)))
                        collect id))
      (when-let ((entry (gethash id index))
                 (block (gethash id resident)))
        (if (getf (getf (terminal-channel-block-record block) :data) :active-p)
            (terminal-channel-records--stream-update renderer block entry)
            (multiple-value-bind (text display regions) (terminal-ui-fullscreen--record-content ui entry width)
              (clinedi:transcript-viewport-replace
               viewport (getf entry :tag) :text text :display display :regions regions
               :layout-function   (terminal-ui-fullscreen--record-layout-function ui entry)
               :source-characters (terminal-ui-fullscreen--record-source-characters entry))))))
    (terminal-channel-records--publish renderer))
  nil)

(-> terminal-channel-records-reset (terminal-channel-records list list &key (:width (option (integer 1)))) null)
(defun terminal-channel-records-reset (renderer records streams &key width)
  "Clear RENDERER and seed its fullscreen viewport with RECORDS and STREAMS at WIDTH, if supplied."
  (let ((ui (terminal-channel-records-ui renderer)))
    (clrhash (terminal-channel-records-resident renderer))
    (clrhash (terminal-channel-records-streams renderer))
    (setf (terminal-channel-records-older-evicted-p renderer) nil
          (terminal-channel-records-preview renderer) nil
          (terminal-channel-records-unmatched renderer) nil
          (terminal-ui-preview-rows ui) nil)
    (terminal-channel-records--reset-viewport renderer width)
    (terminal-channel-records--insert
     renderer (stable-sort (append streams records nil) #'terminal-channel-records--earlier-p))
    (terminal-channel-records--publish renderer))
  nil)

(-> terminal-channel-records-apply (terminal-channel-records list) (member :applied :resync))
(defun terminal-channel-records-apply (renderer data)
  "Apply the transcript event in DATA to RENDERER.

Return :APPLIED after applying the event. Return :RESYNC if the operation is
unknown or the event cannot continue a tracked stream."
  (let ((status (case (getf data :op)
                  (:insert
                   (terminal-channel-records--insert renderer (getf data :records))
                   ':applied)
                  (:replace
                   (terminal-channel-records--replace renderer data)
                   ':applied)
                  (:append
                   (terminal-channel-records--append renderer data))
                  (otherwise
                   ':resync))))
    (when (eq status ':applied)
      (terminal-channel-records--publish renderer))
    status))

(-> terminal-channel-records--earlier-jobs (terminal-channel-records terminal-channel-records) list)
(defun terminal-channel-records--earlier-jobs (renderer prefix)
  "Return the notices in RENDERER whose calls are on the earlier page PREFIX."
  (let ((index (terminal-ui-presentation-records (terminal-channel-records-ui prefix))))
    (loop for block being the hash-values of (terminal-channel-records-resident renderer)
          for record = (terminal-channel-block-record block)
          for data = (getf record :data)
          when (and (eq (getf record :kind) ':notice) (equal (getf data :name) "job-completion")
                    (gethash (application--tool-outcome-key ':job (getf data :job-id)) index))
            collect record into notices
          finally (return (sort notices #'terminal-channel-records--earlier-p)))))

(-> terminal-channel-records--page-source-exceeds-p (list integer) boolean)
(defun terminal-channel-records--page-source-exceeds-p (records budget)
  "Return true if sources of distinct settled messages and thoughts exceed BUDGET."
  (let ((seen       (make-hash-table :test #'equal))
        (characters 0))
    (dolist (record records nil)
      (let* ((id   (getf record :id))
             (data (getf record :data))
             (text (getf data :text)))
        ;; The full source is charged separately for independent entries.
        ;; Tool outcomes and notices can coalesce. Render them to measure their charge.
        (when (and (member (getf record :kind) '(:message :thought))
                   (not (getf data :active-p))
                   (stringp text) (not (gethash id seen)))
          (setf (gethash id seen) t)
          (incf characters (length text))
          (when (> characters budget)
            (return t)))))))

(-> terminal-channel-records-prepend (terminal-channel-records list &key (:initial-p boolean)) boolean)
(defun terminal-channel-records-prepend (renderer records &key initial-p)
  "Prepend an earlier page if it fits the soft budget. Accept one oversized record for explicit navigation.
With INITIAL-P, preserve follow mode and newer rows. Accept one oversized record if the viewport is empty."
  (block nil
    (let ((ui (terminal-channel-records-ui renderer)))
      (with-terminal-ui-locked (ui)
        (when (terminal-ui-live-output-suspended-p ui)
          (return nil))
        (let* ((viewport  (terminal-ui-viewport ui))
               (resident  (terminal-channel-records-resident renderer))
               (incoming  (remove-if (lambda (item) (gethash (getf item :id) resident)) records))
               (limit     (clinedi:transcript-viewport-character-limit viewport))
               (follow-p  (clinedi:transcript-viewport-following-p viewport))
               (bounded-p (or (rest incoming)
                              (and initial-p (plusp (clinedi:transcript-viewport-chunk-count viewport))))))
          (when (and limit bounded-p
                     (terminal-channel-records--page-source-exceeds-p incoming limit))
            (return nil))
          (let* ((page    (terminal-ui-create :terminal (terminal-ui-terminal ui)))
                 (prefix  (terminal-channel-records-create page :presenter (terminal-channel-records-presenter renderer)))
                 (notices nil))
            (let ((*fullscreen-transcript-character-limit* nil))
              (terminal-channel-records-reset
               prefix (append incoming (terminal-channel-records-unmatched renderer)) nil
               :width (clinedi:transcript-viewport-width viewport)))
            (setf notices (terminal-channel-records--earlier-jobs renderer prefix))
            (terminal-channel-records--insert prefix notices)
            (terminal-ui-fullscreen--separate-history
             ui page :removed-identifiers (loop for record in notices collect (getf record :id)))
            (let ((characters (clinedi:transcript-viewport-resident-characters (terminal-ui-viewport page))))
              (when (and limit bounded-p
                         (> (+ characters (if initial-p (clinedi:transcript-viewport-resident-characters viewport) 0)) limit))
                (return nil)))
            (when notices
              (terminal-channel-records--replace
               renderer (list :remove-ids (loop for record in notices collect (getf record :id)))))
            (terminal-ui-fullscreen-prepend-history ui page)
            (setf (terminal-channel-records-unmatched renderer) (terminal-channel-records-unmatched prefix))
            (maphash (lambda (id block) (setf (gethash id resident) block)) (terminal-channel-records-resident prefix))
            (maphash (lambda (id block)
                       (declare (ignore block))
                       (unless (terminal-ui--finalized-p ui id)
                         (remhash id resident))) resident)
            (setf (terminal-channel-records-older-evicted-p renderer) nil)
            (when (and initial-p follow-p)
              (clinedi:transcript-viewport-follow (terminal-ui-viewport ui)))
            (terminal-channel-records--publish renderer)
            t))))))

(-> terminal-channel-records-before (terminal-channel-records t) t)
(defun terminal-channel-records-before (renderer cursor)
  "Return CURSOR or the oldest resident cursor after eviction, for exclusive :BEFORE."
  (if (terminal-channel-records-older-evicted-p renderer)
      (let ((earliest nil))
        (maphash (lambda (id block)
                   (declare (ignore id))
                   (let ((record (terminal-channel-block-record block)))
                     (when (and (getf record :cursor)
                                (or (null earliest) (terminal-channel-records--earlier-p record earliest)))
                       (setf earliest record))))
                 (terminal-channel-records-resident renderer))
        (or (getf earliest :cursor) cursor))
      cursor))
