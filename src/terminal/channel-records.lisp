(in-package #:autolith)

(define-condition terminal-channel-records-ui-required (autolith-error)
  ()
  (:default-initargs :message "A terminal UI is required to create transcript rendering state.")
  (:documentation "Construction of transcript rendering state requires a terminal UI."))

(defstruct terminal-channel-block
  "The viewport chunk and local rendering state for the semantic RECORD.

SCRIPT-START is the first source offset written to script output, or NIL if
no source has been written. The end of RECORD is the current end of output."
  (record nil :type list)
  (markdown nil :type list)
  (script-start nil :type (option (integer 0))))

(defstruct (terminal-channel-records (:constructor terminal-channel-records-create
                                         (ui &aux (application (make-instance
                                                                'application :ui ui
                                                                :tool-registry   (make-default-tool-registry)
                                                                :conversation    (make-instance 'conversation
                                                                                                :identifier  "transcript"
                                                                                                :persisted-p nil))))))
  "The transcript rendering state for one channel on UI.

Callers hold the lock of UI while they read or update this state."
  (ui (error 'terminal-channel-records-ui-required) :type terminal-ui :read-only t)
  (application nil :type application :read-only t)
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

(-> terminal-channel-records--blocks (terminal-channel-records) list)
(defun terminal-channel-records--blocks (renderer)
  "Return the resident blocks in transcript order."
  (sort (loop for block being the hash-values of (terminal-channel-records-resident renderer)
              collect block)
        #'terminal-channel-records--earlier-p :key #'terminal-channel-block-record))

(-> terminal-channel-records--text (list) string)
(defun terminal-channel-records--text (record)
  "Return the source text of RECORD."
  (getf (getf record :data) :text ""))

(-> terminal-channel-records--result-details (list) list)
(defun terminal-channel-records--result-details (data)
  "Decode the display fields allowed in a projected result."
  (flet ((field (key pairs)
           (second (assoc key pairs :test #'equal))))
    (let* ((details (getf data :details))
           (streams (field "output-streams" details))
           (edit    (field "resource-edit" details))
           (job     (and (getf data :call-id) (getf data :job-id))))
      (cond
        (job
         (list :tool-execution :handed-off-p t :job (list :id job :state ':running)))
        (streams
         (list :output-streams
               (loop for sample in streams
                     collect (list :stream        (cond
                                                    ((equal (field "stream" sample) "stderr")
                                                     ':stderr)
                                                    ((equal (field "stream" sample) "stdout")
                                                     ':stdout)
                                                    (t
                                                     ':combined))
                                   :head (field "head" sample) :tail (field "tail" sample)
                                   :omitted-bytes (field "omitted-bytes" sample)))))
        (edit
         (list :resource-edit (list :summary             (application--first-line-summary (getf data :text))
                                    :delimiter-warning-p (field "delimiter-warning-p" edit))))
        ((and (equal (getf data :name) "shell.run") (eq (getf data :status) ':error))
         (list :shell-invocation-diagnostic-p t))))))

(-> terminal-channel-records--tool (list) list)
(defun terminal-channel-records--tool (record)
  "Reconstruct the input of the original renderer from a semantic call or result."
  (let* ((data   (getf record :data))
         (name   (getf data :name))
         (id     (prin1-to-string (getf data :call-id)))
         (fields (list :seq (first (getf record :order)) :tool-label (getf data :label))))
    (if (eq (getf record :kind) ':tool-result)
        (list* :tool-result :tool name :call-id id :status (getf data :status)
               :output (getf data :text) :details (terminal-channel-records--result-details data) fields)
        (let* ((arguments (application-client--command-value (getf data :arguments)))
               (dot       (position #\. name))
               (item      (json-object "type" (if (equal name "web_search") "web_search_call" "function_call")
                                       "call_id" id "name" (if dot (subseq name (1+ dot)) name)
                                       "arguments" (json-encode arguments))))
          (when dot
            (setf (gethash "namespace" item) (subseq name 0 dot)))
          (list* :provider-item :wire-json (json-encode item) fields)))))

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

(-> terminal-channel-records-lisp-entry (list string) list)
(defun terminal-channel-records-lisp-entry (record text)
  "Return the local Lisp presentation of sanitized TEXT from one input or output RECORD."
  (let* ((data   (getf record :data))
         (name   (getf data :name))
         (lisp-p (eq (getf data :format) ':lisp)))
    (cond
      ((eq (getf record :kind) ':input)
       (when lisp-p (application-lisp--source-entry text)))
      ((equal name "stdout")
       (application-lisp--output-spans text))
      ((equal name "handoff")
       (terminal-channel-records--notice-spans (getf data :text) (getf data :details)))
      ((or (equal name "value") lisp-p)
       (application-lisp--result-entry
        (application-lisp-evaluation-create :status ':ok :output "" :values (list text)
                                            :value-kinds (list (if lisp-p ':lisp ':text)))))
      ((equal name "no-values")
       (application-lisp--result-entry (application-lisp-evaluation-create :status ':ok :output "")))
      ((member name '("aborted" "error") :test #'equal)
       (application-lisp--result-entry
        (application-lisp-evaluation-create :status (if (equal name "aborted") ':aborted ':error)
                                            :output "" :condition (when (plusp (length text)) text)))))))

(-> terminal-channel-records--entry (application terminal-channel-block integer) list)
(defun terminal-channel-records--entry (application block width)
  "Lay out a message, reasoning summary or notice at WIDTH."
  (let* ((*application-transcript-layout-columns* width)
         (record                                  (terminal-channel-block-record block))
         (data                                    (getf record :data))
         (source                                  (sanitize-text (terminal-channel-records--text record)))
         (active                                  (getf data :active-p)))
    (case (getf record :kind)
      ((:input :output)
       (or (terminal-channel-records-lisp-entry record source) (list (terminal-span ':plain source))))
      (:thought
       (application--reasoning-summary-entry application source))
      (:message
       (let* ((user-p (eq (getf data :role) ':user))
              (name   (or (getf data :author) (if user-p "user" *world-agent-name*)))
              (header (append (application--transcript-entry
                               application :style (if user-p ':user ':brand)
                               :header            (format nil "● ~A" (sanitize-text name :single-line-p t))
                               :timestamp         (getf record :time))
                              (list (terminal-span ':plain (string #\Newline))))))
         (multiple-value-bind (committed tail state)
             (terminal-ui--markdown-render
              (list :source source :header header :stream-p active :finished-p (not active)
                    :mentions (terminal-channel-records--mention-bindings (getf data :mentions)))
              width :state    (terminal-channel-block-markdown block)
              :base-directory (terminal-ui--completion-root (application-ui application)))
           (setf (terminal-channel-block-markdown block) state)
           (append committed (loop for row in tail
                                   append (append row (list (terminal-span ':plain (string #\Newline)))))))))
      (:compaction
       (terminal-notice-line source))
      (otherwise
       (or (when (typep (getf data :live-job-count) '(integer 1))
             (let ((*world-agent-name* (or (getf data :author) *world-agent-name*)))
               (conversation-record-entry
                application (list :assistant-yield :job-count (getf data :live-job-count) :time (getf record :time)))))
           (and (eq (getf data :format) ':lisp)
                (syntax--highlight-spans source :language *application-common-lisp-language*))
           (list (terminal-span (case (getf data :severity)
                                  (:error
                                   ':failure)
                                  (:warning
                                   ':notice)
                                  (otherwise
                                   ':plain)) source)))))))

(-> terminal-channel-records--notice-spans (string list) list)
(defun terminal-channel-records--notice-spans (text details)
  "Style TEXT by character offset and rebuild the visible fact lookups locally."
  (let ((ranges (second (assoc "styles" details :test #'equal)))
        (ids    (second (assoc "fact-ids" details :test #'equal)))
        (start  0)
        (spans  nil))
    (dolist (range ranges)
      (destructuring-bind (end name) range
        (let ((style (and (stringp name) (find name *terminal-style-names* :test #'string-equal))))
          (unless (and style (integerp end) (<= start end (length text)))
            (return-from terminal-channel-records--notice-spans nil))
          (push (terminal-span style (sanitize-text (subseq text start end))) spans)
          (setf start end))))
    (when spans
      (let ((links (when (and ids (proper-list-p ids)
                              (every (lambda (id)
                                       (and (stringp id) (string= id (sanitize-text id :single-line-p t))))
                                     ids))
                     (application--lookup-spans (terminal-span-style (first spans)) ids))))
        (nconc (nreverse spans)
               (cond
                 ((and links (string= (terminal--spans-text links) text :start2 start))
                  links)
                 ((< start (length text))
                  (list (terminal-span ':plain (sanitize-text (subseq text start)))))))))))

(-> terminal-channel-records--notice (list) (option list))
(defun terminal-channel-records--notice (record)
  "Return a conversation record for a notice with a native presentation."
  (let* ((data   (getf record :data))
         (name   (getf data :name))
         (text   (getf data :text))
         (fields (list :time (getf record :time) :seq (first (getf record :order)))))
    (cond
      ((equal name "operation")
       (list* :message :role ':user :operation-request
              (list :operation (sanitize-text (getf data :label) :single-line-p t)
                    :summary   (sanitize-text text))
              fields))
      ((equal name "idle-subscription")
       (list* :message :role ':user :operation-request
              (list :message (list :event       ':idle-subscription
                                   :sender      (getf data :participant-id)
                                   :sender-name (getf data :author)))
              fields))
      ((equal name "job-completion")
       (let* ((outcome (find (getf data :status) *application-transcript-job-outcomes*
                             :key #'string-downcase :test #'equal))
              (shell   (when (equal (getf data :label) "shell.run")
                         (list :details
                               (or (terminal-channel-records--result-details data)
                                   (list :output-streams (list (list :stream ':combined :head text))))))))
         (list* :message :role ':user :automatic-p t :job-completion
                (list :job-id (getf data :job-id) :outcome outcome :summary text :transcript-shell shell)
                fields)))
      ((equal name "continuation")
       (list* :side-status :spans (list (terminal-span ':hint text)) fields))
      ((and text (getf data :details))
       (when-let ((spans (terminal-channel-records--notice-spans text (getf data :details))))
         (list* :side-status :spans spans fields))))))

(-> terminal-channel-records--presentation (terminal-channel-records terminal-channel-block) list)
(defun terminal-channel-records--presentation (renderer block)
  "Translate one block for the shared transcript presenter."
  (let* ((application (terminal-channel-records-application renderer))
         (record      (terminal-channel-block-record block))
         (id          (getf record :id))
         (source      (case (getf record :kind)
                        ((:tool-call :tool-result)
                         (terminal-channel-records--tool record))
                        (:notice
                         (terminal-channel-records--notice record)))))
    (if source
        (let ((presentation (application--record-presentation application source)))
          (when presentation
            (setf (first presentation) id))
          presentation)
        (let ((layout (lambda (width) (terminal-channel-records--entry application block width))))
          (list id (funcall layout (max 1 (terminal-columns (terminal-ui-terminal (application-ui application)))))
                (list :entry-layout layout :source-characters (length (terminal-channel-records--text record))))))))

(-> terminal-channel-records--forget (terminal-channel-records list) null)
(defun terminal-channel-records--forget (renderer identifiers)
  "Release semantic records along with their resident presentation."
  (let* ((ui    (terminal-channel-records-ui renderer))
         (index (fullscreen-terminal-ui-presentation-records ui)))
    (dolist (id identifiers)
      (dolist (key (or (getf (gethash id index) :identifiers) (list id)))
        (remhash key (terminal-channel-records-resident renderer))))
    (setf (terminal-channel-records-older-evicted-p renderer) t)
    (terminal-ui-fullscreen--forget-evicted ui identifiers)))

(-> terminal-channel-records--script-write (terminal-ui string string &key (:regions list)) null)
(defun terminal-channel-records--script-write (ui text display &key regions)
  "Write newly visible script output through the terminal output path."
  (unless (zerop (length text))
    (terminal-ui--append-output ui text display :regions regions))
  nil)

(-> terminal-channel-records--script-record
    (terminal-channel-records terminal-channel-block &key (:printed (option cons))) null)
(defun terminal-channel-records--script-record (renderer block &key printed)
  "Print BLOCK. Omit the range of source characters in PRINTED, if supplied."
  (let* ((ui     (terminal-channel-records-ui renderer))
         (record (terminal-channel-block-record block))
         (data   (getf record :data))
         (source (terminal-channel-records--text record)))
    (cond
      ((getf data :active-p)
       (let ((text (sanitize-text source)))
         (terminal-channel-records--script-write ui text text)
         (when (plusp (length source))
           (setf (terminal-channel-block-script-start block) (getf data :start)))))
      (printed
       (let ((text (sanitize-text (concatenate 'string (subseq source 0 (first printed))
                                                       (subseq source (rest printed))))))
         (terminal-channel-records--script-write ui text text)))
      (t
       (when-let ((presentation (terminal-channel-records--presentation renderer block)))
         (multiple-value-bind (text display regions)
             (terminal-ui--finalized-content ui (second presentation))
           (terminal-channel-records--script-write ui text display :regions regions))))))
  nil)

(-> terminal-channel-records--track (terminal-channel-records list) terminal-channel-block)
(defun terminal-channel-records--track (renderer record)
  "Make a block for RECORD and retain the block while the stream is active."
  (let ((block (make-terminal-channel-block :record record)))
    (when (getf (getf record :data) :active-p)
      (setf (gethash (getf record :id) (terminal-channel-records-streams renderer)) block))
    block))

(-> terminal-channel-records--flush-preview (terminal-channel-records) null)
(defun terminal-channel-records--flush-preview (renderer)
  "Place the current reasoning summary in the transcript before the first reply."
  (when-let ((block (shiftf (terminal-channel-records-preview renderer) nil)))
    (let ((ui (terminal-channel-records-ui renderer))
          (id (getf (terminal-channel-block-record block) :id)))
      (setf (gethash id (terminal-channel-records-resident renderer)) block)
      (terminal-ui-fullscreen--apply-presentations ui (list (terminal-channel-records--presentation renderer block)))))
  nil)

(-> terminal-channel-records--insert (terminal-channel-records list &key (:quiet-p boolean)) null)
(defun terminal-channel-records--insert (renderer records &key quiet-p)
  "Insert ordered, previously unseen RECORDS and print script output unless QUIET-P."
  (let ((ui       (terminal-channel-records-ui renderer))
        (resident (terminal-channel-records-resident renderer)))
    (dolist (record records)
      (let ((id (getf record :id)))
        (unless (or (gethash id resident) (gethash id (terminal-channel-records-streams renderer)))
          (let ((block (terminal-channel-records--track renderer record)))
            (cond
              ((and (typep ui 'fullscreen-terminal-ui) (eq (getf record :kind) ':thought)
                    (getf (getf record :data) :active-p))
               (setf (terminal-channel-records-preview renderer) block))
              ((typep ui 'fullscreen-terminal-ui)
               (when (eq (application-transcript--stream-kind record) ':message)
                 (terminal-channel-records--flush-preview renderer))
               (when-let ((presentation (terminal-channel-records--presentation renderer block)))
                 (let ((key (getf (third presentation) :call-key)))
                   (if (and (eq (getf record :kind) ':tool-result)
                            (not (gethash key (fullscreen-terminal-ui-presentation-records ui))))
                       ;; Defer a result at a page boundary until its call arrives.
                       (when (< (length (terminal-channel-records-unmatched renderer)) 128)
                         (push record (terminal-channel-records-unmatched renderer)))
                       (progn
                         (setf (gethash id resident) block)
                         (terminal-ui-fullscreen--apply-presentations ui (list presentation)))))))
              ((not quiet-p)
               (terminal-channel-records--script-record renderer block))))))))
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
        (let* ((ui   (terminal-channel-records-ui renderer))
               (next (copy-list record))
               (body (copy-list data)))
          (setf (getf next :data) body
                (getf body :text) (concatenate 'string
                                               (subseq (getf data :text) (min (- retain start) (- offset start)))
                                               (subseq text (max 0 (- retain offset))))
                (getf body :start) retain
                (getf body :end) (+ offset (length text))
                (terminal-channel-block-record block) next)
          (when (/= start retain)
            (setf (terminal-channel-block-markdown block) nil))
          (cond
            ((not (typep ui 'fullscreen-terminal-ui))
             (let ((safe (sanitize-text text)))
               (terminal-channel-records--script-write ui safe safe)
               (when (and (plusp (length text)) (null (terminal-channel-block-script-start block)))
                 (setf (terminal-channel-block-script-start block) offset))))
            ((gethash id (terminal-channel-records-resident renderer))
             (let ((entry (gethash id (fullscreen-terminal-ui-presentation-records ui))))
               (when entry
                 (setf (getf entry :source-characters) (length (getf body :text)))
                 (terminal-ui-fullscreen--publish-replacement ui entry id)))))
          ':applied)
        ':resync)))

(-> terminal-channel-records--reset-viewport (terminal-channel-records) null)
(defun terminal-channel-records--reset-viewport (renderer)
  "Start an empty native transcript and release the previous page's identities."
  (let ((ui (terminal-channel-records-ui renderer)))
    (terminal-ui--clear-finalized ui)
    (clrhash (fullscreen-terminal-ui-presentation-records ui))
    (setf (fullscreen-terminal-ui-viewport ui)
          (clinedi:make-transcript-viewport
           :width           (max 1 (terminal-columns (terminal-ui-terminal ui)))
           :character-limit *fullscreen-transcript-character-limit*
           :evict-function  (lambda (ids) (terminal-channel-records--forget renderer ids)))
          (terminal-ui-compact-tail-group ui) nil
          (terminal-ui-stream-tail ui) nil
          (terminal-ui-fullscreen-welcome-p ui) nil))
  nil)

(-> terminal-channel-records--script-overlaps (hash-table list) hash-table)
(defun terminal-channel-records--script-overlaps (streams event)
  "Return the printed range within each replacement record that has an overlap."
  (let ((ranges  (make-hash-table :test #'equal))
        (records (getf event :records)))
    (dolist (link (getf event :streams))
      (let* ((block (gethash (getf link :id) streams))
             (start (and block (terminal-channel-block-script-start block))))
        (when start
          (loop with end = (getf (getf (terminal-channel-block-record block) :data) :end)
                with offset = 0
                for id in (getf link :records)
                for record = (find id records :test #'equal :key (lambda (item) (getf item :id)))
                for data = (getf record :data)
                for text = (getf data :text)
                when (stringp text)
                  ;; Compute the offset of each canonical record within the stream.
                  do (let* ((origin (+ offset (getf data :start 0)))
                            (from   (max 0 (- start origin)))
                            (to     (min (length text) (- end origin))))
                       (when (< from to)
                         (setf (gethash id ranges) (cons from to)))
                       (incf offset (getf data :end (length text))))))))
    ranges))

(-> terminal-channel-records--replace (terminal-channel-records list) null)
(defun terminal-channel-records--replace (renderer event)
  "Apply the removals and replacement records in EVENT.

For script output, omit characters that were already printed from a stream."
  (let* ((ui       (terminal-channel-records-ui renderer))
         (streams  (terminal-channel-records-streams renderer))
         (resident (terminal-channel-records-resident renderer))
         (records  (getf event :records))
         (removed  (remove-duplicates (append (getf event :remove-ids) (mapcar (lambda (record) (getf record :id)) records))
                                      :test #'equal))
         (printed  (unless (typep ui 'fullscreen-terminal-ui)
                     (terminal-channel-records--script-overlaps streams event)))
         (replaced (remove-if-not (lambda (id) (gethash id resident)) removed)))
    (dolist (id removed)
      (when (and (terminal-channel-records-preview renderer)
                 (eq (gethash id streams) (terminal-channel-records-preview renderer)))
        (setf (terminal-channel-records-preview renderer) nil)
        (push id replaced))
      (remhash id streams))
    (cond
      ((not (typep ui 'fullscreen-terminal-ui))
       (dolist (record records)
         (terminal-channel-records--script-record
           renderer (terminal-channel-records--track renderer record) :printed (gethash (getf record :id) printed))))
      ((null replaced)
       (terminal-channel-records--insert renderer records))
      (t
       (let* ((viewport (fullscreen-terminal-ui-viewport ui))
              (top      (clinedi:transcript-viewport-top viewport)))
         (dolist (id replaced)
           (remhash id resident))
         (let ((items (append records (mapcar #'terminal-channel-block-record (terminal-channel-records--blocks renderer)))))
           (when-let ((preview (shiftf (terminal-channel-records-preview renderer) nil)))
             (push (terminal-channel-block-record preview) items))
           (clrhash resident)
           (clrhash streams)
           (terminal-channel-records--reset-viewport renderer)
           (terminal-channel-records--insert renderer (sort items #'terminal-channel-records--earlier-p)))
         (when top
           (setf (clinedi:transcript-viewport-top (fullscreen-terminal-ui-viewport ui)) top))))))
  nil)

(-> terminal-channel-records--publish (terminal-channel-records) null)
(defun terminal-channel-records--publish (renderer)
  "Paint the updated transcript of an active fullscreen view."
  (let ((ui (terminal-channel-records-ui renderer)))
    (when (typep ui 'fullscreen-terminal-ui)
      (setf (terminal-ui-preview-rows ui)
            (when-let ((block (terminal-channel-records-preview renderer)))
              (application--reasoning-preview-rows
               (terminal-channel-records-application renderer)
               (terminal-channel-records--text (terminal-channel-block-record block)))))
      (when (terminal-ui-started-p ui)
        (terminal-ui--paint-live ui))))
  nil)

(-> terminal-channel-records-reset (terminal-channel-records list list) null)
(defun terminal-channel-records-reset (renderer records streams)
  "Clear the rendering state of RENDERER and track the active STREAMS.

Seed the fullscreen viewport with RECORDS and STREAMS. Write nothing to script
output."
  (let ((ui (terminal-channel-records-ui renderer)))
    (clrhash (terminal-channel-records-resident renderer))
    (clrhash (terminal-channel-records-streams renderer))
    (setf (terminal-channel-records-older-evicted-p renderer) nil
          (terminal-channel-records-preview renderer) nil
          (terminal-channel-records-unmatched renderer) nil)
    (when (typep ui 'fullscreen-terminal-ui)
      (terminal-channel-records--reset-viewport renderer))
    (terminal-channel-records--insert
     renderer (stable-sort (append streams records nil) #'terminal-channel-records--earlier-p) :quiet-p t)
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
  (let ((index       (fullscreen-terminal-ui-presentation-records (terminal-channel-records-ui prefix)))
        (application (terminal-channel-records-application prefix)))
    (loop for block being the hash-values of (terminal-channel-records-resident renderer)
          for record = (terminal-channel-block-record block)
          for data = (getf record :data)
          when (and (eq (getf record :kind) ':notice) (equal (getf data :name) "job-completion")
                    (gethash (application--tool-outcome-key application ':job (getf data :job-id)) index))
            collect record into notices
          finally (return (sort notices #'terminal-channel-records--earlier-p)))))

(-> terminal-channel-records-prepend (terminal-channel-records list &key (:initial-p boolean)) boolean)
(defun terminal-channel-records-prepend (renderer records &key initial-p)
  "Prepend an earlier page to RENDERER, keeping the visible row if retained.
With INITIAL-P, require the entire page to fit without eviction and preserve follow mode."
  (block nil
    (let ((ui (terminal-channel-records-ui renderer)))
      (unless (typep ui 'fullscreen-terminal-ui)
        (return nil))
      (let* ((viewport (fullscreen-terminal-ui-viewport ui))
             (page     (terminal-ui-create :terminal (terminal-ui-terminal ui) :fullscreen-p t))
             (prefix   (terminal-channel-records-create page))
             (resident (terminal-channel-records-resident renderer))
             (limit    (clinedi:transcript-viewport-character-limit viewport))
             (follow-p (clinedi:transcript-viewport-following-p viewport))
             (notices  nil))
        (terminal-channel-records-reset
         prefix (append (remove-if (lambda (item) (gethash (getf item :id) resident)) records)
                        (terminal-channel-records-unmatched renderer)) nil)
        (setf notices (terminal-channel-records--earlier-jobs renderer prefix))
        (terminal-channel-records--insert prefix notices)
        (when (and initial-p limit
                   (or (terminal-channel-records-older-evicted-p prefix)
                       (> (+ (clinedi:transcript-viewport-resident-characters (fullscreen-terminal-ui-viewport page))
                             (clinedi:transcript-viewport-resident-characters viewport)) limit)))
          (return nil))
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
        (setf (terminal-channel-records-older-evicted-p renderer) (terminal-channel-records-older-evicted-p prefix))
        (when (and initial-p follow-p)
          (clinedi:transcript-viewport-follow (fullscreen-terminal-ui-viewport ui)))
        (terminal-channel-records--publish renderer)
        t))))

(-> terminal-channel-records-before (terminal-channel-records t) t)
(defun terminal-channel-records-before (renderer cursor)
  "Return CURSOR or the oldest resident cursor after eviction, for exclusive :BEFORE."
  (if (terminal-channel-records-older-evicted-p renderer)
      (or (getf (terminal-channel-block-record (first (terminal-channel-records--blocks renderer))) :cursor)
          cursor)
      cursor))
