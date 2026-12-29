(in-package #:autolith)

;;;; -- Transcript Presenter --

(defclass transcript-presenter ()
  ()
  (:documentation "The context for the layout of transcript entries."))


;;;; -- Transcript Rendering State --

(defparameter *application-transcript-layout-columns* nil
  "Dynamic column count when replaying a resident transcript source.")

(defvar *application-tool-presentation-label* nil
  "The durable readable label bound only while rendering one conversation record.")

(defvar *application-tool-call-invocation* nil
  "The local Lisp call repeating the tool call being rendered, or NIL.

Clicking the rendered call's header inserts it into the composer.")

(defparameter *application-tool-entry-description* ':inactive
  "Bound to capture a bounded pre-clipping tool entry during one publication.")

(defparameter *application-transcript-source-cache* nil
  "Width-independent decoded sources and semantic previews for one publication.")

(defparameter *application-lisp-input-columns* 100
  "The widest line an expanded Lisp input is laid out to when the transcript is wider.")

(defparameter *application-tool-input-expanded-p* nil
  "Whether a resident tool input is being laid out in its expanded view.")

(defvar *terminal-resize-pending-p* nil
  "True after SIGWINCH until the active UI recomputes its dimensions.")


;;;; -- Transcript Projection --

(-> application--transcript-width (transcript-presenter) integer)
(defun application--transcript-width (application)
  "Return APPLICATION's terminal width available to wrapped transcript bodies."
  (max 1 (- (application--transcript-columns application) 3)))

(-> application--indented-body (transcript-presenter string) string)
(defun application--indented-body (application text)
  "Return sanitized TEXT wrapped and indented under its transcript header."
  (format nil "~{  ~A~^~%~}"
          (wrap-text (string-right-trim
                      '(#\Space #\Tab #\Newline #\Return)
                      (sanitize-text text))
                     (application--transcript-width application))))

(defgeneric transcript-presenter-directory (presenter)
  (:documentation "Return the base directory for relative links in the transcript."))

(-> application--markdown-body (transcript-presenter string) list)
(defun application--markdown-body (application text)
  "Return sanitized TEXT rendered as Markdown at the current effective pane width."
  (terminal-ui--markdown-render
   (list :source text :finished-p t)
   (application--transcript-columns application)
   :base-directory (transcript-presenter-directory application)))

(-> application--render-message (transcript-presenter string list &key (:footer list) (:mentions list)) list)
(defun application--render-message (application text header &key footer mentions)
  "Return the Markdown TEXT as a styled message between HEADER and FOOTER.

MENTIONS are the bindings of the mentions in TEXT."
  (terminal-ui--markdown-render
   (list :source text :header header :footer footer :mentions mentions :finished-p t)
   (application--transcript-columns application)
   :base-directory (transcript-presenter-directory application)))

(defgeneric transcript-presenter-turn-timestamps-p (presenter)
  (:documentation "Return true if turn headers include a timestamp."))

(-> application--turn-timestamp-text
    (transcript-presenter (option timestamp))
    (option string))
(defun application--turn-timestamp-text (application timestamp)
  "Return TIMESTAMP as a turn-header label when that display is enabled."
  (and timestamp
       (transcript-presenter-turn-timestamps-p application)
       (application--timestamp-text timestamp)))

(-> application--message-header
    (transcript-presenter &key (:role (member :user :assistant)) (:timestamp (option timestamp))
                             (:author (option string))) list)
(defun application--message-header (application &key role timestamp author)
  "Return the participant header for ROLE. Use AUTHOR if the channel supplied a name."
  (let ((name (or author (if (eq role ':user) "user" *world-agent-name*))))
    (append (application--transcript-entry
             application
             :style     (if (eq role ':user) ':user ':brand)
             :header    (format nil "● ~A" (sanitize-text name :single-line-p t))
             :timestamp timestamp)
            (list (terminal-span ':plain (string #\Newline))))))

(-> application--transcript-header
    (string (option string) (integer 1) &key (:style terminal-style)) list)
(defun application--transcript-header (header detail columns &key (style ':plain))
  "Return HEADER and optional DETAIL fitted to COLUMNS without application state."
  (let ((spans (list (terminal-span style header))))
    (when detail
      (let ((available   (- columns 3 (text-cell-width header)))
            (safe-detail (sanitize-text detail :single-line-p t)))
        (when (> available 1)
          (let ((visible (text-cell-prefix safe-detail (1- available))))
            (setf spans
                  (append spans
                          (list (terminal-span
                                 ':dim
                                 (format nil "  ~A~:[~;…~]"
                                         visible (< (length visible) (length safe-detail)))))))))))
    spans))

(-> application--transcript-entry
    (transcript-presenter &key (:style terminal-style) (:header string)
                 (:detail (option string)) (:body (option string))
                 (:body-style terminal-style) (:timestamp (option timestamp)))
    list)
(defun application--transcript-entry
    (application &key (style ':plain) (header "") detail body
                 (body-style ':dim) timestamp)
  "Return one styled transcript entry with HEADER, optional DETAIL, and BODY rows."
  (append (application--transcript-header
           header (or detail (application--turn-timestamp-text application timestamp))
           (application--transcript-columns application) :style style)
          (when body
            (list (terminal-span ':plain (string #\Newline))
                  (terminal-span body-style (application--indented-body application body))))))


;;;; -- Tool Transcript Protocol --

(defgeneric application-tool-call-entry (layout application call)
  (:documentation "Return the styled transcript entry for the tool CALL in LAYOUT."))

(defgeneric application-tool-result-entry (layout application record)
  (:documentation "Return the styled transcript entry for the tool result RECORD in LAYOUT."))

(defparameter *tool-layouts*
  '(("shell.run"           :layout :shell-run :compact-visible-p t)
    ("papercut.report"     :layout :papercut-report :compact-visible-p t)
    ("procedure.run"       :layout :procedure-run)
    ("procedure.define"    :layout :lisp-input :source-argument "source")
    ("plan.update"         :layout :plan-update)
    ("child.spawn"         :layout :child-spawn)
    ("resource.read"       :layout :resource-read)
    ("resource.edit"       :layout :resource-edit :compact-visible-p t)
    ("search.content"      :layout :search-content)
    ("lisp.paren-check"    :layout :lisp-paren-check :compact-visible-p t)
    ("lisp.source"         :layout :lisp-source)
    ("lisp.scratchpad-run" :compact-visible-p t)
    ("lisp.eval"           :layout :lisp-input :source-argument "forms" :compact-visible-p t)
    ("self.eval"           :layout :lisp-input :source-argument "forms" :compact-visible-p t)
    ("self.define"         :layout :lisp-input :source-argument "definition")
    ("self.exercise"       :layout :lisp-input :source-argument "form")
    ("self.diff"           :layout :self-diff))
  "The transcript layouts of tools by canonical name.

:LAYOUT selects the methods for calls and results. :SOURCE-ARGUMENT is the name
of the argument that contains Lisp source. If :COMPACT-VISIBLE-P is true,
successful results are visible. Other tools have the generic layout.")

(-> tool-layout ((option string) keyword) t)
(defun tool-layout (canonical-name property)
  "Return PROPERTY of the layout for the tool CANONICAL-NAME, or NIL."
  (getf (rest (assoc canonical-name *tool-layouts* :test #'equal)) property))

(-> application--tool-display-name (string) string)
(defun application--tool-display-name (canonical-name)
  "Return the recorded tool label, or CANONICAL-NAME if there is no label."
  (or *application-tool-presentation-label* canonical-name))

(defparameter *application-reasoning-preview-row-limit* 5
  "The maximum rows shown for one unfinished reasoning summary.")

(defparameter *application-reasoning-summary-paragraph-limit* 5
  "The maximum number of paragraphs shown in a collapsed reasoning summary.")

(defparameter *application-reasoning-summary-paragraph-word-limit* 20
  "The maximum number of words shown in each paragraph of a collapsed reasoning summary.")

(-> application--reasoning-preview-tail (list (integer 1)) (values list boolean))
(defun application--reasoning-preview-tail (spans lines)
  "Return the last LINES logical lines in SPANS and whether earlier lines exist."
  (let ((tail nil))
    (dolist (item (reverse spans) (values tail nil))
      (let* ((text (termdown:item-text item))
             (end  (length text)))
        (loop for newline = (position #\Newline text :end end :from-end t)
              while newline
              do (decf lines)
                 (when (zerop lines)
                   (when (< (1+ newline) (length text))
                     (push (termdown:item-with-text item (subseq text (1+ newline))) tail))
                   (return-from application--reasoning-preview-tail (values tail t)))
                 (setf end newline))
        (push item tail)))))

(-> application--reasoning-preview-slice (list integer integer) list)
(defun application--reasoning-preview-slice (spans start end)
  "Return the styled character range from START to END within parsed SPANS."
  (loop for item in spans
        for text = (termdown:item-text item)
        for offset = 0 then next
        for next = (+ offset (length text))
        for left = (max start offset)
        for right = (min end next)
        while (< offset end)
        when (< left right)
          collect (termdown:item-with-text item (subseq text (- left offset) (- right offset)))))

(-> application--reasoning-preview-rows (transcript-presenter string) list)
(defun application--reasoning-preview-rows (application summary)
  "Return a tail-biased bounded live preview of reasoning SUMMARY."
  (let* ((end        (loop for end from (length summary) downto 0
                           while (and (plusp end) (find (char summary (1- end)) '(#\Space #\Tab #\Newline #\Return)))
                           finally (return end)))
         (source     (make-array end :element-type (array-element-type summary) :displaced-to summary))
         (spans      (termdown:markdown-inline-spans source))
         (body-limit (1- *application-reasoning-preview-row-limit*))
         (width      (max 1 (- (application--transcript-columns application) 5))))
    ;; Parse the complete source before selecting logical lines. Inline markers
    ;; can span newlines, so raw source suffixes are not independent fragments.
    (multiple-value-bind (tail omitted-p) (application--reasoning-preview-tail spans body-limit)
      (let* ((text    (with-output-to-string (output)
                        (dolist (item tail) (write-string (termdown:item-text item) output))))
             (wrapped (wrap-text text width))
             (count   (length wrapped))
             (clipped (or omitted-p (> count body-limit)))
             (skip    (if clipped (max 0 (- count (1- body-limit))) 0))
             (cursor  0)
             (rows    nil))
        (loop for row in wrapped
              for index from 0
              for start = (if (zerop (length row)) cursor (search row text :start2 cursor))
              for end = (+ start (length row))
              do (when (>= index skip)
                   (push (cons (terminal-span ':dim "  │ ")
                               (application--reasoning-preview-slice tail start end)) rows))
                 (setf cursor end))
        (append (list (list (terminal-span ':hint "◇ reasoning summary")))
                (when clipped (list (list (terminal-span ':dim "  │ …"))))
                (nreverse rows))))))

(-> application--reasoning-summary-paragraphs (string) list)
(defun application--reasoning-summary-paragraphs (text)
  "Return character ranges for non-blank paragraphs in TEXT."
  (let ((paragraphs      nil)
        (line-start      0)
        (paragraph-start nil)
        (paragraph-end   nil)
        (length          (length text)))
    (flet ((blank-line-p (start end)
             "Return true when the line from START to END contains only spaces or tabs."
             (loop for index from start below end
                   always (find (char text index) '(#\Space #\Tab)))))
      (loop for index from 0 to length
            for character = (and (< index length) (char text index))
            do (cond
                 ((or (null character)
                      (char= character #\Newline)
                      (char= character #\Return))
                  (if (blank-line-p line-start index)
                      (when paragraph-start
                        (push (cons paragraph-start paragraph-end) paragraphs)
                        (setf paragraph-start nil
                              paragraph-end nil))
                      (progn
                        (unless paragraph-start
                          (setf paragraph-start line-start))
                        (setf paragraph-end index)))
                  (setf line-start (1+ index)))
                 (t
                   nil))))
    (when paragraph-start
      (push (cons paragraph-start paragraph-end) paragraphs))
    (nreverse paragraphs)))

(-> application--reasoning-summary-word-cut (string integer integer) (values integer boolean))
(defun application--reasoning-summary-word-cut (text start end)
  "Return the word-capped end offset in TEXT and whether words were omitted."
  (let ((index start)
        (words 0)
        (cut   start))
    (loop while (< index end)
          do (progn
               (loop while (and (< index end)
                                (find (char text index) '(#\Space #\Tab #\Newline #\Return)))
                      do (incf index))
               (when (< index end)
                 (incf words)
                 (when (> words *application-reasoning-summary-paragraph-word-limit*)
                   (return-from application--reasoning-summary-word-cut
                     (values cut t)))
                 (loop while (and (< index end)
                                  (not (find (char text index) '(#\Space #\Tab #\Newline #\Return))))
                       do (incf index))
                 (when (= words *application-reasoning-summary-paragraph-word-limit*)
                   (setf cut index)))))
    (values end nil)))

(-> application--reasoning-summary-wrap-spans (list string integer) list)
(defun application--reasoning-summary-wrap-spans (spans text width)
  "Wrap styled SPANS for TEXT at WIDTH without reparsing Markdown."
  (let ((rows   nil)
        (cursor 0))
    (dolist (row-text (wrap-text text width) (nreverse rows))
      (let* ((start (if (zerop (length row-text))
                        cursor
                        (search row-text text :start2 cursor)))
             (end   (+ start (length row-text))))
        (push (application--reasoning-preview-slice spans start end) rows)
        (setf cursor end)))))

(-> application--reasoning-summary-rows
    (transcript-presenter string &key (:collapsed-p boolean))
    (values list boolean))
(defun application--reasoning-summary-rows (application summary &key collapsed-p)
  "Return styled rows for SUMMARY and whether a collapsed rendering was truncated."
  (let* ((safe-summary
           (string-right-trim '(#\Space #\Tab #\Newline #\Return)
                              (sanitize-text summary)))
         (body-width
           (max 1
                (- (application--transcript-columns application)
                   5))))
    (if (not collapsed-p)
        (values
         (cons
          (list (terminal-span ':hint "◇ reasoning summary"))
          (loop for row in (termdown:markdown-render-inline safe-summary body-width)
                collect (append (list (terminal-span ':dim "  │ ")) row)))
         nil)
        (let* ((spans              (termdown:markdown-inline-spans safe-summary))
               (text               (with-output-to-string (output)
                                     (dolist (span spans)
                                       (write-string (termdown:item-text span) output))))
               (paragraphs         (application--reasoning-summary-paragraphs text))
               (paragraph-limit    (max 0 *application-reasoning-summary-paragraph-limit*))
               (kept-count         (min (length paragraphs) paragraph-limit))
               (omitted-paragraphs (max 0 (- (length paragraphs) paragraph-limit)))
               (truncated-p        (> omitted-paragraphs 0))
               (paragraph-data
                 (loop for paragraph in (subseq paragraphs 0 kept-count)
                       for start = (first paragraph)
                       for end = (rest paragraph)
                       collect (multiple-value-bind (cut word-truncated-p)
                                   (application--reasoning-summary-word-cut text start end)
                                 (when word-truncated-p
                                   (setf truncated-p t))
                                 (list start end cut word-truncated-p))))
               (rows               nil))
          (unless truncated-p
            (return-from application--reasoning-summary-rows
              (values (application--reasoning-summary-rows application summary) nil)))
          (loop for (start end cut word-truncated-p) in paragraph-data
                for first-paragraph-p = t then nil
                do (let* ((paragraph-end (if word-truncated-p cut end))
                          (sliced-spans
                            (application--reasoning-preview-slice spans start paragraph-end))
                          (sliced-text   (subseq text start paragraph-end))
                          (paragraph-spans
                            (if word-truncated-p
                                (append sliced-spans (list (terminal-span ':dim "...")))
                                sliced-spans))
                          (paragraph-text
                            (if word-truncated-p
                                (concatenate 'string sliced-text "...")
                                sliced-text))
                          (wrapped
                            (application--reasoning-summary-wrap-spans
                             paragraph-spans paragraph-text body-width)))
                     (unless first-paragraph-p
                       (push (list (terminal-span ':dim "  │ ")) rows))
                     (dolist (row wrapped)
                       (push (cons (terminal-span ':dim "  │ ") row) rows))))
          (when (plusp omitted-paragraphs)
            (let* ((note       (format nil "... (+~D more paragraph~:P)" omitted-paragraphs))
                   (note-spans (list (terminal-span ':dim note)))
                   (wrapped    (application--reasoning-summary-wrap-spans
                                note-spans note body-width)))
              (dolist (row wrapped)
                (push (cons (terminal-span ':dim "  │ ") row) rows))))
          (values
           (cons (list (terminal-span ':hint "◇ reasoning summary"))
                 (nreverse rows))
           t)))))

(-> application--reasoning-summary-entry
    (transcript-presenter string &key (:collapsed-p boolean) (:toggle-action (option list)))
    list)
(defun application--reasoning-summary-entry (application summary &key collapsed-p toggle-action)
  "Return one railed transcript entry for provider-visible reasoning SUMMARY."
  (multiple-value-bind (rows truncated-p)
      (application--reasoning-summary-rows application summary :collapsed-p collapsed-p)
    (let ((toggle-p (and toggle-action (or (not collapsed-p) truncated-p))))
      (loop for row in rows
            for first-row-p = t then nil
            for styled-row = (if toggle-p
                                 (mapcar (lambda (span)
                                           (if (termdown:widget-p span)
                                               span
                                               (termdown:make-widget
                                                (terminal-span-style span)
                                                (terminal-span-text span)
                                                toggle-action)))
                                         row)
                                 row)
            append (if first-row-p
                       styled-row
                       (cons (terminal-span ':plain (string #\Newline)) styled-row))))))

(-> application--tool-schema-entry (transcript-presenter list) (option list))
(defun application--tool-schema-entry (application names)
  "Return one width-bounded schema row for ordered namespace NAMES."
  (when names
    (let ((maximum-width (max 1 (1- (application--transcript-columns application))))
          (row           (cons (terminal-span ':tool "▸ tool schemas: ")
                               (loop for name in names
                                     for first-p = t then nil
                                     unless first-p collect (terminal-span ':dim ", ")
                                     collect (terminal-span ':syntax-function name)))))
      (if (<= (termdown:spans-width row) maximum-width)
          row
          (append (termdown:fit-spans row (max 0 (1- maximum-width)))
                  (list (terminal-span ':dim "…")))))))

(-> application--tool-call-invocation (list) (option string))
(defun application--tool-call-invocation (call)
  "Return a Lisp invocation if CALL has a name and a complete argument object."
  (when (and (non-empty-string-p (getf call :name)) (getf call :arguments))
    (application-operation-tool-call-form (getf call :name) (getf call :arguments))))

(-> application--call-entry (transcript-presenter list (option string)) list)
(defun application--call-entry (application call label)
  "Present CALL under LABEL and retain its canonical name for clicks."
  (let ((name (getf call :name)))
    (if (equal name "web_search")
        (application--transcript-entry application :style ':tool
                                                  :header "▸ (web search)"
                                                  :detail (getf call :text))
        (let ((*application-tool-presentation-label* label)
              (*application-tool-call-invocation*    (application--tool-call-invocation call)))
          (application-tool-call-entry (tool-layout name ':layout) application call)))))

(-> application--operation-request-entry (transcript-presenter list t) list)
(defun application--operation-request-entry (application request timestamp)
  "Show the operation that generated a model request instead of its text.

A channel message shows its sender and channel instead of an operation."
  (if (getf request :message)
      (application--channel-message-entry application request timestamp)
      (application--transcript-entry
       application
       :style     ':notice
       :header    (format nil "▸ ~A" (getf request :operation))
       :timestamp timestamp
       :body      (getf request :summary))))

(-> application--job-completion-entry (transcript-presenter list (option timestamp)) list)
(defun application--job-completion-entry (application completion timestamp)
  "Show a bounded job notice without the model-facing completion envelope.

The optional :REASON string of COMPLETION is shown below the notice."
  (let* ((outcome    (getf completion :outcome))
         (identifier (getf completion :job-id))
         (summary    (getf completion :summary))
         (shell      (getf completion :transcript-shell))
         (status     (case outcome
                        (:cancellation-pending
                         "cancellation pending")
                       (:success
                        "completed")
                       (:failure
                        "failed")
                       (:cancelled
                        "cancelled")
                       (otherwise
                        "result received"))))
    (append
     (application--transcript-entry
      application
      :style     (if (eq outcome ':failure) ':failure ':notice)
      :header    (format nil "▸ job ~A" status)
      :detail    (when (stringp identifier) identifier)
      :timestamp timestamp
      :body      (when (and (not shell) (eq outcome ':cancellation-pending)
                            (non-empty-string-p summary))
                   (text--bounded-ellipsis summary 500 :ellipsis "…" :prefix-limit 500)))
     (when (shell-output-captured-p (getf shell :details))
       (application--tool-outcome-body application
                                      (application--shell-result-rows (getf shell :details))))
     (when-let ((reason (getf completion :reason)))
       (list (terminal-span ':plain (string #\Newline))
             (terminal-span ':notice (format nil "  ~A" reason)))))))

(-> application--transcript-source-value (list function) t)
(defun application--transcript-source-value (key build)
  "Reuse one immutable transform at KEY within the current publication only."
  (if *application-transcript-source-cache*
      (multiple-value-bind (value present-p)
          (gethash key *application-transcript-source-cache*)
        (if present-p
            value
            (setf (gethash key *application-transcript-source-cache*) (funcall build))))
      (funcall build)))

(-> conversation-record-entry (transcript-presenter list) (option list))
(defun conversation-record-entry (application record)
  "Return the styled transcript entry of RECORD."
  (case (first record)
    (:side-status
     (copy-tree (getf (rest record) :spans)))
    (:operation-request
     (application--operation-request-entry application (rest record) (getf (rest record) :time)))
    (:job-completion
     (application--job-completion-entry application (rest record) (getf (rest record) :time)))
    (:tool-schemas
     (application--tool-schema-entry application (getf (rest record) :names)))
    (:assistant-yield
     (let ((jobs   (getf (rest record) :job-count))
           (agents (getf (rest record) :agent-count)))
       (when (or (typep jobs '(integer 1)) (typep agents '(integer 1)))
         (application--transcript-entry
          application
          :style     ':brand
          :header    (format nil "● ~A" (or (getf (rest record) :author) *world-agent-name*))
          :detail    (cond
                       ((and (typep jobs '(integer 1)) (typep agents '(integer 1)))
                        (format nil "yielded (waiting for ~D agent~:P and ~D job~:P)" agents jobs))
                       ((typep agents '(integer 1))
                        (format nil "yielded (waiting for ~D agent~:P)" agents))
                       (t
                        (format nil "yielded (~D jobs will wake AL soon)" jobs)))
          :timestamp (getf (rest record) :time)))))
    (:tool-call
     (application--call-entry application (rest record) (getf (rest record) :label)))
    (:tool-result
     (let ((*application-tool-presentation-label* (getf (rest record) :tool-label)))
       (when (application--tool-result-visible-p record)
         (application-tool-result-entry (tool-layout (getf (rest record) :tool) ':layout) application record))))
    (otherwise
     nil)))

(-> application--tool-result-visible-p (list) boolean)
(defun application--tool-result-visible-p (record)
  "Return true when tool RECORD has a visible standalone result."
  (or (not (eq (getf (rest record) :status) ':ok))
      (not (null (application--tool-execution-handoff record)))
      (tool-layout (getf (rest record) :tool) ':compact-visible-p)))

(-> application--record-entry-semantics (list list) list)
(defun application--record-entry-semantics (record entry)
  "Describe RECORD's entry kind and spacing independently of its rendered style."
  (let* ((properties   (rest record))
         (single-row-p (notany (lambda (span)
                                (find-if (lambda (character)
                                           (find character '(#\Newline #\Return)))
                                         (terminal-span-text span)))
                              entry))
         (kind         (first record))
         (group        nil))
    (case kind
      (:tool-call
       (setf group (if single-row-p (getf properties :name) ':call)))
      (:tool-result
       (cond
         ((application--tool-execution-handoff record)
          (setf kind ':handoff
                group (when single-row-p
                        (format nil "handoff ~A" (getf properties :tool)))))
         ((and single-row-p (eq (getf properties :status) ':ok))
          (setf group ':success)))))
    (list :entry-kind kind :group group)))

(-> application--record-layout (transcript-presenter list &key (:expanded-input-p boolean)) function)
(defun application--record-layout (application record &key expanded-input-p)
  "Retain RECORD's decoded sources and semantic previews across width changes."
  (let ((cache (or *application-transcript-source-cache* (make-hash-table :test #'equal))))
    (lambda (columns)
      (let ((*application-transcript-layout-columns* columns)
            (*application-tool-input-expanded-p*     expanded-input-p)
            (*application-transcript-source-cache*   cache))
        (conversation-record-entry application record)))))

(-> application--record-source-characters (list) (integer 0))
(defun application--record-source-characters (record)
  "Charge retained RECORD and cached sources, including all preview variants."
  (labels ((weight (value)
             (typecase value
               (string
                (length value))
               (cons
                (+ 8 (weight (first value)) (weight (rest value))))
               (hash-table
                (loop for key being the hash-keys of value using (hash-value entry)
                      sum (+ (weight key) (weight entry))))
               (vector
                (loop for entry across value sum (weight entry)))
               (t
                0))))
    (+ (weight record) (weight *application-transcript-source-cache*))))

(-> application--record-source-weight (list) function)
(defun application--record-source-weight (record)
  "Return RECORD's live retained weight as its publication gains preview variants."
  (let ((cache *application-transcript-source-cache*))
    (lambda ()
      (let ((*application-transcript-source-cache* cache))
        (application--record-source-characters record)))))

(-> application--record-presentation (transcript-presenter list t) (option list))
(defun application--record-presentation (application record identifier)
  "Return IDENTIFIER, the styled entry of RECORD and the presentation semantics of the entry."
  (let ((*application-transcript-source-cache* (make-hash-table :test #'equal))
        (*application-tool-entry-description*  nil))
    (let* ((entry                  (conversation-record-entry application record))
           (tool-entry-description *application-tool-entry-description*)
           (metadata               (append (application--record-entry-semantics record entry)
                                           (application--record-tool-outcome application record entry))))
      (when (and entry (eq (getf metadata :kind) ':call)
                 tool-entry-description (not (getf metadata :source-input)))
        (setf (getf metadata :tool-entry) tool-entry-description))
      (when entry
        (setf (getf metadata :entry-layout) (application--record-layout application record)
              (getf metadata :source-characters) (application--record-source-weight record))
        (when (getf metadata :expandable-input-p)
          (setf (getf metadata :expanded-entry-layout)
                (application--record-layout application record :expanded-input-p t))))
      (when (and entry (eq (getf metadata :entry-kind) ':tool-schemas))
        (let* ((names  (getf (rest record) :names))
               (layout (lambda (names columns)
                         (let ((*application-transcript-layout-columns* columns))
                           (application--tool-schema-entry application names)))))
          (setf (getf metadata :schema-names) names
                (getf metadata :schema-layout) layout
                (getf metadata :entry-layout) (lambda (columns) (funcall layout names columns))
                (getf metadata :source-characters)
                (loop for name in names sum (length name)))))
      (when (and (null entry) (member (getf metadata :kind) '(:result :completion)))
        (setf entry
              (list (terminal-span
                     ':tool
                     (format nil "· ~A: ~A"
                             (or (third (getf metadata :call-key))
                                 (third (getf metadata :job-key)))
                             (getf metadata :state))))))
      (when (or entry (getf metadata :kind))
        (list identifier entry metadata)))))


;;;; -- Session Goal --

(-> application--continuation-entry (string) list)
(defun application--continuation-entry (label)
  "Return a hint with the public continuation LABEL."
  (list (terminal-span ':hint label)))


;;;; -- Agent Presentation --

(-> terminal-status-details (list) terminal-styled-text)
(defun terminal-status-details (state)
  "Return the modeline spans for STATE. Put unread messages first on narrow screens."
  (let* ((unread  (getf state :inbox-unread 0))
         (inbox-p (getf state :inbox-p))
         (model   (getf state :model))
         (branch  (getf state :git-branch))
         (title   (and (getf state :modeline-title-p) (getf state :title)))
         (session (or title
                      (when-let ((name (getf state :agent-name)))
                        (format nil "@~A" name))
                      (when-let ((id (getf state :session-id)))
                        (conversation-identifier-display id)))))
    (append
     (when (plusp unread)
       (list (terminal-span ':status-accent (format nil "~D unread" unread)) (terminal-span ':status-dim " · ")))
     (cond
       (inbox-p
        (list (terminal-span ':status-model "inbox")))
       ((not (non-empty-string-p model))
        (list (terminal-span ':status-model "no model")))
       (t
        (list (terminal-span ':status-model model) (terminal-span ':status-dim " · ")
              (terminal-span ':status-effort (or (getf state :effort) "")))))
     (when (getf state :fast-mode-p)
       (list (terminal-span ':status-dim " · ") (terminal-span ':status-accent "FAST")))
     (when (and branch (or inbox-p (non-empty-string-p model)))
       (list (terminal-span ':status-dim " · git ") (terminal-span ':status-branch branch)))
     (when session
       (list (terminal-span ':status-dim " · ") (terminal-span (if title ':status-accent ':status-dim) session))))))

(-> configuration-status-details (configuration &key (:inbox-p boolean)) terminal-styled-text)
(defun configuration-status-details (configuration &key inbox-p)
  "Return the model, effort, Fast mode and repository spans for CONFIGURATION."
  (terminal-status-details (configuration-status-state configuration inbox-p)))


;;;; -- Channel Messages --

(-> application--channel-message-entry (transcript-presenter list (option timestamp) &key (:mentions list)) list)
(defun application--channel-message-entry (application request timestamp &key mentions)
  "Return the transcript entry for a message or runtime lifecycle notice.

MENTIONS are the Markdown bindings of the mentions in the text."
  (let* ((message        (getf request :message))
         (name           (sanitize-text (or (getf message :sender-name) "participant")
                                        :single-line-p t))
         (channel        (conversation-identifier-display (or (getf message :target) "?")))
         (kind           (getf message :kind))
         (timestamp-text (application--timestamp-text timestamp)))
    (cond
      ((eq (getf message :event) ':idle-subscription)
       (list (terminal-span ':dim "◇ ")
             (termdown:make-widget ':legend-accent (format nil "@~A" name)
                                   (list ':open-mention (getf message :sender)))
             (terminal-span ':dim (format nil " finished working~%"))))
      ((member kind '(:mention :subscription))
       (append
        (list (terminal-span ':brand "● "))
        (when (eq kind ':mention)
          (loop for mentioned in (getf message :mentioned)
                for first-p = t then nil
                for identifier = (getf mentioned :participant-id)
                unless first-p collect (terminal-span ':dim ", ")
                collect (termdown:make-widget
                         (if (eq (getf mentioned :kind) ':human) ':user ':legend-accent)
                         (sanitize-text (or (getf mentioned :label)
                                            (format nil "@~A" (conversation-identifier-display identifier)))
                                        :single-line-p t)
                         (list ':open-mention identifier))))
        (list (terminal-span ':dim
                             (format nil "~A from #~A by ~A~@[ ~A~]~%"
                                     (if (eq kind ':mention) " mentioned" "subscribed message")
                                     channel name timestamp-text)))))
      (t
       (application--render-message
        application (or (getf request :summary) "")
        (list (terminal-span ':brand "● ")
              (terminal-span ':agent-name name)
              (terminal-span ':dim (if (eq kind ':notice)
                                       (format nil " to you, from #~A~@[ ~A~]"
                                               (conversation-identifier-display
                                                (or (getf message :source) (getf message :target) "?"))
                                               timestamp-text)
                                       (format nil " [to channel ~A]~@[ ~A~]" channel timestamp-text)))
              (terminal-span ':plain (string #\Newline)))
        :mentions mentions
        :footer   (when (eq kind ':notice)
                    (application--channel-link-spans
                     (or (getf message :source) (getf message :target)))))))))

(-> application--channel-link-spans ((option string)) list)
(defun application--channel-link-spans (channel)
  "Return a line holding the (open ...) form that goes to CHANNEL, or NIL without one.

The form is highlighted Lisp, so a plain terminal shows what to type; in
fullscreen each of its tokens is a widget that submits it when clicked."
  (when (non-empty-string-p channel)
    (let* ((form   (format nil "(open ~S)" (conversation-identifier-display channel)))
           (action (list ':submit form)))
      (append (list (terminal-span ':dim "  ↪ "))
              (mapcar (lambda (token)
                        (termdown:make-widget (terminal-span-style token)
                                              (terminal-span-text token)
                                              action))
                      (or (syntax--highlight-spans form :language *application-common-lisp-language*)
                          (list (terminal-span ':code form))))
              (list (terminal-span ':plain (format nil "~%")))))))
