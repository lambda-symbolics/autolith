(in-package #:autolith)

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


;;;; -- Compact Results --

(defgeneric tool-compact-result-visible-p (tool)
  (:documentation
   "Return true when TOOL's successful result remains visible in compact mode."))

(defmethod tool-compact-result-visible-p ((tool tool-presentation))
  "Return the recorded compact-result visibility policy."
  (tool-presentation-compact-result-visible-p tool))

(defmethod tool-compact-result-visible-p ((tool resource-edit-presentation))
  "Keep successful resource mutations visible in compact presentation."
  (declare (ignore tool))
  t)

(defmethod tool-compact-result-visible-p ((tool lisp-paren-check-presentation))
  "Keep successful explicit source checks visible in compact presentation."
  (declare (ignore tool))
  t)

(defmethod tool-compact-result-visible-p ((tool papercut-report-presentation))
  "Keep every successful papercut report visible in compact presentation."
  t)

(defmethod tool-compact-result-visible-p ((tool lisp-scratchpad-run-tool))
  "Keep arbitrary scratchpad execution visible in compact presentation."
  t)

(defmethod tool-compact-result-visible-p ((tool mcp-provider-tool))
  "Collapse successful MCP answers independently of authorization annotations."
  nil)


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

(defmethod transcript-presenter-directory ((presenter application))
  "Resolve links relative to the working directory of the application."
  (config :working-directory (application-configuration presenter)))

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

(defmethod transcript-presenter-turn-timestamps-p ((presenter application))
  "Use the configured turn timestamp setting of the application."
  (application-turn-timestamps-p presenter))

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
  (let ((name (or author
                  (if (eq role ':user)
                      (or (when (and (typep application 'application) (slot-boundp application 'configuration))
                            (when-let ((person (world-human-participant
                                                (application--durable-presentation-world application))))
                              (participant-name person)))
                          "user")
                      (application-agent-name application)))))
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

(defgeneric application-tool-call-entry (tool application call)
  (:documentation "Return the styled transcript entry for one function CALL."))

(defgeneric application-tool-result-entry (tool application record)
  (:documentation "Return the styled transcript entry for one tool result RECORD."))

(defparameter *application-tool-presentations*
  '(("shell.run" shell-run-presentation)
    ("papercut.report" papercut-report-presentation)
    ("procedure.run" procedure-run-presentation)
    ("procedure.define" lisp-input-presentation :source-argument "source")
    ("plan.update" plan-update-presentation)
    ("child.spawn" child-spawn-presentation)
    ("resource.read" resource-read-presentation)
    ("resource.edit" resource-edit-presentation)
    ("search.content" search-content-presentation)
    ("lisp.paren-check" lisp-paren-check-presentation)
    ("lisp.source" lisp-source-presentation)
    ("lisp.scratchpad-run" tool-presentation :compact-result-visible-p t)
    ("self.diff" self-diff-presentation)
    ("self.set" self-set-presentation)
    ("lisp.eval" lisp-input-presentation :source-argument "forms" :compact-result-visible-p t)
    ("self.eval" lisp-input-presentation :source-argument "forms" :compact-result-visible-p t)
    ("self.define" lisp-input-presentation :source-argument "definition")
    ("self.exercise" lisp-input-presentation :source-argument "form"))
  "Presentation classes and source fields for tools with specialized transcript layouts.")

(-> application--find-tool (transcript-presenter string) (option tool-presentation))
(defun application--find-tool (application canonical-name)
  "Return a live registered tool or read-only presentation metadata for CANONICAL-NAME."
  (let ((separator (position #\. canonical-name))
        (registry  (and (slot-boundp application 'tool-registry)
                        (application-tool-registry application))))
    (when separator
      (if registry
          (tool-registry-find registry
                              (subseq canonical-name 0 separator)
                              (subseq canonical-name (1+ separator)))
          (when-let ((specification (assoc canonical-name *application-tool-presentations* :test #'string=)))
            (apply #'make-instance (second specification)
                   :namespace (subseq canonical-name 0 separator)
                   :name      (subseq canonical-name (1+ separator))
                   (rest (rest specification))))))))

(-> application--tool-display-name (transcript-presenter string) string)
(defun application--tool-display-name (application canonical-name)
  "Return a readable tool label, falling back to an unavailable dispatch identity."
  (let ((tool (application--find-tool application canonical-name)))
    (or *application-tool-presentation-label*
        (if tool
            (tool-display-name tool)
            canonical-name))))

(defmethod tool-compact-result-visible-p ((tool shell-run-presentation))
  "Keep successful external commands visible in compact presentation."
  t)

(defmethod tool-compact-result-visible-p ((tool lisp-eval-tool))
  "Keep successful Lisp evaluation visible in compact presentation."
  t)

(defmethod tool-compact-result-visible-p ((tool self-eval-tool))
  "Keep successful active-image evaluation visible in compact presentation."
  t)

(-> application--compact-tool-result-visible-p
    (transcript-presenter (option string))
    boolean)
(defun application--compact-tool-result-visible-p
    (application canonical-name)
  "Return true when CANONICAL-NAME remains visible in compact presentation."
  (let ((tool (and (stringp canonical-name)
                   (application--find-tool application canonical-name))))
    (and tool
         (tool-compact-result-visible-p tool))))

(defparameter *application-reasoning-preview-row-limit* 5
  "The maximum rows shown for one unfinished reasoning summary.")

(-> application--reasoning-summary-rows (transcript-presenter string) list)
(defun application--reasoning-summary-rows (application summary)
  "Return styled rows for one provider-visible reasoning SUMMARY."
  (let* ((safe-summary
           (string-right-trim '(#\Space #\Tab #\Newline #\Return)
                              (sanitize-text summary)))
         (body-width
           (max 1
                 (- (application--transcript-columns application)
                   5))))
    (cons
     (list (terminal-span ':hint "◇ reasoning summary"))
     (loop for row in (termdown:markdown-render-inline safe-summary body-width)
           collect (append (list (terminal-span ':dim "  │ ")) row)))))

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

(-> application--reasoning-summary-entry (transcript-presenter string) list)
(defun application--reasoning-summary-entry (application summary)
  "Return one railed transcript entry for provider-visible reasoning SUMMARY."
  (loop for row in (application--reasoning-summary-rows application summary)
        for first-row-p = t then nil
        append (if first-row-p
                   row
                   (cons (terminal-span ':plain (string #\Newline)) row))))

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
          (application-tool-call-entry (application--find-tool application name) application call)))))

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
          :header    (format nil "● ~A" (or (getf (rest record) :author) (application-agent-name application)))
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
     (let* ((*application-tool-presentation-label* (getf (rest record) :tool-label))
            (canonical-name                        (getf (rest record) :tool))
            (tool                                  (application--find-tool application canonical-name)))
       (when (application--tool-result-visible-p application record)
         (application-tool-result-entry tool application record))))
    (otherwise
     nil)))

(-> application--tool-result-visible-p (transcript-presenter list) boolean)
(defun application--tool-result-visible-p (application record)
  "Return true when tool RECORD has a visible standalone result."
  (or (not (eq (getf (rest record) :status) ':ok))
      (not (null (application--tool-execution-handoff record)))
      (application--compact-tool-result-visible-p
       application (getf (rest record) :tool))))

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
