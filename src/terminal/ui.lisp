(in-package #:autolith)

(defparameter *terminal-agent-activity-recent-tool-limit* 8
  "The maximum number of tool names in a child channel's activity row.")

;;;; -- UI Construction --

(-> terminal-ui--maximum-live-rows (terminal) (integer 1))
(defun terminal-ui--maximum-live-rows (terminal)
  "Return the viewport row budget reserved for TERMINAL's unfinished content."
  (max 1 (1- (terminal-rows terminal))))

(defparameter *terminal-ui-stale-status-seconds* 30
  "The idle duration after which live activity is labelled as stale.")

(defparameter *terminal-ui-status-spinner-frames-per-second* 4
  "The number of live status animation frames painted each second.")

(defparameter *terminal-ui-context-track-cells* 12
  "The preferred number of context-capacity cells.")

(defparameter *terminal-ui-compaction-label* "COMPACTING"
  "The text shown while conversation compaction runs.")

(defparameter *terminal-ui-compaction-flash-cycles-per-second* 3
  "The number of complete visible and hidden compaction cycles each second.")

(defparameter *terminal-ui-annealing-fade-cycles-per-second* 1/2
  "The number of complete annealing label fades each second.")

(defparameter *terminal-ui-annealing-fade-curve* 5/2
  "The exponent of the annealing fade curve.

Higher values keep the label bright longer. A value of one fades along a cosine.")

(defparameter *terminal-ui-minimum-activity-cells* (text-cell-width "REPL ∙ 00:00")
  "The modeline cells kept for the spinner and elapsed clock before activity gives way.")

(defparameter *terminal-ui-picker-search-character-limit* 256
  "The maximum number of characters retained in a modal picker search.")

(defparameter *terminal-ui-picker-poll-interval* 0.02
  "The default seconds between modal picker terminal-readiness checks.")

(defparameter *terminal-ui-pending-preview-limit* 3
  "The maximum pending inputs previewed for each delivery class.")

(defparameter *terminal-ui-agent-visible-limit* 8
  "The maximum queued and running child agents shown above the modeline.")

(defparameter *terminal-ui-command-visible-limit* 8
  "The maximum queued and running primary commands shown above the modeline.")

(defparameter *terminal-ui-command-pending-completion-limit* 64
  "The maximum completed primary commands retained until their first paint.")

(defparameter *terminal-ui-choice-column-gap* 4
  "The cells separating candidate row columns, measured from the widest visible label.")

(defparameter *terminal-ui-agent-compact-trace-limit* 3
  "The child tool milestones retained on one compact activity row.")

(defparameter *terminal-ui-agent-expanded-trace-limit* 6
  "The child tool milestones shown on one blocking activity trace row.")

(defparameter *terminal-ui-agent-spinner-frames*
  #("⣾" "⣽" "⣻" "⢿" "⡿" "⣟" "⣯" "⣷")
  "The shared running-child spinner cycle.")

(-> terminal-ui--raw-spans-text (list) string)
(defun terminal-ui--raw-spans-text (spans)
  "Return the unsanitized text represented by SPANS."
  (with-output-to-string (stream)
    (dolist (span spans)
      (write-string (terminal-span-text span) stream))))

(-> terminal-completion-p (t) boolean)
(defun terminal-completion-p (value)
  "Return true when VALUE describes one interactive completion entry.

An optional :PRIMARY names the entry that stands in for this one: the entry is
offered only while the typed prefix no longer matches its primary."
  (let ((description       (and (listp value) (getf value :description)))
        (description-spans (and (listp value)
                                (getf value :description-spans))))
    (and (listp value)
         (non-empty-string-p (getf value :name))
         (typep (getf value :argument) '(option string))
         (typep (getf value :value) '(or null string keyword))
         (typep (getf value :primary) '(option string))
         (stringp description)
         (or (null description-spans)
             (and (terminal-styled-text-p description-spans)
                  (string= description
                           (terminal-ui--raw-spans-text
                            description-spans)))))))

(-> terminal-agent-activity-p (t) boolean)
(defun terminal-agent-activity-p (value)
  "Return true when VALUE is one queued or running child presentation."
  (handler-case
      (let ((recent-tools (and (listp value)
                               (getf value :recent-tools))))
        (not
         (null
          (and (listp value)
               (evenp (length value))
               (non-empty-string-p (getf value :id))
               (typep (getf value :index) '(integer 1))
               (non-empty-string-p (getf value :agent))
               (member (getf value :state) '(:queued :running) :test #'eq)
               (typep (getf value :current-tool) '(option string))
               (typep (getf value :current-tool-duration-ms)
                      '(option (integer 0)))
               (listp recent-tools)
               (<= (length recent-tools)
                   *terminal-agent-activity-recent-tool-limit*)
               (every #'stringp recent-tools)
               (typep (getf value :request-count) '(integer 0))
               (typep (getf value :duration-ms) '(option (integer 0)))
               (stringp (getf value :assignment))
               (typep (getf value :detached) 'boolean)))))
    (error ()
      nil)))

(-> terminal-command-activity-p (t) boolean)
(defun terminal-command-activity-p (value)
  "Return true when VALUE is one queued or running primary command presentation."
  (handler-case
      (not
       (null
        (and (listp value)
             (evenp (length value))
             (eq (getf value :type) ':tool)
             (non-empty-string-p (getf value :id))
             (typep (getf value :index) '(integer 1))
             (non-empty-string-p (getf value :tool))
             (non-empty-string-p (getf value :description))
             (member (getf value :state) '(:queued :running) :test #'eq)
             (typep (getf value :duration-ms) '(option (integer 0)))
             (typep (getf value :detached) 'boolean))))
    (error ()
      nil)))

(-> terminal-ui-create
    (&key (:terminal terminal) (:editor (option line-editor)) (:prompt string)
     (:placeholder string) (:completions list) (:fullscreen-p boolean)
     (:completion-function (option function))
     (:completion-root (option pathname))
     (:path-search-function (option function))
     (:mention-function (option function))
     (:message-header-prefixes list)
     (:clock-function function))
    terminal-ui)
(defun terminal-ui-create
    (&key terminal editor (prompt "> ") (placeholder "") completions
       completion-function completion-root path-search-function mention-function
       fullscreen-p message-header-prefixes
       (clock-function #'internal-real-time-seconds))
  "Create a stream UI or a fullscreen viewport for TERMINAL.

MESSAGE-HEADER-PREFIXES name the transcript lines the fullscreen viewport
jumps between as messages. MENTION-FUNCTION completes @ participant names."
  (unless (typep terminal 'terminal)
    (error 'terminal-error
           :message   "TERMINAL-UI-CREATE requires a terminal instance."
           :operation ':create-ui
           :cause     nil))
  (unless (and (listp message-header-prefixes)
               (every #'non-empty-string-p message-header-prefixes))
    (error 'terminal-error
           :message   "Message header prefixes must be non-empty strings."
           :operation ':create-ui
           :cause     nil))
  (unless (every #'terminal-completion-p completions)
    (error 'terminal-error
           :message   "Every completion entry needs a name and a description."
           :operation ':create-ui
           :cause     nil))
  (unless (typep completion-function '(option function))
    (error 'terminal-error
           :message   "The completion provider must be a function or NIL."
           :operation ':create-ui
           :cause     nil))
  (unless (typep completion-root '(option pathname))
    (error 'terminal-error
           :message   "The completion root must be a pathname or NIL."
           :operation ':create-ui
           :cause     nil))
  (unless (typep path-search-function '(option function))
    (error 'terminal-error
           :message   "The path search provider must be a function or NIL."
           :operation ':create-ui
           :cause     nil))
  (unless (typep mention-function '(option function))
    (error 'terminal-error
           :message   "The mention provider must be a function or NIL."
           :operation ':create-ui
           :cause     nil))
  (let ((live-region
          (make-live-region
           :columns        (terminal-columns terminal)
           :maximum-rows   (terminal-ui--maximum-live-rows terminal)
           :write-function (lambda (text)
                             (terminal--write terminal text))
           :flush-function (lambda ()
                             (terminal-flush terminal)))))
    (make-instance (if fullscreen-p
                       'fullscreen-terminal-ui
                       'terminal-ui)
                   :terminal                terminal
                   :editor                  (or editor
                                                (line-editor-create
                                                 :history-limit           *terminal-history-limit*
                                                 :history-character-limit *terminal-history-character-limit*
                                                 :auto-pair-p             t))
                   :live-region             live-region
                   :clock-function          clock-function
                   :prompt                  prompt
                   :message-header-prefixes message-header-prefixes
                   :placeholder             placeholder
                   :completions             completions
                   :completion-function     completion-function
                   :completion-root
                   (and completion-root
                        (uiop:ensure-directory-pathname completion-root))
                   :path-search-function    path-search-function
                   :mention-function        mention-function
                   :completion-selector
                   (make-selector
                    :visible-count *terminal-ui-visible-completions*
                    :arrangement   ':vertical))))

(-> terminal-ui--call-with-lock (terminal-ui function) (values &rest t))
(defun terminal-ui--call-with-lock (ui function)
  "Call FUNCTION under the presentation lock with serialized nonrecursive admission."
  (let ((presentation (terminal-ui-lock ui))
        (admission    (terminal-ui-admission-lock ui)))
    (if (sb-thread:holding-mutex-p presentation)
        (funcall function)
        (sb-sys:without-interrupts
          (unwind-protect
               (progn
                 (sb-thread:with-mutex (admission)
                   (sb-sys:with-local-interrupts (sb-thread:grab-mutex presentation)))
                 (sb-sys:with-local-interrupts (funcall function)))
            (when (sb-thread:holding-mutex-p presentation)
              (sb-thread:release-mutex presentation)))))))

(defmacro with-terminal-ui-locked ((ui) &body body)
  "Run BODY under the recursive presentation lock with serialized admission."
  `(terminal-ui--call-with-lock ,ui (lambda () ,@body)))

(defgeneric terminal-ui-load-history (ui entries &key offset older-function newer-function)
  (:documentation
   "Replace UI's input history with ENTRIES beginning at absolute OFFSET.

OLDER-FUNCTION and NEWER-FUNCTION page in the adjacent entries."))

(defmethod terminal-ui-load-history ((ui terminal-ui) entries &key (offset 0) older-function newer-function)
  "Replace editor history with sanitized ENTRIES beginning at absolute OFFSET.

Paging functions receive absolute oldest-based resident boundaries and return
adjacent entries, oldest first. Both directions keep the complete history
recallable while the resident window obeys the editor's budgets."
  (with-terminal-ui-locked (ui)
    (let ((editor (terminal-ui-editor ui)))
      (clinedi:line-editor-replace-history editor (mapcar #'sanitize-text entries))
      ;; Replacement can trim the oldest entries to satisfy either budget.
      (reinitialize-instance editor :history-offset
                             (+ offset (- (length entries)
                                          (length (clinedi:line-editor-history editor)))))
      (setf (clinedi:line-editor-history-older-function editor)
            (and older-function
                 (lambda (start)
                   (mapcar #'sanitize-text (funcall older-function start))))
            (clinedi:line-editor-history-newer-function editor)
            (and newer-function
                 (lambda (end)
                   (mapcar #'sanitize-text (funcall newer-function end)))))))
  ui)

(-> terminal-ui--call-with-lock-if-available
    (terminal-ui function)
    (values t boolean))
(defun terminal-ui--call-with-lock-if-available (ui function)
  "Call FUNCTION under UI's lock when it is immediately available.

The second value reports whether FUNCTION ran. This nonblocking path keeps
emergency terminal input responsive while another thread owns presentation."
  (let ((lock (terminal-ui-lock ui)))
    (if (sb-thread:holding-mutex-p lock)
        (values (funcall function) t)
        (sb-sys:without-interrupts
          (if (sb-thread:grab-mutex lock :waitp nil)
              (unwind-protect
                   (sb-sys:with-interrupts
                     (values (funcall function) t))
                (sb-thread:release-mutex lock))
              (values nil nil))))))


;;;; -- Terminal Presentation --

(-> terminal-ui--image-label (integer) string)
(defun terminal-ui--image-label (number)
  "Return the visible composer label for image NUMBER."
  (format nil "[Image #~D]" number))

(-> terminal-ui--copy-image-attachments (list) list)
(defun terminal-ui--copy-image-attachments (attachments)
  "Return a detached copy of draft ATTACHMENTS."
  (loop for attachment in attachments
        collect (cons (copy-seq (first attachment))
                      (rest attachment))))

(-> terminal-ui--replace-image-labels (string list) string)
(defun terminal-ui--replace-image-labels (text mapping)
  "Replace image labels in TEXT according to simultaneous MAPPING."
  (with-output-to-string (stream)
    (loop with position = 0
          while (< position (length text))
          for replacement =
                (find-if
                 (lambda (entry)
                   (let ((label (first entry)))
                     (and (<= (+ position (length label)) (length text))
                          (string= label text
                                   :start2 position
                                   :end2   (+ position (length label))))))
                 mapping)
          do (if replacement
                 (progn
                   (write-string (rest replacement) stream)
                   (incf position (length (first replacement))))
                 (progn
                   (write-char (char text position) stream)
                   (incf position))))))

(-> terminal-ui--submission-input (terminal-ui string)
    (or string user-message-input))
(defun terminal-ui--submission-input (ui text)
  "Return TEXT with only its surviving, consecutively labelled attachments."
  (let* ((attachments
           (remove-if-not
            (lambda (attachment)
              (search (first attachment) text))
            (terminal-ui-image-attachments ui)))
         (mapping
           (loop for attachment in attachments
                 for number from 1
                 collect (cons (first attachment)
                               (terminal-ui--image-label number))))
         (normalized-text (terminal-ui--replace-image-labels text mapping)))
    (if attachments
        (user-message-input-create
         :text            normalized-text
         :image-pathnames (mapcar #'rest attachments))
        normalized-text)))

(-> terminal-ui--remember-image-submission (terminal-ui string list) null)
(defun terminal-ui--remember-image-submission (ui text attachments)
  "Remember submitted TEXT and ATTACHMENTS for Clinedi history recall."
  (when attachments
    (push (list :text (copy-seq text)
                :attachments
                (terminal-ui--copy-image-attachments attachments))
          (terminal-ui-image-history ui))
    (when (> (length (terminal-ui-image-history ui))
             *terminal-history-limit*)
      (setf (terminal-ui-image-history ui)
            (subseq (terminal-ui-image-history ui)
                    0 *terminal-history-limit*))))
  nil)

(-> terminal-ui--restore-history-images (terminal-ui) null)
(defun terminal-ui--restore-history-images (ui)
  "Restore or prune image attachments for UI's current editor text."
  (let ((text (line-editor-text (terminal-ui-editor ui))))
    (if (terminal-ui-image-attachments ui)
        (setf (terminal-ui-image-attachments ui)
              (remove-if-not
               (lambda (attachment)
                 (search (first attachment) text))
               (terminal-ui-image-attachments ui)))
        (let ((record
                (find text
                      (terminal-ui-image-history ui)
                      :key  (lambda (entry) (getf entry :text))
                      :test #'string=)))
          (when record
            (setf (terminal-ui-image-attachments ui)
                  (terminal-ui--copy-image-attachments
                   (getf record :attachments)))))))
  nil)

(-> terminal-ui--attach-pasted-image (terminal-ui string) boolean)
(defun terminal-ui--attach-pasted-image (ui pasted-text)
  "Attach PASTED-TEXT when it names a supported local image."
  (let ((pathname (image-input-recognize-pasted-path pasted-text)))
    (if pathname
        (let ((label
                (terminal-ui--image-label
                 (1+ (length (terminal-ui-image-attachments ui))))))
          (line-editor-handle-event
           (terminal-ui-editor ui)
           (list ':insert label))
          (setf (terminal-ui-image-attachments ui)
                (nconc (terminal-ui-image-attachments ui)
                       (list (cons label pathname))))
          t)
        nil)))

(-> terminal-ui--set-draft-input
    (terminal-ui (or string user-message-input))
    null)
(defun terminal-ui--set-draft-input (ui input)
  "Replace UI's editor and attachment state with INPUT."
  (setf (terminal-ui-image-attachments ui)
        (loop for pathname in (user-message-input-image-pathnames input)
              for number from 1
              collect (cons (terminal-ui--image-label number) pathname)))
  (line-editor-set-text
   (terminal-ui-editor ui)
   (sanitize-text (user-message-input-text input)))
  nil)

(-> terminal-ui-live-row-count (terminal-ui) (integer 0))
(defun terminal-ui-live-row-count (ui)
  "Return the number of live physical rows currently painted for UI."
  (live-region-row-count (terminal-ui-live-region ui)))

(-> terminal--spans-text (list) string)
(defun terminal--spans-text (spans)
  "Return sanitized visible text for semantic SPANS and widgets."
  (termdown:spans-text spans))

(-> terminal--render-spans
    (terminal list &key (:background (option terminal-style)))
    string)
(defun terminal--render-spans (terminal spans &key background)
  "Render semantic SPANS using the application's style table.

Styled terminals also receive OSC 8 hyperlinks around the web URLs in each
span, so native modifier-clicks open them wherever the terminal supports it.
BACKGROUND names a style whose background paints each span and returns after
its reset, preserving the span's foreground and emphasis. Pad SPANS first to
fill a row. A background-filled row ends with a reset."
  (let* ((styled-p (terminal-styled-p terminal))
         (fill     (and styled-p background (terminal-style-sequence background)))
         (rendered
           (termdown:render-spans
            spans
            :style-function
            (when styled-p
              (lambda (role text)
                (let ((sequence (terminal-style-sequence role))
                      (linked   (if (eq role ':link)
                                    text
                                    (ansi-link-urls text))))
                  (if (or sequence fill)
                      (concatenate 'string
                                   (or fill "")
                                   (or sequence "")
                                   linked
                                   *terminal-style-reset*
                                   (or fill ""))
                      linked)))))))
    (if fill
        (concatenate 'string rendered *terminal-style-reset*)
        rendered)))

(-> terminal-ui--prompt-spans (string boolean boolean) (values string list))
(defun terminal-ui--prompt-spans (prompt lisp-draft-p async-lisp-draft-p)
  "Return PROMPT's visible text and styled spans for the current input mode."
  (if (or lisp-draft-p async-lisp-draft-p)
      (let* ((glyph (if async-lisp-draft-p "?" "*"))
             (marker
               (position-if-not
                (lambda (character)
                  (find character '(#\Space #\Tab #\Newline #\Return #\Page)))
                prompt :from-end t)))
        (if marker
            (let ((text (copy-seq prompt)))
              (setf (char text marker) (char glyph 0))
              (values text
                      (append
                       (when (plusp marker)
                         (list (terminal-span ':brand (subseq text 0 marker))))
                       (list (terminal-span ':lisp-prompt glyph))
                       (when (< (1+ marker) (length text))
                         (list (terminal-span ':brand (subseq text (1+ marker))))))))
            (values (concatenate 'string glyph " ")
                    (list (terminal-span ':lisp-prompt glyph)
                          (terminal-span ':brand " ")))))
      (values prompt (list (terminal-span ':brand prompt)))))

(-> terminal-ui--prompt-content
    (terminal-ui &key (:columns (integer 1)))
    (values (or list terminal-rendered-row) integer (option (integer 0))))
(defun terminal-ui--prompt-content (ui &key (columns (max 1 (terminal-columns (terminal-ui-terminal ui)))))
  "Return the wrapped prompt, the cursor offset and the editable prompt width at COLUMNS.
The width is NIL if the editor text differs from the text used for layout."
  (let* ((editor (terminal-ui-editor ui))
         (key    (list (line-editor-text editor) (line-editor-cursor editor) columns
                       (terminal-ui-lisp-input-p ui) (terminal-ui-prompt ui) (terminal-ui-placeholder ui)
                       *terminal-style-table* *terminal-style-reset*))
         (cache  (terminal-ui-prompt-render-cache ui)))
    (if (and cache (every #'eql (first cache) key))
        (values (second cache) (third cache) (fourth cache))
        (multiple-value-bind (content cursor-offset prompt-width)
            (terminal-ui--render-prompt-content ui columns)
          (setf (terminal-ui-prompt-render-cache ui) (list key content cursor-offset prompt-width))
          (values content cursor-offset prompt-width)))))

(-> terminal-ui--render-prompt-content
    (terminal-ui (integer 1))
    (values (or list terminal-rendered-row) integer (option (integer 0))))
(defun terminal-ui--render-prompt-content (ui columns)
  "Render the prompt and return the cursor offset and editable prompt width."
  (let* ((terminal            (terminal-ui-terminal ui))
         (editor              (terminal-ui-editor ui))
         (raw-content         (line-editor-text editor))
         (explicit-lisp-p     (terminal-ui-lisp-input-p ui))
         (async-prefix-length (and (not explicit-lisp-p) (input-async-lisp-prefix-length raw-content)))
         (async-draft-p       (not (null async-prefix-length)))
         (lisp-draft-p        (not (null (or explicit-lisp-p (input-lisp-p raw-content)))))
         (display-content     (if async-prefix-length (subseq raw-content async-prefix-length) raw-content))
         (safe-prompt         (sanitize-text (terminal-ui-prompt ui) :single-line-p t)))
    (multiple-value-bind (prompt-text prompt-spans)
        (terminal-ui--prompt-spans safe-prompt lisp-draft-p async-draft-p)
      (let* ((width        (text-cell-width prompt-text))
             (separate-p   (>= width columns))
             (prompt-width (if separate-p 0 width)))
        (if (and (zerop (length display-content))
                 (non-empty-string-p (terminal-ui-placeholder ui)))
            (let* ((spans         (termdown:fit-spans
                                   (append prompt-spans (list (terminal-span ':hint (terminal-ui-placeholder ui))))
                                   columns))
                   (text          (terminal--spans-text spans))
                   (cursor-offset (min (length prompt-text) (length text))))
              (values spans cursor-offset (unless async-draft-p (text-cell-width text :end cursor-offset))))
            (let* ((content         (sanitize-text display-content))
                   (content-cursor  (length (sanitize-text
                                             (subseq display-content 0
                                                     (max 0 (- (line-editor-cursor editor)
                                                               (or async-prefix-length 0)))))))
                   (content-spans   (or (and (or lisp-draft-p async-draft-p)
                                             (syntax--highlight-spans
                                              content :language (language-find ':common-lisp :errorp nil)))
                                        (list (terminal-span ':plain content))))
                   (prompt-display  (terminal--render-spans terminal prompt-spans))
                   (content-display (terminal--render-spans terminal content-spans))
                   (separator       (if separate-p (string #\Newline) "")))
              (multiple-value-bind (wrapped-content wrapped-display wrapped-cursor)
                  (wrap-styled-editor-text content content-display
                                           :cursor       content-cursor
                                           :columns      columns
                                           :prompt-width prompt-width)
                (values (terminal--make-rendered-row
                         (concatenate 'string prompt-text separator wrapped-content)
                         (concatenate 'string prompt-display separator wrapped-display))
                        (+ (length prompt-text) (length separator) wrapped-cursor)
                        (when (string= raw-content content) prompt-width)))))))))


;;;; -- Operation Completion Suggestions --

(-> terminal-ui--completion-snapshot (terminal-ui) (values t t))
(defun terminal-ui--completion-snapshot (ui)
  "Return UI's raw completions and optional provider revision."
  (if (terminal-ui-completion-function ui)
      (funcall (terminal-ui-completion-function ui))
      (values (terminal-ui-completions ui) nil)))

(-> terminal-ui--validate-completions (t) list)
(defun terminal-ui--validate-completions (completions)
  "Validate a captured completion snapshot before use."
    (unless (and (listp completions)
                 (every #'terminal-completion-p completions))
      (error 'terminal-error
             :message   "The completion provider returned invalid entries."
             :operation ':complete
             :cause     nil))
  completions)

(-> terminal-ui--current-completions (terminal-ui) list)
(defun terminal-ui--current-completions (ui)
  "Return and validate UI's current static or dynamically provided completions."
  (terminal-ui--validate-completions (terminal-ui--completion-snapshot ui)))

(-> terminal-ui--operation-completion-prefix-p (string) boolean)
(defun terminal-ui--operation-completion-prefix-p (text)
  "Return whether TEXT can prefix a parenthesized operation completion."
  (and (non-empty-string-p text)
       (char= (char text 0) #\()
       (not (find-if (lambda (character)
                       (find character '(#\Newline #\Return #\))))
                     text))))

(-> terminal-ui--shadowed-completions (list) list)
(defun terminal-ui--shadowed-completions (matches)
  "Return MATCHES without entries whose :PRIMARY entry is itself among MATCHES."
  (let ((names (make-hash-table :test 'equalp)))
    (dolist (entry matches)
      (setf (gethash (getf entry :name) names) t))
    (remove-if (lambda (entry)
                 (let ((primary (getf entry :primary)))
                   (and primary (gethash primary names))))
               matches)))

(-> terminal-ui--completion-root (terminal-ui) pathname)
(defun terminal-ui--completion-root (ui)
  "Return UI's path-completion workspace directory."
  (or (terminal-ui-completion-root ui)
      (uiop:getcwd)))

(-> terminal-ui--matching-path-completions
    (terminal-ui string (integer 0)) (values list boolean))
(defun terminal-ui--matching-path-completions (ui text cursor)
  "Return the current path window and whether the result is ready."
  (multiple-value-bind (start end token) (terminal-path-token text cursor)
    (if token
        (let ((*terminal-path-completion-limit* (terminal-ui-completion-path-limit ui)))
          (multiple-value-bind (entries more-p ready-p)
              (terminal-path-completion-entries
               (terminal-ui--completion-root ui) token
               :token-start start :token-end end :limit *terminal-path-completion-limit*
               :search-function (terminal-ui-path-search-function ui))
            (setf (terminal-ui-completion-path-pending-p ui) (not ready-p))
            (when ready-p
              (setf (terminal-ui-completion-path-more-p ui) more-p))
            (values entries ready-p)))
        (values nil t))))

(-> terminal-ui--set-completion-items (terminal-ui list) null)
(defun terminal-ui--set-completion-items (ui entries)
  "Replace completion ENTRIES and restore selection by kind and name."
  (let* ((selector (terminal-ui-completion-selector ui))
         (selected (clinedi:selector-selected-item selector))
         (index    (and selected
                        (position-if (lambda (entry)
                                       (and (eq (getf entry :kind) (getf selected :kind))
                                            (equal (getf entry :name) (getf selected :name))))
                                     entries))))
    (selector-set-items selector entries)
    (when index
      (selector-move selector (- index (selector-selection selector)))))
  nil)

(-> terminal-ui--refresh-path-completions (terminal-ui) null)
(defun terminal-ui--refresh-path-completions (ui)
  "Install a completed local path window for the current completion query."
  (let* ((memo   (terminal-ui-completion-memo ui))
         (editor (terminal-ui-editor ui)))
    (when (and memo (not (terminal-ui-completion-dismissed-p ui))
               (equal (third memo) (terminal-ui--completion-root ui))
               (if (terminal-ui-completion-active-p ui)
                   (equal (first memo) (terminal-ui-completion-prefix ui))
                   (and (equal (first memo) (line-editor-text editor))
                        (eql (second memo) (line-editor-cursor editor)))))
      (multiple-value-bind (paths ready-p)
          (terminal-ui--matching-path-completions ui (first memo) (second memo))
        (when ready-p
          (terminal-ui--set-completion-items
           ui (append (remove-if (lambda (entry) (eq (getf entry :kind) ':path))
                                 (selector-items (terminal-ui-completion-selector ui)))
                      paths))
          (when (and (null paths) (terminal-ui-completion-path-more-p ui)
                     (terminal-ui-path-search-function ui))
            (setf (terminal-ui-completion-path-limit ui)
                  (* 2 (terminal-ui-completion-path-limit ui)))
            (terminal-ui--matching-path-completions ui (first memo) (second memo)))))))
  nil)

(-> terminal-ui--expand-completions (terminal-ui) boolean)
(defun terminal-ui--expand-completions (ui)
  "Request a larger completion window and return whether the request was handled."
  (cond
    ((terminal-ui-completion-more-function ui)
     (funcall (terminal-ui-completion-more-function ui)))
    ((terminal-ui-completion-path-pending-p ui)
     t)
    ((terminal-ui-completion-path-more-p ui)
     (setf (terminal-ui-completion-path-limit ui)
           (* 2 (terminal-ui-completion-path-limit ui)))
     (terminal-ui--refresh-path-completions ui)
     t)
    (t
     nil)))

(-> terminal-ui--matching-mention-completions (terminal-ui string (integer 0)) list)
(defun terminal-ui--matching-mention-completions (ui text cursor)
  "Return participant completions for the @ token at CURSOR in TEXT.

A token with a slash names a path, never a participant. Each entry is spliced
over the token, keeping the @, and does not submit."
  (let ((function (terminal-ui-mention-function ui)))
    (when function
      (multiple-value-bind (start end token)
          (terminal-path-token text cursor)
        (when (and token (not (find #\/ token)))
          (let ((entries (funcall function (subseq token 1))))
            (unless (and (listp entries) (every #'terminal-completion-p entries))
              (error 'terminal-error
                     :message   "The mention provider returned invalid entries."
                     :operation ':complete
                     :cause     nil))
            (loop for entry in entries
                  collect (list* :kind        ':mention
                                 :token-start start
                                 :token-end   end
                                 :submit-p    nil
                                 entry))))))))

(-> terminal-ui--paired-closers (line-editor) (option string))
(defun terminal-ui--paired-closers (editor)
  "Return the closing brackets after EDITOR's cursor when nothing else follows it.

Brace pairing leaves the closers of an operation being typed after the cursor,
so they are not part of the name being completed."
  (let* ((text (line-editor-text editor))
         (rest (subseq text (min (line-editor-cursor editor) (length text)))))
    (and (plusp (length rest))
         (every (lambda (character) (find character ")]}")) rest)
         rest)))

(-> terminal-ui--open-form-p (string) boolean)
(defun terminal-ui--open-form-p (text)
  "Return true when TEXT leaves a parenthesized form open.

Strings, character names, and comments are skipped, so their parentheses do not
count."
  (let ((depth     0)
        (string-p  nil)
        (comment-p nil)
        (index     0)
        (size      (length text)))
    (loop while (< index size)
          do (let ((character (char text index)))
               (cond
                 (comment-p
                  (when (char= character #\Newline)
                    (setf comment-p nil)))
                 (string-p
                  (cond
                    ((char= character #\\)
                     (incf index))
                    ((char= character #\")
                     (setf string-p nil))))
                 ((char= character #\")
                  (setf string-p t))
                 ((char= character #\;)
                  (setf comment-p t))
                 ((and (char= character #\#)
                       (< (1+ index) size)
                       (char= (char text (1+ index)) #\\))
                  (incf index 2))
                 ((char= character #\()
                  (incf depth))
                 ((char= character #\))
                  (setf depth (max 0 (1- depth))))))
             (incf index))
    (or string-p (plusp depth))))

(-> terminal-ui--completion-text (line-editor) string)
(defun terminal-ui--completion-text (editor)
  "Return EDITOR's text as completion reads it, without paired closers after the cursor."
  (let ((text (line-editor-text editor)))
    (if (terminal-ui--paired-closers editor)
        (subseq text 0 (line-editor-cursor editor))
        text)))

(defgeneric terminal-completion-matches (terminal ui)
  (:documentation "Return cached token matches and whether TERMINAL supplied them.
The optional third value contains display-only entries for a pending refresh."))

(defmethod terminal-completion-matches ((terminal terminal) ui)
  "Use local matching unless the terminal supplies a completion snapshot."
  (declare (ignore ui))
  (values nil nil))

(-> terminal-ui--matching-completions (terminal-ui) list)
(defun terminal-ui--matching-completions (ui)
  "Return command, operation, or workspace path completions for UI's input.

Entries stay hidden behind their :PRIMARY entry while that entry still matches,
so finite options and aliases appear once the typed text passes the canonical
name. Path completions apply when no command prefix matches."
  (unless (terminal-interactive-p (terminal-ui-terminal ui))
    (return-from terminal-ui--matching-completions nil))
  (let* ((editor (terminal-ui-editor ui))
         (text   (terminal-ui--completion-text editor))
         (cursor (line-editor-cursor editor))
         (command-matches
           (and (terminal-ui--operation-completion-prefix-p text)
                (terminal-ui--shadowed-completions
                 (remove-if-not
                  (lambda (entry)
                    (uiop:string-prefix-p (string-downcase text)
                                          (string-downcase (getf entry :name))))
                  (terminal-ui--current-completions ui))))))
    (or command-matches
        (multiple-value-bind (matches supplied-p)
            (terminal-completion-matches (terminal-ui-terminal ui) ui)
          (if supplied-p
              (terminal-ui--validate-completions matches)
              (let ((text (line-editor-text editor)))
                (append (terminal-ui--matching-mention-completions ui text cursor)
                        (terminal-ui--matching-path-completions ui text cursor))))))))

(-> terminal-ui--clear-completions (terminal-ui) null)
(defun terminal-ui--clear-completions (ui)
  "Offer no completions until UI's draft is matched again."
  (selector-set-items (terminal-ui-completion-selector ui) nil)
  (setf (terminal-ui-completion-memo ui) nil)
  nil)

(-> terminal-ui--reconcile-completions (terminal-ui) list)
(defun terminal-ui--reconcile-completions (ui)
  "Return UI's current matches, resetting the selection when the set changes.

Matching reads the world and searches the workspace, so it runs when the draft,
the cursor or the completion root changed, not for every frame."
  (let* ((selector (terminal-ui-completion-selector ui))
         (editor   (terminal-ui-editor ui))
         (memo     (list (line-editor-text editor) (line-editor-cursor editor)
                         (terminal-ui--completion-root ui))))
    (unless (or (terminal-ui-completion-active-p ui)
                (equal memo (terminal-ui-completion-memo ui)))
      (setf (terminal-ui-completion-path-limit ui) *terminal-path-completion-limit*
            (terminal-ui-completion-path-more-p ui) nil
            (terminal-ui-completion-path-pending-p ui) nil)
      (selector-set-items selector (terminal-ui--matching-completions ui))
      (setf (terminal-ui-completion-memo ui) memo))
    (selector-items selector)))

(-> terminal-completion-label (list) string)
(defun terminal-completion-label (entry)
  "Return completion ENTRY's display name including its argument hint."
  (let ((argument (getf entry :argument)))
    (if argument
        (format nil "~A ~A" (getf entry :name) argument)
        (getf entry :name))))

(-> terminal-ui--picker-default-search-text (list) string)
(defun terminal-ui--picker-default-search-text (entry)
  "Return the searchable visible metadata carried by picker ENTRY."
  (format nil
          "~{~A~^ ~}"
          (loop for key in '(:name :argument :group :tally :detail :description)
                for value = (getf entry key)
                when (stringp value)
                  collect value)))

(-> terminal-ui--picker-search-title (string string integer) string)
(defun terminal-ui--picker-search-title (title query match-count)
  "Return TITLE annotated with QUERY and MATCH-COUNT when search is active."
  (if (plusp (length query))
      (format nil "~A · search: ~A · ~D match~:*~[es~;~:;es~]"
              title query match-count)
      title))

(-> terminal-ui--choice-rows (selector integer) list)
(defun terminal-ui--choice-rows (selector row-width)
  "Return styled candidate rows and nonselectable group headings.

Descriptions start *TERMINAL-UI-CHOICE-COLUMN-GAP* cells after the widest
visible label. A :TALLY column and then a :DETAIL column precede them when any
visible candidate carries a non-empty string for that key, each aligned across
the visible rows."
  (termdown:selector-table-rows
   selector row-width
   :label-function #'terminal-completion-label
   :group-function (lambda (entry) (getf entry :group))
   :column-functions
   (list (lambda (entry)
           (let ((tally (getf entry :tally)))
             (if (stringp tally) tally "")))
         (lambda (entry)
           (let ((detail (getf entry :detail)))
             (if (stringp detail) detail "")))
         (lambda (entry)
           ;; Selector descriptions are display-only cells.
           (or (termdown:presentation-spans (getf entry :description-spans))
               (getf entry :description)
               "")))
   :gap-width      *terminal-ui-choice-column-gap*
   :label-role     ':user))

(-> terminal-ui--editor-history-navigating-p (line-editor) boolean)
(defun terminal-ui--editor-history-navigating-p (editor)
  "Return true during editor history traversal."
  (clinedi:line-editor-history-navigating-p editor))

(-> terminal-ui--snapshot-history-state (line-editor) (option clinedi:line-editor-state))
(defun terminal-ui--snapshot-history-state (editor)
  "Snapshot a recalled input before application completion."
  (when (clinedi:line-editor-history-navigating-p editor)
    (clinedi:line-editor-snapshot editor)))

(-> terminal-ui--restore-history-state (line-editor clinedi:line-editor-state) null)
(defun terminal-ui--restore-history-state (editor state)
  "Restore a recalled input after application completion is cancelled."
  (clinedi:line-editor-restore editor state)
  nil)

(-> terminal-ui--path-token-present-p (terminal-ui) boolean)
(defun terminal-ui--path-token-present-p (ui)
  "Return true when the cursor sits on an @ workspace path token."
  (let ((editor (terminal-ui-editor ui)))
    (and (nth-value 2
                    (terminal-path-token (line-editor-text editor)
                                         (line-editor-cursor editor)))
         t)))

(-> terminal-ui--completion-offered-p (terminal-ui) boolean)
(defun terminal-ui--completion-offered-p (ui)
  "Return true when UI may paint or begin completion.

History traversal hides command suggestions so arrows keep moving through
recalled drafts. An @ path token still offers file completion."
  (or (terminal-ui-completion-active-p ui)
      (and (not (terminal-ui-completion-dismissed-p ui))
           (or (not (terminal-ui--editor-history-navigating-p
                     (terminal-ui-editor ui)))
               (terminal-ui--path-token-present-p ui)))))

(-> terminal-ui-completion-menu-present-p (terminal-ui) boolean)
(defun terminal-ui-completion-menu-present-p (ui)
  "Return true when UI currently renders command completion candidates."
  (and (terminal-ui--completion-offered-p ui)
       (not
        (null
         (selector-items (terminal-ui-completion-selector ui))))))

(-> terminal-ui--completion-rows (terminal-ui integer) list)
(defun terminal-ui--completion-rows (ui row-width)
  "Return styled rows for UI's matching command completions."
  (block nil
    (unless (terminal-ui--completion-offered-p ui)
      (terminal-ui--clear-completions ui)
      (return nil))
    (terminal-ui--reconcile-completions ui)
    (let ((selector (terminal-ui-completion-selector ui)))
      (if (selector-items selector)
          (terminal-ui--choice-rows selector row-width)
          (let ((preview (nth-value 2 (terminal-completion-matches (terminal-ui-terminal ui) ui))))
            (when preview
              (let ((display (make-selector :visible-count (selector-visible-count selector)
                                            :arrangement   ':vertical)))
                (selector-set-items display preview)
                (terminal-ui--choice-rows display row-width))))))))

(-> terminal-ui--accept-token-completion (terminal-ui list) null)
(defun terminal-ui--accept-token-completion (ui entry)
  "Replace ENTRY's @ token, leaving one space after a completed mention or path."
  (let* ((editor   (terminal-ui-editor ui))
         (original (or (terminal-ui-completion-prefix ui)
                       (line-editor-text editor)))
         (start    (getf entry :token-start))
         (end      (getf entry :token-end))
         (insert   (getf entry :name)))
    (when (and (integerp start)
               (integerp end)
               (<= 0 start end (length original))
               (stringp insert))
      (let* ((tail    (subseq original end))
             (space-p (or (zerop (length tail))
                          (not (find (char tail 0) '(#\" #\' #\( #\))))))
             (skip    (if (and space-p (plusp (length tail))
                              (char= (char tail 0) #\Space))
                          1
                          0)))
        (line-editor-set-text
         editor
         (sanitize-text
          (concatenate 'string (subseq original 0 start) insert
                       (if space-p " " "") (subseq tail skip)))
         :cursor (+ start (length insert) (if space-p 1 0))))))
  nil)

(-> terminal-ui--accept-completion (terminal-ui list) null)
(defun terminal-ui--accept-completion (ui entry)
  "Apply ENTRY to UI's input as a command name or a spliced path token.

Paired closers after the cursor stay after it while the completed name leaves
its parenthesis open, and are dropped once the name closes it itself."
  (if (member (getf entry :kind) '(:path :mention))
      (terminal-ui--accept-token-completion ui entry)
      (let* ((editor   (terminal-ui-editor ui))
             (closers  (or (terminal-ui--paired-closers editor) ""))
             (inserted (sanitize-text
                        (concatenate 'string
                                     (getf entry :name)
                                     (if (getf entry :argument)
                                         " "
                                         ""))))
             (open     (max 0 (- (count #\( inserted) (count #\) inserted))))
             (kept     (subseq closers 0 (min open (length closers)))))
        (line-editor-set-text editor (concatenate 'string inserted kept)
                              :cursor (length inserted))))
  nil)

(-> terminal-ui--begin-completion (terminal-ui) null)
(defun terminal-ui--begin-completion (ui)
  "Begin choosing among UI's current command completion candidates."
  (unless (terminal-ui-completion-active-p ui)
    (let ((editor (terminal-ui-editor ui)))
      (setf (terminal-ui-completion-prefix ui)
            (line-editor-text editor)
            (terminal-ui-completion-history-state ui)
            (terminal-ui--snapshot-history-state editor)
            (terminal-ui-completion-dismissed-p ui) nil
            (terminal-ui-completion-active-p ui) t)))
  nil)

(-> terminal-ui--end-completion (terminal-ui) null)
(defun terminal-ui--end-completion (ui)
  "Leave UI's active command completion selection without changing input."
  (setf (terminal-ui-completion-active-p ui) nil
        (terminal-ui-completion-filled-p ui) nil
        (terminal-ui-completion-prefix ui) nil
        (terminal-ui-completion-history-state ui) nil)
  nil)

(-> terminal-ui--cancel-completion (terminal-ui) null)
(defun terminal-ui--cancel-completion (ui)
  "Cancel completion and restore its original input or history traversal state."
  (let ((prefix        (terminal-ui-completion-prefix ui))
        (history-state (terminal-ui-completion-history-state ui))
        (editor        (terminal-ui-editor ui)))
    (cond
      (history-state
       (terminal-ui--restore-history-state editor history-state))
      (prefix
       (line-editor-set-text editor prefix))))
  (terminal-ui--clear-completions ui)
  (terminal-ui--end-completion ui)
  (setf (terminal-ui-completion-dismissed-p ui) t)
  nil)

(-> terminal-ui--handle-completion-event
    (terminal-ui t)
    (values (option keyword) (option string)))
(defun terminal-ui--handle-completion-event (ui event)
  "Apply EVENT to UI's completion suggestions and return its action when consumed."
  (block nil
    (unless (or (terminal-ui--completion-offered-p ui)
                (member event '(:complete :complete-previous)))
      (return (values nil nil)))
    (terminal-ui--reconcile-completions ui)
    (let ((selector (terminal-ui-completion-selector ui)))
      (when (and (member event '(:down :complete))
                 (or (null (selector-items selector))
                     (and (= (selector-selection selector) (1- (length (selector-items selector))))
                          (or (eq event ':down) (terminal-ui-completion-filled-p ui))))
                 (terminal-ui--expand-completions ui))
        (terminal-ui--begin-completion ui)
        (terminal-ui--repaint-live ui)
        (return (values :changed nil)))
      (unless (selector-items selector)
        (when (terminal-ui-completion-active-p ui)
          (if (eq event ':escape)
              (progn
                (terminal-ui--cancel-completion ui)
                (terminal-ui--repaint-live ui)
                (return (values :changed nil)))
              (terminal-ui--end-completion ui)))
        (return (values nil nil)))
      (unless (or (terminal-ui-completion-active-p ui)
                  (member event
                          '(:up :down :complete :complete-previous
                            :submit :escape)))
        (return (values nil nil)))
      (when (and (member event '(:up :down))
                 (not (terminal-ui-completion-active-p ui))
                 (terminal-ui--editor-history-navigating-p
                  (terminal-ui-editor ui)))
        (return (values nil nil)))
      (let ((fill-token-p
              (and (eq event ':complete)
                   (not (terminal-ui-completion-filled-p ui))
                   (member (getf (clinedi:selector-selected-item selector) :kind)
                           '(:path :mention)))))
        (when (member event '(:up :down :complete :complete-previous))
          (terminal-ui--begin-completion ui))
        (multiple-value-bind (selector-action entry)
            (if fill-token-p
                (values ':changed (clinedi:selector-selected-item selector))
                (selector-handle-event selector event))
         (case selector-action
           (:changed
            (terminal-ui--accept-completion ui entry)
            (when (member event '(:complete :complete-previous))
              (setf (terminal-ui-completion-filled-p ui) t))
            (terminal-ui--repaint-live ui)
            (values :changed nil))
           (:accept
            (terminal-ui--accept-completion ui entry)
            (terminal-ui--end-completion ui)
            (cond
              ((or (getf entry :argument)
                   (member (getf entry :kind) '(:path :mention))
                   (not (getf entry :submit-p t)))
               (terminal-ui--repaint-live ui)
               (values :changed nil))
              (t
               (multiple-value-bind (action payload)
                   (line-editor-handle-event (terminal-ui-editor ui) :submit)
                 (terminal-ui--repaint-live ui)
                 (values action payload)))))
           (:cancel
            (terminal-ui--cancel-completion ui)
            (terminal-ui--repaint-live ui)
            (values :changed nil))
           (:dismiss
            (terminal-ui--end-completion ui)
            (values nil nil))
           (t
             (values nil nil))))))))

(-> terminal-ui--pending-input-rows
    (string list &key (:count integer) (:row-width integer))
    list)
(defun terminal-ui--pending-input-rows
    (label inputs &key count row-width)
  "Return bounded live rows previewing pending INPUTS under LABEL."
  (let* ((visible-count (min *terminal-ui-pending-preview-limit*
                             (length inputs)))
         (omitted       (- count visible-count)))
    (append
     (loop for input in (subseq inputs 0 visible-count)
           for index from 1
           collect
           (termdown:fit-spans
            (list (terminal-span ':brand "∙ ")
                  (terminal-span ':dim
                                 (format nil "~A ~D/~D  "
                                         label index count))
                  (terminal-span
                   ':plain
                   (sanitize-text input :single-line-p t)))
            row-width))
     (when (plusp omitted)
       (list
        (termdown:fit-spans
         (list (terminal-span ':brand "∙ ")
               (terminal-span ':dim
                              (format nil "~D more ~A input~:P"
                                      omitted label)))
         row-width))))))


;;;; -- Live Region Composition --

(-> terminal-ui--agent-spinner-phase-at (real) (integer 0))
(defun terminal-ui--agent-spinner-phase-at (now)
  "Return the shared child-agent spinner phase at monotonic NOW."
  (mod (floor (* *terminal-ui-status-spinner-frames-per-second*
                 (max 0 now)))
       (length *terminal-ui-agent-spinner-frames*)))

(-> terminal-ui--duration-text (integer) string)
(defun terminal-ui--duration-text (seconds)
  "Format non-negative SECONDS as a compact activity duration."
  (let ((seconds (max 0 seconds)))
    (multiple-value-bind (minutes remaining-seconds)
        (floor seconds 60)
      (multiple-value-bind (hours remaining-minutes)
          (floor minutes 60)
        (if (plusp hours)
            (format nil "~D:~2,'0D:~2,'0D"
                    hours remaining-minutes remaining-seconds)
            (format nil "~2,'0D:~2,'0D"
                    remaining-minutes remaining-seconds))))))

(-> terminal-ui--agent-trace-tools
    (list (integer 1))
    (values list (integer 0)))
(defun terminal-ui--agent-trace-tools (activity limit)
  "Return ACTIVITY's newest LIMIT tool milestones and omitted count."
  (let* ((current-tool  (getf activity :current-tool))
         (tools
           (append (copy-list (getf activity :recent-tools))
                   (when (non-empty-string-p current-tool)
                     (list current-tool))))
         (omitted-count (max 0 (- (length tools) limit))))
    (values (nthcdr omitted-count tools) omitted-count)))

(-> terminal-ui--activity-duration-span-at (list real) (option list))
(defun terminal-ui--activity-duration-span-at (activity now)
  "Return ACTIVITY's current duration span at monotonic NOW."
  (let* ((duration-ms
           (or (and (getf activity :current-tool)
                    (getf activity :current-tool-duration-ms))
               (getf activity :duration-ms)))
         (observed-at (getf activity :observed-at)))
    (and duration-ms
         observed-at
         (terminal-span
          ':timestamp-time
          (format nil " ~A"
                  (terminal-ui--duration-text
                   (floor
                    (+ (/ duration-ms 1000.0d0)
                       (max 0 (- now observed-at))))))))))

(-> terminal-ui--agent-trace-spans-at
    (list real (integer 1) &key (:show-omitted-p boolean))
    list)
(defun terminal-ui--agent-trace-spans-at
    (activity now limit &key (show-omitted-p t))
  "Return a bounded chronological tool trace for ACTIVITY at monotonic NOW."
  (multiple-value-bind (tools omitted-count)
      (terminal-ui--agent-trace-tools activity limit)
    (let* ((current-tool (getf activity :current-tool))
           (tool-count   (length tools))
           (duration-span
             (terminal-ui--activity-duration-span-at activity now)))
      (if tools
          (append
           (when (and show-omitted-p (plusp omitted-count))
             (list (terminal-span ':dim "… › ")))
           (loop for tool in tools
                 for index from 0
                 append
                 (append
                  (unless (zerop index)
                    (list (terminal-span ':dim " › ")))
                  (list
                   (terminal-span
                    (if (and current-tool (= index (1- tool-count)))
                        ':agent-tool
                        ':dim)
                    tool))))
           (when duration-span (list duration-span)))
          (append
           (list
            (terminal-span
             ':dim
             (if (plusp (getf activity :request-count))
                 (format nil "request ~D" (getf activity :request-count))
                 "starting")))
           (when duration-span (list duration-span)))))))

(-> terminal-ui--agent-primary-detail-spans-at (list real) list)
(defun terminal-ui--agent-primary-detail-spans-at (activity now)
  "Return compact status and trace spans for ACTIVITY's primary row."
  (let ((running-p  (eq (getf activity :state) ':running))
        (blocking-p (not (getf activity :detached))))
    (cond
      ((not running-p)
       (append
        (when blocking-p
          (list (terminal-span ':strong "blocking")
                (terminal-span ':dim " · ")))
        (list (terminal-span ':dim "queued"))))
      (blocking-p
       (append
        (list (terminal-span ':strong "blocking")
              (terminal-span ':dim " · "))
        (terminal-ui--agent-trace-spans-at
         activity now 1 :show-omitted-p nil)))
      (t
       (terminal-ui--agent-trace-spans-at
        activity now *terminal-ui-agent-compact-trace-limit*)))))

(-> terminal-ui--agent-activity-row-at
    (list real integer &key (:name-width integer))
    list)
(defun terminal-ui--agent-activity-row-at
    (activity now row-width &key (name-width 0))
  "Return one clipped primary child ACTIVITY row at monotonic NOW."
  (let* ((running-p (eq (getf activity :state) ':running))
         (detail-spans
           (terminal-ui--agent-primary-detail-spans-at activity now)))
    (termdown:fit-spans
     (append
      (list
       (terminal-span ':dim "  ")
       (if running-p
           (terminal-span
            ':agent-spinner
            (format nil "~A "
                    (aref *terminal-ui-agent-spinner-frames*
                          (terminal-ui--agent-spinner-phase-at now))))
           (terminal-span ':dim "○ "))
       (terminal-span ':agent-name
                      (termdown:fit-text (getf activity :agent) name-width)))
      (when detail-spans
        (cons (terminal-span ':dim " · ") detail-spans)))
     row-width)))

(-> terminal-ui--agent-expanded-row-at (list real integer) (option list))
(defun terminal-ui--agent-expanded-row-at (activity now row-width)
  "Return the extra bounded trace row shown for one blocking ACTIVITY."
  (unless (getf activity :detached)
    (let* ((running-p  (eq (getf activity :state) ':running))
           (assignment (getf activity :assignment))
           (trace-spans
             (and running-p
                  (terminal-ui--agent-trace-spans-at
                   activity now *terminal-ui-agent-expanded-trace-limit*))))
      (when (or trace-spans (non-empty-string-p assignment))
        (termdown:fit-spans
         (append
          (list (terminal-span ':dim "      ")
                (terminal-span ':brand "↳ "))
          trace-spans
          (when (and trace-spans (non-empty-string-p assignment))
            (list (terminal-span ':dim " · ")))
          (when (non-empty-string-p assignment)
            (list (terminal-span ':dim assignment))))
         row-width)))))

(-> terminal-ui--job-cancel-text (string) string)
(defun terminal-ui--job-cancel-text (identifier)
  "Return a portable job.cancel call for IDENTIFIER, independent of printer bindings."
  (with-standard-io-syntax
    (let ((*print-readably* nil))
      (format nil "(job.cancel :id ~S)" identifier))))

(-> terminal-ui--job-cancel-widget (list t) list)
(defun terminal-ui--job-cancel-widget (spans identifier)
  "Highlight fully visible cancellation calls and insert the complete quoted call."
  (let ((text (and (stringp identifier) (terminal-ui--job-cancel-text identifier))))
    (if (null text)
        spans
        (loop for span in spans
              for content = (and (not (termdown:widget-p span)) (terminal-span-text span))
              for position = (and content (search text content :from-end t))
              if (and position (= (+ position (length text)) (length content)))
                append
                (cons
                 (terminal-span (terminal-span-style span) (subseq content 0 position))
                 (let ((action (list ':insert text)))
                   (mapcar (lambda (token)
                             (termdown:make-widget (terminal-span-style token)
                                                  (terminal-span-text token)
                                                  action))
                           (or (syntax--highlight-spans
                                text :language *application-common-lisp-language*)
                               (list (terminal-span ':code text))))))
              else
                collect span))))

(-> terminal-ui--command-activity-row-at
    (list real integer &key (:identity-width integer) (:tool-width integer))
    list)
(defun terminal-ui--command-activity-row-at
    (activity now row-width &key (identity-width 0) (tool-width 0))
  "Return one clipped primary command ACTIVITY row at monotonic NOW."
  (let* ((running-p (eq (getf activity :state) ':running))
         (state-spans
           (if running-p
               (let ((duration
                       (terminal-ui--activity-duration-span-at activity now)))
                 (and duration (list duration)))
               (list (terminal-span ':dim " · queued"))))
         (prefix
           (list
            (terminal-span ':dim "  ")
            (if running-p
                (terminal-span
                 ':command-spinner
                 (format nil "~A "
                         (aref *terminal-ui-agent-spinner-frames*
                               (terminal-ui--agent-spinner-phase-at now))))
                (terminal-span ':dim "○ "))
            (terminal-span
             ':command-id
             (termdown:fit-text (getf activity :id) identity-width))
            (terminal-span ':dim " · ")
            (terminal-span
             ':command-tool
             (termdown:fit-text (getf activity :tool) tool-width))
            (terminal-span ':dim " · ")))
         (cancel-text
           (when (member (getf activity :state) '(:queued :running))
             (terminal-ui--job-cancel-text (getf activity :id))))
         (cancel-spans
           (when (and cancel-text
                      (<= (+ (termdown:spans-width prefix)
                             (termdown:spans-width state-spans)
                             (termdown:spans-width
                              (list (terminal-span ':dim cancel-text))) 3)
                          row-width))
             (list (terminal-span ':dim (format nil " · ~A" cancel-text)))))
         (description-width
           (max 0
                (- row-width
                   (termdown:spans-width prefix)
                   (termdown:spans-width state-spans)
                   (termdown:spans-width cancel-spans)))))
    (terminal-ui--job-cancel-widget
     (termdown:fit-spans
      (append
       prefix
       (list
        (terminal-span
         ':plain
         (termdown:fit-text (getf activity :description) description-width)))
       state-spans
       cancel-spans)
      row-width)
     (getf activity :id))))

(-> terminal-ui--command-presentation-activities (terminal-ui) list)
(defun terminal-ui--command-presentation-activities (ui)
  "Return current and not-yet-painted completed command rows in job order."
  (let ((current (terminal-ui-command-activities ui)))
    (sort
     (append
      (copy-list current)
      (remove-if
       (lambda (pending)
         (find (getf pending :id)
               current
               :key  (lambda (activity)
                       (getf activity :id))
               :test #'string=))
       (copy-list (terminal-ui-command-pending-completions ui))))
     #'<
     :key (lambda (activity)
            (getf activity :index)))))

(-> terminal-ui--annealing-progress (terminal-ui) list)
(defun terminal-ui--annealing-progress (ui)
  "Return running progress shared by UI's workspace channels, or NIL."
  (let* ((directory (terminal-ui-completion-root ui))
         (snapshot  (or (terminal-ui-annealing-snapshot ui)
                        (and directory (annealing-progress--snapshot-at directory)))))
    (when (eq (getf snapshot :status) ':running)
      snapshot)))

(-> terminal-ui--animated-status-row-p (terminal-ui) boolean)
(defun terminal-ui--animated-status-row-p (ui)
  "Return whether UI has live activity needing an animated status row."
  (not
   (null
    (or (terminal-ui-status ui)
        (terminal-ui-local-activity ui)
        (terminal-ui-judgments ui)
        (terminal-ui-compacting-p ui)
        (terminal-ui--command-presentation-activities ui)
        (terminal-ui-agent-activities ui)
        (terminal-ui-preview-function ui)
        (terminal-ui-preview-rows ui)
        (terminal-ui-stream-tail ui)))))

(-> terminal-ui--status-row-visible-p (terminal-ui) boolean)
(defun terminal-ui--status-row-visible-p (ui)
  "Return whether UI needs its static context/details or animated status row."
  (not
   (null
    (or (terminal-ui--animated-status-row-p ui)
        (terminal-ui--annealing-progress ui)
        (terminal-ui-idle-status-details ui)
        (terminal-ui-context-window ui)
        (terminal-ui-transcript-position ui)))))

(-> terminal-ui--activity-row-budget (terminal-ui) (integer 1))
(defun terminal-ui--activity-row-budget (ui)
  "Return the viewport rows available to UI's command and child activity strips."
  (let* ((local-activity-p (not (null (terminal-ui-local-activity ui))))
         (status-row-p     (terminal-ui--status-row-visible-p ui))
         (reserved-rows
           (+ 3
              (if status-row-p 2 0)
              (if local-activity-p 1 0))))
    (max 1
         (- (terminal-ui--maximum-live-rows (terminal-ui-terminal ui))
            reserved-rows))))

(-> terminal-ui--execution-activities (terminal-ui boolean) list)
(defun terminal-ui--execution-activities (ui inference-p)
  "Select UI's command or RLM rows from their shared execution-job snapshots."
  (remove-if-not
   (lambda (activity)
     (eq inference-p (tool-recursive-inference-p (getf activity :tool))))
   (terminal-ui--command-presentation-activities ui)))

(-> terminal-ui--command-row-demand (terminal-ui &optional boolean) (integer 0))
(defun terminal-ui--command-row-demand (ui &optional inference-p)
  "Return the useful row demand for UI's command or RLM activity strip."
  (let ((count (length (terminal-ui--execution-activities ui inference-p))))
    (if (plusp count)
        (+ 1 (min count *terminal-ui-command-visible-limit*))
        0)))

(-> terminal-ui--activity-row-budgets
    (terminal-ui)
    (values (integer 0) (integer 0) (integer 0)))
(defun terminal-ui--activity-row-budgets (ui)
  "Return fair command, child and RLM row budgets in the shared viewport."
  (let* ((total     (terminal-ui--activity-row-budget ui))
         (demands   (vector (terminal-ui--command-row-demand ui)
                            (if (terminal-ui-agent-activities ui) total 0)
                            (terminal-ui--command-row-demand ui t)))
         (count     (count-if #'plusp demands))
         (gap-count (if (>= total (1- (* 2 count))) (max 0 (1- count)) 0))
         (remaining (- total gap-count))
         (budgets   (vector 0 0 0)))
    (dolist (index '(2 0 1))
      (when (and (plusp remaining) (plusp (aref demands index)))
        (incf (aref budgets index))
        (decf remaining)))
    (dolist (index '(0 2 1))
      (let ((extra (min remaining (- (aref demands index) (aref budgets index)))))
        (incf (aref budgets index) extra)
        (decf remaining extra)))
    (values (aref budgets 0) (aref budgets 1) (aref budgets 2))))

(-> terminal-ui--agent-row-budget (terminal-ui) (integer 0))
(defun terminal-ui--agent-row-budget (ui)
  "Return UI's allocated child-agent activity rows."
  (nth-value 1 (terminal-ui--activity-row-budgets ui)))

(-> terminal-ui--command-activity-selection
    (terminal-ui &optional boolean)
    (values list list (integer 0) boolean (integer 0)))
(defun terminal-ui--command-activity-selection (ui &optional inference-p)
  "Return all, visible, header, overflow and omission values for one strip."
  (let* ((activities       (terminal-ui--execution-activities ui inference-p))
         (row-budget       (nth-value (if inference-p 2 0)
                                      (terminal-ui--activity-row-budgets ui)))
         (header-row-count (if (> row-budget 1) 1 0))
         (body-row-budget  (max 0 (- row-budget header-row-count)))
         (limited-visible-count
           (min *terminal-ui-command-visible-limit*
                (length activities)
                body-row-budget))
         (overflow-row-p
           (and (> (length activities) limited-visible-count)
                (> body-row-budget 1)))
         (visible-count
           (if overflow-row-p
               (min *terminal-ui-command-visible-limit*
                    (length activities)
                    (1- body-row-budget))
               limited-visible-count)))
    (values activities
            (subseq activities 0 visible-count)
            header-row-count
            (not (null overflow-row-p))
            (- (length activities) visible-count))))

(-> terminal-ui--command-visible-activities (terminal-ui) list)
(defun terminal-ui--command-visible-activities (ui)
  "Return the execution activities represented by rows in UI's next paint."
  (append (nth-value 1 (terminal-ui--command-activity-selection ui))
          (nth-value 1 (terminal-ui--command-activity-selection ui t))))

(-> terminal-ui--command-activity-rows-at
    (terminal-ui real integer &key (:inference-p boolean))
    list)
(defun terminal-ui--command-activity-rows-at (ui now row-width &key inference-p)
  "Return viewport-bounded command or RLM rows for UI at monotonic NOW."
  (multiple-value-bind
        (activities visible-activities header-row-count overflow-row-p omitted-count)
      (terminal-ui--command-activity-selection ui inference-p)
    (let* ((column-widths
             (termdown:column-widths
              (loop for activity in visible-activities
                    collect
                    (list (getf activity :id)
                          (getf activity :tool)))
              (max 0
                   (- row-width
                      (text-cell-width "  ○  ·  ·  00:00")
                      12))
              :gap-width      3
              :minimum-widths '(1 1)))
           (identity-width (or (first column-widths) 0))
           (tool-width     (or (second column-widths) 0))
           (header-row
             (termdown:fit-spans
              (list (terminal-span ':tool (if inference-p "RLM" "commands"))
                    (terminal-span ':dim
                                   (format nil " ~D" (length activities))))
              row-width)))
      (when (and activities
                 (plusp (nth-value (if inference-p 2 0)
                                   (terminal-ui--activity-row-budgets ui))))
        (append
         (when (plusp header-row-count)
           (list header-row))
         (loop for activity in visible-activities
               collect
               (terminal-ui--command-activity-row-at
                activity now row-width
                :identity-width identity-width
                :tool-width     tool-width))
         (when overflow-row-p
           (list
            (termdown:fit-spans
             (list (terminal-span ':dim "  ")
                   (terminal-span
                    ':dim
                    (format nil "… ~D more ~A" omitted-count
                            (if inference-p "RLM jobs" "commands"))))
             row-width))))))))

(-> terminal-ui--agent-activity-rows-at
    (terminal-ui real integer)
    list)
(defun terminal-ui--agent-activity-rows-at (ui now row-width)
  "Return viewport-bounded child-agent rows for UI at monotonic NOW."
  (let* ((activities         (terminal-ui-agent-activities ui))
         (row-budget         (terminal-ui--agent-row-budget ui))
         (header-row-count   (if (> row-budget 1) 1 0))
         (body-row-budget    (max 0 (- row-budget header-row-count)))
         (limited-visible-count
           (min *terminal-ui-agent-visible-limit*
                (length activities)
                body-row-budget))
         (overflow-row-p
           (and (> (length activities) limited-visible-count)
                (> body-row-budget 1)))
         (visible-count
           (if overflow-row-p
               (min *terminal-ui-agent-visible-limit*
                    (length activities)
                    (1- body-row-budget))
               limited-visible-count))
         (omitted-count      (- (length activities) visible-count))
         (visible-activities (subseq activities 0 visible-count))
         (base-row-count
           (+ header-row-count
              visible-count
              (if overflow-row-p 1 0)))
         (expanded-row-limit (max 0 (- row-budget base-row-count)))
         (blocking-activities
           (remove-if (lambda (activity)
                        (getf activity :detached))
                      visible-activities))
         (running-blocking-activities
           (remove-if-not (lambda (activity)
                            (eq (getf activity :state) ':running))
                          blocking-activities))
         (queued-blocking-activities
           (remove-if (lambda (activity)
                        (eq (getf activity :state) ':running))
                      blocking-activities))
         (expandable-activities
           (append running-blocking-activities queued-blocking-activities))
         (expanded-activities
           (subseq expandable-activities
                   0
                   (min expanded-row-limit
                        (length expandable-activities))))
         (name-width
           (min (max 0 (- row-width (text-cell-width "  ○ ")))
                (loop for activity in visible-activities
                      maximize (text-cell-width (getf activity :agent)))))
         (header-row
           (termdown:fit-spans
            (list (terminal-span ':agent-name "agents")
                  (terminal-span ':dim
                                 (format nil " ~D" (length activities))))
            row-width)))
    (when (and activities (plusp row-budget))
      (append
       (when (plusp header-row-count)
         (list header-row))
       (loop for activity in visible-activities
             append
             (append
              (list
               (terminal-ui--agent-activity-row-at
                activity now row-width
                :name-width name-width))
              (when (member activity expanded-activities :test #'eq)
                (let ((expanded-row
                        (terminal-ui--agent-expanded-row-at
                         activity now row-width)))
                  (when expanded-row
                    (list expanded-row))))))
       (when overflow-row-p
         (list
          (termdown:fit-spans
           (list (terminal-span ':dim "  ")
                 (terminal-span ':dim
                                (format nil "… ~D more agent~:P"
                                        omitted-count)))
           row-width)))))))

(-> terminal-ui--status-timing-at
    (terminal-ui real)
    (values real real))
(defun terminal-ui--status-timing-at (ui now)
  "Return UI's active status start and newest progress times at NOW."
  (cond
    ((terminal-ui-status ui)
     (let ((started-at (or (terminal-ui-status-started-at ui) now)))
       (values started-at
               (or (terminal-ui-status-progress-at ui) started-at))))
    ((terminal-ui-judgments ui)
     (let ((started-at (getf (first (terminal-ui-judgments ui)) :started-at)))
       (values started-at started-at)))
    ((terminal-ui-local-activity ui)
     (let ((started-at (or (terminal-ui-local-activity-started-at ui) now)))
       (values started-at started-at)))
    ((terminal-ui-compacting-p ui)
     (let ((started-at (or (terminal-ui-compaction-started-at ui) now)))
       (values started-at started-at)))
    ((or (terminal-ui--command-presentation-activities ui)
         (terminal-ui-agent-activities ui))
     (let* ((activities
              (append (terminal-ui--command-presentation-activities ui)
                      (terminal-ui-agent-activities ui)))
            (started-at
              (or (loop for activity in activities
                        minimize (getf activity :observed-at))
                  now)))
       (values started-at started-at)))
    (t
     (values now now))))

(-> terminal-ui--status-times-at
    (terminal-ui real)
    (values integer integer))
(defun terminal-ui--status-times-at (ui now)
  "Return elapsed and idle whole seconds for UI's activity at monotonic NOW."
  (multiple-value-bind (started-at progress-at)
      (terminal-ui--status-timing-at ui now)
    (values (max 0 (floor (- now started-at)))
            (max 0 (floor (- now progress-at))))))

(-> terminal-ui--status-spinner-phase-at
    (terminal-ui real)
    (integer 0 3))
(defun terminal-ui--status-spinner-phase-at (ui now)
  "Return UI's quarter-second REPL status spinner phase at NOW."
  (let ((started-at (terminal-ui--status-timing-at ui now)))
    (mod (floor (* *terminal-ui-status-spinner-frames-per-second*
                   (max 0 (- now started-at))))
         4)))

(-> terminal-ui--status-spinner-spans-at (terminal-ui real) list)
(defun terminal-ui--status-spinner-spans-at (ui now)
  "Return fixed-width REPL text with the current phase's letter highlighted at NOW."
  (let ((text         "REPL")
        (bright-index (terminal-ui--status-spinner-phase-at ui now)))
    (remove nil
            (list (and (plusp bright-index)
                       (terminal-span ':status-dim
                                      (subseq text 0 bright-index)))
                  (terminal-span ':status-accent
                                 (subseq text bright-index
                                         (1+ bright-index)))
                  (and (< (1+ bright-index) (length text))
                       (terminal-span ':status-dim
                                      (subseq text (1+ bright-index))))))))

(-> terminal-ui--flash-visible-p (real real &optional real) boolean)
(defun terminal-ui--flash-visible-p (now cycles-per-second &optional (started-at 0))
  "Return true while a flashing status label at NOW is visible.

CYCLES-PER-SECOND counts complete visible and hidden cycles. STARTED-AT
selects the phase origin."
  (evenp
   (floor
    (* 2 cycles-per-second (max 0 (- now started-at))))))

(-> terminal-ui--running-job-p (terminal-ui &optional real) boolean)
(defun terminal-ui--running-job-p
    (ui &optional (now (funcall (terminal-ui-clock-function ui))))
  "Return true for running jobs, excluding RLM with no recent real progress."
  (not
   (null
    (find-if
     (lambda (activity)
       (and (eq (getf activity :state) ':running)
            (or (not (tool-recursive-inference-p (getf activity :tool "")))
                (< (- now (getf activity :progress-at now))
                   *terminal-ui-stale-status-seconds*))))
     (append (terminal-ui--command-presentation-activities ui)
             (terminal-ui-agent-activities ui))))))

(-> terminal-ui--status-signature-at (terminal-ui real) list)
(defun terminal-ui--status-signature-at (ui now)
  "Return the visible values identifying UI's status paint at NOW."
  (multiple-value-bind (elapsed idle)
      (terminal-ui--status-times-at ui now)
    (list elapsed
          (and (not (terminal-ui--running-job-p ui now))
               (>= idle *terminal-ui-stale-status-seconds*)
               idle)
          (terminal-ui--status-spinner-phase-at ui now))))

(-> terminal-ui--animation-signature-at
    (terminal-ui real)
    (option list))
(defun terminal-ui--animation-signature-at (ui now)
  "Return visible status, flash, command, child, and context values."
  (let ((commands     (terminal-ui--command-presentation-activities ui))
        (agents       (terminal-ui-agent-activities ui))
        (compacting-p (terminal-ui-compacting-p ui))
        (annealing    (terminal-ui--annealing-progress ui))
        (animated-p   (terminal-ui--animated-status-row-p ui)))
    (when (terminal-ui--status-row-visible-p ui)
      (list
       (and annealing
            (list annealing (terminal-ui--annealing-fade-style-at now)))
       (and animated-p
            (list (terminal-ui-status ui)
                  (terminal-ui-local-activity ui)
                  (terminal-ui-judgments ui)
                  (terminal-ui--status-signature-at ui now)))
       (and compacting-p
            (terminal-ui--flash-visible-p
             now
             *terminal-ui-compaction-flash-cycles-per-second*
             (or (terminal-ui-compaction-started-at ui) now)))
       (and commands
            (list
             (and (find ':running commands
                        :key  (lambda (activity)
                                (getf activity :state))
                        :test #'eq)
                  (terminal-ui--agent-spinner-phase-at now))
             commands))
       (and agents
            (list
             (and (find ':running agents
                        :key  (lambda (activity)
                                (getf activity :state))
                        :test #'eq)
                  (terminal-ui--agent-spinner-phase-at now))
             agents))
       (and (terminal-ui-context-window ui)
            (list (terminal-ui-context-used ui)
                  (terminal-ui-context-estimated-p ui)
                  (terminal-ui-context-window ui)
                  (terminal-ui-context-compaction-limit ui)))))))

(-> terminal-ui--status-text-at (terminal-ui real) string)
(defun terminal-ui--status-text-at (ui now)
  "Return UI's activity timing at monotonic NOW."
  (multiple-value-bind (elapsed idle)
      (terminal-ui--status-times-at ui now)
    (if (and (not (terminal-ui--running-job-p ui now))
             (>= idle *terminal-ui-stale-status-seconds*))
        (format nil "~A · no update ~A"
                (terminal-ui--duration-text elapsed)
                (terminal-ui--duration-text idle))
        (terminal-ui--duration-text elapsed))))

(-> terminal-ui--worked-spans-at (terminal-ui real) list)
(defun terminal-ui--worked-spans-at (ui now)
  "Return UI's total worked time spans at monotonic NOW, when tracked."
  (let ((worked-seconds (terminal-ui-status-worked-seconds ui)))
    (when worked-seconds
      (let ((elapsed (terminal-ui--status-times-at ui now)))
        (list (terminal-span ':status-dim "worked ")
              (terminal-span ':status-plain
                             (terminal-ui--duration-text
                              (+ worked-seconds elapsed))))))))

(-> terminal-ui--context-count-text ((integer 0)) string)
(defun terminal-ui--context-count-text (count)
  "Return token COUNT as a short whole-number context quantity."
  (cond
    ((< count 1000)
     (format nil "~D" count))
    ((< count 1000000)
     (format nil "~DK" (floor (+ count 500) 1000)))
    (t
     (let ((decimal (format nil "~,2F" (/ count 1000000))))
       (format nil "~AM" (string-right-trim "0." decimal))))))

(-> terminal-ui--context-compact-text (terminal-ui) string)
(defun terminal-ui--context-compact-text (ui)
  "Return UI's complete compact used/window context count."
  (format nil "~A/~A"
          (terminal-ui--context-count-text (terminal-ui-context-used ui))
          (terminal-ui--context-count-text (terminal-ui-context-window ui))))

(-> terminal-ui--context-track-spans (terminal-ui (integer 1)) list)
(defun terminal-ui--context-track-spans (ui track-width)
  "Return the context capacity track and compaction marker for UI."
  (let ((window (terminal-ui-context-window ui)))
    (clinedi:progress-bar-spans
     track-width 0 (round (* (terminal-ui-context-used ui) track-width) window)
     :appearance   ':equals
     :bracketed-p  t
     :track-style  ':status-dim
     :fill-style   ':status-accent
     :marker-at    (round (* (terminal-ui-context-compaction-limit ui) track-width) window)
     :marker-style ':status-plain)))

(-> terminal-ui--context-meter-spans (terminal-ui integer) list)
(defun terminal-ui--context-meter-spans (ui maximum-width)
  "Return UI's largest context meter variant fitting MAXIMUM-WIDTH cells."
  (let ((used   (terminal-ui-context-used ui))
        (window (terminal-ui-context-window ui))
        (limit  (terminal-ui-context-compaction-limit ui)))
    (when (and used window limit (plusp maximum-width))
      (let* ((used-text      (terminal-ui--context-count-text used))
             (window-text    (terminal-ui--context-count-text window))
             (full-prefix    "ctx ")
             (full-suffix
               (format nil " ~A / ~A used" used-text window-text))
             (compact-prefix "")
             (compact-suffix
               (format nil " ~A" (terminal-ui--context-compact-text ui)))
             (full-fixed-width
               (+ (text-cell-width full-prefix)
                  3
                  (text-cell-width full-suffix)))
             (compact-fixed-width
               (+ 3 (text-cell-width compact-suffix))))
        (labels ((meter-spans (prefix suffix fixed-width)
                   "Return a context meter using its available track width."
                   (let ((track-width
                           (min *terminal-ui-context-track-cells*
                                (- maximum-width fixed-width))))
                     (append
                      (when (plusp (length prefix))
                        (list (terminal-span ':status-dim prefix)))
                      (terminal-ui--context-track-spans ui track-width)
                      (list (terminal-span ':status-dim suffix))))))
          (cond
            ((>= maximum-width (+ full-fixed-width 4))
             (meter-spans full-prefix full-suffix full-fixed-width))
            ((>= maximum-width (+ compact-fixed-width 4))
             (meter-spans compact-prefix compact-suffix compact-fixed-width))
            ((>= maximum-width
                 (text-cell-width (format nil "ctx~A" compact-suffix)))
             (list (terminal-span ':status-dim
                                  (format nil "ctx~A" compact-suffix))))
            ((>= maximum-width (1- (text-cell-width compact-suffix)))
             (list (terminal-span ':status-dim
                                  (subseq compact-suffix 1))))
            (t
             (termdown:fit-spans
              (list (terminal-span ':status-dim
                                   (format nil "ctx~A" compact-suffix)))
              maximum-width))))))))

(-> terminal-ui--compaction-row-at (terminal-ui real integer) list)
(defun terminal-ui--compaction-row-at (ui now row-width)
  "Return UI's flashing compaction label at monotonic NOW.

The hidden phase keeps the label width, so the modeline does not move."
  (let* ((label      *terminal-ui-compaction-label*)
         (started-at (or (terminal-ui-compaction-started-at ui) now))
         (text       (if (terminal-ui--flash-visible-p
                          now *terminal-ui-compaction-flash-cycles-per-second*
                          started-at)
                         label
                         (make-string (text-cell-width label)
                                      :initial-element #\Space))))
    (termdown:fit-spans
     (list (terminal-span ':compaction-label text))
     row-width)))

(-> terminal-ui--status-sides-at (terminal-ui real integer) (values list list))
(defun terminal-ui--status-sides-at (ui now row-width)
  "Return UI's activity spans and its worked time and context or compaction spans.

Narrow rows reserve cells for the right-hand meter before showing activity.
Total worked time joins the meter when every segment fits."
  (let* ((animated-p             (terminal-ui--animated-status-row-p ui))
         (activity-content
           (and animated-p
                (append
                 (terminal-ui--status-spinner-spans-at ui now)
                 (when (terminal-ui-judgments ui)
                   (list (terminal-span ':status-accent " judging")
                         (terminal-span ':status-dim
                                        (format nil " ~A" (getf (first (terminal-ui-judgments ui)) :label)))))
                 (list (terminal-span ':status-accent " ∙ ")
                       (terminal-span ':status-dim
                                      (terminal-ui--status-text-at ui now)))
                 (terminal-ui-status-details ui))))
         (content                (or activity-content
                                     (terminal-ui-idle-status-details ui)))
         (minimum-activity-width *terminal-ui-minimum-activity-cells*)
         (complete-context-width
           (and (terminal-ui-context-window ui)
                (text-cell-width (terminal-ui--context-compact-text ui))))
         (context-gap
           (if (and content
                    complete-context-width
                    (< row-width
                       (+ minimum-activity-width complete-context-width 2)))
               1
               2))
         (activity-context-budget
           (- row-width minimum-activity-width context-gap))
         (context
           (if (terminal-ui-compacting-p ui)
               (terminal-ui--compaction-row-at ui now row-width)
               (and complete-context-width
                    (terminal-ui--context-meter-spans
                     ui
                     (if (and content
                              (>= activity-context-budget complete-context-width))
                         activity-context-budget
                         row-width)))))
         (worked                 (and content (terminal-ui--worked-spans-at ui now))))
    (if context
        (let* ((context-width (termdown:spans-width context))
               (activity-p    (and content
                                   (>= (- row-width context-width context-gap)
                                       minimum-activity-width)))
               (right
                 (if (and activity-p
                          worked
                          (<= (+ (termdown:spans-width content)
                                 2
                                 (termdown:spans-width worked)
                                 2
                                 context-width)
                              row-width))
                     (append worked
                             (list (terminal-span ':status-plain "  "))
                             context)
                     context)))
          (values (and activity-p
                       (termdown:fit-spans
                        content
                        (max 0 (- row-width (termdown:spans-width right) context-gap))))
                  right))
        (let ((left (termdown:fit-spans content row-width)))
          (values left
                  (and worked
                       (>= (- row-width
                              (termdown:spans-width left)
                              (termdown:spans-width worked))
                           2)
                       worked))))))

(-> terminal-ui--status-position-spans (terminal-ui integer) list)
(defun terminal-ui--status-position-spans (ui row-width)
  "Return UI's transcript position when ROW-WIDTH also fits the activity and meter."
  (let ((position (unless (terminal-ui-status-position-suppressed-p ui)
                    (terminal-ui-transcript-position ui)))
        (meter-width
          (cond
            ((terminal-ui-compacting-p ui)
             (text-cell-width *terminal-ui-compaction-label*))
            ((terminal-ui-context-window ui)
             (text-cell-width (terminal-ui--context-compact-text ui)))
            (t
             nil))))
    (when (and position
               (>= (- row-width (text-cell-width position) 2)
                   (+ *terminal-ui-minimum-activity-cells* (if meter-width (+ 2 meter-width) 0))))
      (list (terminal-span ':status-accent position)))))

(-> terminal-ui--annealing-spans (terminal-ui real integer) list)
(defun terminal-ui--annealing-spans (ui now maximum-width)
  "Render shared annealing progress as fading text within MAXIMUM-WIDTH cells.

A known total adds the completion percentage when it fits."
  (let ((progress (terminal-ui--annealing-progress ui)))
    (when progress
      (let* ((label    "ANNEALING")
             (total    (getf progress :total))
             (fraction (and (plusp total)
                            (min 1 (/ (getf progress :completed) total))))
             (suffix   (if (and fraction
                                (>= maximum-width
                                    (+ (text-cell-width label) 5)))
                           (format nil " ~D%" (floor (* 100 fraction)))
                           ""))
             (text     (concatenate 'string label suffix)))
        (termdown:fit-spans
         (list (terminal-span (terminal-ui--annealing-fade-style-at now) text))
         maximum-width)))))

(-> terminal-ui--annealing-fade-style-at (real) terminal-style)
(defun terminal-ui--annealing-fade-style-at (now)
  "Return the annealing label style for the fade at monotonic NOW.

The label starts each cycle at full brightness, fades into the status
background at the middle of the cycle and returns. The configured curve
exponent shapes the fade."
  (let* ((phase (mod (* now *terminal-ui-annealing-fade-cycles-per-second*) 1))
         (dip   (/ (- 1 (cos (* 2 pi phase))) 2))
         (alpha (- 1 (expt dip *terminal-ui-annealing-fade-curve*)))
         (steps (1- (length *terminal-annealing-fade-names*))))
    (nth (round (* alpha steps)) *terminal-annealing-fade-names*)))

(-> terminal-ui--status-row-at (terminal-ui real integer) list)
(defun terminal-ui--status-row-at (ui now row-width)
  "Return modeline spans for UI across ROW-WIDTH cells.

Activity is left-aligned. The transcript position, worked time, context meter or
compaction label and annealing progress are right-aligned, in that order."
  (let* ((annealing      (terminal-ui--annealing-spans ui now (min 30 (floor row-width 2))))
         (progress-width (if annealing (+ (termdown:spans-width annealing) 2) 0))
         (remaining      (- row-width progress-width))
         (position       (terminal-ui--status-position-spans ui remaining))
         (reserved       (if position (+ (termdown:spans-width position) 2) 0)))
    (multiple-value-bind (left right)
        (terminal-ui--status-sides-at ui now (- remaining reserved))
      (let* ((right   (append position
                              (when (and position right)
                                (list (terminal-span ':status-plain "  ")))
                              right
                              (when (and (or position right) annealing)
                                (list (terminal-span ':status-plain "  ")))
                              annealing))
             (padding (- row-width
                         (termdown:spans-width left)
                         (termdown:spans-width right))))
        (append left
                (when (and (plusp padding)
                           (or right (terminal-styled-p (terminal-ui-terminal ui))))
                  (list (terminal-span ':status-plain
                                       (make-string padding :initial-element #\Space))))
                right)))))

(-> terminal-ui--local-activity-row (terminal-ui integer) list)
(defun terminal-ui--local-activity-row (ui row-width)
  "Return UI's explicit local Lisp activity row clipped to ROW-WIDTH."
  (termdown:fit-spans
   (list (terminal-span ':lisp-prompt "* ")
         (terminal-span ':plain (terminal-ui-local-activity ui)))
   row-width))

(-> terminal-ui--word-wrap-spans (terminal list integer) list)
(defun terminal-ui--word-wrap-spans (terminal spans row-width)
  "Return single-line SPANS as styled rows wrapped at word boundaries."
  (let* ((safe-spans
           (loop for span in spans
                 collect (terminal-span
                          (terminal-span-style span)
                          (sanitize-text (terminal-span-text span)
                                         :single-line-p t))))
         (text    (terminal--spans-text safe-spans))
         (display (terminal--render-spans terminal safe-spans)))
    (loop for (row-text row-display) in (wrap-styled-text text
                                                          display
                                                          row-width)
          collect (terminal--make-rendered-row row-text row-display))))

(-> terminal-ui--stream-tail-rows (terminal (or string list) integer) list)
(defun terminal-ui--stream-tail-rows (terminal tail row-width)
  "Return TAIL as wrapped live rows for TERMINAL.

TAIL may be plain text, one styled row, or a list of styled rows. The multi-row
form keeps every speculative Markdown wrap live until the logical line commits."
  (let ((rows
          (cond
            ((stringp tail)
             (list (list (terminal-span ':plain tail))))
            ((terminal-styled-text-p tail)
             (list tail))
            ((and (listp tail)
                  (every #'terminal-styled-text-p tail))
             tail)
            (t
             (error 'terminal-error
                    :message   "A stream tail must be text, styled spans, or styled rows."
                    :operation ':render
                    :cause     nil)))))
    (loop for row in rows
          append (terminal-ui--word-wrap-spans terminal row row-width))))

(-> terminal-ui--row-content (terminal t) (values string string))
(defun terminal-ui--row-content (terminal row)
  "Return ROW's plain and styled content for TERMINAL."
  (if (terminal-rendered-row-p row)
      (values (terminal-rendered-row-text row)
              (terminal-rendered-row-display row))
      (values (terminal--spans-text row)
              (terminal--render-spans terminal row))))

(-> terminal-ui--rows-content
    (terminal list &key (:cursor-row integer) (:cursor-offset integer))
    (values string string integer))
(defun terminal-ui--rows-content
    (terminal rows &key (cursor-row 0) (cursor-offset 0))
  "Return ROWS as plain and styled text plus their cursor character index."
  (let ((plain-stream   (make-string-output-stream))
        (display-stream (make-string-output-stream))
        (plain-length   0)
        (cursor-index   nil))
    (loop for row in rows
          for index from 0
          do (multiple-value-bind (plain display)
                 (terminal-ui--row-content terminal row)
               (when (= index cursor-row)
                 (setf cursor-index
                       (+ plain-length
                          (min (max 0 cursor-offset) (length plain)))))
               (write-string plain plain-stream)
               (write-string display display-stream)
               (incf plain-length (length plain))
               (when (< (1+ index) (length rows))
                 (write-char #\Newline plain-stream)
                 (write-char #\Newline display-stream)
                 (incf plain-length))))
    (unless cursor-index
      (error 'terminal-error
             :message   "The live-region cursor row is outside its content."
             :operation ':render
             :cause     nil))
    (values (get-output-stream-string plain-stream)
            (get-output-stream-string display-stream)
            cursor-index)))

(-> terminal-ui--prompt-prefix-rows (terminal-ui &optional (option real)) list)
(defun terminal-ui--prompt-prefix-rows (ui &optional status-now)
  "Return the prompt's status, activities, previews and pending inputs."
  (let* ((terminal     (terminal-ui-terminal ui))
         (row-width    (max 1 (terminal-columns terminal)))
         (status-row-p (terminal-ui--status-row-visible-p ui))
         (status-now   (or status-now
                           (and (or status-row-p
                                    (terminal-ui-notice ui))
                                (funcall (terminal-ui-clock-function ui)))))
         (rows         nil))
    (when status-row-p
      (setf rows
            (append rows
                    (list nil
                          (terminal-ui--status-row-at ui status-now row-width)))))
    (when (terminal-ui-local-activity ui)
      (setf rows
            (append rows
                    (list (terminal-ui--local-activity-row ui row-width)))))
    (let* ((sections
             (remove nil
                     (list (and (terminal-ui--execution-activities ui nil)
                                (terminal-ui--command-activity-rows-at
                                 ui status-now row-width))
                           (and (terminal-ui--execution-activities ui t)
                                (terminal-ui--command-activity-rows-at
                                 ui status-now row-width :inference-p t))
                           (and (terminal-ui-agent-activities ui)
                                (terminal-ui--agent-activity-rows-at
                                 ui status-now row-width)))))
           (gap-p (>= (terminal-ui--activity-row-budget ui)
                      (1- (* 2 (length sections))))))
      (loop for section in sections
            for first-p = t then nil
            do (setf rows (append rows
                                  (when (and gap-p (not first-p)) (list nil))
                                  section))))
    (dolist (row (terminal-ui-preview-rows ui))
      (setf rows
            (append rows
                    (terminal-ui--word-wrap-spans terminal row row-width))))
    (when (terminal-ui-notice ui)
      (setf rows
            (append rows
                    (list
                     (termdown:fit-spans
                      (list (terminal-span ':hint (terminal-ui-notice ui)))
                      row-width)))))
    (let ((steering-inputs (terminal-ui-steering-input-previews ui)))
      (when steering-inputs
        (setf rows
              (append
               rows
               (terminal-ui--pending-input-rows
                "steering"
                steering-inputs
                :count     (terminal-ui-steering-input-count ui)
                :row-width row-width)))))
    (let ((queued-inputs (terminal-ui-queued-input-previews ui)))
      (when queued-inputs
        (setf rows
              (append
               rows
               (terminal-ui--pending-input-rows
                "follow-up"
                queued-inputs
                :count     (terminal-ui-queued-input-count ui)
                :row-width row-width)
               (list
                (termdown:fit-spans
                 (list
                  (terminal-span ':hint "  ")
                  (terminal-span ':lisp-prompt "Empty Tab")
                  (terminal-span ':hint " edit newest ")
                  (terminal-span ':lisp-prompt "Shift-Tab")
                  (terminal-span ':hint " cycle"))
                 row-width))))))
    rows))

(-> terminal-ui--live-prefix-rows
    (terminal-ui &optional (option real) (option (integer 0)))
    list)
(defun terminal-ui--live-prefix-rows (ui &optional status-now limit)
  "Return the unfinished transcript and live activity rows before the composer.

The unfinished response continues the transcript above, so it comes before the
modeline and activity rows rather than between them and the composer. When the
rows exceed LIMIT, activity rows are dropped from the end, pending inputs first
and the modeline last, so the response being received stays in view."
  (let* ((terminal  (terminal-ui-terminal ui))
         (row-width (max 1 (terminal-columns terminal)))
         (activity  (terminal-ui--prompt-prefix-rows ui status-now))
         (tail      (terminal-ui-stream-tail ui))
         (tail-rows (and tail (terminal-ui--stream-tail-rows terminal tail row-width)))
         (leading   (if (terminal-ui-compact-tail-group ui) 1 0))
         (selector  (terminal-ui-selector ui))
         (overflow  (and limit
                         (- (+ leading (length tail-rows) (length activity) (if selector 1 0)) limit))))
    (when (and tail-rows overflow (plusp overflow))
      (setf activity (butlast activity overflow)))
    (let ((rows (append tail-rows activity)))
      (when (and rows selector)
        (setf rows (append rows (list nil))))
      (if (plusp leading)
          (cons nil rows)
          rows))))

(-> terminal-ui--composer-rows (terminal-ui &key (:columns (integer 1))) (values list integer integer))
(defun terminal-ui--composer-rows (ui &key (columns (max 1 (terminal-columns (terminal-ui-terminal ui)))))
  "Return composer rows at COLUMNS, the cursor row, and its character offset."
  (let ((selector (terminal-ui-selector ui)))
    (cond
      (selector
       (let* ((hint       (or (terminal-ui-selector-hint ui)
                              "Enter to select, Escape to cancel"))
              (hint-spans (if (stringp hint) (list (terminal-span ':hint hint)) hint))
              (title-spans
                (termdown:fit-spans
                 (append (list (terminal-span ':brand "∙ ")
                               (terminal-span ':plain (terminal-ui-selector-title ui))
                               (terminal-span ':hint "  "))
                         hint-spans)
                 columns)))
         (values (append (list title-spans nil)
                         (terminal-ui--choice-rows selector columns)
                         (list nil))
                 0 (length (terminal--spans-text title-spans)))))
      (t
       (multiple-value-bind (prompt-spans cursor-offset)
           (terminal-ui--prompt-content ui :columns columns)
         (values (cons prompt-spans (terminal-ui--completion-rows ui columns))
                 0 cursor-offset))))))

(-> terminal-ui--live-content
    (terminal-ui &optional (option real))
    (values string string integer))
(defun terminal-ui--live-content (ui &optional status-now)
  "Return UI's complete plain and styled live content plus its cursor index."
  (multiple-value-bind (composer cursor-row cursor-offset)
      (terminal-ui--composer-rows ui)
    (let ((prefix (terminal-ui--live-prefix-rows
                   ui status-now
                   (max 0 (- (terminal-ui--maximum-live-rows (terminal-ui-terminal ui))
                             (length composer))))))
      (terminal-ui--rows-content
       (terminal-ui-terminal ui) (append prefix composer)
       :cursor-row    (+ (length prefix) cursor-row)
       :cursor-offset cursor-offset))))


;;;; -- Semantic Markdown Publications --

(-> terminal-ui--mention-decorator (function) function)
(defun terminal-ui--mention-decorator (resolve)
  "Return a decorator for complete prose mentions.

RESOLVE returns a style and, optionally, a participant ID."
  (flet ((candidate-p (item)
           "Return true if ITEM contains an @ in a prose role eligible for decoration."
           (and (not (termdown:widget-p item))
                (member (termdown:item-role item)
                        '(:plain :strong :emphasis :syntax-heading :heading-emphasis))
                (not (null (find #\@ (termdown:item-text item)))))))
    (lambda (items)
      (if (some #'candidate-p items)
          (let ((text   (with-output-to-string (stream)
                          (dolist (item items)
                            (write-string (termdown:item-text item) stream))))
                (offset 0))
            (loop for item in items
                  for start = offset
                  for end = (incf offset (length (termdown:item-text item)))
                  append (if (candidate-p item)
                             (terminal-ui--mention-item item text start :end end :resolve resolve)
                             (list item))))
          items))))

(-> terminal-ui--mention-item (cons string integer &key (:end integer) (:resolve function)) list)
(defun terminal-ui--mention-item (item text start &key end resolve)
  "Decorate ITEM at START in TEXT, checking boundaries across adjacent inline items."
  (let ((pieces nil)
        (cursor start))
    (loop for at = (position #\@ text :start start :end end)
            then (position #\@ text :start (min stop end) :end end)
          while at
          for stop = (world-mention-end text at)
          when (and (<= stop end) (> stop (1+ at)) (world-mention-boundary-p text at))
            do (multiple-value-bind (role participant-id) (funcall resolve (subseq text (1+ at) stop))
                 (when role
                   (when (< cursor at)
                     (push (terminal-span (first item) (subseq text cursor at)) pieces))
                   (let ((label (subseq text at stop)))
                     (push (termdown:make-widget role label
                                                 (list ':open-mention (or participant-id label)))
                           pieces))
                   (setf cursor stop))))
    (cond
      ((null pieces)
       (list item))
      (t
       (when (< cursor end)
         (push (terminal-span (first item) (subseq text cursor end)) pieces))
       (nreverse pieces)))))

(-> terminal-ui--markdown-renderer
    (integer &key (:mentions list) (:resolve (option function)) (:base-directory pathname))
    termdown:markdown-renderer)
(defun terminal-ui--markdown-renderer (width &key mentions resolve (base-directory (uiop:getcwd)))
  "Create a message renderer at WIDTH with mentions and local file links.

Each entry in MENTIONS contains a name, a style, and optionally a participant ID."
  (terminal-markdown-renderer
   (max 24 (1- width))
   :base-directory   base-directory
   :inline-decorator (cond
                       (resolve
                        (terminal-ui--mention-decorator resolve))
                       (mentions
                        (let ((bindings (make-hash-table :test #'equal)))
                          (dolist (mention mentions)
                            (unless (gethash (first mention) bindings)
                              (setf (gethash (first mention) bindings) mention)))
                          (terminal-ui--mention-decorator
                           (lambda (name)
                             (let ((mention (gethash name bindings)))
                               (values (second mention) (third mention))))))))))

(-> terminal-ui--markdown-context () list)
(defun terminal-ui--markdown-context ()
  "Identify the rendering functions captured by an incremental Markdown parser."
  (list #'terminal-markdown-renderer #'terminal-ui--markdown-renderer #'terminal-ui--markdown-advance
        #'terminal-ui--mention-decorator #'terminal--markdown-link-url #'highlight-lines
        #'termdown:markdown-renderer-create #'termdown:markdown-render-chunk #'termdown:markdown-render-line
        #'termdown:markdown-render-partial #'termdown:markdown-render-finish))

(-> terminal-ui--markdown-compatible-p
    (list integer &key (:mentions list) (:base-directory pathname)) boolean)
(defun terminal-ui--markdown-compatible-p (state width &key mentions (base-directory (uiop:getcwd)))
  "Return true when STATE has the same parser configuration as the next publication."
  (and (getf state :renderer)
       (eql width (getf state :width))
       (equal mentions (getf state :mentions))
       (equal base-directory (getf state :base-directory))
       (eq #'highlight-lines (getf state :highlighter))
       (equal (terminal-ui--markdown-context) (getf state :context))
       t))

(-> terminal-ui--markdown-seal (list string) (values list boolean))
(defun terminal-ui--markdown-seal (state source)
  "Finish only the unsealed tail in STATE, returning rows and a supported-case flag.
Right trimming may remove the pending suffix or exactly one final LF. Other
changes to consumed logical lines require a fresh renderer. Invalidate STATE
before consuming its parser so a failed finalization cannot be retried on it."
  (let* ((renderer (getf state :renderer))
         (pending  (getf state :pending ""))
         (length   (getf state :source-length))
         (boundary (and length (- length (length pending))))
         (end      (1+ (or (position-if-not (lambda (character)
                                             (find character '(#\Space #\Tab #\Newline #\Return)))
                                           source :from-end t)
                          -1))))
    (unless (and renderer length (= length (length source))
                 (<= 0 boundary length)
                 (string= pending source :start2 boundary))
      (return-from terminal-ui--markdown-seal (values nil nil)))
    (cond
      ((>= end boundary)
       (setf (getf state :renderer) nil)
       (values (termdown:markdown-render-chunk renderer (subseq pending 0 (- end boundary))
                                              :finished-p t :trailing-empty-p t)
               t))
      ((and (zerop (length pending)) (plusp length) (= end (1- length))
            (char= (char source end) #\Newline))
       (setf (getf state :renderer) nil)
       (values (termdown:markdown-render-finish renderer) t))
      (t
       (values nil nil)))))

(-> terminal-ui--markdown-advance
    (list integer &key (:state list) (:base-directory pathname)) (values list list list boolean))
(defun terminal-ui--markdown-advance (publication width &key state (base-directory (uiop:getcwd)))
  "Return newly committed rows, speculative rows, reusable state and whether state was reused."
  (let* ((stream-p        (getf publication :stream-p))
         (finished-p      (getf publication :finished-p))
         (source          (getf publication :source))
         (length          (length source))
         (mentions        (getf publication :mentions))
         (previous        (getf state :source ""))
         (previous-length (getf state :source-length (length previous)))
         (reuse-p         (and stream-p (not finished-p)
                               (terminal-ui--markdown-compatible-p
                                state width :mentions mentions :base-directory base-directory)
                               (<= previous-length (length previous) length)
                               (or (getf publication :append-only-p)
                                   (string= previous source :end1 previous-length :end2 previous-length))))
         (renderer        (if reuse-p (getf state :renderer)
                              (terminal-ui--markdown-renderer width :mentions      mentions
                                                                   :base-directory base-directory)))
         (text            (cond
                            (finished-p
                             (string-right-trim '(#\Space #\Tab #\Newline #\Return) source))
                            (reuse-p
                             (subseq source previous-length))
                            (t
                             source))))
    ;; A failed render may have advanced the renderer. Retry from source in that case.
    (setf (getf state :renderer) nil)
    (multiple-value-bind (rows tail pending)
        (termdown:markdown-render-chunk renderer text
                                        :pending          (if reuse-p (getf state :pending) "")
                                        :finished-p       finished-p
                                        :trailing-empty-p (not stream-p))
      (values rows tail
              (when (and stream-p (not finished-p))
                (list :width width :source source :source-length length :mentions mentions
                      :highlighter #'highlight-lines :context (terminal-ui--markdown-context)
                      :base-directory base-directory :renderer renderer :pending pending))
              (not (null reuse-p))))))

(-> terminal-ui--markdown-render
    (list integer &key (:state list) (:base-directory pathname)) (values list list list))
(defun terminal-ui--markdown-render (publication width &key state (base-directory (uiop:getcwd)))
  "Return committed spans, speculative rows and reusable local state at WIDTH."
  (multiple-value-bind (rows tail next reuse-p)
      (terminal-ui--markdown-advance publication width :state state :base-directory base-directory)
    (let ((committed (if reuse-p (append (getf state :rows) rows) rows)))
      (when next
        (setf (getf next :rows) committed))
      (values
       (append (getf publication :header)
               (loop for row in (if (and (getf publication :stream-p) (getf publication :finished-p))
                                    (append committed (list nil)) committed)
                     append (append row (list (terminal-span ':plain (string #\Newline)))))
               (getf publication :footer))
       tail next))))

(defgeneric terminal-ui-stream-markdown (ui identifier &key source header mentions finished-p)
  (:documentation "Publish a semantic Markdown stream under a stable IDENTIFIER at UI's pane width."))

(-> terminal-ui--stream-output (terminal list) (values string string list))
(defun terminal-ui--stream-output (terminal rows)
  "Return streamed ROWS as plain output, styled output, and click regions.

Every row ends on a fresh line and regions index the plain output."
  (let* ((styled-p       (terminal-styled-p terminal))
         (plain-stream   (make-string-output-stream))
         (display-stream (when styled-p (make-string-output-stream)))
         (regions        nil)
         (offset         0))
    (dolist (row rows)
      (let* ((safe-row
               (loop for item in row
                       collect (termdown:item-with-text
                                item (sanitize-text (termdown:item-text item) :single-line-p t))))
             (plain (terminal--spans-text safe-row)))
        (write-string plain plain-stream)
        (write-char #\Newline plain-stream)
        (when display-stream
          (write-string (terminal--render-spans terminal safe-row) display-stream)
          (write-char #\Newline display-stream))
        (when (some #'termdown:widget-p safe-row)
          (dolist (region (termdown:widget-regions safe-row :start offset))
            (push region regions)))
        (incf offset (1+ (length plain)))))
    (let ((plain (get-output-stream-string plain-stream)))
      (values plain
              (if display-stream (get-output-stream-string display-stream) plain)
              (nreverse regions)))))

(defgeneric terminal-ui-stream-update (ui &key rows tail)
  (:documentation
   "Append streamed single-line ROWS to UI's transcript and show TAIL as unfinished."))

(defmethod terminal-ui-stream-update ((ui terminal-ui) &key rows tail)
  "Append streamed single-line ROWS to the transcript and show TAIL as unfinished.

Each row is a styled span list appended once without a separating blank row, so
consecutive updates build one continuous transcript block. TAIL may be text, one
styled row, or styled rows; it replaces the live unfinished content, or NIL
removes it."
  (with-terminal-ui-locked (ui)
    (let ((terminal (terminal-ui-terminal ui)))
      (multiple-value-bind (plain-output display-output regions)
          (terminal-ui--stream-output terminal rows)
        (setf (terminal-ui-stream-tail ui) tail)
        (when (plusp (length display-output))
          (terminal-ui--append-output
           ui plain-output display-output :regions regions))
        (unless (and (terminal-interactive-p terminal)
                     (plusp (length display-output)))
          (terminal-ui--paint-live ui))
        (terminal-flush terminal))))
  ui)

(-> terminal-ui--expire-notice-at (terminal-ui (option real)) boolean)
(defun terminal-ui--expire-notice-at (ui now)
  "Clear UI's notice when monotonic NOW reaches its deadline."
  (if (and now
           (terminal-ui-notice ui)
           (>= now (terminal-ui-notice-deadline ui)))
      (progn
        (setf (terminal-ui-notice ui) nil
              (terminal-ui-notice-deadline ui) nil)
        t)
      nil))

(-> terminal-ui--defer-live-append
    (terminal-ui string string &key (:regions list))
    null)
(defun terminal-ui--defer-live-append (ui text display &key regions)
  "Retain appended plain TEXT, styled DISPLAY, and REGIONS until live output resumes."
  (when (plusp (length text))
    (setf (terminal-ui-deferred-live-appended-regions ui)
          (append (terminal-ui-deferred-live-appended-regions ui)
                  (termdown:shift-regions
                   regions
                   (length (terminal-ui-deferred-live-appended-text ui))))
          (terminal-ui-deferred-live-appended-text ui)
          (concatenate 'string
                       (terminal-ui-deferred-live-appended-text ui)
                       text)))
  (when (plusp (length display))
    (setf (terminal-ui-deferred-live-appended-display ui)
          (concatenate 'string
                       (terminal-ui-deferred-live-appended-display ui)
                       display)))
  nil)

(-> terminal-ui--note-command-paint (terminal-ui list) null)
(defun terminal-ui--note-command-paint (ui activities)
  "Mark ACTIVITIES visible and release painted pending command completions."
  (let ((identifiers
          (mapcar (lambda (activity)
                    (getf activity :id))
                  activities)))
    (setf (terminal-ui-command-unpainted-identifiers ui)
          (remove-if
           (lambda (identifier)
             (member identifier identifiers :test #'string=))
           (terminal-ui-command-unpainted-identifiers ui))
          (terminal-ui-command-pending-completions ui)
          (remove-if
           (lambda (activity)
             (member (getf activity :id) identifiers :test #'string=))
           (terminal-ui-command-pending-completions ui))))
  nil)

(defmethod terminal-ui--present-live
    ((ui terminal-ui) &key status-now (appended-text "") (appended-display "")
                        appended-regions)
  "Present UI live content, atomically preceding it with appended scrollback.

Native scrollback has no mouse reporting, so APPENDED-REGIONS are kept only
while output is deferred and otherwise dropped."
  (if (terminal-ui-live-output-suspended-p ui)
      (terminal-ui--defer-live-append ui appended-text appended-display
                                      :regions appended-regions)
      (let* ((appended-text
               (concatenate 'string
                            (terminal-ui-deferred-live-appended-text ui)
                            appended-text))
             (appended-display
               (concatenate 'string
                            (terminal-ui-deferred-live-appended-display ui)
                            appended-display))
             (status-now
               (or status-now
                   (and (or (terminal-ui--status-row-visible-p ui)
                            (terminal-ui-notice ui))
                        (funcall (terminal-ui-clock-function ui)))))
             (terminal (terminal-ui-terminal ui)))
        (terminal-ui--expire-notice-at ui status-now)
        (setf (terminal-ui-status-rendered-signature ui)
              (and status-now
                   (terminal-ui--animation-signature-at ui status-now)))
        (when (terminal-interactive-p terminal)
          (unless (terminal-ui-theme-defaults-current-p ui)
            (terminal-ui--enter-theme ui))
          (let ((painted-command-activities
                  (terminal-ui--command-visible-activities ui)))
            (multiple-value-bind (text display cursor)
                (terminal-ui--live-content ui status-now)
              (if (plusp (length appended-text))
                  (live-region-append-and-present
                   (terminal-ui-live-region ui)
                   appended-text
                   text
                   :appended-display appended-display
                   :cursor           cursor
                   :display          display)
                  (live-region-present (terminal-ui-live-region ui)
                                       text
                                       :cursor  cursor
                                       :display display)))
            (terminal-ui--note-command-paint
             ui painted-command-activities)
            (setf (terminal-ui-deferred-live-appended-text ui) ""
                  (terminal-ui-deferred-live-appended-display ui) ""
                  (terminal-ui-deferred-live-appended-regions ui) nil)))))
  nil)

(-> terminal-ui--paint-live
    (terminal-ui &optional (option real))
    null)
(defun terminal-ui--paint-live (ui &optional status-now)
  "Present UI's unfinished content below ordinary terminal scrollback."
  (terminal-ui--present-live ui :status-now status-now)
  nil)

(-> terminal-ui--repaint-live (terminal-ui) null)
(defun terminal-ui--repaint-live (ui)
  "Recompose and repaint only UI's bounded live region."
  (terminal-ui--paint-live ui)
  nil)

(-> terminal-ui--finalized-content
    (terminal-ui (or string list) &key (:group t))
    (values string string list))
(defun terminal-ui--finalized-content (ui entry &key group)
  "Return ENTRY as plain text, styled text, and click regions.

GROUP is the producer's spacing identity. NIL denotes a standalone block;
other groups end with one newline. This formatter does not change UI."
  (let* ((terminal (terminal-ui-terminal ui))
         (spans    (if (stringp entry)
                       (list (terminal-span ':plain entry))
                       entry))
         (plain    (terminal--spans-text spans))
         (styled-p (terminal-styled-p terminal))
         (display  (if styled-p (terminal--render-spans terminal spans) plain))
         (regions  (when (some #'termdown:widget-p spans) (termdown:widget-regions spans)))
         (newlines (+ (if (and (plusp (length plain))
                              (char= (char plain (1- (length plain))) #\Newline))
                          0
                          1)
                      (if group 0 1))))
    (if (zerop newlines)
        (values plain display regions)
        (let* ((suffix (make-string newlines :initial-element #\Newline))
               (text   (concatenate 'string plain suffix)))
          (values text
                  (if styled-p (concatenate 'string display suffix) text)
                  regions)))))

(-> terminal-ui-refresh-size
    (terminal-ui (option function))
    boolean)
(defun terminal-ui-refresh-size (ui callback)
  "Apply CALLBACK's pending size when UI's presentation lock is available.

CALLBACK receives UI and is called only after acquiring the lock, so a busy
publisher leaves pending geometry available for the reader's next poll."
  (multiple-value-bind (repainted-p acquired-p)
      (terminal-ui--call-with-lock-if-available
       ui
       (lambda ()
         (let ((size (and callback (funcall callback ui))))
           (cond
             ((null size)
              nil)
             ((typep size '(cons (integer 1) (integer 1)))
              (terminal-ui-resize ui (rest size) :rows (first size))
              t)
             (t
              (error 'terminal-error
                     :message   "A terminal resize callback returned an invalid size."
                     :operation ':resize
                     :cause     nil))))))
    (and acquired-p (not (null repainted-p)))))

(-> terminal-ui-report-job-statuses (terminal-ui list) null)
(defun terminal-ui-report-job-statuses (ui records)
  "Clear any reported job status and report no per-job records.

Autolith reports one root program status. Individual subtasks no longer
reach the terminal, so a finished subtask cannot replace the working
indicator with a completion marker."
  (declare (ignore records))
  (with-terminal-ui-locked (ui)
    (let ((terminal (terminal-ui-terminal ui))
          (set      (terminal-ui-job-status-records ui)))
      (if (terminal-interactive-p terminal)
          (let ((controls (clinedi:program-status-records-update set nil)))
            (when (plusp (length controls))
              (terminal--write terminal controls)
              (terminal-flush terminal)))
          (clinedi:program-status-records-reset set))))
  nil)

(-> terminal-ui-replay-job-statuses (terminal-ui) null)
(defun terminal-ui-replay-job-statuses (ui)
  "Restore working job records after a semantic prompt expires active records."
  (with-terminal-ui-locked (ui)
    (let ((terminal (terminal-ui-terminal ui)))
      (when (terminal-interactive-p terminal)
        (let ((controls (clinedi:program-status-records-replay
                         (terminal-ui-job-status-records ui))))
          (when (plusp (length controls))
            (terminal--write terminal controls)
            (terminal-flush terminal))))))
  nil)

(defgeneric terminal-ui-report-program-status (ui state &key kind)
  (:documentation
   "Report the root program STATE, and the KIND of a blocked one, to UI's terminal."))

(defmethod terminal-ui-report-program-status ((ui terminal-ui) state &key kind)
  "Publish root status with the title UI's installed title function returns."
  (with-terminal-ui-locked (ui)
    (setf (terminal-ui-program-status ui) (list state kind))
    (when (terminal-interactive-p (terminal-ui-terminal ui))
      (let ((title (let ((function (terminal-ui-program-status-title-function ui)))
                     (and function (funcall function)))))
        (terminal--write (terminal-ui-terminal ui)
                         (terminal--program-status-sequence
                          state :kind kind :title title))
        (terminal-flush (terminal-ui-terminal ui)))))
  nil)

(-> terminal-ui-call-with-blocked-status (terminal-ui keyword function) t)
(defun terminal-ui-call-with-blocked-status (ui kind function)
  "Call FUNCTION at an input boundary, restoring UI's previous status on exit."
  (let ((previous (with-terminal-ui-locked (ui)
                    (copy-list (terminal-ui-program-status ui)))))
    (unwind-protect
         (progn
           (terminal-ui-report-program-status ui ':blocked :kind kind)
           (funcall function))
      (terminal-ui-report-program-status ui (first previous) :kind (second previous)))))

(-> terminal-ui--picker-session
    (list &key (:search-p boolean) (:search-key function) (:visible-count (integer 1)) (:initial-value t))
    clinedi:selection-session)
(defun terminal-ui--picker-session (items &key search-p (search-key #'terminal-ui--picker-default-search-text)
                                          (visible-count *terminal-ui-visible-completions*) initial-value)
  "Create a Clinedi session for a picker with stable choice identifiers."
  (clinedi:make-selection-session
   :items         items
   :identity-key  (lambda (item) (or (getf item :value) (getf item :name)))
   :identity-test #'string=
   :search-key    (lambda (entry)
                    (let ((text (funcall search-key entry)))
                      (unless (stringp text)
                        (error 'terminal-error :message   "A picker search key must return a string."
                                               :operation ':select
                                               :cause     nil))
                      text))
   :search-p      search-p
   :query-limit   *terminal-ui-picker-search-character-limit*
   :visible-count visible-count
   :initial-id    initial-value))

(-> terminal-ui--picker-query (string t) string)
(defun terminal-ui--picker-query (query event)
  "Apply EVENT to QUERY through Clinedi without filtering remote candidates."
  (let ((session (terminal-ui--picker-session nil :search-p t)))
    (setf (clinedi:selection-session-query session) query)
    (clinedi:selection-session-handle-event session event)
    (clinedi:selection-session-query session)))

(defparameter *terminal-ui-picker-search-hint* "type searches, backspace edits, enter selects, esc cancels"
  "Default hint for a searchable picker.")

(-> terminal-ui--show-picker
    (terminal-ui clinedi:selection-session &key (:title string) (:hint (or string list))
     (:visible-count (integer 1)) (:match-count (option integer))) null)
(defun terminal-ui--show-picker (ui session &key title hint (visible-count *terminal-ui-visible-completions*) match-count)
  "Show SESSION in the composer. Reserve one row for the transcript in fullscreen mode."
  (let* ((selector (clinedi:selection-session-selector session))
         (count    (if (terminal-ui-fullscreen-p ui)
                       (min visible-count (max 1 (- (terminal-rows (terminal-ui-terminal ui)) 4)))
                       visible-count)))
    (unless (= count (selector-visible-count selector))
      (reinitialize-instance selector :visible-count count))
    (setf (terminal-ui-selector ui) selector
          (terminal-ui-selector-title ui)
          (terminal-ui--picker-search-title title (clinedi:selection-session-query session)
                                            (or match-count (length (selector-items selector))))
          (terminal-ui-selector-hint ui) hint))
  nil)

(-> terminal-ui--hide-picker (terminal-ui) null)
(defun terminal-ui--hide-picker (ui)
  "Restore the composer after a picker."
  (setf (terminal-ui-selector ui) nil
        (terminal-ui-selector-title ui) nil
        (terminal-ui-selector-hint ui) nil))

(defgeneric terminal-ui-select (ui &key title items hint visible-count initial-name initial-value search-p search-key
                                resize-callback on-event poll-interval status-kind external-event-function)
  (:documentation
   "Let the user choose one of ITEMS in UI's modal picker and return its value, or NIL."))

(defmethod terminal-ui-select
    ((ui terminal-ui) &key (title "select") items hint
          (visible-count *terminal-ui-visible-completions*)
          initial-name initial-value search-p
          (search-key #'terminal-ui--picker-default-search-text)
          resize-callback on-event
          (poll-interval *terminal-ui-picker-poll-interval*) (status-kind ':question)
          external-event-function)
  "Select an application entry through Clinedi's filtered modal session.

Entries carry :NAME and optionally a distinct :VALUE, a keyword for a fixed
choice. Return the chosen entry's value, or its name without one. ON-EVENT receives
(EVENT SELECTOR) and may return NIL, :CONTINUE, (:ACCEPT VALUE), (:CANCEL),
or (:REPLACE TITLE ITEMS [HINT [VALUE]]). EXTERNAL-EVENT-FUNCTION, polled
with the terminal, returns an event from outside it, such as a client's
answer, or NIL; such an event reaches ON-EVENT before terminal input.
Filtering, stable selection, readiness polling, resize coordination and
lifecycle cleanup belong to Clinedi. HINT accepts text or styled spans."
  (unless (and items (every #'terminal-completion-p items)
               (terminal-interactive-p (terminal-ui-terminal ui)))
    (return-from terminal-ui-select nil))
  (labels ((value (item) (or (getf item :value) (getf item :name))))
    (let* ((session
             (terminal-ui--picker-session
              items :search-p      search-p
                    :search-key    search-key
                    :visible-count visible-count
                    :initial-value (or initial-value
                                       (value (find initial-name items :key  (lambda (item) (getf item :name))
                                                                       :test #'equal)))))
           (base-title   title)
           (current-hint (or hint (and search-p *terminal-ui-picker-search-hint*))))
      (labels ((publish ()
                 (terminal-ui--show-picker ui session :title base-title :hint current-hint :visible-count visible-count))

               (handle-custom (event selector)
                 (let ((action (and on-event (funcall on-event event selector))))
                   (cond
                     ((and (consp action) (eq (first action) ':replace))
                      (destructuring-bind
                          (next-title next-items &optional (next-hint nil hint-p)
                                                   (next-value nil value-p))
                          (rest action)
                        (unless (every #'terminal-completion-p next-items)
                          (return-from terminal-ui-select nil))
                        (setf base-title next-title)
                        (when hint-p (setf current-hint next-hint))
                        ;; Without an explicit VALUE, Clinedi keeps the current
                        ;; selection; an explicit NIL would reset it to the top.
                        (apply #'clinedi:selection-session-replace-items
                               session next-items
                               (and value-p (list :selected-id next-value)))
                        (publish))
                      ':continue)
                     ((or (null action) (eq action ':continue)
                          (and (consp action)
                               (member (first action) '(:accept :cancel))))
                      action)
                     (t
                      (error 'terminal-error
                             :message "ON-EVENT returned an unsupported picker action."
                             :operation ':select :cause nil))))))
        (let ((selected
                (terminal-ui-call-with-exclusive-input
                 ui
                 (lambda ()
                   (clinedi:run-selection-session
                    session
                    :read-event     (lambda ()
                                      (or (and external-event-function
                                               (funcall external-event-function))
                                          (terminal-read-event (terminal-ui-terminal ui))))
                    :input-ready-p  (lambda ()
                                      (or (and external-event-function
                                               (not (null (funcall external-event-function))))
                                          (terminal-input-ready-p (terminal-ui-terminal ui))))
                    :poll-interval  poll-interval
                    :call-with-lock (lambda (function)
                                      (with-terminal-ui-locked (ui) (funcall function)))
                    :refresh        (lambda () (publish) (terminal-ui-refresh-size ui resize-callback))
                    :paint          (lambda () (publish) (terminal-ui--repaint-live ui))
                    :on-open #'publish :on-event #'handle-custom
                    :on-close       (lambda ()
                                      (terminal-ui--hide-picker ui)
                                      (terminal-ui--repaint-live ui))))
                 :status-kind status-kind)))
          (if (stringp selected) selected (value selected)))))))


;;; Semantic prompt blocks

(defgeneric terminal-ui-open-prompt-block (ui)
  (:documentation
   "Open a semantic prompt block in UI's terminal."))

(defmethod terminal-ui-open-prompt-block ((ui terminal-ui))
  "Emit semantic prompt boundaries and restore independent active job reports."
  (with-terminal-ui-locked (ui)
    (let ((terminal (terminal-ui-terminal ui)))
      (when (and (terminal-ui-started-p ui)
                 (terminal-ui-fullscreen-p ui)
                 (terminal-interactive-p terminal)
                 (not (fullscreen-terminal-ui-active-p ui)))
        ;; Re-enter after a detached foreground releases the alternate buffer.
        (terminal-ui-fullscreen-enter ui)
        (terminal-ui--paint-live ui))
      (when (and (terminal-ui-started-p ui)
                 (terminal-interactive-p terminal)
                 (not (terminal-ui-fullscreen-p ui))
                 (eq (terminal-ui-prompt-marker-state ui) ':closed))
        (live-region-suspend (terminal-ui-live-region ui))
        (terminal-write-prompt-marker terminal ':prompt-start)
        (terminal-ui-replay-job-statuses ui)
        (setf (terminal-ui-prompt-marker-state ui) ':prompt)
        (terminal-ui--paint-live ui)
        (terminal-write-prompt-marker terminal ':input-start)
        (setf (terminal-ui-prompt-marker-state ui) ':input)
        t))))

(defgeneric terminal-ui-start-prompt-execution (ui)
  (:documentation
   "Mark the start of execution for UI's current prompt block."))

(defmethod terminal-ui-start-prompt-execution ((ui terminal-ui))
  "Emit one execution-start boundary for UI's current input block."
  (with-terminal-ui-locked (ui)
    (let ((terminal (terminal-ui-terminal ui)))
      (when (and (terminal-ui-started-p ui)
                 (terminal-interactive-p terminal)
                 (or (eq (terminal-ui-prompt-marker-state ui) ':input)
                     (and (terminal-ui-fullscreen-p ui)
                          (eq (terminal-ui-prompt-marker-state ui) ':closed))))
        (terminal-ui-report-program-status ui ':working)
        (unless (terminal-ui-fullscreen-p ui)
          (terminal-write-prompt-marker terminal ':execution-start))
        (setf (terminal-ui-prompt-marker-state ui) ':executing)
        t))))

(defgeneric terminal-ui-finish-prompt-block (ui &optional status)
  (:documentation
   "Close UI's executing prompt block with STATUS."))

(defmethod terminal-ui-finish-prompt-block ((ui terminal-ui) &optional (status 0))
  "Emit one completion boundary with STATUS for UI's executing prompt block."
  (with-terminal-ui-locked (ui)
    (let ((terminal (terminal-ui-terminal ui)))
      (when (and (terminal-ui-started-p ui)
                 (terminal-interactive-p terminal)
                 (or (eq (terminal-ui-prompt-marker-state ui) ':executing)
                     (member (first (terminal-ui-program-status ui)) '(:working :blocked))))
        (terminal-ui-report-program-status
         ui (terminal--program-status-outcome status))
        (when (and (not (terminal-ui-fullscreen-p ui))
                   (eq (terminal-ui-prompt-marker-state ui) ':executing))
          (terminal-write-prompt-marker terminal ':command-finished
                                        (if (= status 130) 1 status)))
        (setf (terminal-ui-prompt-marker-state ui) ':closed)
        t))))


;;;; -- Public UI Lifecycle and Events --

(-> terminal-ui--enter-theme (terminal-ui) null)
(defun terminal-ui--enter-theme (ui)
  "Apply the installed theme's defaults, retaining ownership across failed writes."
  (let* ((terminal (terminal-ui-terminal ui))
         (previous (terminal-ui-default-color-theme ui))
         (theme    *terminal-theme*))
    (setf (terminal-ui-theme-defaults-current-p ui) nil)
    (when (and (terminal-interactive-p terminal) (terminal-styled-p terminal))
      ;; A partial transition can leave either palette's defaults imposed.
      (setf (terminal-ui-default-color-theme ui)
            (make-terminal-theme
             :name       ':pending-defaults
             :foreground (or (terminal-theme-foreground theme)
                             (and previous (terminal-theme-foreground previous)))
             :background (or (terminal-theme-background theme)
                             (and previous (terminal-theme-background previous)))))
      (let ((controls (concatenate 'string
                                   (if previous (terminal-theme-leave-sequence previous) "")
                                   (terminal-theme-enter-sequence theme))))
        (when (plusp (length controls))
          (terminal--write terminal controls)
          (terminal-flush terminal)))
      (setf (terminal-ui-default-color-theme ui) theme
            (terminal-ui-theme-defaults-current-p ui) t)))
  nil)

(-> terminal-ui--leave-theme (terminal-ui) null)
(defun terminal-ui--leave-theme (ui)
  "Restore the terminal defaults owned by UI, retaining ownership on failure."
  (setf (terminal-ui-theme-defaults-current-p ui) nil)
  (let ((theme (terminal-ui-default-color-theme ui)))
    (when theme
      (let ((controls (terminal-theme-leave-sequence theme)))
        (when (plusp (length controls))
          (terminal--write (terminal-ui-terminal ui) controls)
          (terminal-flush (terminal-ui-terminal ui))))
      (setf (terminal-ui-default-color-theme ui) nil)))
  nil)

(defgeneric terminal-ui-set-theme (ui name)
  (:documentation
   "Install the color theme NAME in UI."))

(defmethod terminal-ui-set-theme ((ui terminal-ui) name)
  "Install NAME and redraw UI's live content without rewriting committed scrollback.

The caller persists the setting first. A failed terminal write leaves the new
logical theme installed and the physical frame invalid for the next repaint."
  (with-terminal-ui-locked (ui)
    (terminal-theme-install name)
    (setf (terminal-ui-prompt-render-cache ui) nil
          (terminal-ui-theme-defaults-current-p ui) nil)
    (when (terminal-ui-fullscreen-p ui)
      (terminal-ui-fullscreen-invalidate ui))
    (when (terminal-ui-started-p ui)
      (terminal-ui--enter-theme ui)
      (terminal-ui--paint-live ui)))
  nil)

(defgeneric terminal-ui-set-window-title (ui title)
  (:documentation "Name the window of UI's terminal TITLE and return true when a terminal took it."))

(defmethod terminal-ui-set-window-title ((ui terminal-ui) title)
  "Write TITLE to UI's own terminal."
  (terminal-write-window-title (terminal-ui-terminal ui) title))

(-> terminal-ui-start (terminal-ui) terminal-ui)
(defun terminal-ui-start (ui)
  "Start UI's transport and selected presentation mode."
  (with-terminal-ui-locked (ui)
    (unless (terminal-ui-started-p ui)
      (terminal-start (terminal-ui-terminal ui))
      (setf (terminal-ui-started-p ui) t)
      (terminal-ui-report-program-status
       ui (first (terminal-ui-program-status ui))
       :kind (second (terminal-ui-program-status ui)))
      (if (terminal-ui-fullscreen-p ui)
          (terminal-ui-fullscreen-enter ui)
          (terminal-ui--enter-theme ui))
      (terminal-ui--paint-live ui)))
  ui)

(-> terminal-ui-stop (terminal-ui) terminal-ui)
(defun terminal-ui-stop (ui)
  "Erase UI's unfinished rows and restore its terminal even after partial startup."
  (with-terminal-ui-locked (ui)
    (unwind-protect
         (when (terminal-ui-started-p ui)
           (when (or (eq (first (terminal-ui-program-status ui)) ':working)
                     (and (eq (first (terminal-ui-program-status ui)) ':blocked)
                          (not (eq (second (terminal-ui-program-status ui)) ':auth))))
             (terminal-ui-report-program-status ui ':error))
           (when (and (not (terminal-ui-fullscreen-p ui))
                      (eq (terminal-ui-prompt-marker-state ui) ':executing))
             (terminal-write-prompt-marker
              (terminal-ui-terminal ui) ':command-finished 1))
           (unless (terminal-ui-fullscreen-p ui)
             (live-region-dismiss (terminal-ui-live-region ui))))
      (setf (terminal-ui-started-p ui) nil
            (terminal-ui-prompt-marker-state ui) ':closed
            (terminal-ui-notice ui) nil
            (terminal-ui-notice-deadline ui) nil
            (terminal-ui-live-output-suspended-p ui) nil)
      (unwind-protect
           (if (terminal-ui-fullscreen-p ui)
               (terminal-ui-fullscreen-leave ui)
               (terminal-ui--leave-theme ui))
        (terminal-stop (terminal-ui-terminal ui)))))
  ui)

(defmacro with-terminal-ui ((variable ui-form) &body body)
  "Bind VARIABLE to UI-FORM, run BODY, and always restore its terminal state."
  `(let ((,variable ,ui-form))
     (unwind-protect
          (progn
            (terminal-ui-start ,variable)
            (locally
                ,@body))
       (terminal-ui-stop ,variable))))

(defmethod terminal-ui--note-finalized-output ((ui terminal-ui) identifiers)
  "Native scrollback is never evicted, so nothing is associated."
  (declare (ignore identifiers))
  nil)

(-> terminal-ui--finalized-p (terminal-ui t) boolean)
(defun terminal-ui--finalized-p (ui identifier)
  "Return true when UI recently emitted finalized IDENTIFIER."
  (nth-value 1 (gethash identifier (terminal-ui-finalized-identifiers ui))))

(-> terminal-ui--remember-finalized
    (terminal-ui list &key (:note-output-p boolean)) null)
(defun terminal-ui--remember-finalized (ui identifiers &key (note-output-p t))
  "Remember finalized IDENTIFIERS, optionally tagging the newest output chunk."
  (let ((table (terminal-ui-finalized-identifiers ui))
        (order (terminal-ui-finalized-order ui)))
    (dolist (identifier identifiers)
      (let ((stamp (incf (terminal-ui-finalized-stamp ui))))
        (setf (gethash identifier table) stamp)
        (loop for (old . old-stamp) across (or (nth-value 1 (deque-push-back order (cons identifier stamp)))
                                               #())
              ;; A later emission of the same identifier keeps it remembered.
              when (eql (gethash old table) old-stamp)
                do (remhash old table))))
    (when note-output-p
      (terminal-ui--note-finalized-output ui identifiers)))
  nil)

(-> terminal-ui--forget-finalized (terminal-ui t) null)
(defun terminal-ui--forget-finalized (ui identifier)
  "Forget finalized IDENTIFIER so UI may present it again."
  (remhash identifier (terminal-ui-finalized-identifiers ui))
  nil)

(-> terminal-ui--clear-finalized (terminal-ui) null)
(defun terminal-ui--clear-finalized (ui)
  "Forget every finalized identifier UI remembers."
  (clrhash (terminal-ui-finalized-identifiers ui))
  (deque-clear (terminal-ui-finalized-order ui))
  nil)

(defgeneric terminal-ui-mark-finalized (ui identifier)
  (:documentation
   "Count IDENTIFIER as shown by UI's newest transcript output.

Return true only the first time."))

(defmethod terminal-ui-mark-finalized ((ui terminal-ui) identifier)
  "Remember finalized IDENTIFIER and return true only on its first occurrence."
  (with-terminal-ui-locked (ui)
    (block nil
      (when (terminal-ui--finalized-p ui identifier)
        (return nil))
      (terminal-ui--remember-finalized ui (list identifier))
      t)))

(defmethod terminal-ui--append-output :around
    ((ui terminal-ui) text display &key regions compact-first-group compact-last-group)
  "Separate groups at committed output boundaries.

An annotation attaches to the entry above it and inherits its group, and a
multi-row call is always set off from whatever else follows it."
  (if (zerop (length text))
      (call-next-method)
      (let* ((previous    (terminal-ui-compact-tail-group ui))
             (gap-p       (terminal-ui--separated-p previous compact-first-group))
             (prefix      (if gap-p (string #\Newline) ""))
             (completed-p nil))
        (setf (terminal-ui-compact-tail-group ui)
              (if (eq compact-last-group ':attached) previous compact-last-group))
        (unwind-protect
             (prog1
                 (call-next-method
                  ui (concatenate 'string prefix text)
                  (concatenate 'string prefix display)
                  :regions             (termdown:shift-regions regions (length prefix))
                  :compact-first-group compact-first-group
                  :compact-last-group  compact-last-group)
               (setf completed-p t))
          (unless completed-p
            (setf (terminal-ui-compact-tail-group ui) previous))))))

(defmethod terminal-ui--append-output
    ((ui terminal-ui) text display &key regions compact-first-group compact-last-group)
  "Append output to native scrollback, deferring it during direct terminal I/O.

REGIONS only matter to the fullscreen viewport, which owns mouse reporting."
  (declare (ignore compact-first-group compact-last-group))
  (if (terminal-interactive-p (terminal-ui-terminal ui))
      (terminal-ui--present-live ui :appended-text text :appended-display display
                                  :appended-regions regions)
      (progn
        (clinedi:terminal-write-text (terminal-ui-terminal ui) display)
        (terminal-flush (terminal-ui-terminal ui))))
  nil)

(-> terminal-ui--separated-p
    ((or null (member :success :call :stream :attached :lisp-result) string)
     (or null (member :success :call :stream :attached :lisp-result) string))
    boolean)
(defun terminal-ui--separated-p (previous next)
  "Return true when a blank row belongs between groups PREVIOUS and NEXT."
  (and previous
       (not (eq next ':attached))
       (or (member previous '(:call :stream))
           (not (equal previous next)))
       t))

(defmethod terminal-ui-set-epilogue ((ui terminal-ui) entry)
  "Append ENTRY to native scrollback, where it outlives the UI."
  (with-terminal-ui-locked (ui)
    (multiple-value-bind (text display)
        (terminal-ui--finalized-content ui entry)
      (terminal-ui--append-output ui text display)))
  nil)

(defgeneric terminal-ui-append-finalized (ui identifier entry &key group)
  (:documentation
   "Append ENTRY to UI's transcript once for IDENTIFIER, using its producer's spacing GROUP.

Return true when the entry was appended and NIL when IDENTIFIER was already shown."))

(defmethod terminal-ui-append-finalized ((ui terminal-ui) identifier entry &key group)
  "Append ENTRY once for IDENTIFIER, using its producer's spacing GROUP."
  (with-terminal-ui-locked (ui)
    (block nil
      (when (terminal-ui--finalized-p ui identifier)
        (return nil))
      (handler-case
          (multiple-value-bind (text display regions)
              (terminal-ui--finalized-content ui entry :group group)
            (terminal-ui--append-output
             ui text display :regions regions
             :compact-first-group group :compact-last-group group)
            (terminal-ui--remember-finalized ui (list identifier)))
        (error (condition)
          (terminal-ui--forget-finalized ui identifier)
          (error condition)))
      t)))

(-> terminal-ui-append-finalized-batch (terminal-ui list) (integer 0))
(defun terminal-ui-append-finalized-batch (ui entries)
  "Append (IDENTIFIER ENTRY [METADATA]) records with one terminal-region update."
  (with-terminal-ui-locked (ui)
    (let ((pending        nil)
          (seen           (make-hash-table :test #'equal))
          (previous-group nil))
      (dolist (pair entries)
        (destructuring-bind (identifier entry &optional metadata) pair
          (unless (or (terminal-ui--finalized-p ui identifier)
                      (gethash identifier seen))
            (multiple-value-bind (text display regions)
                (terminal-ui--finalized-content ui entry :group (getf metadata :group))
              (let ((group (getf metadata :group)))
                (when (and pending (terminal-ui--separated-p previous-group group))
                  (setf text (concatenate 'string (string #\Newline) text)
                        display (concatenate 'string (string #\Newline) display)
                        regions (termdown:shift-regions regions 1)))
                ;; Only the batch's first entry meets the transcript's own tail
                ;; in TERMINAL-UI--APPEND-OUTPUT, so a later annotation takes
                ;; the group of the call it follows.
                (push (list identifier text display regions
                            (if (and pending (eq group ':attached)) previous-group group))
                      pending)
                (unless (and pending (eq group ':attached))
                  (setf previous-group group))
                (setf (gethash identifier seen) t))))))
      (setf pending (nreverse pending))
      (when pending
        (let ((text-stream    (make-string-output-stream))
              (display-stream (make-string-output-stream))
              (regions        nil)
              (offset         0))
          (dolist (entry pending)
            (destructuring-bind (identifier text display entry-regions group) entry
              (declare (ignore identifier group))
              (write-string text text-stream)
              (write-string display display-stream)
              (setf regions
                    (append regions
                            (termdown:shift-regions entry-regions offset)))
              (incf offset (length text))))
          (let ((text    (get-output-stream-string text-stream))
                (display (get-output-stream-string display-stream)))
            (handler-case
                (progn
                  (terminal-ui--append-output
                   ui text display :regions regions
                   :compact-first-group     (fifth (first pending))
                   :compact-last-group      (fifth (first (last pending))))
                  (terminal-ui--remember-finalized ui (mapcar #'first pending)))
              (error (condition)
                (dolist (entry pending)
                  (terminal-ui--forget-finalized ui (first entry)))
                (error condition))))))
      (length pending))))

(defgeneric terminal-ui-present-records (ui presentations)
  (:documentation
   "Present ordered (IDENTIFIER ENTRY METADATA) transcript records.

METADATA carries :ENTRY-KIND and :GROUP plus optional lifecycle fields.
A NIL group denotes a standalone block; equal compact groups share rows.
ENTRY may be NIL for records hidden by compact presentation.
Return the number of records emitted or used."))

(defmethod terminal-ui-present-records ((ui terminal-ui) presentations)
  "Append visible presentation records through the ordinary finalized path."
  (terminal-ui-append-finalized-batch
   ui
   (loop for presentation in presentations
         for entry = (second presentation)
         when entry
           collect presentation)))

(defmethod terminal-ui-preview-rows :around ((ui terminal-ui))
  "Return current transient rows under the presentation lock."
  (with-terminal-ui-locked (ui)
    (if-let ((function (terminal-ui-preview-function ui)))
      (funcall function)
      (call-next-method))))

(defmethod (setf terminal-ui-preview-rows) :around (rows (ui terminal-ui))
  "Replace transient ROWS and release any deferred layout function."
  (with-terminal-ui-locked (ui)
    (prog1 (call-next-method rows ui)
      (setf (terminal-ui-preview-function ui) nil))))

(defgeneric terminal-ui-set-preview-rows (ui rows)
  (:documentation
   "Replace UI's transient styled ROWS shown above the composer."))

(defmethod terminal-ui-set-preview-rows ((ui terminal-ui) rows)
  "Replace UI's transient styled ROWS and repaint only the live region."
  (unless (every #'terminal-styled-text-p rows)
    (error 'terminal-error
           :message   "Every terminal preview row must contain styled spans."
           :operation ':set-preview
           :cause     nil))
  (with-terminal-ui-locked (ui)
    (when (or (terminal-ui-preview-function ui) (not (equal rows (terminal-ui-preview-rows ui))))
      (setf (terminal-ui-preview-rows ui) rows)
      (terminal-ui--paint-live ui)))
  ui)

(defgeneric terminal-ui-set-notice (ui notice &key duration-seconds)
  (:documentation
   "Show NOTICE transiently on UI for DURATION-SECONDS, or clear it with NIL."))

(defmethod terminal-ui-set-notice ((ui terminal-ui) notice &key duration-seconds)
  "Show NOTICE transiently for DURATION-SECONDS when UI is immediately available.

A contended presentation lock drops the notice rather than delaying emergency
terminal input or displaying a lifetime longer than the force-exit window. The
second value reports whether UI applied this update, so a caller that must be
seen can offer the notice again."
  (let ((safe-notice (and notice
                          (format nil "· ~A" (sanitize-text notice :single-line-p t))))
        (applied-p   nil))
    (when (and safe-notice
               (or (null duration-seconds)
                   (not (plusp duration-seconds))))
      (error 'terminal-error
             :message   "A terminal notice requires a positive duration."
             :operation ':set-notice
             :cause     nil))
    (setf applied-p
          (nth-value
           1
           (terminal-ui--call-with-lock-if-available
            ui
            (lambda ()
              (cond
                (safe-notice
                 (let ((now (funcall (terminal-ui-clock-function ui))))
                   (setf (terminal-ui-notice ui) safe-notice
                         (terminal-ui-notice-deadline ui) (+ now duration-seconds))
                   (terminal-ui--paint-live ui now)))
                ((terminal-ui-notice ui)
                 (setf (terminal-ui-notice ui) nil
                       (terminal-ui-notice-deadline ui) nil)
                 (terminal-ui--paint-live ui)))))))
    (values ui applied-p)))

(defgeneric terminal-ui-set-context-usage (ui &key used window compaction-limit estimated-p)
  (:documentation
   "Set UI's context usage, window, compaction limit, and its measurement provenance."))

(defmethod terminal-ui-set-context-usage ((ui terminal-ui) &key used window compaction-limit
                                           (estimated-p nil))
  "Set context usage, window, compaction limit, and its measurement provenance."
  (unless (or (null used) (null window) (null compaction-limit)
              (<= compaction-limit window))
    (error 'terminal-error
           :message   "The context compaction limit cannot exceed its window."
           :operation ':set-context-usage
           :cause     nil))
  (with-terminal-ui-locked (ui)
    (unless (equal (list used estimated-p window compaction-limit)
                   (list (terminal-ui-context-used ui)
                         (terminal-ui-context-estimated-p ui)
                         (terminal-ui-context-window ui)
                         (terminal-ui-context-compaction-limit ui)))
      (setf (terminal-ui-context-used ui) used
            (terminal-ui-context-estimated-p ui) estimated-p
            (terminal-ui-context-window ui) window
            (terminal-ui-context-compaction-limit ui) compaction-limit)
      (when (terminal-ui-started-p ui)
        (terminal-ui--paint-live ui))))
  ui)

(defgeneric terminal-ui-set-compacting (ui compacting-p)
  (:documentation
   "Begin or clear UI's animated indeterminate compaction indicator."))

(defmethod terminal-ui-set-compacting ((ui terminal-ui) compacting-p)
  "Begin or clear UI's animated indeterminate compaction indicator."
  (with-terminal-ui-locked (ui)
    (unless (eq compacting-p (terminal-ui-compacting-p ui))
      (cond
        (compacting-p
         (let ((now (funcall (terminal-ui-clock-function ui))))
           (setf (terminal-ui-compacting-p ui) t
                 (terminal-ui-compaction-started-at ui) now)
           (terminal-ui--paint-live ui now)))
        (t
         (setf (terminal-ui-compacting-p ui) nil
               (terminal-ui-compaction-started-at ui) nil)
         (terminal-ui--paint-live ui)))))
  ui)

(defgeneric terminal-ui-set-annealing-progress (ui progress)
  (:documentation
   "Replace UI's shared annealing progress and request a modeline repaint."))

(defmethod terminal-ui-set-annealing-progress ((ui terminal-ui) progress)
  "Replace UI's shared annealing progress and request a modeline repaint."
  (with-terminal-ui-locked (ui)
    (unless (equal progress (terminal-ui-annealing-snapshot ui))
      (setf (terminal-ui-annealing-snapshot ui) (and progress (copy-list progress)))
      (when (terminal-ui-started-p ui)
        (terminal-ui--paint-live ui))))
  ui)

(defgeneric terminal-ui-set-idle-status-details (ui details)
  (:documentation
   "Set UI's static session details shown on the idle modeline."))

(defmethod terminal-ui-set-idle-status-details ((ui terminal-ui) details)
  "Set UI's static session details shown on the idle modeline."
  (unless (terminal-styled-text-p details)
    (error 'terminal-error
           :message   "Terminal idle status details must contain styled spans."
           :operation ':set-idle-status-details
           :cause     nil))
  (with-terminal-ui-locked (ui)
    (unless (equal details (terminal-ui-idle-status-details ui))
      (setf (terminal-ui-idle-status-details ui) details)
      (terminal-ui--paint-live ui)))
  ui)

(defgeneric terminal-ui-set-status (ui status &key details worked-seconds elapsed-ms)
  (:documentation
   "Begin or clear UI's timed STATUS activity and animated modeline."))

(defmethod terminal-ui-set-status ((ui terminal-ui) status &key details worked-seconds (elapsed-ms 0))
  "Begin or clear UI's timed STATUS activity and animated modeline.

WORKED-SECONDS carries the conversation's accumulated working time at the
start of the activity; the live paint adds the running elapsed seconds."
  (unless (terminal-styled-text-p details)
    (error 'terminal-error
           :message   "Terminal status details must contain styled spans."
           :operation ':set-status
           :cause     nil))
  (with-terminal-ui-locked (ui)
    (let ((safe-status (and status
                            (sanitize-text status :single-line-p t))))
      (cond
        (safe-status
         (let ((now (funcall (terminal-ui-clock-function ui))))
           (setf (terminal-ui-status ui) safe-status
                 (terminal-ui-status-details ui) details
                 (terminal-ui-status-started-at ui) (- now (/ elapsed-ms 1000))
                 (terminal-ui-status-progress-at ui) now
                 (terminal-ui-status-worked-seconds ui) worked-seconds)
           (terminal-ui--paint-live ui now)))
        ((terminal-ui-status ui)
         (setf (terminal-ui-status ui) nil
               (terminal-ui-status-details ui) nil
               (terminal-ui-status-started-at ui) nil
               (terminal-ui-status-progress-at ui) nil
               (terminal-ui-status-worked-seconds ui) nil
               (terminal-ui-status-rendered-signature ui) nil)
         (terminal-ui--paint-live ui)))))
  ui)

(defgeneric terminal-ui--note-judgments (ui)
  (:documentation "Act on a change of UI's permission evaluations in flight, under its lock."))

(defmethod terminal-ui--note-judgments ((ui terminal-ui))
  "Repaint the live rows that show the evaluations."
  (terminal-ui--paint-live ui)
  nil)

(-> terminal-ui-set-route-judgments (terminal-ui list) null)
(defun terminal-ui-set-route-judgments (ui rows)
  "Replace the private route judgments in UI with ROWS. Keep local judgment scopes.

Use the elapsed milliseconds to initialize the local clock for each new ID.
Reuse that clock until the ID disappears."
  (with-terminal-ui-locked (ui)
    (let* ((current (terminal-ui-judgments ui))
           (now     (funcall (terminal-ui-clock-function ui)))
           (route   (loop for row in rows
                          for id = (getf row :id)
                          for label = (text-cell-prefix
                                       (sanitize-text (getf row :label) :single-line-p t) 48)
                          for old = (find id current :test #'equal
                                                     :key  (lambda (item) (getf item :route-id)))
                          collect (list :route-id id :label label
                                        :started-at (if old
                                                        (getf old :started-at)
                                                        (- now (/ (getf row :elapsed-ms) 1000))))))
           (next    (append (remove-if (lambda (item) (getf item :route-id)) current) route)))
      (unless (equal next current)
        (setf (terminal-ui-judgments ui) next)
        (terminal-ui--note-judgments ui))))
  nil)

(-> terminal-ui-call-with-judgment ((option terminal-ui) string function) (values &rest t))
(defun terminal-ui-call-with-judgment (ui label function)
  "Show permission judging of LABEL while calling FUNCTION, returning all its values.

Each scope removes only its own state on every unwind. Other activities and
concurrent judgments retain their independent ownership and clocks."
  (let ((judgment (list :label      (text-cell-prefix (sanitize-text label :single-line-p t) 48)
                        :started-at (and ui (funcall (terminal-ui-clock-function ui))))))
    (unwind-protect
         (progn
           (when ui
             (with-terminal-ui-locked (ui)
               (push judgment (terminal-ui-judgments ui))
               (terminal-ui--note-judgments ui)))
           (funcall function))
      (when ui
        (with-terminal-ui-locked (ui)
          (setf (terminal-ui-judgments ui) (remove judgment (terminal-ui-judgments ui) :test #'eq))
          (terminal-ui--note-judgments ui))))))

(defgeneric terminal-ui-set-local-activity (ui activity)
  (:documentation
   "Show or clear explicit local Lisp ACTIVITY below UI's animated status row."))

(defmethod terminal-ui-set-local-activity ((ui terminal-ui) activity)
  "Show or clear explicit local Lisp ACTIVITY below UI's animated status row."
  (with-terminal-ui-locked (ui)
    (let ((safe-activity
            (and activity (sanitize-text activity :single-line-p t))))
      (cond
        ((and safe-activity
              (not (equal safe-activity (terminal-ui-local-activity ui))))
         (let ((now (funcall (terminal-ui-clock-function ui))))
           (setf (terminal-ui-local-activity ui) safe-activity
                 (terminal-ui-local-activity-started-at ui) now)
           (terminal-ui--paint-live ui now)))
        ((and (null safe-activity) (terminal-ui-local-activity ui))
         (setf (terminal-ui-local-activity ui) nil
               (terminal-ui-local-activity-started-at ui) nil)
         (terminal-ui--paint-live ui)))))
  ui)

(defgeneric terminal-ui-note-status-progress (ui)
  (:documentation
   "Record current progress without restarting UI's elapsed activity clock."))

(defmethod terminal-ui-note-status-progress ((ui terminal-ui))
  "Record current progress without restarting UI's elapsed activity clock."
  (with-terminal-ui-locked (ui)
    (when (terminal-ui-status ui)
      (setf (terminal-ui-status-progress-at ui)
            (funcall (terminal-ui-clock-function ui)))))
  ui)

(-> terminal-ui--sanitize-agent-activity (list real) list)
(defun terminal-ui--sanitize-agent-activity (activity observed-at)
  "Return a display-safe detached copy of one child ACTIVITY at OBSERVED-AT."
  (let ((current-tool (getf activity :current-tool)))
    (list :id
          (sanitize-text (getf activity :id) :single-line-p t)
          :index         (getf activity :index)
          :agent
          (sanitize-text (getf activity :agent) :single-line-p t)
          :state         (getf activity :state)
          :current-tool
          (and current-tool
               (sanitize-text current-tool :single-line-p t))
          :current-tool-duration-ms
          (getf activity :current-tool-duration-ms)
          :recent-tools
          (mapcar (lambda (tool)
                    (sanitize-text tool :single-line-p t))
                  (getf activity :recent-tools))
          :request-count (getf activity :request-count)
          :duration-ms   (getf activity :duration-ms)
          :observed-at   observed-at
          :assignment
          (sanitize-text (getf activity :assignment) :single-line-p t)
          :detached      (not (null (getf activity :detached))))))

(defgeneric terminal-ui-set-agent-activities (ui activities)
  (:documentation
   "Replace UI's queued and running child-agent presentation state."))

(defmethod terminal-ui-set-agent-activities ((ui terminal-ui) activities)
  "Replace UI's queued and running child-agent presentation state.

The responsive input reader coalesces worker notifications with animation
frames, so this function never paints directly from a child thread."
  (unless (every #'terminal-agent-activity-p activities)
    (error 'terminal-error
           :message   "Every child-agent activity must be a valid live snapshot."
           :operation ':set-agent-activities
           :cause     nil))
  (let* ((observed-at (funcall (terminal-ui-clock-function ui)))
         (safe-activities
           (sort
            (mapcar (lambda (activity)
                      (terminal-ui--sanitize-agent-activity
                       activity observed-at))
                    activities)
            #'<
            :key (lambda (activity)
                   (getf activity :index)))))
    (with-terminal-ui-locked (ui)
      (unless (equal safe-activities (terminal-ui-agent-activities ui))
        (setf (terminal-ui-agent-activities ui) safe-activities))))
  ui)

(-> terminal-ui--sanitize-command-activity (list real) list)
(defun terminal-ui--sanitize-command-activity (activity observed-at)
  "Return a display-safe detached copy of one command ACTIVITY at OBSERVED-AT."
  (list :id
        (sanitize-text (getf activity :id) :single-line-p t)
        :type        ':tool
        :index       (getf activity :index)
        :tool
        (sanitize-text (getf activity :tool) :single-line-p t)
        :description
        (sanitize-text (getf activity :description) :single-line-p t)
        :state       (getf activity :state)
        :duration-ms (getf activity :duration-ms)
        :progress-at
        (- observed-at (/ (or (getf activity :activity-age-ms) 0) 1000))
        :observed-at observed-at
        :detached    (not (null (getf activity :detached)))))

(-> terminal-ui--bounded-command-completions (list) list)
(defun terminal-ui--bounded-command-completions (activities)
  "Return ACTIVITIES in job order within the pending completion bound."
  (let ((ordered
          (sort (copy-list activities)
                #'<
                :key (lambda (activity)
                       (getf activity :index)))))
    (subseq ordered
            0
            (min (length ordered)
                 *terminal-ui-command-pending-completion-limit*))))

(defgeneric terminal-ui-set-command-activities (ui activities)
  (:documentation
   "Replace UI's queued and running primary command presentation state."))

(defmethod terminal-ui-set-command-activities ((ui terminal-ui) activities)
  "Replace UI's queued and running primary command presentation state.

Commands that finish before their first reader-owned paint are retained
individually within a fixed bound. This function never paints from a worker
thread."
  (unless (every #'terminal-command-activity-p activities)
    (error 'terminal-error
           :message   "Every command activity must be a valid live snapshot."
           :operation ':set-command-activities
           :cause     nil))
  (let* ((observed-at (funcall (terminal-ui-clock-function ui)))
         (safe-activities
           (sort
            (mapcar (lambda (activity)
                      (terminal-ui--sanitize-command-activity
                       activity observed-at))
                    activities)
            #'<
            :key (lambda (activity)
                   (getf activity :index)))))
    (with-terminal-ui-locked (ui)
      (let ((current (terminal-ui-command-activities ui)))
        (unless (equal safe-activities current)
          (let* ((current-unpainted
                   (terminal-ui-command-unpainted-identifiers ui))
                 (new-identifiers
                   (mapcar (lambda (activity)
                             (getf activity :id))
                           safe-activities))
                 (removed-unpainted
                   (loop for activity in current
                         for identifier = (getf activity :id)
                         when (and
                               (member identifier current-unpainted
                                       :test #'string=)
                               (not (member identifier new-identifiers
                                            :test #'string=)))
                           collect activity))
                 (removed-identifiers
                   (mapcar (lambda (activity)
                             (getf activity :id))
                           removed-unpainted))
                 (pending
                   (remove-if
                    (lambda (activity)
                      (let ((identifier (getf activity :id)))
                        (or (member identifier new-identifiers :test #'string=)
                            (member identifier removed-identifiers
                                    :test #'string=))))
                    (terminal-ui-command-pending-completions ui)))
                 (next-unpainted
                   (loop for activity in safe-activities
                         for identifier = (getf activity :id)
                         when (or
                               (member identifier current-unpainted
                                       :test #'string=)
                               (not (find identifier current
                                          :key  (lambda (old-activity)
                                                  (getf old-activity :id))
                                          :test #'string=)))
                           collect identifier)))
            (setf (terminal-ui-command-activities ui) safe-activities
                  (terminal-ui-command-unpainted-identifiers ui)
                  next-unpainted
                  (terminal-ui-command-pending-completions ui)
                  (terminal-ui--bounded-command-completions
                   (append pending removed-unpainted))))))))
  ui)

(-> terminal-ui--route-activity-rows (list list function &key (:now real)) list)
(defun terminal-ui--route-activity-rows (rows current sanitize &key (now 0))
  "Sanitize ROWS in index order and keep the observation time of unchanged rows."
  (sort (loop for row in rows
              for id = (sanitize-text (getf row :id) :single-line-p t)
              for old = (find id current :test #'string= :key (lambda (item) (getf item :id)))
              collect (if (and old (equal old (funcall sanitize row (getf old :observed-at))))
                          old
                          (funcall sanitize row now)))
        #'< :key (lambda (row) (getf row :index))))

(-> terminal-ui-set-route-activities (terminal-ui list list) null)
(defun terminal-ui-set-route-activities (ui commands agents)
  "Replace the route activity in UI with valid rows from COMMANDS and AGENTS.
Keep the observation time of unchanged rows. Do not queue completion rows."
  (with-terminal-ui-locked (ui)
    (let ((now (funcall (terminal-ui-clock-function ui))))
      (setf (terminal-ui-command-activities ui)
            (terminal-ui--route-activity-rows commands (terminal-ui-command-activities ui)
                                             #'terminal-ui--sanitize-command-activity :now now)
            (terminal-ui-agent-activities ui)
            (terminal-ui--route-activity-rows agents (terminal-ui-agent-activities ui)
                                             #'terminal-ui--sanitize-agent-activity :now now))))
  nil)

(defgeneric terminal-ui-clear-command-activities (ui)
  (:documentation
   "Unconditionally discard every current and pending primary command row of UI."))

(defmethod terminal-ui-clear-command-activities ((ui terminal-ui))
  "Unconditionally discard every current and pending primary command row."
  (with-terminal-ui-locked (ui)
    (setf (terminal-ui-command-activities ui) nil
          (terminal-ui-command-unpainted-identifiers ui) nil
          (terminal-ui-command-pending-completions ui) nil))
  ui)

(defgeneric terminal-ui--refresh-completions (ui)
  (:documentation "Refresh UI's published completion catalog under its presentation lock."))

(defmethod terminal-ui--refresh-completions ((ui terminal-ui))
  "A directly rendered terminal has no catalog to publish."
  nil)

(-> terminal-ui-refresh-status (terminal-ui) boolean)
(defun terminal-ui-refresh-status (ui)
  "Repaint changed live timing without waiting for a contended presentation lock."
  (multiple-value-bind (repainted-p acquired-p)
      (terminal-ui--call-with-lock-if-available
       ui
       (lambda ()
         (terminal-ui--refresh-completions ui)
         (let* ((status-now
                  (and (or (terminal-ui--status-row-visible-p ui)
                           (terminal-ui-notice ui))
                       (funcall (terminal-ui-clock-function ui))))
                (notice-expired-p
                  (terminal-ui--expire-notice-at ui status-now))
                (signature nil))
           (setf signature
                 (and status-now
                      (terminal-ui--animation-signature-at ui status-now)))
           (if (and (not notice-expired-p)
                    (equal signature
                           (terminal-ui-status-rendered-signature ui)))
               nil
               (progn
                 (terminal-ui--paint-live ui status-now)
                 t)))))
    (and acquired-p (not (null repainted-p)))))

(-> terminal-ui--pending-previews (list) list)
(defun terminal-ui--pending-previews (inputs)
  "Only sanitize the bounded prefixes that can appear in the live region."
  (loop for input in inputs
        repeat *terminal-ui-pending-preview-limit*
        collect (sanitize-text (subseq input 0 (min 256 (length input))) :single-line-p t)))

(defgeneric terminal-ui-set-pending-inputs (ui steering-inputs queued-inputs &key steering-count queued-count)
  (:documentation "Set bounded pending previews and the owned lane totals, including omitted entries."))

(defmethod terminal-ui-set-pending-inputs
    ((ui terminal-ui) steering-inputs queued-inputs
     &key (steering-count (length steering-inputs)) (queued-count (length queued-inputs)))
  "Set the pending input previews of UI and repaint them at most once."
  (let ((safe-steering (terminal-ui--pending-previews steering-inputs))
        (safe-queued   (terminal-ui--pending-previews queued-inputs)))
    (with-terminal-ui-locked (ui)
      (unless (and (equal safe-steering (terminal-ui-steering-input-previews ui))
                   (equal safe-queued (terminal-ui-queued-input-previews ui))
                   (= steering-count (terminal-ui-steering-input-count ui))
                   (= queued-count (terminal-ui-queued-input-count ui)))
        (setf (terminal-ui-steering-input-previews ui) safe-steering
              (terminal-ui-queued-input-previews ui) safe-queued
              (terminal-ui-steering-input-count ui) steering-count
              (terminal-ui-queued-input-count ui) queued-count)
        (terminal-ui--paint-live ui))))
  ui)

(defgeneric terminal-ui-recall-follow-up (ui input &key steering-inputs queued-inputs)
  (:documentation
   "Recall INPUT into UI's composer while refreshing its pending input previews."))

(defmethod terminal-ui-recall-follow-up
    ((ui terminal-ui) input &key steering-inputs queued-inputs)
  "Recall INPUT into UI while atomically refreshing pending input previews."
  (let ((safe-steering (terminal-ui--pending-previews steering-inputs))
        (safe-queued   (terminal-ui--pending-previews queued-inputs)))
    (with-terminal-ui-locked (ui)
      (setf (terminal-ui-steering-input-previews ui) safe-steering
            (terminal-ui-queued-input-previews ui) safe-queued
            (terminal-ui-steering-input-count ui) (length steering-inputs)
            (terminal-ui-queued-input-count ui) (length queued-inputs))
      (terminal-ui--set-draft-input ui input)
      (terminal-ui--paint-live ui)))
  ui)

(defgeneric terminal-ui-set-input (ui input)
  (:documentation
   "Replace UI's editable input with INPUT."))

(defmethod terminal-ui-set-input ((ui terminal-ui) input)
  "Replace UI's editable input with INPUT and repaint it."
  (with-terminal-ui-locked (ui)
    (terminal-ui--set-draft-input ui input)
    (setf (terminal-ui-completion-dismissed-p ui) nil)
    (terminal-ui--paint-live ui))
  ui)

(defgeneric terminal-ui-edit-input (ui event)
  (:documentation
   "Apply editor EVENT, such as :LEFT, to UI's editable input."))

(defmethod terminal-ui-edit-input ((ui terminal-ui) event)
  "Apply editor EVENT, such as :LEFT, to UI's editable input and repaint."
  (with-terminal-ui-locked (ui)
    (line-editor-handle-event (terminal-ui-editor ui) event)
    (terminal-ui--paint-live ui))
  ui)

(defgeneric terminal-ui-insert-input (ui text)
  (:documentation
   "Insert TEXT into UI's editable input at its cursor, as a paste would."))

(defmethod terminal-ui-insert-input ((ui terminal-ui) text)
  "Insert TEXT into UI's editable input at its cursor, as a paste would, and repaint."
  (with-terminal-ui-locked (ui)
    (line-editor-handle-event (terminal-ui-editor ui) (list ':paste (sanitize-text text)))
    (setf (terminal-ui-completion-dismissed-p ui) nil)
    (terminal-ui--paint-live ui))
  ui)

(defgeneric terminal-ui-set-lisp-input (ui lisp-input-p)
  (:documentation
   "Set whether UI is explicitly reading Common Lisp input."))

(defmethod terminal-ui-set-lisp-input ((ui terminal-ui) lisp-input-p)
  "Set whether UI is explicitly reading Common Lisp input and repaint it."
  (with-terminal-ui-locked (ui)
    (setf (terminal-ui-lisp-input-p ui) lisp-input-p)
    (terminal-ui--paint-live ui))
  ui)

(-> terminal-ui-set-cursor-visible (terminal-ui boolean) terminal-ui)
(defun terminal-ui-set-cursor-visible (ui visible-p)
  "Set whether UI leaves its input cursor visible between terminal updates."
  (with-terminal-ui-locked (ui)
    (if (terminal-ui-fullscreen-p ui)
        (progn
          (setf (fullscreen-terminal-ui-cursor-visible-p ui) visible-p)
          (terminal-ui--paint-live ui))
        (when (terminal-interactive-p (terminal-ui-terminal ui))
          (live-region-set-cursor-visible (terminal-ui-live-region ui) visible-p))))
  ui)

(-> terminal-ui-resize
    (terminal-ui integer &key (:rows (option integer)))
    terminal-ui)
(defun terminal-ui-resize (ui columns &key rows)
  "Set UI terminal dimensions and repaint only unfinished rows."
  (with-terminal-ui-locked (ui)
    (let* ((new-columns (max 1 columns))
           (terminal    (terminal-ui-terminal ui))
           (region      (terminal-ui-live-region ui)))
      (terminal-set-dimensions terminal new-columns :rows rows)
      (live-region-resize
       region
       new-columns
       :maximum-rows (terminal-ui--maximum-live-rows terminal)
       :repaint-p    nil)
      (terminal-ui--paint-live ui)))
  ui)

(-> terminal-ui-read-event (terminal-ui) t)
(defun terminal-ui-read-event (ui)
  "Read one semantic input event for UI without emitting fallback prompt controls."
  (terminal-read-event (terminal-ui-terminal ui)))

(-> terminal-ui-activate (terminal-ui list) boolean)
(defun terminal-ui-activate (ui action)
  "Hand clicked transcript ACTION to UI's installed action function.

Returns true when a function received ACTION. Without one, clicks on
transcript widgets and URLs do nothing."
  (let ((function (terminal-ui-action-function ui)))
    (if function
        (progn
          (funcall function action)
          t)
        nil)))

(defvar *terminal-ui-exclusive-input-owner* nil
  "The UI whose presentation has already acquired input for its next modal call.")

(defgeneric terminal-ui-call-with-exclusive-input (ui function &key status-kind)
  (:documentation
   "Call FUNCTION while it alone reads UI's terminal input, returning its values."))

(defmethod terminal-ui-call-with-exclusive-input ((ui terminal-ui) function &key (status-kind ':question))
  "Call FUNCTION under STATUS-KIND after taking ownership of input.

Reuse ownership when the presentation took it before opening the modal."
  (flet ((run ()
           (let ((*terminal-ui-exclusive-input-owner* nil))
             (terminal-ui-call-with-blocked-status ui status-kind function))))
    (if (eq ui *terminal-ui-exclusive-input-owner*)
        (run)
        (funcall (terminal-ui-exclusive-input-function ui) #'run))))

(-> terminal-ui--safe-editor-event (t) t)
(defun terminal-ui--safe-editor-event (event)
  "Return EVENT with direct text input sanitized for terminal presentation."
  (if (and (consp event)
           (member (first event) '(:insert :paste :line))
           (consp (rest event))
           (stringp (second event)))
      (list (first event) (sanitize-text (second event)))
      event))

(-> terminal-ui--handle-row-boundary (terminal-ui (member :home :end) (integer 1)) boolean)
(defun terminal-ui--handle-row-boundary (ui command columns)
  "Apply COMMAND to the visual row at COLUMNS. Return true even if the cursor did not move.
Return NIL if the display does not provide geometry for the editor text."
  (multiple-value-bind (content cursor-offset prompt-width)
      (terminal-ui--prompt-content ui :columns columns)
    (declare (ignore content cursor-offset))
    (when prompt-width
      (clinedi:line-editor-move-row-boundary
       (terminal-ui-editor ui) command :columns columns :prompt-width prompt-width)
      t)))

(-> terminal-ui--apply-editor-event
    (terminal-ui t)
    (values keyword (option (or string user-message-input))))
(defun terminal-ui--apply-editor-event (ui event)
  "Apply EVENT through Clinedi while preserving Autolith interaction policy."
  (let ((editor (terminal-ui-editor ui)))
    (cond
      ((and (consp event)
            (eq (first event) :paste)
            (stringp (second event))
            (terminal-ui--attach-pasted-image ui (second event)))
       (values :changed nil))
      ((eq event :complete)
       (line-editor-handle-event editor '(:insert "    "))
       (values :changed nil))
      ((eq event :edit-queue)
       (values :edit-queue nil))
      ((eq event :keep-queue-edit)
       (values :kept nil))
      ((eq event :cycle-queue)
       (values :cycle-queue
               (terminal-ui--submission-input
                ui (line-editor-text editor))))
      ((eq event :queue-submit)
       (multiple-value-bind (action payload)
           (line-editor-handle-event editor :submit)
         (values (if (eq action :submit) ':queue action) payload)))
      ((member event '(:clear-screen :complete-unavailable))
       (values :changed nil))
      (t
       (let* ((safe-event (terminal-ui--safe-editor-event event))
              (command    (clinedi:line-editor-command-for-event editor safe-event))
              (columns    (terminal-columns (terminal-ui-terminal ui))))
         (block nil
           (case command
             ((:home :end)
              (when (terminal-ui--handle-row-boundary ui command columns)
                (return (values :changed nil))))
             ((:up :down)
              (let ((prompt-width
                      (text-cell-width (sanitize-text (terminal-ui-prompt ui) :single-line-p t))))
                (when (line-editor-move-vertical
                       editor (if (eq command ':up) -1 1)
                       :columns      columns
                       :prompt-width prompt-width)
                  (return (values :changed nil))))
              (setf command (if (eq command ':up) ':history-previous ':history-next))))
           (multiple-value-bind (action payload)
               (clinedi:line-editor-execute-command editor command safe-event)
             (values (if (eq action :continue) ':changed action) payload))))))))

(-> terminal-ui-process-event
    (terminal-ui t &key (:queue-completion-p boolean) (:queue-editing-p boolean))
    (values keyword (option (or string user-message-input))))
(defun terminal-ui-process-event
    (ui event &key queue-completion-p queue-editing-p)
  "Apply EVENT to UI's suggestions or editor and return its action and payload.

A transcript action that EVENT clicked runs after the presentation lock is
released, so the action may present notices of its own. A clicked
(:submit TEXT) instead returns :SUBMIT and TEXT for the caller to submit,
without replacing the draft."
  (multiple-value-bind (action payload)
      (terminal-ui--process-locked-event ui event
                                         :queue-completion-p queue-completion-p
                                         :queue-editing-p    queue-editing-p)
    (let ((submission (terminal-ui--run-pending-action ui)))
      (if submission
          (values ':submit submission)
          (values action payload)))))

(-> terminal-ui--run-pending-action (terminal-ui) (option string))
(defun terminal-ui--run-pending-action (ui)
  "Deliver and clear UI's pending clicked action outside the presentation lock.

Returns the text of a clicked (:submit TEXT) for the caller to submit, and
NIL after delivering any other action."
  (let ((action (with-terminal-ui-locked (ui)
                  (shiftf (terminal-ui-pending-action ui) nil))))
    (cond
      ((null action)
       nil)
      ((and (eq (first action) ':submit) (stringp (second action)))
       (second action))
      ((and (eq (first action) ':transcript-history)
            (terminal-ui-fullscreen-p ui))
       (let ((function (fullscreen-terminal-ui-history-function ui)))
         (when function (funcall function (rest action))))
       nil)
      (t
       (terminal-ui-activate ui action)
       nil))))

(-> terminal-ui--process-locked-event
    (terminal-ui t &key (:queue-completion-p boolean) (:queue-editing-p boolean))
    (values keyword (option (or string user-message-input))))
(defun terminal-ui--process-locked-event
    (ui event &key queue-completion-p queue-editing-p)
  "Apply EVENT under UI's presentation lock and return its action and payload."
  (with-terminal-ui-locked (ui)
    (when (and (terminal-ui-fullscreen-p ui)
               (terminal-ui-fullscreen-handle-event ui event))
      (return-from terminal-ui--process-locked-event (values ':changed nil)))
    (let* ((editor      (terminal-ui-editor ui))
           ;; The editor installs a fresh string on every text change, so
           ;; holding the reference preserves the pre-event content.
           (text-before (line-editor-text editor))
           (images-before
             (terminal-ui--copy-image-attachments
              (terminal-ui-image-attachments ui)))
           (completion-items
             (and (member event '(:complete :complete-previous))
                  (terminal-ui--reconcile-completions ui)))
           (effective-event
             (cond
               ((and (member event '(:complete :complete-previous))
                     (null completion-items)
                     (terminal-ui--path-token-present-p ui))
                ':complete-unavailable)
               ((and (eq event :complete-previous)
                     queue-editing-p
                     (not (terminal-ui-completion-active-p ui)))
                ':cycle-queue)
               ((and (eq event :complete)
                     (null completion-items))
                (cond
                  ((and queue-editing-p
                        (zerop (length (line-editor-text editor))))
                   ':keep-queue-edit)
                  ;; Inside a form being typed there is nothing to send yet:
                  ;; submitting would only break the line or evaluate half a
                  ;; form, so Tab waits for completions to exist.
                  ((or (terminal-ui--paired-closers editor)
                       (terminal-ui--open-form-p (line-editor-text editor)))
                   ':complete-unavailable)
                  ((not queue-completion-p)
                   ':submit)
                  ((plusp (length (line-editor-text editor)))
                   ':queue-submit)
                  (t
                   ':edit-queue)))
               (t
                event))))
      (multiple-value-bind (completion-action completion-payload)
          (terminal-ui--handle-completion-event ui effective-event)
        (if completion-action
            (values completion-action completion-payload)
            (multiple-value-bind (action payload)
                (terminal-ui--apply-editor-event ui effective-event)
              (when (eq action :changed)
                (terminal-ui--restore-history-images ui))
              (let ((text-after (line-editor-text editor)))
                (when (and (eq action :changed)
                           (not (eq text-before text-after))
                           (not (string= text-before text-after)))
                  (setf (terminal-ui-completion-dismissed-p ui) nil)))
              (when (and (member action '(:submit :queue))
                         (stringp payload))
                (terminal-ui--remember-image-submission
                 ui text-before images-before)
                (setf payload (terminal-ui--submission-input
                               ui payload)
                      (terminal-ui-image-attachments ui) nil))
              (when (member action '(:changed :cleared :submit :queue))
                (terminal-ui--repaint-live ui))
              (values action payload)))))))
