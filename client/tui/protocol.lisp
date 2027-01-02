(in-package #:autolith)

(pushnew "client/tui/" *runtime-source-directories* :test #'equal)

;;;; -- Terminal Defaults --
(defparameter *terminal-history-limit* 500
  "The most input history entries the line editor keeps resident.

Older inputs page in from the conversation as history traversal reaches them.")

(defparameter *terminal-history-character-limit* 1048576
  "The most characters resident line editor history entries may hold together.")

(defparameter *terminal-history-page-size* 100
  "How many older inputs one history page loads into the line editor.")

(defparameter *terminal-ui-finalized-identifier-limit* 8192
  "The most recent finalized transcript identifiers a terminal UI remembers.")

(defparameter *terminal-ui-visible-completions* 6
  "The maximum number of candidate rows painted at once.")


;;;; -- Literal Server Forms --

(-> terminal-form/readable-value (t) t)
(defun terminal-form/readable-value (form)
  "Return FORM with native objects and arrays in protocol notation."
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((convert (value &optional structured-p)
               "Convert VALUE and preserve shared or circular structure."
               (cond
                 ((and structured-p (null value))
                  ':null)
                 ((json-false-p value)
                  nil)
                 ((or (hash-table-p value) (and (vectorp value) (not (stringp value))))
                  (or (gethash value seen)
                      (let ((result (list (if (hash-table-p value) ':object ':array))))
                        (setf (gethash value seen) result
                              (rest result)
                              (if (hash-table-p value)
                                  (loop for key being the hash-keys of value using (hash-value member)
                                        collect (list key (convert member t)))
                                  (map 'list (lambda (member) (convert member t)) value)))
                        result)))
                 ((consp value)
                  (or (gethash value seen)
                      (let ((result (cons nil nil)))
                        (setf (gethash value seen) result
                              (first result) (convert (first value))
                              (rest result) (convert (rest value)))
                        result)))
                 (t
                  value))))
      (convert form))))

(-> terminal-form-entry (t) list)
(defun terminal-form-entry (form)
  "Return plain transcript spans for the complete printed FORM."
  (list (terminal-span ':plain
                       (with-standard-io-syntax
                         (let ((*print-readably* nil)
                               (*print-circle*   t))
                           (write-to-string (terminal-form/readable-value form)))))))


;;;; -- Terminal Objects --

(defclass terminal (clinedi:terminal)
  ((keybinds-source
    :initarg       :keybinds-source
    :initform      (constantly *terminal-keybinds-default*)
    :reader        terminal-keybinds-reader
    :type          function
    :documentation "Returns the effective action bindings for this terminal."))
  (:documentation "Autolith's terminal transport extension point."))


;;;; -- Whole-Screen Frames --

(defgeneric terminal-screen-enter (terminal)
  (:documentation "Request a whole screen and return :PENDING, :ACTIVE or :UNSUPPORTED.

Virtual terminals return :ACTIVE for frame publication without taking a
physical screen."))

(defgeneric terminal-screen-leave (terminal)
  (:documentation "Release a pending or active whole-screen request."))

(defgeneric terminal-screen-paint
    (terminal painter rows &key cursor-row cursor-column cursor-visible-p whole-screen-p)
  (:documentation "Show display ROWS as TERMINAL's whole screen with the cursor at CURSOR-ROW and CURSOR-COLUMN.

PAINTER rewrites only the rows that changed on a terminal written directly.
A channel's presentation sends ROWS to its clients as a page, and a client's
pane hands them to the client's screen. WHOLE-SCREEN-P asks that screen to
hide its side panel while such frames show, as during the boot screen."))

(defgeneric terminal-screen-invalidate (terminal painter)
  (:documentation "Forget what TERMINAL's screen shows, so the next paint rewrites it completely."))

(defmethod terminal-screen-enter ((terminal terminal))
  "Ask Clinedi to acquire the alternate screen."
  (clinedi:terminal-enter-alternate-screen terminal))

(defmethod terminal-screen-leave ((terminal terminal))
  "Ask Clinedi to release the alternate screen."
  (clinedi:terminal-leave-alternate-screen terminal))

(-> terminal-screen/check-status (keyword (member nil :pending :active)) (member :active :pending))
(defun terminal-screen/check-status (status previous)
  "Return the acquisition STATUS, or signal when the terminal cannot acquire a screen."
  (ecase status
    (:unsupported
     (error 'terminal-fullscreen-unavailable :operation ':enter-screen
            :message                                    "Fullscreen is unavailable on this terminal."))
    (:pending
     (unless (eq previous ':pending)
       (format *error-output* "~&Waiting for the fullscreen terminal. Press Ctrl-C or Ctrl-Z to leave.~%")
       (finish-output *error-output*))
     ':pending)
    (:active
     ':active)))

(-> terminal-screen/require-editor-ready (terminal (member nil :pending :active)) null)
(defun terminal-screen/require-editor-ready (terminal status)
  "Allow editor handoff once acquisition finishes or when native input is inactive."
  (when (and (not (eq status ':active))
             (or (eq status ':pending)
                 (and (typep terminal 'stream-terminal)
                      (clinedi:stream-terminal-saved-terminal-mode terminal))))
    (error 'terminal-error :operation ':external-editor
           :message                   "Wait for the fullscreen terminal before opening an editor."))
  nil)

(defmethod terminal-screen-paint
    ((terminal terminal) painter rows
     &key (cursor-row 0) (cursor-column 0) (cursor-visible-p t) whole-screen-p)
  "Paint ROWS through PAINTER using the terminal's acquired modes."
  (declare (ignore whole-screen-p))
  (terminal/paint-frame terminal painter rows :state-owner      terminal
                                              :cursor-row       cursor-row
                                              :cursor-column    cursor-column
                                              :cursor-visible-p cursor-visible-p))

(-> terminal/paint-frame
    (terminal t list &key (:state-owner (option terminal)) (:cursor-row integer)
     (:cursor-column integer) (:cursor-visible-p t)) null)
(defun terminal/paint-frame
    (terminal painter rows &key state-owner (cursor-row 0) (cursor-column 0) (cursor-visible-p t))
  "Write the physical frame for TERMINAL. STATE-OWNER supplies the acquired modes."
  (let ((base (terminal-base-rendition terminal)))
    (clinedi:frame-painter-paint
     painter
     (mapcar (lambda (row) (terminal-row-with-base-rendition row base)) rows)
     (lambda (controls)
       (terminal/write terminal controls)
       (terminal-flush terminal))
     :height           (max 1 (terminal-rows terminal))
     :width            (max 1 (terminal-columns terminal))
     :cursor-row       cursor-row
     :cursor-column    cursor-column
     :cursor-visible-p cursor-visible-p
     :terminal         state-owner
     :base-rendition   base))
  nil)

(defmethod terminal-screen-invalidate ((terminal terminal) painter)
  "Make PAINTER's next frame complete."
  (clinedi:frame-painter-invalidate painter)
  nil)


;;;; -- Stream Terminals --

(defclass stream-terminal (terminal clinedi:host-terminal) ()
  (:default-initargs                          :event-decoder           #'terminal/decode-editing-event
                     :event-prefix-p-function #'terminal/event-prefix-p
                     :styling-p-function      #'terminal-environment-styling-p)
  (:documentation "Native stream transport with Autolith's input and styling policy."))

(defparameter *terminal-program-status-application* "autolith"
  "The application name of every OSC 7501 report Autolith sends.")

(defclass terminal-ui ()
  ((lock
    :initform      (make-recursive-lock "Autolith terminal UI")
    :reader        terminal-ui-lock
    :type          t
    :documentation "The recursive lock serializing editor state and terminal writes.")
   (admission-lock
    :initform      (make-lock "Autolith terminal UI admission")
    :reader        terminal-ui-admission-lock
    :documentation "The mutex that orders nonrecursive presentation lock acquisition.")
   (terminal
    :initarg       :terminal
    :reader        terminal-ui-terminal
    :type          terminal
    :documentation "The primary-screen terminal transport.")
   (editor
    :initarg       :editor
    :reader        terminal-ui-editor
    :type          line-editor
    :documentation "The Unicode-aware multiline user input editor.")
   (prompt
    :initarg       :prompt
    :reader        terminal-ui-prompt
    :type          string
    :documentation "The untrusted-text-safe prompt prefix.")
   (message-header-prefixes
    :initarg  :message-header-prefixes
    :initform nil
    :reader   terminal-ui-message-header-prefixes
    :type     list
    :documentation
    "Plain-text prefixes of the transcript lines that open user and assistant messages.")
   (program-status
    :initform      '(:idle nil)
    :accessor      terminal-ui-program-status
    :type          list
    :documentation "The root program status and optional blocked kind last sent to the terminal.")
   (program-status-title-function
    :initform      nil
    :accessor      terminal-ui-program-status-title-function
    :type          (option function)
    :documentation "The function returning the title root status reports carry, or NIL.")
   (lisp-input-p
    :initform      nil
    :accessor      terminal-ui-lisp-input-p
    :type          boolean
    :documentation "Whether the editor is explicitly reading Common Lisp input.")
   (live-output-suspended-p
    :initform      nil
    :accessor      terminal-ui-live-output-suspended-p
    :type          boolean
    :documentation "Whether repainting is suspended for direct I/O.")
   (boot-waiting-p
    :initform      nil
    :accessor      terminal-ui-boot-waiting-p
    :type          boolean
    :documentation "Whether the boot screen owns keystrokes until the operator starts the session.")
   (boot-request
    :initform      nil
    :accessor      terminal-ui-boot-request
    :type          (member nil :start :listener)
    :documentation "The requested boot action: begin the presentation or open the listener.")
   (action-function
    :initform nil
    :accessor terminal-ui-action-function
    :type     (option function)
    :documentation
    "The function receiving a clicked transcript action such as (:copy TEXT), or NIL.")
   (pending-action
    :initform nil
    :accessor terminal-ui-pending-action
    :type     list
    :documentation
    "A clicked transcript action awaiting delivery once the presentation lock is released.")
   (prompt-render-cache
    :initform nil
    :accessor terminal-ui-prompt-render-cache
    :type     (option list)
    :documentation
    "The memoized prompt row, cursor offset, and their exact render inputs.")
   (placeholder
    :initarg       :placeholder
    :initform      ""
     :accessor     terminal-ui-placeholder
    :type          string
    :documentation "The dim hint shown on the prompt row while input is empty.")
   (completions
    :initarg       :completions
    :initform      nil
    :accessor      terminal-ui-completions
    :type          list
    :documentation "Completion entries offered while typing an interactive command.")
   (completion-root
    :initarg  :completion-root
    :initform nil
    :accessor terminal-ui-completion-root
    :type     (option pathname)
    :documentation
    "Workspace directory used for path completion. NIL uses the process working directory.")
   (path-search-function
    :initarg  :path-search-function
    :initform nil
    :accessor terminal-ui-path-search-function
    :type     (option function)
    :documentation
    "Optional function of QUERY returning ranked workspace-relative paths.")
   (mention-function
    :initarg  :mention-function
    :initform nil
    :accessor terminal-ui-mention-function
    :type     (option function)
    :documentation
    "Optional function of the text after an @ returning participant completion entries.")
   (completion-selector
    :initarg       :completion-selector
    :reader        terminal-ui-completion-selector
    :type          selector
    :documentation "Clinedi navigation state for matching command completions.")
   (completion-more-function
    :initform      nil
    :accessor      terminal-ui-completion-more-function
    :type          (option function)
    :documentation "An optional callback that requests the next remote completion window.")
   (completion-path-limit
    :initform      32
    :accessor      terminal-ui-completion-path-limit
    :type          (integer 1)
    :documentation "The current local path window size.")
   (completion-path-more-p
    :initform      nil
    :accessor      terminal-ui-completion-path-more-p
    :type          boolean
    :documentation "Whether more local path candidates may exist.")
   (completion-path-pending-p
    :initform      nil
    :accessor      terminal-ui-completion-path-pending-p
    :type          boolean
    :documentation "Whether the current path window is still being searched.")
   (completion-active-p
    :initform      nil
    :accessor      terminal-ui-completion-active-p
    :type          boolean
    :documentation "Whether arrows and Tab are choosing among completion candidates.")
   (completion-filled-p
    :initform      nil
    :accessor      terminal-ui-completion-filled-p
    :type          boolean
    :documentation "Whether Tab has accepted a token before cycling its alternatives.")
   (completion-prefix
    :initform      nil
    :accessor      terminal-ui-completion-prefix
    :type          (option string)
    :documentation "Input restored when active completion selection is cancelled.")
   (completion-history-state
    :initform nil
    :accessor terminal-ui-completion-history-state
    :type     (option clinedi:line-editor-state)
    :documentation
    "Clinedi history traversal state restored when completion is cancelled.")
   (completion-dismissed-p
    :initform      nil
    :accessor      terminal-ui-completion-dismissed-p
    :type          boolean
    :documentation "Whether Escape has hidden passive completion suggestions.")
   (completion-memo
    :initform      nil
    :accessor      terminal-ui-completion-memo
    :type          list
    :documentation "The draft, cursor and root the passive completions were last matched for.")
   (selector
    :initform      nil
    :accessor      terminal-ui-selector
    :type          (option selector)
    :documentation "Clinedi navigation state for the active modal picker.")
   (selector-title
    :initform      nil
    :accessor      terminal-ui-selector-title
    :type          (option string)
    :documentation "The application-owned title for the active modal picker.")
   (selector-hint
    :initform      nil
    :accessor      terminal-ui-selector-hint
    :type          (or string list)
    :documentation "Optional modal picker hint text or styled spans after the title.")
   (selector-details
    :initform      nil
    :accessor      terminal-ui-selector-details
    :type          list
    :documentation "Read-only rows below the choices in the active picker.")
   (idle-status-details
    :initform      nil
    :accessor      terminal-ui-idle-status-details
    :type          list
    :documentation "Static session, model, effort, and repository details shown while idle.")
   (status
    :initform      nil
    :accessor      terminal-ui-status
    :type          (option string)
    :documentation "The optional timed activity reflected in the modeline.")
   (status-position-suppressed-p
    :initform      nil
    :accessor      terminal-ui-status-position-suppressed-p
    :type          boolean
    :documentation "True if the transcript position is hidden in the modeline.")
   (context-used
    :initform      nil
    :accessor      terminal-ui-context-used
    :type          (option (integer 0))
    :documentation "The newest provider-reported or estimated context usage in tokens.")
   (context-estimated-p
    :initform      nil
    :accessor      terminal-ui-context-estimated-p
    :type          boolean
    :documentation "Whether the context usage is a portable estimate rather than provider usage.")
   (context-window
    :initform      nil
    :accessor      terminal-ui-context-window
    :type          (option (integer 1))
    :documentation "The active model's context window in tokens.")
   (context-compaction-limit
    :initform      nil
    :accessor      terminal-ui-context-compaction-limit
    :type          (option (integer 1))
    :documentation "The context usage at which automatic compaction begins.")
   (annealing-snapshot
    :initform      nil
    :accessor      terminal-ui-annealing-snapshot
    :type          list
    :documentation "Workspace annealing progress received by a hosted terminal client.")
   (compacting-p
    :initform      nil
    :accessor      terminal-ui-compacting-p
    :type          boolean
    :documentation "Whether an indeterminate conversation compaction is active.")
   (compaction-started-at
    :initform      nil
    :accessor      terminal-ui-compaction-started-at
    :type          (option real)
    :documentation "The monotonic time at which active compaction began.")
   (notice
    :initform      nil
    :accessor      terminal-ui-notice
    :type          (option string)
    :documentation "The optional transient notice for the prompt or modeline.")
   (notice-deadline
    :initform      nil
    :accessor      terminal-ui-notice-deadline
    :type          (option real)
    :documentation "The monotonic time at which the transient notice expires.")
   (notice-on-status-row-p
    :initform      nil
    :accessor      terminal-ui-notice-on-status-row-p
    :type          boolean
    :documentation "Whether to append the current notice on the left of the modeline.")
   (status-prompt
    :initform      nil
    :accessor      terminal-ui-status-prompt
    :type          (option string)
    :documentation "The input prompt that replaces the modeline during a dialog.")
   (status-details
    :initform      nil
    :accessor      terminal-ui-status-details
    :type          list
    :documentation "Styled model, effort, and repository details beside the activity.")
   (status-started-at
    :initform      nil
    :accessor      terminal-ui-status-started-at
    :type          (option real)
    :documentation "The monotonic time at which the current activity phase began.")
   (status-progress-at
    :initform      nil
    :accessor      terminal-ui-status-progress-at
    :type          (option real)
    :documentation "The monotonic time of the newest progress within the activity phase.")
   (status-worked-seconds
    :initform nil
    :accessor terminal-ui-status-worked-seconds
    :type     (option (integer 0))
    :documentation
    "The conversation's accumulated working seconds when the activity began.")
   (judgments
    :initform      nil
    :accessor      terminal-ui-judgments
    :type          list
    :documentation "Owner-scoped automatic permission evaluations currently in flight.")
   (agent-activities
    :initform nil
    :accessor terminal-ui-agent-activities
    :type     list
    :documentation
    "Sanitized queued and running child-agent summaries in stable display order.")
   (command-activities
    :initform nil
    :accessor terminal-ui-command-activities
    :type     list
    :documentation
    "Sanitized queued and running primary command summaries in stable order.")
   (status-rendered-signature
    :initform nil
    :accessor terminal-ui-status-rendered-signature
    :type     list
    :documentation
    "The command and child-agent values used by the newest live paint.")
   (clock-function
    :initarg       :clock-function
     :initform     #'internal-real-time-seconds
    :reader        terminal-ui-clock-function
    :type          function
    :documentation "The injected monotonic clock function returning seconds.")
   (preview-rows
    :initform      nil
    :accessor      terminal-ui-preview-rows
    :type          list
    :documentation "Transient styled rows shown in the live region, never scrollback.")
   (preview-function
    :initform      nil
    :accessor      terminal-ui-preview-function
    :type          (option function)
    :documentation "An optional function that returns the current transient styled rows.")
   (queued-input-previews
    :initform      nil
    :accessor      terminal-ui-queued-input-previews
    :type          list
    :documentation "Sanitized queued follow-up text shown in the live region.")
   (steering-input-previews
    :initform      nil
    :accessor      terminal-ui-steering-input-previews
    :type          list
    :documentation "Sanitized steering text shown in the live region.")
   (queued-input-count
    :initform      0
    :accessor      terminal-ui-queued-input-count
    :type          (integer 0)
    :documentation "The number of owned queued entries, including omitted previews.")
   (steering-input-count
    :initform      0
    :accessor      terminal-ui-steering-input-count
    :type          (integer 0)
    :documentation "The number of owned steering entries, including omitted previews.")
   (image-attachments
    :initform      nil
    :accessor      terminal-ui-image-attachments
    :type          list
    :documentation "Local image pathnames and labels attached to the current draft.")
   (image-history
    :initform      nil
    :accessor      terminal-ui-image-history
    :type          list
    :documentation "Recent editor history text paired with its image attachments.")
   (compact-tail-group
    :initform nil
    :accessor terminal-ui-compact-tail-group
    :type     (or null (member :success :call :stream :lisp-result) string)
    :documentation
    "Pending separator group: :SUCCESS, an exact call tool name, :CALL after a
multi-row call, :STREAM for unfinished messages, :LISP-RESULT for inline getter/value rows, or NIL.")
   (finalized-identifiers
    :initform      (make-hash-table :test #'equal)
    :reader        terminal-ui-finalized-identifiers
    :type          hash-table
    :documentation "Recently emitted finalized identifiers, each to the stamp of its latest emission.")
   (finalized-order
    :initform      (make-deque :maximum-count *terminal-ui-finalized-identifier-limit*)
    :reader        terminal-ui-finalized-order
    :type          deque
    :documentation "(IDENTIFIER . STAMP) of recent emissions, oldest first and bounded.

Durable replay only re-presents records after the render cursor, and history
paging only records before its floor, so a duplicate can only be offered
within this recent window.")
   (finalized-stamp
    :initform      0
    :accessor      terminal-ui-finalized-stamp
    :type          (integer 0)
    :documentation "The stamp of the latest finalized emission.")
   (started-p
    :initform      nil
    :accessor      terminal-ui-started-p
    :type          boolean
    :documentation "Whether the UI lifecycle has started.")
   (viewport
    :initform      nil
    :accessor      terminal-ui-viewport
    :documentation "The reflowing transcript, its scroll position and its last layout.")
   (history-function
    :initform      nil
    :accessor      terminal-ui-history-function
    :type          (option function)
    :documentation "Load an earlier durable page outside the presentation lock.")
   (history-more-p
    :initform      t
    :accessor      terminal-ui-history-more-p
    :type          boolean
    :documentation "Whether the durable cursor advertises an older page.")
   (screen-status
    :initform      nil
    :accessor      terminal-ui-screen-status
    :type          (member nil :pending :active)
    :documentation "The screen acquisition status, or NIL without a request.")
   (pending-boot-frame
    :initform      nil
    :accessor      terminal-ui-pending-boot-frame
    :type          list
    :documentation "The latest boot rows and cursor to paint when acquisition completes.")
   (painter
    :initform      (clinedi:make-frame-painter)
    :reader        terminal-ui-painter
    :documentation "Paints frames by rewriting the rows that changed since the last one.")
   (cursor-visible-p
    :initform      t
    :accessor      terminal-ui-cursor-visible-p
    :type          boolean
    :documentation "Requested composer cursor visibility.")
   (welcome-tip
    :initform      nil
    :accessor      terminal-ui-welcome-tip
    :documentation "Startup advice retained across welcome repaints and resize.")
   (presentation-records
    :initform      (make-hash-table :test #'equal)
    :accessor      terminal-ui-presentation-records
    :documentation "Resident call spans indexed by chunk, call and job identity.")
   (pinned-actions
    :initform      nil
    :accessor      terminal-ui-pinned-actions
    :documentation "Last frame's pinned widget hit regions in screen cells.")
   (deferred-operations
    :initform      nil
    :accessor      terminal-ui-deferred-operations
    :documentation "Reverse-ordered output and record batches awaiting publication.")
   (deferred-base-group
    :initform      nil
    :accessor      terminal-ui-deferred-base-group
    :documentation "Separator state before the first queued output operation.")
   (press
    :initform      nil
    :accessor      terminal-ui-press
    :documentation "The (COLUMN ROW) of the left button held down in the transcript, or NIL.")
   (dragged-p
    :initform      nil
    :accessor      terminal-ui-dragged-p
    :type          boolean
    :documentation "Whether the pointer moved while the button was held, selecting text.")
   (transcript-space
    :initform      0
    :accessor      terminal-ui-transcript-space
    :documentation "The last frame's transcript height in screen rows.")
   (position
    :initform      "LIVE"
    :accessor      terminal-ui-transcript-position
    :type          string
    :documentation "Where the last frame's transcript window is, as the modeline shows it.")
   (drag-position
    :initform      nil
    :accessor      terminal-ui-drag-position
    :documentation "The latest (COLUMN ROW) held during transcript selection.")
   (autoscroll-direction
    :initform      nil
    :accessor      terminal-ui-autoscroll-direction
    :documentation "The active drag edge direction, or NIL.")
   (autoscroll-time
    :initform      nil
    :accessor      terminal-ui-autoscroll-time
    :documentation "The last transcript autoscroll tick time."))
  (:documentation
   "The composer, transcript viewport, status and activity state of a terminal UI."))


;;;; -- Terminal Conditions --

(define-condition terminal-error (autolith-error)
  ((operation
    :initarg       :operation
    :reader        terminal-error-operation
    :type          keyword
    :documentation "The terminal operation that could not complete.")
   (cause
    :initarg       :cause
    :reader        terminal-error-cause
    :type          (option condition)
    :documentation "The underlying implementation condition, when available."))
  (:documentation "A terminal mode, input, or output operation failed."))

(define-condition terminal-fullscreen-unavailable (terminal-error) ()
  (:documentation "The physical terminal cannot provide a restorable alternate screen."))

(defgeneric terminal/write (terminal text)
  (:documentation "Write trusted renderer TEXT through the terminal transport."))

(defmethod clinedi:terminal-write ((terminal terminal) (text string))
  "Route Clinedi output through the application's terminal transport."
  (terminal/write terminal text))

(defgeneric terminal-plain-output-p (terminal)
  (:documentation
   "Return whether non-interactive TERMINAL is a plain output sink.
A fullscreen UI writes its transcript there as text, because no alternate
screen will ever show it."))

(defmethod terminal-plain-output-p ((terminal terminal))
  "Treat an ordinary non-interactive transport as plain output."
  t)


;;;; -- Program Status Protocol --

;;; Clinedi encodes OSC 7501 reports. This layer decides what each report says.

(-> terminal/program-status-sequence
    (keyword &key (:kind (option keyword)) (:title (option string)))
    string)
(defun terminal/program-status-sequence (state &key kind title)
  "Return the OSC 7501 root report of Autolith in STATE."
  (clinedi:program-status-sequence *terminal-program-status-application* state
                                   :kind kind :title title))

(-> terminal/program-status-outcome ((integer 0)) keyword)
(defun terminal/program-status-outcome (status)
  "Return the completion state for STATUS, with 130 denoting cancellation."
  (case status
    (0
     ':done)
    (130
     ':idle)
    (otherwise
     ':error)))
