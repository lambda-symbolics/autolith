(in-package #:autolith)

;;;; -- World Terminal Client Support --

(defparameter *world-terminal-client-cancelled-p* nil
  "The scoped interactive switch cancellation predicate, or NIL without a cancellation hook.")

(define-condition world-terminal-client-cancelled (world-terminal-error)
  ()
  (:documentation "The person cancelled an interactive channel switch."))

(-> world-terminal-client-check-cancellation () null)
(defun world-terminal-client-check-cancellation ()
  "Stop a cancelled interactive switch before another endpoint operation."
  (when (and *world-terminal-client-cancelled-p* (funcall *world-terminal-client-cancelled-p*))
    (error 'world-terminal-client-cancelled :operation ':switch :message "Channel switch cancelled."))
  nil)

(-> world-terminal--status-state-text (list) string)
(defun world-terminal--status-state-text (status)
  "Return STATUS's concise state label."
  (string-downcase (symbol-name (getf (rest status) :state))))

(-> world-terminal--status-state-style (list) terminal-style)
(defun world-terminal--status-state-style (status)
  "Return the semantic terminal style for STATUS's current state."
  (case (getf (rest status) :state)
    (:idle
     ':success)
    (:failed
     ':failure)
    ((:paused :cancelling :detaching)
     ':notice)
    ((:active :working)
     ':brand)
    (otherwise
     ':dim)))

(-> world-terminal--status-activity-text (list) string)
(defun world-terminal--status-activity-text (status)
  "Return STATUS's compact queue and job activity summary."
  (format nil "q:~D s:~D jobs:~D"
          (getf (rest status) :queued-input-count)
          (getf (rest status) :steering-input-count)
          (getf (rest status) :job-live-count 0)))

(-> world-terminal--status-timestamp-text (timestamp) string)
(defun world-terminal--status-timestamp-text (timestamp)
  "Return TIMESTAMP as a compact UTC session-start label."
  (multiple-value-bind (second minute hour date month year)
      (decode-universal-time timestamp 0)
    (declare (ignore second))
    (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0DZ"
            year month date hour minute)))

(-> world-terminal--status-started-text (list) string)
(defun world-terminal--status-started-text (status)
  "Return STATUS's encoded or recorded session start time for display."
  (let* ((values     (rest status))
         (identifier (getf values :session-id))
         (timestamp
           (and (stringp identifier)
                (session-identifier-timestamp identifier))))
    (if timestamp
        (world-terminal--status-timestamp-text timestamp)
        (let ((created-at (getf values :created-at)))
          (if (typep created-at 'timestamp)
              (world-terminal--status-timestamp-text created-at)
              "unknown")))))

(-> world-terminal--status-field-label (keyword) string)
(defun world-terminal--status-field-label (field)
  "Return FIELD's compact human-readable table heading."
  (ecase field
    (:session
     "CHANNEL")
    (:pid
     "PID")
    (:state
     "STATE")
    (:started
     "STARTED")
    (:conversation
     "TITLE")
    (:activity
     "ACTIVITY")
    (:workspace
     "WORKSPACE")))

(-> world-terminal--status-field-text (list keyword) string)
(defun world-terminal--status-field-text (status field)
  "Return STATUS's display text for FIELD."
  (let ((values (rest status)))
    (ecase field
      (:session
       (session-identifier-display (getf values :session-id)))
      (:pid
       (let ((pid (getf values :terminal-client-pid)))
         (if (typep pid '(integer 1))
             (format nil "~D" pid)
             "-")))
      (:state
       (world-terminal--status-state-text status))
      (:started
       (world-terminal--status-started-text status))
      (:conversation
       (or (getf values :conversation-title)
           (getf values :conversation-display-id)))
      (:activity
       (world-terminal--status-activity-text status))
      (:workspace
       (getf values :cwd)))))

(-> world-terminal--status-field-style (list keyword) terminal-style)
(defun world-terminal--status-field-style (status field)
  "Return the semantic style for STATUS's FIELD."
  (case field
    (:session
     ':code)
    (:pid
     ':code)
    (:state
     (world-terminal--status-state-style status))
    (:started
     ':timestamp-time)
    (:conversation
     (if (getf (rest status) :conversation-title) ':plain ':code))
    (:activity
     ':dim)
    (:workspace
     ':plain)))

(-> world-terminal--status-table-fields (integer) (option list))
(defun world-terminal--status-table-fields (columns)
  "Return the table fields that fit within COLUMNS, or NIL for compact cards."
  (cond ((>= columns 100)
         '(:session :pid :state :started :conversation :activity :workspace))
        ((>= columns 76)
         '(:session :state :started :conversation :workspace))
        ((>= columns 52)
         '(:session :state :conversation :workspace))
        ((>= columns 36)
         '(:session :conversation :workspace))
        (t
         nil)))

(-> world-terminal--status-field-minimum-width (keyword) integer)
(defun world-terminal--status-field-minimum-width (field)
  "Return the minimum useful cell width for FIELD."
  (ecase field
    (:session
     8)
    (:pid
     5)
    (:state
     8)
    (:started
     17)
    (:conversation
     8)
    (:activity
     12)
    (:workspace
     14)))

(-> world-terminal--status-output-styled-p (stream) boolean)
(defun world-terminal--status-output-styled-p (stream)
  "Return true when STREAM is an interactive color-capable status destination."
  (not
   (null
    (and (interactive-stream-p stream)
         (terminal-environment-styling-p)))))

(-> world-terminal--status-output-columns (stream) integer)
(defun world-terminal--status-output-columns (stream)
  "Return a useful status-output width for STREAM."
  (if (interactive-stream-p stream)
      (nth-value 1 (terminal-current-size))
      *terminal-default-columns*))

(-> world-terminal--write-styled-line (stream terminal-styled-text boolean) null)
(defun world-terminal--write-styled-line (stream spans styled-p)
  "Write SPANS and one newline, emitting trusted styles only when STYLED-P."
  (dolist (span spans)
    (let ((sequence
            (and styled-p
                 (terminal-style-sequence (terminal-span-style span)))))
      (when sequence
        (write-string sequence stream))
      (write-string (terminal-span-text span) stream)
      (when sequence
        (write-string *terminal-style-reset* stream))))
  (terpri stream)
  nil)

(-> world-terminal--status-table-separator (list) terminal-styled-text)
(defun world-terminal--status-table-separator (widths)
  "Return an internal row separator aligned with cell WIDTHS."
  (list
   (terminal-span
    ':dim
    (with-output-to-string (stream)
      (loop for width in widths
            for remaining on widths
            do (write-string
                (make-string width
                             :initial-element #\Box_Drawings_Light_Horizontal)
                stream)
               (when (rest remaining)
                 (write-char #\Box_Drawings_Light_Vertical_And_Horizontal stream)))))))

(-> world-terminal--status-table-row
    (list list list &key (:header-p boolean))
    terminal-styled-text)
(defun world-terminal--status-table-row (status fields widths &key header-p)
  "Return one STATUS row with separators between FIELDS across WIDTHS.

HEADER-P renders field labels rather than status values."
  (loop for field in fields
        for width in widths
        for remaining on fields
        collect
        (terminal-span
         (if header-p ':strong (world-terminal--status-field-style status field))
         (termdown:fit-text
          (if header-p
              (world-terminal--status-field-label field)
              (world-terminal--status-field-text status field))
          width))
        when (rest remaining)
          collect (terminal-span ':dim (string #\Box_Drawings_Light_Vertical))))

(-> world-terminal--status-card-row (list integer) terminal-styled-text)
(defun world-terminal--status-card-row (status columns)
  "Return compact rows for STATUS within COLUMNS cells."
  (let* ((identifier   (world-terminal--status-field-text status ':session))
         (state        (world-terminal--status-field-text status ':state))
         (session-width
          (min (text-cell-width identifier)
               (max 1 (- columns (text-cell-width state) 2))))
         (state-width  (max 0 (- columns session-width 2)))
         (detail
          (format nil "~A  ~A"
                  (world-terminal--status-field-text status ':started)
                  (world-terminal--status-field-text status ':activity)))
         (conversation (world-terminal--status-field-text status ':conversation)))
    (list (terminal-span ':code (termdown:fit-text identifier session-width))
          (terminal-span ':plain "  ")
          (terminal-span (world-terminal--status-state-style status)
                         (termdown:fit-text state state-width))
          (terminal-span ':plain (string #\Newline))
          (terminal-span ':timestamp-time (termdown:fit-text detail columns))
          (terminal-span ':plain (string #\Newline))
          (terminal-span (world-terminal--status-field-style status ':conversation)
                         (termdown:fit-text conversation columns))
          (terminal-span ':plain (string #\Newline))
          (terminal-span ':plain
                         (termdown:fit-text
                          (world-terminal--status-field-text status ':workspace)
                          columns)))))

(-> world-terminal-print-statuses
    (list &key (:stream stream) (:styled-p boolean) (:columns integer))
    null)
(defun world-terminal-print-statuses
    (statuses &key
                (stream *standard-output*)
                (styled-p (world-terminal--status-output-styled-p stream))
                (columns (world-terminal--status-output-columns stream)))
  "Print a width-aware human-readable world-terminal session summary for STATUSES."
  (if (null statuses)
      (world-terminal--write-styled-line
       stream
       (list (terminal-span ':dim "· ") (terminal-span ':plain "no channels are hosted"))
       styled-p)
      (let* ((columns (max 4 columns))
             (fields  (world-terminal--status-table-fields columns))
             (title   "Hosted channels"))
        (world-terminal--write-styled-line
         stream
         (list (terminal-span ':brand (termdown:fit-text title columns)))
         styled-p)
        (if fields
            (let* ((rows
                     (cons
                      (mapcar #'world-terminal--status-field-label fields)
                      (mapcar
                       (lambda (status)
                         (mapcar
                          (lambda (field)
                            (world-terminal--status-field-text status field))
                          fields))
                       statuses)))
                   (widths
                     (termdown:column-widths
                      rows columns
                      :gap-width 1
                      :minimum-widths
                      (mapcar #'world-terminal--status-field-minimum-width fields)
                      :fill-p    t)))
              (world-terminal--write-styled-line
               stream (world-terminal--status-table-row nil fields widths :header-p t)
               styled-p)
              (world-terminal--write-styled-line
               stream (world-terminal--status-table-separator widths) styled-p)
              (loop for status in statuses
                    for remaining on statuses
                    do (world-terminal--write-styled-line
                        stream (world-terminal--status-table-row status fields widths)
                        styled-p)
                       (when (rest remaining)
                         (world-terminal--write-styled-line
                          stream (world-terminal--status-table-separator widths) styled-p))))
            (loop for status in statuses
                  for remaining on statuses
                  do (world-terminal--write-styled-line
                      stream (world-terminal--status-card-row status columns) styled-p)
                     (when (rest remaining)
                       (world-terminal--write-styled-line
                        stream (world-terminal--status-table-separator (list columns))
                        styled-p))))))
  nil)

(-> world-terminal--client-cleanup-failure (string condition) list)
(defun world-terminal--client-cleanup-failure (stage condition)
  "Describe one cleanup failure with bounded class-only metadata."
  (list :stage (bounded-string stage :limit 64)
        :condition-type
        (handler-case
            (let ((name (class-name (class-of condition))))
              (if (symbolp name) (bounded-string (symbol-name name) :limit 128) "CONDITION"))
          (error () "CONDITION"))))

(-> world-terminal-client-screen-create (&key (:panel t) (:keybinds hash-table)) world-terminal-screen)
(defun world-terminal-client-screen-create (&key panel (keybinds *terminal-keybinds-default*))
  "Return a screen for standard input and output.
Place PANEL beside the session and use KEYBINDS as the local keybindings."
  (multiple-value-bind (rows columns)
      (terminal-current-size)
    (let ((terminal (stream-terminal-create
                     :keybinds              keybinds
                     :rows                  rows
                     :columns               columns
                     :input-file-descriptor (terminal-standard-input-file-descriptor))))
      (setf (terminal-styled-p terminal) (terminal-environment-styling-p))
      (world-terminal-screen-create :terminal terminal :panel panel))))

(-> world-terminal-client-screen-release (world-terminal-screen) null)
(defun world-terminal-client-screen-release (screen)
  "Give back the terminal SCREEN painted on: leave its screen, then restore its input mode."
  (unwind-protect
       (world-terminal-screen-close screen)
    ; mallet:suppress no-ignore-errors -- best-effort terminal release during unwinding
    (ignore-errors (terminal-stop (world-terminal-screen-terminal screen))))
  nil)

(-> world-terminal-relay-exit
    ((option list) keyword &key (:session-id (option string)))
    null)
(defun world-terminal-relay-exit (exit mode &key session-id)
  "Report EXIT and how to reopen SESSION-ID after releasing the client's terminal.

A controlling terminal exits with the session's status. Read-only observers
only report it. A detach or connection loss has no EXIT."
  (let ((message (getf exit :message)))
    (when message
      (format *error-output* "~&~A~%" message))
    (when (and session-id
               (not (and message (search (channel-open-command session-id) message))))
      (let ((terminal (make-instance 'terminal :styled-p (terminal-environment-styling-p))))
        (format *error-output* "~&~A~%"
                (terminal--render-spans terminal (channel-open-instruction session-id)))))
    (finish-output *error-output*))
  (when (and exit (not (eq mode ':read-only)))
    (uiop:quit (getf exit :status)))
  nil)
