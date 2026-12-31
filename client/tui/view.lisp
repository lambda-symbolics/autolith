(in-package #:autolith)

;;;; -- Channel View --

;;; Lay out the transcript, interactions, and composer in a pane on the client.

(defparameter *channel-view-poll-seconds* 0.01
  "How long a view sleeps between looks at its terminal when no input waits.")

(defparameter *channel-view-interrupt-notice-seconds* 8
  "The number of seconds for which a view shows the interrupt notice.")

(defparameter *channel-view-read-only-notice*
  "read-only: this terminal only watches the channel"
  "What a view that only watches tells its user when they submit input.")


;;;; -- Pane Terminals --

(defclass pane-terminal (terminal)
  ((screen
    :initarg       :screen
    :reader        pane-terminal-screen
    :type          world-terminal-screen
    :documentation "The client screen whose channel pane this terminal is.")
   (request-function
    :initarg        :request-function
    :initform       nil
    :reader         pane-terminal-request-function
    :type           (option function)
     :documentation "The function that handles a side panel request during boot, or NIL.")
   (completion-snapshot :initform nil :accessor pane-terminal-completion-snapshot :type list
                        :documentation "Draft text, cursor, matching entries and continuation requests.")
   (completion-more-p :initform nil :accessor pane-terminal-completion-more-p :type boolean
                      :documentation "Whether another completion window was requested."))
  (:documentation "The pane of a client's screen that one channel's UI paints.

Its frames go to the screen, which composes them beside the side panel and
paints the client's own terminal. Its input is that terminal's, less what the
side panel takes."))

(-> pane-terminal-create (world-terminal-screen &key (:request-function (option function))) pane-terminal)
(defun pane-terminal-create (screen &key request-function)
  "Return the terminal of SCREEN's channel pane at its current size."
  (multiple-value-bind (rows columns) (world-terminal-screen-pane-size screen)
    (make-instance 'pane-terminal
                   :screen           screen
                   :request-function request-function
                   :rows             rows
                   :columns          columns
                   :interactive-p    t
                   :styled-p         (terminal-styled-p (world-terminal-screen-terminal screen)))))

(defmethod terminal-start ((terminal pane-terminal))
  "Count TERMINAL as started; the screen's own terminal is its client's to start."
  (setf (terminal-started-p terminal) t)
  terminal)

(defmethod terminal-stop ((terminal pane-terminal))
  "Count TERMINAL as stopped; the screen's own terminal is its client's to restore."
  (setf (terminal-started-p terminal) nil)
  terminal)

(defmethod terminal-call-with-editor ((terminal pane-terminal) function)
  "Give the physical terminal to FUNCTION while the channel pane is suspended."
  (world-terminal-screen-call-with-editor (pane-terminal-screen terminal) function))

(defmethod terminal--write ((terminal pane-terminal) text)
  "Write control TEXT to the physical terminal unless an editor owns it."
  (let ((screen (pane-terminal-screen terminal)))
    (with-lock-held ((world-terminal-screen-lock screen))
      (unless (world-terminal-screen-editor-active-p screen)
        (terminal--write (world-terminal-screen-terminal screen) text))))
  nil)

(defmethod terminal-flush ((terminal pane-terminal))
  "Flush the physical terminal unless an editor owns it."
  (let ((screen (pane-terminal-screen terminal)))
    (with-lock-held ((world-terminal-screen-lock screen))
      (unless (world-terminal-screen-editor-active-p screen)
        (terminal-flush (world-terminal-screen-terminal screen))))))

(defmethod terminal-plain-output-p ((terminal pane-terminal))
  "Return NIL: a pane shows frames, never plain output."
  nil)

(-> pane-terminal--read-event (pane-terminal) t)
(defun pane-terminal--read-event (terminal)
  "Read and filter an event for TERMINAL with the effective keybindings."
  (let ((screen (pane-terminal-screen terminal)))
    (world-terminal-screen-filter-event screen (world-terminal-screen-read-event screen))))

(defmethod terminal-input-ready-p ((terminal pane-terminal))
  "Return whether the screen's terminal has input."
  (world-terminal-screen-input-ready-p (pane-terminal-screen terminal)))

(defmethod terminal-read-event ((terminal pane-terminal))
  "Read one event for a modal reader of the pane, less what the side panel takes.

An event the screen consumed reads as NIL. A panel's request to leave the
channel goes to the request function and reads as :ESCAPE, which closes the
modal reader so the view can act on it."
  (let ((event (pane-terminal--read-event terminal)))
    (cond
      ((and (pane-terminal-request-function terminal)
            (or (eq event ':detach) (and (consp event) (eq (first event) ':switch))))
       (funcall (pane-terminal-request-function terminal)
                (if (eq event ':detach) (list ':detached) event))
       ':escape)
      (t
       event))))

(defmethod terminal-completion-matches ((terminal pane-terminal) ui)
  "Return authoritative matches and a display-only preview for the same token.
The caller must hold the presentation lock of UI."
  (destructuring-bind (&optional text cursor entries &rest metadata) (pane-terminal-completion-snapshot terminal)
    (declare (ignore metadata))
    (let* ((editor         (terminal-ui-editor ui))
           (current-text   (line-editor-text editor))
           (current-cursor (line-editor-cursor editor)))
      (if (and (equal text current-text) (eql cursor current-cursor))
          (values entries t)
          (let ((preview
                  (when (and text entries)
                    (multiple-value-bind (start end token) (terminal-path-token text cursor)
                      (multiple-value-bind (current-start current-end current-token)
                          (terminal-path-token current-text current-cursor)
                        (when (and token current-token (= start current-start)
                                   (string= text current-text :end1 start :end2 current-start)
                                   (string= text current-text :start1 end :start2 current-end))
                          entries))))))
            (unless preview
              (setf (pane-terminal-completion-snapshot terminal) nil))
            (values nil t preview))))))

(defmethod terminal-screen-enter ((terminal pane-terminal))
  "Allow frame publication. The screen takes the physical terminal with its first frame."
  ':active)

(defmethod terminal-screen-leave ((terminal pane-terminal))
  "Leave the physical terminal with the client."
  nil)

(defmethod terminal-screen-paint
    ((terminal pane-terminal) painter rows
     &key (cursor-row 0) (cursor-column 0) (cursor-visible-p t) whole-screen-p)
  "Give the screen ROWS as the pane's complete frame; it paints what changed."
  (declare (ignore painter))
  (world-terminal-screen-show-frame
   (pane-terminal-screen terminal)
   (clinedi:make-frame-snapshot rows
                                :height (max 1 (terminal-rows terminal))
                                :width  (max 1 (terminal-columns terminal)))
   :cursor-row       cursor-row
   :cursor-column    cursor-column
   :cursor-visible-p cursor-visible-p
   :whole-screen-p   whole-screen-p)
  nil)

(defmethod terminal-screen-invalidate ((terminal pane-terminal) painter)
  "Invalidate the physical painter before the next complete pane frame."
  (declare (ignore painter))
  (let ((screen (pane-terminal-screen terminal)))
    (with-lock-held ((world-terminal-screen-lock screen))
      (terminal-screen-invalidate (world-terminal-screen-terminal screen)
                                  (world-terminal-screen-painter screen))))
  nil)


;;;; -- Views --

(defvar *channel-view-answer-connection-id* nil
  "The physical connection of the dialog presented before the current input event.")

(defclass channel-view (channel-subscription)
  ((screen :initarg :screen :reader channel-view-screen :type world-terminal-screen
           :documentation "The screen on which this view is displayed.")
   (ui :accessor channel-view-ui :type terminal-ui
       :documentation "The UI of the pane.")
   (records :accessor      channel-view-records
            :documentation "The local renderer of semantic transcript records.")
   (interactions :accessor      channel-view-interactions
                 :documentation "The local controller of semantic dialogs.")
   (interaction-connection-id :initform nil :accessor channel-view-interaction-connection-id :type (option string)
                               :documentation "The physical connection on which the dialogs arrived. Protected by the UI presentation lock.")
   (state :initform nil :accessor channel-view-state :type list
           :documentation "The most recent semantic channel state. Protected by the UI presentation lock.")
   (completion-revision :initform nil :accessor channel-view-completion-revision :type (option string)
                        :documentation "The revision of the installed operation list.")
   (completion-refresh-p :initform nil :accessor channel-view-completion-refresh-p :type boolean
                         :documentation "Whether the view loop needs a new operation list.")
   (command-names :initform nil :accessor channel-view-command-names :type list
                  :documentation "The names and aliases of the commands on the channel.")
   (recalled-input :initform nil :accessor channel-view-recalled-input :type list
                   :documentation "The queue entry now edited in the local composer, including upload references.")
   (held-input :initform nil :accessor channel-view-held-input :type list
               :documentation "The recalled entry held after a rejected attempt to queue the prior draft.")
   (ready-uploads :initform (make-hash-table :test #'equal) :reader channel-view-ready-uploads
                  :documentation "The ready upload references by local pathname for this draft.")
   (upload-connection-id :initform nil :accessor channel-view-upload-connection-id :type (option string)
                         :documentation "The physical connection that owns the ready uploads.")
   (evaluator :initform nil :accessor channel-view-evaluator :type (option client-evaluator)
               :documentation "The local evaluator for the current attachment. Protected by the UI presentation lock.")
   (resync-p :initform nil :accessor channel-view-resync-p :type boolean
             :documentation "Whether the transcript requires a fresh subscription cut.")
   (history-cursor :initform nil :accessor channel-view-history-cursor
                   :documentation "The exclusive cursor for the next older history page.")
   (history-generation :initform 0 :accessor channel-view-history-generation :type (integer 0)
                       :documentation "The history cut, used to discard replies to superseded page requests.")
   (history-fill-p :initform nil :accessor channel-view-history-fill-p :type boolean
                   :documentation "Whether to fill the viewport after a fresh cut or pane expansion.")
   (deletion-operation :initform nil :accessor channel-view-deletion-operation :type (option string)
                       :documentation "The exact Delete ticket being awaited. Protected by the UI presentation lock.")
   (exit :initform nil :accessor channel-view-exit :type list
          :documentation "The exit reason, or NIL while the view runs. Protected by the UI presentation lock.")
   (read-only-p :initarg :read-only-p :reader channel-view-read-only-p :type boolean
                :documentation "Whether the view watches without sending input."))
  (:documentation "A client pane that subscribes to one channel on the shared connection."))

(-> channel-view--finish (channel-view list) null)
(defun channel-view--finish (view exit)
  "End VIEW with EXIT unless it already ends for another reason."
  (with-terminal-ui-locked ((channel-view-ui view))
    (unless (channel-view-exit view)
      (setf (channel-view-exit view) exit)))
  nil)

(-> channel-view--failure (channel-view (or autolith-error world-protocol-error)) null)
(defun channel-view--failure (view condition)
  "Display the public message of CONDITION in VIEW."
  (terminal-ui-append-finalized
   (channel-view-ui view) (list ':view-notice (make-identifier))
   (terminal-failure-line (autolith-error-message condition)))
  nil)

(-> channel-view--show-form (channel-view t) null)
(defun channel-view--show-form (view form)
  "Append the original server FORM as literal text in VIEW."
  (terminal-ui-append-finalized
   (channel-view-ui view) (list ':server-form (make-identifier))
   (terminal-form-entry form))
  nil)

(-> channel-view--transcript-action (channel-view list) null)
(defun channel-view--transcript-action (view action)
  "Resolve a clicked participant on the world service or handle ACTION locally."
  (if (and (eq (first action) ':open-mention) (stringp (second action)))
      (handler-case
          (let* ((mention    (second action))
                 (result     (world-mux-call (channel-subscription-connection view) ':resolve
                                             :channel-id (channel-subscription-identifier view)
                                             :fields     (if (uiop:string-prefix-p "@" mention)
                                                             (list :designator mention)
                                                             (list :participant-id mention))))
                 (identifier (getf result :channel-id)))
            (when (non-empty-string-p identifier)
              (channel-view--finish view (list ':switch :session-id identifier))))
        ((or autolith-error world-protocol-error) (condition)
          (channel-view--failure view condition)))
      (terminal-ui-transcript-action (channel-view-ui view) action))
  nil)

(-> channel-view-create (t string world-terminal-screen &key (:read-only-p boolean) (:incarnation (option string)))
    channel-view)
(defun channel-view-create (connection identifier screen &key read-only-p incarnation)
  "Return a view of channel IDENTIFIER on SCREEN without subscribing yet."
  (let* ((view     (make-instance 'channel-view
                                  :connection  connection
                                  :identifier  identifier
                                  :screen      screen
                                  :read-only-p read-only-p
                                   :topics     (append '(:state :transcript :activities)
                                                       (unless read-only-p
                                                         '(:work-finished :interaction-opened :interaction-updated
                                                           :interaction-settled :evaluation :evaluation-cancelled :judgments)))
                                  :fields      (append (when incarnation (list :incarnation incarnation))
                                                       (list :watches-p   read-only-p
                                                             :approves-p  (not read-only-p)
                                                             :evaluates-p (not read-only-p)))))
         (terminal (pane-terminal-create screen :request-function (lambda (request)
                                                                   (channel-view--finish view request))))
         (ui       (terminal-ui-create :terminal              terminal
                                     :prompt                  *terminal-prompt*
                                     :message-header-prefixes *terminal-message-header-prefixes*
                                     :placeholder             *terminal-placeholder*)))
    (setf (channel-view-ui view) ui
          (channel-view-records view) (terminal-channel-records-create ui)
          (channel-view-interactions view)
          (channel-view-interactions-create
           ui (lambda (id revision action value)
                 (unless *channel-view-answer-connection-id*
                   (world-mux-reject ':unavailable "The channel is not ready to accept the answer."))
                 (channel-view--physical-call view ':answer-interaction
                                              :connection-id *channel-view-answer-connection-id*
                                              :fields        (list :interaction-id id :revision revision :action action :value value))))
          (terminal-ui-action-function ui) (lambda (action) (channel-view--transcript-action view action))
          (terminal-ui-history-function ui)
          (lambda (navigation) (channel-view--navigate-history view navigation)))
    view))

(-> channel-view--close-evaluator (channel-view) null)
(defun channel-view--close-evaluator (view)
  "Close the evaluator for VIEW. Hold the UI presentation lock."
  (when-let ((evaluator (shiftf (channel-view-evaluator view) nil)))
    (client-evaluator-close evaluator))
  nil)

(-> channel-view--evaluate (channel-view list) null)
(defun channel-view--evaluate (view event)
  "Admit a bounded evaluation request for this attachment outside the UI lock."
  (let* ((fields          (rest event))
         (subscription-id (getf fields :subscription-id))
         (connection      (channel-subscription-connection view))
         (connection-id   (getf (world-mux-connection-hello connection) :connection-id))
         (data            (getf fields :data))
         (evaluator       (with-terminal-ui-locked ((channel-view-ui view))
                            (unless (or (channel-view-exit view) (channel-view-read-only-p view))
                              (or (channel-view-evaluator view)
                                  (setf (channel-view-evaluator view)
                                        (make-instance
                                         'client-evaluator
                                         :delivery (lambda (packet)
                                                      (world-mux-call connection ':evaluated
                                                                      :channel-id    (channel-subscription-identifier view)
                                                                      :fields        (list* :subscription-id subscription-id (rest packet))
                                                                      :connection-id connection-id)))))))))
    (when evaluator
      (client-evaluator-start evaluator (cons ':evaluation data))))
  nil)

(defmethod channel-subscription-forget ((view channel-view) &key wire-p reason)
  "Release local services and classify the wire closure of VIEW."
  (with-terminal-ui-locked ((channel-view-ui view))
    (channel-view--close-evaluator view)
    (terminal-ui-set-route-judgments (channel-view-ui view) nil)
    (when wire-p
      (let ((kind (if (consp reason) (getf reason :reason) reason)))
        (unless (terminal-delete-close-p reason (channel-view-deletion-operation view))
          (channel-view--finish
           view (case kind
                  (:channel-exit
                   (cons ':exit (or (and (consp reason) (getf reason :data)) (list :status 0))))
                  (:detached
                   (list ':detached))
                  (otherwise
                   (list ':attachment-lost :kind ':transport-failure
                         :message                "The channel connection closed."))))))))
  nil)

(-> channel-view--show-pending-input (channel-view list) null)
(defun channel-view--show-pending-input (view pending)
  "Show the owned steering and queued entries of PENDING in the terminal of VIEW."
  (flet ((texts (status)
           "Return the texts of the owned entries that have STATUS."
           (loop for entry in (getf pending :entries)
                 when (eq (getf entry :status) status)
                   collect (getf entry :text))))
    (terminal-ui-set-pending-inputs (channel-view-ui view) (texts ':steering) (texts ':queued)))
  nil)

(-> channel-view--set-activities (channel-view list) null)
(defun channel-view--set-activities (view rows)
  "Replace the public job and child rows of VIEW. Hold the UI lock."
  (let ((commands nil)
        (agents   nil))
    (dolist (row rows)
      (when (and (proper-list-p row) (evenp (length row)))
        (case (getf row :kind)
          (:job
           (let ((command (list* :type ':tool row)))
             (when (terminal-command-activity-p command)
               (push command commands))))
          (:child
           (when (and (proper-list-p (getf row :recent-tools)) (terminal-agent-activity-p row))
             (push row agents))))))
    (terminal-ui-set-route-activities (channel-view-ui view) commands agents)))

(-> channel-view--update-activities (channel-view list) null)
(defun channel-view--update-activities (view data)
  "Apply the activity update in DATA without changing unrelated view state."
  (when (plist-schema-p data :keyword-keys-p t)
    (let ((rows (getf data :activities)))
      (when (and (get-properties data '(:activities)) (proper-list-p rows) (<= (length rows) 64))
        (setf (getf (channel-view-state view) :activities) rows)
        (channel-view--set-activities view rows))
      (when (typep (getf data :live-job-count) '(integer 0))
        (setf (getf (channel-view-state view) :live-job-count) (getf data :live-job-count)))))
  nil)

(-> channel-view--set-judgments (channel-view t) null)
(defun channel-view--set-judgments (view rows)
  "Present admitted private judgment ROWS on VIEW. Hold the UI lock."
  (when (and (not (channel-view-read-only-p view)) (proper-list-p rows))
    (terminal-ui-set-route-judgments
     (channel-view-ui view)
     (loop for row in rows
           when (and (proper-list-p row) (evenp (length row))
                     (non-empty-string-p (getf row :id))
                     (stringp (getf row :label))
                     (typep (getf row :elapsed-ms) '(integer 0)))
             collect row)))
  nil)

(-> channel-view--show-interruption (channel-view t t) null)
(defun channel-view--show-interruption (view previous current)
  "Show the interrupt notice on VIEW if the turn state changed from PREVIOUS to a cancelling CURRENT.
Clear the notice if the cancelling turn ended. Hold the UI lock."
  (let ((ui (channel-view-ui view)))
    (cond
      ((eq current previous)
       nil)
      ((eq current ':cancelling)
       (terminal-ui-set-notice ui "interrupting request" :duration-seconds *channel-view-interrupt-notice-seconds*))
      ((eq previous ':cancelling)
       (terminal-ui-set-notice ui nil))))
  nil)

(-> channel-view--report-turn (channel-view list) null)
(defun channel-view--report-turn (view old)
  "Report a turn transition to the terminal. Defer the report while a dialog owns the status."
  (let* ((ui       (channel-view-ui view))
         (dialogs  (channel-view-interactions view))
         (state    (channel-view-state view))
         (previous (getf old :turn-state))
         (outcome  (getf state :turn-exit-status))
         (status   (case (getf state :turn-state)
                     ((:running :cancelling)
                      ':working)
                     (:idle
                      (when (member previous '(:running :cancelling))
                        (terminal--program-status-outcome
                         (or outcome (if (eq previous ':cancelling) 130 0))))))))
    (when status
      (cond
        ((channel-view-interactions-saved-program-status dialogs)
         (setf (channel-view-interactions-saved-program-status dialogs) (list status nil)))
        ((not (eq status (first (terminal-ui-program-status ui))))
         (terminal-ui-report-program-status ui status)))))
  nil)

(-> channel-view--set-turn-timestamps (channel-view list &key (:refresh-p boolean)) null)
(defun channel-view--set-turn-timestamps (view state &key (refresh-p t))
  "Apply timestamp policy from STATE if present. Hold the UI lock."
  (multiple-value-bind (key enabled-p) (get-properties state '(:turn-timestamps-p))
    (when (and key (typep enabled-p 'boolean)
               (terminal-channel-records-set-turn-timestamps (channel-view-records view) enabled-p :refresh-p refresh-p)
               refresh-p)
      (channel-view--refresh-history-bound view)))
  nil)

(-> channel-view--set-state (channel-view list) null)
(defun channel-view--set-state (view state)
  "Install the semantic STATE and update the status and prompt hint for the pane. Hold the UI lock."
  (let* ((ui      (channel-view-ui view))
         (old     (channel-view-state view))
         (title   (getf state :title))
         (usage   (getf state :usage))
         (used    (unless (getf state :inbox-p) (getf usage :context-used)))
         (details (terminal-status-details state))
         (status  (case (getf state :turn-state)
                        (:cancelling
                         "Cancelling")
                        (otherwise
                         (or (getf state :activity) (when (eq (getf state :turn-state) ':running) "Working"))))))
    (when-let ((revision (getf state :completion-revision)))
      (unless (equal revision (channel-view-completion-revision view))
        (setf (channel-view-completion-refresh-p view) t)))
    (setf (channel-view-state view)
          (loop with merged = (copy-list state)
                  for key in '(:queue :compacting-p :annealing-progress :activities :live-job-count :turn-timestamps-p)
                when (and (not (get-properties state (list key))) (get-properties old (list key)))
                  do (setf merged (list* key (getf old key) merged))
                finally (return merged)))
    (channel-view--set-turn-timestamps view state)
    (channel-view--show-interruption view (getf old :turn-state) (getf state :turn-state))
    (multiple-value-bind (key compacting-p) (get-properties state '(:compacting-p))
      (when (and key (typep compacting-p 'boolean))
        (terminal-ui-set-compacting ui compacting-p)))
    (multiple-value-bind (key progress) (get-properties state '(:annealing-progress))
      (when key
        (terminal-ui-set-annealing-progress ui progress)))
    (channel-view--update-activities view state)
    (when (get-properties state '(:inbox-p))
      (setf (terminal-ui-placeholder ui) (if (getf state :inbox-p)
                                            *terminal-inbox-placeholder*
                                            *terminal-placeholder*)))
    (when (stringp title)
      (setf (terminal-ui-program-status-title-function ui) (lambda () title)))
    (channel-view--report-turn view old)
    (setf (terminal-ui-status-position-suppressed-p ui) (not (non-empty-string-p (getf state :model))))
    (terminal-ui-set-idle-status-details ui details)
    (terminal-ui-set-status ui status :details        (and status (cons (terminal-span ':status-dim "  ") details))
                                      :elapsed-ms     (or (getf state :elapsed-ms) 0)
                                      :worked-seconds (getf state :worked-seconds))
    (terminal-ui-set-context-usage ui :used             used
                                      :window           (and used (getf usage :context-limit))
                                      :compaction-limit (and used (getf usage :compaction-limit))
                                      :estimated-p      (and used (not (getf usage :context-measured-p))))
    (when (get-properties state '(:queue))
      (channel-view--show-pending-input view (getf state :queue))))
  nil)

(defmethod channel-subscription-delivery-error ((view channel-view) packet condition)
  "Display the original PACKET after a frontend callback signals CONDITION."
  (declare (ignore condition))
  (channel-view--show-form view packet))

(defmethod channel-subscription-unhandled-event ((view channel-view) packet)
  "Display the original PACKET for an unsupported server form."
  (channel-view--show-form view packet))

(defmethod channel-subscription-prepare-attachment ((view channel-view) cut &key replay-p)
  "Apply CUT. Keep the resident transcript if the route resumes."
  (declare (ignore replay-p))
  (let* ((resumed-p (eq (getf cut :status) ':resumed))
         (snapshot  (getf cut :snapshot))
         (history   (getf snapshot :history))
         (state     (getf snapshot :state))
         (ui        (channel-view-ui view)))
    (with-terminal-ui-locked (ui)
      (unless (channel-view-exit view)
        (incf (channel-view-history-generation view))
        (setf (channel-view-completion-refresh-p view) t
              (pane-terminal-completion-snapshot (terminal-ui-terminal ui)) nil)
        (terminal-ui--end-completion ui)
        (terminal-ui--clear-completions ui)
        (channel-view--close-evaluator view)
        (setf (channel-view-interaction-connection-id view) nil)
        (terminal-ui-set-route-judgments ui nil)
        (channel-view-interactions-close (channel-view-interactions view))
        (channel-view--show-pending-input view nil)
        (unless resumed-p
          (channel-view--set-turn-timestamps view state :refresh-p nil)
          (terminal-channel-records-reset (channel-view-records view)
                                          (getf history :records) (getf snapshot :streams))
          (setf (channel-view-history-cursor view) (and (getf history :more-p) (getf history :next-cursor))
                (channel-view-resync-p view) nil
                (channel-view-history-fill-p view) t)
          (channel-view--refresh-history-bound view)
          (channel-view--set-state view state)))))
  nil)

(defmethod channel-subscription-attachment-ready ((view channel-view) cut connection-id)
  "Apply CUT after replay and record CONNECTION-ID before presenting private state."
  (let* ((resumed-p (eq (getf cut :status) ':resumed))
         (state     (getf (getf cut :snapshot) :state))
         (dialogs   (unless (channel-view-read-only-p view)
                      (loop for item in (getf (if resumed-p cut state) :interactions)
                            for full = (channel-view--complete-request view item)
                            when full collect full))))
    (with-terminal-ui-locked ((channel-view-ui view))
      (unless (channel-view-exit view)
        (when (and resumed-p (get-properties cut '(:state)))
          (channel-view--set-state view (getf cut :state)))
        (unless (channel-view-read-only-p view)
          ;; The current dialog cut supersedes retained dialog events on resume.
          (setf (channel-view-interaction-connection-id view) connection-id)
          (channel-view--set-judgments view (getf cut :judgments))
          (channel-view-interactions-reset (channel-view-interactions view) dialogs)))))
  nil)

(defmethod channel-subscription-present-event ((view channel-view) event)
  "Apply one ordered semantic EVENT. The UI lock serializes it with local input."
  (let* ((fields (rest event))
         (topic  (getf fields :topic))
         (data   (getf fields :data))
         (ui     (channel-view-ui view)))
    (when (and (member topic '(:interaction-opened :interaction-updated))
               (channel-view-interaction-connection-id view)
               (not (setf data (channel-view--complete-request view data))))
      (return-from channel-subscription-present-event nil))
    (if (eq topic ':evaluation)
        (channel-view--evaluate view event)
        (with-terminal-ui-locked (ui)
          (unless (channel-view-exit view)
            (case topic
              (:transcript
               (terminal-ui-note-status-progress ui)
               (if (member (getf data :op) '(:insert :replace :append))
                   (unless (channel-view-resync-p view)
                     (if (eq (terminal-channel-records-apply (channel-view-records view) data) ':resync)
                         (setf (channel-view-resync-p view) t)
                         (channel-view--refresh-history-bound view)))
                   (channel-view--show-form view event)))
              (:state
               (if (and (eq (first data) ':queue) (null (cddr data)))
                   (progn
                     (setf (getf (channel-view-state view) :queue) (getf data :queue))
                     (channel-view--show-pending-input view (getf data :queue)))
                   (channel-view--set-state view data)))
              (:activities
               (channel-view--update-activities view data))
              (:judgments
               (when (channel-view-interaction-connection-id view)
                 (channel-view--set-judgments view data)))
              ((:interaction-opened :interaction-updated :interaction-settled)
               (when (channel-view-interaction-connection-id view)
                 (channel-view-interactions-apply (channel-view-interactions view) topic data)))
              (:evaluation-cancelled
               (when-let ((evaluator (channel-view-evaluator view)))
                 (client-evaluator-cancel evaluator (getf data :id))))
              (:work-finished
               nil)
              (otherwise
               (channel-view--show-form view event)))))))
  nil)


;;;; -- The View as an Input Port --

(defmethod input-port-turn-active-p ((view channel-view))
  "Return whether the latest semantic state says that the channel is working."
  (with-terminal-ui-locked ((channel-view-ui view))
    (not (null (member (getf (channel-view-state view) :turn-state) '(:running :cancelling))))))

(defmethod input-port-follow-up-editing-p ((view channel-view))
  "Return whether the local composer holds a recalled queue entry."
  (not (null (channel-view-recalled-input view))))

(defmethod input-port-complete-type ((view channel-view) text)
  "Classify TEXT with the local Lisp reader. Report a call of a command on the channel as :COMMAND."
  (multiple-value-bind (type complete-p) (call-next-method)
    (let ((form (and (eq type ':lisp)
                     (not (input-async-lisp-p text))
                     (application-client--read-invocation text))))
      (values (if (and form (member (string-downcase (first form)) (channel-view-command-names view)
                                    :test #'string=))
                  ':command
                  type)
              complete-p))))

(-> channel-view--refresh-completions (channel-view) null)
(defun channel-view--refresh-completions (view)
  "Fetch the requested operation catalogue outside the UI lock. Discard a superseded reply."
  (let* ((ui         (channel-view-ui view))
         (generation (with-terminal-ui-locked (ui)
                       (when (and (not (channel-view-exit view)) (not (channel-view-read-only-p view))
                                  (shiftf (channel-view-completion-refresh-p view) nil))
                         (channel-view-history-generation view)))))
    (when generation
      (let* ((catalogue (handler-case (channel-subscription-call view ':operations)
                          ((or autolith-error world-protocol-error) ()
                            nil)))
             (entries   (getf catalogue :completions))
             (revision  (getf catalogue :revision)))
        (with-terminal-ui-locked (ui)
          (unless catalogue
            (setf (channel-view-completion-refresh-p view) t))
          (when (and revision (not (channel-view-exit view))
                     (= generation (channel-view-history-generation view))
                     (or (not (channel-view-completion-refresh-p view))
                         (equal revision (getf (channel-view-state view) :completion-revision))))
            (setf (channel-view-completion-revision view) revision
                  (channel-view-completion-refresh-p view) nil
                  (channel-view-command-names view) (getf catalogue :command-names))
            (unless (equal entries (terminal-ui-completions ui))
              (setf (terminal-ui-completions ui) entries)
              (terminal-ui--end-completion ui)
              (terminal-ui--clear-completions ui)
              (when (and (terminal-ui-started-p ui) (not (terminal-ui-live-output-suspended-p ui)))
                (channel-view--paint view))))))))
  nil)

(-> channel-view--complete-items (channel-view list) (values list boolean))
(defun channel-view--complete-items (view request)
  "Return the valid completion entries for REQUEST and whether more entries exist."
  (let ((page (channel-subscription-call view ':complete :kind  (getf request :kind)
                                                         :query (getf request :query)
                                                         :limit (getf request :limit))))
    (values (loop for entry in (getf page :items)
                  for item = (list :name (getf entry :name) :argument (getf entry :argument)
                                   :description (or (getf entry :description) "") :primary (getf entry :primary))
                  when (terminal-completion-p item)
                    collect item)
            (not (null (getf page :more-p))))))

(-> channel-view--complete-token (channel-view string (integer 0) &key (:requests list)) (values list list))
(defun channel-view--complete-token (view text cursor &key requests)
  "Return the entries for the token before CURSOR in TEXT and the requests that return more entries.

REQUESTS replaces the initial requests for mentions and paths."
  (multiple-value-bind (start end token) (terminal-path-token text cursor)
    (unless (and token (> cursor start))
      (return-from channel-view--complete-token (values nil nil)))
    (let ((items nil)
          (next  nil))
      (dolist (request (or requests
                           (loop for kind in (if (find #\/ token) '(:path) '(:mention :path))
                                 collect (list :kind kind :query (subseq text (1+ start) cursor) :limit 64))))
        (multiple-value-bind (entries more-p) (channel-view--complete-items view request)
          (let ((kind (getf request :kind)))
            (setf items
                  (nconc items
                         (loop for item in entries
                               collect (list* :kind kind :token-start start :token-end end :submit-p nil
                                              (if (eq kind ':path)
                                                  (let ((entry (copy-list item)))
                                                    (setf (getf entry :name)
                                                          (concatenate 'string "@" (getf item :name)))
                                                    entry)
                                                  item)))))
            (when more-p
              (push (list :kind kind :query (getf request :query) :limit (* 2 (getf request :limit))
                          :automatic-p (null entries))
                    next)))))
      (values items (nreverse next)))))

(-> channel-view--completion-display-data (list) list)
(defun channel-view--completion-display-data (items)
  "Return the names, argument hints and descriptions displayed for remote ITEMS."
  (mapcar (lambda (item)
            (list (getf item :name) (getf item :argument) (getf item :description)))
          items))

(-> channel-view--complete (channel-view &key (:refresh-p boolean) (:paint-p boolean)) null)
(defun channel-view--complete (view &key refresh-p (paint-p t))
  "Fetch matches outside the UI lock and install them only for the same draft."
  (let* ((ui       (channel-view-ui view))
         (terminal (terminal-ui-terminal ui)))
    (multiple-value-bind (text cursor generation dismissed-p)
        (with-terminal-ui-locked (ui)
          (let* ((editor   (terminal-ui-editor ui))
                 (text     (line-editor-text editor))
                 (cursor   (line-editor-cursor editor))
                 (snapshot (pane-terminal-completion-snapshot terminal)))
            (unless (or (terminal-ui-completion-active-p ui) (terminal-path-token text cursor))
              (setf (pane-terminal-completion-snapshot terminal) nil))
            (unless (or (channel-view-exit view) (channel-view-read-only-p view)
                        (terminal-ui-completion-active-p ui)
                        (channel-view-interactions-open-p (channel-view-interactions view))
                        (and (not refresh-p) (equal text (first snapshot)) (eql cursor (second snapshot))))
              (values text cursor (channel-view-history-generation view)
                      (terminal-ui-completion-dismissed-p ui)))))
      (when (and text (terminal-path-token text cursor))
        (multiple-value-bind (items requests)
            (handler-case (channel-view--complete-token view text cursor)
              ((or autolith-error world-protocol-error) ()
                (values nil nil)))
          (with-terminal-ui-locked (ui)
            (let ((editor (terminal-ui-editor ui)))
              (when (and (not (channel-view-exit view))
                         (= generation (channel-view-history-generation view))
                         (not (terminal-ui-completion-active-p ui))
                         (eql dismissed-p (terminal-ui-completion-dismissed-p ui))
                         (not (channel-view-interactions-open-p (channel-view-interactions view)))
                         (equal text (line-editor-text editor)) (= cursor (line-editor-cursor editor)))
                (multiple-value-bind (before supplied-p preview) (terminal-completion-matches terminal ui)
                  (declare (ignore supplied-p))
                  (setf (pane-terminal-completion-snapshot terminal) (list text cursor items requests)
                        (terminal-ui-completion-more-function ui)
                        (lambda ()
                          (when (fourth (pane-terminal-completion-snapshot terminal))
                            (setf (pane-terminal-completion-more-p terminal) t)
                            t)))
                  (terminal-ui--clear-completions ui)
                  (when (and paint-p (terminal-ui--completion-offered-p ui)
                             (not (equal (channel-view--completion-display-data (or before preview))
                                         (channel-view--completion-display-data items))))
                    (terminal-ui--paint-live ui))))))))))
  nil)

(-> channel-view--completion-current-p (terminal-ui list) boolean)
(defun channel-view--completion-current-p (ui snapshot)
  "Return whether SNAPSHOT still describes the current completion query."
  (let ((editor (terminal-ui-editor ui)))
    (and snapshot (not (terminal-ui-completion-dismissed-p ui))
         (if (terminal-ui-completion-active-p ui)
             (equal (first snapshot) (terminal-ui-completion-prefix ui))
             (and (equal (first snapshot) (line-editor-text editor))
                  (eql (second snapshot) (line-editor-cursor editor))))
         t)))

(-> channel-view--complete-more (channel-view) null)
(defun channel-view--complete-more (view)
  "Fetch the requested larger windows outside the UI lock. Also enlarge a window that returned no entries."
  (let* ((ui       (channel-view-ui view))
         (terminal (terminal-ui-terminal ui)))
    (multiple-value-bind (snapshot generation pending)
        (with-terminal-ui-locked (ui)
          (let* ((snapshot   (pane-terminal-completion-snapshot terminal))
                 (explicit-p (shiftf (pane-terminal-completion-more-p terminal) nil))
                 (requests   (if explicit-p
                                 (fourth snapshot)
                                 (remove-if-not (lambda (request) (getf request :automatic-p))
                                                (fourth snapshot)))))
            (when (and requests (channel-view--completion-current-p ui snapshot)
                       (not (channel-view-exit view))
                       (not (channel-view-interactions-open-p (channel-view-interactions view))))
              (values snapshot (channel-view-history-generation view) requests))))
      (when snapshot
        (handler-case
            (multiple-value-bind (items requests)
                (channel-view--complete-token view (first snapshot) (second snapshot) :requests pending)
              (with-terminal-ui-locked (ui)
                (when (and (eq snapshot (pane-terminal-completion-snapshot terminal))
                           (= generation (channel-view-history-generation view))
                           (channel-view--completion-current-p ui snapshot)
                           (not (channel-view-exit view))
                           (not (channel-view-interactions-open-p (channel-view-interactions view))))
                  (let* ((repeated (mapcar (lambda (request) (getf request :kind)) pending))
                         (combined (loop for kind in '(:mention :path)
                                         for entries = (if (member kind repeated) items (third snapshot))
                                         append (remove-if-not (lambda (entry) (eq kind (getf entry :kind)))
                                                               entries))))
                    (setf (pane-terminal-completion-snapshot terminal)
                          (list (first snapshot) (second snapshot) combined
                                (append (remove-if (lambda (request) (member (getf request :kind) repeated))
                                                   (fourth snapshot))
                                        requests)))
                    (terminal-ui--set-completion-items ui combined)
                    (terminal-ui--paint-live ui)))))
          ((or autolith-error world-protocol-error) ()
            nil)))))
  nil)

(defparameter *channel-view-upload-chunk-bytes* (* 2 1024 1024)
  "The most decoded image bytes in one upload request.")

(-> channel-view--upload-failure (channel-view string) nil)
(defun channel-view--upload-failure (view message)
  "Report a local upload failure without changing the composer of VIEW."
  (error 'world-terminal-error :message message :operation ':upload
                              :session-id (channel-subscription-identifier view)))

(-> channel-view--physical-id (channel-view) (option string))
(defun channel-view--physical-id (view)
  "Return the negotiated identity of the current physical connection of VIEW."
  (getf (world-mux-connection-hello (channel-subscription-connection view)) :connection-id))

(-> channel-view--confirm-delete (channel-view list) boolean)
(defun channel-view--confirm-delete (view scope)
  "Ask locally for consent to delete every channel in SCOPE."
  (let ((channels (getf scope :channels)))
    (multiple-value-bind (action selection)
        (channel-view-pick
         view (list :kind    ':picker
                    :title   (format nil "Delete ~A (~D channel~:P)?"
                                     (terminal-delete-label scope) (length channels))
                    :content (list :default-id "cancel"
                                   :choices    (list* (list :id "cancel" :label "Cancel")
                                                     (list :id "delete" :label "Delete" :description "Delete all listed channels")
                                                     (loop for id in channels
                                                           collect (list :id (concatenate 'string "channel:" id) :label id))))))
      (and (eq action ':result) (equal selection "delete")))))

(-> channel-view--delete (channel-view (option string)) null)
(defun channel-view--delete (view target)
  "Resolve TARGET, ask locally, and follow only the exact physical Delete receipt."
  (let* ((route (terminal-delete-route view))
         (scope (terminal-delete-resolve view route target))
         (ui    (channel-view-ui view)))
    (when (channel-view--confirm-delete view scope)
      (when-let ((ticket (with-terminal-ui-locked (ui)
                           (unless (channel-view-exit view)
                             (let ((ticket (terminal-delete-begin view route ':delete-channel
                                                                  :fields (terminal-delete-fields scope))))
                               (setf (channel-view-deletion-operation view) (world-mux-ticket-operation-id ticket))
                               ticket)))))
        (unwind-protect
             (handler-case
                 (let ((receipt (terminal-delete-await route ticket scope)))
                   (if-let ((destination (getf receipt :destination)))
                     (channel-view--finish view (list ':deleted-switch :session-id destination))
                     (terminal-ui-set-notice ui "Channel deleted." :duration-seconds 4)))
               (world-mux-request-error (condition)
                 (let* ((operation-id (world-mux-ticket-operation-id ticket))
                        (details      (world-mux-request-error-details condition))
                        (reason       (with-lock-held ((world-mux-connection-lock (world-mux-route-connection route)))
                                         (or (world-mux-route-received-close-reason route)
                                             (world-mux-route-close-reason route))))
                        (message      (autolith-error-message condition)))
                   (if reason
                       (channel-view--finish
                        view (if (and (terminal-delete-close-p reason operation-id)
                                      (equal (getf details :operation-id) operation-id)
                                      (equal (getf details :source) (channel-subscription-identifier view))
                                      (eq (getf details :source-available-p) t))
                                 (list ':retry-deletion-source :message message)
                                 (list ':attachment-lost :message message)))
                       (channel-view--failure view condition))))
               ((or world-mux-interrupted channel-subscription-unavailable) (condition)
                 (channel-view--finish view (list ':attachment-lost :kind ':transport-failure
                                                 :message                 "The deletion outcome is unknown."))
                 (channel-view--failure view condition)))
          (with-terminal-ui-locked (ui)
            (setf (channel-view-deletion-operation view) nil))))))
  nil)

(-> channel-view--physical-call (channel-view keyword &key (:connection-id (option string)) (:fields list)) t)
(defun channel-view--physical-call (view method &key connection-id fields)
  "Call METHOD without moving connection-owned values to a replacement connection."
  (let ((route (with-lock-held ((channel-subscription-lock view))
                 (channel-subscription--check-open view)
                 (channel-subscription-route view))))
    (world-mux-call (channel-subscription-connection view) method
                    :channel-id (channel-subscription-identifier view)
                    :connection-id connection-id :route route :fields fields)))

(-> channel-view--upload (channel-view pathname (option string)) string)
(defun channel-view--upload (view path connection-id)
  "Stream PATH in bounded binary chunks. Return only a finished resource ID."
  (handler-case
      (with-open-file (input path :element-type '(unsigned-byte 8))
        (let ((size (file-length input)))
          (unless (and size (<= 1 size *image-input-maximum-source-bytes*))
            (channel-view--upload-failure view "Image uploads must be between 1 byte and 1 GiB."))
          (let ((bytes       (make-array (min size *channel-view-upload-chunk-bytes*)
                                         :element-type '(unsigned-byte 8)))
                (resource-id nil))
            (loop for offset from 0 below size by (length bytes)
                  for count = (min (length bytes) (- size offset))
                  for end = (+ offset count)
                  for more-p = (< end size)
                  do (unless (and (= count (read-sequence bytes input :end count))
                                  (or more-p (null (read-byte input nil nil))))
                       (channel-view--upload-failure view "The image changed while it was read."))
                     (let* ((content (usb8-array-to-base64-string
                                      (if (= count (length bytes)) bytes (subseq bytes 0 count))))
                            (reply   (channel-view--physical-call
                                      view ':upload :connection-id connection-id
                                      :fields                      (list* :content content :more-p more-p
                                                                          (if resource-id
                                                                              (list :resource-id resource-id :offset offset)
                                                                              (list :name (file-namestring path))))))
                            (id      (getf reply :resource-id)))
                       (unless (and (non-empty-string-p id) (or (null resource-id) (equal resource-id id))
                                    (eql end (getf reply :size)) (eql more-p (getf reply :more-p)))
                         (channel-view--upload-failure view "The server returned an invalid image upload result."))
                       (setf resource-id id))
                  finally (return resource-id)))))
    ((or file-error stream-error) ()
     (channel-view--upload-failure view "The local image could not be read."))))

(-> channel-view--local-setting (channel-view keyword &optional t) list)
(defun channel-view--local-setting (view name &optional (value nil supplied-p))
  "Set the terminal setting NAME to VALUE if supplied and return its value as styled text."
  (let ((setting (configuration-setting *configuration* name)))
    (if supplied-p
        (progn
          (when (eq name ':terminal-theme)
            (terminal-theme-find value))
          (setf (config name) value)
          (when (eq name ':terminal-theme)
            (terminal-ui-set-theme (channel-view-ui view) value))
          (append (application-lisp--source-entry (format nil "(config ~(~S~))" name))
                  (list (terminal-span ':success " => "))
                  (application-lisp--value-spans (prin1-to-string (config name)))))
        (list (terminal-span ':notice
                             (format nil "~A is ~A (~A). ~A"
                                     (setting-label setting)
                                     (setting-render-value setting (config name))
                                     (application--setting-source-text
                                      (configuration-setting-source *configuration* name) setting)
                                     (setting-documentation setting)))))))

(-> channel-view--local-action (channel-view list) (option function))
(defun channel-view--local-action (view form)
  "Return a local action for literal FORM or NIL for server evaluation."
  (cond
    ((and (eq (first form) 'setkey)
          (every (lambda (item)
                   (or (typep item '(or null keyword string))
                       (and (consp item) (eq (first item) 'quote) (proper-list-p item) (= (length item) 2))))
                 (rest form)))
     (lambda ()
       (apply #'setkey (loop for item in (rest form) collect (if (consp item) (second item) item)))))
    ((and (eq (first form) 'settings)
          (case (second form)
            (:terminal-theme
             (or (= (length form) 2) (and (= (length form) 3) (keywordp (third form)))))
            (:boot-screen-linger-p
             (or (= (length form) 2) (and (= (length form) 3) (typep (third form) 'boolean))))))
     (lambda () (apply #'channel-view--local-setting view (rest form))))
    ((equal form '(help :keybinds))
     (lambda ()
       (let ((ui (channel-view-ui view)))
         (terminal-ui--markdown-render
          (list :source (application-help--keybinds-document *configuration*) :finished-p t)
          80
          :base-directory (terminal-ui--completion-root ui)))))
    ((equal form '(onboard))
     (lambda () (channel-view-onboard view)))
    ((equal form '(settings))
     (lambda () (channel-view--settings view)))
    ((equal form '(permissions))
     (lambda () (channel-view--pick-permissions view)))
    ((and (eq (first form) 'model) (eq (second form) ':provider)
          (= (length form) 3) (stringp (third form)))
     (lambda () (channel-view-pick-model view :provider (third form) :effort-p t)))
    ((and (eq (first form) 'open)
          (or (null (rest form)) (and (= (length form) 2) (stringp (second form)))))
     (lambda () (channel-view--open-target view (second form))))
    ((equal form '(new))
     (lambda ()
       (let ((id (world-client-open (channel-subscription-connection view) :new-p t :switch-p t
                                    :directory (getf (channel-view-state view) :workspace))))
         (channel-view--finish view (list ':switch :session-id id)))))
    ((equal form '(exit))
     (lambda () (channel-view--finish view (list ':detached))))
    ((equal form '(rename))
     (lambda () (channel-view--draft-call view "rename" (channel-view--pick-target view ':rename))))
    ((equal form '(model))
     (lambda () (channel-view-pick-model view :effort-p t)))
    ((equal form '(effort))
     (lambda () (channel-view-pick-effort view)))
    ((and (eq (first form) 'auth) (<= (length form) 3)
          (typep (second form) '(or null string)) (typep (third form) '(or null keyword)))
     (lambda () (channel-view-sign-in view :provider (second form) :method (third form))))
    ((equal form '(facts))
     (lambda () (channel-view-facts view)))
    ((and (= (length form) 2) (member (first form) '(fact why)) (stringp (second form)))
     (lambda () (channel-view-facts view :identifier (second form))))))

(-> channel-view--local-command (channel-view string) boolean)
(defun channel-view--local-command (view source)
  "Run SOURCE locally if recognized and return true. Report ordinary operations to the server."
  (multiple-value-bind (delete-p target) (terminal-delete-invocation source)
    (when delete-p
      (channel-view--delete view target)
      (return-from channel-view--local-command t)))
  (let* ((form   (application-client--read-invocation source))
         (action (channel-view--local-action view form)))
    (when action
      (channel-subscription-call view ':user-operation :source source)
      (multiple-value-bind (status text)
          (handler-case
              (let ((result (funcall action)))
                (when (and result (rest form) (member (first form) '(help settings)))
                  (terminal-ui-append-finalized (channel-view-ui view) (list ':local (make-identifier)) result))
                (values ':ok
                        (case (if (and (eq (first form) 'settings) (rest form)) nil (first form))
                          ((model effort settings)
                           nil)
                          (setkey
                           (application-lisp-render-value result))
                          (otherwise
                           "NIL"))))
            ((or configuration-error terminal-theme-error) (condition)
              (values ':aborted (princ-to-string condition)))
            ((or autolith-error world-protocol-error) (condition)
              (values ':error (autolith-error-message condition))))
        (channel-subscription-call view ':user-operation :source source :status status :text text))
      t)))

(-> channel-view--catalogue (channel-view) list)
(defun channel-view--catalogue (view)
  "Read the records for one catalogue revision on VIEW."
  (loop with offset = 0
        with revision = nil
        with topology = nil
        with records = nil
        for page = (world-mux-call (channel-subscription-connection view) ':catalogue
                                   :fields (list :revision revision :topology-revision topology :offset offset))
        do (if (getf page :stale-p)
               (setf offset 0 revision nil topology nil records nil)
               (progn
                 (dolist (record (getf page :records)) (push record records))
                 (setf revision (getf page :revision)
                       topology (getf page :topology-revision)
                       offset (getf page :next-offset))
                 (unless offset (return (nreverse records)))))))

(-> channel-view--channel-choices (list string) list)
(defun channel-view--channel-choices (records current)
  "Group channels in RECORDS by repository. Omit home if it is CURRENT."
  (let ((group nil)
        (open  (make-hash-table :test 'equal)))
    (dolist (row records)
      (when (and (eq (getf row :kind) ':status) (getf row :state))
        (setf (gethash (getf row :channel-id) open) t)))
    (loop for row in records
          for id = (getf row :channel-id)
          for name = (getf row :name)
          for item = (case (getf row :kind)
                       (:workspace
                        (setf group (format nil "~A · ~A" name (uiop:ensure-directory-pathname (getf row :path))))
                        nil)
                       (:home
                        (unless (equal id current)
                          (list :id id :label *world-inbox-designator* :description "messages for you")))
                       (:channel
                        (list :id id :group group
                              :label       (format nil "~A~A" (make-string (* 2 (getf row :depth)) :initial-element #\Space)
                                             (or name (getf row :title) (getf row :display-id)))
                              :description (format nil "~@[~A · ~]~A~:[~; · open~]" (and name (getf row :title))
                                                   (getf row :channel-path) (gethash id open)))))
          when item collect item)))

(-> channel-view--agent-choices (list) list)
(defun channel-view--agent-choices (records)
  "Return unambiguous rename targets for the resident agents in RECORDS."
  (let ((agents   (loop for row in records
                      when (and (eq (getf row :participant-kind) ':agent) (getf row :channel-id)) collect row))
        (channels (make-hash-table :test 'equal)))
    (dolist (row records)
      (when (member (getf row :kind) '(:home :channel))
        (setf (gethash (getf row :channel-id) channels) row)))
    (loop for agent in agents
          for name = (getf agent :name)
          for id = (getf agent :channel-id)
          for channel = (gethash id channels)
          for path = (getf channel :channel-path)
          when (and channel name)
            collect (list :label       name
                          :id          (cond
                                        ((= 1 (count name agents :key (lambda (item) (getf item :name)) :test #'equalp))
                                         name)
                                        ((= 1 (count id agents :key (lambda (item) (getf item :channel-id)) :test #'equal))
                                         path)
                                        (t
                                         (conversation-identifier-display (getf agent :participant-id))))
                          :description (format nil "in ~@[~A · ~]~A" (getf channel :title) path)))))

(-> channel-view--draft-call (channel-view string (option string)) null)
(defun channel-view--draft-call (view operator target)
  "Start a call to OPERATOR with TARGET and place the cursor inside its empty string."
  (when target
    (let ((ui   (channel-view-ui view))
          (text (format nil "(~A ~S \"\")" operator target)))
      (with-terminal-ui-locked (ui)
        (let ((editor (terminal-ui-editor ui)))
          (when (and (zerop (length (line-editor-text editor))) (not (terminal-ui-image-attachments ui))
                     (not (channel-view-recalled-input view)))
            (line-editor-set-text editor text :cursor (- (length text) 2))
            (terminal-ui--paint-live ui))))))
  nil)

(-> channel-view--pick-target (channel-view keyword) (option string))
(defun channel-view--pick-target (view purpose)
  "Choose a destination or rename target for PURPOSE on VIEW."
  (let* ((current (channel-subscription-identifier view))
         (records (channel-view--catalogue view))
         (choices (if (eq purpose ':rename)
                      (channel-view--agent-choices records)
                      (channel-view--channel-choices records current))))
    (unless choices
      (terminal-ui-append-finalized (channel-view-ui view) (list ':view-notice (make-identifier))
                                    (terminal-notice-line (if (eq purpose ':rename) "no agents exist" "no other channels exist")))
      (return-from channel-view--pick-target nil))
    (loop
      (multiple-value-bind (action id)
          (channel-view-pick view (list :kind ':picker :removable-p (eq purpose ':open)
                                        :title   (ecase purpose
                                                  (:open
                                                    "switch channel")
                                                  (:rename
                                                    "rename which agent?"))
                                        :content (list :choices choices :search-p t :default-id (and (eq purpose ':open) current)
                                                       :hint (when (eq purpose ':open)
                                                               (list (terminal-span ':legend-accent "Enter")
                                                                     (terminal-span ':legend-dim " select ")
                                                                     (terminal-span ':legend-accent "Delete")
                                                                     (terminal-span ':legend-dim " remove ")
                                                                     (terminal-span ':legend-accent "Escape")
                                                                     (terminal-span ':legend-dim " cancel"))))))
        (case action
          (:result
           (return id))
          (:remove
           (channel-view--local-command view (format nil "(delete ~S)" id))
           (when (channel-view-exit view) (return nil))
           (setf choices (channel-view--channel-choices (channel-view--catalogue view) current))
           (unless choices (return nil)))
          (otherwise
           (return nil)))))))

(-> channel-view--pick-permissions (channel-view) null)
(defun channel-view--pick-permissions (view)
  "Select an available permission mode on VIEW."
  (let* ((state   (channel-view-state view))
         (choices (loop for (mode choice description) in (application--permission-mode-catalogue)
                        when (member mode (getf state :permission-modes))
                          collect (list :id choice :label (string-downcase (symbol-name choice))
                                        :description (if (eq mode (getf state :permission-mode))
                                                         (concatenate 'string "current; " description)
                                                         description)))))
    (multiple-value-bind (status choice)
        (channel-view-pick view (list :kind ':picker :title "command permissions" :content (list :choices choices)))
      (when (eq status ':result)
        (channel-subscription-call view ':invoke :operation "permissions" :arguments (list choice)))))
  nil)

(-> channel-view--open-target (channel-view (option string)) null)
(defun channel-view--open-target (view designator)
  "Switch VIEW to DESIGNATOR or ask for a channel if it is NIL."
  (let* ((current (channel-subscription-identifier view))
         (target  (if designator
                      (getf (world-mux-call (channel-subscription-connection view) ':resolve
                                            :channel-id current :fields (list :designator designator)) :channel-id)
                      (channel-view--pick-target view ':open))))
    (when target
      (if (equal current target)
          (terminal-ui-append-finalized (channel-view-ui view) (list ':view-notice (make-identifier))
                                        (terminal-notice-line (format nil "already in channel ~A"
                                                                      (conversation-identifier-display current))))
          (channel-view--finish view (list ':switch :session-id target)))))
  nil)

(-> channel-view--requeue (channel-view string list &key (:uploads list)) list)
(defun channel-view--requeue (view text retained &key uploads)
  "Submit edited TEXT and UPLOADS with the queue source returned on the original subscription."
  (let* ((route  (with-lock-held ((channel-subscription-lock view))
                   (channel-subscription--check-open view)
                   (channel-subscription-route view)))
         (ticket (world-mux-begin-call (channel-subscription-connection view) ':submit
                                       :channel-id    (channel-subscription-identifier view)
                                       :connection-id (getf retained :connection-id)
                                       :route         route
                                       :fields        (list :text text :source (getf retained :source) :uploads uploads)))
         (reply  (channel-view--await-admission view ticket))
         (held   (channel-view-held-input view)))
    ;; After wraparound the resubmitted draft precedes the held entry under a new ID.
    (when (getf held :wrapped-p)
      (setf (gethash (getf reply :submission-id) (getf held :earlier-ids)) t))
    reply))

(-> channel-view--submit (channel-view (or string user-message-input) &key (:steer-p boolean) (:retained list)) list)
(defun channel-view--submit (view payload &key steer-p retained)
  "Send PAYLOAD with retained and local attachments. Cache ready IDs until admission."
  (let* ((connection-id (channel-view--physical-id view))
         (ready         (channel-view-ready-uploads view))
         (images        (user-message-input-image-pathnames payload))
         (uploads       (getf retained :uploads)))
    (when (and (not uploads) (not images)
               (channel-view--local-command view (user-message-input-text payload)))
      (return-from channel-view--submit nil))
    (unless (equal connection-id (channel-view-upload-connection-id view))
      (clrhash ready)
      (setf (channel-view-upload-connection-id view) connection-id))
    (when (and uploads (not (equal connection-id (getf retained :connection-id))))
      (channel-view--upload-failure view "The recalled attachments expired when the connection changed."))
    (let* ((new-uploads (loop for path in images
                              collect (or (gethash path ready)
                                          (setf (gethash path ready) (channel-view--upload view path connection-id)))))
           (all-uploads (append uploads new-uploads))
           (text        (user-message-input-text payload)))
      (handler-case
          (prog1 (if (and (not steer-p) (getf retained :source)
                          (equal connection-id (getf retained :connection-id)))
                     (channel-view--requeue view text retained :uploads all-uploads)
                     (channel-subscription-submit
                      view text :steer-p        steer-p
                                :source         (unless steer-p ':queue)
                                :uploads        all-uploads
                                :connection-id  (when all-uploads connection-id)
                                :await-function #'channel-view--await-admission))
            (when new-uploads (clrhash ready)))
        (world-mux-request-error (condition)
          (when (and new-uploads (eq (world-mux-request-error-code condition) ':not-found))
            (clrhash ready))
          (error condition))))))

(-> channel-view--show-recalled (channel-view list) null)
(defun channel-view--show-recalled (view entry)
  "Replace the composer text with the text from ENTRY. Report the number of retained attachments, if any."
  (let ((ui (channel-view-ui view)))
    (setf (channel-view-recalled-input view) entry)
    (terminal-ui-set-input ui (getf entry :text))
    (when-let ((uploads (getf entry :uploads)))
      (terminal-ui-set-notice ui (format nil "Recalled ~D image attachment~:P." (length uploads))
                              :duration-seconds 4)))
  nil)

(-> channel-view--withdraw-follow-up (channel-view list) list)
(defun channel-view--withdraw-follow-up (view retained)
  "Withdraw the newest owned follow-up before RETAINED, wrapping to the newest if needed."
  (let* ((connection-id (channel-view--physical-id view))
         (pending       (getf (channel-view--physical-call view ':state :connection-id connection-id) :queue))
         (ids           (loop for entry in (getf pending :entries)
                              when (eq (getf entry :status) ':queued) collect (getf entry :submission-id)))
         (earlier       (getf retained :earlier-ids))
         (previous      (when earlier (find-if (lambda (id) (gethash id earlier)) ids :from-end t)))
         (id            (or previous (first (last ids)))))
    (when id
      (let ((before (make-hash-table :test #'equal)))
        (loop for other in ids until (equal other id) do (setf (gethash other before) t))
        (list* :connection-id connection-id :earlier-ids before :wrapped-p (not previous)
               (channel-view--physical-call view ':cancel-input :connection-id connection-id
                                                               :fields        (list :submission-id id :return-draft-p t)))))))

(-> channel-view--recall (channel-view &key (:draft (or null string user-message-input))) boolean)
(defun channel-view--recall (view &key draft)
  "Recall a follow-up and keep both drafts if the server refuses DRAFT."
  (let* ((retained (channel-view-recalled-input view))
         (entry    (or (channel-view-held-input view) (channel-view--withdraw-follow-up view retained))))
    (when entry
      (setf (channel-view-held-input view) entry)
      (when (and draft (or (getf retained :uploads) (non-empty-string-p (user-message-input-text draft))
                           (user-message-input-image-pathnames draft)))
        (channel-view--submit view draft :retained retained))
      (channel-view--show-recalled view (shiftf (channel-view-held-input view) nil))
      t)))

(-> channel-view--finish-draft (channel-view) null)
(defun channel-view--finish-draft (view)
  "Clear the recalled metadata and restore any queue entry held after a failed cycle."
  (clrhash (channel-view-ready-uploads view))
  (setf (channel-view-recalled-input view) nil)
  (when-let ((entry (shiftf (channel-view-held-input view) nil)))
    (channel-view--show-recalled view entry))
  nil)

(-> channel-view--interrupt-turn (channel-view) boolean)
(defun channel-view--interrupt-turn (view)
  "Request interruption of the turn observed on the ready writable route for VIEW."
  (multiple-value-bind (token route connection-id)
      (with-terminal-ui-locked ((channel-view-ui view))
        (let ((token    (getf (channel-view-state view) :turn-token))
              (ready-id (channel-view-interaction-connection-id view)))
          (when (and (not (channel-view-exit view)) ready-id
                     (non-empty-string-p token) (<= (length token) 64))
            (with-lock-held ((channel-subscription-lock view))
              (when (and (not (channel-subscription-closing-p view))
                         (equal ready-id (channel-subscription-connection-id view)))
                (values token (channel-subscription-route view) ready-id))))))
    (when (and token route)
      (handler-case
          (world-mux-call (channel-subscription-connection view) ':interrupt-turn
                          :channel-id (channel-subscription-identifier view)
                          :connection-id connection-id :route route
                          :fields     (list :turn-token token))
        (world-mux-request-error (condition)
          (unless (member (world-mux-request-error-code condition) '(:conflict :unavailable))
            (channel-view--failure view condition)))
        (world-mux-interrupted () nil))
      t)))

(-> channel-view-facts (channel-view &key (:query (option string)) (:identifier (option string))) null)
(defun channel-view-facts (view &key query identifier)
  "Browse facts locally while remote interactions retain input priority."
  (let* ((ui      (channel-view-ui view))
         (dialogs (channel-view-interactions view))
         (manager (fact-manager-create ui (lambda (method &rest fields)
                                             (apply #'channel-subscription-call view method fields))
                                       :query query :identifier identifier)))
    (unwind-protect
         (progn
           (with-terminal-ui-locked (ui)
             (setf (channel-view-interactions-local-fact-manager dialogs) manager)
             (channel-view--paint view))
           (loop until (with-terminal-ui-locked (ui) (or (channel-view-exit view) (fact-manager-closed-p manager)))
                 do (channel-view--step view)))
      (with-terminal-ui-locked (ui)
        (setf (channel-view-interactions-local-fact-manager dialogs) nil)
        (channel-view-interactions-paint dialogs))))
  nil)

(defmethod input-port-apply ((view channel-view) action &optional payload)
  "Translate ACTION to a semantic channel method or handle it locally."
  (let ((ui (channel-view-ui view)))
    (cond
      ((member action '(:detach :end-of-input))
       (channel-view--finish view (list ':detached))
       t)
      ((channel-view-read-only-p view)
       (when (member action '(:submit :queue :command))
         (terminal-ui-set-notice ui *channel-view-read-only-notice* :duration-seconds 4))
       nil)
      (t
       (handler-case
          (case action
            ((:submit :queue)
             (channel-view--submit view payload :steer-p (eq action ':submit)
                                   :retained             (channel-view-recalled-input view))
             (channel-view--finish-draft view)
             t)
            (:command
             (channel-view--submit view payload :steer-p t)
             t)
            (:escape
             (channel-view--interrupt-turn view))
            (:edit-queue
             (channel-view--recall view))
            (:cycle-queue
             (channel-view--recall view :draft payload))
            (:cleared
             (channel-view--finish-draft view)
             t))
         ((or autolith-error world-protocol-error) (condition)
           (channel-view--failure view condition)
           nil))))))


;;;; -- Running a View --
(-> channel-view--pending-pane-size (channel-view) (values integer integer boolean))
(defun channel-view--pending-pane-size (view)
  "Apply pending terminal geometry. Return the pane rows, columns, and whether the UI needs a resize."
  (let ((screen (channel-view-screen view))
        (pane   (terminal-ui-terminal (channel-view-ui view))))
    (when (shiftf *terminal-resize-pending-p* nil)
      (world-terminal-screen-refresh-size screen))
    (world-terminal-screen-take-resize screen)
    (multiple-value-bind (rows columns) (world-terminal-screen-pane-size screen)
      (values rows columns
              (not (and (= rows (terminal-rows pane)) (= columns (terminal-columns pane))))))))

(-> channel-view--follow-size (channel-view) null)
(defun channel-view--follow-size (view)
  "Resize the pane for VIEW locally and repaint any dialog at the new size."
  (multiple-value-bind (rows columns changed-p) (channel-view--pending-pane-size view)
    (when changed-p
      (let* ((ui   (channel-view-ui view))
             (pane (terminal-ui-terminal ui)))
        (with-terminal-ui-locked (ui)
          ;; Wider lines can expose older rows even at the same height.
          (when (and (or (> rows (terminal-rows pane)) (> columns (terminal-columns pane)))
                     (clinedi:transcript-viewport-following-p (terminal-ui-viewport ui)))
            (setf (channel-view-history-fill-p view) t))
          (terminal-ui-resize ui columns :rows rows)
          (channel-view-interactions-paint (channel-view-interactions view))))))
  nil)

(-> channel-view--refresh (channel-view) null)
(defun channel-view--refresh (view)
  "Resubscribe with a fresh cut after a transcript discontinuity.
Call this from the view loop, outside the UI presentation lock. Do not call it
from a subscription presentation callback."
  (let ((ui (channel-view-ui view)))
    (when (with-terminal-ui-locked (ui)
            (when (and (not (channel-view-exit view)) (channel-view-resync-p view))
              (channel-view-interactions-close (channel-view-interactions view))
              (setf (terminal-ui-live-output-suspended-p ui) t)))
      (unwind-protect
           (handler-case
               (progn
                 (channel-subscription-refresh view :replay-p t)
                 (channel-view--refresh-completions view))
             ((or autolith-error world-protocol-error) (condition)
               (channel-view--finish view (list ':attachment-lost :kind ':transport-failure
                                                :message                (autolith-error-message condition)))))
        (with-terminal-ui-locked (ui)
          (setf (terminal-ui-live-output-suspended-p ui) nil)))
      (channel-view--fill-initial-history view)
      (with-terminal-ui-locked (ui)
        (unless (channel-view-exit view)
          (channel-view--paint view)))))
  nil)

(-> channel-view--drop-disconnected-judgments (channel-view) null)
(defun channel-view--drop-disconnected-judgments (view)
  "Clear private rows after loss of the physical connection that delivered them."
  (let ((ui (channel-view-ui view)))
    (with-terminal-ui-locked (ui)
      (when (terminal-ui-judgments ui)
        (let ((connection (channel-subscription-connection view)))
          (unless (with-lock-held ((world-mux-connection-lock connection))
                    (and (world-mux-connection-physical-ready-p connection)
                         (not (world-mux-connection-reason connection))
                         (equal (channel-view-interaction-connection-id view)
                                (getf (world-mux-connection-hello connection) :connection-id))))
            (terminal-ui-set-route-judgments ui nil))))))
  nil)

(-> channel-view--read-input (channel-view &key (:dialog-only-p boolean)) boolean)
(defun channel-view--read-input (view &key dialog-only-p)
  "Process one pending event and return true if one was read.
During submission, leave composer input queued and never start a nested submission."
  (let* ((ui      (channel-view-ui view))
         (pane    (terminal-ui-terminal ui))
         (dialogs (channel-view-interactions view)))
    (unless (and (with-terminal-ui-locked (ui)
                   (and (or (not dialog-only-p) (channel-view-interactions-entries dialogs))
                        (not (channel-view-interactions-waiting-p dialogs))))
                 (terminal-input-ready-p pane))
      (return-from channel-view--read-input nil))
    (let ((event (pane-terminal--read-event pane)))
      (cond
        ((null event)
         nil)
        ((and (consp event) (eq (first event) ':switch))
         (channel-view--finish view event))
        ((member event '(:detach :stream-end))
         (channel-view--finish view (list ':detached)))
        ((let ((*channel-view-answer-connection-id*
                 (with-terminal-ui-locked (ui) (channel-view-interaction-connection-id view))))
           (channel-view-interactions-dispatch dialogs event))
         nil)
        ((channel-view--pick-event view event)
         nil)
        ((and (not dialog-only-p) (channel-view--tour-event view event))
         nil)
        ((not dialog-only-p)
         (when (member event '(:complete :complete-previous))
           (channel-view--complete view :refresh-p t :paint-p nil))
         (terminal-ui-dispatch-event ui view event)
         (channel-view--complete-more view)
         (channel-view--complete view))))
    t))

(-> channel-view--await-admission (channel-view world-mux-ticket) list)
(defun channel-view--await-admission (view ticket)
  "Answer dialogs on the terminal thread while waiting for the submission reply.
The server can request an answer before it admits the submitted command."
  (let* ((connection (channel-subscription-connection view))
         (lock       (world-mux-connection-lock connection))
         (ui         (channel-view-ui view)))
    (flet ((ready-p ()
             "Check for a reply or connection loss while holding LOCK."
             (not (null (or (world-mux-ticket-outcome ticket) (world-mux-connection-reason connection))))))
      (loop until (with-lock-held (lock) (ready-p))
            do (when (with-terminal-ui-locked (ui) (channel-view-exit view))
                 ;; Release any unanswered dialog that requires this route.
                 (channel-subscription-close view)
                 (return))
               (channel-view--follow-size view)
               (unless (channel-view--read-input view :dialog-only-p t)
                 (with-lock-held (lock)
                   (unless (ready-p)
                     (condition-wait (world-mux-connection-changed connection) lock
                                     :timeout *channel-view-poll-seconds*))))))
    (world-mux-await-call connection ticket)))

(-> channel-view--step (channel-view) null)
(defun channel-view--step (view)
  "Update the pane and process one waiting local input event."
  (let ((screen (channel-view-screen view))
        (ui     (channel-view-ui view)))
    (channel-view--drop-disconnected-judgments view)
    (world-terminal-screen-tick screen)
    (channel-view--follow-size view)
    (channel-view--refresh view)
    (channel-view--refresh-completions view)
    (channel-view--fill-initial-history view)
    (terminal-ui-refresh-status ui)
    (terminal-ui-fullscreen--autoscroll-tick ui)
    (unless (channel-view--read-input view)
      (channel-view--complete-more view)
      (sleep *channel-view-poll-seconds*)))
  nil)

(-> channel-view--pick-event (channel-view t) boolean)
(defun channel-view--pick-event (view event)
  "Handle EVENT for the local dialog on VIEW and return true if it consumed the event."
  (let ((dialogs (channel-view-interactions view))
        (ui      (channel-view-ui view)))
    (with-terminal-ui-locked (ui)
      (when-let ((entry (channel-view-interactions-local-picker dialogs)))
        (unless (channel-view-interactions-entries dialogs)
          (when (and (eq event ':delete) (getf (channel-view-interaction-descriptor entry) :removable-p))
            (when-let ((id (clinedi:selection-session-selected-id (channel-view-interaction-picker entry))))
              (setf (channel-view-interactions-selection dialogs) (list ':remove id)))
            (return-from channel-view--pick-event t))
          (let* ((pane   (terminal-ui-terminal ui))
                 (answer (channel-view-interaction--event entry event :height (max 1 (- (terminal-rows pane) 2)))))
            (case (third answer)
              ((:choose :submit)
               (setf (channel-view-interactions-selection dialogs) (list ':result (fourth answer))))
              (:cancel
               (setf (channel-view-interactions-selection dialogs) (list ':cancelled nil)))
              (otherwise
               (channel-view-interactions-paint dialogs)))))
        t))))

(-> channel-view-pick (channel-view list) (values keyword t))
(defun channel-view-pick (view descriptor)
  "Return the picker outcome and the selected ID, or NIL if no item was selected."
  (channel-view--dialog view (list* :actions       '((:id :choose) (:id :cancel))
                                    :answer-schema '((:action :choose :schema (:type :string))
                                                     (:action :cancel :schema (:type :null)))
                                    descriptor)))

(-> channel-view--dialog (channel-view list &key (:poll (option function))) (values keyword t))
(defun channel-view--dialog (view descriptor &key poll)
  "Show DESCRIPTOR and return the local outcome and answer. Call POLL outside the UI lock
until it returns a result or the user leaves the dialog. Remote dialogs take priority."
  (let* ((ui      (channel-view-ui view))
         (dialogs (channel-view-interactions view))
         (entry   (channel-view-interaction--create descriptor ui)))
    (unwind-protect
         (progn
           (with-terminal-ui-locked (ui)
             (setf (channel-view-interactions-selection dialogs) nil
                   (channel-view-interactions-local-picker dialogs) entry)
             (channel-view-interactions-paint dialogs))
           (loop
             (with-terminal-ui-locked (ui)
               (when (or (channel-view-exit view) (not (eq entry (channel-view-interactions-local-picker dialogs))))
                 (return (values ':disconnected nil)))
               (when-let ((selection (channel-view-interactions-selection dialogs)))
                 (return (values (first selection) (second selection)))))
             (when poll
               (when-let ((result (funcall poll)))
                 (return (values ':result result))))
             (channel-view--step view)))
      (with-terminal-ui-locked (ui)
        (channel-view-interaction--clear entry)
        (setf (channel-view-interactions-local-picker dialogs) nil
              (channel-view-interactions-selection dialogs) nil)
        (channel-view-interactions-paint dialogs)))))

(-> channel-view--model-choices (list (option string)) list)
(defun channel-view--model-choices (catalog provider)
  "Return the choices in CATALOG for PROVIDER or for the current and credentialed providers."
  (let ((filter (and provider (provider--canonical-name provider)))
        (active (getf catalog :provider)))
    (loop for item in (getf catalog :items)
          for name = (getf item :provider)
          for id = (getf item :selection-id)
          for current-p = (and (equal name active) (equal (getf item :id) (getf catalog :model)))
          when (if filter
                   (equal name filter)
                   (or (equal name active) (getf item :credential-stored-p)))
            collect (list :id id :label id :group name :current-p current-p
                          :model (getf item :id) :provider name
                          :description (format nil "~{~A~^; ~}"
                                               (remove nil (list (when current-p "current")
                                                                 (getf item :description))))))))

(-> channel-view-pick-effort (channel-view) keyword)
(defun channel-view-pick-effort (view)
  "Select and apply a reasoning effort on VIEW. Return :RESULT, :CANCELLED or :DISCONNECTED."
  (handler-case
      (let* ((settings (getf (channel-subscription-call view ':settings) :items))
             (record   (find "reasoning-effort" settings :key (lambda (item) (getf item :name)) :test #'equal))
             (current  (getf record :value))
             (choices  (loop for effort in (getf record :options)
                             collect (list :id effort :label effort
                                           :description (if (equal effort current) "current" "")))))
        (unless choices
          (terminal-ui-append-finalized (channel-view-ui view) (list ':view-notice (make-identifier))
                                        (terminal-notice-line "No supported reasoning efforts exist."))
          (return-from channel-view-pick-effort ':cancelled))
        (multiple-value-bind (status effort)
            (channel-view-pick view (list :kind ':picker :title "pick the reasoning effort"
                                          :content (list :choices choices :search-p t :default-id current)))
          (when (eq status ':result)
            (channel-subscription-call view ':invoke :operation "effort" :arguments (list effort)))
          status))
    ((or channel-subscription-unavailable world-mux-interrupted) ()
      ':disconnected)))

(-> channel-view-pick-model (channel-view &key (:provider (option string)) (:effort-p boolean)
                                               (:only-if-unselected-p boolean) (:default-p boolean)) keyword)
(defun channel-view-pick-model (view &key provider effort-p only-if-unselected-p default-p)
  "Select and apply a model on VIEW, optionally restricted to PROVIDER.
If ONLY-IF-UNSELECTED-P is true, return :RESULT without a picker if a model is set.
If DEFAULT-P is true, also save the choice for new channels.
If EFFORT-P is true, offer the supported efforts after applying the model.
Return :RESULT, :CANCELLED or :DISCONNECTED. Cancelling effort keeps the selected model."
  (handler-case
      (let ((catalog (channel-subscription-call view ':models)))
        (when (and only-if-unselected-p (non-empty-string-p (getf catalog :model)))
          (return-from channel-view-pick-model ':result))
        (let* ((choices (channel-view--model-choices catalog provider))
               (current (find-if (lambda (item) (getf item :current-p)) choices)))
          (unless choices
            (terminal-ui-append-finalized (channel-view-ui view) (list ':view-notice (make-identifier))
                                          (terminal-notice-line "No registered provider models exist."))
            (return-from channel-view-pick-model ':cancelled))
          (multiple-value-bind (status id)
              (channel-view-pick view (list :kind ':picker :title "pick the model"
                                            :content (list :choices choices :visible-count 15 :search-p t
                                                           :default-id (getf current :id))))
            (when (eq status ':result)
              (let ((choice (find id choices :test #'equal :key (lambda (item) (getf item :id)))))
                (channel-subscription-call view ':invoke :operation "model"
                                           :arguments               (list (getf choice :model) ':provider (getf choice :provider))))
              (when default-p
                (channel-subscription-call view ':set-setting :name "model" :value id))
              (when (and effort-p (eq (channel-view-pick-effort view) ':disconnected))
                (return-from channel-view-pick-model ':disconnected)))
            status)))
    ((or channel-subscription-unavailable world-mux-interrupted) ()
      ':disconnected)))

(-> channel-view--present-notes (channel-view &key (:notice (option string)) (:client-version (option string))) null)
(defun channel-view--present-notes (view &key notice client-version)
  "Show NOTICE, server warnings and any version mismatch below the transcript."
  (let* ((ui      (channel-view-ui view))
         (hello   (world-mux-connection-hello (channel-subscription-connection view)))
         (version (getf hello :server-version)))
    (when notice
      (terminal-ui-append-finalized ui (list ':view-notice (make-identifier))
                                    (terminal-failure-line notice)))
    (dolist (warning (getf hello :startup-warnings))
      (terminal-ui-append-finalized ui (list ':view-notice (make-identifier))
                                    (terminal-failure-line (format nil "Warning: ~A" warning))))
    (when (and (non-empty-string-p version) (non-empty-string-p client-version)
               (not (string= client-version version)))
      (terminal-ui-append-finalized
       ui (list ':view-notice (make-identifier))
       (terminal-notice-line
        (format nil "Client/server version mismatch: client Autolith ~A, world server Autolith ~A."
                (bounded-string client-version :limit 64) (bounded-string version :limit 64))))))
  nil)

(-> channel-view--paint (channel-view) null)
(defun channel-view--paint (view)
  "Paint the current dialog or the transcript. Hold the UI lock."
  (if (channel-view-interactions-open-p (channel-view-interactions view))
      (channel-view-interactions-paint (channel-view-interactions view))
      (terminal-ui--paint-live (channel-view-ui view)))
  nil)

(-> channel-view--boot (channel-view &key (:notice (option string)) (:linger-p boolean)) null)
(defun channel-view--boot (view &key notice linger-p)
  "Run the boot screen and request onboarding only if the user chooses the presentation."
  (let ((ui (channel-view-ui view)))
    (case (terminal-ui-boot-sequence
           ui :linger-p linger-p :notice notice
              :halted-function (lambda ()
                                 (with-terminal-ui-locked (ui) (channel-view-exit view)))
              :resize-callback (lambda (target)
                                 (declare (ignore target))
                                 (multiple-value-bind (rows columns changed-p)
                                     (channel-view--pending-pane-size view)
                                   (when changed-p (cons rows columns)))))
      (:interrupt
       (channel-view--finish view (list ':detached)))
      (:start
       (unless (or (channel-view-read-only-p view)
                   (with-terminal-ui-locked (ui) (channel-view-exit view)))
         (handler-case (channel-view-onboard view :new-only-p t)
           (world-mux-request-error (condition)
             (unless (eq (world-mux-request-error-code condition) ':unavailable)
               (channel-view--failure view condition)))
           ((or autolith-error world-protocol-error) (condition)
             (channel-view--failure view condition)))))))
  nil)

(-> channel-view--save-draft (channel-view) null)
(defun channel-view--save-draft (view)
  "Store the unsent editor text, attachments, and cursor for VIEW on the client screen."
  (let ((ui     (channel-view-ui view))
        (screen (channel-view-screen view)))
    (with-terminal-ui-locked (ui)
      (let* ((editor (terminal-ui-editor ui))
             (input  (terminal-ui--submission-input ui (copy-seq (line-editor-text editor))))
             (draft  (list :input input :cursor (line-editor-cursor editor)
                           :recalled (channel-view-recalled-input view)
                           :held     (channel-view-held-input view))))
        (with-lock-held ((world-terminal-screen-lock screen))
          (setf (gethash (channel-subscription-identifier view) (world-terminal-screen-channel-drafts screen))
                draft)))))
  nil)

(-> channel-view--restore-draft (channel-view) null)
(defun channel-view--restore-draft (view)
  "Restore the saved composer state for VIEW."
  (let* ((screen (channel-view-screen view))
         (draft  (with-lock-held ((world-terminal-screen-lock screen))
                   (gethash (channel-subscription-identifier view) (world-terminal-screen-channel-drafts screen))))
         (ui     (channel-view-ui view)))
    (when draft
      (with-terminal-ui-locked (ui)
        (setf (channel-view-recalled-input view) (getf draft :recalled)
              (channel-view-held-input view) (getf draft :held))
        (terminal-ui--set-draft-input ui (getf draft :input))
        (let* ((editor (terminal-ui-editor ui))
               (text   (line-editor-text editor)))
          (line-editor-set-text editor text :cursor (min (getf draft :cursor (length text)) (length text)))))))
  nil)

(-> channel-view--submit-initial-input (channel-view list) null)
(defun channel-view--submit-initial-input (view input)
  "Send INPUT through VIEW. Keep the draft if admission fails."
  (when input
    (let ((payload    (getf input :payload))
          (admitted-p nil))
      (unwind-protect
           (setf admitted-p (input-port-apply view (getf input :action) payload))
        (unless admitted-p
          (terminal-ui-set-input (channel-view-ui view) payload)))))
  nil)

(-> channel-view--release (channel-view t boolean) null)
(defun channel-view--release (view resize-watch completed-p)
  "Release VIEW. If COMPLETED-P is true, signal the first cleanup error."
  (let ((ui          (channel-view-ui view))
        (first-error nil))
    (flet ((release (function)
             "Call FUNCTION and save the first error so the other releases can run."
             (handler-case (funcall function)
               (error (condition)
                 (unless first-error (setf first-error condition))))))
      (with-terminal-ui-locked (ui)
        (channel-view--finish view (list ':detached))
        (release (lambda () (channel-view-interactions-close (channel-view-interactions view))))
        ;; Detaching leaves the turn running on the server.
        (when (and completed-p (member (first (channel-view-exit view)) '(:detached :switch))
                   (terminal-ui-started-p ui)
                   (member (first (terminal-ui-program-status ui)) '(:working :blocked)))
          (release (lambda () (terminal-ui-report-program-status ui ':idle))))
        (release (lambda () (channel-view--save-draft view))))
      (when resize-watch
        (setf *terminal-resize-pending-p* t)
        ; mallet:suppress no-ignore-errors -- Release the resize watch on a best-effort basis.
        (ignore-errors (platform-unwatch-terminal-resize *platform* resize-watch)))
      (release (lambda () (channel-subscription-close view)))
      (release (lambda () (terminal-ui-stop ui))))
    (when (and first-error completed-p)
      (error first-error)))
  nil)

(-> channel-view-run
    (channel-view &key (:attached-function (option function)) (:notice (option string))
                  (:client-version (option string)) (:boot-p boolean) (:boot-linger-p boolean)
                  (:wait-function (option function)) (:initial-input list) (:update-notice (option string)))
    list)
(defun channel-view-run
    (view &key attached-function notice client-version boot-p boot-linger-p wait-function initial-input update-notice)
  "Serve the attached terminal for VIEW and return the exit reason.

If supplied, WAIT-FUNCTION runs the attach thunk and returns after it completes.
Call ATTACHED-FUNCTION on the thread running this function after the initial
transcript and input history have loaded."
  (let* ((ui           (channel-view-ui view))
         (screen       (channel-view-screen view))
         (terminal     (world-terminal-screen-terminal screen))
         (resize-watch nil)
         (completed-p  nil))
    (unless (terminal--terminal-mode-or-nil terminal)
      (error 'world-terminal-error :message "Opening a channel requires an interactive terminal."
             :operation ':attach :session-id (channel-subscription-identifier view)))
    (unwind-protect
         (progn
           (with-terminal-ui-locked (ui)
             (setf (terminal-ui-live-output-suspended-p ui) t)
             (channel-view--restore-draft view))
           (flet ((attach ()
                    "Subscribe and load the initial input history."
                    (channel-subscription-attach view :replay-p t)
                    (channel-view--refresh-completions view)
                    (channel-view--load-input-history view)))
             (if wait-function (funcall wait-function #'attach) (attach)))
           (terminal-start terminal)
           (setf resize-watch
                 (platform-watch-terminal-resize *platform*
                                                 (lambda () (setf *terminal-resize-pending-p* t))))
           (channel-view--follow-size view)
           (channel-view--present-notes view :notice notice :client-version client-version)
           (when attached-function (funcall attached-function))
           (let* ((boot-p      (and boot-p (not (world-terminal-screen-wait-input-p screen))))
                  (boot-notice (and boot-p boot-linger-p update-notice)))
             (when (and update-notice (not boot-notice))
               (terminal-ui-append-finalized ui (list ':view-notice (make-identifier))
                                             (terminal-notice-line update-notice)))
             (terminal-ui-start ui)
             (when boot-p (channel-view--boot view :notice boot-notice :linger-p boot-linger-p)))
           (channel-view--follow-size view)
           (with-terminal-ui-locked (ui)
             (setf (terminal-ui-live-output-suspended-p ui) nil
                   (channel-view-history-fill-p view) t))
           (channel-view--fill-initial-history view)
           (with-terminal-ui-locked (ui)
             (unless (channel-view-exit view)
               (channel-view--paint view)))
           (unless (with-terminal-ui-locked (ui) (channel-view-exit view))
             (channel-view--submit-initial-input view initial-input))
           (channel-view--complete view)
           (loop until (with-terminal-ui-locked (ui) (channel-view-exit view))
                 do (channel-view--step view))
           (setf completed-p t)
           (let ((exit (channel-view-exit view)))
             (case (first exit)
               (:detached
                nil)
               (:exit
                (rest exit))
               (otherwise
                exit))))
      (channel-view--release view resize-watch completed-p))))
