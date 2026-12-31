(in-package #:autolith)

;;;; -- World-Terminal Tests --

(-> test-world-terminal--show-rows
    (world-terminal-screen list
     &key (:height integer) (:width integer) (:cursor-row integer) (:cursor-column integer)
          (:cursor-visible-p t) (:whole-screen-p t))
    null)
(defun test-world-terminal--show-rows
    (screen rows
     &key height width (cursor-row 0) (cursor-column 0) (cursor-visible-p t) whole-screen-p)
  "Show ROWS, a pane's display rows from its top, as SCREEN's frame of HEIGHT by WIDTH."
  (world-terminal-screen-show-frame screen
                                (clinedi:make-frame-snapshot rows :height height :width width)
                                :cursor-row       cursor-row
                                :cursor-column    cursor-column
                                :cursor-visible-p cursor-visible-p
                                :whole-screen-p   whole-screen-p))

(-> test-world-terminal-screen-paints-frames () null)
(defun test-world-terminal-screen-paints-frames ()
  "Test a client painting its pane's frames on its own terminal."
  (let* ((terminal (make-instance 'recording-terminal :columns 40 :rows 8))
         (screen   (world-terminal-screen-create :terminal terminal)))
    (flet ((output ()
             "Return everything written to the client terminal so far."
             (apply #'concatenate 'string (reverse (recording-terminal-chunks terminal))))

           (show (&rest rows)
             "Show ROWS as the pane's frame."
             (test-world-terminal--show-rows screen rows :height 8 :width 40
                                                     :cursor-row 3 :cursor-column 1)))
      (test-assert (and (not (world-terminal-screen-active-p screen))
                        (zerop (length (output))))
                   "a screen without a frame leaves the terminal alone")
      (show "hello" "" "world")
      (test-assert (and (world-terminal-screen-active-p screen)
                        (search (alternate-screen-enter-sequence) (output))
                        (search "hello" (output))
                        (search "world" (output)))
                   "the first frame takes the screen and paints its rows")
      (setf (recording-terminal-chunks terminal) nil)
      (show "bye" "" "world")
      (test-assert (and (search "bye" (output)) (not (search "world" (output))))
                   "a later frame repaints only the rows that changed")
      (setf (recording-terminal-chunks terminal) nil)
      (world-terminal-screen-resized screen)
      (test-assert (and (search "bye" (output)) (search "world" (output)))
                   "a resize repaints the whole frame")
      (world-terminal-screen-close screen)
      (test-assert (and (not (world-terminal-screen-active-p screen))
                        (search (alternate-screen-leave-sequence) (output)))
                   "closing gives the screen back")
      (world-terminal-screen-close screen)
      (test-assert (= 1 (count-if (lambda (chunk) (search (alternate-screen-leave-sequence) chunk))
                                  (recording-terminal-chunks terminal)))
                   "closing an inactive screen writes nothing")))
  (dolist (phase '(:enter :leave))
    (let* ((terminal (make-instance 'recording-terminal :columns 40 :rows 8))
           (screen   (world-terminal-screen-create :terminal terminal))
           (write    (symbol-function 'terminal--write))
           (failure  (make-condition 'terminal-error :operation ':write
                                                     :message   "Injected screen transition failure."))
           (control  (ecase phase
                       (:enter
                        (alternate-screen-enter-sequence))
                       (:leave
                        (alternate-screen-leave-sequence)))))
      (test-call-with-function-replacements
       (list (list 'terminal--write
                   (lambda (destination text)
                     (funcall write destination text)
                     (when (string= control text)
                       (error failure)))))
       (lambda ()
         (test-assert
          (eq failure
              (handler-case
                  (progn
                    (test-world-terminal--show-rows screen '("hello") :height 8 :width 40)
                    (when (eq phase ':leave)
                      (world-terminal-screen-close screen)))
                (terminal-error (condition) condition)))
          "The caller receives the original transition failure")))
      (when (eq phase ':leave)
        (test-assert (not (terminal-started-p terminal))
                     "Native input stops even if alternate screen release fails"))
      (world-terminal-client-screen-release screen)
      (test-assert (and (not (terminal-started-p terminal))
                        (not (world-terminal-screen-active-p screen))
                        (= 1 (count (alternate-screen-leave-sequence)
                                    (recording-terminal-chunks terminal) :test #'string=)))
                   "Finalization releases a failed entry and does not issue duplicate release")))
  nil)

(defclass world-terminal-tests-panel ()
  ((rows
    :initarg       :rows
    :reader        world-terminal-tests-panel-rows
    :type          list
    :documentation "The fixed rows the test panel shows."))
  (:documentation "A side panel of fixed rows for client screen tests."))

(defmethod screen-panel-width ((panel world-terminal-tests-panel) columns)
  "Ten columns, however wide the terminal."
  (declare (ignore columns))
  10)

(defmethod screen-panel-click ((panel world-terminal-tests-panel) column row)
  "Ask to switch from the first row, redraw from the second, and ignore the rest."
  (declare (ignore column))
  (case row
    (1
     (list ':switch :session-id "bnext1"))
    (2
     ':redraw)
    (otherwise
     nil)))

(defmethod screen-panel-minimum-columns ((panel world-terminal-tests-panel))
  "Sixty columns."
  60)

(defmethod screen-panel-refresh ((panel world-terminal-tests-panel))
  "Nothing changes."
  nil)

(defmethod screen-panel-rows ((panel world-terminal-tests-panel) terminal &key height width focused-p)
  "Return HEIGHT rows padded to WIDTH."
  (declare (ignore terminal focused-p))
  (loop for index below height
        collect (format nil "~vA" width (or (nth index (world-terminal-tests-panel-rows panel)) ""))))

(-> test-world-terminal-screen-loading () null)
(defun test-world-terminal-screen-loading ()
  "Paint pending navigation in the channel pane and require the next channel's full frame."
  (dolist (columns '(90 40))
    (let* ((terminal (make-instance 'recording-terminal :columns columns :rows 8 :styled-p t))
           (panel    (make-instance 'world-terminal-tests-panel :rows '("sidebar")))
           (screen   (world-terminal-screen-create :terminal terminal :panel panel))
           (text     "Loading channel")
           (name     "Ada 雪"))
      (unwind-protect
           (progn
             (test-world-terminal--show-rows screen '("previous" "" "" "old row")
                                         :height 8 :width columns :whole-screen-p t)
             (setf (recording-terminal-chunks terminal) nil)
             (world-terminal-screen-show-loading screen text :agent-name name)
             (test-assert (and (world-terminal-screen-active-p screen)
                               (null (world-terminal-screen-frame screen))
                               (not (third (world-terminal-screen-cursor screen))))
                          "loading keeps terminal ownership but drops the old frame and cursor")
             (test-assert (eq (world-terminal-screen-painted-layout screen)
                              (if (> columns 70) ':beside ':session))
                          "loading reveals the docked sidebar or the narrow channel pane")
             (test-assert (some (lambda (chunk) (search text chunk))
                                (recording-terminal-chunks terminal))
                          "the pending operation is painted before a channel can answer")
             (world-terminal-screen-show-loading screen text :step 4 :description "initializing"
                                                        :agent-name name)
             (let* ((rows    (clinedi:frame-snapshot-rows (world-terminal-screen--loading-frame screen)))
                    (heading (find-if (lambda (row) (search text row)) rows)))
               (test-assert (some (lambda (row) (find #\━ row)) rows)
                            "completed milestones fill the loading bar")
               (test-assert (and heading
                                 (search (concatenate 'string text " " name)
                                         (clinedi:ansi-strip heading))
                                 (search (concatenate 'string (terminal-style-sequence ':brand) text)
                                         heading)
                                 (search (concatenate 'string (terminal-style-sequence ':agent-name) name)
                                         heading)
                                 (not (equal (terminal-style-sequence ':brand)
                                             (terminal-style-sequence ':agent-name))))
                            "the loading heading uses a distinct color for the destination name"))
             (setf (terminal-columns terminal) 24
                   (recording-terminal-chunks terminal) nil)
             (world-terminal-screen-resized screen)
             (test-assert (and (recording-terminal-chunks terminal)
                               (null (world-terminal-screen-frame screen))
                               (= 24 (clinedi:frame-snapshot-width
                                      (world-terminal-screen--loading-frame screen))))
                          "resizing repaints loading without establishing a channel frame")
             (multiple-value-bind (height width) (world-terminal-screen-pane-size screen)
               (test-world-terminal--show-rows screen '("ready") :height height :width width)
               (test-assert (equalp (clinedi:frame-snapshot-rows (world-terminal-screen-frame screen))
                                    #("ready" "" "" "" "" "" "" ""))
                            "the new channel replaces loading without rows from the previous channel")
               (test-assert (null (world-terminal-screen-loading screen))
                            "the destination's frame ends loading")))
        (world-terminal-screen-close screen))))
  (let* ((terminal (make-instance 'recording-terminal))
         (screen   (world-terminal-screen-create :terminal terminal)))
    (world-terminal-screen-show-loading screen "pending navigation")
    (test-assert (null (recording-terminal-chunks terminal))
                 "loading paints only a screen the client already owns")
    (unwind-protect
         (progn
           (world-terminal-screen-show-loading screen "startup" :start-p t)
           (test-assert (and (world-terminal-screen-active-p screen)
                             (world-terminal-screen-loading screen))
                        "initial fullscreen loading can explicitly take the terminal"))
      (world-terminal-screen-close screen)))
  nil)

(-> test-world-terminal-screen-acquisition-and-editor () null)
(defun test-world-terminal-screen-acquisition-and-editor ()
  "Test that pending fullscreen gates editor handoff and a ready screen repaints after editing."
  (dolist (status '(:active :unsupported))
    (let* ((terminal       (make-instance 'scripted-terminal :columns 80 :rows 12))
           (screen         (world-terminal-screen-create :terminal terminal))
           (enter          (symbol-function 'terminal-screen-enter))
           (attempts       0)
           (executed       nil)
           (*error-output* (make-string-output-stream)))
      (test-call-with-function-replacements
       (list (list 'terminal-screen-enter
                   (lambda (candidate)
                     (case (incf attempts)
                       (1
                        ':pending)
                       (2
                        (if (eq status ':unsupported) status (funcall enter candidate)))
                       (otherwise
                        (funcall enter candidate))))))
       (lambda ()
         (unwind-protect
              (progn
                (world-terminal-screen-show-loading screen "Opening channel" :start-p t :boot-p t)
                (world-terminal-screen-show-loading screen "Opening channel" :step 4 :description "Latest progress")
                (test-assert (and (not (world-terminal-screen-active-p screen))
                                  (not (search "Latest progress" (recording-terminal-output terminal)))
                                  (= 1 (test-substring-count "Ctrl-C" (get-output-stream-string *error-output*))))
                             "Pending acquisition keeps one notice and delays physical painting")
                (test-assert (handler-case
                                 (progn (world-terminal-screen-call-with-editor screen (lambda () (setf executed t))) nil)
                               (terminal-error () t))
                             "Reject editor handoff while the terminal request is pending")
                (test-assert (and (not executed) (terminal-started-p terminal)
                                  (not (search (alternate-screen-leave-sequence) (recording-terminal-output terminal))))
                             "The rejected editor does not release or stop the pending terminal")
                (setf (scripted-terminal-events terminal) (list ':terminal-state-changed))
                (ecase status
                  (:unsupported
                   (test-assert (handler-case (progn (world-terminal-screen-read-event screen) nil)
                                  (terminal-fullscreen-unavailable () t))
                                "Unsupported acquisition fails explicitly"))
                  (:active
                   (test-assert (and (null (world-terminal-screen-read-event screen))
                                     (world-terminal-screen-active-p screen)
                                     (search "Latest progress" (recording-terminal-output terminal)))
                                "Readiness is consumed and the latest boot frame is shown")
                   (test-world-terminal--show-rows screen '("before editor") :height 12 :width 80)
                   (test-assert
                    (eq (world-terminal-screen-call-with-editor
                         screen
                         (lambda ()
                           (test-assert (not (terminal-started-p terminal))
                                        "Stop native input before entering the editor")
                           (recording-terminal-reset terminal)
                           (test-world-terminal--show-rows screen '("after editor") :height 12 :width 80)
                           (test-assert (zerop (length (recording-terminal-output terminal)))
                                        "Cache incoming frames without painting over the editor")
                           ':edited))
                        ':edited)
                    "Return the result of the editor")
                   (test-assert (and (world-terminal-screen-active-p screen)
                                     (terminal-started-p terminal)
                                     (search "after editor" (recording-terminal-output terminal)))
                                "Reacquire the screen and paint the frame received during editing"))))
           (world-terminal-screen-close screen))
         (test-assert (not (terminal-started-p terminal)) "Closing stops terminal input")))))
  nil)

(-> test-world-terminal-screen-panel () null)
(defun test-world-terminal-screen-panel ()
  "Test a client composing its side panel beside the session's frame and keeping the keys apart."
  (let* ((terminal (make-instance 'recording-terminal :columns 80 :rows 6))
         (panel    (make-instance 'world-terminal-tests-panel :rows '("PANEL-A" "PANEL-B")))
         (screen   (world-terminal-screen-create :terminal terminal :panel panel)))
    (flet ((output ()
             "Return everything written to the client terminal so far."
             (apply #'concatenate 'string (reverse (recording-terminal-chunks terminal))))
           (pane ()
             "Return the session's pane size as a list."
             (multiple-value-list (world-terminal-screen-pane-size screen))))
      (test-assert (equal (pane) '(6 80))
                   "a streamed attachment initially receives the whole terminal width")
      (test-assert (and (eq (world-terminal-screen-filter-event screen ':toggle-sidebar) ':toggle-sidebar)
                        (equal (world-terminal-screen-filter-event screen '(:click 20 2)) '(:click 20 2)))
                   "streamed input bypasses the fullscreen panel")
      (world-terminal-screen-toggle-panel screen)
      (test-assert (and (world-terminal-screen-panel-shown-p screen)
                        (not (world-terminal-screen-drawer-open-p screen))
                        (not (world-terminal-screen-take-resize screen))
                        (equal (pane) '(6 80)))
                   "a streamed toggle changes neither panel preference nor prompt geometry")
      (test-world-terminal--show-rows screen '("initial fullscreen") :height 6 :width 80)
      (test-assert (and (world-terminal-screen-active-p screen)
                        (equal (pane) '(6 69))
                        (world-terminal-screen-take-resize screen))
                   "entering fullscreen reserves the sidebar and requests matching session dimensions")
      (test-world-terminal--show-rows screen '("host row" "second")
                                  :height 6 :width 69 :cursor-row 1 :cursor-column 2)
      (let ((painted (output)))
        (test-assert (and (search "PANEL-A   ▕host row" painted)
                          (search "PANEL-B   ▕second" painted))
                     "frames are painted beside the panel rows with a rule between"))
      (test-assert (equal (world-terminal-screen-filter-event screen '(:click 5 1))
                          '(:switch :session-id "bnext1"))
                   "a click the panel answers with a switch hands the request on")
      (let ((before (length (output))))
        (test-assert (and (null (world-terminal-screen-filter-event screen '(:click 5 2)))
                          (> (length (output)) before))
                     "a click that changes the panel repaints it and reaches no session"))
      (test-assert (null (world-terminal-screen-filter-event screen '(:click 5 3)))
                   "a click the panel ignores reaches no session")
      (test-assert (equal (world-terminal-screen-filter-event screen '(:click 20 2)) '(:click 9 2))
                   "a click in the session's pane is moved to its columns")
      (test-assert (and (equal (world-terminal-screen-filter-event screen '(:drag 20 3)) '(:drag 9 3))
                        (equal (world-terminal-screen-filter-event screen '(:drag 5 3)) '(:drag 1 3))
                        (equal (world-terminal-screen-filter-event screen '(:release 4 3)) '(:release 1 3)))
                   "a drag goes to the pane, and over the panel stays on the pane's edge")
      (test-assert (eq (world-terminal-screen-filter-event screen ':page-up) ':page-up)
                   "other events pass through")
      (test-assert (and (null (world-terminal-screen-filter-event screen ':focus-next))
                        (world-terminal-screen-panel-focused-p screen)
                        (not (world-terminal-screen-take-resize screen))
                        (null (world-terminal-screen-filter-event screen ':page-up)))
                   "the focus key moves ordinary keyboard input to the panel")
      (test-assert (and (null (world-terminal-screen-filter-event screen ':focus-next))
                        (not (world-terminal-screen-panel-focused-p screen))
                        (eq (world-terminal-screen-filter-event screen ':page-up) ':page-up))
                   "the focus key gives the keyboard back to the session")
      (world-terminal-screen-filter-event screen ':focus-next)
      (test-assert (and (null (world-terminal-screen-filter-event screen ':toggle-sidebar))
                        (world-terminal-screen-take-resize screen)
                        (not (world-terminal-screen-take-resize screen))
                        (not (world-terminal-screen-panel-focused-p screen))
                        (equal (pane) '(6 80)))
                   "the toggle key hides the panel, focused or not, and notes the pane's new size once")
      (test-assert (and (null (world-terminal-screen-filter-event screen ':focus-next))
                        (world-terminal-screen-panel-focused-p screen)
                        (equal (pane) '(6 69))
                        (null (world-terminal-screen-filter-event screen ':toggle-sidebar)))
                   "the focus key shows a hidden panel and moves to it")
      (world-terminal-screen-take-resize screen)
      (test-world-terminal--show-rows screen '("wide channel")
                                  :height 6 :width 80 :cursor-row 1 :cursor-column 2)
      (test-assert (equal (world-terminal-screen-filter-event screen '(:click 5 2)) '(:click 5 2))
                   "with the panel hidden clicks keep their columns")
      (world-terminal-screen-filter-event screen ':toggle-sidebar)
      (world-terminal-screen-take-resize screen)
      (test-world-terminal--show-rows screen '("boot screen")
                                  :height 6 :width 69 :cursor-visible-p nil :whole-screen-p t)
      (test-assert (and (equal (pane) '(6 80))
                        (world-terminal-screen-take-resize screen))
                   "a frame asking for the whole screen hides the panel and resizes the pane")
      (test-world-terminal--show-rows screen '("listener") :height 6 :width 80)
      (test-assert (and (equal (pane) '(6 69))
                        (world-terminal-screen-take-resize screen))
                   "the next ordinary frame brings the panel back")
      (test-world-terminal--show-rows screen '("docked channel") :height 6 :width 69)
      (world-terminal-screen-close screen)
      (test-assert (and (equal (pane) '(6 80))
                        (world-terminal-screen-take-resize screen)
                        (not (world-terminal-screen-take-resize screen))
                        (eq (world-terminal-screen-filter-event screen ':toggle-sidebar) ':toggle-sidebar)
                        (equal (world-terminal-screen-filter-event screen '(:click 20 2)) '(:click 20 2)))
                   "leaving fullscreen restores full-width streamed input despite the cached painted layout")
      (test-world-terminal--show-rows screen '("fullscreen again") :height 6 :width 80)
      (test-assert (and (equal (pane) '(6 69)) (world-terminal-screen-take-resize screen))
                   "a later fullscreen attachment restores the saved sidebar preference")
      (terminal-set-dimensions terminal 50 :rows 6)
      (test-assert (and (equal (pane) '(6 50))
                        (eq (world-terminal-screen-layout screen) ':session))
                   "a narrow terminal keeps the channel visible until the drawer is explicitly opened")
      (world-terminal-screen-close screen)))
  nil)

(-> test-world-terminal-screen-geometry () null)
(defun test-world-terminal-screen-geometry ()
  "Test frame, layout and cursor installation across boot hints, toggles and terminal resizes."
  (with-test-configuration (configuration)
    (declare (ignore configuration))
    (let* ((terminal (make-instance 'recording-terminal :columns 120 :rows 8))
           (sidebar  (world-sidebar-create (constantly nil)))
           (screen   (world-terminal-screen-create :terminal terminal :panel sidebar)))
      (labels ((send-frame (width text &key whole-p (height 8))
                 "Show a frame with an explicit geometry and whole-screen hint."
                 (test-world-terminal--show-rows screen (list text)
                                             :height           height
                                             :width            width
                                             :cursor-row       1
                                             :cursor-column    2
                                             :cursor-visible-p (not whole-p)
                                             :whole-screen-p   whole-p))

               (output ()
                 "Return the physical terminal output since its last reset."
                 (apply #'concatenate 'string (reverse (recording-terminal-chunks terminal))))

               (reset-output ()
                 "Start a fresh physical-output observation."
                 (setf (recording-terminal-chunks terminal) nil)))
        (test-assert (equal (multiple-value-list (world-terminal-screen-pane-size screen)) '(8 120))
                     "a client reserves no sidebar columns before fullscreen entry")
        (send-frame 93 "undersized boot" :whole-p t)
        (test-assert (and (zerop (length (output)))
                          (not (world-terminal-screen-active-p screen))
                          (not (world-terminal-screen-take-resize screen)))
                     "an undersized whole-screen frame cannot paint or change the initial full-width geometry")
        (send-frame 120 "matching boot" :whole-p t)
        (test-assert (and (search "matching boot" (output))
                          (not (search "Channels" (output))))
                     "the matching whole-screen boot frame is painted without a sidebar")
        (reset-output)
        (send-frame 120 "oversized channel")
        (test-assert (and (zerop (length (output))) (world-terminal-screen-take-resize screen))
                     "boot completion requests pane geometry without shifting an oversized channel frame")
        (send-frame 93 "matching channel")
        (test-assert (and (search "▕matching channel" (output))
                          (search (format nil "~C[2;30H" #\Escape) (output)))
                     "the pane frame, sidebar and offset composer cursor arrive together")
        (reset-output)
        (world-terminal-screen-toggle-panel screen)
        (test-assert (and (zerop (length (output)))
                          (world-terminal-screen-take-resize screen)
                          (equal (world-terminal-screen-filter-event screen '(:click 50 2)) '(:click 23 2)))
                     "a pending toggle preserves the painted layout and its pointer coordinates")
        (send-frame 120 "full-width channel")
        (test-assert (and (search "full-width channel" (output))
                          (not (search "▕" (output)))
                          (search (format nil "~C[2;3H" #\Escape) (output))
                          (equal (world-terminal-screen-filter-event screen '(:click 50 2)) '(:click 50 2)))
                     "a matching full-width frame installs its unshifted cursor and pointer coordinates")
        (reset-output)
        (terminal-set-dimensions terminal 140 :rows 9)
        (world-terminal-screen-resized screen)
        (test-assert (zerop (length (output)))
                     "terminal resizing never repaints a cached frame at a different geometry")
        (send-frame 120 "late old-size frame")
        (test-assert (zerop (length (output)))
                     "late frames from before the resize are not painted")
        (send-frame 140 "resized channel" :height 9)
        (test-assert (search "resized channel" (output))
                     "the matching resized frame is painted immediately")
        (world-terminal-screen-close screen))))
  nil)

(-> test-channel-view-semantic-panes () null)
(defun test-channel-view-semantic-panes ()
  "Test that two panes use their own dimensions and that switching preserves a draft."
  (let* ((left-terminal  (make-instance 'recording-terminal :rows 12 :columns 80))
         (right-terminal (make-instance 'recording-terminal :rows 24 :columns 120))
         (left-screen    (world-terminal-screen-create :terminal left-terminal))
         (right-screen   (world-terminal-screen-create :terminal right-terminal))
         (left           (channel-view-create nil "channel" left-screen))
         (right          (channel-view-create nil "channel" right-screen :read-only-p t))
         (ui             (channel-view-ui left)))
    (unwind-protect
         (progn
           (terminal-ui-set-input ui "draft")
           (line-editor-handle-event (terminal-ui-editor ui) ':left)
           (terminal-set-dimensions left-terminal 91 :rows 15)
           (world-terminal-screen-resized left-screen)
           (let ((*terminal-resize-pending-p* nil))
             (channel-view--follow-size left))
           (test-assert (= 91 (terminal-columns (terminal-ui-terminal ui)))
                        "The resized terminal uses its new pane width.")
           (test-assert (= 120 (terminal-columns (terminal-ui-terminal (channel-view-ui right))))
                        "The other terminal keeps its own pane width.")
           (terminal-ui-start ui)
           (channel-subscription-present-event left '(:event :topic :state :data (:turn-state :running)))
           (recording-terminal-reset left-terminal)
           (channel-view--finish left '(:switch :session-id "other"))
           (channel-view--release left nil t)
           (let ((output (recording-terminal-output left-terminal)))
             (test-assert (and (search (terminal--program-status-sequence ':idle) output)
                               (not (search (terminal--program-status-sequence ':error) output)))
                          "Switching away from a running turn clears the working status without reporting failure."))
           (let* ((reopened (channel-view-create nil "channel" left-screen))
                  (editor   (terminal-ui-editor (channel-view-ui reopened))))
             (channel-view--restore-draft reopened)
             (test-assert (and (string= "draft" (line-editor-text editor)) (= 4 (line-editor-cursor editor)))
                          "Returning to the channel restores the draft and cursor.")))
      (world-terminal-screen-close left-screen)
      (world-terminal-screen-close right-screen)))
  nil)

(-> test-channel-view-escape-interrupt () null)
(defun test-channel-view-escape-interrupt ()
  "Test that Escape interrupts the observed turn once on the ready writable route."
  (let* ((screen     (world-terminal-screen-create :terminal (make-instance 'recording-terminal :rows 12 :columns 80)))
         (connection (make-world-mux-connection :scope "test"))
         (view       (channel-view-create connection "channel" screen))
         (route      (make-world-mux-route :connection connection :identifier "route" :channel-id "channel"))
         (requests   nil)
         (rejection  nil))
    (unwind-protect
         (test-call-with-function-replacements
          (list (list 'world-mux-call
                      (lambda (connection method &key channel-id connection-id route fields)
                        (push (list connection method channel-id connection-id route fields) requests)
                        (when rejection
                          (world-mux-reject rejection "The observed turn is no longer available."))
                        '(:status :cancelling))))
          (lambda ()
            (setf (channel-subscription-route view) route
                  (channel-subscription-connection-id view) "physical")
            (channel-subscription-attachment-ready view '(:status :attached) "physical")
            (channel-subscription-present-event
             view '(:event :topic :state :data (:turn-state :running :turn-token "turn/MiXeD")))
            (dolist (code '(nil :conflict :unavailable))
              (setf rejection code
                    requests nil)
              (test-assert (input-port-apply view ':escape)
                           "Escape consumes an interrupt of the observed turn, including a stale or withdrawn turn.")
              (test-assert (equal requests (list (list connection ':interrupt-turn "channel" "physical" route
                                                     '(:turn-token "turn/MiXeD"))))
                           "Escape sends only the exact opaque token on the captured route and physical connection.")
              (test-assert (null (terminal-ui-notice (channel-view-ui view)))
                           "The interrupt does not present a local failure notice."))
            (setf requests nil
                  (channel-subscription-connection-id view) "replacement")
            (input-port-apply view ':escape)
            (test-assert (null requests) "Escape does not use a route whose attachment has changed.")
            (setf (channel-subscription-connection-id view) "physical")
            (channel-subscription-present-event view '(:event :topic :state :data (:turn-state :idle)))
            (let ((terminal (world-terminal-screen-terminal screen)))
              (test-assert (search (terminal--program-status-sequence ':working)
                                   (recording-terminal-output terminal))
                           "The terminal receives a working report for the observed turn.")
              (dolist (case '((0 :done) (130 :idle) (1 :error)))
                (channel-subscription-present-event view '(:event :topic :state :data (:turn-state :running)))
                (recording-terminal-reset terminal)
                (channel-subscription-present-event
                 view (list :event ':topic ':state ':data (list :turn-state ':idle :turn-exit-status (first case))))
                (test-assert (search (terminal--program-status-sequence (second case))
                                     (recording-terminal-output terminal))
                             "The terminal receives the outcome of the observed turn.")))
            (input-port-apply view ':escape)
            (test-assert (null requests) "Escape sends no request after the applied state clears the token.")))
      (world-terminal-screen-close screen)))
  nil)

(-> test-channel-view-interrupt-notice () null)
(defun test-channel-view-interrupt-notice ()
  "Test that a view shows the interrupt notice while the observed turn is cancelling."
  (let* ((terminal (make-instance 'recording-terminal :rows 12 :columns 80))
         (screen   (world-terminal-screen-create :terminal terminal))
         (view     (channel-view-create (make-world-mux-connection :scope "test") "channel" screen))
         (ui       (channel-view-ui view)))
    (unwind-protect
         (flet ((present (&rest state)
                  (channel-subscription-present-event view (list :event :topic :state :data state))))
           (present :turn-state :running)
           (present :turn-state :cancelling)
           (test-assert (equal (terminal-ui-notice ui) "· interrupting request")
                        "A cancelling turn shows the interrupt notice.")
           (present :turn-state :idle :turn-exit-status 130)
           (test-assert (null (terminal-ui-notice ui))
                        "A cancelled turn clears the notice."))
      (world-terminal-screen-close screen)))
  nil)

(-> test-channel-view-copy-notice () null)
(defun test-channel-view-copy-notice ()
  "Test that copy feedback fits after the modeline details without moving the viewport."
  (dolist (width '(18 25 80))
    (let* ((terminal (make-instance 'recording-terminal :rows 12 :columns width :styled-p t))
           (screen   (world-terminal-screen-create :terminal terminal))
           (view     (channel-view-create nil "channel" screen))
           (ui       (channel-view-ui view))
           (viewport (terminal-ui-viewport ui))
           (model    "model")
           (effort   "high")
           (text     (format nil "copy~%payload")))
      (unwind-protect
           (with-terminal-ui (ui ui)
             (channel-subscription-present-event
              view (list :event ':topic ':state :data (list :turn-state ':idle :model model :effort effort)))
             (terminal-ui-set-input ui "draft")
             (loop for index below 20
                   do (terminal-ui-append-finalized ui index (format nil "output ~D" index)))
             (terminal-ui-append-finalized
              ui ':copy (list (termdown:make-widget ':code-copy "Copy" (list :copy text))))
             (multiple-value-bind (rows cursor-row cursor-column visible)
                 (terminal-ui-fullscreen--frame ui nil)
               (let* ((left   (format nil "~A · ~A" model effort))
                      (right  "LIVE")
                      (before (cl-colorist:strip-ansi (nth visible rows)))
                      (widget (position-if (lambda (row) (search "Copy" row)) rows :end visible))
                      (top    (clinedi:transcript-viewport-top viewport)))
                 (test-assert (and (uiop:string-prefix-p left before)
                                   (uiop:string-suffix-p before right))
                              "The modeline shows model and effort on the left and position on the right.")
                 (test-assert widget "The copy widget is visible in the transcript.")
                 (when widget
                   (let ((sophisticated-clipboard:*clipboard-backend*
                           (make-instance 'sophisticated-clipboard:terminal-backend :writer (constantly t))))
                     (fullscreen-test--click ui 1 (1+ widget))))
                 (test-assert (search (sophisticated-clipboard:terminal-clipboard-sequence text)
                                      (recording-terminal-output terminal))
                              "The widget sends the copy request through the pane.")
                 (multiple-value-bind (after new-cursor-row new-cursor-column new-visible)
                     (terminal-ui-fullscreen--frame ui nil)
                   (let ((modeline (cl-colorist:strip-ansi (nth new-visible after))))
                     (test-assert (and (uiop:string-prefix-p left modeline)
                                       (uiop:string-suffix-p modeline right)
                                       (eql (search right before) (search right modeline)))
                                  "Copy feedback preserves both sides and the alignment of the right side.")
                     (test-assert (case width
                                    (18
                                     (string= before modeline))
                                    (25
                                     (uiop:string-prefix-p (concatenate 'string left " · Cop") modeline))
                                    (80
                                     (uiop:string-prefix-p (concatenate 'string left " · Copied 2 lines") modeline)))
                                  "Copy feedback is the final left item when there are cells for it.")
                     (test-assert (and (eql top (clinedi:transcript-viewport-top viewport))
                                       (= visible new-visible)
                                       (equal (subseq rows 0 visible) (subseq after 0 new-visible)))
                                  "Copy feedback does not move or resize the visible transcript.")
                     (test-assert (and (= cursor-row new-cursor-row) (= cursor-column new-cursor-column))
                                  "Copy feedback does not move the composer cursor."))))))
        (world-terminal-screen-close screen))))
  nil)

(-> test-channel-view-recalled-uploads () null)
(defun test-channel-view-recalled-uploads ()
  "Test that a refused cycle preserves both drafts and a retry queues the old uploads once.
Test that recall starts at the newest follow-up and that cycling preserves the queue order."
  (let* ((screen   (world-terminal-screen-create :terminal (make-instance 'recording-terminal :rows 12 :columns 80)))
         (view     (channel-view-create (make-world-mux-connection :scope "test") "channel" screen))
         (ui       (channel-view-ui view))
         (recalls  0)
         (accepted nil)
         (queue    '((:submission-id "steer" :status :steering :text "change course")
                     (:submission-id "oldest" :status :queued :text "oldest")
                     (:submission-id "next" :status :queued :text "second" :uploads ("image-b"))))
         (refuse-p t))
    (unwind-protect
         (test-call-with-function-replacements
           (list (list 'channel-view--physical-call
                       (lambda (subscription method &key connection-id fields)
                         (declare (ignore subscription connection-id))
                         (ecase method
                           (:state
                            (list :queue (list :queued 2 :steering 1 :active-submission-id "active" :entries queue)))
                           (:cancel-input
                            (let ((entry (find (getf fields :submission-id) queue
                                               :key (lambda (entry) (getf entry :submission-id)) :test #'equal)))
                              (test-assert (and (eq (getf entry :status) ':queued) (getf fields :return-draft-p))
                                           "Recall requests a queued draft from the fresh route state.")
                              (incf recalls)
                              (setf queue (remove entry queue))
                              entry)))))
                (list 'channel-subscription-submit
                      (lambda (subscription text &key uploads source steer-p before-submission-id &allow-other-keys)
                        (declare (ignore subscription))
                        (when refuse-p
                          (error 'channel-subscription-unavailable :message "Queue admission refused."))
                        (push (list text uploads source steer-p) accepted)
                        (unless steer-p
                          (let ((index (position before-submission-id queue
                                                 :key (lambda (entry) (getf entry :submission-id)) :test #'equal)))
                            (setf queue (append (subseq queue 0 index)
                                                (list (list :submission-id text :status ':queued :text text))
                                                (when index (nthcdr index queue))))))
                        (list :submission-id text :status ':queued))))
          (lambda ()
            (channel-subscription-present-event
             view '(:event :topic :state :data (:queue
                                                (:queued 2 :steering 1 :entries ((:submission-id "steer" :status :steering :text "change course"))))))
            (channel-subscription-present-event view '(:event :topic :state :data (:turn-state :running)))
            (test-assert (and (equal (terminal-ui-steering-input-previews ui) '("change course"))
                              (null (terminal-ui-queued-input-previews ui)))
                         "Only the owned steering input appears, even with other work queued.")
            (channel-subscription-present-event
             view '(:event :topic :state :data (:queue
                                                (:queued 120 :steering 0
                                                 :entries ((:submission-id "one" :status :queued :text "one")
                                                           (:submission-id "two" :status :queued :text "two")
                                                           (:submission-id "three" :status :queued :text "three")
                                                           (:submission-id "four" :status :queued :text "four"))))))
            (test-assert (and (= 4 (terminal-ui-queued-input-count ui))
                              (equal (terminal-ui-queued-input-previews ui) '("one" "two" "three")))
                         "The count is the number of owned entries and not the public queue count.")
            (channel-subscription-present-event view '(:event :topic :state :data (:queue (:queued 2 :steering 0))))
            (test-assert (and (null (terminal-ui-steering-input-previews ui))
                              (null (getf (getf (channel-view-state view) :queue) :entries)))
                         "A replacement without entries clears the consumed input.")
            (channel-subscription-present-event
             view '(:event :topic :state :data (:queue
                                                (:queued 2 :steering 0 :entries ((:submission-id "old" :status :queued :text "follow up"))))))
            (test-assert (equal (terminal-ui-queued-input-previews ui) '("follow up")) "Show the queued draft.")
            (channel-view--show-recalled view '(:text "first" :uploads ("image-a")))
            (terminal-ui-set-input ui "edited first")
            (terminal-ui-dispatch-event ui view ':complete-previous)
            (test-assert (and (null accepted) (string= "edited first" (line-editor-text (terminal-ui-editor ui))))
                         "A refused queue admission leaves the prior draft in the composer.")
            (setf refuse-p nil)
            (terminal-ui-dispatch-event ui view ':complete-previous)
            (test-assert (and (= recalls 1)
                              (equal accepted '(("edited first" ("image-a") :queue nil)))
                              (string= "second" (line-editor-text (terminal-ui-editor ui))))
                         "The prior draft is queued once with both drafts' attachments accounted for.")
            (input-port-apply view ':submit "edited second")
            (test-assert (equal (first accepted) '("edited second" ("image-b") nil t))
                         "Submitting steers with the recalled attachments.")
            (input-port-apply view ':queue "third")
            (test-assert (and (equal (first accepted) '("third" nil :queue nil))
                              (input-port-apply view ':edit-queue)
                              (= recalls 2) (= (length accepted) 3))
                         "Queueing a follow-up and editing the next draft make one submission.")
            (loop for (draft remaining) in '(("third" ("oldest" "edited first"))
                                             ("edited first" ("oldest" "third"))
                                             ("oldest" ("edited first" "third"))
                                             ("third" ("oldest" "edited first")))
                  for first-p = t then nil
                  do (unless first-p
                       (terminal-ui-dispatch-event ui view ':complete-previous))
                     (test-assert (and (string= draft (line-editor-text (terminal-ui-editor ui)))
                                       (equal remaining (mapcar (lambda (entry) (getf entry :text)) (rest queue))))
                                  "Each cycle recalls the previous follow-up and wraps without a change to the order."))))
      (world-terminal-screen-close screen)))
  nil)

(-> test-world-script-stream-settlement () null)
(defun test-world-script-stream-settlement ()
  "Test that scripts print live assistant text and previously unprinted settlement text."
  (let* ((output (make-string-output-stream))
         (script (make-instance 'script-channel-subscription :connection nil :identifier "channel"
                                                            :topics '(:transcript) :output output)))
    (channel-subscription-prepare-attachment
     script '(:status :fresh :snapshot
              (:streams ((:id (:stream 1) :kind :message :data
                          (:role :assistant :text "earlier " :end 8 :active-p t))))))
    (channel-subscription-present-event
     script '(:event :topic :transcript :data (:op :append :id (:stream 1) :offset 8 :text "live")))
    (channel-subscription-present-event
     script '(:event :topic :transcript :data
              (:op :replace :remove-ids ((:stream 1))
               :streams ((:id (:stream 1) :records ((:message 1))))
               :records ((:id (:message 1) :kind :message :data (:role :assistant :text "earlier live" :end 12))
                         (:id (:thought 1) :kind :thought :data (:text "hidden"))))))
    (channel-subscription-present-event
     script '(:event :topic :transcript :data
              (:op :insert :records ((:id (:stream 2) :kind :message :data
                                      (:role :assistant :text "tail" :start 4 :end 8 :active-p t))))))
    (channel-subscription-present-event
     script '(:event :topic :transcript :data
              (:op :replace :remove-ids ((:stream 2))
               :streams ((:id (:stream 2) :records ((:stream 2))))
               :records ((:id (:stream 2) :kind :message :data
                          (:role :assistant :text "tail" :start 4 :end 8))))))
    (test-assert (string= (format nil "live~%tail~%") (get-output-stream-string output))
                 "The output contains only the live assistant text."))
  (let* ((text         (format nil "First α界 é~2%Second line~%"))
         (spans        (list (terminal-span ':strong text)
                             (termdown:make-widget ':code-copy "Copy" '(:copy "private payload"))
                             (terminal-span ':notice (format nil "~C[31m~C" #\Escape #\Null))))
         (record       (application-transcript--record
                        "script" :order '(0 1) :generation "probe" :kind ':notice
                        :data (application-transcript--notice spans)))
         (event        (world-frame-decode
                        (world-frame-encode
                         (list :event :topic ':transcript :data (list :op ':insert :records (list record))))))
         (output       (make-string-output-stream))
         (subscription (make-instance 'script-channel-subscription :identifier "script" :output output)))
    (channel-subscription-present-event subscription event)
    (test-assert (equalp (utf8-string-to-octets (format nil "~A~%" (terminal--spans-text spans)))
                        (utf8-string-to-octets (get-output-stream-string output)))
                 "Script output includes the visible Unicode text and blank lines of framed notices."))
  nil)

(-> test-channel-view-chunked-upload () null)
(defun test-channel-view-chunked-upload ()
  "Test that a local upload sends ordered chunks and returns the final resource."
  (uiop:with-temporary-file (:stream output :pathname path :element-type '(unsigned-byte 8))
    (write-sequence #(1 2 3 4 5 6 7) output)
    (close output)
    (let* ((screen                            (world-terminal-screen-create :terminal (make-instance 'recording-terminal :rows 12 :columns 80)))
           (view                              (channel-view-create nil "channel" screen))
           (*channel-view-upload-chunk-bytes* 3)
           (chunks                            nil))
      (test-call-with-function-replacements
       (list (list 'channel-view--physical-call
                   (lambda (view method &key connection-id fields)
                     (declare (ignore view))
                     (test-assert (and (eq method ':upload) (equal connection-id "physical"))
                                  "The upload uses the physical connection.")
                     (push fields chunks)
                     (list :resource-id "image" :size (min 7 (* 3 (length chunks)))
                           :more-p (< (length chunks) 3)))))
       (lambda ()
         (test-assert (equal (channel-view--upload view path "physical") "image")
                      "The final chunk yields the resource ID.")))
      (destructuring-bind (first second third) (nreverse chunks)
        (test-assert (and (equal (getf first :name) (file-namestring path)) (getf first :more-p)
                          (equal (getf first :content) "AQID"))
                     "The first chunk declares the name and includes the initial bytes.")
        (test-assert (and (= (getf second :offset) 3) (equal (getf second :resource-id) "image")
                          (getf second :more-p) (equal (getf second :content) "BAUG"))
                     "The middle chunk continues the resource at the previous size.")
        (test-assert (and (= (getf third :offset) 6) (equal (getf third :resource-id) "image")
                          (null (getf third :more-p)) (equal (getf third :content) "Bw=="))
                     "The final chunk contains only the remaining bytes."))))
  nil)
