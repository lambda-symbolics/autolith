(in-package #:autolith)

(-> fullscreen-test--click (terminal-ui integer integer) (values t t))
(defun fullscreen-test--click (ui column row)
  "Press and release the left button at COLUMN and ROW of UI, and return what the release did."
  (terminal-ui-process-event ui (list ':click column row))
  (terminal-ui-process-event ui (list ':release column row)))

(-> fullscreen-test--top (fullscreen-terminal-ui) (option (integer 0)))
(defun fullscreen-test--top (ui)
  "Return UI's first visible transcript row, or NIL while it follows the tail."
  (clinedi:transcript-viewport-top (fullscreen-terminal-ui-viewport ui)))

(-> fullscreen-test--chunk-count (fullscreen-terminal-ui) (integer 0))
(defun fullscreen-test--chunk-count (ui)
  "Return how many output chunks UI's transcript holds."
  (clinedi:transcript-viewport-chunk-count (fullscreen-terminal-ui-viewport ui)))

(-> fullscreen-test--frame (fullscreen-terminal-ui) (option vector))
(defun fullscreen-test--frame (ui)
  "Return the display rows UI last painted, or NIL when the next paint is complete."
  (clinedi:frame-painter-frame (fullscreen-terminal-ui-painter ui)))

(-> fullscreen-test--row-text (fullscreen-terminal-ui integer) string)
(defun fullscreen-test--row-text (ui index)
  "Return the plain text of UI's committed transcript row INDEX."
  (clinedi:transcript-viewport-row-text (fullscreen-terminal-ui-viewport ui) index))

(-> test-terminal-compact-success-groups () null)
(defun test-terminal-compact-success-groups ()
  "Group mixed single-line tool results across append boundaries."
  (let* ((edit     (list (terminal-span ':success "✓ resource.edit")
                         (terminal-span ':dim "  applied")))
         (check    (list (terminal-span ':success "✓ lisp.paren-check")))
         (custom   (list (terminal-span ':success "✓ extension.probe")))
         (body     (list (terminal-span ':success "✓ resource.read")
                         (terminal-span ':plain (format nil "~%  │ body"))))
         (failure  (list (terminal-span ':failure "✗ resource.read failed")))
         (call     (list (terminal-span ':plain "▸ (shell.run)")))
         (message  (list (terminal-span ':success "✓ goal complete")))
         (command  (list (terminal-span ':tool "▸ (shell.run)")
                         (terminal-span ':plain (format nil "~%  :command ls"))))
         (decision (list (terminal-span ':annotation "  auto-permission sandbox")))
         (entries  (list (list 0 edit '(:group :success)) (list 0 "duplicate")
                         (list 1 edit '(:group :success)) (list 2 check '(:group :success))
                         (list 3 custom '(:group :success)) (list 4 body)
                         (list 5 edit '(:group :success)) (list 6 failure)
                         (list 7 edit '(:group :success)) (list 8 call)
                         (list 9 edit '(:group :success)) (list 10 message)
                         (list 11 command '(:group :call))
                         (list 12 decision '(:group :attached)) (list 13 edit '(:group :success))))
         (expected (format nil "✓ resource.edit  applied~%✓ resource.edit  applied~%✓ lisp.paren-check~%✓ extension.probe~%~%✓ resource.read~%  │ body~%~%✓ resource.edit  applied~%~%✗ resource.read failed~%~%✓ resource.edit  applied~%~%▸ (shell.run)~%~%✓ resource.edit  applied~%~%✓ goal complete~%~%▸ (shell.run)~%  :command ls~%  auto-permission sandbox~%~%✓ resource.edit  applied~%")))
    (dolist (fullscreen-p '(nil t))
      (let* ((terminal (make-instance 'recording-terminal :columns 100 :rows 24))
             (ui       (terminal-ui-create :terminal terminal :fullscreen-p fullscreen-p)))
        ;; Exercise durable noninteractive output and interactive deferred output.
        (dolist (deferred-p '(nil t))
          (setf (terminal-ui-live-output-suspended-p ui) deferred-p
                (terminal-interactive-p terminal) deferred-p)
          (dolist (pair entries)
            (terminal-ui-append-finalized ui (first pair) (second pair)
                                           :group (getf (third pair) :group)))
          (let ((actual
                  (if deferred-p
                      (terminal-ui-deferred-live-appended-text ui)
                      (if fullscreen-p
                          (format nil "~{~A~%~}"
                                  (loop for row below (clinedi:transcript-viewport-row-count
                                                       (fullscreen-terminal-ui-viewport ui))
                                        collect (fullscreen-test--row-text ui row)))
                          (clinedi:ansi-strip (recording-terminal-output terminal))))))
            (test-assert (string= (string-right-trim '(#\Newline) expected)
                                  (string-right-trim '(#\Newline) actual))
                         "only adjacent one-line tool successes share a block, and a call keeps its decision"))
          ;; A second run uses fresh identifiers and output, but the same UI.
          (clrhash (terminal-ui-finalized-identifiers ui))
          (setf (terminal-ui-deferred-live-appended-text ui) ""
                (terminal-ui-deferred-live-appended-display ui) ""
                (terminal-ui-deferred-live-appended-regions ui) nil)))))
  nil)

(-> test-fullscreen-transcript-residency () null)
(defun test-fullscreen-transcript-residency ()
  "Bound transcript and finalized identifiers while evicted records stay presentable again."
  (let ((*fullscreen-transcript-character-limit*  4000)
        (*terminal-ui-finalized-identifier-limit* 64))
    (dolist (fullscreen-p '(t nil))
      (let* ((terminal (make-instance 'recording-terminal :columns 60 :rows 12))
             (ui       (terminal-ui-create :terminal terminal :fullscreen-p fullscreen-p))
             (peak     0))
        (loop for sequence from 1 to 300
              do (terminal-ui-append-finalized
                  ui (list :conversation "c" sequence)
                  (format nil "message ~D ~A" sequence (make-string 40 :initial-element #\x)))
                 (when fullscreen-p
                   (setf peak (max peak (clinedi:transcript-viewport-resident-characters
                                         (fullscreen-terminal-ui-viewport ui))))))
        (test-assert (and (<= (hash-table-count (terminal-ui-finalized-identifiers ui)) 64)
                          (= 64 (deque-count (terminal-ui-finalized-order ui)))
                          (terminal-ui--finalized-p ui (list :conversation "c" 300))
                          (not (terminal-ui--finalized-p ui (list :conversation "c" 1))))
                     "only recent finalized identifiers stay remembered")
        (when fullscreen-p
          (test-assert (and (<= peak 4000)
                            (plusp (clinedi:transcript-viewport-evicted-count
                                    (fullscreen-terminal-ui-viewport ui))))
                       "resident transcript characters plateau at the limit")
          (test-assert (terminal-ui-append-finalized ui '(:conversation "c" 1) "presented again")
                       "an evicted record can be presented again")))))
  nil)

(-> test-terminal-compact-success-retry () null)
(defun test-terminal-compact-success-retry ()
  "Restore compact grouping after failed appends and shift widget regions across gaps."
  (let ((entry (list (terminal-span ':success "✓ extension.probe"))))
    (dolist (fullscreen-p '(nil t))
      (let* ((terminal (make-instance 'failing-recording-terminal :columns 100 :rows 24))
             (ui       (terminal-ui-create :terminal terminal :fullscreen-p fullscreen-p)))
        (with-terminal-ui (ui ui)
          (terminal-ui-append-finalized ui 0 entry :group ':success)
          (let ((count  (hash-table-count (terminal-ui-finalized-identifiers ui)))
                (before (terminal-ui-compact-tail-group ui)))
            (terminal-ui--finalized-content ui "capture only")
            (test-assert (and (eql before (terminal-ui-compact-tail-group ui))
                              (= count (hash-table-count (terminal-ui-finalized-identifiers ui))))
                         "capture formatting has no transcript side effects"))
          (test-assert (not (terminal-ui-append-finalized ui 0 "ignored"))
                       "duplicate result does not break a group")
          (setf (failing-recording-terminal-fail-next-write-p terminal) t)
          (test-assert
           (handler-case (progn (terminal-ui-append-finalized ui 2 "boundary") nil)
             (terminal-error () t))
           "append error is propagated")
          (test-assert (and (eq (terminal-ui-compact-tail-group ui) ':success)
                            (not (gethash 2 (terminal-ui-finalized-identifiers ui))))
                       "a failed append restores the grouping state and the identifier")
          (when fullscreen-p
            (terminal-ui-append-finalized ui 3 entry :group ':success)
            (terminal-ui-reset-transcript ui)
            (terminal-ui-append-finalized ui 3 "fresh")
            (test-assert (string= "fresh" (fullscreen-test--row-text ui 0))
                         "clear resets compact separation and result identities")
            (terminal-ui-reset-transcript ui)
            (terminal-ui-append-finalized ui 0 entry :group ':success)
            (let ((actions nil))
              (setf (terminal-ui-action-function ui)
                    (lambda (action) (push action actions)))
              (terminal-ui-append-finalized ui 1 entry :group ':success)
              (terminal-ui-append-finalized
               ui 2 (list (termdown:make-widget ':code-copy "copy" '(:copy "boundary"))))
              (fullscreen-test--click ui 1 4)
              (test-assert (equal '(:copy "boundary") (first actions))
                           "widgets retain their regions across the inserted gap")
              (terminal-ui-reset-transcript ui)
              (terminal-ui-append-finalized ui 0 entry :group ':success)
              (terminal-ui-append-finalized
               ui 2 (list (termdown:make-widget ':code-copy "copy" '(:copy "external"))))
              (fullscreen-test--click ui 1 3)
              (test-assert (equal '(:copy "external") (first actions))
                           "a leading gap shifts widget regions with the text")))))))
  nil)

(-> test-terminal-compact-call-groups () null)
(defun test-terminal-compact-call-groups ()
  "Group exact call names across append boundaries in both transcript modes."
  (let* ((call            (list (terminal-span ':tool "▸ (resource.read)")))
         (inline          (list (terminal-span ':tool "▸ (resource.read")
                                (terminal-span ':plain " ")
                                (terminal-span ':syntax-keyword ":uri")
                                (terminal-span ':plain " workspace:x")
                                (terminal-span ':tool ")")))
         (other           (list (terminal-span ':tool "▸ (resource.edit)")))
         (success         (list (terminal-span ':success "✓ resource.read")))
         (body            (append call (list (terminal-span ':plain (format nil "~%  │ body")))))
         (clipped         (list (terminal-span ':tool "▸ (resource.re…")))
         (mcp             (list (terminal-span ':tool "▸ (MCP server / read)")))
         (mcp-other       (list (terminal-span ':tool "▸ (MCP server / write)")))
         (handoff         (list (terminal-span ':notice "↪ shell.run")
                                (terminal-span ':dim "  running in background · exec:16")))
         (handoff-next    (list (terminal-span ':notice "↪ shell.run")
                                (terminal-span ':dim "  running in background · ")
                                (termdown:make-widget ':code "(job.cancel :id exec:17)"
                                                      '(:insert "(job.cancel :id \"exec:17\")"))))
         (handoff-other   (list (terminal-span ':notice "↪ lisp.eval")))
         (handoff-body    (append handoff
                                  (list (terminal-span ':plain (format nil "~%  │ task")))))
         (handoff-clipped (list (terminal-span ':notice "↪ shell.r…")))
         (handoff-failed  (list (terminal-span ':failure "↪ shell.run")))
         (entries         (list call inline call other other success success call
                                clipped call body call mcp mcp mcp-other
                                handoff handoff-next handoff-other handoff-body
                                handoff handoff-failed handoff-clipped handoff-clipped))
         (groups          '("resource.read" "resource.read" "resource.read"
                            "resource.edit" "resource.edit" :success :success
                            "resource.read" nil "resource.read" :call "resource.read"
                            "MCP server / read" "MCP server / read" "MCP server / write"
                            "handoff shell.run" "handoff shell.run" "handoff lisp.eval"
                            nil "handoff shell.run" nil nil nil))
         (pairs           (loop for entry in entries for group in groups for index from 0
                                collect (list index entry (list :group group))))
         (expected        (format nil "▸ (resource.read)~%▸ (resource.read :uri workspace:x)~%▸ (resource.read)~%~%▸ (resource.edit)~%▸ (resource.edit)~%~%✓ resource.read~%✓ resource.read~%~%▸ (resource.read)~%~%▸ (resource.re…~%~%▸ (resource.read)~%~%▸ (resource.read)~%  │ body~%~%▸ (resource.read)~%~%▸ (MCP server / read)~%▸ (MCP server / read)~%~%▸ (MCP server / write)~%~%↪ shell.run  running in background · exec:16~%↪ shell.run  running in background · (job.cancel :id exec:17)~%~%↪ lisp.eval~%~%↪ shell.run  running in background · exec:16~%  │ task~%~%↪ shell.run  running in background · exec:16~%~%↪ shell.run~%~%↪ shell.r…~%~%↪ shell.r…")))
    (dolist (fullscreen-p '(nil t))
      (dolist (deferred-p '(nil t))
        (let* ((terminal (make-instance 'recording-terminal :columns 100 :rows 24))
               (ui       (terminal-ui-create :terminal terminal :fullscreen-p fullscreen-p)))
          (setf (terminal-ui-live-output-suspended-p ui) deferred-p
                (terminal-interactive-p terminal) deferred-p)
          (dolist (pair pairs)
            (terminal-ui-append-finalized ui (first pair) (second pair)
                                           :group (getf (third pair) :group)))
          (let ((actual
                  (if deferred-p
                      (terminal-ui-deferred-live-appended-text ui)
                      (if fullscreen-p
                          (format nil "~{~A~%~}"
                                  (loop for row below (clinedi:transcript-viewport-row-count
                                                       (fullscreen-terminal-ui-viewport ui))
                                        collect (fullscreen-test--row-text ui row)))
                          (clinedi:ansi-strip (recording-terminal-output terminal))))))
            (test-assert (string= expected (string-right-trim '(#\Newline) actual))
                         "same-tool calls share rows, while changes and bodies separate groups"))))))
  (dolist (fullscreen-p '(nil t))
    (let* ((terminal (make-instance 'failing-recording-terminal :columns 100 :rows 24))
           (ui       (terminal-ui-create :terminal terminal :fullscreen-p fullscreen-p))
           (call     (list (terminal-span ':tool "▸ (resource.read)"))))
      (with-terminal-ui (active ui)
        (terminal-ui-append-finalized active 0 call :group "resource.read")
        (setf (failing-recording-terminal-fail-next-write-p terminal) t)
        (test-assert
         (handler-case
             (progn (terminal-ui-append-finalized active 1 "body")
                    nil)
           (terminal-error () t))
         "a failed append reports its terminal error")
        (test-assert
         (and (equal "resource.read" (terminal-ui-compact-tail-group active))
              (not (gethash 1 (terminal-ui-finalized-identifiers active))))
         "a failed append restores the exact call group and the identifier")
        (when fullscreen-p
          (terminal-ui-reset-transcript active)
          (terminal-ui-append-finalized active 0 call :group "resource.read")
          (test-assert (string= "▸ (resource.read)"
                                (fullscreen-test--row-text active 0))
                       "clearing a compact call group starts a fresh transcript")))))
  nil)

;;;; -- Fullscreen Behavior --

(-> fullscreen-test--ui (terminal) terminal-ui)
(defun fullscreen-test--ui (terminal)
  "Construct a fullscreen UI around a deterministic terminal."
  (terminal-ui-create :terminal terminal :fullscreen-p t :prompt "> "))

(-> fullscreen-test--present (fullscreen-terminal-ui list) null)
(defun fullscreen-test--present (ui presentations)
  "Apply PRESENTATIONS to UI and paint the frame if UI has started."
  (terminal-ui-fullscreen--apply-presentations ui presentations)
  (when (terminal-ui-started-p ui)
    (terminal-ui--paint-live ui))
  nil)

(-> test-terminal-fullscreen-viewport () null)
(defun test-terminal-fullscreen-viewport ()
  "Exercise pinned geometry, scrolling, deduplication and width reflow."
  (let ((terminal (make-instance 'recording-terminal :columns 32 :rows 12)))
    (with-terminal-ui (ui (fullscreen-test--ui terminal))
      (terminal-ui-set-input ui "draft")
      (loop for index below 30
            do (terminal-ui-append-finalized ui index (format nil "row ~D: alpha beta gamma delta" index)))
      (multiple-value-bind (frame row column) (terminal-ui-fullscreen--frame ui nil)
        (test-assert (= (length frame) 12) "frame fills the complete height")
        (test-assert (= row 11) "the composer is pinned to the bottom row")
        (test-assert (= column 7) "composer cursor uses the prompt and draft")
        (test-assert (search "draft" (clinedi:ansi-strip (nth row frame))) "draft is visible")
        (test-assert (search "LIVE" (clinedi:ansi-strip (nth (1- row) frame)))
                     "the modeline marks a view following the newest output"))
      (terminal-ui-process-event ui ':page-up)
      (let ((top (fullscreen-test--top ui)))
        (test-assert (integerp top) "page-up leaves tail-follow mode")
        (test-assert (search (format nil "~D-~D / ~D"
                                     (1+ top)
                                     (+ top (fullscreen-terminal-ui-transcript-space ui))
                                     (clinedi:transcript-viewport-row-count
                                      (fullscreen-terminal-ui-viewport ui)))
                             (clinedi:ansi-strip (format nil "~{~A~}" (terminal-ui-fullscreen--frame ui nil))))
                     "the modeline of a scrolled view counts its visible rows")
        (terminal-ui-append-finalized ui ':later "new output")
        (test-assert (= top (fullscreen-test--top ui)) "new output preserves the scrolled position")
        (let* ((text       (fullscreen-test--row-text ui top))
               (first-word (subseq text 0 (min 3 (length text)))))
          (terminal-ui-resize ui 17 :rows 12)
          (test-assert (and (integerp (fullscreen-test--top ui))
                            (search first-word
                                    (fullscreen-test--row-text ui (fullscreen-test--top ui))))
                       "resize keeps the scrolled source line on top")))
      (let* ((viewport (fullscreen-terminal-ui-viewport ui))
             (rows     (clinedi:transcript-viewport-row-count viewport))
             (count    (clinedi:transcript-viewport-chunk-count viewport)))
        (terminal-ui--paint-live ui)
        (test-assert (= rows (clinedi:transcript-viewport-row-count viewport))
                     "redraw adds no transcript rows")
        (test-assert (not (terminal-ui-append-finalized ui ':later "duplicate")) "finalized ids deduplicate")
        (test-assert (= count (clinedi:transcript-viewport-chunk-count viewport))
                     "deduplication does not extend history"))
      (terminal-ui-process-event ui ':scroll-bottom)
      (test-assert (null (fullscreen-test--top ui)) "Ctrl-End follows the tail")
      (terminal-ui-process-event ui '(:scroll -1))
      (test-assert (integerp (fullscreen-test--top ui)) "wheel-up scrolls history")
      (test-assert (string= "draft" (line-editor-text (terminal-ui-editor ui))) "scrolling preserves the draft")))
  nil)

(-> test-terminal-fullscreen-pinned-activities () null)
(defun test-terminal-fullscreen-pinned-activities ()
  "Keep live chrome beside the draft while history scrolls."
  (let* ((terminal (make-instance 'recording-terminal :columns 100 :rows 36))
         (markers  '("REPL" "exec:1" "exec:2" "reviewer"
                     "preview-live" "notice-live" "steer-live" "queued-live")))
    (with-terminal-ui (ui (terminal-ui-create :terminal terminal :fullscreen-p t
                                             :prompt "> " :clock-function (constantly 10)))
      (terminal-ui-set-input ui "draft")
      (loop for index below 60
            do (terminal-ui-append-finalized ui index (format nil "history ~D" index)))
      (terminal-ui-set-status ui "receiving response")
      (terminal-ui-set-command-activities
       ui (list (list :id "exec:1" :type ':tool :index 1 :tool "shell.run"
                      :description "Build the release" :state ':running
                      :duration-ms 1000 :detached t)
                (list :id "exec:2" :type ':tool :index 2 :tool "rlm.infer"
                      :description "Review source" :state ':running
                      :duration-ms 1000 :detached t)))
      (terminal-ui-set-agent-activities
       ui (list (list :id "review-3" :index 3 :agent "reviewer" :state ':running
                      :current-tool "resource.read" :current-tool-duration-ms 1000
                      :recent-tools nil :request-count 1 :duration-ms 1000
                      :assignment "Review the patch." :detached t)))
      (terminal-ui-set-preview-rows ui (list (list (terminal-span ':plain "preview-live"))))
      (terminal-ui-set-notice ui "notice-live" :duration-seconds 100)
      (terminal-ui-set-pending-inputs ui '("steer-live") '("queued-live"))
      (labels ((frame ()
                 (mapcar #'clinedi:ansi-strip (terminal-ui-fullscreen--frame ui 10)))

               (positions (rows)
                 (loop for marker in markers
                       collect (position-if (lambda (row) (search marker row)) rows))))
        (let* ((initial   (frame))
               (pinned    (positions initial))
               (input-row (position-if (lambda (row) (search "draft" row)) initial)))
          (test-assert (every #'integerp pinned) "all active chrome fits above the draft")
          (dolist (event '(:page-up (:scroll -1) :scroll-top :page-down :scroll-bottom))
            (terminal-ui-process-event ui event)
            (let ((rows (frame)))
              (test-assert (equal pinned (positions rows))
                           "history navigation leaves each live chrome row beside the draft")
              (test-assert (search "draft" (nth input-row rows))
                           "navigation keeps the input cursor row")))
          (terminal-ui-process-event ui ':scroll-top)
          (let ((top (fullscreen-test--top ui)))
            (terminal-ui-append-finalized ui ':later "new committed output")
            (test-assert (and (= top (fullscreen-test--top ui))
                              (equal pinned (positions (frame))))
                         "new output preserves both the history anchor and pinned chrome"))
          (dolist (row pinned)
            (test-assert (null (terminal-ui-fullscreen--click-action ui 1 (1+ row)))
                         "pinned chrome has no transcript click target")))
        (terminal-ui-set-input ui (format nil "猫 draft~%second line"))
        (dolist (size '((20 8) (1 1) (5 3) (80 18)))
          (destructuring-bind (width height) size
            (terminal-ui-resize ui width :rows height)
            (multiple-value-bind (rows row column) (terminal-ui-fullscreen--frame ui 10)
              (test-assert (and (= (length rows) height)
                                (<= 0 row) (< row height)
                                (<= 0 column) (< column width)
                                (every (lambda (display)
                                         (<= (clinedi:ansi-display-width display) width))
                                       rows))
                           "busy chrome and a multiline draft fit a resized frame")))))))
  nil)

(-> test-terminal-fullscreen-small-windows () null)
(defun test-terminal-fullscreen-small-windows ()
  "Keep Unicode drafts and the cursor inside resized, even one-cell, viewports."
  (let ((terminal (make-instance 'recording-terminal :columns 40 :rows 12)))
    (with-terminal-ui (ui (fullscreen-test--ui terminal))
      (terminal-ui-set-input ui (format nil "猫 e~C abcdefghijklmnopqrstuvwxyz~%last" (code-char #x301)))
      (dolist (width '(1 2 7 12 40))
        (dolist (height '(1 2 3 8 24))
          (terminal-ui-resize ui width :rows height)
          (multiple-value-bind (frame row column) (terminal-ui-fullscreen--frame ui nil)
            (test-assert (= (length frame) height) "every frame covers its viewport")
            (test-assert (and (<= 0 row) (< row height)) "cursor row fits")
            (test-assert (and (<= 0 column) (< column width)) "cursor column fits")
            (test-assert (every (lambda (display) (<= (clinedi:ansi-display-width display) width)) frame)
                         "wide and combining glyphs do not overrun a row"))))))
  nil)

(-> test-terminal-fullscreen-flush-wrap-cursor () null)
(defun test-terminal-fullscreen-flush-wrap-cursor ()
  "Hide the space at a flush wrap and keep the composer cursor on its character."
  (let* ((draft    "aaaa bbbb of the string")
         (hanging  (position #\Space draft :start 10))
         (terminal (make-instance 'recording-terminal :columns 14 :rows 12)))
    (with-terminal-ui (ui (fullscreen-test--ui terminal))
      (terminal-ui-set-input ui draft)
      (loop for cursor downfrom (length draft) to 0
            do (multiple-value-bind (frame row column) (terminal-ui-fullscreen--frame ui nil)
                 (let* ((line     (clinedi:ansi-strip (nth row frame)))
                        (shown    (if (< column (length line)) (char line column) #\Space))
                        (expected (cond ((= cursor (length draft))
                                         #\Space)
                                        ((= cursor hanging)
                                         (char draft (1+ cursor)))
                                        (t
                                         (char draft cursor)))))
                   (when (= cursor (length draft))
                     (test-assert (search "aaaa bbbb of" (clinedi:ansi-strip (nth (1- row) frame)))
                                  "the flush row keeps its last word")
                     (test-assert (eql 0 (search "the string" line))
                                  "the continuation row hides the hanging space"))
                   (test-assert (char= expected shown)
                                (format nil "cursor ~D sits on its character" cursor))))
               (terminal-ui-process-event ui ':left))))
  nil)

(-> test-terminal-live-theme () null)
(defun test-terminal-live-theme ()
  "Apply theme settings to live normal and fullscreen terminals in both directions."
  (let ((*terminal-theme*       *terminal-theme*)
        (*terminal-style-table* *terminal-style-table*))
    (dolist (fullscreen-p '(nil t))
      (terminal-theme-install ':autolith)
      (let* ((terminal (make-instance 'recording-terminal :columns 60 :rows 12 :styled-p t))
             (ui       (terminal-ui-create :terminal terminal :fullscreen-p fullscreen-p)))
        (with-terminal-ui (active ui)
          (terminal-ui-set-input active "(settings :terminal-theme)")
          (terminal-ui-append-finalized active ':history "committed history")
          (let ((viewport (when fullscreen-p (fullscreen-terminal-ui-viewport ui))))
            (dolist (name '(:almighty :autolith))
              (let ((old-prompt (terminal-ui-prompt-render-cache ui))
                    (old-theme  *terminal-theme*)
                    (theme      (terminal-theme-find name)))
                (setf (recording-terminal-chunks terminal) nil)
                (terminal-ui-set-theme ui name)
                (test-assert (and (eq *terminal-theme* theme)
                                  (eq *terminal-style-table* (terminal-theme-style-table theme)))
                             "a theme change installs the selected styles")
                (test-assert (and (terminal-ui-prompt-render-cache ui)
                                  (not (eq old-prompt (terminal-ui-prompt-render-cache ui))))
                             "the unchanged editor draft is rendered under the new theme")
                (let ((output (recording-terminal-output terminal)))
                  (test-assert (search "settings" (clinedi:ansi-strip output))
                               "changing the setting immediately repaints the live editor")
                  (test-assert (search (terminal-style-sequence ':brand) output)
                               "the repaint contains the new prompt styling")
                  (test-assert (search (terminal-theme-enter-sequence theme) output)
                               "custom defaults are applied on theme entry")
                  (test-assert (search (terminal-theme-leave-sequence old-theme) output)
                               "the previous theme's custom defaults are restored")
                  (when fullscreen-p
                    (test-assert (= (terminal-rows terminal)
                                    (test-substring-count
                                     (format nil "~C[2K" #\Escape) output))
                                 "theme changes repaint every physical row")))
                (when fullscreen-p
                  (test-assert (and (eq viewport (fullscreen-terminal-ui-viewport ui))
                                    (= 1 (fullscreen-test--chunk-count ui)))
                               "theme changes preserve the committed viewport"))))
            (terminal-ui-set-theme ui ':almighty)
            (setf (recording-terminal-chunks terminal) nil)))
        (test-assert (search (terminal-theme-leave-sequence (terminal-theme-find ':almighty))
                             (recording-terminal-output terminal))
                     "stopping either presentation restores imposed default colors"))))
  nil)

(-> test-terminal-theme-defaults () null)
(defun test-terminal-theme-defaults ()
  "Acquire and restore theme defaults across startup, a released screen and styled-output boundaries."
  (let ((*terminal-theme*       *terminal-theme*)
        (*terminal-style-table* *terminal-style-table*))
    (terminal-theme-install ':almighty)
    (dolist (fullscreen-p '(nil t))
      (dolist (styled-p '(nil t))
        (let* ((terminal (make-instance 'recording-terminal :columns 40 :rows 12 :styled-p styled-p))
               (ui       (terminal-ui-create :terminal terminal :fullscreen-p fullscreen-p))
               (enter    (terminal-theme-enter-sequence *terminal-theme*))
               (leave    (terminal-theme-leave-sequence *terminal-theme*)))
          (with-terminal-ui (active ui)
            (test-assert (eql styled-p (not (null (search enter (recording-terminal-output terminal)))))
                         "only styled terminals impose the startup theme's default colors")
            (when fullscreen-p
              (setf (recording-terminal-chunks terminal) nil)
              (terminal-ui-fullscreen-leave active)
              (test-assert (eql styled-p (not (null (search leave (recording-terminal-output terminal)))))
                           "releasing the screen restores only the defaults the UI owns")
              (setf (recording-terminal-chunks terminal) nil)
              (terminal-ui-resize active 50 :rows 14)
              (test-assert (eql styled-p (not (null (search enter (recording-terminal-output terminal)))))
                           "the repaint that takes the screen again reacquires the selected defaults"))
            (setf (recording-terminal-chunks terminal) nil))
          (test-assert (eql styled-p (not (null (search leave (recording-terminal-output terminal)))))
                       "stopping restores owned defaults")))))
  nil)

(-> test-terminal-theme-write-failure () null)
(defun test-terminal-theme-write-failure ()
  "Retain a selected theme and cleanup ownership when its first terminal write fails."
  (let ((*terminal-theme*       *terminal-theme*)
        (*terminal-style-table* *terminal-style-table*))
    (terminal-theme-install ':autolith)
    (let* ((terminal (make-instance 'failing-recording-terminal :columns 40 :rows 12 :styled-p t))
           (ui       (fullscreen-test--ui terminal)))
      (with-terminal-ui (active ui)
        (setf (failing-recording-terminal-fail-next-write-p terminal) t)
        (test-assert
         (handler-case
             (progn (terminal-ui-set-theme active ':almighty) nil)
           (terminal-error () t))
         "theme output failures propagate")
        (test-assert (and (eq *terminal-theme* (terminal-theme-find ':almighty))
                          (null (fullscreen-test--frame active))
                          (not (terminal-ui-theme-defaults-current-p active)))
                     "a failed paint retains the selected logical theme and invalidates the frame")
        (terminal-ui-resize active 42 :rows 12)
        (test-assert (and (fullscreen-test--frame active)
                          (terminal-ui-theme-defaults-current-p active))
                     "the next repaint retries default colors and the frame")))
    (terminal-theme-install ':almighty)
    (let* ((terminal (make-instance 'failing-recording-terminal :columns 40 :rows 12 :styled-p t))
           (ui       (fullscreen-test--ui terminal)))
      (terminal-ui-start ui)
      (unwind-protect
           (progn
             (setf (recording-terminal-chunks terminal) nil
                   (failing-recording-terminal-fail-next-write-p terminal) t)
             (test-assert (handler-case (progn (terminal-ui-stop ui) nil)
                            (terminal-error () t))
                          "default-color restore failures propagate")
             (test-assert (and (not (fullscreen-terminal-ui-active-p ui))
                               (search (alternate-screen-leave-sequence)
                                       (recording-terminal-output terminal)))
                          "a failed default restore still releases the alternate screen")
             (terminal-ui-stop ui)
             (test-assert (null (terminal-ui-default-color-theme ui))
                          "a later stop retries the retained default-color ownership"))
        (terminal-ui-stop ui)))
    (let* ((palette           (terminal-theme-find ':almighty))
           (foreground        (make-terminal-theme
                               :name        ':foreground-only
                               :style-table (terminal-theme-style-table palette)
                               :foreground  (terminal-theme-foreground palette)))
           (background        (make-terminal-theme
                               :name        ':background-only
                               :style-table (terminal-theme-style-table palette)
                               :background  (terminal-theme-background palette)))
           (*terminal-themes* (append (list foreground background) *terminal-themes*)))
      (dolist (pair (list (list foreground background) (list background foreground)))
        (terminal-theme-install (terminal-theme-name (first pair)))
        (let* ((terminal (make-instance 'failing-recording-terminal :columns 40 :rows 12 :styled-p t))
               (ui       (fullscreen-test--ui terminal)))
          (with-terminal-ui (active ui)
            (setf (failing-recording-terminal-fail-next-write-p terminal) t)
            (test-assert
             (handler-case
                 (progn (terminal-ui-set-theme active (terminal-theme-name (second pair))) nil)
               (terminal-error () t))
             "a partial transition between independently specified defaults propagates its failure")
            (setf (recording-terminal-chunks terminal) nil)
            (terminal-ui-stop active)
            (test-assert
             (every (lambda (theme)
                      (search (terminal-theme-leave-sequence theme)
                              (recording-terminal-output terminal)))
                    pair)
             "cleanup restores every default color the interrupted transition could have imposed"))))))
  nil)

(-> test-terminal-fullscreen-failure-and-lifecycle () null)
(defun test-terminal-fullscreen-failure-and-lifecycle ()
  "Roll back failed transcript paints and release an owned alternate screen exactly once."
  (let* ((terminal (make-instance 'failing-recording-terminal :columns 40 :rows 12))
         (ui       (fullscreen-test--ui terminal)))
    (unwind-protect
         (progn
           (terminal-ui-start ui)
           (terminal-ui-start ui)
           (setf (failing-recording-terminal-fail-next-write-p terminal) t)
           (test-assert
            (handler-case (progn (terminal-ui-append-finalized ui ':retry "hello") nil)
              (terminal-error () t)) "paint failure is propagated")
           (test-assert (zerop (fullscreen-test--chunk-count ui)) "failed append restores history")
           (test-assert (terminal-ui-append-finalized ui ':retry "hello") "failed append can be retried")
           (test-assert (= 1 (fullscreen-test--chunk-count ui)) "retry commits once"))
      (terminal-ui-stop ui))
    (let ((count (length (recording-terminal-chunks terminal))))
      (terminal-ui-stop ui)
      (test-assert (= count (length (recording-terminal-chunks terminal))) "repeated stop emits no control bytes"))
    (test-assert (not (fullscreen-terminal-ui-active-p ui)) "alternate ownership released")
    (let* ((output  (recording-terminal-output terminal))
           (enter   (search (alternate-screen-enter-sequence) output))
           (enable  (search (terminal-keyboard-enhancement-enable-sequence) output))
           (disable (search (terminal-keyboard-enhancement-disable-sequence) output))
           (leave   (search (alternate-screen-leave-sequence) output)))
      (test-assert (and enter enable disable leave (< enter enable disable leave))
                   "keyboard protocol is acquired and restored inside the alternate buffer")
      (test-assert (= 1 (test-substring-count
                         (terminal-keyboard-enhancement-enable-sequence) output))
                   "repeated startup pushes one alternate keyboard mode")))
  (let* ((terminal (make-instance 'recording-terminal :columns 30 :rows 10))
         (ui       (fullscreen-test--ui terminal)))
    (with-terminal-ui (active ui)
      (terminal-ui-append-finalized active ':before "before release")
      (setf (terminal-interactive-p terminal) nil)
      (terminal-ui-fullscreen-leave active)
      (terminal-ui-append-finalized active ':released "while released")
      (test-assert (not (fullscreen-terminal-ui-active-p active))
                   "output for a terminal nobody is at does not reenter")
      (setf (terminal-interactive-p terminal) t)
      (terminal-ui-resize active 40 :rows 12)
      (test-assert (fullscreen-terminal-ui-active-p active) "a resize of an interactive terminal reenters fullscreen")
      (test-assert (= 2 (fullscreen-test--chunk-count active)) "reentering retains the transcript"))
    (let ((output (recording-terminal-output terminal)))
      (dolist (sequence (list (terminal-keyboard-enhancement-enable-sequence)
                             (terminal-keyboard-enhancement-disable-sequence)))
        (test-assert (= 2 (test-substring-count sequence output))
                     "releasing and reentering balance alternate keyboard modes"))))
  nil)

(-> test-terminal-fullscreen-wheel () null)
(defun test-terminal-fullscreen-wheel ()
  "Test that local wheel input scrolls the viewport without changing the draft."
  (let ((terminal (make-instance 'recording-terminal :columns 40 :rows 12)))
    (with-terminal-ui (active (fullscreen-test--ui terminal))
      (terminal-ui-set-input active "draft")
      (loop for index below 30
            do (terminal-ui-append-finalized active index (format nil "row ~D" index)))
      (terminal-ui-process-event active '(:scroll -1))
      (test-assert (= (- (clinedi:transcript-viewport-maximum-top
                          (fullscreen-terminal-ui-viewport active))
                         3)
                      (fullscreen-test--top active))
                   "a wheel-up event scrolls three rows")
      (terminal-ui-process-event active '(:scroll 1))
      (test-assert (null (fullscreen-test--top active)) "a wheel-down event returns to the tail")
      (test-assert (string= "draft" (line-editor-text (terminal-ui-editor active)))
                   "wheel input preserves the draft")))
  (let ((terminal (make-instance 'recording-terminal :columns 40 :rows 12)))
    (with-terminal-ui (ui (fullscreen-test--ui terminal))
      (terminal-ui-fullscreen-leave ui)
      (setf (recording-terminal-chunks terminal) nil)
      (terminal-ui-open-prompt-block ui)
      (test-assert (fullscreen-terminal-ui-active-p ui) "reopening a detached prompt acquires fullscreen")
      (test-assert (some (lambda (chunk) (search (format nil "~C[?1006h" #\Escape) chunk))
                         (recording-terminal-chunks terminal))
                   "prompt reopening restores mouse reporting")))
  nil)


;;;; -- Transcript Clicks --

(-> test-terminal-fullscreen-submit-click () null)
(defun test-terminal-fullscreen-submit-click ()
  "Test clicking a form widget submits the form as typed input and keeps the draft."
  (let ((terminal (make-instance 'recording-terminal :columns 40 :rows 12))
        (actions  nil))
    (with-terminal-ui (ui (fullscreen-test--ui terminal))
      (setf (terminal-ui-action-function ui)
            (lambda (action)
              (push action actions)))
      (terminal-ui-append-finalized
       ui ':notice
       (list (terminal-span ':dim "  ↪ ")
             (termdown:make-widget ':code "(open \"b-x\")" '(:submit "(open \"b-x\")"))))
      (terminal-ui-insert-input ui "half typed")
      (multiple-value-bind (action payload) (fullscreen-test--click ui 8 1)
        (test-assert (and (eq action ':submit)
                          (equal payload "(open \"b-x\")")
                          (null actions))
                     "a clicked form returns as its submission, not as an action"))
      (test-assert (equal (line-editor-text (terminal-ui-editor ui)) "half typed")
                   "the draft stays as it was")))
  nil)

(-> test-terminal-fullscreen-drag-copies () null)
(defun test-terminal-fullscreen-drag-copies ()
  "Test dragging copies transcript text on release without opening a link."
  (let ((terminal (make-instance 'recording-terminal :columns 40 :rows 12))
        (actions  nil))
    (with-terminal-ui (ui (fullscreen-test--ui terminal))
      (setf (terminal-ui-action-function ui)
            (lambda (action)
              (push action actions)))
      (terminal-ui-append-finalized ui ':first (list (terminal-span ':plain "see https://example.com/doc now")))
      (terminal-ui-process-event ui '(:click 1 1))
      (terminal-ui-process-event ui '(:drag 3 1))
      (terminal-ui-process-event ui '(:release 3 1))
      (test-assert (equal actions '((:copy "see")))
                   "releasing after a drag copies the selected text and opens nothing")
      (fullscreen-test--click ui 10 1)
      (test-assert (equal (first actions) '(:open-url "https://example.com/doc"))
                   "a click without a drag still acts on what it hits")))
  nil)

(-> test-terminal-fullscreen-drag-autoscroll () null)
(defun test-terminal-fullscreen-drag-autoscroll ()
  "Scroll the transcript with a held edge drag and stop scrolling on release."
  (let* ((terminal (make-instance 'recording-terminal :columns 40 :rows 8))
         (ui       (fullscreen-test--ui terminal))
         (source   (format nil "~{row-~2,'0D~%~}" (loop for index from 1 to 30 collect index))))
    (with-terminal-ui (active ui)
      (terminal-ui-append-finalized active ':rows (list (terminal-span ':plain source)))
      (let* ((viewport (fullscreen-terminal-ui-viewport active))
             (space    (fullscreen-terminal-ui-transcript-space active))
             (now      (get-internal-real-time))
             (interval (/ internal-time-units-per-second 8)))
        (clinedi:transcript-viewport-scroll-to-top viewport)
        (terminal-ui--paint-live active)
        (setf space (fullscreen-terminal-ui-transcript-space active))
        (terminal-ui-process-event active (list ':click 1 1))
        (terminal-ui-process-event active (list ':drag 1 space))
        (terminal-ui-fullscreen--autoscroll-tick active now)
        (let ((selection-before (clinedi:transcript-viewport-selection-text viewport)))
          (test-assert (terminal-ui-fullscreen--autoscroll-tick active (+ now interval))
                       "dragging at the transcript's bottom edge scrolls down")
          (test-assert (plusp (clinedi:transcript-viewport-top viewport))
                       "downward autoscroll advances the viewport")
          (test-assert (not (equal selection-before
                                  (clinedi:transcript-viewport-selection-text viewport)))
                       "downward autoscroll extends the held selection")
          (let ((top-after-first       (clinedi:transcript-viewport-top viewport))
                (selection-after-first (clinedi:transcript-viewport-selection-text viewport)))
            (test-assert (terminal-ui-fullscreen--autoscroll-tick active (+ now (* 2 interval)))
                         "a held edge drag continues scrolling")
            (test-assert (> (clinedi:transcript-viewport-top viewport) top-after-first)
                         "repeated autoscroll keeps advancing the viewport")
            (test-assert (not (equal selection-after-first
                                    (clinedi:transcript-viewport-selection-text viewport)))
                         "repeated autoscroll keeps extending the selection"))
          (terminal-ui-process-event active (list ':release 1 space))
          (let ((top-after-release (clinedi:transcript-viewport-top viewport)))
              (terminal-ui-fullscreen--autoscroll-tick active (+ now (* 3 interval)))
            (test-assert (eql top-after-release (clinedi:transcript-viewport-top viewport))
                         "releasing the pointer stops autoscroll")))
        (clinedi:transcript-viewport-follow viewport)
        (terminal-ui--paint-live active)
        (setf space (fullscreen-terminal-ui-transcript-space active)
              now (get-internal-real-time))
        (terminal-ui-process-event active (list ':click 1 space))
        (terminal-ui-process-event active '(:drag 1 1))
        (terminal-ui-fullscreen--autoscroll-tick active now)
        (let ((selection-before (clinedi:transcript-viewport-selection-text viewport)))
          (test-assert (terminal-ui-fullscreen--autoscroll-tick active (+ now interval))
                       "dragging at the transcript's top edge scrolls up")
          (test-assert (numberp (clinedi:transcript-viewport-top viewport))
                       "upward autoscroll leaves the tail-following position")
          (test-assert (not (equal selection-before
                                  (clinedi:transcript-viewport-selection-text viewport)))
                       "upward autoscroll extends the held selection")
          (terminal-ui-process-event active '(:release 1 1))
         nil)))))

(-> test-terminal-fullscreen-clicks () null)
(defun test-terminal-fullscreen-clicks ()
  "Test clicks resolve to copy widgets and web URLs across scrolling and deferral."
  (let ((terminal (make-instance 'recording-terminal :columns 40 :rows 12))
        (actions  nil))
    (with-terminal-ui (ui (fullscreen-test--ui terminal))
      (setf (terminal-ui-action-function ui)
            (lambda (action)
              (push action actions)))
      (terminal-ui-append-finalized
       ui ':first
       (list (terminal-span ':plain "see https://example.com/doc now")
             (terminal-span ':plain (string #\Newline))
             (terminal-span ':dim "  ``` ")
             (termdown:make-widget ':code-copy "⧉ copy" '(:copy "(+ 1 2)"))))
      (fullscreen-test--click ui 10 1)
      (test-assert (equal '(:open-url "https://example.com/doc") (first actions))
                   "clicking a URL opens it")
      (fullscreen-test--click ui 2 1)
      (test-assert (= 1 (length actions)) "clicking plain text does nothing")
      (fullscreen-test--click ui 9 2)
      (test-assert (equal '(:copy "(+ 1 2)") (first actions))
                   "clicking the copy label copies the fence source")
      (fullscreen-test--click ui 30 2)
      (test-assert (= 2 (length actions)) "clicking past the row end does nothing")
      (loop for index below 30
            do (terminal-ui-append-finalized ui index (format nil "row https://example.com/~D" index)))
      (terminal-ui-process-event ui ':scroll-top)
      (fullscreen-test--click ui 10 1)
      (test-assert (equal '(:open-url "https://example.com/doc") (first actions))
                   "clicks after scrolling resolve through the visible top row")
      (terminal-ui-process-event ui ':scroll-bottom)
      (let* ((url  "https://example.com/29")
             (rows (terminal-ui-fullscreen--frame ui nil))
             (row  (position-if (lambda (line) (search url (clinedi:ansi-strip line))) rows)))
        (when row
          (fullscreen-test--click ui 10 (1+ row)))
        (test-assert (and row (equal (list ':open-url url) (first actions)))
                     "clicks while following the tail resolve through the painted window"))
      (terminal-ui-resize ui 20 :rows 12)
      (terminal-ui-process-event ui ':scroll-top)
      (fullscreen-test--click ui 5 2)
      (test-assert (equal '(:open-url "https://example.com/doc") (first actions))
                   "reflowed rows still resolve the whole URL from their chunk")
      (setf (terminal-ui-live-output-suspended-p ui) t)
      (terminal-ui-append-finalized
       ui ':deferred
       (list (termdown:make-widget ':code-copy "⧉ copy" '(:copy "deferred"))))
      (setf (terminal-ui-live-output-suspended-p ui) nil)
      (terminal-ui--paint-live ui)
      (terminal-ui-process-event ui ':scroll-bottom)
      (fullscreen-test--click ui 1 9)
      (test-assert (equal '(:copy "deferred") (first actions))
                   "regions deferred during direct terminal I/O survive the resume")
      (setf (terminal-ui-action-function ui) nil)
      (fullscreen-test--click ui 1 9)
      (test-assert (= 6 (length actions))
                   "clicks without an installed action function are ignored")))
  (let ((terminal         (make-instance 'recording-terminal :columns 100 :rows 20))
        (identifier       (coerce "exec:7" 'simple-base-string))
        (*print-readably* t)
        (*print-escape*   nil))
    (with-terminal-ui (ui (fullscreen-test--ui terminal))
      (setf (terminal-ui-action-function ui)
            (lambda (action)
              (when (eq (first action) ':insert)
                (terminal-ui-set-input ui (second action)))))
      (dolist (state '(:queued :running))
        (terminal-ui-set-input ui "draft")
        (terminal-ui-set-command-activities
         ui (list (list :id identifier :type ':tool :index 7
                        :tool "shell.run" :description "Build 中文 release"
                        :state state :duration-ms 1000 :detached t)))
        (terminal-ui--paint-live ui)
        (let* ((frame (map 'list #'clinedi:ansi-strip (fullscreen-test--frame ui)))
               (row   (position-if (lambda (text) (search "(job.cancel" text)) frame))
               (text  (and row (nth row frame)))
               (start (and text (search "(job.cancel" text))))
          (test-assert start "active command rows expose cancellation in the pinned frame")
          (when start
            (fullscreen-test--click
             ui (1+ (termdown:spans-width
                     (list (terminal-span ':plain (subseq text 0 start)))))
             (1+ row))
            (test-assert
             (string= (line-editor-text (terminal-ui-editor ui))
                      "(job.cancel :id \"exec:7\")")
             "clicking a pinned action inserts its executable call after wide text"))))
      (terminal-ui-resize ui 40 :rows 20)
      (test-assert (null (fullscreen-terminal-ui-pinned-actions ui))
                   "resizing below the action width clears stale hit regions")
      (terminal-ui-resize ui 100 :rows 20)
      (terminal-ui-set-command-activities ui nil)
      (terminal-ui--paint-live ui)
      (test-assert (null (fullscreen-terminal-ui-pinned-actions ui))
                   "completed commands expose no cancellation hit regions")))
  nil)


;;;; -- Message Jumps --


(-> test-terminal-fullscreen-message-jumps () null)
(defun test-terminal-fullscreen-message-jumps ()
  "Test Ctrl-Page jumps end user and assistant messages on the bottom row, skipping activity rows."
  (let* ((terminal (make-instance 'recording-terminal :columns 40 :rows 12))
         (ui       (terminal-ui-create :terminal terminal :fullscreen-p t :prompt "> "
                                       :message-header-prefixes '("❯ you" "● autolith"))))
    (with-terminal-ui (active ui)
      (fullscreen-test--present
       active
       (loop for turn below 4
             for answer = (format nil "● autolith~%answer ~D continues here" turn)
             append (list (list (list :user turn)
                                (format nil "❯ you 12:0~D~%● autolith quoted header~%question ~D" turn turn)
                                '(:entry-kind :message))
                          (list (list :tool turn)
                                (list (terminal-span ':tool
                                                     (format nil "● autolith tool ~D~%│ output line~%│ more output" turn)))
                                '(:kind :call :entry-kind :tool-call :state :running))
                          (list (list :agent turn) answer
                                (if (= turn 2)
                                    (let ((text answer))
                                      (list ':entry-kind ':side-status
                                            ':entry-layout (lambda (width) (declare (ignore width)) text)))
                                    '(:entry-kind :message))))))
      (terminal-ui-process-event active ':scroll-bottom)
      (labels ((window ()
                 (let* ((viewport (fullscreen-terminal-ui-viewport active))
                        (top      (or (fullscreen-test--top active)
                                      (clinedi:transcript-viewport-maximum-top viewport)))
                        (end      (min (+ top (clinedi:transcript-viewport-height viewport))
                                       (clinedi:transcript-viewport-row-count viewport))))
                   (loop for row from top below end
                         collect (fullscreen-test--row-text active row))))

               (ends-p (header last)
                 (let ((rows (window)))
                   (and (find-if (lambda (row) (uiop:string-prefix-p header row)) rows)
                        (uiop:string-prefix-p last (first (last rows)))
                        t))))
        (terminal-ui-process-event active ':previous-section)
        (test-assert (ends-p "❯ you 12:03" "question 3")
                     "Ctrl-PgUp from the tail ends the previous message on the bottom row")
        (terminal-ui-process-event active ':previous-section)
        (test-assert (ends-p "● autolith" "answer 2")
                     "A second Ctrl-PgUp accepts side status and skips tool output with a message prefix.")
        (terminal-ui-process-event active ':next-section)
        (test-assert (ends-p "❯ you 12:03" "question 3")
                     "Ctrl-PgDn ends the following message on the bottom row")
        (terminal-ui-process-event active ':next-section)
        (test-assert (ends-p "● autolith" "answer 3")
                     "The newest message ends at the bottom, above its trailing spacer.")
        (terminal-ui-process-event active ':next-section)
        (test-assert (null (fullscreen-test--top active))
                     "Moving beyond the newest message resumes tail following.")
        (terminal-ui-process-event active ':scroll-top)
        (terminal-ui-process-event active ':previous-section)
        (test-assert (eql 0 (fullscreen-test--top active))
                     "Ctrl-PgUp in the first window stays at the first row"))))
  (fullscreen-test--prepend-history)
  nil)

(-> fullscreen-test--prepend-history () null)
(defun fullscreen-test--prepend-history ()
  "Exercise chronological prepend, source anchors and eviction at the newer edge."
  (let* ((terminal (make-instance 'recording-terminal :columns 40 :rows 6))
         (records  (loop for sequence from 3 to 14
                         collect (list (list ':conversation "prepend" sequence)
                                       (format nil "resident message ~D" sequence) nil)))
         (measured (terminal-ui-create :terminal terminal :fullscreen-p t)))
    (fullscreen-test--present measured records)
    (let* ((*fullscreen-transcript-character-limit*
             (clinedi:transcript-viewport-resident-characters
              (fullscreen-terminal-ui-viewport measured)))
           (ui   (terminal-ui-create :terminal terminal :fullscreen-p t))
           (page (terminal-ui-create :terminal terminal :fullscreen-p t)))
      (with-terminal-ui (active ui)
        (fullscreen-test--present active records)
        (fullscreen-test--present
         page (loop for sequence from 1 to 2
                    collect (list (list ':conversation "prepend" sequence)
                                  (format nil "older message ~D" sequence) nil)))
        (terminal-ui-process-event active ':scroll-top)
        (let* ((viewport (fullscreen-terminal-ui-viewport active))
               (anchor   (clinedi:transcript-viewport-row-text viewport 0)))
          (clinedi:transcript-viewport-selection-start viewport 1 1)
          (terminal-ui-fullscreen-prepend-history active page)
          (let ((viewport (fullscreen-terminal-ui-viewport active)))
            (test-assert (string= "older message 1" (clinedi:transcript-viewport-row-text viewport 0))
                         "An older page precedes resident output chronologically.")
            (test-assert (string= anchor (clinedi:transcript-viewport-row-text
                                          viewport (clinedi:transcript-viewport-top viewport)))
                         "Prepending retains the visible source row when the window fits.")
            (test-assert (string= "r" (clinedi:transcript-viewport-selection-text viewport))
                         "Prepending retains the selection anchored in the visible record.")
            (test-assert (<= (clinedi:transcript-viewport-resident-characters viewport)
                             *fullscreen-transcript-character-limit*)
                         "Loading older output respects the resident character budget.")
            (test-assert (and (terminal-ui--finalized-p active '(:conversation "prepend" 1))
                              (terminal-ui--finalized-p active '(:conversation "prepend" 3))
                              (not (terminal-ui--finalized-p active '(:conversation "prepend" 14))))
                         "Loaded and retained records keep their finalized identities."))))))
  nil)


;;;; -- Semantic Markdown Reflow --

(-> fullscreen-test--markdown-presentation (application string integer) list)
(defun fullscreen-test--markdown-presentation (application source sequence)
  "Build a durable assistant presentation through APPLICATION's normal renderer."
  (application--record-presentation
   application
   (list :provider-item :seq sequence
         :wire-json     (json-encode (agent-test-message source)))))

(-> fullscreen-test--assert-markdown-replay (fullscreen-terminal-ui integer) null)
(defun fullscreen-test--assert-markdown-replay (ui width)
  "Check resident Markdown against a fresh rendering at WIDTH."
  (let* ((viewport (fullscreen-terminal-ui-viewport ui))
         (chunks   (clinedi::transcript-viewport--chunks viewport)))
    (loop for chunk across chunks
          for index from 0
          for record = (terminal-ui-fullscreen--markdown-record
                        ui (clinedi::viewport-chunk-tag chunk))
          when record
            do (test-assert
                (string= (nth-value 0 (terminal-ui-fullscreen--markdown-content ui record width))
                         (clinedi:transcript-viewport-chunk-text viewport index))
                "resident Markdown is freshly rendered from its original source")))
  nil)

(-> test-terminal-client-compaction-recovery () null)
(defun test-terminal-client-compaction-recovery ()
  "Test that a client renders the recovery stage from semantic history after a resize."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration))
           (client       (fullscreen-test--ui (make-instance 'recording-terminal :columns 67 :rows 12)))
           (record       (list :summary :seq 1 :time 0 :through-seq 0 :summary "older work"
                               :recovery '(:outcome :success :stages ((:tier :metadata)))))
           (semantic     (application-transcript--durable (application-client-history--scope conversation)
                                                          record)))
      (with-terminal-ui (active client)
        (terminal-channel-records-reset (terminal-channel-records-create active) (list semantic) nil)
        (dolist (columns '(nil 105 49 170))
          (when columns
            (terminal-ui-resize active columns :rows 12))
          (let* ((viewport (fullscreen-terminal-ui-viewport active))
                 (text     (clinedi:transcript-viewport-chunk-text viewport 0)))
            (test-assert (search "metadata" text)
                         "The client displays the recovery stage."))))))
  nil)

(-> test-terminal-fullscreen-fact-lookups () null)
(defun test-terminal-fullscreen-fact-lookups ()
  "Insert complete fact lookups by clicking their rendered tokens after reflow."
  (let* ((terminal (make-instance 'recording-terminal :columns 120 :rows 16))
         (ui       (fullscreen-test--ui terminal))
         (ids      '("m-12345" "m-67890")))
    (with-terminal-ui (active ui)
      (setf (terminal-ui-action-function active)
            (lambda (action)
              (when (eq (first action) ':insert)
                (terminal-ui-set-input active (second action)))))
      (fullscreen-test--present
       active (list (list ':facts (application--related-facts-notice 2 :ids ids) nil)))
      (dolist (columns '(120 40 120))
        (terminal-ui-resize active columns :rows 16)
        (dolist (id ids)
          (terminal-ui-set-input active "draft")
          (terminal-ui--paint-live active)
          (let* ((frame (map 'list #'clinedi:ansi-strip (fullscreen-test--frame active)))
                 (row   (position-if (lambda (text) (search id text)) frame))
                 (text  (and row (nth row frame)))
                 (start (and text (search id text))))
            (test-assert start "each fact lookup exposes a clickable identifier")
            (when start
              (fullscreen-test--click active (1+ start) (1+ row))
              (test-assert
               (string= (line-editor-text (terminal-ui-editor active))
                        (format nil "(fact ~S)" id))
               "clicking a highlighted identifier inserts the complete quoted lookup")))))))
  nil)

(-> test-terminal-fullscreen-markdown-reflow () null)
(defun test-terminal-fullscreen-markdown-reflow ()
  "Reflow application Markdown, preserving structure, widgets and viewport identity."
  (with-test-configuration (configuration)
    (let* ((terminal     (make-instance 'recording-terminal :columns 32 :rows 12))
           (ui           (fullscreen-test--ui terminal))
           (application  (make-instance 'application :configuration configuration
                                        :conversation               (conversation-create configuration)
                                        :ui                         ui))
           (source       (format nil "~{~A ~}~%~%Intentional first line~%Intentional second line~%~%- first list item with several words to wrap~%- second item~%~%```lisp~%(print :first)~%(print :second)~%```~%~%| Name | Description |~%| --- | --- |~%| alpha | a sufficiently long table cell to wrap |"
                                 (loop repeat 12 append '("alpha" "beta" "gamma" "delta"))))
           (presentation (fullscreen-test--markdown-presentation
                          application (concatenate 'string source
                                                   (format nil "~%~%[local-file](docs/a+b%20c.md#part)"))
                          1)))
      (with-terminal-ui (active ui)
        (setf (terminal-ui-completion-root active) (config :working-directory configuration))
        (fullscreen-test--present active (list presentation))
        (let* ((viewport (fullscreen-terminal-ui-viewport active))
               (tag      (clinedi:transcript-viewport-last-tag viewport))
               (narrow   (clinedi:transcript-viewport-row-count viewport)))
          (terminal-ui-process-event active ':scroll-top)
          (terminal-ui-resize active 72 :rows 12)
          (fullscreen-test--assert-markdown-replay active 72)
          (test-assert (< (clinedi:transcript-viewport-row-count viewport) narrow)
                       "a wider pane unwraps existing paragraph rows")
          (terminal-ui-resize active 32 :rows 12)
          (fullscreen-test--assert-markdown-replay active 32)
          (test-assert
           (and (= narrow (clinedi:transcript-viewport-row-count viewport))
                (= 1 (fullscreen-test--chunk-count active))
                (equal tag (clinedi:transcript-viewport-last-tag viewport))
                (integerp (fullscreen-test--top active)))
           "width round trips preserve the resident publication and scrolled mode")
          (fullscreen-test--present active (list presentation))
          (test-assert (= 1 (fullscreen-test--chunk-count active))
                       "replaying the durable record does not duplicate the answer")
          ;; Lay out every committed row to exercise widget hits after both resizes.
          (clinedi:transcript-viewport-layout viewport 10000)
          (let ((actions
                  (loop for row below (clinedi:transcript-viewport-row-count viewport)
                        for text = (fullscreen-test--row-text active row)
                        for column = (search "⧉ copy" text)
                        when column
                          collect (nth-value 0 (clinedi:transcript-viewport-hit
                                                viewport (1+ column) (1+ row))))))
            (test-assert
             (some (lambda (action)
                     (and (eq (first action) ':copy)
                          (string= (string-trim '(#\Newline) (second action))
                                   (format nil "(print :first)~%(print :second)"))))
                   actions)
             "reflow retains a code-copy widget with the original multiline source"))
          (let ((action
                  (loop for row below (clinedi:transcript-viewport-row-count viewport)
                        for text = (fullscreen-test--row-text active row)
                        for column = (search "local-file" text)
                        when column
                          return (nth-value 0 (clinedi:transcript-viewport-hit
                                               viewport (1+ column) (1+ row))))))
            (test-assert
             (equal action
                    (list ':open-url
                          (concatenate 'string
                                       (platform-file-uri
                                        *platform*
                                        (merge-pathnames "docs/a+b c.md"
                                                         (config :working-directory configuration)))
                                       "#part")))
             "a local link resolves against the workspace after reflow"))))))
  nil)

(-> test-terminal-fullscreen-markdown-rollback-residency () null)
(defun test-terminal-fullscreen-markdown-rollback-residency ()
  "Roll back failed semantic reflow and charge source to bounded resident chunks."
  (let* ((terminal (make-instance 'recording-terminal :columns 32 :rows 12))
         (ui       (fullscreen-test--ui terminal))
         (source   (format nil "~{~A ~}~%" (loop repeat 20 collect "paragraph"))))
    (with-terminal-ui (active ui)
      (fullscreen-test--present
       active (loop for identifier in '(:first :second)
                    collect (list identifier source (list :markdown (list :source source :finished-p t)))))
      (terminal-ui-process-event active ':scroll-top)
      (let* ((viewport (fullscreen-terminal-ui-viewport active))
             (text     (clinedi:transcript-viewport-chunk-text viewport 0))
             (index    (fullscreen-terminal-ui-presentation-records active))
             (top      (fullscreen-test--top active))
             (render   (symbol-function 'terminal-ui-fullscreen--markdown-content))
             (calls    0))
        ;; A publication notices geometry before applying its new operation.
        (setf (terminal-columns terminal) 72)
        (test-call-with-function-replacements
         (list (list 'terminal-ui-fullscreen--markdown-content
                     (lambda (observed record width)
                       (when (= 2 (incf calls))
                         (error 'simple-error :format-control "Synthetic Markdown render failure."))
                       (funcall render observed record width))))
         (lambda ()
           (test-assert
            (handler-case (progn (terminal-ui-append-finalized active ':retry "later") nil)
              (simple-error () t))
            "a renderer failure aborts the pending publication")))
        (test-assert
         (and (= 32 (clinedi:transcript-viewport-width viewport))
              (= 2 (fullscreen-test--chunk-count active))
              (string= text (clinedi:transcript-viewport-chunk-text viewport 0))
              (eq index (fullscreen-terminal-ui-presentation-records active))
              (eql top (fullscreen-test--top active))
              (not (gethash ':retry (terminal-ui-finalized-identifiers active))))
         "failed reflow restores geometry, chunks, source index, anchor and deduplication state")
        (test-assert (terminal-ui-append-finalized active ':retry "later")
                     "the same publication succeeds after the renderer recovers")
        (fullscreen-test--assert-markdown-replay active 72))))
  (let ((*fullscreen-transcript-character-limit* 3000))
    (let* ((terminal (make-instance 'recording-terminal :columns 40 :rows 12))
           (ui       (fullscreen-test--ui terminal))
           (source   (format nil "~{~A ~}" (loop repeat 35 collect "resident"))))
      (with-terminal-ui (active ui)
        (fullscreen-test--present
         active (loop for identifier below 50
                      collect (list identifier source (list :markdown (list :source source :finished-p t)))))
        (let* ((viewport (fullscreen-terminal-ui-viewport active))
               (chunks   (clinedi::transcript-viewport--chunks viewport))
               (index    (fullscreen-terminal-ui-presentation-records active)))
          (test-assert
           (and (plusp (clinedi:transcript-viewport-evicted-count viewport))
                (= (hash-table-count index) (length chunks))
                (not (gethash 0 index))
                (<= (clinedi::transcript-viewport--weight viewport)
                    *fullscreen-transcript-character-limit*))
           "source records share native chunk residency and disappear with eviction")
          (loop for width in '(72 32 72)
                do (terminal-ui-resize active width :rows 12)
                   (loop for chunk across (clinedi::transcript-viewport--chunks viewport)
                         for record = (terminal-ui-fullscreen--markdown-record
                                       active (clinedi::viewport-chunk-tag chunk))
                         for markdown = (getf record :markdown)
                         do (multiple-value-bind (text display regions)
                                (terminal-ui-fullscreen--markdown-content active record width)
                              (let ((fresh (clinedi:make-transcript-viewport :width width)))
                                (clinedi:transcript-viewport-append fresh text display :regions regions)
                                (test-assert
                                 (= (clinedi::viewport-chunk-weight chunk)
                                    (+ (clinedi::viewport-chunk-weight
                                        (aref (clinedi::transcript-viewport--chunks fresh) 0))
                                       (length (getf markdown :source))
                                       (loop for span in (getf markdown :header)
                                             sum (length (terminal-span-text span)))))
                                 "each width replay charges retained source exactly once")))))))))
  nil)


;;;; -- General Resident Sources and Publication Work --

(-> test-terminal-fullscreen-decoded-source-reflow () null)
(defun test-terminal-fullscreen-decoded-source-reflow ()
  "Reuse publication decoding and semantic source previews through reflow and outcomes."
  (with-test-configuration (configuration)
    (let* ((*fullscreen-transcript-character-limit* 50000)
           (terminal                                (make-instance 'recording-terminal :columns 120 :rows 24))
           (ui                                      (fullscreen-test--ui terminal))
           (application                             (make-instance 'application :configuration configuration
                                                                               :tool-registry  (make-default-tool-registry)
                                                                               :conversation (conversation-create configuration) :ui ui))
           (forms                                   (coerce (loop for index below 12
                                                                 collect (format nil "(let ((value ~D))~%  (list :value value :last-source ~D))"
                                                                                 index index))
                                                            'vector))
           (call                                    (list :provider-item :seq 1 :wire-json
                                                          (json-encode
                                                           (agent-test-call :call-id "decoded-source" :namespace "lisp" :name "eval"
                                                                            :arguments (json-encode (json-object "forms" forms))))))
           (result                                  (list :tool-result :seq 2 :call-id "decoded-source" :tool "lisp.eval"
                                                          :status ':ok :output "(:body-source (list :value 42))"))
           (key                                     (application--tool-outcome-key application ':call "decoded-source"))
           (decode                                  #'json-decode)
           (render                                  #'render-source)
           (decodes                                 0)
           (renders                                 0))
      (with-terminal-ui (active ui)
        (test-call-with-function-replacements
         (list (list 'json-decode
                     (lambda (source) (incf decodes) (funcall decode source)))
               (list 'render-source
                     (lambda (&rest arguments) (incf renders) (apply render arguments))))
         (lambda ()
           (fullscreen-test--present active (list (application--record-presentation application call)))
           (test-assert (and (plusp decodes) (plusp renders))
                        "the initial publication primes decoding and highlighted source")
           (let* ((viewport       (fullscreen-terminal-ui-viewport active))
                  (initial-weight (terminal-ui-fullscreen--record-source-characters
                                   (gethash key (fullscreen-terminal-ui-presentation-records active))))
                  (initial-charge (clinedi:transcript-viewport-resident-characters viewport)))
             (labels ((resident ()
                        "Find the current copy-on-write presentation record."
                        (gethash key (fullscreen-terminal-ui-presentation-records active)))

                      (reflow (needle &key join-source-rows-p)
                        "Exercise width changes without decoding or highlighting retained source again."
                        (setf decodes 0 renders 0)
                        (dolist (width '(32 90 120))
                          (terminal-ui-resize active width :rows 24)
                          (let* ((text   (clinedi:transcript-viewport-chunk-text viewport 0))
                                 (source (if join-source-rows-p
                                             (format nil "~{~A~}"
                                                     (loop for row in (uiop:split-string text :separator '(#\Newline))
                                                           when (uiop:string-prefix-p "  │ " row)
                                                             collect (subseq row 4)))
                                             text)))
                            (test-assert (search needle source)
                                         (format nil "the retained source contains ~S at width ~D" needle width))))
                       (test-assert (and (zerop decodes) (zerop renders))
                                    "width-only reflow reuses decoded values and source-preview spans")))
               (reflow ":value")
               (test-assert (not (search ":last-source 11" (clinedi:transcript-viewport-chunk-text viewport 0)))
                            "the original publication keeps the bounded input preview")
               (with-terminal-ui-locked (active)
                 (terminal-ui-fullscreen--toggle-tool-input active key))
               (test-assert (and (plusp renders)
                                 (search ":last-source 11" (clinedi:transcript-viewport-chunk-text viewport 0)))
                            "expansion renders and retains the previously unseen full-input variant")
               (let* ((expanded (resident))
                      (weight   (terminal-ui-fullscreen--record-source-characters expanded))
                      (entry    (funcall (getf expanded :expanded-entry-layout) 120)))
                 (test-assert (and (> weight initial-weight)
                                   (> (clinedi:transcript-viewport-resident-characters viewport)
                                      initial-charge))
                              "expanded cached source rows increase the actual viewport charge")
                 (test-assert (find ':syntax-keyword entry :key #'terminal-span-style)
                              "cached previews retain semantic syntax styles rather than themed ANSI")
                  ;; Soft wraps may split the keyword; the rail is not part of the source.
                 (reflow ":last-source 11" :join-source-rows-p t)
                 (with-terminal-ui-locked (active)
                   (terminal-ui-fullscreen--toggle-tool-input active key))
                 (test-assert (and (zerop renders)
                                   (not (search ":last-source 11" (clinedi:transcript-viewport-chunk-text viewport 0)))
                                   (= weight (terminal-ui-fullscreen--record-source-characters (resident))))
                              "collapse reuses its preview and keeps both retained variants charged"))
               (fullscreen-test--present active (list (application--record-presentation application result)))
               (test-assert (and (= 1 (fullscreen-test--chunk-count active))
                                 (functionp (getf (resident) :body-layout)))
                            "a folded outcome retains its own primed source layout")
               (reflow ":body-source")
               (terminal-ui-append-finalized active ':eviction (make-string 50000 :initial-element #\x))
               (test-assert (and (= 1 (fullscreen-test--chunk-count active)) (null (resident)))
                            "viewport eviction releases the indexed source and its cache closures"))))))))
  nil)

(-> test-terminal-fullscreen-source-tool-reflow () null)
(defun test-terminal-fullscreen-source-tool-reflow ()
  "Rerender original call arguments and folded outcomes across inline/table layouts."
  (with-test-configuration (configuration)
    (let* ((terminal    (make-instance 'recording-terminal :columns 120 :rows 16))
           (ui          (fullscreen-test--ui terminal))
           (application (make-instance 'application :configuration configuration
                                       :conversation (conversation-create configuration) :ui ui))
           (call        (list :provider-item :seq 1
                              :wire-json
                              (json-encode
                               (agent-test-call :call-id "source-call" :namespace "test" :name "echo"
                                                :arguments "{\"value\":\"alpha beta gamma delta epsilon zeta eta theta\"}"))))
           (result      (list :tool-result :seq 2 :call-id "source-call" :tool "test.echo"
                              :status ':error :output "A detailed failure whose source wraps under the call.")))
      (with-terminal-ui (active ui)
        (fullscreen-test--present active (list (application--record-presentation application call)))
        (let* ((viewport (fullscreen-terminal-ui-viewport active))
               (wide     (clinedi:transcript-viewport-chunk-text viewport 0))
               (tag      (clinedi:transcript-viewport-last-tag viewport)))
          (test-assert (search " :value " wide)
                       "a wide call retains its argument in the inline header")
          (terminal-ui-resize active 32 :rows 16)
          (test-assert
           (and (> (clinedi:transcript-viewport-row-count viewport) 1)
                (search "theta" (clinedi:transcript-viewport-chunk-text viewport 0)))
           "a narrow call uses fresh table/continuation rows rather than clipping its old header")
          (terminal-ui-resize active 120 :rows 16)
          (test-assert (string= wide (clinedi:transcript-viewport-chunk-text viewport 0))
                       "widening restores the original argument source and inline header")
          (fullscreen-test--present active (list (application--record-presentation application result)))
          (test-assert (= 1 (fullscreen-test--chunk-count active))
                       "the outcome folds into the source-backed invocation")
          (loop for width in '(32 90 120)
                do (terminal-ui-resize active width :rows 16)
                   (let* ((index  (fullscreen-terminal-ui-presentation-records active))
                          (record (gethash (first tag) index)))
                     (multiple-value-bind (text display regions)
                         (terminal-ui-fullscreen--record-content active record width)
                       (declare (ignore display regions))
                       (test-assert
                        (and (string= text (clinedi:transcript-viewport-chunk-text viewport 0))
                             (search "! " text)
                             (search "detailed" text)
                             (functionp (getf record :body-layout))
                             (eq (getf record :state) ':failure)
                             (equal tag (clinedi:transcript-viewport-last-tag viewport)))
                        "folded outcome source reflows with its original call and lifecycle state"))))))))
  nil)

(-> fullscreen-test--long-lisp-source-rail () null)
(defun fullscreen-test--long-lisp-source-rail ()
  "Expanded long literals fit their rail without losing source text or click targets."
  (let* ((source      (concatenate 'string
                                   "\"self[._](eval|define|set|diff|exercise|discard|commit|status|checkpoint|generations|rollback)"
                                   (format nil "~{~A~}\"" (loop repeat 24 collect "界é"))))
         (description (list :header "▸ lisp.eval" :sources (list source) :line-limit 8
                            :lisp-columns 80 :input-key "long-literal")))
    (dolist (columns '(28 55 96))
      (let* ((entry  (application--source-input-entry description columns :expanded-p t))
             (lines  (rest (uiop:split-string (terminal--spans-text entry) :separator '(#\Newline))))
             (action '(:toggle-tool-input "long-literal")))
        (test-assert (and (rest lines)
                          (every (lambda (line)
                                   (and (uiop:string-prefix-p "  │ " line)
                                        (< (text-cell-width line) columns)
                                        (not (eql (char line 4) (code-char #x301))))) lines))
                     "every continuation has a rail and fits in terminal cells without splitting a grapheme")
        (test-assert (string= source (format nil "~{~A~}" (mapcar (lambda (line) (subseq line 4)) lines)))
                     "combining the display fragments recovers the exact unbroken literal")
        (test-assert (= (length lines)
                        (count-if (lambda (span)
                                    (and (termdown:widget-p span)
                                         (equal (termdown:widget-action span) action)
                                         (string= (terminal-span-text span) "│ "))) entry))
                     "each continuation rail carries the original expansion action"))))
  nil)

(-> test-terminal-fullscreen-lisp-input-expansion () null)
(defun test-terminal-fullscreen-lisp-input-expansion ()
  "Expand Lisp input by clicking its source, then reflow, fold an outcome and collapse."
  (fullscreen-test--long-lisp-source-rail)
  (with-test-configuration (configuration)
    (let* ((terminal    (make-instance 'recording-terminal :columns 100 :rows 48))
           (ui          (fullscreen-test--ui terminal))
           (application (make-instance 'application :configuration configuration
                                       :tool-registry              (make-default-tool-registry)
                                       :conversation (conversation-create configuration) :ui ui))
           (forms       (concatenate 'vector
                                     (vector "(let ((x 1) (longer-name (+ 1 2))) (list x longer-name))"
                                             (format nil "(let ((short-name 20)~%      (longer-multiline-name 200)) (list short-name longer-multiline-name))"))
                                     (loop for index below 12
                                           collect (format nil "(let ((value ~D)) (list :value value :complete-source \"the complete compact input extends beyond the visible preview\"))" index))
                                     #("(list :expanded-final #.(error \"display only\") absent-package:item)")))
           (item        (agent-test-call :call-id "expand-call" :namespace "lisp" :name "eval"
                                         :arguments (json-encode (json-object "forms" forms))))
           (call        (list :provider-item :seq 1 :wire-json (json-encode item)))
           (result      (list :tool-result :seq 2 :call-id "expand-call" :tool "lisp.eval"
                              :status ':error :output "Failure detail")))
      (with-terminal-ui (active ui)
        (terminal-ui-set-input active "draft")
        (fullscreen-test--present active (list (application--record-presentation application call)))
        (let* ((viewport (fullscreen-terminal-ui-viewport active))
               (tag      (clinedi:transcript-viewport-last-tag viewport))
               (key      (application--tool-outcome-key application ':call "expand-call"))
               (preview  (clinedi:transcript-viewport-chunk-text viewport 0)))
          (labels ((toggle-input ()
                     (terminal-ui-process-event active ':scroll-top)
                     (let* ((frame (map 'list #'clinedi:ansi-strip (fullscreen-test--frame active)))
                            (row   (position-if (lambda (text) (search "(let" text)) frame)))
                        (test-assert row "the form text is visible and clickable")
                        (when row
                         (fullscreen-test--click active (1+ (search "(let" (nth row frame))) (1+ row))))))
            (test-assert (not (search ":expanded-final" preview))
                         "the initial input uses the bounded preview")
            (toggle-input)
            (let* ((expanded (clinedi:transcript-viewport-chunk-text viewport 0))
                   (lines    (uiop:split-string expanded :separator '(#\Newline))))
              (test-assert (search ":expanded-final" expanded)
                           "clicking input exposes every form, including unreadable display-only source")
              (dolist (binding-pair '(("(x " "1)" "(longer-name " "(+ 1 2)")
                                      ("(short-name " "20)" "(longer-multiline-name "
                                       "200)) (list short-name longer-multiline-name))")))
                (destructuring-bind (short-name short-value long-name long-value) binding-pair
                  (let* ((short-line   (find-if (lambda (line) (search short-name line)) lines))
                         (long-line    (find-if (lambda (line) (search long-name line)) lines))
                         (short-column (and short-line (search short-value short-line)))
                         (long-column  (and long-line (search long-value long-line))))
                    (test-assert (and short-column long-column (= short-column long-column))
                                 (format nil "the expanded input aligns the binding values in ~A" short-line))))))
            (let* ((record     (gethash key (fullscreen-terminal-ui-presentation-records active)))
                   (entry      (funcall (getf record :expanded-entry-layout) 100))
                   (invocation (application--tool-call-invocation (application--provider-call item))))
              (test-assert (find ':syntax-keyword entry :key #'terminal-span-style)
                           "expanded input uses the existing Lisp syntax renderer")
              (test-assert (and invocation
                                (some (lambda (span)
                                        (and (termdown:widget-p span)
                                             (equal (termdown:widget-action span) (list ':insert invocation))))
                                      entry))
                           "the expanded call header inserts the original invocation"))
            (dolist (width '(32 100))
              (terminal-ui-resize active width :rows 48)
              (test-assert (and (search ":expanded-final" (clinedi:transcript-viewport-chunk-text viewport 0))
                                (search "absent-package:item" (clinedi:transcript-viewport-chunk-text viewport 0))
                                (equal tag (clinedi:transcript-viewport-last-tag viewport)))
                           "the expanded source wraps without clipping in its original chunk"))
            (fullscreen-test--present active (list (application--record-presentation application result)))
            (test-assert (and (= 1 (fullscreen-test--chunk-count active))
                              (search ":expanded-final" (clinedi:transcript-viewport-chunk-text viewport 0))
                              (search "Failure detail" (clinedi:transcript-viewport-chunk-text viewport 0)))
                         "a folded outcome preserves the expanded input and its result")
            (toggle-input)
            (test-assert (and (not (search ":expanded-final" (clinedi:transcript-viewport-chunk-text viewport 0)))
                              (search "Failure detail" (clinedi:transcript-viewport-chunk-text viewport 0))
                              (string= "draft" (line-editor-text (terminal-ui-editor active))))
                         "clicking expanded input collapses it without changing the result or composer"))))))
  nil)

(-> test-terminal-fullscreen-source-prose-reflow () null)
(defun test-terminal-fullscreen-source-prose-reflow ()
  "Restore user prose wrapping from source rather than from a width-baked span list."
  (with-test-configuration (configuration)
    (let* ((terminal    (make-instance 'recording-terminal :columns 32 :rows 12))
           (ui          (fullscreen-test--ui terminal))
           (application (make-instance 'application :configuration configuration
                                       :conversation (conversation-create configuration) :ui ui))
           (source      (format nil "~{~A ~}~%An intentional second line."
                                (loop repeat 8 append '("alpha" "beta" "gamma"))))
           (record      (list :message :seq 1 :role ':user :content source)))
      (with-terminal-ui (active ui)
        (let ((presentation (application--record-presentation application record)))
          (fullscreen-test--present active (list presentation))
          (let* ((viewport (fullscreen-terminal-ui-viewport active))
                 (narrow   (clinedi:transcript-viewport-row-count viewport)))
            (loop for width in '(80 24 80 32)
                  do (terminal-ui-resize active width :rows 12)
                     (let* ((metadata (gethash (first presentation)
                                               (fullscreen-terminal-ui-presentation-records active)))
                            (entry    (let ((*application-transcript-layout-columns* width))
                                        (conversation-record-entry application record))))
                       (multiple-value-bind (text display regions)
                           (terminal-ui--finalized-content active entry :group (getf metadata :group))
                         (declare (ignore display regions))
                         (test-assert
                          (string= (concatenate 'string (getf metadata :prefix) text)
                                   (clinedi:transcript-viewport-chunk-text viewport 0))
                          "resident prose matches fresh source rendering at every width")))
                     (when (= width 80)
                       (test-assert (< (clinedi:transcript-viewport-row-count viewport) narrow)
                                    "a wider pane unwraps user prose")))
            (test-assert (= 1 (fullscreen-test--chunk-count active))
                         "prose round trips retain one publication"))))))
  nil)

(-> test-terminal-fullscreen-idle-publication-work () null)
(defun test-terminal-fullscreen-idle-publication-work ()
  "Keep idle/editor/scroll paints independent of resident transcript storage."
  (let* ((terminal (make-instance 'recording-terminal :columns 40 :rows 12))
         (ui       (fullscreen-test--ui terminal)))
    (with-terminal-ui (active ui)
      (fullscreen-test--present
       active (loop with source = "Resident paragraph with enough words to wrap."
                    for identifier below 30
                    collect (list identifier source (list :markdown (list :source source :finished-p t)))))
      (let ((checkpoints 0)
            (copies      0)
            (renders     0)
            (checkpoint  (symbol-function 'clinedi:transcript-viewport-checkpoint))
            (copy        (symbol-function 'terminal-ui-fullscreen--copy-publication-value))
            (render      (symbol-function 'terminal-ui-fullscreen--record-content)))
        (test-call-with-function-replacements
         (list
          (list 'clinedi:transcript-viewport-checkpoint
                (lambda (viewport) (incf checkpoints) (funcall checkpoint viewport)))
          (list 'terminal-ui-fullscreen--copy-publication-value
                (lambda (value) (incf copies) (funcall copy value)))
          (list 'terminal-ui-fullscreen--record-content
                (lambda (observed record width &rest arguments)
                  (incf renders) (apply render observed record width arguments))))
         (lambda ()
           (terminal-ui--present-live active)
           (terminal-ui-set-input active "typing")
           (terminal-ui-process-event active ':scroll-top)
           (terminal-ui--present-live active)
           (test-assert (and (zerop checkpoints) (zerop copies) (zerop renders))
                        "idle, composer and scroll paints do no resident snapshot or source-layout work"))))))
  nil)
