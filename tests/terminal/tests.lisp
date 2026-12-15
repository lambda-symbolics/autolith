(in-package #:autolith)

;;;; -- Recording Terminal --

(defclass recording-terminal (terminal)
  ((chunks
    :initform      nil
    :accessor      recording-terminal-chunks
    :type          list
    :documentation "Trusted renderer writes captured in reverse chronological order."))
  (:documentation "A deterministic interactive terminal used by terminal seam tests."))

(defmethod terminal--write ((terminal recording-terminal) (text string))
  "Capture trusted TEXT written through TERMINAL."
  (push text (recording-terminal-chunks terminal))
  nil)

(defmethod terminal-flush ((terminal recording-terminal))
  "Finish a recording TERMINAL write batch without external effects."
  (declare (ignore terminal))
  nil)

(defmethod terminal-start ((terminal recording-terminal))
  "Start TERMINAL and emulate only bracketed paste activation."
  (unless (terminal-started-p terminal)
    (setf (terminal-started-p terminal) t
          (terminal-interactive-p terminal) t)
    (terminal--write terminal (terminal-bracketed-paste-enable-sequence)))
  terminal)

(defmethod terminal-stop ((terminal recording-terminal))
  "Stop TERMINAL and emulate only bracketed paste deactivation."
  (when (terminal-started-p terminal)
    (terminal--write terminal (terminal-bracketed-paste-disable-sequence))
    (setf (terminal-started-p terminal) nil
          (terminal-interactive-p terminal) nil))
  terminal)

(defmethod terminal-read-event ((terminal recording-terminal))
  "Return end-of-input because recording terminals have no input queue."
  (declare (ignore terminal))
  :end-of-input)


;;;; -- Scripted Terminal --

(defclass scripted-terminal (recording-terminal)
  ((events
    :initarg       :events
    :initform      nil
    :accessor      scripted-terminal-events
    :type          list
    :documentation "Queued semantic input events served to the reader in order.")
   (read-callback
    :initarg       :read-callback
    :initform      nil
    :reader        scripted-terminal-read-callback
    :type          (option function)
    :documentation "The optional callback invoked immediately before returning an event."))
  (:documentation "A recording terminal replaying scripted input events."))

(defclass failing-recording-terminal (recording-terminal)
  ((fail-next-write-p
    :initform      nil
    :accessor      failing-recording-terminal-fail-next-write-p
    :type          boolean
    :documentation "Whether the next trusted write should signal a terminal failure."))
  (:documentation "A recording terminal with one explicitly injected write failure."))

(defmethod terminal--write ((terminal failing-recording-terminal) (text string))
  "Fail or capture trusted TEXT according to TERMINAL's injection state."
  (if (failing-recording-terminal-fail-next-write-p terminal)
      (progn
        (setf (failing-recording-terminal-fail-next-write-p terminal) nil)
        (error 'terminal-error
               :message   "Injected terminal write failure."
               :operation ':write
               :cause     nil))
      (call-next-method)))

(defmethod terminal-read-event ((terminal scripted-terminal))
  "Serve the next scripted event, or end of input when exhausted."
  (let ((callback (scripted-terminal-read-callback terminal)))
    (when callback
      (funcall callback)))
  (or (pop (scripted-terminal-events terminal)) :end-of-input))

(defclass shared-output-terminal (scripted-terminal)
  ((output
    :initarg       :output
    :reader        shared-output-terminal-output
    :type          stream
    :documentation "Owned sink shared by renderer writes and explicitly bound diagnostics."))
  (:documentation "A scripted terminal with a real shared character-output sink."))

(defmethod terminal--write ((terminal shared-output-terminal) (text string))
  "Mirror trusted renderer TEXT into TERMINAL's shared sink."
  (write-string text (shared-output-terminal-output terminal))
  (call-next-method))


;;;; -- Test Helpers --

(-> recording-terminal-output (recording-terminal) string)
(defun recording-terminal-output (terminal)
  "Return all output captured by TERMINAL in write order."
  (with-output-to-string (stream)
    (dolist (chunk (reverse (recording-terminal-chunks terminal)))
      (write-string chunk stream))))

(-> recording-terminal-reset (recording-terminal) recording-terminal)
(defun recording-terminal-reset (terminal)
  "Discard output previously captured by TERMINAL."
  (setf (recording-terminal-chunks terminal) nil)
  terminal)

(-> test-terminal-control-z-decodes-as-detach () null)
(defun test-terminal-control-z-decodes-as-detach ()
  "Decode legacy and enhanced Ctrl-Z through the real terminal transport."
  (dolist (text (list (string (code-char 26))
                      (format nil "~C[122;5u" #\Escape)
                      (format nil "~C[90;5u" #\Escape)))
    (let ((terminal (make-instance 'stream-terminal
                                   :input-stream          (make-string-input-stream text)
                                   :output-stream         (make-string-output-stream)
                                   :input-file-descriptor -1)))
      (setf (terminal-interactive-p terminal) t)
      (test-assert (eq (terminal-read-event terminal) ':detach)
                   "raw and enhanced Ctrl-Z have the same detach event")))
  nil)

(-> terminal-tests--csi-final-index (string integer) (option integer))
(defun terminal-tests--csi-final-index (text start)
  "Return the final-byte index for a CSI in TEXT beginning at START."
  (loop for index from start below (length text)
        when (<= #x40 (char-code (char text index)) #x7e)
          return index))

(-> terminal-tests--private-mode-parameters-p (string integer integer) boolean)
(defun terminal-tests--private-mode-parameters-p (text start end)
  "Return true when TEXT parameters between START and END select an alternate screen."
  (and (< start end)
       (char= (char text start) #\?)
       (loop with parameter-start = (1+ start)
             for separator = (or (position #\; text
                                           :start parameter-start
                                           :end   end)
                                 end)
             for value = (parse-integer text
                                        :start        parameter-start
                                        :end          separator
                                        :junk-allowed t)
             thereis (member value '(47 1047 1049))
             while (< separator end)
             do (setf parameter-start (1+ separator)))))

(-> terminal-tests--forbidden-control-p (string) boolean)
(defun terminal-tests--forbidden-control-p (text)
  "Return true when TEXT enters an alternate screen or erases a display or scrollback."
  (block nil
    (loop with index = 0
          while (< index (length text))
          for character = (char text index)
          for code = (char-code character)
          do (cond
               ((and (= code 27)
                     (< (1+ index) (length text))
                     (char= (char text (1+ index)) #\c))
                (return t))
               ((or (and (= code 27)
                         (< (1+ index) (length text))
                         (char= (char text (1+ index)) #\[))
                    (= code #x9b))
                (let* ((parameter-start (if (= code #x9b)
                                            (1+ index)
                                            (+ index 2)))
                       (final-index
                         (terminal-tests--csi-final-index text parameter-start)))
                  (unless final-index
                    (return t))
                  (let ((final (char text final-index)))
                    (when (or (char= final #\J)
                              (and (member final '(#\h #\l))
                                   (terminal-tests--private-mode-parameters-p
                                    text parameter-start final-index)))
                      (return t)))
                  (setf index final-index)))
               (t
                nil))
             (incf index))
    nil))


;;;; -- Focused Terminal Tests --

(-> test-terminal-finalized-scrollback () null)
(defun test-terminal-finalized-scrollback ()
  "Test that resize and live activity never replay finalized transcript rows."
  (let* ((terminal (make-instance 'recording-terminal :columns 18))
         (ui       (terminal-ui-create :terminal terminal)))
    (terminal-ui-start ui)
    (loop for identifier from 1 to 20
          do (terminal-ui-append-finalized
              ui
              identifier
              (format nil "IMMUTABLE-~2,'0D" identifier)))
    (recording-terminal-reset terminal)
    (terminal-ui-set-status ui "streaming token one")
    (terminal-ui-set-status ui "streaming token two")
    (terminal-ui-process-event ui '(:insert "draft"))
    (terminal-ui-resize ui 9)
    (let ((live-output (recording-terminal-output terminal)))
      (loop for identifier from 1 to 20
            do (test-assert
                (not (search (format nil "IMMUTABLE-~2,'0D" identifier)
                             live-output))
                "live repaint does not replay finalized transcript text"))
      (test-assert
       (not (terminal-tests--forbidden-control-p live-output))
       "live repaint and resize preserve terminal scrollback"))
    (terminal-ui-stop ui))
  nil)

(-> test-terminal-resize-frame () null)
(defun test-terminal-resize-frame ()
  "Test that a wider terminal resize replaces the reflowed live region once."
  (let* ((terminal (make-instance 'recording-terminal :columns 8))
         (ui       (terminal-ui-create :terminal terminal)))
    (with-terminal-ui (active-ui ui)
      (terminal-ui-process-event
       active-ui
       '(:insert "a long wrapped input line"))
      (recording-terminal-reset terminal)
      (terminal-ui-resize active-ui 24)
      (test-assert (= (length (recording-terminal-chunks terminal)) 1)
                   "resize reflows and replaces the live region in one frame")))
  nil)

(-> test-terminal-resize-lock-contention () null)
(defun test-terminal-resize-lock-contention ()
  "Defer resize consumption behind presentation work, then apply the newest size."
  (let* ((terminal       (make-instance 'recording-terminal :columns 60 :rows 20))
         (ui             (terminal-ui-create :terminal terminal))
         (state-lock     (make-lock "Autolith resize contention test"))
         (condition      (make-condition-variable :name "Autolith resize contention test"))
         (held-p         nil)
         (release-p      nil)
         (returned-p     nil)
         (reader-result  ':not-returned)
         (reader-failure nil)
         (callback-calls 0)
         (holder         nil)
         (reader         nil)
         (pending        (cons 24 120))
         (callback       (lambda (candidate)
                           (declare (ignore candidate))
                           (incf callback-calls)
                           (shiftf pending nil))))
    (with-terminal-ui (active-ui ui)
      (unwind-protect
           (progn
             (setf holder
                   (make-thread
                    (lambda ()
                      (with-terminal-ui-locked (active-ui)
                        (with-lock-held (state-lock)
                          (setf held-p t)
                          (condition-notify condition)
                          (loop until release-p
                                do (condition-wait condition state-lock :timeout 2)))))
                    :name "Autolith resize lock holder"))
             (test-assert
              (task-tests--wait-until
               (lambda () (with-lock-held (state-lock) held-p)) 1)
              "the resize fixture holds the presentation lock in another thread")
             (setf reader
                   (make-thread
                    (lambda ()
                      (handler-case
                          (setf reader-result (terminal-ui-refresh-size active-ui callback))
                        (error (failure)
                          (setf reader-failure failure)))
                      (with-lock-held (state-lock)
                        (setf returned-p t)
                        (condition-notify condition)))
                    :name "Autolith nonblocking resize reader"))
             (test-assert
              (task-tests--wait-until
               (lambda () (with-lock-held (state-lock) returned-p)) 1)
              "the reader returns before the publisher releases the presentation lock")
             (test-assert
              (and (null reader-failure) (null reader-result) (zerop callback-calls)
                   (equal pending '(24 . 120))
                   (= (terminal-columns terminal) 60))
              "contention returns NIL without invoking the callback or consuming pending geometry")
             (setf pending (cons 26 122)))
        (with-lock-held (state-lock)
          (setf release-p t)
          (condition-notify condition))
        (when holder (join-thread holder))
        (when reader (join-thread reader)))
      (test-assert
       (and (terminal-ui-refresh-size active-ui callback)
            (= callback-calls 1)
            (= (terminal-rows terminal) 26)
            (= (terminal-columns terminal) 122)
            (null pending))
       "the next reader poll consumes the size that is pending once contention ends")
      (test-assert
       (and (null (terminal-ui-refresh-size active-ui nil))
            (null (terminal-ui-refresh-size active-ui (constantly nil))))
       "absent callbacks and callbacks without a pending size return NIL")
      (dolist (invalid '((0 . 80) (24 . 0) (24 80)))
        (test-assert
         (handler-case
             (progn (terminal-ui-refresh-size active-ui (constantly invalid)) nil)
           (terminal-error (failure)
             (eq (terminal-error-operation failure) ':resize)))
         "invalid callback geometry signals the resize domain condition"))
      (test-assert
       (and (terminal-ui-refresh-size active-ui (constantly '(27 . 123)))
            (= (terminal-rows terminal) 27)
            (= (terminal-columns terminal) 123))
       "a callback failure releases the presentation lock for subsequent valid geometry")
      (with-terminal-ui-locked (active-ui)
        (test-assert
         (and (terminal-ui-refresh-size active-ui (constantly '(28 . 124)))
              (= (terminal-columns terminal) 124)
              (sb-thread:holding-mutex-p (terminal-ui-lock active-ui)))
         "a modal reader can resize under its existing presentation lock without releasing it"))))
  nil)

(-> test-terminal-history-replacement () null)
(defun test-terminal-history-replacement ()
  "Test history loading preserves drafts and retains an unbounded input history."
  (let* ((terminal (make-instance 'recording-terminal :columns 40))
         (editor
           (line-editor-create
            :history       '("older" "newer")
            :history-limit 2))
         (ui       (terminal-ui-create :terminal terminal :editor editor)))
    (terminal-ui-set-input ui "draft")
    (terminal-ui-process-event ui :history-previous)
    (terminal-ui-process-event ui :left)
    (terminal-ui-load-history ui '("one" "two" "three"))
    (test-assert
     (equalp (line-editor-history editor) #("two" "three"))
     "history loading honors the target editor's custom limit")
    (test-assert
     (and (string= (line-editor-text editor) "draft")
          (= (line-editor-cursor editor) 5)
          (not (terminal-ui--editor-history-navigating-p editor)))
     "history loading restores the draft and leaves obsolete traversal")
    (terminal-ui-process-event ui :left)
    (terminal-ui-load-history ui '("alpha" "beta"))
    (test-assert
     (and (string= (line-editor-text editor) "draft")
          (= (line-editor-cursor editor) 4))
     "history loading preserves an ordinary draft cursor exactly")
    (terminal-ui-process-event ui :submit)
    (test-assert
     (equalp (line-editor-history editor) #("beta" "draft"))
     "replacement history remains extendable and bounded"))
  (let* ((terminal (make-instance 'recording-terminal :columns 40))
         (editor   (line-editor-create))
         (ui       (terminal-ui-create :terminal terminal :editor editor))
         (entries  (loop for index from 0 below 101
                         collect (format nil "history ~D" index))))
    (terminal-ui-load-history ui entries)
    (test-assert
     (= (length (line-editor-history editor)) 101)
     "the default editor retains more than one hundred restored inputs")
    (terminal-ui-process-event ui :history-previous)
    (test-assert
     (string= (line-editor-text editor) "history 100")
     "history navigation reaches the newest restored input")
    (loop repeat 100 do (terminal-ui-process-event ui :history-previous))
    (test-assert
     (string= (line-editor-text editor) "history 0")
     "history navigation reaches the oldest restored input")
    (terminal-ui-process-event ui :history-next)
    (test-assert
     (string= (line-editor-text editor) "history 1")
     "history navigation advances after crossing one hundred inputs")
    (terminal-ui-set-input ui "new input")
    (terminal-ui-process-event ui :submit)
    (test-assert
     (string= (aref (line-editor-history editor) 101) "new input")
     "a newly submitted input follows the complete restored history"))
  nil)

(-> test-terminal-image-attachments () null)
(defun test-terminal-image-attachments ()
  "Test pasted image labels, submission payloads, pruning, and history recall."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (first-image   (merge-pathnames "first image.png" root))
         (second-image  (merge-pathnames "second image.png" root))
         (terminal      (make-instance 'recording-terminal :columns 40))
         (editor        (line-editor-create))
         (ui            (terminal-ui-create :terminal terminal :editor editor)))
    (unwind-protect
         (progn
           (test-conversation--write-tiny-png first-image)
           (test-conversation--write-tiny-png second-image)
           (with-terminal-ui (active-ui ui)
             (terminal-ui-process-event
              active-ui
              (list :paste (format nil "'~A'" (namestring first-image))))
             (terminal-ui-process-event active-ui '(:insert " describe this"))
             (test-assert
              (string= (line-editor-text editor)
                       "[Image #1] describe this")
              "pasting an image pathname inserts a numbered image label")
             (multiple-value-bind (action submitted)
                 (terminal-ui-process-event active-ui :submit)
               (test-assert (eq action :submit)
                            "an image draft remains an ordinary submission")
               (test-assert
                (and (typep submitted 'user-message-input)
                     (string= (user-message-input-text submitted)
                              "[Image #1] describe this")
                     (equal (user-message-input-image-pathnames submitted)
                            (list (truename first-image))))
                "image submission preserves text and the absolute local path"))
             (terminal-ui-process-event active-ui :history-previous)
             (multiple-value-bind (action recalled)
                 (terminal-ui-process-event active-ui :submit)
               (test-assert
                (and (eq action :submit)
                     (typep recalled 'user-message-input)
                     (equal (user-message-input-image-pathnames recalled)
                            (list (truename first-image))))
                "Clinedi history recall restores image attachment metadata"))
             (terminal-ui-process-event
              active-ui
              (list :paste (format nil "'~A'" (namestring first-image))))
             (terminal-ui-process-event
              active-ui
              (list :paste (format nil "'~A'" (namestring second-image))))
             (line-editor-set-text editor "[Image #2] only")
             (multiple-value-bind (action pruned)
                 (terminal-ui-process-event active-ui :submit)
               (test-assert
                (and (eq action :submit)
                     (typep pruned 'user-message-input)
                     (string= (user-message-input-text pruned)
                              "[Image #1] only")
                     (equal (user-message-input-image-pathnames pruned)
                            (list (truename second-image))))
                "deleted image labels prune attachments and renumber survivors"))))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-terminal-input-decoding () null)
(defun test-terminal-input-decoding ()
  "Test the application's literal Ctrl-V policy over Clinedi buffered input."
  (let* ((payload  (format nil "first~%second"))
         (terminal (stream-terminal-create
                    :input-stream          (make-string-input-stream
                                            (concatenate 'string (string (code-char 22)) payload))
                    :output-stream         (make-string-output-stream)
                    :input-file-descriptor -1)))
    (setf (terminal-interactive-p terminal) t)
    (test-assert (equal (terminal-read-event terminal) (list ':paste payload))
                 "application Ctrl-V input becomes a single literal paste")
    (test-assert (eq (terminal-read-event terminal) ':stream-end)
                 "the paste consumes exactly its buffered input"))
  nil)

(-> test-terminal--context-colors (terminal-ui keyword integer) null)
(defun test-terminal--context-colors (ui theme width)
  "Test that only the used count changes color in THEME at WIDTH cells."
  (let ((table (terminal-theme-style-table (terminal-theme-find theme))))
    (labels ((foreground (span)
               "Return the sRGB foreground of SPAN in THEME."
               (color-value (style-foreground (rest (assoc (terminal-span-style span) table)))))

             (used-color (used)
               "Check the window color and return the color of the USED count."
               (terminal-ui-set-context-usage ui :used used :window 272000 :compaction-limit 200000)
               (destructuring-bind (count suffix) (last (terminal-ui--status-row-at ui 0 width) 2)
                 (test-assert (equal (foreground suffix) '(188 188 188))
                              "The window and separator are gray.")
                 (foreground count))))
      (destructuring-bind (low gray yellow orange red over)
          (mapcar #'used-color '(0 40000 90000 140000 190000 265000))
        (test-assert (and (equal low gray) (equal gray '(188 188 188))
                          (equal yellow '(255 223 64))
                          (> (second yellow) (second orange) (second red))
                          (> (first orange) (second orange) (third orange))
                          (equal red '(255 80 80)) (equal red over))
                     (format nil "The ~A count changes from gray through yellow and orange to red at ~D columns." theme width)))))
  nil)

(-> test-terminal-context-meter () null)
(defun test-terminal-context-meter ()
  "Test that only the used count turns red near compaction and that narrow rows fit."
  (let* ((terminal (make-instance 'recording-terminal :columns 120))
         (ui       (terminal-ui-create :terminal terminal :clock-function (lambda () 0))))
    (with-terminal-ui (active-ui ui)
      (flet ((row-text (width)
               "Return the modeline text at WIDTH cells."
               (terminal-ui--raw-spans-text (terminal-ui--status-row-at active-ui 0 width))))
        (terminal-ui-set-context-usage active-ui :used 0 :window 1050000 :compaction-limit 840000)
        (test-assert (and (terminal-ui--status-row-visible-p active-ui)
                          (string= (string-left-trim " " (row-text 120)) "LIVE  0 / 1.05M used"))
                     "An idle modeline shows both counts without a track.")
        (terminal-ui-set-idle-status-details active-ui (list (terminal-span ':status-model "model")))
        (terminal-ui-set-context-usage active-ui :used 262500 :window 1050000 :compaction-limit 840000)
        (let ((idle (row-text 120)))
          (test-assert (and (uiop:string-prefix-p "model" idle)
                            (uiop:string-suffix-p idle "263K / 1.05M used"))
                       "The idle modeline shows the model and right-aligned context counts."))
        (terminal-ui-set-status active-ui "working")
        (loop for width from 1 to 40
              for text = (row-text width)
              do (test-assert (and (<= (text-cell-width text) width)
                                   (or (< width 10) (search "263K/1.05M" text) (search "263K / 1.05M used" text))
                                   (or (< width 23) (search "REPL ∙ 00:00" text)))
                              (format nil "The ~D-column modeline fits counts before activity." width)))
        (terminal-ui-set-context-usage active-ui :used 1050000 :window 1050000 :compaction-limit 840000)
        (test-assert (and (not (search "REPL ∙ 00:00" (row-text 23)))
                          (string= (row-text 24) "REPL ∙ 00:00 1.05M/1.05M")
                          (string= (row-text 25) "REPL ∙ 00:00  1.05M/1.05M"))
                     "The gap narrows by one cell before the activity disappears.")
        (dolist (theme '(:autolith :almighty))
          (dolist (width '(9 120))
            (test-terminal--context-colors active-ui theme width))))))
  nil)

(-> test-terminal-async-lisp-prompt () null)
(defun test-terminal-async-lisp-prompt ()
  "Test async Lisp prompt classification and rendered editor mapping."
  (let ((whitespace (format nil "?~C~C~C~C~Cvalue"
                            #\Space #\Tab #\Newline #\Return #\Page)))
    (test-assert (= (input-async-lisp-prefix-length "? ") 2)
                 "a question mark followed by a space is an async Lisp prefix")
    (test-assert (= (input-async-lisp-prefix-length whitespace) 6)
                 "all supported Lisp whitespace extends the async prefix")
    (dolist (text '("" "?" "??" "?foo" "?x foo"))
      (test-assert (null (input-async-lisp-prefix-length text))
                   (format nil "~S is ordinary chat input" text)))
    (dolist (text (list "? " whitespace))
      (test-assert (input-async-lisp-p text)
                   "supported async Lisp prefixes classify as async drafts"))
    (dolist (text '("" "?" "??" "?foo" "?x foo"))
      (test-assert (not (input-async-lisp-p text))
                   (format nil "~S is not an async Lisp draft" text))))
  (test-assert (input-lisp-p "(form")
               "ordinary Lisp drafts retain their opening-parenthesis semantics")
  (test-assert (not (input-lisp-p "? (form"))
               "question-mark drafts do not alter ordinary Lisp classification")
  (let* ((terminal (make-instance 'recording-terminal :columns 40))
         (ui       (terminal-ui-create :terminal terminal :prompt "❯ ")))
    (terminal-ui-set-input ui "? (+ 1 2)")
    (multiple-value-bind (rows cursor)
        (terminal-ui--prompt-content ui)
      (let ((text (terminal-rendered-row-text rows)))
        (test-assert (search "? (+ 1 2)" text)
                     "async Lisp renders a question-mark prompt and visible form")
        (test-assert (not (search "❯" text))
                     "async Lisp replaces the ordinary prompt marker")
        (test-assert (string= (line-editor-text (terminal-ui-editor ui)) "? (+ 1 2)")
                     "async Lisp keeps the raw editor input intact")
        (test-assert (= cursor 9)
                     "cursor mapping excludes the hidden async Lisp prefix")))))

(-> test-terminal-notice-lock-contention () null)
(defun test-terminal-notice-lock-contention ()
  "Test notice updates never wait behind ordinary presentation work."
  (let* ((terminal               (make-instance 'recording-terminal :columns 60))
         (ui                     (terminal-ui-create :terminal terminal))
         (state-lock             (make-lock "Autolith notice contention test"))
         (condition              (make-condition-variable
                                  :name "Autolith notice contention test"))
         (ui-lock-held-p         nil)
         (release-ui-lock-p      nil)
         (notice-call-returned-p nil)
         (holder                 nil)
         (setter                 nil))
    (terminal-ui-start ui)
    (unwind-protect
         (progn
           (setf holder
                 (make-thread
                  (lambda ()
                    (with-terminal-ui-locked (ui)
                      (with-lock-held (state-lock)
                        (setf ui-lock-held-p t)
                        (condition-notify condition)
                       (loop until release-ui-lock-p
                             do (condition-wait condition state-lock)))))
                  :name "Autolith notice lock holder"))
           (test-assert
            (task-tests--wait-until
             (lambda ()
               (with-lock-held (state-lock) ui-lock-held-p))
             1)
            "the contention test holds the presentation lock")
           (setf setter
                 (make-thread
                  (lambda ()
                    (terminal-ui-set-notice
                     ui "must not appear" :duration-seconds 5/2)
                    (with-lock-held (state-lock)
                      (setf notice-call-returned-p t)
                      (condition-notify condition)))
                  :name "Autolith nonblocking notice setter"))
           (test-assert
            (task-tests--wait-until
             (lambda ()
               (with-lock-held (state-lock) notice-call-returned-p))
             1)
            "a notice update returns while presentation remains locked")
           (test-assert (null (terminal-ui-notice ui))
                        "a contended notice is dropped instead of delayed"))
      (with-lock-held (state-lock)
        (setf release-ui-lock-p t)
        (condition-notify condition))
      (when setter
        (ignore-errors (join-thread setter)))
      (when holder
        (ignore-errors (join-thread holder)))
      (ignore-errors (terminal-ui-stop ui))))
  nil)

(-> test-terminal-compaction-indicator () null)
(defun test-terminal-compaction-indicator ()
  "Test compaction state, refresh timing, and idempotent lifecycle updates."
  (let* ((clock       0)
         (clock-calls 0)
         (terminal    (make-instance 'recording-terminal :columns 60))
         (ui          (terminal-ui-create
                       :terminal       terminal
                       :clock-function (lambda ()
                                         (incf clock-calls)
                                         clock))))
    (with-terminal-ui (active-ui ui)
      (terminal-ui-set-status active-ui "working")
      (terminal-ui-set-context-usage active-ui :used 20 :window 100 :compaction-limit 80)
      (recording-terminal-reset terminal)
      (terminal-ui-set-compacting active-ui t)
      (test-assert
       (terminal-ui-compacting-p active-ui)
       "starting compaction records active state")
      (test-assert
       (= (terminal-ui-compaction-started-at active-ui) 0)
       "starting compaction records its start time")
      (test-assert
       (= (length (recording-terminal-chunks terminal)) 1)
       "starting compaction repaints")
      (let ((rows (terminal-ui--prompt-prefix-rows active-ui 0)))
        (test-assert (and (= 2 (length rows))
                          (search "COMPACTING" (terminal--spans-text (second rows))))
                     "compaction uses the modeline without adding a prompt row"))
      (test-assert (string= "COMPACT"
                            (terminal--spans-text (terminal-ui--status-row-at active-ui 0 7)))
                   "a narrow modeline clips its compaction label to one row")
      (recording-terminal-reset terminal)
      (let ((calls-before-repeat clock-calls))
        (terminal-ui-set-compacting active-ui t)
        (test-assert
         (= clock-calls calls-before-repeat)
         "repeating active compaction does not read the clock")
        (test-assert
         (string= (recording-terminal-output terminal) "")
         "repeating active compaction does not repaint"))
      (setf clock 0.1)
      (test-assert (not (terminal-ui-refresh-status active-ui))
                   "time within one flash phase does not repaint")
      (setf clock 0.2)
      (test-assert (terminal-ui-refresh-status active-ui)
                   "the next flash phase repaints")
      (recording-terminal-reset terminal)
      (terminal-ui-set-compacting active-ui nil)
      (test-assert
       (not (terminal-ui-compacting-p active-ui))
       "clearing compaction removes active state")
      (test-assert
       (null (terminal-ui-compaction-started-at active-ui))
       "clearing compaction removes timing state")
      (test-assert
       (= (length (recording-terminal-chunks terminal)) 1)
       "clearing compaction repaints")
      (let ((text (terminal--spans-text (terminal-ui--status-row-at active-ui clock 60))))
        (test-assert (and (search "20 / 100 used" text) (not (search "COMPACTING" text)))
                     "clearing compaction restores the context meter"))
      (recording-terminal-reset terminal)
      (let ((calls-before-repeat clock-calls))
        (terminal-ui-set-compacting active-ui nil)
        (test-assert
         (= clock-calls calls-before-repeat)
         "repeating cleared compaction does not read the clock")
        (test-assert
         (string= (recording-terminal-output terminal) "")
         "repeating cleared compaction does not repaint")))
   nil))

(-> test-terminal-command-completion () null)
(defun test-terminal-command-completion ()
  "Test suggestion filtering, selection movement, acceptance, and submission."
  (let* ((terminal (make-instance 'recording-terminal :columns 60))
         (completions
           '((:name "(help)" :argument nil :description "show this reference")
             (:name "(resume" :argument "ID)" :description "load a conversation")
             (:name "(rollback" :argument "ID)" :description "select a generation")
             (:name "(quit)" :argument nil :description "leave Autolith")
             (:name "(exit)" :argument nil :description "leave Autolith (alias of quit)"
              :primary "(quit)")))
         (ui       (terminal-ui-create :terminal    terminal
                                       :completions completions)))
    (with-terminal-ui (active-ui ui)
      (let ((editor (terminal-ui-editor active-ui)))
        (flet ((matching-names ()
                 "Return the names of the completions matching the input."
                 (mapcar (lambda (entry) (getf entry :name))
                         (terminal-ui--matching-completions active-ui))))
          (terminal-ui-set-input active-ui "(")
          (test-assert
           (equal (matching-names) '("(help)" "(resume" "(rollback" "(quit)"))
           "browsing every command hides aliases behind their canonical names")
          (terminal-ui-set-input active-ui "(e")
          (test-assert
           (equal (matching-names) '("(exit)"))
           "an alias appears once the typed text stops matching its command"))
        (terminal-ui-set-input active-ui "")
        (recording-terminal-reset terminal)
        (terminal-ui-process-event active-ui '(:insert "(r"))
        (let ((painted (recording-terminal-output terminal)))
          (test-assert (search "(resume ID)" painted)
                       "typing a command prefix paints matching suggestions")
          (test-assert (search "(rollback ID)" painted)
                       "every matching command is suggested")
          (test-assert (not (search "(quit)" painted))
                       "commands outside the typed prefix are not suggested"))
        (recording-terminal-reset terminal)
        (terminal-ui-process-event active-ui :escape)
        (test-assert (not (search "(resume ID)"
                                  (recording-terminal-output terminal)))
                     "escape hides a passive completion menu")
        (terminal-ui-process-event active-ui :complete)
        (test-assert (string= (line-editor-text editor) "(rollback )")
                     "tab cycles to and previews the next command")
        (test-assert (terminal-ui-completion-active-p active-ui)
                     "tab keeps command completion selection active")
        (terminal-ui-process-event active-ui :complete)
        (test-assert (string= (line-editor-text editor) "(resume )")
                     "repeated tab cycles through command completions")
        (terminal-ui-process-event
         active-ui
         :complete-previous
         :queue-completion-p t
         :queue-editing-p t)
        (test-assert (string= (line-editor-text editor) "(rollback )")
                     "command completions take precedence over follow-up cycling")
        (terminal-ui-process-event active-ui :complete)
        (terminal-ui-process-event active-ui '(:insert "draft"))
        (test-assert (string= (line-editor-text editor) "(resume draft)")
                     "ordinary input retains the selected completion")
        (test-assert (not (terminal-ui-completion-active-p active-ui))
                     "ordinary input dismisses completion selection")
        (terminal-ui-set-input active-ui "")
        (terminal-ui-process-event active-ui '(:insert "(r"))
        (terminal-ui-process-event active-ui :history-next)
        (test-assert (not (terminal-ui-completion-active-p active-ui))
                     "history keys do not hijack an unbegun completion")
        (terminal-ui-process-event active-ui :down)
        (test-assert (terminal-ui-completion-active-p active-ui)
                     "arrow keys begin completion for a typed command prefix")
        (test-assert (string= (line-editor-text editor) "(rollback )")
                     "arrow keys move the completion selection")
        (terminal-ui-process-event active-ui :escape)
        (test-assert (string= (line-editor-text editor) "(r)")
                     "escape restores the prefix from before completion")
        (terminal-ui-set-input active-ui "")
        (clinedi:line-editor-replace-history editor '("(hel" "(quit)"))
        (recording-terminal-reset terminal)
        (terminal-ui-process-event active-ui :history-previous)
        (test-assert (string= (line-editor-text editor) "(quit)")
                     "history recall restores the newest command")
        (test-assert (not (terminal-ui-completion-active-p active-ui))
                     "history recall does not begin completion")
        (test-assert (not (search "leave Autolith"
                                  (recording-terminal-output terminal)))
                     "history recall does not paint command suggestions")
        (test-assert
         (not (terminal-ui-completion-menu-present-p active-ui))
         "history traversal makes retained completion state non-renderable")
        (recording-terminal-reset terminal)
        (terminal-ui-process-event active-ui :up)
        (test-assert (string= (line-editor-text editor) "(hel")
                     "arrows continue history through recalled commands")
        (test-assert (not (search "show this reference"
                                  (recording-terminal-output terminal)))
                     "continued history recall still hides command suggestions")
        (terminal-ui-process-event active-ui :complete)
        (test-assert (terminal-ui-completion-active-p active-ui)
                     "tab can still begin completion on a recalled command")
        (recording-terminal-reset terminal)
        (terminal-ui-process-event active-ui :escape)
        (test-assert (not (search "show this reference"
                                  (recording-terminal-output terminal)))
                     "escape hides the completion menu")
        (test-assert (string= (line-editor-text editor) "(hel")
                     "escape restores the recalled history entry")
        (test-assert (terminal-ui--editor-history-navigating-p editor)
                     "escape restores history traversal after completion")
        (terminal-ui-process-event active-ui :down)
        (test-assert (string= (line-editor-text editor) "(quit)")
                     "history navigation continues after completion is cancelled")
        (terminal-ui-set-input active-ui "")
        (terminal-ui-process-event active-ui '(:insert "(q"))
        (multiple-value-bind (action payload)
            (terminal-ui-process-event active-ui :submit)
          (test-assert (eq action :submit)
                       "enter on an argument-free suggestion submits")
          (test-assert (string= payload "(quit)")
                       "enter submits the completed command name"))
        (terminal-ui-process-event active-ui '(:insert "plain text"))
        (multiple-value-bind (action payload)
            (terminal-ui-process-event active-ui :complete)
          (test-assert (eq action ':submit)
                       "idle tab submits outside command completion")
          (test-assert (string= payload "plain text")
                       "idle tab submits the complete editor contents"))
        (dolist (case '(("(job.continuity :" 0 nil "an open form")
                        ("(job.continuity :)" 1 nil "a form with its paired closer after the cursor")
                        ("(job.continuity :id \"a(b\"" 0 nil "an open form with a parenthesis in a string")
                        ("(print #\\()" 0 t "a closed form with a parenthesis character")))
          (destructuring-bind (text closers submits-p description) case
            (terminal-ui-process-event active-ui (list :insert text))
            (dotimes (count closers)
              (terminal-ui-process-event active-ui :left))
            (let ((action (terminal-ui-process-event active-ui :complete)))
              (test-assert (eq (eq action ':submit) submits-p)
                           (format nil "tab without completions ~:[keeps~;submits~] ~A"
                                   submits-p description))
              (unless submits-p
                (test-assert (uiop:string-prefix-p text (line-editor-text (terminal-ui-editor active-ui)))
                             (format nil "tab leaves ~A as typed" description))
                (terminal-ui-set-input active-ui "")))))
        (terminal-ui-process-event active-ui '(:insert "queued follow-up"))
        (multiple-value-bind (action payload)
            (terminal-ui-process-event
             active-ui :complete :queue-completion-p t)
          (test-assert (eq action :queue)
                       "tab queues a non-empty draft while a turn is active")
          (test-assert (string= payload "queued follow-up")
                       "queued submission returns the complete draft"))
        (multiple-value-bind (action payload)
            (terminal-ui-process-event
             active-ui :complete :queue-completion-p t)
          (declare (ignore payload))
          (test-assert (eq action ':edit-queue)
                       "empty active-turn tab requests queued follow-up editing"))
        (multiple-value-bind (action payload)
            (terminal-ui-process-event
             active-ui :complete-previous :queue-completion-p t)
          (declare (ignore payload))
          (test-assert
           (not (eq action ':cycle-queue))
           "shift-tab does not cycle without a recalled follow-up"))
        (terminal-ui-set-input active-ui "")
        (multiple-value-bind (action payload)
            (terminal-ui-process-event
             active-ui :complete :queue-editing-p t)
          (declare (ignore payload))
          (test-assert
           (eq action ':kept)
           "empty tab keeps an already recalled follow-up selected"))
        (terminal-ui-set-input active-ui "edited follow-up")
        (multiple-value-bind (action payload)
            (terminal-ui-process-event
             active-ui
             :complete-previous
             :queue-editing-p t)
          (test-assert (eq action ':cycle-queue)
                       "shift-tab requests recalled follow-up cycling")
          (test-assert (string= payload "edited follow-up")
                       "follow-up cycling snapshots the edited draft"))
        (let ((image
                (merge-pathnames "follow-up-cycle.png"
                                 (uiop:temporary-directory))))
          (terminal-ui-set-input
           active-ui
           (user-message-input-create
            :text            "[Image #1] revise"
            :image-pathnames (list image)))
          (multiple-value-bind (action payload)
              (terminal-ui-process-event
               active-ui
               :complete-previous
               :queue-editing-p t)
            (test-assert
             (and (eq action ':cycle-queue)
                  (typep payload 'user-message-input)
                  (equal (user-message-input-image-pathnames payload)
                         (list image)))
             "follow-up cycling preserves image attachments"))))))
  (let* ((terminal (make-instance 'recording-terminal :columns 60))
         (completions
           '((:name "(help)" :argument nil :description "show this reference")))
         (ui       (terminal-ui-create
                    :terminal            terminal
                    :completion-function (lambda () completions))))
    (with-terminal-ui (active-ui ui)
      (terminal-ui-process-event active-ui '(:insert "(n"))
      (test-assert
       (not (search "(new)" (recording-terminal-output terminal)))
       "a dynamic completion provider initially omits unregistered commands")
      (setf completions
            '((:name "(help)" :argument nil :description "show this reference")
              (:name "(new)" :argument nil :description "start a conversation")))
      (test-assert
       (find "(new)"
             (terminal-ui--matching-completions active-ui)
             :key  (lambda (entry) (getf entry :name))
             :test #'string=)
       "dynamic command completion observes registry changes without rebuilding UI")))
  nil)

(-> test-terminal-lisp-operation-completion () null)
(defun test-terminal-lisp-operation-completion ()
  "Test registered parenthesized operation suggestions and acceptance."
  (let* ((terminal (make-instance 'recording-terminal :columns 72))
         (completions
           '((:name "(help)" :argument nil :description "show this reference")
             (:name "(permissions" :argument "[ask|auto])" :description "choose command access")
             (:name "(permissions :ask)" :argument nil :description "ask before commands"
              :primary "(permissions")
             (:name "(permissions :auto)" :argument nil :description "classify commands"
              :primary "(permissions")
             (:name "(resource.read" :argument ":uri URI)"
              :description "read one resource")))
         (ui       (terminal-ui-create :terminal terminal :completions completions)))
    (with-terminal-ui (active-ui ui)
      (let ((editor (terminal-ui-editor active-ui)))
        (recording-terminal-reset terminal)
        (terminal-ui-process-event active-ui '(:insert "(r"))
        (let ((painted (recording-terminal-output terminal)))
          (test-assert (search "(resource.read :uri URI)" painted)
                       "typing an opening parenthesis suggests registered tools")
          (test-assert (not (search "(help)" painted))
                       "parenthesized completion filters unrelated operations"))
        (test-assert (string= (line-editor-text editor) "(r)")
                     "typing an opening parenthesis pairs it")
        (terminal-ui-process-event active-ui :complete)
        (test-assert (and (string= (line-editor-text editor) "(resource.read )")
                          (= (line-editor-cursor editor) 15))
                     "tool completion inserts the canonical Lisp function name before the paired closer")
        (terminal-ui--cancel-completion active-ui)
        (terminal-ui-set-input active-ui "")
        (terminal-ui-process-event active-ui '(:insert "(h"))
        (multiple-value-bind (action payload)
            (terminal-ui-process-event active-ui :submit)
          (test-assert (and (eq action ':submit) (string= payload "(help)"))
                       "an accepted closed operation replaces the paired closer"))
        (terminal-ui-set-input active-ui "(h")
        (multiple-value-bind (action payload)
            (terminal-ui-process-event active-ui :submit)
          (test-assert (eq action ':submit)
                       "enter accepts an argument-free Lisp operation")
          (test-assert (string= payload "(help)")
                       "accepted Lisp completion includes its closing parenthesis"))
        (terminal-ui-set-input active-ui " (h")
        (test-assert (null (terminal-ui--matching-completions active-ui))
                     "leading whitespace preserves prose without Lisp completion")
        (terminal-ui-set-input active-ui "(resource.read :uri")
        (test-assert (null (terminal-ui--matching-completions active-ui))
                     "operation completion stops after the function name")
        (flet ((matching-names ()
                 "Return the names of the completions matching the input."
                 (mapcar (lambda (entry) (getf entry :name))
                         (terminal-ui--matching-completions active-ui))))
          (terminal-ui-set-input active-ui "/h")
          (test-assert (null (matching-names)) "a leading slash does not offer command completion")
          (terminal-ui-set-input active-ui "(p")
          (test-assert
           (equal (matching-names) '("(permissions"))
           "a Lisp prefix offers one canonical row instead of every option")
          (terminal-ui-set-input active-ui "(permissions ")
          (test-assert
           (equal (matching-names) '("(permissions :ask)" "(permissions :auto)"))
           "Lisp argument prefixes offer finite command options")))))
  nil)

(-> test-terminal-path-completion-write (pathname string) null)
(defun test-terminal-path-completion-write (pathname contents)
  "Write CONTENTS to PATHNAME, creating parent directories as needed."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname :direction ':output :if-exists ':supersede)
    (write-string contents stream))
  nil)

(-> test-terminal-path-completion () null)
(defun test-terminal-path-completion ()
  "Test @ workspace file completion in prose and Lisp drafts."
  (let ((root
          (uiop:ensure-directory-pathname
           (merge-pathnames
            (format nil "autolith-path-completion-~A/" (make-identifier))
            (uiop:temporary-directory)))))
    (unwind-protect
         (let* ((docs (merge-pathnames "docs/" root))
                (git  (merge-pathnames ".git/" root)))
           (test-terminal-path-completion-write
            (merge-pathnames "documentation.org" docs) "docs")
           (test-terminal-path-completion-write
            (merge-pathnames "guide.org" docs) "guide")
           (test-terminal-path-completion-write
            (merge-pathnames "src/main.lisp" root) "(defpackage #:demo)")
           (test-terminal-path-completion-write
            (merge-pathnames "config" git) "gitdir")
           (multiple-value-bind (start end token)
               (terminal-path-token "see @docs/docu please" 13)
             (test-assert (and (eql start 4) (eql end 14) (string= token "@docs/docu"))
                          "@ tokens are bounded by whitespace"))
           (multiple-value-bind (start end token)
                (terminal-path-token "(channel.send :text \"read @docs/g\")" 32)
              (test-assert (and (eql start 26) (eql end 33) (string= token "@docs/g"))
                          "@ tokens stop at Lisp string quotes"))
           (test-assert (null (nth-value 2 (terminal-path-token "see docs" 3)))
                        "a cursor in whitespace has no path token")
           (test-assert (null (nth-value 2 (terminal-path-token "docs/g" 5)))
                        "a path without @ does not complete")
           (let ((names
                   (mapcar (lambda (entry) (getf entry :name))
                           (terminal-path-completion-entries root "@docs/docu"))))
             (test-assert (equal names '("docs/documentation.org"))
                          "accepting @ inserts the path without @"))
           (test-assert
            (equal '("src/model-selection.lisp" "docs/guide.org")
                   (application-path--file-result-paths
                    (format nil
                            "2 results shown, 2 matched, 80 indexed; page 0.~%src/model-selection.lisp [git:clean] [12 bytes]~%docs/guide.org [40 bytes]~%next-page: 1~%")))
            "fff result text yields relative paths")
           (test-assert
            (equal '("docs/guide.org")
                   (mapcar (lambda (entry) (getf entry :name))
                           (terminal-path-completion-entries
                            root
                            "@g"
                            :search-function
                            (lambda (query)
                              (and (string= query "g")
                                   '("docs/guide.org"))))))
            "a search function ranks all files for the @ query")
           (test-assert (null (terminal-path-completion-entries root "/docs/g"))
                        "a slash path without @ does not complete")
           (let ((entries (terminal-path-completion-entries root "@"))
                 (names   nil))
             (setf names (mapcar (lambda (entry) (getf entry :name)) entries))
             (test-assert (member "docs/" names :test #'string=)
                          "@ lists workspace directories with a trailing slash")
             (test-assert (not (find ".git/" names :test #'string=))
                          "path completion skips .git")
             (test-assert (every (lambda (entry)
                                   (eq (getf entry :kind) ':path))
                                 entries)
                          "path entries are insert-only"))
           (let* ((terminal (make-instance 'recording-terminal :columns 72))
                  (ui       (terminal-ui-create
                             :terminal        terminal
                             :completion-root root
                             :completions
                             '((:name "(help)" :argument nil
                                :description "show this reference")))))
             (with-terminal-ui (active-ui ui)
               (terminal-ui-set-input active-ui "(h")
               (test-assert
                (find "(help)"
                      (terminal-ui--matching-completions active-ui)
                      :key  (lambda (entry) (getf entry :name))
                      :test #'string=)
                "parenthesized input offers its operation completion")
               (terminal-ui-set-input active-ui "/docs/docu")
               (test-assert (null (terminal-ui--matching-completions active-ui))
                            "/docs/docu without @ is not a file mention")
               (terminal-ui-set-input active-ui "read @docs/gde and stop")
               (line-editor-set-text
                (terminal-ui-editor active-ui)
                "read @docs/gde and stop"
                :cursor 13)
               (test-assert
                (equal '("docs/guide.org")
                       (mapcar (lambda (entry) (getf entry :name))
                               (terminal-ui--matching-completions active-ui)))
                "non-contiguous @ paths complete in the middle of a draft")
               (terminal-ui-process-event active-ui :complete)
               (test-assert
                (string= (line-editor-text (terminal-ui-editor active-ui))
                         "read docs/guide.org and stop")
                "accepting an @ mention drops @ and keeps the rest")
               (terminal-ui--end-completion active-ui)
               (selector-set-items (terminal-ui-completion-selector active-ui) nil)
               (let ((source "(channel.send :text \"read @docs/gde\")"))
                (line-editor-set-text
                 (terminal-ui-editor active-ui)
                 source
                 :cursor 34)
                (test-assert
                 (equal '("docs/guide.org")
                        (mapcar (lambda (entry) (getf entry :name))
                                (terminal-ui--matching-completions active-ui)))
                 "@ mentions complete inside a Lisp prompt form")
                (terminal-ui-process-event active-ui :complete)
                (test-assert
                 (string= (line-editor-text (terminal-ui-editor active-ui))
                          "(channel.send :text \"read docs/guide.org\")")
                 "accepting @ inside Lisp drops @ and keeps the quotes"))
               (terminal-ui-set-input active-ui "(resource.read :uri")
               (test-assert (null (terminal-ui--matching-completions active-ui))
                            "operation arguments still do not complete as paths"))))
      (platform-delete-directory-tree *platform* root
                                      :validate          t
                                      :if-does-not-exist ':ignore)))
  (let* ((application (application-tests--ui-application))
         (terminal    (make-instance 'recording-terminal :columns 72))
         (ui          (terminal-ui-create
                       :terminal             terminal
                       :path-search-function (lambda (query)
                                               (application-path-search-files application query)))))
    (test-call-with-function-replacements
     (list (list 'search-worker-request
                 (lambda (&rest arguments)
                   (declare (ignore arguments))
                   (format nil "3 results shown, 3 matched, 3 indexed; page 0.~%docs/guide.org [40 bytes]~%src/guided-engine.lisp [80 bytes]~%other.txt [12 bytes]~%"))))
     (lambda ()
       (with-terminal-ui (active ui)
         (terminal-ui-set-input active "read @gde and stop")
         (line-editor-set-text (terminal-ui-editor active) "read @gde and stop" :cursor 8)
         (test-assert (equal '("docs/guide.org" "src/guided-engine.lisp")
                             (mapcar (lambda (entry) (getf entry :name))
                                     (terminal-ui--matching-completions active)))
                      "The indexed @ UI accepts non-contiguous matches in source order.")
         (test-assert (equal '("docs/guide.org")
                             (application-path-search-files application "gde" :limit 1))
                      "The indexed path cap follows fuzzy acceptance.")
         (terminal-ui-process-event active :complete)
         (test-assert (string= "read docs/guide.org and stop"
                               (line-editor-text (terminal-ui-editor active)))
                      "Indexed fuzzy completion replaces only the @ token.")
         (terminal-ui--end-completion active)
         (terminal-ui-set-input active "read @zzq")
         (test-assert (null (terminal-ui--matching-completions active))
                      "The indexed @ UI rejects candidates without an ordered match.")))))
  nil)

(-> test-terminal-mention-completion () null)
(defun test-terminal-mention-completion ()
  "Test @ participant completion in the composer beside @ path completion."
  (let* ((terminal (make-instance 'recording-terminal :columns 80))
         (ui       (terminal-ui-create
                    :terminal             terminal
                    :path-search-function (lambda (query) (declare (ignore query)) nil)
                    :mention-function
                    (lambda (token)
                      (remove-if-not (lambda (entry)
                                       (uiop:string-prefix-p (string-downcase token)
                                                             (subseq (getf entry :name) 1)))
                                     (list (list :name "@frob" :description "agent in b-6uouHJ")
                                           (list :name "@user" :description "human in b-6uouHJ"))))))
         (editor   (terminal-ui-editor ui)))
    (setf (terminal-interactive-p terminal) t)
    (line-editor-set-text editor "ask @fr" :cursor 7)
    (let ((matches (terminal-ui--matching-completions ui)))
      (test-assert (and (= (length matches) 1)
                        (string= (getf (first matches) :name) "@frob")
                        (eq (getf (first matches) :kind) ':mention)
                        (eql (getf (first matches) :token-start) 4)
                        (eql (getf (first matches) :token-end) 7)
                        (not (getf (first matches) :submit-p)))
                   "an @ token offers the participants starting with it, spliced over the token")
      (terminal-ui--accept-completion ui (first matches))
      (test-assert (string= (line-editor-text editor) "ask @frob ")
                   "accepting a mention keeps the @ and the rest of the draft"))
    (line-editor-set-text editor "@" :cursor 1)
    (test-assert (= 2 (count ':mention (terminal-ui--matching-completions ui)
                             :key (lambda (entry) (getf entry :kind))))
                 "a bare @ offers every participant")
    (line-editor-set-text editor "see @docs/g" :cursor 11)
    (test-assert (notany (lambda (entry) (eq (getf entry :kind) ':mention))
                         (terminal-ui--matching-completions ui))
                 "a token with a slash is a path, never a participant"))
  (let* ((terminal (make-instance 'recording-terminal :columns 80))
         (ui       (terminal-ui-create
                    :terminal             terminal
                    :path-search-function (lambda (query) (declare (ignore query)) '("file.lisp"))
                    :mention-function     (lambda (token)
                                            (declare (ignore token))
                                            '((:name "@frob" :description "agent")
                                              (:name "@user" :description "human"))))))
    (with-terminal-ui (active ui)
      (terminal-ui-set-input active "ask @")
      (dolist (expected '("ask @frob " "ask @user " "ask file.lisp " "ask @frob "))
        (terminal-ui-process-event active :complete)
        (test-assert (string= (line-editor-text (terminal-ui-editor active)) expected)
                     "Tab fills the first mention, then cycles complete tokens with one space"))
      (terminal-ui-process-event active :complete-previous)
      (test-assert (string= (line-editor-text (terminal-ui-editor active)) "ask file.lisp ")
                   "Shift-Tab cycles backwards through completed mentions and paths")
      (terminal-ui-process-event active :escape)
      (test-assert (string= (line-editor-text (terminal-ui-editor active)) "ask @")
                   "Escape restores the draft before completing")
      (terminal-ui-set-input active "ask @")
      (terminal-ui-process-event active :down)
      (terminal-ui-process-event active :complete)
      (test-assert (string= (line-editor-text (terminal-ui-editor active)) "ask @user ")
                   "the first Tab accepts the arrow-selected candidate without skipping it")
      (terminal-ui-process-event active '(:insert "please"))
      (test-assert (string= (line-editor-text (terminal-ui-editor active)) "ask @user please")
                   "typing continues after the completed mention's separator")
      (setf (terminal-ui-mention-function active) nil
            (terminal-ui-path-search-function active)
            (lambda (query) (declare (ignore query)) nil))
      (terminal-ui-set-input active "read @pending")
      (dolist (event '(:complete :complete-previous))
        (multiple-value-bind (action payload) (terminal-ui-process-event active event)
          (test-assert (and (eq action ':changed) (null payload)
                            (string= (line-editor-text (terminal-ui-editor active)) "read @pending"))
                       "Tab while waiting for @ suggestions does not submit the draft")))))
  nil)

(-> test-terminal-path-completion-background () null)
(defun test-terminal-path-completion-background ()
  "Keep completion responsive, coalesce pending queries and cache their results."
  (let* ((lock      (make-lock "completion test"))
         (gate      (make-condition-variable :name "completion test"))
         (release-p nil)
         (entered-p nil)
         (queries   nil)
         (ready     0)
         (provider
           (application-path--completion-provider
            (lambda (query)
              (with-lock-held (lock)
                (push query queries)
                (when (string= query "a")
                  (setf entered-p t)
                  (loop until release-p
                        do (condition-wait gate lock :timeout 2))))
              (when (string= query "fail")
                (error 'terminal-error :message "completion unavailable"
                                       :operation ':complete :cause nil))
              (list (concatenate 'string query ".lisp")))
            :on-ready (lambda () (with-lock-held (lock) (incf ready))))))
    (unwind-protect
         (progn
           (test-assert (null (funcall provider "a"))
                        "an unfinished search returns immediately")
           (test-assert (task-tests--wait-until
                         (lambda () (with-lock-held (lock) entered-p)) 2)
                        "the search runs independently of input")
           (test-assert (and (null (funcall provider "ab"))
                             (null (funcall provider "abc")))
                        "new queries do not wait for an older search")
           (with-lock-held (lock)
             (setf release-p t)
             (condition-notify gate))
           (test-assert (task-tests--wait-until
                         (lambda () (equal (funcall provider "abc") '("abc.lisp"))) 2)
                        "only results for the latest query are returned")
           (dotimes (index 5) (funcall provider "abc"))
           (test-assert (with-lock-held (lock) (equal (reverse queries) '("a" "abc")))
                        "pending intermediate queries and repeated paints do not repeat searches")
           (funcall provider "fail")
           (test-assert (task-tests--wait-until
                         (lambda () (with-lock-held (lock) (>= ready 2))) 2)
                        "a failed search publishes an empty completed result")
           (test-assert (null (funcall provider "fail"))
                        "failure does not return another query's stale results")
           (test-assert (task-tests--wait-until
                         (lambda () (equal (funcall provider "ok") '("ok.lisp"))) 2)
                        "completion recovers on the next query"))
      (with-lock-held (lock)
        (setf release-p t)
        (condition-notify gate))))
  nil)

(-> test-terminal-path-completion-history () null)
(defun test-terminal-path-completion-history ()
  "Test @ file completion on a recalled history draft."
  (let* ((terminal (make-instance 'recording-terminal :columns 72))
         (editor   (line-editor-create
                    :history       '("see docs" "see @g")
                    :history-limit 8))
         (ui       (terminal-ui-create
                    :terminal terminal
                    :editor   editor
                    :path-search-function
                    (lambda (query)
                      (list (format nil "hit-~A" query))))))
    (with-terminal-ui (active-ui ui)
      (terminal-ui-process-event active-ui :history-previous)
      (test-assert (string= (line-editor-text editor) "see @g")
                   "history recall restores the newest draft")
      (test-assert
       (equal '("hit-g")
              (mapcar (lambda (entry) (getf entry :name))
                      (terminal-ui--matching-completions active-ui)))
       "recalled @ tokens still search workspace files")
      (terminal-ui-process-event active-ui :up)
      (test-assert (string= (line-editor-text editor) "see docs")
                   "arrows keep moving through history while @ completion is passive")
      (terminal-ui-process-event active-ui '(:insert " @g"))
      (test-assert (not (terminal-ui--editor-history-navigating-p editor))
                   "typing on a recalled draft leaves history traversal")
      (test-assert
       (equal '("hit-g")
              (mapcar (lambda (entry) (getf entry :name))
                      (terminal-ui--matching-completions active-ui)))
       "@ completion works after editing a recalled draft")
      (terminal-ui-process-event active-ui :complete)
      (test-assert (string= (line-editor-text editor) "see docs hit-g ")
                   "tab accepts an @ mention on an edited history draft")))
  nil)

(-> test-terminal-modal-selection () null)
(defun test-terminal-modal-selection ()
  "Test application picker metadata, callbacks, draft preservation and resize."
  (let* ((terminal       (make-instance 'scripted-terminal
                                        :events '((:insert "beta") :submit) :columns 40))
         (ui             (terminal-ui-create :terminal terminal))
         (resized-p      nil)
         (hint-checked-p nil))
    (with-terminal-ui (active-ui ui)
      (terminal-ui-set-input active-ui "draft")
      (test-assert
       (string= "value-b"
                (terminal-ui-select active-ui :title "choose" :search-p t
                                     :hint (list (terminal-span ':legend-accent "Key")
                                                 (terminal-span ':legend-dim " action"))
                                     :on-event
                                     (lambda (event selector)
                                       (declare (ignore event selector))
                                       (unless hint-checked-p
                                         (setf hint-checked-p t)
                                         (let ((styles (mapcar #'terminal-span-style
                                                               (first (terminal-ui--composer-rows active-ui)))))
                                           (test-assert
                                            (equal (last styles 2) '(:legend-accent :legend-dim))
                                            "picker hints preserve distinct key and description styles"))))
                                    :items '((:name "alpha" :description "" :value "value-a")
                                             (:name "beta" :description "" :value "value-b"))
                                    :resize-callback
                                    (lambda (target)
                                      (declare (ignore target))
                                      (unless resized-p
                                        (setf resized-p t) (cons 18 32)))))
       "filtered picker returns an application's explicit candidate value")
      (test-assert (and (= (terminal-columns terminal) 32)
                        (string= (line-editor-text (terminal-ui-editor ui)) "draft")
                        (null (terminal-ui-selector ui)))
                   "modal cleanup preserves the draft and applies relayed dimensions")
      (setf (scripted-terminal-events terminal) '(:down :submit))
      (let ((replaced-p nil))
        (test-assert
         (string= "new-value"
                  (terminal-ui-select
                   active-ui :items '((:name "original" :description ""))
                   :on-event
                   (lambda (event selector)
                     (declare (ignore event selector))
                     (unless replaced-p
                       (setf replaced-p t)
                       '(:replace "new title" ((:name "same" :description "" :value "old-value")
                                               (:name "same" :description "" :value "new-value"))
                                  "new hint" "new-value")))))
         "application callback replacement keeps title, hint and explicit identity semantics"))
      (setf (scripted-terminal-events terminal) '(:down :refresh :submit))
      (test-assert
       (string= "second"
                (terminal-ui-select
                 active-ui :items '((:name "first" :description "")
                                    (:name "second" :description ""))
                 :on-event
                 (lambda (event selector)
                   (declare (ignore selector))
                   (when (eq event ':refresh)
                     '(:replace "refreshed" ((:name "first" :description "")
                                             (:name "second" :description "")))))))
       "a replacement without an explicit identity keeps the moved selection")))
  nil)

(-> test-terminal-fullscreen-picker-capacity () null)
(defun test-terminal-fullscreen-picker-capacity ()
  "Keep a twenty-entry picker navigable across terminal height changes."
  (dolist (height '(40 24 12))
    (let* ((events      (append (make-list 25 :initial-element ':down)
                                '(:inspect :shrink :inspect :grow :inspect :submit)))
           (terminal    (make-instance 'scripted-terminal :events events
                                                         :columns 100 :rows height))
           (ui          (terminal-ui-create :terminal terminal))
           (items       (loop for index below 30
                              collect (list :name        (format nil "provider-~2,'0D" index)
                                            :description "registered provider")))
           (inspections 0))
      (with-terminal-ui (active-ui ui)
        (test-assert
         (string= "provider-25"
                  (terminal-ui-select
                   active-ui :title "providers" :items items :visible-count 20
                   :on-event
                   (lambda (event selector)
                     (when (member event '(:shrink :grow :inspect))
                       (case event
                         (:shrink
                          (terminal-ui-resize ui 100 :rows 12))
                         (:grow
                          (terminal-ui-resize ui 100 :rows 40))
                         (:inspect
                          (incf inspections)
                          (test-assert
                           (= (min 20 (- (terminal-rows terminal) 4))
                              (length (clinedi:selector-window selector)))
                           "the candidate window fits the available height")
                          (test-assert
                           (some (lambda (row) (search "provider-25" row))
                                 (terminal-ui-fullscreen--frame ui nil))
                           "the selected provider is visible after scrolling or resizing")))
                       ':continue))))
         "navigation and acceptance preserve the selected provider")
        (test-assert (= inspections 3) "shrink and grow each repaint the picker"))))
  nil)

(-> test-terminal-picker-detail-column () null)
(defun test-terminal-picker-detail-column ()
  "Test picker details and descriptions align in columns under group headings."
  (let ((selector (make-selector :visible-count 10 :arrangement ':vertical)))
    (selector-set-items
     selector
      '((:name "Boot screen waits for Space" :group "terminal" :detail "yes" :description "durable")
        (:name "Theme" :group "terminal" :detail "autolith" :description "default")
        (:name "Model" :group "model" :detail "gpt-6.1-sol" :description "environment")))
    (let* ((rows (mapcar #'terminal--spans-text (terminal-ui--choice-rows selector 80)))
           (row  (lambda (label) (find-if (lambda (text) (search label text)) rows))))
      (test-assert (and (find "terminal" rows :test #'search)
                        (find "model" rows :test #'search))
                   "each group is announced by a heading row")
      (test-assert (= (search "yes" (funcall row "Boot screen waits for Space"))
                      (search "autolith" (funcall row "Theme"))
                      (search "gpt-6.1-sol" (funcall row "Model")))
                   "details start in one column")
      (test-assert (= (search "durable" (funcall row "Boot screen waits for Space"))
                      (search "default" (funcall row "Theme"))
                      (search "environment" (funcall row "Model")))
                   "descriptions start in one column after the widest detail")))
  nil)

(-> terminal-tests--call-without-host-size (function) t)
(defun terminal-tests--call-without-host-size (function)
  "Call FUNCTION with native geometry unavailable and noninteractive I/O.

Resize tests drive size changes through COLUMNS and LINES."
  (with-open-stream (*terminal-io*
                      (make-two-way-stream (make-string-input-stream "")
                                           (make-string-output-stream)))
    (test-call-with-function-replacements
     (list (list 'clinedi:terminal-file-descriptor-size
                 (lambda (file-descriptor)
                   (declare (ignore file-descriptor))
                   (values nil nil))))
     function)))

(-> test-terminal-application-read-resize () null)
(defun test-terminal-application-read-resize ()
  "Test that the outer application refreshes size before dispatching a read event."
  (let* ((previous-columns            (uiop:getenv "COLUMNS"))
         (previous-lines              (uiop:getenv "LINES"))
         (*terminal-resize-pending-p* nil)
         (terminal
           (make-instance
            'scripted-terminal
            :columns 60
            :events  (list :submit)
            :read-callback
            (lambda ()
              (platform-setenv "COLUMNS" "19")
              (platform-setenv "LINES" "9")
              (setf *terminal-resize-pending-p* t))))
         (ui                          (terminal-ui-create :terminal terminal)))
    (unwind-protect
         (terminal-tests--call-without-host-size
          (lambda ()
            (with-terminal-ui (active-ui ui)
              (test-assert
               (eq (application-read-terminal-event active-ui) :submit)
               "the application preserves the event read during resize")
              (test-assert
               (= (terminal-columns terminal) 19)
               "the application refreshes width before event dispatch")
              (test-assert
               (= (terminal-rows terminal) 9)
               "the application refreshes height before event dispatch")
              (test-assert
               (null *terminal-resize-pending-p*)
               "the application consumes a resize raised during read"))))
      (if previous-columns
          (platform-setenv "COLUMNS" previous-columns)
          (platform-unsetenv "COLUMNS"))
      (if previous-lines
          (platform-setenv "LINES" previous-lines)
          (platform-unsetenv "LINES"))))
  nil)

(-> test-terminal-non-tty-fallback () null)
(defun test-terminal-non-tty-fallback ()
  "Test application submission and transcript output through non-TTY transport."
  (let* ((output   (make-string-output-stream))
         (terminal (stream-terminal-create
                    :input-stream (make-string-input-stream (format nil "fallback input~%"))
                    :output-stream output :input-file-descriptor -1 :columns 20))
         (ui       (terminal-ui-create :terminal terminal)))
    (with-terminal-ui (active-ui ui)
      (multiple-value-bind (action submitted)
          (terminal-ui-process-event active-ui (terminal-ui-read-event active-ui))
        (test-assert (and (eq action ':submit) (string= submitted "fallback input"))
                     "fallback lines reach application submission unchanged"))
      (terminal-ui-set-status active-ui "not printed")
      (terminal-ui-append-finalized active-ui 1 "fallback output"))
    (let ((captured (get-output-stream-string output)))
      (test-assert (and (search "fallback output" captured)
                        (not (find *terminal-escape-character* captured)))
                   "fallback transcript output contains no terminal controls")))
  nil)

(-> test-terminal-nonblocking-lock-interrupt () null)
(defun test-terminal-nonblocking-lock-interrupt ()
  "Test deferred interrupts cannot strand the nonblocking UI lock."
  (let* ((ui
           (terminal-ui-create
            :terminal (make-instance 'recording-terminal :columns 80)))
         (lock           (terminal-ui-lock ui))
         (grab-mutex     (symbol-function 'sb-thread:grab-mutex))
         (interrupted-p  nil)
         (function-ran-p nil))
    (handler-case
        (test-call-with-function-replacements
         (list
          (list
           'sb-thread:grab-mutex
           (lambda (mutex &rest arguments)
             (prog1 (apply grab-mutex mutex arguments)
               (sb-thread:interrupt-thread
                (current-thread)
                (lambda ()
                  (error "Injected deferred UI-lock interrupt.")))))))
         (lambda ()
           (terminal-ui--call-with-lock-if-available
            ui
            (lambda ()
              (setf function-ran-p t)))))
      (error ()
        (setf interrupted-p t)))
    (let ((available-p (sb-thread:grab-mutex lock :waitp nil)))
      (unwind-protect
           (test-assert
            (and interrupted-p
                 (not function-ran-p)
                 available-p)
            "a deferred interrupt releases the acquired nonblocking UI lock")
        (when available-p
          (sb-thread:release-mutex lock)))))
  nil)

(-> test-terminal-window-title () null)
(defun test-terminal-window-title ()
  "Test OSC 0 window-title output on interactive terminals only."
  (let ((title-sequence (window-title-sequence "~/src"))
        (terminal       (make-instance 'recording-terminal :columns 80)))
    (setf (terminal-interactive-p terminal) t)
    (test-assert
     (and (terminal-write-window-title terminal "~/src")
          (equal (recording-terminal-chunks terminal)
                 (list title-sequence)))
     "an interactive window title writes exactly once")
    (recording-terminal-reset terminal)
    (test-assert
     (and (not (terminal-write-window-title
                terminal
                (format nil "~C~C" #\Bel *terminal-escape-character*)))
          (null (recording-terminal-chunks terminal)))
     "a title made only of control characters writes nothing")
    (recording-terminal-reset terminal)
    (setf (terminal-interactive-p terminal) nil)
    (test-assert
     (and (not (terminal-write-window-title terminal "~/src"))
          (null (recording-terminal-chunks terminal)))
     "a noninteractive terminal emits no window title"))
  nil)


;;;; -- Program Status Protocol --

(-> terminal-tests--status-job (integer &key (:owner string)) tool-execution-job)
(defun terminal-tests--status-job (index &key (owner "status-owner"))
  "Create an inert tool job with a stable UUID for status transport tests."
  (make-instance 'tool-execution-job
                 :identifier (format nil "exec:~D" index) :index index
                 :name "shell.run" :payload nil :pool nil :root-identifier owner
                 :execution-identifier (format nil "00000000-0000-0000-0000-~12,'0D" index)
                 :tool-name "shell.run" :description "Visible tool"))

(-> test-terminal-job-status-records () null)
(defun test-terminal-job-status-records ()
  "Check record paths, lifecycle states, and bounded capacity."
  (let ((job (terminal-tests--status-job 1)))
    (dolist (case '((:queued :working) (:running :working) (:completed :done)
                    (:failed :error) (:aborted :idle)))
      (setf (job-state job) (first case))
      (multiple-value-bind (report active-p)
          (application--job-program-status-report job)
        (let ((text (terminal--program-status-record-text report)))
          (test-assert
           (and (string= (getf report :id) "jobs/00000000000000000000000000000001")
                (search (format nil ":state=~(~A~)" (second case)) text)
                (eq active-p (eq (second case) ':working))
                (equal (getf report :title) "Visible tool")
                (not (search ":progress=" text)))
           "job identity, state and short title form one independent record")))))
  (let* ((active   (terminal-tests--status-job 1))
         (finished (loop for index from 2 to 70
                         for job = (terminal-tests--status-job index)
                         do (setf (job-state job) ':completed)
                         collect job))
         (reports  (application--job-program-status-reports (cons active finished))))
    (flet ((reported-p (id)
             (find id reports :key (lambda (report) (getf report :id)) :test #'equal)))
      (test-assert (and (= 63 (length reports))
                        (reported-p "jobs/00000000000000000000000000000001")
                        (not (reported-p "jobs/00000000000000000000000000000002")))
                   "active work has capacity before old completed jobs")))
  nil)

(-> test-terminal-style-tables-cover-every-name () null)
(defun test-terminal-style-tables-cover-every-name ()
  "Resolve every semantic style name through every shipped theme table."
  (dolist (table (list (terminal-style-table-autolith) (terminal-style-table-almighty)))
    (dolist (name *terminal-style-names*)
      (test-assert (assoc name table)
                   "every semantic style has a theme entry"))
    (let ((*terminal-style-table* table))
      (dolist (name (remove ':plain *terminal-style-names*))
        (test-assert (plusp (length (terminal-style-sequence name t)))
                     "a true-color terminal renders every semantic style"))))
  nil)

(-> test-terminal-style-sequence-unthemed () null)
(defun test-terminal-style-sequence-unthemed ()
  "Render a style the installed table omits without adding terminal controls."
  (let ((*terminal-style-table*
          (remove ':surface (terminal-style-table-autolith) :key #'first))
        (terminal (make-instance 'recording-terminal)))
    (setf (terminal-styled-p terminal) t)
    (test-assert (null (terminal-style-sequence :surface t))
                 "an unthemed style resolves to no control")
    (test-assert (plusp (length (terminal-style-sequence :brand t)))
                 "defined styles keep their controls")
    (dolist (style '(:plain :surface))
      (test-assert (string= "text"
                            (terminal--render-spans
                             terminal (list (terminal-span style "text"))))
                   "a span without styling adds no reset")))
  nil)

(-> test-terminal-surface-row-background () null)
(defun test-terminal-surface-row-background ()
  "Paint a span row on a surface background and keep every span's own style."
  (let* ((terminal (make-instance 'recording-terminal :columns 40))
         (spans    (list (terminal-span ':plain "ab")
                         (terminal-span ':success "cd")))
         (reset    *terminal-style-reset*)
         (fill     (terminal-style-sequence ':surface t)))
    (setf (terminal-styled-p terminal) t)
    (let ((plain   (terminal--render-spans terminal spans))
          (surface (terminal--render-spans terminal spans :background ':surface)))
      (test-assert (plusp (length fill))
                   "the surface style paints a background")
      (test-assert (not (search fill plain))
                   "a row without a background carries no fill")
      (test-assert (eql 0 (search fill surface))
                   "the surface fill opens the row")
      (test-assert (search (concatenate 'string reset fill) surface)
                   "the surface fill returns after every span reset")
      (test-assert (string= "abcd" (clinedi:ansi-strip surface))
                   "the surface fill changes no visible text")
      (test-assert (let ((position (search reset surface :from-end t)))
                     (and position
                          (= (+ position (length reset)) (length surface))))
                   "the rendered row ends with a reset"))
    (setf (terminal-styled-p terminal) nil)
    (test-assert (string= "abcd"
                          (terminal--render-spans terminal spans :background ':surface))
                 "an unstyled terminal receives text without background controls"))
  nil)
