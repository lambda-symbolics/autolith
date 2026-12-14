(in-package #:autolith)

;;;; -- Fullscreen Viewport --

(defparameter *fullscreen-transcript-character-limit* 4194304
  "The maximum characters of transcript text, display and rows kept in the viewport.")

(defclass fullscreen-terminal-ui (terminal-ui)
  ((viewport :initform      nil
             :accessor      fullscreen-terminal-ui-viewport
             :documentation "The reflowing transcript, its scroll position and its last layout.")
   (history-function :initform      nil
                     :accessor      fullscreen-terminal-ui-history-function
                     :type          (option function)
                     :documentation "Load an earlier durable page outside the presentation lock.")
   (history-more-p :initform      t
                   :accessor      fullscreen-terminal-ui-history-more-p
                   :type          boolean
                   :documentation "Whether the durable cursor advertises an older page.")
   (active-p :initform nil :accessor fullscreen-terminal-ui-active-p :type boolean
             :documentation "Whether this UI has entered the alternate buffer.")
   (platform-token :initform nil :accessor fullscreen-terminal-ui-platform-token
                   :documentation "Native output mode to restore after leaving the buffer.")
   (painter :initform (clinedi:make-frame-painter) :reader fullscreen-terminal-ui-painter
            :documentation "Paints frames by rewriting the rows that changed since the last one.")
   (cursor-visible-p :initform t :accessor fullscreen-terminal-ui-cursor-visible-p
                     :type boolean :documentation "Requested composer cursor visibility.")
   (welcome-tip :initform nil :accessor fullscreen-terminal-ui-welcome-tip
                :documentation "Startup advice retained across welcome repaints and resize.")
   (welcome-p :initform nil :accessor terminal-ui-fullscreen-welcome-p :type boolean
              :documentation "Whether the empty session shows the machine console panel.")
   (epilogue :initform nil :accessor fullscreen-terminal-ui-epilogue :type (option string)
               :documentation "Rendered text written to the normal screen once the alternate buffer is left.")
   (presentation-records :initform      (make-hash-table :test #'equal)
                         :accessor      fullscreen-terminal-ui-presentation-records
                         :documentation "Resident call spans indexed by chunk, call and job identity.")
   (pinned-actions :initform      nil
                   :accessor      fullscreen-terminal-ui-pinned-actions
                   :documentation "Last frame's pinned widget hit regions in screen cells.")
   (markdown-stream :initform      nil
                    :accessor      fullscreen-terminal-ui-markdown-stream
                    :documentation "The identity of the unfinished semantic Markdown publication, or NIL.")
   (evicted-markdown-stream :initform      nil
                            :accessor      fullscreen-terminal-ui-evicted-markdown-stream
                            :documentation "One evicted active identity suppressed until its block finishes.")
   (deferred-operations :initform      nil
                        :accessor      fullscreen-terminal-ui-deferred-operations
                        :documentation "Reverse-ordered output and record batches awaiting publication.")
   (deferred-base-group :initform      nil
                        :accessor      fullscreen-terminal-ui-deferred-base-group
                        :documentation "Separator state before the first queued output operation.")
   (press :initform      nil
          :accessor      fullscreen-terminal-ui-press
          :documentation "The (COLUMN ROW) of the left button held down in the transcript, or NIL.")
   (dragged-p :initform      nil
              :accessor      fullscreen-terminal-ui-dragged-p
              :type          boolean
              :documentation "Whether the pointer moved while the button was held, selecting text.")
   (transcript-space :initform      0
                     :accessor      fullscreen-terminal-ui-transcript-space
                     :documentation "The last frame's transcript height in screen rows.")
   (position :initform      "LIVE"
             :accessor      fullscreen-terminal-ui-position
             :type          string
             :documentation "Where the last frame's transcript window is, as the modeline shows it.")
   (drag-position :initform      nil
                  :accessor      fullscreen-terminal-ui-drag-position
                  :documentation "The latest (COLUMN ROW) held during transcript selection.")
   (autoscroll-direction :initform      nil
                         :accessor      fullscreen-terminal-ui-autoscroll-direction
                         :documentation "The active drag edge direction, or NIL.")
   (autoscroll-time :initform      nil
                    :accessor      fullscreen-terminal-ui-autoscroll-time
                    :documentation "The last transcript autoscroll tick time."))
  (:documentation "An alternate-screen transcript viewport and bottom-pinned composer."))

(defmethod shared-initialize :after ((ui fullscreen-terminal-ui) slot-names &key)
  "Give UI its bounded transcript viewport, also when another UI changes class into it."
  (declare (ignore slot-names))
  (unless (fullscreen-terminal-ui-viewport ui)
    (setf (fullscreen-terminal-ui-viewport ui) (terminal-ui-fullscreen--make-viewport ui 80))))

(defmethod terminal-ui-fullscreen-p ((ui fullscreen-terminal-ui))
  "Use application-owned transcript scrolling for this UI."
  t)

(defmethod terminal-ui-pages-p ((ui fullscreen-terminal-ui))
  "A fullscreen UI paints pages over its transcript."
  t)

(defmethod terminal-ui-transcript-position ((ui fullscreen-terminal-ui))
  "Return where the last frame's transcript window is."
  (fullscreen-terminal-ui-position ui))

(-> terminal-ui-fullscreen--make-viewport (fullscreen-terminal-ui (integer 1)) clinedi:transcript-viewport)
(defun terminal-ui-fullscreen--make-viewport (ui width)
  "Return an empty viewport WIDTH columns wide that forgets the records it evicts."
  (clinedi:make-transcript-viewport
   :width           width
   :character-limit *fullscreen-transcript-character-limit*
   :evict-function  (lambda (identifiers)
                      (terminal-ui-fullscreen--forget-evicted ui identifiers))))

(-> terminal-ui-fullscreen--identifiers (fullscreen-terminal-ui list) list)
(defun terminal-ui-fullscreen--identifiers (ui identifiers)
  "Return the semantic identities associated with the chunk IDENTIFIERS."
  (remove-duplicates
   (loop for identifier in identifiers
         for record = (gethash identifier (fullscreen-terminal-ui-presentation-records ui))
         append (or (getf record :identifiers) (list identifier)))
   :test #'equal))

(-> terminal-ui-fullscreen--forget-evicted (fullscreen-terminal-ui list) null)
(defun terminal-ui-fullscreen--forget-evicted (ui identifiers)
  "Forget evicted chunks, their associated outcomes and all resident identity aliases."
  (let ((index (fullscreen-terminal-ui-presentation-records ui)))
    (dolist (identifier identifiers)
      (let ((record (gethash identifier index)))
        (when record
          (when (equal identifier (fullscreen-terminal-ui-markdown-stream ui))
            (setf (fullscreen-terminal-ui-evicted-markdown-stream ui) identifier
                  (fullscreen-terminal-ui-markdown-stream ui) nil
                  (terminal-ui-stream-tail ui) nil))
          (dolist (key (list identifier (getf record :call-key) (getf record :job-key)))
            (when (and key (eq record (gethash key index)))
              (remhash key index)))
          (dolist (outcome (getf record :identifiers))
            (terminal-ui--forget-finalized ui outcome))))
      (terminal-ui--forget-finalized ui identifier)))
  nil)

(defmethod terminal-ui--note-finalized-output ((ui fullscreen-terminal-ui) identifiers)
  "Tag the corresponding output, deferring its identity with suspended output."
  (if (fullscreen-terminal-ui-deferred-operations ui)
      (push (list ':tag identifiers) (fullscreen-terminal-ui-deferred-operations ui))
      (terminal-ui-fullscreen--tag-last ui identifiers))
  nil)

(-> terminal-ui-fullscreen-invalidate (fullscreen-terminal-ui) null)
(defun terminal-ui-fullscreen-invalidate (ui)
  "Invalidate UI's physical frame without discarding its transcript or scroll anchor."
  (terminal-screen-invalidate (terminal-ui-terminal ui) (fullscreen-terminal-ui-painter ui))
  nil)

(defmethod terminal-ui-reset-transcript ((ui fullscreen-terminal-ui))
  "Replace the fullscreen transcript and repaint a fresh, tail-following view."
  (with-terminal-ui-locked (ui)
    (setf (fullscreen-terminal-ui-viewport ui)
          (terminal-ui-fullscreen--make-viewport
           ui (max 1 (terminal-columns (terminal-ui-terminal ui))))
          (terminal-ui-deferred-live-appended-text ui) ""
          (terminal-ui-deferred-live-appended-display ui) ""
          (terminal-ui-deferred-live-appended-regions ui) nil
          (terminal-ui-stream-tail ui) nil
          (fullscreen-terminal-ui-markdown-stream ui) nil
          (fullscreen-terminal-ui-evicted-markdown-stream ui) nil
          (terminal-ui-compact-tail-group ui) nil
          (terminal-ui-pending-action ui) nil
          (terminal-ui-notice ui) nil
          (terminal-ui-notice-deadline ui) nil
          (terminal-ui-fullscreen-welcome-p ui) nil)
    (clrhash (fullscreen-terminal-ui-presentation-records ui))
    (setf (fullscreen-terminal-ui-deferred-operations ui) nil
          (fullscreen-terminal-ui-deferred-base-group ui) nil)
    (terminal-ui--clear-finalized ui)
    (terminal-ui-fullscreen-invalidate ui)
    (when (terminal-ui-started-p ui)
      (terminal-ui--paint-live ui)))
  nil)

(-> terminal-ui-fullscreen-leave (fullscreen-terminal-ui) null)
(defun terminal-ui-fullscreen-leave (ui)
  "Leave only an owned alternate buffer and restore native state on every exit.

An epilogue set through TERMINAL-UI-SET-EPILOGUE is written to the normal
screen after leaving the alternate buffer."
  (unwind-protect
       (terminal-ui--leave-theme ui)
    (when (fullscreen-terminal-ui-active-p ui)
      (let ((terminal (terminal-ui-terminal ui))
            (epilogue (shiftf (fullscreen-terminal-ui-epilogue ui) nil))
            (token    (shiftf (fullscreen-terminal-ui-platform-token ui) nil)))
        (unwind-protect
             (unwind-protect
                  (terminal-screen-leave terminal token)
               (when epilogue
                 (clinedi:terminal-write-text terminal (format nil "~A~%" epilogue))
                 (terminal-flush terminal)))
          (setf (fullscreen-terminal-ui-active-p ui) nil)
          (terminal-ui-fullscreen-invalidate ui)))))
  nil)

(-> terminal-ui-fullscreen-enter (fullscreen-terminal-ui) null)
(defun terminal-ui-fullscreen-enter (ui)
  "Enter the alternate buffer once, unwinding partial startup before propagating failure."
  (when (and (terminal-interactive-p (terminal-ui-terminal ui))
             (not (fullscreen-terminal-ui-active-p ui)))
    (let ((completed-p nil))
      (unwind-protect
           (progn
             (setf (fullscreen-terminal-ui-active-p ui) t
                   (fullscreen-terminal-ui-platform-token ui)
                   (terminal-screen-enter (terminal-ui-terminal ui)))
             (terminal-ui--enter-theme ui)
             (terminal-flush (terminal-ui-terminal ui))
             (terminal-ui-fullscreen-invalidate ui)
             (setf completed-p t))
        (unless completed-p
          ; mallet:suppress no-ignore-errors -- best-effort restoration must not mask the entry failure
          (ignore-errors (terminal-ui-fullscreen-leave ui))))))
  nil)


;;;; -- Incremental Transcript and Reflow --

(-> terminal-ui-fullscreen--markdown-record (fullscreen-terminal-ui list) (option list))
(defun terminal-ui-fullscreen--markdown-record (ui tag)
  "Return the resident semantic Markdown record named by any identifier in TAG."
  (loop for identifier in tag
        for record = (gethash identifier (fullscreen-terminal-ui-presentation-records ui))
        when (getf record :markdown) return record))

(-> terminal-ui-fullscreen--markdown-content
    (fullscreen-terminal-ui list integer) (values string string list list))
(defun terminal-ui-fullscreen--markdown-content (ui record width)
  "Render RECORD's original Markdown at WIDTH, retaining its structural separators."
  (multiple-value-bind (spans tail state)
      (terminal-ui--markdown-render
       (getf record :markdown) width :state (getf record :markdown-state)
       :base-directory                      (terminal-ui--completion-root ui))
    (setf (getf record :markdown-state) state)
    (let ((prefix (getf record :prefix "")))
      (multiple-value-bind (text display regions)
          (if (getf (getf record :markdown) :stream-p)
              (values (terminal--spans-text spans)
                      (terminal--render-spans (terminal-ui-terminal ui) spans)
                      (termdown:widget-regions spans))
              (terminal-ui--finalized-content ui spans :group (getf record :group)))
        (values (if (zerop (length prefix)) text (concatenate 'string prefix text))
                (if (zerop (length prefix)) display (concatenate 'string prefix display))
                (termdown:shift-regions regions (length prefix))
                tail)))))

(-> terminal-ui-fullscreen--ensure-width (fullscreen-terminal-ui integer) null)
(defun terminal-ui-fullscreen--ensure-width (ui width)
  "Replay resident source callbacks once when WIDTH changes."
  (let ((viewport (fullscreen-terminal-ui-viewport ui)))
    (unless (= width (clinedi:transcript-viewport-width viewport))
      (let ((tail (terminal-ui-stream-tail ui))
            (done nil))
        (unwind-protect
             (progn
               ;; An unfinished block may consist solely of an unpublished live tail.
               (let ((record (gethash (fullscreen-terminal-ui-markdown-stream ui)
                                      (fullscreen-terminal-ui-presentation-records ui))))
                 (when (and record (not (getf record :published-p)))
                   (setf (terminal-ui-stream-tail ui)
                         (nth-value 3 (terminal-ui-fullscreen--markdown-content ui record width)))))
               (clinedi:transcript-viewport-resize viewport width)
               (terminal-ui-fullscreen-invalidate ui)
               (setf done t))
          (unless done
            (setf (terminal-ui-stream-tail ui) tail))))))
  nil)

(defmethod terminal-ui-stream-markdown
    ((ui fullscreen-terminal-ui) identifier &key source header mentions finished-p)
  "Replace one streamed publication from source without changing its transcript order."
  (with-terminal-ui-locked (ui)
    (terminal-ui-fullscreen--submit
     ui (list ':markdown identifier
              (list :source source :header header :mentions mentions
                    :finished-p finished-p :stream-p t))))
  ui)

(-> terminal-ui-fullscreen--apply-markdown (fullscreen-terminal-ui t list) string)
(defun terminal-ui-fullscreen--apply-markdown (ui identifier markdown)
  "Publish MARKDOWN's committed rows and live tail under stable IDENTIFIER."
  (block nil
    (when (equal identifier (fullscreen-terminal-ui-evicted-markdown-stream ui))
      (when (getf markdown :finished-p)
        (setf (fullscreen-terminal-ui-evicted-markdown-stream ui) nil))
      (return ""))
    (let* ((previous (gethash identifier (fullscreen-terminal-ui-presentation-records ui)))
           (record   (if previous (copy-list previous)
                         (list :identifier identifier :tag (list identifier)
                                :identifiers (list identifier) :group nil :markdown-state nil
                               :prefix (if (terminal-ui--separated-p
                                            (terminal-ui-compact-tail-group ui) nil)
                                           (string #\Newline) "")))))
      (setf (getf record :markdown) markdown)
      (multiple-value-bind (text display regions tail)
          (terminal-ui-fullscreen--markdown-content
           ui record (max 1 (terminal-columns (terminal-ui-terminal ui))))
        (setf (getf record :published-p) (or (getf previous :published-p) (plusp (length text))))
        (terminal-ui-fullscreen--index-record ui record)
        (setf (terminal-ui-stream-tail ui) tail
              (fullscreen-terminal-ui-markdown-stream ui)
              (unless (getf markdown :finished-p) identifier))
        (when (or (getf previous :published-p) (plusp (length text)))
          (if (getf previous :published-p)
              (clinedi:transcript-viewport-replace
               (fullscreen-terminal-ui-viewport ui) (getf record :tag)
               :text text :display display :regions regions
               :layout-function   (terminal-ui-fullscreen--record-layout-function ui record)
               :source-characters (terminal-ui-fullscreen--record-source-characters record))
              (clinedi:transcript-viewport-append
               (fullscreen-terminal-ui-viewport ui) text display
               :regions regions :tag (getf record :tag)
               :layout-function   (terminal-ui-fullscreen--record-layout-function ui record)
               :source-characters (terminal-ui-fullscreen--record-source-characters record)))
          (setf (terminal-ui-fullscreen-welcome-p ui) nil
                (terminal-ui-compact-tail-group ui) nil))
        display))))

(-> terminal-ui-fullscreen--append
    (fullscreen-terminal-ui string string &key (:regions list))
    null)
(defun terminal-ui-fullscreen--append (ui text display &key regions)
  "Extend the transcript with one committed output chunk and its click REGIONS."
  (when (plusp (length text))
    (clinedi:transcript-viewport-append (fullscreen-terminal-ui-viewport ui)
                                        text display :regions regions)
    (setf (terminal-ui-fullscreen-welcome-p ui) nil))
  nil)

(-> terminal-ui-fullscreen--display-rows (terminal-ui list integer) list)
(defun terminal-ui-fullscreen--display-rows (ui rows width)
  "Wrap styled live ROWS into independent trusted display strings."
  (loop for row in rows
        append (multiple-value-bind (plain display)
                   (terminal-ui--row-content (terminal-ui-terminal ui) row)
                 (mapcar #'second (clinedi:wrap-styled-text plain display width)))))

(-> terminal-ui-fullscreen--composer (fullscreen-terminal-ui integer integer)
    (values list integer integer))
(defun terminal-ui-fullscreen--composer (ui width height)
  "Return a cursor-containing composer window, bounded to part of the screen."
  (multiple-value-bind (rows cursor-row cursor-offset) (terminal-ui--composer-rows ui)
    (multiple-value-bind (text display cursor)
        (terminal-ui--rows-content (terminal-ui-terminal ui) rows
                                  :cursor-row cursor-row :cursor-offset cursor-offset)
      ;; Rows and cursor come from one row model, so a space at a flush wrap
      ;; keeps its cell instead of shifting the cursor past the text.
      (multiple-value-bind (rows row column)
          (clinedi:wrap-styled-editor-rows text display :cursor cursor :columns width)
        (let* ((lines (mapcar #'second rows))
               (limit (max 1 (if (terminal-ui-selector ui)
                                 (- height 2)
                                 (floor height 2))))
               (count (min limit (length lines)))
               (start (min (max 0 (- row (1- count)))
                           (max 0 (- (length lines) count)))))
          (values (subseq lines start (+ start count)) (- row start) column))))))

(-> terminal-ui-fullscreen--position-text
    (fullscreen-terminal-ui &key (:top integer) (:total integer) (:space integer))
    string)
(defun terminal-ui-fullscreen--position-text (ui &key top total space)
  "Return LIVE while following the newest output, or the visible row range out of TOTAL."
  (let ((viewport (fullscreen-terminal-ui-viewport ui)))
    (if (clinedi:transcript-viewport-following-p viewport)
        "LIVE"
        (format nil "~D-~D / ~D" (1+ top) (min total (+ top space)) total))))

(-> terminal-ui-fullscreen--prompt-prefix
    (fullscreen-terminal-ui &key (:width integer) (:limit (integer 0)) (:now (option real)))
    list)
(defun terminal-ui-fullscreen--prompt-prefix (ui &key width limit now)
  "Bound prompt-adjacent rows to LIMIT and retain visible widget hit regions."
  (let ((rows    nil)
        (actions nil))
    (dolist (row (terminal-ui--prompt-prefix-rows ui now))
      (let ((display (terminal-ui-fullscreen--display-rows ui (list row) width)))
        (when (and (listp row) (= (length display) 1))
          (dolist (region (termdown:widget-regions (termdown:fit-spans row width) :unit ':cell :start 1))
            (push (cons (length rows) region) actions)))
        (setf rows (append rows display))))
    (let* ((leading (position-if (lambda (row) (plusp (length row))) rows))
           (visible (and leading (nthcdr leading rows)))
           (visible (if (and visible (terminal-ui-selector ui))
                        (append visible (list ""))
                        visible))
           (count   (min limit (length visible))))
      (setf (fullscreen-terminal-ui-pinned-actions ui)
            (loop for (row start end action) in actions
                  when (and leading (<= leading row) (< row (+ leading count)))
                    collect (list (- row leading) start end action)))
      (subseq visible 0 count))))

(-> terminal-ui-fullscreen--frame (fullscreen-terminal-ui (option real))
    (values list integer integer (integer 0)))
(defun terminal-ui-fullscreen--frame (ui status-now)
  "Return the frame rows, cursor row and column, and the number of visible transcript rows."
  (let* ((terminal (terminal-ui-terminal ui))
         (width    (max 1 (terminal-columns terminal)))
         (height   (max 1 (terminal-rows terminal))))
    (terminal-ui-fullscreen--ensure-width ui width)
    (multiple-value-bind (composer cursor-row cursor-column)
        (terminal-ui-fullscreen--composer ui width height)
      (flet ((prefix (limit)
               (terminal-ui-fullscreen--prompt-prefix
                ui :width width :limit limit :now status-now)))
        (let* ((viewport  (fullscreen-terminal-ui-viewport ui))
               (available (max 0 (- height (length composer))))
               ;; Keep a transcript row even when activity fills the available space.
               (limit     (max 0 (1- available)))
               (committed (clinedi:transcript-viewport-row-count viewport))
               (tail      (terminal-ui-stream-tail ui))
               (live      (coerce
                           (terminal-ui-fullscreen--display-rows
                            ui (when tail
                                 (append (when (terminal-ui-compact-tail-group ui) (list nil))
                                         (terminal-ui--stream-tail-rows terminal tail width)))
                            width)
                           'vector))
               (total     (+ committed (length live))))
          (flet ((note-position (top space)
                   "Record for the modeline that the transcript shows SPACE rows from TOP."
                   (setf (fullscreen-terminal-ui-position ui)
                         (terminal-ui-fullscreen--position-text
                          ui :top top :total total :space space))))
            ;; The modeline says where the transcript is, and the transcript's rows
            ;; are those the prefix leaves. The prefix seldom changes its height, so
            ;; the last frame's space predicts the position before the prefix is
            ;; composed, once; only a prefix of another height composes it again.
            (let* ((guess     (min available (fullscreen-terminal-ui-transcript-space ui)))
                   (guess-top (let ((maximum (max 0 (- total guess))))
                                (min (or (clinedi:transcript-viewport-top viewport) maximum)
                                     maximum)))
                   (predicted (note-position guess-top guess))
                   (prefix    (prefix limit))
                   (space     (- available (length prefix)))
                   (top       (clinedi:transcript-viewport-layout viewport space
                                                                  :extra-rows (length live))))
              (unless (string= predicted (note-position top space))
                (setf prefix (prefix limit)))
              (let ((visible
                      (if (and (zerop total) (terminal-ui-fullscreen-welcome-p ui))
                          (terminal-ui--welcome-rows ui space)
                          (loop for index from top below (min total (+ top space))
                                collect (if (< index committed)
                                            (clinedi:transcript-viewport-row-display viewport index)
                                            (aref live (- index committed)))))))
                (dolist (region (fullscreen-terminal-ui-pinned-actions ui))
                  (incf (first region) (1+ space)))
                (setf (fullscreen-terminal-ui-transcript-space ui) space)
                (values
                 (append visible (make-list (max 0 (- space (length visible))) :initial-element "")
                         prefix composer)
                 (+ space (length prefix) cursor-row) cursor-column (min total space))))))))))


;;;; -- Physical Frames and Navigation --

(-> terminal-ui-fullscreen-paint
    (fullscreen-terminal-ui &key (:rows list) (:cursor-row integer)
                            (:cursor-column integer)
                            (:whole-screen-p boolean))
    null)
(defun terminal-ui-fullscreen-paint
    (ui &key rows (cursor-row 0) (cursor-column 0)
             (whole-screen-p (terminal-ui-boot-waiting-p ui)))
  "Diff trusted display-string ROWS at absolute positions, without scrolling the terminal.

ROWS are already wrapped to the terminal width by their composers, so they are
compared and written as they are; the frame disables autowrap, which clips any
row that still overruns instead of scrolling."
  (when (fullscreen-terminal-ui-active-p ui)
    (terminal-screen-paint (terminal-ui-terminal ui)
                           (fullscreen-terminal-ui-painter ui)
                           rows
                           :cursor-row       cursor-row
                           :cursor-column    cursor-column
                           :cursor-visible-p (and (fullscreen-terminal-ui-cursor-visible-p ui)
                                                  (not (terminal-ui-boot-waiting-p ui)))
                           :whole-screen-p   whole-screen-p))
  nil)

(-> terminal-ui-fullscreen--history-tail (fullscreen-terminal-ui) (values list t))
(defun terminal-ui-fullscreen--history-tail (ui)
  "Return the last resident record and the last non-attached group."
  (let* ((viewport (fullscreen-terminal-ui-viewport ui))
         (index    (fullscreen-terminal-ui-presentation-records ui))
         (last     nil))
    (loop for position downfrom (1- (clinedi:transcript-viewport-chunk-count viewport)) to 0
          for tag = (clinedi:transcript-viewport-chunk-tag viewport position)
          for record = (loop for id in tag thereis (gethash id index))
          do (unless last
               (setf last record))
          unless (eq (getf record :group) ':attached)
            do (return (values last (getf record :group)))
          finally (return (values last nil)))))

(-> terminal-ui-fullscreen--append-history-separator
    (fullscreen-terminal-ui fullscreen-terminal-ui &key (:identifier t) (:next-id t) (:group t)) t)
(defun terminal-ui-fullscreen--append-history-separator (ui page &key identifier next-id group)
  "Append a source-backed history separator to PAGE and return IDENTIFIER."
  (terminal-ui-fullscreen--append-entry
   page identifier ""
   :metadata
   (list :kind ':history-separator :group ':attached :history-separator next-id
         :content-layout
         (lambda (width prefix)
           (declare (ignore width prefix))
           (let* ((index (fullscreen-terminal-ui-presentation-records ui))
                  (next  (gethash next-id index))
                  (text  (if (or (not (gethash identifier index))
                                 (and next (zerop (length (getf next :prefix "")))
                                      (terminal-ui--separated-p group (getf next :group))))
                             (string #\Newline) "")))
             (values text text nil)))))
  identifier)

(-> terminal-ui-fullscreen--separate-history
    (fullscreen-terminal-ui fullscreen-terminal-ui &key (:removed-identifiers list)) t)
(defun terminal-ui-fullscreen--separate-history (ui page &key removed-identifiers)
  "Reserve a separator chunk in PAGE and return the new or resident identity."
  (multiple-value-bind (record group) (terminal-ui-fullscreen--history-tail page)
    (when record
      (or (and (getf record :history-separator) (getf record :identifier))
          (let* ((resident  (fullscreen-terminal-ui-viewport ui))
                 (index     (fullscreen-terminal-ui-presentation-records ui))
                 (separator nil)
                 (next      (loop for position below (clinedi:transcript-viewport-chunk-count resident)
                                  for tag = (clinedi:transcript-viewport-chunk-tag resident position)
                                  for entry = (loop for id in tag thereis (gethash id index))
                                  unless (every (lambda (id) (member id removed-identifiers :test #'equal)) tag)
                                    do (when (getf entry :history-separator)
                                         (setf separator (getf entry :identifier)))
                                       (unless (eq (getf entry :group) ':attached)
                                         (return entry)))))
            (or separator
                (when (and next (or removed-identifiers (zerop (length (getf next :prefix ""))))
                           (terminal-ui--separated-p group (getf next :group)))
                  ;; Keep the bounded incoming records and reserve one additional newline chunk.
                  (let* ((viewport (fullscreen-terminal-ui-viewport page))
                         (reserved (let ((*fullscreen-transcript-character-limit* nil))
                                     (terminal-ui-fullscreen--make-viewport
                                      page (clinedi:transcript-viewport-width viewport)))))
                    (clinedi:transcript-viewport-prepend reserved viewport)
                    (setf (fullscreen-terminal-ui-viewport page) reserved)
                    (terminal-ui-fullscreen--append-history-separator
                     ui page :identifier (list ':history-separator (getf record :identifier) (getf next :identifier))
                             :next-id (getf next :identifier) :group group)))))))))

(-> terminal-ui-fullscreen--place-history-separator (fullscreen-terminal-ui t t) null)
(defun terminal-ui-fullscreen--place-history-separator (ui identifier group)
  "Place the separator at IDENTIFIER after leading attachments, or remove it if orphaned."
  (let* ((viewport (fullscreen-terminal-ui-viewport ui))
         (index    (fullscreen-terminal-ui-presentation-records ui))
         (record   (gethash identifier index))
         (next-id  (getf record :history-separator))
         (next     (gethash next-id index)))
    (when (and record
               (clinedi:transcript-viewport-splice
                viewport (getf record :tag)
                (clinedi:make-transcript-viewport :width (clinedi:transcript-viewport-width viewport)) :count 1))
      (terminal-ui-fullscreen--forget-evicted ui (list identifier))
      (when (and next (zerop (length (getf next :prefix "")))
                 (terminal-ui--separated-p group (getf next :group)))
        (let ((page (terminal-ui-create :terminal (terminal-ui-terminal ui) :fullscreen-p t)))
          (clinedi:transcript-viewport-resize
           (fullscreen-terminal-ui-viewport page) (clinedi:transcript-viewport-width viewport))
          (terminal-ui-fullscreen--append-history-separator ui page :identifier identifier :next-id next-id :group group)
          (when (clinedi:transcript-viewport-splice viewport (getf next :tag) (fullscreen-terminal-ui-viewport page) :count 0)
            (terminal-ui-fullscreen--index-record ui (gethash identifier (fullscreen-terminal-ui-presentation-records page)))
            (terminal-ui--remember-finalized ui (list identifier) :note-output-p nil))))))
  nil)

(-> terminal-ui-fullscreen-prepend-history (fullscreen-terminal-ui fullscreen-terminal-ui) null)
(defun terminal-ui-fullscreen-prepend-history (ui page)
  "Prepend the rendered history in PAGE and update retained record identities."
  (with-terminal-ui-locked (ui)
    (let ((separator (terminal-ui-fullscreen--separate-history ui page))
          (group     (nth-value 1 (terminal-ui-fullscreen--history-tail page)))
          (index     (fullscreen-terminal-ui-presentation-records ui)))
      (multiple-value-bind (viewport kept dropped)
          (clinedi:transcript-viewport-prepend (fullscreen-terminal-ui-viewport ui)
                                               (fullscreen-terminal-ui-viewport page))
        (declare (ignore viewport))
        (maphash (lambda (identifier record)
                   (unless (gethash identifier index)
                     (setf (gethash identifier index) record)))
                 (fullscreen-terminal-ui-presentation-records page))
        (dolist (identifiers kept)
          (terminal-ui--remember-finalized ui (terminal-ui-fullscreen--identifiers ui identifiers)
                                          :note-output-p nil))
        (dolist (identifiers dropped)
          (terminal-ui-fullscreen--forget-evicted ui identifiers)))
      (when separator
        (terminal-ui-fullscreen--place-history-separator ui separator group))
      (multiple-value-bind (tail tail-group) (terminal-ui-fullscreen--history-tail ui)
        (when (getf tail :history-separator)
          (terminal-ui-fullscreen--place-history-separator ui (getf tail :identifier) tail-group))
        (setf (terminal-ui-compact-tail-group ui) tail-group))
      (terminal-ui--paint-live ui)))
  nil)

(-> terminal-ui-fullscreen--request-history (fullscreen-terminal-ui list) boolean)
(defun terminal-ui-fullscreen--request-history (ui navigation)
  "Defer NAVIGATION until the UI owner has loaded an earlier durable page."
  (when (and (fullscreen-terminal-ui-history-function ui)
             (fullscreen-terminal-ui-history-more-p ui))
    (setf (terminal-ui-pending-action ui) (cons ':transcript-history navigation))
    t))

(-> terminal-ui-fullscreen-scroll (fullscreen-terminal-ui integer) null)
(defun terminal-ui-fullscreen-scroll (ui delta)
  "Move DELTA rows through history, loading an earlier page at the resident edge."
  (let* ((viewport (fullscreen-terminal-ui-viewport ui))
         (top      (or (clinedi:transcript-viewport-top viewport)
                       (clinedi:transcript-viewport-maximum-top viewport))))
    (unless (and (minusp delta) (< (+ top delta) 0)
                 (terminal-ui-fullscreen--request-history ui (list ':scroll delta)))
      (clinedi:transcript-viewport-scroll viewport delta)
      (terminal-ui--paint-live ui)))
  nil)

(-> terminal-ui-fullscreen-bottom (fullscreen-terminal-ui) null)
(defun terminal-ui-fullscreen-bottom (ui)
  "Follow the latest transcript output again."
  (clinedi:transcript-viewport-follow (fullscreen-terminal-ui-viewport ui))
  (terminal-ui--paint-live ui)
  nil)

(-> terminal-ui-fullscreen--message-start-p (fullscreen-terminal-ui string (integer 0)) boolean)
(defun terminal-ui-fullscreen--message-start-p (ui text offset)
  "Return true when TEXT's row at OFFSET begins with a message prefix."
  (and (or (zerop offset)
           (char= (char text (1- offset)) #\Newline))
       (some (lambda (prefix)
               (let ((end (+ offset (length prefix))))
                 (and (<= end (length text))
                      (string= prefix text :start2 offset :end2 end))))
             (terminal-ui-message-header-prefixes ui))
       t))

(-> terminal-ui-fullscreen--message-section-p (fullscreen-terminal-ui list string) boolean)
(defun terminal-ui-fullscreen--message-section-p (ui identifiers text)
  "Accept a message or side status whose opening line has a message prefix."
  (let* ((opening (position-if-not (lambda (character) (char= character #\Newline)) text))
         (index   (fullscreen-terminal-ui-presentation-records ui))
         (record  (loop for identifier in identifiers thereis (gethash identifier index))))
    (and opening
         (member (getf record :entry-kind) '(nil :message :side-status))
         (terminal-ui-fullscreen--message-start-p ui text opening))))

(-> terminal-ui-fullscreen-jump-message (fullscreen-terminal-ui (member -1 1)) null)
(defun terminal-ui-fullscreen-jump-message (ui direction)
  "End the neighboring text message or side status on the last transcript row."
  (cond
    ((clinedi:transcript-viewport-jump-tagged
      (fullscreen-terminal-ui-viewport ui) direction
      (lambda (identifiers text)
        (terminal-ui-fullscreen--message-section-p ui identifiers text)))
     (terminal-ui--paint-live ui))
    ((minusp direction)
     (terminal-ui-fullscreen--request-history ui (list ':jump direction)))
    (t
     (terminal-ui-fullscreen-bottom ui)))
  nil)

(-> terminal-ui-fullscreen--click-action
    (fullscreen-terminal-ui integer integer)
    list)
(defun terminal-ui-fullscreen--click-action (ui column row)
  "Return the pinned widget or transcript action at one-based COLUMN and ROW."
  (or (loop for (action-row start end action) in (fullscreen-terminal-ui-pinned-actions ui)
            when (and (= row action-row) (<= start column) (< column end))
              return action)
      (multiple-value-bind (action text index)
          (clinedi:transcript-viewport-hit (fullscreen-terminal-ui-viewport ui) column row)
        (when index
          (or action
              (let ((url (url-at text index)))
                (and url (list ':open-url url))))))))

(-> terminal-ui-fullscreen--click (fullscreen-terminal-ui integer integer) boolean)
(defun terminal-ui-fullscreen--click (ui column row)
  "Expand resident input or queue the transcript action under COLUMN and ROW.

External actions run after TERMINAL-UI-PROCESS-EVENT releases the presentation
lock, because copying and browser launches present notices of their own."
  (let ((action (terminal-ui-fullscreen--click-action ui column row)))
    (cond
      ((eq (first action) ':toggle-tool-input)
       (terminal-ui-fullscreen--toggle-tool-input ui (second action)))
      (action
       (setf (terminal-ui-pending-action ui) action)
       t)
      (t
       nil))))

(-> terminal-ui-fullscreen--autoscroll-tick
    (fullscreen-terminal-ui &optional (integer 0))
    boolean)
(defun terminal-ui-fullscreen--autoscroll-tick (ui &optional (now (get-internal-real-time)))
  "Scroll once when a held transcript drag has rested at an edge long enough."
  (multiple-value-bind (scrolled-p acquired-p)
      (terminal-ui--call-with-lock-if-available
       ui
       (lambda ()
         (let* ((viewport  (fullscreen-terminal-ui-viewport ui))
                (position  (fullscreen-terminal-ui-drag-position ui))
                (direction (and (fullscreen-terminal-ui-press ui)
                                (fullscreen-terminal-ui-dragged-p ui)
                                position
                                (clinedi:transcript-viewport-selection-edge viewport (second position)))))
           (unless (eql direction (fullscreen-terminal-ui-autoscroll-direction ui))
             (setf (fullscreen-terminal-ui-autoscroll-direction ui) direction
                   (fullscreen-terminal-ui-autoscroll-time ui) now))
           (when (and direction
                      (>= (- now (fullscreen-terminal-ui-autoscroll-time ui))
                          (/ internal-time-units-per-second 8)))
             (setf (fullscreen-terminal-ui-autoscroll-time ui) now)
             (when (clinedi:transcript-viewport-selection-autoscroll
                    viewport (first position) (second position))
               (terminal-ui--paint-live ui)
               t)))))
    (and acquired-p (not (null scrolled-p)))))

(-> terminal-ui-fullscreen--pointer (fullscreen-terminal-ui list) boolean)
(defun terminal-ui-fullscreen--pointer (ui event)
  "Select transcript text with a press, drag and release, or act on a plain click, as pointer EVENT says.

EVENT is (KIND COLUMN ROW) with KIND :CLICK, :DRAG or :RELEASE.

A press starts a selection. Dragging stretches it and paints it in reverse
video; releasing after a drag copies the text it covers. A release without a
drag is a click: the selection ends and the transcript action there runs."
  (destructuring-bind (kind column row) event
    (let ((viewport (fullscreen-terminal-ui-viewport ui)))
      (ecase kind
        (:click
         (clinedi:transcript-viewport-selection-start viewport column row)
         (setf (fullscreen-terminal-ui-press ui) (list column row)
               (fullscreen-terminal-ui-dragged-p ui) nil
               (fullscreen-terminal-ui-drag-position ui) nil
               (fullscreen-terminal-ui-autoscroll-direction ui) nil
               (fullscreen-terminal-ui-autoscroll-time ui) nil)
         (terminal-ui--paint-live ui)
         t)
        (:drag
         (when (fullscreen-terminal-ui-press ui)
           (clinedi:transcript-viewport-selection-extend viewport column row)
           (setf (fullscreen-terminal-ui-dragged-p ui) t
                 (fullscreen-terminal-ui-drag-position ui) (list column row))
           (terminal-ui--paint-live ui))
         t)
        (:release
         (let* ((press (shiftf (fullscreen-terminal-ui-press ui) nil))
                (text  (and press
                             (shiftf (fullscreen-terminal-ui-dragged-p ui) nil)
                             (clinedi:transcript-viewport-selection-text viewport))))
           (setf (fullscreen-terminal-ui-drag-position ui) nil
                 (fullscreen-terminal-ui-autoscroll-direction ui) nil
                 (fullscreen-terminal-ui-autoscroll-time ui) nil)
           (cond
             (text
              (setf (terminal-ui-pending-action ui) (list ':copy text)))
             (t
              (clinedi:transcript-viewport-selection-clear viewport)
              (terminal-ui--paint-live ui)
              (when press
                (terminal-ui-fullscreen--click ui (first press) (second press)))))
           t))))))

(-> terminal-ui-fullscreen-handle-event (fullscreen-terminal-ui t) boolean)
(defun terminal-ui-fullscreen-handle-event (ui event)
  "Consume viewport navigation without changing the draft or its history position."
  (block nil
    (cond
      ((eq event ':page-up)
       (terminal-ui-fullscreen-scroll
        ui (- (clinedi:transcript-viewport-page-rows (fullscreen-terminal-ui-viewport ui)))))
      ((eq event ':page-down)
       (terminal-ui-fullscreen-scroll
        ui (clinedi:transcript-viewport-page-rows (fullscreen-terminal-ui-viewport ui))))
      ((eq event ':scroll-top)
       (clinedi:transcript-viewport-scroll-to-top (fullscreen-terminal-ui-viewport ui))
       (terminal-ui--paint-live ui))
      ((eq event ':scroll-bottom)
       (terminal-ui-fullscreen-bottom ui))
      ((eq event ':previous-section)
       (terminal-ui-fullscreen-jump-message ui -1))
      ((eq event ':next-section)
       (terminal-ui-fullscreen-jump-message ui 1))
      ((and (consp event) (eq (first event) ':scroll) (member (second event) '(-1 1)))
       (terminal-ui-fullscreen-scroll ui (* 3 (second event))))
      ((typep event '(cons (member :click :drag :release) (cons (integer 1) (cons (integer 1) null))))
       (terminal-ui-fullscreen--pointer ui event))
      ((eq event ':clear-screen)
       (terminal-ui-fullscreen-invalidate ui)
       (terminal-ui--paint-live ui))
      (t
       (when (and (consp event) (member (first event) '(:insert :paste :line)))
         (setf (terminal-ui-fullscreen-welcome-p ui) nil))
       (return nil)))
    t))


;;;; -- Presentation Transactions --

(defmethod terminal-ui-set-epilogue ((ui fullscreen-terminal-ui) entry)
  "Retain ENTRY's rendering for the normal screen; the alternate buffer would discard it."
  (with-terminal-ui-locked (ui)
    (setf (fullscreen-terminal-ui-epilogue ui)
          (terminal--render-spans (terminal-ui-terminal ui)
                                  (if (stringp entry)
                                      (list (terminal-span ':plain entry))
                                      entry))))
  nil)

(defmethod terminal-ui--append-output :around
    ((ui fullscreen-terminal-ui) text display
     &key regions compact-first-group compact-last-group)
  "Queue unseparated output so deferred record batches keep their exact ordering."
  ;; Do not call the native-scrollback separator method: apply separators at publication.
  (terminal-ui-fullscreen--submit
   ui (list ':output text display regions compact-first-group compact-last-group)))

(-> terminal-ui-fullscreen--separate-output
    (fullscreen-terminal-ui list) (values string string list))
(defun terminal-ui-fullscreen--separate-output (ui operation)
  "Return OPERATION's text, display and regions with the current group separator."
  (destructuring-bind (kind text display regions first-group last-group) operation
    (declare (ignore kind))
    (let* ((previous (terminal-ui-compact-tail-group ui))
           (prefix   (if (and (plusp (length text))
                              (terminal-ui--separated-p previous first-group))
                         (string #\Newline)
                         "")))
      (when (plusp (length text))
        (unless (eq last-group ':attached)
          (setf (terminal-ui-compact-tail-group ui) last-group)))
      (values (concatenate 'string prefix text)
              (concatenate 'string prefix display)
              (termdown:shift-regions regions (length prefix))))))

(-> terminal-ui-fullscreen--submit (fullscreen-terminal-ui list) null)
(defun terminal-ui-fullscreen--submit (ui operation)
  "Queue OPERATION and publish once, retaining older queued work if publication fails."
  (let ((previous       (fullscreen-terminal-ui-deferred-operations ui))
        (previous-base  (fullscreen-terminal-ui-deferred-base-group ui))
        (previous-group (terminal-ui-compact-tail-group ui)))
    (unless previous
      (setf (fullscreen-terminal-ui-deferred-base-group ui) previous-group))
    (push operation (fullscreen-terminal-ui-deferred-operations ui))
    (handler-case
        (if (terminal-ui-live-output-suspended-p ui)
            (case (first operation)
              (:output
               (multiple-value-bind (text display regions)
                   (terminal-ui-fullscreen--separate-output ui operation)
                 (terminal-ui--defer-live-append ui text display :regions regions)))
              (:raw
               (terminal-ui--defer-live-append
                ui (second operation) (third operation) :regions (fourth operation))))
            (terminal-ui--present-live ui))
      (error (condition)
        (setf (fullscreen-terminal-ui-deferred-operations ui) previous
              (fullscreen-terminal-ui-deferred-base-group ui) previous-base
              (terminal-ui-compact-tail-group ui) previous-group)
        (error condition))))
  nil)

(-> terminal-ui-fullscreen--copy-publication-value (t) t)
(defun terminal-ui-fullscreen--copy-publication-value (value)
  "Copy mutable publication bookkeeping, retaining immutable record values."
  (typecase value
    (hash-table
     (let ((copy (make-hash-table :test (hash-table-test value))))
       (maphash (lambda (key item) (setf (gethash key copy) item)) value)
       copy))
    (deque
     (deque-copy value))
    (t
     value)))

(-> terminal-ui-fullscreen--apply-operation (fullscreen-terminal-ui list) string)
(defun terminal-ui-fullscreen--apply-operation (ui operation)
  "Apply one queued OPERATION and return newly appended display text."
  (case (first operation)
    (:records
     (terminal-ui-fullscreen--apply-presentations ui (second operation)))
    (:output
     (multiple-value-bind (text display regions)
         (terminal-ui-fullscreen--separate-output ui operation)
       (terminal-ui-fullscreen--append ui text display :regions regions)
       display))
    (:raw
     (terminal-ui-fullscreen--append
      ui (second operation) (third operation) :regions (fourth operation))
     (third operation))
    (:markdown
     (terminal-ui-fullscreen--apply-markdown ui (second operation) (third operation)))
    (:tag
     (terminal-ui-fullscreen--tag-last ui (second operation))
     "")))

(defmethod terminal-ui--present-live
    ((ui fullscreen-terminal-ui) &key status-now (appended-text "") (appended-display "")
                                 appended-regions)
  "Publish ordered output and semantic replacements atomically with their bookkeeping."
  (cond
    ((plusp (length appended-text))
     (terminal-ui-fullscreen--submit
      ui (list ':raw appended-text appended-display appended-regions)))
    ((terminal-ui-live-output-suspended-p ui)
     nil)
    (t
     (let* ((terminal (terminal-ui-terminal ui))
            (pending  (fullscreen-terminal-ui-deferred-operations ui))
            (saved    (when pending
                        (loop for slot in '(presentation-records
                                            finalized-identifiers finalized-order finalized-stamp
                                            compact-tail-group welcome-p deferred-operations
                                            stream-tail markdown-stream evicted-markdown-stream
                                            deferred-base-group deferred-live-appended-text
                                            deferred-live-appended-display deferred-live-appended-regions)
                              collect (cons slot (slot-value ui slot)))))
            (done     nil))
       (let ((checkpoint (when pending
                           (clinedi:transcript-viewport-checkpoint
                            (fullscreen-terminal-ui-viewport ui)))))
         (unwind-protect
              (progn
                (dolist (binding saved)
                  (setf (slot-value ui (first binding))
                        (terminal-ui-fullscreen--copy-publication-value (rest binding))))
                (terminal-ui-fullscreen--ensure-width ui (max 1 (terminal-columns terminal)))
                (when (fullscreen-terminal-ui-deferred-operations ui)
                  (setf (terminal-ui-compact-tail-group ui)
                        (fullscreen-terminal-ui-deferred-base-group ui)))
                (let ((display
                        (with-output-to-string (output)
                          (dolist (operation (reverse (fullscreen-terminal-ui-deferred-operations ui)))
                            (write-string (terminal-ui-fullscreen--apply-operation ui operation) output)))))
                  (when (terminal-ui-started-p ui)
                    (if (terminal-interactive-p terminal)
                        (progn
                          (terminal-ui-fullscreen-enter ui)
                          (unless (terminal-ui-theme-defaults-current-p ui)
                            (terminal-ui--enter-theme ui))
                          (let ((now (or status-now (funcall (terminal-ui-clock-function ui)))))
                            (terminal-ui--expire-notice-at ui now)
                            (setf (terminal-ui-status-rendered-signature ui)
                                  (terminal-ui--animation-signature-at ui now))
                            (multiple-value-bind (rows cursor-row cursor-column)
                                (terminal-ui-fullscreen--frame ui now)
                              (terminal-ui-fullscreen-paint
                               ui :rows rows :cursor-row cursor-row :cursor-column cursor-column))
                            (terminal-ui--note-command-paint ui (terminal-ui--command-visible-activities ui))))
                        (when (and (plusp (length display)) (terminal-plain-output-p terminal))
                          (clinedi:terminal-write-text terminal display)
                          (terminal-flush terminal)))))
                (setf (terminal-ui-deferred-live-appended-text ui) ""
                      (terminal-ui-deferred-live-appended-display ui) ""
                      (terminal-ui-deferred-live-appended-regions ui) nil
                      (fullscreen-terminal-ui-deferred-operations ui) nil
                      (fullscreen-terminal-ui-deferred-base-group ui) nil
                      done t))
           (unless done
             (when checkpoint
               (clinedi:transcript-viewport-rollback (fullscreen-terminal-ui-viewport ui) checkpoint))
             (dolist (binding saved)
               (setf (slot-value ui (first binding)) (rest binding)))
             (terminal-ui-fullscreen-invalidate ui)))))))
  nil)
