(in-package #:autolith)

(define-condition terminal-channel-records-ui-required (autolith-error)
  ()
  (:default-initargs :message "A terminal UI is required to create transcript rendering state.")
  (:documentation "Construction of transcript rendering state requires a terminal UI."))

(defstruct terminal-channel-block
  "The viewport chunk and local rendering state for the semantic RECORD.

SCRIPT-START is the first source offset written to script output, or NIL if
no source has been written. The end of RECORD is the current end of output."
  (record nil :type list)
  (markdown nil :type list)
  (layout nil :type list)
  (script-start nil :type (option (integer 0))))

(defstruct (terminal-channel-records (:constructor terminal-channel-records-create (ui)))
  "The transcript rendering state for one channel on UI.

Callers hold the lock of UI while they read or update this state."
  (ui (error 'terminal-channel-records-ui-required) :type terminal-ui :read-only t)
  (resident (make-hash-table :test #'equal) :type hash-table :read-only t)
  (streams (make-hash-table :test #'equal) :type hash-table :read-only t)
  (older-evicted-p nil :type boolean))

(-> terminal-channel-records--earlier-p (list list) boolean)
(defun terminal-channel-records--earlier-p (left right)
  "Return true when LEFT precedes RIGHT in semantic transcript order."
  (destructuring-bind (sequence ordinal) (getf left :order)
    (destructuring-bind (other-sequence other-ordinal) (getf right :order)
      (or (< sequence other-sequence)
          (and (= sequence other-sequence) (< ordinal other-ordinal))))))

(-> terminal-channel-records--blocks (terminal-channel-records) list)
(defun terminal-channel-records--blocks (renderer)
  "Return the resident blocks in transcript order."
  (sort (loop for block being the hash-values of (terminal-channel-records-resident renderer)
              collect block)
        #'terminal-channel-records--earlier-p :key #'terminal-channel-block-record))

(-> terminal-channel-records--text (list) string)
(defun terminal-channel-records--text (record)
  "Return the source text of RECORD."
  (getf (getf record :data) :text ""))

(-> terminal-channel-records--header (list) list)
(defun terminal-channel-records--header (record)
  "Return the styled header of RECORD, if it has one."
  (let ((data (getf record :data)))
    (multiple-value-bind (style label)
        (case (getf record :kind)
          (:message
           (if (eq (getf data :role) ':user)
               (values ':user (format nil "● ~A" (or (getf data :author) "User")))
               (values ':brand (format nil "● ~A" (or (getf data :author) "Assistant")))))
          (:thought
           (values ':dim "Thought"))
          ((:tool-call :tool-result)
           (values ':tool (getf data :name)))
          (:compaction
           (values ':dim "Compaction")))
      (when label
        (list (terminal-span style (format nil "~A:~%" (sanitize-text label :single-line-p t))))))))

(-> terminal-channel-records--mention-bindings (t) list)
(defun terminal-channel-records--mention-bindings (mentions)
  "Return Markdown bindings for MENTIONS, ignoring delivery identifiers."
  (when (proper-list-p mentions)
    (loop for mention in mentions
          when (plist-schema-p mention :keyword-keys-p t)
            append (let ((label          (getf mention :label))
                         (participant-id (getf mention :participant-id)))
                     (when (and (stringp label) (> (length label) 1) (char= (char label 0) #\@)
                                (non-empty-string-p participant-id)
                                (not (uiop:string-prefix-p "@" participant-id)))
                       (list (list (subseq label 1) ':legend-accent participant-id)))))))

(-> terminal-channel-records--spans (terminal-ui terminal-channel-block integer) list)
(defun terminal-channel-records--spans (ui block width)
  "Render BLOCK for WIDTH and retain incremental Markdown state."
  (let* ((record (terminal-channel-block-record block))
         (data   (getf record :data))
         (source (sanitize-text (terminal-channel-records--text record)))
         (header (terminal-channel-records--header record)))
    (case (getf data :format)
      (:markdown
       (let ((active-p (getf data :active-p)))
         (multiple-value-bind (committed tail state)
             (terminal-ui--markdown-render
              (list :source source :header header :stream-p active-p :finished-p (not active-p)
                    :mentions (when (eq (getf record :kind) ':message)
                                (terminal-channel-records--mention-bindings (getf data :mentions))))
              width :state    (terminal-channel-block-markdown block)
              :base-directory (terminal-ui--completion-root ui))
           (setf (terminal-channel-block-markdown block) state)
           (append committed
                   (loop for row in tail
                         append (append row (list (terminal-span ':plain (string #\Newline)))))))))
      (otherwise
       (append header
               (when (eq (getf record :kind) ':tool-call)
                 (list (terminal-span ':plain (sanitize-text (format nil "~S" (getf data :arguments))))))
               (when (and (eq (getf record :kind) ':tool-result) (getf data :status))
                 (list (terminal-span ':dim (format nil "~A~%" (sanitize-text (princ-to-string (getf data :status))
                                                                              :single-line-p t)))))
               (if (eq (getf data :format) ':lisp)
                   (or (syntax--highlight-spans source :language *application-common-lisp-language*)
                       (list (terminal-span ':plain source)))
                   (list (terminal-span (case (getf data :severity)
                                          (:error
                                           ':failure)
                                          (:warning
                                           ':notice)
                                          (otherwise
                                           ':plain))
                                        source))))))))

(-> terminal-channel-records--layout (terminal-ui terminal-channel-block integer)
    (values string string list))
(defun terminal-channel-records--layout (ui block width)
  "Return plain text, styled text, and regions for BLOCK at WIDTH."
  (unless (eql width (first (terminal-channel-block-layout block)))
    (multiple-value-bind (text display regions)
        (terminal-ui--finalized-content ui (terminal-channel-records--spans ui block width))
      (setf (terminal-channel-block-layout block) (list width text display regions))))
  (values-list (rest (terminal-channel-block-layout block))))

(-> terminal-channel-records--put (terminal-channel-records clinedi:transcript-viewport
                                   terminal-channel-block &key (:replace-p boolean)) null)
(defun terminal-channel-records--put (renderer viewport block &key replace-p)
  "Append BLOCK to VIEWPORT. If REPLACE-P is true, replace the existing chunk for BLOCK instead."
  (let* ((ui     (terminal-channel-records-ui renderer))
         (layout (lambda (width) (terminal-channel-records--layout ui block width)))
         (weight (length (terminal-channel-records--text (terminal-channel-block-record block))))
         (tag    (list block)))
    (multiple-value-bind (text display regions)
        (funcall layout (clinedi:transcript-viewport-width viewport))
      (if replace-p
          (clinedi:transcript-viewport-replace viewport tag :text text :display display
                                             :regions regions :layout-function layout
                                             :source-characters weight)
          (clinedi:transcript-viewport-append viewport text display :tag tag
                                            :regions regions :layout-function layout
                                            :source-characters           weight))))
  nil)

(-> terminal-channel-records--tag-block (t) (option terminal-channel-block))
(defun terminal-channel-records--tag-block (tag)
  "Return the semantic block of TAG. Local terminal output uses other tags."
  (when (and (consp tag) (terminal-channel-block-p (first tag)))
    (first tag)))

(-> terminal-channel-records--forget (terminal-channel-records t) null)
(defun terminal-channel-records--forget (renderer tag)
  "Drop the rendered block named by TAG, keeping semantic state for active streams."
  (when-let ((block (terminal-channel-records--tag-block tag)))
    (remhash (getf (terminal-channel-block-record block) :id)
             (terminal-channel-records-resident renderer))
    (setf (terminal-channel-block-layout block) nil
          (terminal-channel-block-markdown block) nil
          (terminal-channel-records-older-evicted-p renderer) t))
  nil)

(-> terminal-channel-records--viewport (terminal-channel-records integer) clinedi:transcript-viewport)
(defun terminal-channel-records--viewport (renderer width)
  "Create a bounded viewport for RENDERER that tracks eviction from the older edge."
  (clinedi:make-transcript-viewport
   :width width :character-limit *fullscreen-transcript-character-limit*
   :evict-function (lambda (tag)
                      (terminal-channel-records--forget renderer tag))))

(-> terminal-channel-records--script-write (terminal-ui string string &key (:regions list)) null)
(defun terminal-channel-records--script-write (ui text display &key regions)
  "Write newly visible script output through the terminal output path."
  (unless (zerop (length text))
    (terminal-ui--append-output ui text display :regions regions))
  nil)

(-> terminal-channel-records--script-record
    (terminal-ui terminal-channel-block &key (:printed (option cons))) null)
(defun terminal-channel-records--script-record (ui block &key printed)
  "Print BLOCK. Omit the range of source characters in PRINTED, if supplied."
  (let* ((record (terminal-channel-block-record block))
         (data   (getf record :data))
         (source (terminal-channel-records--text record)))
    (cond
      ((getf data :active-p)
       (let ((text (sanitize-text source)))
         (terminal-channel-records--script-write ui text text)
         (when (plusp (length source))
           (setf (terminal-channel-block-script-start block) (getf data :start)))))
      (printed
       (let ((text (sanitize-text (concatenate 'string (subseq source 0 (first printed))
                                                       (subseq source (rest printed))))))
         (terminal-channel-records--script-write ui text text)))
      (t
       (multiple-value-bind (text display regions)
           (terminal-channel-records--layout ui block (max 1 (terminal-columns (terminal-ui-terminal ui))))
         (terminal-channel-records--script-write ui text display :regions regions)))))
  nil)

(-> terminal-channel-records--track (terminal-channel-records list) terminal-channel-block)
(defun terminal-channel-records--track (renderer record)
  "Make a block for RECORD and retain the block while the stream is active."
  (let ((block (make-terminal-channel-block :record record)))
    (when (getf (getf record :data) :active-p)
      (setf (gethash (getf record :id) (terminal-channel-records-streams renderer)) block))
    block))

(-> terminal-channel-records--insert (terminal-channel-records list &key (:quiet-p boolean)) null)
(defun terminal-channel-records--insert (renderer records &key quiet-p)
  "Insert ordered, previously unseen RECORDS and print script output unless QUIET-P."
  (let ((ui       (terminal-channel-records-ui renderer))
        (resident (terminal-channel-records-resident renderer)))
    (dolist (record records)
      (let ((id (getf record :id)))
        (unless (or (gethash id resident) (gethash id (terminal-channel-records-streams renderer)))
          (cond
            ((typep ui 'fullscreen-terminal-ui)
             (let* ((viewport (fullscreen-terminal-ui-viewport ui))
                    (last     (terminal-channel-records--tag-block (clinedi:transcript-viewport-last-tag viewport))))
               (if (if last
                       (terminal-channel-records--earlier-p record (terminal-channel-block-record last))
                       (loop for block being the hash-values of resident
                             thereis (terminal-channel-records--earlier-p record (terminal-channel-block-record block))))
                   (terminal-channel-records--rebuild renderer :records (list record))
                   (let ((block (terminal-channel-records--track renderer record)))
                     (setf (gethash id resident) block)
                     (terminal-channel-records--put renderer viewport block)))))
            (t
             (let ((block (terminal-channel-records--track renderer record)))
               (unless quiet-p
                (terminal-channel-records--script-record ui block)))))))))
  nil)

(-> terminal-channel-records--append (terminal-channel-records list) (member :applied :resync))
(defun terminal-channel-records--append (renderer delta)
  "Apply DELTA if it begins at the current end of the associated active stream."
  (let* ((id     (getf delta :id))
         (block  (gethash id (terminal-channel-records-streams renderer)))
         (record (and block (terminal-channel-block-record block)))
         (data   (getf record :data))
         (offset (getf delta :offset))
         (text   (getf delta :text))
         (start  (getf data :start))
         (retain (getf delta :retain-from)))
    (if (and block (integerp offset) (integerp retain) (stringp text)
             (eql offset (getf data :end)) (<= start retain (+ offset (length text))))
        (let* ((ui   (terminal-channel-records-ui renderer))
               (next (copy-list record))
               (body (copy-list data)))
          (setf (getf next :data) body
                (getf body :text) (concatenate 'string
                                               (subseq (getf data :text) (min (- retain start) (- offset start)))
                                               (subseq text (max 0 (- retain offset))))
                (getf body :start) retain
                (getf body :end) (+ offset (length text))
                (terminal-channel-block-record block) next
                (terminal-channel-block-layout block) nil)
          (when (/= start retain)
            (setf (terminal-channel-block-markdown block) nil))
          (cond
            ((not (typep ui 'fullscreen-terminal-ui))
             (let ((safe (sanitize-text text)))
               (terminal-channel-records--script-write ui safe safe)
               (when (and (plusp (length text)) (null (terminal-channel-block-script-start block)))
                 (setf (terminal-channel-block-script-start block) offset))))
            ((gethash id (terminal-channel-records-resident renderer))
             (terminal-channel-records--put renderer (fullscreen-terminal-ui-viewport ui) block :replace-p t)))
          ':applied)
        ':resync)))

(-> terminal-channel-records--rows (terminal-channel-block) (integer 0))
(defun terminal-channel-records--rows (block)
  "Return the number of rows in the cached viewport layout for BLOCK."
  (destructuring-bind (width text display regions) (terminal-channel-block-layout block)
    (declare (ignore regions))
    (- (length (clinedi:wrap-styled-text text display width))
       (if (char= (char text (1- (length text))) #\Newline) 1 0))))

(-> terminal-channel-records--rebuild
    (terminal-channel-records &key (:removed list) (:records list)) null)
(defun terminal-channel-records--rebuild (renderer &key removed records)
  "Change the order of the resident chunks and keep the first visible block in view."
  (let* ((ui       (terminal-channel-records-ui renderer))
         (old      (fullscreen-terminal-ui-viewport ui))
         (top      (clinedi:transcript-viewport-top old))
         (height   (clinedi:transcript-viewport-height old))
         (resident (terminal-channel-records-resident renderer))
         (viewport (terminal-channel-records--viewport renderer (clinedi:transcript-viewport-width old)))
         (anchor   nil)
         (offset   0))
    (when top
      (loop with start = 0
            for block in (terminal-channel-records--blocks renderer)
            for rows = (terminal-channel-records--rows block)
            when (< top (+ start rows))
              do (setf anchor block offset (- top start)) (return)
            do (incf start rows)))
    (dolist (id removed)
      (remhash id resident))
    (dolist (record records)
      (setf (gethash (getf record :id) resident) (terminal-channel-records--track renderer record)))
    (dolist (block (terminal-channel-records--blocks renderer))
      (terminal-channel-records--put renderer viewport block))
    (when top
      (setf (clinedi:transcript-viewport-top viewport)
            (if (and anchor (eq anchor (gethash (getf (terminal-channel-block-record anchor) :id) resident)))
                (+ offset (loop for block in (terminal-channel-records--blocks renderer)
                                until (eq block anchor)
                                sum (terminal-channel-records--rows block)))
                top)))
    (clinedi:transcript-viewport-layout viewport height)
    (setf (fullscreen-terminal-ui-viewport ui) viewport))
  nil)

(-> terminal-channel-records--fits-position-p (terminal-channel-records terminal-channel-block list) boolean)
(defun terminal-channel-records--fits-position-p (renderer block record)
  "Return true when RECORD can take the viewport position of BLOCK."
  (let ((previous (terminal-channel-block-record block)))
    (loop for other being the hash-values of (terminal-channel-records-resident renderer)
          for envelope = (terminal-channel-block-record other)
          always (or (eq other block)
                     (eq (terminal-channel-records--earlier-p envelope previous)
                         (terminal-channel-records--earlier-p envelope record))))))

(-> terminal-channel-records--script-overlaps (hash-table list) hash-table)
(defun terminal-channel-records--script-overlaps (streams event)
  "Return the printed range within each replacement record that has an overlap."
  (let ((ranges  (make-hash-table :test #'equal))
        (records (getf event :records)))
    (dolist (link (getf event :streams))
      (let* ((block (gethash (getf link :id) streams))
             (start (and block (terminal-channel-block-script-start block))))
        (when start
          (loop with end = (getf (getf (terminal-channel-block-record block) :data) :end)
                with offset = 0
                for id in (getf link :records)
                for record = (find id records :test #'equal :key (lambda (item) (getf item :id)))
                for data = (getf record :data)
                for text = (getf data :text)
                when (stringp text)
                  ;; Compute the offset of each canonical record within the stream.
                  do (let* ((origin (+ offset (getf data :start 0)))
                            (from   (max 0 (- start origin)))
                            (to     (min (length text) (- end origin))))
                       (when (< from to)
                         (setf (gethash id ranges) (cons from to)))
                       (incf offset (getf data :end (length text))))))))
    ranges))

(-> terminal-channel-records--replace (terminal-channel-records list) null)
(defun terminal-channel-records--replace (renderer event)
  "Apply the removals and replacement records in EVENT.

For script output, omit characters that were already printed from a stream."
  (let* ((ui       (terminal-channel-records-ui renderer))
         (streams  (terminal-channel-records-streams renderer))
         (resident (terminal-channel-records-resident renderer))
         (records  (getf event :records))
         (removed  (remove-duplicates (append (getf event :remove-ids) (mapcar (lambda (record) (getf record :id)) records))
                                      :test #'equal))
         (printed  (unless (typep ui 'fullscreen-terminal-ui)
                     (terminal-channel-records--script-overlaps streams event)))
         (replaced (remove-if-not (lambda (id) (gethash id resident)) removed)))
    (dolist (id removed)
      (remhash id streams))
    (cond
      ((not (typep ui 'fullscreen-terminal-ui))
       (dolist (record records)
         (terminal-channel-records--script-record
          ui (terminal-channel-records--track renderer record) :printed (gethash (getf record :id) printed))))
      ((and (null (rest records)) (first records) (null (rest replaced)) (first replaced)
            (terminal-channel-records--fits-position-p renderer (gethash (first replaced) resident) (first records)))
       (let* ((id    (first replaced))
              (block (gethash id resident))
              (next  (first records))
              (key   (getf next :id)))
         (remhash id resident)
         (setf (terminal-channel-block-record block) next
               (terminal-channel-block-layout block) nil
               (terminal-channel-block-markdown block) nil
               (gethash key resident) block)
         (when (getf (getf next :data) :active-p)
           (setf (gethash key streams) block))
         (terminal-channel-records--put renderer (fullscreen-terminal-ui-viewport ui) block :replace-p t)))
      ((or records replaced)
       (terminal-channel-records--rebuild renderer :removed replaced :records records))))
  nil)

(-> terminal-channel-records--publish (terminal-channel-records) null)
(defun terminal-channel-records--publish (renderer)
  "Paint the updated transcript of an active fullscreen view."
  (let ((ui (terminal-channel-records-ui renderer)))
    (when (and (typep ui 'fullscreen-terminal-ui) (terminal-ui-started-p ui))
      (terminal-ui--paint-live ui)))
  nil)

(-> terminal-channel-records-reset (terminal-channel-records list list) null)
(defun terminal-channel-records-reset (renderer records streams)
  "Clear the rendering state of RENDERER and track the active STREAMS.

Seed the fullscreen viewport with RECORDS and STREAMS. Write nothing to script
output."
  (let ((ui (terminal-channel-records-ui renderer)))
    (clrhash (terminal-channel-records-resident renderer))
    (clrhash (terminal-channel-records-streams renderer))
    (setf (terminal-channel-records-older-evicted-p renderer) nil)
    (when (typep ui 'fullscreen-terminal-ui)
      (setf (fullscreen-terminal-ui-viewport ui)
            (terminal-channel-records--viewport renderer (max 1 (terminal-columns (terminal-ui-terminal ui))))
            (terminal-ui-stream-tail ui) nil
            (terminal-ui-fullscreen-welcome-p ui) nil))
    (terminal-channel-records--insert
     renderer (stable-sort (append streams records nil) #'terminal-channel-records--earlier-p) :quiet-p t)
    (terminal-channel-records--publish renderer))
  nil)

(-> terminal-channel-records-apply (terminal-channel-records list) (member :applied :resync))
(defun terminal-channel-records-apply (renderer data)
  "Apply the transcript event in DATA to RENDERER.

Return :APPLIED after applying the event. Return :RESYNC if the operation is
unknown or the event cannot continue a tracked stream."
  (let ((status (case (getf data :op)
                  (:insert
                   (terminal-channel-records--insert renderer (getf data :records))
                   ':applied)
                  (:replace
                   (terminal-channel-records--replace renderer data)
                   ':applied)
                  (:append
                   (terminal-channel-records--append renderer data))
                  (otherwise
                   ':resync))))
    (when (eq status ':applied)
      (terminal-channel-records--publish renderer))
    status))

(-> terminal-channel-records-prepend (terminal-channel-records list &key (:initial-p boolean)) boolean)
(defun terminal-channel-records-prepend (renderer records &key initial-p)
  "Prepend an earlier page to RENDERER, keeping the visible row if retained.
With INITIAL-P, require the entire page to fit without eviction and preserve follow mode."
  (block nil
    (let ((ui (terminal-channel-records-ui renderer)))
      (unless (typep ui 'fullscreen-terminal-ui)
        (return nil))
      (let* ((viewport (fullscreen-terminal-ui-viewport ui))
             (prefix   (clinedi:make-transcript-viewport :width (clinedi:transcript-viewport-width viewport)))
             (resident (terminal-channel-records-resident renderer))
             (limit    (clinedi:transcript-viewport-character-limit viewport))
             (follow-p (clinedi:transcript-viewport-following-p viewport)))
        (dolist (record records)
          (unless (gethash (getf record :id) resident)
            (terminal-channel-records--put renderer prefix (make-terminal-channel-block :record record))))
        (when (and initial-p limit
                   (> (+ (clinedi:transcript-viewport-resident-characters prefix)
                         (clinedi:transcript-viewport-resident-characters viewport))
                      limit))
          (return nil))
        (multiple-value-bind (next kept dropped)
            (clinedi:transcript-viewport-prepend viewport prefix)
          (declare (ignore next))
          (dolist (tag kept)
            (when-let ((block (terminal-channel-records--tag-block tag)))
              (setf (gethash (getf (terminal-channel-block-record block) :id) resident) block)))
          (dolist (tag dropped)
            (terminal-channel-records--forget renderer tag))
          (when kept
            (setf (terminal-channel-records-older-evicted-p renderer) nil))
          (when (and initial-p follow-p)
            (clinedi:transcript-viewport-follow viewport))
          (terminal-channel-records--publish renderer)
          t)))))

(-> terminal-channel-records-before (terminal-channel-records t) t)
(defun terminal-channel-records-before (renderer cursor)
  "Return CURSOR or the oldest resident cursor after eviction, for exclusive :BEFORE."
  (if (terminal-channel-records-older-evicted-p renderer)
      (or (getf (terminal-channel-block-record (first (terminal-channel-records--blocks renderer))) :cursor)
          cursor)
      cursor))
