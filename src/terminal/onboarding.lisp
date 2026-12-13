(in-package #:autolith)

;;;; -- Onboarding Client --

(defstruct (onboarding-client (:constructor onboarding-client--make))
  "The local composer and reading position for an onboarding interaction."
  descriptor ui host-ui source (top 0) regions help-error-p demo-running-p)

(-> onboarding-client-create (terminal-ui list) onboarding-client)
(defun onboarding-client-create (ui descriptor)
  "Create a private exercise composer for DESCRIPTOR on the terminal of UI."
  (let* ((original (terminal-ui-editor ui))
         (editor   (line-editor-create :history                 (clinedi:line-editor-history original)
                                       :history-limit           (clinedi:line-editor-history-limit original)
                                       :history-character-limit (clinedi:line-editor-history-character-limit original)
                                       :auto-pair-p             t))
         (composer (terminal-ui-create :terminal (terminal-ui-terminal ui)
                                       :editor editor :prompt (terminal-ui-prompt ui) :fullscreen-p t)))
    (setf (terminal-ui-completion-dismissed-p composer) t
          (terminal-ui-live-output-suspended-p composer) t)
    (onboarding-client--make :descriptor descriptor :ui composer :host-ui ui :source (onboarding-source--read))))

(-> onboarding-client--update (onboarding-client list) null)
(defun onboarding-client--update (client descriptor)
  "Apply DESCRIPTOR and clear the exercise and reading position."
  (setf (onboarding-client-descriptor client) descriptor
        (onboarding-client-top client) 0
        (onboarding-client-regions client) nil
        (onboarding-client-help-error-p client) nil
        (onboarding-client-demo-running-p client) nil)
  (line-editor-clear (terminal-ui-editor (onboarding-client-ui client)))
  (setf (terminal-ui-prompt-render-cache (onboarding-client-ui client)) nil)
  nil)


;;;; -- Card Layout --

(-> onboarding-client--card-width (integer) (integer 1))
(defun onboarding-client--card-width (width)
  "Return the reading width for a terminal of WIDTH cells."
  (clamp (- width (if (> width 10) 4 0)) 1 76))

(-> onboarding-client--wrap-spans (terminal list integer) list)
(defun onboarding-client--wrap-spans (terminal spans width)
  "Wrap SPANS into styled rows no wider than WIDTH cells."
  (let* ((text    (terminal--spans-text spans))
         (display (terminal--render-spans terminal spans)))
    (mapcar #'second (clinedi:wrap-styled-text text display (max 1 width)))))

(-> onboarding-client--prompt-rows (terminal-ui integer) (values list integer integer))
(defun onboarding-client--prompt-rows (ui width)
  "Return the exercise rows and cursor coordinates for UI at WIDTH cells."
  (multiple-value-bind (rows cursor-row cursor-offset) (terminal-ui--composer-rows ui :columns width)
    (multiple-value-bind (text display cursor)
        (terminal-ui--rows-content (terminal-ui-terminal ui) rows
                                  :cursor-row cursor-row :cursor-offset cursor-offset)
      (multiple-value-bind (wrapped row column)
          (clinedi:wrap-styled-editor-rows text display :cursor cursor :columns width)
        (values (mapcar #'second wrapped) row column)))))

(-> onboarding-client--footer
    (integer integer &key (:width integer) (:input-p boolean) (:scrollable-p boolean)) list)
(defun onboarding-client--footer (index count &key (width 76) input-p scrollable-p)
  "Return a fitting legend for INDEX and COUNT at WIDTH cells."
  (let ((variables (make-hash-table :test #'eq))
        (names     (if scrollable-p
                       '("footer-wide" "footer-scroll-compact" "footer-scroll-small"
                         "footer-small" "footer-minimal")
                       '("footer-wide" "footer-medium" "footer-compact"
                         "footer-small" "footer-minimal"))))
    (setf (gethash ':current variables) (1+ index)
          (gethash ':count variables) count
          (gethash ':action variables) (onboarding-source-text (if input-p "action-check" "action-next"))
          (gethash ':scroll variables) (if scrollable-p (onboarding-source-text "footer-scroll") ""))
    (loop for name in names
          for spans = (mapcar (lambda (fragment)
                                (if (stringp fragment)
                                    (terminal-span ':dim fragment)
                                    (terminal-span (first fragment) (second fragment))))
                              (onboarding-source--inline (onboarding-source-text name variables)))
          when (or (<= (text-cell-width (terminal--spans-text spans)) width)
                   (string= name "footer-minimal"))
            return spans)))

(-> onboarding-client--decode-spans (list) list)
(defun onboarding-client--decode-spans (spans)
  "Restore terminal styles and hyperlink actions from wire SPANS."
  (mapcar (lambda (span)
            (let ((style (getf span :style))
                  (text  (getf span :text))
                  (url   (getf span :url)))
              (if url
                  (termdown:make-widget style text (list ':open-url url))
                  (terminal-span style text)))) spans))

(-> onboarding-client--center-logo (list integer) list)
(defun onboarding-client--center-logo (spans width)
  "Center the Lambda Symbolics logo as one block within WIDTH cells."
  (let* ((logo-spans (remove-if-not
                      (lambda (span)
                        (and (terminal-span-p span)
                             (member (terminal-span-style span) *terminal-lambda-logo-names*)))
                      spans))
         (logo-width (loop for span in logo-spans
                           maximize (loop for line in (uiop:split-string (terminal-span-text span)
                                                                        :separator '(#\Newline))
                                          maximize (text-cell-width line)) into maximum
                           finally (return (or maximum 0))))
         (padding    (make-string (max 0 (floor (- width logo-width) 2)) :initial-element #\Space)))
    (loop for span in spans
          collect (if (member span logo-spans :test #'eq)
                      (terminal-span
                       (terminal-span-style span)
                       (format nil "~{~A~^~%~}"
                               (mapcar (lambda (line) (concatenate 'string padding line))
                                       (uiop:split-string (terminal-span-text span)
                                                          :separator '(#\Newline)))))
                      span))))

(-> onboarding-client--body-spans (onboarding-client integer) list)
(defun onboarding-client--body-spans (client width)
  "Return the lesson or exercise result from CLIENT as styled spans."
  (let* ((content  (getf (onboarding-client-descriptor client) :content))
         (exercise (getf content :exercise))
         (result   (if (onboarding-client-demo-running-p client)
                       (onboarding-source-text "async-running")
                       (getf content :result))))
    (if (and (eq (getf exercise :kind) ':help)
             (or result (onboarding-client-help-error-p client)))
        (append (list (terminal-span ':strong (format nil "~A~2%" (onboarding-source-text "help-title"))))
                (loop for row in (termdown:markdown-render-source
                                  (terminal-markdown-renderer width)
                                  (if (onboarding-client-help-error-p client)
                                      (onboarding-source-text "help-input-error")
                                      result))
                      append (append row (list (terminal-span ':plain (string #\Newline))))))
        (append (onboarding-client--center-logo
                 (or (onboarding-client--decode-spans (getf content :spans))
                     (list (terminal-span ':plain (or (getf content :body) "")))) width)
                (when result
                  (list (terminal-span (if (onboarding-client-demo-running-p client) ':notice ':success)
                                       (format nil "~2%~A" result))))))))

(-> onboarding-client--frame (onboarding-client &key (:notice (option string)) (:waiting-p boolean))
    (values list integer integer boolean))
(defun onboarding-client--frame (client &key notice waiting-p)
  "Return the styled card rows, cursor coordinates and cursor visibility for CLIENT."
  (let* ((*onboarding-source-snapshot* (onboarding-client-source client))
         (ui                           (onboarding-client-ui client))
         (descriptor                   (onboarding-client-descriptor client))
         (content                      (getf descriptor :content))
         (index                        (1- (getf content :index 1)))
         (count                        (getf content :count 1))
         (terminal                     (terminal-ui-terminal ui))
         (width                        (max 1 (terminal-columns terminal)))
         (height                       (max 1 (terminal-rows terminal)))
         (card-width                   (onboarding-client--card-width width))
         (left                         (floor (- width card-width) 2))
         (exercise                     (or (getf content :exercise) (non-empty-string-p (getf content :hint))))
         (spans                        (onboarding-client--body-spans client card-width))
         (text                         (terminal--spans-text spans))
         (wrapped                      (clinedi:wrap-styled-text text (terminal--render-spans terminal spans) card-width))
         (title-rows                   (onboarding-client--wrap-spans
                                        terminal (list (terminal-span ':strong (getf descriptor :title))) card-width))
         (header                       (when (>= height 8)
                                         (append
                                          (list (terminal--render-spans
                                                 terminal
                                                 (cons (terminal-span ':brand "AUTOLITH  ")
                                                       (clinedi:progress-bar-spans count 0 (1+ index)
                                                                                 :appearance ':dot :track-style ':brand :fill-style ':brand)))
                                                (if (and (zerop index) (non-empty-string-p (getf content :introduction)))
                                                    (terminal--render-spans terminal (list (terminal-span ':dim (getf content :introduction))))
                                                    ""))
                                          title-rows
                                          (list (terminal--render-spans terminal
                                                                        (list (terminal-span ':hint (make-string card-width :initial-element #\─))))))))
         (hint                         (or notice (getf content :hint) ""))
         (regions                      nil))
    (multiple-value-bind (prompt-rows prompt-row prompt-column)
        (if exercise (onboarding-client--prompt-rows ui card-width) (values nil 0 0))
      (let* ((hint-rows      (when exercise
                               (onboarding-client--wrap-spans terminal (list (terminal-span ':strong hint)) card-width)))
             (footer         (first (onboarding-client--wrap-spans
                                     terminal (onboarding-client--footer index count :width card-width
                                                                         :input-p           (not (null (getf content :exercise)))
                                                                         :scrollable-p      t) card-width)))
             (prompt-height  (max 1 (- height (length header)
                                      (if (and exercise (>= height 6)) (length hint-rows) 0)
                                      (if (> height 1) 1 0))))
             (prompt-top     (min (max 0 (- prompt-row (1- prompt-height)))
                                  (max 0 (- (length prompt-rows) prompt-height))))
             (visible-prompt (subseq prompt-rows prompt-top (min (length prompt-rows) (+ prompt-top prompt-height))))
             (bottom         (append (when (and exercise (>= height 6)) hint-rows)
                                     visible-prompt (when (> height 1) (list footer))))
             (body-height    (max 0 (- height (length header) (length bottom))))
             (maximum-offset (max 0 (- (length wrapped) body-height)))
             (offset         (min (max 0 (onboarding-client-top client)) maximum-offset))
             (shown          (subseq wrapped offset (min (length wrapped) (+ offset body-height))))
             (padding        (floor (max 0 (- body-height (length shown))) 2))
             (source-offset  0)
             (cell-offset    0)
             (widget-regions (termdown:widget-regions spans :unit ':cell))
             (body-row       (+ (length header) padding)))
        ;; Character offsets locate wrapped text. Hit regions use rendered cells.
        (loop for (plain nil) in wrapped
              for row from 0
              for start = (or (search plain text :start2 source-offset) source-offset)
              for end = (+ start (length plain))
              for cell-start = (+ cell-offset (text-cell-width text :start source-offset :end start))
              for cell-end = (+ cell-start (text-cell-width plain))
              do (setf source-offset end cell-offset cell-end)
                 (when (and (<= offset row) (< row (+ offset body-height)))
                   (loop for (region-start region-end action) in widget-regions
                         for a = (max cell-start region-start)
                         for b = (min cell-end region-end)
                         when (< a b)
                           do (push (list (+ body-row (- row offset))
                                          (+ left (- a cell-start)) (+ left (- b cell-start)) action) regions))))
        (let* ((rows       (append header (make-list padding :initial-element "") (mapcar #'second shown)
                                   (make-list (max 0 (- body-height padding (length shown))) :initial-element "") bottom))
               (overflow   (max 0 (- (length rows) height)))
               (cursor-row (- (+ (- (length rows) (length bottom))
                                 (if (and exercise (>= height 6)) (length hint-rows) 0)
                                 (- prompt-row prompt-top)) overflow)))
          (setf (onboarding-client-top client) offset
                (onboarding-client-regions client)
                (loop for (row start end action) in regions
                      when (<= overflow row)
                        collect (list (- row overflow) start end action)))
          (values
           (loop for row in (subseq rows overflow)
                 for row-index from 0
                 for display = (second (first (clinedi:wrap-styled-text (clinedi:ansi-strip row) row card-width)))
                 for margin = (if (and (> height 1) (= row-index (1- (- (length rows) overflow))))
                                  (floor (- width (text-cell-width (clinedi:ansi-strip display))) 2)
                                  left)
                 collect (concatenate 'string (make-string (max 0 margin) :initial-element #\Space) display))
           (min (1- height) (max 0 cursor-row))
           (min (1- width) (+ left prompt-column))
           (and (not (null exercise)) (or (onboarding-client-demo-running-p client) (not waiting-p)))))))))


;;;; -- Exercise Input --

(-> onboarding-client--edit (onboarding-client t) boolean)
(defun onboarding-client--edit (client event)
  "Apply exercise EVENT through the real composer editor."
  (let* ((ui         (onboarding-client-ui client))
         (editor     (terminal-ui-editor ui))
         (safe-event (terminal-ui--safe-editor-event event))
         (command    (clinedi:line-editor-command-for-event editor safe-event)))
    (when (member command '(:insert :paste :insert-newline :left :right :home :end
                            :backspace :delete :kill-line :kill-to-end :kill-word
                            :kill-word-right :word-left :word-right :history-previous :history-next
                            :toggle-word-delimiter-mode :up :down))
      (let ((columns (onboarding-client--card-width (terminal-columns (terminal-ui-terminal ui)))))
        (case command
          ((:home :end)
           (unless (terminal-ui--handle-row-boundary ui command columns)
             (clinedi:line-editor-execute-command editor command safe-event)))
          ((:up :down)
           (unless (line-editor-move-vertical editor (if (eq command ':up) -1 1)
                                              :columns columns :prompt-width (text-cell-width (terminal-ui-prompt ui)))
             (clinedi:line-editor-execute-command
              editor (if (eq command ':up) ':history-previous ':history-next) safe-event)))
          (otherwise
           (clinedi:line-editor-execute-command editor command safe-event))))
      (setf (terminal-ui-prompt-render-cache ui) nil)
      t)))

(-> onboarding-client--help-topic (string) (option string))
(defun onboarding-client--help-topic (input)
  "Return a literal help topic from INPUT, or NIL for an invalid command."
  (let ((text (serapeum:trim-whitespace input)))
    (when (and (>= (length text) 5) (string-equal "/help" text :end2 5)
               (or (= (length text) 5) (find (char text 5) '(#\Space #\Tab))))
      (return-from onboarding-client--help-topic (string-trim '(#\Space #\Tab) (subseq text 5))))
    (handler-case
        (let ((*read-eval* nil)
              (*readtable* (copy-readtable nil))
              (*package*   (find-package '#:autolith))
              (end         (gensym "END")))
          (set-macro-character #\# (lambda (stream character)
                                     (declare (ignore stream character))
                                     (error 'terminal-error :message "Reader dispatch is disabled in help requests."
                                                            :operation ':onboard :cause nil)))
          (with-input-from-string (stream text)
            (let ((form (read stream nil end)))
              (when (and (listp form) (<= 1 (length form) 2) (symbolp (first form))
                         (string-equal (symbol-name (first form)) "HELP") (eq (read stream nil end) end))
                (let* ((argument (second form))
                       (quoted-p (and (consp argument) (eq (first argument) 'quote) (= (length argument) 2)))
                       (topic    (if quoted-p (second argument) argument)))
                  (cond
                    ((null topic)
                     "")
                    ((stringp topic)
                     topic)
                    ((or (keywordp topic) (and quoted-p (symbolp topic)))
                     (string-downcase (symbol-name topic)))))))))
      (error () nil))))

(-> onboarding-client--answer (onboarding-client keyword &optional t) list)
(defun onboarding-client--answer (client action &optional (value ':null))
  "Return an identified answer for an advertised ACTION and VALUE."
  (let ((descriptor (onboarding-client-descriptor client)))
    (when (and (find action (getf descriptor :actions) :key (lambda (item) (getf item :id)))
               (find action (getf descriptor :answer-schema) :key (lambda (item) (getf item :action))))
      (list (getf descriptor :id) (getf descriptor :revision) action value))))

(-> onboarding-client--submit (onboarding-client) list)
(defun onboarding-client--submit (client)
  "Check the exercise and return the corresponding semantic answer."
  (let* ((content  (getf (onboarding-client-descriptor client) :content))
         (exercise (getf content :exercise))
         (skip     (getf exercise :skip))
         (input    (serapeum:trim-whitespace (line-editor-text (terminal-ui-editor (onboarding-client-ui client))))))
    (cond
      ((equal input (getf skip :text))
       (onboarding-client--answer client (getf skip :action)))
      ((eq (getf exercise :kind) ':help)
       (let ((topic (onboarding-client--help-topic input)))
         (if topic
             (progn
               (setf (onboarding-client-help-error-p client) nil)
               (onboarding-client--answer client (getf exercise :action) topic))
             (progn
               (setf (onboarding-client-help-error-p client) t (onboarding-client-top client) 0)
               nil))))
      ((or (equal input (getf exercise :text)) (equal input (getf exercise :alternate)))
       (onboarding-client--answer client (getf exercise :action))))))

(-> onboarding-client--event (onboarding-client t) list)
(defun onboarding-client--event (client event)
  "Handle EVENT and return an answer if the user chooses an advertised action."
  (let* ((content (getf (onboarding-client-descriptor client) :content))
         (input-p (not (null (getf content :exercise)))))
    (when (onboarding-client-demo-running-p client)
      (return-from onboarding-client--event nil))
    (cond
      ((member event '(:interrupt :end-of-input :stream-end))
       (onboarding-client--answer client ':cancel))
      ((eq event ':escape)
       (onboarding-client--answer client ':refuse))
      ((eq event ':complete)
       (onboarding-client--answer client ':skip-page))
      ((or (member event '(:back :complete-previous)) (and (eq event ':left) (not input-p)))
       (onboarding-client--answer client ':back))
      ((or (eq event ':page-up) (eq event ':scroll-up) (and (eq event ':up) (not input-p)))
       (setf (onboarding-client-top client) (max 0 (- (onboarding-client-top client) (if (eq event ':page-up) 5 1))))
       nil)
      ((or (eq event ':page-down) (eq event ':scroll-down) (and (eq event ':down) (not input-p)))
       (incf (onboarding-client-top client) (if (eq event ':page-down) 5 1))
       nil)
      ((and (consp event) (eq (first event) ':scroll))
       (incf (onboarding-client-top client) (* 3 (second event)))
       nil)
      ((and (consp event) (eq (first event) ':resize))
       (terminal-ui-resize (onboarding-client-host-ui client) (second event) :rows (third event))
       nil)
      ((and (consp event) (eq (first event) ':click))
       (when-let ((action (loop for (row start end action) in (onboarding-client-regions client)
                               when (and (= (1- (third event)) row) (<= start (1- (second event)))
                                         (< (1- (second event)) end))
                                 return action)))
         (terminal-ui-activate (onboarding-client-host-ui client) action))
       nil)
      ((and input-p (eq event ':submit))
       (onboarding-client--submit client))
      (input-p
       (onboarding-client--edit client event)
       nil)
      ((or (member event '(:submit :right)) (equal event '(:insert " ")))
       (onboarding-client--answer client ':next)))))
