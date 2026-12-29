(in-package #:autolith)

;;;; -- Notice Documents --

(defparameter *terminal-document-markers*
  '((:success :success "✓") (:error :failure "!") (:info :notice "·"))
  "The style and the marker of paragraphs at each document level.")

(defparameter *terminal-document-kind-styles*
  '((:code . :code) (:path . :code) (:command . :code) (:identifier . :dim) (:time . :dim)
    (:detail . :dim) (:title . :strong) (:emphasis . :emphasis) (:hint . :hint)
    (:success . :success) (:failure . :failure) (:warning . :notice) (:model . :model)
    (:effort . :effort) (:tool . :tool) (:agent . :agent-name) (:channel . :child-name))
  "The terminal style of each inline span kind. Spans of other kinds use the style of their block.")

(defparameter *terminal-document-state-styles*
  '((:done . :success) (:ok . :success) (:blocked . :failure) (:failed . :failure)
    (:doing . :brand) (:note . :dim))
  "The terminal style of list items in each state. Items in other states use :HINT.")

(defparameter *terminal-document-meter-cells* 20
  "The number of cells in the bar of a meter.")

(-> terminal-document-entry (transcript-presenter list) list)
(defun terminal-document-entry (presenter document)
  "Return the terminal spans of the notice DOCUMENT for PRESENTER."
  (let* ((blocks      (getf document :blocks))
         (meter-width (loop for block in blocks
                            when (eq (first block) ':meter)
                              maximize (text-cell-width
                                        (sanitize-text (document-inline-text (getf (rest block) :label))
                                                       :single-line-p t)))))
    (append
     (when-let ((command (getf document :command)))
       (list (terminal-span ':notice "› ")
             (terminal-span ':code (sanitize-text command :single-line-p t))
             (terminal-span ':plain (string #\Newline))
             (terminal-span ':notice "└ ")))
     (loop for block in blocks
           for first-p = t then nil
           append (terminal-document--block presenter block
                                            :level       (getf document :level ':info)
                                            :subject     (getf document :subject)
                                            :prefix      (cond
                                                           ((not first-p)
                                                            ':indent)
                                                           ((getf document :command)
                                                            ':none)
                                                           (t
                                                            ':marker))
                                            :meter-width (or meter-width 0))))))

(-> terminal-document--inline (t terminal-style &key (:title-style (option terminal-style))) list)
(defun terminal-document--inline (text style &key title-style)
  "Return the spans of inline TEXT, with TITLE-STYLE for titles if supplied.
Strings and spans of unknown kinds use STYLE."
  (loop for part in (document-inline-parts text)
        append (if (stringp part)
                   (list (terminal-span style (sanitize-text part)))
                   (terminal-document--span part style :title-style title-style))))

(-> terminal-document--span (list terminal-style &key (:title-style (option terminal-style))) list)
(defun terminal-document--span (span style &key title-style)
  "Return the terminal spans of SPAN. Use TITLE-STYLE for a title if supplied.
A span of an unknown kind uses STYLE. Highlight commands as Lisp and wrap
spans that have actions in widgets."
  (let* ((kind       (getf span :kind))
         (span-style (or (and (eq kind ':title) title-style)
                         (rest (assoc kind *terminal-document-kind-styles*))
                         style))
         (text       (sanitize-text (getf span :text "")))
         (action     (application-spans--action span-style (getf span :action)))
         (tokens     (if (eq kind ':command)
                         (application-lisp-code-spans text)
                         (list (terminal-span span-style text)))))
    (if action
        (mapcar (lambda (token)
                  (termdown:make-widget (terminal-span-style token) (terminal-span-text token) action))
                tokens)
        tokens)))

(-> terminal-document--block
    (transcript-presenter list
     &key (:level keyword) (:subject (option keyword))
     (:prefix (member :marker :indent :none)) (:meter-width (integer 0)))
    list)
(defun terminal-document--block (presenter block &key level subject (prefix ':marker) meter-width)
  "Return the spans of BLOCK in a document with LEVEL and SUBJECT, ending with a newline.

A paragraph starts with the marker of LEVEL if PREFIX is :MARKER, with an
indent if PREFIX is :INDENT, and with nothing if PREFIX is :NONE. The first
string of a paragraph is normalized as the text of marked lines. Meter labels
are padded to METER-WIDTH cells. Unknown blocks return NIL."
  (let ((newline (list (terminal-span ':plain (string #\Newline)))))
    (case (first block)
      (:heading
       (append (list (terminal-span ':brand "# "))
               (terminal-document--inline (second block) ':brand)
               newline))
      (:paragraph
       (destructuring-bind (style marker)
           (rest (or (assoc level *terminal-document-markers*)
                     (assoc ':info *terminal-document-markers*)))
         (let ((title-style (case subject
                              (:annealing
                               ':annealing-notice)
                              (:related-facts
                               ':notice))))
           (append (list (terminal-span (or title-style style)
                                        (ecase prefix
                                          (:marker
                                           (format nil "~A " marker))
                                          (:indent
                                           "  ")
                                          (:none
                                           ""))))
                   (terminal-document--inline (terminal-document--sentence (second block))
                                              (or title-style style) :title-style title-style)
                   newline))))
      (:fields
       (terminal-document--fields (second block) subject))
      (:table
       (terminal-document--table (getf (rest block) :columns) (getf (rest block) :rows)))
      (:list
       (loop for item in (second block)
             append (terminal-document--item item)))
      (:code
       (let ((text (sanitize-text (getf (rest block) :text ""))))
         (append (or (and (eq (getf (rest block) :language) ':lisp)
                          (syntax--highlight-spans text :language *application-common-lisp-language*))
                     (list (terminal-span ':code text)))
                 newline)))
      (:markdown
       (append (application--markdown-body presenter (second block)) newline))
      (:meter
       (terminal-document--meter (rest block) meter-width)))))

(-> terminal-document--sentence (t) list)
(defun terminal-document--sentence (text)
  "Return the parts of the inline TEXT with the first part normalized as the text of marked lines if it is a string."
  (let ((parts (document-inline-parts text)))
    (if (stringp (first parts))
        (cons (terminal--line-text (first parts)) (rest parts))
        parts)))

(-> terminal-document--fields (list (option keyword)) list)
(defun terminal-document--fields (fields subject)
  "Return the spans of FIELDS with aligned labels and styles for SUBJECT."
  (let* ((label-texts (mapcar (lambda (field)
                                (sanitize-text (princ-to-string (first field)) :single-line-p t))
                              fields))
         (width       (loop for label in label-texts
                            maximize (text-cell-width label))))
    (loop for field in fields
          for label in label-texts
          for change-style = (when (eq subject ':annealing)
                               (rest (assoc (first field) '(("added" . :success)
                                                            ("modified" . :annealing-notice)
                                                            ("retired" . :failure))
                                            :test #'equal)))
          append (append (list (terminal-span (or change-style ':dim)
                                              (format nil "  ~A~vA  " label
                                                      (- width (text-cell-width label)) "")))
                         (terminal-document--inline (second field) (or change-style ':plain))
                         (list (terminal-span ':plain (string #\Newline)))))))

(-> terminal-document--table (list list) list)
(defun terminal-document--table (columns rows)
  "Return the spans of a table with the COLUMNS labels and ROWS of inline cells."
  (let* ((header (mapcar (lambda (label) (terminal-document--inline label ':dim)) columns))
         (cells  (loop for row in rows
                       collect (mapcar (lambda (cell) (terminal-document--inline cell ':plain)) row)))
         (lines  (if header (cons header cells) cells))
         (widths (terminal-document--column-widths lines)))
    (loop for line in lines
          append (append (list (terminal-span ':plain "  "))
                         (loop for (cell . more) on line
                               for width in widths
                               append cell
                               when more
                                 collect (terminal-span
                                          ':plain
                                          (make-string (+ 2 (- width (text-cell-width (terminal--spans-text cell))))
                                                       :initial-element #\Space)))
                         (list (terminal-span ':plain (string #\Newline)))))))

(-> terminal-document--column-widths (list) list)
(defun terminal-document--column-widths (lines)
  "Return the widest cell of each column of LINES, which are lists of span lists."
  (let ((widths nil))
    (dolist (line lines widths)
      (loop for cell in line
            for index from 0
            for width = (text-cell-width (terminal--spans-text cell))
            do (if (< index (length widths))
                   (setf (nth index widths) (max width (nth index widths)))
                   (setf widths (append widths (list width))))))))

(-> terminal-document--item (list) list)
(defun terminal-document--item (item)
  "Return the spans of one list ITEM with its state and detail."
  (let* ((state (getf item :state))
         (style (if state
                    (or (rest (assoc state *terminal-document-state-styles*)) ':hint)
                    ':notice)))
    (append (list (terminal-span style (if state (format nil "  [~(~A~)] " state) "  • ")))
            (terminal-document--inline (getf item :text) ':plain)
            (when (getf item :detail)
              (cons (terminal-span ':dim (format nil "~%      "))
                    (terminal-document--inline (getf item :detail) ':dim)))
            (list (terminal-span ':plain (string #\Newline))))))

(-> terminal-document--meter (list (integer 0)) list)
(defun terminal-document--meter (meter label-width)
  "Return the spans of METER, a plist with a label, a value, a maximum and a note.

The label is padded to LABEL-WIDTH cells."
  (let* ((value    (getf meter :value))
         (maximum  (getf meter :maximum))
         (fraction (if (plusp maximum) (/ (max 0 (min value maximum)) maximum) 0))
         (label    (sanitize-text (document-inline-text (getf meter :label)) :single-line-p t))
         (bar      (terminal--spans-text
                    (clinedi:progress-bar-spans *terminal-document-meter-cells* 0
                                                (round (* fraction *terminal-document-meter-cells*))
                                                :appearance  ':block
                                                :bracketed-p t
                                                :track-style ':plain
                                                :fill-style  ':plain))))
    (append (list (terminal-span ':dim (format nil "  ~A~vA " label (- label-width (text-cell-width label)) ""))
                  (terminal-span ':plain (format nil "~A ~D%" bar (round (* 100 fraction)))))
            (when (getf meter :note)
              (cons (terminal-span ':dim " ")
                    (terminal-document--inline (getf meter :note) ':dim)))
            (list (terminal-span ':plain (string #\Newline))))))
