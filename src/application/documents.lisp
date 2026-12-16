(in-package #:autolith)

;;;; -- Notice Documents --

;;; A document is the notice data that the server sends for command output.
;;; Documents contain structure and meaning only. Clients choose symbols,
;;; colours, alignment, wrapping and cutting.
;;;
;;; Inline text is a string, a span from DOCUMENT-SPAN, or a list of strings and
;;; spans. The kinds of spans carry meaning: :CODE, :PATH, :COMMAND, :IDENTIFIER,
;;; :TIME, :DETAIL, :TITLE, :EMPHASIS, :HINT, :SUCCESS, :FAILURE, :WARNING,
;;; :MODEL, :EFFORT, :TOOL, :AGENT and :CHANNEL. Clients show spans of other
;;; kinds as plain text.

(-> document (list &key (:level keyword) (:subject (option keyword))) list)
(defun document (blocks &key (level ':info) subject)
  "Return notice data for the document BLOCKS at LEVEL.

LEVEL is :INFO, :SUCCESS or :ERROR. SUBJECT is an optional keyword that names
what the document describes. NIL entries of BLOCKS are left out."
  (append (list :format ':document :level level)
          (when subject
            (list :subject subject))
          (list :blocks (remove nil blocks))))

(-> document-line (t &key (:level keyword) (:subject (option keyword))) list)
(defun document-line (text &key (level ':info) subject)
  "Return notice data for one paragraph with the inline TEXT at LEVEL with an optional SUBJECT."
  (document (list (document-paragraph text)) :level level :subject subject))

(-> document-p (t) boolean)
(defun document-p (data)
  "Return true if DATA is notice data in the document format."
  (and (listp data) (eq (getf data :format) ':document)))

(-> document-span (keyword string &key (:action (option cons))) list)
(defun document-span (kind text &key action)
  "Return inline TEXT of KIND.

ACTION is an optional (:COPY STRING), (:INSERT STRING) or (:OPEN-URL STRING)."
  (append (list :kind kind :text text)
          (when action
            (list :action action))))

(-> document-heading (t) list)
(defun document-heading (text)
  "Return a heading block with the inline TEXT."
  (list :heading text))

(-> document-paragraph (t) list)
(defun document-paragraph (text)
  "Return a paragraph block with the inline TEXT."
  (list :paragraph text))

(-> document-fields (list) list)
(defun document-fields (fields)
  "Return a block of labelled values.

FIELDS is a list of (LABEL TEXT) lists, where TEXT is inline text. NIL entries
are left out."
  (list :fields (remove nil fields)))

(-> document-table (list list) list)
(defun document-table (columns rows)
  "Return a table block with the COLUMNS labels and ROWS, a list of lists of inline texts."
  (list :table :columns columns :rows rows))

(-> document-list (list) list)
(defun document-list (items)
  "Return a list block of ITEMS from DOCUMENT-ITEM. NIL entries are left out."
  (list :list (remove nil items)))

(-> document-item (t &key (:state (option keyword)) (:detail t)) list)
(defun document-item (text &key state detail)
  "Return a list item with the inline TEXT.

STATE is an optional keyword such as :DONE or :BLOCKED. DETAIL is optional
inline text."
  (append (when state
            (list :state state))
          (list :text text)
          (when detail
            (list :detail detail))))

(-> document-code (string &key (:language keyword)) list)
(defun document-code (text &key (language ':plain))
  "Return a code block with TEXT in LANGUAGE."
  (list :code :language language :text text))

(-> document-markdown (string) list)
(defun document-markdown (text)
  "Return a block with the Markdown TEXT."
  (list :markdown text))

(-> document-meter (t real real &key (:note t)) list)
(defun document-meter (label value maximum &key note)
  "Return a meter block that shows VALUE out of MAXIMUM.

LABEL and the optional NOTE are inline texts."
  (append (list :meter :label label :value value :maximum maximum)
          (when note
            (list :note note))))

(-> document-inline-parts (t) list)
(defun document-inline-parts (text)
  "Return the strings and spans of the inline TEXT as a list."
  (if (or (stringp text) (and (consp text) (keywordp (first text))))
      (list text)
      text))

(-> document-inline-text (t) string)
(defun document-inline-text (text)
  "Return the plain string of the inline TEXT."
  (format nil "~{~A~}"
          (mapcar (lambda (part)
                    (if (stringp part) part (getf part :text "")))
                  (document-inline-parts text))))

(-> document-text (list) string)
(defun document-text (document)
  "Return the plain text of DOCUMENT without layout.

Each block starts a new line. Fields become LABEL: VALUE lines. Table rows and
list items become one line each. Unknown blocks are left out."
  (format nil "~{~A~^~%~}"
          (remove nil (mapcar #'document--block-text (getf document :blocks)))))

(-> document--block-text (list) (option string))
(defun document--block-text (block)
  "Return the plain text of BLOCK, or NIL if the block type is unknown."
  (flet ((line (text)
           (document-inline-text text)))
    (case (first block)
      ((:heading :paragraph :markdown)
       (line (second block)))
      (:fields
       (format nil "~{~A~^~%~}"
               (loop for (label value) in (second block)
                     collect (format nil "~A: ~A" label (line value)))))
      (:table
       (format nil "~{~{~A~^  ~}~^~%~}"
               (cons (getf (rest block) :columns)
                     (loop for row in (getf (rest block) :rows)
                           collect (mapcar #'line row)))))
      (:list
       (format nil "~{~A~^~%~}"
               (loop for item in (second block)
                     collect (format nil "- ~@[[~(~A~)] ~]~A~@[: ~A~]"
                                     (getf item :state)
                                     (line (getf item :text ""))
                                     (and (getf item :detail) (line (getf item :detail)))))))
      (:code
       (getf (rest block) :text))
      (:meter
       (format nil "~A: ~A of ~A~@[ (~A)~]"
               (line (getf (rest block) :label))
               (getf (rest block) :value)
               (getf (rest block) :maximum)
               (and (getf (rest block) :note) (line (getf (rest block) :note))))))))
