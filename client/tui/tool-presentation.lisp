(in-package #:autolith)

;;;; -- Tool Transcript Presentation --


(defgeneric application/transcript-columns (presenter)
  (:documentation "Return the effective width of the transcript in columns."))

(defmethod application/transcript-columns ((presenter transcript-presenter))
  "Use the requested layout width or the default transcript width."
  (or *application-transcript-layout-columns* 80))

(defparameter *application-tool-output-lines* 12
  "The maximum tool output lines shown in the terminal transcript.")

(-> application/preview-rows
    (string terminal-style integer &key (:gutter (option string)))
    list)
(defun application/preview-rows (text style limit &key gutter)
  "Return up to LIMIT styled rows from TEXT, followed by an omission row."
  (when-let ((lines (application/display-lines text)))
    (let* ((visible-count (min limit (length lines)))
           (omitted       (- (length lines) visible-count)))
      (append
       (loop for line in (subseq lines 0 visible-count)
             collect (append (when gutter
                               (list (terminal-span ':dim gutter)))
                             (list (terminal-span style line))))
       (when (plusp omitted)
         (list (list (terminal-span
                      ':dim
                      (format nil "… +~D more line~:P" omitted)))))))))

(defvar *application-provider-call-presentation* nil
  "The provider function call currently being rendered as one transcript entry.")

(-> application/tool-header-at-columns ((integer 1) string) string)
(defun application/tool-header-at-columns (columns header)
  "Parenthesize call names, then sanitize and clip HEADER to COLUMNS."
  (let* ((call-header
           (if (and *application-provider-call-presentation*
                    (uiop:string-prefix-p "▸ " header))
               (format nil "▸ (~A)" (subseq header 2))
               header))
         (safe-header   (sanitize-text call-header :single-line-p t))
         (maximum-width (max 1 (1- columns))))
    (text-cell-ellipsize safe-header maximum-width)))

(-> application/tool-row-spans (transcript-presenter list) list)
(defun application/tool-row-spans (application row)
  "Indent tool ROW at APPLICATION's transcript width."
  (application/tool-row-spans-at-columns (application/transcript-columns application) row))

(-> application/tool-row-spans-at-columns ((integer 1) list) list)
(defun application/tool-row-spans-at-columns (columns row)
  "Indent tool ROW, retaining source actions through clipping and wrapping."
  (let* ((maximum-width (max 1 (1- columns)))
         (indented      (append (list (terminal-span ':plain "  ")) row))
         (action        (when (and row (every #'termdown:widget-p row))
                          (termdown:widget-action (first row))))
         (fitted        (if (<= (termdown:spans-width indented) maximum-width)
                            indented
                            (append (termdown:fit-spans indented (max 0 (1- maximum-width)))
                                    (list (terminal-span ':dim "…"))))))
    (if (and action
             (every (lambda (span) (equal action (termdown:widget-action span))) row))
        (mapcar (lambda (span)
                  (termdown:make-widget (terminal-span-style span) (terminal-span-text span) action))
                fitted)
        fitted)))

(-> application/tool-argument-row-p (list) boolean)
(defun application/tool-argument-row-p (row)
  "Return whether ROW begins a provider call's keyword/value argument table."
  (and row
       (eq (terminal-span-style (first row)) ':syntax-keyword)))

(-> application/inline-tool-call-header-at-columns
    ((integer 1) string list &key (:style terminal-style) (:detail (option string)))
    (values (option list) list))
(defun application/inline-tool-call-header-at-columns (columns header rows &key (style ':tool) detail)
  "Fold complete leading argument rows into HEADER when they fit with DETAIL.

Return the inline header spans and remaining body rows, or NIL and the original
ROWS. Wrapped arguments retain their table. Specialized body rows follow the
header without participating in compaction."
  (let* ((arguments (loop for row in rows
                          while (application/tool-argument-row-p row)
                          collect row))
         (complete-p
           (and arguments
                (every (lambda (row)
                         (and (= (length row) 3)
                              (uiop:string-prefix-p
                               ":" (terminal-span-text (first row)))
                              (string= (terminal-span-text (second row)) "  ")))
                       arguments))))
    (when (and complete-p (uiop:string-prefix-p "▸ " header))
      (let* ((spans
               (append
                (list (terminal-span
                       style
                       (format nil "▸ (~A"
                               (sanitize-text (subseq header 2) :single-line-p t))))
                (loop for row in arguments
                      append (list
                              (terminal-span ':plain " ")
                              (terminal-span
                               ':syntax-keyword
                               (string-right-trim
                                '(#\Space) (terminal-span-text (first row))))
                              (terminal-span ':plain " ")
                              (third row)))
                (list (terminal-span style ")"))
                (when detail
                  (list (terminal-span ':dim
                                       (format nil "  ~A" (sanitize-text detail :single-line-p t)))))))
             (available-width
              (max 1 (1- columns))))
        (when (<= (termdown:spans-width spans) available-width)
          (return-from application/inline-tool-call-header-at-columns
            (values spans (nthcdr (length arguments) rows))))))
    (values nil rows)))

(-> application/tool-entry-wire-p
    (string list &key (:detail (option string)) (:invocation (option string))) boolean)
(defun application/tool-entry-wire-p (header rows &key detail invocation)
  "Check the 8KiB text, 512 span and 64 row caps before retaining extra layout data."
  (let ((characters 8192)
        (spans      512)
        (row-count  64)
        (cells      4096))
    (labels ((charge (value)
               "Charge action data and text without allocating a serialized copy."
               (typecase value
                 (string
                  (decf characters (length value)))
                 (cons
                  (when (minusp (decf cells))
                    (return-from application/tool-entry-wire-p nil))
                  (charge (first value))
                  (charge (rest value)))
                 (symbol
                  (charge (symbol-name value)))
                 ((signed-byte 64)
                  (decf characters 20))
                 (t
                  (return-from application/tool-entry-wire-p nil)))
               (when (minusp characters)
                 (return-from application/tool-entry-wire-p nil))))
      (charge header)
      (charge detail)
      (charge invocation)
      (dolist (row rows)
        (when (minusp (decf row-count))
          (return-from application/tool-entry-wire-p nil))
        (dolist (span row)
          (when (minusp (decf spans))
            (return-from application/tool-entry-wire-p nil))
          (charge (terminal-span-text span))
          (when (termdown:widget-p span)
            (charge (termdown:widget-action span)))))
      t)))

(-> application/tool-entry-from-description (list (integer 1)) list)
(defun application/tool-entry-from-description (description columns)
  "Fit a tool entry's header and rows to COLUMNS."
  (let ((*application-provider-call-presentation* (getf description :provider-call-p))
        (*application-tool-call-invocation*       (getf description :invocation))
        (header                                   (getf description :header))
        (detail                                   (getf description :detail))
        (style                                    (getf description :style))
        (rows                                     (getf description :rows)))
    (multiple-value-bind (inline-header body-rows)
        (if (getf description :inline-p)
            (application/inline-tool-call-header-at-columns columns header rows :style style :detail detail)
            (values nil rows))
      (append
       (application/tool-call-header-actions
        (or inline-header
            (application/transcript-header
             (application/tool-header-at-columns columns header) detail columns :style style)))
       (loop for row in body-rows
             append (list (terminal-span ':plain (string #\Newline)))
             when row
               append (application/tool-row-spans-at-columns columns row))))))

(-> application/tool-entry
    (transcript-presenter &key (:style terminal-style) (:header string)
                  (:detail (option string)) (:rows list))
    list)
(defun application/tool-entry (application &key (style ':plain) (header "") detail rows)
  "Render a tool entry and retain its layout data when requested."
  (let* ((display-detail  (or detail (application/turn-timestamp-text application nil)))
         (provider-call-p (not (null *application-provider-call-presentation*)))
         (description     (list :version 1 :style style :header header :detail display-detail :rows rows
                                :provider-call-p provider-call-p
                                :inline-p        provider-call-p
                                :invocation      *application-tool-call-invocation*)))
    (unless (eq *application-tool-entry-description* ':inactive)
      (setf *application-tool-entry-description*
            (when (application/tool-entry-wire-p
                   header rows :detail display-detail :invocation *application-tool-call-invocation*)
              description)))
    (application/tool-entry-from-description description (application/transcript-columns application))))

(-> application/tool-call-header-actions (list) list)
(defun application/tool-call-header-actions (spans)
  "Make header SPANS insert the rendered call's local Lisp invocation when clicked.

Without a bound *APPLICATION-TOOL-CALL-INVOCATION* the spans are unchanged."
  (if *application-tool-call-invocation*
      (let ((action (list ':insert *application-tool-call-invocation*)))
        (mapcar (lambda (span)
                  (termdown:make-widget (terminal-span-style span)
                                        (terminal-span-text span)
                                        action))
                spans))
      spans))

(-> application/tool-field-rows (transcript-presenter list) list)
(defun application/tool-field-rows (application fields)
  "Return aligned FIELDS at APPLICATION's transcript width."
  (application/tool-field-rows-at-columns (application/transcript-columns application) fields))

(-> application/tool-field-rows-at-columns ((integer 1) list) list)
(defun application/tool-field-rows-at-columns (columns fields)
  "Return aligned, wrapped rows for tool detail FIELDS.

Each field is a plist containing :LABEL, :VALUE, and an optional :STYLE."
  (let* ((safe-fields
           (loop for field in fields
                 collect (list :label
                               (let ((label (sanitize-text
                                             (or (getf field :label) "")
                                             :single-line-p t)))
                                 (if *application-provider-call-presentation*
                                     (application/lisp-key-token label)
                                     label))
                               :value
                               (sanitize-text (or (getf field :value) "")
                                              :single-line-p t)
                               :style (or (getf field :style) ':plain))))
         (available-width
           (max 0
                 (- columns 3)))
         (column-widths
           (termdown:column-widths
            (loop for field in safe-fields
                  collect (list (getf field :label) (getf field :value)))
            available-width
            :gap-width      2
            :minimum-widths '(1 4)))
         (label-width (or (first column-widths) 0))
         (value-width (or (second column-widths) 0)))
    (loop for field in safe-fields
          append
          (let ((value-rows
                  (if (plusp value-width)
                      (or (wrap-text (getf field :value) value-width)
                          (list ""))
                      (list ""))))
            (loop for value-row in value-rows
                  for first-p = t then nil
                  collect
                  (append
                   (list (terminal-span
                          (if *application-provider-call-presentation* ':syntax-keyword ':dim)
                          (termdown:fit-text
                           (if first-p (getf field :label) "")
                           label-width)))
                   (when (plusp value-width)
                     (list (terminal-span ':plain "  ")
                           (terminal-span (getf field :style)
                                          value-row)))))))))

(-> application/tool-section-row (string) list)
(defun application/tool-section-row (label)
  "Return one dim tool transcript section heading row."
  (list (terminal-span ':dim label)))

(defparameter *application-tool-structure-items* 12
  "The maximum nested fields or items shown for one generic tool value.")

(defparameter *application-tool-structure-depth* 4
  "The maximum nesting depth expanded for one untrusted structured tool value.")

(defparameter *application-tool-structure-budget* nil
  "Dynamically bound remaining value count for one structured result preview.")

(-> application/presentation-value (t) string)
(defun application/presentation-value (value)
  "Return a concise readable presentation of one JSON VALUE without JSON syntax."
  (cond
    ((stringp value)
     value)
    ((json-object-p value)
     (format nil "~:D field~:P" (hash-table-count value)))
    ((and (vectorp value) (not (stringp value)))
     (format nil "~:D item~:P" (length value)))
    ((eq value t)
     "true")
    ((json-false-p value)
     "false")
    ((null value)
     "null")
    (t
     (bounded-string value :limit 500))))

(-> application/structured-value-style (string t) keyword)
(defun application/structured-value-style (label value)
  "Return semantic state and diagnostic severity styling for a structured field."
  (let* ((separator (position #\. label :from-end t))
         (field     (subseq label (if separator (1+ separator) 0))))
    (cond
      ((member field '("error" "condition-report") :test #'string-equal)
       (if value ':failure ':dim))
      ((and (string-equal field "severity") (integerp value))
       (case value
         (1
          ':failure)
         (2
          ':notice)
         (3
          ':hint)
         (4
          ':dim)
         (otherwise
          ':code)))
      ((and (member field '("status" "state" "outcome" "classification") :test #'string-equal)
            (or (stringp value) (keywordp value)))
       (let ((state (string-downcase (string value))))
         (cond
           ((member state '("failed" "failure" "error" "exhausted") :test #'string=)
            ':failure)
           ((member state '("cancelled" "canceled" "aborted" "blocked" "paused" "running"
                            "queued" "pending" "active" "abandoned" "live-owned-detached"
                            "dead-needing-decision" "reconstructible-checkpoint"
                            "safe-restartable-specification")
                    :test #'string=)
            ':notice)
           ((member state '("completed" "success" "succeeded" "verified" "passed" "accepted")
                    :test #'string=)
            ':success)
           (t
            ':code))))
      (t
       ':code))))

(-> application/structured-value-rows
    (transcript-presenter string t &key (:depth integer))
    list)
(defun application/structured-value-rows
    (application label value &key (depth *application-tool-structure-depth*))
  "Return bounded readable rows for LABEL and nested JSON VALUE.

Objects and arrays are expanded recursively so unregistered and dynamic tools
never fall back to raw JSON argument syntax.  DEPTH bounds untrusted nesting."
  (when *application-tool-structure-budget*
    (when (minusp (decf *application-tool-structure-budget*))
      (return-from application/structured-value-rows nil)))
  (cond
    ((json-object-p value)
     (if (plusp depth)
         (application/structured-object-rows application value
                                              :prefix label
                                              :depth  (1- depth))
         (application/tool-field-rows
          application
          (list (list :label label :value "(nested object)" :style ':dim)))))
    ((and (vectorp value) (not (stringp value)))
     (if (not (plusp depth))
         (application/tool-field-rows
          application
          (list (list :label label
                      :value (format nil "~:D nested item~:P" (length value))
                      :style ':dim)))
         (let* ((visible-count (min *application-tool-structure-items*
                                    (length value)))
                (omitted       (- (length value) visible-count)))
           (if (zerop (length value))
               (application/tool-field-rows
                application
                (list (list :label label :value "(no items)" :style ':dim)))
               (append
                (loop for index below visible-count
                      append (application/structured-value-rows
                              application
                              (format nil "~A[~D]" label (1+ index))
                              (aref value index)
                              :depth (1- depth)))
                (when (plusp omitted)
                  (list
                   (list (terminal-span
                          ':dim
                          (format nil "… +~D more item~:P" omitted))))))))))
    ((and (stringp value) (find #\Newline value))
     (append
      (list (application/tool-section-row label))
      (application/preview-rows (bounded-string value :limit 2000)
                                (application/structured-value-style label value)
                                *application-tool-call-lines* :gutter "│ ")))
    (t
     (application/tool-field-rows
      application
      (list (list :label label
                  :value (if (stringp value)
                             (bounded-string value :limit 500)
                             (application/presentation-value value))
                  :style (application/structured-value-style label value)))))))

(-> application/structured-key-less-p (string string) boolean)
(defun application/structured-key-less-p (left right)
  "Order identities and semantic states before potentially lengthy payloads."
  (let* ((priority   '("truncated" "server" "id" "name" "state" "status" "severity" "error"
                       "objective" "message" "summary" "evidence" "gates" "criteria"))
         (left-rank  (or (position left priority :test #'string=) 100))
         (right-rank (or (position right priority :test #'string=) 100)))
    (if (= left-rank right-rank)
        (not (null (string< left right)))
        (< left-rank right-rank))))

(-> application/structured-object-rows
    (transcript-presenter json-object &key (:prefix (option string))
                                  (:excluded-keys list) (:depth integer))
    list)
(defun application/structured-object-rows
    (application object &key prefix excluded-keys
                              (depth *application-tool-structure-depth*))
  "Return bounded recursively formatted OBJECT fields under optional PREFIX.

EXCLUDED-KEYS are omitted by exact name, allowing callers to present a
structural discriminator as a readable heading instead."
  (let* ((keys
           (sort
            (loop for key being the hash-keys of object
                  unless (member key excluded-keys :test #'string=)
                    collect key)
            #'application/structured-key-less-p))
         (visible-count (min *application-tool-structure-items* (length keys)))
         (omitted       (- (length keys) visible-count)))
    (append
     (loop for key in (subseq keys 0 visible-count)
           append (application/structured-value-rows
                   application
                   (if prefix
                       (format nil "~A.~A" prefix key)
                       key)
                   (json-get object key)
                   :depth depth))
     (when (plusp omitted)
       (list
        (list (terminal-span
               ':dim
               (format nil "… +~D more field~:P" omitted))))))))

(-> application/argument-fields
    (json-object &key (:excluded-keys list))
    list)
(defun application/argument-fields (arguments &key excluded-keys)
  "Flatten bounded ARGUMENTS into aligned fields, quoting string literals."
  (labels ((field (label value &key (literal-p t))
             "Return one bounded scalar or summary field."
             (let ((text (bounded-string (application/presentation-value value) :limit 2000)))
               (list (list :label label
                           :value (if (and literal-p (stringp value))
                                      (prin1-to-string text)
                                      text)
                           :style (if (string= label "restart")
                                      ':notice
                                      (application/structured-value-style label value))))))

           (expand-value (label value depth)
             "Expand VALUE beneath LABEL within the nesting and item limits."
             (cond
               ((json-object-p value)
                (if (and (plusp depth) (plusp (hash-table-count value)))
                    (expand-object value label (1- depth))
                    (field label value)))
               ((and (vectorp value) (not (stringp value)))
                (if (and (plusp depth) (plusp (length value)))
                    (append
                     (loop for index below (min (length value)
                                                *application-tool-structure-items*)
                           append (expand-value
                                   (format nil "~A[~D]" label (1+ index))
                                   (aref value index) (1- depth)))
                     (when (> (length value) *application-tool-structure-items*)
                       (field label (format nil "… +~D more items"
                                            (- (length value)
                                               *application-tool-structure-items*))
                               :literal-p nil)))
                    (field label value)))
               (t
                (field label value))))

           (expand-object (object prefix depth)
             "Expand OBJECT's fields in stable presentation order."
             (let* ((keys  (sort (loop for key being the hash-keys of object
                                      unless (and (null prefix)
                                                  (member key excluded-keys
                                                          :test #'string=))
                                        collect key)
                                #'application/structured-key-less-p))
                    (count (min (length keys) *application-tool-structure-items*)))
               (append
                (loop for key in (subseq keys 0 count)
                      append (expand-value (if prefix
                                               (format nil "~A.~A" prefix key)
                                               key)
                                           (gethash key object) depth))
                (when (> (length keys) count)
                  (field (or prefix "arguments")
                         (format nil "… +~D more fields" (- (length keys) count))
                         :literal-p nil))))))
    (expand-object arguments nil *application-tool-structure-depth*)))

(-> application/generic-argument-rows
    (transcript-presenter (option json-object) &key (:excluded-keys list))
    list)
(defun application/generic-argument-rows (application arguments &key excluded-keys)
  "Return aligned argument fields followed immediately by multiline previews."
  (application/argument-field-rows
   (application/transcript-columns application)
   (when arguments (application/argument-fields arguments :excluded-keys excluded-keys))))

(-> application/argument-field-rows ((integer 1) list) list)
(defun application/argument-field-rows (columns fields)
  "Lay out decoded argument FIELDS at COLUMNS, preserving multiline previews."
  (let ((multiline (remove-if-not
                    (lambda (field) (find #\Newline (getf field :value))) fields)))
    (append
     (application/tool-field-rows-at-columns
      columns (remove-if (lambda (field) (member field multiline)) fields))
     (loop for field in multiline
           append (cons
                   (application/tool-section-row
                    (application/lisp-key-token
                     (sanitize-text (getf field :label) :single-line-p t)))
                   (application/preview-rows
                    (getf field :value) (getf field :style)
                    *application-tool-call-lines* :gutter "│ "))))))

(-> application/restart-value-rows ((option json-object)) list)
(defun application/restart-value-rows (arguments)
  "Return a source rail for an explicitly supplied restart value."
  (let ((value (and arguments (json-get arguments "restart-value"))))
    (when (non-empty-string-p value)
      (cons (application/tool-section-row ":restart-value")
            (application/source-preview-rows
             value
             :language              *application-common-lisp-language*
             :rainbow-parentheses-p t
             :limit                 *application-tool-call-lines*)))))

(-> application/generic-tool-call-entry
    (transcript-presenter list &key (:name (option string)) (:arguments (option json-object))
                                  (:detail (option string)))
    list)
(defun application/generic-tool-call-entry
    (application call &key (name (getf call :name))
                           (arguments (getf call :arguments))
                           detail)
  "Render CALL with the given NAME and decoded ARGUMENTS."
  (application/tool-entry
   application
   :style  ':tool
   :header (format nil "▸ ~A" name)
   :detail detail
   :rows   (application/generic-argument-rows application arguments)))

(defmethod application-tool-call-entry :around
    ((layout t) (application transcript-presenter) (call list))
  "Use Lisp keyword labels for CALL's argument fields, without changing results."
  (declare (ignore layout application))
  (let ((*application-provider-call-presentation* call))
    (call-next-method)))

(defmethod application-tool-call-entry
    ((layout t) (application transcript-presenter) (call list))
  "Present CALL using the generic readable argument layout."
  (declare (ignore layout))
  (application/generic-tool-call-entry application call))

(defmethod application-tool-call-entry
    ((layout (eql ':papercut-report)) (application transcript-presenter) (call list))
  "Present papercut.report's title without duplicating its complete body."
  (declare (ignore layout))
  (let* ((arguments (getf call :arguments))
         (title     (and arguments (json-get arguments "title"))))
    (application/tool-entry
     application
     :style  ':tool
     :header "▸ papercut.report"
     :rows   (when title
               (application/tool-field-rows
                application (list (list :label "title" :value (prin1-to-string title) :style ':strong)))))))


;;; Tool call specializations

(-> application/lisp-input-description (transcript-presenter list string) list)
(defun application/lisp-input-description (application call argument-name)
  "Retain CALL's decoded display data without rendering its expanded source."
  (application/transcript-source-value
   (list ':source-input call argument-name *application-tool-call-invocation*)
   (lambda ()
     (let* ((arguments     (getf call :arguments))
            (value         (and arguments (json-get arguments argument-name)))
            (restart-value (and arguments (json-get arguments "restart-value")))
            (tool-name     (getf call :name)))
        (list :version 1 :header (format nil "▸ ~A" tool-name)
              :sources        (if (and (vectorp value) (not (stringp value)) (every #'stringp value))
                                  (coerce value 'list)
                                  (list (application/presentation-value (or value ""))))
              :fields         (when arguments
                                (application/argument-fields arguments :excluded-keys (list argument-name "restart-value")))
              :restart-value  (and (stringp restart-value) restart-value)
              :input-key      (application/tool-outcome-key ':call (getf call :call-id))
              :invocation     *application-tool-call-invocation*
              :detail         (application/turn-timestamp-text application nil)
              :line-limit     *application-tool-call-lines*
              :lisp-columns   *application-lisp-input-columns*
              :align-values-p (equal tool-name "lisp.eval"))))))

(-> application/wrap-source-row ((integer 1) list) list)
(defun application/wrap-source-row (columns row)
  "Fold a highlighted source ROW behind its rail, at grapheme boundaries."
  (let* ((rail  (first row))
         (spans (rest row))
         (width (- columns 1 2 (termdown:spans-width (list rail)))))
    (unless (and (plusp width) (> (termdown:spans-width spans) width))
      (return-from application/wrap-source-row (list row)))
    (let ((text        (format nil "~{~A~}" (mapcar #'terminal-span-text spans)))
          (span-offset 0)
          (consumed    0)
          (used        0)
          (rows        nil))
      (flet ((take-through (end)
               "Consume the next styled range up to the character offset END."
               (loop while (< consumed end)
                     for span = (first spans)
                     for label = (terminal-span-text span)
                     for count = (min (- end consumed) (- (length label) span-offset))
                     when (plusp count)
                       collect (terminal-span (terminal-span-style span)
                                              (subseq label span-offset (+ span-offset count)))
                     do (incf consumed count)
                        (incf span-offset count)
                        (when (= span-offset (length label))
                          (pop spans)
                          (setf span-offset 0)))))
        (loop for start = 0 then end
              while (< start (length text))
              for end = (clinedi:grapheme-next-boundary text start)
              for cells = (clinedi:grapheme-cell-width text start end)
              do (when (> (+ used cells) width)
                   (when (< consumed start)
                     (push (cons rail (take-through start)) rows))
                   (setf used 0))
                 (cond
                   ((> cells width)
                    (take-through end)
                    (push (list rail (terminal-span ':dim "…")) rows))
                   (t
                    (incf used cells))))
        (when (< consumed (length text))
          (push (cons rail (take-through (length text))) rows)))
      (nreverse rows))))

(-> application/expanded-lisp-source (string (integer 1) boolean) string)
(defun application/expanded-lisp-source (text width align-values-p)
  "Return the expanded display of TEXT at WIDTH. Preserve existing line breaks."
  (let ((multiline-p (find-if (lambda (character) (find character '(#\Newline #\Return))) text)))
    (if (and multiline-p (not align-values-p))
        text
        (application/transcript-source-value
         (list ':formatted-lisp text (unless multiline-p width) align-values-p)
         (lambda ()
           (let ((layout (if multiline-p text (clinedi:lisp-source-layout text width))))
             (if align-values-p (lisp-layout:format-source layout) layout)))))))

(-> application/source-input-entry (list (integer 1) &key (:expanded-p boolean)) list)
(defun application/source-input-entry (description columns &key expanded-p)
  "Lay out source display DESCRIPTION locally; its strings are never read or evaluated."
  (let* ((*application-provider-call-presentation* t)
         (*application-tool-call-invocation*       (getf description :invocation))
         (*application-tool-call-lines*            (getf description :line-limit))
         (header                                   (getf description :header))
         (input-key                                (getf description :input-key))
         (source
           (format nil "~{~A~^~%~}"
                   (loop for text in (getf description :sources)
                          collect (if expanded-p
                                      (application/expanded-lisp-source
                                       text (min (getf description :lisp-columns) (max 1 (- columns 5)))
                                       (eq t (getf description :align-values-p)))
                                      text))))
         (source-rows
           (application/source-preview-rows
            source :language *application-common-lisp-language* :rainbow-parentheses-p t
            :limit (if expanded-p (1+ (count #\Newline source)) *application-tool-call-lines*)))
         (display-rows                             (if expanded-p
                                                       (loop for row in source-rows append (application/wrap-source-row columns row))
                                                       source-rows))
         (rows
           (append
            (application/argument-field-rows columns (getf description :fields))
            (if input-key
                 (loop for row in display-rows
                      collect (loop for span in row
                                    collect (termdown:make-widget
                                             (terminal-span-style span) (terminal-span-text span)
                                             (list ':toggle-tool-input input-key))))
                 display-rows)
            (let ((restart-rows (application/restart-value-rows (json-object "restart-value" (getf description :restart-value)))))
              (if (and expanded-p restart-rows)
                  (cons (first restart-rows)
                        (loop for row in (rest restart-rows) append (application/wrap-source-row columns row)))
                  restart-rows)))))
    (multiple-value-bind (inline-header body-rows)
        (application/inline-tool-call-header-at-columns columns header rows)
      (append
       (application/tool-call-header-actions
        (or inline-header
            (application/transcript-header
             (application/tool-header-at-columns columns header) (getf description :detail) columns :style ':tool)))
       (loop for row in body-rows
             append (list (terminal-span ':plain (string #\Newline)))
             when row
               append (application/tool-row-spans-at-columns columns row))))))

(-> application/lisp-call-entry (transcript-presenter list string) list)
(defun application/lisp-call-entry (application call argument-name)
  "Return syntax-highlighted Lisp input that a click expands in the fullscreen transcript."
  (application/source-input-entry
   (application/lisp-input-description application call argument-name)
   (application/transcript-columns application) :expanded-p *application-tool-input-expanded-p*))

;; Codex PlanUpdateCell reference: 5c19155cbd93bfa099016e7487259f61669823ff.
(-> application/plan-update-text (t) (option string))
(defun application/plan-update-text (value)
  "Return VALUE as sanitized non-empty single-line plan text."
  (when (stringp value)
    (let ((text
            (sanitize-text
             (string-trim *line-whitespace* value)
             :single-line-p t)))
      (and (plusp (length text)) text))))

(-> application/plan-update-wrapped-rows
    (transcript-presenter string
                 &key (:style terminal-style)
                      (:initial-prefix list)
                      (:continuation-prefix list))
    list)
(defun application/plan-update-wrapped-rows
    (application text &key style initial-prefix continuation-prefix)
  "Return styled wrapped plan TEXT rows after the supplied prefix spans."
  (let* ((columns
           (application/transcript-columns application))
         (prefix-width
           (max (termdown:spans-width initial-prefix)
                (termdown:spans-width continuation-prefix)))
         (text-width (max 1 (- columns 3 prefix-width)))
         (lines      (or (wrap-text text text-width) (list ""))))
    (loop for line in lines
          for first-p = t then nil
          collect
          (append (if first-p initial-prefix continuation-prefix)
                  (list (terminal-span style line))))))

(-> application/plan-update-step-rows
    (transcript-presenter json-object boolean)
    list)
(defun application/plan-update-step-rows (application step first-content-p)
  "Return wrapped rows for one plan STEP with its visible status marker."
  (let* ((text
           (application/plan-update-text
            (or (json-get step "step") (json-get step "text"))))
         (status              (plan/status (json-get step "status")))
         (valid-p             (and text status))
         (marker
           (if valid-p
               (if (eq status ':done) "✔ " "□ ")
               "? "))
         (style
           (if valid-p
               (if (eq status ':doing) ':plan-active ':dim)
               ':failure))
         (initial-prefix
           (list (terminal-span ':dim (if first-content-p "└ " "  "))
                 (terminal-span style marker)))
         (continuation-prefix (list (terminal-span ':plain "    "))))
    (application/plan-update-wrapped-rows
     application
     (or text "invalid plan step")
     :style               style
     :initial-prefix      initial-prefix
     :continuation-prefix continuation-prefix)))

(-> application/plan-update-rows
    (transcript-presenter (option json-object))
    list)
(defun application/plan-update-rows (application arguments)
  "Return Codex-style explanation and checklist rows from plan ARGUMENTS."
  (block nil
    (unless arguments
      (return
        (list (list (terminal-span ':dim "└ ")
                    (terminal-span ':hint "arguments unavailable")))))
    (let* ((explanation
             (application/plan-update-text
              (json-get arguments "explanation")))
           (steps     (json-get arguments "steps"))
           (rows      nil)
           (content-p nil))
      (when explanation
        (setf rows
              (application/plan-update-wrapped-rows
               application explanation
               :style               ':hint
               :initial-prefix      (list (terminal-span ':dim "└ "))
               :continuation-prefix (list (terminal-span ':plain "  ")))
              content-p t))
      (unless (and (vectorp steps) (not (stringp steps)))
        (return
          (nconc rows
                 (list
                  (list (terminal-span ':dim (if content-p "  " "└ "))
                        (terminal-span ':hint "steps unavailable"))))))
      (if (zerop (length steps))
          (nconc rows
                 (list
                  (list (terminal-span ':dim (if content-p "  " "└ "))
                        (terminal-span ':hint "(no steps provided)"))))
          (let ((visible-count (min (length steps) *plan-maximum-steps*)))
            (loop for index below visible-count
                  for step = (aref steps index)
                  do (setf rows
                           (nconc
                            rows
                            (if (json-object-p step)
                                (application/plan-update-step-rows
                                 application step (not content-p))
                                (list
                                 (list
                                  (terminal-span
                                   ':dim (if content-p "  " "└ "))
                                  (terminal-span ':failure "? invalid plan step")))))
                           content-p t))
            (let ((omitted (- (length steps) visible-count)))
              (when (plusp omitted)
                (setf rows
                      (nconc
                       rows
                       (list
                        (list
                         (terminal-span ':dim "  ")
                         (terminal-span
                          ':dim
                          (format nil "… +~D more step~:P" omitted))))))))
            rows)))))

(defmethod application-tool-call-entry
    ((layout (eql ':plan-update)) (application transcript-presenter) (call list))
  "Present plan.update as a wrapped checklist."
  (declare (ignore layout))
  (let ((rows (application/plan-update-rows application (getf call :arguments))))
    (application/tool-entry
     application
     :style  ':tool
     :header "▸ plan.update"
     :rows   (append
              (list (list (terminal-span ':dim "• ")
                          (terminal-span ':strong "updated plan")))
              rows))))

(-> application/task-run-summary-text (string) string)
(defun application/task-run-summary-text (text)
  "Return TEXT as one sanitized whitespace-normalized summary line."
  (serapeum:trim-whitespace
   (serapeum:collapse-whitespace (sanitize-text text :single-line-p t))))

(-> application/fit-ellipsized (string integer) string)
(defun application/fit-ellipsized (text width)
  "Clip TEXT to WIDTH terminal cells with an ellipsis, then pad it."
  (let* ((width   (max 0 width))
         (safe    (sanitize-text text :single-line-p t))
         (visible (text-cell-ellipsize safe width)))
    (termdown:fit-text visible width)))

(-> application/task-run-compact-context-row
    (transcript-presenter string)
    list)
(defun application/task-run-compact-context-row (application context)
  "Return one indented compact preview row for item-specific CONTEXT."
  (let* ((prefix "    context  ")
         (columns
           (application/transcript-columns application))
         (width  (max 0 (- columns 3 (text-cell-width prefix)))))
    (list
     (terminal-span ':dim prefix)
     (terminal-span
      ':plain
      (application/fit-ellipsized
       (application/task-run-summary-text context)
       width)))))

(-> application/task-run-rows (transcript-presenter json-object) list)
(defun application/task-run-rows (application arguments)
  "Show one child name, message, and optional context."
  (handler-case
      (let ((item (task-normalize-arguments arguments)))
        (append (list (list (terminal-span ':agent-name (or (getf item :name) "(unnamed)"))
                            (terminal-span ':plain "  ")
                            (terminal-span ':plain (application/task-run-summary-text (getf item :task)))))
                (when (getf item :context)
                  (list (application/task-run-compact-context-row application (getf item :context))))))
    (tool-error (condition)
      (list (application/tool-section-row
             (format nil "invalid task request: ~A" condition))))))

(defmethod application-tool-call-entry
    ((layout (eql ':child-spawn)) (application transcript-presenter) (call list))
  "Present child.spawn children as structured assignment previews."
  (declare (ignore layout))
  (let ((arguments (getf call :arguments)))
    (application/tool-entry
     application
     :style  ':tool
     :header "▸ child.spawn"
     :rows   (if arguments
                 (application/task-run-rows application arguments)
                 (list
                  (application/tool-section-row
                   "arguments unavailable"))))))

(-> application/resource-failure-spans (string) list)
(defun application/resource-failure-spans (text)
  "Color failure TEXT red, preserving neutral numbers and revision identifiers."
  (let ((spans nil)
        (start 0)
        (index 0)
        (size  (length text)))
    (loop while (< index size)
          for end = (cond
                      ((digit-char-p (char text index))
                       (or (position-if-not #'digit-char-p text :start index) size))
                      ((and (char= (char text index) #\R)
                            (<= (+ index 17) size)
                            (every (lambda (character) (digit-char-p character 16))
                                   (subseq text (1+ index) (+ index 17))))
                       (+ index 17)))
          do (if end
                 (progn
                   (when (< start index)
                     (push (terminal-span ':failure (subseq text start index)) spans))
                   (push (terminal-span ':plain (subseq text index end)) spans)
                   (setf start end index end))
                 (incf index)))
    (when (< start size)
      (push (terminal-span ':failure (subseq text start)) spans))
    (nreverse spans)))

(-> application/resource-edit-failure-entry (list keyword list) list)
(defun application/resource-edit-failure-entry (entry state body)
  "Insert the failed outcome beneath each operation heading, ahead of its diff."
  (let ((found-p nil))
    (let ((updated
            (loop for span in entry
                  for text = (terminal-span-text span)
                  append (if (and (eq (terminal-span-style span) ':dim)
                                  (uiop:string-prefix-p "operation " text))
                             (progn
                               (setf found-p t)
                               (append (application/resource-failure-spans text) body))
                             (list span)))))
      (terminal-ui-fullscreen/record-entry updated state (unless found-p body)))))

(-> application/resource-operation-heading (json-object integer) string)
(defun application/resource-operation-heading (operation index)
  "Return a readable verb phrase for resource edit OPERATION at INDEX."
  (let ((name       (json-get operation "op"))
        (start      (json-get operation "start-line"))
        (end        (json-get operation "end-line"))
        (anchor     (json-get operation "line"))
        (identifier (json-get operation "id")))
    (flet ((lines (verb)
             "Return VERB with the operation's line range when it names one."
             (if (and (integerp start) (integerp end))
                 (format nil "~A lines ~D-~D" verb start end)
                 (format nil "~A lines" verb)))

           (anchored (phrase)
             "Return PHRASE with the operation's anchor line when it names one."
             (format nil "~A line~@[ ~D~]" phrase (and (integerp anchor) anchor)))

           (item (phrase)
             "Return PHRASE with the operation's item identifier when it names one."
             (format nil "~A~@[ ~A~]" phrase (and (non-empty-string-p identifier) identifier))))
      (format nil "operation ~D · ~A"
              index
              (case (resource-edit-kind name)
                (:replace-lines
                 (lines "replace"))
                (:delete-lines
                 (lines "delete"))
                (:insert-before
                 (anchored "insert before"))
                (:insert-after
                 (anchored "insert after"))
                (:replace-empty
                 "replace empty file")
                (:agenda-add
                 "add agenda item")
                (:agenda-update
                 (item "update agenda item"))
                (:agenda-remove
                 (item "remove agenda item"))
                (:fact-assert
                 "assert fact")
                (:fact-replace
                 "replace fact")
                (:fact-retract
                 "retract fact")
                (:papercut-close
                 "close papercut")
                (otherwise
                 (if (non-empty-string-p name)
                     name
                     "invalid operation")))))))

(-> application/file-resource-path (string) (option string))
(defun application/file-resource-path (uri)
  "Return the decoded path from a workspace or scratchpad resource URI, or NIL."
  (dolist (prefix '("workspace:" "scratchpad:"))
    (when (and (uiop:string-prefix-p prefix uri)
               (> (length uri) (length prefix)))
      (return-from application/file-resource-path
        (handler-case
            (resource-uri-decode uri (subseq uri (length prefix)))
          (error ()
            nil)))))
  nil)

(-> application/text-operation-change-rows (json-object &key (:path string) (:edit list)) (option list))
(defun application/text-operation-change-rows (operation &key path edit)
  "Return the source change rows for the text edit OPERATION on the file PATH.

EDIT contains the replaced lines and the resolved line numbers. If EDIT is NIL,
use the line numbers in OPERATION."
  (let* ((kind        (resource-edit-kind (json-get operation "op")))
         (start       (json-get operation "start-line"))
         (end         (json-get operation "end-line"))
         (line        (json-get operation "line"))
         (content     (json-get operation "content"))
         (old-lines   (getf edit :lines))
         (added-start (cond
                        (edit
                         (getf edit :added-start))
                        ((and (eq kind ':insert-after) (integerp line))
                         (1+ line))
                        ((integerp line)
                         line)
                        ((integerp start)
                         start))))
    (cond
      (old-lines
       (change-viewer-render
        ;; A final newline keeps an empty last line.
        :removed-content    (format nil "~{~A~^~%~}~:[~;~%~]" old-lines (string= (lastcar old-lines) ""))
        :added-content      (or content "")
        :removed-start-line (getf edit :start)
        :added-start-line   added-start
        :source-path        path))
      ((and (member kind '(:replace-lines :delete-lines))
            (integerp start)
            (integerp end)
            (plusp start)
            (<= start end)
            (or (eq kind ':delete-lines) (stringp content)))
       (let* ((new-text    (if (eq kind ':replace-lines) content ""))
              (added-start (or added-start 1))
              ;; A final LF terminates the last line without adding another line.
              (added-end   (+ added-start
                              (count #\Newline new-text :end (max 0 (1- (length new-text))))))
              (width       (length (princ-to-string (max end added-end))))
              (message
                (format nil "observed line~P ~D~:[~;-~D~] unavailable"
                        (1+ (- end start)) start (< start end) end)))
         (append
          (list
           (render-line-row
            ':removed
            message
            start
            :width         width
            :content-spans (list (terminal-span ':dim message))
            :span-function #'syntax/terminal-span))
          (when (eq kind ':replace-lines)
            (change-viewer-render
             :added-content      new-text
             ;; The absent side contributes the last removed line to the gutter width.
             :removed-start-line end
             :added-start-line   added-start
             :source-path        path)))))
      ((and (member kind '(:insert-before :insert-after :replace-empty))
            (stringp content))
       (change-viewer-render
        :added-content    content
        :added-start-line added-start
        :source-path      path)))))

(-> application/resource-operation-rows
    (transcript-presenter t &key (:change-rows-function (option function)))
    list)
(defun application/resource-operation-rows
    (application operations &key change-rows-function)
  "Return readable operation headings and optional shared change views."
  (cond
    ((not (and (vectorp operations) (not (stringp operations))))
     (list (application/tool-section-row "operations unavailable")))
    ((zerop (length operations))
     (list (application/tool-section-row "no operations")))
    (t
     (let* ((visible-count (min *application-tool-structure-items*
                                (length operations)))
            (omitted       (- (length operations) visible-count)))
       (append
        (loop for index below visible-count
              for operation = (aref operations index)
              for first-p = t then nil
              append
              (append
               (unless first-p (list nil))
               (if (json-object-p operation)
                   (let ((change-rows
                           (and change-rows-function
                                (funcall change-rows-function operation index))))
                     (append
                      (list (application/tool-section-row
                             (application/resource-operation-heading
                              operation
                              (1+ index))))
                      (or change-rows
                          (application/generic-argument-rows
                           application operation :excluded-keys '("op")))))
                   (application/structured-value-rows
                    application
                    (format nil "operation ~D" (1+ index))
                    operation))))
        (when (plusp omitted)
          (list nil
                (list (terminal-span
                       ':dim
                       (format nil "… +~D more operation~:P" omitted))))))))))

(-> application/edit-diff-rows (t) list)
(defun application/edit-diff-rows (diff)
  "Return terminal rows for a recognized external DIFF or NIL for the built-in layout."
  (let ((styles '((:plain :plain) (:dim :dim) (:strong :strong)
                  (:add :diff-add) (:remove :diff-remove)
                  (:add-highlight :diff-add-highlight) (:remove-highlight :diff-remove-highlight))))
    (when (and (listp diff) (some #'consp diff))
      (loop for row in diff
            unless (listp row) do (return nil)
            collect (loop for span in row
                          for style = (and (consp span) (second (assoc (first span) styles)))
                          unless (and style (consp (rest span)) (stringp (second span)) (null (cddr span)))
                            do (return-from application/edit-diff-rows nil)
                          collect (terminal-span style (second span)))))))

(defmethod application-tool-call-entry
    ((layout (eql ':resource-edit)) (application transcript-presenter) (call list))
  "Present the edit operations. Show the changed lines of text files."
  (declare (ignore layout))
  (let* ((arguments    (getf call :arguments))
         (uri          (and arguments (json-get arguments "uri")))
         (path         (and (stringp uri) (application/file-resource-path (resource-tool-identity uri))))
         (edited-lines (getf call :edited-lines)))
    (application/tool-entry
     application
     :style  ':tool
     :header "▸ resource.edit"
     :rows   (append
              (application/generic-argument-rows
               application arguments :excluded-keys '("operations"))
              (list nil)
              (or (application/edit-diff-rows (getf call :edit-diff))
                  (application/resource-operation-rows
                   application (and arguments (json-get arguments "operations"))
                   :change-rows-function
                   (when path
                     (lambda (operation index)
                       (application/text-operation-change-rows
                        operation :path path :edit (nth index edited-lines))))))))))

(defmethod application-tool-call-entry
    ((layout (eql ':shell-run)) (application transcript-presenter) (call list))
  "Present shell.run arguments immediately above the shell source rail."
  (declare (ignore layout))
  (let* ((arguments (getf call :arguments))
         (command   (or (and arguments (json-get arguments "command")) "")))
    (application/tool-entry
     application
     :style  ':tool
     :header "▸ shell.run"
     :rows   (append
              (application/generic-argument-rows
               application arguments :excluded-keys '("command"))
              (application/source-preview-rows command
                                                :language *application-shell-language*
                                                :prompt   "$ ")))))

(defmethod application-tool-call-entry
    ((layout (eql ':lisp-input)) (application transcript-presenter) (call list))
  "Present the call's Lisp source as bounded, highlighted source and its other arguments above it."
  (application/lisp-call-entry application call (tool-layout (getf call :name) ':source-argument)))

;;; Tool result layout

(-> application/tool-result-success-p (list) boolean)
(defun application/tool-result-success-p (record)
  "Return true when tool result RECORD has successful status."
  (eq (getf (rest record) :status) ':ok))

(-> application/tool-result-timing (list) (option string))
(defun application/tool-result-timing (record)
  "Return RECORD's CPU and real duration as a concise detail string."
  (let ((cpu  (getf (rest record) :cpu-microseconds))
        (real (getf (rest record) :real-microseconds)))
    (when (and (typep cpu '(integer 0))
               (typep real '(integer 0)))
      (format nil "cpu ~,3Fs · real ~,3Fs"
              (/ cpu 1000000.0d0)
              (/ real 1000000.0d0)))))

(-> application/tool-result-entry
    (transcript-presenter list &key (:detail (option string)) (:rows list) (:success-p boolean)) list)
(defun application/tool-result-entry
    (application record &key detail rows (success-p (application/tool-result-success-p record)))
  "Return RECORD's status header with optional DETAIL and styled ROWS."
  (let* ((tool-name (getf (rest record) :tool))
         (timing    (application/tool-result-timing record))
         (complete-detail
           (cond
             ((and detail timing)
              (format nil "~A · ~A" detail timing))
             (detail
              detail)
             (timing
              timing))))
    (application/tool-entry
     application
     :style  (cond ((eq (getf (rest record) :status) ':none)
                    ':notice)
                   (success-p
                    ':success)
                   (t
                    ':failure))
     :header (cond ((eq (getf (rest record) :status) ':none)
                    (format nil "· ~A" tool-name))
                   (success-p
                    (format nil "✓ ~A" tool-name))
                   (t
                    (format nil "! ~A failed" tool-name)))
     :detail complete-detail
     :rows   rows)))

(-> application/section-preview-rows
    (string string terminal-style &key (:limit integer)
                                      (:language (option language))
                                      (:rainbow-parentheses-p boolean))
    list)
(defun application/section-preview-rows
    (label text style &key (limit *application-tool-output-lines*) language
                           rainbow-parentheses-p)
  "Return a labeled, bounded transcript section, highlighting declared LANGUAGE."
  (append
   (list (application/tool-section-row label))
   (cond
     ((not (non-empty-string-p text))
      (list (list (terminal-span ':dim "│ (none)"))))
     (language
       (application/source-preview-rows
        text :language              language
             :limit                 limit
             :rainbow-parentheses-p rainbow-parentheses-p))
     (t
      (application/preview-rows text style limit :gutter "│ ")))))

(-> application/evaluation-result-rows (list) list)
(defun application/evaluation-result-rows (record)
  "Render the bounded evaluation sections, without interpreting the model text."
  (let* ((details        (getf (rest record) :details))
         (evaluation     (and (proper-list-p details) (evenp (length details)) (getf details :evaluation)))
         (sections       (and (application-tool-result-display-evaluation-p evaluation) evaluation))
         (condition-text (getf sections :condition))
         (output         (getf sections :output))
         (backtrace      (getf sections :backtrace))
         (restarts       (getf sections :restarts))
         (retry          (getf sections :retry)))
    (when (and (non-empty-string-p backtrace) (null condition-text)
               (not (member ':values sections)))
      (let ((text (or (getf (rest record) :output) "")))
        (return-from application/evaluation-result-rows
          (append (application/failure-result-rows
                   (if (uiop:string-suffix-p text backtrace)
                       (subseq text 0 (- (length text) (length backtrace)))
                       text)
                   :tool-name (getf (rest record) :tool))
                  (application/preview-rows backtrace ':dim *application-tool-output-lines* :gutter "│ ")))))
    (when sections
      (append
       (when condition-text
         (application/section-preview-rows "condition" condition-text ':plain))
       (when (non-empty-string-p output)
         (append (when condition-text (list nil))
                 (application/section-preview-rows
                  (if (equal (getf (rest record) :tool) "lisp.describe") "description" "output")
                  output ':plain)))
       (when restarts
         (append (list nil (application/tool-section-row "available restarts"))
                 (loop for (name report) in restarts
                       repeat *application-tool-output-lines*
                       collect (list (terminal-span ':notice (format nil "~18A " name))
                                     (terminal-span ':plain report)))))
       (when retry
         (append (list nil)
                 (application/section-preview-rows "retry" retry ':hint)))
       (if condition-text
           (when (non-empty-string-p backtrace)
             (append (list nil)
                     (application/section-preview-rows "backtrace" backtrace ':dim)))
           (append (when (non-empty-string-p output) (list nil))
                   (application/section-preview-rows
                    "values" (getf sections :values) ':code
                    :language              *application-common-lisp-language*
                    :rainbow-parentheses-p t)))))))

(-> application/failure-result-rows
    (string &key (:tool-name (option string)))
    list)
(defun application/failure-result-rows (output &key tool-name)
  "Show the cause of a failure without the repeated tool name."
  (let ((prefix (and tool-name (format nil "~A failed: " tool-name))))
    (application/preview-rows
     (if (and prefix (uiop:string-prefix-p prefix output))
         (subseq output (length prefix))
         output)
     ':failure *application-tool-output-lines* :gutter "│ ")))

(-> application/tool-text-rows (string) list)
(defun application/tool-text-rows (output)
  "Render bounded OUTPUT as literal text, without inferring a data format."
  (application/preview-rows output ':dim *application-tool-output-lines* :gutter "│ "))

(-> application/structured-result-output-p (list) boolean)
(defun application/structured-result-output-p (record)
  "Identify producer-owned envelopes without inspecting model-facing output."
  (let* ((properties (rest record))
         (details    (getf properties :details)))
    (or (and (consp details) (eq (first details) ':tool-execution))
        (and (application/tool-result-success-p record)
             (not (null (member (getf properties :tool)
                                '("child.spawn" "task.run" "task.agents" "job.list" "job.get"
                                  "job.cancel" "job.send" "job.continuity")
                                :test #'equal)))))))

(-> application/generic-tool-result-entry (transcript-presenter list) list)
(defun application/generic-tool-result-entry (application record)
  "Return a readable fallback entry using evaluation sections or bounded literal text."
  (let ((output (or (getf (rest record) :output) "")))
    (application/tool-result-entry
     application
     record
     :rows (or (application/evaluation-result-rows record)
               (cond
                 ((application/structured-result-output-p record)
                  (list (list (terminal-span ':dim "result details unavailable"))))
                 ((member (getf (rest record) :status) '(:ok :none))
                  (application/tool-text-rows output))
                 (t
                  (application/failure-result-rows
                   output :tool-name (getf (rest record) :tool))))))))

(-> application/tool-execution-handoff-status (list) string)
(defun application/tool-execution-handoff-status (handoff)
  "Return HANDOFF's job state in words, with its job.cancel call while the job can be cancelled."
  (let* ((job   (getf (rest handoff) :job))
         (state (getf job :state)))
    (format nil "~A · ~A"
            (case state
              (:queued
               "queued in background")
              (:running
               (if (eq (getf (rest handoff) :handoff-reason) ':grace-expired)
                   "still running in background"
                   "running in background"))
              (:completed
               "result ready")
              (:failed
               "failed")
              ((:cancelled :aborted)
               "cancelled")
              (otherwise
               "background handoff"))
            (if (member state '(:queued :running))
                (terminal-ui/job-cancel-text (getf job :id))
                (getf job :id)))))

(-> application/tool-execution-handoff-annotation (list) list)
(defun application/tool-execution-handoff-annotation (handoff)
  "Return HANDOFF's job state as spans that follow its call's closing parenthesis."
  (terminal-ui/job-cancel-widget
   (list (terminal-span ':annotation
                        (format nil "  ~A" (application/tool-execution-handoff-status handoff))))
   (getf (getf (rest handoff) :job) :id)))

(-> application/tool-execution-handoff-entry (transcript-presenter string list) list)
(defun application/tool-execution-handoff-entry (application tool-name handoff)
  "Present TOOL-NAME's background HANDOFF as job state and identity, not as serialized output.

A job that is still queued or running offers its job.cancel call. The agent's
tool result, the user's own tool call and the user's background evaluation all
show this entry outside the fullscreen transcript, which notes the state on
the call itself."
  (let ((job (getf (rest handoff) :job)))
    (terminal-ui/job-cancel-widget
     (application/tool-entry
      application
      :style  (if (eq (getf job :state) ':failed) ':failure ':notice)
      :header (format nil "↪ ~A" tool-name)
      :detail (application/tool-execution-handoff-status handoff))
     (getf job :id))))

(defmethod application-tool-result-entry :around
    (layout (application transcript-presenter) record)
  "Present handoffs and argument errors before tool-specific results."
  (declare (ignore layout))
  (let* ((fields  (rest record))
         (tool    (getf fields :tool))
         (status  (getf fields :status))
         (handoff (application/tool-execution-handoff (getf fields :details) status))
         (output  (getf fields :output))
         (marker  " was not executed because ")
         (reason  (and (eq status ':error) (stringp output) (uiop:string-prefix-p "Tool " output)
                       (search marker output))))
    (cond
      (handoff
       (application/tool-execution-handoff-entry application tool handoff))
      (reason
       (let* ((start (+ reason (length marker)))
              (cause (subseq output start (position #\Newline output :start start)))
              (short (cond
                       ((uiop:string-prefix-p "required arguments are missing: " cause)
                        (concatenate 'string "Missing: " (subseq cause (length "required arguments are missing: "))))
                       ((uiop:string-prefix-p "it received unknown arguments: " cause)
                        (concatenate 'string "Unknown: " (subseq cause (length "it received unknown arguments: "))))
                       (t
                        cause))))
         (application/tool-result-entry application record :rows (application/failure-result-rows short))))
      (t
       (call-next-method)))))

(defmethod application-tool-result-entry
    ((layout t) (application transcript-presenter) record)
  "Present RECORD using the generic readable result layout."
  (declare (ignore layout))
  (application/generic-tool-result-entry application record))

(-> application/papercut-result-duplicate-p (string) boolean)
(defun application/papercut-result-duplicate-p (output)
  "Return true when successful tool OUTPUT says the report repeated an active papercut."
  (some (lambda (line)
          (uiop:string-prefix-p "already-reported:" line))
        (application/display-lines output)))

(defmethod application-tool-result-entry
    ((layout (eql ':papercut-report)) (application transcript-presenter) record)
  "Show successful papercut reports as prominent persistent alerts.

Mark reports that repeat an active papercut as already reported."
  (if (application/tool-result-success-p record)
      (let* ((output      (or (getf (rest record) :output) ""))
             (duplicate-p (application/papercut-result-duplicate-p output)))
        (application/tool-entry
         application
         :style  (if duplicate-p ':notice ':failure)
         :header (if duplicate-p "! PAPERCUT ALREADY REPORTED" "! PAPERCUT RECORDED")
         :rows   (application/preview-rows output ':plain *application-tool-output-lines* :gutter "│ ")))
      (call-next-method)))

(-> application/shell-result-rows (list) list)
(defun application/shell-result-rows (details)
  "Render the retained output of nonempty streams in DETAILS."
  (let ((sections (getf details :output-streams)))
    (loop for section in sections
          for stderr-p = (eq (getf section :stream) ':stderr)
          for text = (shell-output-section-text section)
          when (non-empty-string-p text)
            append (append (when (rest sections)
                             (list (application/tool-section-row (if stderr-p "stderr" "stdout"))))
                           (application/preview-rows text (if stderr-p ':failure ':dim)
                                                      *application-tool-output-lines* :gutter "│ ")))))

(defmethod application-tool-result-entry
    ((layout (eql ':shell-run)) (application transcript-presenter) record)
  "Show shell output, or a refusal or invocation diagnostic."
  (declare (ignore layout))
  (let* ((properties (rest record))
         (details    (getf properties :details)))
    (cond
      ((shell-output-captured-p details)
       (application/tool-result-entry
        application record
        :success-p (and (application/tool-result-success-p record)
                        (let ((code (getf details :exit-code)))
                          (or (not (integerp code)) (zerop code))))
        :rows      (application/shell-result-rows details)))
      ((or (and (consp details) (eq (first details) ':shell-command-denial))
           (and (proper-list-p details) (evenp (length details))
                (getf details :shell-invocation-diagnostic-p)))
       (application/tool-result-entry
        application record :rows (application/failure-result-rows (or (getf properties :output) "")
                                                                  :tool-name "shell.run")))
      (t
       (application/tool-result-entry application record :rows nil)))))

(-> application/first-line-summary (string) string)
(defun application/first-line-summary (output)
  "Return OUTPUT's first line without its final period, for a result header detail."
  (string-right-trim "." (or (first (application/display-lines output)) "")))

(defmethod application-tool-result-entry
    ((layout (eql ':resource-edit)) (application transcript-presenter) record)
  "Present the edit outcome without repeating the model's successor observation."
  (let* ((details  (getf (getf (rest record) :details) :resource-edit))
         (summary  (getf details :summary))
         (revision (getf details :stale-revision)))
    (cond
      ((and (application/tool-result-success-p record)
            (uiop:string-prefix-p "Closed papercut " (or (getf (rest record) :output) "")))
       nil)
      ((and (application/tool-result-success-p record) summary)
       (application/tool-result-entry
        application record :detail summary
        :rows                      (when (getf details :delimiter-warning-p)
                                     (list (list (terminal-span ':notice "Lisp delimiter warning"))))))
      ((and (not (application/tool-result-success-p record)) revision)
       (application/tool-result-entry
        application record
        :rows (list (cons (terminal-span ':failure "│ ")
                          (application/resource-failure-spans
                           (format nil "resource revision ~A is stale" revision))))))
      (t
       (call-next-method)))))

(defmethod application-tool-result-entry
    ((layout (eql ':lisp-paren-check)) (application transcript-presenter) record)
  "Show the number of balanced files on success and the report on failure."
  (if (application/tool-result-success-p record)
      (let* ((properties (rest record))
             (count      (getf (getf properties :details) :lisp-paren-check-file-count ':absent)))
        (when (eq count ':absent)
          (setf count (lisp-paren-check-tool/file-count (or (getf properties :output) ""))))
        (application/tool-result-entry
         application
         record
         :detail (if count
                     (format nil "~:D file~:P balanced" count)
                     "balanced")))
      (call-next-method)))

(-> application/resource-read-failure-cause (list) (option string))
(defun application/resource-read-failure-cause (record)
  "Return the retained read failure cause, or extract a missing-file diagnostic."
  (let* ((properties (rest record))
         (details    (getf (getf properties :details) :resource-read)))
    (or (getf details :cause)
        (let* ((line   (first (application/display-lines (or (getf properties :output) ""))))
               (prefix "resource.read failed: ")
               (cause  (if (and line (uiop:string-prefix-p prefix line))
                           (subseq line (length prefix))
                           line)))
          (when (and cause (uiop:string-prefix-p "No file exists at " cause))
            (subseq cause 0 (search "; resource.edit can create it" cause :from-end t)))))))

(defmethod application-tool-result-entry
    ((layout (eql ':resource-read)) (application transcript-presenter) record)
  "Present a resource read failure cause, or use the generic result layout."
  (let ((cause (and (eq (getf (rest record) :status) ':error)
                    (application/resource-read-failure-cause record))))
    (if cause
        (application/tool-result-entry application record :rows (application/failure-result-rows cause))
        (call-next-method))))
