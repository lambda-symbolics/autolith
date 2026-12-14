(in-package #:autolith)

;;;; -- Semantic Client Spans --

(-> application-spans--action (terminal-style t) (option cons))
(defun application-spans--action (style action)
  "Return a public copy, insertion or hyperlink ACTION, or NIL if unsupported."
  (when (and (typep action '(cons (member :copy :insert :open-url) (cons string null)))
             (or (not (eq style ':code-copy)) (eq (first action) ':copy)))
    (copy-list action)))

(-> application-spans-encode (list) list)
(defun application-spans-encode (spans)
  "Encode terminal SPANS as native style, text and optional action fields."
  (mapcar (lambda (span)
            (let ((action (when (termdown:widget-p span)
                            (application-spans--action (terminal-span-style span) (termdown:widget-action span)))))
              (append (list :style (terminal-span-style span)
                            :text  (terminal--spans-text (list span)))
                      (when action (list :action action))))) spans))

(-> application-spans-decode (list) list)
(defun application-spans-decode (spans)
  "Restore terminal styles and supported actions from native SPANS."
  (mapcar (lambda (span)
            (let* ((style  (if (typep (getf span :style) 'terminal-style) (getf span :style) ':plain))
                   (text   (sanitize-text (getf span :text)))
                   (action (application-spans--action style (getf span :action))))
              (if action
                  (termdown:make-widget style text action)
                  (terminal-span style text)))) spans))

(-> application-spans-text (list) string)
(defun application-spans-text (spans)
  "Return visible text from native SPANS without action payloads or terminal escapes."
  (with-output-to-string (stream)
    (dolist (span spans)
      (write-string (sanitize-text (getf span :text)) stream))))

(-> application-client-data-text (list) (option string))
(defun application-client-data-text (data)
  "Return visible text from the plain text or semantic spans in DATA."
  (if (eq (getf data :format) ':spans)
      (application-spans-text (getf data :spans))
      (getf data :text)))

(-> application-client-choice-description (list) string)
(defun application-client-choice-description (choice)
  "Return the description text of a plain or styled CHOICE."
  (or (getf choice :description) (application-spans-text (getf choice :description-spans))))
