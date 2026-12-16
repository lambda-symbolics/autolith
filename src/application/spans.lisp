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
  "Return the visible text of DATA without link targets."
  (if (document-p data)
      (document-text data)
      (getf data :text)))

(defparameter *application-notice-kinds*
  '((:brand :product) (:dim :aside) (:strong :label) (:code-copy :snippet)
    (:lisp-prompt :prompt) (:status-accent :status) (:status-dim :status-note)
    (:status-plain :status-text) (:status-branch :branch) (:timestamp-time :time)
    (:legend-accent :key) (:legend-dim :binding) (:legend-plain :legend)
    (:syntax-comment :comment) (:syntax-keyword :keyword) (:syntax-string :string)
    (:syntax-escape :escape) (:syntax-number :number) (:syntax-type :type)
    (:syntax-function :function) (:syntax-property :property) (:syntax-heading :heading)
    (:syntax-link :reference) (:syntax-parenthesis-1 :delimiter-1) (:syntax-parenthesis-2 :delimiter-2)
    (:syntax-parenthesis-3 :delimiter-3) (:syntax-parenthesis-4 :delimiter-4)
    (:syntax-parenthesis-5 :delimiter-5) (:syntax-parenthesis-6 :delimiter-6))
  "Map presentation roles to the semantic kinds of notice ranges.")

(defparameter *application-notice-roles*
  '(:success :failure :notice :annotation :hint :code :emphasis :link :model :effort
    :status-model :status-effort :agent-name :child-name :tool :user :command-id :command-tool
    :compaction-label :annealing-notice :plan-active)
  "These notice kinds already name the content of a range.")

(-> application-client-choice-description (list) string)
(defun application-client-choice-description (choice)
  "Return the description text of a plain or styled CHOICE."
  (or (getf choice :description) (application-spans-text (getf choice :description-spans))))
