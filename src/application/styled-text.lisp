(in-package #:autolith)

;;;; -- Semantic Terminal Styles --

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *terminal-annealing-fade-names*
    '(:annealing-fade-1 :annealing-fade-2 :annealing-fade-3 :annealing-fade-4
      :annealing-fade-5 :annealing-fade-6 :annealing-fade-7 :annealing-fade-8
      :annealing-fade-9 :annealing-fade-10 :annealing-fade-11 :annealing-fade-12
      :annealing-fade-13 :annealing-fade-14 :annealing-fade-15 :annealing-fade-16)
    "The annealing label styles from fully faded into the status background to full annealing blue.")

  (defparameter *terminal-context-gradient-names*
    '(:context-gray :context-1 :context-2 :context-3 :context-4 :context-5
      :context-6 :context-7 :context-8 :context-9 :context-10 :context-11
      :context-12 :context-13 :context-14 :context-red)
    "The context count styles run from gray through yellow and orange to red.")

  (defparameter *terminal-link-style-names*
    '(:link :link-strong :link-emphasis :link-code)
    "These styles identify link labels that already have a destination.")

  (defparameter *terminal-style-names*
    `(:plain :brand :brand-gradient-1 :brand-gradient-2 :brand-gradient-3
      :brand-gradient-4 :brand-gradient-5 :brand-gradient-6 :recovery-gradient-1
      :recovery-gradient-2 :recovery-gradient-3 :recovery-gradient-4 :recovery-gradient-5
      :recovery-gradient-6 :lambda-logo-1 :lambda-logo-2 :lambda-logo-3 :lambda-logo-4
      :lambda-logo-5 :lambda-logo-6 :user :tool :success :failure :notice :dim
      :annotation :hint :selected :surface :surface-code :surface-diff-add
      :surface-diff-remove :strong :emphasis :code :code-copy ,@*terminal-link-style-names* :lisp-prompt
      :diff-add :diff-remove :diff-add-highlight :diff-remove-highlight
      :plan-active :timestamp-time :mermaid-box :mermaid-edge :mermaid-arrow
      :mermaid-label :agent-spinner :agent-name :child-name :agent-tool :command-spinner
      :command-id :command-tool :status-plain :status-dim :status-accent :legend-plain
      :legend-dim :legend-accent :sidebar-action :sidebar-workspace :status-model
      :status-effort :status-branch :model :effort :compaction-label :progress-track
      :progress-fill :status-progress-track :status-progress-fill
      ,@*terminal-context-gradient-names*
      ,@*terminal-annealing-fade-names* :annealing-notice :syntax-comment
      :syntax-keyword :syntax-string :syntax-escape :syntax-number :syntax-type
      :syntax-function :syntax-property :syntax-parenthesis-1 :syntax-parenthesis-2
      :syntax-parenthesis-3 :syntax-parenthesis-4 :syntax-parenthesis-5
      :syntax-parenthesis-6 :syntax-heading :heading-emphasis :syntax-link)
    "Every semantic style a theme must render."))

(deftype terminal-style ()
  "A semantic terminal style resolved to color and emphasis by the renderer."
  `(member ,@*terminal-style-names*))

(-> terminal-span-p (t) boolean)
(defun terminal-span-p (value)
  "Return true when VALUE pairs a known terminal style with untrusted text."
  (and (consp value)
       (typep (first value) 'terminal-style)
       (stringp (rest value))))

(-> terminal-span (terminal-style string) cons)
(defun terminal-span (style text)
  "Return one styled span pairing STYLE with untrusted TEXT."
  (cons style text))

(-> terminal-span-style ((or cons termdown:widget)) terminal-style)
(defun terminal-span-style (span)
  "Return SPAN's semantic style, or the role styling a widget's label."
  (termdown:item-role span))

(-> terminal-span-text ((or cons termdown:widget)) string)
(defun terminal-span-text (span)
  "Return SPAN's untrusted text, or a widget's label."
  (termdown:item-text span))

(-> terminal-styled-text-p (t) boolean)
(defun terminal-styled-text-p (value)
  "Return true when VALUE is a proper list of styled spans and widgets."
  (loop for tail = value then (rest tail)
        while tail
        always (and (consp tail)
                    (or (terminal-span-p (first tail))
                        (and (termdown:widget-p (first tail))
                             (typep (termdown:widget-role (first tail))
                                    'terminal-style))))))

(deftype terminal-styled-text ()
  "A proper list of styled spans and widgets rendered in order."
  '(satisfies terminal-styled-text-p))

(-> terminal/spans-text (list) string)
(defun terminal/spans-text (spans)
  "Return sanitized visible text for semantic SPANS and widgets."
  (termdown:spans-text spans))
