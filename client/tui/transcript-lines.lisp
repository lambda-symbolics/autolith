(in-package #:autolith)

;;;; -- Transcript Lines --

(-> application-hint-line (string) list)
(defun application-hint-line (text)
  "Return TEXT as a quiet line for an empty state or a next step, marked with a dot."
  (terminal-marked-line ':hint "·" text))

(-> application-success-line (string) list)
(defun application-success-line (text)
  "Return TEXT as a receipt for finished work, marked with a check mark."
  (terminal-marked-line ':success "✓" text))
