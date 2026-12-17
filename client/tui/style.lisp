(in-package #:autolith)

;;;; -- Terminal Theme Controls --

(-> terminal-theme-enter-sequence (terminal-theme) string)
(defun terminal-theme-enter-sequence (theme)
  "Return the controls imposing THEME's default colors, or an empty string."
  (concatenate
   'string
   (if (terminal-theme-foreground theme)
       (default-color-sequence ':foreground (terminal-theme-foreground theme))
       "")
   (if (terminal-theme-background theme)
       (default-color-sequence ':background (terminal-theme-background theme))
       "")))

(-> terminal-theme-leave-sequence (terminal-theme) string)
(defun terminal-theme-leave-sequence (theme)
  "Return the controls restoring the terminal's own defaults after THEME."
  (concatenate
   'string
   (if (terminal-theme-foreground theme)
       (default-color-reset-sequence ':foreground)
       "")
   (if (terminal-theme-background theme)
       (default-color-reset-sequence ':background)
       "")))


;;;; -- Styled Spans --

(defstruct (terminal-rendered-row
            (:constructor terminal--make-rendered-row (text display))
            (:copier nil))
  "One fully rendered terminal row with matched plain and styled content."
  (text    "" :type string :read-only t)
  (display "" :type string :read-only t))
