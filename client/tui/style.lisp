(in-package #:autolith)

;;;; -- Terminal Rendition --

(-> terminal-base-rendition (terminal) string)
(defun terminal-base-rendition (terminal)
  "Return the palette colors for plain cells on a styled terminal."
  (if (terminal-styled-p terminal)
      (sgr-sequence (make-style :foreground (terminal-theme-foreground *terminal-theme*)
                                :background (terminal-theme-background *terminal-theme*))
                    :level (terminal-style--level (terminal-environment-indexed-color-p)))
      ""))

(-> terminal-row-with-base-rendition (string string) string)
(defun terminal-row-with-base-rendition (row base)
  "Restore BASE after full SGR resets in ROW without changing its other controls."
  (if (or (zerop (length base)) (not (find #\Escape row)))
      row
      (with-output-to-string (output)
        (loop with index = 0
              while (< index (length row))
              for end = (cl-colorist:ansi-control-end row index)
              do (cond
                   (end
                    (write-string row output :start index :end end)
                    (when (or (string= row *terminal-style-reset* :start1 index :end1 end)
                              (and (= (- end index) 3)
                                   (char= (char row index) #\Escape)
                                   (char= (char row (1+ index)) #\[)
                                   (char= (char row (+ index 2)) #\m)))
                      (write-string base output))
                    (setf index end))
                   (t
                    (write-char (char row index) output)
                    (incf index)))))))


;;;; -- Styled Spans --

(defstruct (terminal-rendered-row
            (:constructor terminal--make-rendered-row (text display))
            (:copier nil))
  "One fully rendered terminal row with matched plain and styled content."
  (text    "" :type string :read-only t)
  (display "" :type string :read-only t))
