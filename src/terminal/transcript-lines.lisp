(in-package #:autolith)

;;;; -- Presentation Defaults --

(defparameter *terminal-prompt* "❯ "
  "The styled input prompt shown on the live editor row.")

(defparameter *terminal-message-header-prefixes*
  '("● " "◆ status")
  "The transcript prefixes used to navigate between messages and status.")

(defparameter *terminal-placeholder*
  "Ask Autolith anything. Type (help) for operations."
  "The dim hint shown on the prompt row while input is empty.")

(defparameter *terminal-inbox-placeholder*
  "You receive messages here. No agent reads your inbox. Use (tell) to send a message to a channel."
  "The dim hint shown on the prompt row in the inbox while input is empty.")


;;;; -- Transcript Lines --

(-> terminal--line-text (string) string)
(defun terminal--line-text (text)
  "Return TEXT formatted for a marked transcript line.

Lowercase the first character if it is uppercase and followed by a lowercase
character or a space. Remove a single trailing period from text longer than one
character. Indent each line after the first by two spaces."
  (let* ((sentence-p (and (> (length text) 1)
                         (upper-case-p (char text 0))
                         (or (lower-case-p (char text 1))
                             (char= (char text 1) #\Space))))
         (end        (if (and (> (length text) 1)
                              (char= (char text (1- (length text))) #\.)
                              (char/= (char text (- (length text) 2)) #\.))
                         (1- (length text))
                         (length text)))
         (line       (subseq text 0 end)))
    (when sentence-p
      (setf (char line 0) (char-downcase (char line 0))))
    (with-output-to-string (stream)
      (loop for character across line
            do (write-char character stream)
               (when (char= character #\Newline)
                 (write-string "  " stream))))))

(-> terminal-marked-line (terminal-style string string) list)
(defun terminal-marked-line (style marker text)
  "Return a span of STYLE with MARKER followed by normalized TEXT."
  (list (terminal-span style (format nil "~A ~A" marker (terminal--line-text text)))))

(-> terminal-notice-line (string) list)
(defun terminal-notice-line (text)
  "Return TEXT as a notice line, marked with a dot."
  (terminal-marked-line ':notice "·" text))

(-> terminal-failure-line (string) list)
(defun terminal-failure-line (text)
  "Return TEXT as a failure line, marked with an exclamation point."
  (terminal-marked-line ':failure "!" text))
