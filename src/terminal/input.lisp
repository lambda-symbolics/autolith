(in-package #:autolith)

;;;; -- Application Paste Policy --

(defparameter *terminal-control-v-paste-idle-seconds* 0.05
  "The idle gap ending one unbracketed Ctrl-V paste burst.")

(-> terminal--read-control-v-paste (stream) t)
(defun terminal--read-control-v-paste (stream)
  "Read literal Ctrl-V paste using the application's idle gap and input bound."
  (clinedi:read-paste-burst stream
                          :idle-seconds       *terminal-control-v-paste-idle-seconds*
                          :maximum-characters *terminal-unbracketed-paste-maximum-characters*))

(-> terminal--event-prefix-p (character &optional clinedi:keymap) boolean)
(defun terminal--event-prefix-p (character &optional (keymap *terminal-keybinds-default*))
  "Return true if CHARACTER starts an escape sequence or invokes literal paste."
  (or (char= character #\Escape)
      (and (< (char-code character) 32)
           (eq ':paste-burst
               (terminal-keybinds-action
                keymap (read-event :stream (make-string-input-stream (string character))))))))

(-> terminal--decode-editing-event
    (stream &key (:escape-delay real) (:keymap clinedi:keymap))
    t)
(defun terminal--decode-editing-event
    (stream &key (escape-delay *terminal-escape-delay-seconds*) (keymap *terminal-keybinds-default*))
  "Decode one Clinedi event and resolve its binding in KEYMAP."
  (let ((action (terminal-keybinds-action keymap (read-event :stream stream :escape-delay escape-delay))))
    (if (eq action ':paste-burst)
        (terminal--read-control-v-paste stream)
        action)))
