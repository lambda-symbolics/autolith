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

(-> terminal--event-prefix-p (character &optional hash-table) boolean)
(defun terminal--event-prefix-p (character &optional (bindings *terminal-keybinds-default*))
  "Return true if CHARACTER starts an escape sequence or invokes literal paste."
  (or (char= character #\Escape)
      (and (or (< (char-code character) 32) (char= character #\Rubout))
           (eq ':paste-burst
               (terminal-keybinds-action
                bindings (read-event :stream (make-string-input-stream (string character))))))))

(-> terminal--decode-editing-event
    (stream &key (:escape-delay real) (:bindings hash-table))
    t)
(defun terminal--decode-editing-event
    (stream &key (escape-delay *terminal-escape-delay-seconds*) (bindings *terminal-keybinds-default*))
  "Decode one Clinedi event and resolve its action in BINDINGS."
  (let ((action (terminal-keybinds-action bindings (read-event :stream stream :escape-delay escape-delay))))
    (if (eq action ':paste-burst)
        (terminal--read-control-v-paste stream)
        action)))
