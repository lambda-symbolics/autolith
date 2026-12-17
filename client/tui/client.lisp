(in-package #:autolith)

;;;; -- World Terminal Client Support --

(defparameter *world-terminal-client-cancelled-p* nil
  "The scoped interactive switch cancellation predicate, or NIL without a cancellation hook.")

(define-condition world-terminal-client-cancelled (world-terminal-error)
  ()
  (:documentation "The person cancelled an interactive channel switch."))

(-> world-terminal-client-check-cancellation () null)
(defun world-terminal-client-check-cancellation ()
  "Stop a cancelled interactive switch before another endpoint operation."
  (when (and *world-terminal-client-cancelled-p* (funcall *world-terminal-client-cancelled-p*))
    (error 'world-terminal-client-cancelled :operation ':switch :message "Channel switch cancelled."))
  nil)

(-> world-terminal--client-cleanup-failure (string condition) list)
(defun world-terminal--client-cleanup-failure (stage condition)
  "Describe one cleanup failure with bounded class-only metadata."
  (list :stage (bounded-string stage :limit 64)
        :condition-type
        (handler-case
            (let ((name (class-name (class-of condition))))
              (if (symbolp name) (bounded-string (symbol-name name) :limit 128) "CONDITION"))
          (error () "CONDITION"))))

(-> world-terminal-client-screen-create (&key (:panel t) (:configuration (option configuration))) world-terminal-screen)
(defun world-terminal-client-screen-create (&key panel configuration)
  "Return a screen with PANEL and the current bindings from CONFIGURATION."
  (multiple-value-bind (rows columns)
      (terminal-current-size)
    (let ((terminal (stream-terminal-create
                     :configuration         configuration
                     :rows                  rows
                     :columns               columns
                     :input-file-descriptor (terminal-standard-input-file-descriptor))))
      (setf (terminal-styled-p terminal) (terminal-environment-styling-p))
      (world-terminal-screen-create :terminal terminal :panel panel))))

(-> world-terminal-client-screen-release (world-terminal-screen) null)
(defun world-terminal-client-screen-release (screen)
  "Give back the terminal SCREEN painted on: leave its screen, then restore its input mode."
  (unwind-protect
       (world-terminal-screen-close screen)
    ; mallet:suppress no-ignore-errors -- best-effort terminal release during unwinding
    (ignore-errors (terminal-stop (world-terminal-screen-terminal screen))))
  nil)

(-> world-terminal-relay-exit
    ((option list) keyword &key (:session-id (option string)))
    null)
(defun world-terminal-relay-exit (exit mode &key session-id)
  "Report EXIT and how to reopen SESSION-ID after releasing the client's terminal.

A controlling terminal exits with the session's status. Read-only observers
only report it. A detach or connection loss has no EXIT."
  (let ((message (getf exit :message)))
    (when message
      (format *error-output* "~&~A~%" message))
    (when (and session-id
               (not (and message (search (channel-open-command session-id) message))))
      (let ((terminal (make-instance 'terminal :styled-p (terminal-environment-styling-p))))
        (format *error-output* "~&~A~%"
                (terminal--render-spans terminal (channel-open-instruction session-id)))))
    (finish-output *error-output*))
  (when (and exit (not (eq mode ':read-only)))
    (uiop:quit (getf exit :status)))
  nil)
