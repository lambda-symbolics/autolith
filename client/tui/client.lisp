(in-package #:autolith)

;;;; -- World Terminal Client Support --

(defparameter *world-terminal-client-cancellation* nil
  "The function that returns the current open or switch cancellation condition, or NIL.")

(define-condition world-terminal-client-cancelled (world-terminal-error)
  ()
  (:documentation "The person cancelled opening or switching a channel in the terminal client."))

(-> world-terminal-client-check-cancellation () null)
(defun world-terminal-client-check-cancellation ()
  "Stop a cancelled open or switch before another endpoint operation."
  (when *world-terminal-client-cancellation*
    (when-let ((condition (funcall *world-terminal-client-cancellation*)))
      (error condition)))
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
  "Release SCREEN's fullscreen request and native terminal modes."
  (world-terminal-screen-close screen))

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
