(in-package #:autolith)

;;;; -- Shell Tool Discipline --

(defparameter *interpreter-discipline-policy* (komissar:default-policy)
  "The Komissar policy used for shell requests in the current turn.")

(-> interpreter-discipline--shell-command (t) (option string))
(defun interpreter-discipline--shell-command (item)
  "Return the command of a shell.run ITEM, or NIL for other or malformed calls."
  (when (and (json-object-p item)
             (equal (json-get item "type") "function_call")
             (equal (json-get item "namespace") "shell")
             (equal (json-get item "name") "run"))
    (let* ((encoded   (json-get item "arguments"))
           (arguments (and (stringp encoded)
                           (handler-case (json-decode encoded)
                             (json-error () nil))))
           (command   (and (json-object-p arguments) (json-get arguments "command"))))
      (when (stringp command)
        ;; A malformed request must not suppress advice for other calls in the turn.
        (handler-case
            (progn (komissar:parse-shell-command command) command)
          (komissar:shell-parse-error () nil))))))

(-> interpreter-discipline--turn-commands (conversation) list)
(defun interpreter-discipline--turn-commands (conversation)
  "Return valid shell request sources in the current turn, in chronological order."
  (let ((commands nil))
    (dolist (item (reverse (conversation-input-items conversation)) commands)
      (when (and (json-object-p item) (eq (item-role item) ':user))
        (return commands))
      (let ((command (interpreter-discipline--shell-command item)))
        (when command
          (push command commands))))))

(-> interpreter-discipline-context (request-context) list)
(defun interpreter-discipline-context (request)
  "Return turn-scoped context contributions from Komissar reprimands."
  (unless (request-context-compaction-p request)
    (loop for reprimand in
          (komissar:inspect-commands
           (interpreter-discipline--turn-commands (request-context-conversation request))
           :model   (config :model (request-context-configuration request))
           :context request
           :policy  *interpreter-discipline-policy*)
          for identifier = (komissar:reprimand-identifier reprimand)
          collect (make-context-contribution
                   :identifier        identifier
                   :instruction       (komissar:reprimand-instruction reprimand)
                   :priority          (komissar:reprimand-priority reprimand)
                   :lifetime          ':turn
                   :class             ':mandatory
                   :deduplication-key identifier))))

(register-context-contributor "interpreter-discipline"
                              'interpreter-discipline-context
                              :source ':built-in)
