(in-package #:autolith)

;;;; -- Shell Tool Discipline --

(defparameter *interpreter-discipline-rules*
    '(("interpreter-discipline" "python3? -c"
       "A shell.run call in this logical turn executed an inline interpreter one-liner such as python3 -c. This violates tool policy: route ad hoc computation and text transformation through lisp.eval in a disposable SBCL worker instead of an external interpreter. Unless the user requested Python, the workspace is a Python project, or a required dependency makes Python appropriate, redo comparable work with lisp.eval and do not run further interpreter one-liners.")
      ("search-resource-discipline"
       "(?m)(?:^|[;&|()])[\\t ]*(?:[^\\s;&|()'\"]*/)?(?:rg|grep|sed)(?=[\\s;&|()]|$)"
       "A shell.run call in this logical turn used rg, grep, or sed. Use search.content for content searches, search.files or search.glob for file discovery, resource.read for workspace file reads, and resource.edit for revision-gated edits. For comparable work during this turn, use these tools instead of shell search and editing commands."))
  "Shell command patterns and the corrective advice injected after each match.")

(-> interpreter-discipline--shell-command (t) (option string))
(defun interpreter-discipline--shell-command (item)
  "Return the command of a shell.run ITEM, or NIL for other or malformed calls."
  (when (and (json-object-p item)
             (string= (or (json-get item "type") "") "function_call")
             (string= (or (json-get item "namespace") "") "shell")
             (string= (or (json-get item "name") "") "run"))
    (let* ((encoded   (json-get item "arguments"))
           (arguments (and (stringp encoded)
                           (handler-case (json-decode encoded)
                             (json-error () nil))))
           (command   (and (json-object-p arguments) (json-get arguments "command"))))
      (when (stringp command)
        command))))

(-> interpreter-discipline--turn-offense-p (conversation string) boolean)
(defun interpreter-discipline--turn-offense-p (conversation pattern)
  "Return true when a shell command in the current logical turn matches PATTERN."
  (block nil
    (dolist (item (reverse (conversation-input-items conversation)) nil)
      (when (and (json-object-p item)
                 (eq (item-role item) ':user))
        (return nil))
      (let ((command (interpreter-discipline--shell-command item)))
        (when (and command (cl-ppcre:scan pattern command))
          (return t))))))

(-> interpreter-discipline-context (request-context) list)
(defun interpreter-discipline-context (request)
  "Return corrective advice for shell commands run during the current turn."
  (unless (request-context-compaction-p request)
    (loop for (identifier pattern instruction) in *interpreter-discipline-rules*
          when (interpreter-discipline--turn-offense-p
                (request-context-conversation request) pattern)
            collect (make-context-contribution
                     :identifier        identifier
                     :instruction       instruction
                     :priority          40
                     :lifetime          ':turn
                     :class             ':mandatory
                     :deduplication-key identifier))))

(register-context-contributor "interpreter-discipline"
                              'interpreter-discipline-context
                              :source ':built-in)
