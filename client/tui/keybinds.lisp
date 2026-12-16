(in-package #:autolith)

;;;; -- Terminal Keybindings --

(defparameter *terminal-key-events*
  (let ((events (make-hash-table :test #'equalp)))
    (flet ((record (label sequence)
             (setf (gethash label events)
                   (read-event :stream (make-string-input-stream sequence) :escape-delay 0))))
      (loop for letter across "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
            for code from 1
            do (record (format nil "Ctrl-~A" letter) (string (code-char code))))
      (loop for (label . suffix) in '(("Up" . "[A") ("Down" . "[B") ("Right" . "[C") ("Left" . "[D")
                                      ("Home" . "[H") ("End" . "[F") ("Delete" . "[3~")
                                      ("PageUp" . "[5~") ("PageDown" . "[6~") ("Shift-Tab" . "[Z")
                                      ("Ctrl-Left" . "[1;5D") ("Ctrl-Right" . "[1;5C")
                                      ("Alt-Left" . "[1;3D") ("Alt-Right" . "[1;3C")
                                      ("Ctrl-Home" . "[1;5H") ("Ctrl-End" . "[1;5F")
                                      ("Ctrl-PageUp" . "[5;5~") ("Ctrl-PageDown" . "[6;5~")
                                      ("Shift-Enter" . "[13;2u") ("Alt-Enter" . "[13;3u") ("Ctrl-Enter" . "[13;5u")
                                      ("Ctrl-Tab" . "[9;5u") ("Ctrl-Backspace" . "[127;5u")
                                      ("Alt-Backspace" . "[127;3u") ("Alt-B" . "b") ("Alt-D" . "d") ("Alt-F" . "f")
                                      ("Escape" . ""))
            do (record label (concatenate 'string (string #\Escape) suffix)))
      (loop for (label code) in '(("Ctrl-Space" 0) ("Tab" 9) ("Enter" 13) ("Backspace" 127))
            do (record label (string (code-char code)))))
    events)
  "Decode key labels through Clinedi using representative terminal sequences.")

(defparameter *terminal-keybinds-default*
  (let ((table (make-hash-table :test #'eq)))
    (loop for (action keys description) in
          '((:submit ("Enter" "Ctrl-J" "Ctrl-M") "Submit the draft or accept the selection.")
            (:insert-newline ("Shift-Enter" "Alt-Enter" "Ctrl-Enter") "Insert a newline.")
            (:edit-external "Ctrl-X" "Edit the draft with VISUAL or EDITOR without submitting it.")
            (:complete ("Tab" "Ctrl-I") "Complete or cycle forward. If there are no candidates, submit or queue a complete draft.")
            (:complete-previous "Shift-Tab" "Cycle backward through candidates.")
            (:escape "Escape" "Close the menu or cancel the current turn.")
            (:interrupt "Ctrl-C" "Detach from the channel or interrupt a prompt.")
            (:detach "Ctrl-Z" "Detach from the channel.")
            (:end-of-input "Ctrl-D" "Delete at the cursor or end input when the draft is empty.")
            (:paste-burst "Ctrl-V" "Read the following input as a literal paste.")
            (:left ("Left" "Ctrl-B") "Move left by one character.")
            (:right ("Right" "Ctrl-F") "Move right by one character.")
            (:word-left ("Ctrl-Left" "Alt-Left" "Alt-B") "Move left by one word.")
            (:word-right ("Ctrl-Right" "Alt-Right" "Alt-F") "Move right by one word.")
            (:home ("Home" "Ctrl-A") "Move to the start of the visual row.")
            (:end ("End" "Ctrl-E") "Move to the end of the visual row.")
            (:up "Up" "Move up a visual row or recall earlier input.")
            (:down "Down" "Move down a visual row or recall later input.")
            (:history-previous "Ctrl-P" "Recall earlier input.")
            (:history-next "Ctrl-N" "Recall later input.")
            (:backspace "Backspace" "Delete the preceding character.")
            (:delete "Delete" "Delete the following character.")
            (:kill-word ("Ctrl-W" "Ctrl-Backspace" "Alt-Backspace") "Delete the preceding word.")
            (:kill-word-right "Alt-D" "Delete the following word.")
            (:kill-line "Ctrl-U" "Delete back to the start of the line.")
            (:kill-to-end "Ctrl-K" "Delete to the end of the line.")
            (:page-up "PageUp" "Scroll up one transcript page.")
            (:page-down "PageDown" "Scroll down one transcript page.")
            (:previous-section "Ctrl-PageUp" "Jump to the previous message.")
            (:next-section "Ctrl-PageDown" "Jump to the next message.")
            (:scroll-top "Ctrl-Home" "Jump to the oldest retained transcript row.")
            (:scroll-bottom "Ctrl-End" "Jump to the latest transcript row.")
            (:clear-screen "Ctrl-L" "Redraw the screen.")
            (:toggle-sidebar "Ctrl-S" "Toggle the sidebar in a hosted channel.")
            (:focus-next ("Ctrl-Space" "Ctrl-Tab") "Move focus between the sidebar and the channel."))
          do (setf (gethash action table) (cons keys description)))
    table)
  "Default terminal action names with (KEYS . DESCRIPTION) entries.")

(-> terminal-keybinds--labels (t) list)
(defun terminal-keybinds--labels (keys)
  "Return KEYS in list form."
  (if (stringp keys) (list keys) keys))

(-> terminal-keybinds-labels (hash-table keyword) list)
(defun terminal-keybinds-labels (bindings action)
  "Return the configured key labels for ACTION, in display order."
  (terminal-keybinds--labels (first (gethash action bindings))))

(-> terminal-keybinds--event (t) t)
(defun terminal-keybinds--event (label)
  "Return the decoded key corresponding to LABEL, or NIL if unknown."
  (and (stringp label) (gethash label *terminal-key-events*)))

(-> terminal-keybinds-action (hash-table t) t)
(defun terminal-keybinds-action (bindings event)
  "Resolve a decoded key EVENT, or pass through text, paste, pointer input and EOF."
  (cond
    ((or (eq event ':stream-end)
         (and (consp event) (not (eq (first event) ':control))))
     event)
    (event
     (loop for action being the hash-keys of bindings using (hash-value entry)
           when (member event (terminal-keybinds--labels (first entry))
                        :key #'terminal-keybinds--event :test #'equal)
             return action))))

(-> terminal-keybinds--configuration-problem (t configuration) (option string))
(defun terminal-keybinds--configuration-problem (value configuration)
  "Return a message if VALUE is not a valid, unambiguous keybinding table."
  (declare (ignore configuration))
  (block nil
    (let ((owners (make-hash-table :test #'equal)))
      (loop for action being the hash-keys of value using (hash-value entry)
            do (unless (and (keywordp action)
                            (or (null entry)
                                (and (consp entry) (typep (rest entry) '(or string null))
                                     (proper-list-p (terminal-keybinds--labels (first entry))))))
                 (return (format nil "Expected a keyword and (keys . description) for ~S." action)))
               (dolist (label (terminal-keybinds-labels value action))
                 (let ((event (terminal-keybinds--event label)))
                   (unless event
                     (return (format nil "Unknown key ~S." label)))
                   (let ((owner (gethash event owners)))
                     (when (and owner (not (eq owner action)))
                       (return (format nil "Key ~S is shared by ~S and ~S." label owner action))))
                   (setf (gethash event owners) action)))))
    nil))

(-> setkey (&rest t) hash-table)
(defun setkey (&rest bindings)
  "Set terminal key BINDINGS in the current configuration and return its new table.

Each pair is an action keyword followed by a key string, a list of key strings,
or NIL to unbind it. Supply (KEYS . DESCRIPTION) to replace its help text.
New actions need no declaration. Later assignments take shared key events
from their previous actions, leaving those actions' descriptions intact."
  (when (oddp (length bindings))
    (error 'configuration-error :message "SETKEY requires action and binding pairs."))
  (let ((table (alexandria:copy-hash-table (config :keybinds))))
    (loop for (action binding) on bindings by (lambda (tail) (rest (rest tail)))
          for entry = (if (and (consp binding) (stringp (rest binding)))
                          binding
                          (cons binding (rest (gethash action table))))
          for labels = (terminal-keybinds--labels (first entry))
          do (unless (and (keywordp action) (proper-list-p labels))
               (error 'configuration-error :message (format nil "Invalid binding for ~S." action)))
             (let ((events (remove nil (mapcar #'terminal-keybinds--event labels))))
               (loop for other being the hash-keys of table using (hash-value previous)
                     unless (eq other action)
                       do (let* ((labels (terminal-keybinds--labels (first previous)))
                                 (kept   (remove-if (lambda (label)
                                                      (member (terminal-keybinds--event label) events :test #'equal))
                                                    labels)))
                            (unless (equal kept labels)
                              (setf (gethash other table) (cons kept (rest previous)))))))
             (setf (gethash action table) entry))
    (setf (config :keybinds) table)))

(-> terminal-keybinds-snapshot (hash-table) list)
(defun terminal-keybinds-snapshot (bindings)
  "Return the bindings as sorted, portable (ACTION KEYS DESCRIPTION) rows."
  (sort (loop for action being the hash-keys of bindings using (hash-value entry)
              collect (list action (first entry) (rest entry)))
        #'string< :key #'first))

(-> application-help--keybinds-document (configuration) string)
(defun application-help--keybinds-document (configuration)
  "Describe the terminal bindings in CONFIGURATION."
  (let ((bindings (config :keybinds configuration)))
    (with-output-to-string (stream)
      (format stream "## Terminal keybindings~%~%")
      (loop for (action keys description) in (terminal-keybinds-snapshot bindings)
            for labels = (terminal-keybinds--labels keys)
            do (format stream "- ~A: ~A~@[. ~A~]~%"
                       (application-help--inline-code (format nil ":~(~A~)" action))
                       (if labels
                           (format nil "~{~A~^, ~}" (mapcar #'application-help--inline-code labels))
                           "Unbound")
                       description))
      (format stream "
In your `tui.lisp`, use `setkey` to replace an action's keys. Give it `nil` to
unbind the action, or a `(keys . description)` pair to edit its help text.

```lisp
(setkey :escape \"Ctrl-G\" :toggle-sidebar '(\"Ctrl-X\" . \"Show or hide channels.\"))
```

Keys that decode to the same event share a binding. The last assignment wins.
Modified keys require terminal support."))))
