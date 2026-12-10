(in-package #:autolith)

;;;; -- Terminal Keybindings --

(defparameter *terminal-keybind-defaults*
  '((:submit ("Enter" "Ctrl-J" "Ctrl-M") "Submit the draft or accept the selection.")
    (:insert-newline ("Shift-Enter" "Alt-Enter" "Ctrl-Enter") "Insert a newline.")
    (:complete ("Tab" "Ctrl-I") "Complete or cycle forward. If there are no candidates, submit or queue a complete draft.")
    (:complete-previous ("Shift-Tab") "Cycle backward through candidates.")
    (:escape ("Escape") "Close the menu or cancel the current turn.")
    (:interrupt ("Ctrl-C") "Detach from the channel or interrupt a prompt.")
    ((:control #\z) ("Ctrl-Z") "Detach from the channel." :detach)
    (:end-of-input ("Ctrl-D") "Delete at the cursor or end input when the draft is empty.")
    ((:control #\v) ("Ctrl-V") "Read the following input as a literal paste." :paste-burst)
    (:left ("Left" "Ctrl-B") "Move left by one character.")
    (:right ("Right" "Ctrl-F") "Move right by one character.")
    (:word-left ("Ctrl-Left" "Alt-Left" "Alt-B") "Move left by one word.")
    (:word-right ("Ctrl-Right" "Alt-Right" "Alt-F") "Move right by one word.")
    (:home ("Home" "Ctrl-A") "Move to the start of the visual row.")
    (:end ("End" "Ctrl-E") "Move to the end of the visual row.")
    (:up ("Up") "Move up a visual row or recall earlier input.")
    (:down ("Down") "Move down a visual row or recall later input.")
    (:history-previous ("Ctrl-P") "Recall earlier input.")
    (:history-next ("Ctrl-N") "Recall later input.")
    (:backspace ("Backspace") "Delete the preceding character.")
    (:delete ("Delete") "Delete the following character.")
    (:kill-word ("Ctrl-W" "Ctrl-Backspace" "Alt-Backspace") "Delete the preceding word.")
    (:kill-word-right ("Alt-D") "Delete the following word.")
    (:kill-line ("Ctrl-U") "Delete back to the start of the line.")
    (:kill-to-end ("Ctrl-K") "Delete to the end of the line.")
    (:page-up ("PageUp") "Scroll up one transcript page.")
    (:page-down ("PageDown") "Scroll down one transcript page.")
    (:previous-section ("Ctrl-PageUp") "Jump to the previous message.")
    (:next-section ("Ctrl-PageDown") "Jump to the next message.")
    (:scroll-top ("Ctrl-Home") "Jump to the oldest retained transcript row.")
    (:scroll-bottom ("Ctrl-End") "Jump to the latest transcript row.")
    (:clear-screen ("Ctrl-L") "Redraw the screen.")
    ((:control #\s) ("Ctrl-S") "Toggle the sidebar in a hosted channel." :toggle-sidebar)
    (:focus-next ("Ctrl-Space" "Ctrl-Tab") "Move focus between the sidebar and the channel."))
  "Each row names a decoded event, its usual key labels, its action description,
and, when different from the event, its action.")

(-> terminal-keybinds--action (list) keyword)
(defun terminal-keybinds--action (row)
  "Return the action of a default binding ROW."
  (or (fourth row) (first row)))

(-> terminal-keybinds--event (string) t)
(defun terminal-keybinds--event (label)
  "Return the decoded event named by LABEL, or NIL if Autolith cannot bind it."
  (or (first (find-if (lambda (row) (member label (second row) :test #'string-equal))
                     *terminal-keybind-defaults*))
      (when (and (= (length label) 6) (string-equal label "Ctrl-" :end1 5)
                 (find (char-downcase (char label 5)) "abcdefghijklmnopqrstuvwxyz"))
        (let* ((code  (- (char-code (char-downcase (char label 5))) 96))
               (event (read-event :stream (make-string-input-stream (string (code-char code))))))
          (when (consp event)
            event)))))

(-> terminal-keybinds--event-labels (t) list)
(defun terminal-keybinds--event-labels (event)
  "Return the key labels that share the decoded EVENT."
  (or (second (assoc event *terminal-keybind-defaults* :test #'equal))
      (when (consp event)
      (list (format nil "Ctrl-~A" (char-upcase (second event)))))))

(-> terminal-keybinds-create (&optional list) clinedi:keymap)
(defun terminal-keybinds-create (&optional overrides)
  "Build a Clinedi keymap with OVERRIDES of the form (\"Key\" :ACTION).

An override replaces the binding for every key that decodes to the same event.
Use :IGNORE to disable that event. Signal CONFIGURATION-ERROR for an invalid
or duplicate override."
  (let ((keymap (clinedi:make-keymap
                 :bindings (loop for row in *terminal-keybind-defaults*
                                 collect (cons (first row) (terminal-keybinds--action row)))))
        (seen   nil))
    (dolist (entry overrides keymap)
      (unless (and (proper-list-p entry) (= (length entry) 2) (stringp (first entry)))
        (error 'configuration-error :message "Each keybinding must be (\"Key\" :ACTION)."))
      (destructuring-bind (label action) entry
        (let ((event (terminal-keybinds--event label)))
          (unless event
            (error 'configuration-error :message (format nil "Unknown key ~S." label)))
          (unless (or (eq action ':ignore)
                      (find action *terminal-keybind-defaults* :key #'terminal-keybinds--action))
            (error 'configuration-error :message (format nil "Unknown keybinding action for ~S." label)))
          (when (member event seen :test #'equal)
            (error 'configuration-error :message (format nil "Duplicate binding for ~S or one of its aliases." label)))
          (push event seen)
          (clinedi:keymap-bind keymap event action))))))

(defparameter *terminal-keybinds-default* (terminal-keybinds-create)
  "The default mapping from decoded events to terminal actions.")

(-> terminal-keybinds-action (clinedi:keymap t) t)
(defun terminal-keybinds-action (keymap event)
  "Resolve EVENT in KEYMAP. Pass unbound events and their payloads through."
  (multiple-value-bind (action bound-p)
      (clinedi:keymap-lookup keymap event)
    (if bound-p action event)))

(-> terminal-keybinds-labels (clinedi:keymap keyword) list)
(defun terminal-keybinds-labels (keymap action)
  "Return the key labels for ACTION, with each event's usual label first."
  (loop for (event . command) in (sort (clinedi:keymap-bindings keymap) #'string<
                                      :key (lambda (binding)
                                             (or (first (terminal-keybinds--event-labels (first binding))) "")))
        when (eq action command)
          append (copy-list (terminal-keybinds--event-labels event))))

(-> terminal-keybinds--read (pathname) clinedi:keymap)
(defun terminal-keybinds--read (pathname)
  "Read the one bounded data form at PATHNAME and build its keymap."
  (let* ((grammar (make-source-grammar
                   :label                  "Terminal keybindings"
                   :keywords               (cons ':ignore (mapcar #'terminal-keybinds--action
                                                                  *terminal-keybind-defaults*))
                   :maximum-depth          3
                   :maximum-nodes          512
                   :allowed-atom-predicate (lambda (atom) (or (null atom) (stringp atom) (keywordp atom)))))
         (form    (read-source-file pathname grammar :maximum-octets 16384)))
    (unless (proper-list-p form)
      (error 'configuration-error :message "Keybindings must be a list of (\"Key\" :ACTION) entries."))
    (terminal-keybinds-create form)))

(-> terminal-keybinds--file-version (pathname) list)
(defun terminal-keybinds--file-version (pathname)
  "Return the kind, identity, and times of the file at PATHNAME, or NIL if absent."
  (when-let ((status (platform-path-status *platform* pathname :follow-links-p t)))
    (list (platform-file-status-kind status)
          (platform-file-status-identity status)
          (platform-file-status-modification-time status)
          (platform-file-status-change-time status)
          (platform-file-status-size status))))

(-> terminal-keybinds-source ((option configuration)) function)
(defun terminal-keybinds-source (configuration)
  "Return a reader for CONFIGURATION's keymap and any configuration error.

Cache the result until the configuration file changes. Use defaults if the
file is missing or invalid, or if CONFIGURATION is NIL."
  (let ((pathname       (when configuration (merge-pathnames "keybinds.sexp" (config :config-root configuration))))
        (cached-version nil)
        (keymap         *terminal-keybinds-default*)
        (failure        nil)
        (lock           (make-lock "Terminal keybindings")))
    (lambda ()
      (with-lock-held (lock)
        (handler-case
            (let ((version (when pathname (terminal-keybinds--file-version pathname))))
              (unless (and (equal version cached-version) (or version (null failure)))
                (setf cached-version version
                      failure        nil
                      keymap         *terminal-keybinds-default*)
                (when version
                  (unless (eq (first version) ':file)
                    (error 'configuration-error :message "Keybindings must be in a regular file."))
                  (setf keymap (terminal-keybinds--read pathname)))))
          ((or file-error configuration-error sexp-config-error) (condition)
            (setf failure condition))
          (platform-error (condition)
            (setf cached-version nil
                  keymap         *terminal-keybinds-default*
                  failure        condition)))
        (values keymap failure)))))
