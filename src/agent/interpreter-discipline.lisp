(in-package #:autolith)

;;;; -- Tool Request Discipline --

;; The path policy variables are defined later in the system.
(declaim (special *tool-path-blacklist* *protected-folder-warning*))

(defparameter *interpreter-discipline-policy* (komissar:default-policy)
  "The Komissar policy used for tool requests in the current turn.")

(-> interpreter-discipline--history-entries (json-object timestamp) list)
(defun interpreter-discipline--history-entries (item timestamp)
  "Return tool and parsed shell entries for a function-call ITEM at TIMESTAMP."
  (when (equal (json-get item "type") "function_call")
    (let* ((name      (function-call-canonical-name item))
           (encoded   (json-get item "arguments"))
           (arguments (and (stringp encoded)
                           (handler-case (json-decode encoded)
                             (json-error () nil))))
           (command   (and (string= name "shell.run")
                           (json-object-p arguments)
                           (json-get arguments "command"))))
      (cons (komissar:make-tool-request :name name :timestamp timestamp :arguments arguments)
            (when (stringp command)
              ;; A malformed shell request must not suppress advice for other calls.
              (handler-case
                  (list (komissar:make-shell-request
                         :source command :commands (komissar:parse-shell-command command)))
                (komissar:shell-parse-error () nil)))))))

(-> interpreter-discipline--turn-history (conversation) list)
(defun interpreter-discipline--turn-history (conversation)
  "Return timestamped tool and parsed shell history in current-turn order."
  (let ((history nil))
    (block turn
      (conversation-map-records-reverse
       conversation
       (lambda (record)
         (when (conversation-replay--user-turn-record-p record)
           (return-from turn nil))
         (when (eq (first record) ':provider-item)
           (let* ((fields (rest record))
                  (item   (json-decode (getf fields :wire-json))))
             (dolist (entry (reverse (interpreter-discipline--history-entries
                                      item (getf fields :time))))
               (push entry history)))))))
    history))

(defparameter *protected-folder-refusal-instruction*
  "Protected folders are forbidden. Do not read, write, list, traverse or otherwise access them through tools, shell commands, Lisp forms or delegated work. Do not try to bypass the restriction with another spelling, tool or agent. If a request requires access, say that you cannot and will not access protected folders."
  "The model instruction for the configured protected-folder policy.")

(-> interpreter-discipline--path-boundary-p (character) boolean)
(defun interpreter-discipline--path-boundary-p (character)
  "Return true if CHARACTER separates a literal path from surrounding command text."
  (not (or (alphanumericp character) (find character '(#\_ #\- #\. #\/ #\\)))))

(-> interpreter-discipline--literal-path-mentioned-p (string string) boolean)
(defun interpreter-discipline--literal-path-mentioned-p (text path)
  "Return true if TEXT contains PATH itself or a descendant at word boundaries."
  (let ((name (string-right-trim '(#\/ #\\) path)))
    (and (plusp (length name))
         (loop with start = 0
               for position = (search name text :start2 start)
               while position
               for end = (+ position (length name))
               thereis (and (or (zerop position)
                                (interpreter-discipline--path-boundary-p (char text (1- position))))
                            (or (= end (length text))
                                (find (char text end) '(#\/ #\\))
                                (interpreter-discipline--path-boundary-p (char text end))))
               do (setf start (1+ position)))
         t)))

(-> interpreter-discipline--command-words (string) list)
(defun interpreter-discipline--command-words (source)
  "Return command words, redirection targets and fragments from embedded command text."
  (labels ((parsed-words (text)
             (handler-case
                 (loop for command in (komissar:parse-shell-command text)
                       append (append (komissar:shell-command-words command)
                                      (mapcar #'komissar:shell-redirection-target
                                              (komissar:shell-command-redirections command))))
               (komissar:shell-parse-error ()
                 (list text)))))
    (loop for word in (parsed-words source)
          when (stringp word)
            append (append (list word) (parsed-words word)
                           (uiop:split-string
                            word :separator '(#\Space #\Tab #\Newline #\Return #\' #\"
                                              #\( #\) #\; #\| #\& #\< #\> #\=))))))

(-> interpreter-discipline--protected-path-p (string pathname) boolean)
(defun interpreter-discipline--protected-path-p (word directory)
  "Return true if WORD resolves to a protected path beneath DIRECTORY."
  (let ((path (handler-case
                  (uiop:ensure-pathname
                    (platform-pathname
                     (configuration--expanded-working-directory
                      (if (uiop:string-prefix-p "workspace:" word)
                          (resource-uri-decode word (nth-value 1 (resource-uri-parse word)))
                          word)))
                   :defaults directory :ensure-absolute t)
                (error ()
                  nil))))
    (when path
      (handler-case
          (progn (tool-path-blacklist-check path) nil)
        (tool-path-blacklisted ()
          t)
        (file-error ()
          nil)))))

(-> interpreter-discipline--argument-strings (t) list)
(defun interpreter-discipline--argument-strings (value)
  "Return string values from decoded tool arguments, including nested forms."
  (typecase value
    (string
      (list value))
    (hash-table
      (loop for item being the hash-values of value
            append (interpreter-discipline--argument-strings item)))
    (vector
      (loop for item across value
            append (interpreter-discipline--argument-strings item)))
    (list
      (loop for item in value
            append (interpreter-discipline--argument-strings item)))))

(-> interpreter-discipline--protected-command-p (list t request-context) boolean)
(defun interpreter-discipline--protected-command-p (history model request)
  "Return true if a tool request in HISTORY mentions a configured protected path."
  (declare (ignore model))
  (when *tool-path-blacklist*
    (let ((spellings         (append (mapcar (lambda (path) (etypecase path
                                                             (string
                                                              path)
                                                             (pathname
                                                              (uiop:native-namestring path))))
                                            *tool-path-blacklist*)
                                     (mapcar #'uiop:native-namestring (tool-path-blacklist--roots))))
          (default-directory (config :working-directory (request-context-configuration request))))
      (some (lambda (entry)
              (let* ((arguments (komissar:tool-request-arguments entry))
                     (sources   (interpreter-discipline--argument-strings arguments))
                     (directory (and (string= (komissar:tool-request-name entry) "shell.run")
                                     (json-object-p arguments) (json-get arguments "directory")))
                     (working-directory
                       (if (non-empty-string-p directory)
                           (handler-case
                               (uiop:ensure-pathname
                                (platform-pathname (configuration--expanded-working-directory directory))
                                :defaults default-directory :ensure-absolute t :ensure-directory t)
                             (error ()
                               default-directory))
                           default-directory)))
                (labels ((candidate-p (word)
                           (and (plusp (length word))
                                (interpreter-discipline--protected-path-p
                                 word (if (uiop:string-prefix-p "workspace:" word)
                                          default-directory
                                          working-directory)))))
                  (or (and sources (string= (komissar:tool-request-name entry) "shell.run")
                           (interpreter-discipline--protected-path-p
                            (uiop:native-namestring working-directory) default-directory))
                      (some (lambda (source)
                              (or (some (lambda (path)
                                          (interpreter-discipline--literal-path-mentioned-p source path))
                                        spellings)
                                  (candidate-p source)
                                  (some #'candidate-p (interpreter-discipline--command-words source))))
                            sources)))))
            history))))

(-> interpreter-discipline--policy () komissar:policy)
(defun interpreter-discipline--policy ()
  "Return the configured Komissar policy with a warning for the matched protected folder."
  (if *tool-path-blacklist*
      (komissar:make-policy
       :rules (append
               (komissar:policy-rules *interpreter-discipline-policy*)
               (loop for entry in *tool-path-blacklist*
                     for root in (tool-path-blacklist--roots)
                     collect
                     (let ((folder entry))
                       (komissar:make-rule
                        :identifier "protected-folder-access"
                        :instruction
                        (format nil "A tool request in this turn mentioned the protected folder '~A'. Access is forbidden in every permission mode. Do not access or mention this folder. Continue your work outside it."
                                (uiop:native-namestring root))
                        :predicate
                        (lambda (history model request)
                          (let ((*tool-path-blacklist* (list folder)))
                            (interpreter-discipline--protected-command-p history model request)))
                        :history-kind ':tool :priority 90)))))
      *interpreter-discipline-policy*))

(-> interpreter-discipline-context (request-context) list)
(defun interpreter-discipline-context (request)
  "Return turn-scoped context contributions from Komissar reprimands."
  (unless (request-context-compaction-p request)
    (loop for reprimand in
          (komissar:inspect-history
           (interpreter-discipline--turn-history (request-context-conversation request))
           :model   (config :model (request-context-configuration request))
           :context request
            :policy (interpreter-discipline--policy))
          for identifier = (komissar:reprimand-identifier reprimand)
          collect (make-context-contribution
                   :identifier        identifier
                   :instruction       (komissar:reprimand-instruction reprimand)
                   :priority          (komissar:reprimand-priority reprimand)
                   :lifetime          ':turn
                   :class             ':mandatory
                   :deduplication-key identifier))))

(-> protected-folders-context (request-context) (option context-contribution))
(defun protected-folders-context (request)
  "Return mandatory refusal instructions for the configured protected folders."
  (declare (ignore request))
  (when *tool-path-blacklist*
    (make-context-contribution
     :identifier        "protected-folders"
     :instruction       (format nil "~A~@[~%~A~]~2%Protected path patterns, quoted as data:~%~S"
                                *protected-folder-refusal-instruction*
                                (when *protected-folder-warning*
                                  "Kernel protection is unavailable. The same restrictions apply to all tools.")
                                *tool-path-blacklist*)
     :priority 100 :lifetime ':while-relevant :class ':mandatory
     :deduplication-key "protected-folders")))

(register-context-contributor "protected-folders" 'protected-folders-context :source ':built-in)

(register-context-contributor "interpreter-discipline"
                              'interpreter-discipline-context
                              :source ':built-in)
