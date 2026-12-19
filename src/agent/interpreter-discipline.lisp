(in-package #:autolith)

;;;; -- Tool Request Discipline --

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

(-> interpreter-discipline-context (request-context) list)
(defun interpreter-discipline-context (request)
  "Return turn-scoped context contributions from Komissar reprimands."
  (unless (request-context-compaction-p request)
    (loop for reprimand in
          (komissar:inspect-history
           (interpreter-discipline--turn-history (request-context-conversation request))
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
