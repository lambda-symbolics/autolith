(in-package #:autolith)

(-> main/world-no-arguments (clingon:command string) null)
(defun main/world-no-arguments (command name)
  "Reject positional arguments to the world command NAME."
  (when (command-arguments command)
    (error 'configuration-error :message (format nil "~A accepts no arguments." name)))
  nil)

(-> main/world-statuses (t) list)
(defun main/world-statuses (connection)
  "Return hosted channel rows from one consistent catalogue stream."
  (let ((statuses nil))
    (main/map-catalogue connection (lambda (row) (push row statuses)) :runtime-p t)
    (nreverse statuses)))

(-> main/world-print-status (t &key (:channels-p boolean)) null)
(defun main/world-print-status (connection &key channels-p)
  "Print the observed server header and optional hosted channel statuses."
  (let ((statuses (when connection (main/world-statuses connection))))
    (when connection
      (world-client-print-server (world-mux-call connection ':status) (length statuses) *standard-output*))
    (when channels-p
      (world-terminal-print-statuses statuses)))
  nil)

(-> main/world-status-command () clingon:command)
(defun main/world-status-command ()
  "Return the status command, which lists hosted channels by catalogue page."
  (make-command
   :name        "status"
   :description "show the world server and the channels it hosts"
   :handler
   (lambda (command)
     (main/world-no-arguments command "status")
     (let ((connection (world-startup-connect (main/world-configuration))))
       (unwind-protect
             (main/world-print-status connection :channels-p t)
         (when connection (world-mux-close connection)))))))

(-> main/world-channel-id (t &optional (option string)) string)
(defun main/world-channel-id (connection &optional designator)
  "Resolve DESIGNATOR, or select the sole hosted channel."
  (if designator
      (progn
        (unless connection
          (error 'configuration-error :message (format nil "No hosted channel matches ~S." designator)))
        (getf (world-mux-call connection ':resolve :fields (list :designator designator)) :channel-id))
      (let ((statuses (when connection (main/world-statuses connection))))
        (cond
          ((null statuses)
           (error 'configuration-error :message "No channel is hosted."))
          ((rest statuses)
           (error 'configuration-error
                  :message (format nil "Several channels are hosted; name one: ~{~A~^, ~}."
                                   (sort (mapcar (lambda (status)
                                                   (conversation-identifier-display (getf status :channel-id)))
                                                 statuses)
                                         #'string<))))
          (t
           (getf (first statuses) :channel-id))))))

(-> main/world-channel-command (string string keyword) clingon:command)
(defun main/world-channel-command (name description method)
  "Return a command that selects a hosted channel and issues METHOD."
  (make-command
   :name        name
   :description description
   :usage       "[TARGET]"
   :handler
   (lambda (command)
     (let ((arguments (command-arguments command)))
       (unless (member (length arguments) '(0 1))
         (error 'configuration-error
                :message (format nil "~A accepts at most one channel or agent designator." name)))
       (let ((connection (world-startup-connect (main/world-configuration))))
         (unwind-protect
              (let ((channel (main/world-channel-id connection (first arguments))))
                (world-mux-call connection method :channel-id channel)
                (world-terminal/write-styled-line
                 *standard-output*
                 (list (terminal-span ':dim "· ")
                       (terminal-span ':plain "channel ")
                       (terminal-span ':code (conversation-identifier-display channel))
                       (terminal-span ':plain (ecase method
                                               (:detach
                                                " detaches from its terminal")
                                               (:pause
                                                " pauses"))))
                 (world-terminal/status-output-styled-p *standard-output*)))
           (when connection (world-mux-close connection))))))))

(defclass terminal-tell-subscription (channel-subscription)
  ()
  (:documentation "A terminal client subscription for the duration of one Tell command."))

(defmethod channel-subscription-present-event ((subscription terminal-tell-subscription) event)
  "Leave presentation empty after the subscription processes settlement for EVENT."
  (declare (ignore subscription event))
  nil)

(-> main/world-delete-terminal () stream)
(defun main/world-delete-terminal ()
  "Return the interactive query stream or refuse to open a channel for Delete."
  (unless (interactive-stream-p *query-io*)
    (error 'configuration-error :message "Delete requires an interactive terminal."))
  *query-io*)

(-> main/world-confirm-delete (list stream) boolean)
(defun main/world-confirm-delete (scope stream)
  "Show SCOPE on STREAM and return true only for the explicit answer Delete."
  (format stream "~&Delete ~A? These channels will be deleted:~%~{  ~A~%~}Type Delete to confirm: "
          (terminal-delete-label scope) (getf scope :channels))
  (finish-output stream)
  (equal (read-line stream nil nil) "Delete"))

(-> main/world-tell (world-mux-connection string string) (values string keyword))
(defun main/world-tell (connection designator text)
  "Send TEXT to DESIGNATOR, or ask locally and await the final receipt for Delete."
  (multiple-value-bind (delete-p target) (terminal-delete-invocation text)
    (let* ((terminal     (when delete-p (main/world-delete-terminal)))
           (opened       (world-mux-call connection ':open :fields (list :channel designator)))
           (channel      (getf opened :channel-id))
           (subscription (make-instance 'terminal-tell-subscription
                                        :connection connection
                                        :identifier channel
                                        :topics     (if terminal (cons ':work-finished *application-interaction-topics*)
                                                        '(:work-finished))
                                        :fields     (list :incarnation (getf opened :incarnation) :approves-p t))))
      (unwind-protect
           (progn
             (channel-subscription-attach subscription)
             (cond
               (terminal
                (let* ((route (terminal-delete-route subscription))
                       (scope (terminal-delete-resolve subscription route target)))
                  (if (main/world-confirm-delete scope terminal)
                      (let* ((ticket  (terminal-delete-begin subscription route ':delete-channel
                                                            :fields (terminal-delete-fields scope)))
                             (receipt (terminal-delete-await route ticket scope)))
                        (values (getf receipt :target) ':deleted))
                      (values channel ':cancelled))))
               (t
                (if (input-lisp-p text)
                    (channel-subscription-await-submission subscription text)
                    (channel-subscription-submit subscription text :steer-p t))
                (values channel ':sent))))
        (channel-subscription-close subscription)))))

(-> main/world-tell-command () clingon:command)
(defun main/world-tell-command ()
  "Return the command for sending a user message to a channel."
  (make-command
   :name        "tell"
   :description "send a user message to a channel"
   :usage       "TARGET MESSAGE"
   :handler
   (lambda (command)
     (let ((arguments (command-arguments command)))
       (unless (= 2 (length arguments))
         (error 'configuration-error :message "tell takes a channel or agent designator and one quoted message."))
       (let ((connection (world-startup-connect (main/world-configuration) :capabilities '(:approvals))))
         (unless connection
           (error 'configuration-error :message "No world server is running; start it with autolith start."))
         (unwind-protect
               (multiple-value-bind (channel status) (main/world-tell connection (first arguments) (second arguments))
                 (world-terminal/write-styled-line
                  *standard-output*
                  (list (terminal-span ':notice
                                       (case status
                                         (:sent
                                          (format nil "· sent to ~A" (conversation-identifier-display channel)))
                                         (:deleted
                                          (format nil "· deleted ~A" (conversation-identifier-display channel)))
                                         (:cancelled
                                          "· deletion cancelled"))))
                  (world-terminal/status-output-styled-p *standard-output*)))
           (world-mux-close connection)))))))

(-> main/world-start-command () clingon:command)
(defun main/world-start-command ()
  "Return the command for starting the world without a channel."
  (make-command
   :name        "start"
   :description "start the world server in the background"
   :handler
   (lambda (command)
     (main/world-no-arguments command "start")
     (let ((connection (world-startup-connect (main/world-configuration) :start-p t)))
       (unwind-protect (main/world-print-status connection)
         (world-mux-close connection))))))

(-> main/world-stop-command () clingon:command)
(defun main/world-stop-command ()
  "Return the command that waits for the world server to confirm shutdown."
  (make-command
   :name        "stop"
   :description "stop the world server and its hosted channels"
   :handler
   (lambda (command)
     (main/world-no-arguments command "stop")
     (let ((connection (world-startup-connect (main/world-configuration))))
       (if connection
            (unwind-protect
                 (progn
                   (world-terminal/write-styled-line
                    *standard-output*
                    (list (terminal-span ':dim "· ")
                          (terminal-span ':notice "stopping all channels and terminating the world server"))
                    (world-terminal/status-output-styled-p *standard-output*))
                   (force-output *standard-output*)
                   (unless (eq (getf (world-mux-call connection ':stop) :status) ':stopped)
                     (error 'configuration-error :message "The world did not confirm shutdown."))
                   (world-terminal/write-styled-line
                    *standard-output* (list (terminal-span ':success "· world server stopped"))
                    (world-terminal/status-output-styled-p *standard-output*))
                   (force-output *standard-output*))
              (world-mux-close connection))
            (world-terminal/write-styled-line
             *standard-output* (list (terminal-span ':notice "· no world server is running"))
             (world-terminal/status-output-styled-p *standard-output*)))))))

(-> main/call-with-new-channel (pathname list function) t)
(defun main/call-with-new-channel (directory launch function)
  "Open a fresh channel for DIRECTORY with LAUNCH. Call FUNCTION with the connection, channel ID and incarnation."
  (let* ((configuration   (main/world-configuration))
         (permission-mode (or (config :permission-mode configuration) ':ask))
         (connection      (world-startup-connect configuration :start-p          t
                                                                :permission-mode permission-mode
                                                                :immutable-p     (getf launch :immutable-p))))
    (unwind-protect
         (multiple-value-bind (identifier started-p incarnation)
             (world-client-open connection :directory directory :new-p t
                                           :permission-mode permission-mode
                                           :launch          launch)
           (declare (ignore started-p))
           (funcall function connection identifier incarnation))
      (world-mux-close connection))))

(defmethod main/new-detached ((directory pathname) (launch list))
  "Create a fresh channel for DIRECTORY with the options LAUNCH without opening a view."
  (main/call-with-new-channel
   directory launch
   (lambda (connection identifier incarnation)
     (declare (ignore connection incarnation))
     (world-terminal/write-styled-line
      *standard-output* (channel-open-instruction identifier)
      (world-terminal/status-output-styled-p *standard-output*))))
  nil)

(-> main/run-job (clingon:command) integer)
(defun main/run-job (command)
  "Run one assignment from COMMAND in the current directory and return the exit status."
  (let ((launch (main/launch-options command :permission-mode (getopt* command ':permissions)))
        (text   (run-job-prompt command)))
    (handler-case
        (main/call-with-new-channel
         (uiop:getcwd) launch
         (lambda (connection channel incarnation)
           (run-job-submit connection :channel channel :incarnation incarnation :text text)))
      ((or autolith-error world-protocol-error) (condition)
        (format *error-output* "run-job: ~A~%" condition)
        1))))

(-> main/run-job-command () clingon:command)
(defun main/run-job-command ()
  "Return the command for one noninteractive assignment."
  (make-command
   :name             "run-job"
   :description      "run one prompt in a new channel and print the final answer"
   :usage            "[PROMPT]"
   :long-description "Pass one quoted prompt or redirect standard input. The entire input is one message."
   :handler
   (lambda (command)
     (let ((status (main/run-job command)))
       (unless (zerop status) (uiop:quit status))))))

(-> main/world-commands () list)
(defun main/world-commands ()
  "Return the usage and world management commands in help order."
  (list (main/usage-command)
        (main/world-status-command)
        (main/world-tell-command)
        (main/run-job-command)
        (main/world-channel-command "detach" "detach a hosted channel from its terminal" ':detach)
        (main/world-channel-command "pause" "pause a hosted channel" ':pause)
        (main/world-start-command)
        (main/world-stop-command)))

(setf *main-world-commands-function* #'main/world-commands)
