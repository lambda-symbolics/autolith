(in-package #:autolith)

(-> main--world-no-arguments (clingon:command string) null)
(defun main--world-no-arguments (command name)
  "Reject positional arguments to the world command NAME."
  (when (command-arguments command)
    (error 'configuration-error :message (format nil "~A accepts no arguments." name)))
  nil)

(-> main--world-statuses (t) list)
(defun main--world-statuses (connection)
  "Return hosted channel rows from one consistent catalogue stream."
  (let ((statuses nil))
    (main--map-catalogue connection (lambda (row) (push row statuses)) :runtime-p t)
    (nreverse statuses)))

(-> main--world-print-status (t &key (:channels-p boolean)) null)
(defun main--world-print-status (connection &key channels-p)
  "Print the observed server header and optional hosted channel statuses."
  (let ((statuses (when connection (main--world-statuses connection))))
    (when connection
      (world-client-print-server (world-mux-call connection ':status) (length statuses) *standard-output*))
    (when channels-p
      (world-terminal-print-statuses statuses)))
  nil)

(-> main--world-status-command () clingon:command)
(defun main--world-status-command ()
  "Return the status command, which lists hosted channels by catalogue page."
  (make-command
   :name        "status"
   :description "show the world server and the channels it hosts"
   :handler
   (lambda (command)
     (main--world-no-arguments command "status")
     (let ((connection (handler-case (world-startup-connect (main--world-configuration))
                         (world-previous-server (condition)
                           (format *error-output* "~&~A~%" (main--startup-error-text condition))
                           (uiop:quit 64)))))
       (unwind-protect
             (main--world-print-status connection :channels-p t)
         (when connection (world-mux-close connection)))))))

(-> main--world-channel-id (t &optional (option string)) string)
(defun main--world-channel-id (connection &optional designator)
  "Resolve DESIGNATOR, or select the sole hosted channel."
  (if designator
      (progn
        (unless connection
          (error 'configuration-error :message (format nil "No hosted channel matches ~S." designator)))
        (getf (world-mux-call connection ':resolve :fields (list :designator designator)) :channel-id))
      (let ((statuses (when connection (main--world-statuses connection))))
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

(-> main--world-channel-command (string string keyword) clingon:command)
(defun main--world-channel-command (name description method)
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
       (let ((connection (world-startup-connect (main--world-configuration))))
         (unwind-protect
              (let ((channel (main--world-channel-id connection (first arguments))))
                (world-mux-call connection method :channel-id channel)
                (world-terminal--write-styled-line
                 *standard-output*
                 (list (terminal-span ':dim "· ")
                       (terminal-span ':plain "channel ")
                       (terminal-span ':code (conversation-identifier-display channel))
                       (terminal-span ':plain (ecase method
                                               (:detach
                                                " detaches from its terminal")
                                               (:pause
                                                " pauses"))))
                 (world-terminal--status-output-styled-p *standard-output*)))
           (when connection (world-mux-close connection))))))))

(-> main--world-tell-command () clingon:command)
(defun main--world-tell-command ()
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
       (let ((connection (world-startup-connect (main--world-configuration) :capabilities '(:approvals))))
         (unless connection
           (error 'configuration-error :message "No world server is running; start it with autolith start."))
         (unwind-protect
              (let ((channel (world-client-tell connection (first arguments) (second arguments))))
                (world-terminal--write-styled-line
                 *standard-output*
                 (list (terminal-span ':notice
                                      (format nil "· sent to ~A" (conversation-identifier-display channel))))
                 (world-terminal--status-output-styled-p *standard-output*)))
           (world-mux-close connection)))))))

(-> main--world-start-command () clingon:command)
(defun main--world-start-command ()
  "Return the command for starting the world without a channel."
  (make-command
   :name        "start"
   :description "start the world server in the background"
   :handler
   (lambda (command)
     (main--world-no-arguments command "start")
     (let ((connection (world-startup-connect (main--world-configuration) :start-p t)))
       (unwind-protect (main--world-print-status connection)
         (world-mux-close connection))))))

;; Remove this request with the 0.76 registry reader in 0.78.0.
(-> main--stop-previous-server (configuration list) null)
(defun main--stop-previous-server (configuration endpoint)
  "Ask the older server to stop and wait for it to release the world lease."
  (let ((pid (getf endpoint :pid)))
    (format t "· Stopping the older Autolith server (PID ~D).~%" pid)
    (force-output)
    (unless (equal (handler-case
                       (image-daemon:daemon-call (getf endpoint :port) (getf endpoint :token) ':stop
                                                 :request-tag         ':world-terminal-request
                                                 :response-deadline-p nil)
                     (error ()
                       nil))
                   '(:ok :operation :stop :session-id "world"))
      (error 'configuration-error :message "The older server did not acknowledge the stop request."))
    (loop while (and (world-server-running-p configuration)
                     (platform-process-alive-p *platform* pid))
          do (sleep 0.05))
    (format t "· World server stopped.~%")))

(-> main--world-stop-command () clingon:command)
(defun main--world-stop-command ()
  "Return the command that waits for the world server to confirm shutdown."
  (make-command
   :name        "stop"
   :description "stop the world server and its hosted channels"
   :handler
   (lambda (command)
     (main--world-no-arguments command "stop")
     (let* ((configuration (main--world-configuration))
            (connection    (handler-case (world-startup-connect configuration)
                             (world-previous-server (condition)
                               condition))))
       (cond
         ((typep connection 'world-previous-server)
          (main--stop-previous-server configuration (world-previous-server-endpoint connection)))
         (connection
            (unwind-protect
                 (progn
                   (world-terminal--write-styled-line
                    *standard-output*
                    (list (terminal-span ':dim "· ")
                          (terminal-span ':notice "stopping all channels and terminating the world server"))
                    (world-terminal--status-output-styled-p *standard-output*))
                   (force-output *standard-output*)
                   (unless (eq (getf (world-mux-call connection ':stop) :status) ':stopped)
                     (error 'configuration-error :message "The world did not confirm shutdown."))
                   (world-terminal--write-styled-line
                    *standard-output* (list (terminal-span ':success "· world server stopped"))
                    (world-terminal--status-output-styled-p *standard-output*))
                   (force-output *standard-output*))
              (world-mux-close connection)))
         (t
            (world-terminal--write-styled-line
             *standard-output* (list (terminal-span ':notice "· no world server is running"))
             (world-terminal--status-output-styled-p *standard-output*))))))))

(defmethod main--new-detached ((directory pathname))
  "Create a fresh channel for DIRECTORY without opening a view."
  (let* ((configuration   (main--world-configuration))
         (permission-mode (or (config :permission-mode configuration) ':ask))
         (connection      (world-startup-connect configuration :start-p t :permission-mode permission-mode)))
    (unwind-protect
         (let ((identifier (world-client-open connection :directory directory :new-p t
                                                        :permission-mode permission-mode)))
           (world-terminal--write-styled-line
            *standard-output* (channel-open-instruction identifier)
            (world-terminal--status-output-styled-p *standard-output*)))
      (world-mux-close connection)))
  nil)

(-> main--world-commands () list)
(defun main--world-commands ()
  "Return the usage and world management commands in help order."
  (list (main--usage-command)
        (main--world-status-command)
        (main--world-tell-command)
        (main--world-channel-command "detach" "detach a hosted channel from its terminal" ':detach)
        (main--world-channel-command "pause" "pause a hosted channel" ':pause)
        (main--world-start-command)
        (main--world-stop-command)))

(setf *main-world-commands-function* #'main--world-commands)
