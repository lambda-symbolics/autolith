(in-package #:autolith)

;;;; -- World CLI --

(-> main--world-configuration () configuration)
(defun main--world-configuration ()
  "Read local client configuration without loading the server extensions for this site."
  (let ((configuration (configuration-create :defer-provider-validation-p t)))
    (configuration-ensure-directories configuration)
    configuration))

(-> main--map-catalogue (t function &key (:runtime-p boolean)) null)
(defun main--map-catalogue (connection function &key runtime-p)
  "Call FUNCTION on each row of one consistent paged catalogue."
  (loop with revision = nil
        with topology = nil
        for offset = 0 then next
        for page = (world-mux-call connection ':catalogue
                                   :fields (append (list :offset offset)
                                                   (when runtime-p (list :runtime-p t))
                                                   (when revision
                                                     (list :revision revision :topology-revision topology))))
        for next = (getf page :next-offset)
        do (when (getf page :stale-p)
             (error 'configuration-error :message "The catalogue changed while listing it. Retry the command."))
           (setf revision (getf page :revision)
                 topology (getf page :topology-revision))
           (map nil function (getf page :records))
        while next)
  nil)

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
     (let ((connection (world-startup-connect (main--world-configuration))))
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
       (let ((connection (world-startup-connect (main--world-configuration))))
         (unless connection
           (error 'configuration-error :message "No world server is running; start it with autolith start."))
         (unwind-protect
              (let ((reply (world-mux-call connection ':tell
                                           :fields (list :channel (first arguments) :text (second arguments)))))
                (world-terminal--write-styled-line
                 *standard-output*
                 (list (terminal-span ':notice
                                      (format nil "· sent to ~A"
                                              (conversation-identifier-display (getf reply :channel-id)))))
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

(-> main--world-stop-command () clingon:command)
(defun main--world-stop-command ()
  "Return the command that waits for the world server to confirm shutdown."
  (make-command
   :name        "stop"
   :description "stop the world server and its hosted channels"
   :handler
   (lambda (command)
     (main--world-no-arguments command "stop")
     (let ((connection (world-startup-connect (main--world-configuration))))
       (if connection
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
              (world-mux-close connection))
            (world-terminal--write-styled-line
             *standard-output* (list (terminal-span ':notice "· no world server is running"))
             (world-terminal--status-output-styled-p *standard-output*)))))))

(-> main--new-detached (pathname) null)
(defun main--new-detached (directory)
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


;;;; -- Independent Clients --

(-> main--client-command () clingon:command)
(defun main--client-command ()
  "Return the external client command."
  (make-command
   :name        "client"
   :description "launch a trusted program with the local world endpoint and access token on standard input"
   :usage       "[--immutable] -- PROGRAM [ARG ...]"
   :handler     (lambda (command)
                  (declare (ignore command))
                  (error 'configuration-error :message "Use client [--immutable] -- PROGRAM [ARG ...]."))))

(-> main--launch-client-program (list list integer) integer)
(defun main--launch-client-program (arguments locator version)
  "Launch the program specified by ARGUMENTS, write the locator frame to standard input, and return the exit status."
  (let ((process    (handler-case
                        (uiop:launch-program arguments :input ':stream :element-type '(unsigned-byte 8)
                                                       :output ':interactive :error-output ':interactive)
                      (error ()
                        (error 'configuration-error :message "Could not launch the client program."))))
        (finished-p nil))
    (unwind-protect
         (handler-case
             (let ((input (uiop:process-info-input process)))
               (unwind-protect
                    (world-frame-write input
                                       (list :endpoint :host (getf locator :host)
                                             :port (getf locator :port) :token (getf locator :token)
                                             :version version :server-id (getf locator :server-id)))
                 (close input :abort t))
               (prog1 (uiop:wait-process process)
                 (setf finished-p t)))
           (error ()
             (error 'configuration-error :message "Could not deliver the world endpoint or collect the client program's exit status.")))
      (unless finished-p
        ; mallet:suppress no-ignore-errors -- the child may already have exited
        (ignore-errors (uiop:terminate-process process :urgent t))
        (uiop:wait-process process)))))

(-> main--run-independent-client (list configuration &key (:immutable-p boolean)) integer)
(defun main--run-independent-client (arguments configuration &key immutable-p)
  "Verify the local server and pass its endpoint to the client program in ARGUMENTS.
If IMMUTABLE-P is true, require an immutable server. Return the client exit status."
  (let* ((locator (world-startup-ensure-locator configuration :immutable-p immutable-p))
         (status  (world-startup--locator-status locator)))
    (unless (and status (not (getf status :stopping-p))
                 (equal (getf status :server-id) (getf locator :server-id)))
      (error 'configuration-error :message "Could not verify the local world endpoint."))
    (when (and immutable-p (not (eq (getf locator :immutable-p) t)))
      (error 'configuration-error
             :message "Could not verify that the local world is immutable. Stop it and retry."))
    (main--launch-client-program arguments locator 1)))
