(in-package #:autolith)

;;;; -- World Client --

;;; A terminal is a client of the world server. It finds the server through
;;; the world endpoint record, starts the server when none answers, asks it
;;; to open a channel, and attaches to that channel's endpoint like any
;;; world-terminal client. The server outlives the terminal.

(-> world-client-entry (configuration) (option cons))
(defun world-client-entry (configuration)
  "Return the reachable world endpoint entry of CONFIGURATION, or NIL.

Records of dead processes are removed on the way."
  (let ((directory (world-endpoint-directory configuration)))
    (image-daemon:daemon-registry-reconcile directory)
    (loop for entry in (image-daemon:daemon-registry-discover directory)
          when (handler-case
                   (world-terminal-query-record entry ':status)
                 (world-terminal-error ()
                   nil))
            return entry)))

(-> world-client-start-server
    (configuration &key (:permission-mode keyword) (:immutable-p boolean)
                        (:attach-expected-p boolean))
    cons)
(defun world-client-start-server
    (configuration &key (permission-mode ':ask) immutable-p (attach-expected-p t))
  "Start CONFIGURATION's world server and return its endpoint entry.

Without ATTACH-EXPECTED-P no terminal is about to attach, as for autolith start."
  (world-startup-spawn-fresh configuration
                                  :permission-mode   permission-mode
                                  :immutable-p       immutable-p
                                  :pristine-p        (equal *world-image-selection* "pristine")
                                  :attach-expected-p attach-expected-p)
  (or (world-client-entry configuration)
      (error 'world-terminal-error
             :message   "The world server started but its endpoint does not answer."
             :operation ':spawn)))

(-> world-client--entry
    (configuration &key (:permission-mode keyword) (:immutable-p boolean)
                        (:attach-expected-p boolean))
    cons)
(defun world-client--entry
    (configuration &key (permission-mode ':ask) immutable-p (attach-expected-p t))
  "Return the world server's endpoint entry: the one answering, or a new server's.

A server that holds the world without answering, as during a checkpoint, is
waited for rather than doubled. Cancellation is checked between attempts.
If two clients start a server each, the launch that loses the world's lease
fails, and its client then waits for the winner like any other.
A server of another installation is never joined. It is replaced if it hosts
no channel. Otherwise, signal world-server-installation-error."
  (loop
    (let* ((entry  (world-client-entry configuration))
           (status (and entry (world-client--status entry))))
      (world-terminal-client-check-cancellation)
      (cond
        ((and status (world-client--foreign-server-p configuration status))
         (world-client--retire-foreign-server entry status))
        (entry
         (return entry))
        ((not (world-server-running-p configuration))
         (channel-loading-report 1 "Starting world server and checking registered channels")
         (handler-case
             (return (world-client-start-server configuration
                                                :permission-mode   permission-mode
                                                :immutable-p       immutable-p
                                                :attach-expected-p attach-expected-p))
           (world-terminal-error (condition)
             ;; Another client's server took the lease meanwhile: join it.
             (unless (world-server-running-p configuration)
               (error condition)))))
        (t
         (sleep 0.25))))))

(-> world-client--status (cons) (option cons))
(defun world-client--status (entry)
  "Return the status of the world server at ENTRY, or NIL if it does not answer."
  (handler-case
      (getf (rest (world-terminal-query-record entry ':status)) :status)
    (world-terminal-error ()
      nil)))

(-> world-client--foreign-server-p (configuration cons) boolean)
(defun world-client--foreign-server-p (configuration status)
  "Return whether STATUS describes a world server of another Autolith installation.

Another installation has another Autolith version or another source root than
CONFIGURATION. A server that does not report its source root is compared by
version only."
  (let ((source-root (getf (rest status) :source-root)))
    (not (and (equal (getf (rest status) :autolith-version) *autolith-version*)
              (or (null source-root)
                  (equal source-root (namestring (config :source-root configuration))))))))

(-> world-client--retire-foreign-server (cons cons) null)
(defun world-client--retire-foreign-server (entry status)
  "Stop the world server of another installation that ENTRY and STATUS describe.

Wait briefly if the server stops already or a channel starts in it. Stop the
server and confirm that its process exited if it hosts no channel. Otherwise,
signal world-server-installation-error."
  (let ((version     (getf (rest status) :autolith-version))
        (source-root (getf (rest status) :source-root))
        (channels    (getf (rest status) :channels)))
    (cond
      ((or (getf (rest status) :stopping-p)
           (some #'world-client--startup-pending-p (getf (rest status) :startups)))
       (sleep 0.25))
      (channels
       (error 'world-server-installation-error
              :operation        ':open
              :autolith-version version
              :source-root      source-root
              :channel-count    (length channels)
              :message
              (format nil "The world server of Autolith ~A~@[ at ~A~] hosts ~D channel~:P. ~
                           Run autolith stop, then start Autolith again."
                      version source-root (length channels))))
      (t
       (channel-loading-report 1 (format nil "Stopping the world server of Autolith ~A" version))
       (world-terminal-query-record entry ':stop)
       (world-client--confirm-exit (getf (rest (rest entry)) :pid)))))
  nil)

(-> world-client--startup-pending-p (list) boolean)
(defun world-client--startup-pending-p (startup)
  "Return whether the channel STARTUP that a server status reports has not settled."
  (not (member (getf startup :phase) '(:ready :failed))))

(-> world-client-open
    (configuration &key (:directory (or null string pathname)) (:channel (option string))
                        (:permission-mode keyword) (:immutable-p boolean)
                        (:pick-channel-p boolean)
                        (:launch list) (:new-p boolean)
                        (:mcp-servers list) (:switch-p boolean)
                        (:inbox-p boolean) (:latest-p boolean)
                        (:attach-expected-p boolean) (:endpoint-handoff-p boolean))
    (values string boolean (option cons)))
(defun world-client-open
    (configuration &key directory channel (permission-mode ':ask) immutable-p
                        pick-channel-p launch new-p mcp-servers
                        inbox-p latest-p
                        switch-p (attach-expected-p t) endpoint-handoff-p)
  "Open CHANNEL, or a channel for DIRECTORY, in CONFIGURATION's world server.

INBOX-P opens the person's inbox. LATEST-P selects the latest durable
channel for DIRECTORY regardless of residency or attachment status.
NEW-P opens a new channel for DIRECTORY instead of its latest one.
MCP-SERVERS, an editor's server declarations in portable form, join
the tools of a channel that starts for this open. SWITCH-P says a terminal
moves here from another channel, so a channel that starts for it skips its
startup presentation.
The first client starts the server; later ones find it running. Without
ATTACH-EXPECTED-P, the client does not open a terminal afterward. LAUNCH is
the plist of launch options this start stated explicitly; a new channel
takes them, and a channel already served refuses the ones it cannot change.
Return the session identifier and whether the server started the channel for
this open. If ENDPOINT-HANDOFF-P is true, the third value is an endpoint entry
for the first attachment, or NIL if the server did not supply a valid record."
  (channel-loading-report 1 "Connecting to world")
  (let ((image-daemon:*daemon-connect-timeout-seconds* nil))
    (multiple-value-bind (rows columns)
        (terminal-current-size)
      (loop
        (world-terminal-client-check-cancellation)
        (let* ((entry    (world-client--entry configuration
                                              :permission-mode   permission-mode
                                              :immutable-p       immutable-p
                                              :attach-expected-p attach-expected-p))
               (response
                 (handler-case
                     ;; Wait for the answer instead of sending the open again.
                     ;; The first open can be slow because it migrates every
                     ;; conversation, and a second open could start another channel.
                      (progn
                       (channel-loading-report 2 "Selecting an available channel")
                       (world-terminal-query-record
                        entry ':open
                        (append (when channel
                                  (list :channel channel))
                                (when directory
                                  (list :directory (namestring directory)))
                                (when inbox-p (list :inbox-p t))
                                (when latest-p (list :latest-p t))
                                (when launch
                                  (list :launch launch))
                                (when new-p
                                  (list :new-p t))
                                (when mcp-servers
                                  (list :mcp-servers (json-encode (coerce mcp-servers 'vector))))
                                (when switch-p
                                  (list :switch-p t))
                                (when (and attach-expected-p endpoint-handoff-p)
                                  (list :endpoint-handoff-p t))
                                (list :progress-p      t
                                      :permission-mode permission-mode
                                      :pick-channel-p  (not (null pick-channel-p))
                                      :rows            rows
                                      :columns         columns
                                      :styled-p        (not (null (terminal-environment-styling-p)))))))
                   (world-terminal-error (condition)
                     ;; Only an explicit rejection establishes that retrying is safe.
                     ;; A transport failure may follow an accepted mutating open.
                     (world-terminal-client-check-cancellation)
                     (if (world-terminal-error-retry-p condition)
                        nil
                        (error condition))))))
          (if response
              (let ((identifier (getf (rest response) :session-id)))
                (unless (non-empty-string-p identifier)
                  (error 'world-terminal-error
                         :message   "The world server did not name the opened channel."
                         :operation ':open))
                (when attach-expected-p
                  (channel-loading-report 6 "Attaching terminal"))
                (return (values identifier (not (null (getf (rest response) :started-p)))
                                (when (and attach-expected-p endpoint-handoff-p)
                                  (world-terminal--handoff-entry configuration identifier
                                                                 (getf (rest response) :endpoint))))))
              (sleep 0.5)))))))


;;;; -- Scripted Input --

;;; A start whose standard input is not a terminal reads its input from it:
;;; each line is one submission, and a line opening a Lisp form continues
;;; until the form closes. The channel runs each submission to its end before
;;; the next, and the transcript goes to standard output as plain text.

(defclass script-channel-subscription (channel-subscription)
  ((output :initarg :output :reader script-channel-subscription-output :type stream
           :documentation "The plain transcript destination."))
  (:documentation "A plain-text client with shared channel lifecycle and submission admission."))

(-> world-client--next-submission (stream) (option string))
(defun world-client--next-submission (stream)
  "Read the next submission from STREAM, or return NIL at its end.

Blank lines submit nothing. A line that opens a Lisp form takes the lines
after it until the form closes or the input ends."
  (loop
    (let ((line (read-line stream nil nil)))
      (cond
        ((null line)
         (return nil))
        ((zerop (length (string-trim '(#\Space #\Tab #\Return) line)))
         nil)
        (t
         (let ((text line))
            (loop while (application-lisp-input-incomplete-p text)
                 do (let ((next (read-line stream nil nil)))
                      (unless next
                        (return))
                      (setf text (format nil "~A~%~A" text next))))
           (return (string-right-trim '(#\Return) text))))))))

(-> world-client--script-event (list stream) null)
(defun world-client--script-event (event output)
  "Write the part of channel EVENT a plain transcript shows to OUTPUT."
  (let ((fields (rest event)))
    (case (first event)
      (:present
       (let ((text (getf fields :text)))
         (when (stringp text)
           (fresh-line output)
           (write-string text output)
           (fresh-line output))))
      (:text
       (let ((delta (getf fields :delta)))
         (when (stringp delta)
           (write-string delta output))))
      (:status
       (case (getf fields :status)
         (:assistant-response-persisted
          (fresh-line output))
         (:tool-call-started
          (fresh-line output)
          (format output "● ~A~%" (getf (getf fields :details) :tool))))))
    (force-output output))
  nil)

(defmethod channel-subscription-present-event ((subscription script-channel-subscription) event)
  "Render one ordered channel event before acknowledging it."
  (world-client--script-event event (script-channel-subscription-output subscription)))

(-> world-client-run-script
    (configuration &key (:input stream) (:output stream) (:conversation-id (option string))
                         (:permission-mode keyword) (:immutable-p boolean) (:launch list)
                         (:latest-p boolean))
    null)
(defun world-client-run-script
    (configuration &key (input *standard-input*) (output *standard-output*) conversation-id
                        (permission-mode ':ask) immutable-p launch latest-p)
  "Run INPUT's submissions, waiting for each submission's own completion."
  (multiple-value-bind (channel started-p)
      (world-client-open configuration :directory       (config :working-directory configuration)
                                       :channel         conversation-id
                                       :new-p           (and (null conversation-id) (not latest-p))
                                       :latest-p        latest-p
                                       :permission-mode permission-mode
                                       :immutable-p     immutable-p
                                       :launch          launch)
    (let ((subscription (make-instance 'script-channel-subscription
                                       :identifier    channel
                                       :configuration configuration
                                       :started-p     started-p
                                       :name          "script"
                                       :approves-p    nil
                                       :output        output)))
      (unwind-protect
           (progn
             (channel-subscription-attach subscription)
             (loop for text = (world-client--next-submission input)
                   while text
                   do (with-lock-held ((channel-subscription-event-lock subscription))
                        (fresh-line output)
                        (format output "› ~A~%" text)
                        (force-output output))
                     (channel-subscription-await-submission subscription text)))
        (channel-subscription-close subscription))))
  nil)


;;;; -- Command-Line Entry --

(-> world-client--print-absent (stream) null)
(defun world-client--print-absent (stream)
  "Report on STREAM that no world server is reachable."
  (world-terminal--write-styled-line
   stream
   (list (terminal-span ':notice "· no world server is running"))
   (world-terminal--status-output-styled-p stream))
  nil)

(-> world-client-print-server (configuration stream) null)
(defun world-client-print-server (configuration stream)
  "Write one line about CONFIGURATION's world server on STREAM: its process, version and open channels.

Nothing is written while no server runs."
  (when-let ((entry (world-client-entry configuration)))
    (let ((status (getf (rest (world-terminal-query-record entry ':status)) :status)))
      (world-terminal--write-styled-line
       stream
       (list (terminal-span ':notice "· world server PID ")
             (terminal-span ':success (princ-to-string (getf (rest status) :pid)))
             (terminal-span ':notice
                            (format nil ", Autolith ~A, ~D open channel~:P~:[~;, stopping~]"
                                    (getf (rest status) :autolith-version)
                                    (length (getf (rest status) :channels))
                                    (getf (rest status) :stopping-p))))
       (world-terminal--status-output-styled-p stream))))
  nil)

(-> world-client--start-command () clingon:command)
(defun world-client--start-command ()
  "Return the start command, starting the world server in the background."
  (make-command
   :name        "start"
   :description "start the world server in the background"
   :handler
   (lambda (command)
     (when (command-arguments command)
       (error 'world-terminal-error
               :message  "start accepts no arguments."
              :operation ':arguments))
     (let ((configuration (world-terminal--client-configuration)))
       (world-client--entry configuration :attach-expected-p nil)
       (world-client-print-server configuration *standard-output*)))))

(-> world-client--tell-command () clingon:command)
(defun world-client--tell-command ()
  "Return the tell command, sending a channel a message as the person."
  (make-command
   :name        "tell"
   :description "send a channel a message, as you would with (tell)"
   :usage       "TARGET MESSAGE"
   :handler
   (lambda (command)
     (let ((arguments (command-arguments command)))
       (unless (= (length arguments) 2)
         (error 'world-terminal-error
                 :message  "tell takes a channel or agent designator and one quoted message."
                :operation ':arguments))
       (let* ((configuration (world-terminal--client-configuration))
              (entry         (or (world-client-entry configuration)
                                 (error 'world-terminal-error
                                         :message  "No world server is running; start it with autolith start."
                                        :operation ':tell)))
              (answer        (rest (world-terminal-query-record
                                    entry ':tell (list :channel (first arguments)
                                                       :text    (second arguments))))))
         (world-terminal--write-styled-line
          *standard-output*
          (list (terminal-span ':notice
                               (format nil "· sent to ~A"
                                       (conversation-identifier-display (getf answer :channel)))))
          (world-terminal--status-output-styled-p *standard-output*)))))))

(defparameter *world-client-stop-timeout* 60
  "Seconds to wait for the recorded world server process to exit after accepting stop.")

(-> world-client--observe-exit (t) (member :dead :alive :unknown))
(defun world-client--observe-exit (pid)
  "Observe PID until absence or a monotonic deadline; return its last state.
PID liveness cannot establish process identity after PID reuse. Invalid PIDs
and inspection failures yield :UNKNOWN, never confirmed exit."
  (unless (typep pid '(integer 1 *))
    (return-from world-client--observe-exit ':unknown))
  (let ((deadline (+ (get-internal-real-time)
                    (* (max 0 *world-client-stop-timeout*)
                       internal-time-units-per-second))))
    (loop
      (let* ((state     (handler-case (ls-compat.posix:process-state pid)
                          (error () ':unknown)))
             (remaining (/ (- deadline (get-internal-real-time))
                           internal-time-units-per-second)))
        (when (or (eq state ':dead) (<= remaining 0))
          (return state))
        (sleep (min 0.05 remaining))))))

(-> world-client--confirm-exit (t) null)
(defun world-client--confirm-exit (pid)
  "Wait until the world server process PID exits.

Signal world-terminal-error if the exit cannot be confirmed."
  (case (world-client--observe-exit pid)
    (:dead
     nil)
    (:alive
     (error 'world-terminal-error
            :operation ':stop
            :message   (format nil "Could not confirm world server exit: recorded PID ~D is still present (possibly reused)."
                               pid)))
    (otherwise
     (error 'world-terminal-error
            :operation ':stop
            :message   (format nil "Could not confirm world server exit for recorded PID ~S."
                               pid))))
  nil)

(-> world-client--stop-server (cons stream) null)
(defun world-client--stop-server (entry stream)
  "Ask ENTRY to stop, report progress on STREAM, and confirm its process has exited."
  (world-terminal--print-response (world-terminal-query-record entry ':stop) stream)
  (force-output stream)
  (world-client--confirm-exit (getf (rest (rest entry)) :pid))
  (world-terminal--write-styled-line
   stream
   (list (terminal-span ':success "· world server stopped"))
   (world-terminal--status-output-styled-p stream))
  (force-output stream)
  nil)

(-> world-client--stop-command () clingon:command)
(defun world-client--stop-command ()
  "Return the stop command, stopping the world server and its channels."
  (make-command
   :name        "stop"
   :description "stop the world server and every channel it hosts"
   :handler
   (lambda (command)
     (when (command-arguments command)
       (error 'world-terminal-error
               :message  "stop accepts no arguments."
              :operation ':arguments))
     (let* ((configuration (world-terminal--client-configuration))
            (entry         (world-client-entry configuration)))
       (if entry
            (world-client--stop-server entry *standard-output*)
           (world-client--print-absent *standard-output*))))))


;;;; -- Conditions --

(define-condition world-server-installation-error (world-terminal-error)
  ((autolith-version
    :initarg       :autolith-version
    :reader        world-server-installation-error-autolith-version
    :type          (option string)
    :documentation "The Autolith version that the running world server reports.")
   (source-root
    :initarg       :source-root
    :initform      nil
    :reader        world-server-installation-error-source-root
    :type          (option string)
    :documentation "The source root that the running world server reports, or NIL if it reports none.")
   (channel-count
    :initarg       :channel-count
    :reader        world-server-installation-error-channel-count
    :type          (integer 1)
    :documentation "The number of channels that the running world server hosts."))
  (:documentation
   "A world server of another Autolith installation hosts channels, so a client does not replace it."))
