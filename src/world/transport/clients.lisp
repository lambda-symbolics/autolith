(in-package #:autolith)

;;;; -- Structured Client Protocol --

;;; A structured client opens a channel's world-terminal endpoint with the :client
;;; operation, naming itself with :name and saying with :approves-p whether
;;; it answers approvals and with :evaluates-p whether it evaluates Common
;;; Lisp forms, and keeps the connection. The server answers with
;;;
;;;   (:attached :client-id ID :session-id CHANNEL :state STATE)
;;;
;;; and from then on writes the channel's events: (:record :record RECORD),
;;; (:text :delta TEXT), (:reasoning :delta TEXT), (:status :status STATUS
;;; :details DETAILS), (:present :text TEXT), (:approval :id ID :kind KIND
;;; :title TITLE :entry TEXT :options OPTIONS), (:approval-settled :id ID
;;; :value CHOICE), (:work-finished :kind KIND :outcome OUTCOME :idle-p
;;; IDLE-P) and (:state :state STATE). A client that evaluates is also sent
;;; (:evaluation :id ID :forms SOURCES [:restart NAME] [:restart-value
;;; SOURCE]). The client writes commands, each with an :id it chooses:
;;;
;;;   (:submit :id N :text TEXT [:images PATHNAMES] [:steer-p BOOLEAN])
;;;   (:cancel :id N)
;;;   (:answer :id N :approval ID :value CHOICE)
;;;   (:evaluated :id N :evaluation ID :succeeded-p BOOLEAN :text TEXT)
;;;   (:mode :id N :value MODE)
;;;   (:state :id N)
;;;   (:invoke :id N :arguments ENCODED-NATIVE-ARGUMENTS)
;;;
;;; A client that says :presents-p when it attaches, with the :rows and
;;; :columns of its pane, renders the channel itself: it receives the
;;; channel's (:ui :operation OPERATION ...) presentation events, reads its
;;; own keys, and also writes
;;;
;;;   (:input :id N :action ACTION [:text TEXT] [:images PATHNAMES])
;;;   (:event :id N :event EVENT), a key for the channel's open picker
;;;   (:geometry :id N :rows ROWS :columns COLUMNS)
;;;   (:input-history :id N :start START :limit LIMIT)
;;;   (:detach :id N), before it leaves a channel that is to keep running
;;;
;;; One that also says :watches-p only watches: the channel is not laid out
;;; for its pane, asks it nothing, and refuses its input.
;;;
;;; and the server answers each with (:reply :id N :ok T ...) or
;;; (:reply :id N :error MESSAGE), in order with the events. An operation
;;; runs on a thread of its own, since it may wait for the channel while the
;;; channel waits for the client; its reply may come after later ones. A submit's reply
;;; carries :BUSY-P, whether the channel has work after it: when it does not,
;;; the submission ran at once or its work already finished, and its
;;; :WORK-FINISHED event came before the reply.
;;;
;;; Client and server may be of different versions. Each side reads the
;;; fields it knows and ignores the rest, a command the server does not know
;;; gets an error reply, an event the client does not know is its to ignore,
;;; and a packet that cannot be decoded at all is skipped. None of these ends
;;; the connection.

(defparameter *world-terminal-client-permission-modes* '(:ask :auto :sandboxed :full-access)
  "The permission modes a structured client may select for its channel.")


;;;; -- Serving --

(-> world-terminal--serve-client (channel-endpoint list &key (:socket t) (:stream stream)) null)
(defun world-terminal--serve-client (session request &key socket stream)
  "Serve REQUEST's structured client on STREAM until it disconnects."
  (unless (world-terminal--valid-request-p request session)
    (daemon-write-packet stream (list :error :message "The world-terminal request was rejected."))
    (return-from world-terminal--serve-client nil))
  (let* ((application (channel-endpoint-application session))
         (arguments   (world-terminal--request-field request :arguments))
         (name        (getf arguments :name))
         (client      (channel-client-create
                       :name                 (if (non-empty-string-p name) name "client")
                       :approves-p           (getf arguments :approves-p t)
                       :evaluates-p          (not (null (getf arguments :evaluates-p)))
                       :cancels-evaluation-p (eq (getf arguments :cancels-evaluation-p) t)
                       :presents-p           (not (null (getf arguments :presents-p)))
                       :watches-p            (not (null (getf arguments :watches-p)))
                       :pid                  (let ((pid (getf arguments :client-pid)))
                                               (and (typep pid '(integer 1)) pid))
                       :stream               stream
                       :socket               socket
                       :transport-lock       (image-daemon:daemon-runtime-lock session)))
         (inputs      (make-instance 'client-input-queue)))
    (unwind-protect
         (progn
           (when (channel-client-controls-p client)
             (world-terminal--client-geometry application arguments))
           (handler-case
               (application-clients-add
                application client
                :after-sequence (getf arguments :after-sequence)
                :attached       (list :attached
                                      :client-id      (channel-client-identifier client)
                                      :session-id     (image-daemon:daemon-runtime-identifier session)
                                      :server-version *autolith-version*
                                      :state          (world-terminal-status-snapshot session)))
             (world-terminal-error (condition)
              (daemon-write-packet stream (list :error  :message (autolith-error-message condition)
                                               :retry-p (world-terminal-error-retry-p condition)))
              (return-from world-terminal--serve-client nil)))
           (application-clients-note-controller application client)
           (when (channel-client-controls-p client)
             ;; A terminal shows the channel from now on.
             (application-sync-window-title application)
             (application-world-attached application))
           ;; A client of another version may send what this one cannot read:
           ;; an undecodable packet is skipped and a malformed command dropped.
           (loop for command = (handler-case (daemon-read-decodable-packet stream)
                                 (error ()
                                   nil))
                 while (and command (not (channel-client-closed-p client)))
                 do (when (world-terminal-message-p command)
                      (application-clients-note-controller application client)
                      (world-terminal--run-client-command session command
                                                      :client client
                                                      :inputs inputs))))
      (client-input-queue-close inputs)
      (channel-client-close client)))
  nil)

(-> world-terminal--queued-input-p (list) boolean)
(defun world-terminal--queued-input-p (command)
  "Return true when client COMMAND is input that waits its turn: every action but cancelling."
  (and (eq (first command) ':input)
       (not (eq (getf (rest command) :action) ':escape))))

(-> world-terminal--client-geometry (application list) null)
(defun world-terminal--client-geometry (application arguments)
  "Lay APPLICATION's presentation out for a client whose pane has ARGUMENTS' :ROWS and :COLUMNS."
  (when-let ((presentation (application-presentation application)))
    (channel-presentation-set-geometry presentation
                                       :rows     (getf arguments :rows)
                                       :columns  (getf arguments :columns)
                                       :styled-p (getf arguments :styled-p t)))
  nil)


;;;; -- Ordered Input --

(defparameter *client-input-queue-count-limit* 32
  "Maximum input commands waiting behind a client's active command.")

(defparameter *client-input-queue-character-limit* 262144
  "Maximum serialized characters retained by a client's waiting input commands.")

(defclass client-input-queue ()
  ((lock
    :initform      (make-lock "Autolith client input")
    :reader        client-input-queue-lock
    :documentation "The lock guarding the waiting input.")
   (condition-variable
    :initform      (make-condition-variable :name "Autolith client input")
    :reader        client-input-queue-condition-variable
    :documentation "Signaled when input arrives or the queue closes.")
   (functions
    :initform      (make-deque)
    :reader        client-input-queue-functions
    :documentation "The input not yet run, oldest first.")
   (characters
    :initform      0
    :accessor      client-input-queue-characters
    :type          (integer 0)
    :documentation "The serialized character weight of queued, not active, commands.")
   (running-p
    :initform      nil
    :accessor      client-input-queue-running-p
    :type          boolean
    :documentation "Whether the worker has taken a command that may not cooperate with closure.")
   (thread
    :initform      nil
    :accessor      client-input-queue-thread
    :documentation "The thread running the input, started with the first one.")
   (closed-p
    :initform      nil
    :accessor      client-input-queue-closed-p
    :type          boolean
    :documentation "Whether the client left."))
  (:documentation "One client's input, run in the order it arrived on a thread beside the connection's reader."))

(-> client-input-queue--run (client-input-queue) null)
(defun client-input-queue--run (queue)
  "Run QUEUE's input in order, marking active work separately from an idle worker."
  (loop
    (let ((entry (with-lock-held ((client-input-queue-lock queue))
                   (loop
                     (cond
                       ((client-input-queue-closed-p queue)
                        (return nil))
                       ((not (deque-empty-p (client-input-queue-functions queue)))
                        (let ((entry (deque-pop-front (client-input-queue-functions queue))))
                          (decf (client-input-queue-characters queue) (rest entry))
                          (setf (client-input-queue-running-p queue) t)
                          (return entry)))
                       (t
                        (condition-wait (client-input-queue-condition-variable queue)
                                        (client-input-queue-lock queue))))))))
      (unless entry
        (return nil))
      (unwind-protect (funcall (first entry))
        (with-lock-held ((client-input-queue-lock queue))
          (setf (client-input-queue-running-p queue) nil))))))

(-> client-input-queue-push (client-input-queue function &key (:characters (integer 0))) keyword)
(defun client-input-queue-push (queue function &key (characters 0))
  "Admit FUNCTION with its serialized weight, or return :CLOSED or :OVERFLOW without retaining it."
  (with-lock-held ((client-input-queue-lock queue))
    (cond
      ((client-input-queue-closed-p queue)
       ':closed)
      ((or (>= (deque-count (client-input-queue-functions queue)) *client-input-queue-count-limit*)
           (> (+ (client-input-queue-characters queue) characters)
              *client-input-queue-character-limit*))
       ':overflow)
      (t
       (deque-push-back (client-input-queue-functions queue) (cons function characters))
       (incf (client-input-queue-characters queue) characters)
       (unless (client-input-queue-thread queue)
         (setf (client-input-queue-thread queue)
               (make-thread (lambda () (client-input-queue--run queue))
                            :name "Autolith client input")))
       (condition-notify (client-input-queue-condition-variable queue))
       ':accepted))))

(-> client-input-queue-close (client-input-queue) null)
(defun client-input-queue-close (queue)
  "Discard queued input and join an idle worker; active input is allowed to finish independently."
  (let ((idle nil))
    (with-lock-held ((client-input-queue-lock queue))
      (setf (client-input-queue-closed-p queue) t
            (client-input-queue-characters queue) 0
            idle (and (not (client-input-queue-running-p queue))
                      (client-input-queue-thread queue)))
      (deque-clear (client-input-queue-functions queue))
      (condition-notify (client-input-queue-condition-variable queue)))
    (when (and idle (not (eq idle (current-thread))))
      (join-thread idle)))
  nil)

(defparameter *world-terminal-watching-client-commands* '(:state :client-state :input-history :transcript-history)
  "The commands a client that only watches a channel may send: those that change nothing.")

(-> world-terminal--run-client-command
    (channel-endpoint list &key (:client channel-client) (:inputs client-input-queue)) null)
(defun world-terminal--run-client-command (session command &key client inputs)
  "Run COMMAND for CLIENT and queue its reply: at once, beside the reader, or on a thread of its own.

An operation may wait for an approval answered on this connection, so it gets
a thread. Input may run a command that asks this client a question, so it
runs beside the reader through INPUTS, in the order it arrived. Each command
is this call's own, however many the reader takes meanwhile."
  (flet ((reply ()
           (channel-client-enqueue
            client (world-terminal--client-reply session command
                                             :attachment (channel-client-attachment client)
                                             :watching-p (channel-client-watches-p client)))))
    (cond
      ((assoc (first command) *application-client-methods*)
       (make-thread #'reply :name "Autolith client operation"))
      ((world-terminal--queued-input-p command)
       (unless (eq (client-input-queue-push
                    inputs #'reply :characters (length (image-daemon:daemon-packet-string command)))
                   ':accepted)
         (channel-client-enqueue
          client (list :reply :id (getf (rest command) :id)
                       :error "The client input queue is full or closed."))))
      (t
       (reply))))
  nil)

(-> world-terminal--client-reply
    (channel-endpoint list
     &key (:attachment (option image-daemon:attachment)) (:watching-p boolean))
    list)
(defun world-terminal--client-reply (session packet &key attachment watching-p)
  "Run the client command PACKET in SESSION's channel and return its reply.

ATTACHMENT is the one the command came over, which an evaluation's answer is
checked against. A client that only watches, as WATCHING-P says, is refused
whatever would change the channel."
  (let ((identifier (getf (rest packet) :id)))
    (handler-case
        (progn
          (when (and watching-p
                     (not (member (first packet) *world-terminal-watching-client-commands*)))
            (error 'world-terminal-error
                   :message    "A client that only watches a channel sends it nothing."
                   :operation  ':client
                   :session-id (image-daemon:daemon-runtime-identifier session)))
          (let* ((native-p  (assoc (first packet) *application-client-methods*))
                 (arguments (nthcdr 3 packet))
                 (decoded   (if native-p
                                (progn
                                  (unless (and (= (length arguments) 2) (eq (first arguments) ':arguments))
                                    (application-client-wire--reject))
                                  (application-client-wire-decode (second arguments)))
                                arguments))
                 (fields    (world-terminal--client-command session (first packet) decoded
                                                            :attachment attachment)))
            (when native-p
              (setf (getf fields :result) (application-client-wire-encode (getf fields :result))))
            (list* :reply :id identifier :ok t fields)))
      (error (condition)
        (list :reply :id identifier
              :error (bounded-string (princ-to-string condition) :limit 1000))))))

(-> world-terminal--client-command
    (channel-endpoint t list &key (:attachment (option image-daemon:attachment))) list)
(defun world-terminal--client-command (session command arguments &key attachment)
  "Run client COMMAND with ARGUMENTS in SESSION's channel and return the reply's extra fields."
  (let* ((application (channel-endpoint-application session))
         (controller  (application-input-controller application)))
    (flet ((refuse (message)
             (error 'world-terminal-error
                    :message    message
                    :operation  ':client
                    :session-id (image-daemon:daemon-runtime-identifier session))))
      (case command
        (:submit
         (let ((text   (getf arguments :text))
               (images (getf arguments :images)))
           (unless (and controller (stringp text) (listp images) (every #'stringp images))
             (refuse "A submit carries text and optional image pathnames."))
           (if (and (not (non-empty-string-p text)) (null images))
               (application-clients-publish
                application (list :work-finished :kind ':submission
                                  :submission (getf arguments :submission) :outcome ':done))
               (application-input-controller--handle-submission
                controller
                (user-message-input-create
                 :text            text
                 :image-pathnames (mapcar #'image-input-validate-pathname images)
                 :submission      (getf arguments :submission))
                :steer-p (not (null (getf arguments :steer-p)))))
           (list :busy-p (application-input-controller-busy-p controller))))
        (:cancel
         (list :accepted-p
               (and controller
                    (not (null (application-input-controller--request-active-turn-cancellation
                                controller))))))
        (:answer
         (let ((approval (getf arguments :approval))
               (value    (getf arguments :value)))
           (unless (and (stringp approval) (stringp value))
             (refuse "An answer names the approval and the chosen value."))
           (list :accepted-p (application-answer-approval application approval value))))
        (:evaluated
         (list :accepted-p
               (and (client-evaluation-reply-p (cons :evaluated arguments))
                    (application-answer-evaluation application (getf arguments :evaluation)
                                                   :attachment  attachment
                                                   :succeeded-p (getf arguments :succeeded-p)
                                                   :text        (getf arguments :text)
                                                   :sections    (getf arguments :sections)))))
        (:mode
         (let ((mode (getf arguments :value)))
           (unless (member mode (application-client-permission-modes))
             (refuse (format nil "The permission mode must be one of ~{~(~A~)~^, ~}."
                             (application-client-permission-modes))))
           (let* ((operation (application-client-operation-find application "permissions"))
                  (input     (application-client-permission-input mode)))
             (application-client-operation-invoke
              application operation
              (application-client-command-invocation
               (application-operation-backend operation) input)))
           nil))
        (:state
         (list :state (world-terminal-status-snapshot session)))
        (:client-state
         (list :result (application-client-run application :client-state)))
        (:input
         (let ((action (getf arguments :action))
               (text   (getf arguments :text))
               (images (getf arguments :images)))
           (unless (and controller (keywordp action) (typep text '(or null string))
                        (listp images) (every #'stringp images))
             (refuse "An input names its action and may carry text and image pathnames."))
           (application-world-terminal-resume application)
           (list :handled-p
                 (not (null (input-port-apply
                             controller action
                             (if images
                                 (user-message-input-create
                                  :text            (or text "")
                                  :image-pathnames (mapcar #'image-input-validate-pathname images))
                                 text)))))))
        (:geometry
         (world-terminal--client-geometry application arguments)
         nil)
        (:detach
         nil)
        (:event
         (let ((event        (getf arguments :event))
               (presentation (application-presentation application)))
           (list :accepted-p
                 (and presentation
                      (world-terminal--terminal-event-p event)
                      (presentation-terminal-offer-event
                       (terminal-ui-terminal presentation) event)))))
        (:input-history
         (let ((start (getf arguments :start))
               (limit (getf arguments :limit)))
           (unless (and (typep start '(integer 0)) (typep limit '(integer 1)))
             (refuse "An input history page names its start and its limit."))
           (list :entries (application-input-history-page application :start start :limit limit))))
        (:transcript-history
         (unless (typep attachment 'channel-client-transport)
           (refuse "Transcript history requires a presenting client attachment."))
         (let ((client (channel-client-transport-client attachment))
               (limit  (getf arguments :limit)))
           (unless (channel-client-presents-p client)
             (refuse "Transcript history requires a presenting client."))
           (unless (typep limit '(or null (integer 1)))
             (refuse "A transcript history limit must be a positive integer."))
           (application-client-history-load
            application :conversation    (getf arguments :conversation)
                        :before-sequence (getf arguments :before-sequence)
                        :record-limit    limit)))
        (:settings
         (list :result (application-client-run application :settings)))
        (:set-setting
         (list :result (apply #'application-client-run application :set-setting arguments)))
        (:models
         (list :result (application-client-run application :models)))
        (:operations
         (list :result (application-client-run application :operations)))
        (:invoke
         (list :result (apply #'application-client-run application :invoke arguments)))
        (:conversations
         (list :result (apply #'application-client-run application :conversations arguments)))
        (:jobs
         (list :result (apply #'application-client-run application :jobs arguments)))
        (:job
         (list :result (apply #'application-client-run application :job arguments)))
        (:job-transcript
         (list :result (apply #'application-client-run application :job-transcript arguments)))
        (:job-cancel
         (list :result (apply #'application-client-run application :job-cancel arguments)))
        (:resource
         (list :result (apply #'application-client-run application :resource arguments)))
        (otherwise
         (refuse (format nil "Unknown client command ~S." command)))))))


;;;; -- State --

(-> application-clients-publish-state (application) null)
(defun application-clients-publish-state (application)
  "Send APPLICATION's channel state to its structured clients, as after a mode or setting change."
  (when-let ((session (application-channel-endpoint application)))
    (application-clients-publish application
                                 (list :state :state (world-terminal-status-snapshot session))))
  nil)


;;;; -- Connecting --

(defclass world-terminal-client-connection ()
  ((socket
    :initarg       :socket
    :reader        world-terminal-client-connection-socket
    :documentation "The socket of the connection.")
   (stream
    :initarg       :stream
    :reader        world-terminal-client-connection-stream
    :type          stream
    :documentation "The stream commands are written to and events read from.")
   (lock
    :initform      (make-lock "Autolith client connection")
    :reader        world-terminal-client-connection-lock
    :documentation "The lock guarding closure, command identifiers and pending replies.")
   (write-lock
    :initform      (make-lock "Autolith client writes")
    :reader        world-terminal-client-connection-write-lock
    :documentation "The lock serializing socket writes without blocking reply delivery or closure.")
   (write-failed-p
    :initform      nil
    :accessor      world-terminal-client-connection-write-failed-p
    :type          boolean
    :documentation "Writer-lock guarded retirement flag set before releasing an interrupted frame.")
   (evaluator
    :initform      (make-instance 'client-evaluator)
    :reader        world-terminal-client-connection-evaluator
    :documentation "Attachment-owned evaluation state, severed on disconnect.")
   (condition-variable
    :initform      (make-condition-variable :name "Autolith client connection")
    :reader        world-terminal-client-connection-condition-variable
    :documentation "Signaled when a reply arrives or the connection ends.")
   (next-identifier
    :initform      0
    :accessor      world-terminal-client-connection-next-identifier
    :type          (integer 0)
    :documentation "The identifier the next command takes.")
   (replies
    :initform      (make-hash-table)
    :reader        world-terminal-client-connection-replies
    :documentation "Replies that arrived for commands still waited on, by identifier.")
   (closed-p
    :initform      nil
    :accessor      world-terminal-client-connection-closed-p
    :type          boolean
    :documentation "Whether the connection ended.")
   (entry
    :initarg       :entry
    :reader        world-terminal-client-connection-entry
    :documentation "The original authenticated endpoint entry used for this connection.")
   (checkpoint-reconnect-id
    :initform      nil
    :accessor      world-terminal-client-connection-checkpoint-reconnect-id
    :type          (option string)
    :documentation "The planned restart announced before this connection closes.")
   (attached
    :initarg       :attached
    :reader        world-terminal-client-connection-attached
    :type          list
    :documentation "The server's (:attached ...) greeting.")
   (reader-thread
    :initform      nil
    :accessor      world-terminal-client-connection-reader-thread
    :documentation "The thread reading events and replies."))
  (:documentation "A structured client's connection to one channel."))

(-> world-terminal-client--read-greeting (stream (option function)) list)
(defun world-terminal-client--read-greeting (stream cancelled-p)
  "Read the required greeting, checking cancellation before it arrives."
  (when cancelled-p
    (loop until (listen stream)
          do (when (funcall cancelled-p)
               (error 'world-terminal-error :message "Client attachment was cancelled."
                                       :operation    ':client))
             (sleep 0.01))
    (when (funcall cancelled-p)
      (error 'world-terminal-error :message "Client attachment was cancelled."
                              :operation    ':client)))
  (world-terminal--read-response stream ':client))

(-> world-terminal-client--verify-greeting (list list) null)
(defun world-terminal-client--verify-greeting (greeting record)
  "Require the channel and incarnation of RECORD before using the connection."
  (let* ((fields     (rest greeting))
         (identifier (world-terminal--record-session-id record))
         (state      (when (record-check fields :properties-p t :keyword-keys-p t)
                       (getf fields :state))))
    (unless (and (consp state) (eq (first state) ':world-terminal-status)
                 (record-check (rest state) :properties-p t :keyword-keys-p t)
                 (equal (getf fields :session-id) identifier)
                 (equal (getf (rest state) :session-id) identifier)
                 (eql (getf (rest state) :pid) (getf (rest record) :pid))
                 (eql (getf (rest state) :created-at) (getf (rest record) :created-at)))
      (error 'world-terminal-error :operation ':client
             :session-id                      identifier
             :message                         "The channel attachment did not match the endpoint from the world server.")))
  nil)

(-> world-terminal-client-connect
    (cons &key (:name string) (:event-function function) (:approves-p boolean)
          (:evaluates-p boolean) (:after-sequence (option integer))
          (:cancelled-p (option function)) (:arguments list)
          (:initialize-function (option function)) (:operation keyword) (:verify-endpoint-p boolean))
    world-terminal-client-connection)
(defun world-terminal-client-connect (entry &key (name "client") event-function (approves-p t)
                                           evaluates-p after-sequence cancelled-p arguments initialize-function
                                           (operation ':client) verify-endpoint-p)
  "Connect to the channel of world-terminal endpoint ENTRY as a structured client NAME.

EVENT-FUNCTION is called on the reader thread with each event, and with
(:closed) once the connection ends. Replies go to the command that waits
for them. APPROVES-P says whether this client answers approvals; one that
does not leaves them to a terminal or another client. With EVALUATES-P the
connection runs the forms the channel sends in this image and answers them
itself; EVENT-FUNCTION never sees those requests. ARGUMENTS is a plist of
what else the client states, such as :PRESENTS-P and its pane's size.
INITIALIZE-FUNCTION, when supplied, receives the connection on the calling
thread after its greeting and before the reader starts. Attachment and
history replay have no time limit. If VERIFY-ENDPOINT-P is true, require the
channel and incarnation of ENTRY in the greeting before initializing the connection."
  (let ((record     (rest entry))
        (socket     nil)
        (stream     nil)
        (connection nil))
    (multiple-value-setq (socket stream)
      (daemon-connect (world-terminal--record-port record)))
    (handler-case
        (progn
          (daemon-write-packet stream
                               (list :world-terminal-request
                                     :version   *daemon-protocol-version*
                                     :token     (world-terminal--record-token record)
                                    :operation  operation
                                     :arguments (list* :name                 name
                                                       :approves-p           approves-p
                                                       :evaluates-p          evaluates-p
                                                       :cancels-evaluation-p evaluates-p
                                                       :after-sequence       after-sequence
                                                       arguments)))
          (let ((greeting (world-terminal-client--read-greeting stream cancelled-p)))
            (unless (eq (first greeting) ':attached)
              (error 'world-terminal-client-rejected
                     :message    (or (getf (rest greeting) :message)
                                     "The channel did not accept the client.")
                     :operation  ':client
                     :retry-p    (getf (rest greeting) :retry-p)
                     :session-id (world-terminal--record-session-id record)))
            (when verify-endpoint-p
              (world-terminal-client--verify-greeting greeting record))
            (setf connection (make-instance 'world-terminal-client-connection
                                           :entry    entry
                                           :socket   socket
                                           :stream   stream
                                           :attached greeting))
            (when initialize-function
              (funcall initialize-function connection))
            (setf (world-terminal-client-connection-reader-thread connection)
                  (make-thread (lambda ()
                                 (world-terminal-client--read connection event-function
                                                          :evaluates-p evaluates-p))
                               :name (format nil "Autolith ~A client reader" name)))
            connection))
      ((or error sb-sys:deadline-timeout) (condition)
        (when connection
          (world-terminal-client--disconnect connection))
        ; mallet:suppress no-ignore-errors -- closing a failed connection must not mask its cause
        (ignore-errors (sb-bsd-sockets:socket-close socket))
        (error condition)))))

(-> world-terminal-client--write-frame (world-terminal-client-connection string) null)
(defun world-terminal-client--write-frame (connection frame)
  "Serialize FRAME and retire an interrupted stream before another writer can enter."
  (with-lock-held ((world-terminal-client-connection-write-lock connection))
    (when (or (world-terminal-client-connection-write-failed-p connection)
              (with-lock-held ((world-terminal-client-connection-lock connection))
                (world-terminal-client-connection-closed-p connection)))
      (error 'world-terminal-error :message "The client transport is closed." :operation ':client))
    (let ((finished-p nil))
      (unwind-protect
           (progn
             (write-string frame (world-terminal-client-connection-stream connection))
             (finish-output (world-terminal-client-connection-stream connection))
             (setf finished-p t))
        (unless finished-p
          (setf (world-terminal-client-connection-write-failed-p connection) t)))))
  nil)

(-> world-terminal-client--take-identifier (world-terminal-client-connection &key (:await-p boolean)) integer)
(defun world-terminal-client--take-identifier (connection &key await-p)
  "Return the identifier CONNECTION's next command takes, registering a reply to wait for when AWAIT-P."
  (with-lock-held ((world-terminal-client-connection-lock connection))
    (when (or (world-terminal-client-connection-closed-p connection)
              (world-terminal-client-connection-checkpoint-reconnect-id connection))
      (error 'world-terminal-error
             :message   "The client connection is not accepting requests."
             :operation ':client))
    (let ((identifier (incf (world-terminal-client-connection-next-identifier connection))))
      (when await-p
        (setf (gethash identifier (world-terminal-client-connection-replies connection)) nil))
      identifier)))

(-> world-terminal-client--write
    (world-terminal-client-connection keyword &key (:identifier integer) (:arguments list)) null)
(defun world-terminal-client--write (connection command &key identifier arguments)
  "Write COMMAND with IDENTIFIER and ARGUMENTS, disconnecting when the transport fails."
  (let* ((native-p (assoc command *application-client-methods*))
         (payload  (if native-p (list :arguments (application-client-wire-encode arguments)) arguments))
         (frame    (image-daemon:daemon-packet-string (list* command :id identifier payload))))
    (handler-case (world-terminal-client--write-frame connection frame)
      (error (condition)
        (world-terminal-client--disconnect connection)
        (error 'world-terminal-request-interrupted
               :message      (format nil "The request was interrupted during transport: ~A. Its execution outcome is unknown."
                                     condition)
               :operation ':client :identifier identifier :command command
               :reconnect-id (world-terminal-client-connection-checkpoint-reconnect-id connection)))))
  nil)

(-> world-terminal-client-call (world-terminal-client-connection keyword &rest t) list)
(defun world-terminal-client-call (connection command &rest arguments)
  "Send COMMAND with ARGUMENTS and return its reply's fields, or signal its error.

Each call owns one pending reply entry, removed on every exit."
  (let ((identifier (world-terminal-client--take-identifier connection :await-p t)))
    (unwind-protect
         (progn
           (world-terminal-client--write connection command :identifier identifier
                                                        :arguments      arguments)
           (with-lock-held ((world-terminal-client-connection-lock connection))
             (loop
               (let ((reply (gethash identifier (world-terminal-client-connection-replies connection))))
                 (cond
                   (reply
                    (when (getf (rest reply) :error)
                       (error 'world-terminal-error :message (getf (rest reply) :error) :operation ':client))
                    (let ((fields (rest reply)))
                      (when (assoc command *application-client-methods*)
                        (setf (getf fields :result) (application-client-wire-decode (getf fields :result))))
                      (return fields)))
                   ((world-terminal-client-connection-closed-p connection)
                    (error 'world-terminal-request-interrupted
                          :message      "The client connection closed before the reply arrived. The request's execution outcome is unknown."
                          :operation ':client :identifier identifier :command command
                          :reconnect-id (world-terminal-client-connection-checkpoint-reconnect-id connection)))
                   (t
                    (condition-wait (world-terminal-client-connection-condition-variable connection)
                                    (world-terminal-client-connection-lock connection))))))))
      (with-lock-held ((world-terminal-client-connection-lock connection))
        (remhash identifier (world-terminal-client-connection-replies connection))))))

(-> world-terminal-client-send (world-terminal-client-connection keyword &rest t) null)
(defun world-terminal-client-send (connection command &rest arguments)
  "Send COMMAND with ARGUMENTS and return at once.

Its reply is dropped when it comes, unless the channel refused the command:
then the connection's event function receives (:REFUSED :MESSAGE TEXT).

Use this for a command whose outcome arrives as events, and which the
channel may answer by asking this client something first."
  (world-terminal-client--write connection command
                            :identifier (world-terminal-client--take-identifier connection)
                            :arguments  arguments))

(-> world-terminal-client-close (world-terminal-client-connection) null)
(defun world-terminal-client-close (connection)
  "Shut down CONNECTION and wait for its reader to close the socket."
  (world-terminal-client--disconnect connection)
  (let ((thread (world-terminal-client-connection-reader-thread connection)))
    (when (and thread (not (eq thread (current-thread))))
      (join-thread thread)))
  nil)

(-> world-terminal-client--evaluation-answer (world-terminal-client-connection list) null)
(defun world-terminal-client--evaluation-answer (connection packet)
  "Write PACKET without retaining an acknowledgement entry."
  (handler-case
      (let* ((identifier
               (with-lock-held ((world-terminal-client-connection-lock connection))
                 (when (world-terminal-client-connection-closed-p connection)
                   (return-from world-terminal-client--evaluation-answer nil))
                 (incf (world-terminal-client-connection-next-identifier connection))))
             (frame (image-daemon:daemon-packet-string
                     (list* (first packet) :id identifier (rest packet)))))
        (world-terminal-client--write-frame connection frame))
    (error ()
      (world-terminal-client--disconnect connection)))
  nil)

(-> world-terminal-client--evaluate (world-terminal-client-connection t) null)
(defun world-terminal-client--evaluate (connection request)
  "Admit REQUEST through the image's shared bounded evaluator."
  (let ((evaluator (world-terminal-client-connection-evaluator connection)))
    (with-lock-held (*client-evaluator-lock*)
      (unless (client-evaluator-closed-p evaluator)
        (setf (client-evaluator-delivery evaluator)
              (lambda (packet) (world-terminal-client--evaluation-answer connection packet)))))
    (client-evaluator-start evaluator request))
  nil)

(-> world-terminal-client--read
    (world-terminal-client-connection (option function) &key (:evaluates-p boolean))
    null)
(defun world-terminal-client--read (connection event-function &key evaluates-p)
  "Read events and pending replies, then close the socket and report (:closed).

With EVALUATES-P, evaluation requests are run and answered here. A server of
another version may send what this client cannot read: an undecodable packet
is skipped and a malformed one dropped."
  (unwind-protect
       (loop for packet = (handler-case (daemon-read-decodable-packet
                                         (world-terminal-client-connection-stream connection))
                            (error ()
                              nil))
             while packet
             do (cond
                  ((not (world-terminal-message-p packet))
                   nil)
                  ((eq (first packet) ':reply)
                   (let ((awaited-p
                           (with-lock-held ((world-terminal-client-connection-lock connection))
                             (let ((identifier (getf (rest packet) :id))
                                   (replies    (world-terminal-client-connection-replies connection)))
                               (when (nth-value 1 (gethash identifier replies))
                                 (setf (gethash identifier replies) packet)
                                 (sb-thread:condition-broadcast
                                  (world-terminal-client-connection-condition-variable connection))
                                 t)))))
                     ;; Nobody waits for the reply to a command that was only
                     ;; sent; its refusal still has to reach the client.
                     (when (and (not awaited-p) event-function
                                (stringp (getf (rest packet) :error)))
                       (funcall event-function
                                (list :refused :message (getf (rest packet) :error))))))
                  ((and evaluates-p (eq (first packet) ':evaluation))
                   (world-terminal-client--evaluate connection packet))
                  ((and evaluates-p (eq (first packet) ':cancel-evaluation))
                   (client-evaluator-cancel (world-terminal-client-connection-evaluator connection)
                                            (getf (rest packet) :id)))
                  (t
                   (when (eq (first packet) ':checkpoint-reconnect)
                     (with-lock-held ((world-terminal-client-connection-lock connection))
                       (setf (world-terminal-client-connection-checkpoint-reconnect-id connection)
                             (getf (rest packet) :id))))
                   (when event-function
                     (funcall event-function packet)))))
    (world-terminal-client--disconnect connection)
    ; mallet:suppress no-ignore-errors -- the server may have closed the connection already
    (ignore-errors (sb-bsd-sockets:socket-close (world-terminal-client-connection-socket connection)))
    (when event-function
      (funcall event-function (list :closed))))
  nil)

(-> world-terminal-client--disconnect (world-terminal-client-connection) null)
(defun world-terminal-client--disconnect (connection)
  "Mark CONNECTION closed, wake callers and shut down I/O once.

The reader owns final socket closure. Hold the state lock through shutdown
so it cannot race that closure; never close a stream under this lock."
  (client-evaluator-close (world-terminal-client-connection-evaluator connection))
  (with-lock-held ((world-terminal-client-connection-lock connection))
    (unless (world-terminal-client-connection-closed-p connection)
      (setf (world-terminal-client-connection-closed-p connection) t)
      ; mallet:suppress no-ignore-errors -- the peer may have closed already
      (ignore-errors (sb-bsd-sockets:socket-shutdown (world-terminal-client-connection-socket connection)
                                                    :direction ':io)))
    (sb-thread:condition-broadcast (world-terminal-client-connection-condition-variable connection)))
  nil)
