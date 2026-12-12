(in-package #:autolith)

;;;; -- Structured Client Protocol Tests --

(-> client-protocol-tests--event (list keyword &key (:test function)) (option list))
(defun client-protocol-tests--event (events kind &key (test (constantly t)))
  "Return the first of EVENTS of KIND that TEST accepts."
  (find-if (lambda (event)
             (and (eq (first event) kind) (funcall test event)))
           events))

(-> test-client-protocol-channel () null)
(defun test-client-protocol-channel ()
  "Test a structured client follows a hosted channel: state, commands, records, modes, approvals and leaving."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry       (world-client-entry configuration))
            (channel     (getf (rest (world-server-tests--open entry (world-tests--workspace root "a")))
                               :session-id))
            (application (world-host-application (world-server--find-host server channel)))
            (lock        (make-lock "client protocol test"))
            (events      nil)
            (connection  nil))
        ;; Build the lazy syntax library before starting bounded transport waits.
        (application-lisp-code-spans "(list 34 47)")
       (labels ((seen ()
                  "Return the events seen so far, oldest first."
                  (with-lock-held (lock)
                    (reverse events)))

                (await (kind &optional (test (constantly t)))
                  "Wait for an event of KIND that TEST accepts and return it."
                  (let ((found nil))
                    (task-tests--wait-until
                     (lambda ()
                       (setf found (client-protocol-tests--event (seen) kind :test test)))
                     10)
                    found)))
         (setf connection
               (world-terminal-client-connect (world-terminal--find-record configuration channel)
                                          :name           "test"
                                          :event-function (lambda (event)
                                                            (with-lock-held (lock)
                                                              (push event events)))))
         (unwind-protect
              (let ((greeting (world-terminal-client-connection-attached connection)))
                (test-assert (and (non-empty-string-p (getf (rest greeting) :client-id))
                                  (equal (getf (rest greeting) :session-id) channel)
                                  (eq (first (getf (rest greeting) :state)) ':world-terminal-status))
                             "the greeting names the client, its channel and the channel's state")
                (test-assert (eq (first (getf (world-terminal-client-call connection ':state) :state))
                                 ':world-terminal-status)
                             "a state command answers with the channel's state")
                (let* ((reply  (world-terminal-client-call connection ':invoke
                                                           :operation "permissions" :arguments '(:full)))
                       (result (getf reply :result)))
                  (test-assert (and (eq (getf result :outcome) ':ok)
                                    (null (getf (getf result :value) :result)))
                               "a named invocation returns successful NIL across the channel"))
                (test-assert (test-caught-error
                              'world-terminal-error
                              (lambda () (world-terminal-client-call connection ':job :id 42 :job-id "child")))
                             "a job request cannot override its correlation ID")
                (flet ((submission ()
                         "Identify one prompt from this attached client."
                         (list :id (make-identifier) :client (getf (rest greeting) :client-id) :source ':prompt)))
                  (let ((submission (submission)))
                    (world-terminal-client-call connection ':submit :text "(list 34 47)" :submission submission)
                    (test-assert
                     (and (await ':present (lambda (event) (search "(34 47)" (prin1-to-string event))))
                          (await ':work-finished
                                 (lambda (event)
                                   (and (equal (getf (rest event) :submission) submission)
                                        (eq (getf (rest event) :kind) ':lisp)
                                        (eq (getf (rest event) :outcome) ':done)
                                        (getf (rest event) :idle-p)))))
                     "native Lisp publishes its result and correlated idle completion")))

                (world-terminal-client-call connection ':mode :value ':ask)
                (test-assert
                 (and (await ':state
                             (lambda (event)
                               (eq (getf (rest (getf (rest event) :state)) :permission-mode) ':ask)))
                      (eq (application-permission-mode application) ':ask))
                 "a mode command sets the channel's permission mode and publishes its state")
                (test-assert (handler-case (progn (world-terminal-client-call connection ':mode :value ':root) nil)
                               (world-terminal-error (condition)
                                 (search "permission mode" (autolith-error-message condition))))
                             "an unknown mode is refused with the modes there are")
                (conversation-append-user-message (application-conversation application) "words for the client")
                (test-assert (await ':record
                                    (lambda (event)
                                      (search "words for the client"
                                              (prin1-to-string (getf (rest event) :record)))))
                             "a record the channel appends reaches the client")
                (let* ((choice nil)
                       (asker  (make-thread
                                (lambda ()
                                  (setf choice
                                        (application-select-approval
                                         application
                                         :kind  ':command
                                         :title "run true"
                                         :entry "Run true"
                                         :items (list (list :name "once" :description "allow once")
                                                      (list :name "deny" :description "do not run")))))
                                :name "client protocol approval")))
                  (let ((approval (await ':approval)))
                    (test-assert (and approval
                                      (equal (mapcar (lambda (option) (getf option :value))
                                                     (getf (rest approval) :options))
                                             '("once" "deny")))
                                 "an approval reaches the client with its choices")
                    (test-assert (null (getf (world-terminal-client-call connection ':answer
                                                                     :approval (getf (rest approval) :id)
                                                                     :value    "always")
                                             :accepted-p))
                                 "a choice the approval does not offer is not taken")
                    (test-assert (getf (world-terminal-client-call connection ':answer
                                                               :approval (getf (rest approval) :id)
                                                               :value    "once")
                                       :accepted-p)
                                 "the client's answer is taken")
                    (join-thread asker)
                    (test-assert (and (equal choice "once")
                                      (await ':approval-settled
                                             (lambda (event)
                                               (equal (getf (rest event) :value) "once"))))
                                 "the approval returns the client's choice and everyone hears it settled"))))
           (world-terminal-client-close connection))
         (test-assert (task-tests--wait-until
                       (lambda () (not (application-clients-attached-p application)))
                       10)
                      "a client that disconnects leaves the channel")))))
  nil)

(-> client-protocol-tests--call (function) null)
(defun client-protocol-tests--call (function)
  "Call FUNCTION with a hosted application and its endpoint record."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((channel (getf (rest (world-server-tests--open
                                  (world-client-entry configuration)
                                  (world-tests--workspace root "clients")))
                          :session-id))
            (host    (world-server--find-host server channel)))
       (funcall function (world-host-application host)
                (world-terminal--find-record configuration channel)))))
  nil)

(-> client-protocol-tests--raw-frame (string) (vector (unsigned-byte 8)))
(defun client-protocol-tests--raw-frame (source)
  "Frame literal SOURCE without passing it through the message encoder."
  (let* ((body   (utf8-string-to-octets source))
         (length (length body))
         (frame  (make-array (+ 4 length) :element-type '(unsigned-byte 8))))
    (dotimes (index 4)
      (setf (aref frame index) (ldb (byte 8 (* 8 (- 3 index))) length)))
    (replace frame body :start1 4)))

(-> test-client-protocol-frames () null)
(defun test-client-protocol-frames ()
  "Test that binary frames can be read in sequence and that invalid requests are rejected."
  (let* ((message '(:text :delta "É水\"\\" :values (-18 3/7 0.125d0 1.25s0 t nil)))
         (first   (world-frame-encode message))
         (second  (world-frame-encode '(:reply :id 42 :ok t)))
         (input   (flexi-streams:make-in-memory-input-stream
                   (concatenate '(vector (unsigned-byte 8)) first second))))
    (let ((multibyte (world-frame-encode (list ':text (make-string 255 :initial-element #\é)))))
      (test-assert (equalp #(0 0 2 8) (subseq multibyte 0 4))
                   "The header gives the length of the UTF-8 body in big-endian order."))
    (test-assert (equal message (world-frame-read input)) "The decoded message equals the original.")
    (test-assert (equal '(:reply :id 42 :ok t) (world-frame-read input)) "The second frame can be read separately.")
    (test-assert (null (world-frame-read input)) "Reading at EOF returns NIL."))
  (dolist (bytes (append '(#(0 0) #(0 0 0 0) #(255 255 255 255) #(0 0 0 2 40) #(0 0 0 1 255))
                        (mapcar #'client-protocol-tests--raw-frame
                                '("(\"unclosed)" "(:state . nil)" "(:state) (:state)" "(:state 1/0)"
                                  "(:state #\\x)" "(:state 'x)" "(:state common-lisp:t)"))))
    (test-assert (test-caught-error
                  'world-frame-error
                  (lambda ()
                    (world-frame-read (flexi-streams:make-in-memory-input-stream
                                       (coerce bytes '(vector (unsigned-byte 8)))))))
                 "Invalid frames are rejected."))
  (sb-int:with-float-traps-masked (:overflow)
    (let ((input (flexi-streams:make-in-memory-input-stream
                  (client-protocol-tests--raw-frame "(:state 1e400)"))))
      (test-assert (test-caught-error 'world-frame-error (lambda () (world-frame-read input)))
                   "An overflowing float is rejected even if the overflow trap is masked.")))
  (client-protocol-tests--call
   (lambda (application record)
     (test-assert (world-terminal-runtime-notify (application-channel-endpoint application))
                 "The timer notification is acknowledged over the framed connection.")
     (multiple-value-bind (socket stream)
         (world-terminal-connect (world-terminal--record-port (rest record)))
       (unwind-protect
            (flet ((send (source)
                     "Send raw framed SOURCE on the client connection."
                     (write-sequence (client-protocol-tests--raw-frame source) stream)
                     (finish-output stream)))
              (world-terminal--write-request stream ':client
                                             :token     (world-terminal--record-token (rest record))
                                             :arguments '(:name "frame probe" :approves-p nil))
              (test-assert (eq (first (test-world-terminal--read-packet stream)) ':attached)
                           "The first packet acknowledges the attachment.")
              (send "(:state :id 1 :id 2)")
              (send "(:state :id 3 :name nil :name t)")
              (send "(:runtime-notify :id 4)")
              (send "(:state :id 5)")
              (loop for identifier in '(3 4 5)
                    for reply = (loop for packet = (test-world-terminal--read-packet stream)
                                      when (eq (first packet) ':reply) return (rest packet))
                    do (test-assert (eql (getf reply :id) identifier)
                                    "The replies have IDs 3, 4 and 5, in that order.")
                       (test-assert (if (= identifier 5)
                                        (eq (first (getf reply :state)) ':world-terminal-status)
                                        (stringp (getf reply :error)))
                                    "The invalid requests are rejected and the valid one succeeds."))
              (send "(:state :id 6 invalid)")
              (test-assert (loop for packet = (world-frame-read stream)
                                 while packet never (eq (first packet) ':reply))
                           "The socket is closed without a reply after a syntax error."))
         ; mallet:suppress no-ignore-errors -- the endpoint may have closed the socket already
         (ignore-errors (sb-bsd-sockets:socket-close socket))))))
  nil)

(-> test-client-protocol-start-failure () null)
(defun test-client-protocol-start-failure ()
  "Report a writer-start refusal before unregistering and shutting down its transport."
  (client-protocol-tests--call
   (lambda (application entry)
     (let ((start    #'image-daemon:attachment-start)
           (injected (make-condition 'world-terminal-error :operation ':client
                                      :message                        "Injected writer-start refusal.")))
       (test-call-with-function-replacements
        (list (list 'image-daemon:attachment-start
                    (lambda (attachment)
                      (if (typep attachment 'channel-client-transport)
                          (error injected)
                          (funcall start attachment)))))
        (lambda ()
          (test-assert
           (handler-case
               (let ((connection (world-terminal-client-connect entry)))
                 (world-terminal-client-close connection)
                 nil)
             (world-terminal-error (condition)
               (equal (autolith-error-message condition)
                      (autolith-error-message injected))))
           "a registered client's startup refusal reaches the peer before shutdown")
          (test-assert
           (task-tests--wait-until (lambda () (not (application-clients-attached-p application))) 2)
           "startup failure removes the registered client"))))))
  nil)

(defclass client-protocol-test-stream (trivial-gray-streams:fundamental-binary-output-stream)
  ((delegate :initarg :delegate :reader client-protocol-test-stream-delegate
             :documentation "The daemon-owned output stream.")
   (entered :initarg :entered :reader client-protocol-test-stream-entered
            :documentation "Signaled when an armed writer reaches output.")
   (release :initarg :release :reader client-protocol-test-stream-release
            :documentation "Optional gate holding the failing write.")
   (armed-p :initform nil :accessor client-protocol-test-stream-armed-p
            :documentation "Whether the next write should fail."))
  (:documentation "A borrowed output boundary for structured-client failure tests."))

(defmethod trivial-gray-streams:stream-write-sequence
    ((stream client-protocol-test-stream) octets start end &key &allow-other-keys)
  "Delegate output unless the test has armed a gated writer failure."
  (when (client-protocol-test-stream-armed-p stream)
    (sb-thread:signal-semaphore (client-protocol-test-stream-entered stream))
    (when (client-protocol-test-stream-release stream)
      (sb-thread:wait-on-semaphore (client-protocol-test-stream-release stream)))
    (error 'stream-error :stream stream))
  (write-sequence octets (client-protocol-test-stream-delegate stream) :start start :end end))

(defmethod trivial-gray-streams:stream-finish-output ((stream client-protocol-test-stream))
  "Flush the borrowed output without closing it."
  (finish-output (client-protocol-test-stream-delegate stream)))

(-> test-client-protocol-disconnect () null)
(defun test-client-protocol-disconnect ()
  "Test writer failure and overflow remove idle approvers and wake their observers."
  (dolist (failure '(:overflow :write))
    (let ((output  nil)
          (create  #'channel-client-create)
          (writing (sb-thread:make-semaphore))
          (release (sb-thread:make-semaphore)))
      (test-call-with-function-replacements
       (list (list 'channel-client-create
                   (lambda (&rest arguments)
                     (when (equal (getf arguments :name) "failing")
                       (setf output (make-instance 'client-protocol-test-stream
                                                   :delegate (getf arguments :stream)
                                                   :entered  writing
                                                   :release  (when (eq failure ':overflow) release))
                             (getf arguments :stream) output))
                     (apply create arguments))))
       (lambda ()
         (client-protocol-tests--call
          (lambda (application entry)
            (let* ((approval   (sb-thread:make-semaphore))
                   (settled    (sb-thread:make-semaphore))
                   (waiting    (sb-thread:make-semaphore))
                   (closed     (sb-thread:make-semaphore))
                   (connection (world-terminal-client-connect
                                entry :name "failing"
                                :event-function
                                (lambda (event)
                                  (case (first event)
                                    (:approval
                                     (sb-thread:signal-semaphore approval))
                                    (:closed
                                     (sb-thread:signal-semaphore closed))))))
                   (client     (first (application-clients application)))
                   (healthy    (world-terminal-client-connect entry :name "healthy" :approves-p nil))
                   (wait       #'condition-wait)
                   (hub        (application-client-hub application))
                   (choice     :unanswered)
                   (asker      nil))
              (unwind-protect
                   (test-call-with-function-replacements
                    (list (list 'condition-wait
                                (lambda (condition-variable lock &key timeout)
                                  (when (eq condition-variable (client-hub-condition-variable hub))
                                    (sb-thread:signal-semaphore waiting))
                                  (funcall wait condition-variable lock :timeout timeout))))
                    (lambda ()
                      (setf asker
                            (make-thread
                             (lambda ()
                               (unwind-protect
                                    (let ((*channel-approval-poll-seconds* 60))
                                      (setf choice
                                            (application-select-approval
                                             application :kind ':command :title "test" :entry "test"
                                             :items (list (list :name "once" :description "allow")))))
                                 (sb-thread:signal-semaphore settled)))
                             :name "client approval waiter"))
                      (test-assert (sb-thread:wait-on-semaphore approval :timeout 10)
                                   "the approver receives the pending approval before it goes idle")
                      (test-assert (sb-thread:wait-on-semaphore waiting :timeout 10)
                                   "the approval waiter releases the hub lock into its wait")
                      (setf (client-protocol-test-stream-armed-p output) t)
                      (channel-client-enqueue client '(:test-failure))
                      (test-assert (sb-thread:wait-on-semaphore writing :timeout 10)
                                   "the writer reaches the injected transport boundary")
                      (when (eq failure ':overflow)
                        (let ((image-daemon:*attachment-queue-character-limit*
                                 (length (world-frame-encode '(:queued)))))
                          (channel-client-enqueue client '(:queued))
                          (channel-client-enqueue client '(:overflow))))
                      (test-assert (sb-thread:wait-on-semaphore closed :timeout 10)
                                   "server shutdown wakes an idle peer without another request")
                      (test-assert (sb-thread:wait-on-semaphore settled :timeout 10)
                                   "losing the last approver wakes the pending approval")
                      (test-assert (and (null choice)
                                        (not (application-clients-approving-p application))
                                        (not (member client (application-clients application))))
                                   "the failed approver is unregistered before approval returns")
                      (test-assert (open-stream-p output) "the attachment does not close the borrowed stream")
                      (channel-client-close client)
                      (test-assert (getf (world-terminal-client-call healthy ':state) :state)
                                   "a healthy observer still serves requests during teardown")))
                (sb-thread:signal-semaphore release)
                (world-terminal-client-close connection)
                (world-terminal-client-close healthy)
                (when asker
                  (join-thread asker))))))))))
  nil)

(-> test-client-protocol-packet-limit () null)
(defun test-client-protocol-packet-limit ()
  "Test that an oversized reply causes a request error and that an oversized event is reported as omitted."
  (client-protocol-tests--call
   (lambda (application entry)
     (let* ((omitted    (sb-thread:make-semaphore))
            (completed  (sb-thread:make-semaphore))
            (notice     nil)
            (failure    nil)
            (caller     nil)
            (connection (world-terminal-client-connect
                         entry :approves-p nil
                         :event-function
                         (lambda (event)
                           (when (eq (first event) ':omitted)
                             (setf notice event)
                             (sb-thread:signal-semaphore omitted)))))
            (command    #'world-terminal--client-command)
            (frame      #'world-frame-encode))
        (unwind-protect
             (test-call-with-function-replacements
              (list
               (list 'world-frame-encode
                     (lambda (packet)
                       (let ((*world-frame-octet-limit* 8192))
                         (funcall frame packet))))
               (list 'world-terminal--client-command
                     (lambda (session operation arguments &key attachment)
                        (if (and (eq operation ':state) (getf arguments :data))
                           (list :data (make-string 32768 :initial-element #\x))
                           (funcall command session operation arguments :attachment attachment)))))
              (lambda ()
                (setf caller
                      (make-thread
                       (lambda ()
                         (unwind-protect
                               (handler-case (world-terminal-client-call connection ':state :data t)
                                (world-terminal-error (condition)
                                  (setf failure condition)))
                           (sb-thread:signal-semaphore completed)))
                       :name "oversized reply caller"))
                (test-assert (sb-thread:wait-on-semaphore completed :timeout 10)
                             "The call returns after the oversized reply.")
                (test-assert (and failure (< (length (autolith-error-message failure)) 1000))
                             "The caller receives a world-terminal error shorter than 1000 characters.")
                (test-assert
                 (handler-case
                     (progn
                        (world-terminal-client-call connection ':state :data (make-string 32768))
                        nil)
                    (world-frame-error ()
                     t))
                 "An oversized request is rejected before it is sent.")
                (test-assert (getf (world-terminal-client-call connection ':state) :state)
                             "The next request succeeds on the same connection.")
                (application-clients-publish
                 application (list :text :delta (make-string 32768 :initial-element #\x)))
                (test-assert (sb-thread:wait-on-semaphore omitted :timeout 10)
                             "An omission is reported for the oversized event.")
                (test-assert (eq (getf (rest notice) :kind) ':text)
                             "The omission contains the kind of the oversized event.")
                (test-assert (zerop (hash-table-count (world-terminal-client-connection-replies connection)))
                             "The reply table is empty after the calls finish.")))
         (world-terminal-client-close connection)
         (when caller
           (join-thread caller))))))
  nil)

(-> test-client-protocol-write-failure () null)
(defun test-client-protocol-write-failure ()
  "Test that a pending call is interrupted when a second call cannot write to the connection."
  (client-protocol-tests--call
   (lambda (application entry)
     (let* ((received   (sb-thread:make-semaphore))
            (release    (sb-thread:make-semaphore))
            (connection (world-terminal-client-connect entry :approves-p nil))
            (broken     (make-instance 'client-protocol-test-stream
                                       :delegate (world-terminal-client-connection-stream connection)
                                       :entered  (sb-thread:make-semaphore)
                                       :release  nil))
            (run        #'application-client-run)
            (stream     #'world-terminal-client-connection-stream)
            (writer     (current-thread))
            (caller     nil))
       (setf (client-protocol-test-stream-armed-p broken) t)
       (unwind-protect
            (test-call-with-function-replacements
             (list
              (list 'application-client-run
                    (lambda (target command &rest arguments)
                      (when (and (eq target application) (eq command ':client-state))
                        (sb-thread:signal-semaphore received)
                        (sb-thread:wait-on-semaphore release))
                      (apply run target command arguments)))
              (list 'world-terminal-client-connection-stream
                    (lambda (candidate)
                      (if (and (eq candidate connection) (eq (current-thread) writer))
                          broken
                          (funcall stream candidate)))))
             (lambda ()
               (setf caller
                     (make-thread
                      (lambda ()
                        (handler-case (world-terminal-client-call connection ':client-state)
                          (world-terminal-request-interrupted (condition)
                            condition)))
                      :name "pending client call"))
               (sb-thread:wait-on-semaphore received)
               (test-assert
                (handler-case (progn (world-terminal-client-call connection ':state) nil)
                  (world-terminal-request-interrupted (condition)
                    (and (eq (world-terminal-request-interrupted-command condition) ':state)
                         (plusp (world-terminal-request-interrupted-identifier condition)))))
                "The failed write is reported as an interruption of the :STATE call.")
               (let ((failure (join-thread caller)))
                 (setf caller nil)
                 (test-assert (and (typep failure 'world-terminal-request-interrupted)
                                   (eq (world-terminal-request-interrupted-command failure) ':client-state))
                              "The :CLIENT-STATE call is interrupted before the server can reply."))
               (test-assert (and (world-terminal-client-connection-write-failed-p connection)
                                 (world-terminal-client-connection-closed-p connection)
                                 (zerop (hash-table-count (world-terminal-client-connection-replies connection))))
                            "The connection is closed and the reply table is empty.")))
         (sb-thread:signal-semaphore release)
         (world-terminal-client-close connection)
         (when caller
           (join-thread caller))))))
  nil)

(-> test-client-protocol-cursor-tail () null)
(defun test-client-protocol-cursor-tail ()
  "Replay a retained event tail before live events and refuse unavailable cursors."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((world-entry (world-client-entry configuration))
            (channel     (getf (rest (world-server-tests--open world-entry (world-tests--workspace root "cursor")))
                               :session-id))
            (application (world-host-application (world-server--find-host server channel)))
            (hub         (application-client-hub application))
            (entry       (world-terminal--find-record configuration channel))
            (events      nil)
            (connection  nil))
        (application-clients-publish application '(:present :text "retained"))
        (application-clients-publish application '(:present :text "also retained"))
        (application-clients-publish application '(:cursor-test-marker))
        (let* ((cursors (with-lock-held ((client-hub-lock hub))
                          (loop for event in (deque->list (client-hub-event-journal hub))
                                when (eq (first event) ':present)
                                  collect (getf (rest event) :sequence))))
               (cursor  (first cursors)))
          (destructuring-bind (first-cursor last-cursor) cursors
            (test-assert (< first-cursor last-cursor) "the retained probes have increasing cursors"))
          (unwind-protect
               (progn
                 (setf connection
                       (world-terminal-client-connect entry :after-sequence (1- cursor)
                                                  :event-function           (lambda (event) (push event events))))
                 (world-terminal-client-call connection ':state)
                 (test-assert (equal entry (world-terminal-client-connection-entry connection))
                              "the authenticated endpoint survives registry changes")
                 (let* ((greeting (rest (world-terminal-client-connection-attached connection)))
                        (boundary (getf greeting :sequence)))
                   (test-assert (and (integerp boundary) (< (second cursors) boundary)
                                     (integerp (getf greeting :record-sequence)))
                                "the greeting covers the retained events and the following marker")
                   (application-clients-publish application '(:present :text "live"))
                   (world-terminal-client-call connection ':state)
                   (let* ((present   (remove-if-not (lambda (event) (eq (first event) ':present))
                                                    (reverse events)))
                          (sequences (mapcar (lambda (event) (getf (rest event) :sequence)) present)))
                     (test-assert (equal '("retained" "also retained" "live")
                                         (mapcar (lambda (event) (getf (rest event) :text)) present))
                                  "retained events arrive before live events without a gap or duplicate")
                     (test-assert (and (= 3 (length sequences))
                                       (equal (subseq sequences 0 2) cursors)
                                       (integerp boundary) (< boundary (third sequences)))
                                  "retained and live cursors straddle the greeting watermark")))
                (world-terminal-client-close connection)
                (setf connection nil)
                (let ((*channel-client-journal-limit* 2))
                  (dotimes (index 3)
                    (application-clients-publish application (list :present :text (princ-to-string index))))
                  (test-assert (handler-case
                                   (progn (setf connection (world-terminal-client-connect entry :after-sequence cursor)) nil)
                                 (world-terminal-error (condition)
                                   (search "cursor" (autolith-error-message condition))))
                               "an expired cursor fails explicitly instead of skipping missing events")
                  (test-assert (handler-case
                                   (progn (setf connection (world-terminal-client-connect entry :after-sequence 1000000)) nil)
                                 (world-terminal-error (condition)
                                   (search "cursor" (autolith-error-message condition))))
                               "a cursor ahead of the channel is refused")
                  (test-assert (= 2 (with-lock-held ((client-hub-lock hub))
                                     (deque-count (client-hub-event-journal hub))))
                               "journal retention is bounded"))
                (dolist (cursor '(-1 "invalid" 1.5))
                  (test-assert
                   (handler-case
                       (progn
                         (application-clients-add application (make-instance 'channel-client)
                                                  :after-sequence cursor)
                         nil)
                     (world-terminal-error () t))
                   "malformed event cursors are refused before subscription"))
                (with-lock-held ((client-hub-lock hub)) (setf (client-hub-admitting-p hub) nil))
                (test-assert (handler-case
                                 (progn (setf connection (world-terminal-client-connect entry)) nil)
                               (world-terminal-error (condition) (world-terminal-error-retry-p condition)))
                             "planned restart admission refusal is retryable"))
           (with-lock-held ((client-hub-lock hub)) (setf (client-hub-admitting-p hub) t))
           (when connection (world-terminal-client-close connection)))))))
  nil)

(-> test-client-approval-terminal-arbitration () null)
(defun test-client-approval-terminal-arbitration ()
  "Test terminal selections and editor answers share one first-answer-wins decision."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry       (world-client-entry configuration))
            (channel     (getf (rest (world-server-tests--open entry (world-tests--workspace root "race")))
                               :session-id))
            (application (world-host-application (world-server--find-host server channel)))
            (hub         (application-client-hub application))
            (settled     nil))
       (dolist (editor-choice '("deny" "once"))
         (let ((terminal-choice (if (string= editor-choice "deny") "once" "deny")))
           (test-call-with-function-replacements
            (list
             (list 'terminal-interactive-p (lambda (candidate)
                                            (declare (ignore candidate))
                                            t))
             (list 'application-clients-publish
                   (lambda (candidate event)
                     (declare (ignore candidate))
                     (when (eq (first event) ':approval-settled)
                       (setf settled (getf (rest event) :value)))))
             (list 'terminal-ui-select
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     ;; The editor answer lands after the picker last polled,
                     ;; but before the terminal's independent return.
                     (test-assert
                      (application-answer-approval
                       application (channel-approval-identifier (client-hub-approval hub)) editor-choice)
                      "the editor's first answer is accepted")
                     terminal-choice)))
            (lambda ()
              (test-assert
               (equal editor-choice
                      (application-select-approval
                       application :kind ':command :title "race" :entry "race"
                       :items '((:name "once") (:name "deny"))))
               "the accepted editor answer wins over the terminal return")
              (test-assert (equal settled editor-choice)
                           "settlement reports the same winning answer"))))))))
  nil)

(-> test-client-work-values () null)
(defun test-client-work-values ()
  "Test channel-thread execution, all return values, and original local errors."
  (world-server-tests--call
   (lambda (server configuration root)
     (let* ((entry       (world-client-entry configuration))
            (channel     (getf (rest (world-server-tests--open entry (world-tests--workspace root "values")))
                               :session-id))
            (host        (world-server--find-host server channel))
            (application (world-host-application host))
            (original    (make-condition 'world-terminal-error :message "Original client failure" :operation ':client)))
       (test-assert (eq (world-host-thread host)
                        (application-clients-call-as-work application #'current-thread))
                    "only the channel thread executes client work")
       (dolist (values '(() (nil) (:first nil :third)))
         (test-assert (equal values
                             (multiple-value-list
                              (application-clients-call-as-work application (lambda () (values-list values)))))
                      "inline work preserves zero, one, and multiple values"))
       (test-assert (eq original
                        (handler-case (application-clients-call-as-work application (lambda () (error original)))
                          (error (condition)
                            condition)))
                    "the caller receives the identical local condition")
       (test-assert (eq ':alive (application-clients-call-as-work application (lambda () ':alive)))
                    "an operation failure does not retire the channel"))))
  nil)

(-> test-client-work-shutdown () null)
(defun test-client-work-shutdown ()
  "Test pool closure during inline execution and shutdown of queued work."
  (world-server-tests--call
   (lambda (server configuration root)
     (dolist (phase '(:running :prepared :queued))
       (let* ((entry       (world-client-entry configuration))
              (channel     (getf (rest (world-server-tests--open
                                        entry (world-tests--workspace root (format nil "shutdown-~A" phase))))
                                 :session-id))
              (application (world-host-application (world-server--find-host server channel)))
              (controller  (application-input-controller application)))
         (let ((entered   (sb-thread:make-semaphore))
               (release   (sb-thread:make-semaphore))
               (completed (sb-thread:make-semaphore))
               (work      nil)
               (waiter    nil)
               (failure   nil)
               (ran-p     nil))
           (application-world-terminal-pause application)
           (unwind-protect
                (progn
                  (setf waiter
                        (make-thread
                         (lambda ()
                           (let ((*client-work-poll-seconds* 60))
                             (unwind-protect
                                  (handler-case
                                      (application-clients-call-as-work
                                       application
                                       (lambda ()
                                         (sb-thread:signal-semaphore entered)
                                         (sb-thread:wait-on-semaphore release)
                                         (setf ran-p t)))
                                    (world-terminal-error (condition)
                                      (setf failure condition)))
                               (sb-thread:signal-semaphore completed))))
                         :name "client work shutdown waiter"))
                  (test-assert
                   (task-tests--wait-until
                    (lambda ()
                      (with-lock-held ((application-input-controller-lock controller))
                        (let ((items (deque->list (application-input-controller-work-items controller))))
                          (when (and (= 1 (length items)) (eq (first (first items)) ':client-work))
                            (setf work (second (first items)))))))
                    10)
                   "the paused channel retains the inline job until dispatch")
                  (ecase phase
                    (:running
                     (application-world-terminal-resume application)
                     (test-assert (sb-thread:wait-on-semaphore entered :timeout 3)
                                  "the channel enters the operation before its pool closes")
                     (job-pool-close (job-pool work))
                     (test-assert (not (sb-thread:wait-on-semaphore completed :timeout 0.05))
                                  "closing the pool does not interrupt its inline channel thread")
                     (sb-thread:signal-semaphore release))
                    (:prepared
                     (application-input-controller--prepare-shutdown controller ':shutdown))
                    (:queued
                     (application-input-controller-stop controller)))
                  (test-assert (sb-thread:wait-on-semaphore completed :timeout 3)
                               "terminal publication wakes the caller without the shutdown poll")
                  (test-assert (and (typep failure 'client-work-cancelled)
                                    (eq (client-work-cancelled-reason failure) ':shutdown)
                                    (eq ran-p (eq phase ':running)))
                               "shutdown cancels admission without interrupting an admitted operation")
                  (test-assert (and (eq (job-pool-lifecycle-state (job-pool work)) ':closed)
                                    (not (job-run-inline work)))
                               "the caller closes its pool and terminal work cannot run again")
                  (when (eq phase ':running)
                    (test-assert (eq ':alive (application-clients-call-as-work application (lambda () ':alive)))
                                 "the channel accepts work after a caller's pool closes")))
             (sb-thread:signal-semaphore release)
             (when work
               (job-cancel work :reason ':shutdown))
             (when waiter
               (join-thread waiter))))))))
  nil)
