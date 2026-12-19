(in-package #:autolith)

;;;; -- Provider Turns on a Broker Connection --

(defclass broker-model-provider (model-provider)
  ((broker
    :initarg       :broker
    :reader        broker-model-provider-broker
    :type          remote-authority-broker
    :documentation "The connection to the owner of the provider credentials.")
   (channel
    :initarg       :channel
    :reader        broker-model-provider-channel
    :type          string
    :documentation "The channel bound to this connection.")
   (configuration
    :initarg       :configuration
    :initform      (make-configuration)
    :reader        provider-configuration
    :type          configuration
    :documentation "The guest configuration for local accounting and history projection."))
  (:documentation "A guest provider that sends conversation items and tool schemas to the broker."))

(defclass broker-provider-turn ()
  ((thread
    :accessor      broker-provider-turn-thread
    :documentation "The worker that owns the provider call.")
   (active-p
    :initform      nil
    :accessor      broker-provider-turn-active-p
    :documentation "Only the worker reads or writes this flag inside the cancellation scope.")
   (cancelled-p
    :initform      nil
    :accessor      broker-provider-turn-cancelled-p
    :documentation "The server requests cancellation under the queue lock.")
   (frames
    :initform      (make-deque)
    :reader        broker-provider-turn-frames
    :documentation "The pending events followed by the terminal result or failure.")
   (lock
    :initform      (make-lock "Provider events")
    :reader        broker-provider-turn-lock
    :documentation "The lock for the pending frames.")
   (space
    :initform      (make-condition-variable)
    :reader        broker-provider-turn-space
    :documentation "The producer waits here when the guest falls behind."))
  (:documentation "One asynchronous provider request owned by a control connection."))


;;;; -- Plain Response Data --

(-> broker-provider--metadata (provider-response-metadata) list)
(defun broker-provider--metadata (metadata)
  "Return the public response fields of METADATA."
  (list :model              (provider-response-metadata-model metadata)
        :finish-reason      (provider-response-metadata-finish-reason metadata)
        :cache-write-tokens (provider-response-metadata-cache-write-tokens metadata)
        :usage-observed-p   (cl-llm-provider-api:provider-response-metadata-usage-observed-p metadata)
        :reasoning-context  (provider-response-metadata-reasoning-context metadata)))

(-> broker-provider--event (provider-event) list)
(defun broker-provider--event (event)
  "Project stream events without forwarding host conditions or retry diagnostics."
  (typecase event
    (assistant-delta-event
     (list :assistant (assistant-delta-event-text event)))
    (reasoning-delta-event
     (list :reasoning (reasoning-delta-event-text event)))
    (provider-item-event
     (list :item (json-encode (cl-llm-provider-api:provider-item-event-item event))))
    (provider-response-metadata-event
     (list :metadata (broker-provider--metadata (provider-response-metadata-event-metadata event))))
    (cl-llm-provider-api:provider-completed-event
     (list :completed
           (cl-llm-provider-api:provider-completed-event-response-id event)
           (when-let ((usage (cl-llm-provider-api:provider-completed-event-usage event)))
             (json-encode usage))
           (when-let ((metadata (cl-llm-provider-api:provider-completed-event-metadata event)))
             (broker-provider--metadata metadata))
           (cl-llm-provider-api:provider-completed-event-turn-completion event)))
    (cl-llm-provider-api:provider-progress-event
     '(:progress))))

(-> broker-provider--result (provider-result) list)
(defun broker-provider--result (result)
  "Return the normalized response fields of RESULT without any provider objects."
  (list :result (provider-result-response-id result)
        (json-encode (coerce (provider-result-output-items result) 'vector))
        (json-encode (coerce (provider-result-tool-calls result) 'vector))
        (when-let ((usage (provider-result-usage result)))
          (json-encode usage))
        (when-let ((metadata (provider-result-metadata result)))
          (broker-provider--metadata metadata))
        (provider-result-turn-state result)
        (provider-result-turn-completion result)))

(-> broker-provider--decode-result (list) provider-result)
(defun broker-provider--decode-result (frame)
  "Reconstruct a guest result from a terminal FRAME."
  (destructuring-bind (tag identifier items calls usage metadata state completion) frame
    (declare (ignore tag))
    (make-instance 'provider-result
                   :response-id     identifier
                   :output-items    (coerce (json-decode items) 'list)
                   :tool-calls      (coerce (json-decode calls) 'list)
                   :usage           (and usage (json-decode usage))
                   :metadata        (and metadata (apply #'make-instance 'provider-response-metadata metadata))
                   :turn-state      state
                   :turn-completion completion)))

(-> broker-provider--decode-event (list) provider-event)
(defun broker-provider--decode-event (frame)
  "Reconstruct the presentation event in FRAME."
  (let ((data (second frame)))
    (ecase (first frame)
      (:assistant
       (make-instance 'assistant-delta-event :text data))
      (:reasoning
       (make-instance 'reasoning-delta-event :text data))
      (:item
       (make-instance 'provider-item-event :item (json-decode data)))
      (:metadata
       (make-instance 'provider-response-metadata-event
                      :metadata (apply #'make-instance 'provider-response-metadata data)))
      (:completed
       (make-instance 'cl-llm-provider-api:provider-completed-event
                      :response-id     data
                      :usage           (when-let ((usage (third frame)))
                                         (json-decode usage))
                      :metadata        (when-let ((metadata (fourth frame)))
                                         (apply #'make-instance 'provider-response-metadata metadata))
                      :turn-completion (fifth frame)))
      (:progress
       (make-instance 'cl-llm-provider-api:provider-progress-event)))))


;;;; -- Guest --

(defmethod provider-stream-turn ((provider broker-model-provider) (conversation conversation)
                                 &key (tool-namespaces #()) (event-callback #'identity)
                                   goal-context compaction-p)
  "Stream one turn. Release the control connection between polls and during callbacks."
  (let* ((broker  (broker-model-provider-broker provider))
         (channel (broker-model-provider-channel provider))
         (items   (conversation-input-items-for-request conversation :include-ephemeral-p (not compaction-p)))
         (handle  nil))
    (unwind-protect
         (loop initially (setf handle (remote-authority-broker--call
                                       broker ':provider-start channel (json-encode (coerce items 'vector))
                                       (json-encode tool-namespaces) goal-context compaction-p))
               for frame = (remote-authority-broker--call broker ':provider-next channel handle)
               do (case (first frame)
                    ((nil)
                     (sleep 0.02))
                    (:result
                     (setf handle nil)
                     (return (broker-provider--decode-result frame)))
                    (:failed
                     (setf handle nil)
                     (error 'provider-error :message "The broker provider request failed."))
                    (otherwise
                     (funcall event-callback (broker-provider--decode-event frame)))))
      (when handle
        (ignore-errors (remote-authority-broker--call broker ':provider-cancel channel handle))))))


;;;; -- Application Turns --

(-> broker-guest-provider-turn (function function function) provider-result)
(defun broker-guest-provider-turn (request-function provider-function event-callback)
  "Run one guest request with the provider and dynamic bindings of the application turn.
Return the original result so that guest output cannot authorize a different tool call."
  (let ((started-p nil)
        (result    nil)
        (failure   nil))
    (flet ((start (frame send receive)
             (unless (and (not started-p) (equal frame '(:provider-live)))
               (error 'broker-protocol-error :operation ':provider-live))
             (setf started-p t)
             (flet ((observe (event)
                      (let ((data (broker-provider--event event)))
                        (cond
                          (data
                           ;; Drain each reply before the next write so neither pipe can fill.
                           (funcall send (list :provider-event data))
                           (let ((reply (funcall receive)))
                             (unless (equal reply (list :event data))
                               (error 'broker-protocol-error :operation ':provider-event))
                             (funcall event-callback (broker-provider--decode-event (second reply)))))
                          (t
                           ;; Retry conditions and local status events belong to the broker.
                           (funcall event-callback event))))))
               ;; Complete the exchange before the broker compacts and retries a request.
               (handler-case
                   (setf result (funcall provider-function #'observe))
                 (provider-context-budget-error (condition)
                   (setf failure condition)))
               (funcall send (if failure
                                 '(:provider-abort nil)
                                 (list :provider-end (broker-provider--result result)))))))
      (let* ((*broker-guest-event-function* #'start)
             (reply                        (funcall request-function '(:provider-turn))))
        (when failure
          (error failure))
        (unless (and result
                     (equal reply (mapcar (lambda (item) (json-get item "call_id"))
                                          (remove-if-not #'function-call-item-p
                                                         (provider-result-output-items result)))))
          (error 'broker-protocol-error :operation ':provider-turn))
        result))))

(-> broker-guest-provider-request (tool-context function function) list)
(defun broker-guest-provider-request (context send-event receive-frame)
  "Forward live events and return the ordered tool call identifiers for the broker to verify."
  (unless (typep (agent-provider (tool-context-agent context)) 'broker-model-provider)
    (error 'broker-protocol-error :operation ':provider-turn))
  (funcall send-event '(:provider-live))
  (loop for frame = (funcall receive-frame)
        do (destructuring-bind (operation data) frame
             (ecase operation
               (:provider-event
                (funcall send-event (broker-provider--event (broker-provider--decode-event data))))
               (:provider-abort
                (return nil))
               (:provider-end
                (unless (eq (first data) ':result)
                  (error 'broker-protocol-error :operation operation))
                (let ((result (broker-provider--decode-result data)))
                  (return (loop for item in (provider-result-output-items result)
                                when (function-call-item-p item)
                                  collect (json-get item "call_id")))))))))


;;;; -- Broker --

(-> broker-provider--publish (broker-provider-turn list) null)
(defun broker-provider--publish (turn frame)
  "Queue FRAME with bounded backpressure on the provider worker only."
  (let ((frames (broker-provider-turn-frames turn))
        (lock   (broker-provider-turn-lock turn)))
    (with-lock-held (lock)
      (loop while (and (>= (deque-count frames) 64) (not (broker-provider-turn-cancelled-p turn)))
            do (condition-wait (broker-provider-turn-space turn) lock))
      (when (broker-provider-turn-cancelled-p turn)
        (throw turn nil))
      (deque-push-back frames frame)))
  nil)

(-> broker-provider--objects (string) vector)
(defun broker-provider--objects (text)
  "Decode TEXT as a JSON array of objects."
  (let ((objects (json-decode text)))
    (unless (and (vectorp objects) (not (stringp objects)) (every #'json-object-p objects))
      (error 'broker-protocol-error :operation ':provider-start))
    objects))

(-> broker-provider--run (broker-provider-turn application list) null)
(defun broker-provider--run (turn application arguments)
  "Execute a detached request using only the broker configuration and provider."
  (handler-case
      (destructuring-bind (history schemas goal-context compaction-p) arguments
        (let ((conversation (conversation-create (application-configuration application)))
              (namespaces   (broker-provider--objects schemas)))
          (unless (every (lambda (schema) (equal (json-get schema "type") "namespace")) namespaces)
            (error 'broker-protocol-error :operation ':provider-start))
          (setf (conversation-input-items conversation) (coerce (broker-provider--objects history) 'list))
          (flet ((observe (event)
                   (when-let ((frame (broker-provider--event event)))
                     (broker-provider--publish turn frame))))
            (with-lock-held ((broker-provider-turn-lock turn))
              (when (broker-provider-turn-cancelled-p turn)
                (throw turn nil)))
            (let ((result (provider-stream-turn (application-provider application) conversation
                                                :tool-namespaces namespaces
                                                :goal-context    goal-context
                                                :compaction-p    compaction-p
                                                :event-callback  #'observe)))
              (broker-provider--publish turn (broker-provider--result result))))))
    (error ()
      (broker-provider--publish turn '(:failed)))))

(-> broker-provider--cancel (broker-provider-turn) null)
(defun broker-provider--cancel (turn)
  "Unwind the provider call and wait for its cleanup before releasing TURN."
  (let ((thread (broker-provider-turn-thread turn)))
    (with-lock-held ((broker-provider-turn-lock turn))
      (setf (broker-provider-turn-cancelled-p turn) t)
      (condition-notify (broker-provider-turn-space turn)))
    ;; Allow the worker to stop at the request boundary or its next event.
    ;; Interrupt only if the transport is still waiting for the provider.
    (loop repeat 10 while (thread-alive-p thread) do (sleep 0.005))
    (when (thread-alive-p thread)
      (ignore-errors
        (interrupt-thread thread (lambda ()
                                   (when (broker-provider-turn-active-p turn)
                                     (throw turn nil))))))
    (ignore-errors (join-thread thread)))
  nil)

(-> broker-provider--start (application list) broker-provider-turn)
(defun broker-provider--start (application arguments)
  "Start a worker that owns a detached provider turn."
  (let ((turn (make-instance 'broker-provider-turn)))
    (setf (broker-provider-turn-thread turn)
          (make-thread (lambda ()
                         (catch turn
                           (unwind-protect
                                (progn
                                  (setf (broker-provider-turn-active-p turn) t)
                                  (broker-provider--run turn application arguments))
                             (setf (broker-provider-turn-active-p turn) nil))))
                       :name "Broker provider turn"))
    turn))

(-> broker-provider-close (hash-table) null)
(defun broker-provider-close (turns)
  "Cancel all requests that belong to a disconnected guest."
  (loop for turn being the hash-values of turns do (broker-provider--cancel turn))
  (clrhash turns)
  nil)

(-> broker-provider-dispatch (&key (:broker in-process-authority-broker) (:channel string)
                                    (:turns hash-table) (:request list)) t)
(defun broker-provider-dispatch (&key broker channel turns request)
  "Start, poll or cancel the single active provider turn for CHANNEL."
  (let ((operation (first request))
        (handle    (third request)))
    (unless (equal (second request) channel)
      (error 'broker-protocol-error :operation operation))
    (ecase operation
      (:provider-start
       (unless (and (zerop (hash-table-count turns)) (= (length request) 6)
                    (stringp handle) (stringp (fourth request))
                    (typep (fifth request) '(option string)) (typep (sixth request) 'boolean))
         (error 'broker-protocol-error :operation operation))
       (authority-broker-permission-mode broker channel)
       (let ((key (daemon-random-nonce)))
         (setf (gethash key turns) (broker-provider--start (authority-broker-application broker) (cddr request)))
         key))
      ((:provider-next :provider-cancel)
       (let ((turn (and (= (length request) 3) (stringp handle) (gethash handle turns))))
         (unless turn
           (error 'broker-protocol-error :operation operation))
         (if (eq operation ':provider-cancel)
             (broker-provider-close turns)
             (with-lock-held ((broker-provider-turn-lock turn))
               (let ((frame (deque-pop-front (broker-provider-turn-frames turn))))
                 (when (member (first frame) '(:result :failed))
                   (remhash handle turns))
                 (condition-notify (broker-provider-turn-space turn))
                 frame))))))))
