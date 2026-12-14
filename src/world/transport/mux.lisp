(in-package #:autolith)

;;;; -- Physical World Connections --

(defparameter *world-mux-frame-limit* 256
  "Normal frames per physical writer, including the frame being flushed.")

(defparameter *world-mux-octet-limit* (* 16 1024 1024)
  "Normal writer bytes, including the frame being flushed.")

(defparameter *world-mux-control-limit* 64
  "Extra small reply and retirement frames reserved on a physical writer.")

(defparameter *world-mux-route-limit* 32
  "Maximum live and retiring routes on a physical connection.")

(defparameter *world-mux-request-limit* 64
  "Maximum pending requests on a client connection.")

(defstruct world-mux-item
  "One charged queue entry with optional writer preparation and post-flush actions."
  payload
  (size 0)
  prepare
  after)

(defstruct world-mux-queue
  "A bounded FIFO. The caller serializes access, including capacity checks."
  head
  tail
  (frames 0)
  (octets 0))

(defstruct world-mux-ticket
  "One outstanding request and its eventual wire outcome."
  identifier
  method
  operation-id
  route
  payload-route
  outcome)

(defstruct world-mux-route
  "An ordered subscription and the local state needed to retire or restore it."
  connection
  identifier
  channel-id
  topics
  fields
  request-id
  principal
  epoch
  (cursor 0)
  requested-epoch
  requested-cursor
  (received-cursor 0)
  (queue (make-world-mux-queue))
  cut
  payloads
  ready-p
  received-ready-p
  received-closed-p
  delivering-p
  (outstanding-frames 0)
  (outstanding-octets 0)
  close-reason
  output-failed-p
  ;; Published under the connection mutex before unexpected physical retirement.
  unexpected-loss-p
  cleanup-function
  prepare-function
  ready-function
  event-function
  close-function
  worker)

(-> world-mux-route-watches-p (world-mux-route) boolean)
(defun world-mux-route-watches-p (route)
  "Return true if ROUTE is read-only."
  (not (null (getf (world-mux-route-fields route) :watches-p))))

(-> world-mux-route-approves-p (world-mux-route) boolean)
(defun world-mux-route-approves-p (route)
  "Return true if ROUTE can receive approval requests."
  (not (null (getf (world-mux-route-fields route) :approves-p))))

(-> world-mux-route-evaluates-p (world-mux-route) boolean)
(defun world-mux-route-evaluates-p (route)
  "Return true if ROUTE accepts evaluation requests."
  (not (null (getf (world-mux-route-fields route) :evaluates-p))))

(defstruct (world-mux-resumption (:constructor make-world-mux-resumption ()) (:copier nil))
  "Private state for resuming an operation scope at the same world endpoint."
  (lock (make-lock "Autolith world resumption"))
  active-p
  host
  port
  server-id
  scope
  (counter 0))

(defstruct world-mux-connection
  "State common to the consumer and provider ends of the physical protocol."
  socket
  stream
  server
  endpoint
  capabilities
  ;; Informational metadata from hello, not a process identity or authority.
  client-pid
  hello
  physical-ready-p
  failure
  principal
  scope
  resumption
  scope-lease
  (operation-counter 0)
  (request-counter 0)
  (route-counter 0)
  (last-subscription 0)
  (lock (make-lock "Autolith world connection"))
  (changed (make-condition-variable :name "Autolith world connection"))
  (output (make-world-mux-queue))
  checkpoint-frame
  (work (make-world-mux-queue))
  (control (make-world-mux-queue))
  (queries (make-world-mux-queue))
  (pending (make-hash-table))
  (routes (make-hash-table :test 'equal))
  upload-store
  reason
  reconnect-id
  recovering-p
  draining-p
  closing-p
  closed-p
  writer
  supervisor
  workers)

(-> world-mux--report-failure (string condition) null)
(defun world-mux--report-failure (context condition)
  "Write CONTEXT and a sanitized report of CONDITION to local stderr."
  (handler-case
      (format *error-output* "~&~A~%"
              (sanitize-text (format nil "World ~A failed (~A): ~A"
                                     context (type-of condition) (condition--report-text condition))
                             :single-line-p t))
    (serious-condition () nil))
  nil)

(-> world-mux--wake (world-mux-connection) null)
(defun world-mux--wake (connection)
  "Wake every observer after changing connection state under its mutex."
  (sb-thread:condition-broadcast (world-mux-connection-changed connection))
  nil)

(-> world-mux--wait (world-mux-connection) t)
(defun world-mux--wait (connection)
  "Wait for state to change, releasing and reacquiring the connection mutex."
  (condition-wait (world-mux-connection-changed connection)
                  (world-mux-connection-lock connection)))

(-> world-mux--queue-add (world-mux-queue list &key (:octet-limit integer) (:frame-limit integer)) boolean)
(defun world-mux--queue-add (queue items &key octet-limit frame-limit)
  "Append ITEMS atomically if the whole list fits both limits."
  (let ((frames (length items))
        (octets (reduce #'+ items :key #'world-mux-item-size)))
    (when (and (<= (+ (world-mux-queue-frames queue) frames) frame-limit)
               (<= (+ (world-mux-queue-octets queue) octets) octet-limit))
      (when items
        (if (world-mux-queue-tail queue)
            (setf (rest (world-mux-queue-tail queue)) items)
            (setf (world-mux-queue-head queue) items))
        (setf (world-mux-queue-tail queue) (last items))
        (incf (world-mux-queue-frames queue) frames)
        (incf (world-mux-queue-octets queue) octets))
      t)))

(-> world-mux--queue-pop (world-mux-queue) (option world-mux-item))
(defun world-mux--queue-pop (queue)
  "Remove the front item and release its capacity."
  (when-let ((item (pop (world-mux-queue-head queue))))
    (unless (world-mux-queue-head queue)
      (setf (world-mux-queue-tail queue) nil))
    (decf (world-mux-queue-frames queue))
    (decf (world-mux-queue-octets queue) (world-mux-item-size item))
    item))

(-> world-mux--output-item (list &optional (option function)) world-mux-item)
(defun world-mux--output-item (packet &optional after)
  "Encode PACKET for the output queue."
  (let ((frame (world-frame-encode packet)))
    (make-world-mux-item :payload frame :size (length frame) :after after)))

(defgeneric world-mux-route-output-item (route packet)
  (:documentation "Prepare a charged output item for PACKET on ROUTE."))

(defmethod world-mux-route-output-item ((route world-mux-route) packet)
  "Encode ordinary route output directly."
  (let ((item (world-mux--output-item packet)))
    (setf (world-mux-item-prepare item)
          (lambda () (unless (world-mux-route-output-failed-p route) item)))
    item))

(-> world-mux--enqueue-output (world-mux-connection list &key (:control-p boolean)) boolean)
(defun world-mux--enqueue-output (connection items &key control-p)
  "Admit a whole batch under the connection mutex, optionally using the small-frame reserve."
  (let* ((reserve (if (and control-p (every (lambda (item) (<= (world-mux-item-size item) 4096)) items))
                      *world-mux-control-limit*
                      0))
         (queue   (world-mux-connection-output connection)))
    (when (and (not (world-mux-connection-reason connection))
               (world-mux--queue-add queue items
                                     :frame-limit (+ *world-mux-frame-limit* reserve)
                                     :octet-limit (+ *world-mux-octet-limit* (* reserve 4096))))
      (world-mux--wake connection)
      t)))

(-> world-mux--stop-locked (world-mux-connection keyword) null)
(defun world-mux--stop-locked (connection reason)
  "Stop physical I/O once with the mutex held, then wake workers and waiters."
  (unless (world-mux-connection-reason connection)
    (let ((reason (if (world-mux-connection-checkpoint-frame connection) ':checkpoint reason)))
      (setf (world-mux-connection-reason connection) reason
            (world-mux-connection-checkpoint-frame connection) nil
            (world-mux-connection-physical-ready-p connection) nil)
      (when (world-mux-connection-server connection)
        (loop for route being the hash-values of (world-mux-connection-routes connection)
              unless (world-mux-route-close-reason route)
                do (when (member reason '(:disconnected :protocol-error :slow-consumer))
                     (setf (world-mux-route-unexpected-loss-p route) t))
                   (world-mux--finish-route-locked route reason))))
    ; mallet:suppress no-ignore-errors -- the socket may already have failed
    (ignore-errors (sb-bsd-sockets:socket-shutdown (world-mux-connection-socket connection)
                                                  :direction ':io)))
  (world-mux--wake connection))

(-> world-mux--stop (world-mux-connection keyword) null)
(defun world-mux--stop (connection reason)
  "Shut down physical I/O before any joins."
  (with-lock-held ((world-mux-connection-lock connection))
    (world-mux--stop-locked connection reason)))

(-> world-mux--send-terminal-frame (sb-bsd-sockets:socket (vector (unsigned-byte 8))) boolean)
(defun world-mux--send-terminal-frame (socket frame)
  "Send FRAME on a nonblocking socket until complete or backpressured."
  (loop
    (multiple-value-bind (count interrupted-p)
        (sb-sys:without-interrupts
          (let ((count (sb-bsd-sockets:socket-send socket frame nil :nosignal t)))
            ;; SBCL returns NIL for both EAGAIN and EINTR. Retry only EINTR.
            (values count (and (not count)
                               (= (sb-bsd-sockets::socket-errno) sb-bsd-sockets-internal::eintr)))))
      (cond
        (interrupted-p
         nil)
        ((or (not count) (zerop count))
         (return nil))
        ((= count (length frame))
         (return t))
        (t
         (setf frame (subseq frame count)))))))

(-> world-mux--send-terminal-locked (world-mux-connection (vector (unsigned-byte 8)) keyword) boolean)
(defun world-mux--send-terminal-locked (connection frame reason)
  "Send a terminal frame at an idle writer boundary and shut down without waiting."
  (let ((sent-p nil))
    (unless (or (world-mux-connection-reason connection)
                (world-mux-queue-head (world-mux-connection-output connection)))
      (let ((socket (world-mux-connection-socket connection)))
        (setf sent-p
              (handler-case
                  (progn
                    (setf (sb-bsd-sockets:non-blocking-mode socket) t)
                    (world-mux--send-terminal-frame socket frame))
                (error () nil)))))
    (world-mux--stop-locked connection reason)
    sent-p))

(-> world-mux--finish-checkpoint-output (world-mux-connection) null)
(defun world-mux--finish-checkpoint-output (connection)
  "Send the reserved GOAWAY at a frame boundary or abort I/O without waiting."
  (with-lock-held ((world-mux-connection-lock connection))
    (world-mux--finish-checkpoint-output-locked connection))
  nil)

(-> world-mux--finish-checkpoint-output-locked (world-mux-connection) null)
(defun world-mux--finish-checkpoint-output-locked (connection)
  "Use the reserved terminal frame once, under the connection mutex."
  (when-let ((frame (world-mux-connection-checkpoint-frame connection)))
    (world-mux--send-terminal-locked connection frame ':checkpoint))
  nil)

(-> world-mux--flush-item (stream world-mux-item) null)
(defun world-mux--flush-item (stream item)
  "Prepare, write and flush the charged FIFO head outside the connection mutex."
  (let ((prepared (if (world-mux-item-prepare item) (funcall (world-mux-item-prepare item)) item)))
    (when prepared
      (write-sequence (world-mux-item-payload prepared) stream)
      (finish-output stream)))
  nil)

(-> world-mux--write-loop (world-mux-connection) null)
(defun world-mux--write-loop (connection)
  "Run the connection writer. Release the slot and byte budget for each frame after flushing it."
  (let ((queue  (world-mux-connection-output connection))
        (stream (world-mux-connection-stream connection)))
    (handler-case
        (loop for item = (with-lock-held ((world-mux-connection-lock connection))
                           (loop until (or (world-mux-connection-reason connection)
                                           (world-mux-queue-head queue)
                                           (world-mux-connection-checkpoint-frame connection))
                                 do (world-mux--wait connection))
                           (unless (world-mux-connection-reason connection)
                             (or (first (world-mux-queue-head queue))
                                 (world-mux--finish-checkpoint-output-locked connection))))
              while item
              do (world-mux--flush-item stream item)
                 (with-lock-held ((world-mux-connection-lock connection))
                   (world-mux--queue-pop queue))
                 (when-let ((after (world-mux-item-after item)))
                   (funcall after)))
      (error () (world-mux--stop connection ':disconnected))))
  nil)

(-> world-mux--start-io (world-mux-connection sb-bsd-sockets:socket) null)
(defun world-mux--start-io (connection socket)
  "Install fresh physical I/O with the connection mutex held."
  (let ((stream (world-mux--socket-stream socket)))
    (setf (world-mux-connection-socket connection) socket
          (world-mux-connection-stream connection) stream
          (world-mux-connection-output connection) (make-world-mux-queue)
          (world-mux-connection-reason connection) nil
          (world-mux-connection-request-counter connection) 0
          (world-mux-connection-writer connection)
          (make-thread (lambda () (world-mux--write-loop connection)) :name "Autolith world writer")))
  nil)

(-> world-mux--finish-io (world-mux-connection) null)
(defun world-mux--finish-io (connection)
  "Join the writer and release physical resources after socket shutdown."
  (when-let ((writer (world-mux-connection-writer connection)))
    (sb-thread:join-thread writer :default nil))
  (when-let ((stream (world-mux-connection-stream connection)))
    ; mallet:suppress no-ignore-errors -- stream release follows a transport failure
    (ignore-errors (close stream :abort t)))
  (let ((abandoned
          (with-lock-held ((world-mux-connection-lock connection))
            (prog1 (loop for item = (world-mux--queue-pop (world-mux-connection-output connection))
                         while item collect item)
              (setf (world-mux-connection-output connection) (make-world-mux-queue)
                    (world-mux-connection-socket connection) nil
                    (world-mux-connection-stream connection) nil
                    (world-mux-connection-writer connection) nil)))))
    (dolist (item abandoned)
      (when-let ((after (world-mux-item-after item)))
        (funcall after))))
  nil)

(-> world-mux-await-closed (world-mux-connection) null)
(defun world-mux-await-closed (connection)
  "Wait for the connection owner to finish transport and route cleanup."
  (when-let ((supervisor (world-mux-connection-supervisor connection)))
    (unless (eq supervisor (current-thread))
      (sb-thread:join-thread supervisor :default nil)))
  nil)

(-> world-mux--route-event (world-mux-route keyword &key (:cursor integer) (:data t) (:operation-id (option string))) list)
(defun world-mux--route-event (route topic &key cursor data operation-id)
  "Build a route event with typed payload DATA."
  (append (list :event :subscription-id (world-mux-route-identifier route)
                :epoch (world-mux-route-epoch route) :cursor cursor :topic topic)
          (when-let ((channel-id (world-mux-route-channel-id route)))
            (list :channel-id channel-id))
          (when operation-id (list :operation-id operation-id))
          (list :data data)))

(-> world-mux--finish-route-locked (world-mux-route (or keyword list)) null)
(defun world-mux--finish-route-locked (route reason)
  "Record one retirement reason and wake the route owner under the connection mutex."
  (unless (world-mux-route-close-reason route)
    (world-mux-payload--discard-locked route)
    (setf (world-mux-route-close-reason route) reason)
    (world-mux--wake (world-mux-route-connection route)))
  nil)

(-> world-mux--finish-routes (world-mux-connection keyword) null)
(defun world-mux--finish-routes (connection reason)
  "Retire all registered routes and wait outside the mutex for their owners."
  (let ((workers (with-lock-held ((world-mux-connection-lock connection))
                   (loop for route being the hash-values of (world-mux-connection-routes connection)
                         do (world-mux--finish-route-locked route reason)
                         collect (world-mux-route-worker route)))))
    (dolist (worker workers)
      (when worker (sb-thread:join-thread worker :default nil))))
  nil)

(-> world-mux--release-route (world-mux-route (option function)) null)
(defun world-mux--release-route (route callback)
  "Run the terminal callback outside transport locks, then release the slot for ROUTE."
  (let ((connection (world-mux-route-connection route)))
    (unwind-protect
         (when callback
           (handler-case (funcall callback (world-mux-route-close-reason route))
             (error () nil)))
      (with-lock-held ((world-mux-connection-lock connection))
          (setf (world-mux-route-queue route) (make-world-mux-queue)
                (world-mux-route-cut route) nil)
        (remhash (world-mux-route-identifier route) (world-mux-connection-routes connection))
        (world-mux--wake connection))))
  nil)
