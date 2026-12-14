(in-package #:autolith)

;;;; -- World Mux Client --

(-> world-mux--next-operation-locked (world-mux-connection) string)
(defun world-mux--next-operation-locked (connection)
  "Allocate the next operation ID in the negotiated scope. The connection mutex must be held."
  (unless (and (world-mux-connection-scope connection)
               (< (world-mux-connection-operation-counter connection) #xffffffffffffffff))
    (world-mux-reject ':unavailable "No world operation identity is available."))
  (format nil "~A:~D" (world-mux-connection-scope connection)
          (incf (world-mux-connection-operation-counter connection))))

(-> world-mux--interrupt (world-mux-connection world-mux-ticket &key (:possibly-executed-p boolean)) nil)
(defun world-mux--interrupt (connection ticket &key (possibly-executed-p t))
  "Report an interrupted request without retrying it."
  (error 'world-mux-interrupted
         :message             "The world connection closed before replying."
         :identifier          (world-mux-ticket-identifier ticket)
         :method              (world-mux-ticket-method ticket)
         :operation-id        (world-mux-ticket-operation-id ticket)
         :reconnect-id        (world-mux-connection-reconnect-id connection)
         :possibly-executed-p possibly-executed-p))

(-> world-mux--submit-locked (world-mux-connection keyword &key (:fields list) (:route (option world-mux-route)))
    world-mux-ticket)
(defun world-mux--submit-locked (connection method &key fields route)
  "Register a pending request and queue its frame in ID order within the connection limits.
The connection mutex must be held."
  (let* ((identifier   (1+ (world-mux-connection-request-counter connection)))
         (operation-id (getf fields :operation-id))
         (control-p    (world-mux--method-policy method ':client-control-p))
         (ticket       (make-world-mux-ticket :identifier identifier :method method
                                             :operation-id operation-id :route route)))
    (when (or (world-mux-connection-reason connection)
              (and (not (eq method ':hello)) (not (world-mux-connection-physical-ready-p connection))))
      (world-mux--interrupt connection ticket :possibly-executed-p nil))
    (unless (and (<= identifier #xffffffffffffffff)
                 (< (hash-table-count (world-mux-connection-pending connection))
                    (+ *world-mux-request-limit* (if control-p *world-mux-control-limit* 0))))
      (world-mux-reject ':busy "The connection cannot admit another pending request."))
    (let ((item (world-mux--output-item (list* method :id identifier fields))))
      (unless (world-mux--enqueue-output connection (list item) :control-p control-p)
        (world-mux-reject ':busy "The world connection writer is full.")))
    (setf (world-mux-connection-request-counter connection) identifier
          (gethash identifier (world-mux-connection-pending connection)) ticket)
    ticket))

(-> world-mux--ticket-result (world-mux-connection world-mux-ticket) t)
(defun world-mux--ticket-result (connection ticket)
  "Wait for an ordered reader outcome and deliver its result or typed error."
  (let ((outcome (with-lock-held ((world-mux-connection-lock connection))
                   (loop until (or (world-mux-ticket-outcome ticket) (world-mux-connection-reason connection))
                         do (world-mux--wait connection))
                   (or (world-mux-ticket-outcome ticket)
                       (world-mux--interrupt connection ticket)))))
    (case (first outcome)
      (:result
       (second outcome))
      (:error
       (let ((failure (second outcome)))
         (world-mux-reject (getf failure :code) (getf failure :message) (getf failure :details))))
      (:goaway
       (error 'world-mux-interrupted :message      "The world connection closed before replying."
                                     :identifier   (world-mux-ticket-identifier ticket)
                                     :method       (world-mux-ticket-method ticket)
                                     :operation-id (world-mux-ticket-operation-id ticket)
                                     :reconnect-id (second outcome))))))

(-> world-mux--client-ready (world-mux-connection keyword) null)
(defun world-mux--client-ready (connection method)
  "Wait for planned recovery except on a route worker or for a history read after hello."
  (loop while (and (world-mux-connection-recovering-p connection)
                   (not (world-mux-connection-closing-p connection))
                   (not (world-mux-connection-closed-p connection))
                   (not (and (world-mux--method-policy method ':during-recovery-p)
                             (world-mux-connection-physical-ready-p connection)))
                   (not (loop for route being the hash-values of (world-mux-connection-routes connection)
                              thereis (eq (world-mux-route-worker route) (current-thread)))))
        do (world-mux--wait connection))
  nil)

(-> world-mux-begin-call (world-mux-connection keyword &key (:channel-id (option string)) (:fields list)
                                                           (:route (option world-mux-route)) (:wait-for-recovery-p boolean)
                                                           (:connection-id (option string)))
    world-mux-ticket)
(defun world-mux-begin-call (connection method &key channel-id fields route (wait-for-recovery-p t) connection-id)
  "Queue a call and return its ticket. Allocate missing mutation IDs in request order."
  (with-lock-held ((world-mux-connection-lock connection))
    (if wait-for-recovery-p
        (world-mux--client-ready connection method)
        (when (world-mux-connection-recovering-p connection)
          (world-mux-reject ':unavailable "The world connection is recovering.")))
    (when (and connection-id (not (equal connection-id (getf (world-mux-connection-hello connection) :connection-id))))
      (world-mux-reject ':unavailable "The physical world connection changed."))
    (let ((arguments (append (when channel-id (list :channel-id channel-id)) fields)))
      (when (and route (not (assoc method *world-mux-world-methods*)))
        (unless (and (eq (world-mux-route-connection route) connection)
                     (world-mux-route-ready-p route)
                     (not (world-mux-route-close-reason route)))
          (world-mux-reject ':unavailable "The channel subscription is unavailable."))
        (unless (get-properties arguments '(:subscription-id))
          (setf arguments (list* :subscription-id (world-mux-route-identifier route) arguments))))
      (when (fourth (world-mux--method-row method))
        (cond
          ((not (get-properties arguments '(:operation-id)))
           (setf arguments (list* :operation-id (world-mux--next-operation-locked connection) arguments)))
          ((world-mux-connection-resumption connection)
           (when-let ((counter (world-operation-ledger--counter (getf arguments :operation-id)
                                                                (world-mux-connection-scope connection))))
             (setf (world-mux-connection-operation-counter connection)
                   (max counter (world-mux-connection-operation-counter connection)))))))
      (let ((ticket (world-mux--submit-locked connection method :fields arguments)))
        (when (eq method ':state)
          (let ((matches (loop for candidate being the hash-values of (world-mux-connection-routes connection)
                               when (and (equal (getf arguments :channel-id) (world-mux-route-channel-id candidate))
                                         (or (not (getf arguments :subscription-id))
                                             (equal (getf arguments :subscription-id) (world-mux-route-identifier candidate)))
                                         (world-mux-route-ready-p candidate)
                                         (not (world-mux-route-close-reason candidate)))
                                 collect candidate)))
            (when (and matches (null (rest matches)))
              (setf (world-mux-ticket-payload-route ticket) (first matches)))))
        ticket))))

(-> world-mux-await-call (world-mux-connection world-mux-ticket) t)
(defun world-mux-await-call (connection ticket)
  "Wait for an enqueued call after registering any frontend correlation."
  (let ((result (world-mux--ticket-result connection ticket)))
    (if (eq (world-mux-ticket-method ticket) ':state)
        (world-mux-payload-hydrate connection result :route (world-mux-ticket-payload-route ticket))
        result)))

(-> world-mux-call (world-mux-connection keyword &key (:channel-id (option string)) (:fields list)
                                                     (:route (option world-mux-route)) (:wait-for-recovery-p boolean)
                                                     (:connection-id (option string))) t)
(defun world-mux-call (connection method &key channel-id fields route (wait-for-recovery-p t) connection-id)
  "Queue an acknowledged call and wait for its result."
  (world-mux-await-call connection
                        (world-mux-begin-call connection method :channel-id         channel-id
                                                               :fields              fields
                                                               :route               route
                                                               :connection-id       connection-id
                                                               :wait-for-recovery-p wait-for-recovery-p)))

(-> world-mux--queue-delivery (world-mux-route list integer) boolean)
(defun world-mux--queue-delivery (route item size)
  "Admit one delivery without waiting for any route callback."
  (let ((connection (world-mux-route-connection route)))
    (when (world-mux--queue-add (world-mux-route-queue route)
                                (list (make-world-mux-item :payload item :size size))
                                :frame-limit 128 :octet-limit *world-mux-octet-limit*)
      (world-mux--wake connection)
      t)))

(-> world-mux--forget-client-route (world-mux-route keyword) (option world-mux-ticket))
(defun world-mux--forget-client-route (route reason)
  "Retire a route under the mutex and queue retirement, or stop the physical connection."
  (world-mux--finish-route-locked route reason)
  (let ((connection (world-mux-route-connection route)))
    (unless (world-mux-connection-reason connection)
      (handler-case
          (world-mux--submit-locked connection ':unsubscribe
                                    :fields (list :subscription-id (world-mux-route-identifier route)))
        (world-mux-request-error () (world-mux--stop-locked connection ':slow-consumer))
        (world-mux-interrupted () nil)))))

(-> world-mux--valid-cut-p (world-mux-route t) boolean)
(defun world-mux--valid-cut-p (route cut)
  "Validate the cut for the requested route, epoch and cursor."
  (let ((channel-p       (world-mux-route-channel-id route))
        (requested-epoch (world-mux-route-requested-epoch route)))
    (and (world-mux--response-record-p
          cut (if channel-p
                  '(:status :epoch :cursor :snapshot :record-sequence :judgments)
                  '(:status :epoch :cursor :snapshot :record-sequence)))
         (non-empty-string-p (getf cut :epoch))
         (typep (getf cut :cursor) '(integer 0 #xffffffffffffffff))
         (typep (getf cut :record-sequence) '(integer 0 #xffffffffffffffff))
         (or (not channel-p)
             (let ((judgments (getf cut :judgments)))
               (and (proper-list-p judgments)
                    (every (lambda (row) (world-mux--response-record-p row nil)) judgments))))
         (let ((snapshot (getf cut :snapshot)))
           (case (getf cut :status)
             (:resumed
              (and (equal (getf cut :epoch) requested-epoch)
                   (eql (getf cut :cursor) (world-mux-route-requested-cursor route))
                   (null snapshot)
                   (listp (getf cut :interactions))
                   (or (not channel-p)
                       (let ((state (getf cut :state)))
                         (and (consp state) (world-mux--response-record-p state nil))))))
             ((:fresh :reset-required)
              (and (eq (getf cut :status) (if requested-epoch ':reset-required ':fresh))
                   (consp snapshot) (world-mux--response-record-p snapshot nil)
                   (not (get-properties cut '(:interactions :state)))))
             (otherwise
              nil))))))

(-> world-mux--client-reply (world-mux-connection list integer) null)
(defun world-mux--client-reply (connection packet size)
  "Resolve one pending call and enqueue a subscription cut before later events."
  (let* ((identifier (getf (rest packet) :id))
         (outcome    (multiple-value-bind (key value) (get-properties (rest packet) '(:result :error))
                       (list key value)))
         (ticket     (gethash identifier (world-mux-connection-pending connection))))
    (unless ticket (world-frame--fail ':syntax))
    (when-let ((route (world-mux-ticket-route ticket)))
      (unless (world-mux-route-close-reason route)
        (when (eq (first outcome) ':result)
          (let ((cut (second outcome)))
            (unless (world-mux--valid-cut-p route cut) (world-frame--fail ':syntax))
            (setf (world-mux-route-cut route) cut
                  (world-mux-route-received-cursor route) (getf cut :cursor))
            (unless (world-mux--queue-delivery route (list :prepare cut) size)
              (world-mux--forget-client-route route ':slow-consumer))))))
    (remhash identifier (world-mux-connection-pending connection))
    (setf (world-mux-ticket-outcome ticket) outcome)
    (world-mux--wake connection)
    ;; Let the owner validate hello before reading any post-hello frames.
    (when (and (eq (world-mux-ticket-method ticket) ':hello) (eq (first outcome) ':result))
      (loop until (or (world-mux-connection-physical-ready-p connection)
                      (world-mux-connection-reason connection))
            do (world-mux--wait connection))))
  nil)

(-> world-mux--client-event (world-mux-connection list integer) null)
(defun world-mux--client-event (connection packet size)
  "Route one validated event without running frontend code."
  (let* ((fields (rest packet))
         (route  (gethash (getf fields :subscription-id) (world-mux-connection-routes connection)))
         (topic  (getf fields :topic))
         (cursor (getf fields :cursor)))
    (when (and route (not (world-mux-route-close-reason route)))
      (unless (and (equal (getf fields :epoch) (getf (world-mux-route-cut route) :epoch))
                   (equal (getf fields :channel-id) (world-mux-route-channel-id route))
                   (not (world-mux-route-received-closed-p route))
                   (case topic
                     (:subscription-ready
                      (and (not (world-mux-route-received-ready-p route))
                           (null (getf fields :data))
                           (if (eq (getf (world-mux-route-cut route) :status) ':resumed)
                               (>= cursor (world-mux-route-received-cursor route))
                               (= cursor (world-mux-route-received-cursor route)))))
                     (:subscription-closed
                      (let ((data (getf fields :data)))
                        (and (world-mux-route-received-ready-p route)
                             (world-mux--response-record-p data '(:reason))
                             (world-frame-name-p (getf data :reason))
                             (>= cursor (world-mux-route-received-cursor route)))))
                     (otherwise
                       (and (or (world-mux-route-received-ready-p route)
                                (eq (getf (world-mux-route-cut route) :status) ':resumed))
                            (> cursor (world-mux-route-received-cursor route))))))
        (world-frame--fail ':syntax))
      (case topic
        (:subscription-ready
         (setf (world-mux-route-received-ready-p route) t))
        (:subscription-closed
         (setf (world-mux-route-received-closed-p route) t)))
      (setf (world-mux-route-received-cursor route) cursor)
      (unless (world-mux--queue-delivery route packet size)
        (world-mux--forget-client-route route ':slow-consumer))))
  nil)

(-> world-mux--client-reader (world-mux-connection) null)
(defun world-mux--client-reader (connection)
  "Run the sole client reader for hello, replies, replay and live events."
  (handler-case
      (loop
        (multiple-value-bind (packet size) (world-frame-read (world-mux-connection-stream connection))
          (unless packet (return))
          (with-lock-held ((world-mux-connection-lock connection))
            (when (world-mux-connection-reason connection) (return))
            (cond
              ((world-mux--reply-p packet)
               (world-mux--client-reply connection packet size))
              ((world-mux--event-p packet)
               (world-mux--client-event connection packet size))
              ((and (eq (first packet) ':goaway)
                    (world-mux-connection-physical-ready-p connection)
                    (world-mux--response-record-p (rest packet) '(:reason :reconnect-id))
                    (eq (getf (rest packet) :reason) ':checkpoint)
                    (stringp (getf (rest packet) :reconnect-id)))
               (setf (world-mux-connection-reconnect-id connection) (getf (rest packet) :reconnect-id)
                     (world-mux-connection-recovering-p connection) t)
               (world-mux--stop-locked connection ':checkpoint)
               (return))
              ((and (world-mux-connection-physical-ready-p connection)
                    (world-mux--extension-p packet))
               nil)
              (t
               (world-frame--fail ':syntax))))))
    (world-frame-error () (world-mux--stop connection ':protocol-error))
    (error () (world-mux--stop connection ':disconnected)))
  (world-mux--stop connection ':disconnected))

(-> world-mux--deliver (world-mux-route list) null)
(defun world-mux--deliver (route packet)
  "Apply one delivery in order and advance the applied cut only after its callback returns."
  (let ((connection (world-mux-route-connection route)))
    (ecase (first packet)
      (:prepare
       (let ((cut (world-mux-payload-hydrate connection (second packet) :route route :cut-p t)))
         (when-let ((prepare (world-mux-route-prepare-function route)))
           (funcall prepare cut))
         (with-lock-held ((world-mux-connection-lock connection))
           (setf (world-mux-route-epoch route) (getf cut :epoch)
                 (world-mux-route-cursor route) (getf cut :cursor)))))
      (:event
       (let* ((packet (world-mux-payload-hydrate-event route packet))
              (fields (rest packet))
              (topic  (getf fields :topic)))
         (case topic
           (:subscription-ready
            (when-let ((ready (world-mux-route-ready-function route)))
              (funcall ready (world-mux-route-cut route)
                             (getf (world-mux-connection-hello connection) :connection-id))))
           (:subscription-closed
            nil)
           (otherwise
            (when (member topic (world-mux-route-topics route))
              (when-let ((callback (world-mux-route-event-function route)))
                (funcall callback packet)))))
         (with-lock-held ((world-mux-connection-lock connection))
           (setf (world-mux-route-cursor route) (getf fields :cursor))
           (case topic
             (:subscription-ready
              (setf (world-mux-route-ready-p route) t)
              (world-mux--wake connection))
             (:subscription-closed
              (let* ((data   (getf fields :data))
                     (reason (getf data :reason)))
                (world-mux--finish-route-locked route
                                                (cond ((get-properties data '(:data))
                                                       data)
                                                      ((keywordp reason)
                                                       reason)
                                                      (t
                                                       ':closed)))))))))))
  nil)

(-> world-mux--delivery-loop (world-mux-route) null)
(defun world-mux--delivery-loop (route)
  "Apply callbacks for one subscription without holding up the reader."
  (let ((connection (world-mux-route-connection route)))
    (unwind-protect
         (loop for item = (with-lock-held ((world-mux-connection-lock connection))
                            (loop until (or (world-mux-route-close-reason route)
                                            (and (world-mux-queue-head (world-mux-route-queue route))
                                                 (not (and (world-mux-connection-recovering-p connection)
                                                           (world-mux-connection-reason connection)))))
                                  do (world-mux--wait connection))
                            (unless (world-mux-route-close-reason route)
                              (setf (world-mux-route-delivering-p route) t)
                              (world-mux--queue-pop (world-mux-route-queue route))))
               while item
               do (unwind-protect
                       (handler-case (world-mux--deliver route (world-mux-item-payload item))
                         (error (condition)
                           (world-mux--report-failure "delivery callback" condition)
                           (with-lock-held ((world-mux-connection-lock connection))
                             (world-mux--forget-client-route route ':callback-failed))))
                    (with-lock-held ((world-mux-connection-lock connection))
                      (setf (world-mux-route-delivering-p route) nil)
                      (world-mux--wake connection))))
      (world-mux--release-route route (world-mux-route-close-function route))))
  nil)

(-> world-mux--attach-locked (world-mux-route &key (:epoch (option string)) (:cursor (option integer))) world-mux-ticket)
(defun world-mux--attach-locked (route &key epoch cursor)
  "Queue the subscription request for an already registered route. The connection mutex must be held."
  (setf (world-mux-route-cut route) nil
        (world-mux-route-requested-epoch route) epoch
        (world-mux-route-requested-cursor route) cursor
        (world-mux-route-ready-p route) nil
        (world-mux-route-received-ready-p route) nil
        (world-mux-route-received-closed-p route) nil
        (world-mux-route-queue route) (make-world-mux-queue))
  (world-mux--submit-locked
   (world-mux-route-connection route) ':subscribe :route route
   :fields                                               (append (when (world-mux-route-channel-id route) (list :channel-id (world-mux-route-channel-id route)))
                                                                 (list :subscription-id (world-mux-route-identifier route) :topics (world-mux-route-topics route))
                                                                 (when epoch (list :epoch epoch :cursor cursor))
                                                                 (world-mux-route-fields route))))

(-> world-mux--await-ready (world-mux-route world-mux-ticket) list)
(defun world-mux--await-ready (route ticket)
  "Wait for successful cut preparation and the ordered ready barrier."
  (let* ((connection (world-mux-route-connection route))
         (cut        (world-mux--ticket-result connection ticket)))
    (with-lock-held ((world-mux-connection-lock connection))
      (loop until (or (world-mux-route-ready-p route) (world-mux-route-close-reason route)
                      (world-mux-connection-reason connection))
            do (world-mux--wait connection))
      (unless (world-mux-route-ready-p route)
        (if-let ((reason (world-mux-route-close-reason route)))
          (world-mux-reject (if (consp reason) (getf reason :reason) reason)
                            "The subscription closed during preparation.")
          (world-mux--interrupt connection ticket))))
    cut))

(-> world-mux-subscribe (world-mux-connection &key (:channel-id (option string)) (:topics list)
                                                   (:epoch (option string)) (:cursor (option integer)) (:fields list)
                                                   (:prepare-function (option function)) (:event-function (option function))
                                                   (:ready-function (option function)) (:close-function (option function)))
    (values world-mux-route list))
(defun world-mux-subscribe (connection &key channel-id topics epoch cursor fields
                                            prepare-function event-function ready-function close-function)
  "Subscribe and return the route and cut after replay and the ready callback.
Call READY-FUNCTION with the cut and physical connection ID before later live events."
  (let ((route nil) (ready-p nil))
    (unwind-protect
         (let* ((ticket (with-lock-held ((world-mux-connection-lock connection))
                          (world-mux--client-ready connection ':subscribe)
                          (when (>= (hash-table-count (world-mux-connection-routes connection)) *world-mux-route-limit*)
                            (world-mux-reject ':busy "The connection cannot admit another subscription."))
                          (let ((identifier (format nil "~D" (incf (world-mux-connection-route-counter connection)))))
                            (setf route (make-world-mux-route :connection connection :identifier identifier
                                                               :channel-id channel-id :topics topics :fields fields
                                                               :prepare-function prepare-function
                                                               :ready-function   ready-function
                                                               :event-function event-function :close-function close-function)
                                   (world-mux-route-worker route)
                                   (make-thread (lambda () (world-mux--delivery-loop route))
                                                :name "Autolith world delivery")
                                   (gethash identifier (world-mux-connection-routes connection)) route)
                            (world-mux--attach-locked route :epoch epoch :cursor cursor))))
                (cut    (world-mux--await-ready route ticket)))
           (setf ready-p t)
           (values route cut))
      (when (and route (not ready-p))
        (if (world-mux-route-worker route)
            (world-mux-unsubscribe route)
            (with-lock-held ((world-mux-connection-lock connection))
              (world-mux--finish-route-locked route ':closed)))))))

(-> world-mux-unsubscribe (world-mux-route) null)
(defun world-mux-unsubscribe (route)
  "Retire ROUTE and wait for acknowledgement without joining its callback thread."
  (let* ((connection (world-mux-route-connection route))
         (ticket     (with-lock-held ((world-mux-connection-lock connection))
                       (unless (world-mux-route-close-reason route)
                         (world-mux--forget-client-route route ':unsubscribed)))))
    (when ticket
      (handler-case (world-mux--ticket-result connection ticket)
        (world-mux-interrupted () nil)
        (world-mux-request-error () (world-mux--stop connection ':disconnected)))))
  nil)


;;;; -- Planned Reconnection --

(-> world-mux--client-handshake (world-mux-connection) null)
(defun world-mux--client-handshake (connection)
  "Negotiate a new physical channel and validate any planned transition."
  (let* ((old       (world-mux-connection-hello connection))
         (scope     (world-mux-connection-scope connection))
         (ticket    (with-lock-held ((world-mux-connection-lock connection))
                      (world-mux--submit-locked
                       connection ':hello :fields (append (list :versions      '(1)
                                                                 :client-pid   (current-process-id)
                                                                 :capabilities (world-mux-connection-capabilities connection))
                                                          (when scope
                                                            (list :operation-scope scope))))))
         (hello     (world-mux--ticket-result connection ticket))
         (server-id (or (getf old :server-id) (getf (world-mux-connection-endpoint connection) :server-id)))
         (reconnect (world-mux-connection-reconnect-id connection)))
    (unless (and (world-mux--response-record-p hello nil)
                 (eql (getf hello :version) 1)
                 (stringp (getf hello :server-id))
                 (stringp (getf hello :operation-scope))
                 (typep (getf hello :operation-counter) '(integer 0 #xffffffffffffffff)))
      (world-mux-reject ':protocol-error "Invalid world hello result."))
    (when (and server-id (not (equal (getf hello :server-id) server-id)))
      (world-mux-reject ':protocol-error "The world endpoint did not match the requested identity."))
    (when (and reconnect (not (equal (getf hello :transition-id) reconnect)))
      (world-mux-reject ':transition-mismatch "The world hello did not match the requested checkpoint transition."))
    (with-lock-held ((world-mux-connection-lock connection))
      (when (world-mux-connection-reason connection)
        (world-mux--interrupt connection ticket))
      (setf (world-mux-connection-hello connection) hello
            (world-mux-connection-physical-ready-p connection) t
            (world-mux-connection-scope connection) (getf hello :operation-scope)
            (world-mux-connection-operation-counter connection)
            (max (getf hello :operation-counter)
                 (if (equal scope (getf hello :operation-scope))
                     (world-mux-connection-operation-counter connection) 0)))
      (when-let ((resumption (world-mux-connection-resumption connection)))
        ;; Snapshot the verified identity before the caller can modify the public hello.
        (let ((endpoint (world-mux-connection-endpoint connection)))
          (setf (world-mux-resumption-host resumption) (getf endpoint :host)
                (world-mux-resumption-port resumption) (getf endpoint :port)
                (world-mux-resumption-server-id resumption) (copy-seq (getf hello :server-id))
                (world-mux-resumption-scope resumption) (copy-seq (getf hello :operation-scope)))))
      (world-mux--wake connection)))
  nil)

(-> world-mux--client-restore (world-mux-connection) null)
(defun world-mux--client-restore (connection)
  "Subscribe existing routes once in identifier order, using only their applied cursors."
  (let ((routes (with-lock-held ((world-mux-connection-lock connection))
                  (sort (loop for route being the hash-values of (world-mux-connection-routes connection)
                              unless (world-mux-route-close-reason route) collect route)
                        #'< :key (lambda (route) (parse-integer (world-mux-route-identifier route)))))))
    (dolist (route routes)
      (handler-case
          (let ((ticket (with-lock-held ((world-mux-connection-lock connection))
                          (unless (world-mux-route-close-reason route)
                            (world-mux--attach-locked route :epoch  (world-mux-route-epoch route)
                                                            :cursor (world-mux-route-cursor route))))))
            (when ticket (world-mux--await-ready route ticket)))
        (world-mux-request-error ()
          (with-lock-held ((world-mux-connection-lock connection))
            (world-mux--forget-client-route route ':resync-required)))))
    (with-lock-held ((world-mux-connection-lock connection))
      (unless (world-mux-connection-reason connection)
        (setf (world-mux-connection-recovering-p connection) nil
              (world-mux-connection-reconnect-id connection) nil)
        (world-mux--wake connection))))
  nil)

(-> world-mux--client-physical (world-mux-connection sb-bsd-sockets:socket boolean) null)
(defun world-mux--client-physical (connection socket recover-p)
  "Run one physical incarnation, with a reader independent of hello and route preparation."
  (let ((reader nil))
    (unwind-protect
         (progn
           (with-lock-held ((world-mux-connection-lock connection))
             (when (world-mux-connection-closing-p connection)
               (return-from world-mux--client-physical nil))
             (world-mux--start-io connection socket)
             (setf reader (make-thread (lambda () (world-mux--client-reader connection))
                                       :name "Autolith world reader")))
           (world-mux--client-handshake connection)
           (when recover-p
             (handler-case (world-mux--client-restore connection)
               (world-mux-interrupted (condition)
                 (unless (eq (world-mux-connection-reason connection) ':checkpoint)
                   (error condition)))))
           (sb-thread:join-thread reader :default nil))
      (world-mux--stop connection ':disconnected)
      (when reader (sb-thread:join-thread reader :default nil))
      (if (world-mux-connection-stream connection)
          (world-mux--finish-io connection)
          (handler-case (sb-bsd-sockets:socket-close socket)
            (error () nil)))
      (with-lock-held ((world-mux-connection-lock connection))
        (maphash (lambda (identifier ticket)
                   (declare (ignore identifier))
                   (setf (world-mux-ticket-outcome ticket) (list :goaway (world-mux-connection-reconnect-id connection))))
                 (world-mux-connection-pending connection))
        (clrhash (world-mux-connection-pending connection))
        (when (world-mux-connection-recovering-p connection)
          (loop while (loop for route being the hash-values of (world-mux-connection-routes connection)
                            thereis (world-mux-route-delivering-p route))
                do (world-mux--wait connection))
          (maphash (lambda (identifier route)
                     (declare (ignore identifier))
                     (setf (world-mux-route-queue route) (make-world-mux-queue)))
                   (world-mux-connection-routes connection)))
        (world-mux--wake connection))))
  nil)

(-> world-mux--client-replace (world-mux-connection) null)
(defun world-mux--client-replace (connection)
  "Wait for the replacement at the stable address, or explicit closure."
  (let* ((endpoint (world-mux-connection-endpoint connection))
         (host     (or (getf endpoint :host) "127.0.0.1"))
         (port     (getf endpoint :port)))
    (loop until (world-mux-connection-closing-p connection)
          do (handler-case
                 (progn
                   (world-mux--client-physical connection (world-mux--connect-socket host port) t)
                   (return))
               (world-terminal-error (condition)
                 (unless (typep (image-daemon:daemon-error-cause condition) 'sb-bsd-sockets:connection-refused-error)
                   (error condition)))
               (world-mux-request-error (condition)
                 (unless (member (world-mux-request-error-code condition) '(:busy :transition-mismatch))
                   (error condition))))
             (sleep 0.05)))
  nil)

(-> world-mux--claim-resumption (world-mux-connection world-mux-resumption) null)
(defun world-mux--claim-resumption (connection resumption)
  "Reserve RESUMPTION for CONNECTION and restore the last operation scope."
  (with-lock-held ((world-mux-resumption-lock resumption))
    (when (world-mux-resumption-active-p resumption)
      (world-mux-reject ':busy "The operation scope is in use."))
    (when-let ((server-id (world-mux-resumption-server-id resumption)))
      (let ((endpoint (world-mux-connection-endpoint connection)))
        (unless (and (equal (getf endpoint :host) (world-mux-resumption-host resumption))
                     (eql (getf endpoint :port) (world-mux-resumption-port resumption))
                     (equal (getf endpoint :server-id server-id) server-id))
          (world-mux-reject ':invalid-arguments "The operation scope belongs to another world endpoint.")))
      (setf (getf (world-mux-connection-endpoint connection) :server-id) server-id
            (world-mux-connection-scope connection) (world-mux-resumption-scope resumption)
            (world-mux-connection-operation-counter connection) (world-mux-resumption-counter resumption)))
    (setf (world-mux-connection-resumption connection) resumption
          (world-mux-resumption-active-p resumption) t))
  nil)

(-> world-mux--release-resumption (world-mux-connection) null)
(defun world-mux--release-resumption (connection)
  "Release the scope and retain the highest issued counter if hello succeeded."
  (when-let ((resumption (world-mux-connection-resumption connection)))
    (with-lock-held ((world-mux-resumption-lock resumption))
      (when (world-mux-connection-hello connection)
        (setf (world-mux-resumption-counter resumption) (world-mux-connection-operation-counter connection)))
      (setf (world-mux-resumption-active-p resumption) nil
            (world-mux-connection-resumption connection) nil)))
  nil)

(-> world-mux--client-owner (world-mux-connection sb-bsd-sockets:socket) null)
(defun world-mux--client-owner (connection socket)
  "Own physical incarnations and replace the socket only on a planned transition."
  (unwind-protect
       (handler-case
           (progn
             (world-mux--client-physical connection socket nil)
             (loop while (and (world-mux-connection-recovering-p connection)
                              (not (world-mux-connection-closing-p connection)))
                   do (world-mux--client-replace connection)))
         (error (condition)
           (with-lock-held ((world-mux-connection-lock connection))
             (setf (world-mux-connection-failure connection) condition))))
    (with-lock-held ((world-mux-connection-lock connection))
      (world-mux--release-resumption connection)
      (setf (world-mux-connection-closed-p connection) t
            (world-mux-connection-endpoint connection) nil
            (world-mux-connection-recovering-p connection) nil)
      (world-mux--wake connection))
    (world-mux--finish-routes connection (or (world-mux-connection-reason connection) ':disconnected)))
  nil)

(-> world-mux-connect (list &key (:capabilities list) (:resumption (option world-mux-resumption))) world-mux-connection)
(defun world-mux-connect (endpoint &key capabilities resumption)
  "Connect to a numeric IPv4 endpoint, negotiate hello and return the logical connection.
Pass the same RESUMPTION from MAKE-WORLD-MUX-RESUMPTION to reclaim the operation scope
on successive connections. Compare the returned scope with the old one before querying receipts."
  (let* ((host (or (getf endpoint :host) "127.0.0.1"))
         (port (getf endpoint :port)))
    (unless (and (stringp host) (typep port '(integer 1 65535)))
      (world-mux-reject ':invalid-arguments "Invalid world endpoint."))
    (let ((connection (make-world-mux-connection :endpoint   (copy-list endpoint)
                                               :capabilities (adjoin ':payload-events (adjoin ':payload-hydration capabilities))))
          (socket     nil))
      (unwind-protect
           (with-lock-held ((world-mux-connection-lock connection))
             (when resumption
               (setf host (copy-seq host)
                     (getf (world-mux-connection-endpoint connection) :host) host)
               (world-mux--claim-resumption connection resumption))
             (setf socket (world-mux--connect-socket host port))
             (setf (world-mux-connection-supervisor connection)
                   (make-thread (lambda () (world-mux--client-owner connection socket))
                                :name "Autolith world connection owner"))
             (loop until (or (world-mux-connection-hello connection) (world-mux-connection-closed-p connection))
                   do (world-mux--wait connection))
             (unless (world-mux-connection-hello connection)
               (error (or (world-mux-connection-failure connection)
                          (make-condition 'world-terminal-error :operation ':connect
                                                                :message   "The world endpoint closed during negotiation.")))))
        (unless (world-mux-connection-hello connection)
          (if (world-mux-connection-supervisor connection)
              (world-mux-close connection)
              (progn
                (world-mux--release-resumption connection)
                (when socket
                  (handler-case (sb-bsd-sockets:socket-close socket)
                    (error () nil)))))))
      connection)))

(-> world-mux-begin-close (world-mux-connection &key (:reason keyword)) null)
(defun world-mux-begin-close (connection &key (reason ':closed))
  "Disable recovery and shut down physical I/O without joining any thread."
  (with-lock-held ((world-mux-connection-lock connection))
    (setf (world-mux-connection-closing-p connection) t
          (world-mux-connection-recovering-p connection) nil)
    (world-mux--stop-locked connection reason)))

(-> world-mux-close (world-mux-connection &key (:reason keyword)) null)
(defun world-mux-close (connection &key (reason ':closed))
  "Close physical I/O and wait for cleanup unless called by an owned callback."
  (world-mux-begin-close connection :reason reason)
  (unless (with-lock-held ((world-mux-connection-lock connection))
            (loop for route being the hash-values of (world-mux-connection-routes connection)
                  thereis (eq (world-mux-route-worker route) (current-thread))))
    (world-mux-await-closed connection))
  nil)
