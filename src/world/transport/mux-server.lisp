(in-package #:autolith)

;;;; -- World Mux Server --

(defparameter *world-mux-connection-limit* 32
  "Maximum concurrent physical connections per world host.")

(defstruct (world-mux-server (:constructor %world-mux-server-create))
  "The admission gate and registry for accepted connections to a world."
  host
  identity
  (lock (make-lock "Autolith world mux server"))
  (connections (make-hash-table :test 'eq))
  quiescing-p)

(-> world-mux-server-create (t &key (:identity list)) world-mux-server)
(defun world-mux-server-create (host &key identity)
  "Create a registry for HOST with its identity record."
  (%world-mux-server-create :host host :identity identity))

(-> world-mux--public-error (keyword string) list)
(defun world-mux--public-error (code message)
  "Construct a small transport refusal without peer or condition text."
  (list :error (list :code code :message message)))

(-> world-mux--control-method-p (keyword) boolean)
(defun world-mux--control-method-p (method)
  "Return true if METHOD is eligible for the server control reserve."
  (eq t (world-mux--method-policy method ':server-control-p)))

(-> world-mux--send-outcome (world-mux-connection integer list &key (:after (option function)) (:ready-p boolean)) null)
(defun world-mux--send-outcome (connection identifier outcome &key after ready-p)
  "Queue one response and mark successful hello admission under the same mutex."
  (let ((item (world-mux--output-item (list* :reply :id identifier outcome) after)))
    (with-lock-held ((world-mux-connection-lock connection))
      (unless (world-mux-connection-draining-p connection)
        (if (world-mux--enqueue-output connection (list item) :control-p t)
            (when ready-p (setf (world-mux-connection-physical-ready-p connection) t))
            (world-mux--stop-locked connection ':slow-consumer)))))
  nil)

(-> world-mux-begin-stop-reply (world-mux-connection) null)
(defun world-mux-begin-stop-reply (connection)
  "Reserve the idle writer for the final stop reply, or reject before shutdown."
  (with-lock-held ((world-mux-connection-lock connection))
    (when (or (world-mux-connection-reason connection)
              (world-mux-connection-draining-p connection))
      (world-mux-reject ':busy "The connection is closing."))
    ;; The writer keeps the FIFO head charged through finish-output.
    (when (world-mux-queue-head (world-mux-connection-output connection))
      (world-mux-reject ':busy "Drain pending connection output before retrying stop."))
    (setf (world-mux-connection-draining-p connection) t))
  nil)

(-> world-mux--server-hello (world-mux-connection list) list)
(defun world-mux--server-hello (connection fields)
  "Negotiate one physical connection."
  (let* ((server       (world-mux-connection-server connection))
         (versions     (getf fields :versions))
         (capabilities (getf fields :capabilities))
         (resume       (getf fields :operation-scope)))
    (unless (and (listp versions) (member 1 versions :test #'eql))
      (world-mux-reject ':version-mismatch "The client must offer world protocol version 1."))
    (unless (and (listp capabilities) (every #'world-frame-name-p capabilities)
                 (or (not (get-properties fields '(:client-pid)))
                     (typep (getf fields :client-pid) '(integer 1)))
                 (or (not (get-properties fields '(:operation-scope)))
                     (non-empty-string-p resume)))
      (world-mux-reject ':invalid-arguments "Invalid world hello fields."))
    (let ((ledger (world-server-operation-ledger (world-mux-server-host server))))
      (multiple-value-bind (scope counter lease)
          (world-operation-ledger-scope ledger :resume-scope resume :pin-p t)
        (when (and (not scope) (eq counter ':unavailable))
          (multiple-value-setq (scope counter lease)
            (world-operation-ledger-scope ledger :pin-p t)))
        (unless scope
          (world-mux-reject ':busy "No world operation scope is available."))
        (setf (world-mux-connection-client-pid connection) (getf fields :client-pid)
              (world-mux-connection-scope connection) scope
              (world-mux-connection-scope-lease connection) lease
              (world-mux-connection-capabilities connection)
              (intersection capabilities *world-mux-capabilities*)
              (world-mux-connection-upload-store connection)
              (application-client-upload-store-create :configuration
                                                      (world-server-configuration (world-mux-server-host server))))
        (append (world-mux-server-identity server)
                (list :version 1 :server-version *autolith-version*
                      :connection-id     (world-mux-connection-principal connection)
                      :capabilities      (world-mux-connection-capabilities connection)
                      :operation-scope scope :operation-counter counter
                      :methods           (mapcar #'first (append *world-mux-world-methods*
                                                                 *world-mux-channel-methods*
                                                                 *application-client-methods*))
                      :interaction-types *application-interaction-kinds*
                      :limits            (list :frame-octets     (world-frame--octet-limit)
                                               :frame-values     *world-frame-value-limit*
                                               :frame-depth      *world-frame-depth-limit*
                                               :queued-octets    *world-mux-octet-limit*
                                               :queued-frames    *world-mux-frame-limit*
                                               :pending-requests *world-mux-request-limit*
                                               :subscriptions    *world-mux-route-limit*)))))))

(-> world-mux--enqueue-route (world-mux-route list) boolean)
(defun world-mux--enqueue-route (route items)
  "Charge one route for its queued output until the physical writer flushes each frame."
  (let* ((connection (world-mux-route-connection route))
         (frames     (length items))
         (octets     (reduce #'+ items :key #'world-mux-item-size)))
    (when (and (not (world-mux-connection-draining-p connection))
               (<= (+ (world-mux-route-outstanding-frames route) frames) 96)
               (<= (+ (world-mux-route-outstanding-octets route) octets) (* 9 1024 1024))
               (world-mux--enqueue-output connection items))
      (incf (world-mux-route-outstanding-frames route) frames)
      (incf (world-mux-route-outstanding-octets route) octets)
      (dolist (item items)
        (let ((queued-item item)
              (after       (world-mux-item-after item)))
          (setf (world-mux-item-after item)
                (lambda ()
                  (unwind-protect
                       (when after (funcall after))
                    (with-lock-held ((world-mux-connection-lock connection))
                      (decf (world-mux-route-outstanding-frames route))
                      (decf (world-mux-route-outstanding-octets route) (world-mux-item-size queued-item))))))))
      t)))

(-> world-mux-route-commit (world-mux-route list &key (:replay list) (:ready-cursor (option integer))
                                                        (:cleanup-function (option function))
                                                        (:unexpected-loss-function (option function))) boolean)
(defun world-mux-route-commit (route cut &key replay ready-cursor cleanup-function unexpected-loss-function)
  "Queue CUT, REPLAY and the ready barrier as one batch for ROUTE.

On unexpected physical loss, call UNEXPECTED-LOSS-FUNCTION before ordinary cleanup."
  (let* ((connection (world-mux-route-connection route))
         (cursor     (or ready-cursor (getf cut :cursor)))
         (accepted   nil)
         (items      nil))
    (setf (world-mux-route-epoch route) (getf cut :epoch))
    (unwind-protect
         (progn
           (dolist (packet (append
                            (list (list :reply :id (world-mux-route-request-id route) :result cut))
                            (loop for row in replay
                                  collect (apply #'world-mux--route-event route (getf row :topic)
                                                 (loop for (key value) on row by #'cddr
                                                       unless (eq key ':topic) append (list key value))))
                            (list (world-mux--route-event route ':subscription-ready :cursor cursor))))
             (push (world-mux-route-output-item route packet) items))
           (setf items (nreverse items))
           (with-lock-held ((world-mux-server-lock (world-mux-connection-server connection)))
             (with-lock-held ((world-mux-connection-lock connection))
               (sb-sys:without-interrupts
                 (when (and (not (world-mux-route-close-reason route))
                            (world-mux--enqueue-route route items))
                   (setf accepted t
                         (world-mux-route-cursor route) cursor
                         (world-mux-route-cleanup-function route)
                         (if unexpected-loss-function
                             (lambda (reason)
                               (unwind-protect
                                    (when (world-mux-route-unexpected-loss-p route)
                                      (funcall unexpected-loss-function))
                                 (when cleanup-function (funcall cleanup-function reason))))
                             cleanup-function)
                         (world-mux-route-ready-p route) t)))))
           accepted)
      (unless accepted
        (dolist (item items)
          (when-let ((after (world-mux-item-after item)))
            (funcall after)))))))

(-> world-mux--retire-locked (world-mux-route keyword &key (:cursor (option integer)) (:data t)) null)
(defun world-mux--retire-locked (route reason &key cursor data)
  "Record one retirement and queue its terminal event under the connection mutex."
  (unless (world-mux-route-close-reason route)
    (let ((connection (world-mux-route-connection route)))
      (when (and (world-mux-route-ready-p route)
                 (not (or (world-mux-connection-reason connection)
                          (world-mux-connection-draining-p connection))))
        (flet ((encode (payload)
                 "Build the bounded terminal frame for ROUTE."
                 (world-mux--output-item
                  (world-mux--route-event route ':subscription-closed
                                         :cursor (max (or cursor 0) (world-mux-route-cursor route))
                                         :data   payload))))
          (let* ((small (list :reason reason))
                 (item  (handler-case (encode (if data (append small (list :data data)) small))
                          (world-frame-error () (encode small)))))
            (when (> (world-mux-item-size item) 4096)
              (setf item (encode small)))
            (unless (world-mux--enqueue-output connection (list item) :control-p t)
              (world-mux--stop-locked connection ':slow-consumer)))))
      (world-mux--finish-route-locked route reason)))
  nil)

(-> world-mux-route-retire (world-mux-route keyword &key (:cursor (option integer)) (:data t)) null)
(defun world-mux-route-retire (route reason &key cursor data)
  "Retire only ROUTE and report REASON over the owning connection if possible."
  (with-lock-held ((world-mux-connection-lock (world-mux-route-connection route)))
    (world-mux--retire-locked route reason :cursor cursor :data data)))

(-> world-mux-route-resize-output-item (world-mux-route world-mux-item world-mux-item) boolean)
(defun world-mux-route-resize-output-item (route queued prepared)
  "Charge the encoded PREPARED frame in place of the metadata in QUEUED."
  (let* ((connection (world-mux-route-connection route))
         (queue      (world-mux-connection-output connection))
         (difference (- (world-mux-item-size prepared) (world-mux-item-size queued))))
    (with-lock-held ((world-mux-connection-lock connection))
      (cond
        ((and (or (not (plusp difference))
                  (<= (+ (world-mux-queue-octets queue) difference) *world-mux-octet-limit*))
              (<= (+ (world-mux-route-outstanding-octets route) difference) (* 9 1024 1024)))
         (incf (world-mux-queue-octets queue) difference)
         (incf (world-mux-route-outstanding-octets route) difference)
         (setf (world-mux-item-size queued) (world-mux-item-size prepared))
         t)
        (t
         (setf (world-mux-route-output-failed-p route) t)
         (world-mux--retire-locked route ':slow-consumer)
         nil)))))

(-> world-mux-route-publish (world-mux-route keyword &key (:cursor integer) (:data t)
                                                        (:operation-id (option string))
                                                        (:fallback-data-function (option function))) boolean)
(defun world-mux-route-publish (route topic &key cursor data operation-id fallback-data-function)
  "Return true if the event is queued, already seen or unrequested.
Retire ROUTE if the event cannot be encoded or queued."
  (let* ((connection    (world-mux-route-connection route))
         (interaction-p (member topic '(:interaction-opened :interaction-updated)))
         (prepared-item nil)
         (payload       nil)
         (installed-p   nil)
         (queued-p      nil))
    (unwind-protect
         (progn
           (if interaction-p
               (multiple-value-setq (prepared-item payload)
                 (world-mux-payload-event-item
                  route (world-mux--route-event route topic :cursor cursor :data data :operation-id operation-id)))
               (flet ((encode (value)
                        "Prepare the route event with VALUE outside the connection mutex."
                        (world-mux-route-output-item
                         route (world-mux--route-event route topic :cursor cursor :data value :operation-id operation-id))))
                 (setf prepared-item
                       (handler-case (encode data)
                         (world-frame-error (condition)
                           (when (and fallback-data-function
                                      (member (world-frame-error-reason condition) '(:size :structure)))
                             (handler-case (encode (funcall fallback-data-function))
                               (world-frame-error () nil)
                               (world-mux-request-error () nil))))))))
           (with-lock-held ((world-mux-connection-lock connection))
             (cond
               ((or (world-mux-connection-draining-p connection)
                    (world-mux-route-close-reason route) (not (world-mux-route-ready-p route)))
                nil)
               ((or (<= cursor (world-mux-route-cursor route))
                    (not (member topic (world-mux-route-topics route))))
                t)
               (t
                (let ((item prepared-item))
                  (when (and item payload)
                    (handler-case
                        (progn (world-mux-payload--install-locked route payload) (setf installed-p t))
                      (world-mux-request-error () (setf item nil))))
                  (if (and item (sb-sys:without-interrupts
                                  (when (world-mux--enqueue-route route (list item))
                                    (setf queued-p t))))
                      (progn (setf (world-mux-route-cursor route) cursor) t)
                      (progn (world-mux--retire-locked route (if item ':slow-consumer ':resync-required)) nil)))))))
      (when (and payload (not installed-p))
        (world-mux-payload--release-locked payload))
      (when (and prepared-item (not queued-p) (world-mux-item-after prepared-item))
        (funcall (world-mux-item-after prepared-item))))))

(-> world-mux--server-route-owner (world-mux-route) null)
(defun world-mux--server-route-owner (route)
  "Wait for retirement and invoke producer cleanup without holding the transport mutex."
  (let ((connection (world-mux-route-connection route)))
    (with-lock-held ((world-mux-connection-lock connection))
      (loop until (world-mux-route-close-reason route) do (world-mux--wait connection)))
    (world-mux--release-route route (world-mux-route-cleanup-function route))))

(-> world-mux--subscribe-server (world-mux-connection integer list) null)
(defun world-mux--subscribe-server (connection identifier fields)
  "Reserve a route, then let its producer publish the subscription cut."
  (let* ((name        (getf fields :subscription-id))
         (topics      (getf fields :topics))
         (epoch       (getf fields :epoch))
         (cursor      (getf fields :cursor))
         (channel     (getf fields :channel-id))
         (incarnation (getf fields :incarnation))
         (number      (and (stringp name) (<= 1 (length name) 20)
                           (world-frame--integer name)))
         (host        (world-mux-server-host (world-mux-connection-server connection))))
    (unless (and (typep number '(integer 1 #xffffffffffffffff))
                 (string= name (format nil "~D" number))
                 (listp topics) (every #'keywordp topics) (<= (length topics) 32)
                 (or (and (null epoch) (null cursor))
                     (and (stringp epoch) (typep cursor '(integer 0 #xffffffffffffffff))))
                 (or (not (get-properties fields '(:incarnation)))
                     (and channel (non-empty-string-p incarnation)))
                 (every (lambda (flag) (typep (getf fields flag) 'boolean))
                        '(:evaluates-p :watches-p :approves-p :sources-p)))
      (world-mux-reject ':invalid-arguments "Invalid subscription fields."))
    (let ((route (make-world-mux-route :connection connection :identifier name :channel-id channel
                                       :topics topics :fields fields :request-id identifier
                                       :principal (world-mux-connection-principal connection))))
      (with-lock-held ((world-mux-connection-lock connection))
        (when (or (world-mux-connection-reason connection)
                  (>= (hash-table-count (world-mux-connection-routes connection)) *world-mux-route-limit*))
          (world-mux-reject ':busy "The connection cannot admit another subscription."))
        (unless (> number (world-mux-connection-last-subscription connection))
          (world-mux-reject ':conflict "Subscription identities must increase."))
        (setf (world-mux-connection-last-subscription connection) number
              (world-mux-route-worker route)
              (make-thread (lambda () (world-mux--server-route-owner route)) :name "Autolith world route owner")
              (gethash name (world-mux-connection-routes connection)) route))
      (unwind-protect
           (progn
             (if channel
                 (let ((target (world-server-channel-target host channel :incarnation incarnation)))
                   (unless target
                     (world-mux-reject (if incarnation ':stale-incarnation ':not-found)
                                       "The requested channel incarnation is unavailable."))
                   (world-mux-channel-subscribe target route fields :epoch epoch :cursor cursor))
                 (world-change-feed-subscribe (world-server-change-feed host) route :epoch epoch :cursor cursor))
             (unless (world-mux-route-ready-p route)
               (world-mux-reject ':busy "The subscription cut could not be queued.")))
        (unless (world-mux-route-ready-p route)
          (world-mux-route-retire route ':closed)))))
  nil)

(-> world-mux-detach-channel (world-mux-server string) list)
(defun world-mux-detach-channel (server channel-id)
  "Retire the sole active interactive route for CHANNEL-ID, or refuse ambiguity."
  (with-lock-held ((world-mux-server-lock server))
    (let ((matches nil))
      (maphash (lambda (connection active-p)
                 (declare (ignore active-p))
                 (with-lock-held ((world-mux-connection-lock connection))
                   (maphash (lambda (identifier route)
                              (declare (ignore identifier))
                              (when (and (equal channel-id (world-mux-route-channel-id route))
                                         (world-mux-route-ready-p route)
                                         (not (world-mux-route-close-reason route))
                                         (not (getf (world-mux-route-fields route) :watches-p))
                                         (member ':detach (world-mux-route-topics route)))
                                (push route matches)))
                            (world-mux-connection-routes connection))))
               (world-mux-server-connections server))
      (cond
        ((null matches)
         (world-mux-reject ':not-found "No interactive subscription matches the channel."))
        ((rest matches)
         (world-mux-reject ':conflict "Several interactive subscriptions match the channel."))
        (t
         (world-mux-route-retire (first matches) ':detached)
         (list :status ':detached :channel-id channel-id))))))

(-> world-mux--server-route (world-mux-connection list &key (:stale-code keyword)) world-mux-route)
(defun world-mux--server-route (connection fields &key (stale-code ':invalid-arguments))
  "Select the explicit route or sole active route for a channel-owned request."
  (with-lock-held ((world-mux-connection-lock connection))
    (world-mux--server-route-locked connection fields :stale-code stale-code)))

(-> world-mux--server-route-locked (world-mux-connection list &key (:stale-code keyword)) world-mux-route)
(defun world-mux--server-route-locked (connection fields &key (stale-code ':invalid-arguments))
  "Select the exact live route while holding the lock for CONNECTION."
  (let* ((channel (getf fields :channel-id))
         (name    (getf fields :subscription-id))
         (matches (loop for route being the hash-values of (world-mux-connection-routes connection)
                        when (and (world-mux-route-ready-p route)
                                  (not (world-mux-route-close-reason route))
                                  (stringp channel) (equal channel (world-mux-route-channel-id route))
                                  (or (not name) (equal name (world-mux-route-identifier route))))
                          collect route)))
    (unless (= 1 (length matches))
      (world-mux-reject stale-code "Select one active subscription for the channel."))
    (first matches)))

(-> world-mux--dispatch-server
    (world-mux-connection keyword &key (:identifier integer) (:fields list) (:handle (option world-operation-handle)))
    (values t (option function) boolean boolean &optional (option function)))
(defun world-mux--dispatch-server (connection method &key identifier fields handle)
  "Return the result, post-send action, cut-replied flag, terminal flag and post-enqueue action."
  (let* ((host       (world-mux-server-host (world-mux-connection-server connection)))
         (channel-id (getf fields :channel-id))
         (uploads    (world-mux-connection-upload-store connection)))
    (cond
      ((eq method ':subscribe)
       (world-mux--subscribe-server connection identifier fields)
       (values nil nil t nil))
      ((eq method ':unsubscribe)
       (unless (stringp (getf fields :subscription-id))
         (world-mux-reject ':invalid-arguments "Invalid subscription identity."))
       (let ((route (with-lock-held ((world-mux-connection-lock connection))
                      (gethash (getf fields :subscription-id) (world-mux-connection-routes connection)))))
         (when route (world-mux-route-retire route ':unsubscribed)))
       (values (list :status ':unsubscribed) nil nil nil))
      ((eq method ':operation-status)
       (multiple-value-bind (status outcome)
           (world-operation-ledger-status (world-server-operation-ledger host) (getf fields :operation-id)
                                          :scope (world-mux-connection-scope connection))
         (values (list :status status :outcome outcome) nil nil nil)))
      ((eq method ':stop)
       (multiple-value-bind (result terminal-p) (world-server-request host method fields :connection connection)
         (values result nil nil terminal-p)))
      ((eq method ':checkpoint)
       (multiple-value-bind (result publish) (world-server-request host method fields :connection connection)
         (values result nil nil nil publish)))
      ((assoc method *world-mux-world-methods*)
       (multiple-value-bind (result after)
           (world-server-request host method fields :connection connection :request-id identifier)
         (values result after nil nil)))
      (t
       (let* ((interrupt-p (eq method ':interrupt-turn))
              (origin      (when handle (world-operation-handle-submit-origin handle)))
              (route       (or origin
                               (world-mux--server-route connection fields
                                                        :stale-code (if interrupt-p ':conflict ':invalid-arguments))))
              (target      (world-server-channel-target host channel-id
                                                         :incarnation (getf (world-mux-route-fields route) :incarnation))))
         (unless target
           (world-mux-reject (if interrupt-p ':conflict ':stale-incarnation) "The subscribed channel is unavailable."))
         (values (world-mux-dispatch-channel
                   target route method :fields       fields
                                       :upload-store uploads
                                       :ledger       (world-server-operation-ledger host)
                                       :handle       handle
                                       :request-id   identifier)
                 nil nil nil))))))

(-> world-mux--settle-server (world-mux-connection t list) null)
(defun world-mux--settle-server (connection handle outcome)
  "Settle an admitted operation before offering its response."
  (when handle
    (apply #'world-operation-ledger-settle
           (world-server-operation-ledger (world-mux-server-host (world-mux-connection-server connection)))
           handle outcome))
  nil)

(-> world-mux--abandon-server (world-mux-connection t) null)
(defun world-mux--abandon-server (connection handle)
  "Settle interrupted dispatch without retaining condition data."
  (world-mux--settle-server connection handle
                           (world-mux--public-error ':internal-error "The world request did not complete.")))

(-> world-mux--run-server-request (world-mux-connection list) null)
(defun world-mux--run-server-request (connection request)
  "Dispatch one request and settle its operation even if dispatch unwinds."
  (destructuring-bind (identifier method fields handle) request
    (unwind-protect
         (let* ((after        nil)
                (post-enqueue nil)
                (terminal-p   nil)
                (outcome      (handler-case
                                  (multiple-value-bind (result action sent-p terminal queued-action)
                                      (world-mux--dispatch-server connection method :identifier identifier
                                                                                    :fields     fields
                                                                                    :handle     handle)
                                    (setf terminal-p terminal)
                                    (unless sent-p
                                      (setf after        action
                                            post-enqueue queued-action)
                                      (if (and (eq method ':stop) (not (equal result '(:status :stopped))))
                                          (world-mux--public-error ':internal-error "World shutdown failed.")
                                          (list :result result))))
                                (world-mux-request-error (condition)
                                  (world-mux--error-outcome condition))
                                (world-frame-error ()
                                  (world-mux--public-error ':frame-limit "The response exceeds the physical frame limits."))
                                (application-interaction-error (condition)
                                  (world-mux--public-error (application-interaction-error-code condition)
                                                           "The interaction answer was refused."))
                                (application-client-invalid-argument ()
                                  (world-mux--public-error ':invalid-arguments "The application arguments are invalid."))
                                (application-client-unavailable ()
                                  (world-mux--public-error ':unavailable "The application request is unavailable."))
                                (error (condition)
                                  (world-mux--report-failure "request" condition)
                                  (world-mux--public-error ':internal-error "The world request failed.")))))
           (when outcome
             (let* ((item (handler-case
                              (world-mux--output-item (list* :reply :id identifier outcome) after)
                            (world-frame-error ()
                              (setf post-enqueue nil
                                    outcome      (world-mux--public-error ':internal-error
                                                                          "The world response could not be encoded."))
                              (world-mux--output-item (list* :reply :id identifier outcome) after)))))
               (world-mux--settle-server connection handle outcome)
               (setf handle nil)
               (with-lock-held ((world-mux-connection-lock connection))
                 (cond
                   (terminal-p
                     (world-mux--send-terminal-locked connection (world-mux-item-payload item) ':server-stopping))
                   ((and (not (world-mux-connection-reason connection))
                         (not (world-mux-connection-draining-p connection))
                         (not (world-mux--enqueue-output connection (list item)
                                                         :control-p (world-mux--control-method-p method))))
                    (world-mux--stop-locked connection ':slow-consumer))))
               ;; Publish even if the peer vanished, without waiting for the writer.
               (when post-enqueue
                 (funcall post-enqueue)))))
      (when handle (world-mux--abandon-server connection handle))))
  nil)

(-> world-mux--server-worker (world-mux-connection world-mux-queue) null)
(defun world-mux--server-worker (connection queue)
  "Drain admitted mutations after EOF and settle abandoned work if the lane exits early."
  (unwind-protect
       (loop for item = (with-lock-held ((world-mux-connection-lock connection))
                          (loop until (or (world-mux-connection-reason connection) (world-mux-queue-head queue))
                                do (world-mux--wait connection))
                          (world-mux--queue-pop queue))
             while item
             for request = (world-mux-item-payload item)
             when (or (fourth request) (not (world-mux-connection-reason connection)))
               do (world-mux--run-server-request connection request))
    (world-mux--stop connection ':disconnected)
    (loop for item = (with-lock-held ((world-mux-connection-lock connection))
                       (world-mux--queue-pop queue))
          while item
          for handle = (fourth (world-mux-item-payload item))
          when handle do (world-mux--abandon-server connection handle)))
  nil)

(-> world-mux--admit-server (world-mux-connection keyword list) (values keyword t))
(defun world-mux--admit-server (connection method fields)
  "Admit mutation identity in reader order under the lock for CONNECTION, before dispatch."
  (if (fourth (world-mux--method-row method))
      (let ((origin (when (and (eq method ':submit) (eq t (getf fields :cancel-on-disconnect-p)))
                      (world-mux--server-route-locked connection fields))))
        (when (and origin (world-mux-route-watches-p origin))
          (world-mux-reject ':permission-denied "Watch subscriptions cannot modify a channel."))
        (world-operation-ledger-admit
         (world-server-operation-ledger (world-mux-server-host (world-mux-connection-server connection)))
         (getf fields :operation-id)
         :method method :scope (world-mux-connection-scope connection) :channel-id (getf fields :channel-id)
         :submit-origin origin
         :control-p     (world-mux--method-policy method ':ledger-control-p)
         :sensitive-p   (world-mux--method-policy method ':sensitive-p)
         :fields        (loop for (key value) in (sort (loop for (key value) on fields by #'cddr
                                                            unless (member key '(:operation-id :channel-id :subscription-id))
                                                              collect (list key value))
                                                      #'string< :key (lambda (pair) (symbol-name (first pair))))
                              append (list key value))))
      (values ':new nil)))

(-> world-mux--queue-server-request (world-mux-connection list &key (:identifier integer) (:size integer)) null)
(defun world-mux--queue-server-request (connection packet &key identifier size)
  "Validate and admit one request, with a separate bounded control lane."
  (handler-case
      (multiple-value-bind (method fields) (world-mux--request-fields packet)
        (when (eq method ':hello)
          (world-mux-reject ':protocol-error "Hello is only valid as the first request."))
        (let* ((control-p (world-mux--control-method-p method))
               (reserve-p (and control-p (<= size 4096)))
               (queue     (case (world-mux--method-policy method ':lane ':work)
                            (:control
                             (world-mux-connection-control connection))
                            (:query
                             (world-mux-connection-queries connection))
                            (otherwise
                             (world-mux-connection-work connection))))
               (frames    (+ 32 (if reserve-p *world-mux-control-limit* 0)))
               (octets    (+ *world-mux-octet-limit* (if reserve-p (* 4096 *world-mux-control-limit*) 0)))
               (outcome   (with-lock-held ((world-mux-connection-lock connection))
                            (if (or (world-mux-connection-reason connection)
                                    (world-mux-connection-draining-p connection)
                                    (>= (world-mux-queue-frames queue) frames)
                                    (> (+ size (world-mux-queue-octets queue)) octets))
                                (world-mux--public-error ':busy "The world request lane is full.")
                                (multiple-value-bind (disposition handle)
                                    (world-mux--admit-server connection method fields)
                                  (case disposition
                                    (:new
                                     (let ((item (make-world-mux-item :size size :payload (list identifier method fields handle))))
                                       (world-mux--queue-add queue (list item) :frame-limit frames :octet-limit octets)
                                       (world-mux--wake connection)))
                                    (:settled
                                     handle)
                                    (otherwise
                                     (world-mux--public-error disposition "The operation cannot be admitted."))))))))
         (when outcome (world-mux--send-outcome connection identifier outcome))))
    (world-mux-request-error (condition)
      (world-mux--send-outcome connection identifier (world-mux--error-outcome condition))))
  nil)

(-> world-mux--server-read (world-mux-connection) null)
(defun world-mux--server-read (connection)
  "Run the sole server reader. Enforce increasing request IDs and queue application work for request workers."
  (let* ((stream (world-mux-connection-stream connection))
         (hello  (world-frame-read stream)))
    (when hello
      (let ((identifier (world-mux--request-id hello))
            (accepted-p nil))
        (unless identifier (world-frame--fail ':syntax))
        (setf (world-mux-connection-request-counter connection) identifier)
        (let ((outcome (handler-case
                           (multiple-value-bind (method fields) (world-mux--request-fields hello)
                             (unless (eq method ':hello)
                               (world-mux-reject ':invalid-arguments "Send hello before other requests."))
                             (prog1 (list :result (world-mux--server-hello connection fields))
                               (setf accepted-p t)))
                         (world-mux-request-error (condition) (world-mux--error-outcome condition)))))
          (world-mux--send-outcome connection identifier outcome
                                     :ready-p accepted-p
                                   :after     (unless accepted-p
                                                (lambda () (world-mux--stop connection ':invalid-arguments)))))
        ;; On refusal, wait for the writer to flush the response. Do not execute peer requests.
        (if accepted-p
            (loop
              (multiple-value-bind (packet size) (world-frame-read stream)
                (unless packet (return))
                (let ((identifier (world-mux--request-id packet)))
                  (unless (and identifier (> identifier (world-mux-connection-request-counter connection)))
                    (world-frame--fail ':syntax))
                  (setf (world-mux-connection-request-counter connection) identifier)
                  (world-mux--queue-server-request connection packet :identifier identifier :size size))))
            (with-lock-held ((world-mux-connection-lock connection))
              (loop until (world-mux-connection-reason connection) do (world-mux--wait connection)))))))
  nil)

(-> world-mux--server-owner (world-mux-connection) null)
(defun world-mux--server-owner (connection)
  "Run server I/O and release lanes, routes, uploads and the accepted socket."
  (let ((server (world-mux-connection-server connection)))
    (unwind-protect
         (progn
           (dolist (queue (list (world-mux-connection-work connection)
                                (world-mux-connection-control connection)
                                (world-mux-connection-queries connection)))
             (let ((lane queue))
               (push (make-thread (lambda () (world-mux--server-worker connection lane))
                                  :name "Autolith world request lane")
                     (world-mux-connection-workers connection))))
           (handler-case (world-mux--server-read connection)
             (world-frame-error () (world-mux--stop connection ':protocol-error))
             (error () (world-mux--stop connection ':disconnected))))
      (world-mux--stop connection ':disconnected)
      (unwind-protect
           (progn
             (world-mux--finish-routes connection (world-mux-connection-reason connection))
             (world-mux--finish-io connection)
             (dolist (worker (world-mux-connection-workers connection))
               (sb-thread:join-thread worker :default nil)))
        (unwind-protect
             (progn
               (when-let ((lease (world-mux-connection-scope-lease connection)))
                 (world-operation-ledger-release-scope
                  (world-server-operation-ledger (world-mux-server-host server)) lease))
               (when-let ((store (world-mux-connection-upload-store connection)))
                 (application-client-upload-store-close store)))
          (with-lock-held ((world-mux-server-lock server))
            (remhash connection (world-mux-server-connections server)))))))
  nil)

(-> world-mux-accept (world-mux-server sb-bsd-sockets:socket) (option world-mux-connection))
(defun world-mux-accept (server socket)
  "Take ownership of SOCKET and return the registered connection. On refusal, close SOCKET and return NIL."
  (let ((connection nil)
        (started-p  nil))
    (unwind-protect
         (with-lock-held ((world-mux-server-lock server))
           (unless (or (world-mux-server-quiescing-p server)
                       (>= (hash-table-count (world-mux-server-connections server)) *world-mux-connection-limit*))
            (setf (sb-bsd-sockets:sockopt-tcp-nodelay socket) t)
            (setf connection (make-world-mux-connection :server server :principal (daemon-random-token)))
            (with-lock-held ((world-mux-connection-lock connection))
              (world-mux--start-io connection socket)
              (setf (world-mux-connection-supervisor connection)
                    (make-thread (lambda () (world-mux--server-owner connection))
                                 :name "Autolith accepted world connection")
                    (gethash connection (world-mux-server-connections server)) t
                    started-p t))
            connection))
      (unless started-p
        (if (and connection (world-mux-connection-stream connection))
            (progn
              (world-mux--stop connection ':disconnected)
              (world-mux--finish-io connection))
            (handler-case (sb-bsd-sockets:socket-close socket)
              (error () nil)))))))

(-> world-mux-serve (world-mux-server sb-bsd-sockets:socket) null)
(defun world-mux-serve (server socket)
  "Accept SOCKET and wait for its connection owner to finish."
  (when-let ((connection (world-mux-accept server socket)))
    (world-mux-await-closed connection))
  nil)

(-> world-mux-quiesce (world-mux-server &key (:reconnect-id (option string))
                                             (:except (option world-mux-connection))) list)
(defun world-mux-quiesce (server &key reconnect-id except)
  "Close admission. Reserve a final GOAWAY after queued output for a checkpoint."
  (let ((connections (with-lock-held ((world-mux-server-lock server))
                       (setf (world-mux-server-quiescing-p server) t)
                       (loop for connection being the hash-keys of (world-mux-server-connections server)
                             unless (eq connection except) collect connection))))
    (dolist (connection connections)
      (with-lock-held ((world-mux-connection-lock connection))
        (setf (world-mux-connection-draining-p connection) t)
        (unless (world-mux-connection-reason connection)
          (if (and reconnect-id (world-mux-connection-physical-ready-p connection))
              (let ((item (world-mux--output-item (list :goaway :reason ':checkpoint :reconnect-id reconnect-id))))
                (setf (world-mux-connection-checkpoint-frame connection) (world-mux-item-payload item))
                (world-mux--wake connection))
              (world-mux--stop-locked connection ':server-stopping)))))
    connections))
