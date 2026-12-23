(in-package #:autolith)

(-> terminal-delete-invocation (string) (values boolean (option string)))
(defun terminal-delete-invocation (text)
  "Return true and the optional target for a literal Delete invocation in TEXT."
  (let ((form (application-client--read-invocation text)))
    (if (eq (first form) 'delete)
        (progn
          (unless (or (null (rest form)) (and (= (length form) 2) (non-empty-string-p (second form))))
            (error 'configuration-error :message "Use (delete) or (delete \"target\")."))
          (values t (second form)))
        (values nil nil))))

(-> terminal-delete-route (channel-subscription) world-mux-route)
(defun terminal-delete-route (subscription)
  "Capture the exact installed route of SUBSCRIPTION for a local confirmation."
  (with-lock-held ((channel-subscription-lock subscription))
    (channel-subscription--check-open subscription)
    (or (channel-subscription-route subscription)
        (world-mux-reject ':unavailable "The channel is not attached."))))

(-> terminal-delete-begin (channel-subscription world-mux-route keyword &key (:fields list)) world-mux-ticket)
(defun terminal-delete-begin (subscription route method &key fields)
  "Queue METHOD if ROUTE is still the exact route of SUBSCRIPTION."
  (with-lock-held ((channel-subscription-lock subscription))
    (channel-subscription--check-open subscription)
    (unless (eq route (channel-subscription-route subscription))
      (world-mux-reject ':unavailable "The channel attachment changed."))
    (world-mux-begin-call (world-mux-route-connection route) method
                          :channel-id    (world-mux-route-channel-id route)
                          :route         route
                          :connection-id (channel-subscription-connection-id subscription)
                          :fields        fields)))

(-> terminal-delete-resolve (channel-subscription world-mux-route (option string)) list)
(defun terminal-delete-resolve (subscription route target)
  "Return the server deletion scope of TARGET from ROUTE."
  (let ((scope (world-mux-await-call (world-mux-route-connection route)
                                    (terminal-delete-begin subscription route ':resolve-channel-deletion
                                                           :fields (when target (list :target target))))))
    (unless (equal (getf scope :source) (world-mux-route-channel-id route))
      (world-mux-reject ':conflict "The deletion source does not match the channel attachment."))
    scope))

(-> terminal-delete-label (list) string)
(defun terminal-delete-label (scope)
  "Return a single-line label with the exact target ID and, if present, its title."
  (let ((target (getf scope :target)))
    (if-let ((title (getf scope :title)))
      (format nil "~A (~A)" (sanitize-text title :single-line-p t) target)
      target)))

(-> terminal-delete-close-p (t (option string)) boolean)
(defun terminal-delete-close-p (reason operation-id)
  "Return true if REASON is the provisional close for OPERATION-ID."
  (and operation-id (consp reason) (eq (getf reason :reason) ':deletion-pending)
       (equal operation-id (getf (getf reason :data) :operation-id))))

(-> terminal-delete-fields (list) list)
(defun terminal-delete-fields (scope)
  "Return the exact scope fields to send after confirmation."
  (list :source (getf scope :source) :target (getf scope :target) :channels (getf scope :channels)))

(-> terminal-delete-await (world-mux-route world-mux-ticket list) list)
(defun terminal-delete-await (route ticket scope)
  "Wait for the physical receipt and validate it against TICKET and SCOPE."
  (let* ((receipt     (world-mux-await-call (world-mux-route-connection route) ticket))
         (source      (getf scope :source))
         (channels    (getf scope :channels))
         (destination (getf receipt :destination)))
    (unless (and (eq (getf receipt :status) ':deleted)
                 (equal (getf receipt :source) source)
                 (equal (getf receipt :target) (getf scope :target))
                 (equal (getf receipt :operation-id) (world-mux-ticket-operation-id ticket))
                 (if (member source channels :test #'equal)
                     (and (identifier-p destination) (not (member destination channels :test #'equal)))
                     (not (get-properties receipt '(:destination)))))
      (error 'channel-subscription-unavailable :message "The server did not return a matching deletion receipt."))
    receipt))
