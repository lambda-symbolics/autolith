(in-package #:autolith)

;;;; -- World Change Feed --

(defstruct world-change-feed
  "A volatile world event journal and atomic subscription cut."
  (lock (make-lock "Autolith world change feed"))
  (epoch (daemon-random-token))
  (revision 0)
  (cursor 0)
  (journal (make-world-mux-queue))
  routes
  closed-p)

(-> world-change-feed-event (world-change-feed keyword &key (:data t) (:operation-id (option string))) null)
(defun world-change-feed-event (feed topic &key data operation-id)
  "Record one world event and publish it to matching routes at the same cut."
  (with-lock-held ((world-change-feed-lock feed))
    (unless (world-change-feed-closed-p feed)
      (when (eq topic ':world-changed)
        (incf (world-change-feed-revision feed)))
      (let* ((cursor  (incf (world-change-feed-cursor feed)))
             (row     (append (list :topic topic :cursor cursor :data data)
                              (when operation-id (list :operation-id operation-id))))
             (journal (world-change-feed-journal feed))
             (size    (handler-case (world-frame-size row)
                        (world-frame-error () nil))))
        (if (and size (<= size (* 256 1024)))
            (loop until (world-mux--queue-add journal (list (make-world-mux-item :size size :payload row))
                                              :frame-limit 64 :octet-limit (* 256 1024))
                  do (world-mux--queue-pop journal))
            (setf (world-change-feed-journal feed) (make-world-mux-queue)))
        (dolist (route (world-change-feed-routes feed))
          (world-mux-route-publish route topic :cursor cursor :data data :operation-id operation-id)))))
  nil)

(-> world-change-feed-publish (world-change-feed list &key (:channel-id (option string))) null)
(defun world-change-feed-publish (feed domains &key channel-id)
  "Publish the invalidated world catalogue DOMAINS, optionally scoped to CHANNEL-ID."
  (world-change-feed-event feed ':world-changed
                           :data (append (list :domains domains) (when channel-id (list :channel-id channel-id)))))

(-> world-change-feed-subscribe (world-change-feed world-mux-route &key (:epoch (option string))
                                                                       (:cursor (option integer))) boolean)
(defun world-change-feed-subscribe (feed route &key epoch cursor)
  "Subscribe ROUTE to world changes.

For a retained cursor in the current epoch, replay the requested events after
that cursor. Otherwise send a snapshot of the current revision. In both cases,
send :subscription-ready at the current cursor before delivering live events."
  (with-lock-held ((world-change-feed-lock feed))
    (when (world-change-feed-closed-p feed)
      (world-mux-reject ':busy "The world change feed is closed."))
    (let* ((current (world-change-feed-cursor feed))
           (rows    (world-mux-queue-head (world-change-feed-journal feed)))
           (oldest  (if rows (getf (world-mux-item-payload (first rows)) :cursor) (1+ current)))
           (resume  (and epoch (equal epoch (world-change-feed-epoch feed)) (<= (1- oldest) cursor current)))
           (cut     (list :status          (cond (resume
                                                  ':resumed)
                                                 (epoch
                                                  ':reset-required)
                                                 (t
                                                  ':fresh))
                          :epoch (world-change-feed-epoch feed) :cursor (if resume cursor current)
                          :snapshot        (unless resume (list :revision (world-change-feed-revision feed)))
                          :record-sequence 0))
           (replay  (when resume
                      (loop for item in rows
                            for row = (world-mux-item-payload item)
                            when (and (> (getf row :cursor) cursor)
                                      (member (getf row :topic) (world-mux-route-topics route)))
                              collect row))))
      (when (world-mux-route-commit
             route cut :replay replay :ready-cursor current
                       :cleanup-function (lambda (reason)
                                           (declare (ignore reason))
                                           (with-lock-held ((world-change-feed-lock feed))
                                             (setf (world-change-feed-routes feed)
                                                   (cl:delete route (world-change-feed-routes feed) :test #'eq)))))
        (push route (world-change-feed-routes feed))
        t))))

(-> world-change-feed-close (world-change-feed) null)
(defun world-change-feed-close (feed)
  "Close feed admission and retire every world route."
  (let ((routes (with-lock-held ((world-change-feed-lock feed))
                  (setf (world-change-feed-closed-p feed) t
                        (world-change-feed-journal feed) (make-world-mux-queue))
                  (shiftf (world-change-feed-routes feed) nil))))
    (dolist (route routes)
      (world-mux-route-retire route ':closed)))
  nil)

(-> world-change--relay (configuration list) null)
(defun world-change--relay (configuration domains)
  "Relay committed catalogue invalidations to the serving host when present."
  (handler-case
      (when-let ((endpoint (world-startup-locator configuration)))
        (let ((connection (world-mux-connect endpoint)))
          (unwind-protect
               (world-mux-call connection ':changed :channel-id *world-change-channel-id*
                                                   :fields      (list :domains domains))
            (world-mux-close connection))))
    ((or autolith-error world-protocol-error) () nil))
  nil)

(setf *world-change-relay-function* #'world-change--relay)
