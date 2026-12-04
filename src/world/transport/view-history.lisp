(in-package #:autolith)

;;;; -- Per-View Transcript History --

(defmethod channel-view-apply
    ((view channel-view) (operation (eql :transcript-history))
     &key conversation before-sequence more-p page-p &allow-other-keys)
  "Install this view's cursor for the server's scoped history endpoint."
  (unless (and (non-empty-string-p conversation) (typep before-sequence '(integer 1)))
    (error 'channel-subscription-unavailable :message "The channel sent an invalid transcript history cursor."))
  (setf (channel-view-transcript-history-conversation view) conversation
        (channel-view-transcript-history-floor view) before-sequence)
  (setf (fullscreen-terminal-ui-history-function (channel-view-ui view))
        (lambda (navigation) (channel-view--navigate-history view navigation))
        (fullscreen-terminal-ui-history-more-p (channel-view-ui view)) (not (null more-p)))
  (when (and page-p (not more-p))
    (terminal-ui-set-notice (channel-view-ui view) "no earlier transcript history remains"
                            :duration-seconds 4))
  nil)

(-> channel-view--apply-history-page (channel-view list &key (:initial-p boolean)) boolean)
(defun channel-view--apply-history-page (view reply &key initial-p)
  "Prepend REPLY and advance the cursor. Return NIL if an initial page cannot fit."
  (let ((events (getf reply :events)))
    (unless (and (equal (getf reply :conversation) (channel-view-transcript-history-conversation view))
                 (typep (getf reply :before-sequence) '(integer 1))
                 (listp events)
                 (every (lambda (event)
                          (and (consp event) (eq (first event) ':ui)
                               (member (getf (rest event) :operation)
                                       '(:records :append :mark :markdown :stream)))) events))
      (error 'channel-subscription-unavailable :message "The channel returned an invalid transcript history page."))
    (let* ((ui       (channel-view-ui view))
           (viewport (fullscreen-terminal-ui-viewport ui))
           (room     (- (clinedi:transcript-viewport-character-limit viewport)
                        (clinedi:transcript-viewport-resident-characters viewport)))
           (owner    (getf reply :conversation))
           (floor    (getf reply :before-sequence))
           (more-p   (getf reply :more-p))
           (page     (let ((*fullscreen-transcript-character-limit*
                            (if initial-p (max 1 room) *fullscreen-transcript-character-limit*)))
                       (terminal-ui-create :terminal                (terminal-ui-terminal ui)
                                           :fullscreen-p            t
                                           :message-header-prefixes (terminal-ui-message-header-prefixes ui)))))
      (terminal-ui-resize page (clinedi:transcript-viewport-width viewport)
                          :rows (terminal-rows (terminal-ui-terminal ui)))
      (with-terminal-ui-locked (ui)
        (dolist (event events)
          (let* ((fields    (rest event))
                 (operation (getf fields :operation)))
            (case operation
              (:records
               (terminal-ui-present-records
                page (remove-if
                      (lambda (record) (terminal-ui--finalized-p ui (first record)))
                      (remove nil (mapcar #'presentation-wire->record
                                          (getf fields :presentations))))))
              ((:append :mark)
               (unless (terminal-ui--finalized-p ui (getf fields :identifier))
                 (apply #'presentation-apply page operation fields)))
              (otherwise
               (apply #'presentation-apply page operation fields)))))
        (let ((prefix (fullscreen-terminal-ui-viewport page)))
          ;; Explicit navigation favors older output if the combined page is too large.
          ;; The first frame must instead keep the newest output and any omitted cursor.
          (when initial-p
            (when (> (clinedi:transcript-viewport-resident-characters prefix) (max 0 room))
              (return-from channel-view--apply-history-page nil))
            (terminal-ui-take-evicted-sequence ui owner)
            (when-let ((evicted (terminal-ui-take-evicted-sequence page owner)))
              (setf floor (max floor (1+ evicted))
                    more-p t)))
          (when (plusp (clinedi:transcript-viewport-chunk-count prefix))
            (terminal-ui-fullscreen-prepend-history ui page)
            (when initial-p
              (clinedi:transcript-viewport-follow viewport)))))
      (channel-view-apply view ':transcript-history
                          :conversation    owner
                          :before-sequence floor
                          :more-p          more-p
                          :page-p          (not initial-p))))
  t)

(-> channel-view--load-transcript-history
    (channel-view &key (:initial-limit (option (integer 1)))) boolean)
(defun channel-view--load-transcript-history (view &key initial-limit)
  "Load an earlier page into VIEW. INITIAL-LIMIT bounds the records requested for the first paint.

Return NIL if the pager declines or an initial page cannot be added."
  (handler-case
      (progn
        (unless initial-limit
          (channel-view--drain-events view))
        (let* ((ui           (channel-view-ui view))
               (conversation (channel-view-transcript-history-conversation view))
               (floor        (channel-view-transcript-history-floor view))
               (evicted      (if initial-limit
                                 (gethash conversation (fullscreen-terminal-ui-evicted-sequences ui))
                                 (terminal-ui-take-evicted-sequence ui conversation)))
               (before       (max floor (if evicted (1+ evicted) floor)))
               (reply        (apply #'channel-subscription-call
                                    view ':transcript-history :conversation conversation :before-sequence before
                                    (when initial-limit (list :limit initial-limit)))))
          (unless (and (eq (getf reply :history-page-p) t)
                       (member (getf reply :builtin-p ':missing) '(t nil)))
            (error 'channel-subscription-unavailable :message "The channel did not return a transcript history page."))
          (if (eq (getf reply :builtin-p) t)
              (progn
                (unless initial-limit
                  (channel-view--drain-events view))
                (channel-view--apply-history-page view reply :initial-p (not (null initial-limit))))
              (progn
                (setf (fullscreen-terminal-ui-history-function (channel-view-ui view)) nil)
                nil))))
    (world-terminal-client-cancelled (condition)
      (error condition))
    (autolith-error (condition)
      (terminal-ui-append-finalized
       (channel-view-ui view) (list ':view-history-failure (make-identifier))
       (application-failure-line (bounded-string (princ-to-string condition) :limit 500)))
      (not initial-limit))))

(-> channel-view--fill-initial-history (channel-view) null)
(defun channel-view--fill-initial-history (view)
  "Load older history until the first transcript viewport is full or the cursor stops advancing."
  (let ((ui (channel-view-ui view)))
    (loop while (and (fullscreen-terminal-ui-history-function ui)
                     (fullscreen-terminal-ui-history-more-p ui)
                     (not (channel-view-exit view))
                     (not (terminal-ui-live-output-suspended-p ui)))
          do (multiple-value-bind (rows columns) (world-terminal-screen-pane-size (channel-view-screen view))
               (let ((terminal (terminal-ui-terminal ui)))
                 (unless (and (= rows (terminal-rows terminal)) (= columns (terminal-columns terminal)))
                   (terminal-ui-resize ui columns :rows rows))))
          do (let ((missing (with-terminal-ui-locked (ui)
                              (multiple-value-bind (frame row column visible)
                                  (terminal-ui-fullscreen--frame ui (funcall (terminal-ui-clock-function ui)))
                                (declare (ignore frame row column))
                                (- (fullscreen-terminal-ui-transcript-space ui) visible))))
                   (floor   (channel-view-transcript-history-floor view)))
               (unless (plusp missing)
                 (return))
               (world-terminal-client-check-cancellation)
               (unless (and (channel-view--load-transcript-history view :initial-limit missing)
                            (< (channel-view-transcript-history-floor view) floor))
                 (return)))))
  nil)

(-> channel-view--navigate-history (channel-view list) null)
(defun channel-view--navigate-history (view navigation)
  "Load earlier disk pages and retry NAVIGATION outside the presentation lock."
  (let ((ui (channel-view-ui view)))
    (loop
      for before = (channel-view-transcript-history-floor view)
      do (channel-view--load-transcript-history view)
         (with-terminal-ui-locked (ui)
           (setf (terminal-ui-pending-action ui) nil)
           (ecase (first navigation)
             (:scroll
              (terminal-ui-fullscreen-scroll ui (second navigation)))
             (:jump
              (terminal-ui-fullscreen-jump-message ui (second navigation)))))
      while (and (< (channel-view-transcript-history-floor view) before)
                 (with-terminal-ui-locked (ui)
                   (eq (first (terminal-ui-pending-action ui)) ':transcript-history))))
    (with-terminal-ui-locked (ui)
      (setf (terminal-ui-pending-action ui) nil)))
  nil)

(defmethod input-port-apply :around ((view channel-view) action &optional payload)
  "Probe the advertised history endpoint for this exact canonical form."
  (let ((text (typecase payload
                (string
                 payload)
                (user-message-input
                 (unless (user-message-input-image-pathnames payload)
                   (user-message-input-text payload))))))
    (if (and (member action '(:submit :command))
             (channel-view-transcript-history-conversation view)
             (stringp text)
             (string= text "(history)")
             (channel-view--load-transcript-history view))
        t
        (call-next-method))))
