(in-package #:autolith)

;;;; -- Per-View Transcript History --

(-> channel-view--history-before (channel-view) t)
(defun channel-view--history-before (view)
  "Return the exclusive cursor for older resident history. Hold the UI lock."
  (terminal-channel-records-before (channel-view-records view) (channel-view-history-cursor view)))

(-> channel-view--refresh-history-bound (channel-view) null)
(defun channel-view--refresh-history-bound (view)
  "Set the paging flag in the UI from the server and resident bounds. Hold the UI lock."
  (let ((renderer (channel-view-records view)))
    (setf (fullscreen-terminal-ui-history-more-p (channel-view-ui view))
          (not (null (or (channel-view-history-cursor view)
                         (and (terminal-channel-records-older-evicted-p renderer)
                              (plusp (hash-table-count (terminal-channel-records-resident renderer)))))))))
  nil)

(-> channel-view--history-current-p (channel-view t integer &key (:initial-p boolean)) boolean)
(defun channel-view--history-current-p (view before generation &key initial-p)
  "Return true if the history request matches the active view. Hold the UI lock."
  (let ((ui (channel-view-ui view)))
    (and (not (channel-view-exit view))
         (not (channel-view-resync-p view))
         (not (terminal-ui-live-output-suspended-p ui))
         (= generation (channel-view-history-generation view))
         (equal before (channel-view--history-before view))
         (or (not initial-p)
             (clinedi:transcript-viewport-following-p (fullscreen-terminal-ui-viewport ui))))))

(-> channel-view--load-transcript-history (channel-view &key (:initial-limit (option (integer 1)))) boolean)
(defun channel-view--load-transcript-history (view &key initial-limit)
  "Prepend an older page to VIEW. Retry smaller pages at the same cursor if they exceed the local budget."
  (let ((ui (channel-view-ui view)))
    (multiple-value-bind (before generation limit)
        (with-terminal-ui-locked (ui)
          (let ((before     (channel-view--history-before view))
                (generation (channel-view-history-generation view)))
            (values (when (channel-view--history-current-p view before generation :initial-p (not (null initial-limit)))
                      before)
                    generation
                    (min 128 (or initial-limit (max 1 (fullscreen-terminal-ui-transcript-space ui)))))))
      (unless before
        (return-from channel-view--load-transcript-history nil))
      (loop
        (with-terminal-ui-locked (ui)
          (unless (channel-view--history-current-p view before generation :initial-p (not (null initial-limit)))
            (return-from channel-view--load-transcript-history nil)))
        (world-terminal-client-check-cancellation)
        (handler-case
            (let* ((reply   (channel-subscription-call view ':history :before before :limit limit))
                   (records (getf reply :records))
                   (next    (and (getf reply :more-p) (getf reply :next-cursor))))
              (with-terminal-ui-locked (ui)
                (unless (channel-view--history-current-p view before generation :initial-p (not (null initial-limit)))
                  (return-from channel-view--load-transcript-history nil))
                (when (equal before next)
                  (setf (fullscreen-terminal-ui-history-more-p ui) nil)
                  (return-from channel-view--load-transcript-history nil))
                (when (or (null records)
                          (terminal-channel-records-prepend (channel-view-records view) records
                                                            :initial-p (not (null initial-limit))))
                  (setf (channel-view-history-cursor view) next)
                  (channel-view--refresh-history-bound view)
                  (return-from channel-view--load-transcript-history
                    (not (equal before (channel-view--history-before view)))))
                (when (or (= limit 1) (null (rest records)))
                  (return-from channel-view--load-transcript-history nil))
                (setf limit (max 1 (min (1- limit) (floor (length records) 2))))))
          (world-terminal-client-cancelled (condition)
            (error condition))
          ((or autolith-error world-protocol-error) (condition)
            (with-terminal-ui-locked (ui)
              (when (channel-view--history-current-p view before generation :initial-p (not (null initial-limit)))
                (channel-view--failure view condition)))
            (return nil)))))))

(-> channel-view--fill-initial-history (channel-view) null)
(defun channel-view--fill-initial-history (view)
  "Load older transcript pages until the visible pane is full. Defer filling while output is suspended."
  (let ((ui (channel-view-ui view)))
    (when (with-terminal-ui-locked (ui)
            (unless (terminal-ui-live-output-suspended-p ui)
              (shiftf (channel-view-history-fill-p view) nil)))
      (unwind-protect
           (loop
             (let ((missing (with-terminal-ui-locked (ui)
                              (when (and (not (channel-view-exit view))
                                         (not (terminal-ui-live-output-suspended-p ui))
                                         (clinedi:transcript-viewport-following-p (fullscreen-terminal-ui-viewport ui))
                                         (fullscreen-terminal-ui-history-more-p ui))
                                (multiple-value-bind (frame row column visible)
                                    (terminal-ui-fullscreen--frame ui (funcall (terminal-ui-clock-function ui)))
                                  (declare (ignore frame row column))
                                  (- (fullscreen-terminal-ui-transcript-space ui) visible))))))
               (unless (and missing (plusp missing))
                 (return))
               (unless (channel-view--load-transcript-history view :initial-limit missing)
                 (return))))
        (with-terminal-ui-locked (ui)
          (when (terminal-ui-live-output-suspended-p ui)
            (setf (channel-view-history-fill-p view) t))))))
  nil)

(-> channel-view--navigate-history (channel-view list) null)
(defun channel-view--navigate-history (view navigation)
  "Load earlier pages and retry NAVIGATION without holding the UI lock for RPC."
  (let ((ui (channel-view-ui view)))
    (loop
      for progress-p = (channel-view--load-transcript-history view)
      while (with-terminal-ui-locked (ui)
              (unless (channel-view-exit view)
                (setf (terminal-ui-pending-action ui) nil)
                (ecase (first navigation)
                  (:scroll
                   (terminal-ui-fullscreen-scroll ui (second navigation)))
                  (:jump
                   (terminal-ui-fullscreen-jump-message ui (second navigation))))
                (and (eq (first (shiftf (terminal-ui-pending-action ui) nil)) ':transcript-history)
                     progress-p)))))
  nil)


;;;; -- Composer Input History --

(-> channel-view--input-history-page
    (channel-view &key (:start (option (unsigned-byte 64))) (:before (option (unsigned-byte 64)))
                       (:limit (integer 1 100)))
    (values list (option (unsigned-byte 64)) boolean))
(defun channel-view--input-history-page (view &key start before (limit *terminal-history-page-size*))
  "Return chronological entries, the offset of the page, and whether the full index is available.
Return three NIL values if the request fails or the reply is malformed.
Send the request without waiting for reconnection."
  (handler-case
      (let* ((fields (append (list :limit limit)
                             (when start (list :start start))
                             (when before (list :before before))))
             (reply  (channel-view--physical-call view ':input-history :fields fields)))
        (if (world-mux--record-p reply '(:entries :offset :complete-p) nil)
            (let ((entries    (getf reply :entries))
                  (offset     (getf reply :offset))
                  (complete-p (getf reply :complete-p)))
              (if (and (typep offset '(unsigned-byte 64))
                       (typep complete-p 'boolean)
                       (proper-list-p entries)
                       (<= (length entries) limit)
                       (every #'stringp entries))
                  (values entries offset complete-p)
                  (values nil nil nil)))
            (values nil nil nil)))
    (world-terminal-client-cancelled (condition)
      (error condition))
    ((or autolith-error world-protocol-error) ()
      (values nil nil nil))))

(-> channel-view--load-input-history (channel-view) null)
(defun channel-view--load-input-history (view)
  "Load the latest editable inputs after attaching VIEW, and install adjacent page readers."
  (unless (channel-view-read-only-p view)
    (multiple-value-bind (entries offset complete-p) (channel-view--input-history-page view)
      (when offset
        (let ((ui (channel-view-ui view)))
          (with-terminal-ui-locked (ui)
            (unless (channel-view-exit view)
              (terminal-ui-load-history
               ui entries
               :offset         offset
               :older-function (when complete-p
                                 (lambda (end)
                                   (when (plusp end)
                                     (multiple-value-bind (page offset complete-p)
                                         (channel-view--input-history-page
                                          view :before end :limit (min end *terminal-history-page-size*))
                                       (when (and complete-p offset (= (+ offset (length page)) end))
                                         page)))))
               :newer-function (when complete-p
                                 (lambda (start)
                                   (multiple-value-bind (page offset complete-p)
                                       (channel-view--input-history-page view :start start)
                                     (when (and complete-p (eql offset start))
                                       page)))))))))))
  nil)
