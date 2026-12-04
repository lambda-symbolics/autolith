(in-package #:autolith)

;;;; -- Client Transcript History --

(-> application-client-history-builtin-p (application) boolean)
(defun application-client-history-builtin-p (application)
  "Return whether the effective HISTORY operation is the built-in transcript pager."
  (let ((operation (application-operation-find application 'history)))
    (and (typep operation 'application-command-operation)
         (let ((command (application-operation-backend operation)))
           (and (eq (application-command-definition-name command)
                    'application--builtin-history-command)
                (eq (application-command-handler command)
                    (symbol-function 'application--builtin-history-command)))))))

(defparameter *application-client-history-character-limit* (* 1024 1024)
  "Maximum serialized transcript content in one durable client history page.")

(-> application-client-history--frame-size (list) (option integer))
(defun application-client-history--frame-size (event)
  "Count a portable frame, or return NIL if it exceeds packet bounds."
  (handler-case
        (length (image-daemon:daemon-packet-string event))
    (image-daemon:daemon-error (condition)
      (unless (eq (image-daemon:daemon-error-operation condition) ':write-packet)
        (error condition))
      nil)
    (portable-value-error (condition)
      (unless (eq (portable-value-error-reason condition) ':nodes)
        (error condition))
      nil)))

(-> application-client-history--initial-records (application integer integer)
    (values list integer hash-table hash-table integer))
(defun application-client-history--initial-records (application before-sequence limit)
  "Select visible records and outcomes from the bounded in-memory durable suffix."
  (let* ((conversation (application-conversation application))
         (tail         (conversation-transcript-tail conversation))
         (start        (if (zerop (deque-count tail))
                           (conversation-next-sequence conversation)
                           (application--record-sequence (first (deque-ref tail 0))))))
    (multiple-value-bind (records count latest position outcomes sources)
        (application--select-history-records
         application
         (lambda (visit)
           (dotimes (index (deque-count tail))
             (funcall visit (first (deque-ref tail index))))
           0)
         :before-sequence before-sequence :limit limit)
      (declare (ignore latest position))
      (values records (if (> (min start before-sequence) 1) (max count (1+ limit)) count)
              outcomes sources (min start before-sequence)))))

(-> application-client-history-page
    (application integer &key (:character-limit (integer 0)) (:initial-p boolean)
                              (:record-limit (option (integer 1)))) (values list list))
(defun application-client-history-page
    (application before-sequence &key (character-limit *application-client-history-character-limit*)
                                      initial-p record-limit)
  "Return a bounded chronological page of durable and retained local output.

  Call under the presentation and conversation append locks. A local publication
  belongs to the page containing its preceding durable boundary. Equal boundaries
  retain publication order; timestamps never determine transcript placement."
  (let* ((conversation (application-conversation application))
         (ui           (application-presentation application))
         (identifier   (conversation-identifier conversation))
         (page-size    (application--history-page-size))
         (limit        (min page-size
                            (if initial-p
                                (max 1 (terminal-rows (terminal-ui-terminal ui)))
                                (or record-limit page-size)))))
    (multiple-value-bind (records candidate-count outcomes sources initial-floor)
        (if initial-p
            (application-client-history--initial-records application before-sequence limit)
            (application--history-page-records application before-sequence limit))
      (let* ((local
               (application-client-history--transient-events
                ui identifier :floor (if (and initial-p (> candidate-count limit))
                                         (if records
                                             (application--record-sequence (first records))
                                             initial-floor)
                                         0)))
             (presentations
                 (let ((*application-transcript-world-reader* (application--transcript-world-reader application)))
                   (application--associate-tool-outcomes
                    (loop for record in records
                          for presentation = (application--record-presentation
                                              application record :outcomes outcomes
                                              :source-cache                (gethash record sources))
                          when presentation collect presentation))))
             (wires    (getf (channel-presentation--records-fields ui presentations) :presentations))
             (selected nil)
             (floor    before-sequence)
             (upper    before-sequence)
             (more-p   (> candidate-count limit)))
        (dolist (record (reverse records))
          (let* ((sequence (application--record-sequence record))
                 (wire     (find sequence wires :key (lambda (wire) (third (first wire)))))
                 (events   (application-client-history--merge
                            (when wire (list (list :ui :operation ':records :presentations (list wire))))
                            local :floor   (if (and (eq record (first records))
                                                    (<= candidate-count limit))
                                               0 sequence)
                                   :before upper))
                 (sizes    (mapcar #'application-client-history--frame-size events))
                 (size     (when (every #'identity sizes) (reduce #'+ sizes :initial-value 0))))
            (unless (and size (<= size character-limit))
              (when (or initial-p selected)
                (setf more-p t)
                (return))
              ;; A single boundary must make progress even when its original
              ;; output exceeds the page budget. Keep the newest local suffix
              ;; that fits beside the bounded durable lifecycle notice.
              (when wire
                (presentation--validate-transport-shape wire)
                (setf wire (presentation--overflow-record wire)))
              (setf events nil)
              (when wire
                (push (list :ui :operation ':records :presentations (list wire)) events))
              (let ((remaining (- character-limit
                                  (reduce #'+ events :key #'application-client-history--frame-size
                                          :initial-value  0)))
                    (kept      nil))
                (dolist (item (reverse (application-client-history--merge nil local :floor sequence :before upper)))
                  (let ((weight (application-client-history--frame-size item)))
                    (unless (and weight (<= weight remaining))
                      (return))
                    (decf remaining weight)
                    (push item kept)))
                (setf events (append events kept)
                      size (- character-limit remaining))))
            (unless (<= size character-limit)
              (setf more-p t)
              (return))
            (decf character-limit size)
            (setf selected (append events selected)
                  floor sequence
                  upper sequence)))
        (when (and (= floor before-sequence) (or initial-p (null records)))
          (let ((lower (or initial-floor 0)))
            (when (and initial-p records)
              (setf lower (1+ (application--record-sequence (lastcar records)))))
            (dolist (item (reverse local))
              (destructuring-bind (boundary event) item
                (when (and (or (<= lower boundary) (and (= lower 1) (zerop boundary)))
                           (< boundary before-sequence))
                  (let ((size (application-client-history--frame-size event)))
                    (unless (and size (<= size character-limit))
                      (setf lower (1+ boundary))
                      (when initial-p (setf more-p t))
                      (return))
                    (decf character-limit size)
                    (push event selected)))))
            (when initial-floor
              (setf floor (min before-sequence (max 1 lower))))))
        (values selected
                (list :conversation (conversation-identifier conversation)
                      :before-sequence floor :more-p more-p))))))

(-> application-client-history--durable-identifier-p (t string) boolean)
(defun application-client-history--durable-identifier-p (identifier conversation)
  "Return whether IDENTIFIER names one durable record of CONVERSATION."
  (and (consp identifier) (eq (first identifier) ':conversation)
       (equal (second identifier) conversation)
       (typep (third identifier) '(integer 1))
       (null (rest (rest (rest identifier))))))

(-> application-client-history--transient-events
    (channel-presentation string &key (:floor integer)) list)
(defun application-client-history--transient-events (presentation conversation &key (floor 0))
  "Return (BOUNDARY EVENT) pairs for retained local output from FLOOR on."
  (let ((log    (channel-presentation-transcript-log presentation))
        (events nil))
    (loop for index downfrom (1- (deque-count log)) to 0
          for cell = (deque-ref log index)
          for boundary = (sixth cell)
          for sequence = (or (second boundary) 0)
          when (or (null boundary) (equal (first boundary) conversation))
            do (when (and boundary (< sequence floor))
                 (return))
               (unless (or (fifth cell) (< sequence floor))
                 (let* ((event     (first cell))
                        (fields    (rest event))
                        (operation (getf fields :operation)))
                   (case operation
                     (:records
                      (when-let ((records
                                   (remove-if
                                    (lambda (record)
                                      (application-client-history--durable-identifier-p (first record) conversation))
                                    (getf fields :presentations))))
                        (push (list sequence (list :ui :operation ':records :presentations records)) events)))
                     ((:append :mark)
                      (unless (application-client-history--durable-identifier-p (getf fields :identifier) conversation)
                        (push (list sequence event) events)))
                     (otherwise
                      (push (list sequence event) events))))))
    events))

(-> application-client-history--merge (list list &key (:floor integer) (:before integer)) list)
(defun application-client-history--merge (events local &key floor before)
  "Interleave retained LOCAL output with durable EVENTS within [FLOOR, BEFORE)."
  (let ((pending (remove-if-not
                  (lambda (item)
                    (and (or (<= floor (first item))
                             (and (= floor 1) (zerop (first item))))
                         (< (first item) before)))
                  local))
        (merged  nil))
    (dolist (event events)
      (dolist (record (getf (rest event) :presentations))
        (let ((sequence (third (first record))))
          (loop while (and pending (< (first (first pending)) sequence))
                do (push (second (pop pending)) merged))
          (push (list :ui :operation ':records :presentations (list record)) merged))))
    (dolist (item pending)
      (push (second item) merged))
    (nreverse merged)))

(-> application-client-history--cut (application) (integer 1))
(defun application-client-history--cut (application)
  "Return the exclusive replay boundary, leaving unread records to an active stream."
  (1+ (if (application-stream-finish-function application)
          (application-rendered-sequence application)
          (application-clients--record-sequence application))))

(-> application-client-history-replay (application channel-presentation &key (:character-limit (integer 0))) list)
(defun application-client-history-replay (application presentation &key (character-limit *application-client-history-character-limit*))
  "Seed a fresh presenting client from durable history, retained local output and current state."
  (if (and (slot-boundp application 'conversation) (application-conversation application))
      (let* ((state         (rest (channel-presentation-replay presentation :transcript nil)))
             (active-stream (fullscreen-terminal-ui-markdown-stream presentation))
             (stream-cell   (and active-stream
                                 (third (gethash active-stream (channel-presentation-streams presentation)))))
             (seed          (and stream-cell (not (fifth stream-cell)) (first stream-cell)))
             (available     (- character-limit 1024)))
        ;; State and the active Markdown base must fit before selecting history.
        (dolist (event (if seed (cons seed state) state))
          (let ((size (application-client-history--frame-size event)))
            (unless (and size (<= size available))
              (error 'world-terminal-error :operation ':client
                                      :message        "The channel's current presentation exceeds the attachment budget."))
            (decf available size)))
        (multiple-value-bind (events fields)
            (application-client-history-page
             application (application-client-history--cut application)
             :character-limit (min available *application-client-history-character-limit*) :initial-p t)
          (append (list (list :ui :operation ':reset)) events
                  (when (and seed (not (member seed events :test #'eq)))
                    (list seed))
                  (list (list* :ui :operation ':transcript-history fields)) state)))
      (channel-presentation-replay presentation)))

(-> application-client-history-load
    (application &key (:conversation string) (:before-sequence integer) (:record-limit (option (integer 1)))) list)
(defun application-client-history-load (application &key conversation before-sequence record-limit)
  "Return one bounded durable page in a correlated reply, outside the view's event queue.

An operation overridden since attachment is declined without executing the pager."
  (if (not (application-client-history-builtin-p application))
      (list :history-page-p t :builtin-p nil)
      (let ((presentation (application-presentation application)))
        (with-recursive-lock-held ((application-render-lock application))
          (let ((current (application-conversation application)))
            (unless (and presentation current
                         (equal conversation (conversation-identifier current))
                         (typep before-sequence '(integer 1)))
              (error 'world-terminal-error :operation ':transcript-history
                                       :message       "The transcript history cursor does not name this channel's conversation."))
            (with-terminal-ui-locked (presentation)
              (with-recursive-lock-held ((conversation-append-lock current))
                (let ((before (min before-sequence (application-client-history--cut application))))
                  (multiple-value-bind (events fields)
                      (application-client-history-page
                        application before :record-limit record-limit :character-limit
                       (max 0 (min *application-client-history-character-limit*
                                   (- image-daemon:*daemon-packet-character-limit* 1024)
                                   (- (floor image-daemon:*attachment-queue-character-limit* 2) 1024))))
                    (when (and (getf fields :more-p) (= (getf fields :before-sequence) before))
                      (error 'world-terminal-error :operation ':transcript-history
                                               :message       "The attachment budget is too small for the next transcript record."))
                    (list* :history-page-p t :builtin-p t :events events fields))))))))))
