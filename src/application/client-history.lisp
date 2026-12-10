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

(-> application-client-history--origins (application list hash-table &key (:outcomes hash-table)) hash-table)
(defun application-client-history--origins (application records sources &key outcomes)
  "Index earlier call records by outcome record without formatting their entries."
  (let ((origins (make-hash-table :test #'eq)))
    (when (terminal-ui-fullscreen-p (application-ui application))
      (let ((entries
              (loop for record in records
                    for metadata = (let ((*application-transcript-source-cache* (gethash record sources)))
                                     (application-client-history--outcome-keys application record outcomes))
                    when metadata collect (list record nil metadata))))
        (dolist (entry (application--associate-tool-outcomes entries))
          (when-let ((origin (getf (third entry) :origin)))
            (setf (gethash (first entry) origins) (first origin))))))
    origins))

(-> application-client-history--outcome-keys (application list hash-table) list)
(defun application-client-history--outcome-keys (application record outcomes)
  "Return the metadata that links RECORD to a call or job.

For results, use the resolved job key when present, as in the full presentation.
Read the handoff directly in other cases so we do not format an annotation."
  (case (first record)
    (:tool-result
     (when-let ((call-key (application--tool-outcome-key
                            application ':call (getf (rest record) :call-id))))
       (let* ((resolved (gethash call-key outcomes))
              (job-key  (if resolved
                            (getf resolved :job-key)
                            (let* ((handoff (application--tool-execution-handoff record))
                                   (job     (getf (rest handoff) :job)))
                              (application--tool-outcome-key application ':job (getf job :id))))))
         (list :kind ':result :call-key call-key :job-key job-key))))
    (otherwise
     (application--record-tool-outcome-basic application record nil :metadata-only-p t))))

(-> application-client-history--local-buckets (list list integer &key (:include-prefix-p boolean)) hash-table)
(defun application-client-history--local-buckets (local records before &key include-prefix-p)
  "Group LOCAL by the latest candidate RECORD at or before each publication boundary.

Return the groups in reverse publication order. The oldest candidate can also
own publications before the first durable record."
  (let* ((candidates (coerce records 'vector))
         (count      (length candidates))
         (buckets    (make-hash-table :test #'eq)))
    (when (plusp count)
      (dolist (item local)
        (let ((boundary (first item)))
          (when (< boundary before)
            (let ((low  0)
                  (high count))
              (loop for middle = (floor (+ low high) 2)
                    while (< low high)
                    if (<= (application--record-sequence (aref candidates middle)) boundary)
                      do (setf low (1+ middle))
                    else
                      do (setf high middle))
              (when (or (plusp low) include-prefix-p
                        (and (zerop boundary) (= 1 (application--record-sequence (first records)))))
                (push item (gethash (aref candidates (max 0 (1- low))) buckets))))))))
    buckets))

(-> application-client-history--boundary (list list integer &key (:sequence integer) (:fallback-p boolean))
    (values list (option integer)))
(defun application-client-history--boundary (wire local character-limit &key sequence fallback-p)
  "Return the frames and character count of one admitted boundary.

Return NIL and NIL if the frames do not fit. LOCAL is in reverse publication
order. If FALLBACK-P is true, replace the durable frame with an overflow notice
and keep the newest local suffix that fits."
  (flet ((record-event (wire)
           (list :ui :operation ':records :presentations (list wire))))
    (let* ((durable (when wire (record-event wire)))
           (size    (if durable (application-client-history--frame-size durable) 0))
           (local   (loop for (boundary event) in local
                          collect (list boundary event (application-client-history--frame-size event))))
           (total   (and size (every #'third local) (+ size (reduce #'+ local :key #'third :initial-value 0)))))
      (cond
        ((and total (<= total character-limit))
         (let* ((chronological (reverse local))
                (events        nil))
           (when durable
             (loop while (and chronological (< (first (first chronological)) sequence))
                   do (push (second (pop chronological)) events))
             (push durable events))
           (dolist (item chronological)
             (push (second item) events))
           (values (nreverse events) total)))
        (fallback-p
         (when wire
           (presentation--validate-transport-shape wire)
           (setf durable (record-event (presentation--overflow-record wire))
                 size    (application-client-history--frame-size durable)))
         (if (and size (<= size character-limit))
             (let ((kept nil))
               (dolist (item local)
                 (destructuring-bind (boundary event weight) item
                   (when (>= boundary sequence)
                     (unless (and weight (<= (+ size weight) character-limit))
                       (return))
                     (incf size weight)
                     (push event kept))))
               (values (if durable (cons durable kept) kept) size))
             (values nil nil)))
        (t
         (values nil nil))))))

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
             (buckets       (application-client-history--local-buckets
                             local records before-sequence :include-prefix-p (<= candidate-count limit)))
             (origins       (application-client-history--origins application records sources :outcomes outcomes))
             (presentations (make-hash-table :test #'eq))
             (world-reader  (application--transcript-world-reader application))
             (selected      nil)
             (floor         before-sequence)
             (more-p        (> candidate-count limit)))
        (labels ((present (record)
                   (or (gethash record presentations)
                       (let* ((*application-transcript-world-reader* world-reader)
                              (presentation                          (application--record-presentation
                                                                      application record :outcomes outcomes :source-cache (gethash record sources))))
                         (when-let ((origin (gethash record origins)))
                           (setf (getf (third presentation) :origin) (present origin)))
                         (setf (gethash record presentations) presentation)))))
          (dolist (record (reverse records))
            (let* ((sequence     (application--record-sequence record))
                   (presentation (present record))
                   (wire         (when (eql sequence (third (first presentation)))
                                   (first (getf (channel-presentation--records-fields ui (list presentation))
                                                :presentations)))))
              (multiple-value-bind (events size)
                  (application-client-history--boundary
                   wire (gethash record buckets) character-limit :sequence   sequence
                                                                 :fallback-p (and (not initial-p) (null selected)))
                (unless size
                  (setf more-p t)
                  (return))
                (decf character-limit size)
                (setf selected (append events selected)
                      floor sequence)))))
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
