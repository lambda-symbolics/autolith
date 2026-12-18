(in-package #:autolith)

;;;; -- Client Job Queries --

(defparameter *application-client-job-transcript-limit* 65536
  "Maximum characters returned by one job transcript request.")

(-> application-client--job-orchestrator (application) task-orchestrator)
(defun application-client--job-orchestrator (application)
  "Return the task orchestrator for APPLICATION."
  (or (application--task-orchestrator application)
      (error 'application-client-unavailable :reason "The task runtime is unavailable.")))

(-> application-client--find-job (application string string)
    (values (or session-job list) list))
(defun application-client--find-job (application identifier tool-name)
  "Return the owned live job or a durable result wrapper, followed by the job snapshot."
  (multiple-value-bind (snapshot job)
      (task-query-job (application-client--job-orchestrator application)
                      (application-agent application)
                      :identifier identifier :tool-name tool-name :execution-alias-p nil)
    (unless snapshot
      (world-mux-reject ':not-found "No visible job has that identifier."))
    (values (or job (list :durable (getf snapshot :result))) snapshot)))

(-> application-client--job-usage (t) list)
(defun application-client--job-usage (usage)
  "Project numeric counters as native values."
  (when (and usage
             (or (hash-table-p usage)
                 (and (proper-list-p usage) (every #'consp usage))))
    (list :input  (application-client--usage-field usage "input_tokens")
          :output (application-client--usage-field usage "output_tokens")
          :cached (application-client--usage-field usage "cached_input_tokens"))))

(-> application-client--job-artifacts (list) list)
(defun application-client--job-artifacts (record)
  "Return the conversation path, result path and shell log references from RECORD."
  (list :conversation (when-let ((path (getf record :conversation-file))) (namestring path))
        :result       (when-let ((path (getf record :artifact-path))) (namestring path))
        :shell-logs   (getf record :shell-log-references)))

(-> application-client--job-row (list &key (:identifier (option string))
                                      (:job (option session-job))) list)
(defun application-client--job-row (snapshot &key identifier job)
  "Project a canonical SNAPSHOT into native fields."
  (let ((progress (getf snapshot :progress))
        (result   (getf snapshot :result)))
    (list :id              (or identifier (getf snapshot :job-id))
          :parent-id       (getf snapshot :parent-id)
          :role            (or (getf snapshot :agent) (getf snapshot :tool))
          :state           (getf snapshot :state)
          :elapsed-seconds (and (getf progress :duration-ms)
                                (floor (getf progress :duration-ms) 1000))
          :usage           (application-client--job-usage (getf progress :usage))
          :artifacts       (application-client--job-artifacts result)
          :activity        (or (getf progress :current-tool)
                               (and job (getf (session-job-live-activity job) :description))))))

(-> application-client-jobs (application &key (:cursor (option integer)) (:limit (option integer))) list)
(defun application-client-jobs (application &key cursor limit)
  "Return owned jobs in stable order with bounded offset paging."
  (let ((limit  (or limit 100))
        (offset (or cursor 0)))
    (unless (and (<= 0 offset) (<= 1 limit 200))
      (world-mux-reject ':invalid-arguments "Invalid jobs page bounds."))
    (let* ((jobs  (task-orchestrator-list-visible-jobs
                   (application-client--job-orchestrator application)
                   (application-agent application)))
           (start (min offset (length jobs)))
           (end   (min (+ start limit) (length jobs))))
      (list :items       (mapcar (lambda (job)
                                   (application-client--job-row (session-job-snapshot job) :job job))
                                 (subseq jobs start end))
            :next-cursor (and (< end (length jobs)) end)))))

(-> application-client-job (application &key (:job-id (option string))) list)
(defun application-client-job (application &key job-id)
  "Return the owned job row selected by JOB-ID."
  (multiple-value-bind (found snapshot)
      (application-client--find-job application job-id "job")
    (application-client--job-row snapshot :identifier job-id
                                 :job                 (and (typep found 'session-job) found))))

(-> application-client--job-transcript-path (t) (option pathname))
(defun application-client--job-transcript-path (job)
  "Return the recorded transcript pathname if the transcript exists."
  (let* ((record (if (consp job) (second job) (getf (session-job-snapshot job) :result)))
         (path   (getf record :conversation-file)))
    (when (and path (conversation-storage-occupied-p (pathname path)))
      (pathname path))))

(-> application-client--job-turn-sequence (list) (option integer))
(defun application-client--job-turn-sequence (record)
  "Return the sequence of a user message, including automatic input."
  (when (and (eq (first record) ':message) (eq (getf (rest record) :role) ':user))
    (getf (rest record) :seq)))

(-> application-client--transcript-blocks (conversation function) (values list integer))
(defun application-client--transcript-blocks (conversation mapper)
  "Count the transcript from the end. Return chronological block metadata and total extent."
  (let ((blocks nil)
        (total  0))
    (conversation-replay--map-blocks
     conversation
     (lambda (records reread)
       (let ((before total)
             (turn   nil))
         (flet ((measure (extent producer)
                  (declare (ignore producer))
                  (incf total extent)))
           (dolist (record records)
             (unless turn
               (setf turn (application-client--job-turn-sequence record)))
             (funcall mapper record 0 #'measure)))
         (push (list (- total before) turn reread) blocks))))
    (values blocks total)))

(-> application-client--transcript-page
    ((option pathname) &key (:offset integer) (:limit integer) (:mapper function) (:collector function))
    (values integer integer integer))
(defun application-client--transcript-page (path &key offset limit mapper collector)
  "Return the total transcript extent, the page start and the next offset.

Reread only overlapping blocks. Stop at the first span rejected by COLLECTOR."
  (unless path
    (return-from application-client--transcript-page (values 0 0 0)))
  (multiple-value-bind (blocks total)
      (application-client--transcript-blocks
       (conversation-replay-load-identity (conversation-storage-identity-pathname path)) mapper)
    (let ((position 0)
          (turn     0)
          (next     (min offset total))
          (stop     (min (+ offset limit) total)))
      (block page
        (flet ((emit (extent producer)
                 (let* ((end   (+ position extent))
                        (first (max position offset))
                        (last  (min end stop)))
                   (when (< first last)
                     (unless (funcall collector producer (- first position) (- last position))
                       (return-from page))
                     (setf next last)
                     (when (= next stop)
                       (return-from page)))
                   (setf position end))))
          (dolist (block blocks)
            (destructuring-bind (extent last-turn reread) block
              (if (or (zerop extent) (<= (+ position extent) offset))
                  (progn
                    (incf position extent)
                    (setf turn (or last-turn turn)))
                  (dolist (record (funcall reread))
                    (setf turn (or (application-client--job-turn-sequence record) turn))
                    (funcall mapper record turn #'emit)))))))
      (values total (min offset total) next))))

(-> application-client--job-window (t &key (:offset integer) (:limit integer)) list)
(defun application-client--job-window (job &key offset limit)
  "Return readable transcript text for the requested character range."
  (let ((path   (application-client--job-transcript-path job))
        (stream (make-string-output-stream)))
    (labels ((map-text (record turn emit)
               "Emit readable spans with character extents."
               (declare (ignore turn))
               (labels ((text (value)
                          (when (stringp value)
                            (funcall emit (length value) (lambda () value))))

                        (line (label value)
                           "Emit the label, value and newline as separate spans if VALUE is non-NIL."
                          (when value
                            (text label) (text value) (text (string #\Newline)))))
                 (let ((fields (rest record)))
                   (case (first record)
                     (:message
                      (line (if (eq (getf fields :role) ':user) "User: " "Assistant: ")
                            (getf fields :content)))
                     (:provider-item
                      (let ((item (json-decode (getf fields :wire-json))))
                        (cond ((message-item-p item)
                               (line "Assistant: " (response-item-assistant-text item)))
                              ((reasoning-item-p item)
                               (line "Thought: " (response-item-reasoning-summary item)))
                              ((function-call-item-p item)
                               (line "Tool: " (function-call-canonical-name item))
                               (line "Arguments: " (json-get item "arguments"))))))
                     (:tool-result
                      (line "Result: " (getf fields :output))))))))
      (multiple-value-bind (total start next)
          (application-client--transcript-page
           path :offset offset :limit limit :mapper #'map-text
           :collector (lambda (producer first last)
                        (write-string (funcall producer) stream :start first :end last)
                        t))
          (list :content  (get-output-stream-string stream)
                :offset start :next-offset next :total total
                :complete (= next total))))))

(-> application-client--job-structured-record (list integer function) null)
(defun application-client--job-structured-record (record turn-sequence emit)
  "Describe one visible durable job record without constructing unrequested content."
  (let ((fields (rest record)))
    (case (first record)
      (:message
       (unless (getf fields :automatic-p)
         (funcall emit ':message
                  (lambda ()
                    (list :role (if (eq (getf fields :role) ':user) ':user ':assistant)
                          :text (getf fields :content))))))
      (:side-status
       (funcall emit ':notice
                (lambda ()
                  (if (getf fields :document)
                      (copy-tree (getf fields :document))
                      (list :text (format nil "~{~A~}" (mapcar #'terminal-span-text (getf fields :spans))))))))
      (:provider-item
       (let* ((item (json-decode (getf fields :wire-json)))
              (type (json-get item "type")))
         (cond
           ((equal type "message")
            (when-let ((text (response-item-assistant-text item)))
              (funcall emit ':message (lambda () (list :role ':assistant :text text)))))
           ((equal type "reasoning")
            (when-let ((text (response-item-reasoning-summary item)))
              (funcall emit ':thought (lambda () (list :text text)))))
           ((equal type "function_call")
            (funcall emit ':tool-call
                     (lambda ()
                       (list :call-id       (json-get item "call_id")
                             :name          (function-call-canonical-name item)
                             :arguments     (application-transcript--arguments (json-get item "arguments"))
                             :turn-sequence turn-sequence)))))))
      (:tool-result
       (funcall emit ':tool-result
                (lambda ()
                  (list :call-id       (getf fields :call-id)
                        :status        (if (member (getf fields :status) '(:ok :success)) ':ok ':error)
                        :output        (getf fields :output)
                        :turn-sequence turn-sequence))))))
  nil)

(-> application-client--job-map-structured (list integer function) null)
(defun application-client--job-map-structured (record turn-sequence emit)
  "Emit one logical row if RECORD is visible."
  (let ((sequence (getf (rest record) :seq)))
    (application-client--job-structured-record
     record turn-sequence
     (lambda (kind producer)
       (funcall emit 1
                (lambda ()
                  (list :kind kind :order (list sequence 0) :data (funcall producer))))))))

(-> application-client--job-forward-window
    (t &key (:offset integer) (:limit integer) (:request-id (option (unsigned-byte 64)))) list)
(defun application-client--job-forward-window (job &key offset limit request-id)
  "Return adjacent whole records and their offsets within the complete reply envelope."
  (let ((records nil)
        (charged 0))
    (multiple-value-bind (total start next)
        (application-client--transcript-page
         (application-client--job-transcript-path job)
         :offset    offset
         :limit     limit
         :mapper    #'application-client--job-map-structured
         :collector (lambda (producer first last)
                      (declare (ignore first last))
                      (handler-case
                          (let* ((record (funcall producer))
                                 (charge (application-client-history--record-charge record)))
                            (when (or (null records) (<= (+ charged charge 1) *application-client-page-byte-target*))
                              (incf charged (1+ charge))
                              (push record records)
                              t))
                        (world-frame-error (condition)
                          (unless (and records (member (world-frame-error-reason condition) '(:size :structure :number)))
                            (error condition))
                          nil))))
      (loop
        (let* ((page  (list :records (reverse records) :offset start :next-offset next
                            :total total :complete (= next total)))
               (frame (list :reply :id (or request-id #xffffffffffffffff) :result page)))
          (when (application-client-history--frame-size frame)
            (return page))
          (when (or (null records) (null (rest records)))
            (world-frame-size frame))
          (pop records)
          (decf next))))))

(-> application-client-job-transcript
    (application &key (:job-id (option string)) (:output keyword)
                      (:offset (option integer)) (:before list) (:limit (option integer))
                      (:request-id (option (unsigned-byte 64)))) t)
(defun application-client-job-transcript (application &key job-id (output ':text) offset before limit request-id)
  "Return a text window, forward record window, or backward cursor page for an owned job."
  (let ((job (application-client--find-job application job-id "job-transcript")))
    (case output
      (:structured
       (if offset
           (let ((limit (or limit 100)))
             (unless (and (null before) (<= 0 offset) (<= 1 limit 200))
               (world-mux-reject ':invalid-arguments "Use a nonnegative offset and a limit from 1 to 200. Omit :before."))
             (application-client--job-forward-window job :offset offset :limit limit :request-id request-id))
           (let ((limit (or limit 64)))
             (unless (<= 1 limit 128)
               (world-mux-reject ':invalid-arguments "Use a limit from 1 to 128 for a backward transcript page."))
             (if-let ((path (application-client--job-transcript-path job)))
               (application-client-history-load
                (conversation-replay-load-identity (conversation-storage-identity-pathname path))
                :before before :limit limit :request-id request-id)
               (list :records nil :next-cursor nil :more-p nil)))))
      (:text
       (let ((offset (or offset 0))
             (limit  (or limit 4096)))
         (unless (and (null before) (<= 0 offset) (<= 1 limit *application-client-job-transcript-limit*))
             (world-mux-reject ':invalid-arguments
                               (format nil "Use a nonnegative offset and a limit from 1 to ~D. Omit :before."
                                       *application-client-job-transcript-limit*)))
         (application-client--job-window job :offset offset :limit limit)))
      (otherwise
       (world-mux-reject ':invalid-arguments "Choose text or structured transcript output.")))))

(-> application-client-job-cancel (application &key (:job-id (option string))) list)
(defun application-client-job-cancel (application &key job-id)
  "Request cancellation of the owned live job and the retained descendants of that job."
  (let ((job (application-client--find-job application job-id "job-cancel")))
    (unless (typep job 'session-job)
      (world-mux-reject ':conflict "The job is no longer live."))
    (multiple-value-bind (accepted descendants) (session-job-cancel job ':user)
      (list :accepted       (not (null accepted))
            :state          (getf (session-job-snapshot job) :state)
            :descendant-ids descendants))))
