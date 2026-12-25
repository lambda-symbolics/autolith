(in-package #:autolith)

;;;; -- Read-only Conversation Replay --

(-> conversation-replay--user-turn-record-p (list) boolean)
(defun conversation-replay--user-turn-record-p (record)
  "Return true when RECORD begins one ordinary durable user turn."
  (and (eq (first record) ':message)
       (eq (getf (rest record) :role) ':user)
       (not (getf (rest record) :automatic-p))
       t))

(-> conversation-replay--project-provider-item (list) (option list))
(defun conversation-replay--project-provider-item (record)
  "Return the bounded replay projection of provider-item RECORD."
  (let ((wire-json (getf (rest record) :wire-json))
        (sequence  (getf (rest record) :seq))
        (time      (getf (rest record) :time)))
    (handler-case
        (let* ((item (and (stringp wire-json) (json-decode wire-json)))
               (type (and (json-object-p item) (json-get item "type"))))
          (cond
            ((and (string= (or type "") "message")
                  (eq (item-role item) ':assistant))
             (let ((content (response-item-assistant-text item)))
               (and content
                    (list ':assistant :seq sequence :time time
                          :content content))))
            ((string= (or type "") "reasoning")
             (let ((summary (response-item-reasoning-summary item)))
               (and summary
                    (list ':reasoning :seq sequence :time time
                          :content summary))))
            ((string= (or type "") "function_call")
             (list ':tool-call :seq sequence :time time
                   :tool      (function-call-canonical-name item)
                   :arguments (or (json-get item "arguments") "")))
            ((string= (or type "") "web_search_call")
             (list ':web-search :seq sequence :time time
                   :detail (web-search-call-detail item)))
            (t
             nil)))
      (error ()
        nil))))

(-> conversation-replay-project-record (list) (option list))
(defun conversation-replay-project-record (record)
  "Return RECORD's bounded replay form, or NIL when it has no replay event."
  (case (first record)
    (:message
     (let ((properties (rest record)))
       (append
        (list ':message
              :seq         (getf properties :seq)
              :time        (getf properties :time)
              :role        (getf properties :role)
              :automatic-p (getf properties :automatic-p)
              :content     (getf properties :content))
        (when (eq (getf properties :role) ':user)
          (when-let ((images (image-attachment-public-records (getf properties :images))))
            (list :images images)))
        (when (getf properties :pending-input-identifier)
          (list :pending-input-identifier
                (getf properties :pending-input-identifier)))
        (when (getf properties :job-completion)
          (list :job-completion (copy-tree (getf properties :job-completion))))
        (when (getf properties :operation-request)
          (list :operation-request
                (copy-tree (getf properties :operation-request)))))))
    (:provider-item
     (conversation-replay--project-provider-item record))
    (:tool-result
     (list ':tool-result
           :seq      (getf (rest record) :seq)
           :time     (getf (rest record) :time)
           :tool     (getf (rest record) :tool)
           :status   (getf (rest record) :status)
            :details (getf (rest record) :details)
           :output   (getf (rest record) :output)))
    (:turn-aborted
     (list ':turn-aborted
           :seq               (getf (rest record) :seq)
           :time              (getf (rest record) :time)
           :turn-start-seq    (getf (rest record) :turn-start-seq)
           :last-complete-seq (getf (rest record) :last-complete-seq)
           :reason            (getf (rest record) :reason)
           :condition-type    (getf (rest record) :condition-type)
           :message           (getf (rest record) :message)
           :request-number    (getf (rest record) :request-number)))
    (:async-lisp-event
     (list ':message
           :seq     (getf (rest record) :seq)
           :time    (getf (rest record) :time)
           :role ':user :automatic-p t
           :content (conversation-async-lisp--message record)))
    (:native-compaction
     (let ((summary (getf (rest record) :summary)))
       (and (stringp summary)
            (append
             (list ':summary
                   :seq         (getf (rest record) :seq)
                   :time        (getf (rest record) :time)
                   :through-seq (getf (rest record) :through-seq)
                   :content     summary)
             (when (getf (rest record) :recovery)
               (list :recovery (copy-tree (getf (rest record) :recovery))))))))
    (:side-status
     (list ':side-status
           :seq     (getf (rest record) :seq)
           :time    (getf (rest record) :time)
           :source  (getf (rest record) :source)
           :content (if (getf (rest record) :document)
                        (document-text (getf (rest record) :document))
                        (terminal--spans-text (getf (rest record) :spans)))))
    ((:async-lisp-delivered :provider)
     nil)
    (otherwise
     (copy-tree record))))

(-> conversation-replay--read-block
    (pathname pathname &key (:source (option platform-file-status)) (:start (option integer)) (:limit (option integer)))
    (values list integer integer platform-file-status))
(defun conversation-replay--read-block (path lock &key source start limit)
  "Return chronological records, physical bounds and file status for a block ending at LIMIT.
Read up to 128 forms or 256 KiB. Always include one complete form if available."
  (let ((records nil))
    (conversation--call-with-record-mapper
     (lambda (record)
       (unless (eq (first record) ':conversation)
         (push record records)))
     (lambda (visit)
       (call-with-file-lock
        lock
        (lambda ()
          (let* ((cursor  (conversation--window-cursor path))
                 (offsets (sexp-store:log-reverse-cursor-offsets cursor))
                 (status  (platform-path-status *platform* path :follow-links-p t))
                 (end     (or limit (1- (length offsets)))))
            ;; Appends preserve physical boundaries. Tail repair can rewrite batches.
            (when (and source (not (platform-file-status-same-object-p source status)))
              (error 'conversation-invariant-error :message  "Conversation segment replaced during replay."
                                                   :pathname path :sequence nil))
            (let ((begin (or start
                             (loop for i downfrom (1- end) above (max 0 (- end 128))
                                   while (<= (- (aref offsets end) (aref offsets (1- i))) 262144)
                                   finally (return (max 0 i))))))
              (sexp-store:log-map-reverse visit path :cursor         cursor
                                                     :start-position (aref offsets begin)
                                                     :end-position   (aref offsets end))
              (values records begin end status)))))))))

(-> conversation-replay--map-blocks (conversation function) null)
(defun conversation-replay--map-blocks (conversation function)
  "Visit complete records newest first, including records on either side of a gap.
Call FUNCTION outside the source lock with a block and a function to reread it
in chronological order. Keep batches intact even when one exceeds the byte limit."
  (let* ((identity (conversation-storage-identity-pathname (conversation-pathname conversation)))
         (lock     (conversation-picker-source-lock-pathname identity)))
    (dolist (pathname (reverse (conversation-storage-pathnames identity)))
      (loop with path = pathname
            with limit = nil
            with source = nil
            do (multiple-value-bind (records begin end status)
                   (conversation-replay--read-block path lock :source source :limit limit)
                 (when records
                   (funcall function (nreverse records)
                            (lambda ()
                              (conversation-replay--read-block path lock :source status :start begin :limit end))))
                 (when (zerop begin)
                   (return))
                 (setf limit  begin
                       source status)))))
  nil)

(-> conversation-replay-load-identity (pathname) conversation)
(defun conversation-replay-load-identity (identity)
  "Load conversation IDENTITY's newest header without replaying or repairing its state."
  (let ((active (conversation-storage-active-pathname identity)))
    (unless active
      (error 'conversation-error
             :message  (format nil "Conversation ~A does not exist." (pathname-name identity))
             :pathname identity
             :sequence nil))
    (let ((conversation
            (conversation--from-header
             identity active (conversation-peek-header active))))
      (setf (conversation-log-pathname conversation) active)
      conversation)))

(-> conversation-replay-timestamp-string ((option timestamp)) string)
(defun conversation-replay-timestamp-string (universal-time)
  "Return UNIVERSAL-TIME as a local replay timestamp."
  (if universal-time
      (multiple-value-bind (second minute hour date month year)
          (decode-universal-time universal-time)
        (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D"
                year month date hour minute second))
      "unknown time"))

(-> conversation-replay-record-kind (list) string)
(defun conversation-replay-record-kind (record)
  "Return a compact readable kind for replay RECORD."
  (case (first record)
    (:message
     (format nil "message/~(~A~)" (getf (rest record) :role)))
    (otherwise
     (string-downcase (symbol-name (first record))))))

(-> conversation-replay-write-record-body (list stream) null)
(defun conversation-replay-write-record-body (record stream)
  "Write the readable body of replay RECORD to STREAM."
  (case (first record)
    ((:message :assistant :reasoning)
     (format stream "~A~%" (or (getf (rest record) :content) "")))
    (:tool-call
     (format stream "tool ~A~%~A~%"
             (or (getf (rest record) :tool) "unknown")
             (or (getf (rest record) :arguments) "")))
    (:web-search
     (format stream "web search~@[ ~A~]~%"
             (getf (rest record) :detail)))
    (:tool-result
     (format stream "tool ~A [~(~A~)]~%~A~%"
             (or (getf (rest record) :tool) "unknown")
             (or (getf (rest record) :status) ':unknown)
             (or (getf (rest record) :output) "")))
    (:summary
     (format stream "context compacted through sequence ~A~%~A~%~@[~A~%~]"
             (getf (rest record) :through-seq)
             (or (getf (rest record) :content) "")
             (compaction-recovery-notice (getf (rest record) :recovery))))
    (:side-status
     (format stream "~A~%" (getf (rest record) :content)))
    (:user-operation
     (format stream "~A~%~@[~A~%~]"
             (or (getf (rest record) :source) "")
             (getf (rest record) :result)))
    (:turn-aborted
     (format stream
             "durable prefix ~D-~D aborted [~(~A~)]~@[ at provider request ~D~]~%~A: ~A~%"
             (getf (rest record) :turn-start-seq)
             (getf (rest record) :last-complete-seq)
             (getf (rest record) :reason)
             (getf (rest record) :request-number)
             (getf (rest record) :condition-type)
             (getf (rest record) :message)))
    (otherwise
     (format stream "~S~%" record)))
  nil)
