(in-package #:autolith)

;;;; -- Scripted Input --

;;; A start whose standard input is not a terminal reads its input from it:
;;; each line is one submission, and a line opening a Lisp form continues
;;; until the form closes. The channel runs each submission to its end before
;;; the next, and the transcript goes to standard output as plain text.

(defclass script-channel-subscription (channel-subscription)
  ((output
    :initarg       :output
    :reader        script-channel-subscription-output
    :type          stream
    :documentation "The destination of the plain transcript.")
   (output-lock
    :initform      (make-lock "Autolith script output")
    :reader        script-channel-subscription-output-lock
    :documentation "The lock used to serialize transcript output and input echoes.")
   (streamed-records
    :initform      (make-hash-table :test #'equal)
    :reader        script-channel-subscription-streamed-records
    :documentation "The last printed character offset of each open stream."))
  (:documentation "A client that prints live transcript records and waits for submissions."))

(-> world-client--next-submission (channel-subscription stream) (option string))
(defun world-client--next-submission (subscription stream)
  "Read a nonblank submission from STREAM. Read more lines while the text is incomplete Lisp."
  (loop for line = (read-line stream nil nil)
        while line
        unless (zerop (length (string-trim '(#\Space #\Tab #\Return) line)))
          do (let ((text (string-right-trim '(#\Return) line)))
                 (loop until (nth-value 1 (input-port-complete-type subscription text))
                     do (let ((next (read-line stream nil nil)))
                          (unless next (return))
                          (setf text (format nil "~A~%~A" text (string-right-trim '(#\Return) next)))))
               (return text))))

(-> world-client--script-stream-p (list) boolean)
(defun world-client--script-stream-p (record)
  "Return true if RECORD contains provisional assistant text."
  (and (eq (getf record :kind) ':message)
       (eq (getf (getf record :data) :role) ':assistant)
       (not (null (getf (getf record :data) :active-p)))))

(defmethod channel-subscription-prepare-attachment ((subscription script-channel-subscription) cut &key replay-p)
  "Seed the offsets of preexisting assistant streams without printing them."
  (declare (ignore replay-p))
  (unless (eq (getf cut :status) ':resumed)
    (with-lock-held ((script-channel-subscription-output-lock subscription))
      (let ((offsets (script-channel-subscription-streamed-records subscription)))
        (clrhash offsets)
        (dolist (record (getf (getf cut :snapshot) :streams))
          (when (world-client--script-stream-p record)
            (setf (gethash (getf record :id) offsets) (getf (getf record :data) :end)))))))
  nil)

(-> world-client--script-record (script-channel-subscription list &key (:printed integer)) null)
(defun world-client--script-record (subscription record &key (printed 0))
  "Print RECORD, skipping PRINTED leading characters of already displayed canonical text."
  (let* ((output  (script-channel-subscription-output subscription))
         (offsets (script-channel-subscription-streamed-records subscription))
         (data    (getf record :data))
         (text    (application-client-data-text data))
         (active  (world-client--script-stream-p record)))
    (case (getf record :kind)
      (:tool-call
       (fresh-line output)
       (format output "● ~A~%" (getf data :name)))
      ((:input :output)
       (when (stringp text)
         (let ((entry (terminal-channel-records-lisp-entry (make-instance 'transcript-presenter) record (sanitize-text text))))
           (when (or entry (eq (getf record :kind) ':output))
             (fresh-line output)
             (write-string (if entry (terminal--spans-text entry) text) output)
             (fresh-line output)))))
      ((:message :notice :compaction :tool-result)
       (unless (eq (getf data :role) ':user)
         (when (stringp text)
           (when (zerop printed) (fresh-line output))
           (write-string text output :start (min printed (length text)))
           (unless active (fresh-line output))))))
    (when active
      (setf (gethash (getf record :id) offsets) (getf data :end))))
  nil)

(-> world-client--script-replace (script-channel-subscription list) null)
(defun world-client--script-replace (subscription delta)
  "Apply a settlement DELTA without printing canonical copies of streamed text."
  (let* ((offsets (script-channel-subscription-streamed-records subscription))
         (records (getf delta :records))
         (printed (make-hash-table :test #'equal)))
    (dolist (stream (getf delta :streams))
      (loop with remaining = (gethash (getf stream :id) offsets 0)
            for id in (getf stream :records)
            for record = (find id records :key (lambda (item) (getf item :id)) :test #'equal)
            for data = (getf record :data)
            when (and (eq (getf record :kind) ':message) (eq (getf data :role) ':assistant))
              do (let* ((start (getf data :start 0))
                        (end   (getf data :end start)))
                   (setf (gethash id printed) (max 0 (- remaining start))
                         remaining (max 0 (- remaining end))))))
    (dolist (id (getf delta :remove-ids))
      (remhash id offsets))
    (dolist (record records)
      (world-client--script-record subscription record :printed (gethash (getf record :id) printed 0))))
  nil)

(defmethod channel-subscription-present-event ((subscription script-channel-subscription) event)
  "Print the new text from a live transcript event to the script output stream."
  (when (eq (getf (rest event) :topic) ':transcript)
    (let ((output (script-channel-subscription-output subscription))
          (data   (getf (rest event) :data)))
      (with-lock-held ((script-channel-subscription-output-lock subscription))
        (ecase (getf data :op)
          (:insert
           (dolist (record (getf data :records))
             (world-client--script-record subscription record)))
          (:replace
           (world-client--script-replace subscription data))
          (:append
           (let* ((id      (getf data :id))
                  (offsets (script-channel-subscription-streamed-records subscription))
                  (seen    (gethash id offsets)))
             (when seen
               (let* ((text   (getf data :text))
                      (offset (getf data :offset))
                      (end    (+ offset (length text))))
                 (when (> end seen)
                   (write-string text output :start (max 0 (- seen offset)))
                   (setf (gethash id offsets) end)))))))
        (force-output output))))
  nil)

(-> world-client-run-script
    (t &key (:input stream) (:output stream) (:directory (or null string pathname))
            (:conversation-id (option string)) (:permission-mode keyword) (:launch list) (:latest-p boolean))
    null)
(defun world-client-run-script
    (connection &key (input *standard-input*) (output *standard-output*) directory
                     conversation-id (permission-mode ':ask) launch latest-p)
  "Read submissions from INPUT and print live transcript output to OUTPUT."
  (multiple-value-bind (channel started-p incarnation)
      (world-client-open connection :directory       directory
                                    :channel         conversation-id
                                    :new-p           (and (null conversation-id) (not latest-p))
                                    :latest-p        latest-p
                                    :permission-mode permission-mode
                                    :launch          launch)
    (declare (ignore started-p))
    (let ((subscription (make-instance 'script-channel-subscription
                                       :connection connection
                                       :identifier channel
                                       :topics     '(:transcript :work-finished)
                                       :fields     (list :incarnation incarnation)
                                       :output     output)))
      (unwind-protect
           (progn
             (channel-subscription-attach subscription)
             (loop for text = (world-client--next-submission subscription input)
                   while text
                   do (with-lock-held ((script-channel-subscription-output-lock subscription))
                        (fresh-line output)
                        (format output "› ~A~%" text)
                        (force-output output))
                      (channel-subscription-await-submission subscription text)))
        (channel-subscription-close subscription))))
  nil)
