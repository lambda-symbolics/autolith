(in-package #:autolith)

;;;; -- One-shot Assignments --

(defclass run-job-subscription (channel-subscription)
  ((running-p
    :initform      nil
    :accessor      run-job-subscription-running-p
    :type          boolean
    :documentation "True between the start and completion of the submitted prompt.")
   (answer
    :initform      nil
    :accessor      run-job-subscription-answer
    :type          (option string)
    :documentation "The last committed assistant message in the current turn."))
  (:documentation "A noninteractive client for one prompt and its automatic continuations."))

(defmethod channel-subscription-present-event ((client run-job-subscription) event)
  "Collect the answer only while this prompt owns the channel turn."
  ;; Assistant records belong to the channel. The work events carry the operation ID.
  (let* ((fields (rest event))
         (topic  (getf fields :topic)))
    (case topic
      ((:work-started :work-finished)
       (with-lock-held ((channel-subscription-lock client))
         (when-let ((operation (channel-subscription-operation-id client)))
           (when (equal operation (getf fields :operation-id))
             (setf (run-job-subscription-running-p client) (eq topic ':work-started))))))
      (:transcript
       (when (run-job-subscription-running-p client)
         (dolist (record (getf (getf fields :data) :records))
           (when (eq (first (getf record :id)) ':durable)
             (run-job/record client record)))))))
  nil)

(-> run-job/record (run-job-subscription list) null)
(defun run-job/record (client record)
  "Keep a committed reply to CLIENT. Discard progress before a tool call or another turn."
  (let ((kind (getf record :kind))
        (data (getf record :data)))
    (cond
      ((and (eq kind ':message) (eq (getf data :role) ':assistant))
       (setf (run-job-subscription-answer client) (application-client-data-text data)))
      ((or (eq kind ':tool-call) (and (eq kind ':notice) (equal (getf data :name) "continuation")))
       (setf (run-job-subscription-answer client) nil))))
  nil)

(-> run-job-prompt (clingon:command) string)
(defun run-job-prompt (command)
  "Read one assignment from COMMAND or redirected standard input. Quote local Lisp prefixes as prose."
  (let ((text (if (command-arguments command)
                  (main/single-selection command "prompt")
                  (unless (main/interactive-input-p)
                    (uiop:slurp-stream-string *standard-input*)))))
    (unless (non-empty-string-p text)
      (error 'configuration-error :message "Pass a prompt to run-job or pipe one to standard input."))
    (if (or (input-lisp-p text) (input-async-lisp-p text))
        (concatenate 'string " " text)
        text)))

(-> run-job-submit (world-mux-connection &key (:channel string) (:incarnation string) (:text string)) integer)
(defun run-job-submit (connection &key channel incarnation text)
  "Submit TEXT to the new CHANNEL on CONNECTION. Print the answer or a diagnostic and return the exit status."
  (let ((client (make-instance 'run-job-subscription
                               :connection connection
                               :identifier channel
                               :topics     '(:work-started :transcript :work-finished)
                               :fields     (list :incarnation incarnation))))
    (channel-subscription-attach client)
    ;; Use the same completion boundary as editor prompts. On interrupt the caller
    ;; closes the dedicated connection without unsubscribing so the server cancels the work.
    (let* ((completion (channel-subscription-await-operation
                        client ':submit :fields   (list :text text :source ':acp :cancel-on-disconnect-p t)
                                        :prompt-p t))
           (outcome    (getf completion :outcome))
           (answer     (run-job-subscription-answer client)))
      (channel-subscription-close client)
      (cond
        ((and (eq outcome ':done) (non-empty-string-p answer))
         (write-string answer)
         (fresh-line)
         0)
        (t
         (format *error-output* "run-job: ~A See channel ~A.~%"
                 (case outcome
                   (:cancelled
                    "The job was cancelled.")
                   (:done
                    "The job ended without an answer.")
                   (otherwise
                    "The job failed."))
                 channel)
         (if (eq outcome ':cancelled) 130 1))))))
