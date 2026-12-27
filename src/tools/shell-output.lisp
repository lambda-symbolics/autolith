(in-package #:autolith)

;;;; -- Retained Shell Results --

(defclass shell-command-tool-result (tool-result)
  ((details
    :initarg        :details
    :reader         tool-result-details
    :type           list
     :documentation "Portable execution metadata and bounded output samples."))
  (:documentation "A bounded shell preview with independently readable retained output."))

(-> shell-command-result
    (string list boolean &key (:code (option keyword)) (:denied-p boolean))
    shell-command-tool-result)
(defun shell-command-result (content details success-p &key code denied-p)
  "Return a bounded shell outcome without spilling command output to context storage."
  (make-instance 'shell-command-tool-result
                 :content    (bounded-string content :limit 8000)
                 :details    details
                 :error-code (or code
                                 (when (and (not success-p)
                                            (integerp (getf details :exit-code))
                                            (not (zerop (getf details :exit-code))))
                                   ':nonzero-exit))
                 :denied-p   denied-p
                 :success-p  success-p))

(-> shell-command-denial-result (list) tool-result)
(defun shell-command-denial-result (denial)
  "Return a command refusal with the source and reason from DENIAL when known."
  (let ((message (case (getf denial :denial-source)
                   (:classifier
                    (tool-classifier-denial-message denial))
                   (:user
                    "The user denied this command.")
                   (otherwise
                    "Command approval was not granted."))))
    (tool-failure message :denied-p t :details (list* :shell-command-denial message denial))))

(define-condition shell-command-error (tool-error)
  ((result
    :initarg       :result
    :reader        shell-command-error-result
    :type          tool-result
    :documentation "The original shell result, which includes the capture details if available."))
  (:documentation "A Lisp shell.run call returned a failed tool result."))

(-> shell-output-metadata (list) list)
(defun shell-output-metadata (details)
  "Return execution and capture metadata without the output samples."
  (loop for (key value) on details by (lambda (tail) (rest (rest tail)))
        append (list key
                     (if (eq key ':output-streams)
                         (loop for section in value
                               collect (loop for (field data) on section by (lambda (tail) (rest (rest tail)))
                                             unless (member field '(:head :tail))
                                               append (list field data)))
                         value))))

(-> shell-output-section-text (list) string)
(defun shell-output-section-text (section)
  "Join the retained head and tail of one output stream."
  (concatenate 'string (or (getf section :head) "") (or (getf section :tail) "")))

(-> shell-output--text (list) string)
(defun shell-output--text (sections)
  "Join captured streams in stdout, then stderr order."
  (with-output-to-string (output)
    (let ((newline-needed-p nil))
      (dolist (section sections)
        (let ((text (shell-output-section-text section)))
          (when (non-empty-string-p text)
            (when newline-needed-p
              (terpri output))
            (write-string text output)
            (setf newline-needed-p (char/= (char text (1- (length text))) #\Newline))))))))

(-> shell-output-captured-p (t) boolean)
(defun shell-output-captured-p (details)
  "Recognize shell execution details, including older captures without samples."
  (and (proper-list-p details) (evenp (length details))
       (not (null (get-properties details '(:output-streams :execution-status :exit-code))))))

(-> shell-output--capture-details
    ((option cl-exec-sandbox:sandbox-capture) keyword (integer 0)) list)
(defun shell-output--capture-details (capture stream budget)
  "Return the bounded samples of STREAM and the number of omitted bytes.
If CAPTURE is unavailable, return the stream name and an unavailability flag."
  (if capture
      (handler-case
          (multiple-value-bind (head tail omitted)
              (cl-exec-sandbox:sample-capture
               capture :head-bytes (floor budget 4) :tail-bytes (- budget (floor budget 4)))
              (list :stream        stream
                    :head          (cl-exec-sandbox:decode-capture-bytes head)
                    :tail          (cl-exec-sandbox:decode-capture-bytes tail)
                    :omitted-bytes omitted
                    :complete-p    (cl-exec-sandbox:sandbox-capture-complete-p capture)))
        (file-error ()
          (list :stream stream :unavailable-p t)))
      (list :stream stream :unavailable-p t)))

(-> shell-output--stream-details (cl-exec-sandbox:sandbox-result (integer 0)) list)
(defun shell-output--stream-details (result budget)
  "Sample the retained streams of RESULT. Reserve most of BUDGET for separate stderr."
  (let* ((output        (cl-exec-sandbox:sandbox-result-output-capture result))
         (error-output  (cl-exec-sandbox:sandbox-result-error-capture result))
         (budget        (min 6000 budget))
         (stdout-budget (if error-output (floor budget 3) budget)))
    (append
     (list (shell-output--capture-details output (if error-output ':stdout ':combined)
                                         stdout-budget))
     (when error-output
       (list (shell-output--capture-details error-output ':stderr (- budget stdout-budget)))))))

(-> workspace-tool-run-shell-command
    (string pathname
     &key (:policy t) (:output-limit (integer 0))
           (:environment list) (:context tool-context) (:merge-output-p boolean)
           (:cancel-function (option function)) (:result-function (option function)))
    tool-result)
(defun workspace-tool-run-shell-command
    (command directory
     &key policy output-limit environment context (merge-output-p t)
       cancel-function result-function)
  "Run one authorized command after allocating its private execution-owned capture.

Keep publication ownership through preview construction and native cleanup."
  (shell-log-call-with-publication (tool-context-configuration context)
   (lambda ()
    (let ((job      *tool-execution-current-job*)
          (artifact nil))
      (unwind-protect
           (progn
             (shell-log-allocate context :job job :merge-output-p merge-output-p
                                         :receive (lambda (allocated) (setf artifact allocated)))
             (let* ((diagnostic nil)
                    (result
                      (handler-case
                          (destructuring-bind (program &rest arguments)
                              (platform-shell-command-line *platform* command)
                            (run-sandboxed
                             program arguments
                             :policy policy :working-directory directory :environment environment
                             :merge-output-p     merge-output-p
                             :output-limit 0 :error-output-limit 0
                             :capture-directory  (shell-log-capture-directory artifact)
                             :retain-output-p    t
                             :capture-byte-limit (shell-log-capture-byte-limit artifact)
                             :cancel-function
                             (when (or job cancel-function)
                               (lambda ()
                                 (or (and job (job-cancellation-requested-p job))
                                     (and cancel-function (funcall cancel-function)))))
                             :capture-created-function
                             (lambda (capture-result)
                               (shell-log-record-capture artifact capture-result :closed-p nil))
                             :capture-function
                             (lambda (capture-result)
                               (handler-case
                                   (shell-log-record-capture artifact capture-result)
                                 (error (condition)
                                   (setf diagnostic
                                         (bounded-string (princ-to-string condition) :limit 500)))))))
                        (cl-exec-sandbox:sandbox-process-cleanup-error (condition)
                          (with-shell-log-lock ((shell-log-artifact-configuration artifact))
                            (setf (shell-log-artifact-native-owners artifact)
                                  (append (cl-exec-sandbox:sandbox-process-cleanup-error-cleanup-readers condition)
                                          (when (cl-exec-sandbox:sandbox-process-cleanup-error-cleanup-thread condition)
                                            (list (cl-exec-sandbox:sandbox-process-cleanup-error-cleanup-thread condition))))))
                          (unless job
                            (error condition))
                          (tool-execution-job-await-native-cleanup job condition)
                          (setf diagnostic (bounded-string (princ-to-string condition) :limit 500))
                          (or (cl-exec-sandbox:sandbox-execution-error-result condition)
                              (return-from workspace-tool-run-shell-command
                                 (tool-failure diagnostic :details (list :shell-invocation-diagnostic-p t)))))
                        (cl-exec-sandbox:sandbox-execution-error (condition)
                          (setf diagnostic (bounded-string (princ-to-string condition) :limit 500))
                          (or (cl-exec-sandbox:sandbox-execution-error-result condition)
                              (return-from workspace-tool-run-shell-command
                                 (tool-failure diagnostic :details (list :shell-invocation-diagnostic-p t))))))))
                (when result-function (funcall result-function result))
                (let ((sections (shell-output--stream-details result output-limit)))
                  (shell-command-result
                   (shell-output--text sections)
                   (list :exit-code          (sandbox-result-exit-code result)
                         :execution-status   (cl-exec-sandbox:sandbox-result-status result)
                         :timed-out-p        (sandbox-result-timed-out-p result)
                         :cancelled-p        (cl-exec-sandbox:sandbox-result-cancelled-p result)
                         :output-streams     sections
                         :shell-logs         (list (shell-log--public-metadata
                                                    (shell-log-artifact-metadata artifact)))
                         :capture-diagnostic diagnostic)
                   (and (null diagnostic)
                        (eql (sandbox-result-exit-code result) 0)
                        (eq (cl-exec-sandbox:sandbox-result-status result) ':exited))))))
        (when artifact
          ; mallet:suppress no-ignore-errors -- releasing the log must not mask the command result or failure
          (ignore-errors (shell-log-release-artifact artifact))))))))
