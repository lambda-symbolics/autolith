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

(-> shell-command-denial-result () tool-result)
(defun shell-command-denial-result ()
  "Retain the exact generic refusal so presentation can distinguish added diagnostics."
  (let ((message "The user denied this command."))
    (tool-failure message :denied-p t :details (list :shell-command-denial message))))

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

(-> shell-output--drain-pipe
    (integer stream cl-exec-sandbox:sandbox-capture &key (:buffer (simple-array (unsigned-byte 8) (*)))
                                                       (:limit (integer 1))) (option integer))
(defun shell-output--drain-pipe (descriptor stream capture &key buffer limit)
  "Drain one available chunk into STREAM. Count bytes beyond LIMIT without storing them."
  (let ((count (platform-read-pipe *platform* descriptor buffer)))
    (when count
      (let ((keep (min count (- limit (cl-exec-sandbox:sandbox-capture-byte-count capture)))))
        (incf (cl-exec-sandbox:sandbox-capture-observed-byte-count capture) count)
        (when (plusp keep)
          (write-sequence buffer stream :end keep)
          (incf (cl-exec-sandbox:sandbox-capture-byte-count capture) keep))
        (when (< keep count)
          (setf (cl-exec-sandbox:sandbox-capture-truncated-p capture) t
                (cl-exec-sandbox:sandbox-capture-status capture) ':limit))))
    count))

(-> shell-output--broker-command
    (tool-context t string &key (:artifact shell-log-artifact) (:merge-output-p boolean)
                               (:cancel-function (option function))) cl-exec-sandbox:sandbox-result)
(defun shell-output--broker-command (context broker command &key artifact merge-output-p cancel-function)
  "Drain both child pipes directly into bounded Guest logs while polling the broker for exit."
  (let* ((channel   (conversation-identifier (tool-context-conversation context)))
         (directory (shell-log-capture-directory artifact))
         (limit     (shell-log-capture-byte-limit artifact))
         (buffer    (make-array 65536 :element-type '(unsigned-byte 8)))
         (streams   nil)
         (pipes     nil)
         (handle    nil)
         (status    nil)
         (cancelled-p nil))
    (flet ((capture (name)
             (let* ((path   (merge-pathnames name directory))
                    (stream (cl:open path :direction ':output :if-exists ':error :if-does-not-exist ':create
                                          :element-type '(unsigned-byte 8))))
               (push stream streams)
               (make-instance 'cl-exec-sandbox:sandbox-capture :path path :retained-p t))))
      (unwind-protect
           (let* ((output (capture "stdout"))
                  (stdout (first streams))
                  (errors (unless merge-output-p (capture "stderr")))
                  (stderr (first streams)))
             (flet ((result ()
                      (make-instance 'cl-exec-sandbox:sandbox-result
                                     :status (cond
                                               (cancelled-p ':cancelled)
                                               (status ':exited)
                                               (t ':interrupted))
                                     :exit-code status :timed-out-p nil :cancelled-p cancelled-p
                                     :output-capture output :error-capture errors)))
               (shell-log-record-capture artifact (result) :closed-p nil)
               (destructuring-bind (program &rest arguments)
                   (platform-shell-command-line
                    *platform* (if merge-output-p (format nil "exec 2>&1~%~A" command) command))
                 (multiple-value-setq (handle pipes)
                   (authority-broker-spawn-command broker channel program arguments)))
               (platform-close-fd *platform* (pop pipes))
               (let ((out      (first pipes))
                     (err      (second pipes))
                     (poll     0)
                     (deadline nil))
                 (loop for now = (get-internal-real-time)
                       until (and status (null out) (null err))
                       do (when (and deadline (> now deadline))
                            (error 'tool-error :tool-name "shell.run"
                                               :message "Child output pipes are still open after broker cleanup."))
                          (when (and (null status) (>= now poll))
                            (setf cancelled-p (and cancel-function (funcall cancel-function))
                                  status      (if cancelled-p
                                                  (authority-broker-cancel-process broker handle)
                                                  (authority-broker-wait-process broker handle :no-hang-p t))
                                  poll        (+ now (ceiling internal-time-units-per-second 50)))
                            ;; Bound the final drain if a descendant retained a pipe.
                            (when status
                              (setf deadline (+ (get-internal-real-time) (* 5 internal-time-units-per-second)))))
                          (let ((written (and out (shell-output--drain-pipe out stdout output
                                                                          :buffer buffer :limit limit)))
                                (errors-written (and err (shell-output--drain-pipe err stderr (or errors output)
                                                                                  :buffer buffer :limit limit))))
                            (when (eql written 0) (setf out nil))
                            (when (eql errors-written 0) (setf err nil))
                            (unless (or written errors-written) (sleep 0.005)))))
               (loop while streams do (close (pop streams)))
               (dolist (item (remove nil (list output errors)))
                 (unless (cl-exec-sandbox:sandbox-capture-truncated-p item)
                   (setf (cl-exec-sandbox:sandbox-capture-complete-p item) (not cancelled-p)
                         (cl-exec-sandbox:sandbox-capture-status item) (if cancelled-p ':cancelled ':complete))))
               (let ((finished (result)))
                 (shell-log-record-capture artifact finished)
                 finished)))
        (unwind-protect
             (when (and handle (null status))
               (authority-broker-cancel-process broker handle))
          (broker-process--close-pipes streams pipes))))))

(-> workspace-tool-run-shell-command
    (string pathname
     &key (:policy t) (:broker t) (:output-limit (integer 0))
           (:environment list) (:context tool-context) (:merge-output-p boolean)
           (:cancel-function (option function)) (:result-function (option function)))
    tool-result)
(defun workspace-tool-run-shell-command
    (command directory
     &key policy broker output-limit environment context (merge-output-p t)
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
                    (cancel (when (or job cancel-function)
                              (lambda ()
                                (or (and job (job-cancellation-requested-p job))
                                    (and cancel-function (funcall cancel-function))))))
                    (result
                      (handler-case
                          (if broker
                              (shell-output--broker-command context broker command :artifact artifact
                                                                                  :merge-output-p merge-output-p
                                                                                  :cancel-function cancel)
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
                                 :cancel-function    cancel
                                 :capture-created-function
                                 (lambda (capture-result)
                                   (shell-log-record-capture artifact capture-result :closed-p nil))
                                 :capture-function
                                 (lambda (capture-result)
                                   (handler-case
                                       (shell-log-record-capture artifact capture-result)
                                     (error (condition)
                                       (setf diagnostic
                                             (bounded-string (princ-to-string condition) :limit 500))))))))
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
