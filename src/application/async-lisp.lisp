(in-package #:autolith)

;;;; -- Asynchronous Active-image Lisp --

(defclass application-async-lisp-result (tool-result)
  ((evaluation :initarg       :evaluation
               :reader        application-async-lisp-result-evaluation
               :type          application-lisp-evaluation
               :documentation "The outcome of the completed evaluation."))
  (:documentation "An asynchronous Lisp outcome with the evaluation for local presentation."))

(-> application-async-lisp--present (application conversation &key (:kind keyword) (:data list)) null)
(defun application-async-lisp--present (application conversation &key kind data)
  "Publish a local record of KIND with DATA only while APPLICATION is displaying its originating CONVERSATION."
  (with-lock-held ((application-task-presentation-lock application))
    (when (eq conversation (application-conversation application))
      (application-transcript-local application :kind kind :data data)))
  nil)

(-> application-async-lisp--evaluate
    (application string application-async-lisp-output-stream) tool-result)
(defun application-async-lisp--evaluate (application source output)
  "Evaluate one SOURCE form with captured streams and noninteractive recovery."
  (let* ((input                                               (make-string-input-stream ""))
         (terminal                                            (make-two-way-stream input output))
         (*standard-input*                                    input)
         (*standard-output*                                   output)
         (*error-output*                                      output)
         (*trace-output*                                      output)
         (*terminal-io*                                       terminal)
         (*query-io*                                          terminal)
         (*debug-io*                                          terminal)
         (*package*                                           (find-package '#:autolith))
         (*application-operation-application*                 application)
         (*application-local-user-evaluation-p*               t)
         (*application-command-interactive-p*                 nil)
         (*application-user-operation-recording-suppressed-p* t)
         (*application-lisp-tool-results*                     (make-hash-table :test #'eq)))
    (multiple-value-bind (values status condition restart-names selected-restart)
        (application-lisp-call-with-debugger
         (lambda ()
           (application-operation-install-bindings application)
           ;; Render while the capture bindings still cover user PRINT-OBJECT methods.
           (application-lisp--render-values
            (multiple-value-list (eval (self-read-form source))) application))
         :source source :operation-kind ':lisp :retry-p nil)
      (declare (ignore restart-names selected-restart))
      (let ((evaluation
              (application-lisp-evaluation-create
               :status status :values (first values) :value-kinds (second values)
               :condition condition)))
        (make-instance 'application-async-lisp-result
                       :content    (tool-result-content
                                    (tool-success (application-lisp-evaluation-text evaluation)))
                       :evaluation evaluation
                       :success-p  (eq status ':ok))))))

(-> application-async-lisp--finish
    (&key (:application application) (:conversation conversation)
          (:source string) (:submission-identifier string)
          (:output application-async-lisp-output-stream)
          (:job tool-execution-job) (:state keyword) (:result t)
          (:report (option string)))
    (values list (option string) keyword))
(defun application-async-lisp--finish
    (&key application conversation source submission-identifier output job state result report)
  "Retain JOB's terminal outcome even if presentation fails or its session changed."
  (multiple-value-bind (record final-report final-state)
      (tool-execution-job--terminal-record job :state  state
                                               :result result
                                               :report report)
    (let* ((captured (application-async-lisp-output-text output))
           (outcome  (getf record :content))
           (content
             (format nil "Async Lisp ~A (~(~A~))~%~@[output:~%~A~%~]~A"
                     (session-job-identifier job) final-state
                     (and (plusp (length captured)) captured) outcome)))
      (setf (getf record :content) content)
      (handler-case
          (conversation-append-async-lisp-event
           conversation source content :submission-identifier submission-identifier)
        (error (condition)
          (setf final-report
                (format nil "Async Lisp result could not be saved: ~A" condition)
                final-state ':failed
                (getf record :status) ':failed
                (getf record :content) (format nil "~A~%~A" content final-report))))
      (handler-case
          (progn
            (application-async-lisp-output-flush output)
            (application-async-lisp--present
             application conversation
             :kind ':output
             :data (append
                    (application-transcript--text ':plain (or final-report outcome)
                                                  :name   "async-result"
                                                  :job-id (session-job-identifier job)
                                                  :state  final-state)
                    (let ((evaluation (and (not final-report)
                                           (typep result 'application-async-lisp-result)
                                           (application-async-lisp-result-evaluation result))))
                      (when (and evaluation (string= outcome (application-lisp-evaluation-text evaluation)))
                        (list :status      (application-lisp-evaluation-status evaluation)
                              :values      (application-lisp-evaluation-values evaluation)
                              :value-kinds (application-lisp-evaluation-value-kinds evaluation)
                              :condition   (application-lisp-evaluation-condition evaluation)))))))
        (error (condition)
          (setf final-report
                (format nil "~@[~A; ~]Async Lisp presentation failed: ~A"
                        final-report condition))))
      (values record final-report final-state))))

(-> application-run-async-lisp-input (application string) keyword)
(defun application-run-async-lisp-input (application source)
  "Submit ? SOURCE for nonblocking evaluation in the active image.

Persist the submission before starting it. Capture its conversation and identifier
so completion enters the originating session even after a session switch."
  (let* ((prefix       (input-async-lisp-prefix-length source))
         (conversation (application-conversation application))
         (orchestrator (application--task-orchestrator application))
         (form-source  (and prefix (subseq source prefix))))
    (unless (and prefix orchestrator)
      (error 'configuration-error
             :message "Async Lisp requires a ? whitespace prefix and a session job runtime."))
    (let* ((submission-identifier
             (conversation-append-async-lisp-event conversation source nil))
           (output
             (application-async-lisp-output-stream-create
              :output-function
              (lambda (text)
                (application-async-lisp--present
                 application conversation
                 :kind ':output
                 :data (application-transcript--text ':plain text :name "stdout" :submission-id submission-identifier))))))
      (application-async-lisp--present
       application conversation
       :kind ':input :data (application-transcript--text ':lisp form-source :async-p t))
      (let ((job
              (handler-case
                  (task-orchestrator-start-execution-job
                   orchestrator (application-agent application)
                   :tool-name "async-lisp" :summary source :detached-p t
                   :operation-function
                   (lambda ()
                     (application-async-lisp--evaluate application form-source output))
                   :terminal-result-function
                   (lambda (job state result report)
                     (application-async-lisp--finish
                      :application application :conversation conversation
                      :source source :submission-identifier submission-identifier
                      :output output :job job :state state :result result :report report)))
                (error (condition)
                  (let ((message (format nil "Async Lisp could not start: ~A" condition)))
                    (conversation-append-async-lisp-event
                     conversation source message :submission-identifier submission-identifier)
                    (application-async-lisp--present
                     application conversation
                     :kind ':notice :data (document-line message :level ':error))
                    (return-from application-run-async-lisp-input ':failed))))))
        (application-async-lisp--present
         application conversation
         :kind ':output
         :data (application-lisp--handoff-data
                (application-lisp--handoff
                 "async-lisp" (session-job-handoff-form job (application-agent application) ':requested)))))
      ':continue)))
