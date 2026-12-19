(in-package #:autolith)

;;;; -- Run Lifecycle and Consent Ownership --

(-> test-telemetry-terminal-outcomes () null)
(defun test-telemetry-terminal-outcomes ()
  "Classify every job state and boundary outcome with one outcome function."
  (dolist (case '((nil :error :internal "unfinished-run")
                  ((:state :running) :error :internal "unfinished-run")
                  ((:state :completed) :success nil nil)
                  ((:state :succeeded) :success nil nil)
                  ((:state :failed :request-count 1) :error :internal nil)
                  ((:state :failed :request-count 0) :error :internal nil)
                  ((:state :aborted) :cancelled :cancelled nil)
                  ((:state :cancelled) :cancelled :cancelled nil)
                  ((:state :failed :error-type :cancelled) :cancelled :cancelled nil)
                  ((:state :timed-out) :error :timeout nil)
                  ((:state :aborted :cancellation-reason :timeout) :error :timeout nil)
                  ((:state :failed :category :provider-failure) :error :provider nil)
                  ((:state :succeeded :published-p nil) :error :internal nil)
                  ((:state :succeeded :category :result-publication-failed) :error :internal nil)
                  ((:state :failed :category :artifact-failure) :error :internal nil)
                  ((:state :failed :error-type :authentication) :error :authentication nil)))
    (test-assert (equal (multiple-value-list (telemetry--terminal-outcome (first case))) (rest case))
                 (format nil "Terminal classification: ~S" (first case))))
  nil)

(-> test-telemetry-run-owner-token () null)
(defun test-telemetry-run-owner-token ()
  "Test that a borrowed run cannot finish and that a repeated finish is harmless."
  (test-telemetry--call
   (lambda (configuration)
     (let ((bodies
              (test-telemetry-hooks--capture
               configuration
               (lambda ()
                 (multiple-value-bind (run token) (telemetry--begin-run configuration)
                   (telemetry-finish-run run (list nil) '(:state :failed))
                   (test-assert (telemetry-run-active run) "A non-owner cannot close a borrowed root.")
                   (telemetry-finish-run run token '(:state :completed))
                   (telemetry-finish-run run token '(:state :failed))
                   (test-assert (not (telemetry-run-active run)) "Owner cleanup disposes the run."))))))
       (test-assert (= (length bodies) 1) "The owner flushes exactly one root.")
       (test-assert (equal "success" (test-telemetry--attribute
                                       (first (test-telemetry--select (first bodies) "autolith.run"))
                                       "autolith.run.outcome"))
                    "A repeated finish does not rewrite the result."))))
  nil)

(-> test-telemetry-run-unwind () null)
(defun test-telemetry-run-unwind ()
  "Non-local exits and errors close and flush their owner roots before propagating."
  (dolist (exit '(:throw :error))
    (test-telemetry--call
     (lambda (configuration)
       (let* ((bodies
                (test-telemetry-hooks--capture
                 configuration
                 (lambda ()
                   (catch 'leave
                     (handler-case
                         (telemetry-call-with-run
                          configuration
                          (lambda ()
                            (if (eq exit ':throw) (throw 'leave t) (error "Injected failure."))))
                       (error () nil))))))
              (root (first (test-telemetry--select (first bodies) "autolith.run"))))
         (test-assert (= (length bodies) 1) "An unwinding owner flushes once.")
         (test-assert (equal "error" (test-telemetry--attribute root "autolith.run.outcome")) "Unwinding is an error.")
         (test-assert (equal "internal" (test-telemetry--attribute root "error.type")) "Unclassified exits are internal.")
         (test-assert (equal (when (eq exit ':throw) "unfinished-run")
                             (test-telemetry--attribute root "autolith.run.error_code"))
                      "An unreported non-local exit has a dedicated code.")
         (test-assert (null (telemetry-controller-runs *telemetry-controller*)) "No root remains open.")))))
  nil)

(-> test-telemetry-finish-freezes-counters () null)
(defun test-telemetry-finish-freezes-counters ()
  "Completions during root upload cannot exceed the snapshotted counters."
  (test-telemetry--call
   (lambda (configuration)
     (let ((flush (symbol-function 'telemetry-flush)))
       (test-call-with-function-replacements
        (list (list 'telemetry-flush
                    (lambda (&optional (run *telemetry-run*))
                      (telemetry-note-model :run run :provider "local")
                      (telemetry-note-tool :run run :tool "shell.run" :outcome ':success)
                      (funcall flush run))))
        (lambda ()
          (let* ((bodies (test-telemetry-hooks--capture
                          configuration (lambda () (telemetry-call-with-run configuration (lambda () t)))))
                 (root   (first (test-telemetry--select (first bodies) "autolith.run"))))
            (test-assert (and (null (test-telemetry--select (first bodies) "chat"))
                              (null (test-telemetry--select (first bodies) "execute_tool"))
                              (equal (test-telemetry--attribute root "autolith.run.model_calls") "0")
                              (equal (test-telemetry--attribute root "autolith.run.tool_calls") "0"))
                         "Finalization freezes child admission and counters together.")))))))
  nil)

(-> test-telemetry-run-protocol-failure () null)
(defun test-telemetry-run-protocol-failure ()
  "Classify a real missing-call-identifier failure at the root boundary."
  (test-telemetry--call
   (lambda (configuration)
    (let* ((provider (make-instance
                      'scripted-provider :results
                      (list (agent-test-result
                             "invalid-call"
                             (list (agent-test-call :arguments "{\"value\":\"private-value\"}"))))))
           (agent    (agent-create :configuration configuration :provider provider
                                   :conversation (conversation-create configuration)
                                   :tool-registry (agent-test-registry) :worker ':unused))
           (caught   nil)
           (bodies   (test-telemetry-hooks--capture
                      configuration
                      (lambda ()
                        (handler-case (agent-run-user-turn agent "Exercise call identity.")
                          (agent-loop-error () (setf caught t))))))
           (span     (first (test-telemetry--select (first bodies) "invoke_agent"))))
       (test-assert (and caught
                         (equal (test-telemetry--attribute span "autolith.run.outcome") "error")
                         (equal (test-telemetry--attribute span "error.type") "protocol"))
                    "A failed agent protocol invariant exports its root category.")
       (test-telemetry--collector-fixture "native-run-protocol.json" (json-decode (first bodies))))))
  nil)

(-> test-telemetry-job-cancellation-hooks () null)
(defun test-telemetry-job-cancellation-hooks ()
  "Preserve typed job timeout and cancellation at the root boundary."
  (test-telemetry--call
   (lambda (configuration)
     (dolist (case '((:timeout "timeout" "error") (:cancelled "cancelled" "cancelled")))
       (let* ((caught nil)
              (bodies (test-telemetry-hooks--capture
                       configuration
                       (lambda ()
                         (handler-case
                             (telemetry-call-with-run
                              configuration
                              (lambda ()
                                (telemetry--provider-attempt
                                 (test-codex-provider-create configuration nil)
                                 (lambda ()
                                   (error 'job-aborted :reason    (first case)
                                                      :identifier "PRIVATE-JOB-ID"
                                                      :message    "PRIVATE-CANCELLATION-REPORT")))))
                           (job-aborted () (setf caught t))))))
              (span   (first (test-telemetry--select (first bodies) "autolith.run")))
              (model  (first (test-telemetry--select (first bodies) "chat"))))
         (test-assert
          (and caught
               (equal (test-telemetry--attribute span "error.type") (second case))
               (equal (test-telemetry--attribute span "autolith.run.outcome") (third case)))
          "Job cancellation retains its bounded category and terminal outcome.")
         (test-assert
          (and (equal (test-telemetry--attribute model "error.type") (second case))
               (equal (test-telemetry--attribute model "autolith.model.outcome") (third case)))
          "Interrupted model attempts preserve the same cancellation category.")
         (test-assert (not (search "PRIVATE-" (first bodies)))
                      "Cancellation reports and job identifiers stay private.")))))
  nil)

(-> test-telemetry-configuration-owner-hook () null)
(defun test-telemetry-configuration-owner-hook ()
  "Replacing the owning application's configuration invalidates old runs and consent."
  (test-telemetry--call
   (lambda (configuration)
     (let* ((application (make-instance 'application :configuration configuration))
            (replacement (configuration-copy configuration :telemetry-enabled-p nil))
            (stale-copy  nil))
       (test-telemetry-hooks--capture
        configuration
        (lambda ()
          (setf stale-copy (configuration-copy configuration))
          (telemetry-call-with-run
           configuration
           (lambda ()
             (let ((old-run *telemetry-run*))
               (test-assert (eq (setf (application-configuration application) replacement) replacement)
                            "The configuration setter preserves its value.")
               (test-assert (eq (telemetry-controller-owner *telemetry-controller*) replacement)
                            "The replacement is the process consent authority.")
               (test-assert (not (telemetry--live-p old-run)) "Owner replacement invalidates in-flight old runs.")
               (telemetry-note-model :run old-run :provider "local"))))))
       (test-assert (null (telemetry-controller-queue *telemetry-controller*)) "Retired owners cannot queue spans.")
       (telemetry-call-with-run
        stale-copy
        (lambda () (test-assert (null *telemetry-run*) "A stale enabled copy cannot re-enable replacement consent.")))
       (test-assert (not (telemetry-controller-enabled *telemetry-controller*)) "The new default-off owner is authoritative."))))
  nil)

(-> test-telemetry-secondary-root-settings () null)
(defun test-telemetry-secondary-root-settings ()
  "Test that ACP and terminal users see and change consent for the whole process."
  (test-telemetry--call
   (lambda (configuration)
     (telemetry-attach configuration)
     (let* ((secondary   (configuration-copy configuration))
            (application (make-instance 'application :configuration secondary)))
       (telemetry-attach secondary)
       (application-apply-setting application :telemetry-enabled-p t)
       (test-assert (eq (config :telemetry-enabled-p configuration) t)
                    "A deliberate secondary-root consent write changes the owner.")
       (test-assert (null (config :telemetry-enabled-p secondary))
                    "A copied snapshot is not the consent authority.")
       (let* ((name    ':telemetry-enabled-p)
              (setting (find-setting name))
              (item    (find "telemetry-enabled-p" (getf (application-client-settings application) :items)
                             :key (lambda (row) (getf row :name)) :test #'equal))
              (picker  (find "telemetry-enabled-p" (application--setting-items application)
                             :key (lambda (row) (getf row :value)) :test #'equal)))
         (test-assert (and (eq (getf item :value) t)
                           (equal (getf item :source)
                                  (string-downcase (configuration-setting-source configuration name))))
                      "The ACP setting contains the process consent and its source.")
         (test-assert (equal (getf picker :detail) (setting-render-value setting t))
                      "The terminal picker shows consent for the whole process.")
         (test-assert
          (equalp (application--setting-value-document application name)
                  (application--setting-value-document
                   (make-instance 'application :configuration configuration) name))
          "Terminal echoes the same effective value from either root."))
       (telemetry-call-with-run
        secondary
        (lambda ()
          (test-assert *telemetry-run* "An attached root uses current process consent.")
          (application-apply-setting application :telemetry-enabled-p nil)
          (test-assert (not (telemetry--live-p *telemetry-run*))
                       "Interactive revocation invalidates the in-flight root."))))))
  nil)
