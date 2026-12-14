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
  "A borrowed run cannot finish; late reports and repeated finishes are harmless."
  (test-telemetry--call
   (lambda (configuration)
     (let ((bodies
              (test-telemetry-hooks--capture
               configuration
               (lambda ()
                 (multiple-value-bind (run token) (telemetry--begin-run configuration)
                   (telemetry-report-terminal run '(:state :completed))
                   (telemetry-finish-run run (list nil) '(:state :failed))
                   (test-assert (telemetry-run-active run) "A non-owner cannot close a borrowed root.")
                   (telemetry-finish-run run token)
                   (telemetry-report-terminal run '(:state :failed))
                   (telemetry-finish-run run token '(:state :failed))
                   (test-assert (not (telemetry-run-active run)) "Owner cleanup disposes the run."))))))
       (test-assert (= (length bodies) 1) "The owner flushes exactly one root.")
       (test-assert (equal "success" (test-telemetry--attribute
                                       (first (test-telemetry-hooks--kind (first bodies) "run"))
                                       "autolith.run.outcome"))
                    "Late reports do not rewrite the result."))))
  nil)

(-> test-telemetry-hooks--contended-report
    (terminal-ui stream function &key (:main-thread-p boolean)) null)
(defun test-telemetry-hooks--contended-report (ui output report &key main-thread-p)
  "Call REPORT while a different thread owns UI; all barriers have deadlines."
  (let ((ready   (bt:make-semaphore))
        (release (bt:make-semaphore))
        (done    (bt:make-semaphore))
        (thread  nil)
        (failure nil))
    (flet ((wait-for (semaphore)
             (unless (bt:wait-on-semaphore semaphore :timeout 4)
               (error "Timed out at telemetry presentation barrier."))))
      (unwind-protect
           (flet ((start-worker ()
                    (setf thread
                          (make-thread
                           (lambda ()
                             (let ((*error-output*    output)
                                   (*standard-output* output)
                                   (*trace-output*    output))
                               (unwind-protect
                                    (handler-case
                                        (if main-thread-p
                                            (with-terminal-ui-locked (ui)
                                              (bt:signal-semaphore ready)
                                              (wait-for release))
                                            (funcall report))
                                      (error (condition) (setf failure condition)))
                                 (bt:signal-semaphore done))))
                           :name "Telemetry presentation peer"))))
             (if main-thread-p
                 (progn
                   (start-worker)
                   (wait-for ready)
                   (let ((*error-output* output)) (funcall report)))
                 (with-terminal-ui-locked (ui)
                   (start-worker)
                   (wait-for done)
                   (bt:signal-semaphore done))))
        (bt:signal-semaphore release)
        (when thread
          (wait-for done)
          (join-thread thread)))
      (when failure (error failure))))
  nil)

(-> test-telemetry-late-report-presentation () null)
(defun test-telemetry-late-report-presentation ()
  "Ignored reports cannot bypass an active prompt, including a contended UI lock."
  (dolist (fullscreen-p '(nil t))
    (dolist (main-thread-p '(nil t))
      (test-telemetry--call
       (lambda (configuration)
         (let* ((output   (make-string-output-stream))
                (terminal (make-instance 'shared-output-terminal :output output :columns 80 :rows 24))
                (ui       (terminal-ui-create :terminal terminal :fullscreen-p fullscreen-p)))
           (unwind-protect
                (let ((bodies
                        (test-telemetry-hooks--capture
                         configuration
                         (lambda ()
                           (terminal-ui-start ui)
                           (terminal-ui-set-input ui "editable draft")
                           (terminal-ui-open-prompt-block ui)
                           (test-assert (if fullscreen-p
                                            (fullscreen-terminal-ui-active-p ui)
                                            (eq (terminal-ui-prompt-marker-state ui) ':input))
                                        "The actual prompt is active before reporting.")
                           (test-assert (plusp (length (get-output-stream-string output)))
                                        "Actual renderer writes reach the shared sink.")
                           (multiple-value-bind (run token) (telemetry--begin-run configuration)
                             (let ((*error-output* output))
                               (telemetry-report-terminal run '(:state :failed :error-type :provider)))
                             (test-assert (equal '(:error :provider nil) (telemetry-run-borrower-outcome run))
                                          "Live borrower reports update fallback.")
                             (telemetry-finish-run run (list nil) '(:state :failed))
                             (test-assert (telemetry-run-active run) "A borrower cannot finish the owner.")
                             (telemetry-finish-run run token '(:state :completed))
                             (test-telemetry-hooks--contended-report
                              ui output
                              (lambda ()
                                (let ((*telemetry-run* run))
                                  (telemetry-call-with-run
                                   configuration
                                   (lambda ()
                                     (test-assert (eq *telemetry-run* run) "Late work borrows the same run.")
                                     (telemetry-report-terminal *telemetry-run* '(:state :timed-out))))))
                              :main-thread-p main-thread-p)
                             (test-assert (zerop (length (get-output-stream-string output)))
                                          "No direct writes bypass the active presentation owner.")
                             (test-assert (equal '(:error :provider nil) (telemetry-run-borrower-outcome run))
                                          "A stronger late failure is ignored.")
                             (telemetry-finish-run run token '(:state :failed))
                             (multiple-value-bind (action payload) (terminal-ui-process-event ui :submit)
                               (test-assert (and (eq action ':submit) (equal payload "editable draft"))
                                            "The editable draft submits through the real input boundary.")))))))
                  (test-assert (= 1 (length bodies)) "The owner publishes one root despite repeated finish.")
                  (test-assert (equal "success" (test-telemetry--attribute
                                                 (first (test-telemetry-hooks--kind (first bodies) "run"))
                                                 "autolith.run.outcome"))
                               "Ignored late failures cannot rewrite owner success."))
             (terminal-ui-stop ui)))))))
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
                            (telemetry-report-terminal *telemetry-run* '(:state :completed))
                            (if (eq exit ':throw) (throw 'leave t) (error "Injected failure."))))
                       (error () nil))))))
              (root (first (test-telemetry-hooks--kind (first bodies) "run"))))
         (test-assert (= (length bodies) 1) "An unwinding owner flushes once.")
         (test-assert (equal "error" (test-telemetry--attribute root "autolith.run.outcome")) "Unwinding is an error.")
         (test-assert (equal "internal" (test-telemetry--attribute root "error.type")) "Unclassified exits are internal.")
         (test-assert (equal (when (eq exit ':throw) "unfinished-run")
                             (test-telemetry--attribute root "autolith.run.error_code"))
                      "An unreported non-local exit has a dedicated code.")
         (test-assert (null (telemetry-controller-runs *telemetry-controller*)) "No root remains open.")))))
  nil)

(-> test-telemetry-borrower-outcomes () null)
(defun test-telemetry-borrower-outcomes ()
  "Borrower ordering is stable and a successful owner can handle child failures."
  (dolist (reports '(((:state :failed :error-type :provider) (:state :cancelled) (:state :completed))
                     ((:state :completed) (:state :cancelled) (:state :failed :error-type :provider))
                     ((:state :failed :error-type :internal) (:state :failed :error-type :provider))
                     ((:state :failed :error-type :provider) (:state :failed :error-type :internal))))
    (dolist (owner-result-p '(nil t))
      (test-telemetry--call
       (lambda (configuration)
         (let* ((bodies
                  (test-telemetry-hooks--capture
                   configuration
                   (lambda ()
                     (flet ((report ()
                              (dolist (terminal reports)
                                (telemetry-report-terminal *telemetry-run* terminal))))
                       (if owner-result-p
                           (telemetry-call-with-run configuration #'report)
                           (multiple-value-bind (*telemetry-run* token) (telemetry--begin-run configuration)
                             (report)
                             (telemetry-finish-run *telemetry-run* token)))))))
                (root (first (test-telemetry-hooks--kind (first bodies) "run"))))
           (test-assert (equal (test-telemetry--attribute root "autolith.run.outcome")
                               (if owner-result-p "success" "error"))
                        "Owner success overrides children; otherwise the worst borrower wins.")
           (test-assert (equal (test-telemetry--attribute root "error.type")
                               (unless owner-result-p "provider"))
                        "Equal outcomes select the same error type in either order."))))))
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
                 (root   (first (test-telemetry-hooks--kind (first bodies) "run"))))
            (test-assert (and (null (test-telemetry-hooks--kind (first bodies) "model"))
                              (null (test-telemetry-hooks--kind (first bodies) "tool"))
                              (equal (test-telemetry--attribute root "autolith.run.model_calls") "0")
                              (equal (test-telemetry--attribute root "autolith.run.tool_calls") "0"))
                         "Finalization freezes child admission and counters together.")))))))
  nil)

(-> test-telemetry-shell-context-isolation () null)
(defun test-telemetry-shell-context-isolation ()
  "Full-access shell.run inherits no context after startup consumes it."
  (with-test-fixture (':posix-shell "ordinary child trace isolation")
    (test-telemetry--call
     (lambda (configuration)
       (with-test-environment (("AUTOLITH_TRACEPARENT" "00-11111111111111111111111111111111-2222222222222222-01")
                               ("AUTOLITH_RUN_ATTEMPT" "2"))
         (let* ((*telemetry-launch-context*   (telemetry--consume-launch-context))
                (*telemetry-launch-claimed-p* nil)
                (registry                     (make-default-tool-registry))
                (context                      (shell-output-tests--context configuration registry))
                (tool                         (tool-registry-find registry "shell" "run"))
                (result                       (tool-execute
                                               tool context
                                               (json-object "command"
                                                            "test -z \"${AUTOLITH_TRACEPARENT+x}\" && test -z \"${AUTOLITH_RUN_ATTEMPT+x}\""))))
           (unwind-protect
                (progn
                  (test-assert (tool-result-success-p result) "An ordinary full-access shell inherits neither variable.")
                  (platform-setenv "AUTOLITH_TRACEPARENT" "changed-after-startup")
                  (let* ((bodies (test-telemetry-hooks--capture
                                  configuration
                                  (lambda ()
                                    (multiple-value-bind (run token) (telemetry--begin-run configuration :launcher-p t)
                                      (telemetry-finish-run run token '(:state :completed))))))
                         (root   (first (test-telemetry-hooks--kind (first bodies) "run"))))
                    (test-assert (and (equal (json-get root "traceId") "11111111111111111111111111111111")
                                      (equal (test-telemetry--attribute root "autolith.run.attempt") "2"))
                                 "Run creation uses the startup snapshot rather than rereading the environment.")))
             (tool-registry-close-runtime-state registry)))))))
  nil)

(-> test-telemetry-launch-context-validation () null)
(defun test-telemetry-launch-context-validation ()
  "Strictly validate external context and bounded decimal attempts without crashing."
  (let ((valid "00-11111111111111111111111111111111-2222222222222222-01"))
    (flet ((check-context (context)
             "Check one trace context the host environment can represent."
             (test-telemetry--call
              (lambda (configuration)
                (with-test-environment (("AUTOLITH_TRACEPARENT" context))
                  (let* ((diagnostics                  (make-string-output-stream))
                         (*error-output*               diagnostics)
                         (*telemetry-launch-context*   (telemetry--consume-launch-context))
                         (*telemetry-launch-claimed-p* nil)
                         (bodies                       (test-telemetry-hooks--capture
                                                        configuration
                                                        (lambda ()
                                                          (multiple-value-bind (run token) (telemetry--begin-run configuration :launcher-p t)
                                                            (telemetry-finish-run run token '(:state :completed))))))
                         (root                         (first (test-telemetry-hooks--kind (first bodies) "run")))
                         (trace                        (json-get root "traceId")))
                    (test-assert (if (equal context valid) (equal trace (subseq valid 3 35))
                                     (not (equal trace (subseq valid 3 35))))
                                 "Only strict version 00 context is adopted.")
                    (test-assert (eq (not (null (search "WARNING" (get-output-stream-string diagnostics))))
                                     (and context (not (equal context valid)) t))
                                 "Malformed supplied context warns without its contents.")))))))
      (dolist (context (list valid nil "" "00-bad" (concatenate 'string valid "-extra")
                            "01-11111111111111111111111111111111-2222222222222222-01"
                            "00-00000000000000000000000000000000-2222222222222222-01"
                            "00-11111111111111111111111111111111-0000000000000000-01"
                            "00-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA-2222222222222222-01"
                            "00-11111111111111111111111111111111-2222222222222222-0g"))
        (if (equal context "")
            (with-test-fixture (':empty-environment-values "empty supplied trace context")
              (check-context context))
            (check-context context))))
    (dolist (case '((nil 1) ("1" 1) ("2" 2) ("65535" 65535) ("0" 1) ("65536" 1)
                    ("-1" 1) ("+2" 1) ("2x" 1) (" 2" 1) ("" 1) ("999999999999999999999999" 1)))
      (let ((*error-output* (make-string-output-stream)))
        (test-assert (= (telemetry--run-attempt (first case)) (second case)) "Attempts are bounded decimal integers.")
        (when (and (first case) (= (second case) 1) (not (equal (first case) "1")))
          (test-assert (search "WARNING" (get-output-stream-string *error-output*)) "Malformed attempts warn.")))))
  nil)

(-> test-telemetry-launch-context-lifetime () null)
(defun test-telemetry-launch-context-lifetime ()
  "Interactive turns never claim context; headless claims survive owner replacement."
  (test-telemetry--call
   (lambda (configuration)
     (let* ((*telemetry-launch-context*   '("11111111111111111111111111111111" 2))
            (*telemetry-launch-claimed-p* nil)
            (application                  (make-instance 'application :configuration configuration))
            (replacement                  nil)
            (bodies
              (test-telemetry-hooks--capture
               configuration
               (lambda ()
                 (telemetry-call-with-run configuration (lambda () t))
                 (handler-case
                     (telemetry-call-with-run configuration (lambda () (error "Failed later turn.")))
                   (error () nil))
                 (setf replacement (configuration-copy configuration)
                       (application-configuration application) replacement)
                 (telemetry-call-with-run replacement (lambda () t))
                 (test-assert (not *telemetry-launch-claimed-p*) "Interactive turns leave launcher context unclaimed.")
                 (multiple-value-bind (run token) (telemetry--begin-run replacement :launcher-p t)
                   (telemetry-finish-run run token '(:state :completed)))
                 (setf (application-configuration application) configuration)
                 (multiple-value-bind (run token) (telemetry--begin-run configuration :launcher-p t)
                   (telemetry-finish-run run token '(:state :completed))))))
            (roots                        (loop for body in bodies append (test-telemetry-hooks--kind body "run"))))
       (test-assert (= (length roots) 5) "Each independent owner exports one root.")
       (test-assert (= (length (remove-duplicates (mapcar (lambda (root) (json-get root "traceId")) roots)
                                                 :test #'equal)) 5)
                    "Configuration replacement and a failed later turn never reuse a trace.")
       (loop for root in roots for index from 0
             do (test-assert (equal (test-telemetry--attribute root "autolith.run.attempt")
                                    (if (= index 3) "2" "1"))
                             "Only the first headless owner adopts the attempt.")
                (test-assert (eq (equal (json-get root "traceId") (first *telemetry-launch-context*)) (= index 3))
                             "Only the first headless owner adopts the launcher trace.")))))
  nil)

(-> test-telemetry-launch-context-atomic-claim () null)
(defun test-telemetry-launch-context-atomic-claim ()
  "Concurrent headless claimants consume the process context exactly once."
  (let ((previous *telemetry-launch-claimed-p*)
        (ready    (bt:make-semaphore))
        (threads  nil))
    (unwind-protect
         (progn
           (setf *telemetry-launch-claimed-p* nil)
           (dotimes (index 8)
             (push (bt:make-thread (lambda ()
                                     (bt:wait-on-semaphore ready)
                                     (telemetry--claim-launch-context))
                                   :name (format nil "launcher claimant ~D" index))
                   threads))
           (dotimes (index 8) (bt:signal-semaphore ready))
           (test-assert (= (count-if #'identity (mapcar #'bt:join-thread threads)) 1)
                        "Exactly one concurrent caller receives the startup context.")
           (test-assert (null (telemetry--claim-launch-context)) "The context stays consumed."))
      (dolist (thread threads)
        (bt:signal-semaphore ready)
        (bt:join-thread thread))
      (setf *telemetry-launch-claimed-p* previous)))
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
           (span     (first (test-telemetry-hooks--kind (first bodies) "run"))))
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
              (span   (first (test-telemetry-hooks--kind (first bodies) "run")))
              (model  (first (test-telemetry-hooks--kind (first bodies) "model"))))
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
          (equalp (application--setting-value-entry application name)
                  (application--setting-value-entry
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
