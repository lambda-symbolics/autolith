(in-package #:autolith)

;;;; -- Supervised Operation Retirement --

(-> test-supervised-request-readerless-pipe-cancellation () null)
(defun test-supervised-request-readerless-pipe-cancellation ()
  "Finish cleanup after a naturally full Linux pipe loses its reader."
  (test-fixture-supervised-request-cancellation *platform* 0)
  nil)

(-> test-supervised-request-delayed-io-cancellation () null)
(defun test-supervised-request-delayed-io-cancellation ()
  "Cancel and join I/O even when its initial scheduling was delayed."
  (test-fixture-supervised-request-cancellation *platform* 0.5)
  nil)

(-> test-telemetry-concurrent-process-retirement () null)
(defun test-telemetry-concurrent-process-retirement ()
  "Concurrent revokers wait through native teardown and the owner's final I/O cleanup."
  (test-telemetry--call
   (lambda (configuration)
     (setf (config :telemetry-enabled-p configuration) t)
     (telemetry-attach configuration)
     (let* ((controller         *telemetry-controller*)
            (run                (telemetry--begin-run configuration))
            (stopping           (bt:make-semaphore))
            (release-stop       (bt:make-semaphore))
            (completing         (bt:make-semaphore))
            (release-completion (bt:make-semaphore))
            (retiring           (bt:make-semaphore))
            (retired            (bt:make-semaphore))
            (complete           (symbol-function 'telemetry--complete-process))
            (retire             (symbol-function 'telemetry--retire-process))
            (stops 0) (owner nil) (revokers nil))
       (test-call-with-function-replacements
        (list (list 'uiop:launch-program
                    (lambda (&rest arguments) (declare (ignore arguments)) ':fixture))
              (list 'supervised-process-exchange
                   (lambda (process request) (declare (ignore process request)) ':ready))
              (list 'supervised-process--close-streams
                    (lambda (process) (declare (ignore process)) nil))
              (list 'telemetry--stop-process
                    (lambda (process)
                      (declare (ignore process))
                      (incf stops)
                      (bt:signal-semaphore stopping)
                      (bt:wait-on-semaphore release-stop :timeout 5)))
              (list 'telemetry--complete-process
                    (lambda (context record)
                      (bt:signal-semaphore completing)
                      (bt:wait-on-semaphore release-completion :timeout 5)
                      (funcall complete context record)))
              (list 'telemetry--retire-process
                    (lambda (record)
                      (bt:signal-semaphore retiring)
                      (funcall retire record))))
        (lambda ()
          (unwind-protect
               (progn
                 (setf owner
                       (bt:make-thread
                        (lambda ()
                          (let ((*telemetry-process-function* nil))
                            (telemetry--process run '(:ping))))
                        :name "test telemetry cleanup owner"))
                 (test-assert (bt:wait-on-semaphore stopping :timeout 2)
                              "The owner is paused during native teardown.")
                 (loop repeat 2
                       do (push (bt:make-thread
                                 (lambda ()
                                   (telemetry-shutdown :drain-p nil)
                                   (bt:signal-semaphore retired))
                                 :name "test concurrent telemetry revoker")
                                revokers))
                 (loop repeat 2
                       do (test-assert (bt:wait-on-semaphore retiring :timeout 2)
                                       "Each revoker finds the operation during owner cleanup."))
                 (test-assert (not (bt:wait-on-semaphore retired :timeout 0.05))
                              "Revocation waits for native teardown.")
                 (let ((lock (telemetry-controller-lock controller)))
                   (test-assert (when (bt:acquire-lock lock nil)
                                  (bt:release-lock lock)
                                  t)
                                "Native teardown never holds the controller lock."))
                 (bt:signal-semaphore release-stop)
                 (test-assert (bt:wait-on-semaphore completing :timeout 2)
                              "The owner reaches its final completion boundary.")
                 (test-assert (not (bt:wait-on-semaphore retired :timeout 0.05))
                              "All revokers also wait for the owner's I/O cleanup.")
                 (bt:signal-semaphore release-completion)
                 (loop repeat 2
                       do (test-assert (bt:wait-on-semaphore retired :timeout 2)
                                       "Every simultaneous revoker observes operation completion.")))
            (bt:signal-semaphore release-stop)
            (bt:signal-semaphore release-completion)
            (when owner (bt:join-thread owner))
            (dolist (thread revokers) (bt:join-thread thread)))
          (test-assert (= stops 1) "Concurrent retirement reaps the child exactly once.")
          (test-assert (null (telemetry-controller-processes controller))
                       "The registry is empty only after complete teardown."))))))
  nil)

(-> test-telemetry-process-admission-retirement () null)
(defun test-telemetry-process-admission-retirement ()
  "Revocation covers the gap between child launch and successful or failed I/O-thread creation."
  (dolist (fail-p '(nil t))
    (test-telemetry--call
     (lambda (configuration)
       (setf (config :telemetry-enabled-p configuration) t)
       (telemetry-attach configuration)
       (let* ((controller       *telemetry-controller*)
              (run              (telemetry--begin-run configuration))
              (creating         (bt:make-semaphore))
              (release-creation (bt:make-semaphore))
              (release-response (bt:make-semaphore))
              (revoking         (bt:make-semaphore))
              (retired          (bt:make-semaphore))
              (make-thread      (symbol-function 'bt:make-thread))
              (failure          (make-condition 'simple-error :format-control "Injected thread creation failure."))
              (stops 0) (closes 0) (closed-after-io-p nil)
              (owner nil) (revoker nil) (owner-error nil) (io-thread nil))
         (test-call-with-function-replacements
          (list (list 'uiop:launch-program
                      (lambda (&rest arguments) (declare (ignore arguments)) ':fixture))
                (list 'supervised-process-exchange
                     (lambda (process request)
                       (declare (ignore process request))
                       (bt:wait-on-semaphore release-response :timeout 5)
                       ':ready))
                (list 'supervised-process--close-streams
                      (lambda (process)
                        (declare (ignore process))
                        (incf closes)
                        (setf closed-after-io-p
                              (or (null io-thread) (not (bt:thread-alive-p io-thread))))))
                (list 'telemetry--stop-process
                      (lambda (process)
                        (declare (ignore process))
                        (incf stops)
                        (bt:signal-semaphore release-response)))
                (list 'bt:make-thread
                      (lambda (function &rest options)
                        (if (equal (getf options :name) "supervised subprocess I/O")
                            (progn
                              (bt:signal-semaphore creating)
                              (bt:wait-on-semaphore release-creation :timeout 5)
                              (when fail-p (error failure))
                              (setf io-thread (apply make-thread function options)))
                            (apply make-thread function options)))))
          (lambda ()
            (unwind-protect
                 (progn
                   (setf owner
                         (bt:make-thread
                          (lambda ()
                            (handler-case
                                (let ((*telemetry-process-function* nil))
                                  (telemetry--process run '(:ping)))
                              (error (condition) (setf owner-error condition))))
                          :name "test telemetry admission owner"))
                   (test-assert (bt:wait-on-semaphore creating :timeout 2)
                                "A launched child is paused before I/O-thread creation.")
                   (setf revoker
                         (bt:make-thread
                          (lambda ()
                            (bt:signal-semaphore revoking)
                            (setf (config :telemetry-enabled-p configuration) nil)
                            (bt:signal-semaphore retired))
                          :name "test telemetry admission revoker"))
                   (test-assert (bt:wait-on-semaphore revoking :timeout 2)
                                "Revocation starts while admission is incomplete.")
                   (bt:signal-semaphore release-creation)
                   (test-assert (bt:wait-on-semaphore retired :timeout 2)
                                "Revocation completes after admission or thread-creation failure."))
              (bt:signal-semaphore release-creation)
              (bt:signal-semaphore release-response)
              (when owner (bt:join-thread owner))
              (when revoker (bt:join-thread revoker)))
            (test-assert (eq owner-error (when fail-p failure))
                         "Thread-creation failure propagates through complete cleanup.")
            (test-assert (= stops 1) "Even partial admission reaps the child exactly once.")
            (test-assert (and (= closes 1) closed-after-io-p)
                         "Protocol streams close once, after I/O has stopped.")
            (test-assert (null (telemetry-controller-processes controller))
                         "Successful and failed admissions both retire their registry entry.")))))))
  nil)

(-> test-telemetry-source-worker-limit () null)
(defun test-telemetry-source-worker-limit ()
  "Test that only workers booted from source count against the source limit."
  (dolist (core-p '(nil t))
    (test-telemetry--call
     (lambda (configuration)
       (setf (config :telemetry-enabled-p configuration) t)
       (telemetry-attach configuration)
       (let* ((controller (telemetry-run-controller (telemetry--begin-run configuration)))
              (command    (if core-p
                              (list "sbcl" "--core" "fixture.core" "--telemetry-worker")
                              (list "sbcl" "--script" "fixture.lisp" "--telemetry-worker")))
              (release    (bt:make-semaphore))
              (blocking-p t)
              (launches   0)
              (owners     nil))
         (flet ((live-count ()
                  (bt:with-lock-held ((telemetry-controller-lock controller))
                    (length (telemetry-controller-processes controller))))
                (start-owner (&optional (request '(:ping)))
                  (let ((run (telemetry--begin-run configuration)))
                    (push (bt:make-thread (lambda ()
                                            (let ((*telemetry-process-function* nil))
                                              (telemetry--process run request)))
                                          :name "test telemetry limited worker")
                          owners))))
           (test-call-with-function-replacements
            (list (list 'telemetry--worker-command
                        (lambda (configuration) (declare (ignore configuration)) (values command nil)))
                  (list 'uiop:launch-program
                        (lambda (&rest arguments) (declare (ignore arguments)) (incf launches) ':fixture))
                  (list 'supervised-process-exchange
                        (lambda (process request)
                          (declare (ignore process))
                          (when (and blocking-p (not (eq (first request) ':upload)))
                            (bt:wait-on-semaphore release :timeout 5))
                          ':ready))
                  (list 'supervised-process--close-streams
                        (lambda (process) (declare (ignore process)) nil))
                  (list 'telemetry--stop-process
                        (lambda (process) (declare (ignore process)) nil)))
            (lambda ()
              (unwind-protect
                   (progn
                     (start-owner)
                     (test-assert (loop repeat 400 thereis (= (live-count) 1) do (sleep 0.005))
                                  "The first worker is live.")
                     (if core-p
                         (progn
                           (start-owner)
                           (test-assert (loop repeat 400 thereis (= (live-count) 2) do (sleep 0.005))
                                        "A second core-booted worker runs concurrently.")
                           (test-assert (= launches 2) "Both core-booted workers launched.")
                           ;; Simulate losing the matching core with both workers still live.
                           (let ((*telemetry-process-function* nil))
                             (setf command '("sbcl" "--script" "fixture.lisp" "--telemetry-worker"))
                             (test-assert
                              (and (eq (telemetry--process (telemetry--begin-run configuration) '(:upload))
                                       ':ready)
                                   (= launches 3) (= (live-count) 2))
                              "An upload loads from source while two workers booted from a core are live.")))
                         (let ((*telemetry-process-function* nil))
                           (test-assert (equal (multiple-value-list
                                                (telemetry--process (telemetry--begin-run configuration) '(:ping)))
                                               '(nil :refused))
                                        "A second source-booted launch is refused and says so.")
                           (test-assert (and (= launches 1) (= (live-count) 1))
                                        "The refused launch starts and registers nothing.")
                           (test-assert (not (telemetry-controller-worker-unavailable-p controller))
                                        "A refusal is not reported as an unavailable worker.")
                           (start-owner '(:catalog))
                           (test-assert (loop repeat 400 thereis (= (live-count) 2) do (sleep 0.005))
                                        "A catalog fetch does not count against the source-worker limit.")))
                     (setf blocking-p nil)
                     (loop repeat (length owners) do (bt:signal-semaphore release))
                     (mapc #'bt:join-thread owners)
                     (setf owners nil)
                     (test-assert (zerop (live-count)) "Finished workers leave the registry.")
                     (unless core-p
                       (setf release    (bt:make-semaphore)
                             blocking-p t)
                       (start-owner '(:catalog))
                       (test-assert (loop repeat 400 thereis (= (live-count) 1) do (sleep 0.005))
                                    "A catalog fetch is live.")
                       (start-owner)
                       (test-assert (loop repeat 400 thereis (= (live-count) 2) do (sleep 0.005))
                                    "A live catalog fetch does not take the only source slot from an upload.")
                       (setf blocking-p nil)
                       (loop repeat (length owners) do (bt:signal-semaphore release))
                       (mapc #'bt:join-thread owners)
                       (setf owners nil))
                     (let ((*telemetry-process-function* nil))
                       (test-assert (eq (telemetry--process (telemetry--begin-run configuration) '(:ping)) ':ready)
                                    "A later launch succeeds once the earlier workers finished.")))
                (setf blocking-p nil)
                (loop repeat (length owners) do (bt:signal-semaphore release))
                (mapc #'bt:join-thread owners)))))))))
  nil)

(-> test-telemetry-source-refusal-requeue () null)
(defun test-telemetry-source-refusal-requeue ()
  "Test that the batch refused at the source worker limit is sent on the next upload attempt."
  (test-telemetry--call
   (lambda (configuration)
     (setf (config :telemetry-enabled-p configuration) t)
     (telemetry-attach configuration)
     (let* ((controller                   *telemetry-controller*)
            (lock                         (telemetry-controller-lock controller))
            (context                      (bt:with-lock-held (lock) (telemetry--upload-context controller)))
            (worker                       (telemetry--make-process :kind ':upload :source-p t))
            (launches                     0)
            (requests                     nil)
            (*telemetry-process-function* nil))
       (flet ((queued-ids ()
                (bt:with-lock-held (lock)
                  (mapcar (lambda (span) (json-get span "spanId")) (telemetry-controller-queue controller)))))
         (test-call-with-function-replacements
          (list (list 'telemetry--worker-command
                      (lambda (configuration)
                        (declare (ignore configuration))
                        (values (list "sbcl" "--script" "fixture.lisp" "--telemetry-worker") nil)))
                (list 'uiop:launch-program
                      (lambda (&rest arguments) (declare (ignore arguments)) (incf launches) ':fixture))
                (list 'supervised-process-exchange
                      (lambda (process request) (declare (ignore process)) (push request requests) t))
                (list 'supervised-process--close-streams
                      (lambda (process) (declare (ignore process)) nil))
                (list 'telemetry--stop-process
                      (lambda (process) (declare (ignore process)) nil)))
          (lambda ()
            (unwind-protect
                 (progn
                   (bt:with-lock-held (lock)
                     (setf (telemetry-controller-processes controller) (list worker)
                           (telemetry-controller-queue controller)
                           (mapcar (lambda (id) (json-object "spanId" id)) '("a" "b"))))
                   (test-assert (equal (multiple-value-list (telemetry--process context '(:ping))) '(nil :refused))
                                "While a source-booted worker is live, a launch is refused with :REFUSED.")
                   (telemetry--upload-batch context)
                   (test-assert (and (zerop launches) (null requests))
                                "The refused upload starts no worker and sends nothing.")
                   (test-assert (equal (queued-ids) '("a" "b"))
                                "The refused batch is requeued in queue order.")
                   (telemetry--complete-process controller worker)
                   (telemetry--upload-batch context)
                   (test-assert (= launches 1) "After the worker finishes, the next tick starts one worker.")
                   (test-assert (and (= (length requests) 1)
                                     (eq (first (first requests)) ':upload)
                                     (equal (map 'list (lambda (span) (json-get span "spanId"))
                                                 (test-telemetry--spans (third (first requests))))
                                            '("a" "b")))
                                "The next tick delivers the same batch.")
                   (test-assert (null (queued-ids)) "The queue is empty after delivery."))
              (bt:with-lock-held (lock)
                (setf (telemetry-controller-processes controller) nil
                      (telemetry-controller-queue controller) nil))))))))
   :background-uploads-p nil)
  nil)

(-> test-supervised-process-loader-environment () null)
(defun test-supervised-process-loader-environment ()
  "Test that only source workers receive the recorded loader variables."
  (let ((source-command '("sbcl" "--noinform" "--script" "bin/autolith-active" "--telemetry-worker"))
        (core-command   '("sbcl" "--noinform" "--core" "active.core" "--end-runtime-options" "/src/"
                          "--telemetry-worker"))
        (names          '("AUTOLITH_PROJECT_SETUP" "AUTOLITH_DEPENDENCY_SOURCE" "ASDF" "CL_SOURCE_REGISTRY"
                          "ASDF_OUTPUT_TRANSLATIONS" "AUTOLITH_NIX_SOURCE_ROOT" "AUTOLITH_ASDF_CACHE"))
        (expected       '("AUTOLITH_PROJECT_SETUP=/store/qlot/setup.lisp" "AUTOLITH_DEPENDENCY_SOURCE=asdf"
                          "ASDF=/store/asdf.fasl"
                          "CL_SOURCE_REGISTRY=/store/systems//" "ASDF_OUTPUT_TRANSLATIONS=/store::/cache"
                          "AUTOLITH_NIX_SOURCE_ROOT=/store/autolith/" "AUTOLITH_ASDF_CACHE=/cache/autolith/")))
    (flet ((entries (environment)
             (remove-if-not (lambda (entry)
                              (some (lambda (name) (uiop:string-prefix-p (concatenate 'string name "=") entry))
                                    names))
                            environment)))
      (with-test-environment (("AUTOLITH_PROJECT_SETUP" "/store/qlot/setup.lisp")
                              ("AUTOLITH_DEPENDENCY_SOURCE" "asdf")
                              ("ASDF" "/store/asdf.fasl")
                              ("CL_SOURCE_REGISTRY" "/store/systems//")
                              ("ASDF_OUTPUT_TRANSLATIONS" "/store::/cache")
                              ("AUTOLITH_NIX_SOURCE_ROOT" "/store/autolith/")
                              ("AUTOLITH_ASDF_CACHE" "/cache/autolith/"))
        (let ((*supervised-process-loader-environment* ':unrecorded))
          (test-assert (equal (entries (supervised-process-command-environment source-command))
                              expected)
                       "A source-started child receives each set loader variable.")
          (test-assert (null (entries (supervised-process-command-environment core-command)))
                       "A core-booted child receives no loader variables.")
          (test-assert (null (entries (supervised-process-environment)))
                       "The shared supervised environment is unchanged."))
        (let ((*supervised-process-loader-environment* nil))
          (supervised-process-record-loader-environment)
          (with-test-environment (("CL_SOURCE_REGISTRY" "/caller/registry//") ("ASDF_OUTPUT_TRANSLATIONS" nil)
                                  ("AUTOLITH_ASDF_CACHE" "/caller/cache/"))
            (test-assert (equal (entries (supervised-process-command-environment source-command)) expected)
                         "A recorded start-up selection wins over a later restored caller environment."))))
      (with-test-environment (("AUTOLITH_PROJECT_SETUP" nil) ("AUTOLITH_DEPENDENCY_SOURCE" nil) ("ASDF" nil)
                              ("CL_SOURCE_REGISTRY" nil) ("ASDF_OUTPUT_TRANSLATIONS" nil)
                              ("AUTOLITH_NIX_SOURCE_ROOT" nil) ("AUTOLITH_ASDF_CACHE" nil))
        (let ((*supervised-process-loader-environment* ':unrecorded))
          (test-assert (null (entries (supervised-process-command-environment source-command)))
                       "Unset loader variables are not invented.")))))
  nil)

(-> test-telemetry-worker-early-exit-logged-once () null)
(defun test-telemetry-worker-early-exit-logged-once ()
  "Test that only natural early exits are reported and that the report appears once."
  (test-telemetry--call
   (lambda (configuration)
     (setf (config :telemetry-enabled-p configuration) t)
     (telemetry-attach configuration)
     (let* ((controller *telemetry-controller*)
            (stops      0)
            (retiring-p t)
            (output
              (with-output-to-string (*error-output*)
                (test-call-with-function-replacements
                 (list (list 'telemetry--worker-command
                             (lambda (configuration)
                               (declare (ignore configuration))
                               (values '("sbcl" "--script" "bin/autolith-active" "--telemetry-worker") nil)))
                       (list 'uiop:launch-program
                             (lambda (&rest arguments) (declare (ignore arguments)) ':fixture))
                       (list 'supervised-process-exchange
                             (lambda (process request)
                               (declare (ignore process request))
                               (when retiring-p
                                 ;; Stop the child before the exchange returns to the request owner.
                                 (let ((record (bt:with-lock-held ((telemetry-controller-lock controller))
                                                 (first (telemetry-controller-processes controller)))))
                                   (telemetry--stop-process-once record)))
                               nil))
                       (list 'uiop:process-alive-p
                             (lambda (process) (declare (ignore process)) nil))
                       (list 'uiop:wait-process
                             (lambda (process) (declare (ignore process)) (if retiring-p 137 1)))
                       (list 'supervised-process--close-streams
                             (lambda (process) (declare (ignore process)) nil))
                       (list 'telemetry--stop-process
                             (lambda (process) (declare (ignore process)) (incf stops) nil)))
                 (lambda ()
                   (let ((*telemetry-process-function* nil))
                     (telemetry--process (telemetry--begin-run configuration) '(:ping))
                     (setf retiring-p nil)
                     (dotimes (index 3)
                       (test-assert (null (telemetry--process (telemetry--begin-run configuration) '(:ping)))
                                    "A worker that exits early yields no result."))))))))
       (test-assert (= stops 4) "Each worker is retired once.")
       (test-assert (and (= 1 (cl-ppcre:count-matches "telemetry worker exited before ready" output))
                         (search "telemetry worker exited before ready (status 1)" output))
                    "Only the natural exit is reported, even if a worker was retired first."))))
  nil)
