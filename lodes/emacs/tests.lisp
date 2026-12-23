(in-package #:autolith)

(-> test-telemetry-emacs-buffer-denial-hook () null)
(defun test-telemetry-emacs-buffer-denial-hook ()
  "Test that a sandbox-only refusal for a non-file buffer produces a denial span."
  (test-telemetry--call
   (lambda (configuration)
     (let ((metadata-calls 0)
           (registry       (emacs-register-tools (make-default-tool-registry))))
       (unwind-protect
            (test-call-with-function-replacements
             (list (list 'emacs-resource--call
                         (lambda (context tool-name form &rest arguments)
                           (declare (ignore context tool-name arguments))
                           (test-assert (equal form *emacs-buffer-metadata-elisp*)
                                        "Only buffer metadata is fetched before approval.")
                           (incf metadata-calls)
                           (json-object "status" "ok" "buffer" "*private-notes*"))))
             (lambda ()
               (let* ((observer (callback-agent-observer-create
                                 :command-authorization-callback
                                 (lambda (command directory)
                                   (declare (ignore command directory))
                                   ':sandboxed)))
                      (call     (agent-test-call :call-id "buffer" :namespace "resource" :name "read"
                                                 :arguments (json-encode (json-object "uri" (emacs-buffer-uri "*private-notes*")))))
                      (spans    (test-telemetry-hooks--tool-attempts configuration (list call)
                                                                    :observer observer :registry registry)))
                 (test-assert (= 1 metadata-calls) "The actual non-file buffer emitter runs.")
                 (test-telemetry-hooks--assert-failure (first spans) "permission_denied" "permission-denied"))))
         (tool-registry-close-runtime-state registry)))))
  nil)

(-> test-emacs-world-publication-rollback () null)
(defun test-emacs-world-publication-rollback ()
  "Test that a failed entry does not start worlds and failed publication drains its effects."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore server root))
     (let ((starts 0)
           (stops  0)
           (entry  (symbol-function 'emacs-activate)))
       (dolist (stage '(:entry :publication))
         (test-call-with-function-replacements
          (list (list 'emacs-activate
                      (lambda (context)
                        (let ((cleanup (funcall entry context)))
                          (world-ready-register-initializer
                           'fixture-start (lambda (world)
                                            (test-assert (world-server-locator world) "The world endpoint is published before initialization.")
                                            (incf starts)
                                            (lambda () (incf stops))))
                          (when (eq stage ':entry)
                            (error 'configuration-error :message "Fixture entry failure."))
                          (world-ready-register-initializer
                           'fixture-refusal (lambda (world)
                                              (declare (ignore world))
                                              (error 'configuration-error :message "Fixture publication failure.")))
                          cleanup))))
          (lambda ()
            (if (eq stage ':entry)
                (let ((run (lode-activate "autolith-emacs" :configuration configuration)))
                  (test-assert (autolith-manager:run-entry-error run) "The SDK records the entry failure.")
                  (test-assert (= 0 starts stops) "Entry failure starts no world initializer."))
                (progn
                  (test-assert (handler-case (progn (lode-activate "autolith-emacs" :configuration configuration) nil)
                                 (lode-installation-error () t))
                               "Failed publication signals an installation error.")
                  (test-assert (= 1 starts stops) "Rollback drains the one started initializer.")))))
         (test-assert (null (application-command-find "slynk")) "Rollback unpublishes the Slynk command.")))))
  nil)

(-> test-emacs-slynk-lode-lifecycle () null)
(defun test-emacs-slynk-lode-lifecycle ()
  "Test world start and close, lode deactivation, and manual Slynk ownership."
  (with-test-configuration (configuration root)
    (let ((system "autolith-emacs"))
      (setf (config :slynk-directory configuration) (slynk-test-write-stub root)
            (config :slynk-port-file configuration) (merge-pathnames "slynk.port" root))
      (flet ((await-running ()
               (slynk--wait (lambda () (eq ':running (getf (slynk-status) :state))) "lode startup")))
        (unwind-protect
             (progn
               (world-server-tests--call-with-server
                configuration
                (lambda (server)
                  (declare (ignore server))
                  (test-assert (null (application-command-find "slynk")) "ASDF load does not install a Slynk command.")
                  (let ((run (lode-activate system :configuration configuration)))
                    (test-assert (eq ':active (autolith-manager:run-status run)) "The Emacs lode activates for a ready world.")
                    (await-running)
                    (test-assert (probe-file (config :slynk-port-file configuration)) "The ready world publishes its Slynk port."))))
               (test-assert (eq ':stopped (getf (slynk-status) :state)) "World close drains its Slynk endpoint.")
               (world-server-tests--call-with-server
                configuration
                (lambda (server)
                  (declare (ignore server))
                  (await-running)
                  (test-assert (null (lode-deactivate (lode-run-for system))) "The lode drains a future world's endpoint.")
                  (test-assert (eq ':stopped (getf (slynk-status) :state)) "The endpoint stops before deactivation returns.")))
               (let* ((run         (lode-activate system :configuration configuration))
                      (application (make-instance 'application :configuration configuration)))
                 (test-call-with-function-replacements
                  (list (list 'application-present-document
                              (lambda (target document &rest options)
                                (declare (ignore target document options)) t)))
                  (lambda ()
                    (dolist (action '("(slynk :status)" "(slynk :stop)" "(slynk :start)"))
                      (test-assert (eq ':ok (application-lisp-evaluation-status
                                             (application-lisp-evaluate action :application application)))
                                   "A keyword Slynk action executes through native Lisp."))
                    (dolist (action '("stop" :unknown))
                      (test-assert (handler-case (progn (application-operation-call application 'slynk action) nil)
                                     (configuration-error () t))
                                   "Invalid Slynk actions fail before effects."))))
                 (await-running)
                 (test-assert (null (lode-deactivate run)) "The lode drains the manually started endpoint.")
                 (test-assert (eq ':stopped (getf (slynk-status) :state)) "The manual endpoint stops before deactivation returns."))
               (test-assert (= 3 (count ':stop (slynk-test-stub-value "*CALLS*") :key #'first))
                            "Each of the three listeners stops exactly once."))
          (when-let ((run (lode-run-for system)))
            (when (eq ':active (autolith-manager:run-status run))
              (lode-deactivate run)))
          (slynk-stop)))))
  nil)

(define-test-suite emacs
  test-emacs-executable-discovery
  test-emacs-server-fake-replies
  test-emacs-tools-registration
  test-emacs-tools-real-daemon
  test-autolith-el-compiles
  test-autolith-el-layout
  test-telemetry-emacs-buffer-denial-hook
  test-emacs-world-publication-rollback
  test-emacs-slynk-lode-lifecycle)

(define-test-suite slynk
  test-slynk-start-uses-configured-directory
  test-slynk-start-without-directory
  test-slynk-start-failure-reports-port-file
  test-slynk-missing-system-fails
  test-slynk-load-reentrant-cancellation
  test-slynk-independent-listener-stop
  test-slynk-partial-load-retry
  test-slynk-startup-races
  test-slynk-scope-cancels-queued-start
  test-slynk-publication-failure-drains-listener
  test-slynk-stop-timeout-and-closed-channel
  test-slynk-unsupported-shutdown-protocol
  test-slynk-real-evaluation-stop
  test-slynk-real-server
  test-slynk-context-note)
