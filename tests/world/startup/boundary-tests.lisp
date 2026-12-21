(in-package #:autolith)

(-> test-world-startup--write-ticket (configuration) pathname)
(defun test-world-startup--write-ticket (configuration)
  "Publish a pending detached-launch ticket for CONFIGURATION."
  (let* ((identifier (make-identifier))
         (pathname   (world-startup--pathname configuration identifier)))
    (world-startup--write-record
     pathname (list :world-startup :version *world-startup-version*
                    :launch-id     identifier
                    :created-at (get-universal-time) :state ':pending
                    :old-pid (current-process-id) :replacement-pid nil))
    pathname))

(-> test-world-startup-cancellation () null)
(defun test-world-startup-cancellation ()
  "Test that cancellation reaps a replacement and invalidates pending and claimed tickets."
  (with-platform-capability (':detached-sessions "Cancellation of a supervised startup")
    (with-test-configuration (configuration)
      (configuration-ensure-directories configuration)
      (let* ((pathname (test-world-startup--write-ticket configuration))
             (record   (world-startup-selection configuration (namestring pathname)))
             (process  nil))
        (unwind-protect
             (progn
               (setf process
                     (world-startup--launch-supervised
                      :arguments        (list (namestring #+sbcl sb-ext:*runtime-pathname*
                                                          #+miser (miser-sys:executable-pathname))
                                              #+sbcl "--noinform" #+sbcl "--non-interactive"
                                              #+miser "--batch" "--eval" "(sleep 30)")
                      :handoff-pathname pathname
                      :directory        (config :working-directory configuration)
                      :output           (make-broadcast-stream)))
               (test-assert (world-startup--stop-replacement process pathname)
                            "Cancellation reaps the supervised process.")
               (test-assert (not (platform-process-object-alive-p *platform* process))
                            "The replacement process has exited.")
               (let* ((detached-p                      nil)
                      (*world-startup-setsid-function* (lambda () (setf detached-p t) 0)))
                 (test-assert
                  (and (handler-case (progn (world-startup-begin-startup record) nil)
                         (image-daemon:daemon-error (condition)
                           (eq (image-daemon:daemon-error-operation condition) ':handoff)))
                       (not detached-p)
                       (probe-file (image-daemon:handoff-ticket-sibling pathname ':cancelled)))
                  "If cancellation precedes the claim, the replacement cannot detach.")))
          (when (and process (platform-process-object-alive-p *platform* process))
            (platform-terminate-process-object *platform* process :force t)
            (platform-wait-process *platform* process))
          (image-daemon:handoff-ticket-delete pathname)))
      (let* ((pathname               (test-world-startup--write-ticket configuration))
             (record                 (world-startup-selection configuration (namestring pathname)))
             (*world-startup-record* record)
             (*world-startup-setsid-function*
               (lambda ()
                 (world-startup-assert-startup-active)
                 (world-startup--cancel pathname)
                 0)))
        (unwind-protect
             (progn
               (world-startup-begin-startup record)
               (test-assert
                (handler-case (progn (world-startup-assert-startup-active) nil)
                  (world-terminal-error (condition)
                    (eq (autolith-protocol:world-terminal-error-operation condition) ':handoff)))
                "If cancellation occurs during detachment, the replacement cannot proceed."))
          (image-daemon:handoff-ticket-delete pathname)))))
  nil)
