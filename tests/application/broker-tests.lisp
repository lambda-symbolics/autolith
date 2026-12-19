(in-package #:autolith)

;;;; -- Descriptor Transport --

(-> test-platform-descriptor-handoff () null)
(defun test-platform-descriptor-handoff ()
  "Test that a transferred pipe retains its data and closes on exec."
  (unless (platform-supports-p *platform* ':fd-passing)
    (fiveam:skip "The host lacks descriptor passing.")
    (return-from test-platform-descriptor-handoff nil))
  (multiple-value-bind (sender receiver) (platform-socketpair *platform*)
    (unwind-protect
         (multiple-value-bind (reader writer) (platform-pipe *platform*)
           (unwind-protect
                (progn
                  (dolist (descriptor (list sender receiver reader writer))
                    (test-assert (platform-fd-cloexec-p *platform* descriptor)
                                 "The control and pipe endpoints close on exec."))
                  (dolist (descriptors (list (list sender) (make-list 4 :initial-element reader)))
                    (test-assert (handler-case (progn (platform-send-frame *platform* sender nil descriptors) nil)
                                   (platform-error ()
                                     t))
                                 "A sender cannot transfer control sockets or excess descriptors."))
                  (let ((*platform-frame-byte-limit* 16))
                    (test-assert (handler-case
                                     (progn (platform-send-frame *platform* sender (make-string 17)) nil)
                                   (platform-error ()
                                     t))
                                 "The sender rejects an oversized control frame before transmission."))
                  (platform-send-frame *platform* sender '(:pipe "λ") (list reader))
                  (platform-close-fd *platform* reader)
                  (setf reader nil)
                  (platform-send-frame *platform* sender '(:next 42))
                  (multiple-value-bind (frame pipes) (platform-receive-frame *platform* receiver)
                    (setf reader (first pipes))
                    (test-assert (and (equal frame '(:pipe "λ")) (= (length pipes) 1)
                                      (platform-fd-cloexec-p *platform* reader))
                                 "The receiver owns one non-inheritable pipe.")
                    (with-open-stream (output (platform-fd-stream *platform* writer ':output))
                      (setf writer nil)
                      (write-byte 231 output))
                    (with-open-stream (input (platform-fd-stream *platform* reader ':input))
                      (setf reader nil)
                      (test-assert (and (= 231 (read-byte input)) (null (read-byte input nil)))
                                   "The received endpoint reads directly from the original pipe.")))
                  (test-assert (equal (multiple-value-list (platform-receive-frame *platform* receiver))
                                      '((:next 42) nil))
                               "The next frame has no descriptors."))
             (broker--close-descriptors (remove nil (list reader writer)))))
      (broker--close-descriptors (list sender receiver))))
  nil)


;;;; -- Guest Replies --

(-> test-broker-replies () null)
(defun test-broker-replies ()
  "Test that operation failures, malformed frames and oversized tool results have distinct outcomes."
  (let* ((*platform-frame-byte-limit* 160)
         (large (make-string 100 :initial-element #\λ))
         (frames (list (platform--frame-encode '(:event :progress))
                       (broker-operation-reply (lambda ()
                                                 (error 'tool-authority-denied :tool-name "test" :message "Denied.")))
                       (broker-operation-reply (lambda () (read-char (make-string-input-stream ""))))
                       (broker-operation-reply (constantly large))
                       (broker-operation-reply (constantly 42))
                       (platform--frame-encode '(:error :missing-message))))
         (event nil)
         (*broker-guest-event-function* (lambda (payload send receive)
                                          (declare (ignore send receive))
                                          (setf event payload))))
    (flet ((reply ()
             (handler-case
                 (broker-guest--reply ':test #'identity (lambda () (platform--frame-decode (pop frames))))
               (broker-operation-error (condition)
                 (broker-operation-error-code condition))))

           (result (text)
             (let* ((tool  (tool-success text :details (list :detail large)))
                    (bytes (platform--frame-encode (list :ok (broker-tool-result-encode tool)))))
               (broker-tool-result-decode (second (platform--frame-decode bytes))))))
      (test-assert (and (eq (reply) ':denied) (eq event ':progress)
                        (eq (reply) ':operation-failed)
                        (eq (reply) ':invalid-result) (eql (reply) 42))
                   "The next exchange succeeds after a negative reply.")
      (test-assert (handler-case (progn (reply) nil)
                     (broker-protocol-error ()
                       t))
                   "An incomplete error envelope is a transport fault.")
      (let ((small (result "ok"))
            (large-result (result large)))
        (test-assert (and (tool-result-success-p small) (equal (tool-result-content small) "ok")
                          (null (tool-result-details small)))
                     "The Guest can drop oversized optional details without losing text.")
        (test-assert (and (not (tool-result-success-p large-result))
                          (eq (tool-result-error-code large-result) ':result-too-large))
                     "Oversized UTF-8 content produces a bounded failure."))))
  nil)

;;;; -- Channel Authority --

(-> test-broker--connect (in-process-authority-broker string function) null)
(defun test-broker--connect (broker channel function)
  "Call FUNCTION with a remote endpoint for BROKER and join its CHANNEL server on exit."
  (multiple-value-bind (server client) (platform-socketpair *platform*)
    (let* ((remote    (make-instance 'remote-authority-broker :socket client))
           (blacklist *tool-path-blacklist*)
           (thread    (make-thread
                       (lambda ()
                         (let ((*tool-path-blacklist* blacklist))
                           (handler-case (authority-broker-serve broker channel server)
                             (error (condition)
                               condition))))
                       :name "Test broker server")))
      (unwind-protect
           (funcall function remote)
        (remote-authority-broker-close remote)
        (when-let ((failure (bt:join-thread thread)))
          (error failure)))))
  nil)

(-> test-broker--call (function) null)
(defun test-broker--call (function)
  "Call FUNCTION with a broker, a channel identifier and a private workspace path."
  (unless (and (platform-supports-p *platform* ':fd-passing) (application--command-sandbox-available-p))
    (fiveam:skip "The host lacks a sandbox with descriptor passing.")
    (return-from test-broker--call nil))
  (with-test-configuration (base root)
    (let* ((workspace     (ensure-directories-exist (merge-pathnames "workspace/" root)))
           (private       (merge-pathnames "private/" workspace))
           (configuration (configuration-copy base :working-directory workspace))
           (conversation  (conversation-create configuration))
           (provider      (make-instance 'model-provider))
           (registry      (make-default-tool-registry :configuration configuration))
           (agent         (agent-create :configuration configuration :provider provider
                                        :conversation conversation :tool-registry registry :worker nil))
           (application   (make-instance 'application :configuration configuration :provider provider
                                                      :conversation conversation :tool-registry registry
                                                      :agent agent :worker nil
                                                      :world-server (test-world-server configuration)))
           (backend       (cl-exec-sandbox:sandbox-capability-backend
                           (cl-exec-sandbox:sandbox-filtered-capability :network ':isolated)))
           (broker        (make-instance 'in-process-authority-broker :application application
                                                                      :sandbox-backend backend))
           (*tool-path-blacklist* (cons private *tool-path-blacklist*)))
      (unwind-protect
           (progn
             (test-write-text (merge-pathnames "secret" private) "private data")
             (setf (application-permission-mode application) ':sandboxed)
             (funcall function broker (conversation-identifier conversation) private))
        (tool-registry-close-runtime-state registry))))
  nil)

(-> test-broker-live-domains () null)
(defun test-broker-live-domains ()
  "Test that an approved grant changes the running channel proxy without replacing its listener."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration))
           (channel      (conversation-identifier conversation))
           (application  (make-instance 'application :configuration configuration
                                                     :conversation conversation :permission-mode ':full-access))
           (broker       (application-ensure-authority-broker application)))
      (setf (config :sandbox-default-network configuration) ':proxy-only
            (config :sandbox-default-domains configuration) '("baseline.example.org"))
      (unwind-protect
           (test-broker-proxy--with-origin
            (lambda ()
              (let ((port (sandbox-proxy-port broker channel)))
                (test-assert (and (= 204 (test-broker-proxy--status port "baseline.example.org"))
                                  (= 403 (test-broker-proxy--status port "new.example.org")))
                             "The proxy applies the configured baseline before approval.")
                ;; This test exercises the listener independently of the host sandbox backend.
                (test-call-with-function-replacements
                 (list (list 'platform-check-command-sandbox (constantly nil)))
                 (lambda ()
                   (authority-broker-request
                    broker channel (sandbox-grant--parse
                                    (json-object "domains" #("new.example.org") "reason" "Fetch a release")))))
                (test-assert (and (= port (sandbox-proxy-port broker channel))
                                  (= 204 (test-broker-proxy--status port "new.example.org"))
                                  (= 204 (test-broker-proxy--status port "baseline.example.org"))
                                  (= 403 (test-broker-proxy--status port "other.example.org")))
                             "The original listener serves the union of approved and baseline domains."))))
        (application-shutdown application))))
  nil)

(-> test-remote-authority-broker () null)
(defun test-remote-authority-broker ()
  "Test that the server binds grants to one channel and applies its own blacklist."
  (test-broker--call
   (lambda (broker channel private)
     (setf (application-permission-mode (authority-broker-application broker)) ':full-access)
     (test-broker--connect
      broker channel
      (lambda (remote)
        (flet ((request (scope &optional path)
                 (authority-broker-request
                  remote channel (list :read-roots nil :write-roots (when path (list path))
                                       :network nil :allow-metadata-write (if (eq scope ':once)
                                                                              '(".git")
                                                                              '(".agents"))
                                       :unrestricted-p nil :scope scope :reason "Run a build."))))
          (test-assert (and (eq (authority-broker-permission-mode remote channel) ':full-access)
                            (eq (authority-broker-sandbox-backend broker) (authority-broker-sandbox-backend remote)))
                       "The client receives the actual mode and backend.")
          (test-assert (handler-case (progn (request ':session (uiop:native-namestring private)) nil)
                         (tool-authority-denied ()
                           t))
                       "Even full access cannot approve a blacklisted sandbox grant.")
          (let ((session (request ':session))
                (once    (request ':once)))
            (test-assert (handler-case (progn (authority-broker-grants remote "another" :consume-once-p t) nil)
                           (tool-authority-denied ()
                             t))
                         "A client cannot claim another channel.")
            (test-assert (and (eq (getf once :scope) ':once) (eq (getf session :scope) ':session)
                              (equal (authority-broker-grants remote channel) (list once session))
                              (equal (authority-broker-grants remote channel :consume-once-p t) (list once session))
                              (equal (authority-broker-grants remote channel) (list session)))
                         "Only the explicit claim consumes a one-shot grant.")
            (test-assert (and (= 1 (authority-broker-clear-grants remote channel))
                              (null (authority-broker-grants broker channel)))
                         "A remote clear removes the bound channel grants."))))))))

(-> test-broker-process-handoff () null)
(defun test-broker-process-handoff ()
  "Test that the guest owns stdio and the broker reaps on exit, cancellation and disconnect."
  (test-broker--call
   (lambda (broker channel private)
     (declare (ignore private))
     (let ((cleanup (symbol-function 'cl-exec-sandbox:sandbox-plan-cleanup))
           (cleaned 0))
       (test-call-with-function-replacements
        (list (list 'cl-exec-sandbox:sandbox-plan-cleanup
                    (lambda (plan)
                      (multiple-value-prog1 (funcall cleanup plan) (incf cleaned)))))
        (lambda ()
          (test-broker--connect
           broker channel
           (lambda (remote)
             (test-assert (handler-case
                              (progn (authority-broker-spawn-command remote channel "private/secret" nil) nil)
                            (tool-authority-denied ()
                              t))
                          "A malformed launch does not desynchronize the control socket.")
             (multiple-value-bind (handle pipes)
                 (authority-broker-spawn-command
                  remote channel "/bin/sh" '("-c" "if cat private/secret; then exit 1; fi; cat; exit 17"))
               (unwind-protect
                    (progn
                      (with-open-stream (input (platform-fd-stream *platform* (first pipes) ':output))
                        (setf (first pipes) nil)
                        (write-byte 223 input))
                      (with-open-stream (output (platform-fd-stream *platform* (second pipes) ':input))
                        (setf (second pipes) nil)
                        (test-assert (and (= 223 (read-byte output)) (null (read-byte output nil)))
                                     "The child echoes guest input without reading the private file."))
                      (with-open-stream (diagnostic (platform-fd-stream *platform* (third pipes) ':input))
                        (setf (third pipes) nil)
                        (test-assert (read-byte diagnostic nil) "The guest receives the denial on stderr."))
                      (test-assert (and (= 17 (authority-broker-wait-process remote handle)) (= cleaned 1))
                                   "The broker reports the exit code after cleanup."))
                 (broker--close-descriptors (remove nil pipes))))
             (dolist (cancel-p '(t nil))
               (multiple-value-bind (handle pipes)
                   (authority-broker-spawn-command remote channel "/bin/sh" '("-c" "exec sleep 30"))
                 (broker--close-descriptors pipes)
                 (when cancel-p
                   (test-broker--connect
                    broker channel
                    (lambda (other)
                      (test-assert (handler-case (progn (authority-broker-cancel-process other handle) nil)
                                     (tool-authority-denied ()
                                       t))
                                   "A second connection cannot cancel the first command."))))
                 (test-assert (null (authority-broker-wait-process remote handle :no-hang-p t))
                              "A pending wait leaves the control plane available.")
                 (when cancel-p
                   (let ((start (get-internal-real-time)))
                     (test-assert (and (integerp (authority-broker-cancel-process remote handle)) (= cleaned 2))
                                  "Cancellation reaps the command and releases its plan.")
                     (test-assert (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second))
                                  "Cancellation finishes before the child exits naturally.")))))))
          (test-assert (and (= cleaned 3) (zerop (hash-table-count (authority-broker-processes broker))))
                       "Disconnect releases the last process and its sandbox.")))))))