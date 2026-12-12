(in-package #:autolith)

;;;; -- World Server Restart Tests --

(-> world-restart-tests--ended-process-id () (integer 1))
(defun world-restart-tests--ended-process-id ()
  "Return the process ID of a child that has already exited."
  (let ((process (uiop:launch-program (list (namestring sb-ext:*runtime-pathname*) "--version")
                                      :output nil :error-output nil)))
    (uiop:wait-process process)
    (uiop:process-info-pid process)))

(-> test-world-server-restart-marker () null)
(defun test-world-server-restart-marker ()
  "Test restart liveness, lease-guarded admission, and checkpoint failure recovery."
  (with-test-configuration (configuration)
    (configuration-ensure-directories configuration)
    (let ((pathname (world-server-restart-pathname configuration))
          (now      (get-universal-time))
          (ended    (world-restart-tests--ended-process-id)))
      (ensure-directories-exist pathname)
      (test-assert (not (world-server-running-p configuration))
                   "no world server runs without a lease or a restart marker")
      (loop for (form running-p description)
              in `(((:autolith-world-restart :version 1 :launcher-pid ,(current-process-id)
                     :created-at ,now :generation-id "g-test")
                    t "a marker whose launcher lives says the server is restarting")
                   ((:autolith-world-restart :version 1 :launcher-pid ,ended
                     :created-at ,now :generation-id "g-test")
                    nil "a marker whose launcher ended is stale")
                   ((:autolith-world-restart :version 1 :launcher-pid ,(current-process-id)
                     :created-at ,(- now 3600) :generation-id "g-test")
                    nil "a marker older than its bound is stale")
                   ((:something-else)
                    nil "an unreadable marker is stale"))
            do (snapshot-write pathname form)
               (test-assert (and (eq (world-server-running-p configuration) running-p)
                                 (probe-file pathname))
                            description)
               (unless running-p
                 (let ((lease (world-server--lease-acquire configuration)))
                   (unwind-protect
                        (test-assert (not (probe-file pathname))
                                     "the new world lease owner removes a stale marker")
                     (lease-release lease))))
               (world-server--restart-unmark configuration))))
  (world-restart-tests--handoff)
  (world-restart-tests--reader-replacement)
  (world-restart-tests--failed-recovery)
  (world-restart-tests--checkpoint-credentials)
  nil)

(-> world-restart-tests--checkpoint-credentials () null)
(defun world-restart-tests--checkpoint-credentials ()
  "Test that both checkpoint checks refuse literal ACP MCP credentials in another channel."
  (world-server-tests--call
   (lambda (server configuration root)
     (world-server-tests--call-with-mux
      server
      (lambda (connection)
        (let* ((channel     (world-client-open connection :directory root :new-p t))
               (other-id    (world-client-open connection :directory root :new-p t))
               (application (world-host-application (world-server--find-host server channel)))
               (other       (world-host-application (world-server--find-host server other-id)))
               (registry    (application-tool-registry other))
               (binding     (tool-registry-runtime-binding registry ':mcp))
               (runtime     (world-server-runtime server))
               (sentinel    "fixture-value")
               (declarations
                 (list (agentcomms:acp-mcp-server-stdio
                        "checkpoint-stdio" "unused"
                        :environment (list (agentcomms:acp-env-variable "DEMO" sentinel)))
                       (agentcomms:acp-mcp-server-http
                        "checkpoint-http" "https://example.invalid/mcp"
                        :headers (list (agentcomms:acp-http-header "X-Demo" sentinel))))))
          (dolist (declaration declarations)
            (let* ((registration (make-instance 'mcp-server-registration
                                                :configuration (acp-mcp--server declaration)
                                                :source        ':runtime))
                   (manager      (make-instance 'mcp-manager :configuration configuration
                                                 :runtimes                  (mapcar #'funcall
                                                                                    (mcp-manager--server-factories
                                                                                     configuration (list registration)))))
                   (save-ran-p   nil))
              (unwind-protect
                   (progn
                     (mcp-tool-registry-bind-manager registry manager)
                     (test-assert
                      (eq ':busy (handler-case (world-mux-call connection ':checkpoint :channel-id channel)
                                   (world-mux-request-error (condition)
                                     (world-mux-request-error-code condition))))
                      "The checkpoint request is refused while another channel holds literal ACP credentials.")
                     (test-assert
                      (eq ':busy
                          (handler-case
                              (world-server-call-quiesced
                               server application
                               (lambda ()
                                 (funcall *checkpoint-thread-quiescer* (lambda () (setf save-ran-p t)))))
                            (world-mux-request-error (condition)
                              (world-mux-request-error-code condition))))
                      "The save boundary checks credentials after channel admission has drained.")
                     (test-assert (and (not save-ran-p)
                                       (eq runtime (world-server-runtime server))
                                       (world-mux-call connection ':status))
                                  "The refusal skips the save and the existing connection can still query the world."))
                (tool-registry-bind-runtime registry ':mcp binding)))))))))
  nil)

(-> world-restart-tests--failed-recovery () null)
(defun world-restart-tests--failed-recovery ()
  "Run both real quiescer unwinds after ownership recovery fails."
  (dolist (stage '(:reclaim :unmark))
    (with-test-configuration (configuration)
      (configuration-ensure-directories configuration)
      (let* ((server                 (make-instance 'world-server :configuration configuration))
             (application            (make-instance 'application :configuration configuration :worker nil))
             (backend                (allocate-instance (find-class 'checkpoint-backend)))
             (restart                (list :server server :application application
                                           :generation-id "g-recovery" :launcher-pid (current-process-id)))
             (primary                (make-condition 'checkpoint-error :message "Save failed" :stage ':save :pathname nil))
             (secondary              (make-condition 'checkpoint-error :message "Recovery failed" :stage ':save :pathname nil))
             (reclaim                (symbol-function 'world-server--restart-reclaim-leases))
             (unmark                 (symbol-function 'world-server--restart-unmark))
             (stop                   (symbol-function 'world-server-stop))
             (*world-server-restart* nil)
             (*active-application*   nil)
             (events                 nil)
             (caught                 nil))
        (setf (world-server-lease server) (world-server--lease-acquire configuration))
        (unwind-protect
             (test-call-with-function-replacements
              (list
               (list 'world-server--runtime-stop
                     (lambda (server &key reconnect-id except function)
                       (declare (ignore server reconnect-id except))
                       (when function (funcall function))
                       nil))
               (list 'management-repl-call-quiesced
                     (lambda (server thunk) (declare (ignore server)) (funcall thunk)))
               (list 'slynk-call-quiesced (lambda (thunk) (funcall thunk)))
               (list 'telemetry-detach (lambda () nil))
               (list 'world-server--runtime-start
                     (lambda (server &rest options) (declare (ignore server options)) (push :endpoint events)))
               (list 'world-server--resume-channels
                     (lambda (&rest arguments) (declare (ignore arguments)) (push :channels events)))
               (list 'world-server-stop
                       (lambda (server &rest options)
                         (apply stop server options)
                         (error secondary)))
               (list 'world-server--restart-reclaim-leases
                     (lambda (server leases &key restart)
                       (when (eq stage ':reclaim) (error secondary))
                       (funcall reclaim server leases :restart restart)))
               (list 'world-server--restart-unmark
                     (lambda (configuration &key restart)
                       (when (eq stage ':unmark) (error secondary))
                       (funcall unmark configuration :restart restart)))
               (list 'checkpoint-restart-save
                     (lambda (backend generation &key ready-function)
                       (declare (ignore backend))
                       (funcall ready-function generation)
                       (error primary))))
              (lambda ()
                (handler-bind ((world-session-warning #'muffle-warning))
                  (handler-case
                      (world-server--call-with-quiescer
                       server :application application :reconnect-id "recovery-test"
                       :function
                       (lambda ()
                         (funcall *checkpoint-thread-quiescer*
                                  (lambda ()
                                    (world-server--restart-save
                                     server :application application :backend backend :generation nil
                                     :restart restart
                                     :ready-function
                                     (lambda (generation)
                                       (declare (ignore generation))
                                       (world-server--restart-mark configuration
                                        :launcher-pid (current-process-id) :generation-id "g-recovery")))))))
                    (checkpoint-error (condition) (setf caught condition))))
                (test-assert (and (eq caught primary)
                                  (world-server-stopping-p server)
                                  (null events)
                                  (probe-file (world-server-restart-pathname configuration)))
                             (format nil "~A recovery failure prevents endpoint/channel restart and preserves the save error" stage))))
          (when (world-server-lease server) (lease-release (world-server-lease server)))))))
  nil)

(-> world-restart-tests--reader-replacement () null)
(defun world-restart-tests--reader-replacement ()
  "Replace a stale marker after a poll reads it, before the poll returns."
  (with-test-configuration (configuration)
    (configuration-ensure-directories configuration)
    (let* ((pathname (world-server-restart-pathname configuration))
           (read     (symbol-function 'world-server--restart-mark-read))
           (identity (list :launcher-pid (current-process-id) :generation-id "replacement")))
      (world-server--restart-mark configuration
       :launcher-pid (world-restart-tests--ended-process-id) :generation-id "stale")
      (test-call-with-function-replacements
       (list (list 'world-server--restart-mark-read
                   (lambda (pathname)
                     (prog1 (funcall read pathname)
                       (let ((lease (lease-acquire (world-server-lock-pathname configuration))))
                         (unwind-protect
                              (world-server--restart-mark configuration
                               :launcher-pid (current-process-id) :generation-id "replacement")
                           (lease-release lease)))))))
       (lambda ()
         (test-assert (not (world-server-restarting-p configuration))
                      "the in-flight poll reports its stale observation")))
      (test-assert (world-server-restarting-p configuration)
                   "a stale poll cannot remove the owner's replacement marker")
      (let ((lease (world-server--lease-acquire configuration :restart identity)))
        (unwind-protect
             (progn
               (world-server--restart-unmark configuration
                :restart (list :launcher-pid (current-process-id) :generation-id "stale"))
               (test-assert (probe-file pathname) "rollback cannot remove a different restart's marker")
               (world-server--restart-unmark configuration :restart identity)
               (test-assert (not (probe-file pathname)) "the matching lease owner removes its own marker"))
          (lease-release lease)))))
  nil)

(-> world-restart-tests--handoff () null)
(defun world-restart-tests--handoff ()
  "Exercise the ready boundary and partial rollback without saving or launching a process."
  (dolist (stage '(:validation :marker :release :detach :save))
    (with-test-configuration (configuration)
      (configuration-ensure-directories configuration)
      (let* ((application            (make-instance 'application :configuration configuration :worker nil))
             (host                   (make-instance 'world-host :application application))
             (server                 (make-instance 'world-server :configuration configuration))
             (backend                (allocate-instance (find-class 'checkpoint-backend)))
             (restart                (list :server server :application application
                                           :generation-id "g-handoff" :launcher-pid (current-process-id)))
             (failure                (make-condition 'checkpoint-error :message "Injected handoff failure"
                                                     :stage ':save :pathname nil))
             (release                (symbol-function 'application-release-conversation-lease))
             (release-lease          (symbol-function 'conversation-lease-release))
             (*world-server-restart* nil)
             (*active-application*   nil)
             (caught                 nil))
        (setf (world-server-hosts server) (list host)
              (world-server-lease server) (world-server--lease-acquire configuration)
              (application-conversation-lease application)
              (conversation-lease-acquire configuration "handoff-test"))
        (unwind-protect
             (test-call-with-function-replacements
              (list
               (list 'world-server--quiesce-host-tools (lambda (host) (declare (ignore host)) nil))
               (list 'lisp-worker-manager-stop (lambda (worker) (declare (ignore worker)) nil))
               (list 'world-server--attach-telemetry (lambda (server) (declare (ignore server)) nil))
               (list 'telemetry-detach (lambda () (when (eq stage ':detach) (error failure))))
               (list 'conversation-lease-release
                     (lambda (lease)
                       (funcall release-lease lease)
                       (when (eq stage ':release)
                         (test-assert (and (eq (application-conversation-lease application) lease)
                                           (not (conversation-lease-held-p lease)))
                                      "the injected failure occurs before the released lease slot is cleared")
                         (error failure))))
               (list 'checkpoint-restart-save
                     (lambda (backend generation &key ready-function)
                       (declare (ignore backend))
                       (test-assert (and (world-server-lease server)
                                         (application-conversation-lease application)
                                         (not (probe-file (world-server-restart-pathname configuration))))
                                    "validation runs before ownership is released or restart is marked")
                       (when (eq stage ':validation) (error failure))
                       ;; Catch inside the backend, as its fatal-save handler does.
                       (handler-case
                           (funcall ready-function generation)
                         (checkpoint-error (condition)
                           (test-assert (and (world-server-lease server)
                                           (ls-flock:lease-held-p (world-server-lease server))
                                           (application-conversation-lease application)
                                           (conversation-lease-held-p (application-conversation-lease application))
                                           (not (probe-file (world-server-restart-pathname configuration))))
                                        "callback recovery completes before the backend handles its failure")
                           (error condition)))
                       (test-assert (and (world-server-running-p configuration)
                                         (null (world-server-lease server))
                                         (null (application-conversation-lease application))
                                         (equal (getf *world-server-restart* :generation-id) "g-handoff")
                                         (= (length (getf *world-server-restart* :leases)) 1))
                                    "the marked restart records released conversation ownership before saving")
                       (dolist (identity (list nil
                                             (list :generation-id "other" :launcher-pid (current-process-id))
                                             (list :generation-id "g-handoff" :launcher-pid (1+ (current-process-id)))))
                         (let ((refused-p nil))
                           (handler-case
                               (lease-release (world-server--lease-acquire configuration :restart identity))
                             (world-error () (setf refused-p t)))
                           (test-assert refused-p "fresh or mismatched starts cannot acquire a restarting world")))
                       (world-server--restart-reclaim-leases
                        server (getf *world-server-restart* :leases) :restart restart)
                       (test-assert (and (world-server-lease server)
                                         (application-conversation-lease application)
                                         (probe-file (world-server-restart-pathname configuration)))
                                    "the matching restart reclaims ownership without deleting its marker")
                       (error failure))))
              (lambda ()
                (handler-case
                    (world-server--restart-save
                     server :application application :backend backend :generation nil
                     :restart restart
                     :ready-function
                     (lambda (generation)
                       (declare (ignore generation))
                       (test-assert (and (world-server-lease server)
                                         (application-conversation-lease application))
                                    "the final-generation callback still holds both leases")
                       (world-server--restart-mark configuration
                        :launcher-pid (current-process-id) :generation-id "g-handoff")
                       (test-assert (world-server-running-p configuration)
                                    "marker publication overlaps world lease ownership")
                       (when (eq stage ':marker) (error failure))))
                  (checkpoint-error (condition) (setf caught condition)))
                (test-assert (and (eq caught failure)
                                  (world-server-lease server)
                                  (ls-flock:lease-held-p (world-server-lease server))
                                  (application-conversation-lease application)
                                  (conversation-lease-held-p (application-conversation-lease application))
                                  (null *world-server-restart*)
                                  (not (probe-file (world-server-restart-pathname configuration))))
                             (format nil "~A failure preserves the original condition and recovers ownership" stage))))
          (funcall release application)
          (when (world-server-lease server) (lease-release (world-server-lease server)))
          (world-server--restart-unmark configuration)))))
  nil)

(-> world-restart-tests--record-state (pathname list) list)
(defun world-restart-tests--record-state (pathname keys)
  "Read only small stage records and return their whitelisted scalar fields."
  (if (probe-file pathname)
      (with-open-file (stream pathname :element-type '(unsigned-byte 8))
        (if (> (file-length stream) 16384)
            (list :file (file-namestring pathname) :status ':oversized)
            (let ((record (snapshot-read pathname)))
              (list :file (file-namestring pathname)
                    :fields
                    (loop for key in keys
                          for value = (getf (rest record) key)
                          when (or (integerp value)
                                   (and (stringp value) (<= (length value) 128)))
                            append (list key value))))))
      (list :file (file-namestring pathname) :status ':absent)))

(-> world-restart-tests--file-state (pathname) list)
(defun world-restart-tests--file-state (pathname)
  "Return a stage file's name and byte length without reading its contents."
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (list :file (file-namestring pathname) :bytes (file-length stream))))

(-> world-restart-tests--diagnostics (configuration (integer 1) t) list)
(defun world-restart-tests--diagnostics (configuration old-pid process)
  "Collect bounded stage metadata without changing restart or lease state."
  (labels ((probe (function)
             "Keep an unavailable probe from hiding the checkpoint failure."
             (handler-case (funcall function)
               (error (condition)
                 (list :unavailable (type-of condition)))))

           (limited (pathnames)
             "Keep at most eight entries from a fixture-owned directory."
             (subseq pathnames 0 (min 8 (length pathnames)))))
    (list :original-pid       old-pid
          :original-alive-p   (probe (lambda () (platform-process-alive-p *platform* old-pid)))
          :owned-launch-pid   (probe (lambda () (when process
                                                 (platform-process-object-pid *platform* process))))
          :owned-tree-alive-p (probe (lambda () (when process
                                                 (platform-process-object-alive-p *platform* process))))
          :world-lease        (probe (lambda ()
                                       (multiple-value-list
                                          (ls-flock:file-lock-busy-p
                                           (world-server-lock-pathname configuration)))))
          :restart-marker
          (probe (lambda ()
                   (let* ((marker (world-restart-tests--record-state
                                   (world-server-restart-pathname configuration)
                                   '(:version :launcher-pid :created-at :generation-id)))
                          (pid    (getf (getf marker :fields) :launcher-pid)))
                     (append marker (list :launcher-alive-p
                                          (and (typep pid '(integer 1))
                                               (platform-process-alive-p *platform* pid)))))))
          :restart-envelopes
          (probe (lambda ()
                   (mapcar (lambda (pathname)
                             (world-restart-tests--record-state pathname '(:version :identifier :created-at)))
                           (limited (directory (merge-pathnames "restart-pointers/*.sexp"
                                                                (config :state-root configuration)))))))
          :generation-files
          (probe (lambda ()
                   (mapcar (lambda (directory)
                             (list :generation (first (last (pathname-directory directory)))
                                   :files      (mapcar #'world-restart-tests--file-state
                                                       (limited (uiop:directory-files directory)))))
                           (limited (uiop:subdirectories
                                     (merge-pathnames "generations/" (config :data-root configuration))))))))))

(-> world-restart-tests--checkpoint
    (configuration world-mux-connection &key (:channel-id string) (:process t))
    (values (option list) string))
(defun world-restart-tests--checkpoint (configuration connection &key channel-id process)
  "Request one checkpoint for CHANNEL-ID. Return the restarted world status, or NIL on timeout.
The second value is the operation ID, even if the request lost its reply."
  (let* ((before         (world-mux-call connection ':status))
         (old-pid        (getf before :pid))
         (old-transition (getf before :transition-id))
         (status         nil))
    (check-type old-pid (integer 1))
    (let* ((ticket (world-mux-begin-call connection ':checkpoint :channel-id channel-id))
           (transition
             (handler-case
                 (progn (world-mux-await-call connection ticket) nil)
               (world-mux-interrupted (condition)
                 (or (world-mux-interrupted-reconnect-id condition) (error condition)))))
           (restarted-p
             (task-tests--wait-until
              (lambda ()
                (unless (probe-file (world-server-restart-pathname configuration))
                  (setf status (world-startup-status configuration))
                  (let ((pid        (getf status :pid))
                        (identifier (getf status :transition-id)))
                    (and (typep pid '(integer 1))
                         (not (eql pid old-pid))
                         (non-empty-string-p identifier)
                         (not (equal identifier old-transition))
                         (or (null transition) (equal identifier transition))))))
              180)))
      (test-assert restarted-p
                   (if restarted-p
                       "A new process served the world after the checkpoint."
                       (format nil "The world did not restart after the checkpoint.~%~S~%~A"
                               (world-restart-tests--diagnostics configuration old-pid process)
                               (world-restart-tests--logs configuration))))
      (values (when restarted-p status) (world-mux-ticket-operation-id ticket)))))

(-> world-restart-tests--check-checkpoint-receipt (world-mux-connection string string) null)
(defun world-restart-tests--check-checkpoint-receipt (connection channel operation-id)
  "Check that the checkpoint receipt survives reconnect and that a duplicate returns it."
  (let* ((fields  (list :operation-id operation-id))
         (receipt (world-mux-call connection ':operation-status :fields fields))
         (result  (getf (getf receipt :outcome) :result)))
    (test-assert (and (eq (getf receipt :status) ':settled) (non-empty-string-p (getf result :message)))
                 (format nil "The checkpoint request has a successful receipt after reconnect: ~S." receipt))
    (when result
      (test-assert (equal (world-mux-call connection ':checkpoint :channel-id channel :fields fields) result)
                   "The duplicate checkpoint request returned the original receipt.")))
  nil)

(-> world-restart-tests--logs (configuration) string)
(defun world-restart-tests--logs (configuration)
  "Return the tails of CONFIGURATION's detached process logs, to explain a failed restart."
  (with-output-to-string (output)
    (dolist (pathname (directory (merge-pathnames "logs/*.log"
                                                (world-endpoint-directory configuration))))
      (let ((text (uiop:read-file-string pathname)))
        (format output "~&--- ~A~%~A~%" (file-namestring pathname)
                (subseq text (max 0 (- (length text) 4000))))))))

(-> world-restart-tests--conversation-held-p (configuration string) boolean)
(defun world-restart-tests--conversation-held-p (configuration identifier)
  "Return true when another process holds the lease on conversation IDENTIFIER."
  (handler-case
      (progn
        (conversation-lease-release (conversation-lease-acquire configuration identifier))
        nil)
    (conversation-in-use ()
      t)))

(-> world-restart-tests--start (configuration) list)
(defun world-restart-tests--start (configuration)
  "Start an owned world server under the Lisp launcher and return the locator."
  (configuration-ensure-directories configuration)
  (with-open-file (stream (configuration-user-init-path configuration)
                          :direction ':output :if-exists ':supersede
                          :external-format ':utf-8)
    ;; Select the Windows checkpoint behavior and skip the source check in this fixture.
    (write-string "(setf (config :onboarding-p) nil
        (config :telemetry-enabled-p) nil)
(defmethod platform-supports-p :around (platform (capability (eql :restartable-image-saver)))
  (declare (ignore platform))
  t)
(defun checkpoint--source-snapshot (configuration &key allow-dirty-p)
  (declare (ignore allow-dirty-p))
  (source-revision (make-source-provenance (config :source-root configuration))))
(defun checkpoint--revalidate-source (configuration commit &key allow-dirty-p)
  (declare (ignore configuration commit allow-dirty-p))
  nil)" stream)
    (terpri stream)
    (write '(defparameter *world-restart-test-native-itimer*
              (let ((symbol (find-symbol "ITIMER-EMULATION-DEINIT" "SB-IMPL")))
                (when (and symbol (fboundp symbol)) (symbol-function symbol)))
              "The original timer teardown, retained to check each saved heap.")
           :stream stream :readably t)
    (terpri stream))
  (test-call-with-function-replacements
   (list (list 'platform-session-launch-command
               (lambda (platform source-root)
                 (declare (ignore platform))
                 (list (sbcl-command) "--noinform"
                       "--no-userinit" "--no-sysinit" "--script"
                       (namestring (merge-pathnames "script/launcher.lisp" source-root))))))
   (lambda () (world-startup-spawn-fresh configuration))))

(define-condition world-restart-test-cleanup-error (error)
  ((failures :initarg       :failures
             :reader        world-restart-test-cleanup-failures
             :documentation "Cleanup conditions, in operation order."))
  (:documentation "One or more fixture cleanup operations failed after every launch was attempted.")
  (:report (lambda (condition stream)
             (format stream "Restart fixture cleanup encountered ~D failures:~{~%~A~}"
                     (length (world-restart-test-cleanup-failures condition))
                     (world-restart-test-cleanup-failures condition)))))

(-> world-restart-tests--stop (configuration list) null)
(defun world-restart-tests--stop (configuration launches)
  "Reap every retained launch before reporting accumulated cleanup failures."
  (let ((failures nil))
    (labels ((attempt (function)
               "Return FUNCTION's result and record any error."
               (handler-case (funcall function)
                 (error (condition)
                   (push condition failures)
                   nil))))
      (let ((stopped-p
              (and launches
                   (attempt (lambda ()
                              (eq (getf (world-startup-call configuration ':stop) :status) ':stopped))))))
        (dolist (launch launches)
          (let* ((process  (first launch))
                 (pathname (rest launch))
                 (reaped-p
                   (if (and stopped-p
                            (attempt (lambda ()
                                       ;; Leave time for handoff cancellation and the five-second reap.
                                       (task-tests--wait-until
                                        (lambda () (not (world-startup--replacement-alive-p process pathname))) 4))))
                       (attempt (lambda () (platform-wait-process *platform* process) t))
                       (attempt (lambda () (world-startup--stop-replacement process pathname))))))
            (when reaped-p
              (attempt (lambda () (platform-release-process *platform* process))))))))
    (when failures
      (error 'world-restart-test-cleanup-error :failures (nreverse failures))))
  nil)

(-> world-restart-tests--call-with-owned-launch (configuration function &key (:root (option pathname))) t)
(defun world-restart-tests--call-with-owned-launch (configuration function &key root)
  "Call FUNCTION with a launch lookup. Delete ROOT after reaping all owned launches."
  (let ((launch     *world-startup-launch-function*)
        (release    (symbol-function 'platform-release-process))
        (launches   nil)
        (finished-p nil))
    (unwind-protect
         (multiple-value-prog1
             (let ((*world-startup-launch-function*
                     (lambda (&rest arguments)
                       (let ((process (apply launch arguments)))
                         (push (cons process (getf (rest arguments) :handoff-pathname)) launches)
                         process))))
               (test-call-with-function-replacements
                (list (list 'platform-release-process
                            (lambda (platform process)
                              (unless (assoc process launches :test #'eq)
                                (funcall release platform process)))))
                (lambda () (funcall function (lambda () (first (first launches)))))))
           (setf finished-p t))
      (handler-case
          (progn
            (world-restart-tests--stop configuration launches)
            (when root
              (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
        (error (condition)
          (when root
            (format *error-output* "~&Restart fixture root retained at ~A.~%" root))
          (if finished-p
              (error condition)
              (format *error-output* "~&Restart fixture cleanup failed: ~A~%" condition)))))))

(-> test-world-server-restart-owned-cleanup () null)
(defun test-world-server-restart-owned-cleanup ()
  "Test that cleanup reaps owned launches on normal return and nonlocal exit."
  (with-test-configuration (configuration root)
    (dolist (stop-p '(nil t))
      (let* ((owned                           (list ':owned))
             (other                           (list ':other))
             (ticket                          (merge-pathnames "handoff.sexp" root))
             (events                          nil)
             (*world-startup-launch-function* (lambda (&rest arguments)
                                                (declare (ignore arguments))
                                                owned)))
        (test-call-with-function-replacements
         (list (list 'world-startup-call
                     (lambda (configuration operation &key fields)
                       (declare (ignore configuration fields))
                       (when stop-p
                         (push operation events)
                         (list :status ':stopped))))
               (list 'world-startup--replacement-alive-p
                     (lambda (process pathname)
                       (declare (ignore process pathname))
                       (not (member ':stop events))))
               (list 'world-startup--stop-replacement
                     (lambda (process pathname)
                       (push (list ':reap process pathname) events)
                       t))
               (list 'platform-wait-process
                     (lambda (platform process)
                       (declare (ignore platform))
                       (push (list ':wait process) events)))
               (list 'platform-release-process
                     (lambda (platform process)
                       (declare (ignore platform))
                       (push (list ':release process) events))))
         (lambda ()
           (catch 'fixture-exit
             (world-restart-tests--call-with-owned-launch
              configuration
              (lambda (launch-process)
                (let ((process (funcall *world-startup-launch-function* configuration :handoff-pathname ticket)))
                  (platform-release-process *platform* process)
                  (test-assert (and (eq process (funcall launch-process)) (null events))
                               "the fixture retains access to the launch after handoff")
                  (platform-release-process *platform* other)
                  (unless stop-p
                    (throw 'fixture-exit nil))))))))
        (test-assert (equal (reverse events)
                            (append (list (list ':release other))
                                    (if stop-p
                                        (list ':stop (list ':wait owned))
                                        (list (list ':reap owned ticket)))
                                    (list (list ':release owned))))
                     "cleanup waits for STOP or reaps the launch using the handoff ticket"))))
  nil)

(-> test-world-server-restart-cleanup-failures () null)
(defun test-world-server-restart-cleanup-failures ()
  "Test that failed cleanup preserves the root and any error from the body."
  (with-test-configuration (configuration root)
    (dolist (stage '(:stop :probe :reap :wait :release))
      (dolist (body-fails-p '(nil t))
        (let* ((first-launch   (list ':first))
               (faulty-launch  (list ':faulty))
               (pending        (list first-launch faulty-launch))
               (fixture-root   (test-make-temporary-root root))
               (ticket         (merge-pathnames "handoff.sexp" fixture-root))
               (events         nil)
               (cleanup-error  (make-condition 'platform-error :operation stage
                                                               :message   "Injected cleanup failure."))
               (body-error     (make-condition 'platform-error :operation ':fixture-body
                                                               :message   "Injected body failure."))
               (*error-output* (make-string-output-stream))
               (*world-startup-launch-function*
                 (lambda (&rest arguments)
                   (declare (ignore arguments))
                   (pop pending))))
          (labels ((record (operation process)
                     "Record an attempted cleanup operation and inject the selected failure."
                     (push (list operation process) events)
                     (when (and (eq process faulty-launch) (eq operation stage))
                       (error cleanup-error))))
            (test-call-with-function-replacements
             (list (list 'world-startup-call
                         (lambda (configuration operation &key fields)
                           (declare (ignore configuration fields))
                           (record operation faulty-launch)
                           (when (member stage '(:probe :wait))
                             (list :status ':stopped))))
                   (list 'world-startup--replacement-alive-p
                         (lambda (process pathname)
                           (declare (ignore pathname))
                           (record ':probe process)
                           nil))
                   (list 'world-startup--stop-replacement
                         (lambda (process pathname)
                           (declare (ignore pathname))
                           (record ':reap process)
                           t))
                   (list 'platform-wait-process
                         (lambda (platform process)
                           (declare (ignore platform))
                           (record ':wait process)))
                   (list 'platform-release-process
                         (lambda (platform process)
                           (declare (ignore platform))
                           (record ':release process))))
             (lambda ()
               (let ((observed
                       (handler-case
                           (world-restart-tests--call-with-owned-launch
                            configuration
                            (lambda (launch-process)
                              (declare (ignore launch-process))
                              (funcall *world-startup-launch-function* configuration :handoff-pathname ticket)
                              (funcall *world-startup-launch-function* configuration :handoff-pathname ticket)
                              (when body-fails-p
                                (error body-error)))
                            :root fixture-root)
                         (error (condition) condition))))
                 (test-assert (if body-fails-p
                                  (eq observed body-error)
                                  (and (typep observed 'world-restart-test-cleanup-error)
                                       (member cleanup-error
                                               (world-restart-test-cleanup-failures observed)
                                               :test #'eq)))
                              "cleanup reports the failure without replacing an error from the body")
                 (test-assert (and (uiop:directory-exists-p fixture-root)
                                   (find (list ':release first-launch) events :test #'equal))
                              "failed cleanup retains the root and releases the other reaped launch")))))))))
  nil)

(-> world-restart-tests--check-resumed-runtime
    (world-mux-connection world-mux-route &key (:iteration (integer 1)) (:events function)) null)
(defun world-restart-tests--check-resumed-runtime (connection route &key iteration events)
  "Check the timer teardown and scheduling of the resumed server through ROUTE."
  (let* ((text       (format nil "(progn
   (let ((symbol (find-symbol \"ITIMER-EMULATION-DEINIT\" \"SB-IMPL\")))
     (assert (if (and symbol (fboundp symbol))
                 (and (functionp *world-restart-test-native-itimer*)
                      (eq (symbol-function symbol) *world-restart-test-native-itimer*))
                 (null *world-restart-test-native-itimer*))))
   (let ((timer (sb-ext:make-timer (lambda () nil))))
     (unwind-protect
          (progn (sb-ext:schedule-timer timer 3600)
                 (assert (sb-ext:timer-scheduled-p timer)))
       (sb-ext:unschedule-timer timer)))
   (+ 4100 ~D))" iteration))
         (reply      (world-mux-call connection ':submit :channel-id (world-mux-route-channel-id route)
                                                        :route       route
                                                        :fields      (list :text text)))
         (identifier (getf reply :submission-id))
         (outcome    nil)
         (expected   (format nil "~D" (+ 4100 iteration))))
    (check-type identifier string)
    (task-tests--wait-until
     (lambda ()
       (loop for event in (funcall events)
             for fields = (rest event)
             for data = (getf fields :data)
             when (and (eq (getf fields :topic) ':work-finished)
                       (equal identifier (getf data :submission-id)))
               return (setf outcome (getf data :outcome))))
     60)
    (test-assert (eq outcome ':done)
                 (format nil "The resumed server completed submission ~A: ~S." identifier outcome))
    (test-assert
     (loop for event in (funcall events)
           for fields = (rest event)
           thereis (and (eq (getf fields :topic) ':transcript)
                        (some (lambda (record)
                                (and (eq (getf record :kind) ':output)
                                     (equal (getf (getf record :data) :text) expected)))
                              (getf (getf fields :data) :records))))
     (format nil "The resumed server returned ~A in the live transcript after scheduling a timer." expected)))
  nil)

(-> world-restart-tests--call-with-roots (function) t)
(defun world-restart-tests--call-with-roots (function)
  "Call FUNCTION with a configuration, a private root, and a launch lookup."
  (let ((root          (test-make-temporary-root))
        (transferred-p nil))
    (unwind-protect
         (test-call-with-environment
          (append
           (loop for (variable directory) in '(("XDG_CONFIG_HOME" "config/")
                                               ("XDG_DATA_HOME" "data/")
                                               ("XDG_STATE_HOME" "state/")
                                               ("XDG_CACHE_HOME" "cache/"))
                 collect (list variable (namestring (merge-pathnames directory root))))
           (list (list "AUTOLITH_ACTIVE_CORE" (uiop:getenv "AUTOLITH_TEST_ACTIVE_CORE"))
                 (list "AUTOLITH_SOURCE_ROOT" (namestring (asdf:system-source-directory :autolith)))
                 (list "AUTOLITH_SBCL" (sbcl-command))
                 (list "AUTOLITH_SITE_CONFIG_ROOT" nil)
                 (list "AUTOLITH_RECOVERED" nil)))
          (lambda ()
            (let ((configuration (configuration-create :defer-provider-validation-p t)))
              (setf transferred-p t)
              (world-restart-tests--call-with-owned-launch
               configuration (lambda (launch-process) (funcall function configuration root launch-process))
               :root root))))
      (unless transferred-p
        (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))))

(-> world-restart-tests--check-catalogue (t list string) null)
(defun world-restart-tests--check-catalogue (connection before connection-id)
  "Test that pre-restart continuations expire and new pages have higher revisions."
  (let* ((old-revision (getf before :revision))
         (stale        (world-mux-call connection ':catalogue :connection-id connection-id
                                                              :fields        (list :revision          old-revision
                                                                                   :topology-revision (getf before :topology-revision)
                                                                                   :offset            (getf before :next-offset))))
         (fresh        (world-mux-call connection ':catalogue :connection-id connection-id
                                                              :fields        (list :revision old-revision :limit 1))))
    (test-assert (and (getf stale :stale-p) (> (getf stale :revision) old-revision)
                      (getf fresh :records) (> (getf fresh :revision) old-revision)
                      (> (getf fresh :topology-revision) (getf before :topology-revision)))
                 "The resumed server rejects the old continuation and serves a new first page."))
  nil)

(-> test-world-server-restart-checkpoint () null)
(defun test-world-server-restart-checkpoint ()
  "Test that a launcher restarts the world from two saved heaps and that one route works after both restarts."
  (with-platform-capability (':detached-sessions "a launcher-supervised world server restart")
    (world-restart-tests--call-with-roots
     (lambda (configuration root launch-process)
       (let* ((cores      (merge-pathnames "generations/*/autolith.core" (config :data-root configuration)))
              (lock       (make-lock "Autolith restart test observations"))
              (events     nil)
              (ready      nil)
              (connection (world-mux-connect (world-restart-tests--start configuration))))
         (unwind-protect
              (multiple-value-bind (channel started-p incarnation) (world-client-open connection :directory root)
                (declare (ignore started-p))
                (let ((route
                        (world-mux-subscribe
                         connection :channel-id     channel
                                    :topics         '(:work-finished :transcript)
                                    :fields         (list :incarnation incarnation)
                                    :event-function (lambda (event)
                                                      (with-lock-held (lock) (push event events)))
                                    :ready-function (lambda (cut connection-id)
                                                      (with-lock-held (lock)
                                                        (setf ready (cons connection-id (getf cut :status))))))))
                  (dotimes (index 2)
                    (let ((old-id    (with-lock-held (lock) (first ready)))
                          (old-cores (directory cores))
                          (old-page  (world-mux-call connection ':catalogue :fields (list :limit 1)))
                          (renewed   nil))
                      (assert (getf old-page :next-offset))
                      (multiple-value-bind (status operation-id)
                          (world-restart-tests--checkpoint configuration connection :channel-id channel
                                                                                   :process     (funcall launch-process))
                        (unless status (return))
                        (test-assert (set-difference (directory cores) old-cores :test #'equal)
                                     "The launcher published a new saved core.")
                        (test-assert (and (world-server-running-p configuration)
                                          (world-restart-tests--conversation-held-p configuration channel))
                                     "The restarted server holds the world and conversation leases.")
                        (task-tests--wait-until
                         (lambda ()
                           (with-lock-held (lock)
                             (unless (equal old-id (first ready))
                               (setf renewed ready))))
                         60)
                        (test-assert (and renewed (member (rest renewed) '(:resumed :reset-required)))
                                     (format nil "The route reached a new ready cut after checkpoint ~D: ~S."
                                             (1+ index) (rest renewed)))
                        (unless renewed (return))
                        (let ((rejoined (world-mux-call connection ':status :connection-id (first renewed))))
                          (test-assert (equal (getf rejoined :transition-id) (getf status :transition-id))
                                       "The logical connection rejoined the process that took over the world."))
                        (world-restart-tests--check-checkpoint-receipt connection channel operation-id)
                        (world-restart-tests--check-catalogue connection old-page (first renewed))
                        (world-restart-tests--check-resumed-runtime
                         connection route :iteration (1+ index)
                                          :events    (lambda () (with-lock-held (lock) (copy-list events)))))))))
           (world-mux-close connection))))))
  nil)
