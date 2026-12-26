(in-package #:autolith)

;;;; -- ACP Launcher Fixture --

(-> acp-launcher-tests--call-with-roots (pathname function &key (:reuse-cache-p boolean)) t)
(defun acp-launcher-tests--call-with-roots (root function &key reuse-cache-p)
  "Run FUNCTION with isolated process configuration and optionally reuse the build cache."
  (test-call-with-environment
   (list (list "XDG_CONFIG_HOME" (namestring (merge-pathnames "config/" root)))
         (list "XDG_DATA_HOME" (namestring (merge-pathnames "data/" root)))
         (list "XDG_STATE_HOME" (namestring (merge-pathnames "state/" root)))
         (list "XDG_CACHE_HOME" (if reuse-cache-p
                                    (if (uiop:getenv "AUTOLITH_TEST_BUILD_CACHE")
                                        (uiop:getenvp "AUTOLITH_TEST_BUILD_CACHE")
                                        (uiop:getenv "XDG_CACHE_HOME"))
                                    (namestring (merge-pathnames "cache/" root))))
         (list "AUTOLITH_SITE_CONFIG_ROOT" nil)
         (list "AUTOLITH_SBCL" (sbcl-command)))
   function))

(define-condition acp-launcher-test-failure (error)
  ((cause :initarg :cause :reader acp-launcher-test-failure-cause
          :documentation "The original initialization or cleanup condition.")
   (exit-code :initarg :exit-code :reader acp-launcher-test-failure-exit-code
              :documentation "The child's reaped exit status, if available.")
   (stderr :initarg :stderr :reader acp-launcher-test-failure-stderr
           :documentation "A bounded tail of retained child diagnostics."))
  (:documentation "A source-launcher failure with its subprocess diagnostics.")
  (:report (lambda (condition stream)
             (format stream "ACP launcher initialization failed: ~A~%Child exit: ~S~%Stderr:~%~A"
                     (acp-launcher-test-failure-cause condition)
                     (acp-launcher-test-failure-exit-code condition)
                     (acp-launcher-test-failure-stderr condition)))))

(-> acp-launcher-tests--initialize
    (string &key (:arguments list) (:directory pathname) (:timeout real)
                 (:new-session-p boolean)) hash-table)
(defun acp-launcher-tests--initialize (program &key arguments
                                                   (directory *default-pathname-defaults*)
                                                   (timeout 180) new-session-p)
  "Initialize PROGRAM over standard I/O, optionally create a session, and return initialization."
  (let ((channel (agentcomms:acp-launch-agent program
                                             :arguments arguments
                                             :directory directory))
        (client  (make-instance 'agentcomms:acp-client))
        (result  nil)
        (failure nil))
    (unwind-protect
         (handler-case
              (progn
                (agentcomms:acp-client-connect client channel)
                (setf result (agentcomms:client-initialize client :timeout timeout))
                (when new-session-p
                  (agentcomms:client-new-session client (namestring directory))))
           (serious-condition (condition)
             (setf failure condition)))
      (handler-case
          (unwind-protect
               (when (agentcomms:acp-client-connection client)
                 (agentcomms:connection-close (agentcomms:acp-client-connection client)))
            (agentcomms:channel-close channel))
        (serious-condition (condition)
          (unless failure (setf failure condition)))))
    (when failure
      (let ((diagnostics (agentcomms:acp-process-channel-stderr-text channel)))
        (error 'acp-launcher-test-failure
               :cause failure :exit-code (agentcomms:acp-process-channel-exit-code channel)
               :stderr (subseq diagnostics (max 0 (- (length diagnostics) 8192))))))
    result))

(-> acp-launcher-tests--world-log-markers (vector integer) list)
(defun acp-launcher-tests--world-log-markers (octets end)
  "Return fixed labels for known markers present in the detached log sample."
  (let* ((handoff-path "The world-terminal handoff path is unavailable or outside private state.")
         (bare-line    (utf8-string-to-octets (format nil "~A~%" handoff-path))))
    (append
     ;; This hypothesis requires an exact, complete log, not a matching prefix or tail.
     (when (and (= end (length octets) (length bare-line))
                (not (mismatch bare-line octets :end2 end)))
       (list "bare-handoff-path-line"))
     (loop for (marker label) in
             `(("Loading Autolith for its preloaded active image" "image-loading")
               ("Installed preloaded active image" "image-installed")
               ("No such file or directory" "missing-file")
               ("MISSING-COMPONENT" "missing-component")
               ("Permission denied" "permission-denied")
               ("Operation not permitted" "operation-not-permitted")
               ("Address already in use" "address-in-use")
               ("SOCKET-ERROR" "socket-error")
               ("Unhandled " "unhandled-condition")
               ("Autolith bootstrap failed with status " "launcher-bootstrap-failed")
               ("No executable SBCL runtime is available." "launcher-runtime-unavailable")
               ("Unknown option --world-startup of kind " "startup-option-unknown")
               ("! Autolith could not start: " "startup-failure")
               (,handoff-path "handoff-path-unavailable")
               ("The world-terminal handoff record is malformed." "handoff-record-malformed")
               ("The world-terminal handoff record could not be read." "handoff-record-unreadable")
               ("The handoff ticket was cancelled before startup." "handoff-claim-cancelled")
               ("The detached world-terminal replacement could not create a new session." "handoff-detach-failed"))
           when (search (utf8-string-to-octets marker) octets :end2 end)
             collect label))))

(-> acp-launcher-tests--report-world-log (pathname pathname) null)
(defun acp-launcher-tests--report-world-log (pathname root)
  "Report bounded marker evidence from one regular log inside ROOT."
  (handler-case
      (if (eq ':file (ls-compat.files:confined-path-inspection-status
                      (ls-compat.files:confined-path-inspect pathname root :root-policy ':root-inclusive)))
          (with-open-stream (input (platform-open-regular-file *platform* pathname :follow-links-p nil))
            (let* ((size   (file-length input))
                   (start  (max 0 (- size 16384)))
                   (octets (make-array (- size start) :element-type '(unsigned-byte 8))))
              (unless (file-position input start)
                (error 'file-error :pathname pathname))
              (let* ((scanned (read-sequence octets input))
                     (markers (acp-launcher-tests--world-log-markers octets scanned)))
                (format *error-output* "~&ACP detached log: bytes=~D scanned=~D tail-only=~:[no~;yes~] markers:~{ ~A~}~%"
                        size scanned (plusp start) (or markers '("none"))))))
          (format *error-output* "~&ACP detached log: unavailable~%"))
    (serious-condition ()
      (format *error-output* "~&ACP detached log: unavailable~%")))
  nil)

(-> acp-launcher-tests--report-world-logs (configuration pathname) null)
(defun acp-launcher-tests--report-world-logs (configuration root)
  "Report at most four fixture log entries without exposing their names or contents."
  (let* ((directory  (merge-pathnames "logs/" (world-endpoint-directory configuration)))
         (inspection (ls-compat.files:confined-path-inspect directory root :root-policy ':root-inclusive)))
    (case (ls-compat.files:confined-path-inspection-status inspection)
      (:directory
       (multiple-value-bind (entries more-p)
           (platform-list-directory *platform* directory :limit 4)
         (format *error-output* "~&ACP detached log directory: entries=~D capped=~:[no~;yes~]~%"
                 (length entries) more-p)
         (dolist (entry entries)
           (when (and (= (length entry) 16)
                      (string= entry ".log" :start1 12)
                      (every (lambda (character) (find character "0123456789ABCDEF"))
                             (subseq entry 0 12)))
             (acp-launcher-tests--report-world-log (merge-pathnames entry directory) root)))))
      (:missing
       (format *error-output* "~&ACP detached log directory: missing~%"))
      (otherwise
       (format *error-output* "~&ACP detached log directory: unavailable~%"))))
  nil)

(-> acp-launcher-tests--initialize-with-caller-environment (string) hash-table)
(defun acp-launcher-tests--initialize-with-caller-environment (program)
  "Create an ACP session and observe restored ASDF values from executable user init."
  ;; Use the short, owned fixture root so the default management socket fits on Darwin.
  (test-call-with-temporary-root
   (lambda (root)
     (acp-launcher-tests--call-with-roots
      root
      (lambda ()
        (let* ((configuration (configuration-create :defer-provider-validation-p t))
               (observation   (merge-pathnames "caller-environment.sexp" root))
               (registry      (namestring (merge-pathnames "caller//:" root))))
          (ensure-directories-exist (merge-pathnames "caller/" root))
          (with-open-file (stream (ensure-directories-exist
                                   (configuration-user-init-path configuration))
                                  :direction :output :if-exists :supersede)
            (write `(with-open-file (output ,(namestring observation)
                                           :direction :output :if-exists :supersede)
                      (write (list (uiop:getenv "CL_SOURCE_REGISTRY")
                                   (uiop:getenv "ASDF_OUTPUT_TRANSLATIONS")
                                   (uiop:getenv "AUTOLITH_CALLER_CL_SOURCE_REGISTRY_STATE")
                                   (uiop:getenv "AUTOLITH_CALLER_ASDF_OUTPUT_TRANSLATIONS_STATE"))
                             :stream output))
                   :stream stream))
          (with-test-environment (("CL_SOURCE_REGISTRY" registry)
                                  ("ASDF_OUTPUT_TRANSLATIONS" "")
                                  ("AUTOLITH_CALLER_CL_SOURCE_REGISTRY_STATE" nil)
                                  ("AUTOLITH_CALLER_ASDF_OUTPUT_TRANSLATIONS_STATE" nil)
                                  ("AUTOLITH_ACTIVE_CORE" (uiop:getenv "AUTOLITH_TEST_ACTIVE_CORE")))
            (unwind-protect
                 (let ((result
                         (handler-bind
                             ((acp-launcher-test-failure
                                (lambda (condition)
                                  (declare (ignore condition))
                                  (handler-case
                                      (acp-launcher-tests--report-world-logs configuration root)
                                    (serious-condition () nil)))))
                           (acp-launcher-tests--initialize
                            program :arguments '("acp") :directory root :new-session-p t))))
                   (with-open-file (stream observation)
                     (let ((*read-eval* nil))
                       (assert (equal (list registry "" nil nil) (read stream)))))
                   result)
              (world-startup-call configuration ':stop)))))))))
