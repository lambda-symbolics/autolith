(in-package #:autolith)

;;;; -- ACP Launcher --

(-> acp-launcher-tests--run-parser (&rest string) (values string string integer))
(defun acp-launcher-tests--run-parser (&rest arguments)
  "Run the shared shell launcher parser and return its exported state."
  (let* ((script  (asdf:system-relative-pathname :autolith
                                                "script/launcher-cli.sh"))
         (quoted  (mapcar (lambda (argument)
                            (format nil "'~A'" argument))
                          arguments))
         (command (format nil
                          "source ~A; autolith_launcher_parse source ~{~A ~}; printf '%s\\n' \"$from_source_requested\" \"$recovery_requested\" \"$update_requested\" \"$uninstall_requested\" \"$data_requested\" \"$acp_requested\" \"${remaining_arguments[*]}\""
                          (namestring script) quoted)))
    (uiop:run-program (list "bash" "-c" command)
                      :output       :string
                      :error-output :string)))

(-> test-acp-launcher-forwards-pristine-and-permissions () null)
(defun test-acp-launcher-forwards-pristine-and-permissions ()
  "Exercise forwarding of ACP pristine selection and permission arguments."
  (with-test-fixture (':posix-shell "shared shell launcher parser")
    (let ((lines (uiop:split-string
                  (acp-launcher-tests--run-parser "--pristine" "acp" "--permissions" "auto")
                  :separator '(#\Newline))))
      (test-assert (equal (subseq lines 0 5) '("true" "false" "false" "false" "false"))
                   "pristine selects source mode")
      (test-assert (equal (seventh lines) "--pristine acp --permissions auto")
                   "the launcher forwards protocol arguments verbatim")))
  nil)

(-> test-acp-launcher-terminator-preserves-acp-arguments () null)
(defun test-acp-launcher-terminator-preserves-acp-arguments ()
  "Exercise the application argument terminator through the shared launcher parser."
  (with-test-fixture (':posix-shell "shared shell launcher parser")
    (let ((lines (uiop:split-string
                  (acp-launcher-tests--run-parser "acp" "--" "--pristine" "--permissions" "full")
                  :separator '(#\Newline))))
      (test-assert (equal (subseq lines 0 5) '("false" "false" "false" "false" "false"))
                   "options after the terminator belong to the application")
      (test-assert (equal (seventh lines) "acp -- --pristine --permissions full")
                   "the application receives the terminated argument sequence")))
  nil)

(-> test-acp-launcher-detects-command-not-option-values () null)
(defun test-acp-launcher-detects-command-not-option-values ()
  "Select protocol diagnostic routing only for the ACP application command."
  (with-test-fixture (':posix-shell "shared shell launcher parser")
    (dolist (case '((("acp") t)
                    (("--pristine" "acp") t)
                    (("--permissions" "auto" "acp") t)
                    (("acp" "--" "--pristine") t)
                    (("--model" "custom/model" "acp") t)
                    (("--provider" "custom" "--model" "shared" "acp") t)
                    (("--model" "acp") nil)
                    (("--provider" "acp") nil)
                    (("--permissions" "acp") nil)
                    (("replay" "acp") nil)))
      (destructuring-bind (arguments expected) case
        (let ((lines (uiop:split-string
                      (apply #'acp-launcher-tests--run-parser arguments)
                      :separator '(#\Newline))))
          (test-assert (eql (not (null (string= "true" (sixth lines)))) expected)
                       "ACP routing follows the command, not an operand")))))
  nil)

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

(-> test-acp-launcher-caller-environment () null)
(defun test-acp-launcher-caller-environment ()
  "Observe caller values after dependency loading through a real ACP launch."
  (with-test-fixture (':posix-shell "ACP caller environment")
    (let ((result (acp-launcher-tests--initialize-with-caller-environment
                   (namestring (asdf:system-relative-pathname :autolith "bin/autolith")))))
      (test-assert (equal "autolith" (agentcomms:json-get
                                      (agentcomms:json-get result "agentInfo") "name"))
                   "ACP initializes after caller environment restoration")))
  nil)

(-> test-acp-launcher-source-stdio-roundtrip () null)
(defun test-acp-launcher-source-stdio-roundtrip ()
  "Initialize through the real source launcher and require a clean protocol response."
  (test-call-with-temporary-root
   (lambda (root)
     (acp-launcher-tests--call-with-roots
      root
      (lambda ()
        (world-server-tests--call-with-server
         (main--world-configuration)
         (lambda (server)
           (declare (ignore server))
           (let ((result
                   (acp-launcher-tests--initialize
                    (sbcl-command)
                    :arguments (list "--noinform" "--no-sysinit" "--no-userinit" "--script"
                                     (namestring (asdf:system-relative-pathname
                                                  :autolith "script/launcher.lisp"))
                                     "--from-source" "acp")
                    :directory root)))
             (test-assert
              (equal "autolith" (agentcomms:json-get
                                 (agentcomms:json-get result "agentInfo") "name"))
              "the source launcher emits JSON-RPC without preceding diagnostics")
             (test-assert
              (agentcomms:acp-capability-enabled-p
               (agentcomms:json-get result "agentCapabilities") "loadSession")
              "the subprocess advertises durable session loading")))))
      ;; Measure the protocol exchange without rebuilding all dependencies.
      :reuse-cache-p t)))
  nil)

(-> test-acp-pristine-refused () null)
(defun test-acp-pristine-refused ()
  "Test that pristine ACP starts are rejected."
  (test-assert (handler-case (progn (main-dispatch '("--pristine" "acp")) nil)
                 (configuration-error () t))
               "Pristine ACP starts signal CONFIGURATION-ERROR.")
  nil)

(-> test-acp-launcher-failure-keeps-stdout-clean () null)
(defun test-acp-launcher-failure-keeps-stdout-clean ()
  "A failed ACP invocation exits with stderr diagnostics rather than recovery UI."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (acp-launcher-tests--call-with-roots
     root
     (lambda ()
       (multiple-value-bind (output diagnostics status)
           (uiop:run-program
            (list (sbcl-command) "--noinform" "--no-sysinit" "--no-userinit"
                  "--script" (namestring (asdf:system-relative-pathname
                                          :autolith "script/launcher.lisp"))
                  "--from-source" "--pristine" "acp" "--permissions" "invalid")
            :directory root :input nil :output ':string :error-output ':string
            :ignore-error-status t)
         (test-assert (not (zerop status)) "invalid ACP options produce a failing process status")
         (test-assert (zerop (length output)) "startup failures emit no non-protocol stdout")
         (test-assert (plusp (length diagnostics)) "startup diagnostics are on stderr")))))
  nil)

(-> test-protocol-launcher-exit-status () null)
(defun test-protocol-launcher-exit-status ()
  "Test that the shell launcher forwards protocol arguments, streams and exit status."
  (with-test-fixture (':posix-shell "the stable shell launcher")
    (with-test-configuration (configuration root)
      (declare (ignore configuration))
      (let ((fake-sbcl (merge-pathnames "bin/fake-sbcl" root))
            (log       (merge-pathnames "calls.log" root)))
        (recovery-tests--write-executable
         fake-sbcl
         "#!/bin/sh
printf '%s\\n' \"$@\" >> \"$AUTOLITH_TEST_LOG\"
if [ \"$AUTOLITH_TEST_STATUS\" != 1 ]; then
  printf 'child stdout\\n'
  printf 'child stderr\\n' >&2
fi
exit \"$AUTOLITH_TEST_STATUS\"
")
        (dolist (case '((1 "acp")
                        (75 "client" "--" "program" "--recovery" "" "two words")
                        (76 "client" "--" "program" "--from-source")))
          (destructuring-bind (expected-status &rest arguments) case
            (multiple-value-bind (output diagnostics status)
                (uiop:run-program
                 (append (list "env"
                               (format nil "AUTOLITH_SBCL=~A" (namestring fake-sbcl))
                               (format nil "AUTOLITH_TEST_LOG=~A" (namestring log))
                               (format nil "AUTOLITH_TEST_STATUS=~D" expected-status)
                               (format nil "XDG_DATA_HOME=~A" (namestring (merge-pathnames "data/" root)))
                               (format nil "XDG_STATE_HOME=~A" (namestring (merge-pathnames "state/" root)))
                               (namestring (asdf:system-relative-pathname :autolith "bin/autolith"))
                               "--from-source")
                         arguments)
                 :directory           root
                 :input               nil
                 :output              ':string
                 :error-output        ':string
                 :ignore-error-status t)
              (test-assert (= status expected-status) "The status is passed through unchanged.")
              (test-assert (equal output (if (= status 1) "" (format nil "child stdout~%")))
                           "Only child stdout is written to stdout.")
              (test-assert (equal diagnostics (if (= status 1) "" (format nil "child stderr~%")))
                           "Only child stderr is written to stderr."))
            (test-assert (equal (nthcdr 4 (uiop:read-file-lines log)) arguments)
                         "SBCL is called once with the exact arguments.")
            (delete-file log))))))
  nil)

(-> test-acp-launcher-interrupt-exits-quietly () null)
(defun test-acp-launcher-interrupt-exits-quietly ()
  "Ctrl-C ends a serving ACP launcher with status 130 and no failure report."
  (with-test-fixture (':posix-shell "process-group interrupts")
    (with-test-configuration (configuration root)
      (declare (ignore configuration))
      (acp-launcher-tests--call-with-roots
       root
       (lambda ()
         (with-test-environment (("AUTOLITH_ACTIVE_CORE" (uiop:getenv "AUTOLITH_TEST_ACTIVE_CORE")))
           (let* ((channel (agentcomms:acp-launch-agent
                            (namestring (asdf:system-relative-pathname :autolith "bin/autolith"))
                            :arguments '("acp")
                            :directory root))
                  (process (agentcomms:acp-process-channel-process channel))
                  (client  (make-instance 'agentcomms:acp-client)))
             (unwind-protect
                  (progn
                    (agentcomms:acp-client-connect client channel)
                    (agentcomms:client-initialize client :timeout 180)
                    ;; The launcher leads its own process group, as a shell job does.
                    (uiop:run-program (list "kill" "-INT" "--"
                                            (format nil "-~D" (uiop:process-info-pid process))))
                    ;; Channel cleanup owns reaping, including on reader EOF.
                    ;; A second blocking wait races SBCL's process event pipe.
                    (test-assert
                     (task-tests--wait-until (lambda () (not (uiop:process-alive-p process))) 10)
                     "the interrupt ends the launcher before channel cleanup"))
               (agentcomms:channel-close channel))
             (let ((diagnostics (agentcomms:acp-process-channel-stderr-text channel)))
               (test-assert (eql 130 (agentcomms:acp-process-channel-exit-code channel))
                            "the interrupted launcher exits with status 130")
               (test-assert (not (search "failed" diagnostics))
                            "the interrupt reports no failure")
               (test-assert (not (search "RECOVERY" diagnostics))
                            "the interrupt starts no recovery"))))))))
  nil)


;;;; -- Caller ASDF Environment --

(-> caller-environment-tests--observation-form () string)
(defun caller-environment-tests--observation-form ()
  "Return an evaluation that observes only caller settings and actual child consumers."
  (prin1-to-string
   '(list
     (uiop:getenv "CL_SOURCE_REGISTRY")
     (uiop:getenv "ASDF_OUTPUT_TRANSLATIONS")
     (uiop:run-program
      '("bash" "-c"
        "printf '%s|%s|%s|%s' \"${CL_SOURCE_REGISTRY+x}\" \"${CL_SOURCE_REGISTRY-}\" \"${ASDF_OUTPUT_TRANSLATIONS+x}\" \"${ASDF_OUTPUT_TRANSLATIONS-}\"")
      :output ':string)
     (uiop:getenv "AUTOLITH_CALLER_CL_SOURCE_REGISTRY_STATE")
     (uiop:getenv "AUTOLITH_CALLER_CL_SOURCE_REGISTRY")
     (uiop:getenv "AUTOLITH_CALLER_ASDF_OUTPUT_TRANSLATIONS_STATE")
     (uiop:getenv "AUTOLITH_CALLER_ASDF_OUTPUT_TRANSLATIONS")
     (not (null (asdf:find-system :autolith nil)))
     (when (uiop:getenv "AUTOLITH_TEST_CALLER_SYSTEM")
       (read-from-string
        (uiop:run-program
         (list (namestring sb-ext:*runtime-pathname*)
               "--noinform" "--no-sysinit" "--no-userinit" "--non-interactive"
               "--eval" "(require :asdf)"
               "--eval"
               "(let ((*standard-output* *error-output*) (*compile-verbose* nil)) (asdf:load-system :caller-environment-fixture))"
               "--eval"
               "(prin1 (list (namestring (asdf:system-source-directory :caller-environment-fixture)) (cl-user::caller-environment-probe)))")
         :output ':string :error-output *error-output*))))))

(-> caller-environment-tests--probe (pathname &key (:source-p boolean)) list)
(defun caller-environment-tests--probe (root &key source-p)
  "Observe the actual launcher's worker and its shell child after private startup."
  (let* ((wrapper  (merge-pathnames "runtime" root))
         (launcher (asdf:system-relative-pathname :autolith "bin/autolith"))
         (form     (caller-environment-tests--observation-form)))
    (recovery-tests--write-executable
     wrapper
     (format nil "#!/usr/bin/env bash~%export CL_SOURCE_REGISTRY=\"$AUTOLITH_TEST_PRIVATE_REGISTRY\"~%export ASDF_OUTPUT_TRANSLATIONS=\"$AUTOLITH_TEST_PRIVATE_TRANSLATIONS\"~%if [[ \"${AUTOLITH_TEST_REENTER:-}\" = yes && \"$*\" == *--worker* ]]; then~%  export AUTOLITH_TEST_REENTER=no~%  exec bash ~S --worker~%fi~%exec ~S \"$@\"~%"
             (namestring launcher) (sbcl-command)))
    (with-input-from-string
        (input (format nil "(:request :id 1 :operation :eval :arguments (:forms (~S)))~%" form))
      (multiple-value-bind (output diagnostics status)
          (uiop:run-program
           (append (list "env" (format nil "AUTOLITH_SBCL=~A" wrapper))
                   (test-active-core-environment)
                   (list "bash" (namestring launcher))
                   (when source-p '("--from-source"))
                   '("--worker"))
           :directory root :input input :output ':string :error-output ':string
           :ignore-error-status t)
        (test-assert (zerop status) (format nil "worker launch succeeded: ~A" diagnostics))
        (let ((*read-eval* nil))
          (with-input-from-string (stream output)
            (test-assert (eq (first (read stream)) :autolith-worker)
                         "the real launcher reaches the worker protocol")
            (let ((response (read stream nil nil)))
              (test-assert (eq (getf (rest response) :status) :ok)
                           (format nil "the worker evaluated the environment observation: ~A ~A" output diagnostics))
              (when response (read-from-string (first (getf (rest response) :values)))))))))))

(-> test-caller-asdf-environment () null)
(defun test-caller-asdf-environment ()
  "Keep absent, empty and literal caller settings across runtime injection and reentry."
  (with-test-fixture (':posix-shell "the caller's launcher environment")
    (with-test-configuration (configuration root)
      (declare (ignore configuration))
      (acp-launcher-tests--call-with-roots
       root
       (lambda ()
         (let ((registry             (format nil "~Acaller//" root))
               (translations         (format nil "~Acaller//:~Acompiled//" root root))
               (private-registry     (uiop:getenv "CL_SOURCE_REGISTRY"))
               (private-translations (uiop:getenv "ASDF_OUTPUT_TRANSLATIONS")))
           (test--write-lisp-worker-text
            (merge-pathnames "caller/caller-environment-fixture.asd" root)
            "(asdf:defsystem :caller-environment-fixture :components ((:file \"probe\")))")
           (test--write-lisp-worker-text
            (merge-pathnames "caller/probe.lisp" root)
            "(defun cl-user::caller-environment-probe () :caller)")
           (dolist (case (list (list nil nil nil nil)
                              (list "" "" nil nil)
                              (list registry translations nil nil)
                              (list nil translations nil nil)
                              (list registry "" nil nil)
                              (list "" nil nil nil)
                              (list registry translations t nil)
                              (list registry translations nil t)))
             (destructuring-bind (source output reenter source-p) case
               (with-test-environment
                   (("AUTOLITH_TEST_CALLER_SYSTEM" (when (equal source registry) "yes"))
                    ("CL_SOURCE_REGISTRY" source)
                    ("ASDF_OUTPUT_TRANSLATIONS" output)
                    ("AUTOLITH_TEST_PRIVATE_REGISTRY" private-registry)
                    ("AUTOLITH_TEST_PRIVATE_TRANSLATIONS" private-translations)
                    ("AUTOLITH_TEST_REENTER" (when reenter "yes"))
                    ("AUTOLITH_CALLER_CL_SOURCE_REGISTRY_STATE" nil)
                    ("AUTOLITH_CALLER_CL_SOURCE_REGISTRY" nil)
                    ("AUTOLITH_CALLER_ASDF_OUTPUT_TRANSLATIONS_STATE" nil)
                    ("AUTOLITH_CALLER_ASDF_OUTPUT_TRANSLATIONS" nil))
                 (let ((observed (caller-environment-tests--probe root :source-p source-p)))
                   (test-assert (equal observed
                                       (list source output
                                             (format nil "~A|~A|~A|~A"
                                                     (if source "x" "") (or source "")
                                                     (if output "x" "") (or output ""))
                                             nil nil nil nil t
                                             (when (equal source registry)
                                               (list (namestring (merge-pathnames "caller/" root))
                                                     :caller))))
                                "the worker and its shell receive exact caller values without markers"))))))))))
  nil)

(-> test-caller-asdf-environment-legacy () null)
(defun test-caller-asdf-environment-legacy ()
  "Leave legacy startup untouched and make restoration one-shot."
  (with-test-environment (("CL_SOURCE_REGISTRY" "literal::source//")
                          ("ASDF_OUTPUT_TRANSLATIONS" "literal::output//")
                          ("AUTOLITH_CALLER_CL_SOURCE_REGISTRY_STATE" nil)
                          ("AUTOLITH_CALLER_ASDF_OUTPUT_TRANSLATIONS_STATE" nil))
    (main--restore-caller-asdf-environment)
    (test-assert (equal (uiop:getenv "CL_SOURCE_REGISTRY") "literal::source//")
                 "no capture is different from captured absence")
    (with-test-environment (("AUTOLITH_CALLER_CL_SOURCE_REGISTRY_STATE" "absent")
                            ("AUTOLITH_CALLER_ASDF_OUTPUT_TRANSLATIONS_STATE" "set")
                            ("AUTOLITH_CALLER_ASDF_OUTPUT_TRANSLATIONS" ""))
      (let ((set-environment (symbol-function 'platform-setenv))
            (restored        nil))
        (test-call-with-function-replacements
         (list (list 'platform-setenv
                     (lambda (name value)
                       (push (list name value) restored)
                       (funcall set-environment name value))))
         #'main--restore-caller-asdf-environment)
        (test-assert (null (uiop:getenv "CL_SOURCE_REGISTRY")) "captured absence unsets")
        ;; SBCL's Windows getenv returns NIL for an empty variable too.
        (test-assert (equal restored '(("ASDF_OUTPUT_TRANSLATIONS" "")))
                     "captured empty reaches the platform setter"))
      (platform-setenv "CL_SOURCE_REGISTRY" "later//")
      (main--restore-caller-asdf-environment)
      (test-assert (equal (uiop:getenv "CL_SOURCE_REGISTRY") "later//")
                   "a repeated restore does not overwrite later consumers")))
  nil)

(-> test-dependency-loader-selection () null)
(defun test-dependency-loader-selection ()
  "Test that the dependency loader ignores a qlot setup only for inherited dependencies."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let ((setup   (merge-pathnames "setup.lisp" root))
          (missing (merge-pathnames "missing-setup.lisp" root))
          (marker  (merge-pathnames "setup-loaded" root)))
      (test-write-text
       setup
       (format nil "(with-open-file (stream ~S :direction :output :if-exists :supersede :if-does-not-exist :create))~%"
               (namestring marker)))
      (dolist (case (list (list nil    setup   ':locked    t)
                          (list nil    missing nil         nil)
                          (list "qlot" setup   ':locked    t)
                          (list "asdf" setup   ':inherited nil)
                          (list "asdf" missing ':inherited nil)))
        (destructuring-bind (source pathname expected-mode expected-loaded-p) case
          (when (probe-file marker)
            (delete-file marker))
          (with-test-environment (("AUTOLITH_DEPENDENCY_SOURCE" source)
                                  ("ASDF" nil)
                                  ("AUTOLITH_NIX_SOURCE_ROOT" nil)
                                  ("AUTOLITH_ASDF_CACHE" nil))
            (let ((mode (uiop:symbol-call '#:cl-user '#:autolith-script-load-dependencies
                                          pathname)))
              (test-assert (eq mode expected-mode)
                           (format nil "~S selects ~S" case mode))
              (test-assert (eq (and (probe-file marker) t) expected-loaded-p)
                           (format nil "~S loads the setup only if expected" case))))))))
  nil)

(-> test-source-worker-bootstrap-output () null)
(defun test-source-worker-bootstrap-output ()
  "Keep bootstrap streams off the real worker protocol without hiding evaluated output."
  (with-test-fixture (':posix-shell "the source worker bootstrap boundary")
    (with-test-configuration (configuration root)
      (declare (ignore configuration))
      ;; The worker loads the setup file only for locked dependencies. A
      ;; caller with inherited dependencies has no qlot setup to load, and the
      ;; worker inherits its source registry instead.
      (let* ((setup       (merge-pathnames "setup.lisp" root))
             (inherited-p (equal (uiop:getenv "AUTOLITH_DEPENDENCY_SOURCE") "asdf"))
             (real-setup  (and (not inherited-p)
                               (or (uiop:getenv "AUTOLITH_PROJECT_SETUP")
                                   (namestring (asdf:system-relative-pathname
                                                :autolith ".qlot/setup.lisp"))))))
        (test--write-lisp-worker-text
         setup
         (format nil "(write-line ~S)~%(write-line ~S *trace-output*)~%(finish-output)~%(finish-output *trace-output*)~%~@[(load ~S)~%~]"
                 "bootstrap-stdout" "bootstrap-trace" real-setup))
        (acp-launcher-tests--call-with-roots
         root
         (lambda ()
           (with-test-environment (("AUTOLITH_PROJECT_SETUP"      (namestring setup))
                                   ("AUTOLITH_DEPENDENCY_SOURCE" "qlot"))
             (with-input-from-string
                 (input (format nil "(:request :id 1 :operation :eval :arguments (:forms (~S)))~%"
                                "(write-string \"worker-evaluation\")"))
               (multiple-value-bind (output diagnostics status)
                   (uiop:run-program
                    (list "bash" (namestring (asdf:system-relative-pathname
                                              :autolith "bin/autolith"))
                          "--from-source" "--worker")
                    :directory root :input input :output ':string :error-output ':string
                    :ignore-error-status t)
                 (test-assert (zerop status) "the source worker exits successfully")
                 (test-assert (search "bootstrap-stdout" diagnostics)
                              "bootstrap standard output reaches stderr")
                 (test-assert (search "bootstrap-trace" diagnostics)
                              "bootstrap trace output reaches stderr")
                 (let ((*read-eval* nil))
                   (with-input-from-string (stream output)
                     (let ((banner   (read stream nil nil))
                           (response (read stream nil nil)))
                       (test-assert (and (listp banner)
                                         (eq (first banner) :autolith-worker))
                                    "the first output is the worker banner")
                       (test-assert (and (listp response)
                                         (eq (first response) :response)
                                         (eq (getf (rest response) :status) :ok))
                                    "the next output is the successful evaluation response")
                       (test-assert (and (listp response)
                                         (equal (getf (rest response) :output)
                                                "worker-evaluation"))
                                    "evaluated standard output belongs to the response")
                       (test-assert (eq (read stream nil :eof) :eof)
                                    "no raw evaluated output follows the response"))))))))))))
  nil)
