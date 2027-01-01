(in-package #:autolith)

;;;; -- Local Provider Processes --

(defparameter *cli-provider-output-limit* (* 16 1024 1024)
  "The maximum number of bytes to capture from either CLI stream.")

(-> cli-provider/fail (string string) nil)
(defun cli-provider/fail (code message)
  "Signal a provider error with CODE and a public MESSAGE. Omit subprocess output."
  (error 'provider-error :code code :message message))

(-> cli-provider/executable (string) string)
(defun cli-provider/executable (name)
  "Find NAME in an absolute directory on PATH. Preserve the invocation name."
  (or (loop for directory in (uiop:split-native-pathnames-string (or (uiop:getenv "PATH") "")
                                                                 :ensure-directory t)
            when (and directory (uiop:absolute-pathname-p directory))
              do (let ((candidate (merge-pathnames name directory)))
                   (when (platform-executable-file-p *platform* candidate)
                     (return (uiop:native-namestring candidate)))))
      (cli-provider/fail "cli_missing" (format nil "Install ~A on PATH and sign in there." name))))

(-> cli-provider/launch (string list string) cl-exec-sandbox:sandbox-result)
(defun cli-provider/launch (executable arguments input)
  "Run EXECUTABLE with ARGUMENTS in a fresh directory. Send INPUT on standard input."
  (let ((directory (platform-make-temporary-directory *platform* (uiop:temporary-directory) "autolith-cli-")))
    (unwind-protect
         (handler-case
             (run-sandboxed executable arguments
                            :policy             (external-sandbox-policy)
                            :working-directory  directory
                            :input              (make-string-input-stream input)
                            :merge-output-p     nil
                            :output-limit       *cli-provider-output-limit*
                            :error-output-limit 0
                            :capture-byte-limit *cli-provider-output-limit*)
           (cl-exec-sandbox:sandbox-process-cleanup-error (condition)
             (cl-exec-sandbox:sandbox-cleanup-wait
              (cl-exec-sandbox:sandbox-process-cleanup-error-owner condition))
             (cli-provider/fail "cli_cleanup" "The provider process required additional cleanup."))
           (cl-exec-sandbox:sandbox-error ()
             (cli-provider/fail "cli_launch" "Could not run the provider CLI.")))
      (platform-delete-directory-tree *platform* directory :validate t :if-does-not-exist ':ignore))))

(-> cli-provider/run (string list string) string)
(defun cli-provider/run (name arguments input)
  "Run NAME once and return complete standard output only after a successful exit."
  (let ((result (cli-provider/launch (cli-provider/executable name) arguments input)))
    (cond
      ((not (and (eq (cl-exec-sandbox:sandbox-result-status result) ':exited)
                 (eql (sandbox-result-exit-code result) 0)))
       (cli-provider/fail "cli_exit"
                          (format nil "~A failed~@[ with exit code ~D~]. Check the CLI version, model and sign-in in a terminal."
                                  name (sandbox-result-exit-code result))))
      ((sandbox-result-output-truncated-p result)
       (cli-provider/fail "cli_limit" "The provider CLI exceeded the output limit."))
      (t
       (sandbox-result-output result)))))
