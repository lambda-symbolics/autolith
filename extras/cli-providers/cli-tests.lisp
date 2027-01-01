(in-package #:autolith)

;;;; -- Common CLI Provider Checks --

(-> cli-tests/failure (function) (option string))
(defun cli-tests/failure (function)
  "Return the error code from FUNCTION. Check that the diagnostic omits private output."
  (handler-case (progn (funcall function) nil)
    (provider-error (condition)
      (test-assert (not (search "private marker" (princ-to-string condition)))
                   "The public error omits the private diagnostic.")
      (provider-error-code condition))))

(-> test-cli-provider-process () null)
(defun test-cli-provider-process ()
  "Test that the child receives UTF-8 input in a private directory and returns bounded output."
  (let ((text (format nil "~A~%Žluťoučký 🦊~%" (make-string 131072 :initial-element #\x))))
    (test-assert (equal (cli-provider/run "cat" nil text) text) "Large UTF-8 input round trips through stdin.")
    (let ((directory (string-right-trim '(#\Return #\Newline) (cli-provider/run "pwd" nil ""))))
      (test-assert (and (uiop:absolute-pathname-p (pathname directory)) (not (probe-file directory)))
                   "The working directory is removed after exit."))
    (let ((*cli-provider-output-limit* 16))
      (test-assert (equal "cli_limit" (cli-tests/failure (lambda () (cli-provider/run "cat" nil text))))
                   "A truncated result is rejected."))
    (test-assert (equal "cli_exit" (cli-tests/failure (lambda () (cli-provider/run "false" nil ""))))
                 "A nonzero exit is a failure.")
    (let ((runner    #'run-sandboxed)
          (directory nil))
      (test-call-with-function-replacements
       (list (list 'run-sandboxed
                   (lambda (program arguments &rest options)
                     (setf directory (getf options :working-directory))
                     (apply runner program arguments :cancel-function (lambda () (error 'application-turn-cancelled)) options))))
       (lambda ()
         (test-assert (and (handler-case (progn (cli-provider/run "sleep" '("5") "") nil)
                             (application-turn-cancelled () t))
                           directory (not (probe-file directory)))
                      "Turn cancellation unwinds the live process and removes its directory."))))
    (with-test-environment (("PATH" "."))
      (test-assert (equal "cli_missing" (cli-tests/failure (lambda () (cli-provider/run "cat" nil text))))
                   "A relative PATH entry cannot supply a provider.")))
  nil)

(-> cli-tests/selection (configuration string string) configuration)
(defun cli-tests/selection (configuration name model)
  "Check both model pickers before selecting NAME and MODEL. Return the new configuration."
  (let* ((application (make-instance 'application :configuration configuration))
         (sign-in     (getf (application-client-auth-providers application) :items))
         (selection   (format nil "~A/~A" name model))
         (catalog     (application-client-models application))
         (row         (find selection (getf catalog :items) :key (lambda (item) (getf item :selection-id)) :test #'equal)))
    (test-assert (and sign-in (not (find name sign-in :key (lambda (item) (getf item :name)) :test #'equal)))
                 "The sign-in menu excludes providers with external authentication.")
    (test-assert (find selection (application/model-items application) :key (lambda (item) (getf item :name)) :test #'equal)
                 "The channel offers the new model before selection.")
    (test-assert (and row (not (getf row :credential-stored-p))
                      (find selection (channel-view/model-choices catalog nil) :key (lambda (item) (getf item :id)) :test #'equal))
                 "The TUI offers the new model without a stored credential.")
    (application/model-configuration configuration selection)))

(-> cli-tests/turn (&key (:name string) (:model string) (:cached integer) (:encode function) (:decode function)) null)
(defun cli-tests/turn (&key name model cached encode decode)
  "Exercise NAME and MODEL through ENCODE and DECODE. Expect CACHED tokens in the last request."
  (with-test-configuration (configuration)
    (let ((system   (concatenate 'string "autolith-" name))
          (requests nil)
          (deltas   nil)
          (provider nil))
      (test-assert (null (provider-registration-find name)) "Loading a lode does not activate the provider.")
      (flet ((run (executable arguments input)
               (test-assert (notany (lambda (item) (search "private marker" item)) arguments)
                            "The prompt is absent from the argument list.")
               (let ((request (funcall decode executable arguments input)))
                 (push request requests)
                 (funcall encode
                          (case (length requests)
                            (1
                             (json-object "text" "" "calls"
                                          (json-array (json-object "name" "use" "arguments"
                                                                   (json-encode
                                                                    (json-object "name" "test.echo" "arguments"
                                                                                 (json-object "value" "Žluťoučký")))))))
                            (2
                             (json-object "text" "Done." "calls" #()))
                            (otherwise
                             (cli-provider/invalid)))))))
        (test-call-with-function-replacements
         (list (list 'cli-provider/run #'run))
         (lambda ()
           (let ((run (lode-activate system :configuration configuration)))
             (unwind-protect
                  (progn
                    (test-assert (eq (autolith-manager:run-status run) ':active)
                                 (format nil "Activation failed: ~A" (autolith-manager:run-entry-error run)))
                    (setf configuration (cli-tests/selection configuration name model)
                          provider      (provider-create configuration))
                    (cli-tests/media provider configuration)
                    (let* ((conversation (conversation-create configuration))
                           (registry     (agent-test-registry))
                           (agent        (agent-create :configuration configuration :provider provider
                                                       :conversation conversation :tool-registry registry :worker ':unused))
                           (observer     (callback-agent-observer-create :text-callback (lambda (text) (push text deltas)))))
                      (unwind-protect
                           (agent-run-user-turn agent "private marker" :observer observer)
                        (tool-registry-close-runtime-state registry))
                      (test-assert (and (= 2 (length requests)) (equal deltas '("Done.")))
                                   "Only the final assistant text is presented.")
                      (test-assert (equal (conversation-prompt-cache-usage conversation)
                                          (list '("input_tokens" 12) (list "cached_input_tokens" cached)))
                                   "The conversation records new and cached input tokens once.")
                      (let* ((history (json-get (first requests) "messages"))
                             (call    (find "function_call" history :key (lambda (item) (json-get item "type")) :test #'equal))
                             (output  (find "function_call_output" history :key (lambda (item) (json-get item "type")) :test #'equal)))
                        (test-assert (and call output (non-empty-string-p (json-get call "call_id"))
                                          (equal (json-get call "call_id") (json-get output "call_id"))
                                          (search "echo: Žluťoučký" (json-get output "output")))
                                     "The next request includes the result of the correlated Autolith tool call."))))
               (when (eq (autolith-manager:run-status run) ':active)
                 (lode-deactivate run))))
           (test-assert (null (provider-registration-find name)) "Removal withdraws the provider.")
           (test-assert (equal "cli_inactive" (cli-tests/failure
                                               (lambda () (provider-stream-turn provider (conversation-create configuration)))))
                        "A removed provider cannot make a request.")
           (cli-tests/restart configuration system provider)
           (test-assert (= 2 (length requests)) "Only the two agent requests reached the CLI."))))))
  nil)

(-> cli-tests/media (cli-provider configuration) null)
(defun cli-tests/media (provider configuration)
  "Check that PROVIDER rejects media before sending history from CONFIGURATION."
  (let ((image (json-array (json-object "type" "input_image" "image_url" "https://example.invalid/img"))))
    (dolist (item (list (json-object "type" "message" "role" "user" "content" image)
                        (json-object "type" "function_call_output" "call_id" "view" "output" image)))
      (let ((conversation (conversation-create configuration)))
        (conversation-append-provider-item conversation item)
        (test-assert (equal "cli_media" (cli-tests/failure (lambda () (provider-stream-turn provider conversation))))
                     "Neither an attachment nor an image tool result reaches the CLI."))))
  nil)

(-> cli-tests/restart (configuration string cli-provider) null)
(defun cli-tests/restart (configuration system old)
  "Load SYSTEM by declaration in a pristine worker. Restore the model of OLD from the saved CONFIGURATION."
  (preferences/store-values configuration (list :model (config :model configuration) :model-provider (config :model-provider configuration)))
  (test-write-text (configuration-user-init-path configuration)
                   (format nil "(declare-lode :system ~S :source '(:file ~S))~%"
                           system (namestring (asdf:system-source-directory system))))
  (let* ((roots  (loop for key in '(:source-root :working-directory :config-root :state-root :cache-root :data-root)
                       append (list key (config key configuration))))
         (form   `(let ((*user-init-layers* '(:user))
                        (configuration (configuration-create :defer-provider-validation-p t :telemetry-enabled-p nil ,@roots)))
                    (assert (null (asdf:registered-system "autolith-cli-provider")))
                    (let ((failures (application/load-extension-configuration configuration)))
                      (if failures
                          (princ-to-string (second (first failures)))
                          (let ((provider (provider-create (provider-bootstrap-configuration configuration))))
                            (and (eq (type-of provider) ',(type-of old))
                                 (equal (config :model configuration) ,(config :model configuration))
                                 (eq (lode-state configuration ,system) ':enabled)))))))
         (worker (lisp-worker-create configuration)))
    (unwind-protect
         (with-test-environment (("AUTOLITH_MODEL" nil) ("AUTOLITH_MODEL_PROVIDER" nil) ("AUTOLITH_REASONING_EFFORT" nil))
           (let* ((*package* (find-package '#:autolith))
                  (response  (lisp-worker-request worker ':eval (list :forms (list (prin1-to-string form))))))
             (test-assert (equal '("T") (getf (rest response) :values))
                          (format nil "Startup with only the declared lode restores the saved selection: ~S" response))))
      (lisp-worker-stop worker)))
  nil)

(-> test-cli-provider-calls () null)
(defun test-cli-provider-calls ()
  "Test that only offered calls with JSON object arguments reach the agent."
  (let* ((tools   (continuation-tool-namespaces :experience-p nil))
         (request (json-object "tools" tools "required" "compaction.submit"))
         (call    (json-object "name" "compaction.submit" "arguments" "{}"))
         (reply   (json-object "text" "" "calls" (json-array call)))
         (item    (first (provider-result-tool-calls (cli-provider/result reply request nil)))))
    (test-assert (and (equal (json-get item "namespace") "compaction") (equal (json-get item "name") "submit"))
                 "A required call uses the declared namespace.")
    (dolist (calls (list #() (json-array call call) (json-array (json-object "name" "compaction.submit" "arguments" "[]"))
                         (json-array (json-object "name" "shell.run" "arguments" "{}")) "not an array"))
      (test-assert (cli-tests/failure (lambda () (cli-provider/result (json-object "text" "hi" "calls" calls) request nil)))
                   "Only the single required call is accepted."))
    (test-assert (cli-tests/failure (lambda () (cli-provider/result reply (json-object "tools" #()) nil)))
                 "Calls are rejected on turns without tools."))
  nil)

(define-test-suite cli-provider
  test-cli-provider-process
  test-cli-provider-calls)
