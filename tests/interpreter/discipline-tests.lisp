(in-package #:autolith)

;;;; -- Shell Interpreter Discipline Tests --

(-> interpreter-discipline-tests--job-call (string) json-object)
(defun interpreter-discipline-tests--job-call (identifier)
  "Return one durable job.get function call for IDENTIFIER."
  (json-object
   "type" "function_call"
   "call_id" (make-identifier)
   "name" "get"
   "namespace" "job"
   "arguments" (json-encode (json-object "id" identifier))))

(-> interpreter-discipline-tests--shell-call (string) json-object)
(defun interpreter-discipline-tests--shell-call (command)
  "Return one durable shell.run function call executing COMMAND."
  (json-object
   "type" "function_call"
   "call_id" (make-identifier)
   "name" "run"
   "namespace" "shell"
   "arguments" (json-encode (json-object "command" command))))

(-> interpreter-discipline-tests--contribution
    (configuration conversation &key (:identifier string))
    (option context-contribution))
(defun interpreter-discipline-tests--contribution
    (configuration conversation &key (identifier "interpreter-discipline"))
  "Return the contribution named IDENTIFIER for CONVERSATION, if active."
  (find identifier
        (context-delivery-contributions
         (context-resolve-request configuration conversation #()))
        :key  #'context-contribution-identifier
        :test #'string=))

(-> test-interpreter-discipline () null)
(defun test-interpreter-discipline ()
  "Test Komissar advice, turn boundaries, malformed requests and policy context."
  (with-test-configuration (configuration)
    (let ((conversation                    (conversation-create configuration
                                                               :identifier "discipline-test"))
          (*interpreter-discipline-policy* (komissar:default-policy))
          (*context-contributors*          nil)
          (*context-last-deliveries*       (make-hash-table :test #'equal))
          (*context-last-delivery-order*   nil))
      (register-context-contributor "interpreter-discipline"
                                    'interpreter-discipline-context
                                    :source ':built-in)
      (conversation-append-user-message conversation "sum the report numbers")
      (test-assert
       (null (interpreter-discipline-tests--contribution configuration conversation))
       "a turn without shell calls draws no interpreter rebuke")
      (conversation-append-provider-item
       conversation
       (json-object
        "type" "function_call"
        "call_id" (make-identifier)
        "name" "eval"
        "namespace" "lisp"
        "arguments" (json-encode (json-object "forms" (vector "(print \"python3 -c\")")))))
      (test-assert
       (null (interpreter-discipline-tests--contribution configuration conversation))
       "a non-shell tool call mentioning the fragment draws no rebuke")
      (dolist (case
               (list
                '("ls -la" nil)
                '("python3 -c 'print(42)'" ("interpreter-discipline"))
                '("'/usr/bin/python' '-c' 'print(42)'" ("interpreter-discipline"))
                '("echo 'python3 -c'" nil)
                '("echo ok # python3 -c 'print(42)'" nil)
                '("rg --files" ("search-resource-discipline"))
                '("'rg' --files" ("search-resource-discipline"))
                '("cat report | grep total" ("search-resource-discipline"))
                '("cd src && /usr/bin/sed -n '1,10p' runtime.lisp" ("search-resource-discipline"))
                '("echo 'rg grep sed'; printf '%s' merged" nil)
                '("cat sed.txt" nil)
                (list (format nil "cat <<'EOF'~%python3 -c 'print(42)'~%rg --files~%EOF~%") nil)))
        (conversation-append-user-message conversation "Inspect the workspace.")
        (conversation-append-provider-item
         conversation (interpreter-discipline-tests--shell-call (first case)))
        (let ((delivery (context-resolve-request configuration conversation #())))
          (test-assert
           (equal (second case)
                  (mapcar #'context-contribution-identifier
                          (context-delivery-contributions delivery)))
           "Komissar distinguishes shell requests from quoted, commented and heredoc data")
          (test-assert (null (context-delivery-failures delivery))
                       "valid requests produce no contributor failures")))
      (conversation-append-provider-item
       conversation (interpreter-discipline-tests--shell-call "rg pattern src/"))
      (conversation-append-provider-item
       conversation (interpreter-discipline-tests--shell-call "python3 -c 'print(42)'"))
      (conversation-append-provider-item
       conversation (interpreter-discipline-tests--shell-call "rg --files"))
      (let ((delivery (context-resolve-request configuration conversation #())))
        (test-assert
         (equal '("interpreter-discipline" "search-resource-discipline")
                (mapcar #'context-contribution-identifier
                        (context-delivery-contributions delivery)))
         "both reprimands occur once per identifier across multiple requests")
        (dolist (contribution (context-delivery-contributions delivery))
          (test-assert (eq (context-contribution-lifetime contribution) ':turn)
                       "reprimands have turn lifetime")
          (test-assert (eq (context-contribution-class contribution) ':mandatory)
                       "reprimands are mandatory context contributions")))
      (test-assert
       (null (context-delivery-contributions
              (context-resolve-request configuration conversation #() :compaction-p t)))
       "compaction requests omit discipline advice")
      (conversation-append-user-message conversation "Start another task.")
      (test-assert
       (null (context-delivery-contributions
              (context-resolve-request configuration conversation #())))
       "a new logical turn clears prior reprimands")
      (conversation-append-provider-item
       conversation (interpreter-discipline-tests--job-call "exec:1"))
      (test-assert
       (null (interpreter-discipline-tests--contribution
              configuration conversation :identifier "job-polling-discipline"))
       "one job inspection does not trigger polling advice")
      (conversation-append-user-message conversation "An independent job completed." :automatic-p t)
      (conversation-append-provider-item
       conversation (interpreter-discipline-tests--shell-call "echo unrelated"))
      (conversation-append-provider-item
       conversation (interpreter-discipline-tests--job-call "exec:2"))
      (let* ((delivery (context-resolve-request configuration conversation #()))
             (history  (remove-if-not #'komissar:tool-request-p
                                     (interpreter-discipline--turn-history conversation))))
        (test-assert (null (context-delivery-failures delivery))
                     "timestamped requests do not fail the context contributor")
        (test-assert
         (find "job-polling-discipline" (context-delivery-contributions delivery)
               :key #'context-contribution-identifier :test #'string=)
         "rapid inspections of different jobs trigger advice across automatic messages")
        (test-assert
         (and (equal (mapcar #'komissar:tool-request-name history)
                     '("job.get" "shell.run" "job.get"))
              (every (lambda (entry) (typep (komissar:tool-request-timestamp entry) 'timestamp)) history)
              (equal (json-get (komissar:tool-request-arguments (first history)) "id") "exec:1"))
         "Komissar receives ordered tool names, durable timestamps and parsed arguments"))
      (test-assert
       (null (context-delivery-contributions
              (context-resolve-request configuration conversation #() :compaction-p t)))
       "compaction omits polling advice")
      (flet ((jobs (source)
               (loop for entry in (interpreter-discipline--turn-history source)
                     when (and (komissar:tool-request-p entry)
                               (equal "job.get" (komissar:tool-request-name entry)))
                       collect (json-get (komissar:tool-request-arguments entry) "id"))))
        (let ((*conversation-transcript-tail-record-limit* 1))
          (conversation-append-provider-item
           conversation (interpreter-discipline-tests--job-call "exec:3"))
          (conversation-append-user-message conversation "Job finished." :automatic-p t))
        (test-assert (equal (jobs conversation) '("exec:1" "exec:2" "exec:3"))
                     "recover an inspection evicted before the next request")
        (let ((*conversation-transcript-tail-octet-limit* 1))
          (conversation-append-provider-item
           conversation (interpreter-discipline-tests--job-call "exec:4")))
        (let ((expected '("exec:1" "exec:2" "exec:3" "exec:4")))
          (test-assert (equal (jobs conversation) expected)
                       "recover an inspection larger than the transcript budget")
          (test-assert (equal (jobs (conversation-load-snapshot (conversation-pathname conversation)))
                              expected)
                       "recover the same inspections after reopening the conversation")))
      (conversation-append-user-message conversation "Start another task.")
      (test-assert
       (null (interpreter-discipline-tests--contribution
              configuration conversation :identifier "job-polling-discipline"))
       "a new logical turn clears polling history")
      (let* ((rule
               (komissar:make-rule
                :identifier  "history-policy"
                :instruction "Review this request history."
                :models      (list (config :model configuration))
                :priority    17
                :predicate
                (lambda (history model context)
                  (and (equal model (config :model configuration))
                       (typep context 'request-context)
                       (eq (request-context-conversation context) conversation)
                       (equal (mapcar #'komissar:shell-request-source history)
                              '("echo first" "echo second"))))))
             (*interpreter-discipline-policy* (komissar:make-policy :rules (list rule rule))))
        (conversation-append-provider-item
         conversation (interpreter-discipline-tests--shell-call "echo first"))
        (conversation-append-provider-item
         conversation (interpreter-discipline-tests--shell-call "printf 'unterminated"))
        (conversation-append-provider-item
         conversation (json-object "type" "function_call" "call_id" (make-identifier)
                                   "namespace" "shell" "name" "run" "arguments" "{}"))
        (conversation-append-provider-item
         conversation (interpreter-discipline-tests--shell-call "echo second"))
        (let* ((delivery      (context-resolve-request configuration conversation #()))
               (contributions (context-delivery-contributions delivery))
               (contribution  (first contributions)))
          (test-assert (null (context-delivery-failures delivery))
                       "malformed calls do not fail the context contributor")
          (test-assert (and (= (length contributions) 1)
                            (string= (context-contribution-identifier contribution) "history-policy")
                            (string= (context-contribution-instruction contribution)
                                     (komissar:rule-instruction rule))
                            (= (context-contribution-priority contribution)
                               (komissar:rule-priority rule)))
                       "Komissar receives ordered valid history, model and context and supplies the advice"))
        (let ((*interpreter-discipline-policy*
                (komissar:make-policy
                 :rules (list (komissar:make-rule
                               :identifier  "other-model"
                               :instruction "Review this model."
                               :models      '("another-model")
                               :predicate   (lambda (history model context)
                                              (declare (ignore history model context))
                                              t))))))
          (test-assert
           (null (context-delivery-contributions
                  (context-resolve-request configuration conversation #())))
           "model-specific rules do not reprimand other models")))))
  nil)
