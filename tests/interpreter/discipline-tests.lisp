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
          (*tool-path-blacklist*           nil)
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

(-> test-protected-folder-discipline () null)
(defun test-protected-folder-discipline ()
  "Test protected-folder context and Komissar warnings across command forms and turns."
  (with-test-configuration (configuration root)
    (let* ((protected                       (merge-pathnames "private files/" root))
           (conversation                    (conversation-create configuration :identifier "protected-discipline"))
           (*tool-path-blacklist*           (list (merge-pathnames "other private/" root) protected))
           (*interpreter-discipline-policy* (komissar:make-policy :rules nil))
           (*context-contributors*          nil)
           (*context-last-deliveries*       (make-hash-table :test #'equal))
           (*context-last-delivery-order*   nil))
      (setf (config :working-directory configuration) root)
      (register-context-contributor "protected-folders" 'protected-folders-context :source ':built-in)
      (register-context-contributor "interpreter-discipline" 'interpreter-discipline-context :source ':built-in)
      (conversation-append-user-message conversation "Inspect public files.")
      (let ((contribution (interpreter-discipline-tests--contribution
                           configuration conversation :identifier "protected-folders")))
        (test-assert (and contribution
                          (eq (context-contribution-class contribution) ':mandatory)
                          (eq (context-contribution-lifetime contribution) ':while-relevant))
                     "protected-folder policy is mandatory before the first tool call"))
      (dolist (case
               (list
                (list (format nil "cat '~A/report'" (string-right-trim "/" (uiop:native-namestring protected))) t)
                '("cat 'private files/report'" t)
                '("printf ok > 'private files/output'" t)
                '("sh -c \"cat 'private files/report'\"" t)
                (list (format nil "cat '~Aunterminated" (uiop:native-namestring protected)) t)
                '("cat 'private files-extra/report'" nil)
                '("printf ok" nil)))
        (conversation-append-user-message conversation "Inspect a file.")
        (conversation-append-provider-item
         conversation (interpreter-discipline-tests--shell-call (first case)))
        (let* ((delivery (context-resolve-request configuration conversation #()))
               (warning  (find "protected-folder-access" (context-delivery-contributions delivery)
                               :key #'context-contribution-identifier :test #'string=)))
          (test-assert (eq (not (null warning)) (second case))
                       (format nil "protected command classification: ~S" (first case)))
          (when warning
            (test-assert (search (uiop:native-namestring protected)
                                 (context-contribution-instruction warning))
                         "the warning identifies the matched full path among multiple protected folders"))
          (test-assert (null (context-delivery-failures delivery))
                       "malformed shell input does not suppress policy context")))
      (dolist (case
               (list
                (list "lisp" "eval" (json-object "forms" (vector (format nil "(probe-file ~S)" (uiop:native-namestring protected)))) t)
                (list "resource" "read" (json-object "uri" "workspace:private files/report") t)
                (list "resource" "read" (json-object "uri" "workspace:private%20files/report") t)
                (list "resource" "read" (json-object "uri" "workspace:private%20files-extra/report") nil)
                (list "child" "spawn" (json-object "task" (format nil "Inspect ~A" (uiop:native-namestring protected))) t)))
        (conversation-append-user-message conversation "Inspect with another tool.")
        (conversation-append-provider-item
         conversation
         (json-object "type" "function_call" "call_id" (make-identifier)
                      "namespace" (first case) "name" (second case)
                      "arguments" (json-encode (third case))))
        (test-assert (eq (not (null (interpreter-discipline-tests--contribution
                                     configuration conversation :identifier "protected-folder-access")))
                         (fourth case))
                     "native, Lisp and delegated tool arguments use the protected-path policy"))
      (let ((*tool-path-blacklist*
              (list (format nil "~A**/.priv*/" (uiop:native-namestring (merge-pathnames "projects/" root))))))
        (dolist (case '(("cat projects/.private/report" t)
                        ("cat projects/a/b/.private/report" t)
                        ("cat projects/a/private/report" nil)))
          (conversation-append-user-message conversation "Inspect a project file.")
          (conversation-append-provider-item
           conversation (interpreter-discipline-tests--shell-call (first case)))
          (test-assert (eq (not (null (interpreter-discipline-tests--contribution
                                       configuration conversation :identifier "protected-folder-access")))
                           (second case))
                       "Komissar uses the native protected-path glob matcher")))
      (conversation-append-user-message conversation "Use a protected working directory.")
      (conversation-append-provider-item
       conversation
       (json-object "type" "function_call" "call_id" (make-identifier)
                    "name" "run" "namespace" "shell"
                    "arguments" (json-encode (json-object "command" "pwd"
                                                          "directory" (uiop:native-namestring protected)))))
      (test-assert (interpreter-discipline-tests--contribution
                    configuration conversation :identifier "protected-folder-access")
                   "a protected shell working directory triggers advice")
      (conversation-append-user-message conversation "Inspect another file.")
      (let* ((rule                            (komissar:make-rule
                                               :identifier "custom-policy" :instruction "Review this command."
                                               :history-kind ':tool
                                               :predicate    (lambda (history model context)
                                                               (declare (ignore model context))
                                                               (not (null history)))))
             (*interpreter-discipline-policy* (komissar:make-policy :rules (list rule))))
        (loop repeat 2
              do (conversation-append-provider-item
                  conversation (interpreter-discipline-tests--shell-call "cat 'private files/report'")))
        (let* ((delivery (context-resolve-request configuration conversation #()))
               (warnings (remove "protected-folders" (context-delivery-contributions delivery)
                                 :key #'context-contribution-identifier :test #'string=)))
          (test-assert (equal (mapcar #'context-contribution-identifier warnings)
                              '("custom-policy" "protected-folder-access"))
                       "custom Komissar rules and one deduplicated protected-path warning coexist")
          (test-assert (every (lambda (warning)
                                (and (eq (context-contribution-class warning) ':mandatory)
                                     (eq (context-contribution-lifetime warning) ':turn)))
                              warnings)
                       "command warnings are mandatory for the current turn")))
      (conversation-append-user-message conversation "Start a fresh task.")
      (test-assert (null (interpreter-discipline-tests--contribution
                          configuration conversation :identifier "protected-folder-access"))
                   "a new turn clears the command warning")
      (let ((*tool-path-blacklist* nil))
        (test-assert (null (interpreter-discipline-tests--contribution
                            configuration conversation :identifier "protected-folders"))
                     "clearing the policy removes its context"))))
  nil)
