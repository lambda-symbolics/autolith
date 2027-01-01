(in-package #:autolith)

;;;; -- Claude Code CLI --

(defclass claude-code-provider (cli-provider) ()
  (:documentation "A local Claude Code process in noninteractive mode."))

(defmethod cli-provider-invoke ((provider claude-code-provider) prompt schema)
  "Run Claude Code in print mode. Return the structured reply and usage."
  (let* ((arguments (append (list "--print" "--safe-mode" "--no-session-persistence"
                                  "--disable-slash-commands" "--permission-mode" "dontAsk"
                                  "--strict-mcp-config" "--tools" "" "--disallowedTools" "mcp__*"
                                  "--output-format" "json" "--json-schema" schema)
                            (cli-provider/model-options provider)))
         (result    (claude-code/result (cli-provider/run "claude" arguments prompt))))
    (values (json-get result "structured_output")
            (cli-provider/usage (json-get result "usage")
                                :read-key  "cache_read_input_tokens"
                                :write-key "cache_creation_input_tokens"))))

(-> claude-code-activate (t) function)
(defun claude-code-activate (context)
  "Register the default model and the model aliases of the local Claude Code CLI."
  (declare (ignore context))
  (cli-provider-register :name        "claude-code"
                         :description "Local Claude Code CLI (claude)"
                         :family      ':claude-code
                         :class       'claude-code-provider
                         :models      '("default" "sonnet" "opus" "haiku")))

(-> claude-code/result (string) json-object)
(defun claude-code/result (output)
  "Return the successful Claude Code result in OUTPUT. A sign-in error can have subtype success."
  (let* ((result  (cli-provider/object output))
         (denials (gethash "permission_denials" result #())))
    (unless (and (json-string= (json-get result "type") "result")
                 (json-string= (json-get result "subtype") "success")
                 (json-false-p (gethash "is_error" result))
                 (equalp denials #())
                 (json-object-p (json-get result "structured_output")))
      (cli-provider/invalid))
    result))
