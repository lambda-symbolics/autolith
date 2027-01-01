(in-package #:autolith)

(-> test-claude-code-turn () null)
(defun test-claude-code-turn ()
  "Test that Claude Code runs with the selected alias and only returns structured calls."
  (cli-tests/turn
   :name "claude-code" :model "sonnet" :cached 7
   :encode (lambda (reply)
             (json-encode
              (json-object "type" "result" "subtype" "success" "is_error" (json-false)
                           "result" "private marker" "structured_output" reply
                           "usage" (json-object "input_tokens" 2 "cache_read_input_tokens" 7
                                                "cache_creation_input_tokens" 3 "output_tokens" 5))))
   :decode (lambda (program arguments input)
             (test-assert (and (equal program "claude") (member "--no-session-persistence" arguments :test #'equal)
                               (member "--strict-mcp-config" arguments :test #'equal)
                               (equal (second (member "--tools" arguments :test #'equal)) "")
                               (equal (second (member "--model" arguments :test #'equal)) "sonnet"))
                          "Claude Code runs once without native tools or session storage.")
             (json-decode input)))
  (dolist (invalid '("private marker" "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":true,\"structured_output\":{}}"
                     "{\"type\":\"result\",\"subtype\":\"error_max_turns\",\"is_error\":false,\"structured_output\":{}}"
                     "{\"type\":\"result\",\"subtype\":\"success\",\"structured_output\":{}}"
                     "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"structured_output\":{},\"permission_denials\":[{}]}"
                     "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"private marker\"}"))
    (test-assert (cli-tests/failure (lambda () (claude-code/result invalid)))
                 "A failed turn does not expose a diagnostic as an assistant reply."))
  nil)

(define-test-suite claude-code
  test-claude-code-turn)
