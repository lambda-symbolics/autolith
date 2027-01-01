(in-package #:autolith)

(-> antigravity-tests/output (json-object) string)
(defun antigravity-tests/output (reply)
  "Encode REPLY as a successful stream with one final result."
  (format nil "~A~%~A~%~A~%"
          "{\"event\":\"init\",\"init\":{\"permission_mode\":\"strict\"}}"
          "{\"event\":\"step_update\",\"step_update\":{\"step_type\":\"agent_response\",\"text_delta\":\"private marker\"}}"
          (json-encode (json-object "event" "result" "result"
                                    (json-object "status" "SUCCESS" "structured_output" reply
                                                 "usage" (json-object "input_tokens" 12 "output_tokens" 5
                                                                      "cache_read_tokens" 3))))))

(-> test-antigravity-turn () null)
(defun test-antigravity-turn ()
  "Test that a fresh headless agy stream can request an Autolith tool and return the final reply."
  (cli-tests/turn
   :name "antigravity" :model "default" :cached 3 :encode #'antigravity-tests/output
   :decode (lambda (program arguments input)
             (let* ((message  (json-decode input))
                    (settings (json-decode (second (member "--settings" arguments :test #'equal)))))
               (test-assert (and (equal program "agy") (member "--no-server" arguments :test #'equal)
                                 (equal (json-get settings "toolPermission") "strict")
                                 (not (member "--model" arguments :test #'equal))
                                 (equal (json-get message "event") "user"))
                            "The request uses the configured model and strict permissions.")
               (json-decode (json-get (json-get message "message") "content")))))
  (let ((output (antigravity-tests/output (json-object "text" "ok" "calls" #()))))
    (dolist (invalid (list "" "private marker" (concatenate 'string output output)
                           (subseq output 0 (position #\Newline output))
                           (let ((start (1+ (position #\Newline output))))
                             (format nil "~A~A~%~A" (subseq output 0 start)
                                     "{\"event\":\"step_update\",\"step_update\":{\"step_type\":\"tool\"}}"
                                     (subseq output start)))
                           (format nil "~A~%~A~%~A" (subseq output 0 (position #\Newline output))
                                   "{\"event\":\"step_update\",\"step_update\":{\"step_type\":\"agent_response\",\"tool_info\":{}}}"
                                   (subseq output (1+ (position #\Newline output))))
                           (format nil "~A~%~A" "{\"event\":\"init\",\"init\":{\"permission_mode\":\"always-proceed\"}}"
                                   (subseq output (1+ (position #\Newline output))))))
      (test-assert (cli-tests/failure (lambda () (antigravity/result invalid)))
                   "An incomplete, mixed or permissive CLI stream is rejected.")))
  nil)

(define-test-suite antigravity
  test-antigravity-turn)
