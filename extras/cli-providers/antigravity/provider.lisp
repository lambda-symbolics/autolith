(in-package #:autolith)

;;;; -- Antigravity CLI --

(defclass antigravity-provider (cli-provider) ()
  (:documentation "A local agy process with one prompt on standard input."))

(defparameter *antigravity-settings*
  (json-encode
   (json-object "agentMode" "" "toolPermission" "strict"
                "permissions" (json-object "deny" (json-array "command(*)" "mcp(*)" "read_url(*)"
                                                             "read_file(*)" "write_file(*)"))))
  "The session restrictions for headless requests. Autolith handles tool calls.")

(defmethod cli-provider-invoke ((provider antigravity-provider) prompt schema)
  "Submit one user event without a shared server. Return the final structured reply and usage."
  (let* ((arguments (append (list "--no-server" "--settings" *antigravity-settings*
                                  "--disable-slash-commands" "--input-format" "stream-json"
                                  "--output-format" "stream-json" "--json-schema" schema)
                            (cli-provider/model-options provider)))
         (message   (json-object "event" "user" "message" (json-object "content" prompt)))
         (output    (cli-provider/run "agy" arguments (format nil "~A~%" (json-encode message))))
         (result    (antigravity/result output)))
    (values (json-get result "structured_output")
            (cli-provider/usage (json-get result "usage") :read-key "cache_read_tokens"))))

(-> antigravity-activate (t) function)
(defun antigravity-activate (context)
  "Register the model configured in the local Antigravity CLI."
  (declare (ignore context))
  (cli-provider-register :name        "antigravity"
                         :description "Local Antigravity CLI (agy)"
                         :family      ':antigravity
                         :class       'antigravity-provider
                         :models      '("default")))

(-> antigravity/result (string) json-object)
(defun antigravity/result (output)
  "Require strict mode and a single successful terminal result in the event stream OUTPUT."
  (with-input-from-string (stream output)
    (let* ((first (cli-provider/object (read-line stream nil)))
           (init  (json-get first "init")))
      (unless (and (json-string= (json-get first "event") "init")
                   (json-object-p init) (json-string= (json-get init "permission_mode") "strict"))
        (cli-provider/invalid)))
    (loop for line = (read-line stream nil)
          while line
          for event = (cli-provider/object line)
          for kind = (json-get event "event")
          do (cond
               ((json-string= kind "result")
                (let ((result (json-get event "result")))
                  (unless (and (json-object-p result) (json-string= (json-get result "status") "SUCCESS")
                               (not (json-get result "error")) (json-object-p (json-get result "structured_output"))
                               (null (read-line stream nil)))
                    (cli-provider/invalid))
                  (return result)))
               ((json-string= kind "step_update")
                (let ((step (json-get event "step_update")))
                  (unless (and (json-object-p step)
                               (not (json-get step "tool_info")) (not (json-get step "tool_name"))
                               (not (json-get step "subagent_info"))
                               (member (json-get step "step_type") '("user_input" "agent_response" "checkpoint")
                                       :test #'equal))
                    (cli-provider/invalid))))
               (t
                (cli-provider/invalid)))
          finally (cli-provider/invalid))))
