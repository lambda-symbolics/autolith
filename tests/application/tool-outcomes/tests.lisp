(in-package #:autolith)

;;;; -- Application Tool Outcomes --

(-> application-tool-outcome-tests--application
    (configuration &key (:identifier string) (:fullscreen-p boolean)) application)
(defun application-tool-outcome-tests--application
    (configuration &key (identifier "outcomes") (fullscreen-p t))
  "Construct an application with an isolated conversation and deterministic UI."
  (make-instance 'application
                 :configuration configuration
                 :conversation  (conversation-create configuration :identifier identifier)
                 :tool-registry (make-default-tool-registry)
                 :ui            (terminal-ui-create
                                 :terminal     (make-instance 'recording-terminal :columns 100 :rows 24)
                                 :fullscreen-p fullscreen-p)))

(-> application-tool-outcome-tests--call (integer string &key (:name string)) list)
(defun application-tool-outcome-tests--call (sequence call-id &key (name "read"))
  "Build a sequenced provider function-call record with a visible argument."
  (list :provider-item :seq sequence :time 0
        :wire-json (json-encode
                    (json-object "type" "function_call" "namespace" "resource"
                                 "name" name "call_id" call-id
                                 "arguments" "{\"uri\":\"workspace:x\"}"))))

(-> application-tool-outcome-tests--completion
    (integer string &key (:outcome keyword) (:summary string)) list)
(defun application-tool-outcome-tests--completion
    (sequence job-id &key (outcome ':success) (summary "finished"))
  "Build a sequenced automatic job-completion message."
  (list :message :seq sequence :time 0 :role ':user :automatic-p t
        :job-completion (list :job-id job-id :outcome outcome :summary summary)))

(-> test-application-resource-edit-resolved-preview () null)
(defun test-application-resource-edit-resolved-preview ()
  "Test that anchored edits use resolved lines and retain input group order."
  (with-test-configuration (configuration)
    (let* ((application (application-tool-outcome-tests--application configuration))
           (relative    "example%20+.txt")
           (uri         (format nil "workspace:~A" (workspace-file--encode-identifier relative)))
           (absolute    (uiop:native-namestring (merge-pathnames relative (config :working-directory configuration))))
           (tool        (tool-registry-find (application-tool-registry application) "resource" "edit"))
           (observation (make-instance 'text-resource-observation
                                       :uri             uri
                                       :revision        "snapshot"
                                       :content         (format nil "alpha~%bravo~%charlie~%delta~%echo")
                                       :line-ending     (string #\Newline)
                                       :final-newline-p nil))
           (state       (resource-observation-state-ensure
                         (application-conversation application) observation
                         :visible-ranges (structlisp:make-integer-interval-set :intervals '((1 . 6)))))
           (operations  (json-array
                         (json-object "op" "insert-after" "line" 2
                                      "anchor" (cl-hashline:line-anchor "echo") "content" "inserted")
                         (json-object "op" "replace-lines" "start-line" 4 "end-line" 4
                                      "start-anchor" (cl-hashline:line-anchor "bravo")
                                      "end-anchor" (cl-hashline:line-anchor "bravo")
                                      "content" (format nil "replacement~%second")))))
      (dolist (target (list uri relative absolute))
        (let* ((arguments (json-object "uri" target "base-revision" (resource-observation-state-alias state)
                                       "operations" operations))
               (call      (list :name "resource.edit" :arguments arguments))
               (spans     (application-tool-call-entry tool application call))
               (text      (uiop:split-string (terminal--spans-text spans) :separator '(#\Newline)))
               (inserted  (position-if (lambda (row) (search "inserted" row)) text))
               (removed   (position-if (lambda (row) (search "bravo" row)) text))
               (replaced  (position-if (lambda (row) (search "replacement" row)) text)))
          (test-assert (and inserted removed replaced (< inserted removed replaced))
                       "the resolved preimage appears in input operation order")
          (test-assert (and inserted (search "7" (nth inserted text)))
                       "the insertion uses the resolved target plus the shift from the earlier replacement")
          (test-assert (and removed (search "2" (nth removed text))
                            replaced (search "2" (nth replaced text)))
                       "the replacement starts at the resolved line on both sides")))))
  nil)
