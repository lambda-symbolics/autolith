(in-package #:autolith)

;;;; -- Application Tool Outcomes --

(-> application-tool-outcome-tests--application
    (configuration &key (:identifier string)) application)
(defun application-tool-outcome-tests--application
    (configuration &key (identifier "outcomes"))
  "Construct an application with an isolated conversation."
  (make-instance 'application
                 :configuration configuration
                 :conversation  (conversation-create configuration :identifier identifier)
                 :tool-registry (make-default-tool-registry)))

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

(-> test-application-resource-edit-unobserved-preview-gutter () null)
(defun test-application-resource-edit-unobserved-preview-gutter ()
  "Test that removed and added preview rows share a gutter without an observation."
  (with-test-configuration (configuration)
    (let* ((application (application-tool-outcome-tests--application configuration))
           (tool        (tool-registry-find (application-tool-registry application) "resource" "edit")))
      (dolist (case '((8 8 ("first" "second" "third") (7 7 7 7))
                      (8 10 ("first") (7 7))))
        (destructuring-bind (start end lines expected) case
          (let* ((operation (json-object "op" "replace-lines" "start-line" start "end-line" end
                                         "content" (format nil "~{~A~^~%~}" lines)))
                 (arguments (json-object "uri" "workspace:example.txt" "base-revision" "missing"
                                         "operations" (json-array operation)))
                 (call      (list :name "resource.edit" :arguments arguments))
                 (rows      (uiop:split-string
                             (terminal--spans-text (application-tool-call-entry tool application call))
                             :separator '(#\Newline)))
                 (removed   (find-if (lambda (row) (search " unavailable" row)) rows))
                 (added     (remove-if-not (lambda (row) (and (position #\│ row)
                                                             (find #\+ row)))
                                          rows))
                 (columns   (mapcar (lambda (row) (position #\│ row)) (cons removed added))))
            (test-assert (equal columns expected)
                         (format nil "Unobserved replacement ~D-~D: gutter columns ~S in ~S."
                                 start end columns (cons removed added))))))))
  nil)
