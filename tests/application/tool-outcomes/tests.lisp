(in-package #:autolith)

;;;; -- Application Tool Outcomes --

(-> test-application-resource-edit-resolved-preview () null)
(defun test-application-resource-edit-resolved-preview ()
  "Test that recorded edits show the replaced lines at the resolved positions in input order."
  (with-test-configuration (base-configuration root)
    (let* ((configuration (configuration-copy base-configuration :working-directory root))
           (relative      "example +.txt")
           (absolute      (merge-pathnames relative (config :working-directory configuration)))
           (uri           (format nil "workspace:~A" (workspace-file--encode-identifier relative)))
           (registry      (make-default-tool-registry))
           (conversation  (conversation-create configuration :identifier "resolved-preview"))
           (context       (make-instance 'tool-context :configuration configuration :worker nil
                                                       :conversation  conversation :registry registry))
           (revision      (progn
                            (test-write-text absolute (format nil "alpha~%bravo~%charlie~%delta~%echo"))
                            (test-resource-field
                             (tool-result-content
                              (test-resource-call registry context :namespace "resource" :name "read"
                                                                   :arguments (list "uri" uri)))
                             "Revision: ")))
           (operations    (json-array
                           (json-object "op" "insert-after" "line" 2
                                        "anchor" (cl-hashline:line-anchor "echo") "content" "inserted")
                           (json-object "op" "replace-lines" "start-line" 4 "end-line" 4
                                        "start-anchor" (cl-hashline:line-anchor "bravo")
                                        "end-anchor" (cl-hashline:line-anchor "bravo")
                                        "content" (format nil "replacement~%second"))))
           (calls         (loop for target in (list uri relative (uiop:native-namestring absolute))
                                for index from 1
                                collect (agent-test-call
                                         :call-id   (format nil "edit-~D" index)
                                         :namespace "resource"
                                         :name      "edit"
                                         :arguments (json-encode (json-object "uri" target "base-revision" revision
                                                                              "operations" operations)))))
           (agent         (agent-create
                           :configuration configuration
                           :provider      (make-instance 'scripted-provider
                                                         :results (list (agent-test-result "edits" calls)
                                                                        (agent-test-result
                                                                         "done" (list (agent-test-message "Done.")))))
                           :conversation  conversation :tool-registry registry :worker ':unused)))
      (agent-run-user-turn agent "Edit the file.")
      (let ((records (remove-if-not (lambda (record)
                                      (and (eq (first record) ':provider-item)
                                           (search "function_call" (getf (rest record) :wire-json))))
                                    (test-conversation-records (conversation-pathname conversation)))))
        (test-assert (= (length records) 3) "each edit call is recorded")
        (dolist (record records)
          (let* ((entry    (application-tests--client-entry (application-tests--presenter :columns 100) record))
                 (text     (uiop:split-string (terminal--spans-text entry) :separator '(#\Newline)))
                 (inserted (position-if (lambda (row) (search "inserted" row)) text))
                 (removed  (position-if (lambda (row) (search "bravo" row)) text))
                 (replaced (position-if (lambda (row) (search "replacement" row)) text)))
            (test-assert (and inserted removed replaced (< inserted removed replaced))
                         "the replaced lines are shown in the order of the operations")
            (test-assert (and inserted (search "7" (nth inserted text)))
                         "the insertion uses the resolved target plus the shift from the earlier replacement")
            (test-assert (and removed (search "2" (nth removed text))
                              replaced (search "2" (nth replaced text)))
                         "the replacement starts at the resolved line on both sides"))))))
  nil)

(-> test-application-resource-edit-unobserved-preview-gutter () null)
(defun test-application-resource-edit-unobserved-preview-gutter ()
  "Test that removed and added preview rows share a gutter if the replaced lines are unknown."
  (dolist (case '((8 8 ("first" "second" "third") (7 7 7 7))
                  (8 10 ("first") (7 7))))
    (destructuring-bind (start end lines expected) case
      (let* ((operation (json-object "op" "replace-lines" "start-line" start "end-line" end
                                     "content" (format nil "~{~A~^~%~}" lines)))
             (arguments (json-object "uri" "workspace:example.txt" "base-revision" "missing"
                                     "operations" (json-array operation)))
             (entry     (conversation-record-entry
                         (make-instance 'transcript-presenter)
                         (list :tool-call :name "resource.edit" :arguments arguments)))
             (rows      (uiop:split-string (terminal--spans-text entry) :separator '(#\Newline)))
             (removed   (find-if (lambda (row) (search " unavailable" row)) rows))
             (added     (remove-if-not (lambda (row) (and (position #\│ row) (find #\+ row))) rows))
             (columns   (mapcar (lambda (row) (position #\│ row)) (cons removed added))))
        (test-assert (equal columns expected)
                     (format nil "Unobserved replacement ~D-~D: gutter columns ~S in ~S."
                             start end columns (cons removed added))))))
  nil)
