(in-package #:autolith)

;;;; -- Application Tool Outcomes --

(-> test-application-resource-edit-resolved-preview () null)
(defun test-application-resource-edit-resolved-preview ()
  "Test that previews use the complete resolved edit and fall back to the replaced lines."
  (with-test-configuration (base-configuration root)
    (let* ((configuration (configuration-copy base-configuration :working-directory root :edit-diff-tool ':difftastic))
           (snapshots     nil)
           (relative      "example +.txt")
           (absolute      (merge-pathnames relative (config :working-directory configuration)))
           (uri           (format nil "workspace:~A" (workspace-file/encode-identifier relative)))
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
           (create-call   (agent-test-call
                           :call-id "new" :namespace "resource" :name "edit"
                           :arguments (json-encode
                                       (json-object "uri" "workspace:new.txt" "create-new" t
                                                    "operations" (json-array (json-object "op" "replace-empty"
                                                                                          "content" "created"))))))
           (agent         (agent-create
                           :configuration configuration
                           :provider      (make-instance 'scripted-provider
                                                        :results (list (agent-test-result "edits" (append calls (list create-call)))
                                                                        (agent-test-result
                                                                         "done" (list (agent-test-message "Done.")))))
                           :conversation  conversation :tool-registry registry :worker ':unused)))
      (test-call-with-function-replacements
       (list (list 'edit-diff/run
                   (lambda (tool directory files)
                     (push (list tool directory
                                 (mapcar (lambda (file)
                                           (uiop:read-file-string (merge-pathnames file directory)))
                                         files))
                           snapshots)
                     (case (length snapshots)
                       (1
                        (format nil "~C[91mbravo~C[0m~%~C[92mreplacement~C[0m~C]0;title~C"
                                #\Escape #\Escape #\Escape #\Escape #\Escape #\Bel))
                       (2
                        nil)
                       (3
                        (error 'file-error :pathname (first files)))
                       (4
                        (format nil "~C[92mcreated~C[0m~%" #\Escape #\Escape))))))
       (lambda () (agent-run-user-turn agent "Edit the file.")))
      (test-assert (= 4 (length snapshots)) "Each call produces one comparison for all its operations.")
      (test-assert (equal (third (first snapshots)) '("" "created")) "A new file is compared with empty text.")
      (dolist (snapshot (rest snapshots))
        (destructuring-bind (tool directory texts) snapshot
          (test-assert (and (eq tool ':difftastic)
                            (equal texts (list (format nil "alpha~%bravo~%charlie~%delta~%echo")
                                               (format nil "alpha~%replacement~%second~%charlie~%delta~%echo~%inserted")))
                            (not (uiop:directory-exists-p directory)))
                       "The renderer receives both files. The temporary copies are removed after the call.")))
      (let ((records (remove-if-not (lambda (record)
                                      (and (eq (first record) ':provider-item)
                                           (search "function_call" (getf (rest record) :wire-json))))
                                    (test-conversation-records (conversation-pathname conversation)))))
        (test-assert (equal (getf (rest (fourth records)) :edit-diff) '(((:add-highlight "created"))))
                     "A new file has a diff even without replaced lines.")
        (let* ((record (first records))
               (entry  (application-tests/client-entry (application-tests/presenter :columns 100) record)))
          (test-assert (and (equal (getf (rest record) :edit-diff)
                                   '(((:remove-highlight "bravo")) ((:add-highlight "replacement"))))
                            (not (search "bravo" (getf (rest record) :wire-json))))
                       "Only the transcript includes the removed text. Terminal controls are discarded.")
          (test-assert (and (find ':diff-add-highlight entry :key #'terminal-span-style)
                            (find ':diff-remove-highlight entry :key #'terminal-span-style)
                            (= 1 (test-substring-count "replacement" (terminal/spans-text entry))))
                       "The replayed edit has a single diff with highlights for both sides."))
        (dolist (record (list (second records) (third records)))
          (let* ((entry    (application-tests/client-entry (application-tests/presenter :columns 100) record))
                 (text     (uiop:split-string (terminal/spans-text entry) :separator '(#\Newline)))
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
             (rows      (uiop:split-string (terminal/spans-text entry) :separator '(#\Newline)))
             (removed   (find-if (lambda (row) (search " unavailable" row)) rows))
             (added     (remove-if-not (lambda (row) (and (position #\│ row) (find #\+ row))) rows))
             (columns   (mapcar (lambda (row) (position #\│ row)) (cons removed added))))
        (test-assert (equal columns expected)
                     (format nil "Unobserved replacement ~D-~D: gutter columns ~S in ~S."
                             start end columns (cons removed added))))))
  nil)
