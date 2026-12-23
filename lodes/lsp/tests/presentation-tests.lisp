(in-package #:autolith)

;;;; -- Language Server Result Presentation --

(-> test-lsp-result-visibility () null)
(defun test-lsp-result-visibility ()
  "Hide successful diagnostics and display failed transport output literally."
  (let ((application (application-tests--presenter :columns 120)))
    (dolist (severity '(1 2 3 4))
      (let* ((output (lsp-tool--render
                      (vector (json-object "server" "working" "result"
                                           (json-object "diagnostics"
                                                        (vector (json-object "severity" severity
                                                                             "message" "diagnostic")))))))
             (record (list :tool-result :tool "lsp.diagnostics" :status ':ok :output output)))
        (test-assert (null (conversation-record-entry application record))
                     "successful diagnostics do not have a standalone row")
        (setf (getf (rest record) :status) ':error)
        (let ((entry (conversation-record-entry application record)))
          (test-assert (and (eq (terminal-span-style (first entry)) ':failure)
                            (search output (test-terminal-row-text entry)))
                       "failed diagnostics show the literal result beneath the failure header"))))))
