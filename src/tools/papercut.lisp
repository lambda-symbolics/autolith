(in-package #:autolith)

;;;; -- Papercut Tool Classes --

(defclass papercut-tool (tool)
  ()
  (:documentation "A tool for recording a user-visible report about an Autolith problem."))

(defclass papercut-report-tool (papercut-tool)
  ()
  (:documentation "Record one new papercut report."))

(defmethod tool-description ((tool papercut-report-tool))
  "Describe reporting for incidental friction encountered during work."
  (concatenate 'string
               "Papercuts are for unexpected friction encountered while carrying out the user's task. Findings that the user asked you to investigate belong in the requested report or task plan, not papercuts. "
               (call-next-method)))


;;;; -- Tool Results --

(defparameter *papercut-tool-duplicate-note*
  "already-reported: this problem is already active as the report above; nothing new was recorded, so do not report it again."
  "The acknowledgement line telling the model its report repeated an active one.")

(-> papercut-tool/result (papercut boolean) string)
(defun papercut-tool/result (papercut duplicate-p)
  "Return the bounded acknowledgement, noting whether PAPERCUT was already active."
  (format nil
          "papercut-id: ~A~%title: ~A~@[~%~A~]"
          (papercut-identifier papercut)
          (papercut-title papercut)
          (and duplicate-p *papercut-tool-duplicate-note*)))


;;;; -- Tool Executions --

(-> papercut-tool/ids (json-object string) list)
(defun papercut-tool/ids (arguments name)
  "Read the optional array named NAME as a list of evidence identifiers."
  (let ((value (tool-argument arguments name)))
    (unless (or (proper-list-p value) (and (vectorp value) (not (stringp value))))
      (error 'tool-argument-error :message (format nil "Supply ~A as an array of IDs." name)))
    (coerce value 'list)))

(defmethod tool-execute ((tool papercut-report-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Record a papercut using the full title and content provided.

If the report duplicates an active papercut in this workspace, return the
existing report instead."
  (declare (ignore tool))
  (let ((title   (tool-argument arguments "title" :required t))
        (content (tool-argument arguments "content" :required t)))
    (unless (and (stringp title) (stringp content))
      (error 'tool-error
             :message "papercut.report requires string values for title and content."))
    (multiple-value-bind (papercut duplicate-p)
        (papercut-report
         (tool-context-configuration context)
         :title               title
         :content             content
         :diagnostic          (tool-argument arguments "diagnostic")
         :issue-kind          (papercut/issue-kind (or (tool-argument arguments "issue-kind") ':other))
         :tool                (tool-argument arguments "tool")
         :job-ids             (papercut-tool/ids arguments "job-ids")
         :execution-ids       (papercut-tool/ids arguments "execution-ids")
         :inference-trace-ids (papercut-tool/ids arguments "inference-trace-ids")
         :source-conversation
         (conversation-identifier (tool-context-conversation context)))
      (tool-success (papercut-tool/result papercut duplicate-p)))))
