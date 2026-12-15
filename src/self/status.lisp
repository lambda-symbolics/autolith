(in-package #:autolith)

;;;; -- Active Image Status --

(-> self-status--identifier ((option string)) string)
(defun self-status--identifier (identifier)
  "Render optional IDENTIFIER as a private image state name."
  (or identifier "base"))

(-> self-status-render (configuration) string)
(defun self-status-render (configuration)
  "Return a concise summary of the private image and the pending live mutations."
  (multiple-value-bind (selected-identifier selected-history-commit)
      (image-commit--pointer-state configuration)
    (let* ((pending             (image-commit-pending-records configuration))
           (effective           (image-commit-effective-diff-records configuration))
           (selection-current-p
             (and (equal *active-image-commit-identifier* selected-identifier)
                  (equal *active-image-history-commit*
                         selected-history-commit))))
      (with-output-to-string (stream)
        (format stream "private image~%  running   ~A~%  selected  ~A~%  synchronized  ~:[no~;yes~]~%"
                (self-status--identifier *active-image-commit-identifier*)
                (self-status--identifier selected-identifier)
                selection-current-p)
        (format stream "journal~%  lineage    ~A~%  pending     ~D installed, ~D effective"
                (or *active-image-lineage-identifier* "uninitialized")
                (length pending)
                (length effective))
        (dolist (record effective)
          (let ((properties (rest record)))
            (format stream "~%  ~A  ~A"
                    (getf properties :kind)
                    (getf properties :target))))))))

(defmethod tool-execute ((tool self-status-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Summarize the private image and the pending live mutations of CONTEXT."
  (declare (ignore tool arguments))
  (tool-success
   (self-status-render (tool-context-configuration context))))
