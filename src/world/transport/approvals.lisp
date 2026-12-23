(in-package #:autolith)

(-> channel-view--complete-request (channel-subscription list) list)
(defun channel-view--complete-request (view descriptor)
  "Read complete external arguments before taking the UI lock. Skip obsolete revisions."
  (let ((content (getf descriptor :content)))
    (if (and (eq (getf descriptor :kind) ':approval)
             (eq (getf content :kind) ':external-tool) (getf content :fields-cut-p))
        (handler-case
            (let ((copy (copy-list descriptor))
                  (full (copy-list content)))
              (setf (getf full :fields)
                    (loop for index below (getf content :field-count)
                          collect (channel-subscription-interaction-detail view descriptor :field-index index))
                    (getf full :fields-cut-p) nil
                    (getf copy :content) full)
              copy)
          (world-mux-request-error (condition)
            (unless (eq (world-mux-request-error-code condition) ':conflict)
              (error condition))))
        descriptor)))
