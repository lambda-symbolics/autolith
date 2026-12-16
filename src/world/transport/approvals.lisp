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

(-> channel-view-interaction--approval-spans (list) list)
(defun channel-view-interaction--approval-spans (content)
  "Return the external tool identity and complete arguments from CONTENT."
  (let* ((fields (getf content :fields))
         (width  (min 24 (loop for field in fields
                             maximize (text-cell-width (sanitize-text (getf field :name) :single-line-p t)) into width
                             finally (return (or width 0))))))
    (append
     (when (eq (getf content :kind) ':external-tool)
       (list (terminal-span ':tool "◇ external tool permission") (terminal-span ':plain (string #\Newline))))
     (if fields
         (loop for field in fields
               for label = (sanitize-text (getf field :name) :single-line-p t)
               for separate-label-p = (> (text-cell-width label) width)
               append (append
                       (when separate-label-p
                         (list (terminal-span ':dim (format nil "  ~A~%" label))))
                       (loop for line in (uiop:split-string (getf field :value) :separator '(#\Newline))
                             for first-p = t then nil
                             append (list (terminal-span ':dim
                                                         (concatenate 'string "  "
                                                                      (termdown:fit-text
                                                                       (if (and first-p (not separate-label-p)) label "") width)
                                                                      "  "))
                                          (terminal-span ':code (sanitize-text line :single-line-p t))
                                          (terminal-span ':plain (string #\Newline))))))
         (list (terminal-span ':plain (sanitize-text (or (getf content :entry) "")))))
     (when (eq (getf content :kind) ':external-tool)
       (list (terminal-span ':dim "  external execution is not confined by the local command sandbox"))))))
