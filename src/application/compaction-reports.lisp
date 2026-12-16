(in-package #:autolith)

;;;; -- Compaction Report Presentation --

(-> application-present-compaction-report (application list) null)
(defun application-present-compaction-report (application details)
  "Announce a saved report to terminal, plain and ACP clients, with an optional copy action."
  (let ((path (getf details :path)))
    (application-present-document
     application
     (if path
         (document
          (list (document-paragraph (format nil "compaction bug report saved to ~A" path))
                (handler-case
                    (document-paragraph
                     (document-span ':code "(copy bug report to clipboard)"
                                    :action (list ':copy (uiop:read-file-string path :external-format ':utf-8))))
                  (error () nil))))
         (document-line
          (format nil "could not save the compaction bug report: ~A" (getf details :save-error))
          :level ':error))))
  nil)
