(in-package #:autolith)

;;;; -- Retained Working Sets --

;;; Long sessions keep bounded working sets resident and read the rest from
;;; disk. This report shows what each set holds, so growth is visible.

(-> application-retention (application) list)
(defun application-retention (application)
  "Return the number of knowledge claims and the heap use of APPLICATION.

The plist contains these entries:
- :KNOWLEDGE-CLAIMS
- :HEAP-BYTES

:KNOWLEDGE-CLAIMS is NIL if the knowledge log cannot be read.
:HEAP-BYTES is the dynamic space in use."
  (let ((base (handler-case (knowledge-base-read (application-configuration application))
                (knowledge-error ()
                  nil))))
    (list :knowledge-claims (and base (hash-table-count (knowledge-base-claims base)))
          :heap-bytes       (sb-kernel:dynamic-usage))))

(-> application--retention-description (application) string)
(defun application--retention-description (application)
  "Return APPLICATION's retained working sets as one compact status line."
  (let ((retention (application-retention application)))
    (flet ((quantity (key)
             (application--token-count-description (getf retention key))))
      (format nil "~{~A~^; ~}"
              (list (format nil "heap ~D MB"
                            (round (getf retention :heap-bytes) (* 1024 1024)))
                    (if (getf retention :knowledge-claims)
                        (format nil "knowledge ~A claims" (quantity :knowledge-claims))
                        "knowledge unreadable"))))))
