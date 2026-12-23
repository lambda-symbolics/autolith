(in-package #:autolith)

;;;; -- Retained Working Sets --

;;; Long sessions keep bounded working sets resident and read the rest from
;;; disk. This report shows what each set holds, so growth is visible.

(-> application-retention (application) list)
(defun application-retention (application)
  "Return the knowledge counts and the heap use of APPLICATION.

The plist contains these entries:
- :KNOWLEDGE-CLAIMS
- :KNOWLEDGE-SUPPORTS
- :KNOWLEDGE-EVIDENCE
- :KNOWLEDGE-ARCHIVED
- :HEAP-BYTES

The knowledge entries are NIL if the knowledge log cannot be read.
:KNOWLEDGE-ARCHIVED is the count of retracted supports only kept in the log.
:HEAP-BYTES is the dynamic space in use."
  (let ((base (handler-case (knowledge-base-read (application-configuration application))
                (knowledge-error ()
                  nil))))
    (list :knowledge-claims   (and base (hash-table-count (knowledge-base-claims base)))
          :knowledge-supports (and base (hash-table-count (knowledge-base-supports base)))
          :knowledge-evidence (and base (hash-table-count (knowledge-base-evidence base)))
          :knowledge-archived (and base (knowledge-base-archived-supports base))
          :heap-bytes         (#+sbcl sb-kernel:dynamic-usage
                               #+miser miser-ext:dynamic-usage))))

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
                        (format nil "knowledge ~A claims, ~A supports archived"
                                (quantity :knowledge-claims)
                                (quantity :knowledge-archived))
                        "knowledge unreadable"))))))
