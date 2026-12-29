(in-package #:autolith)

;;;; -- Receipts of Retrieved Web Pages --

;;; A cache file of each conversation contains the receipts of all retrieved web
;;; pages and the last sequence that was searched for receipts. A search only reads
;;; the chunks that can contain later records. The complete history is only searched
;;; if the file is missing.

(-> conversation-web-retrievals--read (pathname) (values list (integer 0)))
(defun conversation-web-retrievals--read (pathname)
  "Return the receipts in the cache file PATHNAME and the last searched sequence.

Return NIL and zero if the file cannot be read."
  (handler-case
      (let* ((properties (rest (snapshot-read pathname)))
             (through    (getf properties :through)))
        (check-type through (integer 0))
        (values (getf properties :receipts) through))
    (error ()
      (values nil 0))))

(-> conversation-web-retrievals--write (pathname &key (:receipts list) (:through (integer 0))) null)
(defun conversation-web-retrievals--write (pathname &key receipts through)
  "Write RECEIPTS and the last searched sequence THROUGH to the cache file PATHNAME.

A failure is ignored, because the receipts can always be found in the history."
  (handler-case
      (snapshot-write pathname (list :web-retrievals :through through :receipts receipts))
    (error ()
      nil))
  nil)

(-> conversation-web-retrievals (conversation) list)
(defun conversation-web-retrievals (conversation)
  "Return the receipts of all web pages retrieved in CONVERSATION, newest first.

A receipt is a property list. The property :RESULT is the sequence of the tool
result that contains the page, or NIL if the conversation contains no such result."
  (let* ((identity (conversation-storage-identity-pathname (conversation-pathname conversation)))
         (pathname (conversation-web-retrievals-pathname identity))
         (fragment (conversation-search--fragment "(:web-retrieval ")))
    (multiple-value-bind (receipts searched) (conversation-web-retrievals--read pathname)
      (let ((through searched))
        (flet ((note (record &aux (fields (rest record)))
                 (when (> (getf fields :seq) searched)
                   (case (first record)
                     (:web-retrieval
                      (push (list* :result nil fields) receipts))
                     (:tool-result
                      (when-let ((receipt (and (equal (getf fields :tool) "web_extra.gist")
                                               (eq (getf fields :category) ':success)
                                               (find (getf fields :call-id) receipts
                                                     :key  (lambda (receipt) (getf receipt :call-id))
                                                     :test #'equal))))
                        (unless (getf receipt :result)
                          (setf (getf receipt :result) (getf fields :seq)))))))))
          (dolist (segment (conversation--segments-after identity searched))
            (setf through
                  (max through
                       (1- (if (conversation-search--segment-contains-p segment fragment)
                               (nth-value 4 (conversation--map-segment-records identity segment #'note))
                               (conversation-chunk-start-sequence segment)))))))
        (unless (= through searched)
          (conversation-web-retrievals--write pathname :receipts receipts :through through))
        receipts))))
