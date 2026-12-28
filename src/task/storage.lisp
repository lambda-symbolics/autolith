(in-package #:autolith)

;;;; -- Task Channel Storage --

(-> task-child-delete-storage (configuration list hash-table) null)
(defun task-child-delete-storage (configuration channels identities)
  "Delete the storage of the child CHANNELS, whose pathnames are in IDENTITIES.

The conversation leases of all CHANNELS must be held during the call."
  (maphash
   (lambda (root entries) (task-child--delete-root-storage configuration root entries))
   (task-child--storage-roots configuration channels identities))
  nil)

(-> task-child--storage-roots (configuration list hash-table) hash-table)
(defun task-child--storage-roots (configuration channels identities)
  "Group task CHANNELS by their storage owner using exact resolved IDENTITIES."
  (let ((roots (make-hash-table :test #'equal)))
    (dolist (channel channels)
      (multiple-value-bind (root directory)
          (conversation-task-storage-root configuration (gethash channel identities))
        (when root (push (cons channel directory) (gethash root roots)))))
    roots))

(-> task-child--delete-root-storage (configuration string list) null)
(defun task-child--delete-root-storage (configuration root entries)
  "Delete the child ENTRIES of ROOT. The leases of the children must be held."
  (declare (ignore root))
  (labels ((delete-storage ()
             (dolist (entry entries)
               (conversation-delete-artifacts configuration (first entry))
               (platform-delete-directory-tree *platform* (rest entry) :validate t
                                               :if-does-not-exist                ':ignore)))

           (with-source-locks (remaining)
             (if remaining
                 (let* ((entry (first remaining))
                        (path
                         (merge-pathnames (make-pathname :name (first entry) :type "sexp")
                                          (rest entry))))
                   (call-with-file-lock (conversation-picker-source-lock-pathname path)
                                        (lambda () (with-source-locks (rest remaining)))))
                 (delete-storage))))
    (with-source-locks (sort (copy-list entries) #'string< :key #'first)))
  nil)
