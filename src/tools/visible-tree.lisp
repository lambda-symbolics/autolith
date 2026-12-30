(in-package #:autolith)

;;;; -- Native Directory Traversal --

(-> tool-tree-check-path (pathname pathname) null)
(defun tool-tree-check-path (path root)
  "Require PATH to resolve to itself beneath the canonical directory ROOT."
  (let ((canonical (tool-path-blacklist-check path)))
    (unless (and (uiop:pathname-equal path canonical)
                 (or (uiop:pathname-equal root canonical) (uiop:subpathp canonical root)))
      (error 'tool-error :message "A path changed during traversal. Retry the request.")))
  nil)

(-> tool-map-visible-files
    (pathname function &key (:directory-filter (option function)) (:skip-inaccessible-p boolean)
                            (:depth-limit integer) (:directory-limit integer) (:entry-limit integer))
    null)
(defun tool-map-visible-files
    (root visit &key directory-filter skip-inaccessible-p
                     (depth-limit most-positive-fixnum) (directory-limit most-positive-fixnum)
                     (entry-limit most-positive-fixnum))
  "Call VISIT with each regular file and its status below canonical ROOT. Skip links.
DIRECTORY-FILTER takes a directory, its visible names and the inherited predicate.
It returns a predicate on each child path and kind, or NIL to accept all children."
  (let ((seen        (make-hash-table :test #'equal))
        (directories 0)
        (entries     0))
    (labels ((check-limit (count limit unit)
               (when (> count (max 0 limit))
                 (error 'tool-error :message (format nil "Traversal exceeded its ~A limit of ~D." unit limit))))

             (walk (directory depth inherited)
               (check-limit depth depth-limit "depth")
               (tool-tree-check-path directory root)
               (let* ((status   (platform-path-status *platform* directory))
                      (identity (and status (platform-file-status-identity status))))
                 (when (or (null identity) (gethash identity seen))
                   (return-from walk nil))
                 (setf (gethash identity seen) t)
                 (check-limit (incf directories) directory-limit "directory")
                 (multiple-value-bind (names more-p)
                     (tool-visible-directory-names directory :limit (max 0 (- entry-limit entries)))
                   (tool-tree-check-path directory root)
                   (let ((current (platform-path-status *platform* directory)))
                     (unless (and current (equal identity (platform-file-status-identity current)))
                       (error 'tool-error :message "A directory changed during traversal. Retry the request.")))
                   (check-limit (incf entries (+ (length names) (if more-p 1 0))) entry-limit "entry")
                   (let ((include (when directory-filter (funcall directory-filter directory names inherited))))
                     (dolist (name (sort names #'string<))
                       (let* ((path   (tool-directory-entry-path directory name))
                              (status (platform-path-status *platform* path))
                              (kind   (and status (platform-file-status-kind status))))
                         (when (and (member kind '(:file :directory))
                                    (or (null include) (funcall include path kind)))
                           (if (eq kind ':directory)
                               (descend (uiop:ensure-directory-pathname path) (1+ depth) include)
                               (funcall visit path status)))))))))

             (descend (directory depth inherited)
               (handler-case (walk directory depth inherited)
                 ((or platform-error file-error) (condition)
                   (unless skip-inaccessible-p
                     (error condition))))))
      (descend root 0 nil))
    nil))
