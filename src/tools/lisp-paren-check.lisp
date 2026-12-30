(in-package #:autolith)

;;;; -- Lisp Parenthesis Check Tool --

(defclass lisp-paren-check-tool (workspace-tool)
  ()
  (:documentation
   "Check workspace Lisp-family files for unmatched or mismatched delimiters."))

(defmethod tool-execute ((tool lisp-paren-check-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Check Lisp-family files and directory trees named by the path argument."
  (declare (ignore tool))
  (let ((requested (tool-argument arguments "path" :required t)))
    (cond
      ((non-empty-string-p requested)
       (multiple-value-bind (success-p content)
           (lisp-paren-check-tool--check context requested)
         (if success-p (tool-success content) (tool-failure content))))
      ((and (vectorp requested) (not (stringp requested))
            (plusp (length requested)) (every #'non-empty-string-p requested))
       (lisp-paren-check-tool--batch context requested))
      (t
       (error 'tool-error
              :message "Supply a non-empty path string or a non-empty array of non-empty path strings.")))))

(-> lisp-paren-check-tool--check (tool-context string) (values boolean string))
(defun lisp-paren-check-tool--check (context requested)
  "Return the success flag and report for the authorized REQUESTED path."
  (let* ((path  (workspace-tool-path context requested :tool-name "lisp.paren-check"))
         (roots (workspace-tool-readable-roots context)))
    (unless (workspace-tool--read-path-allowed-p path roots)
      (push (lisp-paren-check-tool--root path) roots))
    ;; Parenchek follows links during discovery, including links out of the tree.
    (if (and *tool-path-blacklist* (uiop:directory-pathname-p path) (platform-path-status *platform* path))
        (lisp-paren-check-tool--tree path roots)
        (lisp-paren-check-path path :readable-roots roots))))

(-> lisp-paren-check-tool--tree (pathname list) (values boolean string))
(defun lisp-paren-check-tool--tree (root roots)
  "Check the visible sources under ROOT in a single run within the authorized ROOTS."
  (let ((seen  (make-hash-table :test #'equal))
        (files nil))
    (flet ((collect-file (path status)
             (let ((identity (platform-file-status-identity status)))
               (when (and (parenchek:lisp-source-balance-language path) (not (gethash identity seen)))
                 (tool-tree-check-path path root)
                 (setf (gethash identity seen) t)
                 (when (> (hash-table-count seen) parenchek:*lisp-paren-check-file-limit*)
                   (error 'tool-error :message "Lisp source traversal exceeded its file limit."))
                 (push path files)))))
      (tool-map-visible-files root #'collect-file
                              :entry-limit     parenchek:*lisp-paren-check-entry-limit*
                              :directory-limit parenchek:*lisp-paren-check-directory-limit*
                              :depth-limit     parenchek:*lisp-paren-check-depth-limit*))
    (unless files
      (return-from lisp-paren-check-tool--tree
        (values nil (format nil "No recognized Common Lisp, Scheme, or Clojure files were found under ~A." root))))
    ;; Parenchek has no enumeration hook. Use its batch checker to share the source
    ;; and diagnostic budgets and revalidate each file against the original root.
    (let ((run (parenchek::lisp-paren-check--check-files
                (sort files #'string< :key #'namestring)
                :canonical-root root :readable-roots (mapcar #'workspace-tool--canonical-path roots))))
      (values (parenchek:lisp-paren-check-run-success-p run)
              (parenchek::lisp-paren-check--result-content root root run)))))

(-> lisp-paren-check-tool--file-count (string) (option (integer 0)))
(defun lisp-paren-check-tool--file-count (report)
  "Return the number of files checked in one Parenchek REPORT, if present."
  (let ((line (find-if (lambda (line) (uiop:string-prefix-p "Checked " line))
                       (uiop:split-string report :separator '(#\Newline)))))
    (when line
      (let ((count (parse-integer (remove #\, line) :start (length "Checked ") :junk-allowed t)))
        (and (typep count '(integer 0)) count)))))

(-> lisp-paren-check-tool--batch (tool-context vector) tool-result)
(defun lisp-paren-check-tool--batch (context paths)
  "Return one bounded result for PATHS, with reports in input order."
  (let* ((success-p  t)
         (file-count 0)
         (content    (with-output-to-string (stream)
                       (loop for requested across paths
                             for first-p = t then nil
                             do (multiple-value-bind (passed-p report)
                                    (lisp-paren-check-tool--check context requested)
                                  (unless passed-p (setf success-p nil))
                                  (let ((count (lisp-paren-check-tool--file-count report)))
                                    (setf file-count (and file-count count (+ file-count count))))
                                  (unless first-p (terpri stream) (terpri stream))
                                  (write-string report stream))))))
    (if success-p
        (tool-success content :details (list :lisp-paren-check-file-count file-count))
        (tool-failure content))))

(-> lisp-paren-check-tool--root (pathname) pathname)
(defun lisp-paren-check-tool--root (path)
  "Return approved PATH if it is a directory; otherwise, return its containing directory."
  (or (uiop:directory-exists-p path)
      (uiop:pathname-directory-pathname path)))
