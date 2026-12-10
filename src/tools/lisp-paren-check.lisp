(in-package #:autolith)

;;;; -- Lisp Parenthesis Check Tool --

(defclass lisp-paren-check-tool (workspace-tool)
  ()
  (:documentation
   "Check workspace Lisp-family files for unmatched or mismatched delimiters."))

(defmethod tool-storm-guard-exempt-p ((tool lisp-paren-check-tool))
  "Exempt bounded source delimiter checks from the mutating-call storm guard."
  t)

(defmethod tool-compact-result-visible-p ((tool lisp-paren-check-tool))
  "Keep successful explicit source checks visible in compact presentation."
  (declare (ignore tool))
  t)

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
              :message   "Supply a non-empty path string or a non-empty array of non-empty path strings."
              :tool-name "lisp.paren-check")))))

(-> lisp-paren-check-tool--check (tool-context string) (values boolean string))
(defun lisp-paren-check-tool--check (context requested)
  "Return the success flag and report for the authorized REQUESTED path."
  (let* ((path  (tool-path-blacklist-check
                 (workspace-tool-path context requested :tool-name "lisp.paren-check")
                 :tool-name "lisp.paren-check" :recursive-p t))
         (roots (workspace-tool-readable-roots context)))
    (lisp-paren-check-path
     path :readable-roots (if (workspace-tool--read-path-allowed-p path roots)
                              roots
                              (cons (lisp-paren-check-tool--root path) roots)))))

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
