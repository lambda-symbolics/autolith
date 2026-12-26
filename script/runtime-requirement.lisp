;;;; -- Runtime Requirement --

;;; Runtime preparation shared by standalone build scripts.

#+win32
(load (merge-pathnames "windows-stat.lisp"
                      (uiop:pathname-directory-pathname *load-truename*)))

(defun autolith-require-pinned-runtime (version-pathname)
  "Signal an error unless this process runs the SBCL version in the file VERSION-PATHNAME."
  (let ((version (string-trim '(#\Space #\Tab #\Newline #\Return)
                              (uiop:read-file-string version-pathname))))
    (unless (string= (lisp-implementation-version) version)
      (error "Autolith needs SBCL ~A, but this process runs SBCL ~A. Run script/bootstrap to install SBCL ~A."
             version (lisp-implementation-version) version))))
