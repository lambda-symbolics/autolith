(in-package #:autolith)

;;;; -- Source File Discovery --

(-> source-lisp-pathnames (pathname) list)
(defun source-lisp-pathnames (directory)
  "Return sorted Lisp source pathnames recursively beneath DIRECTORY."
  (labels ((collect-pathnames (current-directory)
             "Return Lisp files beneath CURRENT-DIRECTORY in arbitrary order."
             (append
              (uiop:directory-files current-directory "*.lisp")
              (mapcan #'collect-pathnames
                      (uiop:subdirectories current-directory)))))
    (sort (collect-pathnames (uiop:ensure-directory-pathname directory))
          #'string<
          :key #'namestring)))

(defvar *runtime-source-directories* '("src/")
  "Loaded systems register their source directories relative to the repository.")

(-> runtime-source-pathnames (pathname) list)
(defun runtime-source-pathnames (root)
  "Return the Lisp files of the loaded runtime systems under ROOT."
  (loop for directory in *runtime-source-directories*
        for path = (merge-pathnames directory root)
        when (uiop:directory-exists-p path)
          append (source-lisp-pathnames path)))
