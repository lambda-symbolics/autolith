;;;; -- Server Entry --

(require :asdf)
(let ((sb-ext:*posix-argv* (list* (first sb-ext:*posix-argv*) "--autolith-daemon"
                                  (rest sb-ext:*posix-argv*))))
  (load (merge-pathnames "script/launcher.lisp"
                         (uiop:pathname-parent-directory-pathname
                          (uiop:pathname-directory-pathname *load-truename*)))))
