(require :asdf)

(let* ((script-path   (truename *load-truename*))
       (script-root   (uiop:pathname-directory-pathname script-path))
       (source-root   (uiop:pathname-parent-directory-pathname script-root))
       (project-setup (merge-pathnames ".qlot/setup.lisp" source-root)))
  (unless (probe-file project-setup)
    ;; mallet:suppress error-without-custom-condition -- Autolith's conditions load later
    (error "The release archive needs locked dependencies; run ./script/bootstrap."))
  (load project-setup)
  (asdf:load-asd (merge-pathnames "autolith.asd" source-root))
  ;; The archive build can compile ieee-floats before the active image exists.
  ;; NetBSD SBCL warns when it reads a saved float register during compilation.
  #+netbsd
  (uiop:with-muffled-conditions ('("stub CONTEXT-FLOAT-REGISTER"))
    (asdf:load-system :ieee-floats))
  (asdf:load-system :autolith/release-archive)
  (uiop:symbol-call '#:autolith '#:release-archive-main))
