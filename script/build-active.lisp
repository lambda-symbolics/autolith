(require :asdf)

;;; SBCL on NetBSD still stubs CONTEXT-FLOAT-REGISTER. Compiling
;;; ieee-floats through Opticl signals that warning, and ASDF treats it
;;; as a compile-file failure.
#+netbsd
(setf asdf:*compile-file-failure-behaviour* :warn)
(pushnew ".qlot" asdf::*default-source-registry-exclusions* :test #'string=)
(unless (equal (uiop:getenv "AUTOLITH_DEPENDENCY_SOURCE") "asdf")
  (asdf:initialize-source-registry '(:source-registry :ignore-inherited-configuration)))
(load (merge-pathnames "roots.lisp" (uiop:pathname-directory-pathname *load-truename*)))

(let* ((script-path      (truename *load-truename*))
       (script-directory (uiop:pathname-directory-pathname script-path))
       (source-root      (uiop:pathname-parent-directory-pathname script-directory))
       (version-pathname (merge-pathnames "sbcl-minimum.version" source-root))
       (project-setup    (autolith-script-project-setup source-root))
       (default-core
         (merge-pathnames "active/autolith-active.core"
                          (autolith-application-root :data)))
       (arguments        (uiop:command-line-arguments))
       (child-p          (equal (first arguments) "--child"))
       (output           (if child-p (second arguments) (first arguments)))
       (options          (if child-p (rest (rest arguments)) (rest arguments)))
       (runtime-policy
         (cond
           ((null options)
            ':strict)
           ((equal options '("--runtime-policy" "os-version-independent"))
            ':os-version-independent)
           (t
            (error "Invalid active-image build options: ~S." options))))
       (core-pathname
         (uiop:parse-native-namestring
          (or output
              (if child-p
                  (error "The active-image saver needs an output pathname.")
                  (uiop:getenv "AUTOLITH_ACTIVE_CORE"))
              (uiop:native-namestring default-core)))))
  (load (merge-pathnames "script/runtime-requirement.lisp" source-root))
  (autolith-require-minimum-runtime version-pathname)
  (format t "~&Loading Autolith for its preloaded active image.~%")
  (finish-output)
  (unless (autolith-script-load-dependencies project-setup)
    (error "Active-image builds need locked dependencies; run ./script/bootstrap."))
  (load (merge-pathnames "script/build-sandbox.lisp" source-root))
  (autolith-script-configure-locked-cffi)
  (asdf:load-asd (merge-pathnames "autolith.asd" source-root))
  (asdf:load-system :autolith/tui)
  (asdf:load-system :autolith/acp)
  (cond
    (child-p
     (format t "~&Saving the preloaded active image.~%")
     (finish-output)
     (uiop:symbol-call '#:autolith '#:active-image-save source-root core-pathname
                       :runtime-policy runtime-policy))
    (t
     (format t "~&Saving and validating the preloaded active image.~%")
     (finish-output)
     (uiop:symbol-call '#:autolith '#:active-image-install source-root core-pathname
                       :runtime-policy runtime-policy)
     (format t "~&Installed preloaded active image at ~A.~%" core-pathname))))
