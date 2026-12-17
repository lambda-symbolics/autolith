;;;; -- Build and Install Autolith's Preloaded Miser World --

(load (merge-pathnames "miser-env.lisp" *load-truename*))

(defun build-miser--parse-runtime-policy (value)
  "Parse VALUE into a supported image runtime policy keyword."
  (cond
    ((string= value "strict")
     ':strict)
    ((string= value "os-version-independent")
     ':os-version-independent)
    (t
     (error "Unknown --runtime-policy value ~S." value))))

(multiple-value-bind (source-root miser-root)
    (autolith-miser-configure)
  (declare (ignore miser-root))
  (setf (miser-sys:getenv "AUTOLITH_SOURCE_ROOT") (namestring source-root))
  (autolith-miser-configure-openssl source-root)
  (funcall (find-symbol "LOAD-SYSTEM" "ASDF") ':autolith/clients)
  (let ((arguments      (uiop:command-line-arguments))
        (child-target   nil)
        (output-target  nil)
        (runtime-policy ':strict))
    (loop while arguments
          for arg = (pop arguments)
          do (cond
               ((string= arg "--child")
                (setf child-target (or (pop arguments)
                                       (error "--child requires a target pathname."))))
               ((string= arg "--output")
                (setf output-target (or (pop arguments)
                                        (error "--output requires a target pathname."))))
               ((string= arg "--runtime-policy")
                (setf runtime-policy
                      (build-miser--parse-runtime-policy
                       (or (pop arguments)
                           (error "--runtime-policy requires a value.")))))
               (t
                (error "Unknown argument ~S." arg))))
    (cond
      (child-target
       (uiop:symbol-call '#:autolith '#:active-image-save
                         source-root
                         (pathname child-target)
                         :runtime-policy runtime-policy))
      (t
       (let* ((configuration (uiop:symbol-call '#:autolith '#:configuration-create
                                               :source-root                 source-root
                                               :defer-provider-validation-p t))
              (target        (if output-target
                                 (merge-pathnames (uiop:parse-native-namestring output-target)
                                                  (uiop:getcwd))
                                 (uiop:symbol-call '#:autolith '#:config
                                                   ':active-image-core
                                                   configuration)))
              (installed     (uiop:symbol-call '#:autolith '#:active-image-install
                                               source-root
                                               target
                                               :runtime-policy runtime-policy)))
         (format t "Installed Miser world: ~A~%" (uiop:native-namestring installed))
         (force-output))))))
