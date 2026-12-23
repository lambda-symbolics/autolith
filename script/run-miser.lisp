;;;; -- Run Autolith from Source on Miser --

(load (merge-pathnames "miser-env.lisp" *load-truename*))

(multiple-value-bind (source-root miser-root)
    (autolith-miser-configure)
  (declare (ignore miser-root))
  (setf (miser-sys:getenv "AUTOLITH_SOURCE_ROOT") (namestring source-root))
  (autolith-miser-configure-openssl source-root)
  (funcall (find-symbol "LOAD-SYSTEM" "ASDF") ':autolith/clients)
  (let ((arguments (uiop:command-line-arguments)))
    (if (equal (first arguments) "--autolith-daemon")
        (uiop:symbol-call '#:autolith '#:daemon-main (rest arguments))
        (uiop:symbol-call '#:autolith '#:main arguments))))
