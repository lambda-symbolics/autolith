(in-package #:autolith)

;;;; -- Debug Lode Activation --

(-> debug-lode-activate (t) function)
(defun debug-lode-activate (context)
  "Register native debugger tools without starting an adapter."
  (declare (ignore context))
  (tool-registry-register-initializer 'debug #'debug-register-default-tools)
  (constantly nil))
