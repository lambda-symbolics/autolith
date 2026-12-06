(defpackage #:lode-dependent
  (:use #:cl)
  (:export #:activate)
  (:documentation "The lode-dependent fixture lode system."))

(in-package #:lode-dependent)

(autolith-asdf:defcommand dependent-echo
  "Return the text the caller passed."
  "(lode-dependent.dependent-echo)"
  :related    ()
  :parameters ()
  (arguments)
  (declare (ignore arguments))
  "lode-dependent echo")

(defun activate (context)
  "Return a cleanup handle and register nothing."
  (declare (ignore context))
  (lambda () nil))
