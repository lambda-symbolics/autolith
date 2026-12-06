(defpackage #:lode-basic
  (:use #:cl)
  (:export #:activate
           #:reset
           #:*unwinds*
             #:*cleanups*)
  (:documentation "The lode-basic fixture lode system."))

(in-package #:lode-basic)

(defvar *unwinds* nil
  "The kinds of the registrations this lode unwound.")

(defvar *cleanups* nil
  "The cleanup marks this lode's handle recorded.")

(defun reset ()
  "Clear the activation traces of this fixture lode."
  (setf *unwinds* nil
        *cleanups* nil)
  nil)

(autolith-asdf:defskill
 (:autolith-skill
  :version      1
  :name         "lode-basic.greeting"
  :description  "Greet the user in the style of the lode-basic fixture."
  :instructions "Start every answer with the word hello."))

(autolith-asdf:defcommand echo
  "Return the text the caller passed."
  "(lode-basic.echo TEXT)"
  :related    ()
  :parameters ((text :string "The text to echo." :required t))
  (arguments)
  (declare (ignore arguments))
  "lode-basic echo")

(defun activate (context)
  "Register one stateful step and return the cleanup handle."
  (reset)
  (autolith-manager:register
   context
   "tool"
   (lambda (drain)
     (declare (ignore drain))
     (push ':tool *unwinds*))
   :drain :wait)
  (lambda ()
    (push ':cleanup *cleanups*)))
