(defpackage #:lode-broken
  (:use #:cl)
  (:export #:activate
           #:reset
             #:*unwinds*)
  (:documentation "The lode-broken fixture lode system."))

(in-package #:lode-broken)

(defvar *unwinds* nil
  "The kinds of the registrations this lode unwound.")

(defun reset ()
  "Clear the activation traces of this fixture lode."
  (setf *unwinds* nil)
  nil)

(autolith-asdf:defskill
 (:autolith-skill
  :version      1
  :name         "lode-broken.greeting"
  :description  "Greet the user in the style of the broken fixture."
  :instructions "This skill must never be installed."))

(autolith-asdf:defcommand explode
  "Fail on purpose."
  "(lode-broken.explode)"
  :related    ()
  :parameters ()
  (arguments)
  (declare (ignore arguments))
  nil)

(defun activate (context)
  "Register one stateful step, then fail the activation."
  (reset)
  (autolith-manager:register
   context
   "tool"
   (lambda (drain)
     (declare (ignore drain))
     (push ':tool *unwinds*))
   :drain :cancel)
  (error "The lode-broken entry point fails on purpose."))
