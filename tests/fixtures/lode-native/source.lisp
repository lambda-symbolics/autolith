(in-package #:autolith)

(defvar *lode-native-fixture-context* nil
  "The activation context data for this fixture.")

(defvar *lode-native-fixture-configurations* nil
  "The registry configurations seen by this activation.")

(defclass lode-native-fixture-resolver (resource-resolver) ()
  (:documentation "A resolver whose registration exercises native lode provenance."))

(defmethod cl-resources:resource-resolver-scheme ((resolver lode-native-fixture-resolver))
  "Return the fixture scheme."
  "lode-native-fixture")

(-> lode-native-fixture-initialize (tool-registry (option configuration)) function)
(defun lode-native-fixture-initialize (registry configuration)
  "Register native contributions and record which configuration they used."
  (tool-registry-register registry
                          (make-instance 'tool :namespace   "lode-native-fixture"
                                               :name        "test"
                                               :description "A native fixture tool."
                                               :parameters  (json-object)))
  (tool-registry-register-resolver registry (make-instance 'lode-native-fixture-resolver))
  (when (and *lode-native-fixture-configurations* (getf *lode-native-fixture-context* ':fail))
    (error 'configuration-error :message "Failed the second registry initializer."))
  (push configuration *lode-native-fixture-configurations*)
  (lambda ()
    (setf *lode-native-fixture-configurations*
          (remove configuration *lode-native-fixture-configurations* :count 1))))

(-> lode-native-fixture-activate (t) function)
(defun lode-native-fixture-activate (context)
  "Register the native initializer using the ordinary registration API."
  (setf *lode-native-fixture-context* (autolith-manager:context-data context))
  (tool-registry-register-initializer 'lode-native-fixture #'lode-native-fixture-initialize)
  (constantly nil))
