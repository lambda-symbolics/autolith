(in-package #:autolith)

;;;; -- Lode Change Tests --

(-> lode-changes-tests--echo (tool-registry) string)
(defun lode-changes-tests--echo (registry)
  "Return the result of the lode-basic echo tool in REGISTRY."
  (let ((tool (tool-registry-find registry "lode-basic" "echo")))
    (unless tool
      (error "The lode-basic echo tool is not installed."))
    (funcall (lode-tool-handler tool) (make-hash-table))))

(-> lode-changes-tests--activate
    (configuration tool-registry) autolith-manager:activation-run)
(defun lode-changes-tests--activate (configuration registry)
  "Activate the lode-basic fixture, reload it, and return its run."
  (lode-activation-tests--register-fixture "lode-basic")
  (let ((run (lode-activate "lode-basic"
                            :registry      registry
                            :configuration configuration)))
    (lode-reload "lode-basic"
                 :registry      registry
                 :configuration configuration)
    run))

(-> test-lode-change-stage-and-discard () null)
(defun test-lode-change-stage-and-discard ()
  "Test that one change applies, is journaled, and a discard restores the base."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (with-test-configuration (configuration)
      (let ((registry (make-instance 'tool-registry)))
        (lode-changes-tests--activate configuration registry)
        (test-assert (string= "lode-basic echo" (lode-changes-tests--echo registry))
                     "the base handler is installed")
        (lode-change-stage configuration
                           "lode-basic"
                           :source   "(defun lode-basic::echo (arguments) \"changed\")"
                           :package  "lode-basic"
                           :registry registry)
        (test-assert (string= "changed" (lode-changes-tests--echo registry))
                     "the change replaces the tool handler")
        (test-assert (= 1 (length (lode-change-pending configuration "lode-basic")))
                     "the change is journaled")
        (let ((removed (lode-change-discard configuration
                                            "lode-basic"
                                            :registry registry)))
          (test-assert (string= "(defun lode-basic::echo (arguments) \"changed\")"
                               (getf removed ':form))
                       "discard returns the removed change"))
        (test-assert (string= "lode-basic echo" (lode-changes-tests--echo registry))
                     "discard restores the base handler")
        (test-assert (null (lode-change-pending configuration "lode-basic"))
                     "discard clears the journal")))))

(-> test-lode-change-commit-and-replay () null)
(defun test-lode-change-commit-and-replay ()
  "Test that a committed change set applies again after a base reload."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (with-test-configuration (configuration)
      (let ((registry (make-instance 'tool-registry)))
        (lode-changes-tests--activate configuration registry)
        (lode-change-stage configuration
                           "lode-basic"
                           :source   "(defun lode-basic::echo (arguments) \"changed\")"
                           :package  "lode-basic"
                           :registry registry)
        (let ((identifier (lode-change-commit configuration
                                              "lode-basic"
                                              :title "test change")))
          (test-assert (stringp identifier)
                       "commit returns the change set identifier")
          (test-assert (null (lode-change-pending configuration "lode-basic"))
                       "commit clears the journal")
          (test-assert (string= identifier
                               (lode-change-current configuration "lode-basic"))
                       "commit selects the change set")
          (lode-reload "lode-basic"
                       :registry      registry
                       :configuration configuration)
          (test-assert (string= "changed" (lode-changes-tests--echo registry))
                       "the committed change applies after a base reload"))))))

(-> test-lode-change-rollback () null)
(defun test-lode-change-rollback ()
  "Test that a rollback selects the pristine source and restores the base handler."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (with-test-configuration (configuration)
      (let ((registry (make-instance 'tool-registry)))
        (lode-changes-tests--activate configuration registry)
        (lode-change-stage configuration
                           "lode-basic"
                           :source   "(defun lode-basic::echo (arguments) \"changed\")"
                           :package  "lode-basic"
                           :registry registry)
        (lode-change-commit configuration "lode-basic" :title "test change")
        (let ((parent (lode-change-rollback configuration
                                            "lode-basic"
                                            :registry registry)))
          (test-assert (null parent)
                       "rollback to the pristine source returns NIL")
          (test-assert (null (lode-change-current configuration "lode-basic"))
                       "rollback clears the selection")
          (test-assert (string= "lode-basic echo"
                               (lode-changes-tests--echo registry))
                       "rollback restores the base handler"))))))

(-> test-lode-change-rejects-invalid () null)
(defun test-lode-change-rejects-invalid ()
  "Test that an unsupported form and an inactive lode are rejected."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (with-test-configuration (configuration)
      (let* ((registry (make-instance 'tool-registry))
             (run      (lode-changes-tests--activate configuration registry)))
        (test-assert (handler-case
                         (progn
                           (lode-change-apply-form
                            "lode-basic"
                            "(defclass lode-basic::foo ())"
                            "lode-basic")
                           nil)
                       (lode-change-error () t))
                     "an unsupported form is rejected")
        (lode-deactivate run :registry registry)
        (test-assert (handler-case
                         (progn
                            (lode-change-stage configuration
                                               "lode-basic"
                                               :source   "(defun lode-basic::x () 1)"
                                               :package  "lode-basic"
                                               :registry registry)
                           nil)
                       (lode-change-error () t))
                     "an inactive lode is rejected")))))

(-> test-lode-change-tools-register () null)
(defun test-lode-change-tools-register ()
  "Test that the lode change tools register under the lode namespace."
  (let ((registry (make-instance 'tool-registry)))
    (lode-change-register-tools registry)
    (dolist (name '("reload" "define" "diff" "discard" "commit" "rollback"))
      (test-assert (tool-registry-find registry "lode" name)
                   (format nil "the lode.~A tool is registered" name)))))


(-> test-lode-change-commands-register () null)
(defun test-lode-change-commands-register ()
  "Test that the lode change commands are registered."
  (dolist (name '("lode.reload" "lode.define" "lode.diff"
                  "lode.discard" "lode.commit" "lode.rollback"))
    (test-assert (application-command-find name)
                 (format nil "the ~A command is registered" name))))
