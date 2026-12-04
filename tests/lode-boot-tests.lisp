(in-package #:autolith)

;;;; -- Lode Boot Tests --

(-> test-lode-boot-activates-enabled-set () null)
(defun test-lode-boot-activates-enabled-set ()
  "Boot activates the enabled set in activation-dependency order."
  (let ((*lode-manager*         (make-instance 'autolith-manager:manager))
        (*lode-runs*            (make-hash-table :test #'equal))
        (*lode-installations*   (make-hash-table :test #'eq))
        (*lode-skill-registry*  (make-hash-table :test #'equal)))
    (lode-activation-tests--register-fixture "lode-basic")
    (lode-activation-tests--register-fixture "lode-dependent")
    (with-test-configuration (configuration)
      (lode-declaration-tests--call-with-empty-registry
       (lambda ()
         (lode-declaration-tests--call-with-context
          #P"/tmp/opencode/init.lisp"
          (lambda ()
            (dolist (name '("lode-basic" "lode-dependent"))
              (declare-lode
               :system name
               :source (list :file
                             (namestring
                              (lode-activation-tests--fixture-directory name)))))
            (setf (lode-enabled-set configuration)
                  (list "lode-dependent" "lode-basic"))
            (multiple-value-bind (runs failures)
                (lode-boot configuration)
              (test-assert (null failures)
                           "the boot reports no failures")
              (test-assert (= (length runs) 2)
                           "the boot activates both enabled lodes")
              (test-assert
               (eq (autolith-manager:run-status (lode-run-for "lode-basic")) ':active)
               "the dependency lode is active")
              (test-assert
               (eq (autolith-manager:run-status (lode-run-for "lode-dependent")) ':active)
               "the dependent lode is active"))
            (dolist (run (lode-active-runs))
              (lode-deactivate run)))))))))
