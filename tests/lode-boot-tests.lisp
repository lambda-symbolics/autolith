(in-package #:autolith)

;;;; -- Lode Boot Tests --

(-> test-lode-boot-activates-enabled-set () null)
(defun test-lode-boot-activates-enabled-set ()
  "Boot activates the enabled set in activation-dependency order."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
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
            (setf (lode-state configuration "lode-dependent") :enabled)
            (setf (lode-state configuration "lode-basic") :enabled)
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

(-> test-lode-startup-installs-and-activates-declared () null)
(defun test-lode-startup-installs-and-activates-declared ()
  "Test that configuration startup verifies, enables, and activates a declared lode."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (lode-activation-tests--register-fixture "lode-basic")
    (with-test-configuration (configuration)
      (lode-declaration-tests--call-with-empty-registry
       (lambda ()
         (test-write-text
          (configuration-user-init-path configuration)
          (format nil "(declare-lode :system \"lode-basic\" :source '(:file ~S))"
                  (namestring
                   (lode-activation-tests--fixture-directory "lode-basic"))))
         (unwind-protect
              (progn
                  (test-assert (null (application--load-extension-configuration configuration))
                               "startup reports no lode failures")
                (test-assert (member "lode-basic"
                                     (lode-enabled-set configuration)
                                     :test #'string=)
                             "startup verifies and enables the declared lode")
                (test-assert
                 (eq (autolith-manager:run-status (lode-run-for "lode-basic"))
                     ':active)
                 "startup activates the enabled lode"))
           (dolist (run (lode-active-runs))
             (lode-deactivate run))))))))

(-> test-lode-startup-pristine-skips () null)
(defun test-lode-startup-pristine-skips ()
  "Test that pristine startup skips lode installation and activation."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (lode-activation-tests--register-fixture "lode-basic")
    (with-test-configuration (configuration)
      (lode-declaration-tests--call-with-empty-registry
       (lambda ()
         (lode-declaration-tests--call-with-context
          #P"/tmp/opencode/init.lisp"
          (lambda ()
            (declare-lode
             :system "lode-basic"
             :source (list :file
                           (namestring
                            (lode-activation-tests--fixture-directory "lode-basic"))))
            (application--load-extension-configuration configuration :pristine-p t)
            (test-assert (null (lode-enabled-set configuration))
                         "pristine startup does not install declared lodes")
            (setf (lode-state configuration "lode-basic") :enabled)
            (application--load-extension-configuration configuration :pristine-p t)
            (test-assert (null (lode-run-for "lode-basic"))
                         "pristine startup does not activate enabled lodes"))))))))

(-> test-lode-startup-skips-disabled-declaration () null)
(defun test-lode-startup-skips-disabled-declaration ()
  "Test that startup skips an explicitly disabled declared lode."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (lode-activation-tests--register-fixture "lode-basic")
    (with-test-configuration (configuration)
      (lode-declaration-tests--call-with-empty-registry
       (lambda ()
         (lode-declaration-tests--call-with-context
          #P"/tmp/opencode/init.lisp"
          (lambda ()
            (declare-lode
             :system "lode-basic"
             :source (list :file
                           (namestring
                            (lode-activation-tests--fixture-directory "lode-basic"))))
            (setf (lode-state configuration "lode-basic") :disabled)
            (multiple-value-bind (runs failures)
                (lode-startup configuration)
              (test-assert (null failures)
                           "disabled startup reports no failures")
              (test-assert (null runs)
                           "startup does not activate a disabled lode")
              (test-assert (null (lode-enabled-set configuration))
                           "startup does not enable a disabled declaration")
              (test-assert (null (lode-run-for "lode-basic"))
                           "disabled lode remains inactive")
              (test-assert (equal (lode-disabled-set configuration)
                                  (list "lode-basic"))
                           "disabled state persists after startup")))))))))

(-> test-lode-startup-reports-declaration-failure () null)
(defun test-lode-startup-reports-declaration-failure ()
  "Test that startup reports failed declaration verification and leaves it disabled."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (with-test-configuration (configuration)
      (lode-declaration-tests--call-with-empty-registry
       (lambda ()
         (test-write-text
          (configuration-user-init-path configuration)
          (format nil "(declare-lode :system \"missing-lode\" :source '(:file ~S))"
                  (namestring
                   (merge-pathnames "absent-lode/"
                                    (test-configuration-root configuration)))))
         (let ((failures (application--load-extension-configuration configuration)))
           (test-assert (= (length failures) 1)
                        "startup reports the failed declaration")
           (test-assert (string= (first (first failures)) "missing-lode")
                        "the failure names the declared system")
           (test-assert (null (lode-state configuration "missing-lode"))
                        "the failed declaration is not enabled")
           (test-assert (null (lode-run-for "missing-lode"))
                        "the failed declaration is not activated")))))))

(-> test-lode-startup-failure-document () null)
(defun test-lode-startup-failure-document ()
  "Test that startup lode failures render actionable error documents."
  (let* ((report
           (make-instance
            'lode-verification-report
            :system "name"
            :steps  (list (make-instance 'lode-verification-step
                                         :name   ':load
                                         :status ':failed
                                         :report "missing helper"))))
         (verification-document
           (application-lode-startup-failure-document (list "name" report)))
         (verification-text (document-text verification-document))
         (condition-document
           (application-lode-startup-failure-document
            (list "other" (make-condition 'simple-error
                                          :format-control "activation failed"))))
         (condition-text    (document-text condition-document)))
    (test-assert (eq (getf verification-document :level) ':error)
                 "the failure notice is an error")
    (test-assert (eq (getf verification-document :subject) ':lode-startup)
                 "the failure notice identifies the lode startup domain")
    (test-assert (and (search "name" verification-text)
                      (search "load" verification-text)
                      (search "missing helper" verification-text))
                 "the failure notice names the lode and failed verification step")
    (test-assert (search "lode.install" verification-text)
                 "the failure notice tells the user how to retry installation")
    (test-assert (search "activation failed" condition-text)
                 "a boot failure shows its condition report")))

(-> test-lode-state-rejects-invalid-records () null)
(defun test-lode-state-rejects-invalid-records ()
  "Test that duplicate or malformed lode state records are rejected."
  (with-test-configuration (configuration)
    (dolist (case
             (list
              (cons "duplicate system"
                    "(:lode-plugins :version 1 :systems ((:system \"dup\" :state :enabled) (:system \"dup\" :state :disabled)))")
              (cons "empty system"
                    "(:lode-plugins :version 1 :systems ((:system \"\" :state :enabled)))")
              (cons "bad state"
                    "(:lode-plugins :version 1 :systems ((:system \"bad\" :state :maybe)))")))
      (test-write-text (lode-state-file configuration) (cdr case))
      (test-assert
       (handler-case
           (progn (lode-state configuration "dup") nil)
         (lode-declaration-error (condition)
           (eq (lode-declaration-error-field condition) :systems)))
       (format nil "invalid lode state rejects: ~A" (car case))))))

(-> test-lode-rebuild-reports-missing-system () null)
(defun test-lode-rebuild-reports-missing-system ()
  "Test that a mutation needing a missing system fails the rebuild."
  (with-test-configuration (configuration)
    (let* ((identifier (make-identifier))
           (directory  (image-commit--directory configuration identifier))
           (script     (merge-pathnames "reconstruct.lisp" directory))
           (manifest   (merge-pathnames "manifest.sexp" directory))
           (entries    (list (list :kind   :set
                                   :id     "missing-system"
                                   :target "lode-rebuild-test"
                                   :source "(asdf:load-system \"autolith-missing-system\")"))))
      (ensure-directories-exist directory)
      (image-commit-write-script script
                                 :identifier identifier
                                 :title      "missing system"
                                 :entries    entries)
      (image-commit--write-form-atomically
       manifest
       (image-commit--manifest-form
        :identifier                    identifier
        :parent-identifier             nil
        :title                         "missing system"
        :source-commit                 nil
        :script-pathname               script
        :entries                       entries
        :consumed-mutation-identifiers nil
        :journal-position              0
        :created-at                    (get-universal-time)))
      (image-commit--write-form-atomically
       (configuration-current-image-commit-path configuration)
       (list :current-image-commit
             :version 1
             :id             identifier
             :manifest       (namestring manifest)
             :history-commit nil))
      (multiple-value-bind (runs failures)
          (lode-rebuild configuration)
        (declare (ignore runs))
        (test-assert (= (length failures) 1)
                     "the rebuild reports one failure")
        (test-assert (search "autolith-missing-system" (rest (first failures)))
                     "the report names the missing system")))))
