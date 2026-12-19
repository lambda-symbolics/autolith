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
                (application--load-extension-configuration configuration)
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

(-> test-lode-state-migrates-legacy-sets () null)
(defun test-lode-state-migrates-legacy-sets ()
  "Test that legacy enabled and disabled sets migrate to one state file."
  (with-test-configuration (configuration)
    (test-write-text
     (lode-enabled-set-file configuration)
     "(:lode-enabled :version 1 :systems (\"lode-basic\" \"shared\"))")
    (test-write-text
     (lode-disabled-set-file configuration)
     "(:lode-disabled :version 1 :systems (\"lode-broken\" \"shared\"))")
    (test-assert (equal (lode-enabled-set configuration)
                        (list "lode-basic"))
                 "migration keeps enabled systems and disabled wins")
    (test-assert (equal (lode-disabled-set configuration)
                        (list "lode-broken" "shared"))
                 "migration keeps disabled systems")
    (test-assert (probe-file (lode-state-file configuration))
                 "migration writes the unified state file")
    (test-assert (not (probe-file (lode-enabled-set-file configuration)))
                 "migration renames the legacy enabled file")
    (test-assert (not (probe-file (lode-disabled-set-file configuration)))
                 "migration renames the legacy disabled file")
    (test-assert (probe-file (merge-pathnames "enabled.sexp.migrated"
                                              (lode-store-root configuration)))
                 "migration preserves the legacy enabled file")
    (test-assert (probe-file (merge-pathnames "disabled.sexp.migrated"
                                              (lode-store-root configuration)))
                 "migration preserves the legacy disabled file")))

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

(-> test-lode-image-cache-key () null)
(defun test-lode-image-cache-key ()
  "Test that the image layer key ignores the workspace path and changes with content."
  (let* ((identity (lode-tests--identity "a91c04f0"
                                         :source "github.com/example/utils"))
         (layer-a  (lode-image-layer-3 "source-a" "/workspace/a"
                                       :global-lodes (list identity)))
         (layer-b  (lode-image-layer-3 "source-a" "/workspace/b"
                                       :global-lodes (list identity)))
         (layer-c  (lode-image-layer-3 "source-a" "/workspace/a"
                                       :global-lodes    (list identity)
                                       :mutation-commit "mutation")))
    (test-assert (equal (lode-image-layer-key layer-a)
                        (lode-image-layer-key layer-b))
                 "the key ignores the project path")
    (test-assert (not (equal (lode-image-layer-key layer-a)
                             (lode-image-layer-key layer-c)))
                 "the key changes with the mutation commit")))

(-> test-lode-rebuild-reports-missing-system () null)
(defun test-lode-rebuild-reports-missing-system ()
  "Test that a mutation needing a missing system fails the rebuild."
  (with-test-configuration (configuration)
    (let* ((identifier (make-identifier))
           (directory  (image-commit--directory configuration identifier))
           (script     (merge-pathnames "reconstruct.lisp" directory))
           (manifest   (merge-pathnames "manifest.sexp" directory))
           (entries    (list (list :kind   :legacy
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
