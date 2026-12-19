(in-package #:autolith)

;;;; -- Lode Tool Tests --

(-> lode-tool-tests--context (configuration tool-registry) tool-context)
(defun lode-tool-tests--context (configuration registry)
  "Return a tool context for the mutating lode tools."
  (make-instance 'tool-context
                 :configuration configuration
                 :worker        nil
                 :conversation  (conversation-create configuration
                                                     :identifier "lode-tool-tests")
                 :registry      registry))

(-> lode-tool-tests--call
    (configuration tool-registry &key (:name string) (:system string))
    tool-result)
(defun lode-tool-tests--call (configuration registry &key name system)
  "Execute the lode tool NAME for SYSTEM through REGISTRY and return its result."
  (tool-registry-execute-native-call
   registry
   (json-object "namespace" "lode" "name" name
                "arguments" (json-object "system" system))
   (lode-tool-tests--context configuration registry)))

(-> lode-tool-tests--declare-fixture (string) null)
(defun lode-tool-tests--declare-fixture (name)
  "Declare the lode fixture NAME with its directory as a :file source."
  (declare-lode :system name
                :source (list ':file
                              (namestring (lode-activation-tests--fixture-directory name))))
  nil)

(-> test-lode-install-tool-verifies-and-enables () null)
(defun test-lode-install-tool-verifies-and-enables ()
  "Test that lode.install verifies and enables a lode and blocks a failed one."
  (with-test-configuration (configuration)
    (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
          (*lode-runs*           (make-hash-table :test #'equal))
          (*lode-installations*  (make-hash-table :test #'eq))
          (*lode-skill-registry* (make-hash-table :test #'equal)))
      (lode-activation-tests--register-fixture "lode-basic")
      (lode-activation-tests--register-fixture "lode-broken")
      (lode-status-tests--call-with-empty-registry
       (lambda ()
         (lode-status-tests--call-with-context
          (lambda ()
            (lode-tool-tests--declare-fixture "lode-basic")
            (lode-tool-tests--declare-fixture "lode-broken")
            (let ((registry (make-instance 'tool-registry)))
              (lode-register-tools registry)
              (setf (lode-state configuration "lode-basic") :disabled)
              (let ((result (lode-tool-tests--call configuration registry :name "install" :system "lode-basic")))
                (test-assert (tool-result-success-p result)
                             (format nil "lode.install verifies the declared lode: ~A"
                                     (tool-result-content result)))
                (test-assert (member "lode-basic" (lode-enabled-set configuration)
                                     :test #'string=)
                             "lode.install adds the verified lode to the enabled set")
                (test-assert (null (lode-disabled-set configuration))
                             "lode.install clears the disabled mark"))
             (let ((result (lode-tool-tests--call configuration registry :name "install" :system "lode-broken")))
              (test-assert (not (tool-result-success-p result))
                           "a blocking verification fails the install")
              (test-assert (eq (tool-result-error-code result) ':verification-failed)
                           "the install reports the verification failure code")
              (test-assert (not (member "lode-broken" (lode-enabled-set configuration)
                                        :test #'string=))
                           "a blocking verification does not enable the lode")))))))))
  nil)

(-> test-lode-activate-tool-contributes () null)
(defun test-lode-activate-tool-contributes ()
  "Test that lode.activate installs one lode's tool and skill and rejects repeats."
  (with-test-configuration (configuration)
    (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
          (*lode-runs*           (make-hash-table :test #'equal))
          (*lode-installations*  (make-hash-table :test #'eq))
          (*lode-skill-registry* (make-hash-table :test #'equal)))
      (lode-activation-tests--register-fixture "lode-basic")
      (lode-status-tests--call-with-empty-registry
       (lambda ()
         (lode-status-tests--call-with-context
          (lambda ()
            (lode-tool-tests--declare-fixture "lode-basic")
            (let ((registry (make-instance 'tool-registry)))
              (lode-register-tools registry)
              (let ((result (lode-tool-tests--call configuration registry :name "activate" :system "lode-basic")))
               (test-assert (tool-result-success-p result)
                            (format nil "lode.activate succeeds: ~A"
                                    (tool-result-content result)))
               (test-assert (eq (autolith-manager:run-status (lode-run-for "lode-basic"))
                                ':active)
                            "the activation run is active")
               (test-assert (tool-registry-find registry "lode-basic" "echo")
                            "activation installs the lode tool")
               (test-assert (lode-find-installed-skill "lode-basic.greeting")
                            "activation installs the lode skill"))
              (let ((result (lode-tool-tests--call configuration registry :name "activate" :system "lode-basic")))
               (test-assert (not (tool-result-success-p result))
                            "a second activation fails")
               (test-assert (eq (tool-result-error-code result) ':already-active)
                            "the second activation reports its code"))
              (let ((result (lode-tool-tests--call configuration registry :name "activate" :system "lode-unknown")))
               (test-assert (not (tool-result-success-p result))
                            "an undeclared activation fails")
               (test-assert (eq (tool-result-error-code result) ':unknown-lode)
                            "the undeclared activation reports its code")))))))))
  nil)

(-> test-lode-deactivate-tool-drains () null)
(defun test-lode-deactivate-tool-drains ()
  "Test that lode.deactivate drains a lode and rejects an inactive system."
  (with-test-configuration (configuration)
    (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
          (*lode-runs*           (make-hash-table :test #'equal))
          (*lode-installations*  (make-hash-table :test #'eq))
          (*lode-skill-registry* (make-hash-table :test #'equal)))
      (lode-activation-tests--register-fixture "lode-basic")
      (lode-status-tests--call-with-empty-registry
       (lambda ()
         (lode-status-tests--call-with-context
          (lambda ()
            (lode-tool-tests--declare-fixture "lode-basic")
            (let ((registry (make-instance 'tool-registry)))
              (lode-register-tools registry)
              (let ((result (lode-tool-tests--call configuration registry :name "activate" :system "lode-basic")))
               (test-assert (tool-result-success-p result)
                            "the activation succeeds"))
              (let* ((run    (lode-run-for "lode-basic"))
                     (result (lode-tool-tests--call configuration registry :name "deactivate" :system "lode-basic")))
                (test-assert (tool-result-success-p result)
                             (format nil "lode.deactivate succeeds: ~A"
                                     (tool-result-content result)))
                (test-assert (eq (autolith-manager:run-status run) ':done)
                             "deactivation finishes the run")
                (test-assert (null (tool-registry-find registry "lode-basic" "echo"))
                             "deactivation removes the lode tool")
                (test-assert (null (lode-find-installed-skill "lode-basic.greeting"))
                             "deactivation removes the lode skill")
                (test-assert (zerop (hash-table-count *lode-installations*))
                             "deactivation leaves no installation behind")
                (test-assert (null (lode-run-for "lode-basic"))
                             "deactivation forgets the run")
                (test-assert
                 (member "lode-basic" (lode-disabled-set configuration)
                         :test #'string=)
                 "deactivation marks the lode disabled")
                (test-assert
                 (not (member "lode-basic" (lode-enabled-set configuration)
                              :test #'string=))
                 "deactivation removes the lode from the enabled set"))
              (let ((result (lode-tool-tests--call configuration registry :name "deactivate" :system "lode-basic")))
               (test-assert (not (tool-result-success-p result))
                            "deactivation of an inactive lode fails")
               (test-assert (eq (tool-result-error-code result) ':not-active)
                            "the inactive deactivation reports its code")))))))))
  nil)

(-> test-lode-uninstall-tool () null)
(defun test-lode-uninstall-tool ()
  "Test that lode.uninstall removes deactivated or previously installed lodes."
  (with-test-configuration (configuration)
    (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
          (*lode-runs*           (make-hash-table :test #'equal))
          (*lode-installations*  (make-hash-table :test #'eq))
          (*lode-skill-registry* (make-hash-table :test #'equal)))
      (lode-activation-tests--register-fixture "lode-basic")
      (lode-status-tests--call-with-empty-registry
       (lambda ()
         (lode-status-tests--call-with-context
          (lambda ()
            (lode-tool-tests--declare-fixture "lode-basic")
            (let ((registry (make-instance 'tool-registry)))
              (lode-register-tools registry)
              (let ((result (lode-tool-tests--call configuration registry
                                                   :name "activate" :system "lode-basic")))
                (test-assert (tool-result-success-p result)
                             "the fixture lode activates"))
              (let ((result (lode-tool-tests--call configuration registry
                                                   :name "uninstall" :system "lode-basic")))
                (test-assert (not (tool-result-success-p result))
                             "an active lode cannot be uninstalled")
                (test-assert (eq (tool-result-error-code result) ':active)
                             "the active uninstall reports its code"))
              (let ((result (lode-tool-tests--call configuration registry
                                                   :name "deactivate" :system "lode-basic")))
                (test-assert (tool-result-success-p result)
                             "the fixture lode deactivates"))
              (let ((checkout-root (lode-store-checkout-root configuration)))
                (test-write-text
                 (merge-pathnames "lode-basic-checkout/lode-basic.asd" checkout-root)
                 "(asdf:defsystem \"lode-basic\")")
                (test-write-text
                 (merge-pathnames "other-checkout/other.asd" checkout-root)
                 "(asdf:defsystem \"other-lode\")"))
              (test-write-text
               (merge-pathnames "current.sexp"
                                (lode-change-root configuration "lode-basic"))
               "(:lode-change-current :version 1 :id \"probe\")")
              (setf (lode-state configuration "lode-basic") :enabled)
              (let ((result (lode-tool-tests--call configuration registry
                                                   :name "uninstall" :system "lode-basic")))
                (test-assert (not (tool-result-success-p result))
                             "an enabled lode cannot be uninstalled")
                (test-assert (eq (tool-result-error-code result) ':not-deactivated)
                             "the enabled uninstall reports its code"))
              (setf (lode-state configuration "lode-basic") :disabled)
              (let ((result (lode-tool-tests--call configuration registry
                                                   :name "uninstall" :system "lode-basic")))
                (test-assert (tool-result-success-p result)
                             (format nil "lode.uninstall succeeds: ~A"
                                     (tool-result-content result)))
                (test-assert (null (lode-state configuration "lode-basic"))
                             "uninstall removes the persisted lode state")
                (test-assert (not (uiop:directory-exists-p
                                   (uiop:ensure-directory-pathname
                                    (lode-change-root configuration "lode-basic"))))
                             "uninstall removes the lode change state")
                (test-assert
                 (not (uiop:directory-exists-p
                       (merge-pathnames "lode-basic-checkout/"
                                        (lode-store-checkout-root configuration))))
                 "uninstall removes the lode checkout")
                (test-assert
                 (uiop:directory-exists-p
                  (merge-pathnames "other-checkout/"
                                   (lode-store-checkout-root configuration)))
                 "uninstall keeps unrelated checkouts")
                (test-assert (null (asdf:registered-system "lode-basic"))
                             "uninstall clears the registered ASDF system"))
              (let ((result (lode-tool-tests--call configuration registry
                                                   :name "uninstall" :system "lode-basic")))
                (test-assert (not (tool-result-success-p result))
                             "a declared lode without state cannot be uninstalled")
                (test-assert (eq (tool-result-error-code result) ':not-installed)
                             "the uninstalled declaration reports its code"))
              (setf (lode-state configuration "lode-basic") :enabled)
              (lode--registry-restore nil)
              (let ((result (lode-tool-tests--call configuration registry
                                                   :name "uninstall" :system "lode-basic")))
                (test-assert (tool-result-success-p result)
                             "an undeclared previously installed lode uninstalls")
                (test-assert (null (lode-state configuration "lode-basic"))
                             "uninstall forgets the undeclared lode state"))
              (let ((result (lode-tool-tests--call configuration registry
                                                   :name "uninstall" :system "missing-lode")))
                (test-assert (not (tool-result-success-p result))
                             "an unknown lode cannot be uninstalled")
                (test-assert (eq (tool-result-error-code result) ':unknown-lode)
                             "the unknown uninstall reports its code")))))))))
  nil)

(-> lode-tool-tests--write-unregistered-lode (pathname string) pathname)
(defun lode-tool-tests--write-unregistered-lode (directory system)
  "Write a lode SYSTEM that ASDF cannot discover into DIRECTORY."
  (let ((manifest (merge-pathnames (format nil "~A.asd" system) directory))
        (source   (merge-pathnames "source.lisp" directory)))
    (with-open-file (stream manifest
                            :direction         :output
                            :if-exists         :supersede
                            :if-does-not-exist :create)
      (format stream "(asdf:defsystem ~S~%  :description \"A lode outside the ASDF source registry.\"~%  :version \"0.1.0\"~%  :defsystem-depends-on (\"autolith-asdf\")~%  :class \"autolith-asdf:system\"~%  :activate \"lode-basic:activate\"~%  :capabilities (\"skill\" \"tool\")~%  :components ((:file \"source\")))~%"
              system))
    (uiop:copy-file
     (merge-pathnames "source.lisp"
                      (lode-activation-tests--fixture-directory "lode-basic"))
     source)
    directory))

(-> test-lode-activate-registers-declared-source () null)
(defun test-lode-activate-registers-declared-source ()
  "Test that activation registers a declared lode that ASDF cannot discover."
  (with-test-configuration (configuration)
    (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
          (*lode-runs*           (make-hash-table :test #'equal))
          (*lode-installations*  (make-hash-table :test #'eq))
          (*lode-skill-registry* (make-hash-table :test #'equal)))
      (test-call-with-temporary-root
       (lambda (root)
         (let* ((system    (string-downcase (symbol-name (gensym "lode-unregistered-"))))
                (directory (merge-pathnames (format nil "~A/" system) root)))
           (ensure-directories-exist directory)
           (lode-tool-tests--write-unregistered-lode directory system)
           (lode-status-tests--call-with-empty-registry
            (lambda ()
              (lode-status-tests--call-with-context
               (lambda ()
                 (declare-lode :system system
                               :source (list ':file (namestring directory)))
                 (let ((registry (make-instance 'tool-registry)))
                   (lode-register-tools registry)
                   (test-assert (null (asdf:find-system system nil))
                                "ASDF does not discover the lode before activation")
                   (let ((result (lode-tool-tests--call configuration registry
                                                        :name "activate" :system system)))
                    (test-assert (tool-result-success-p result)
                                 (format nil "lode.activate registers the declared source: ~A"
                                         (tool-result-content result)))
                    (test-assert (eq (autolith-manager:run-status (lode-run-for system))
                                     ':active)
                                 "the declared lode is active")
                    (test-assert (tool-registry-find registry system "echo")
                                 "activation installs the lode tool"))
                   (let ((run (lode-run-for system)))
                     (when run
                         (lode-deactivate run :registry registry)))))))))))))
  nil)

(-> test-lode-tool-parameters () null)
(defun test-lode-tool-parameters ()
  "Test that a lode tool publishes its declared parameters and validates them."
  (with-test-configuration (configuration)
    (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
          (*lode-runs*           (make-hash-table :test #'equal))
          (*lode-installations*  (make-hash-table :test #'eq))
          (*lode-skill-registry* (make-hash-table :test #'equal)))
      (lode-activation-tests--register-fixture "lode-basic")
      (lode-status-tests--call-with-empty-registry
       (lambda ()
         (lode-status-tests--call-with-context
          (lambda ()
            (lode-tool-tests--declare-fixture "lode-basic")
            (let ((registry (make-instance 'tool-registry)))
              (lode-register-tools registry)
              (let ((result (lode-tool-tests--call configuration registry :name "activate" :system "lode-basic")))
               (test-assert (tool-result-success-p result)
                            (format nil "lode.activate succeeds: ~A"
                                    (tool-result-content result))))
              (let* ((tool       (tool-registry-find registry "lode-basic" "echo"))
                     (schema     (tool-parameters tool))
                     (properties (json-get schema "properties"))
                     (required   (json-get schema "required")))
                (test-assert (json-object-p properties)
                             "the lode tool publishes an object property map")
                (test-assert (json-get properties "text")
                             "the lode tool publishes its declared parameter")
                (test-assert (find "text" required :test #'string=)
                             "the lode tool marks its required parameter"))
              (flet ((echo (arguments)
                       (tool-registry-execute-native-call
                        registry
                        (json-object "namespace" "lode-basic" "name" "echo"
                                     "arguments" arguments)
                        (lode-tool-tests--context configuration registry))))
                (let ((result (echo (json-object "text" "hi"))))
                  (test-assert (tool-result-success-p result)
                               "the declared parameter reaches the handler"))
                (let ((result (echo (json-object))))
                  (test-assert (not (tool-result-success-p result))
                               "a missing required parameter fails the call")
                  (test-assert (search "required arguments are missing"
                                       (tool-result-content result))
                               "the failure names the missing required argument"))
                (let ((result (echo (json-object "wrong" "x"))))
                  (test-assert (not (tool-result-success-p result))
                               "an unknown parameter fails the call")
                  (test-assert (search "unknown arguments"
                                       (tool-result-content result))
                               "the failure names the unknown argument"))))))))))
  (let* ((definition (make-instance 'autolith-asdf:tool-definition
                                    :lode nil :name "empty" :description "d"
                                    :usage "u" :handler #'identity
                                    :parameters '()))
         (schema     (lode--tool-parameters definition))
         (properties (json-get schema "properties")))
    (test-assert (and (json-object-p properties)
                      (zerop (hash-table-count properties)))
                 "a command with no parameters publishes an empty property map"))
  nil)

(-> test-lode-info-tool () null)
(defun test-lode-info-tool ()
  "Test that lode.info lists one active lode and rejects an unknown one."
  (with-test-configuration (configuration)
    (let* ((source                (lode-registration-source "info-fixture"))
           (lode                  (make-instance 'autolith-asdf:system
                                                 :name         "info-fixture"
                                                 :capabilities '(:skill :tool)))
           (tool                  (make-instance 'autolith-asdf:tool-definition
                                                 :lode        lode
                                                 :name        "echo"
                                                 :description "Echo the text."
                                                 :related     nil
                                                 :usage       "(info-fixture.echo)"
                                                 :parameters  nil
                                                 :handler     #'identity))
           (skill                 (make-instance 'autolith-asdf:skill-definition
                                                 :lode            lode
                                                 :name            "info-fixture.usage"
                                                 :description     "How to use the fixture."
                                                 :related         nil
                                                 :instructions    "Use the echo command."
                                                 :form            '(:autolith-skill
                                                                    :version 1
                                                                    :name "info-fixture.usage"
                                                                    :description "How to use the fixture."
                                                                    :instructions "Use the echo command.")
                                                 :source-pathname #p"/tmp/info-fixture.lisp"))
           (*lode-installations*  (make-hash-table :test #'eq))
           (*lode-skill-registry* (make-hash-table :test #'equal)))
      (setf (gethash source *lode-installations*)
            (make-instance 'lode-installation
                           :source source
                           :system "info-fixture"
                           :tools  (list tool)
                           :skills (list skill)))
      (let ((registry (make-instance 'tool-registry)))
        (lode-register-tools registry)
        (let ((result (lode-tool-tests--call configuration registry
                                             :name "info" :system "info-fixture")))
          (test-assert (tool-result-success-p result)
                       (format nil "lode.info reads an active lode: ~A"
                               (tool-result-content result)))
          (test-assert (search "info-fixture.echo" (tool-result-content result))
                       "lode.info lists the lode commands")
          (test-assert (search "info-fixture.usage" (tool-result-content result))
                       "lode.info lists the lode skills"))
        (let ((result (lode-tool-tests--call configuration registry
                                             :name "info" :system "missing")))
          (test-assert (not (tool-result-success-p result))
                       "lode.info rejects an inactive lode")
          (test-assert (eq (tool-result-error-code result) ':unknown-lode)
                       "lode.info reports the unknown-lode code")))))
  nil)

(-> test-lode-tool-operation-error () null)
(defun test-lode-tool-operation-error ()
  "Test that an operation failure becomes a tool error with the dotted name and code."
  (with-test-configuration (configuration)
    (let ((registry (make-instance 'tool-registry)))
      (lode-register-tools registry)
      (let ((tool (tool-registry-find registry "lode" "status")))
        (test-assert (not (null tool))
                     "the status tool is registered")
        (handler-case
            (progn
              (tool-execute tool
                            (lode-tool-tests--context configuration registry)
                            (json-object "system" "missing-lode"))
              (test-assert nil "lode.status rejects an undeclared system"))
          (tool-error (condition)
            (test-assert (string= (tool-error-tool-name condition) "lode.status")
                         "the tool error names the dotted tool")
            (test-assert (eq (tool-error-code condition) ':unknown-lode)
                         "the tool error carries the operation code")
            (test-assert (not (typep condition 'lode-operation-error))
                         "the operation error is translated for the tool layer"))))))
  nil)

(-> test-lode-commit-tool-without-title () null)
(defun test-lode-commit-tool-without-title ()
  "Test that the commit tool accepts a call without the optional title."
  (with-test-configuration (configuration)
    (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
          (*lode-runs*           (make-hash-table :test #'equal))
          (*lode-installations*  (make-hash-table :test #'eq))
          (*lode-skill-registry* (make-hash-table :test #'equal)))
      (lode-activation-tests--register-fixture "lode-basic")
      (lode-status-tests--call-with-empty-registry
       (lambda ()
         (lode-status-tests--call-with-context
          (lambda ()
            (lode-tool-tests--declare-fixture "lode-basic")
            (let ((registry (make-instance 'tool-registry)))
              (lode-register-tools registry)
              (lode-change-register-tools registry)
              (let ((result (lode-tool-tests--call configuration registry
                                                   :name "activate" :system "lode-basic")))
                (test-assert (tool-result-success-p result)
                             (format nil "lode.activate succeeds: ~A"
                                     (tool-result-content result))))
              (lode-change-stage configuration
                                 "lode-basic"
                                 :source   "(defun lode-basic::echo (arguments) \"changed\")"
                                 :package  "lode-basic"
                                 :registry registry)
              (test-assert (= 1 (length (lode-change-pending configuration "lode-basic")))
                           "the change is journaled")
              (let ((result (lode-tool-tests--call configuration registry
                                                   :name "commit" :system "lode-basic")))
                (test-assert (tool-result-success-p result)
                             (format nil "lode.commit without a title succeeds: ~A"
                                     (tool-result-content result)))
                (test-assert (null (lode-change-pending configuration "lode-basic"))
                             "the commit clears the journal")
                (test-assert (stringp (lode-change-current configuration "lode-basic"))
                             "the commit selects the change set")))))))))
  nil)

(-> test-lode-tool-user-callable () null)
(defun test-lode-tool-user-callable ()
  "Test that command-backed lode tools are hidden from the user-callable surface."
  (let ((registry (make-instance 'tool-registry)))
    (lode-register-tools registry)
    (lode-change-register-tools registry)
    (dolist (name '("list" "info" "reload" "define" "diff" "discard" "commit" "rollback"))
      (let ((tool (tool-registry-find registry "lode" name)))
        (test-assert (not (null tool))
                     (format nil "the lode.~A tool is registered" name))
        (test-assert (not (tool-user-callable-p tool))
                     (format nil "lode.~A is not user-callable while a command owns it"
                             name))))
    (dolist (name '("status" "install" "activate" "deactivate"))
      (let ((tool (tool-registry-find registry "lode" name)))
        (test-assert (not (null tool))
                     (format nil "the lode.~A tool is registered" name))
        (test-assert (tool-user-callable-p tool)
                     (format nil "lode.~A is user-callable" name)))))
  nil)

(-> test-lode-tool-storm-guard-exemption () null)
(defun test-lode-tool-storm-guard-exemption ()
  "Test that the read-only diff tool is exempt from the mutating-call guard and reload is not."
  (let ((registry (make-instance 'tool-registry)))
    (lode-change-register-tools registry)
    (let ((diff   (tool-registry-find registry "lode" "diff"))
          (reload (tool-registry-find registry "lode" "reload")))
      (test-assert (not (null diff))
                   "the diff tool is registered")
      (test-assert (not (null reload))
                   "the reload tool is registered")
      (test-assert (tool-storm-guard-exempt-p diff)
                   "lode.diff is exempt from the mutating-call guard")
      (test-assert (not (tool-storm-guard-exempt-p reload))
                   "lode.reload is not exempt from the mutating-call guard")))
  nil)

(-> test-lode-diff-tool-reports-change-failure () null)
(defun test-lode-diff-tool-reports-change-failure ()
  "Test that lode.diff reports a malformed change journal as a lode change failure."
  (with-test-configuration (configuration)
    (let ((registry (make-instance 'tool-registry)))
      (lode-change-register-tools registry)
      (lode-change--write (lode-change-current-pathname configuration "lode-basic")
                          '(:not-a-lode-change-current))
      (let ((result (lode-tool-tests--call configuration registry
                                           :name "diff" :system "lode-basic")))
        (test-assert (not (tool-result-success-p result))
                     "lode.diff rejects a malformed change journal")
        (test-assert (eq (tool-result-error-code result) ':lode-change-failed)
                     "the diff reports the lode change failure code"))))
  nil)
