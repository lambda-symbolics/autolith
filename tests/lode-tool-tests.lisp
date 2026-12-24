(in-package #:autolith)

;;;; -- Lode Tool Tests --

(-> lode-tool-tests--context (configuration tool-registry &key (:authorize-p boolean)) tool-context)
(defun lode-tool-tests--context (configuration registry &key (authorize-p t))
  "Return a tool context for the mutating lode tools."
  (make-instance 'tool-context
                 :configuration               configuration
                 :worker                      nil
                 :conversation                (conversation-create configuration
                                                                   :identifier "lode-tool-tests")
                 :registry                    registry
                 :tool-authorization-function (when authorize-p (constantly ':allow))))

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
                :trust  ':host
                :source (list ':file
                              (namestring (lode-activation-tests--fixture-directory name))))
  nil)

(-> test-lode-install-tool-activates-and-enables () null)
(defun test-lode-install-tool-activates-and-enables ()
  "Test install publication, cleanup, and retry after a failed activation."
  (with-test-configuration (configuration)
    (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
          (*lode-runs*           (make-hash-table :test #'equal))
          (*lode-installations*  (make-hash-table :test #'eq))
          (*lode-skill-registry* (make-hash-table :test #'equal)))
      (lode-status-tests--call-with-empty-registry
       (lambda ()
         (lode-status-tests--call-with-context
          (lambda ()
            (let ((registry   (make-instance 'tool-registry))
                  (configured 0))
              (declare-lode :system "lode-basic"
                            :trust  ':host
                            :source (list ':file (namestring (lode-activation-tests--fixture-directory "lode-basic")))
                            :config (lambda ()
                                      (when (= (incf configured) 1)
                                        (signal 'serious-condition))))
              (lode-tool-tests--declare-fixture "lode-broken")
              (lode-register-tools registry)
              (unwind-protect
                   (flet ((call (operation system)
                            (lode-tool-tests--call configuration registry :name operation :system system)))
                     (setf (lode-state configuration "lode-basic") ':disabled)
                     (test-assert (eq (tool-result-error-code (call "install" "lode-basic")) ':activation-failed)
                                  "a serious configuration failure aborts installation")
                     (test-assert (and (eq (lode-state configuration "lode-basic") ':disabled)
                                       (not (lode--active-run-p (lode-run-for "lode-basic")))
                                       (null (tool-registry-find registry "lode-basic" "echo")))
                                  "the failed installation preserves state and removes contributions")
                     (let ((result (call "install" "lode-basic")))
                       (test-assert (tool-result-success-p result) (tool-result-content result)))
                     (test-assert (= configured 2) "the configuration hook ran once per install attempt")
                     (test-assert (eq (lode-state configuration "lode-basic") ':enabled) "install enables the lode")
                     (test-assert (tool-registry-find registry "lode-basic" "echo") "install publishes the tool")
                     (test-assert (eq (tool-result-error-code (call "install" "lode-basic")) ':already-active)
                                  "a second install rejects the active run")
                     (test-assert (tool-result-success-p (call "deactivate" "lode-basic")) "deactivation succeeds")
                     (test-assert (null (tool-registry-find registry "lode-basic" "echo")) "deactivation removes the tool")
                     (let ((result (call "install" "lode-broken")))
                       (test-assert (eq (tool-result-error-code result) ':activation-failed)
                                    "install reports the activation failure"))
                     (test-assert (null (lode-state configuration "lode-broken")) "a failed install does not enable the lode")
                     (let ((failed (lode-run-for "lode-broken")))
                       (test-assert (eq (tool-result-error-code (call "activate" "lode-broken")) ':activation-failed)
                                    "activation retries the failed entry point")
                       (test-assert (not (eq failed (lode-run-for "lode-broken")))
                                    "the retry records a new run")))
                (dolist (run (lode-active-runs))
                  (lode-deactivate run :registry registry))
                (tool-registry-close-runtime-state registry)))))))))
  nil)

(-> test-lode-activate-tool-contributes () null)
(defun test-lode-activate-tool-contributes ()
  "Test activation publication, state-write rollback, retry, and rejection of repeats."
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
              (setf (lode-state configuration "lode-basic") ':disabled)
              (test-call-with-function-replacements
               (list (list 'lode-state--write
                           (lambda (configuration entries)
                             (declare (ignore entries))
                             (error 'file-error :pathname (lode-state-file configuration)))))
               (lambda ()
                 (let ((result (lode-tool-tests--call configuration registry :name "activate" :system "lode-basic")))
                   (test-assert (eq (tool-result-error-code result) ':activation-failed)
                                "activation reports a state write failure"))))
              (test-assert (and (eq (lode-state configuration "lode-basic") ':disabled)
                                (not (lode--active-run-p (lode-run-for "lode-basic")))
                                (null (tool-registry-find registry "lode-basic" "echo")))
                           "the failed activation preserves state and removes contributions")
              (let ((result (lode-tool-tests--call configuration registry :name "activate" :system "lode-basic")))
               (test-assert (tool-result-success-p result)
                            (format nil "lode.activate succeeds: ~A"
                                    (tool-result-content result)))
               (test-assert (null (lode-state configuration "lode-basic"))
                            "the successful retry clears the disabled mark")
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
              (let ((drained nil))
                (let ((*extension-registration-source* (lode-registration-source "lode-basic")))
                  (tool-registry-register-initializer
                   'test-lode-uninstall-cleanup
                   (lambda (target configuration)
                     (declare (ignore configuration))
                     (when (eq target registry)
                       (lambda () (setf drained t))))))
                (test-assert
                 (tool-result-success-p (lode-tool-tests--call configuration registry
                                                               :name "uninstall" :system "lode-basic"))
                 "An inactive lode with residual registrations uninstalls.")
                (test-assert drained "Uninstall runs the cleanup of residual native registrations."))
              (progn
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

(-> lode-tool-tests--write-unregistered-lode
    (pathname string &key (:marker (option string)))
    pathname)
(defun lode-tool-tests--write-unregistered-lode (directory system &key marker)
  "Write a lode SYSTEM outside ASDF discovery, with optional echo MARKER."
  (let ((manifest (merge-pathnames (format nil "~A.asd" system) directory))
        (source   (merge-pathnames "source.lisp" directory))
        (fixture  (merge-pathnames "source.lisp"
                                  (lode-activation-tests--fixture-directory "lode-basic"))))
    (ensure-directories-exist directory)
    (with-open-file (stream manifest
                            :direction         :output
                            :if-exists         :supersede
                            :if-does-not-exist :create)
      (format stream "(asdf:defsystem ~S~%  :description \"A lode outside the ASDF source registry.\"~%  :version \"0.1.0\"~%  :defsystem-depends-on (\"autolith-asdf\")~%  :class \"autolith-asdf:system\"~%  :activate \"lode-basic:activate\"~%  :capabilities (\"skill\" \"tool\")~%  :components ((:file \"source\")))~%"
              system))
    (if marker
        (with-open-file (input fixture)
          (with-open-file (output source :direction ':output :if-exists ':supersede
                                        :if-does-not-exist ':create)
            (let ((*read-eval* nil)
                  (*package*   (find-package ':autolith)))
              (loop for form = (read input nil input)
                    until (eq form input)
                    do (when (and (consp form)
                                  (eq (first form) 'autolith-asdf:defcommand)
                                  (eq (second form) 'echo))
                         (setf form (append (butlast form) (list marker))))
                       (write form :stream output :pretty t :case ':downcase)
                       (terpri output)))))
        (uiop:copy-file fixture source))
    directory))

(-> lode-tool-tests--check-declared-source
    (&key (:root pathname) (:configuration configuration)
     (:registered-p boolean) (:loaded-p boolean))
    null)
(defun lode-tool-tests--check-declared-source (&key root configuration registered-p loaded-p)
  "Test that declared sources match registered manifests before install or activation."
  (let* ((system   (string-downcase (symbol-name (gensym "lode-origin-"))))
         (first    (merge-pathnames (format nil "~A/first/" system) root))
         (second   (merge-pathnames (format nil "~A/second/" system) root))
         (registry (make-instance 'tool-registry))
         (original nil)
         (selected (if registered-p first second))
         (marker   (if registered-p "first checkout" "second checkout")))
    (lode-tool-tests--write-unregistered-lode first system :marker "first checkout")
    (lode-tool-tests--write-unregistered-lode second system :marker "second checkout")
    (lode--registry-restore nil)
    (lode-register-tools registry)
    (unwind-protect
         (progn
           (when registered-p
             (asdf:load-asd (merge-pathnames (format nil "~A.asd" system) first))
             (setf original (asdf:registered-system system))
             (when loaded-p
               (lode--ensure-load-hook)
               (asdf:load-system system)))
           (declare-lode :system system :trust ':host :source (list ':file (namestring second)))
           (setf (lode-state configuration system) :disabled)
           (if registered-p
               (progn
                 (dolist (operation '("install" "activate"))
                   (let ((result (lode-tool-tests--call configuration registry
                                                       :name operation :system system)))
                     (test-assert (not (tool-result-success-p result))
                                  "a conflicting declaration fails before installation")
                    (test-assert (eq (tool-result-error-code result) ':source-failed)
                                 "the operation reports a source failure"))
                   (test-assert (eq (lode-state configuration system) ':disabled)
                                "a conflict preserves the persisted disabled state")
                   (test-assert (eq original (asdf:registered-system system))
                                "a conflict preserves the registered system")
                   (test-assert (eq (not (null (asdf:component-loaded-p original))) loaded-p)
                                "a conflict preserves the component load state"))
                 (test-assert
                  (handler-case
                      (progn
                        (lode-activate system :configuration configuration
                                             :registry registry :force-p t)
                        nil)
                    (lode-source-conflict (condition)
                      (and (equal (lode-source-conflict-registered-manifest condition)
                                  (asdf:system-source-file original))
                           (equal (platform-truename
                                   *platform* (lode-source-conflict-declared-location condition))
                                  (platform-truename *platform* second)))))
                  "forced activation reports both origins in a typed conflict")
                 (lode--registry-restore nil)
                 (declare-lode :system system :trust ':host :source (list ':file (namestring first))))
               (test-assert (null (asdf:find-system system nil))
                            "ASDF cannot discover an unregistered declared source"))
           (let ((result (lode-tool-tests--call configuration registry
                                               :name "activate" :system system)))
             (test-assert (tool-result-success-p result)
                          (format nil "the matching declared source activates: ~A"
                                  (tool-result-content result))))
           (test-assert (null (lode-state configuration system))
                        "successful activation clears the disabled state")
           (flet ((check-marker ()
                    (let ((result
                            (tool-registry-execute-native-call
                             registry
                             (json-object "namespace" system "name" "echo"
                                          "arguments" (json-object "text" "probe"))
                             (lode-tool-tests--context configuration registry))))
                      (test-assert (tool-result-success-p result)
                                   "the selected checkout supplies a callable tool")
                      (test-assert (string= marker (tool-result-content result))
                                   "the tool runs code from the selected checkout"))))
             (check-marker)
             (lode-deactivate (lode-run-for system) :registry registry)
             (lode-activate system :configuration configuration :registry registry :force-p t)
             (check-marker)
             (with-test-fixture (':symbolic-links "lode source aliases")
              (let* ((link  (merge-pathnames (format nil "~A/alias" system) root))
                     (alias (uiop:ensure-directory-pathname link)))
                (test-fixture-make-symbolic-link *platform* (namestring selected)
                                                (namestring link))
                (unwind-protect
                     (progn
                       (lode--registry-restore nil)
                       (declare-lode :system system :trust ':host :source (list ':file (namestring alias)))
                       (test-assert (eq (asdf:registered-system system)
                                        (lode-register-declared-system
                                         system :configuration configuration))
                                    "canonical aliases identify the registered manifest")
                       (lode-deactivate (lode-run-for system) :registry registry)
                       (lode-activate system :configuration configuration
                                            :registry registry :force-p t)
                       (check-marker))
                 (test-fixture-remove-link *platform* (namestring link)))))))
      (when-let ((run (lode-run-for system)))
        (lode-deactivate run :registry registry))
      (tool-registry-close-runtime-state registry)
      (asdf:clear-system system)))
  nil)

(-> test-lode-activate-registers-declared-source () null)
(defun test-lode-activate-registers-declared-source ()
  "Test that activation and installation honor declared manifest origins."
  (with-test-configuration (configuration)
    (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
          (*lode-runs*           (make-hash-table :test #'equal))
          (*lode-installations*  (make-hash-table :test #'eq))
          (*lode-skill-registry* (make-hash-table :test #'equal)))
      (test-call-with-temporary-root
       (lambda (root)
         (lode-status-tests--call-with-empty-registry
          (lambda ()
            (lode-status-tests--call-with-context
             (lambda ()
               (dolist (state '((nil nil) (t nil) (t t)))
                 (lode-tool-tests--check-declared-source
                  :root root :configuration configuration
                  :registered-p (first state) :loaded-p (second state)))))))))))
  nil)

(-> test-lode-install-resolves-sibling-dependencies () null)
(defun test-lode-install-resolves-sibling-dependencies ()
  "Test that a sibling dependency can use a library already loaded in Autolith."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal))
        (alexandria            (asdf:registered-system "alexandria")))
    (test-assert (asdf:component-loaded-p alexandria) "Autolith has already loaded Alexandria")
    (dolist (explicit-p '(nil t))
      (with-test-configuration (configuration)
        (let* ((directory (test-configuration-root configuration))
               (manifest  (merge-pathnames "lode-transitive.asd" directory))
               (helper    (merge-pathnames "lode-transitive-helper.asd" directory))
               (registry  (make-instance 'tool-registry)))
          (test-write-text manifest
                           "(asdf:defsystem \"lode-transitive\"
  :defsystem-depends-on (\"autolith-asdf\")
  :class \"autolith-asdf:system\"
  :depends-on (\"lode-transitive-helper\")
  :components ((:file \"entry\"))
  :activate \"lode-transitive:activate\")")
          (test-write-text helper
                           "(asdf:defsystem \"lode-transitive-helper\" :depends-on (\"alexandria\"))")
          (test-write-text (merge-pathnames "entry.lisp" directory)
                           "(defpackage #:lode-transitive (:use #:cl) (:export #:activate))
(in-package #:lode-transitive)
(defun activate (context)
  (declare (ignore context))
  (alexandria:compose #'identity (lambda () nil)))")
          (test-write-text (merge-pathnames "alexandria.asd" directory)
                           "(error \"The registered system owns this dependency.\")")
          (lode-register-tools registry)
          (unwind-protect
               (lode-status-tests--call-with-empty-registry
                (lambda ()
                  (lode-status-tests--call-with-context
                   (lambda ()
                     (declare-lode :system "lode-transitive"
                                   :trust  ':host
                                   :source (list ':file (namestring (if explicit-p manifest directory))))
                     (let ((result (lode-tool-tests--call configuration registry
                                                         :name "install" :system "lode-transitive")))
                       (test-assert (tool-result-success-p result) (tool-result-content result)))
                     (test-assert (lode--active-run-p (lode-run-for "lode-transitive")) "the lode is active")
                     (test-assert
                      (equal (platform-truename *platform* helper)
                             (asdf:system-source-file (asdf:registered-system "lode-transitive-helper")))
                      "ASDF loaded the sibling manifest")
                     (test-assert (eq alexandria (asdf:registered-system "alexandria"))
                                  "the existing library supplied the dependency")))))
            (dolist (run (lode-active-runs))
              (lode-deactivate run :registry registry))
            (tool-registry-close-runtime-state registry)
            (asdf:clear-system "lode-transitive")
            (asdf:clear-system "lode-transitive-helper"))))))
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
