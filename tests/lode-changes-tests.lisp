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

(-> lode-changes-tests--failed-updates (configuration) null)
(defun lode-changes-tests--failed-updates (configuration)
  "Test that rejected updates and failures after publication preserve both files."
  (let* ((name      "lode-basic")
         (selection (lode-change-current-pathname configuration name))
         (journal   (lode-change-pending-pathname configuration name))
         (commits   (merge-pathnames *lode-change-commit-directory*
                                     (lode-change-root configuration name)))
         (files     (uiop:directory-files commits)))
    (lode-change-write-pending configuration name
                               '((:id "next" :package "lode-basic" :form "(defun next () 1)")))
    (let ((current (uiop:read-file-string selection))
          (pending (uiop:read-file-string journal)))
      (flet ((check (operation expected)
               (let ((failure (handler-case
                                  (progn (funcall operation configuration name) nil)
                                (error (condition) condition))))
                 (test-assert (typep failure expected) "the change failed as expected")
                 (test-assert (and (string= current (uiop:read-file-string selection))
                                   (string= pending (uiop:read-file-string journal))
                                   (equal files (uiop:directory-files commits)))
                              "the selected commit, history and pending changes are intact"))))
        (dolist (operation (list #'lode-change-discard #'lode-change-rollback #'lode-change-commit))
          (let ((*lode-runs* (make-hash-table :test #'equal)))
            (check operation 'lode-change-error))
          (let ((*lode-declarations* nil)
                (*user-init-loading-p* t))
            (declare-lode :system name :source (list ':file (namestring (config :data-root configuration))))
            (check operation 'lode-declaration-error)))
        (test-call-with-function-replacements
         (list (list 'lode-reload
                     (lambda (system &key registry configuration context)
                       (declare (ignore registry configuration context))
                       (when (probe-file journal)
                         (error "The failure must occur after journal removal."))
                       (error 'lode-change-error :operation ':reload :system system
                              :message "Injected reload failure."))))
         (lambda ()
           (check #'lode-change-discard 'lode-change-error)
           (check #'lode-change-rollback 'lode-change-error)))
        (test-call-with-function-replacements
         (list (list 'lode-change-write-pending
                     (lambda (configuration system changes)
                       (declare (ignore configuration system changes))
                       (error 'file-error :pathname journal))))
         (lambda ()
           (check #'lode-change-commit 'file-error))))))
  nil)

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
        (lode-changes-tests--failed-updates configuration)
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

(-> test-lode-change-reload-attribution () null)
(defun test-lode-change-reload-attribution ()
  "Test that activation and reload attribute the fixture definitions to its lode."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (with-test-configuration (configuration)
      (lode-activation-tests--register-fixture "lode-basic")
      (lode--ensure-load-hook)
      (asdf:load-system "lode-basic" :force t)
      (let* ((registry (make-instance 'tool-registry))
             (run      (lode-activate "lode-basic"
                                      :registry      registry
                                      :configuration configuration))
             (lode     (asdf:find-system "lode-basic" nil)))
        (test-assert (eq (autolith-manager:run-status run) ':active)
                     "the fixture lode activates")
        (let ((definitions (autolith-asdf:lode-definitions lode)))
          (test-assert (= 2 (length definitions))
                       "activation records the fixture tool and skill")
          (test-assert (every (lambda (definition)
                                (eq (autolith-asdf:definition-lode definition) lode))
                              definitions)
                       "activation attributes every definition to the fixture lode")
          (test-assert (typep (autolith-asdf:find-definition lode "echo")
                              'autolith-asdf:tool-definition)
                       "activation records the fixture tool against the lode")
          (test-assert (typep (autolith-asdf:find-definition lode "lode-basic.greeting")
                              'autolith-asdf:skill-definition)
                       "activation records the fixture skill against the lode"))
        (let* ((tool  (tool-registry-find registry "lode-basic" "echo"))
               (value (and tool (funcall (lode-tool-handler tool) (make-hash-table)))))
          (test-assert (and value (string= "lode-basic echo" value))
                       (format nil "activation installs the fixture tool (tool ~S value ~S)" tool value)))
        (test-assert (lode-activation-tests--installed-skill "lode-basic.greeting")
                     "activation installs the fixture skill")
        (let ((before (autolith-asdf:lode-definitions lode)))
          (lode-reload "lode-basic"
                       :registry      registry
                       :configuration configuration)
          (let ((after (autolith-asdf:lode-definitions lode)))
            (test-assert (= 2 (length after))
                         "reload replaces the fixture definitions instead of appending them")
            (test-assert (every (lambda (definition)
                                  (eq (autolith-asdf:definition-lode definition) lode))
                                after)
                         "reload attributes every definition to the fixture lode")
            (test-assert (notany (lambda (definition)
                                   (member definition before :test #'eq))
                                 after)
                         "reload records fresh definition objects")))
        (test-assert (string= "lode-basic echo" (lode-changes-tests--echo registry))
                     "the reloaded fixture tool still runs")
        (test-assert (lode-activation-tests--installed-skill "lode-basic.greeting")
                     "reload keeps the fixture skill installed")))))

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
