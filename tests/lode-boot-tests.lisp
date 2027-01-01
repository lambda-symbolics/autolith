(in-package #:autolith)

;;;; -- Lode Boot Tests --

(-> test-lode-boot-activates-enabled-set () null)
(defun test-lode-boot-activates-enabled-set ()
  "Test that startup activates the enabled lodes in activation dependency order."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (lode-activation-tests/register-fixture "lode-basic")
    (lode-activation-tests/register-fixture "lode-dependent")
    (with-test-configuration (configuration)
      (lode-declaration-tests/call-with-empty-registry
       (lambda ()
         (lode-declaration-tests/call-with-context
          #P"/tmp/opencode/init.lisp"
          (lambda ()
            (dolist (name '("lode-basic" "lode-dependent"))
              (declare-lode
               :system name
               :source (list :file
                             (namestring
                              (lode-activation-tests/fixture-directory name)))))
            (setf (lode-state configuration "lode-dependent") :enabled)
            (setf (lode-state configuration "lode-basic") :enabled)
            (multiple-value-bind (runs failures)
                (lode-startup configuration)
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
            (dolist (run (lode-activation-tests/active-runs))
              (lode-deactivate run)))))))))

(-> test-lode-startup-installs-and-activates-declared () null)
(defun test-lode-startup-installs-and-activates-declared ()
  "Test that startup resolves and enables new lodes in activation dependency order."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (with-test-configuration (configuration)
      (lode-declaration-tests/call-with-empty-registry
       (lambda ()
         (test-write-text
          (configuration-user-init-path configuration)
          (format nil "~{(declare-lode :system ~S :source '(:file ~S))~%~}"
                  (loop for system in '("lode-dependent" "lode-basic")
                        append (list system (namestring (lode-activation-tests/fixture-directory system))))))
         (unwind-protect
              (progn
                (test-assert (null (application/load-extension-configuration configuration))
                             "startup resolves and activates the two lodes")
                (test-assert (every (lambda (name)
                                      (eq (lode-state configuration name) ':enabled))
                                    '("lode-basic" "lode-dependent"))
                             "startup enables both new lodes")
                (test-assert (lode/active-run-p (lode-run-for "lode-dependent"))
                             "the dependent lode starts with its required lode active"))
           (dolist (system '("lode-dependent" "lode-basic"))
             (let ((run (lode-run-for system)))
               (when (lode/active-run-p run)
                 (lode-deactivate run)))
             (asdf:clear-system system))))))))

(-> test-lode-startup-pristine-skips () null)
(defun test-lode-startup-pristine-skips ()
  "Test that pristine startup skips lode installation and activation."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (lode-activation-tests/register-fixture "lode-basic")
    (with-test-configuration (configuration)
      (lode-declaration-tests/call-with-empty-registry
       (lambda ()
         (lode-declaration-tests/call-with-context
          #P"/tmp/opencode/init.lisp"
          (lambda ()
            (declare-lode
             :system "lode-basic"
             :source (list :file
                           (namestring
                            (lode-activation-tests/fixture-directory "lode-basic"))))
            (application/load-extension-configuration configuration :pristine-p t)
            (test-assert (null (lode-state-entries configuration))
                         "pristine startup does not install declared lodes")
            (setf (lode-state configuration "lode-basic") :enabled)
            (application/load-extension-configuration configuration :pristine-p t)
            (test-assert (null (lode-run-for "lode-basic"))
                         "pristine startup does not activate enabled lodes"))))))))

(-> test-lode-startup-skips-disabled-declaration () null)
(defun test-lode-startup-skips-disabled-declaration ()
  "Test that startup skips an explicitly disabled declared lode."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (lode-activation-tests/register-fixture "lode-basic")
    (with-test-configuration (configuration)
      (lode-declaration-tests/call-with-empty-registry
       (lambda ()
         (lode-declaration-tests/call-with-context
          #P"/tmp/opencode/init.lisp"
          (lambda ()
            (declare-lode
             :system "lode-basic"
             :source (list :file
                           (namestring
                            (lode-activation-tests/fixture-directory "lode-basic"))))
            (setf (lode-state configuration "lode-basic") :disabled)
            (multiple-value-bind (runs failures)
                (lode-startup configuration)
              (test-assert (null failures)
                           "disabled startup reports no failures")
              (test-assert (null runs)
                           "startup does not activate a disabled lode")
              (test-assert (null (lode-run-for "lode-basic"))
                           "disabled lode remains inactive")
              (test-assert (eq (lode-state configuration "lode-basic") ':disabled)
                           "disabled state persists after startup")))))))))

(-> test-lode-startup-reports-declaration-failure () null)
(defun test-lode-startup-reports-declaration-failure ()
  "Test that source failures do not stop another lode from starting."
  (let ((*lode-manager*        (make-instance 'autolith-manager:manager))
        (*lode-runs*           (make-hash-table :test #'equal))
        (*lode-installations*  (make-hash-table :test #'eq))
        (*lode-skill-registry* (make-hash-table :test #'equal)))
    (with-test-configuration (configuration)
      (lode-declaration-tests/call-with-empty-registry
       (lambda ()
         (let* ((missing   (namestring (merge-pathnames "absent-lode/" (test-configuration-root configuration))))
                (fetch     (fdefinition 'lode-source-fetch))
                (condition (make-condition 'serious-condition)))
           (test-write-text
            (configuration-user-init-path configuration)
            (format nil "(declare-lode :system \"missing-lode\" :source '(:file ~S))~%~
                         (declare-lode :system \"lode-basic\" :source '(:file ~S))"
                    missing
                    (namestring (lode-activation-tests/fixture-directory "lode-basic"))))
           (unwind-protect
                (let ((failures
                        (test-call-with-function-replacements
                         (list (list 'lode-source-fetch
                                     (lambda (specification &key configuration)
                                       (when (equal (second specification) missing)
                                         (signal condition))
                                       (funcall fetch specification :configuration configuration))))
                         (lambda () (application/load-extension-configuration configuration)))))
                  (test-assert (equal failures (list (list "missing-lode" condition)))
                               "startup records the exact serious source condition")
                  (multiple-value-bind (runs failures) (lode-startup configuration)
                    (declare (ignore runs))
                    (destructuring-bind ((system condition)) failures
                      (test-assert (and (string= system "missing-lode")
                                        (typep condition 'lode-declaration-error))
                                   "startup reports the real source failure on retry")))
                  (test-assert (null (lode-state configuration "missing-lode"))
                               "the failed declaration is not enabled")
                  (test-assert (and (eq (lode-state configuration "lode-basic") ':enabled)
                                    (lode/active-run-p (lode-run-for "lode-basic")))
                               "startup activates and enables the other lode"))
             (dolist (run (lode-activation-tests/active-runs))
               (lode-deactivate run)))))))))

(-> test-lode-startup-failure-document () null)
(defun test-lode-startup-failure-document ()
  "Test that startup lode failures render actionable error documents."
  (let* ((condition (make-condition 'simple-error :format-control "Missing helper system."))
         (notice    (application-lode-startup-failure-document (list "lode-name" condition)))
         (text      (document-text notice)))
    (test-assert (eq (getf notice :level) ':error) "the notice is an error")
    (test-assert (eq (getf notice :subject) ':lode-startup) "the notice identifies the startup domain")
    (test-assert (and (search "lode-name" text) (search (princ-to-string condition) text))
                 "the notice identifies the lode and why it failed")))

(-> test-lode-installer-selection () null)
(defun test-lode-installer-selection ()
  "Test that the installer enables the selected lodes together and preserves other entries."
  (with-test-configuration (configuration)
    (let* ((source    (config :source-root configuration))
           (picker    (merge-pathnames "script/install-lodes" source))
           (manifests (directory (merge-pathnames "lodes/*/*.asd" source))))
      (labels ((pick (answer)
                 (with-input-from-string (input answer)
                   (let ((output (uiop:run-program (list "bash" (namestring picker) "echo")
                                                   :input input :output ':lines)))
                     (find "enable-lodes" (mapcar #'uiop:split-string output)
                           :key #'first :test #'equal)))))
        (test-assert (null (pick (format nil "~%"))) "An empty selection skips the command.")
        (test-assert (null (pick "")) "End of input skips the command.")
        (test-assert (equal (sort (rest (pick (format nil "a~%"))) #'string<)
                            (sort (mapcar #'pathname-name manifests) #'string<))
                     "Select all includes every bundled system.")
        (let* ((arguments (pick (format nil "1 invalid~%2 3 2~%")))
               (command   (parse-command-line (main/top-level-command) arguments))
               (systems   (command-arguments command)))
          (test-assert (= 2 (length systems)) "Two unique choices reach the launcher.")
          (setf (lode-state configuration "custom") ':disabled
                (lode-state configuration (first systems)) ':disabled)
          (test-assert (handler-case (lode-enable-bundled configuration (append systems '("other")))
                         (lode-declaration-error () t))
                       "The installer rejects an unknown system.")
          (test-assert (eq ':disabled (lode-state configuration (first systems)))
                       "An invalid selection has no partial effect.")
          (lode-enable-bundled configuration systems)
          (test-assert (and (eq ':disabled (lode-state configuration "custom"))
                            (every (lambda (name) (eq ':enabled (lode-state configuration name))) systems))
                       "The installer enables only the selected systems."))
        (let ((systems (rest (pick (format nil "a~%")))))
          (lode-enable-bundled configuration systems)
          (lode-declaration-tests/call-with-empty-registry
           (lambda ()
             (multiple-value-bind (runs failures) (lode-startup configuration)
               (unwind-protect
                    (test-assert (and (null failures) (= (length runs) (length systems)))
                                 (format nil "All bundled lodes start without declarations. Failures: ~S" failures))
                 (map nil #'lode-deactivate (reverse runs))))))))))
  nil)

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
