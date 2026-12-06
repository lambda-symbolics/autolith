(in-package #:autolith)

;;;; -- Lode Tool Classes --

(defclass lode-list-tool (tool)
  ()
  (:documentation "A read-only tool for listing lode declarations and their load state."))

(defclass lode-status-tool (tool)
  ()
  (:documentation "A read-only tool for inspecting one declared lode system."))
(defclass lode-info-tool (tool)
  ()
  (:documentation "A read-only tool for listing the commands and skills of one active lode."))

(defmethod tool-user-callable-p ((tool lode-info-tool))
  "Keep lode.info model-only; the lode.info command serves the prompt."
  (declare (ignore tool))
  nil)

(defclass lode-install-tool (tool)
  ()
  (:documentation "A mutating tool that verifies one declared lode and adds it to the enabled set."))

(defclass lode-activate-tool (tool)
  ()
  (:documentation "A mutating tool that activates one declared lode and installs its definitions."))

(defclass lode-deactivate-tool (tool)
  ()
  (:documentation "A mutating tool that deactivates one active lode and removes its definitions."))

(defmethod tool-storm-guard-exempt-p ((tool lode-list-tool))
  "Exempt lode declaration listing from the mutating-call storm guard."
  (declare (ignore tool))
  t)

(defmethod tool-storm-guard-exempt-p ((tool lode-status-tool))
  "Exempt lode status inspection from the mutating-call storm guard."
  (declare (ignore tool))
  t)
(defmethod tool-storm-guard-exempt-p ((tool lode-info-tool))
  "Exempt active lode inspection from the mutating-call storm guard."
  (declare (ignore tool))
  t)


;;;; -- Tool Executions --

(defmethod tool-execute ((tool lode-list-tool)
                         (context tool-context)
                         (arguments hash-table))
  "List every lode declaration with its registered ASDF load state."
  (declare (ignore tool context arguments))
  (tool-success (lode-status-text (lode-status-entries))))

(defmethod tool-execute ((tool lode-status-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Report one declared lode system without discovering an ASDF system."
  (declare (ignore tool context))
  (let ((system (tool-argument arguments "system" :required t)))
    (unless (non-empty-string-p system)
      (error 'tool-error
             :message   "lode.status requires a nonempty system name."
             :tool-name "lode.status"))
    (let ((entries (lode-status-entries :system system)))
      (unless entries
        (error 'tool-error
               :message   (format nil "No lode declaration names the system ~S." system)
               :tool-name "lode.status"
               :code      ':unknown-lode))
      (tool-success (lode-status-text entries)))))
(defmethod tool-execute ((tool lode-info-tool)
                         (context tool-context)
                         (arguments hash-table))
  "List the commands and skills that one active lode installed."
  (declare (ignore tool context))
  (let ((system (tool-argument arguments "system" :required t)))
    (unless (non-empty-string-p system)
      (error 'tool-error
             :message   "lode.info requires a nonempty system name."
             :tool-name "lode.info"))
    (let ((installation (lode-installation-for (lode-registration-source system))))
      (unless installation
        (error 'tool-error
               :message   (format nil "No active lode names the system ~S." system)
               :tool-name "lode.info"
               :code      ':unknown-lode))
      (tool-success (lode-info-document installation)))))

(defmethod tool-execute ((tool lode-install-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Verify one declared lode and add it to the enabled set."
  (declare (ignore tool))
  (let ((system (tool-argument arguments "system" :required t)))
    (unless (non-empty-string-p system)
      (error 'tool-error
             :message   "lode.install requires a nonempty system name."
             :tool-name "lode.install"))
    (let ((declaration (lode-declaration-find system)))
      (unless declaration
        (error 'tool-error
               :message   (format nil "No lode declaration names the system ~S." system)
               :tool-name "lode.install"
               :code      ':unknown-lode))
      (handler-case
          (let* ((configuration (tool-context-configuration context))
                 (source        (lode-declaration-source declaration))
                 (record        (lode-source-fetch source :configuration configuration))
                 (directory     (let ((pathname (lode-source-record-pathname record)))
                                  (if (uiop:directory-pathname-p pathname)
                                      (uiop:ensure-directory-pathname pathname)
                                      (uiop:pathname-directory-pathname pathname))))
                 (checkout      (make-instance 'lode-checkout
                                               :identity  (make-instance 'lode-identity
                                                                         :source (lode-source-record-location record)
                                                                         :commit (lode-source-record-digest record))
                                               :source    (copy-tree source)
                                               :directory directory))
                 (report        (lode-verify configuration checkout system)))
            (if (lode-verification-blocking-p report)
                (error 'tool-error
                       :message   (format nil "Verification blocked ~A: ~{~A~^; ~}."
                                          system
                                          (loop for step in (lode-verification-report-steps report)
                                                collect (format nil "~A ~A~@[ (~A)~]"
                                                                (lode-verification-step-name step)
                                                                (lode-verification-step-status step)
                                                                (lode-verification-step-report step))))
                       :tool-name "lode.install"
                       :code      ':verification-failed)
                (let ((enabled (lode-enabled-set configuration)))
                  (setf (lode-enabled-set configuration)
                        (sort (adjoin system enabled :test #'string=) #'string<))
                  (tool-success
                   (format nil "Verified ~A and enabled it. Enabled systems: ~{~A~^, ~}."
                           system (lode-enabled-set configuration))))))
        (lode-verification-error (condition)
          (error 'tool-error
                 :message   (princ-to-string condition)
                 :tool-name "lode.install"
                 :code      ':verification-failed))
        (lode-declaration-error (condition)
          (error 'tool-error
                 :message   (princ-to-string condition)
                 :tool-name "lode.install"
                 :code      ':source-failed))
        (lode-checkout-error (condition)
          (error 'tool-error
                 :message   (princ-to-string condition)
                 :tool-name "lode.install"
                 :code      ':source-failed))))))

(defmethod tool-execute ((tool lode-activate-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Activate one declared lode and install its definitions into the calling registry."
  (declare (ignore tool))
  (let ((system (tool-argument arguments "system" :required t)))
    (unless (non-empty-string-p system)
      (error 'tool-error
             :message   "lode.activate requires a nonempty system name."
             :tool-name "lode.activate"))
    (unless (lode-declaration-find system)
      (error 'tool-error
             :message   (format nil "No lode declaration names the system ~S." system)
             :tool-name "lode.activate"
             :code      ':unknown-lode))
    (when (lode-run-for system)
      (error 'tool-error
             :message   (format nil "The lode ~S is already active." system)
             :tool-name "lode.activate"
             :code      ':already-active))
    (handler-case
          (let ((run (lode-activate system
                                    :registry      (tool-context-registry context)
                                    :configuration (tool-context-configuration context))))
           (if (eq (autolith-manager:run-status run) ':active)
               (let* ((installation (lode-installation-for (lode-registration-source system)))
                      (tools        (and installation
                                         (mapcar #'autolith-asdf:definition-name
                                                 (lode-installation-tools installation))))
                      (skills       (and installation
                                         (mapcar #'autolith-asdf:definition-name
                                                 (lode-installation-skills installation)))))
                 (tool-success
                  (format nil "Activated ~A.~@[ Tools: ~{~A~^, ~}.~]~@[ Skills: ~{~A~^, ~}.~]"
                          system tools skills)))
               (error 'tool-error
                      :message   (format nil "Activation of ~A ended as ~A~@[: ~A~]~@[; cleanup failures: ~{~A~^; ~}~]."
                                         system
                                         (autolith-manager:run-status run)
                                         (autolith-manager:run-entry-error run)
                                         (autolith-manager:run-failures run))
                      :tool-name "lode.activate"
                      :code      ':activation-failed)))
      (lode-declaration-error (condition)
        (error 'tool-error
               :message   (princ-to-string condition)
               :tool-name "lode.activate"
               :code      ':activation-failed)))))

(defmethod tool-execute ((tool lode-deactivate-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Deactivate one active lode and remove its definitions."
  (declare (ignore tool))
  (let ((system (tool-argument arguments "system" :required t)))
    (unless (non-empty-string-p system)
      (error 'tool-error
             :message   "lode.deactivate requires a nonempty system name."
             :tool-name "lode.deactivate"))
    (let ((run (lode-run-for system)))
      (unless run
        (error 'tool-error
               :message   (format nil "The lode ~S is not active." system)
               :tool-name "lode.deactivate"
               :code      ':not-active))
      (let ((failures (lode-deactivate run :registry (tool-context-registry context))))
        (if failures
            (error 'tool-error
                   :message   (format nil "Deactivation of ~A finished with cleanup failures: ~{~A~^; ~}."
                                      system failures)
                   :tool-name "lode.deactivate"
                   :code      ':cleanup-failed)
            (tool-success (format nil "Deactivated ~A." system)))))))


;;;; -- Tool Registration --

(-> lode-register-tools (tool-registry) tool-registry)
(defun lode-register-tools (registry)
    "Register the read-only and mutating lode tools in REGISTRY."
  (tool-registry-register
   registry
   (make-instance
    'lode-list-tool
    :namespace  "lode"
    :name       "list"
    :description
    "List every lode declaration with its source, declaration file, configuration hook, and registered ASDF load state."
    :parameters (tool-object-schema (json-object) nil)))
  (tool-registry-register
   registry
   (make-instance
    'lode-status-tool
    :namespace "lode"
    :name      "status"
    :description
    "Report one declared lode system with its source and registered ASDF load state. An undeclared system is rejected."
    :parameters
    (tool-object-schema
     (json-object "system"
                  (tool-string-property
                   "The ASDF system name declared by a lode declaration."))
     '("system"))))
(tool-registry-register
 registry
 (make-instance
  'lode-info-tool
  :namespace "lode"
  :name      "info"
  :description
  "List the commands and skills that one active lode provides."
  :parameters
  (tool-object-schema
   (json-object "system"
                (tool-string-property "The ASDF system name of an active lode."))
   '("system"))))
  (tool-registry-register
   registry
   (make-instance
    'lode-install-tool
    :namespace "lode"
    :name      "install"
    :description
    "Verify one declared lode in a disposable worker and add it to the enabled set. A blocking verification fails and leaves the lode disabled."
    :parameters
    (tool-object-schema
     (json-object "system"
                  (tool-string-property
                   "The ASDF system name declared by a lode declaration."))
     '("system"))))
  (tool-registry-register
   registry
   (make-instance
    'lode-activate-tool
    :namespace "lode"
    :name      "activate"
    :description
    "Activate one declared lode and install its tool and skill definitions into the calling registry. An undeclared or already active system is rejected."
    :parameters
    (tool-object-schema
     (json-object "system"
                  (tool-string-property
                   "The ASDF system name declared by a lode declaration."))
     '("system"))))
  (tool-registry-register
   registry
   (make-instance
    'lode-deactivate-tool
    :namespace "lode"
    :name      "deactivate"
    :description
    "Deactivate one active lode, drain its registrations and remove its tool and skill definitions. An inactive system is rejected."
    :parameters
    (tool-object-schema
     (json-object "system"
                  (tool-string-property
                   "The ASDF system name declared by a lode declaration."))
     '("system"))))
  registry)
