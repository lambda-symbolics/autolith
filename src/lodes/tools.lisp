(in-package #:autolith)

;;;; -- Lode Tool Adapter --

(defclass lode-operation-tool (tool)
  ((operation
    :initarg       :operation
    :reader        lode-operation-tool-operation
    :type          lode-operation
    :documentation "The declared operation this tool runs."))
  (:documentation "A model-visible tool that runs one declared lode operation."))

(defmethod tool-storm-guard-exempt-p ((tool lode-operation-tool))
  "Exempt read-only operations from the mutating-call storm guard."
  (lode-operation-read-only-p (lode-operation-tool-operation tool)))

(defmethod tool-execute ((tool lode-operation-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Run the operation of TOOL with the arguments that ARGUMENTS supplies."
  (let* ((operation (lode-operation-tool-operation tool))
         (operation-arguments
           (loop for parameter in (lode-operation-parameters operation)
                 append
                 (list
                  (intern (string-upcase (lode-operation-parameter-name parameter))
                          ':keyword)
                  (tool-argument arguments
                                 (lode-operation-parameter-name parameter)
                                 :required
                                 (lode-operation-parameter-required-p parameter)))))
         (operation-context
           (make-instance 'lode-operation-context
                          :configuration (tool-context-configuration context)
                          :registry      (tool-context-registry context))))
    (handler-case
        (tool-success
         (funcall (lode-operation-handler operation)
                  operation-context
                  operation-arguments))
      (lode-operation-error (condition)
        (error 'tool-error
               :message   (autolith-error-message condition)
               :tool-name (lode-operation-tool-name operation)
               :code      (lode-operation-error-code condition))))))


;;;; -- Tool Registration --

(-> lode--register-operation-tools (tool-registry keyword) tool-registry)
(defun lode--register-operation-tools (registry group)
  "Register every declared operation of GROUP as a tool in REGISTRY."
  (dolist (operation *lode-operations*)
    (when (eq (lode-operation-group operation) group)
      (tool-registry-register
       registry
       (make-instance 'lode-operation-tool
                      :namespace   "lode"
                      :name        (lode-operation-name operation)
                      :description (lode-operation-tool-description operation)
                      :parameters  (lode-operation-tool-parameters operation)
                      :operation   operation))))
  registry)

(-> lode-register-tools (tool-registry) tool-registry)
(defun lode-register-tools (registry)
  "Register the base lode tools in REGISTRY."
  (lode--register-operation-tools registry :base))

(-> lode-declaration-verification-report
    (configuration lode-declaration)
    lode-verification-report)
(defun lode-declaration-verification-report (configuration declaration)
  "Fetch and verify DECLARATION after checking any registered manifest origin."
  (let* ((system    (lode-declaration-system declaration))
         (source    (lode-declaration-source declaration))
         (record    (lode-source-fetch source :configuration configuration))
         (directory (let ((pathname (lode-source-record-pathname record)))
                      (if (uiop:directory-pathname-p pathname)
                          (uiop:ensure-directory-pathname pathname)
                          (uiop:pathname-directory-pathname pathname))))
         (checkout  (make-instance 'lode-checkout
                                   :identity  (make-instance 'lode-identity
                                                             :source (lode-source-record-location record)
                                                             :commit (lode-source-record-digest record))
                                   :source    (copy-tree source)
                                   :directory directory)))
    (when-let ((registered (asdf:registered-system system)))
      (lode--check-system-source registered record))
    (lode-verify configuration checkout system)))


;;;; -- Base Operations --

(define-lode-operation list
    (:group            :base
     :read-only-p      t
     :tool-description "List every lode declaration with its source, declaration file, configuration hook, and registered ASDF load state.")
  (declare (ignore context arguments))
  (lode-status-text (lode-status-entries)))

(define-lode-operation status
    (:group            :base
     :read-only-p      t
     :tool-description "Report one declared lode system with its source and registered ASDF load state. An undeclared system is rejected."
     :parameters       (("system" "The ASDF system name declared by a lode declaration." t)))
  (declare (ignore context))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "lode.status requires a nonempty system name."
                           :code ':invalid-arguments))
    (let ((entries (lode-status-entries :system system)))
      (unless entries
        (lode-operation-fail
         (format nil "No lode declaration names the system ~S." system)
         :code ':unknown-lode))
      (lode-status-text entries))))

(define-lode-operation info
    (:group            :base
     :read-only-p      t
     :tool-description "List the commands and skills that one active lode provides."
     :parameters       (("system" "The ASDF system name of an active lode." t)))
  (declare (ignore context))
  (let ((system (getf arguments :system)))
    (if (non-empty-string-p system)
        (let ((installation (lode-installation-for (lode-registration-source system))))
          (unless installation
            (lode-operation-fail
             (format nil "No active lode names the system ~S." system)
             :code ':unknown-lode))
          (lode-info-document installation))
        (lode-operation-fail
         "usage: (lode.info :system \"name\"). Run (lodes) to list lode systems."
         :code ':invalid-arguments))))

(define-lode-operation install
    (:group            :base
     :tool-description "Verify one declared lode in a disposable worker and add it to the enabled set. A blocking verification fails and leaves the lode disabled."
     :parameters       (("system" "The ASDF system name declared by a lode declaration." t)))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "lode.install requires a nonempty system name."
                           :code ':invalid-arguments))
    (let ((declaration (lode-declaration-find system)))
      (unless declaration
        (lode-operation-fail
         (format nil "No lode declaration names the system ~S." system)
         :code ':unknown-lode))
      (handler-case
          (let* ((configuration (lode-operation-context-configuration context))
                 (report        (lode-declaration-verification-report
                                 configuration declaration)))
            (if (lode-verification-blocking-p report)
                (lode-operation-fail
                 (format nil "Verification blocked ~A: ~{~A~^; ~}."
                         system
                         (loop for step in (lode-verification-report-steps report)
                               collect (format nil "~A ~A~@[ (~A)~]"
                                               (lode-verification-step-name step)
                                               (lode-verification-step-status step)
                                               (lode-verification-step-report step))))
                 :code ':verification-failed)
                (progn
                  (setf (lode-state configuration system) :enabled)
                  (format nil "Verified ~A and enabled it. Enabled systems: ~{~A~^, ~}."
                          system (lode-enabled-set configuration)))))
        (lode-verification-error (condition)
          (lode-operation-fail (princ-to-string condition)
                               :code ':verification-failed))
        (lode-declaration-error (condition)
          (lode-operation-fail (princ-to-string condition)
                               :code ':source-failed))
        (lode-checkout-error (condition)
          (lode-operation-fail (princ-to-string condition)
                               :code ':source-failed))))))

(define-lode-operation activate
    (:group            :base
     :tool-description "Activate one declared lode and install its tool and skill definitions into the calling registry. Activation clears a persisted disabled mark. An undeclared or already active system is rejected."
     :parameters       (("system" "The ASDF system name declared by a lode declaration." t)))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "lode.activate requires a nonempty system name."
                           :code ':invalid-arguments))
    (unless (lode-declaration-find system)
      (lode-operation-fail
       (format nil "No lode declaration names the system ~S." system)
       :code ':unknown-lode))
    (when (lode-run-for system)
      (lode-operation-fail
       (format nil "The lode ~S is already active." system)
       :code ':already-active))
    (handler-case
        (let* ((configuration (lode-operation-context-configuration context))
               (run           (lode-activate system
                                             :registry      (lode-operation-context-registry context)
                                             :configuration configuration)))
          (if (eq (autolith-manager:run-status run) ':active)
              (progn
                (when (eq (lode-state configuration system) :disabled)
                  (setf (lode-state configuration system) nil))
               (let* ((installation
                       (lode-installation-for (lode-registration-source system)))
                      (tools
                       (and installation
                            (mapcar #'autolith-asdf:definition-name
                                    (lode-installation-tools installation))))
                      (skills
                       (and installation
                            (mapcar #'autolith-asdf:definition-name
                                    (lode-installation-skills installation)))))
                 (format nil "Activated ~A.~@[ Tools: ~{~A~^, ~}.~]~@[ Skills: ~{~A~^, ~}.~]"
                         system tools skills)))
              (lode-operation-fail
               (format nil "Activation of ~A ended as ~A~@[: ~A~]~@[; cleanup failures: ~{~A~^; ~}~]."
                       system
                       (autolith-manager:run-status run)
                       (autolith-manager:run-entry-error run)
                       (autolith-manager:run-failures run))
               :code ':activation-failed)))
      ((or lode-declaration-error lode-installation-error) (condition)
        (lode-operation-fail (princ-to-string condition)
                             :code ':activation-failed)))))

(define-lode-operation deactivate
    (:group            :base
     :tool-description "Deactivate one active lode, drain its registrations, remove its tool and skill definitions, and mark it disabled for future startup. An inactive system is rejected."
     :parameters       (("system" "The ASDF system name declared by a lode declaration." t)))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "lode.deactivate requires a nonempty system name."
                           :code ':invalid-arguments))
    (let ((run (lode-run-for system)))
      (unless run
        (lode-operation-fail
         (format nil "The lode ~S is not active." system)
         :code ':not-active))
      (let ((failures (lode-deactivate
                       run
                       :registry (lode-operation-context-registry context))))
        (if failures
            (lode-operation-fail
             (format nil "Deactivation of ~A finished with cleanup failures: ~{~A~^; ~}."
                     system failures)
             :code ':cleanup-failed)
            (progn
              (setf (lode-state (lode-operation-context-configuration context)
                                system)
                    :disabled)
              (format nil "Deactivated ~A." system)))))))

(define-lode-operation uninstall
    (:group            :base
     :tool-description "Uninstall one deactivated or previously installed undeclared lode. Removes its persisted state, installed definitions, stored changes, and fetched checkouts. An active or never-installed lode is rejected."
     :parameters       (("system" "The ASDF system name of a deactivated or previously installed lode." t)))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "lode.uninstall requires a nonempty system name."
                           :code ':invalid-arguments))
    (lode-uninstall system
                    :registry      (lode-operation-context-registry context)
                    :configuration (lode-operation-context-configuration context))
    (format nil "Uninstalled ~A." system)))
