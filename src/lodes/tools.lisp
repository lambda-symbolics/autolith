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
                          :application   (broker-lode-application context)
                          :configuration (tool-context-configuration context)
                          :registry      (tool-context-registry context))))
    (unless (or (lode-operation-read-only-p operation)
                (eq (tool-context-authorize-tool context tool arguments) ':allow))
      (error 'tool-authority-denied
             :tool-name (lode-operation-tool-name operation)
             :message   (format nil "Authorization denied for ~A."
                                (lode-operation-tool-name operation))))
    (handler-case
        (tool-success
         (funcall (lode-operation-handler operation)
                  operation-context
                  operation-arguments))
      (lode-operation-error (condition)
        (error 'tool-error
               :message (autolith-error-message condition)
               :code    (lode-operation-error-code condition))))))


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

(-> lode--operation-activate (lode-operation-context string boolean) string)
(defun lode--operation-activate (context system install-p)
  "Activate declared SYSTEM for CONTEXT. If INSTALL-P, configure and enable it."
  (unless (lode-declaration-find system)
    (lode-operation-fail (format nil "No lode declaration names the system ~S." system)
                         :code ':unknown-lode))
  (when (lode-guest-declaration system)
    (return-from lode--operation-activate
      (broker-lode-operation context system (if install-p ':install ':activate))))
  (when (lode--active-run-p (lode-run-for system))
    (lode-operation-fail (format nil "The lode ~S is already active." system)
                         :code ':already-active))
  (let* ((configuration (lode-operation-context-configuration context))
         (registry      (lode-operation-context-registry context))
         (run           (handler-case
                             (lode--start configuration system
                                          :registry registry
                                          :mode     (if install-p ':install ':activate))
                          ((or lode-declaration-error lode-checkout-error) (condition)
                            (lode-operation-fail (princ-to-string condition) :code ':source-failed))
                          ((or lode-installation-error autolith-manager:activation-refused) (condition)
                            (lode-operation-fail (princ-to-string condition) :code ':activation-failed)))))
    (unless (lode--active-run-p run)
      (lode-operation-fail
       (format nil "Activation of ~A ended as ~A~@[: ~A~]~@[ (cleanup failures: ~{~A~^; ~})~]."
               system (autolith-manager:run-status run)
               (autolith-manager:run-entry-error run) (autolith-manager:run-failures run))
       :code ':activation-failed))
    (if install-p
        (format nil "Activated ~A and enabled it for startup." system)
        (let* ((installation (lode-installation-for (lode-registration-source system)))
               (tools        (and installation (mapcar #'tool-name
                                                        (lode-installation-tools installation))))
               (skills       (and installation (mapcar #'lode-installed-skill-name
                                                        (lode-installation-skills installation)))))
          (format nil "Activated ~A.~@[ Tools: ~{~A~^, ~}.~]~@[ Skills: ~{~A~^, ~}.~]"
                  system tools skills)))))


;;;; -- Base Operations --

(define-lode-operation list
    (:group            :base
     :read-only-p      t
     :tool-description "List each lode with its trust tier, declared permissions, source, declaration file, configuration hook, activation and local ASDF load state.")
  (declare (ignore arguments))
  (lode-status-text (lode-status-entries :registry (lode-operation-context-registry context))))

(define-lode-operation status
    (:group            :base
     :read-only-p      t
     :tool-description "Report the trust tier, declared permissions, source, activation and local ASDF load state of one declared lode."
     :parameters       (("system" "The ASDF system name declared by a lode declaration." t)))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "lode.status requires a nonempty system name."
                           :code ':invalid-arguments))
    (let ((entries (lode-status-entries :system system :registry (lode-operation-context-registry context))))
      (unless entries
        (lode-operation-fail
         (format nil "No lode declaration names the system ~S." system)
         :code ':unknown-lode))
      (lode-status-text entries))))

(define-lode-operation info
    (:group            :base
     :read-only-p      t
     :tool-description "Show the trust tier, declared permissions, commands and skills of one active lode."
     :parameters       (("system" "The ASDF system name of an active lode." t)))
  (let ((system (getf arguments :system)))
    (if (non-empty-string-p system)
        (let ((installation (lode-installation-for (lode-registration-source system)
                                                   (lode-operation-context-registry context))))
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
     :tool-description "Load and activate one declared lode in Autolith and enable it for startup. An undeclared or already active system is rejected."
     :parameters       (("system" "The ASDF system name declared by a lode declaration." t)))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "lode.install requires a nonempty system name."
                           :code ':invalid-arguments))
    (lode--operation-activate context system t)))

(define-lode-operation activate
    (:group            :base
     :tool-description "Activate one declared lode and install its tool and skill definitions into the calling registry. Activation clears a persisted disabled mark. An undeclared or already active system is rejected."
     :parameters       (("system" "The ASDF system name declared by a lode declaration." t)))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "lode.activate requires a nonempty system name."
                           :code ':invalid-arguments))
    (lode--operation-activate context system nil)))

(define-lode-operation deactivate
    (:group            :base
     :tool-description "Deactivate one active lode, drain its registrations, remove its tool and skill definitions, and mark it disabled for future startup. An inactive system is rejected."
     :parameters       (("system" "The ASDF system name declared by a lode declaration." t)))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "lode.deactivate requires a nonempty system name."
                           :code ':invalid-arguments))
    (if (lode-guest-declaration system)
        (broker-lode-operation context system ':deactivate)
        (lode--operation-deactivate context system))))

(-> lode--operation-deactivate (lode-operation-context string) string)
(defun lode--operation-deactivate (context system)
  "Deactivate the host run of SYSTEM for CONTEXT."
  (let ((run (lode-run-for system)))
    (unless (lode--active-run-p run)
      (lode-operation-fail (format nil "The lode ~S is not active." system) :code ':not-active))
    (let ((failures (lode-deactivate run :registry (lode-operation-context-registry context))))
      (when failures
        (lode-operation-fail
         (format nil "Deactivation of ~A finished with cleanup failures: ~{~A~^; ~}." system failures)
         :code ':cleanup-failed))
      (setf (lode-state (lode-operation-context-configuration context) system) ':disabled)
      (format nil "Deactivated ~A." system))))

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
