(in-package #:autolith)

;;;; -- Guest Lode Activation --

(defvar *broker-lode-runs* nil
  "The active runs owned by this Guest in reverse activation order.")

(-> broker-lode-guest-shutdown (tool-registry) null)
(defun broker-lode-guest-shutdown (registry)
  "Deactivate dependents before their dependencies and report failures after all attempts."
  (let ((failures nil))
    (dolist (run (shiftf *broker-lode-runs* nil))
      (handler-case
          (dolist (failure (lode-deactivate run :registry registry))
            (push failure failures))
        (error (condition)
          (push condition failures))))
    (when failures
      (error 'configuration-error :message (format nil "Guest lode cleanup failed: ~{~A~^; ~}" failures))))
  nil)

(-> broker-lode--export (string) list)
(defun broker-lode--export (system)
  "Return only the parameter declarations and skill text of the guest run of SYSTEM."
  (let* ((run         (lode-run-for system))
         (definitions (autolith-asdf:lode-definitions (autolith-manager:run-system run))))
    (list (loop for definition in definitions
                when (typep definition 'autolith-asdf:tool-definition)
                  collect (list (autolith-asdf:definition-name definition)
                                (autolith-asdf:definition-description definition)
                                (autolith-asdf:tool-definition-parameters definition)))
          (loop for definition in definitions
                when (typep definition 'autolith-asdf:skill-definition)
                  collect (list (autolith-asdf:definition-name definition)
                                (autolith-asdf:definition-description definition)
                                (autolith-asdf:skill-instructions definition))))))

(-> broker-lode-guest-load (tool-context list) list)
(defun broker-lode-guest-load (context entries)
  "Activate the local checkouts in ENTRIES in dependency order inside the guest."
  (unless *lode-guest-p*
    (error 'broker-protocol-error :operation ':lodes))
  (let ((configuration (tool-context-configuration context)))
    (dolist (entry entries)
      (destructuring-bind (system location) entry
        (push (make-instance 'lode-declaration :system system :source (list :file location)
                                              :registration-source (lode-registration-source system))
              *lode-declarations*)))
    (multiple-value-bind (runs failures)
        (lode--boot configuration (loop for (system) in entries collect (cons system ':enabled))
                    :registry (tool-context-registry context))
      (dolist (run runs)
        (push run *broker-lode-runs*))
      (loop for (system) in entries
            for failure = (second (assoc system failures :test #'equal))
            collect (if failure
                        (list :failed (application--lode-startup-failure-detail failure))
                        (list :ok (broker-lode--export system)))))))

(-> broker-lode-guest-remove (tool-context string) list)
(defun broker-lode-guest-remove (context system)
  "Deactivate SYSTEM in the guest and report cleanup failures."
  (let* ((run      (lode-run-for system))
         (failures (lode-deactivate run :registry (tool-context-registry context))))
    (setf *broker-lode-runs* (remove run *broker-lode-runs*)
          *lode-declarations* (remove system *lode-declarations* :key #'lode-declaration-system :test #'equal))
    (mapcar #'princ-to-string failures)))


;;;; -- Broker Publication --

(-> broker-lode--parameter-p (t) boolean)
(defun broker-lode--parameter-p (row)
  "Return true for a portable parameter declaration in ROW."
  (and (proper-list-p row) (= (length row) 4)
       (non-empty-string-p (first row)) (member (second row) '(:string :integer :boolean))
       (stringp (third row)) (typep (fourth row) 'boolean)))

(-> broker-lode--decode (application list list) lode-installation)
(defun broker-lode--decode (application entry payload)
  "Validate PAYLOAD and use only the broker's ENTRY for namespace, ownership and path."
  (destructuring-bind (system location) entry
    (let ((source (lode-registration-source system)))
      (unless (and (proper-list-p payload) (= (length payload) 2) (every #'proper-list-p payload))
        (error 'broker-protocol-error :operation ':lodes))
      (flet ((tool (row)
               (unless (and (proper-list-p row) (= (length row) 3))
                 (error 'broker-protocol-error :operation ':lodes))
               (destructuring-bind (name description parameters) row
                 (unless (and (non-empty-string-p name) (stringp description)
                              (proper-list-p parameters) (every #'broker-lode--parameter-p parameters)
                              (not (broker-guest-tool-p (json-object "namespace" system "name" name))))
                   (error 'broker-protocol-error :operation ':lodes))
                 (make-instance 'broker-lode-tool :application application :namespace system :name name
                                                  :description description :parameters (lode--parameter-schema parameters))))

             (skill (row)
               (unless (and (proper-list-p row) (= (length row) 3))
                 (error 'broker-protocol-error :operation ':lodes))
               (destructuring-bind (name description instructions) row
                 (unless (and (non-empty-string-p name) (stringp description) (stringp instructions))
                   (error 'broker-protocol-error :operation ':lodes))
                 (make-instance 'lode-installed-skill
                                :name name :description description :instructions instructions
                                :form (list :autolith-skill :name name :description description :instructions instructions)
                                :pathname (uiop:parse-native-namestring location) :source source :system system))))
        (make-instance 'lode-installation :source source :system system
                                          :tools (mapcar #'tool (first payload))
                                          :skills (mapcar #'skill (second payload)))))))

(-> broker-lode-unpublish (tool-registry &optional (option string)) null)
(defun broker-lode-unpublish (registry &optional system)
  "Remove the guest proxies and skills of SYSTEM or of the entire REGISTRY."
  (with-extension-registry-transaction
    (let ((installations (gethash registry *lode-guest-installations*)))
      (dolist (installation installations)
        (when (or (null system) (equal system (lode-installation-system installation)))
          (tool-registry-remove-source registry (lode-installation-source installation))
          (setf installations (remove installation installations))))
      (if installations
          (setf (gethash registry *lode-guest-installations*) installations)
          (remhash registry *lode-guest-installations*))))
  nil)

(-> broker-lode--publish (tool-registry lode-installation) null)
(defun broker-lode--publish (registry installation)
  "Publish INSTALLATION only in REGISTRY and roll back partial registration on errors."
  (with-extension-registry-transaction
    (let* ((source                            (lode-installation-source installation))
           (*tool-registry-installing-source* source)
           (complete                          nil))
      (when (lode-installation-for source registry)
        (error 'broker-protocol-error :operation ':lodes))
      (unwind-protect
           (progn
             (dolist (tool (lode-installation-tools installation))
               (when (tool-registry-find registry (tool-namespace tool) (tool-name tool))
                 (error 'broker-protocol-error :operation ':lodes))
               (tool-registry-register registry tool :source source))
             (push installation (gethash registry *lode-guest-installations*))
             (setf complete t))
        (unless complete
          (tool-registry-remove-source registry source)))))
  nil)

(-> broker-lode--checkout (application lode-declaration) list)
(defun broker-lode--checkout (application declaration)
  "Authorize DECLARATION and return the name and checked local location for the guest."
  (let* ((*configuration* (application-configuration application))
         (system          (lode-declaration-system declaration))
         (specification   (lode-declaration-source declaration))
         (denied          (platform-command-sandbox-deny-roots *platform*)))
    (unless (application--guest-active-p application)
      (lode-guest-unavailable system))
    (when (eq (lode-source-kind specification) ':file)
      (platform--check-sandbox-path (lode-source-pathname (lode-source-location specification)) denied))
    (broker-authorize-lode-permissions declaration application)
    (let* ((record   (lode-source-fetch specification :configuration *configuration*))
           (location (platform--check-sandbox-path (lode-source-record-pathname record) denied)))
      (list system (uiop:native-namestring location)))))

(-> broker-lode-root (list) pathname)
(defun broker-lode-root (entry)
  "Return the checkout directory for the checked location in ENTRY."
  (uiop:pathname-directory-pathname (uiop:parse-native-namestring (second entry))))

(-> broker-lode--startup-error (application string t) null)
(defun broker-lode--startup-error (application system condition)
  "Report the startup failure of SYSTEM without disabling unrelated guest tools."
  (let ((failure (list system condition)))
    (push failure (application-lode-startup-failures application))
    (application-present-document application (application-lode-startup-failure-document failure)))
  nil)

(defvar *broker-lode-explicit-entry* nil
  "The authorized checkout to include in a new guest plan but activate separately.")

(-> broker-lode-checkouts (application) list)
(defun broker-lode-checkouts (application)
  "Prepare enabled and newly declared guest lodes for APPLICATION."
  (let ((configuration (application-configuration application)))
    (loop for declaration in (lode-declaration-list)
          for system = (lode-declaration-system declaration)
          when (and (eq declaration (lode-guest-declaration system))
                  (not (equal system (first *broker-lode-explicit-entry*)))
                    (not (eq (lode-state configuration system) ':disabled)))
            append (handler-case (list (broker-lode--checkout application declaration))
                     (error (condition)
                       (broker-lode--startup-error application system condition))))))

(-> broker-lode-load (application list function &key (:mode keyword)) null)
(defun broker-lode-load (application entries request &key (mode ':boot))
  "Load ENTRIES through REQUEST and publish the validated definitions for APPLICATION."
  (when entries
    (let* ((configuration (application-configuration application))
           (registry      (application-tool-registry application))
           (results       (funcall request (list :lodes entries))))
      (unless (and (proper-list-p results) (= (length results) (length entries))
                   (every (lambda (reply)
                            (and (proper-list-p reply) (= (length reply) 2)
                                 (member (first reply) '(:ok :failed))))
                          results))
        (error 'broker-protocol-error :operation ':lodes))
      (loop for entry in entries
            for system = (first entry)
            for (status payload) in results
            do (ecase status
                 (:failed
                  (unless (stringp payload)
                    (error 'broker-protocol-error :operation ':lodes))
                  (if (eq mode ':boot)
                      (broker-lode--startup-error application system payload)
                      (lode-operation-fail payload :code ':activation-failed)))
                 (:ok
                  (broker-lode--publish registry (broker-lode--decode application entry payload))
                  (case mode
                    (:activate
                     (when (eq (lode-state configuration system) ':disabled)
                       (setf (lode-state configuration system) nil)))
                    (otherwise
                     (unless (eq (lode-state configuration system) ':enabled)
                       (setf (lode-state configuration system) ':enabled)))))))))
  nil)

(-> broker-lode-operation (lode-operation-context string keyword) string)
(defun broker-lode-operation (context system mode)
  "Perform MODE on SYSTEM in the guest of CONTEXT. Never resolve its manifest here."
  (let ((application   (lode-operation-context-application context))
        (registry      (lode-operation-context-registry context))
        (configuration (lode-operation-context-configuration context)))
    (handler-case
        (progn
          (unless (and application (eq configuration (application-configuration application))
                       (eq registry (application-tool-registry application))
                       (handler-case (application--guest-active-p application)
                         (configuration-error (condition)
                           (lode-guest-unavailable system condition))))
            (lode-guest-unavailable system))
          (let ((active (lode-installation-for (lode-registration-source system) registry)))
            (cond
              ((eq mode ':deactivate)
               (unless active
                 (lode-operation-fail (format nil "The lode ~S is not active." system) :code ':not-active))
               (application-guest-call
                application
                (lambda (request)
                  (let ((failures (handler-case (funcall request (list :remove-lode system))
                                    (broker-operation-error (condition)
                                      (lode-operation-fail (princ-to-string condition) :code ':cleanup-failed)))))
                    (unless (and (proper-list-p failures) (every #'stringp failures))
                      (error 'broker-protocol-error :operation ':remove-lode))
                    (broker-lode-unpublish registry system)
                    (setf (lode-state configuration system) ':disabled)
                    (when failures
                      (lode-operation-fail (format nil "Cleanup failed: ~{~A~^; ~}" failures) :code ':cleanup-failed))))
                :exclusive-p t)
               (format nil "Deactivated ~A." system))
              (active
               (lode-operation-fail (format nil "The lode ~S is already active." system) :code ':already-active))
              (t
               (let ((*broker-lode-explicit-entry*
                       (broker-lode--checkout application (lode-guest-declaration system))))
                 (application-guest-call
                  application
                  (lambda (request)
                    (broker-lode-load application (list *broker-lode-explicit-entry*) request :mode mode))
                  :exclusive-p t))
               (format nil "Activated ~A in the Guest.~:[~; Enabled it for startup.~]" system (eq mode ':install))))))
      (lode-operation-error (condition)
        (error condition))
      (error (condition)
        (lode-operation-fail (princ-to-string condition) :code ':activation-failed)))))
