(in-package #:autolith)

;;;; -- Lode Activation Runtime --
;;;
;;; The Autolith side of the manager contract. The manager activates one
;;; loaded lode system and records one run. Autolith installs the run's
;;; recorded definitions into its registries, records the run by system name,
;;; and removes the definitions again at deactivation.

(defparameter *lode-manager* (make-instance 'autolith-manager:manager)
  "The manager that drives Autolith's lode activation runs.")

(defvar *lode-runs* (make-hash-table :test #'equal)
  "The current activation run of each lode system name.")

(-> lode-run-for ((or string symbol)) (option autolith-manager:activation-run))
(defun lode-run-for (system)
  "Return the current activation run of SYSTEM, or NIL."
  (values (gethash (string-downcase (string system)) *lode-runs*)))

(-> lode--ensure-load-hook () t)
(defun lode--ensure-load-hook ()
  "Reinstall the autolith-asdf component hook when another library took the method.

ASDF dispatches PERFORM through CLOS. A library loaded after autolith-asdf
can replace the (LOAD-OP, CL-SOURCE-FILE) around method, so lode records
lose their component paths and a reload cannot prune them."
  (eval '(defmethod asdf:perform :around ((op asdf:load-op)
                                          (file asdf:cl-source-file))
           "Bind *current-lode* to the lode that owns FILE while it loads."
           (let ((lode (autolith-asdf::component-lode file)))
             (if lode
                 (autolith-asdf::call-with-lode-file lode file #'call-next-method)
                 (call-next-method))))))

(-> lode-register-declared-system
    (string &key (:configuration (option configuration)))
    (option asdf:system))
(defun lode-register-declared-system (system &key configuration)
  "Make the declared lode SYSTEM findable by ASDF and return it.

An explicit declaration must match the manifest of an existing registration.
Otherwise load the manifests of its fetched source without activating its code.
Without a declaration, use the ordinary ASDF lookup."
  (let ((declaration (lode-declaration-find system)))
    (if declaration
        (let* ((record   (lode-source-fetch (lode-declaration-source declaration)
                                            :configuration configuration))
               (location (lode-source-record-pathname record)))
          (when-let ((registered (asdf:registered-system system)))
            (return-from lode-register-declared-system
              (lode--check-system-source registered record)))
          (dolist (manifest (lode--manifest-pathnames location))
            (handler-case
                (asdf:load-asd manifest)
              (error (condition)
                (error 'lode-declaration-error
                       :message (format nil "The lode manifest ~A failed: ~A"
                                        manifest condition)
                       :field   ':source
                       :system  system))))
          (let ((registered (asdf:registered-system system)))
            (unless registered
              (error 'lode-declaration-error
                     :message (format nil "The lode source ~A defines no ASDF system named ~S."
                                      (lode-source-record-location record) system)
                     :field   ':system
                     :system  system))
            (lode--check-system-source registered record)))
        (asdf:find-system system nil))))

(-> lode--check-system-source (asdf:system lode-source-record) asdf:system)
(defun lode--check-system-source (system record)
  "Return SYSTEM if its manifest belongs to RECORD, or signal a source conflict."
  (let* ((manifest   (asdf:system-source-file system))
         (registered (and manifest (probe-file manifest)
                          (platform-truename *platform* manifest)))
         (location   (lode-source-record-pathname record))
         (manifests  (mapcar (lambda (path) (platform-truename *platform* path))
                             (lode--manifest-pathnames location))))
    (unless (member registered manifests :test #'equal)
      (error 'lode-source-conflict
             :system              (asdf:component-name system)
             :field               ':source
             :registered-manifest manifest
             :declared-location   location
             :message             (format nil "The registered manifest ~S does not match the declared source ~S."
                                          manifest location)))
    system))

(defvar *lode-draining-systems* (make-hash-table :test #'equal)
  "Lodes whose detached registrations are being drained outside the extension lock.")

(defvar *lode-activation-contexts* (make-hash-table :test #'eq :weakness ':key)
  "The context data supplied when each run activated.")

(-> lode--activation-context (autolith-manager:activation-run) t)
(defun lode--activation-context (run)
  "Return the context supplied when RUN activated."
  (with-extension-registry-transaction
    (values (gethash run *lode-activation-contexts*))))

(define-condition lode-installation-error (error)
  ((system :initarg :system :reader lode-installation-error-system
           :documentation "The system whose native registrations could not be published.")
   (cause :initarg :cause :reader lode-installation-error-cause
          :documentation "The condition that prevented publication.")
   (cleanup-failures :initarg :cleanup-failures :reader lode-installation-error-cleanup-failures
                     :documentation "Any failures encountered while undoing the installation."))
  (:documentation "An error while installing an active lode's native registrations.")
  (:report (lambda (condition stream)
             (format stream "Could not install ~A: ~A~@[ (cleanup failures: ~{~A~^; ~})~]."
                     (lode-installation-error-system condition)
                     (lode-installation-error-cause condition)
                     (lode-installation-error-cleanup-failures condition)))))

(-> lode-activate
    ((or string symbol) &key (:registry (option tool-registry)) (:context t)
     (:configuration (option configuration)) (:force-p boolean))
    autolith-manager:activation-run)
(defun lode-activate (system &key registry context configuration force-p)
  "Activate SYSTEM and publish its definitions and native registrations.

Return the SDK run. A failed SDK run publishes nothing. If publication fails,
undo the partially installed registrations before signaling LODE-INSTALLATION-ERROR.
When FORCE-P is true, reload the ASDF system before activation."
  (let* ((name          (string-downcase (string system)))
         (source        (lode-registration-source name))
         (pending       (list nil))
         (world-pending (list nil))
         (actions       nil)
         (failure       nil)
         (run           nil))
    (with-extension-registry-transaction
      (let ((lode (or (lode-register-declared-system name :configuration configuration)
                      (error 'lode-declaration-error
                             :message (format nil "No ASDF system or declaration provides ~S." name)
                             :field   ':system
                             :system  name))))
        (unless (typep lode 'autolith-asdf:system)
          (error 'lode-declaration-error :system name :field ':system
                 :message (format nil "The ASDF system ~S is not a lode." name)))
        (when (or (gethash name *lode-draining-systems*)
                  (some (lambda (dependency) (gethash dependency *lode-draining-systems*))
                        (autolith-asdf:activation-depends-on lode)))
          (error 'autolith-manager:activation-refused :lode lode :reason "a related lode is draining"))
        (let ((existing (lode-run-for name)))
          (when (and existing (eq (autolith-manager:run-status existing) ':active))
            (error 'autolith-manager:activation-refused :lode lode :reason "the lode already has an active run")))
        (when registry
          (unless (nth-value 1 (gethash registry *live-tool-registries*))
            (lode-apply-installations registry configuration)))
        (let ((*extension-registration-source*      source)
              (*tool-registry-pending-initializers* pending)
              (*world-ready-pending-initializers*   world-pending))
          (declare (special *world-ready-pending-initializers*))
          (handler-case
              (progn
                (when (or force-p (not (asdf:component-loaded-p lode)))
                  (lode--ensure-load-hook)
                  (let ((autolith-asdf::*current-lode* lode))
                    (asdf:load-system name :force force-p)))
                (when configuration
                  (lode-changes-apply configuration name))
                (setf run (autolith-manager:activate *lode-manager* lode :context context))
                (when (eq (autolith-manager:run-status run) ':active)
                  (lode-install-definitions source (autolith-asdf:lode-definitions lode)
                                            :registry registry :system name)
                  (tool-registry--publish-initializers (nreverse (rest pending)))
                  (world-ready--publish (nreverse (rest world-pending)))
                  (setf (gethash run *lode-activation-contexts*) context))
                (setf (gethash name *lode-runs*) run))
            (serious-condition (condition)
              (setf failure condition))))
        (when (or failure (not (eq (autolith-manager:run-status run) ':active)))
          (setf actions (lode-uninstall-definitions source :registry registry))
          (when (and run (eq (autolith-manager:run-status run) ':active))
            (setf (gethash name *lode-draining-systems*) t)))))
    (let ((cleanup-failures (tool-registry--clean actions)))
      (when (and failure run (eq (autolith-manager:run-status run) ':active))
        (unwind-protect
             (let ((*extension-registration-source* source))
               (setf cleanup-failures
                     (append cleanup-failures (autolith-manager:deactivate *lode-manager* run))))
          (with-extension-registry-transaction
            (remhash name *lode-draining-systems*))))
      (when failure
        (error 'lode-installation-error :system name :cause failure :cleanup-failures cleanup-failures)))
    run))

(-> lode-deactivate
    (autolith-manager:activation-run &key (:registry (option tool-registry)))
    list)
(defun lode-deactivate (run &key registry)
  "Unpublish and drain RUN's registrations, then invoke its SDK cleanup.

Return failures from either cleanup path. Refuse before unpublishing anything if
RUN has an active dependent."
  (let* ((system (asdf:component-name (autolith-manager:run-system run)))
         (source (lode-registration-source system))
         (actions
           (with-extension-registry-transaction
             (unless (and (eq run (lode-run-for system))
                          (eq (autolith-manager:run-status run) ':active)
                          (not (gethash system *lode-draining-systems*)))
               (error 'lode-declaration-error :system system :field ':system
                      :message (format nil "No active run of ~A is available to deactivate." system)))
             (let ((dependents
                     (remove-if-not
                      (lambda (other)
                        (and (not (eq other run))
                             (eq (autolith-manager:run-status other) ':active)
                             (member system (autolith-asdf:activation-depends-on
                                             (autolith-manager:run-system other))
                                     :test #'string=)))
                      (autolith-manager:manager-runs *lode-manager*))))
               (when dependents
                 (error 'autolith-manager:deactivation-refused :run run :dependents dependents)))
             (prog1 (lode-uninstall-definitions source :registry registry)
               (setf (gethash system *lode-draining-systems*) t)))))
    (unwind-protect
         (let* ((*extension-registration-source* source)
                (failures                        (tool-registry--clean actions)))
           (append failures (autolith-manager:deactivate *lode-manager* run)))
      (with-extension-registry-transaction
        (remhash system *lode-runs*)
        (remhash system *lode-draining-systems*)))))

(-> lode--verify-activation (string t) null)
(defun lode--verify-activation (system context)
  "Exercise native activation and deactivation in the isolated verification worker."
  (let* ((configuration (make-configuration :provider-validation-p nil))
         (registry      (make-default-tool-registry :configuration configuration)))
    (unwind-protect
         (let ((run (lode-activate system :registry registry :context context)))
           (unless (eq (autolith-manager:run-status run) ':active)
             (error 'lode-installation-error :system system
                    :cause                           (or (autolith-manager:run-entry-error run)
                                                         (autolith-manager:run-status run))
                    :cleanup-failures                (autolith-manager:run-failures run)))
           (let ((failures (lode-deactivate run :registry registry)))
             (when failures
               (error 'lode-installation-error :system system :cause "activation cleanup failed"
                      :cleanup-failures failures))))
      (tool-registry-close-runtime-state registry)))
  nil)

(-> lode-uninstall--manifest-declares-system-p (pathname string) boolean)
(defun lode-uninstall--manifest-declares-system-p (manifest system)
  "Return true when MANIFEST declares SYSTEM in a top-level DEFSYSTEM form."
  (handler-case
      (with-standard-io-syntax
        (with-open-file (stream manifest :direction :input)
          (let ((*read-eval* nil))
            (loop for form = (read stream nil nil)
                  while form
                  thereis (and (consp form)
                               (symbolp (first form))
                               (string-equal (symbol-name (first form)) "DEFSYSTEM")
                               (second form)
                               (string-equal (string (second form)) system))))))
    (error () nil)))

(-> lode-uninstall--checkout-declares-system-p (pathname string) boolean)
(defun lode-uninstall--checkout-declares-system-p (directory system)
  "Return true when DIRECTORY holds a manifest that declares SYSTEM."
  (handler-case
      (some (lambda (manifest)
              (lode-uninstall--manifest-declares-system-p manifest system))
            (lode--manifest-pathnames directory))
    (error () nil)))

(-> lode-uninstall--checkouts (configuration string) list)
(defun lode-uninstall--checkouts (configuration system)
  "Return materialized checkouts that declare SYSTEM."
  (let ((root (lode-store-checkout-root configuration)))
    (if (uiop:directory-exists-p root)
        (loop for directory in (uiop:subdirectories root)
              when (and (uiop:directory-exists-p directory)
                        (lode-uninstall--checkout-declares-system-p directory system))
                collect directory)
        nil)))

(-> lode-uninstall
    ((or string symbol) &key (:registry (option tool-registry))
     (:configuration (option configuration)))
    null)
(defun lode-uninstall (system &key registry configuration)
  "Uninstall inactive SYSTEM and remove its persisted and stored artifacts.

SYSTEM must be a declared lode that was deactivated, or an undeclared lode that
was previously installed or activated. An active or never-installed lode is
rejected."
  (let* ((system (string system))
         (name   (string-downcase system))
         (run    (lode-run-for name)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "lode.uninstall requires a nonempty system name."
                           :code ':invalid-arguments))
    (when (and run
               (not (member (autolith-manager:run-status run)
                            '(:failed :done))))
      (lode-operation-fail
       (format nil "The lode ~S is active. Deactivate it before uninstalling." system)
       :code ':active))
    (unless configuration
      (lode-operation-fail "Uninstalling a lode needs a configuration."
                           :code ':invalid-arguments))
    (let ((declaration (lode-declaration-find name))
          (state       (lode-state configuration name))
          (loaded      (asdf:find-system name nil)))
      (cond
        ((and declaration (eq state :disabled)))
        (declaration
         (lode-operation-fail
          (if state
              (format nil "The lode ~S is still enabled. Deactivate it before uninstalling." system)
              (format nil "The lode ~S has never been installed." system))
          :code (if state ':not-deactivated ':not-installed)))
        ((or state run (typep loaded 'autolith-asdf:system)))
        (t
         (lode-operation-fail
          (format nil "No deactivated or previously installed lode names ~S." system)
          :code ':unknown-lode))))
    (when-let ((failures (tool-registry--clean
                          (lode-uninstall-definitions (lode-registration-source name) :registry registry))))
      (lode-operation-fail
       (format nil "Could not finish uninstalling ~A because cleanup failed: ~{~A~^; ~}." name failures)
       :code ':cleanup-failed))
    (setf (lode-state configuration name) nil)
    (lode-change-remove configuration name)
    (dolist (checkout (lode-uninstall--checkouts configuration name))
      (platform-delete-directory-tree *platform* checkout
                                      :validate          t
                                      :if-does-not-exist ':ignore))
    (when (typep (asdf:find-system name nil) 'autolith-asdf:system)
      (asdf:clear-system name))
    (remhash name *lode-runs*)
    nil))

(-> lode-active-runs () list)
(defun lode-active-runs ()
  "Return the manager's active lode runs."
  (remove-if-not (lambda (run)
                   (eq (autolith-manager:run-status run) ':active))
                 (autolith-manager:manager-runs *lode-manager*)))
