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

An already registered system is returned unchanged. Otherwise the declaration's
source is fetched, each manifest is loaded into ASDF, and the system is looked
up again. Loading a manifest defines the system only; activation loads its
code."
  (or (asdf:find-system system nil)
      (let ((declaration (lode-declaration-find system)))
        (when declaration
          (let* ((source   (lode-declaration-source declaration))
                 (record   (lode-source-fetch source :configuration configuration))
                 (location (lode-source-record-pathname record)))
            (dolist (manifest (lode--manifest-pathnames location))
              (handler-case
                  (asdf:load-asd manifest)
                (error (condition)
                  (error 'lode-declaration-error
                         :message (format nil "The lode manifest ~A failed: ~A"
                                          manifest condition)
                         :field   ':source
                         :system  system))))
            (or (asdf:find-system system nil)
                (error 'lode-declaration-error
                       :message (format nil "The lode source ~A defines no ASDF system named ~S."
                                        (lode-source-record-location record)
                                        system)
                       :field   ':system
                       :system  system)))))))

(-> lode-activate
    ((or string symbol) &key (:registry (option tool-registry)) (:context t)
     (:configuration (option configuration)))
    autolith-manager:activation-run)
(defun lode-activate (system &key registry context configuration)
  "Load SYSTEM, activate it, and install its definitions into REGISTRY.

The declaration's source registers SYSTEM with ASDF when no system of that name
is registered. Returns the activation run. A failed activation returns a failed
run and installs no definitions."
  (let* ((name (string-downcase (string system)))
         (lode (or (lode-register-declared-system name :configuration configuration)
                   (error 'lode-declaration-error
                          :message (format nil "No ASDF system named ~S is registered and no lode declaration provides it."
                                           name)
                          :field   ':system
                          :system  name))))
    ;; The library binds *CURRENT-LODE* in its load-op :around method.
    ;; Bind it here as well, so every ASDF configuration attributes the
    ;; fixture's definition forms to LODE.
      (unless (asdf:component-loaded-p lode)
        (lode--ensure-load-hook)
        (let ((autolith-asdf::*current-lode* lode))
          (asdf:load-system name)))
    (when configuration
      (lode-changes-apply configuration name))
    (let ((run (autolith-manager:activate *lode-manager* lode :context context)))
      (when (eq (autolith-manager:run-status run) ':active)
        (lode-install-definitions (lode-registration-source name)
                                  (autolith-asdf:lode-definitions lode)
                                  :registry registry
                                  :system   name))
      (setf (gethash name *lode-runs*) run)
      run)))

(-> lode-deactivate
    (autolith-manager:activation-run &key (:registry (option tool-registry)))
    list)
(defun lode-deactivate (run &key registry)
  "Deactivate RUN and remove the definitions its lode installed.

Returns the cleanup failures that the manager collected."
    (let ((system (asdf:component-name (autolith-manager:run-system run))))
      (prog1 (autolith-manager:deactivate *lode-manager* run)
        (lode-uninstall-definitions (lode-registration-source system)
                                    :registry registry)
        (remhash (string-downcase system) *lode-runs*))))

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
    (lode-uninstall-definitions (lode-registration-source name) :registry registry)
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
