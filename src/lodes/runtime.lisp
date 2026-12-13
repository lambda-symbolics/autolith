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

(-> lode-active-runs () list)
(defun lode-active-runs ()
  "Return the manager's active lode runs."
  (remove-if-not (lambda (run)
                   (eq (autolith-manager:run-status run) ':active))
                 (autolith-manager:manager-runs *lode-manager*)))
