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

(defvar *lode-guest-p* nil
  "True in the sandboxed guest request loop.")

(-> lode-guest-declaration (string) (option lode-declaration))
(defun lode-guest-declaration (system)
  "Return the guest declaration for SYSTEM without asking ASDF to discover it."
  (find-if (lambda (declaration)
             (and (eq (lode-declaration-trust declaration) ':guest)
                  (string-equal system (lode-declaration-system declaration))))
           (lode-declaration-list)))

(-> lode-guest-unavailable (string &optional t) nil)
(defun lode-guest-unavailable (system &optional reason)
  "Report the missing guest execution context for SYSTEM and how to select one."
  (error 'lode-declaration-error :system system :field ':trust
         :message (format nil "A sandboxed Guest is required.~@[ ~A~] Enable :sandbox-guest-mode or explicitly set :trust ':host in init.lisp."
                          reason)))

(-> lode--check-residency (string) null)
(defun lode--check-residency (system)
  "Reject guest code before discovery or loading in the host image."
  (when (and (not *lode-guest-p*) (lode-guest-declaration system))
    (lode-guest-unavailable system))
  nil)

(-> lode-run-for ((or string symbol)) (option autolith-manager:activation-run))
(defun lode-run-for (system)
  "Return the current activation run of SYSTEM, or NIL."
  (values (gethash (string-downcase (string system)) *lode-runs*)))

(-> lode--active-run-p ((option autolith-manager:activation-run)) boolean)
(defun lode--active-run-p (run)
  "Return true if RUN represents an active lode."
  (and run (eq (autolith-manager:run-status run) ':active)))

(-> lode--search-functions ((option function)) list)
(defun lode--search-functions (lookup)
  "Check dependency names before ASDF searches sibling manifests or its normal registry."
  (let ((searches (if lookup
                      (cons lookup asdf:*system-definition-search-functions*)
                      asdf:*system-definition-search-functions*)))
    (if *lode-guest-p*
        searches
        (cons #'lode--check-residency searches))))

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

(-> lode--manifest-lookup (string pathname list) function)
(defun lode--manifest-lookup (system manifest manifests)
  "Return a scoped ASDF search function for SYSTEM and its sibling MANIFESTS."
  (let ((primary (asdf:primary-system-name system)))
    (lambda (name)
      (when (equal name (asdf:primary-system-name name))
        (let ((candidate (if (equal name primary)
                             manifest
                             (find name manifests :key #'pathname-name :test #'equal))))
          (when candidate
            (let* ((registered (asdf:registered-system name))
                   (source     (and registered (asdf:system-source-file registered))))
              (if (and registered
                       (not (and source (probe-file source)
                                 (equal (platform-truename *platform* source) candidate))))
                  registered
                  candidate))))))))

(-> lode-register-declared-system
    (string &key (:configuration (option configuration)))
    (values asdf:system (option function)))
(defun lode-register-declared-system (system &key configuration)
  "Resolve SYSTEM and return it and its scoped ASDF search function, if any.

An explicit declaration owns its manifest. For a directory, use ASDF's primary
system filename convention. Sibling manifests are available on demand, while
other lookups use normal ASDF discovery."
  (lode--check-residency system)
  (let ((declaration                              (lode-declaration-find system))
        (asdf:*system-definition-search-functions* (lode--search-functions nil)))
    (unless declaration
      (return-from lode-register-declared-system
        (values (or (asdf:find-system system nil)
                    (lode--missing-system system nil))
                nil)))
    (let* ((record     (lode-source-fetch (lode-declaration-source declaration)
                                         :configuration configuration))
           (location   (lode-source-record-pathname record))
           (manifests  (mapcar (lambda (path) (platform-truename *platform* path))
                               (lode--manifest-pathnames location)))
           (registered (or (asdf:registered-system system)
                           (asdf:registered-system (asdf:primary-system-name system))))
           (source     (and registered (asdf:system-source-file registered)))
           (canonical  (and source (probe-file source) (platform-truename *platform* source)))
           (manifest   (if registered
                           (if (member canonical manifests :test #'equal)
                               canonical
                               (error 'lode-source-conflict
                                      :system              system
                                      :field               ':source
                                      :registered-manifest source
                                      :declared-location   location
                                      :message             (format nil "The registered manifest ~S does not match the declared source ~S."
                                                                   source location)))
                           (if (uiop:directory-pathname-p location)
                               (find (asdf:primary-system-name system) manifests
                                     :key #'pathname-name :test #'equal)
                               (first manifests)))))
      (unless manifest
        (lode--missing-system system location))
      (let* ((siblings (if (uiop:directory-pathname-p location)
                           manifests
                           (lode--directory-manifests (uiop:pathname-directory-pathname manifest))))
             (search   (lode--manifest-lookup system manifest siblings))
             (asdf:*system-definition-search-functions*
               (lode--search-functions search))
             (resolved (handler-case (asdf:find-system system nil)
                         (error (condition)
                           (error 'lode-declaration-error
                                  :message (format nil "The lode manifest ~A failed: ~A"
                                                   manifest condition)
                                  :field   ':source
                                  :system  system)))))
        (unless resolved
          (lode--missing-system system location))
        (lode--check-system-source resolved manifest location)
        (values resolved search)))))

(-> lode--check-system-source (asdf:system pathname pathname) asdf:system)
(defun lode--check-system-source (system manifest location)
  "Return SYSTEM if its canonical source is MANIFEST at the declared LOCATION."
  (let ((source (asdf:system-source-file system)))
    (unless (and source (probe-file source)
                 (equal (platform-truename *platform* source) manifest))
      (error 'lode-source-conflict
             :system              (asdf:component-name system)
             :field               ':source
             :registered-manifest source
             :declared-location   location
             :message             (format nil "The registered manifest ~S does not match the declared source ~S."
                                          source location))))
  system)

(-> lode--missing-system (string (option pathname)) nil)
(defun lode--missing-system (system location)
  "Signal that no ASDF system named SYSTEM was found at LOCATION."
  (error 'lode-declaration-error
         :message (if location
                      (format nil "The lode source ~A defines no ASDF system named ~S." location system)
                      (format nil "No ASDF system or declaration provides ~S." system))
         :field   ':system
         :system  system))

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
     (:configuration (option configuration)) (:force-p boolean)
     (:resolved-system (option asdf:system)) (:manifest-lookup (option function)))
    autolith-manager:activation-run)
(defun lode-activate (system &key registry context configuration force-p
                                  resolved-system manifest-lookup)
  "Activate SYSTEM and publish its definitions and native registrations.

Return the SDK run. A failed SDK run publishes nothing. If publication fails,
undo the partially installed registrations before signaling LODE-INSTALLATION-ERROR.
When FORCE-P is true, reload the ASDF system before activation. Startup supplies
RESOLVED-SYSTEM and MANIFEST-LOOKUP from its dependency ordering pass."
  (let* ((name          (string-downcase (string system)))
         (source        (lode-registration-source name))
         (pending       (list nil))
         (world-pending (list nil))
         (actions       nil)
         (failure       nil)
         (run           nil))
    (with-extension-registry-transaction
      (lode--check-residency name)
      (multiple-value-bind (lode search)
          (if resolved-system
              (values resolved-system manifest-lookup)
              (lode-register-declared-system name :configuration configuration))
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
                  (let ((autolith-asdf::*current-lode* lode)
                        (asdf:*system-definition-search-functions*
                        (lode--search-functions search)))
                    (asdf:load-system lode :force force-p)))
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
        (when (or failure (not (lode--active-run-p run)))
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
          (loaded      (asdf:registered-system name)))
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
    (when (typep (asdf:registered-system name) 'autolith-asdf:system)
      (asdf:clear-system name))
    (remhash name *lode-runs*)
    nil))

(-> lode-active-runs () list)
(defun lode-active-runs ()
  "Return the manager's active lode runs."
  (remove-if-not (lambda (run)
                   (eq (autolith-manager:run-status run) ':active))
                 (autolith-manager:manager-runs *lode-manager*)))
