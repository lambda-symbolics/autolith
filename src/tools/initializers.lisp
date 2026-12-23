(in-package #:autolith)

(defstruct tool-registry-initializer
  "A function that supplies native registrations to each live tool registry."
  (name nil :type symbol)
  (source (current-registration-source) :type registration-source-designator)
  (function (constantly nil) :type function))

(defvar *tool-registry-initializers* nil
  "The registered initializers in publication order.")

(defvar *live-tool-registries* (make-hash-table :test #'eq :weakness ':key)
  "Live tool registries and their individual configurations.")

(defvar *tool-registry-pending-initializers* nil
  "When non-NIL, a list cell whose tail holds the registrations to publish together.")

(-> tool-registry--live-list () list)
(defun tool-registry--live-list ()
  "Return the live tool registries while the extension lock is held."
  (alexandria:hash-table-keys *live-tool-registries*))

(-> tool-registry--take-cleanups (tool-registry (option registration-source)) list)
(defun tool-registry--take-cleanups (registry source)
  "Detach initializer cleanup functions of SOURCE, or all if SOURCE is NIL."
  (let ((callbacks nil)
        (keep      nil))
    (dolist (entry (tool-registry--initializer-cleanups registry))
      (if (or (null source) (eq source (tool-registry-initializer-source (first entry))))
          (when (second entry)
            (push (second entry) callbacks))
          (push entry keep)))
    (setf (tool-registry--initializer-cleanups registry) (nreverse keep))
    (nreverse callbacks)))

(-> tool-registry--drain-actions (list list) list)
(defun tool-registry--drain-actions (tools callbacks)
  "Return shutdown actions for TOOLS and CALLBACKS in dependency order."
  (let ((runtimes (remove-duplicates (remove-if-not #'tool-runtime-identity tools)
                                     :key #'tool-runtime-identity :test #'eq :from-end t)))
    (append (mapcar (lambda (tool) (lambda () (tool-runtime-close tool)))
                    (stable-sort runtimes #'> :key #'tool-runtime-close-priority))
            callbacks)))

(-> tool-registry--clean (list) list)
(defun tool-registry--clean (actions)
  "Run every cleanup ACTION and return the failures in execution order."
  (loop for action in actions
        for failure = (handler-case (progn (funcall action) nil)
                        (serious-condition (condition) condition))
        when failure collect failure))

(-> tool-registry--detach-initializer (tool-registry-initializer) list)
(defun tool-registry--detach-initializer (initializer)
  "Remove INITIALIZER and its individual registrations, and return drain actions."
  (setf *tool-registry-initializers* (remove initializer *tool-registry-initializers*))
  (let ((tools     nil)
        (callbacks nil))
    (dolist (registry (tool-registry--live-list))
      (when-let ((entry (assoc initializer (tool-registry--initializer-cleanups registry))))
        (destructuring-bind (ignored cleanup (target registered-tools resolvers)) entry
          (declare (ignore ignored target))
          (setf (tool-registry--initializer-cleanups registry)
                (remove entry (tool-registry--initializer-cleanups registry)))
          (when cleanup
            (push cleanup callbacks))
          (tool-registry-delete-if registry (lambda (tool)
                                              (when (member tool registered-tools :test #'eq)
                                                (push tool tools)
                                                t)))
          (let ((resources (tool-registry-resource-registry registry)))
            (dolist (resolver resolvers)
              (let ((scheme (cl-resources:resource-resolver-scheme resolver)))
                (when (eq resolver (cl-resources:resource-registry-find resources scheme))
                  (cl-resources:resource-registry-unregister resources scheme)
                  (remhash scheme (tool-registry--resolver-sources registry)))))))))
    (tool-registry--drain-actions tools callbacks)))

(-> tool-registry--retire-initializers (tool-registry) null)
(defun tool-registry--retire-initializers (registry)
  "Forget REGISTRY and clean up its remaining initializer effects."
  (let* ((callbacks (with-extension-registry-transaction
                      (remhash registry *live-tool-registries*)
                      (tool-registry--take-cleanups registry nil)))
         (failures  (tool-registry--clean callbacks)))
    (when failures
      (error (first failures))))
  nil)

(-> tool-registry--detach-source (registration-source (option tool-registry)) list)
(defun tool-registry--detach-source (source registry)
  "Unpublish SOURCE and return its drain actions without running them."
  (with-extension-registry-transaction
    (setf *tool-registry-initializers*
          (remove source *tool-registry-initializers* :key #'tool-registry-initializer-source))
    (let ((registries (adjoin registry (tool-registry--live-list) :test #'eq))
          (tools      nil)
          (callbacks  nil))
      (dolist (target registries)
        (when target
          (setf tools     (nconc (nreverse (tool-registry-remove-source target source)) tools)
                callbacks (nconc (tool-registry--take-cleanups target source) callbacks))
          (tool-registry--remove-resolver-source target source)))
      (tool-registry--drain-actions tools callbacks))))

(-> tool-registry--apply-initializer (tool-registry tool-registry-initializer) null)
(defun tool-registry--apply-initializer (registry initializer)
  "Run INITIALIZER for REGISTRY, attributing its registrations to the source."
  (let* ((*extension-registration-source*           (tool-registry-initializer-source initializer))
         (*tool-registry-initializer-registrations* (list registry nil nil))
         (entry                                     (list initializer nil *tool-registry-initializer-registrations*)))
    (push entry (tool-registry--initializer-cleanups registry))
    (let ((cleanup (funcall (tool-registry-initializer-function initializer)
                            registry (gethash registry *live-tool-registries*))))
      (unless (or (null cleanup) (functionp cleanup))
        (error 'configuration-error :message "A registry initializer must return a function or NIL."))
      (setf (second entry) cleanup)))
  nil)

(-> tool-registry--publish-initializers (list) null)
(defun tool-registry--publish-initializers (initializers)
  "Apply INITIALIZERS to all live registries and record them for later registries.

The caller holds the extension lock and owns rollback by source on failure."
  (dolist (initializer initializers)
    (when (find (tool-registry-initializer-name initializer) *tool-registry-initializers*
                :key #'tool-registry-initializer-name)
      (error 'configuration-error
             :message (format nil "Registry initializer ~S is already registered."
                              (tool-registry-initializer-name initializer))))
    (dolist (registry (tool-registry--live-list))
      (tool-registry--apply-initializer registry initializer))
    (setf *tool-registry-initializers*
          (append *tool-registry-initializers* (list initializer))))
  nil)

(-> tool-registry-register-initializer (symbol function) symbol)
(defun tool-registry-register-initializer (name function)
  "Register FUNCTION under NAME and the current registration source.

Call FUNCTION with each live registry and its configuration. Publish after the
entry point succeeds if called during activation. Otherwise publish immediately.
FUNCTION may return a no-argument cleanup for effects beyond registrations in
the supplied registry. If FUNCTION signals, it must clean up such effects that
it has not yet returned a handle for."
  (let* ((source      (registration-source-coerce (current-registration-source)))
         (initializer (make-tool-registry-initializer :name     name
                                                      :source   source
                                                      :function function)))
    (if *tool-registry-pending-initializers*
        (push initializer (rest *tool-registry-pending-initializers*))
        (let ((actions nil))
          (unwind-protect
               (with-extension-registry-transaction
                 (handler-case
                     (tool-registry--publish-initializers (list initializer))
                   (serious-condition (condition)
                     (setf actions (tool-registry--detach-initializer initializer))
                     (error condition))))
            (tool-registry--clean actions)))))
  name)

(-> tool-registry-unregister-initializer (symbol) list)
(defun tool-registry-unregister-initializer (name)
  "Unregister NAME from current and future registries and return cleanup failures."
  (let ((actions (with-extension-registry-transaction
                   (when-let ((initializer (find name *tool-registry-initializers*
                                                :key #'tool-registry-initializer-name)))
                     (tool-registry--detach-initializer initializer)))))
    (tool-registry--clean actions)))

(-> tool-registry--track (tool-registry (option configuration) function) tool-registry)
(defun tool-registry--track (registry configuration install)
  "Install the active contributions and track REGISTRY in one transaction.

Call INSTALL for contributions that precede registry initializers. Close the
partial registry if an installation fails."
  (let ((installed-p nil))
    (unwind-protect
         (with-extension-registry-transaction
           (unless (nth-value 1 (gethash registry *live-tool-registries*))
             (funcall install)
             (setf (gethash registry *live-tool-registries*) configuration)
             (dolist (initializer *tool-registry-initializers*)
               (tool-registry--apply-initializer registry initializer)))
           (setf installed-p t)
           registry)
      (unless installed-p
        (tool-registry-close-runtime-state registry)))))
