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
(defun tool-registry--drain-actions (entries callbacks)
  "Return actions for the (registry . retirement) pairs, then CALLBACKS."
  (append (mapcar (lambda (pair)
                    (lambda () (tool-registry--run-retirement (first pair) (rest pair))))
                  (stable-sort entries #'> :key (lambda (pair) (tool-runtime-retirement-priority (rest pair)))))
          callbacks))

(-> tool-registry--queue-detached-retirements (tool-registry list) list)
(defun tool-registry--queue-detached-retirements (registry tools)
  "Record removed runtimes that have no remaining registrations in REGISTRY."
  (unless (tool-registry--retired-p registry)
    (let ((remaining (mapcar #'tool-runtime-identity (tool-registry-tools registry))))
      (mapcar (lambda (entry) (cons registry entry))
              (tool-registry--queue-retirements
               registry (remove-if (lambda (tool) (member (tool-runtime-identity tool) remaining :test #'eq))
                                   tools))))))

(-> tool-registry--report-cleanup-failures (list) null)
(defun tool-registry--report-cleanup-failures (failures)
  "Warn about FAILURES without replacing an exit already in progress."
  (dolist (failure failures)
    (handler-case (warn "Tool registry cleanup failed: ~A" failure)
      (serious-condition () nil)))
  nil)

(-> tool-registry--clean (list) list)
(defun tool-registry--clean (actions)
  "Run every cleanup ACTION and return the failures in execution order.

If an action exits nonlocally, drain the remaining actions and report ordinary
cleanup failures before continuing the exit."
  (let ((remaining   actions)
        (failures    nil)
        (completed-p nil))
    (unwind-protect
         (progn
           (loop while remaining
                 for action = (pop remaining)
                 do (handler-case (funcall action)
                      (serious-condition (condition)
                        (push condition failures))))
           (setf completed-p t)
           (nreverse failures))
      (unless completed-p
        (tool-registry--report-cleanup-failures (nreverse failures))
        (tool-registry--report-cleanup-failures (tool-registry--clean remaining))))))

(-> tool-registry--finish-cleanup (list &key (:secondary-p boolean)) null)
(defun tool-registry--finish-cleanup (actions &key secondary-p)
  "Run all ACTIONS. Signal the first failure, or report failures during an existing unwind."
  (let ((failures (tool-registry--clean actions)))
    (if secondary-p
        (tool-registry--report-cleanup-failures failures)
        (when failures
          (error (first failures)))))
  nil)

(-> tool-registry--detach-initializer (tool-registry-initializer) list)
(defun tool-registry--detach-initializer (initializer)
  "Remove INITIALIZER and its individual registrations, and return drain actions."
  (setf *tool-registry-initializers* (remove initializer *tool-registry-initializers*))
  (let ((retirements nil)
        (callbacks   nil))
    (dolist (registry (tool-registry--live-list))
      (when-let ((entry (assoc initializer (tool-registry--initializer-cleanups registry))))
        (destructuring-bind (ignored cleanup (target registered-tools resolvers)) entry
          (declare (ignore ignored target))
          (setf (tool-registry--initializer-cleanups registry)
                (remove entry (tool-registry--initializer-cleanups registry)))
          (when cleanup
            (push cleanup callbacks))
          (let ((removed nil))
            (tool-registry-delete-if registry (lambda (tool)
                                               (when (member tool registered-tools :test #'eq)
                                                 (push tool removed)
                                                 t)))
            (setf retirements (nconc (tool-registry--queue-detached-retirements registry removed)
                                    retirements)))
          (let ((resources (tool-registry-resource-registry registry)))
            (dolist (resolver resolvers)
              (let ((scheme (cl-resources:resource-resolver-scheme resolver)))
                (when (eq resolver (cl-resources:resource-registry-find resources scheme))
                  (cl-resources:resource-registry-unregister resources scheme)
                  (remhash scheme (tool-registry--resolver-sources registry)))))))))
    (tool-registry--drain-actions retirements callbacks)))

(-> tool-registry--take-final-actions (tool-registry list) list)
(defun tool-registry--take-final-actions (registry quiesced-tools)
  "Stop tracking REGISTRY and snapshot its terminal cleanup under the extension lock."
  (unless (tool-registry--retired-p registry)
    (tool-registry--queue-retirements
     registry (tool-registry--runtime-representatives registry :reverse-p t)
     :quiesced-tools quiesced-tools)
    (setf (tool-registry--retired-p registry) t))
  (remhash registry *live-tool-registries*)
  (tool-registry--drain-actions
   (mapcar (lambda (entry) (cons registry entry)) (tool-registry--retirements registry))
   (tool-registry--take-cleanups registry nil)))

(-> tool-registry--detach-source (registration-source (option tool-registry)) list)
(defun tool-registry--detach-source (source registry)
  "Unpublish SOURCE and return its drain actions without running them."
  (with-extension-registry-transaction
    (setf *tool-registry-initializers*
          (remove source *tool-registry-initializers* :key #'tool-registry-initializer-source))
    (let ((registries  (adjoin registry (tool-registry--live-list) :test #'eq))
          (retirements nil)
          (callbacks   nil))
      (dolist (target registries)
        (when target
          (let ((removed (nreverse (tool-registry-remove-source target source))))
            (setf retirements (nconc (tool-registry--queue-detached-retirements target removed)
                                     retirements)
                  callbacks   (nconc (tool-registry--take-cleanups target source) callbacks)))
          (tool-registry--remove-resolver-source target source)))
      (tool-registry--drain-actions retirements callbacks))))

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
            (tool-registry--finish-cleanup actions :secondary-p t)))))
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
  (let ((installed-p nil)
        (actions     nil))
    (unwind-protect
         (with-extension-registry-transaction
           (unwind-protect
                (progn
                  (unless (nth-value 1 (gethash registry *live-tool-registries*))
                    (funcall install)
                    (setf (gethash registry *live-tool-registries*) configuration)
                    (dolist (initializer *tool-registry-initializers*)
                      (tool-registry--apply-initializer registry initializer)))
                  (setf installed-p t)
                  registry)
             (unless installed-p
               (setf actions (tool-registry--take-final-actions registry nil)))))
      (tool-registry--finish-cleanup actions :secondary-p t))))
