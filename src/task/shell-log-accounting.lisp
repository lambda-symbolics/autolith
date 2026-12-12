(in-package #:autolith)

;;;; -- Durable Shell Capture Accounting --

(defvar *shell-log-accounting-validated-roots* (make-hash-table :test #'equal)
  "Data roots reconciled by this process; access under the shell-log lock.")

(-> shell-log-accounting-reset () null)
(defun shell-log-accounting-reset ()
  "Discard inherited validation when a saved image starts a new process."
  (with-lock-held (*shell-log-lock*)
    (clrhash *shell-log-accounting-validated-roots*))
  nil)

(-> shell-log-accounting--validated-p (configuration) boolean)
(defun shell-log-accounting--validated-p (configuration)
  "Require a reconciliation in this process before trusting a persisted total."
  (eql (current-process-id)
       (gethash (namestring (config :data-root configuration))
                *shell-log-accounting-validated-roots*)))

(-> shell-log-accounting--path (configuration) pathname)
(defun shell-log-accounting--path (configuration)
  "Return the private accounting checkpoint protected by the shell-log lock."
  (shell-log--safe-path configuration
                       (merge-pathnames "tasks/shell-log-accounting.sexp"
                                        (config :data-root configuration))))

(-> shell-log-accounting--read (configuration) list)
(defun shell-log-accounting--read (configuration)
  "Read a bounded checkpoint, returning NIL when a validated rebuild is needed."
  (let* ((path   (shell-log-accounting--path configuration))
         (status (platform-path-status *platform* path :follow-links-p nil))
         (state  (when (and status (eq (platform-file-status-kind status) ':file)
                            (<= (platform-file-status-size status) 4096))
                   (handler-case (task-continuity--read path) (error () nil)))))
    (when (and (proper-list-p state) (evenp (length state))
               (getf state :version) (not (eql (getf state :version) 1)))
      (shell-log--fail "Unsupported shell capture accounting version." path))
    (when (and (proper-list-p state) (evenp (length state))
               (eql (getf state :version) 1)
               (typep (getf state :bytes) '(integer 0))
               (typep (getf state :clean-p) 'boolean)
               (typep (getf state :maintained-at) '(integer 0)))
      state)))

(-> shell-log-accounting--publish (configuration list) pathname)
(defun shell-log-accounting--publish (configuration state)
  "Atomically replace the bounded accounting checkpoint under the artifact lock."
  (let ((path (shell-log-accounting--path configuration)))
    (task-continuity--write path state)
    (platform-make-private *platform* path)
    path))

(-> shell-log-accounting--dirty (configuration) list)
(defun shell-log-accounting--dirty (configuration)
  "Invalidate the checkpoint before a mutation whose byte delta is not yet committed."
  (let ((state (or (shell-log-accounting--read configuration)
                   (list :version 1 :bytes 0 :clean-p nil :maintained-at 0))))
    (when (getf state :clean-p)
      (setf state (copy-list state)
            (getf state :clean-p) nil))
    (shell-log-accounting--publish configuration state)
    state))

(-> shell-log-accounting--charge (configuration pathname list) (integer 0))
(defun shell-log-accounting--charge (configuration directory metadata)
  "Charge retained bytes and all capacity a writer or publication owner can still use."
  (if (eq (getf metadata :state) ':pruned)
      0
      (max (getf metadata :reserved-bytes 0)
           (shell-log--measure-captures configuration directory metadata))))

(-> shell-log-accounting--locked-p (configuration) boolean)
(defun shell-log-accounting--locked-p (configuration)
  "Require the held lock to serialize this data root before reusing its scope."
  (when *shell-log-locked-root*
    (unless (uiop:pathname-equal *shell-log-locked-root* (config :data-root configuration))
      (shell-log--fail "Shell capture accounting cannot nest locks for different data roots."))
    t))

(-> shell-log-accounting-write (configuration pathname list &key (:publish function)) pathname)
(defun shell-log-accounting-write (configuration directory metadata &key publish)
  "Invalidate accounting before a charge change and publish METADATA through PUBLISH.
Read the previous charge from the durable manifest."
  (flet ((write-locked ()
           (let* ((path            (shell-log--manifest-path directory))
                  (exists-p        (probe-file (shell-log--safe-path configuration path)))
                  (previous-status (when exists-p
                                     (platform-path-status *platform* path :follow-links-p nil)))
                  (previous        (when (and previous-status
                                              (<= (platform-file-status-size previous-status)
                                                  *shell-log-manifest-byte-limit*))
                                     (handler-case (task-continuity--read path) (error () nil))))
                  (old-charge      (if exists-p
                                       (and (proper-list-p previous) (evenp (length previous))
                                            (getf previous :quota-charge))
                                       0))
                  (charge          (shell-log-accounting--charge configuration directory metadata))
                  (state           (shell-log-accounting--read configuration))
                  (clean-p         (and (shell-log-accounting--validated-p configuration)
                                        state (getf state :clean-p)
                                        (typep old-charge '(integer 0))
                                        (<= old-charge (getf state :bytes)))))
             (when (and clean-p (not exists-p)
                        (> (+ (getf state :bytes) charge) *shell-log-retention-byte-limit*))
               (shell-log--fail "Private shell log storage has no capacity for this reservation." directory))
             (setf (getf metadata :quota-charge) charge)
             (cond
               ((and clean-p (= old-charge charge))
                (funcall publish metadata))
               (t
                (unless (and state (not (getf state :clean-p)))
                  (shell-log-accounting--dirty configuration))
                (let ((result (funcall publish metadata)))
                  (when clean-p
                    (setf state (copy-list state)
                          (getf state :bytes) (+ (- (getf state :bytes) old-charge) charge))
                    (shell-log-accounting--publish configuration state))
                  result))))))
    (if (shell-log-accounting--locked-p configuration)
        (write-locked)
        (with-shell-log-lock (configuration) (write-locked)))))

(-> shell-log-accounting-observe (configuration list) null)
(defun shell-log-accounting-observe (configuration metadata)
  "Invalidate a cached total when inspection discovers growth beyond the durable charge."
  (when (and (typep (getf metadata :quota-charge) '(integer 0))
             (> (getf metadata :accounted-bytes 0) (getf metadata :quota-charge)))
    (if (shell-log-accounting--locked-p configuration)
        (shell-log-accounting--dirty configuration)
        (with-shell-log-lock (configuration)
          (shell-log-accounting--dirty configuration))))
  nil)

(-> shell-log-accounting-rebuild (configuration list (integer 0) &key (:maintained-at (integer 0))) null)
(defun shell-log-accounting-rebuild (configuration inventory total &key (maintained-at (get-universal-time)))
  "Record the measured charge of each capture in INVENTORY and publish TOTAL."
  (dolist (entry inventory)
    (destructuring-bind (directory metadata &optional accounted-bytes) entry
      (declare (ignore accounted-bytes))
      (let ((charge (if (eq (getf metadata :state) ':pruned)
                        0
                        (getf metadata :accounted-bytes 0))))
        (when (and (eq (getf metadata :state) ':closed)
                   (plusp (getf metadata :reserved-bytes 0))
                   (not (shell-log--active-p directory)))
          (setf (getf metadata :reserved-bytes) 0))
        (unless (eql (getf metadata :quota-charge) charge)
          (setf (getf metadata :quota-charge) charge)
          (shell-log--write-manifest
           (make-instance 'shell-log-artifact :configuration configuration
                          :capture-directory directory :metadata metadata))))))
  (shell-log-accounting--publish
   configuration (list :version 1 :bytes total :clean-p t :maintained-at maintained-at))
  (when (>= (hash-table-count *shell-log-accounting-validated-roots*) 64)
    (clrhash *shell-log-accounting-validated-roots*))
  (setf (gethash (namestring (config :data-root configuration))
                 *shell-log-accounting-validated-roots*)
        (current-process-id))
  nil)

(-> shell-log-accounting--clean-state (configuration) list)
(defun shell-log-accounting--clean-state (configuration)
  "Return the authoritative clean accounting checkpoint under the artifact lock."
  (when (shell-log-accounting--validated-p configuration)
    (let ((state (shell-log-accounting--read configuration)))
      (when (getf state :clean-p) state))))

(-> shell-log-accounting--recover (configuration) list)
(defun shell-log-accounting--recover (configuration)
  "Recalculate the storage charge under the artifact lock and return the measured inventory."
  (let* ((inventory (shell-log--inventory configuration))
         (total     (loop for entry in inventory sum (third entry))))
    ;; Retry failed tombstone removals before marking the checkpoint clean.
    (shell-log--trim-tombstones configuration inventory)
    (shell-log-accounting-rebuild configuration inventory total
                                 :maintained-at (getf (shell-log-accounting--read configuration) :maintained-at 0))
    inventory))

(-> shell-log-call-with-allocation-lock (configuration (integer 0) function) t)
(defun shell-log-call-with-allocation-lock (configuration reservation function)
  "Admit FUNCTION under the artifact lock once RESERVATION fits the durable total."
  (flet ((quota (&optional admit-p)
           (when-let ((state (shell-log-accounting--clean-state configuration)))
             (if (> (+ (getf state :bytes) reservation) *shell-log-retention-byte-limit*)
                 ':pressure
                 (progn
                   (when admit-p
                     (return-from shell-log-call-with-allocation-lock (values (funcall function))))
                   ':space)))))
    (loop
      (let ((inventory nil))
        (with-shell-log-lock (configuration)
          (unless (quota t)
            (setf inventory (shell-log-accounting--recover configuration))
            (quota t)))
        (when (eq (shell-log-maintenance--relieve-pressure configuration #'quota inventory) ':pressure)
          (with-shell-log-lock (configuration)
            (when (eq (quota t) ':pressure)
              (shell-log--fail "Private shell log storage is full; protected captures cannot be pruned."))))))))
