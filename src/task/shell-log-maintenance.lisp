(in-package #:autolith)

;;;; -- Incremental Shell Capture Maintenance --

(defparameter *shell-log-maintenance-interval* 300
  "Minimum seconds between ordinary retention sweeps.")

(defparameter *shell-log-maintenance-batch-size* 16
  "Maximum captures inspected by one world-server maintenance job.")

(defvar *shell-log-maintenance-states* (make-hash-table :test #'equal)
  "In-progress sweep cursors, used only by the owning world-server thread.")

(defvar *shell-log-maintenance-state-lock* (make-lock "shell log maintenance cursors")
  "Protect the cursor registry across independent world-server threads.")

(defstruct shell-log-maintenance-state
  "A sweep cursor with no filesystem or knowledge locks held between batches."
  (directories nil :type list)
  (tombstones nil :type list)
  (trimming-p nil :type boolean))

(-> shell-log-maintenance--backfill (configuration list &optional (option hash-table)) null)
(defun shell-log-maintenance--backfill (configuration metadata &optional seen)
  "Backfill one batch of synchronous delivery receipts for the owner in METADATA."
  (let* ((root  (getf metadata :root-conversation))
         (owner (getf metadata :completion-owner-conversation))
         (key   (list root owner)))
    (when (and (not (getf metadata :detached-p t))
               (not (shell-log--delivery-recorded-p metadata))
               (every #'shell-log--component-p key)
               (not (and seen (gethash key seen)))
               (not (shell-log--sync-receipt-p configuration (shell-log--owner-identity configuration root owner)
                                               metadata)))
      (when seen (setf (gethash key seen) t))
      (shell-log--backfill-owner-step configuration root owner)))
  nil)

(-> shell-log-maintenance--visit-locked (configuration pathname &key (:quota (option function))) list)
(defun shell-log-maintenance--visit-locked (configuration directory &key quota)
  "Reread DIRECTORY and prune if eligible, with the knowledge and artifact locks held.
Return the directory and manifest for a tombstone."
  (when (uiop:directory-exists-p directory)
    (when (and quota
               (not (probe-file (shell-log--safe-path configuration (shell-log--manifest-path directory)))))
      (unless (shell-log--active-p directory)
        ;; A missing manifest cannot tell us whether this directory was charged.
        (shell-log-accounting--dirty configuration))
      (return-from shell-log-maintenance--visit-locked nil))
    (let ((metadata (shell-log--scan-manifest configuration directory)))
      (when (and metadata (or (null quota) (eq (funcall quota) ':pressure)))
        (shell-log--reconcile-reservation configuration directory metadata)
        (when (and (not (eq (getf metadata :state) ':pruned))
                   (if quota
                       (eq (funcall quota) ':pressure)
                       (> (- (get-universal-time) (getf metadata :created-at 0))
                          *shell-log-retention-age*))
                   (shell-log--prunable-p configuration directory metadata))
          (setf metadata (shell-log--prune-artifact configuration directory metadata)))
        (when (eq (getf metadata :state) ':pruned)
          (list directory metadata))))))

(-> shell-log-maintenance--visit (configuration pathname) list)
(defun shell-log-maintenance--visit (configuration directory)
  "Recheck one capture and its authoritative evidence before age-based deletion."
  (let ((snapshot
          (with-shell-log-lock (configuration)
            (when (uiop:directory-exists-p directory)
              (shell-log--scan-manifest configuration directory)))))
    (when (eq (getf snapshot :state) ':pruned)
      (return-from shell-log-maintenance--visit (list directory snapshot)))
    (when (and snapshot
               (or (eq (getf snapshot :state) ':interrupted)
                   (> (- (get-universal-time) (getf snapshot :created-at 0))
                      *shell-log-retention-age*)))
      (shell-log-maintenance--backfill configuration snapshot)
      (shell-log-call-with-retention-lock
       configuration (lambda () (shell-log-maintenance--visit-locked configuration directory))))))

(-> shell-log-maintenance--candidate (configuration pathname) list)
(defun shell-log-maintenance--candidate (configuration directory)
  "Snapshot one atomically published manifest without measuring or recovering it."
  (let ((manifest (shell-log--safe-path configuration (shell-log--manifest-path directory))))
    (when (probe-file manifest)
      (handler-case (shell-log--read-manifest configuration directory :measure-p nil)
        ((or file-error sexp-store:store-error) (condition)
          (when (platform-path-status *platform* manifest :follow-links-p nil)
            (error condition))
          nil)))))

(-> shell-log-maintenance--expired-tombstones (list) list)
(defun shell-log-maintenance--expired-tombstones (entries)
  "List tombstone directories that exceed the age or count limit, oldest first."
  (let* ((ordered (sort entries #'< :key (lambda (entry) (getf (second entry) :pruned-at 0))))
         (excess  (max 0 (- (length ordered) *shell-log-tombstone-count-limit*))))
    (loop for (directory metadata) in ordered
          for index from 0
          when (or (< index excess)
                   (> (- (get-universal-time) (getf metadata :pruned-at 0))
                      *shell-log-tombstone-age*))
            collect directory)))

(-> shell-log-maintenance--relieve-pressure (configuration function list) (option keyword))
(defun shell-log-maintenance--relieve-pressure (configuration quota inventory)
  "Prune eligible captures oldest first until the reservation fits.

Use INVENTORY if available to select candidates. Recheck each candidate under
both locks before deletion.
Call QUOTA under the artifact lock to check available space. Trim expired
tombstones before returning the quota status. Return NIL if a rebuild is needed."
  (let ((candidates nil)
        (tombstones nil)
        (seen       (make-hash-table :test #'equal)))
    (loop for entry in (or inventory (shell-log--directories configuration))
          for directory = (if inventory (first entry) entry)
          for index from 0
          do (when (zerop (mod index *shell-log-maintenance-batch-size*))
               (unless (eq (with-shell-log-lock (configuration) (funcall quota t)) ':pressure)
                 (return-from shell-log-maintenance--relieve-pressure nil)))
             (let ((metadata (if inventory (second entry) (shell-log-maintenance--candidate configuration directory))))
               (if (eq (getf metadata :state) ':pruned)
                   (push (list directory metadata) tombstones)
                   (push (cons directory metadata) candidates))))
    (setf candidates (stable-sort (nreverse candidates) #'<
                                  :key (lambda (entry) (getf (rest entry) :created-at 0))))
    (let ((status
            (block prune
              (loop while candidates
                    do (let ((status (with-shell-log-lock (configuration) (funcall quota))))
                         (unless (eq status ':pressure) (return-from prune status)))
                       (let ((batch (loop repeat *shell-log-maintenance-batch-size*
                                          while candidates collect (pop candidates))))
                         (dolist (entry batch)
                           (shell-log-maintenance--backfill configuration (rest entry) seen))
                         (shell-log-call-with-retention-lock
                          configuration
                          (lambda ()
                            (let ((*shell-log-receipt-cache*       (make-hash-table :test #'equal))
                                  (*shell-log-sync-evidence-cache* (make-hash-table :test #'equal)))
                              (dolist (entry batch)
                                (let ((status (funcall quota)))
                                  (unless (eq status ':pressure) (return-from prune status)))
                                (when-let ((tombstone (shell-log-maintenance--visit-locked
                                                       configuration (first entry) :quota quota)))
                                  (push tombstone tombstones))))))))
              (with-shell-log-lock (configuration) (funcall quota)))))
      (when status
        (dolist (directory (shell-log-maintenance--expired-tombstones tombstones))
          (shell-log-maintenance--trim configuration directory)))
      status)))

(-> shell-log-maintenance--trim (configuration pathname) null)
(defun shell-log-maintenance--trim (configuration directory)
  "Remove one previously selected tombstone after rechecking the current manifest."
  (with-shell-log-lock (configuration)
    (when (uiop:directory-exists-p directory)
      (let ((metadata (shell-log--scan-manifest configuration directory)))
        (when (eq (getf metadata :state) ':pruned)
          ;; The cursor already selected this tombstone by global count or age.
          (let ((trimmed-p nil))
            (unwind-protect
                 (let ((*shell-log-tombstone-count-limit* 0))
                   (shell-log--trim-tombstones configuration (list (list directory metadata)))
                   (setf trimmed-p t))
              (unless trimmed-p
                ;; Force the next allocator to retry a refused trim.
                (shell-log-accounting--dirty configuration))))))))
  nil)

(-> shell-log-maintenance-step (configuration) boolean)
(defun shell-log-maintenance-step (configuration)
  "Inspect one bounded sweep batch and return true while another batch is needed.

Directory discovery and receipt backfill run outside the artifact lock. Each
capture is authorized separately, so ordinary allocations can run between them."
  (let* ((key         (namestring (config :data-root configuration)))
         (cursor      (with-lock-held (*shell-log-maintenance-state-lock*)
                        (gethash key *shell-log-maintenance-states*)))
         (completed-p nil))
    (unwind-protect
         (progn
           (unless cursor
             (when (with-shell-log-lock (configuration)
                     (let ((state (shell-log-accounting--read configuration)))
                       (when (and (shell-log-accounting--validated-p configuration)
                                  state (getf state :clean-p)
                                  (>= (- (get-universal-time) (getf state :maintained-at))
                                      *shell-log-maintenance-interval*))
                         (setf (getf state :maintained-at) (get-universal-time))
                         (shell-log-accounting--publish configuration state)
                         t)))
               (setf cursor (make-shell-log-maintenance-state
                             :directories (shell-log--directories configuration)))
               (with-lock-held (*shell-log-maintenance-state-lock*)
                 (setf (gethash key *shell-log-maintenance-states*) cursor))))
           (when cursor
             (loop repeat *shell-log-maintenance-batch-size*
                   while (shell-log-maintenance-state-directories cursor)
                   do (let ((directory (pop (shell-log-maintenance-state-directories cursor))))
                        (if (shell-log-maintenance-state-trimming-p cursor)
                            (shell-log-maintenance--trim configuration directory)
                            (let ((tombstone (shell-log-maintenance--visit configuration directory)))
                              (when tombstone
                                (push tombstone (shell-log-maintenance-state-tombstones cursor)))))))
             (unless (shell-log-maintenance-state-directories cursor)
               (if (shell-log-maintenance-state-trimming-p cursor)
                 (with-lock-held (*shell-log-maintenance-state-lock*)
                   (remhash key *shell-log-maintenance-states*))
                 (let ((directories (shell-log-maintenance--expired-tombstones
                                     (shell-log-maintenance-state-tombstones cursor))))
                   (setf (shell-log-maintenance-state-trimming-p cursor) t
                         (shell-log-maintenance-state-tombstones cursor) nil
                         (shell-log-maintenance-state-directories cursor) directories)
                   (unless directories
                     (with-lock-held (*shell-log-maintenance-state-lock*)
                       (remhash key *shell-log-maintenance-states*)))))))
           (setf completed-p t)
           (not (null (with-lock-held (*shell-log-maintenance-state-lock*)
                        (gethash key *shell-log-maintenance-states*)))))
      (unless completed-p
        (with-lock-held (*shell-log-maintenance-state-lock*)
          (remhash key *shell-log-maintenance-states*))))))
