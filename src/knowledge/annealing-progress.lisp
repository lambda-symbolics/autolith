(in-package #:autolith)

;;;; -- Workspace Annealing Progress --

(defvar *annealing-progress-lock* (make-recursive-lock "Autolith annealing progress")
  "Protect complete progress snapshots shared by background work and channel UIs.")

(defvar *annealing-progress* (make-hash-table :test #'equal)
  "Latest ephemeral annealing progress by workspace directory namestring.")

(defvar *annealing-progress-listeners* nil
  "Process-local registrations, each a list of one function called after a progress change.")

(-> annealing-progress--workspace-key (pathname) string)
(defun annealing-progress--workspace-key (directory)
  "Return DIRECTORY's workspace identity without performing filesystem work while painting."
  (namestring (uiop:ensure-directory-pathname directory)))

(-> annealing-progress--copy (list) list)
(defun annealing-progress--copy (snapshot)
  "Copy SNAPSHOT including its mutable phase string."
  (when snapshot
    (let ((copy (copy-list snapshot)))
      (setf (getf copy :phase) (copy-seq (getf snapshot :phase)))
      copy)))

(-> annealing-progress--snapshot-at (pathname) list)
(defun annealing-progress--snapshot-at (directory)
  "Return a detached progress snapshot for workspace DIRECTORY, or NIL."
  (with-recursive-lock-held (*annealing-progress-lock*)
    (annealing-progress--copy
     (gethash (annealing-progress--workspace-key directory) *annealing-progress*))))

(-> annealing-progress-snapshot (configuration) list)
(defun annealing-progress-snapshot (configuration)
  "Return workspace progress under CONFIGURATION, or NIL before its first review.

The detached plist contains :PHASE, :COMPLETED, :TOTAL and :STATUS. This state
is presentation only; durable review recovery belongs to the annealing ledger."
  (annealing-progress--snapshot-at (config :working-directory configuration)))

(-> annealing-progress-update
    (configuration &key (:phase string) (:completed (real 0))
                        (:total (real 0)) (:status keyword))
    list)
(defun annealing-progress-update (configuration &key (phase "review") (completed 0)
                                                   (total 0) (status ':running))
  "Replace CONFIGURATION's workspace progress and return a detached snapshot.

COMPLETED and TOTAL are nonnegative quantities. TOTAL zero denotes an
indeterminate phase. Only :RUNNING snapshots appear in the modeline."
  (check-type phase string)
  (check-type completed (real 0))
  (check-type total (real 0))
  (check-type status keyword)
  (let ((snapshot  (list :phase (copy-seq phase) :completed completed
                         :total total :status status))
        (workspace (annealing-progress-workspace-key configuration)))
    (with-recursive-lock-held (*annealing-progress-lock*)
      (setf (gethash workspace *annealing-progress*) snapshot))
    (annealing-progress--notify workspace)
    (annealing-progress--copy snapshot)))

(-> annealing-progress-workspace-key (configuration) string)
(defun annealing-progress-workspace-key (configuration)
  "Return the workspace identity that CONFIGURATION shares with progress listeners."
  (annealing-progress--workspace-key (config :working-directory configuration)))

(-> annealing-progress-running-snapshot (configuration) list)
(defun annealing-progress-running-snapshot (configuration)
  "Return the workspace progress under CONFIGURATION while a review runs, or NIL."
  (let ((snapshot (annealing-progress-snapshot configuration)))
    (when (eq (getf snapshot :status) ':running)
      snapshot)))

(-> annealing-progress-listen (function) cons)
(defun annealing-progress-listen (function)
  "Register FUNCTION for progress changes and return its removable registration.

FUNCTION receives the workspace key of each changed snapshot after the update."
  (let ((registration (list function)))
    (with-recursive-lock-held (*annealing-progress-lock*)
      (push registration *annealing-progress-listeners*))
    registration))

(-> annealing-progress-unlisten (cons) null)
(defun annealing-progress-unlisten (registration)
  "Remove REGISTRATION without waiting for callbacks already in progress."
  (with-recursive-lock-held (*annealing-progress-lock*)
    (setf *annealing-progress-listeners*
          (cl:delete registration *annealing-progress-listeners* :test #'eq)))
  nil)

(-> annealing-progress--notify (string) null)
(defun annealing-progress--notify (workspace)
  "Call every registered listener with WORKSPACE outside the progress lock."
  (dolist (registration (with-recursive-lock-held (*annealing-progress-lock*)
                          (copy-list *annealing-progress-listeners*)))
    (funcall (first registration) workspace))
  nil)
