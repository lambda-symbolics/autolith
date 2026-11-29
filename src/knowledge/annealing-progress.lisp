(in-package #:autolith)

;;;; -- Workspace Annealing Progress --

(defvar *annealing-progress-lock* (make-recursive-lock "Autolith annealing progress")
  "Protect complete progress snapshots shared by background work and channel UIs.")

(defvar *annealing-progress* (make-hash-table :test #'equal)
  "Latest ephemeral annealing progress by workspace directory namestring.")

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
  (let ((snapshot (list :phase (copy-seq phase) :completed completed
                        :total total :status status)))
    (with-recursive-lock-held (*annealing-progress-lock*)
      (setf (gethash (annealing-progress--workspace-key
                      (config :working-directory configuration))
                     *annealing-progress*)
            snapshot))
    (annealing-progress--copy snapshot)))
