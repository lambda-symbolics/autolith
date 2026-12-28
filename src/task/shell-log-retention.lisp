(in-package #:autolith)

;;;; -- Deletion of Old Shell Output --

(defparameter *shell-log-retention-interval* (* 24 60 60)
  "The number of seconds between two searches for old shell output.")

(-> shell-log--written-before-p (pathname timestamp) boolean)
(defun shell-log--written-before-p (pathname time)
  "Return true if PATHNAME exists and was last written before TIME."
  (let ((written (and (platform-path-status *platform* pathname :follow-links-p nil)
                      (file-write-date pathname))))
    (and written (< written time))))

(-> shell-log--expired-directories (configuration) list)
(defun shell-log--expired-directories (configuration)
  "Return the capture directories that are old enough to be deleted.

The directories of running commands are left out."
  (let ((root (merge-pathnames "tasks/" (config :data-root configuration)))
        (time (- (get-universal-time) *shell-log-retention-age*)))
    (flet ((expired-p (directory)
             (let ((manifest (shell-log--manifest-path directory)))
               (and (shell-log--written-before-p (if (probe-file manifest) manifest directory) time)
                    (not (shell-log--active-p directory))))))
      (when (uiop:directory-exists-p root)
        (loop for group in (uiop:subdirectories root)
              append (loop for execution in (uiop:subdirectories group)
                           for logs = (merge-pathnames "shell-log/" execution)
                           ;; A recent execution directory cannot contain old output.
                           when (and (shell-log--written-before-p execution time)
                                     (uiop:directory-exists-p logs))
                             append (remove-if-not #'expired-p (uiop:subdirectories logs))))))))

(-> shell-log--delete-directory (configuration pathname) null)
(defun shell-log--delete-directory (configuration directory)
  "Delete the capture DIRECTORY and the execution directories that are then empty."
  (shell-log--safe-path configuration directory)
  (platform-delete-directory-tree *platform* directory :validate t)
  (loop for parent = (uiop:pathname-parent-directory-pathname directory)
          then (uiop:pathname-parent-directory-pathname parent)
        repeat 2
        while (null (append (uiop:directory-files parent) (uiop:subdirectories parent)))
        do (platform-delete-directory-tree *platform* parent :validate t))
  nil)

(-> shell-log-delete-expired (configuration) (integer 0))
(defun shell-log-delete-expired (configuration)
  "Delete old shell output that no current fact cites and return the number of captures."
  (if-let ((directories (shell-log--expired-directories configuration)))
    (knowledge-call-with-locked-base
     configuration
     (lambda (base)
       ;; No fact can cite another output while the lock is held.
       (let ((cited (shell-log-evidence-pins configuration base)))
         (loop for directory in directories
               unless (gethash (namestring directory) cited)
                 do (shell-log--delete-directory configuration directory)
                 and count t))))
    0))

(-> shell-log-maintain (configuration) null)
(defun shell-log-maintain (configuration)
  "Delete old shell output if the last search is older than the retention interval.

The write date of a small file in the task storage is the time of the last search."
  (let ((path (merge-pathnames "tasks/shell-log-retention.sexp" (config :data-root configuration)))
        (now  (get-universal-time)))
    (when (and (uiop:directory-exists-p (uiop:pathname-directory-pathname path))
               (or (not (probe-file path))
                   (shell-log--written-before-p path (- now *shell-log-retention-interval*))))
      (task-continuity--write path (list :version 1 :searched-at now))
      (shell-log-delete-expired configuration)))
  nil)
