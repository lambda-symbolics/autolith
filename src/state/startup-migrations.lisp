(in-package #:autolith)

;;;; -- Remove these migrations at 0.90.0. --

(-> startup-migrate-state (configuration &key (:pristine-p boolean)) boolean)
(defun startup-migrate-state (configuration &key pristine-p)
  "Convert older state once under the world lease. Return true if a step ran.
Defer private image conversion until the first normal startup."
  (let* ((path      (merge-pathnames "startup-migrations.sexp" (config :state-root configuration)))
         (root      (namestring (config :data-root configuration)))
         (completed (when (probe-file path) (snapshot-read path)))
         (state-p   (equal root (getf completed :data-root)))
         (history-p (and state-p (getf completed :history)))
         (image-p   (and state-p (getf completed :image))))
    (unless history-p
      (if state-p
          (convert-history/segments configuration)
          (progn
            (convert-history configuration)
            (convert-world configuration)
            (convert-worktrees configuration)))
      (snapshot-write path (list :data-root root :history t :image image-p)))
    (unless (or pristine-p image-p)
      (convert-image configuration)
      (snapshot-write path (list :data-root root :history t :image t)))
    (or (not history-p) (not (or pristine-p image-p)))))
