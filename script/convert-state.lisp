;; Run this once on a trusted offline copy. Remove after the next release.
(require :asdf)

(load (merge-pathnames "roots.lisp" (uiop:pathname-directory-pathname *load-truename*)))

(let* ((directory (uiop:pathname-directory-pathname *load-truename*))
       (source    (uiop:pathname-parent-directory-pathname directory)))
  (autolith-script-load-dependencies (autolith-script-project-setup source))
  (autolith-script-configure-cffi)
  (asdf:load-asd (merge-pathnames "autolith.asd" source))
  (autolith-script-register-repository-lodes source)
  (asdf:load-system :autolith/clients)
  (dolist (script '("convert-history.lisp" "convert-world.lisp" "convert-api-keys.lisp" "convert-image.lisp"))
    (load (merge-pathnames script directory))))

(in-package #:autolith)

(-> convert-state--directory (pathname string) pathname)
(defun convert-state--directory (root name)
  "Require an existing directory NAME inside the offline copy ROOT."
  (let ((directory (uiop:directory-exists-p (merge-pathnames name root))))
    (unless (and directory (equal (platform-truename *platform* directory) (merge-pathnames name root)))
      (error 'configuration-error :message (format nil "Supply a copy of ~A under the conversion root." name)))
    directory))

(-> convert-state (pathname) null)
(defun convert-state (root)
  "Upgrade the configuration, data and state copies under ROOT."
  (let* ((data          (convert-state--directory root "data/"))
         (configuration (configuration-create :data-root   data
                                              :config-root (convert-state--directory root "config/")
                                              :state-root  (convert-state--directory root "state/")
                                              :cache-root  (merge-pathnames "cache/" root)
                                              :durable-p   nil))
         (checkouts     (merge-pathnames "task-worktrees/checkouts/" data)))
    (when (or (and (uiop:directory-exists-p checkouts)
                   (some (lambda (path) (probe-file (merge-pathnames ".git" path)))
                         (uiop:subdirectories checkouts)))
              (some (lambda (path) (probe-file (merge-pathnames "worktree.sexp" (uiop:pathname-directory-pathname path))))
                    (conversation-task-pathnames data)))
      (error 'configuration-error :message "Retire legacy child worktrees with the previous version first."))
    (convert-history configuration)
    (convert-world configuration)
    (convert-api-keys configuration)
    (convert-image configuration))
  nil)

(let ((arguments (uiop:command-line-arguments)))
  (unless (and (= (length arguments) 1) (uiop:absolute-pathname-p (first arguments)))
    (error 'configuration-error :message "Supply the absolute directory of the offline copy."))
  (convert-state (platform-truename *platform* (uiop:ensure-directory-pathname (first arguments)))))
