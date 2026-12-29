(require :asdf)
;; Qlot comes from Quicklisp or its local-projects. Respect an explicit registry
;; for a custom Qlot installation without scanning the home tree by default.
(unless (uiop:getenvp "CL_SOURCE_REGISTRY")
  (asdf:initialize-source-registry '(:source-registry :ignore-inherited-configuration)))
(load (merge-pathnames "roots.lisp" (uiop:pathname-directory-pathname *load-truename*)))

(defun qlot-install--dist-broken-p (dist qlot-home)
  "Return true when DIST lacks an index file or an installed release's directory.

Before it installs anything, Qlot looks up systems in every installed dist,
and it can fetch a missing index only while its own server runs. A release
directory can be a link into a Qlot cache that is gone, which Quicklisp then
can neither use nor replace. Each installed/releases marker holds that
directory's path relative to QLOT-HOME."
  (or (not (probe-file (merge-pathnames "releases.txt" dist)))
      (not (probe-file (merge-pathnames "systems.txt" dist)))
      (loop for marker in (uiop:directory-files (merge-pathnames "installed/releases/" dist))
            for directory = (uiop:ensure-directory-pathname
                             (uiop:parse-native-namestring (uiop:read-file-line marker)))
            thereis (not (uiop:directory-exists-p
                          (uiop:merge-pathnames* directory qlot-home))))))

(defun qlot-install--remove-broken-dists (project-root)
  "Delete each broken dist under PROJECT-ROOT so Qlot installs it again."
  (let ((qlot-home (merge-pathnames ".qlot/" project-root)))
    (dolist (dist (uiop:subdirectories (merge-pathnames "dists/" qlot-home)))
      (when (qlot-install--dist-broken-p dist qlot-home)
        (format *error-output* "~&Reinstalling broken dist ~A.~%"
                (first (last (pathname-directory dist))))
        (uiop:symbol-call '#:qlot/utils/tmp '#:delete-tmp-directory dist)))))

(let* ((script-path      (truename *load-truename*))
       (script-directory (uiop:pathname-directory-pathname script-path))
       (source-root      (uiop:pathname-parent-directory-pathname script-directory))
       (arguments        (uiop:command-line-arguments))
       (updates          (rest (member "--update" arguments :test #'string=)))
       (project-root     (let ((argument (and (not (equal (first arguments) "--update"))
                                              (first arguments))))
                           (if argument
                               (uiop:merge-pathnames*
                                (uiop:ensure-directory-pathname argument) (uiop:getcwd))
                               source-root)))
       (quicklisp-setup  (merge-pathnames "quicklisp/setup.lisp"
                                          (user-homedir-pathname))))
  (unless (probe-file quicklisp-setup)
    (error "Autolith bootstrap needs Quicklisp at ~A" quicklisp-setup))
  (load quicklisp-setup)
  ;; Quicklisp can search user source trees outside the ASDF registry.
  ;; Limit overrides to the local projects in this Quicklisp installation.
  (setf (symbol-value (uiop:find-symbol* '#:*local-project-directories* '#:ql))
        (list (uiop:symbol-call '#:ql '#:qmerge "local-projects/")))
  (autolith-script-configure-cffi)
  (uiop:symbol-call '#:ql '#:quickload :qlot :silent t)
  (qlot-install--remove-broken-dists project-root)
  (let ((qlot-project-root (find-symbol "*PROJECT-ROOT*" "QLOT")))
    (unless qlot-project-root
      (error "The loaded Qlot does not expose its project root."))
    (progv (list qlot-project-root) (list project-root)
      (uiop:with-current-directory (project-root)
        (cond
          (updates
           (uiop:symbol-call '#:qlot '#:update updates))
          ((member :bsd *features*)
           (uiop:symbol-call '#:qlot '#:install :jobs 1))
          (t
           (uiop:symbol-call '#:qlot '#:install)))))))
