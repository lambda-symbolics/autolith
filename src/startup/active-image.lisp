(in-package #:autolith)

;;;; -- Preloaded Active Image --

(defparameter *active-image-probe-argument*
  "--autolith-internal-active-image-probe"
  "The private argument requesting active-image validation, which the launchers pass.")

(-> active-image-source-paths (pathname) list)
(defun active-image-source-paths (source-root)
  "Return sorted repository-relative inputs compiled into an active image."
  (let ((lisp-paths (mapcar (lambda (pathname)
                              (enough-namestring pathname source-root))
                            (runtime-source-pathnames source-root))))
    (sort (append '("bin/autolith"
                    "bin/autolith-active"
                    "bin/autolith-search-worker"
                    "bin/autolith-runtime"
                    "script/launcher-cli.sh"
                    "script/build-active"
                    "script/build-active.lisp"
                    "script/runtime-requirement.lisp"
                    "script/windows-stat.lisp"
                    "autolith.asd"
                    "VERSION"
                    "qlfile"
                    "qlfile.lock"
                    "sbcl-minimum.version"
                    "sbcl.version")
                  lisp-paths)
          #'string<)))

(-> active-image-build-record-create
    (pathname &key (:runtime-policy (member :strict :os-version-independent)))
    list)
(defun active-image-build-record-create (source-root &key (runtime-policy ':strict))
  "Return the source and build runtime identity for SOURCE-ROOT under RUNTIME-POLICY."
  (active-image--call-translating-errors
   (lambda ()
     (image-build-record (uiop:ensure-directory-pathname source-root)
                         :inputs         #'active-image-source-paths
                         :runtime-policy runtime-policy))))

(-> active-image-build-record-compatible-p (t pathname) boolean)
(defun active-image-build-record-compatible-p (record source-root)
  "Return true if SOURCE-ROOT and this runtime match RECORD under the saved policy."
  (handler-case
      (image-build-record-compatible-p
       record
       (uiop:ensure-directory-pathname (platform-truename *platform* source-root))
       :inputs #'active-image-source-paths)
    (error ()
      nil)))


;;;; -- Installed Image Selection --

(-> active-image-installed-build-record (pathname) (option list))
(defun active-image-installed-build-record (core-pathname)
  "Return the build record in CORE-PATHNAME's manifest, or NIL when it is unusable."
  (image-installed-record core-pathname :read-function #'active-image--read-manifest))

(-> active-image-current-core (configuration) (option pathname))
(defun active-image-current-core (configuration)
  "Return the compatible installed active core for CONFIGURATION, or NIL."
  (let* ((core    (config :active-image-core configuration))
         (record  (and (probe-file core) (active-image-installed-build-record core)))
         (version (getf (rest record) :version)))
    (and (or (eql version 2)
             (and (eql version 3)
                  (eq (installation-provenance-method
                       (installation-provenance-detect configuration))
                      ':nix)))
         (active-image-build-record-compatible-p record (config :source-root configuration))
         core)))

(-> active-image-process-command (configuration list) list)
(defun active-image-process-command (configuration arguments)
  "Return the argv running a fresh Autolith with command-line ARGUMENTS.

The process boots the current active core when one matches the source, which
takes a fraction of a second, and otherwise loads the system from source."
  (let* ((sbcl-command (sbcl-command))
         (source-root  (config :source-root configuration))
         (core         (active-image-current-core configuration)))
    #+miser
    (if core
        (list* sbcl-command
               (uiop:native-namestring core)
               (namestring source-root)
               arguments)
        (list* sbcl-command
               (uiop:native-namestring (merge-pathnames "script/run-miser.lisp" source-root))
               arguments))
    #-miser
    (if core
        (list* sbcl-command
               "--noinform"
               "--core" (namestring core)
               "--end-runtime-options"
               (namestring source-root)
               arguments)
        (list* sbcl-command
               "--noinform"
               "--script"
               (namestring (merge-pathnames "bin/autolith-active" source-root))
               arguments))))

(-> active-image--read-manifest (pathname) t)
(defun active-image--read-manifest (pathname)
  "Return the single form of the active-image manifest at PATHNAME."
  (multiple-value-bind (form sole-form-p) (snapshot-read pathname)
    (unless sole-form-p
      (error 'active-image-build-error
             :message  "The active-image manifest does not hold exactly one form."
             :stage    ':manifest
             :pathname pathname))
    form))


;;;; -- Image Entry and Publication --

(-> active-image--toplevel (list) null)
(defun active-image--toplevel (arguments)
  "Run Autolith in a booted active image whose first of ARGUMENTS is its source root."
  (handler-case
      (let ((source-root (and arguments
                              (uiop:ensure-directory-pathname (pathname (first arguments))))))
        (unless source-root
          (error 'active-image-build-error
                 :message  "The preloaded active image needs its source root."
                 :stage    ':entry
                 :pathname nil))
        (platform-setenv "AUTOLITH_SOURCE_ROOT" (namestring source-root))
        (restart-case
            (if (equal (second arguments) "--autolith-daemon")
                (daemon-main (cddr arguments))
                (main (rest arguments)))
          (abort ()
            :report "Exit the preloaded Autolith image."
            nil)))
    (serious-condition (condition)
      (format *error-output* "Autolith's preloaded active image failed: ~A~%" condition)
      (uiop:quit 1)))
  nil)

(-> active-image--prepare-saver () null)
(defun active-image--prepare-saver ()
  "Clear the session and temporary-directory state of this process before it is saved.

The image entry point runs no UIOP restore hooks. With the temporary directory
cleared, UIOP reads TMPDIR again in the booted image."
  (setf uiop:*temporary-directory* nil
        *active-application* nil)
  nil)

#+miser
(defun active-image--reload-tls-libraries ()
  "Reload CL+SSL foreign libraries after restoring a saved Miser world."
  (when (find-package "CL+SSL")
    (let ((reload (find-symbol "RELOAD" "CL+SSL")))
      (when (and reload (fboundp reload))
        (funcall reload))))
  nil)

#+miser
(pushnew 'active-image--reload-tls-libraries miser-sys:*init-hooks*)

(-> active-image-save
    (pathname pathname &key (:runtime-policy (member :strict :os-version-independent)))
    null)
(defun active-image-save (source-root pathname &key (runtime-policy ':strict))
  "Save this process at PATHNAME with the record for SOURCE-ROOT and RUNTIME-POLICY."
  (image-save pathname
              (active-image-build-record-create
               (uiop:ensure-directory-pathname (platform-truename *platform* source-root))
               :runtime-policy runtime-policy)
              :inputs         #'active-image-source-paths
              :toplevel       #'active-image--toplevel
              :prepare        #'active-image--prepare-saver
              :probe-argument *active-image-probe-argument*)
  nil)

(-> active-image--fresh-process-command
    (pathname pathname (member :strict :os-version-independent))
    list)
(defun active-image--fresh-process-command (source-root temporary runtime-policy)
  "Return the argv for saving SOURCE-ROOT at TEMPORARY with RUNTIME-POLICY."
  #+miser
  (append (list (sbcl-command)
                (uiop:native-namestring
                 (merge-pathnames "script/build-miser.lisp" source-root))
                "--child" (uiop:native-namestring temporary))
          (if (eq runtime-policy ':os-version-independent)
              (list "--runtime-policy" "os-version-independent")
              nil))
  #-miser
  (append (list (uiop:native-namestring sb-ext:*runtime-pathname*)
                "--noinform"
                "--script" (uiop:native-namestring
                            (merge-pathnames "script/build-active.lisp" source-root))
                "--child" (uiop:native-namestring temporary))
          (if (eq runtime-policy ':os-version-independent)
              (list "--runtime-policy" "os-version-independent")
              nil)))

(-> active-image--publish-core (pathname pathname) null)
(defun active-image--publish-core (temporary core-pathname)
  "Replace CORE-PATHNAME with the probed TEMPORARY core and make it read-only."
  (platform-replace-file *platform* temporary core-pathname)
  (platform-make-read-only *platform* core-pathname)
  nil)

(-> active-image--write-manifest (pathname list) pathname)
(defun active-image--write-manifest (pathname form)
  "Atomically replace PATHNAME with the read-only active-image manifest FORM."
  (snapshot-write pathname form :mode #o444))

(-> active-image--call-translating-errors (function) t)
(defun active-image--call-translating-errors (function)
  "Call FUNCTION, reporting sbcl-generations image failures as ACTIVE-IMAGE-BUILD-ERROR."
  (handler-case
      (funcall function)
    (sbcl-generations:checkpoint-error (condition)
      (error 'active-image-build-error
             :message  (sbcl-generations:checkpoint-error-message condition)
             :stage    (sbcl-generations:checkpoint-error-stage condition)
             :pathname (sbcl-generations:checkpoint-error-pathname condition)))))

(-> active-image-install
    (pathname pathname &key (:saver (member :automatic :fresh-process))
                            (:runtime-policy (member :strict :os-version-independent)))
    pathname)
(defun active-image-install (source-root core-pathname
                             &key (saver ':automatic) (runtime-policy ':strict))
  "Build, validate, and install the active image of SOURCE-ROOT at CORE-PATHNAME.

SAVER :AUTOMATIC saves by fork on supported hosts. SAVER :FRESH-PROCESS loads
and saves the source in a new SBCL. RUNTIME-POLICY applies to both savers."
  (let ((source-root (uiop:ensure-directory-pathname
                      (platform-truename *platform* source-root))))
    (active-image--call-translating-errors
     (lambda ()
       (image-install source-root (pathname core-pathname)
                      :inputs           #'active-image-source-paths
                      :toplevel         #'active-image--toplevel
                      :prepare          #'active-image--prepare-saver
                      :saver            (if (or #+miser t
                                                (platform-supports-p *platform* ':forked-image-saver))
                                            saver
                                            ':fresh-process)
                      :runtime-policy   runtime-policy
                      :fresh-process-command
                      (lambda (temporary)
                        (active-image--fresh-process-command source-root temporary runtime-policy))
                      :probe-runner     (make-sbcl-core-probe-runner
                                         :command (sbcl-command))
                      :probe-argument   *active-image-probe-argument*
                      :publish-function #'active-image--publish-core
                      :write-function   #'active-image--write-manifest)))))
