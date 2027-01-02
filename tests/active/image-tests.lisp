(in-package #:autolith)

;;;; -- Preloaded Active Image Tests --

(-> active-image-tests/git-checkout (pathname pathname) null)
(defun active-image-tests/git-checkout (source-root checkout)
  "Copy the active-image inputs of SOURCE-ROOT into a new Git repository at CHECKOUT."
  (dolist (input (active-image-source-paths source-root))
    (let ((destination (merge-pathnames input checkout)))
      (ensure-directories-exist destination)
      (uiop:copy-file (merge-pathnames input source-root) destination)))
  (with-test-environment (("GIT_CONFIG_NOSYSTEM" "1")
                          ("GIT_CONFIG_GLOBAL" nil)
                          ("GIT_CONFIG_COUNT" "0")
                          ("GIT_CONFIG_PARAMETERS" ""))
    (uiop:run-program (list "git" "-C" (namestring checkout) "init" "--quiet"))
    (uiop:run-program
     (list "git" "-C" (namestring checkout)
           "-c" "user.name=Autolith Test" "-c" "user.email=test@invalid"
           "-c" "core.hooksPath=" "commit" "--quiet" "--no-gpg-sign"
           "--allow-empty" "-m" "Create source identity fixture")))
  nil)

(-> test-active-image-build-record () null)
(defun test-active-image-build-record ()
  "Test that the active image covers every compiled input of this source tree."
  (let* ((source-root (asdf:system-source-directory :autolith))
         (directories (mapcar (lambda (path)
                                (enough-namestring (uiop:pathname-directory-pathname path) source-root))
                              (directory (merge-pathnames "lodes/*/*.asd" source-root))))
         (record      (active-image-build-record-create source-root))
         (inputs      (mapcar #'first (getf (rest record) :source-files)))
         (manifest    (find-if (lambda (input)
                                (and (equal (pathname-type input) "asd")
                                     (member "lodes" (pathname-directory input) :test #'equal)))
                              inputs))
         (lode-source (find-if (lambda (input)
                                (and (equal (pathname-type input) "lisp")
                                     (member "lodes" (pathname-directory input) :test #'equal)))
                              inputs)))
    (test-assert (active-image-build-record-compatible-p record source-root)
                 "The active-image record matches its exact source and runtime.")
    (test-assert (and
                  (member "autolith.asd" inputs :test #'string=)
                  (member "qlfile.lock" inputs :test #'string=)
                  (member "src/startup/active-image.lisp" inputs :test #'string=)
                  manifest)
                 "Active-image identities cover runtime code and bundled lode metadata.")
    (dolist (registered-directories
              (list (union directories *runtime-source-directories* :test #'equal)
                    (set-difference *runtime-source-directories* directories :test #'equal)))
      (let ((*runtime-source-directories* registered-directories))
        (test-assert (equal record (active-image-build-record-create source-root))
                     "Image identities cover repository lodes before and after preload registration.")))
    (let ((wrong-source (copy-tree record)))
      (setf (second (first (getf (rest wrong-source) :source-files)))
            "0000000000000000000000000000000000000000")
      (test-assert
       (not (active-image-build-record-compatible-p wrong-source source-root))
       "Active-image compatibility rejects a changed source blob."))
    (with-test-configuration (configuration root)
      (declare (ignore configuration))
      (let ((checkout (merge-pathnames "source/" root)))
        (active-image-tests/git-checkout source-root checkout)
        (dolist (input (list "VERSION" manifest lode-source "script/roots.lisp"))
          (let ((record (active-image-build-record-create checkout)))
            (test-assert (active-image-build-record-compatible-p record checkout)
                         "The copied source matches its initial image identity.")
            (with-open-file (stream (merge-pathnames input checkout)
                                    :direction ':output :if-exists ':append)
              (terpri stream))
            (test-assert (not (active-image-build-record-compatible-p record checkout))
                         (format nil "A change to ~A invalidates the saved active image." input))
            (test-assert
             (active-image-build-record-compatible-p
              (active-image-build-record-create checkout) checkout)
             "A fresh image identity accepts the changed source input."))))))
  nil)

(-> test-active-image-saved-temporary-directory () null)
(defun test-active-image-saved-temporary-directory ()
  "Test that a prepared active image ignores the temporary directory of its build."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let ((source-root (merge-pathnames "source/" root))
          (blocker     (merge-pathnames "blocker" root)))
      (active-image-tests/git-checkout (asdf:system-source-directory :autolith) source-root)
      ;; A directory beneath a regular file can never be created.
      (test-write-text blocker "")
      (let ((record                     (active-image-build-record-create source-root))
            (uiop:*temporary-directory* (merge-pathnames "blocker/build/" root))
            (*active-application*       *active-application*))
        (active-image/prepare-saver)
        (test-assert (active-image-build-record-compatible-p record source-root)
                     "the source check uses the temporary directory of the running process"))))
  nil)

(-> test-active-image-keeps-dependencies () null)
(defun test-active-image-keeps-dependencies ()
  "Test that ASDF keeps a preloaded dependency whose FASLs are missing."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let ((cache                       (merge-pathnames "empty-cache/" root))
          (asdf::*immutable-systems*   nil)
          (asdf::*preloaded-systems*   (make-hash-table :test #'equal))
          (asdf::*output-translations* nil))
      (asdf:initialize-output-translations
       `(:output-translations (t ,cache) :ignore-inherited-configuration))
      (active-image/keep-dependencies (asdf:system-source-directory :autolith))
      (asdf:load-system "split-sequence")
      (test-assert (not (uiop:directory-exists-p cache))
                   "a preloaded dependency is not compiled and loaded again")
      (test-assert (not (gethash "autolith" asdf::*immutable-systems*))
                   "Autolith itself stays reloadable")))
  nil)

(-> test-active-image-process-command () null)
(defun test-active-image-process-command ()
  "Test that fresh Autolith processes select an active core or load from source."
  (with-test-configuration (configuration root)
    (let* ((core          (merge-pathnames "active/autolith-active.core" root))
           (configuration (configuration-copy configuration :active-image-core core))
           (source-root   (config :source-root configuration))
           (record        (active-image-build-record-create source-root)))
      (flet ((command ()
               "Return the fresh-process argv for one worker argument."
               (active-image-process-command configuration '("--worker")))
             (install (record)
               "Install an empty core whose manifest names RECORD."
               (ensure-directories-exist core)
               (with-open-file (stream core :direction         ':output
                                            :if-exists         ':supersede
                                            :if-does-not-exist ':create)
                 (write-string "core" stream))
               (snapshot-write (merge-pathnames "manifest.sexp" core)
                               (list :sbcl-generations-image-manifest
                                     :version  (getf (rest record) :version)
                                     :core     (namestring core)
                                     :built-at (get-universal-time)
                                     :record   record))))
        (test-assert (and (member "--script" (command) :test #'string=)
                          (string= "--worker" (first (last (command)))))
                     "without an installed core the process loads from source")
        (install record)
        (test-assert (equal (rest (command))
                            (list "--noinform" "--core" (namestring core)
                                  "--end-runtime-options" (namestring source-root)
                                  "--worker"))
                     "a core whose manifest matches the source boots directly")
        (let ((stale (copy-tree record)))
          (setf (second (first (getf (rest stale) :source-files)))
                "0000000000000000000000000000000000000000")
          (install stale)
          (test-assert (member "--script" (command) :test #'string=)
                       "a core built from other source is never booted"))
        (snapshot-write (merge-pathnames "manifest.sexp" core)
                        '(:sbcl-generations-image-manifest :version 2))
        (test-assert (member "--script" (command) :test #'string=)
                     "an incomplete manifest falls back to source")
        (let ((checkout (merge-pathnames "source/" root)))
          (active-image-tests/git-checkout source-root checkout)
          (install (active-image-build-record-create checkout :runtime-policy ':os-version-independent))
          (let ((configuration (configuration-copy configuration :source-root checkout)))
            (with-test-environment (("AUTOLITH_INSTALLATION_KIND" "nix")
                                    ("AUTOLITH_NIX_SOURCE_ROOT" (namestring checkout)))
              (test-assert
               (equal (rest (active-image-process-command configuration '("--worker")))
                      (list "--noinform" "--script"
                            (namestring (merge-pathnames "bin/autolith-active" checkout))
                            "--worker"))
               "a source checkout loads from source even with Nix provenance variables")))))))
  nil)

(-> test-image-commit-surface-battery () null)
(defun test-image-commit-surface-battery ()
  "Test the replay surface battery passes live and names missing pieces."
  (test-assert (null (image-commit-surface-verify))
               "the live image passes its own surface battery")
  (let ((*image-commit-surface-functions*
          (list (gensym "MISSING-SURFACE-FUNCTION-"))))
    (test-assert
     (handler-case
         (progn
           (image-commit-surface-verify)
           nil)
       (image-commit-error (condition)
         (and (eq (image-commit-error-stage condition) ':surface-battery)
              (search "missing-surface-function"
                      (autolith-error-message condition)))))
     "a missing core definition fails the battery and is named"))
  (let ((*image-commit-surface-classes* (list ':not-a-class-name)))
    (test-assert
     (handler-case
         (progn
           (image-commit-surface-verify)
           nil)
       (image-commit-error (condition)
         (not (null (search "not-a-class-name"
                            (autolith-error-message condition))))))
     "a missing core class fails the battery and is named"))
  nil)

(-> test-image-commit/write-probe-commit (pathname string list) pathname)
(defun test-image-commit/write-probe-commit (script identifier entries)
  "Write ENTRIES as commit IDENTIFIER's SCRIPT beside a manifest naming it."
  (let ((title (format nil "Multiline metadata~%(error \"Executed title.\")")))
    (image-commit-write-script script :identifier identifier :title title :entries entries)
    (image-commit/write-form-atomically
     (merge-pathnames "manifest.sexp" (uiop:pathname-directory-pathname script))
     (image-commit/manifest-form :identifier                     identifier
                                  :title                         title
                                  :source-commit                 nil
                                  :script-pathname               script
                                  :entries                       entries
                                  :consumed-mutation-identifiers nil
                                  :journal-position              0
                                  :created-at                    (get-universal-time)))
    script))

(-> test-image-commit-replay-probe () null)
(defun test-image-commit-replay-probe ()
  "Test clean-process loading and rejection of private replay scripts."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (identifier    (make-identifier))
         (script        (merge-pathnames "probe/reconstruct.lisp" root)))
    (unwind-protect
         (progn
           (test-image-commit/write-probe-commit
            script identifier
            (list
             (list :kind ':definition :id "generic"
                   :target "(defgeneric image-commit-test-operation)"
                   :source "(defgeneric image-commit-test-operation (value))")
             (list :kind   ':definition
                   :id     (format nil "method~%(error \"Executed identifier.\")")
                   :target (format nil "(defmethod image-commit-test-operation nil~%  (integer))")
                   :source "(defmethod image-commit-test-operation ((value integer)) (+ value 7))")
             (list :kind   ':definition
                   :id     "assertion"
                   :target "(defparameter *image-commit-test-result*)"
                   :source "(defparameter *image-commit-test-result*
  (let ((result (image-commit-test-operation 35)))
    (assert (= 42 result))
    result))")))
           (test-assert
            (null (image-commit-replay-probe configuration script identifier))
            "generated replay executes methods without evaluating multiline metadata")
           (platform-delete-directory-tree *platform* (uiop:pathname-directory-pathname script)
                                           :validate t)
           (test-image-commit/write-probe-commit
            script identifier
            (list
             (list :kind ':definition :id "stale" :tracked nil
                   :target "(defun image-commit-replay-probe-output)"
                   :source "(defun image-commit-replay-probe-output (identifier) identifier \"stale\")")))
           (test-assert
            (null (image-commit-replay-probe configuration script identifier))
            "the probe skips a stale definition that startup would skip")
           (delete-file script)
           (with-open-file (stream script
                                   :direction         ':output
                                   :if-exists         ':supersede
                                   :if-does-not-exist ':create
                                   :external-format   ':utf-8)
             (format stream "(in-package #:autolith)~%(error \"Broken replay.\")~%"))
           (test-assert
            (handler-case
                (progn
                  (image-commit-replay-probe configuration script identifier)
                  nil)
              (image-commit-error (condition)
                (and (eq (image-commit-error-stage condition) ':replay-probe)
                     (search "Broken replay."
                             (autolith-error-message condition)))))
            "a rejected replay script carries the probe output in its error")
           (let ((log-pathname
                   (merge-pathnames
                    "replay-probe.log"
                    (uiop:pathname-directory-pathname script))))
             (test-assert
              (and (probe-file log-pathname)
                   (search "Broken replay."
                           (uiop:read-file-string log-pathname)))
              "a rejected replay probe persists its complete output beside the script")))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)
