(in-package #:autolith)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (fboundp 'recovery-context-create)
    (load (merge-pathnames "recovery/runtime.lisp"
                           (asdf:system-source-directory :autolith)))))

;;;; -- Recovery Runtime Tests --

(-> recovery-tests--write-form (pathname t) pathname)
(defun recovery-tests--write-form (pathname form)
  "Write one readable FORM to PATHNAME and return PATHNAME."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname
                          :direction         ':output
                          :if-exists         ':supersede
                          :if-does-not-exist ':create
                          :external-format   ':utf-8)
    (let ((*print-readably* t))
      (prin1 form stream)
      (terpri stream)
      (finish-output stream)))
  pathname)

(-> recovery-tests--context (pathname) recovery-context)
(defun recovery-tests--context (root)
  "Return a recovery context isolated below test ROOT."
  (make-instance
   'recovery-context
   :source-root   (asdf:system-source-directory :autolith)
   :worktree-root (merge-pathnames "data/autolith/recovery-worktrees/" root)))

(-> recovery-tests--restore-environment (string (or null string)) null)
(defun recovery-tests--restore-environment (name previous)
  "Restore environment variable NAME to PREVIOUS."
  (if previous
      (platform-setenv name previous)
      (platform-unsetenv name))
  nil)

(-> test-recovery-xdg-directories () null)
(defun test-recovery-xdg-directories ()
  "Test recovery ignores empty and relative XDG directory values."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (source-root   (asdf:system-source-directory :autolith))
         (saved-data    (uiop:getenv "XDG_DATA_HOME")))
    (unwind-protect
         (progn
           (dolist (invalid '("" "relative/xdg-home"))
             (platform-setenv "XDG_DATA_HOME" invalid)
             (let ((context   (recovery-context-create source-root))
                   (data-root (platform-application-root *platform* ':data)))
               (test-assert
                (equal (recovery-context-worktree-root context)
                       (merge-pathnames "recovery-worktrees/" data-root))
                "recovery worktrees use the default data home")))
           (let ((data-home (merge-pathnames "xdg-data/" root)))
             (platform-setenv "XDG_DATA_HOME" (namestring data-home))
             (let ((context (recovery-context-create source-root)))
               (test-assert
                (equal (recovery-context-worktree-root context)
                       (merge-pathnames "autolith/recovery-worktrees/" data-home))
                "recovery accepts an absolute XDG data home"))))
      (recovery-tests--restore-environment "XDG_DATA_HOME" saved-data)
      (platform-delete-directory-tree *platform* root
                                      :validate          t
                                      :if-does-not-exist ':ignore)))
  nil)

(-> recovery-tests--write-executable (pathname string) pathname)
(defun recovery-tests--write-executable (pathname content)
  "Write executable CONTENT to PATHNAME and return PATHNAME."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname
                          :direction         ':output
                          :if-exists         ':supersede
                          :if-does-not-exist ':create
                          :external-format   ':utf-8)
    (write-string content stream)
    (finish-output stream))
  (uiop:run-program (list "chmod" "755" (namestring pathname))
                    :output       nil
                    :error-output nil)
  pathname)

(-> test-recovery-conversation-identifiers () null)
(defun test-recovery-conversation-identifiers ()
  "Test recovery-side display normalization and one-shot handoff removal."
  (dolist (pair '(("K-8vQ2mp" "K8vQ2mp")
                  ("K8vQ2mp" "K8vQ2mp")
                  ("K-8vQ2m0" "K-8vQ2m0")
                  ("/agent" "/agent")))
    (test-assert (string= (recovery-conversation-identifier-normalize-display (first pair))
                          (second pair))
                 "recovery normalizes only canonical display syntax"))
  (let ((arguments (list "--immutable" "--world-startup" "/state/consumed.sexp"
                         "open" "K-8vQ2mp")))
    (test-assert (equal (recovery-normalize-forwarded-arguments arguments)
                        (list "--immutable" "open" "K8vQ2mp"))
                 "recovery normalizes the channel ID and removes the consumed handoff")
    (test-assert (equal arguments
                        (list "--immutable" "--world-startup" "/state/consumed.sexp"
                              "open" "K-8vQ2mp"))
                 "recovery does not mutate forwarded arguments"))
  nil)

(-> test-recovery-status-boundary () null)
(defun test-recovery-status-boundary ()
  "Test the stable launcher terminates on status 64."
  (with-test-fixture (':posix-shell "the stable launcher preserving status 64")
    (recovery-tests--launcher-status-boundary))
  nil)

(-> recovery-tests--launcher-status-boundary () null)
(defun recovery-tests--launcher-status-boundary ()
  "Run the stable launcher over a fake SBCL that exits with status 64."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (source-root   (asdf:system-source-directory :autolith))
         (fake-sbcl     (merge-pathnames "bin/fake-sbcl" root))
         (log           (merge-pathnames "calls.log" root))
         (data-home     (merge-pathnames "data/" root))
         (state-home    (merge-pathnames "state/" root)))
    (unwind-protect
         (progn
           (recovery-tests--write-executable
            fake-sbcl
            (format nil "#!/bin/sh
set -eu
~Aprintf 'call\\n' >> \"$AUTOLITH_TEST_LOG\"
exit 64
"
                    (test-fake-sbcl-version)))
           (multiple-value-bind (output error-output status)
               (uiop:run-program
                (list "env"
                      (format nil "AUTOLITH_SBCL=~A"
                              (namestring fake-sbcl))
                      (format nil "AUTOLITH_TEST_LOG=~A"
                              (namestring log))
                      (format nil "XDG_DATA_HOME=~A"
                              (namestring data-home))
                      (format nil "XDG_STATE_HOME=~A"
                              (namestring state-home))
                      (namestring (merge-pathnames "bin/autolith" source-root))
                      "--from-source")
                :ignore-error-status t
                :output              nil
                :error-output        nil)
             (declare (ignore output error-output))
             (test-assert (= status 64)
                          "the stable launcher preserves active status 64"))
           (test-assert
            (= (count #\Newline (uiop:read-file-string log)) 1)
            "the stable launcher does not enter recovery for active status 64"))
      (platform-delete-directory-tree *platform* root
                                      :validate          t
                                      :if-does-not-exist ':ignore)))
  nil)

(-> test-recovery-source-failure-reporting () null)
(defun test-recovery-source-failure-reporting ()
  "Test clean-source recovery reports and preserves its child status."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let ((context (recovery-tests--context root))
          (status  70))
      (test-call-with-function-replacements
       (list (list 'recovery-boot-source
                   (lambda (active-context arguments)
                     (declare (ignore active-context arguments))
                     status)))
       (lambda ()
         (let ((output (with-output-to-string (stream)
                         (let ((*error-output* stream))
                           (test-assert (= 70 (recovery-boot-source-with-report context nil))
                                        "source failure preserves its status")))))
           (test-assert (search "status 70" output) "source failure is reported"))
         (setf status 0)
         (test-assert (zerop (recovery-boot-source-with-report context nil))
                      "successful source recovery preserves its status")))))
  nil)

(-> recovery-tests--jj-source-checkout (pathname) null)
(defun recovery-tests--jj-source-checkout (root)
  "Exercise an unexported committed parent from a dirty non-colocated workspace."
  (let* ((source     (merge-pathnames "jj-source/" root))
         (worktrees  (merge-pathnames "jj-checkouts/" root))
         (marker     (merge-pathnames "fixture.txt" source))
         (executable (merge-pathnames "fixture.sh" source))
         (link       (merge-pathnames "fixture-link" source))
         (context    (make-instance 'recovery-context
                                   :source-root source :worktree-root worktrees)))
    (uiop:run-program (list "jj" "git" "init" "--no-colocate" (namestring source))
                      :output ':string :error-output ':string)
    (recovery-tests--write-form marker :committed)
    (recovery-tests--write-form executable :executable)
    (with-test-fixture (':file-modes "jj checkout executable modes")
      (test-fixture-set-file-mode *platform* executable #o755))
    (with-test-fixture (':symbolic-links "jj checkout symbolic links")
      (test-fixture-make-symbolic-link *platform* "fixture.txt" (namestring link)))
    (recovery-jj-output source '("new" "-m" "dirty recovery fixture"))
    (let* ((commit    (recovery-source-commit context))
           (operation (recovery-jj-output source '("--ignore-working-copy" "op" "log"
                                                   "--no-graph" "--limit" "1" "-T" "id"))))
      ;; Leave this edit unsnapshotted: recovery must not update the source repo.
      (recovery-tests--write-form marker :dirty)
      (test-assert (not (probe-file (merge-pathnames ".git/" source)))
                   "fixture has jj metadata without a Git worktree")
      (let* ((checkout       (recovery-source-checkout context commit "fixture"))
             (private-marker (merge-pathnames "fixture.txt" checkout)))
        (test-assert (recovery-source-checkout-valid-p checkout commit)
                     "unexported parent yields a validated isolated checkout")
        (test-assert (eq :committed (uiop:read-file-form private-marker))
                     "source fallback excludes uncommitted workspace edits")
        (with-test-fixture (':file-modes "jj checkout executable modes")
          (test-assert (logtest #o111 (test-fixture-file-mode
                                       *platform* (merge-pathnames "fixture.sh" checkout)))
                       "isolated checkout preserves executable modes"))
        (with-test-fixture (':symbolic-links "jj checkout symbolic links")
          (let ((private-link (merge-pathnames "fixture-link" checkout)))
            (test-assert
             (and (eq (platform-file-status-kind (platform-path-status *platform* private-link))
                      ':symbolic-link)
                  (equal (platform-truename *platform* private-link)
                         (platform-truename *platform* private-marker)))
             "isolated checkout preserves relative symbolic links")))
        (test-assert (equal checkout (recovery-source-checkout context commit "fixture"))
                     "validated checkout can be reused")
        (recovery-tests--write-form private-marker :tampered)
        (test-assert (not (recovery-source-checkout-valid-p checkout commit))
                     "checkout validation rejects edited committed files")
        (recovery-source-checkout context commit "fixture")
        (test-assert (eq :committed (uiop:read-file-form private-marker))
                     "recovery replaces a tampered private checkout"))
      (test-assert (and (eq :dirty (uiop:read-file-form marker))
                        (string= commit (recovery-source-commit context))
                        (string= operation
                                 (recovery-jj-output
                                  source '("--ignore-working-copy" "op" "log"
                                           "--no-graph" "--limit" "1" "-T" "id"))))
                   "recovery leaves source edits, committed parent and operation untouched")))
  nil)

(-> test-recovery-jj-source-checkout () null)
(defun test-recovery-jj-source-checkout ()
  "Test that recovery checks out the committed parent of a jj workspace."
  (when (recovery-jj-p (asdf:system-source-directory :autolith))
    (with-test-configuration (configuration root)
      (declare (ignore configuration))
      (let ((*error-output* (make-broadcast-stream)))
        (recovery-tests--jj-source-checkout root))))
  nil)

(-> test-recovery-pristine-source-boot () null)
(defun test-recovery-pristine-source-boot ()
  "Test that recovery boots committed source as a pristine session."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let ((context          (recovery-tests--context root))
          (source-arguments :unset)
          (*error-output*   (make-broadcast-stream)))
      (test-call-with-function-replacements
       (list (list 'recovery-context-create
                   (lambda (source-root)
                     (declare (ignore source-root))
                     context))
             (list 'recovery-boot-source-with-report
                   (lambda (active-context arguments)
                     (declare (ignore active-context))
                     (setf source-arguments arguments)
                     0)))
       (lambda ()
         (test-assert (= (recovery-run (list (namestring root) "--")) 0)
                      "recovery reaches the source boundary")
         (test-assert (equal source-arguments '("--pristine"))
                      "recovery boots pristine source")))))
  nil)

(-> test-recovery-object-store-copy () null)
(defun test-recovery-object-store-copy ()
  "Copy nested object bytes independently while retaining existing objects."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let* ((source      (merge-pathnames "source-objects/" root))
           (destination (merge-pathnames "private-objects/" root))
           (object-name "ab/0123456789abcdef")
           (pack-name   "pack/existing.pack")
           (bytes       #(0 255 13 10 128 1)))
      (labels ((write-octets (file octets &optional (if-exists ':supersede))
                 (ensure-directories-exist file)
                 (with-open-file (stream file :direction    ':output
                                              :element-type '(unsigned-byte 8)
                                              :if-exists    if-exists)
                   (write-sequence octets stream)))

               (read-octets (file)
                 (with-open-file (stream file :element-type '(unsigned-byte 8))
                   (let ((octets (make-array (file-length stream)
                                             :element-type '(unsigned-byte 8))))
                     (read-sequence octets stream)
                     octets))))
        (write-octets (merge-pathnames object-name source) bytes)
        (write-octets (merge-pathnames pack-name source) #(4 5 6))
        (write-octets (merge-pathnames pack-name destination) #(7 8 9))
        (ensure-directories-exist (merge-pathnames "empty/" source))
        (recovery--copy-object-store source destination)
        (test-assert (equalp bytes (read-octets (merge-pathnames object-name destination)))
                     "Nested objects retain every byte.")
        (test-assert (equalp #(7 8 9) (read-octets (merge-pathnames pack-name destination)))
                     "Existing destination objects are retained.")
        (test-assert (uiop:directory-exists-p (merge-pathnames "empty/" destination))
                     "Empty object-store directories are copied.")
        (write-octets (merge-pathnames object-name source) #(42) ':overwrite)
        (test-assert (equalp bytes (read-octets (merge-pathnames object-name destination)))
                     "Changes to source objects cannot alter the private copy."))))
  nil)
