(in-package #:autolith)

;;;; -- Lode Git Tests --

(-> lode-git-tests--run (list &key (:directory (option pathname))) string)
(defun lode-git-tests--run (arguments &key directory)
  "Run git with ARGUMENTS, assert success, and return its combined trimmed output."
  (let* ((process (sb-ext:run-program "git" arguments
                                      :search      t
                                      :wait        t
                                      :directory   directory
                                      :environment (git-process-environment)
                                      :output      :stream
                                      :error       :output))
         (stream  (sb-ext:process-output process))
         (output  (with-output-to-string (text)
                    (loop for line = (read-line stream nil nil)
                          while line
                          do (write-string line text)
                             (terpri text)))))
    (close stream)
    (let ((status (sb-ext:process-exit-code process)))
      (test-assert (eql status 0)
                   (format nil "git ~{~A~^ ~} succeeded: ~A" arguments output))
      (string-trim *line-whitespace* output))))

(-> lode-git-tests--write-file (pathname string) null)
(defun lode-git-tests--write-file (pathname content)
  "Write CONTENT to PATHNAME and return NIL."
  (with-open-file (stream pathname
                          :direction         :output
                          :if-exists         :supersede
                          :if-does-not-exist :create)
    (write-string content stream))
  nil)

(-> lode-git-tests--make-repository (pathname) list)
(defun lode-git-tests--make-repository (root)
  "Create the git fixture at ROOT and return its main, feature, and tag commits."
  (let ((directory (uiop:ensure-directory-pathname root)))
    (ensure-directories-exist directory)
    (lode-git-tests--run (list "init" "--quiet" "--initial-branch=main")
                         :directory directory)
    (lode-git-tests--run (list "config" "user.name" "Lode Tests")
                         :directory directory)
    (lode-git-tests--run (list "config" "user.email" "lode-tests@example.invalid")
                         :directory directory)
    (lode-git-tests--run (list "config" "commit.gpgsign" "false")
                         :directory directory)
    (lode-git-tests--run (list "config" "tag.gpgsign" "false")
                         :directory directory)
    (lode-git-tests--write-file (merge-pathnames "demo.lisp" directory)
                                "(defpackage #:lode-demo (:use #:cl))\n")
    (lode-git-tests--write-file (merge-pathnames "demo.asd" directory)
                                "(defsystem \"lode-demo\")\n")
    (lode-git-tests--run (list "add" "demo.lisp" "demo.asd")
                         :directory directory)
    (lode-git-tests--run (list "commit" "--quiet" "-m" "Initial lode")
                         :directory directory)
    (lode-git-tests--run (list "branch" "feature")
                         :directory directory)
    (lode-git-tests--run (list "checkout" "--quiet" "feature")
                         :directory directory)
    (lode-git-tests--write-file (merge-pathnames "feature.lisp" directory)
                                "(defparameter *lode-feature* t)\n")
    (lode-git-tests--run (list "add" "feature.lisp")
                         :directory directory)
    (lode-git-tests--run (list "commit" "--quiet" "-m" "Add feature")
                         :directory directory)
    (lode-git-tests--run (list "checkout" "--quiet" "main")
                         :directory directory)
    (lode-git-tests--run (list "tag" "-a" "v1.0" "-m" "Version 1.0" "main")
                         :directory directory)
    (list :main    (lode-git-tests--run (list "rev-parse" "main")
                                        :directory directory)
          :feature (lode-git-tests--run (list "rev-parse" "feature")
                                        :directory directory)
          :tag     (lode-git-tests--run (list "rev-parse" "v1.0^{commit}")
                                        :directory directory))))

(-> test-lode-git-process-environment () null)
(defun test-lode-git-process-environment ()
  "Test that lode git children use the SSH agent and cannot prompt."
  (with-test-environment (("SSH_AUTH_SOCK" "/tmp/autolith-test-agent.sock"))
    (test-assert (member "SSH_AUTH_SOCK=/tmp/autolith-test-agent.sock"
                         (git-process-environment)
                         :test #'equal)
                 "git commands inherit SSH_AUTH_SOCK"))
  (let ((environment nil))
    (test-call-with-function-replacements
     (list (list 'uiop:run-program
                 (lambda (&rest arguments)
                   (destructuring-bind (program &rest options) arguments
                     (declare (ignore program))
                     (setf environment (getf options :environment)))
                   (values "ok" "" 0))))
     (lambda ()
       (lode-git--run (list "version") :operation :resolve)))
    (test-assert (member "GIT_TERMINAL_PROMPT=0" environment :test #'equal)
                 "lode git commands disable terminal prompts"))
  nil)

(-> test-lode-git-source-validation () null)
(defun test-lode-git-source-validation ()
  "Test git source specification validation."
  (dolist (specification (list '(:git "loc" :ref (:tag "v1") :hash "abcdef12")
                               '(:git "loc" :ref (:branch "main"))
                               '(:git "loc" :ref (:commit "0123456789abcdef"))
                               '(:git "loc" :hash "abcdef12")
                               '(:git "loc")))
    (test-assert (equal specification (lode-git-source-check specification))
                 "a valid git source specification is returned unchanged"))
  (dolist (specification (list '(:git "loc" :bogus "x")
                               '(:http "loc")
                               '(:git "loc" :ref (:bogus "x"))
                               '(:git "loc" :ref (:tag 42))
                               '(:git "loc" :hash "ab")
                               '(:git "loc" :hash "zzzz")
                               '(:git "loc" :ref (:tag "bad name"))))
    (test-assert
     (handler-case
         (progn (lode-git-source-check specification) nil)
       (lode-declaration-error (condition)
         (eq (lode-declaration-error-field condition) ':source)))
     (format nil "an invalid git source specification is rejected: ~S" specification)))
  nil)

(-> test-lode-git-resolve-refs () null)
(defun test-lode-git-resolve-refs ()
  "Test resolving tags, branches, commits, and hash pins through git."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let* ((repository (merge-pathnames "repository/" root))
           (refs       (lode-git-tests--make-repository repository))
           (location   (uiop:native-namestring
                        (uiop:ensure-directory-pathname repository)))
           (main       (getf refs :main))
           (feature    (getf refs :feature))
           (tag        (getf refs :tag)))
      (flet ((resolve (specification)
               "Return the commit SPECIFICATION resolves to."
               (lode-identity-commit (lode-git-resolve specification))))
        (test-assert (equal (resolve (list :git  location
                                           :ref  (list :tag "v1.0")
                                           :hash tag))
                            tag)
                     "a tag resolves to its commit and accepts a matching hash pin")
        (test-assert (equal (resolve (list :git location
                                           :ref (list :branch "feature")))
                            feature)
                     "a branch resolves to its tip")
        (test-assert (equal (resolve (list :git location
                                           :ref (list :commit main)))
                            main)
                     "an explicit commit resolves to itself")
        (test-assert (equal (resolve (list :git location :hash main))
                            main)
                     "a hash-only source resolves to its commit")
        (test-assert
         (handler-case
             (progn (resolve (list :git  location
                                   :ref  (list :tag "v1.0")
                                   :hash "abcd1234"))
                    nil)
           (lode-git-error (condition)
             (eq (lode-git-error-operation condition) ':resolve)))
         "a wrong hash pin fails resolution")
        (test-assert
         (handler-case
             (progn (resolve (list :git location
                                   :ref (list :branch "missing")))
                    nil)
           (lode-git-error (condition)
             (eq (lode-git-error-operation condition) ':resolve)))
         "a missing branch fails resolution")))
    nil))

(-> test-lode-git-fetch-and-store () null)
(defun test-lode-git-fetch-and-store ()
  "Test fetching, publishing, reusing, and rejecting a lode checkout."
  (with-test-configuration (configuration root)
    (let* ((repository    (merge-pathnames "repository/" root))
           (refs          (lode-git-tests--make-repository repository))
           (location      (uiop:native-namestring
                            (uiop:ensure-directory-pathname repository)))
           (tag           (getf refs :tag))
           (specification (list :git location :ref (list :tag "v1.0")))
           (checkout      (lode-fetch configuration specification))
           (identity      (lode-checkout-identity checkout))
           (directory     (lode-checkout-directory checkout)))
      (test-assert (typep checkout 'lode-checkout)
                   "fetching a git source returns a lode checkout")
      (test-assert (equal (namestring directory)
                          (namestring (lode-store-checkout-directory
                                       configuration identity)))
                   "the checkout lands at the store directory for its identity")
      (test-assert (string= (lode-identity-commit identity) tag)
                   "the checkout revision is the resolved tag commit")
      (test-assert (equal (lode-checkout-source checkout) specification)
                   "the checkout keeps its detached source specification")
      (test-assert (uiop:file-exists-p (merge-pathnames "demo.lisp" directory))
                   "the checkout contains the fixture file")
      (test-assert (not (uiop:directory-exists-p (merge-pathnames ".git/" directory)))
                   "the checkout no longer carries git metadata")
      (test-assert (uiop:file-exists-p (lode-store-checkout-marker-path directory))
                   "the checkout carries a marker")
      (test-call-with-function-replacements
       (list (list 'lode-git-resolve
                   (lambda (value)
                     (declare (ignore value))
                     identity))
             (list 'lode-git--run
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     (error "a materialized checkout must not run git"))))
       (lambda ()
         (let ((reused (lode-fetch configuration specification)))
           (test-assert (equal (namestring (lode-checkout-directory reused))
                               (namestring directory))
                        "an existing checkout is reused without git work"))))
      (lode-git-tests--write-file (lode-store-checkout-marker-path directory)
                                  "(not a lode checkout)\n")
      (test-assert
       (handler-case
           (progn (lode-store-read-checkout configuration identity specification)
                  nil)
         (lode-checkout-error (condition)
           (eq (lode-checkout-error-operation condition) ':read)))
       "a corrupt checkout marker is rejected"))
    nil)
  (with-test-configuration (configuration root)
    (let* ((repository    (merge-pathnames "repository/" root))
           (location      (uiop:native-namestring
                            (uiop:ensure-directory-pathname repository)))
           (specification (list :git location :ref (list :branch "missing"))))
      (lode-git-tests--make-repository repository)
      (test-assert
       (handler-case
           (progn (lode-fetch configuration specification) nil)
         (lode-git-error (condition)
           (eq (lode-git-error-operation condition) ':resolve)))
       "a missing branch fails the fetch")
      (let ((checkout-root (lode-store-checkout-root configuration)))
        (test-assert (or (not (uiop:directory-exists-p checkout-root))
                         (null (uiop:subdirectories checkout-root)))
                     "a failed fetch leaves no checkout or staging directory"))))
  nil)
