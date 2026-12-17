(in-package #:autolith)

;;;; -- Lode Git Distribution --

(define-condition lode-git-error (autolith-error)
  ((source
    :initarg       :source
    :initform      nil
    :reader        lode-git-error-source
    :type          t
    :documentation "The git source specification that failed, when known.")
   (operation
    :initarg       :operation
    :reader        lode-git-error-operation
    :type          keyword
    :documentation "The git operation that failed, such as :resolve or :fetch.")
   (detail
    :initarg       :detail
    :initform      nil
    :reader        lode-git-error-detail
    :type          (option string)
    :documentation "The trimmed git diagnostic for this failure, when any."))
  (:documentation "A git source could not be checked, resolved, or fetched.")
  (:report
   (lambda (condition stream)
     (format stream "Lode git ~A failed~@[ for ~S~]: ~A~@[~%Git: ~A~]"
             (lode-git-error-operation condition)
             (lode-git-error-source condition)
             (autolith-error-message condition)
             (lode-git-error-detail condition)))))

(-> lode-git--hex-string-p (t) boolean)
(defun lode-git--hex-string-p (value)
  "Return true when VALUE is a 4 to 64 character hexadecimal string."
  (and (stringp value)
       (<= 4 (length value) 64)
       (every (lambda (character)
                (or (char<= #\0 character #\9)
                    (char<= #\a character #\f)
                    (char<= #\A character #\F)))
              value)))

(-> lode-git--ref-name-p (t) boolean)
(defun lode-git--ref-name-p (value)
  "Return true when VALUE is a nonempty ref name without whitespace or control characters."
  (and (stringp value)
       (plusp (length value))
       (every (lambda (character)
                (and (graphic-char-p character)
                     (not (find character *line-whitespace* :test #'char=))))
              value)))

(-> lode-git-source-check (t) list)
(defun lode-git-source-check (specification)
  "Return SPECIFICATION after validating its git source options.

A git specification keeps the generic source shape and accepts only :ref and
:hash. A ref names a tag, branch, or commit; a hash is a commit prefix."
  (let ((checked (lode-source-spec-check specification)))
    (unless (eq (lode-source-kind checked) ':git)
      (lode--source-spec-error
       "A git source specification must have kind :git, not ~S."
       (lode-source-kind checked)))
    (let ((options (lode-source-options checked)))
      (loop for tail on options by #'(lambda (tail) (rest (rest tail)))
            for key = (first tail)
            do (unless (member key '(:ref :hash) :test #'eq)
                 (lode--source-spec-error
                  "A git source specification does not accept the option ~S." key)))
      (when (member :ref options :test #'eq)
        (let ((ref (getf options :ref)))
          (unless (and (proper-list-p ref) (= (length ref) 2))
            (lode--source-spec-error
             "A git source :ref must be a proper list of a kind and a name, not ~S."
             ref))
          (let ((kind (first ref))
                (name (second ref)))
            (unless (member kind '(:tag :branch :commit) :test #'eq)
              (lode--source-spec-error
               "A git source :ref kind must be :tag, :branch, or :commit, not ~S."
               kind))
            (ecase kind
              ((:tag :branch)
               (unless (lode-git--ref-name-p name)
                 (lode--source-spec-error
                  "A git source ~S name must be a nonempty string without whitespace or control characters, not ~S."
                  kind name)))
              (:commit
               (unless (lode-git--hex-string-p name)
                 (lode--source-spec-error
                  "A git source :commit must be a 4 to 64 character hexadecimal string, not ~S."
                  name)))))))
      (when (member :hash options :test #'eq)
        (unless (lode-git--hex-string-p (getf options :hash))
          (lode--source-spec-error
           "A git source :hash must be a 4 to 64 character hexadecimal string, not ~S."
           (getf options :hash))))
      checked)))

(-> lode-git--run (list &key (:directory (option pathname)) (:operation keyword)) string)
(defun lode-git--run (arguments &key directory operation)
  "Run git with ARGUMENTS from DIRECTORY and return its trimmed standard output.

A process-start failure or a nonzero exit status signals LODE-GIT-ERROR carrying
OPERATION. The trimmed standard error becomes the condition detail."
  (multiple-value-bind (output error-output status)
      (handler-case
          (apply #'uiop:run-program
                 (cons "git" arguments)
                 :output              :string
                 :error-output        :string
                 :ignore-error-status t
                 :environment         (git-process-environment :overrides (list "GIT_TERMINAL_PROMPT=0"))
                 (when directory (list :directory directory)))
        (error (condition)
          (error 'lode-git-error
                 :message   (format nil "git ~{~A~^ ~} could not run: ~A"
                                    arguments condition)
                 :operation operation
                 :detail    (princ-to-string condition))))
    (let ((stdout (string-trim *line-whitespace* output))
          (stderr (string-trim *line-whitespace* error-output)))
      (unless (eql status 0)
        (error 'lode-git-error
               :message   (format nil "git ~{~A~^ ~} exited with status ~A."
                                  arguments status)
               :operation operation
               :detail    stderr))
      stdout)))

(-> lode-git--refspec (list) (values string string))
(defun lode-git--refspec (specification)
  "Return the fetch refspec and rev-parse target naming SPECIFICATION's commit.

Tags and branches fetch their remote ref into a private local ref, so a ref
that moves during the fetch cannot be confused with the tip that was resolved.
A commit or hash fetch names the commit itself and resolves FETCH_HEAD."
  (let* ((checked (lode-git-source-check specification))
         (options (lode-source-options checked))
         (ref     (and (member :ref options :test #'eq)
                       (getf options :ref))))
    (cond
      ((null ref)
       (values (or (getf options :hash) "HEAD")
               "FETCH_HEAD^{commit}"))
      ((eq (first ref) ':commit)
       (values (second ref)
               "FETCH_HEAD^{commit}"))
      (t
       (values (format nil "+refs/~A/~A:refs/lodes/resolved"
                       (if (eq (first ref) ':tag) "tags" "heads")
                       (second ref))
               "refs/lodes/resolved^{commit}")))))

(-> lode-git-resolve (list) lode-identity)
(defun lode-git-resolve (specification)
  "Resolve SPECIFICATION to the exact git commit it names.

Resolution fetches only the requested ref or commit into a private bare
repository that is deleted on every exit."
  (let* ((checked  (lode-git-source-check specification))
         (options  (lode-source-options checked))
         (location (lode-source-location checked))
         (pin      (and (member :hash options :test #'eq)
                        (getf options :hash))))
    (multiple-value-bind (refspec target)
        (lode-git--refspec checked)
      (let ((directory (platform-make-temporary-directory
                        *platform* (uiop:temporary-directory) "autolith-lode-git-")))
        (unwind-protect
             (let* ((path   (uiop:native-namestring directory))
                    (commit (progn
                              (lode-git--run (list "init" "--quiet" "--bare" path)
                                             :operation ':resolve)
                              (lode-git--run (list "-C" path "remote" "add" "origin" location)
                                             :operation ':resolve)
                              (lode-git--run (list "-C" path "fetch" "--quiet" "--depth" "1"
                                                   "origin" refspec)
                                             :operation ':resolve)
                              (lode-git--run (list "-C" path "rev-parse" "--verify" target)
                                             :operation ':resolve))))
               (when (and pin
                          (not (and (<= (length pin) (length commit))
                                    (string-equal pin commit :end2 (length pin)))))
                 (error 'lode-git-error
                        :message   (format nil "The commit ~A resolved from ~A does not start with the pinned commit ~A."
                                           commit location pin)
                        :source    checked
                        :operation ':resolve))
               (make-instance 'lode-identity :source location :commit commit))
          (platform-delete-directory-tree *platform* directory
                                          :validate          t
                                          :if-does-not-exist ':ignore))))))

(-> lode-git--populate-checkout (pathname list lode-identity) null)
(defun lode-git--populate-checkout (directory specification identity)
  "Fetch IDENTITY from SPECIFICATION into DIRECTORY and verify the checked-out commit.

DIRECTORY is left as plain files without its git metadata."
  (let* ((path     (uiop:native-namestring directory))
         (location (lode-source-location specification))
         (commit   (lode-identity-commit identity)))
    (multiple-value-bind (refspec)
        (lode-git--refspec specification)
      (lode-git--run (list "init" "--quiet" path)
                     :operation ':fetch)
      (lode-git--run (list "-C" path "remote" "add" "origin" location)
                     :operation ':fetch)
      (lode-git--run (list "-C" path "fetch" "--quiet" "--depth" "1" "origin" refspec)
                     :operation ':fetch)
      (lode-git--run (list "-C" path "checkout" "--quiet" "--detach" commit)
                     :operation ':fetch)
      (let ((head (lode-git--run (list "-C" path "rev-parse" "HEAD")
                                 :operation ':fetch)))
        (unless (string-equal head commit)
          (error 'lode-git-error
                 :message   (format nil "The checkout of ~A resolved to ~A, not ~A."
                                    location head commit)
                 :source    specification
                 :operation ':fetch))))
    (platform-delete-directory-tree *platform* (merge-pathnames ".git/" directory)
                                    :validate          t
                                    :if-does-not-exist ':ignore))
  nil)

(-> lode-git--materialize-checkout (configuration list lode-identity) lode-checkout)
(defun lode-git--materialize-checkout (configuration specification identity)
  "Fetch IDENTITY from SPECIFICATION into a new checkout and publish it.

Publication renames a fully prepared staging directory into place. A checkout
published concurrently at the same target is reused."
  (let* ((checkout-root (lode-store-checkout-root configuration))
         (target        (uiop:ensure-directory-pathname
                         (lode-store-checkout-directory configuration identity)))
         (commit        (lode-identity-commit identity)))
    (ensure-directories-exist checkout-root)
    (let ((staging (platform-make-temporary-directory
                    *platform* checkout-root "autolith-lode-checkout-")))
      (unwind-protect
           (progn
             (lode-git--populate-checkout staging specification identity)
             (lode-store-write-checkout-marker staging specification commit)
             (handler-case
                 (rename-file staging target)
               (file-error (condition)
                 (unless (uiop:directory-exists-p target)
                   (error 'lode-git-error
                          :message   (format nil "The checkout could not be published at ~A: ~A"
                                             target condition)
                          :source    specification
                          :operation ':fetch))))
             (or (lode-store-read-checkout configuration identity specification)
                 (error 'lode-git-error
                        :message   (format nil "The published checkout at ~A cannot be read."
                                           target)
                        :source    specification
                        :operation ':fetch)))
        (platform-delete-directory-tree *platform* staging
                                        :validate          t
                                        :if-does-not-exist ':ignore)))))

(-> lode-fetch (configuration list) lode-checkout)
(defun lode-fetch (configuration specification)
  "Return CONFIGURATION's checkout of the git source SPECIFICATION, creating it when absent.

The checkout is keyed by the resolved commit. A source whose ref moved gets a
new directory, and a checkout published by another process is reused."
  (let* ((checked  (lode-git-source-check specification))
         (identity (lode-git-resolve checked))
         (existing (lode-store-read-checkout configuration identity checked)))
    (or existing
        (lode-git--materialize-checkout configuration checked identity))))


;;;; -- Git Fetcher --

(define-lode-fetcher :git
  (:check (specification)
    (lode-git-source-check specification))
  (:versions (specification)
    (let* ((checked  (lode-git-source-check specification))
           (identity (lode-git-resolve checked)))
      (list (cons nil (lode-identity-commit identity)))))
  (:fetch (specification revision &key configuration)
    (unless configuration
      (error 'lode-git-error
             :message   "A :git source needs a configuration to materialize a checkout."
             :source    specification
             :operation ':fetch))
    (let* ((checked  (lode-git-source-check specification))
           (checkout (lode-fetch configuration checked))
           (identity (lode-checkout-identity checkout))
           (commit   (lode-identity-commit identity)))
      (unless (string-equal commit revision)
        (error 'lode-git-error
               :message   (format nil "The source ~A resolved to ~A, not the requested revision ~A."
                                  (lode-source-location checked) commit revision)
               :source    checked
               :operation ':fetch))
      (make-instance 'lode-source-record
                     :kind     ':git
                     :location (lode-source-location checked)
                     :pathname (lode-checkout-directory checkout)
                     :digest   commit
                     :live-p   nil))))
