(in-package #:cl-user)

(require :asdf)

(defvar *backfill-library-mode* nil
  "Bind true when loading the backfill functions without running the command.")

(defparameter *backfill-source-root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname *load-truename*))
  "The source root containing the release notes.")

(defparameter *backfill-repository* "lambda-symbolics/autolith"
  "The GitHub repository whose tags and releases are inspected.")

(define-condition backfill-error (error)
  ((message :initarg :message :reader backfill-error-message
            :documentation "The reason that backfill could not continue."))
  (:documentation "A release backfill failure.")
  (:report (lambda (condition stream)
             (write-string (backfill-error-message condition) stream))))

(defun backfill--fail (control &rest arguments)
  "Signal a backfill failure formatted from CONTROL and ARGUMENTS."
  (error 'backfill-error :message (apply #'format nil control arguments)))

(defun backfill--command (arguments)
  "Run gh with ARGUMENTS without a shell and return its standard output."
  (uiop:run-program (cons "gh" arguments) :output ':string :error-output t
                                         :force-shell nil))

(defun backfill--names (command endpoint field)
  "Query all pages of ENDPOINT through COMMAND and return their FIELD values."
  (let* ((filter (format nil
                         "if type == \"array\" and all(.[]; (.~A | type) == \"string\" and (.~A | length > 0)) then .[].~A else error(\"Invalid inventory response\") end"
                         field field field))
         (output (funcall command
                          (list "api" "--hostname" "github.com" "--paginate"
                                endpoint "--jq" filter)))
         (names  (remove "" (mapcar (lambda (line) (string-right-trim '(#\Return) line))
                                    (uiop:split-string output :separator '(#\Newline)))
                         :test #'string=)))
    (unless names
      (backfill--fail "The GitHub inventory was empty: ~A" endpoint))
    names))

(defun backfill--check-permission (command)
  "Require repository write access so COMMAND can see draft releases."
  (let ((result (funcall command
                         (list "api" "--hostname" "github.com"
                               (format nil "repos/~A" *backfill-repository*)
                               "--jq"
                               "if .permissions.push == true or .permissions.admin == true then \"ok\" else error(\"Repository write permission is required for draft visibility\") end"))))
    (unless (string= (string-trim '(#\Newline #\Return) result) "ok")
      (backfill--fail "Could not verify repository write permission."))))

(defun backfill-run (arguments &key (root *backfill-source-root*) (command #'backfill--command)
                                     (notes nil notes-supplied-p))
  "Preview or create releases for NOTES under ROOT through COMMAND.

ARGUMENTS may be empty or contain only --apply. COMMAND accepts one list of gh
arguments and returns its output, or signals an error. When NOTES is supplied,
it replaces the discovered release notes. Return the candidate tag names."
  (let ((apply-p (cond ((null arguments)
                        nil)
                       ((equal arguments '("--apply"))
                        t)
                       (t
                        (backfill--fail "Usage: ./bin/autolith-runtime --script .github/backfill-releases.lisp [--apply]")))))
    (let ((notes-directory (merge-pathnames "docs/releases/" root)))
      (unless (probe-file notes-directory)
        (backfill--fail "Release notes directory is missing: ~A" notes-directory))
      (backfill--check-permission command)
      (let* ((repository (format nil "repos/~A" *backfill-repository*))
             (releases   (backfill--names command (format nil "~A/releases?per_page=100" repository)
                                          "tag_name"))
             (tags       (backfill--names command (format nil "~A/tags?per_page=100" repository)
                                          "name"))
             (notes      (sort (copy-list (if notes-supplied-p
                                              notes
                                              (uiop:directory-files notes-directory "v*.md")))
                               #'string< :key #'namestring))
             (candidates (remove-if-not (lambda (path)
                                          (let ((tag (pathname-name path)))
                                            (and (member tag tags :test #'string=)
                                                 (not (member tag releases :test #'string=)))))
                                        notes)))
        (format t "~D missing releases.~%" (length candidates))
        (dolist (path candidates)
          (let ((tag (pathname-name path)))
            (if apply-p
                (progn
                  (funcall command
                           (list "release" "create" tag "--repo"
                                 (format nil "github.com/~A" *backfill-repository*)
                                 "--verify-tag" "--latest=false" "--notes-file" (namestring path)
                                 "--title" (format nil "Autolith ~A" (subseq tag 1))))
                  (format t "Created GitHub release ~A.~%" tag))
                (format t "Would create GitHub release ~A from ~A.~%" tag path))))
        (mapcar #'pathname-name candidates)))))

(unless *backfill-library-mode*
  (handler-case
      (backfill-run (uiop:command-line-arguments))
    (error (condition)
      (format *error-output* "Backfill failed: ~A~%" condition)
      (uiop:quit 1))))
