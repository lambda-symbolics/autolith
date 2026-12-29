(in-package #:autolith)

;;;; -- Private Image Startup Migration --

;; Run before private replay. Remove this migration in 0.90.0.

(-> convert-image--legacy-manifest (configuration string (option string)) list)
(defun convert-image--legacy-manifest (configuration identifier history-commit)
  "Read the selected legacy manifest without loading its reconstruction script."
  (if history-commit
      (let ((revision (format nil "~A^{commit}" history-commit)))
        (unless (string= history-commit
                         (string-trim *line-whitespace*
                                      (image-history--git-command configuration (list "rev-parse" "--verify" revision))))
          (error 'image-commit-error
                 :message  "The selected private history object is not the recorded Git commit."
                 :pathname (configuration-current-image-commit-path configuration)
                 :stage    ':history))
        (image-history--git-command
         configuration
         (list "cat-file" "-e" (image-history--artifact-specification history-commit identifier "reconstruct.lisp")))
        (read-one-form
         (image-history--git-command
          configuration
          (list "show" (image-history--artifact-specification history-commit identifier "manifest.sexp")))
         :read-eval nil))
      (read-portable-form (merge-pathnames "manifest.sexp" (image-commit--directory configuration identifier)))))

(-> convert-image--entry (configuration list) list)
(defun convert-image--entry (configuration entry)
  "Translate a legacy assignment to a definition without evaluating its initializer."
  (if (eq (getf entry :kind) ':set)
      (let* ((*package* (find-package '#:autolith))
             (symbol    (self-read-form (getf entry :target) :read-eval nil))
             (value     (self-read-form (getf entry :source) :read-eval nil))
             (home      (and (symbolp symbol) (symbol-package symbol)))
             (form      (list 'defparameter symbol value))
             (converted (copy-tree entry)))
        (unless (and home (not (constantp symbol)))
          (error 'image-commit-error
                 :message  "A legacy assignment does not name a mutable interned variable."
                 :pathname nil
                 :stage    ':conversion))
        (setf (getf converted :kind) ':definition
              (getf converted :target) (definition-key form)
              (getf converted :package) (package-name *package*)
              (getf converted :home-package) (package-name home)
              (getf converted :source) (with-standard-io-syntax
                                        (let ((*package*      (find-package '#:autolith))
                                              (*print-circle* t))
                                          (write-to-string form))))
        (image-commit--complete-entry configuration converted))
      entry))

(-> convert-image (configuration) (option image-commit))
(defun convert-image (configuration)
  "Migrate the selected private image before replay. Return the new commit or NIL.

Read v2 manifests from their recorded Git commit without loading old scripts.
Preserve replay order, source revision and consumed mutations. Probe the new
snapshot in a clean process and retain it before atomically selecting it.
Leave already-current selections untouched."
  (let ((pathname (configuration-current-image-commit-path configuration)))
    (when (probe-file pathname)
      (handler-case
          (let* ((pointer        (read-portable-form pathname))
                 (properties     (rest pointer))
                 (version        (getf properties :version))
                 (identifier     (getf properties :id))
                 (history-commit (getf properties :history-commit)))
            (unless (and (eq (first pointer) ':current-image-commit)
                         (image-commit--identifier-p identifier)
                         (case version
                           (1
                            (null history-commit))
                           (2
                            (image-history--commit-p history-commit))))
              (error 'image-commit-error
                     :message  "Invalid legacy private image pointer."
                     :pathname pathname
                     :stage    ':selection))
            (let* ((manifest (convert-image--legacy-manifest configuration identifier history-commit))
                   (fields   (rest manifest))
                   (entries  (getf fields :entries)))
              (unless (and (eq (first manifest) ':image-commit)
                           (eql (getf fields :version) 1)
                           (equal (getf fields :id) identifier)
                           (proper-list-p entries)
                           (every (lambda (entry)
                                    (and (proper-list-p entry)
                                         (or (image-commit--entry-p entry)
                                             (and (eq (getf entry :kind) ':set)
                                                  (non-empty-string-p (getf entry :id))
                                                  (non-empty-string-p (getf entry :target))
                                                  (stringp (getf entry :source))))))
                                  entries))
                (error 'image-commit-error
                       :message  "Invalid legacy private image manifest."
                       :pathname pathname
                       :stage    ':manifest))
              (when (or (eql version 1) (find ':set entries :key (lambda (entry) (getf entry :kind))))
                (image-commit--publish-snapshot
                 configuration
                 :identifier           (make-identifier)
                 :parent-identifier    identifier
                 :title                "Convert legacy private image"
                 :source-commit        (getf fields :source-commit)
                 :entries              (with-tracked-definition-snapshot (configuration)
                                         (mapcar (lambda (entry) (convert-image--entry configuration entry)) entries))
                 :mutation-identifiers (getf fields :consumed-mutations)
                 :journal-position     (getf fields :journal-position)))))
        (image-commit-error (condition)
          (error condition))
        (error (condition)
          (error 'image-commit-error
                 :message  (format nil "Could not convert the private image: ~A" condition)
                 :pathname pathname
                 :stage    ':conversion))))))
