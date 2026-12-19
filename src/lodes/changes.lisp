(in-package #:autolith)

;;;; -- Lode Changes --

(define-condition lode-change-error (autolith-error)
  ((system
    :initarg       :system
    :initform      nil
    :reader        lode-change-error-system
    :type          (option string)
    :documentation "The lode system name of the failed change operation.")
   (operation
    :initarg       :operation
    :reader        lode-change-error-operation
    :type          keyword
    :documentation "The change operation that failed.")
   (cause
    :initarg       :cause
    :initform      nil
    :reader        lode-change-error-cause
    :type          (option condition)
    :documentation "The condition that caused the failure, when known."))
  (:documentation "A lode change operation failed.")
  (:report
   (lambda (condition stream)
     (format stream "Lode change ~A failed~@[ for ~S~]: ~A"
             (lode-change-error-operation condition)
             (lode-change-error-system condition)
             (autolith-error-message condition)))))

(defparameter *lode-change-version* 1
  "The supported readable lode change format version.")

(defparameter *lode-change-current-name* "current.sexp"
  "The file that records the selected change set of one lode.")

(defparameter *lode-change-pending-name* "pending.sexp"
  "The file that records the pending changes of one lode.")

(defparameter *lode-change-commit-directory* "changes/"
  "The directory that holds one file per committed change set.")

(defparameter *lode-change-handler-slot*
  (and (find-package '#:autolith-asdf)
       (find-symbol "HANDLER" (find-package '#:autolith-asdf)))
  "The symbol that names the tool definition handler slot.")


;;;; -- Storage --

(-> lode-change--name ((or string symbol)) string)
(defun lode-change--name (system)
  "Return SYSTEM as the lowercase lode system name."
  (string-downcase (string system)))

(-> lode-change-root (configuration (or string symbol)) pathname)
(defun lode-change-root (configuration system)
  "Return the local source change directory of SYSTEM below the data root."
  (merge-pathnames
   (format nil "lodes/~A/" (lode-store--slug (lode-change--name system)))
   (config :data-root configuration)))

(-> lode-change-remove (configuration (or string symbol)) null)
(defun lode-change-remove (configuration system)
  "Delete the stored change state of SYSTEM and return NIL."
  (let ((root (uiop:ensure-directory-pathname
               (lode-change-root configuration system))))
    (when (uiop:directory-exists-p root)
      (platform-delete-directory-tree *platform* root
                                      :validate          t
                                      :if-does-not-exist ':ignore)))
  nil)

(-> lode-change--read (pathname) t)
(defun lode-change--read (pathname)
  "Return the readable form that PATHNAME holds."
  (with-standard-io-syntax
    (with-open-file (stream pathname :direction :input)
      (read stream nil nil))))

(-> lode-change--write (pathname t) pathname)
(defun lode-change--write (pathname form)
  "Atomically write FORM to PATHNAME and return PATHNAME."
  (ensure-directories-exist pathname)
  (snapshot-write pathname form :mode #o600)
  pathname)

(-> lode-change-current-pathname (configuration (or string symbol)) pathname)
(defun lode-change-current-pathname (configuration system)
  "Return the selected change set file of SYSTEM."
  (merge-pathnames *lode-change-current-name*
                   (lode-change-root configuration system)))

(-> lode-change-pending-pathname (configuration (or string symbol)) pathname)
(defun lode-change-pending-pathname (configuration system)
  "Return the pending change file of SYSTEM."
  (merge-pathnames *lode-change-pending-name*
                   (lode-change-root configuration system)))

(-> lode-change-commit-pathname
    (configuration (or string symbol) string) pathname)
(defun lode-change-commit-pathname (configuration system identifier)
  "Return the change set file of IDENTIFIER for SYSTEM."
  (merge-pathnames (format nil "~A~A.sexp"
                           *lode-change-commit-directory* identifier)
                   (lode-change-root configuration system)))

(-> lode-change-current (configuration (or string symbol)) (option string))
(defun lode-change-current (configuration system)
  "Return the identifier of the selected change set of SYSTEM, or NIL."
  (let ((pathname (lode-change-current-pathname configuration system)))
    (if (probe-file pathname)
        (let ((form (lode-change--read pathname)))
          (unless (and (consp form) (eq (first form) ':lode-change-current))
            (error 'lode-change-error
                   :message   "The selected lode change set is invalid."
                   :operation ':read
                   :system    (lode-change--name system)))
          (getf (rest form) ':id))
        nil)))

(-> lode-change-read-commit
    (configuration (or string symbol) string) list)
(defun lode-change-read-commit (configuration system identifier)
  "Return the change set form of IDENTIFIER for SYSTEM."
  (let ((form (lode-change--read
               (lode-change-commit-pathname configuration system identifier))))
    (unless (and (consp form) (eq (first form) ':lode-change-commit))
      (error 'lode-change-error
             :message   "The lode change set is invalid."
             :operation ':read
             :system    (lode-change--name system)))
    form))

(-> lode-change-committed-forms
    (configuration (or string symbol)) list)
(defun lode-change-committed-forms (configuration system)
  "Return the source forms of the selected change set of SYSTEM."
  (let ((identifier (lode-change-current configuration system)))
    (when identifier
      (getf (rest (lode-change-read-commit configuration system identifier))
            ':forms))))

(-> lode-change-pending (configuration (or string symbol)) list)
(defun lode-change-pending (configuration system)
  "Return the pending changes of SYSTEM, oldest first."
  (let ((pathname (lode-change-pending-pathname configuration system)))
    (if (probe-file pathname)
        (let ((form (lode-change--read pathname)))
          (unless (and (consp form) (eq (first form) ':lode-change-pending))
            (error 'lode-change-error
                   :message   "The lode change journal is invalid."
                   :operation ':read
                   :system    (lode-change--name system)))
          (getf (rest form) ':changes))
        nil)))

(-> lode-change-write-pending
    (configuration (or string symbol) list) list)
(defun lode-change-write-pending (configuration system changes)
  "Write CHANGES as the pending changes of SYSTEM. An empty list removes the file."
  (let ((pathname (lode-change-pending-pathname configuration system)))
    (if changes
        (lode-change--write pathname
                            (list ':lode-change-pending
                                  ':version *lode-change-version*
                                  ':changes changes))
        (when (probe-file pathname)
          (delete-file pathname))))
  changes)


;;;; -- Form Application --

(-> lode-change-read-form (string (or package null)) t)
(defun lode-change-read-form (source package)
  "Return the one top-level form that SOURCE holds, read in PACKAGE."
  (unless package
    (error 'lode-change-error
           :message   "A lode change needs a package name."
           :operation ':read))
  (let ((*package*   package)
        (*read-eval* nil))
    (with-input-from-string
     (stream source)
     (let ((form (read stream nil ':eof)))
       (when (eq form ':eof)
         (error 'lode-change-error
                :message   "The lode change source is empty."
                :operation ':read))
       (unless (eq (read stream nil ':eof) ':eof)
         (error 'lode-change-error
                :message   "The lode change source must hold one top-level form."
                :operation ':read))
       form))))

(-> lode-change--definition-symbol (t) (option symbol))
(defun lode-change--definition-symbol (form)
  "Return the symbol that FORM defines, or NIL for an unsupported form."
  (when (and (consp form)
             (member (first form) '(defun defvar defparameter) :test #'eq)
             (symbolp (second form)))
    (second form)))

(-> lode-change--refresh-handlers (asdf:system symbol) null)
(defun lode-change--refresh-handlers (lode symbol)
  "Point every tool definition of LODE whose handler is SYMBOL at SYMBOL's function."
  (when *lode-change-handler-slot*
    (dolist (definition (autolith-asdf:lode-definitions lode))
      (when (typep definition 'autolith-asdf:tool-definition)
        (let ((handler (autolith-asdf:tool-handler definition)))
          (when (and (functionp handler)
                     (eq (sb-kernel:%fun-name handler) symbol))
            (setf (slot-value definition *lode-change-handler-slot*)
                  (fdefinition symbol)))))))
  nil)

(-> lode-change--package ((or string null)) (option package))
(defun lode-change--package (package-name)
  "Return the package that PACKAGE-NAME names, or NIL."
  (and (non-empty-string-p package-name)
       (or (find-package package-name)
           (find-package (string-upcase package-name)))))

(-> lode-change-apply-form
    ((or string symbol) string (or string null)) t)
(defun lode-change-apply-form (system source package-name)
  "Apply one change SOURCE to SYSTEM in PACKAGE-NAME and return the form.

The form must be one defun, defvar, or defparameter. A defun that replaces a
recorded tool handler also replaces the handler in the definition record."
  (lode--check-residency (lode-change--name system))
  (let* ((name    (lode-change--name system))
         (package (lode-change--package package-name))
         (form    (and package
                       (lode-change-read-form source package)))
         (symbol  (and form
                       (lode-change--definition-symbol form))))
    (unless package
      (error 'lode-change-error
             :message   (format nil "No package names ~S." package-name)
             :operation ':apply
             :system    name))
    (unless symbol
      (error 'lode-change-error
             :message   "A lode change must be one defun, defvar, or defparameter form."
             :operation ':apply
             :system    name))
    (handler-case
        (let ((*package* package))
          (eval form))
      (error (condition)
        (error 'lode-change-error
               :message   (format nil "The lode change form failed: ~A" condition)
               :operation ':apply
               :system    name
               :cause     condition)))
    (let ((lode (asdf:find-system name nil)))
      (when lode
        (lode-change--refresh-handlers lode symbol)))
    form))

(-> lode-changes-apply (configuration (or string symbol)) null)
(defun lode-changes-apply (configuration system)
  "Apply the committed and pending changes of SYSTEM to the loaded system."
  (let ((name (lode-change--name system)))
    (let ((identifier (lode-change-current configuration name)))
      (when identifier
        (let* ((commit  (lode-change-read-commit configuration name identifier))
               (package (getf (rest commit) ':package)))
          (dolist (source (getf (rest commit) ':forms))
            (lode-change-apply-form name source package)))))
    (dolist (change (lode-change-pending configuration name))
      (lode-change-apply-form name (getf change ':form) (getf change ':package)))
    nil))

(-> lode-change-reinstall ((or string symbol) (option tool-registry)) null)
(defun lode-change-reinstall (system registry)
  "Reinstall the definitions of SYSTEM into REGISTRY."
  (let* ((name (lode-change--name system))
         (lode (asdf:registered-system name)))
    (when lode
      (lode-install-definitions (lode-registration-source name)
                                (autolith-asdf:lode-definitions lode)
                                :registry registry
                                :system   name))
    nil))


;;;; -- Change Operations --

(-> lode-change--active-run (string keyword) autolith-manager:activation-run)
(defun lode-change--active-run (name operation)
  "Return the active local run of NAME or reject OPERATION before any writes."
  (lode--check-residency name)
  (let ((run (lode-run-for name)))
    (unless (lode--active-run-p run)
      (error 'lode-change-error :operation operation :system name
             :message (format nil "The lode ~S is not active." name)))
    run))

(-> lode-change--transaction (string list function) t)
(defun lode-change--transaction (name paths function)
  "Call FUNCTION and restore the previous contents or absence of PATHS on failure."
  (let ((previous (loop for path in paths
                        collect (and (probe-file path)
                                     (uiop:read-file-string path :external-format ':utf-8))))
        (complete nil))
    (unwind-protect
         (prog1 (funcall function)
           (setf complete t))
      (unless complete
        (let ((failures nil))
          (loop for path in paths
                for text in previous
                do (handler-case
                       (if text
                           (snapshot-write-text path text :mode #o600)
                           (when (probe-file path)
                             (delete-file path)))
                     (error (condition)
                       (push condition failures))))
          (when failures
            (error 'lode-change-error :operation ':restore :system name
                   :cause   (first failures)
                   :message (format nil "Could not restore change files: ~{~A~^; ~}." failures))))))))

(-> lode-change-stage
    (configuration (or string symbol)
     &key (:source string) (:package string)
          (:registry (option tool-registry)))
    t)
(defun lode-change-stage (configuration system &key source package registry)
  "Apply one change SOURCE to the active lode SYSTEM and journal it as pending."
  (let ((name (lode-change--name system)))
    (lode-change--active-run name ':stage)
    (let ((form (lode-change-apply-form name source package)))
      (lode-change-write-pending
       configuration
       name
       (append (lode-change-pending configuration name)
               (list (list ':id      (make-identifier)
                           ':package package
                           ':form    source))))
      (lode-change-reinstall name registry)
      form)))

(-> lode-change-discard
    (configuration (or string symbol) &key (:registry (option tool-registry)))
    list)
(defun lode-change-discard (configuration system &key registry)
  "Remove the newest pending change of SYSTEM, then reload SYSTEM."
  (let ((name (lode-change--name system)))
    (lode-change--active-run name ':discard)
    (let ((pending (lode-change-pending configuration name)))
      (unless pending
        (error 'lode-change-error
               :message   (format nil "The lode ~S has no pending change." name)
               :operation ':discard
               :system    name))
      (lode-change--transaction
       name (list (lode-change-pending-pathname configuration name))
       (lambda ()
         (lode-change-write-pending configuration name (butlast pending))
         (lode-reload name :registry registry :configuration configuration)
         (first (last pending)))))))

(-> lode-change-commit
    (configuration (or string symbol) &key (:title (option string)))
    string)
(defun lode-change-commit (configuration system &key title)
  "Store the pending changes of SYSTEM as one committed change set."
  (let ((name (lode-change--name system)))
    (lode-change--active-run name ':commit)
    (let ((pending (lode-change-pending configuration name))
          (current (lode-change-current configuration name)))
      (unless pending
        (error 'lode-change-error
               :message   (format nil "The lode ~S has no pending change." name)
               :operation ':commit
               :system    name))
      (let* ((committed  (or (lode-change-committed-forms configuration name) nil))
             (forms      (append committed
                                 (mapcar (lambda (change) (getf change ':form))
                                         pending)))
             (identifier (make-identifier))
             (file       (lode-change-commit-pathname configuration name identifier))
             (selection  (lode-change-current-pathname configuration name))
             (commit     (list ':lode-change-commit
                               ':version *lode-change-version*
                               ':id      identifier
                               ':parent  current
                               ':title   (or title "Lode changes")
                               ':package (getf (first pending) ':package)
                               ':forms   forms)))
        (lode-change--transaction
         name (list selection (lode-change-pending-pathname configuration name) file)
         (lambda ()
           (lode-change--write file commit)
           (lode-change--write selection
                               (list ':lode-change-current
                                     ':version *lode-change-version*
                                     ':id      identifier))
           (lode-change-write-pending configuration name nil)
           identifier))))))

(-> lode-change-rollback
    (configuration (or string symbol) &key (:registry (option tool-registry)))
    (option string))
(defun lode-change-rollback (configuration system &key registry)
  "Select the parent change set of SYSTEM, clear its pending changes, and reload it."
  (let ((name (lode-change--name system)))
    (lode-change--active-run name ':rollback)
    (let ((current (lode-change-current configuration name)))
      (unless current
        (error 'lode-change-error
               :message   (format nil "The lode ~S has no committed change." name)
               :operation ':rollback
               :system    name))
      (let ((parent    (getf (rest (lode-change-read-commit configuration name current))
                             ':parent))
            (selection (lode-change-current-pathname configuration name)))
        (lode-change--transaction
         name (list selection (lode-change-pending-pathname configuration name))
         (lambda ()
           (lode-change--write selection
                               (list ':lode-change-current
                                     ':version *lode-change-version*
                                     ':id      parent))
           (lode-change-write-pending configuration name nil)
           (lode-reload name :registry registry :configuration configuration)
           parent))))))

(-> lode-change-report (configuration (or string symbol)) string)
(defun lode-change-report (configuration system)
  "Return the selected change set and the pending changes of SYSTEM as text."
  (let* ((name    (lode-change--name system))
         (current (lode-change-current configuration name))
         (pending (lode-change-pending configuration name)))
    (with-output-to-string (stream)
      (format stream "Current change set: ~:[none~;~A~].~%" current current)
      (format stream "Pending changes: ~D.~%" (length pending))
      (dolist (change pending)
        (format stream "  ~A~%  package: ~A~%  form: ~A~%"
                (getf change ':id)
                (getf change ':package)
                (getf change ':form))))))


;;;; -- Reload --

(-> lode-change--reload-definitions (autolith-manager:activation-run &key
                                     (:registry (option tool-registry))
                                     (:configuration (option configuration)))
    autolith-manager:activation-run)
(defun lode-change--reload-definitions (run &key registry configuration)
  "Reload the definitions of RUN, restoring published SDK rows on failure."
  (let* ((lode     (autolith-manager:run-system run))
         (name     (asdf:component-name lode))
         (source   (lode-registration-source name))
         (previous (autolith-asdf:lode-definitions lode)))
    (handler-case
        (let ((autolith-asdf::*current-lode*            lode)
              (*extension-registration-source*          source)
              (asdf:*system-definition-search-functions* (lode--search-functions nil)))
          (lode--ensure-load-hook)
          (asdf:load-system name :force t)
          (when configuration
            (lode-changes-apply configuration name))
          (lode-change-reinstall name registry)
          run)
      (error (condition)
        (lode-install-definitions source previous :registry registry :system name)
        (error condition)))))

(-> lode-reload
    ((or string symbol) &key (:registry (option tool-registry)) (:context t)
     (:configuration (option configuration)))
    autolith-manager:activation-run)
(defun lode-reload (system &key registry (context nil context-p) configuration)
  "Reload active SYSTEM. Drain native runtimes before activating them again."
  (let* ((name    (lode-change--name system))
         (old-run (lode-change--active-run name ':reload)))
    (handler-case
        (if (with-extension-registry-transaction
              (let ((source (lode-registration-source name)))
                (or (find source *tool-registry-initializers* :key #'tool-registry-initializer-source)
                    (world-ready--source-p source))))
            (let ((failures (lode-deactivate old-run :registry registry)))
              (when failures
                (error 'lode-change-error :operation ':reload :system name
                       :message (format nil "Could not drain ~A: ~{~A~^; ~}." name failures)))
              (let ((run (lode-activate name :registry registry :configuration configuration
                                        :context (if context-p context
                                                     (lode--activation-context old-run))
                                        :force-p t)))
                (unless (eq (autolith-manager:run-status run) ':active)
                  (error 'lode-change-error :operation ':reload :system name
                         :message (format nil "Activation of ~A ended as ~A." name
                                          (autolith-manager:run-status run))
                         :cause   (autolith-manager:run-entry-error run)))
                run))
            (with-extension-registry-transaction
              (lode-change--reload-definitions old-run :registry registry
                                              :configuration     configuration)))
      (lode-change-error (condition)
        (error condition))
      (error (condition)
        (error 'lode-change-error :operation ':reload :system name :cause condition
               :message (format nil "The reload of ~A failed: ~A" name condition))))))


;;;; -- Change Tools --

(-> lode-change-register-tools (tool-registry) tool-registry)
(defun lode-change-register-tools (registry)
  "Register the lode change tools in REGISTRY."
  (lode--register-operation-tools registry :change))


;;;; -- Change Operations --

(define-lode-operation reload
    (:group            :change
     :tool-description "Reload one active lode from its pristine source, then apply its change set."
     :parameters       (("system" "The ASDF system name of an active lode." t)))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "usage: (lode.reload :system \"name\")."
                           :code ':invalid-arguments))
    (handler-case
        (progn
          (lode-reload system
                       :registry      (lode-operation-context-registry context)
                       :configuration (lode-operation-context-configuration context))
          (format nil "Reloaded ~A." system))
      (lode-change-error (condition)
        (lode-operation-fail (autolith-error-message condition)
                             :code ':lode-change-failed)))))

(define-lode-operation define
    (:group            :change
     :tool-description "Apply one defun, defvar, or defparameter change to an active lode."
     :parameters       (("system"  "The ASDF system name of an active lode." t)
                        ("package" "The package that reads the change form." t)
                        ("form"    "One complete defun, defvar, or defparameter form." t)))
  (let ((system  (getf arguments :system))
        (package (getf arguments :package))
        (form    (getf arguments :form)))
    (if (and (non-empty-string-p system)
             (non-empty-string-p package)
             (non-empty-string-p form))
        (let ((configuration (lode-operation-context-configuration context)))
          (handler-case
              (progn
                (lode-change-stage configuration system
                                   :source   form
                                   :package  package
                                   :registry (lode-operation-context-registry context))
                (format nil "Applied one change to ~A. Pending changes: ~D."
                        system
                        (length (lode-change-pending
                                 configuration
                                 (string-downcase (string system))))))
            (lode-change-error (condition)
              (lode-operation-fail (autolith-error-message condition)
                                   :code ':lode-change-failed))))
        (lode-operation-fail
         "usage: (lode.define :system \"name\" :package \"package\" :form \"(defun ...)\")."
         :code ':invalid-arguments))))

(define-lode-operation diff
    (:group            :change
     :read-only-p      t
     :tool-description "List the selected change set and the pending changes of one lode."
     :parameters       (("system" "The ASDF system name of an active lode." t)))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "usage: (lode.diff :system \"name\")."
                           :code ':invalid-arguments))
    (handler-case
        (lode-change-report (lode-operation-context-configuration context) system)
      (lode-change-error (condition)
        (lode-operation-fail (autolith-error-message condition)
                             :code ':lode-change-failed)))))

(define-lode-operation discard
    (:group            :change
     :tool-description "Discard the newest pending change of one lode, then reload it."
     :parameters       (("system" "The ASDF system name of an active lode." t)))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "usage: (lode.discard :system \"name\")."
                           :code ':invalid-arguments))
    (handler-case
        (let ((removed (lode-change-discard
                        (lode-operation-context-configuration context)
                        system
                        :registry (lode-operation-context-registry context))))
          (format nil "Discarded the pending change ~A." (getf removed ':id)))
      (lode-change-error (condition)
        (lode-operation-fail (autolith-error-message condition)
                             :code ':lode-change-failed)))))

(define-lode-operation commit
    (:group            :change
     :tool-description "Commit the pending changes of one lode as one change set."
     :parameters       (("system" "The ASDF system name of an active lode." t)
                        ("title"  "An optional title for the change set." nil)))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "usage: (lode.commit :system \"name\" :title \"title\")."
                           :code ':invalid-arguments))
    (handler-case
        (let ((identifier (lode-change-commit
                           (lode-operation-context-configuration context)
                           system
                           :title (getf arguments :title))))
          (format nil "Committed the changes of ~A as ~A." system identifier))
      (lode-change-error (condition)
        (lode-operation-fail (autolith-error-message condition)
                             :code ':lode-change-failed)))))

(define-lode-operation rollback
    (:group            :change
     :tool-description "Select the parent change set of one lode, then reload it."
     :parameters       (("system" "The ASDF system name of an active lode." t)))
  (let ((system (getf arguments :system)))
    (unless (non-empty-string-p system)
      (lode-operation-fail "usage: (lode.rollback :system \"name\")."
                           :code ':invalid-arguments))
    (handler-case
        (let ((parent (lode-change-rollback
                       (lode-operation-context-configuration context)
                       system
                       :registry (lode-operation-context-registry context))))
          (format nil "Rolled ~A back to ~:[the pristine source~;change set ~A~]."
                  system parent parent))
      (lode-change-error (condition)
        (lode-operation-fail (autolith-error-message condition)
                             :code ':lode-change-failed)))))
