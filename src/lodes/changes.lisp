(in-package #:autolith)

;;;; -- Lode Changes --
;;;
;;; A lode change is one complete top-level form that replaces a
;;; definition of one active lode. Changes form a layer on top of the
;;; pristine source. A pending change is journaled per lode, a committed
;;; change set is stored per lode, and a rollback selects the parent
;;; change set. The layer is applied after the base load and before the
;;; definitions are installed.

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
  "Return the lode change root directory of SYSTEM."
  (merge-pathnames (format nil "lodes/~A/"
                           (lode-store--slug (lode-change--name system)))
                   (config :state-root configuration)))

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
         (lode (asdf:find-system name nil)))
    (when lode
      (lode-install-definitions (lode-registration-source name)
                                (autolith-asdf:lode-definitions lode)
                                :registry registry
                                :system   name))
    nil))


;;;; -- Change Operations --

(-> lode-change-stage
    (configuration (or string symbol) string string
     &key (:registry (option tool-registry)))
    t)
(defun lode-change-stage (configuration system source package-name &key registry)
  "Apply one change SOURCE to the active lode SYSTEM and journal it as pending."
  (let ((name (lode-change--name system)))
    (unless (lode-run-for name)
      (error 'lode-change-error
             :message   (format nil "The lode ~S is not active." name)
             :operation ':stage
             :system    name))
    (let ((form (lode-change-apply-form name source package-name)))
      (lode-change-write-pending
       configuration
       name
       (append (lode-change-pending configuration name)
               (list (list ':id              (make-identifier)
                           ':package         package-name
                           ':form            source))))
      (lode-change-reinstall name registry)
      form)))

(-> lode-change-discard
    (configuration (or string symbol) &key (:registry (option tool-registry)))
    list)
(defun lode-change-discard (configuration system &key registry)
  "Remove the newest pending change of SYSTEM, then reload SYSTEM."
  (let ((name (lode-change--name system)))
    (let ((pending (lode-change-pending configuration name)))
      (unless pending
        (error 'lode-change-error
               :message   (format nil "The lode ~S has no pending change." name)
               :operation ':discard
               :system    name))
      (let ((removed (first (last pending))))
        (lode-change-write-pending configuration name (butlast pending))
        (lode-reload name :registry registry :configuration configuration)
        removed))))

(-> lode-change-commit
    (configuration (or string symbol) &key (:title (option string)))
    string)
(defun lode-change-commit (configuration system &key title)
  "Store the pending changes of SYSTEM as one committed change set."
  (let ((name (lode-change--name system)))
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
             (commit     (list ':lode-change-commit
                               ':version *lode-change-version*
                               ':id      identifier
                               ':parent  current
                               ':title   (or title "Lode changes")
                               ':package (getf (first pending) ':package)
                               ':forms   forms)))
        (lode-change--write (lode-change-commit-pathname configuration name identifier)
                            commit)
        (lode-change--write (lode-change-current-pathname configuration name)
                            (list ':lode-change-current
                                  ':version *lode-change-version*
                                  ':id      identifier))
        (lode-change-write-pending configuration name nil)
        identifier))))

(-> lode-change-rollback
    (configuration (or string symbol) &key (:registry (option tool-registry)))
    (option string))
(defun lode-change-rollback (configuration system &key registry)
  "Select the parent change set of SYSTEM, clear its pending changes, and reload it."
  (let ((name (lode-change--name system)))
    (let ((current (lode-change-current configuration name)))
      (unless current
        (error 'lode-change-error
               :message   (format nil "The lode ~S has no committed change." name)
               :operation ':rollback
               :system    name))
      (let ((parent (getf (rest (lode-change-read-commit configuration name current))
                          ':parent)))
        (lode-change--write (lode-change-current-pathname configuration name)
                            (list ':lode-change-current
                                  ':version *lode-change-version*
                                  ':id      parent))
        (lode-change-write-pending configuration name nil)
        (lode-reload name :registry registry :configuration configuration)
        parent))))


;;;; -- Reload --

(-> lode-reload
    ((or string symbol) &key (:registry (option tool-registry)) (:context t)
     (:configuration (option configuration)))
    autolith-manager:activation-run)
(defun lode-reload (system &key registry context configuration)
  "Reload the active lode SYSTEM and reinstall its definitions.

The reload loads the pristine source again, applies the selected change set and
the pending changes, and reinstalls the definitions. On failure it reinstalls the
previous definitions and signals LODE-CHANGE-ERROR."
  (declare (ignore context))
  (let ((name (lode-change--name system)))
    (unless (lode-run-for name)
      (error 'lode-change-error
             :message   (format nil "The lode ~S is not active." name)
             :operation ':reload
             :system    name))
    (let* ((lode            (asdf:find-system name nil))
           (old-definitions (and lode (autolith-asdf:lode-definitions lode))))
      (unless lode
        (error 'lode-change-error
               :message   (format nil "The lode ~S is not registered." name)
               :operation ':reload
               :system    name))
      (handler-case
          (progn
            (let ((autolith-asdf::*current-lode* lode))
              (autolith-asdf::begin-lode-load lode)
              (unwind-protect
                   (asdf:load-system name :force t)
                (autolith-asdf::end-lode-load lode)))
            (when configuration
              (lode-changes-apply configuration name))
            (lode-change-reinstall name registry)
            (values (lode-run-for name)))
        (error (condition)
          (when old-definitions
            (lode-install-definitions (lode-registration-source name)
                                      old-definitions
                                      :registry registry
                                      :system   name))
          (error 'lode-change-error
                 :message   (format nil "The reload of ~A failed: ~A" name condition)
                 :operation ':reload
                 :system    name
                 :cause     condition))))))


;;;; -- Change Tools --

(defclass lode-reload-tool (tool)
  ()
  (:documentation "A mutating tool that reloads one active lode."))

(defclass lode-define-tool (tool)
  ()
  (:documentation "A mutating tool that applies one change to an active lode."))

(defclass lode-diff-tool (tool)
  ()
  (:documentation "A read-only tool that lists the pending changes of one lode."))

(defclass lode-discard-tool (tool)
  ()
  (:documentation "A mutating tool that discards the newest pending change of one lode."))

(defclass lode-commit-tool (tool)
  ()
  (:documentation "A mutating tool that commits the pending changes of one lode."))

(defclass lode-rollback-tool (tool)
  ()
  (:documentation "A mutating tool that selects the parent change set of one lode."))

(defun lode-change--tool-error (tool-name condition)
  "Return the TOOL-ERROR that reports the lode change CONDITION."
  (error 'tool-error
         :message   (autolith-error-message condition)
         :tool-name tool-name
         :code      ':lode-change-failed))

(defmethod tool-execute ((tool lode-reload-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Reload the active lode that ARGUMENTS names."
  (declare (ignore tool))
  (let ((system (tool-argument arguments "system" :required t)))
    (handler-case
        (progn
          (lode-reload system
                       :registry      (tool-context-registry context)
                       :configuration (tool-context-configuration context))
          (tool-success (format nil "Reloaded ~A." system)))
      (lode-change-error (condition)
        (lode-change--tool-error "lode.reload" condition)))))

(defmethod tool-execute ((tool lode-define-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Apply one change that ARGUMENTS describes to an active lode."
  (declare (ignore tool))
  (let* ((system        (tool-argument arguments "system" :required t))
         (package       (tool-argument arguments "package" :required t))
         (form          (tool-argument arguments "form" :required t))
         (configuration (tool-context-configuration context)))
    (handler-case
        (progn
          (lode-change-stage configuration system form package
                             :registry (tool-context-registry context))
          (tool-success
           (format nil "Applied one change to ~A. Pending changes: ~D."
                   system
                   (length (lode-change-pending configuration
                                                (string-downcase (string system)))))))
      (lode-change-error (condition)
        (lode-change--tool-error "lode.define" condition)))))

(defmethod tool-execute ((tool lode-diff-tool)
                         (context tool-context)
                         (arguments hash-table))
  "List the current change set and the pending changes of one lode."
  (declare (ignore tool))
  (let* ((system        (tool-argument arguments "system" :required t))
         (configuration (tool-context-configuration context))
         (name          (string-downcase (string system)))
         (current       (lode-change-current configuration name))
         (pending       (lode-change-pending configuration name)))
    (tool-success
     (with-output-to-string (stream)
       (format stream "Current change set: ~:[none~;~A~].~%" current current)
       (format stream "Pending changes: ~D.~%" (length pending))
       (dolist (change pending)
         (format stream "  ~A~%  package: ~A~%  form: ~A~%"
                 (getf change ':id)
                 (getf change ':package)
                 (getf change ':form)))))))

(defmethod tool-execute ((tool lode-discard-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Discard the newest pending change of one lode."
  (declare (ignore tool))
  (let ((system (tool-argument arguments "system" :required t)))
    (handler-case
        (let ((removed (lode-change-discard (tool-context-configuration context)
                                            system
                                            :registry (tool-context-registry context))))
          (tool-success
           (format nil "Discarded the pending change ~A."
                   (getf removed ':id))))
      (lode-change-error (condition)
        (lode-change--tool-error "lode.discard" condition)))))

(defmethod tool-execute ((tool lode-commit-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Commit the pending changes of one lode."
  (declare (ignore tool))
  (let ((system (tool-argument arguments "system" :required t)))
    (handler-case
        (let ((identifier (lode-change-commit (tool-context-configuration context)
                                              system
                                              :title (gethash "title" arguments))))
          (tool-success
           (format nil "Committed the changes of ~A as ~A." system identifier)))
      (lode-change-error (condition)
        (lode-change--tool-error "lode.commit" condition)))))

(defmethod tool-execute ((tool lode-rollback-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Select the parent change set of one lode."
  (declare (ignore tool))
  (let ((system (tool-argument arguments "system" :required t)))
    (handler-case
        (let ((parent (lode-change-rollback (tool-context-configuration context)
                                            system
                                            :registry (tool-context-registry context))))
          (tool-success
           (format nil "Rolled ~A back to ~:[the pristine source~;change set ~A~]."
                   system parent parent)))
      (lode-change-error (condition)
        (lode-change--tool-error "lode.rollback" condition)))))

(-> lode-change-register-tools (tool-registry) tool-registry)
(defun lode-change-register-tools (registry)
  "Register the lode change tools in REGISTRY."
  (flet ((register (class name description properties required)
           (tool-registry-register
            registry
            (make-instance class
                           :namespace  "lode"
                           :name       name
                           :description description
                           :parameters (tool-object-schema properties required)))))
    (register 'lode-reload-tool
              "reload"
              "Reload one active lode from its pristine source, then apply its change set."
              (json-object
               "system" (tool-string-property "The ASDF system name of an active lode."))
              '("system"))
    (register 'lode-define-tool
              "define"
              "Apply one defun, defvar, or defparameter change to an active lode."
              (json-object
               "system"  (tool-string-property "The ASDF system name of an active lode.")
               "package" (tool-string-property "The package that reads the change form.")
               "form"    (tool-string-property "One complete defun, defvar, or defparameter form."))
              '("system" "package" "form"))
    (register 'lode-diff-tool
              "diff"
              "List the selected change set and the pending changes of one lode."
              (json-object
               "system" (tool-string-property "The ASDF system name of an active lode."))
              '("system"))
    (register 'lode-discard-tool
              "discard"
              "Discard the newest pending change of one lode, then reload it."
              (json-object
               "system" (tool-string-property "The ASDF system name of an active lode."))
              '("system"))
    (register 'lode-commit-tool
              "commit"
              "Commit the pending changes of one lode as one change set."
              (json-object
               "system" (tool-string-property "The ASDF system name of an active lode.")
               "title"  (tool-string-property "An optional title for the change set."))
              '("system"))
    (register 'lode-rollback-tool
              "rollback"
              "Select the parent change set of one lode, then reload it."
              (json-object
               "system" (tool-string-property "The ASDF system name of an active lode."))
              '("system")))
  registry)
