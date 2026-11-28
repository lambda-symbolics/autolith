(in-package #:autolith)

;;;; -- Lode Lock --

(defparameter *lode-lock-version* 1
  "The readable lode lock format version.")

(deftype lode-requirement-scope ()
  "The precedence scopes a lode requirement can come from."
  '(member :user :global :site :project :plugin))

(defclass lode-requirement ()
  ((scope
    :initarg       :scope
    :reader        lode-requirement-scope
    :type          lode-requirement-scope
    :documentation "The precedence scope that made this requirement.")
   (requester
    :initarg       :requester
    :initform      nil
    :reader        lode-requirement-requester
    :type          (option non-empty-string)
    :documentation "The lode name for a lode-scope requirement.")
   (source
    :initarg       :source
    :reader        lode-requirement-source
    :type          non-empty-string
    :documentation "The requested git source.")
   (ref
    :initarg       :ref
    :initform      nil
    :reader        lode-requirement-ref
    :type          t
    :documentation "The requested ref form, or NIL for the source as-is.")
   (commit
    :initarg       :commit
    :initform      nil
    :reader        lode-requirement-commit
    :type          (option non-empty-string)
    :documentation "The resolved commit, when resolution reached one."))
  (:documentation "One requirement for a lode at one precedence scope."))

(defclass lode-lock-conflict ()
  ((loser
    :initarg       :loser
    :reader        lode-lock-conflict-loser
    :type          lode-requirement
    :documentation "The requirement that did not win.")
   (winner
    :initarg       :winner
    :reader        lode-lock-conflict-winner
    :type          lode-requirement
    :documentation "The requirement that determined the resolved commit."))
  (:documentation "One recorded dependency conflict beside its winner."))

(defclass lode-lock-dependency ()
  ((name
    :initarg       :name
    :reader        lode-lock-dependency-name
    :type          non-empty-string
    :documentation "The dependency lode name.")
   (identity
    :initarg       :identity
    :reader        lode-lock-dependency-identity
    :type          lode-identity
    :documentation "The dependency's resolved source and commit."))
  (:documentation "One edge in the transitive lode dependency graph."))

(defclass lode-lock-entry ()
  ((name
    :initarg       :name
    :reader        lode-lock-entry-name
    :type          non-empty-string
    :documentation "The resolved lode name.")
   (source
    :initarg       :source
    :reader        lode-lock-entry-source
    :type          non-empty-string
    :documentation "The requested git source.")
   (ref
    :initarg       :ref
    :initform      nil
    :reader        lode-lock-entry-ref
    :type          t
    :documentation "The requested ref form, or NIL for the source as-is.")
   (identity
    :initarg       :identity
    :reader        lode-lock-entry-identity
    :type          lode-identity
    :documentation "The resolved identity of this lode.")
   (checkout
    :initarg       :checkout
    :reader        lode-lock-entry-checkout
    :type          non-empty-string
    :documentation "The checkout path in the lode store.")
   (dependencies
    :initarg       :dependencies
    :initform      nil
    :reader        lode-lock-entry-dependencies
    :type          list
    :documentation "Direct dependency edges, which lead to other entries.")
   (winner
    :initarg       :winner
    :initform      nil
    :reader        lode-lock-entry-winner
    :type          (option lode-requirement)
    :documentation "The overriding requirement, or NIL when the own pin won.")
   (conflicts
    :initarg       :conflicts
    :initform      nil
    :reader        lode-lock-entry-conflicts
    :type          list
    :documentation "Recorded conflict losers, each beside its winner."))
  (:documentation "One resolved lode in the lode lock."))

(defclass lode-lock ()
  ((version
    :initarg       :version
    :initform      *lode-lock-version*
    :reader        lode-lock-version
    :type          integer
    :documentation "The lock format version.")
   (entries
    :initarg       :entries
    :initform      nil
    :reader        lode-lock-entries
    :type          list
    :documentation "All resolved lodes, including transitive dependencies."))
  (:documentation "The resolved lode set stored in plugins.lock."))

(define-condition lode-lock-error (autolith-error)
  ((pathname
    :initarg       :pathname
    :initform      nil
    :reader        lode-lock-error-pathname
    :type          (option pathname)
    :documentation "The lock pathname related to the failure.")
   (operation
    :initarg       :operation
    :reader        lode-lock-error-operation
    :type          keyword
    :documentation "The read, write, or validate operation that failed.")
   (cause
    :initarg       :cause
    :initform      nil
    :reader        lode-lock-error-cause
    :type          t
    :documentation "The underlying storage or reader condition, if present."))
  (:documentation "A lode lock read or write failed.")
  (:report
   (lambda (condition stream)
     (format stream "Lode lock ~A failed~@[ at ~A~]: ~A"
             (lode-lock-error-operation condition)
             (lode-lock-error-pathname condition)
             (autolith-error-message condition)))))

(define-condition lode-lock-format-error (lode-lock-error)
  ((form
    :initarg       :form
    :reader        lode-lock-format-error-form
    :type          t
    :documentation "The malformed form.")
   (reason
    :initarg       :reason
    :reader        lode-lock-format-error-reason
    :type          string
    :documentation "The exact structural problem."))
  (:documentation "The lode lock data does not have the supported shape.")
  (:report
   (lambda (condition stream)
     (format stream "Malformed lode lock~@[ at ~A~]: ~A"
             (lode-lock-error-pathname condition)
             (lode-lock-format-error-reason condition)))))

(-> lode-lock--format-error (t string) null)
(defun lode-lock--format-error (form reason)
  "Signal a typed malformed-lock condition for FORM and REASON."
  (error 'lode-lock-format-error
         :message   reason
         :operation ':validate
         :form      form
         :reason    reason))

(-> lode-lock--ref-p (t) boolean)
(defun lode-lock--ref-p (value)
  "Return true when VALUE is a readable requested ref or NIL."
  (or (null value)
      (and (plist-schema-p value :keyword-keys-p t)
           t)))

(-> lode-lock--check (t t list) null)
(defun lode-lock--check (form tag fields)
  "Signal a format condition unless FORM passes RECORD-CHECK for TAG and FIELDS."
  (multiple-value-bind (valid-p reason)
      (record-check form
                    :tag              tag
                    :fields           fields
                    :allow-other-keys nil)
    (unless valid-p
      (lode-lock--format-error form reason)))
  nil)

(-> form->lode-requirement (t) lode-requirement)
(defun form->lode-requirement (form)
  "Return the lode requirement described by FORM."
  (lode-lock--check
   form ':requirement
   (list (list :indicator ':scope
               :validate  (lambda (value)
                            (typep value 'lode-requirement-scope))
               :required  t)
         (list :indicator ':requester
               :validate  (lambda (value)
                            (or (null value) (non-empty-string-p value))))
         (list :indicator ':source
               :validate  #'non-empty-string-p
               :required  t)
         (list :indicator ':ref
               :validate  #'lode-lock--ref-p)
         (list :indicator ':commit
               :validate  (lambda (value)
                            (or (null value) (non-empty-string-p value))))))
  (let ((scope     (record-property form ':scope))
        (requester (record-property form ':requester)))
    (when (and (eq scope ':plugin) (null requester))
      (lode-lock--format-error form "a lode requirement needs a requester"))
    (when (and (not (eq scope ':plugin)) requester)
      (lode-lock--format-error form "only a lode requirement names a requester"))
    (make-instance 'lode-requirement
                   :scope     scope
                   :requester requester
                   :source    (copy-seq (record-property form ':source))
                   :ref       (copy-tree (record-property form ':ref))
                   :commit    (record-property form ':commit))))

(-> lode-requirement->form (lode-requirement) list)
(defun lode-requirement->form (requirement)
  "Return REQUIREMENT as a portable readable form."
  (list :requirement
        :scope (lode-requirement-scope requirement)
        :requester (lode-requirement-requester requirement)
        :source    (copy-seq (lode-requirement-source requirement))
        :ref       (copy-tree (lode-requirement-ref requirement))
        :commit    (lode-requirement-commit requirement)))

(-> form->lode-identity (t) lode-identity)
(defun form->lode-identity (form)
  "Return the lode identity described by FORM."
  (lode-lock--check
   form ':plugin-identity
   (list (list :indicator ':source
               :validate  #'non-empty-string-p
               :required  t)
         (list :indicator ':commit
               :validate  #'non-empty-string-p
               :required  t)))
  (make-instance 'lode-identity
                 :source (copy-seq (record-property form ':source))
                 :commit (copy-seq (record-property form ':commit))))

(-> form->lode-lock-dependency (t) lode-lock-dependency)
(defun form->lode-lock-dependency (form)
  "Return the dependency edge described by FORM."
  (lode-lock--check
   form ':dependency
   (list (list :indicator ':name
               :validate  #'non-empty-string-p
               :required  t)
         (list :indicator ':source
               :validate  #'non-empty-string-p
               :required  t)
         (list :indicator ':commit
               :validate  #'non-empty-string-p
               :required  t)))
  (make-instance 'lode-lock-dependency
                 :name (copy-seq (record-property form ':name))
                 :identity
                 (make-instance 'lode-identity
                                :source (copy-seq (record-property form ':source))
                                :commit (copy-seq (record-property form ':commit)))))

(-> lode-lock-dependency->form (lode-lock-dependency) list)
(defun lode-lock-dependency->form (dependency)
  "Return DEPENDENCY as a portable readable form."
  (let ((identity (lode-lock-dependency-identity dependency)))
    (list :dependency
          :name (copy-seq (lode-lock-dependency-name dependency))
          :source (copy-seq (lode-identity-source identity))
          :commit (copy-seq (lode-identity-commit identity)))))

(-> form->lode-lock-conflict (t) lode-lock-conflict)
(defun form->lode-lock-conflict (form)
  "Return the conflict record described by FORM."
  (lode-lock--check
   form ':conflict
   (list (list :indicator ':loser
               :validate  (lambda (value)
                            (handler-case
                                (progn (form->lode-requirement value) t)
                              (lode-lock-format-error () nil)))
               :required  t)
         (list :indicator ':winner
               :validate  (lambda (value)
                            (handler-case
                                (progn (form->lode-requirement value) t)
                              (lode-lock-format-error () nil)))
               :required  t)))
  (make-instance 'lode-lock-conflict
                 :loser  (form->lode-requirement (record-property form ':loser))
                 :winner (form->lode-requirement (record-property form ':winner))))

(-> lode-lock-conflict->form (lode-lock-conflict) list)
(defun lode-lock-conflict->form (conflict)
  "Return CONFLICT as a portable readable form."
  (list :conflict
        :loser (lode-requirement->form (lode-lock-conflict-loser conflict))
        :winner (lode-requirement->form (lode-lock-conflict-winner conflict))))

(-> form->lode-lock-entry (t) lode-lock-entry)
(defun form->lode-lock-entry (form)
  "Return the lock entry described by FORM."
  (lode-lock--check
   form ':plugin
   (list (list :indicator ':name
               :validate  #'non-empty-string-p
               :required  t)
         (list :indicator ':source
               :validate  #'non-empty-string-p
               :required  t)
         (list :indicator ':ref
               :validate  #'lode-lock--ref-p)
         (list :indicator ':commit
               :validate  #'non-empty-string-p
               :required  t)
         (list :indicator ':checkout
               :validate  #'non-empty-string-p
               :required  t)
         (list :indicator ':dependencies
               :validate  #'listp
               :required  t)
         (list :indicator ':winner
               :validate  (lambda (value)
                            (or (null value)
                                (handler-case
                                    (progn (form->lode-requirement value) t)
                                  (lode-lock-format-error () nil)))))
         (list :indicator ':conflicts
               :validate  #'listp
               :required  t)))
  (let ((source (copy-seq (record-property form ':source)))
        (commit (copy-seq (record-property form ':commit))))
    (make-instance
     'lode-lock-entry
     :name         (copy-seq (record-property form ':name))
     :source       source
     :ref          (copy-tree (record-property form ':ref))
     :identity     (make-instance 'lode-identity :source source :commit commit)
     :checkout     (copy-seq (record-property form ':checkout))
     :dependencies (mapcar #'form->lode-lock-dependency
                           (record-property form ':dependencies))
     :winner       (let ((winner (record-property form ':winner)))
                     (and winner (form->lode-requirement winner)))
     :conflicts    (mapcar #'form->lode-lock-conflict
                           (record-property form ':conflicts)))))

(-> lode-lock-entry->form (lode-lock-entry) list)
(defun lode-lock-entry->form (entry)
  "Return ENTRY as a portable readable form."
  (let ((identity (lode-lock-entry-identity entry)))
    (list :plugin
          :name (copy-seq (lode-lock-entry-name entry))
          :source       (copy-seq (lode-lock-entry-source entry))
          :ref          (copy-tree (lode-lock-entry-ref entry))
          :commit       (copy-seq (lode-identity-commit identity))
          :checkout     (copy-seq (lode-lock-entry-checkout entry))
          :dependencies (mapcar #'lode-lock-dependency->form
                                (lode-lock-entry-dependencies entry))
          :winner       (let ((winner (lode-lock-entry-winner entry)))
                          (and winner (lode-requirement->form winner)))
          :conflicts    (mapcar #'lode-lock-conflict->form
                                (lode-lock-entry-conflicts entry)))))

(-> lode-lock->form (lode-lock) list)
(defun lode-lock->form (lock)
  "Return LOCK as the whole readable file form."
  (list :plugins-lock
        :version (lode-lock-version lock)
        :plugins (mapcar #'lode-lock-entry->form
                         (lode-lock-entries lock))))

(-> form->lode-lock (t) lode-lock)
(defun form->lode-lock (form)
  "Return the lode lock described by FORM."
  (multiple-value-bind (valid-p reason)
      (record-check form
                    :tag              ':plugins-lock
                    :versions         (list *lode-lock-version*)
                    :fields           (list (list :indicator ':plugins
                                                  :validate  #'listp
                                                  :required  t))
                    :allow-other-keys nil)
    (unless valid-p
      (lode-lock--format-error form reason)))
  (let* ((entries (mapcar #'form->lode-lock-entry
                          (record-property form ':plugins)))
         (names   (mapcar #'lode-lock-entry-name entries)))
    (unless (= (length names)
               (length (remove-duplicates names :test #'string=)))
      (lode-lock--format-error form "lode names must be unique"))
    (make-instance 'lode-lock :entries entries)))

(-> lode-lock-form-p (t) boolean)
(defun lode-lock-form-p (form)
  "Return true when FORM is one complete supported lode lock."
  (handler-case
      (progn (form->lode-lock form) t)
    (lode-lock-format-error () nil)))

(-> lode-lock-p (t) boolean)
(defun lode-lock-p (value)
  "Return true when VALUE is a lode lock."
  (typep value 'lode-lock))

(-> lode-lock-empty-p (lode-lock) boolean)
(defun lode-lock-empty-p (lock)
  "Return true when LOCK holds no lode entries."
  (null (lode-lock-entries lock)))

(-> lode-lock-entry-find (lode-lock string) (option lode-lock-entry))
(defun lode-lock-entry-find (lock name)
  "Return LOCK's entry named NAME, or NIL."
  (find name (lode-lock-entries lock)
        :test #'string=
        :key  #'lode-lock-entry-name))

(-> lode-lock-path (configuration) pathname)
(defun lode-lock-path (configuration)
  "Return CONFIGURATION's lode lock pathname under the state root."
  (merge-pathnames "plugins.lock" (config :state-root configuration)))

(-> lode-lock-read (pathname) lode-lock)
(defun lode-lock-read (pathname)
  "Read the lode lock at PATHNAME. A missing file is an empty lock."
  (if (not (probe-file pathname))
      (make-instance 'lode-lock)
      (handler-case
          (multiple-value-bind (form sole-form-p)
              (snapshot-read pathname)
            (unless sole-form-p
              (lode-lock--format-error form
                                         "the lock must contain exactly one form"))
            (form->lode-lock form))
        (lode-lock-format-error (condition)
          (error 'lode-lock-format-error
                 :message   (autolith-error-message condition)
                 :pathname  pathname
                 :operation ':read
                 :form      (lode-lock-format-error-form condition)
                 :reason    (lode-lock-format-error-reason condition)
                 :cause     condition))
        (store-error (cause)
          (error 'lode-lock-error
                 :message   (format nil "Could not read the lode lock: ~A" cause)
                 :pathname  pathname
                 :operation ':read
                 :cause     cause))
        (error (cause)
          (error 'lode-lock-error
                 :message   (format nil "Could not read the lode lock: ~A" cause)
                 :pathname  pathname
                 :operation ':read
                 :cause     cause)))))

(-> lode-lock-write (lode-lock pathname) pathname)
(defun lode-lock-write (lock pathname)
  "Atomically write LOCK to PATHNAME and return the pathname."
  (let ((form (lode-lock->form lock)))
    (unless (lode-lock-form-p form)
      (lode-lock--format-error form
                                 "the lock data does not round-trip"))
    (handler-case
        (progn
          (snapshot-write pathname form :mode #o600)
          pathname)
      (store-error (cause)
        (error 'lode-lock-error
               :message   (format nil "Could not write the lode lock: ~A" cause)
               :pathname  pathname
               :operation ':write
               :cause     cause)))))

(-> lode-lock-load (configuration) lode-lock)
(defun lode-lock-load (configuration)
  "Read CONFIGURATION's lode lock."
  (lode-lock-read (lode-lock-path configuration)))

(-> lode-lock-save (configuration lode-lock) pathname)
(defun lode-lock-save (configuration lock)
  "Write LOCK to CONFIGURATION's state root."
  (lode-lock-write lock (lode-lock-path configuration)))

(defmethod print-object ((lock lode-lock) stream)
  "Print LOCK with its version and entry count."
  (print-unreadable-object (lock stream :type t)
    (format stream "version ~D, ~D lode~:P"
            (lode-lock-version lock)
            (length (lode-lock-entries lock)))))
