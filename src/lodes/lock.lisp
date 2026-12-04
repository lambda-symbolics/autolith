(in-package #:autolith)

;;;; -- Lode Lock --
;;;;
;;;; The lock records one entry per resolved lode name: the chosen source,
;;;; revision, version and checkout, the requirers that constrained it, the
;;;; strengths that the choice satisfies, and the rejected alternatives with
;;;; their reasons. The readable form is portable data and the file is
;;;; published atomically.

(defparameter *lode-lock-version* 2
  "The supported readable lode lock format version.")

(deftype lode-requirement-scope ()
  "The precedence scopes a lode requirement can come from."
  '(member :user :global :site :project :plugin))


;;;; -- Lock Records --

(defclass lode-lock-requirer ()
  ((scope
    :initarg       :scope
    :reader        lode-lock-requirer-scope
    :type          lode-requirement-scope
    :documentation "The precedence scope that made this requirement.")
   (requester
    :initarg       :requester
    :initform      nil
    :reader        lode-lock-requirer-requester
    :type          (option non-empty-string)
    :documentation "The lode name for a lode-scope requirement.")
   (min-version
    :initarg       :min-version
    :initform      nil
    :reader        lode-lock-requirer-min-version
    :type          (option non-empty-string)
    :documentation "The lowest version this requirer accepts, when it names one."))
  (:documentation "One requirement that constrained a resolved lode."))

(defclass lode-lock-rejection ()
  ((revision
    :initarg       :revision
    :reader        lode-lock-rejection-revision
    :type          non-empty-string
    :documentation "The revision of the rejected alternative.")
   (version
    :initarg       :version
    :initform      nil
    :reader        lode-lock-rejection-version
    :type          (option non-empty-string)
    :documentation "The version of the rejected alternative, when it names one.")
   (reason
    :initarg       :reason
    :reader        lode-lock-rejection-reason
    :type          non-empty-string
    :documentation "Why resolution did not select this alternative."))
  (:documentation "One alternative that resolution rejected, with its reason."))

(defclass lode-lock-record ()
  ((name
    :initarg       :name
    :reader        lode-lock-record-name
    :type          non-empty-string
    :documentation "The resolved lode system name.")
   (kind
    :initarg       :kind
    :reader        lode-lock-record-kind
    :type          keyword
    :documentation "The source kind of the resolved lode.")
   (location
    :initarg       :location
    :reader        lode-lock-record-location
    :type          non-empty-string
    :documentation "The source location of the resolved lode.")
   (revision
    :initarg       :revision
    :reader        lode-lock-record-revision
    :type          non-empty-string
    :documentation "The exact revision that resolution selected.")
   (version
    :initarg       :version
    :initform      nil
    :reader        lode-lock-record-version
    :type          (option non-empty-string)
    :documentation "The selected version, when the source names one.")
   (checkout
    :initarg       :checkout
    :initform      nil
    :reader        lode-lock-record-checkout
    :type          (option non-empty-string)
    :documentation "The checkout path of a materialized revision, or NIL for a live source.")
   (requirers
    :initarg       :requirers
    :initform      nil
    :reader        lode-lock-record-requirers
    :type          list
    :documentation "The requirements that constrained the choice.")
   (strengths
    :initarg       :strengths
    :initform      nil
    :reader        lode-lock-record-strengths
    :type          list
    :documentation "The requirement strengths that the choice satisfies.")
   (rejected
    :initarg       :rejected
    :initform      nil
    :reader        lode-lock-record-rejected
    :type          list
    :documentation "The rejected alternatives, each with its reason."))
  (:documentation "One resolved lode in the lock."))

(defclass lode-lock ()
  ((version
    :initarg       :version
    :initform      *lode-lock-version*
    :reader        lode-lock-version
    :type          integer
    :documentation "The lock format version.")
   (records
    :initarg       :records
    :initform      nil
    :reader        lode-lock-records
    :type          list
    :documentation "All resolved lodes, one record per name."))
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


;;;; -- Predicates --

(-> lode-requirement-scope-p (t) boolean)
(defun lode-requirement-scope-p (value)
  "Return true when VALUE names a lode requirement scope."
  (and (typep value 'lode-requirement-scope) t))

(-> lode-lock-requirer-p (t) boolean)
(defun lode-lock-requirer-p (value)
  "Return true when VALUE is a lock requirer."
  (typep value 'lode-lock-requirer))

(-> lode-lock-rejection-p (t) boolean)
(defun lode-lock-rejection-p (value)
  "Return true when VALUE is a lock rejection."
  (typep value 'lode-lock-rejection))

(-> lode-lock-record-p (t) boolean)
(defun lode-lock-record-p (value)
  "Return true when VALUE is a resolved lock record."
  (typep value 'lode-lock-record))

(-> lode-lock-p (t) boolean)
(defun lode-lock-p (value)
  "Return true when VALUE is a lode lock."
  (typep value 'lode-lock))

(-> lode-lock-empty-p (lode-lock) boolean)
(defun lode-lock-empty-p (lock)
  "Return true when LOCK holds no lode records."
  (null (lode-lock-records lock)))


;;;; -- Readable Forms --

(-> lode-lock--string-copy ((option string)) (option string))
(defun lode-lock--string-copy (value)
  "Return a detached copy of VALUE, or NIL."
  (and value (copy-seq value)))

(-> lode-lock--optional-string-p (t) boolean)
(defun lode-lock--optional-string-p (value)
  "Return true when VALUE is NIL or a nonempty string."
  (or (null value) (non-empty-string-p value)))

(-> lode-lock-requirer->form (lode-lock-requirer) list)
(defun lode-lock-requirer->form (requirer)
  "Return REQUIRER as a portable readable form."
  (list :requirer
        :scope (lode-lock-requirer-scope requirer)
        :requester (lode-lock--string-copy (lode-lock-requirer-requester requirer))
        :min-version (lode-lock--string-copy (lode-lock-requirer-min-version requirer))))

(-> lode-lock-rejection->form (lode-lock-rejection) list)
(defun lode-lock-rejection->form (rejection)
  "Return REJECTION as a portable readable form."
  (list :rejected
        :revision (copy-seq (lode-lock-rejection-revision rejection))
        :version (lode-lock--string-copy (lode-lock-rejection-version rejection))
        :reason (copy-seq (lode-lock-rejection-reason rejection))))

(-> lode-lock-record->form (lode-lock-record) list)
(defun lode-lock-record->form (record)
  "Return RECORD as a portable readable form."
  (list :record
        :name (copy-seq (lode-lock-record-name record))
        :kind (lode-lock-record-kind record)
        :location (copy-seq (lode-lock-record-location record))
        :revision (copy-seq (lode-lock-record-revision record))
        :version (lode-lock--string-copy (lode-lock-record-version record))
        :checkout (lode-lock--string-copy (lode-lock-record-checkout record))
        :requirers (mapcar #'lode-lock-requirer->form
                           (lode-lock-record-requirers record))
        :strengths (mapcar #'copy-seq (lode-lock-record-strengths record))
        :rejected (mapcar #'lode-lock-rejection->form
                          (lode-lock-record-rejected record))))

(-> lode-lock->form (lode-lock) list)
(defun lode-lock->form (lock)
  "Return LOCK as a portable readable form."
  (list :plugins-lock
        :version (lode-lock-version lock)
        :records (mapcar #'lode-lock-record->form (lode-lock-records lock))))

(-> lode-lock--format-error (t string) null)
(defun lode-lock--format-error (form reason)
  "Signal a typed malformed-lock condition for FORM and REASON."
  (error 'lode-lock-format-error
         :message   reason
         :operation ':validate
         :form      form
         :reason    reason))

(-> lode-lock--check (t t list) null)
(defun lode-lock--check (form tag fields)
  "Signal a format condition unless FORM passes RECORD-CHECK for TAG and FIELDS."
  (multiple-value-bind (valid-p reason)
      (record-check form
                    :tag              tag
                    :fields           fields
                    :allow-other-keys nil)
    (unless valid-p
      (lode-lock--format-error form reason))))

(-> lode-lock--requirer-form-valid-p (t) boolean)
(defun lode-lock--requirer-form-valid-p (form)
  "Return true when FORM is one complete lock requirer form."
  (handler-case
      (progn
          (lode-lock--check form ':requirer
                            (list (list :indicator ':scope
                                        :validate  #'lode-requirement-scope-p
                                        :required  t)
                                  (list :indicator ':requester
                                        :validate  #'lode-lock--optional-string-p)
                                  (list :indicator ':min-version
                                        :validate  #'lode-lock--optional-string-p)))
          (let ((scope     (getf (rest form) ':scope))
                (requester (getf (rest form) ':requester)))
            (if (eq scope ':plugin)
                (non-empty-string-p requester)
                (null requester))))
      (lode-lock-format-error () nil)))

(-> lode-lock--rejection-form-valid-p (t) boolean)
(defun lode-lock--rejection-form-valid-p (form)
  "Return true when FORM is one complete lock rejection form."
  (handler-case
      (progn
          (lode-lock--check form ':rejected
                            (list (list :indicator ':revision
                                        :validate  #'non-empty-string-p
                                        :required  t)
                                  (list :indicator ':version
                                        :validate  #'lode-lock--optional-string-p)
                                  (list :indicator ':reason
                                        :validate  #'non-empty-string-p
                                        :required  t)))
          t)
      (lode-lock-format-error () nil)))

(-> lode-lock--record-form-valid-p (t) boolean)
(defun lode-lock--record-form-valid-p (form)
  "Return true when FORM is one complete resolved lock record form."
  (handler-case
      (progn
        (lode-lock--check form ':record
                          (list (list :indicator ':name
                                      :validate  #'non-empty-string-p
                                      :required  t)
                                (list :indicator ':kind
                                      :validate  #'keywordp
                                      :required  t)
                                (list :indicator ':location
                                      :validate  #'non-empty-string-p
                                      :required  t)
                                (list :indicator ':revision
                                      :validate  #'non-empty-string-p
                                      :required  t)
                                  (list :indicator ':version
                                        :validate  #'lode-lock--optional-string-p)
                                  (list :indicator ':checkout
                                        :validate  #'lode-lock--optional-string-p)
                                  (list :indicator ':requirers
                                        :validate  (lambda (requirers)
                                                     (and (proper-list-p requirers)
                                                          (every #'lode-lock--requirer-form-valid-p
                                                                 requirers)))
                                        :required  t)
                                  (list :indicator ':strengths
                                        :validate  (lambda (strengths)
                                                     (and (proper-list-p strengths)
                                                          (every #'non-empty-string-p strengths)))
                                        :required  t)
                                  (list :indicator ':rejected
                                        :validate  (lambda (rejected)
                                                     (and (proper-list-p rejected)
                                                          (every #'lode-lock--rejection-form-valid-p
                                                                 rejected)))
                                        :required  t)))
          t)
      (lode-lock-format-error () nil)))

(-> lode-lock--record-forms-valid-p (t) boolean)
(defun lode-lock--record-forms-valid-p (forms)
  "Return true when FORMS are complete record forms with unique names."
  (and (proper-list-p forms)
       (every #'lode-lock--record-form-valid-p forms)
       (let ((names (mapcar (lambda (form) (getf (rest form) ':name)) forms)))
         (and (= (length names)
                 (length (remove-duplicates names :test #'string=)))
              t))))


;;;; -- Form Readers --

(-> form->lode-lock-requirer (t) lode-lock-requirer)
(defun form->lode-lock-requirer (form)
  "Return the lock requirer that FORM describes."
  (unless (lode-lock--requirer-form-valid-p form)
    (lode-lock--format-error form "the requirer form is incomplete or invalid"))
  (let ((options (rest form)))
    (make-instance 'lode-lock-requirer
                   :scope       (getf options ':scope)
                   :requester   (lode-lock--string-copy (getf options ':requester))
                   :min-version (lode-lock--string-copy (getf options ':min-version)))))

(-> form->lode-lock-rejection (t) lode-lock-rejection)
(defun form->lode-lock-rejection (form)
  "Return the lock rejection that FORM describes."
  (unless (lode-lock--rejection-form-valid-p form)
    (lode-lock--format-error form "the rejection form is incomplete or invalid"))
  (let ((options (rest form)))
    (make-instance 'lode-lock-rejection
                   :revision (copy-seq (getf options ':revision))
                   :version  (lode-lock--string-copy (getf options ':version))
                   :reason   (copy-seq (getf options ':reason)))))

(-> form->lode-lock-record (t) lode-lock-record)
(defun form->lode-lock-record (form)
  "Return the resolved lock record that FORM describes."
  (unless (lode-lock--record-form-valid-p form)
    (lode-lock--format-error form "the record form is incomplete or invalid"))
  (let ((options (rest form)))
    (make-instance 'lode-lock-record
                   :name      (copy-seq (getf options ':name))
                   :kind      (getf options ':kind)
                   :location  (copy-seq (getf options ':location))
                   :revision  (copy-seq (getf options ':revision))
                   :version   (lode-lock--string-copy (getf options ':version))
                   :checkout  (lode-lock--string-copy (getf options ':checkout))
                   :requirers (mapcar #'form->lode-lock-requirer
                                      (getf options ':requirers))
                   :strengths (mapcar #'copy-seq (getf options ':strengths))
                   :rejected  (mapcar #'form->lode-lock-rejection
                                      (getf options ':rejected)))))

(-> form->lode-lock (t) lode-lock)
(defun form->lode-lock (form)
  "Return the lode lock that FORM describes."
  (unless (and (consp form) (eq (first form) ':plugins-lock))
    (lode-lock--format-error form "the form is not a plugins lock"))
  (let ((options (rest form)))
    (multiple-value-bind (valid-p reason)
        (record-check form
                      :tag              ':plugins-lock
                      :versions         (list *lode-lock-version*)
                      :fields           (list (list :indicator ':records
                                                    :validate  #'lode-lock--record-forms-valid-p
                                                    :required  t))
                      :allow-other-keys nil)
      (unless valid-p
        (lode-lock--format-error form reason)))
    (make-instance 'lode-lock
                   :version (getf options ':version)
                   :records (mapcar #'form->lode-lock-record
                                    (getf options ':records)))))

(-> lode-lock-form-p (t) boolean)
(defun lode-lock-form-p (form)
  "Return true when FORM is one complete supported lode lock."
  (handler-case
      (progn (form->lode-lock form) t)
    (lode-lock-format-error () nil)))


;;;; -- Queries --

(-> lode-lock-record-find (lode-lock string) (option lode-lock-record))
(defun lode-lock-record-find (lock name)
  "Return LOCK's record named NAME, or NIL."
  (find name (lode-lock-records lock)
        :test #'string=
        :key  #'lode-lock-record-name))


;;;; -- Lock Files --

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
      (lode-lock--format-error form "the lock data does not round-trip"))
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
  "Print LOCK with its version and record count."
  (print-unreadable-object (lock stream :type t)
    (format stream "version ~D, ~D lode~:P"
            (lode-lock-version lock)
            (length (lode-lock-records lock)))))
