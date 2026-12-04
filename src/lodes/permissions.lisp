(in-package #:autolith)

;;;; -- Lode Permissions --
;;;;
;;;; A permission approves one source for one system. A pinned permission
;;;; approves one exact revision. A live permission covers its location and
;;;; follows whatever revision that location holds. Both cover the capability
;;;; set they list. A new revision of a pinned source and a grown capability set
;;;; both ask again.


;;;; -- Permission Records --

(defparameter *lode-permissions-version* 1
  "The supported readable lode permission store format version.")

(deftype lode-permission-kind ()
  "The lifetime of one lode permission."
  '(member :pinned :live))

(defclass lode-permission ()
  ((system
    :initarg       :system
    :reader        lode-permission-system
    :type          non-empty-string
    :documentation "The lode system name this permission approves.")
   (source
    :initarg       :source
    :reader        lode-permission-source
    :type          non-empty-string
    :documentation "The source location this permission approves.")
   (revision
    :initarg       :revision
    :initform      nil
    :reader        lode-permission-revision
    :type          (option non-empty-string)
    :documentation "The exact approved revision of a pinned source, or NIL when it is live.")
   (capabilities
    :initarg       :capabilities
    :initform      nil
    :reader        lode-permission-capabilities
    :type          list
    :documentation "The approved capability names.")
   (kind
    :initarg       :kind
    :initform      ':pinned
    :reader        lode-permission-kind
    :type          lode-permission-kind
    :documentation "Whether this permission pins one revision or covers a live location."))
  (:documentation "One approved lode source."))

(defclass lode-permissions ()
  ((version
    :initarg       :version
    :initform      *lode-permissions-version*
    :reader        lode-permissions-version
    :type          integer
    :documentation "The permission store format version.")
   (permissions
    :initarg       :permissions
    :initform      nil
    :reader        lode-permissions-permissions
    :type          list
    :documentation "All approved sources, one record per system and source."))
  (:documentation "The approved lode sources stored under the state root."))

(define-condition lode-permissions-error (autolith-error)
  ((pathname
    :initarg       :pathname
    :initform      nil
    :reader        lode-permissions-error-pathname
    :type          (option pathname)
    :documentation "The permission store pathname related to the failure.")
   (operation
    :initarg       :operation
    :reader        lode-permissions-error-operation
    :type          keyword
    :documentation "The read, write, or validate operation that failed.")
   (cause
    :initarg       :cause
    :initform      nil
    :reader        lode-permissions-error-cause
    :type          t
    :documentation "The underlying storage or reader condition, if present."))
  (:documentation "A lode permission store read or write failed.")
  (:report
   (lambda (condition stream)
     (format stream "Lode permissions ~A failed~@[ at ~A~]: ~A"
             (lode-permissions-error-operation condition)
             (lode-permissions-error-pathname condition)
             (autolith-error-message condition)))))

(define-condition lode-permissions-format-error (lode-permissions-error)
  ((form
    :initarg       :form
    :reader        lode-permissions-format-error-form
    :type          t
    :documentation "The malformed form.")
   (reason
    :initarg       :reason
    :reader        lode-permissions-format-error-reason
    :type          string
    :documentation "The exact structural problem."))
  (:documentation "The lode permission data does not have the supported shape.")
  (:report
   (lambda (condition stream)
     (format stream "Malformed lode permissions~@[ at ~A~]: ~A"
             (lode-permissions-error-pathname condition)
             (lode-permissions-format-error-reason condition)))))


;;;; -- Predicates and Queries --

(-> lode-permission-p (t) boolean)
(defun lode-permission-p (value)
  "Return true when VALUE is a lode permission."
  (typep value 'lode-permission))

(-> lode-permissions-p (t) boolean)
(defun lode-permissions-p (value)
  "Return true when VALUE is a lode permission store."
  (typep value 'lode-permissions))

(-> lode-permissions-find (lode-permissions &key (:system string) (:source string)) (option lode-permission))
(defun lode-permissions-find (permissions &key system source)
  "Return the permission of PERMISSIONS that approves SOURCE for SYSTEM, or NIL."
  (find-if (lambda (permission)
             (and (string= system (lode-permission-system permission))
                  (string= source (lode-permission-source permission))))
           (lode-permissions-permissions permissions)))

(-> lode-permission-covers-p (lode-permission list) boolean)
(defun lode-permission-covers-p (permission capabilities)
  "Return true when PERMISSION approves every requested CAPABILITY.

Capability names compare with STRING-EQUAL."
  (let ((approved (lode-permission-capabilities permission)))
    (every (lambda (capability)
             (and (member capability approved :test #'string-equal) t))
           capabilities)))


;;;; -- Checks --

(-> lode-permission-check
    (lode-permissions &key (:system non-empty-string)
                              (:source non-empty-string)
                              (:revision (option non-empty-string))
                              (:capabilities list))
    (values boolean (option keyword)))
(defun lode-permission-check (permissions &key system source revision capabilities)
  "Return whether PERMISSIONS approves the requested source and why.

The second value is NIL when the request is approved. Otherwise it names the
reason to ask again: :missing, :revision-changed, or :capability-growth."
  (let ((permission (lode-permissions-find permissions
                                           :system system
                                           :source source)))
    (cond
      ((null permission)
       (values nil ':missing))
      ((eq (lode-permission-kind permission) ':pinned)
       (cond
         ((not (and revision
                    (lode-permission-revision permission)
                    (string= revision (lode-permission-revision permission))))
          (values nil ':revision-changed))
         ((lode-permission-covers-p permission capabilities)
          (values t nil))
         (t
          (values nil ':capability-growth))))
      (t
       (if (lode-permission-covers-p permission capabilities)
           (values t nil)
           (values nil ':capability-growth))))))


;;;; -- Approval --

(-> lode-permission-approve
    (lode-permissions &key (:system non-empty-string)
                              (:source non-empty-string)
                              (:revision (option non-empty-string))
                              (:capabilities list)
                              (:kind keyword))
    lode-permissions)
(defun lode-permission-approve (permissions &key system source revision capabilities kind)
  "Return PERMISSIONS with one approved source.

KIND is :pinned or :live. A pinned permission keeps REVISION; a live permission
covers its location and stores no revision."
  (let* ((kind       (or kind ':pinned))
         (revision   (and (eq kind ':pinned) revision))
         (existing   (lode-permissions-find permissions :system system :source source))
         (permission (make-instance 'lode-permission
                                    :system       system
                                    :source       source
                                    :revision     (and revision (copy-seq revision))
                                    :capabilities (mapcar #'copy-seq capabilities)
                                    :kind         kind)))
    (make-instance 'lode-permissions
                   :version     (lode-permissions-version permissions)
                   :permissions (if existing
                                    (substitute permission existing
                                                (lode-permissions-permissions permissions)
                                                :test #'eq)
                                    (append (lode-permissions-permissions permissions)
                                            (list permission))))))


;;;; -- Readable Forms --

(-> lode-permission->form (lode-permission) list)
(defun lode-permission->form (permission)
  "Return PERMISSION as a portable readable form."
  (list :permission
        :system (copy-seq (lode-permission-system permission))
        :source (copy-seq (lode-permission-source permission))
        :revision (let ((revision (lode-permission-revision permission)))
                    (and revision (copy-seq revision)))
        :kind (lode-permission-kind permission)
        :capabilities (mapcar #'copy-seq (lode-permission-capabilities permission))))

(-> lode-permissions->form (lode-permissions) list)
(defun lode-permissions->form (permissions)
  "Return PERMISSIONS as a portable readable form."
  (list :lode-permissions
        :version (lode-permissions-version permissions)
        :permissions (mapcar #'lode-permission->form
                             (lode-permissions-permissions permissions))))

(-> lode-permissions--format-error (t string) null)
(defun lode-permissions--format-error (form reason)
  "Signal a typed malformed-permission condition for FORM and REASON."
  (error 'lode-permissions-format-error
         :message   reason
         :operation ':validate
         :form      form
         :reason    reason))

(-> lode-permission--kind-p (t) boolean)
(defun lode-permission--kind-p (value)
  "Return true when VALUE names a lode permission kind."
  (and (typep value 'lode-permission-kind) t))

(-> lode-permission--capabilities-p (t) boolean)
(defun lode-permission--capabilities-p (value)
  "Return true when VALUE is a proper list of capability names."
  (and (proper-list-p value)
       (every (lambda (capability)
                (or (stringp capability) (keywordp capability)))
              value)
       t))

(-> lode-permissions--optional-string-p (t) boolean)
(defun lode-permissions--optional-string-p (value)
  "Return true when VALUE is NIL or a nonempty string."
  (or (null value) (non-empty-string-p value)))

(-> lode-permission--form-valid-p (t) boolean)
(defun lode-permission--form-valid-p (form)
  "Return true when FORM is one complete permission form."
  (and (record-check form
                     :tag              ':permission
                     :fields           (list (list :indicator ':system
                                                   :validate  #'non-empty-string-p
                                                   :required  t)
                                             (list :indicator ':source
                                                   :validate  #'non-empty-string-p
                                                   :required  t)
                                               (list :indicator ':revision
                                                     :validate  #'lode-permissions--optional-string-p)
                                             (list :indicator ':kind
                                                   :validate  #'lode-permission--kind-p
                                                   :required  t)
                                             (list :indicator ':capabilities
                                                   :validate  #'lode-permission--capabilities-p
                                                   :required  t))
                     :allow-other-keys nil)
       t))

(-> lode-permissions--permission-forms-valid-p (t) boolean)
(defun lode-permissions--permission-forms-valid-p (forms)
  "Return true when FORMS are complete permission forms with unique owners."
  (and (proper-list-p forms)
       (every #'lode-permission--form-valid-p forms)
       (let ((owners (mapcar (lambda (form)
                               (cons (getf (rest form) ':system)
                                     (getf (rest form) ':source)))
                             forms)))
         (and (= (length owners)
                 (length (remove-duplicates owners :test #'equal)))
              t))))


;;;; -- Form Readers --

(-> form->lode-permission (t) lode-permission)
(defun form->lode-permission (form)
  "Return the permission that FORM describes."
  (unless (lode-permission--form-valid-p form)
    (lode-permissions--format-error form "the permission form is incomplete or invalid"))
  (let ((options (rest form)))
    (make-instance 'lode-permission
                   :system       (copy-seq (getf options ':system))
                   :source       (copy-seq (getf options ':source))
                   :revision     (let ((revision (getf options ':revision)))
                                   (and revision (copy-seq revision)))
                   :capabilities (mapcar #'copy-seq (getf options ':capabilities))
                   :kind         (getf options ':kind))))

(-> form->lode-permissions (t) lode-permissions)
(defun form->lode-permissions (form)
  "Return the permission store that FORM describes."
  (unless (and (consp form) (eq (first form) ':lode-permissions))
    (lode-permissions--format-error form "the form is not a lode permission store"))
  (multiple-value-bind (valid-p reason)
      (record-check form
                    :tag              ':lode-permissions
                    :versions         (list *lode-permissions-version*)
                    :fields           (list (list :indicator ':permissions
                                                  :validate  #'lode-permissions--permission-forms-valid-p
                                                  :required  t))
                    :allow-other-keys nil)
    (unless valid-p
      (lode-permissions--format-error form reason)))
  (let ((options (rest form)))
    (make-instance 'lode-permissions
                   :version     (getf options ':version)
                   :permissions (mapcar #'form->lode-permission
                                        (getf options ':permissions)))))

(-> lode-permissions-form-p (t) boolean)
(defun lode-permissions-form-p (form)
  "Return true when FORM is one complete supported permission store."
  (handler-case
      (progn (form->lode-permissions form) t)
    (lode-permissions-format-error () nil)))


;;;; -- Permission Files --

(-> lode-permissions-path (configuration) pathname)
(defun lode-permissions-path (configuration)
  "Return CONFIGURATION's lode permission store pathname under the state root."
  (merge-pathnames "plugins.permissions" (config :state-root configuration)))

(-> lode-permissions-read (pathname) lode-permissions)
(defun lode-permissions-read (pathname)
  "Read the permission store at PATHNAME. A missing file approves nothing."
  (if (not (probe-file pathname))
      (make-instance 'lode-permissions)
      (handler-case
          (multiple-value-bind (form sole-form-p)
              (snapshot-read pathname)
            (unless sole-form-p
              (lode-permissions--format-error
               form "the permission store must contain exactly one form"))
            (form->lode-permissions form))
        (lode-permissions-format-error (condition)
          (error 'lode-permissions-format-error
                 :message   (autolith-error-message condition)
                 :pathname  pathname
                 :operation ':read
                 :form      (lode-permissions-format-error-form condition)
                 :reason    (lode-permissions-format-error-reason condition)
                 :cause     condition))
        (store-error (cause)
          (error 'lode-permissions-error
                 :message   (format nil "Could not read the lode permissions: ~A" cause)
                 :pathname  pathname
                 :operation ':read
                 :cause     cause))
        (error (cause)
          (error 'lode-permissions-error
                 :message   (format nil "Could not read the lode permissions: ~A" cause)
                 :pathname  pathname
                 :operation ':read
                 :cause     cause)))))

(-> lode-permissions-write (lode-permissions pathname) pathname)
(defun lode-permissions-write (permissions pathname)
  "Atomically write PERMISSIONS to PATHNAME and return the pathname."
  (let ((form (lode-permissions->form permissions)))
    (unless (lode-permissions-form-p form)
      (lode-permissions--format-error form
                                      "the permission data does not round-trip"))
    (handler-case
        (progn
          (snapshot-write pathname form :mode #o600)
          pathname)
      (store-error (cause)
        (error 'lode-permissions-error
               :message   (format nil "Could not write the lode permissions: ~A" cause)
               :pathname  pathname
               :operation ':write
               :cause     cause)))))

(-> lode-permissions-load (configuration) lode-permissions)
(defun lode-permissions-load (configuration)
  "Read CONFIGURATION's lode permission store."
  (lode-permissions-read (lode-permissions-path configuration)))

(-> lode-permissions-save (configuration lode-permissions) pathname)
(defun lode-permissions-save (configuration permissions)
  "Write PERMISSIONS to CONFIGURATION's state root."
  (lode-permissions-write permissions (lode-permissions-path configuration)))

(defmethod print-object ((permissions lode-permissions) stream)
  "Print PERMISSIONS with its record count."
  (print-unreadable-object (permissions stream :type t)
    (format stream "version ~D, ~D permission~:P"
            (lode-permissions-version permissions)
            (length (lode-permissions-permissions permissions)))))
