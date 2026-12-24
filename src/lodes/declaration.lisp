(in-package #:autolith)

;;;; -- Lode Declarations --

(define-condition lode-declaration-error (configuration-error)
  ((system
    :initarg       :system
    :initform      nil
    :reader        lode-declaration-error-system
    :type          (option string)
    :documentation "The system name of the rejected declaration, when known.")
   (field
    :initarg       :field
    :reader        lode-declaration-error-field
    :type          keyword
    :documentation "The declaration field that failed validation.")
   (pathname
    :initarg       :pathname
    :initform      nil
    :reader        lode-declaration-error-pathname
    :type          (option pathname)
    :documentation "The executable initialization pathname, when known."))
  (:documentation "A lode declaration is invalid or was made outside initialization.")
  (:report
   (lambda (condition stream)
     (format stream "Invalid lode declaration~@[ for ~S~]~@[ at ~A~] in ~S: ~A"
             (lode-declaration-error-system condition)
             (lode-declaration-error-pathname condition)
             (lode-declaration-error-field condition)
             (autolith-error-message condition)))))

(define-condition lode-source-conflict (lode-declaration-error)
  ((registered-manifest
    :initarg       :registered-manifest
    :reader        lode-source-conflict-registered-manifest
    :type          (option pathname)
    :documentation "The manifest associated with the registered ASDF system, when known.")
   (declared-location
    :initarg       :declared-location
    :reader        lode-source-conflict-declared-location
    :type          pathname
    :documentation "The fetched location of the declared source."))
  (:documentation "A registered ASDF system has a different manifest origin from its declaration."))

(defclass lode-declaration ()
  ((system
    :initarg       :system
    :reader        lode-declaration-system
    :type          non-empty-string
    :documentation "The ASDF system name this declaration names.")
   (source
    :initarg       :source
    :reader        lode-declaration-source
    :type          list
    :documentation "The detached generic source specification.")
   (trust
    :initarg       :trust
    :initform      ':guest
    :reader        lode-declaration-trust
    :type          (member :guest :host)
    :documentation "The image in which the lode may run.")
   (permissions
    :initarg       :permissions
    :initform      nil
    :reader        lode-declaration--permissions
    :type          list
    :documentation "The sandbox capabilities requested by this declaration.")
   (config
    :initarg       :config
    :initform      nil
    :reader        lode-declaration-config
    :type          (option (or function symbol))
    :documentation "The retained configuration hook, as a function or a symbol.")
   (declaration-pathname
    :initarg       :declaration-pathname
    :initform      nil
    :reader        lode-declaration-pathname
    :type          (option pathname)
    :documentation "The executable initialization file that declared this lode.")
   (registration-source
    :initarg       :registration-source
    :reader        lode-declaration-registration-source
    :type          registration-source-designator
    :documentation "The registration source bound while this declaration was made."))
  (:documentation "One immutable lode declaration recorded in load order.

A declaration names a system and its source. It does not choose between
duplicate declarations, resolve a source, load a system, or grant permission."))

(defvar *lode-declarations* nil
  "Recorded lode declarations in executable initialization load order.")

(defvar *lode-declaration-lock* (make-lock "Autolith lode declarations")
  "The lock protecting the recorded lode declarations.")

(-> lode-declaration-p (t) boolean)
(defun lode-declaration-p (value)
  "Return true when VALUE is a lode declaration."
  (typep value 'lode-declaration))

(-> lode-declaration-permissions (lode-declaration) list)
(defun lode-declaration-permissions (declaration)
  "Return a detached copy of the permissions requested by DECLARATION."
  (lode--source-spec-copy (lode-declaration--permissions declaration)))

(-> lode-permissions-grant (string list) list)
(defun lode-permissions-grant (system permissions)
  "Return a session grant request for SYSTEM, or NIL for empty PERMISSIONS."
  (when permissions
    (list :read-roots           (getf permissions ':read-roots)
          :write-roots          (getf permissions ':write-roots)
          :network              (getf permissions ':network)
          :network-domains      (getf permissions ':network-domains)
          :allow-metadata-write (getf permissions ':allow-metadata-write)
          :unrestricted-p       nil
          :scope                ':session
          :reason               (format nil "Lode ~S: ~A" system
                                        (getf permissions ':reason "Declared permissions")))))

(-> lode--permissions-valid-p (string t) boolean)
(defun lode--permissions-valid-p (system permissions)
  "Return true if PERMISSIONS requests only supported sandbox capabilities for SYSTEM."
  (or (null permissions)
      (and (proper-list-p permissions)
           (evenp (length permissions))
           (let ((keys (loop for key in permissions by #'cddr collect key)))
             (and (subsetp keys '(:read-roots :write-roots :network :network-domains
                                  :allow-metadata-write :reason))
                  (= (length keys) (length (remove-duplicates keys)))
                  (or (not (member ':reason keys))
                      (non-empty-string-p (getf permissions ':reason)))))
           (sandbox-grant-p (lode-permissions-grant system permissions)))))

(-> declare-lode
    (&key (:system t) (:source t) (:config t) (:trust t) (:permissions t))
    lode-declaration)
(defun declare-lode (&key system source config (trust ':guest) permissions)
  "Record one lode declaration while executable initialization loads.

SYSTEM is an ASDF system name. SOURCE is a generic source specification.
CONFIG is an optional function or fbound symbol retained without being called.
TRUST selects the sandboxed :guest image by default. Use :host for trusted code.
PERMISSIONS is a plist of requested sandbox capabilities and an optional :reason.
The declaration pathname and registration source come from the active
initialization context. The declaration is appended in load order. The call
does not eliminate duplicates, resolve the source, or load the system."
  (unless *user-init-loading-p*
    (error 'lode-declaration-error
           :message  "A lode declaration is accepted only while executable initialization loads."
           :field    ':context
           :system   (and (non-empty-string-p system) (copy-seq system))
           :pathname (and *user-init-pathname* (pathname *user-init-pathname*))))
  (let ((pathname (and *user-init-pathname* (pathname *user-init-pathname*))))
    (unless (non-empty-string-p system)
      (error 'lode-declaration-error
             :message  (format nil "A lode declaration needs a nonempty system name, not ~S."
                               system)
             :field    ':system
             :pathname pathname))
    (let ((checked
            (handler-case
                (lode-source-spec-check source)
              (lode-declaration-error (condition)
                (error 'lode-declaration-error
                       :message  (autolith-error-message condition)
                       :field    (lode-declaration-error-field condition)
                       :system   (copy-seq system)
                       :pathname pathname)))))
      (unless (or (null config)
                  (functionp config)
                  (and (symbolp config) (fboundp config)))
        (error 'lode-declaration-error
               :message
               (format nil "A lode configuration hook must be a function or an fbound symbol, not ~S."
                       config)
               :field    ':config
               :system   (copy-seq system)
               :pathname pathname))
      (unless (member trust '(:guest :host))
        (error 'lode-declaration-error
               :message  "The trust tier must be :guest or :host."
               :field    ':trust
               :system   (copy-seq system)
               :pathname pathname))
      (unless (lode--permissions-valid-p system permissions)
        (error 'lode-declaration-error
               :message  "Specify a valid sandbox request with unique capability keys and an optional reason."
               :field    ':permissions
               :system   (copy-seq system)
               :pathname pathname))
      (let ((declaration
              (make-instance 'lode-declaration
                             :system               (copy-seq system)
                             :source               (lode--source-spec-copy checked)
                             :config               config
                             :trust                trust
                             :permissions          (lode--source-spec-copy permissions)
                             :declaration-pathname pathname
                             :registration-source  (current-registration-source))))
        (with-extension-registry-transaction
          (with-lock-held (*lode-declaration-lock*)
            (setf *lode-declarations*
                  (append *lode-declarations* (list declaration)))))
        declaration))))

(-> lode-declaration-list () list)
(defun lode-declaration-list ()
  "Return the recorded lode declarations in load order."
  (with-extension-registry-transaction
    (with-lock-held (*lode-declaration-lock*)
      (copy-list *lode-declarations*))))

(-> lode--registry-snapshot () list)
(defun lode--registry-snapshot ()
  "Return the exact recorded lode declarations for lifecycle restoration."
  (with-extension-registry-transaction
    (with-lock-held (*lode-declaration-lock*)
      (copy-list *lode-declarations*))))

(-> lode--registry-restore (list) null)
(defun lode--registry-restore (snapshot)
  "Restore the exact lode declarations in SNAPSHOT."
  (with-extension-registry-transaction
    (with-lock-held (*lode-declaration-lock*)
      (setf *lode-declarations* (copy-list snapshot))))
  nil)

(-> lode--remove-registration-source (registration-source-designator) list)
(defun lode--remove-registration-source (source)
  "Remove the lode declarations that came from SOURCE and return them."
  (let ((source (registration-source-coerce source)))
    (with-extension-registry-transaction
      (with-lock-held (*lode-declaration-lock*)
        (let ((removed nil))
          (setf *lode-declarations*
                (remove-if (lambda (declaration)
                             (when (eq source
                                       (lode-declaration-registration-source declaration))
                               (push declaration removed)
                               t))
                           *lode-declarations*))
          (nreverse removed))))))

(defmethod print-object ((declaration lode-declaration) stream)
  "Print DECLARATION with its system, source kind, and source location."
  (print-unreadable-object (declaration stream :type t)
    (format stream "~S ~S ~S"
            (lode-declaration-system declaration)
            (lode-source-kind (lode-declaration-source declaration))
            (lode-source-location (lode-declaration-source declaration)))))
