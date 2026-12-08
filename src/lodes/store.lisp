(in-package #:autolith)

;;;; -- Lode Store --

;; The lode store is computed from the state root. No function in this file
;; creates a directory. The distribution client creates checkouts when it fetches
;; a lode.

(-> lode-store-root (configuration) pathname)
(defun lode-store-root (configuration)
  "Return CONFIGURATION's per-user lode store root."
  (merge-pathnames "plugins/" (config :state-root configuration)))

(-> lode-store-checkout-root (configuration) pathname)
(defun lode-store-checkout-root (configuration)
  "Return the directory that holds lode checkouts."
  (merge-pathnames "checkouts/" (lode-store-root configuration)))

(-> lode-store--slug (string) string)
(defun lode-store--slug (value)
  "Return a filesystem-safe lowercase slug for VALUE.

Letters and digits are kept. Every run of other characters becomes one
hyphen. Leading and trailing hyphens are removed. An empty result keeps the
legacy word plugin."
  (let ((stream      (make-string-output-stream))
        (started-p   nil)
        (separator-p nil))
    (loop for character across value
          for lower = (char-downcase character)
          do (cond
               ((or (char<= #\a lower #\z)
                    (char<= #\0 lower #\9))
                (when (and separator-p started-p)
                  (write-char #\- stream))
                (setf separator-p nil
                      started-p t)
                (write-char lower stream))
               (t
                (when started-p
                  (setf separator-p t)))))
    (let ((slug (get-output-stream-string stream)))
      (if (plusp (length slug))
          slug
          "plugin"))))

(-> lode-store-checkout-name (lode-identity) string)
(defun lode-store-checkout-name (identity)
  "Return the checkout directory name for IDENTITY."
  (format nil "~A-~A"
          (lode-store--slug (lode-identity-source identity))
          (lode-store--slug (lode-identity-commit identity))))

(-> lode-store-checkout-directory (configuration lode-identity) pathname)
(defun lode-store-checkout-directory (configuration identity)
  "Return the checkout directory for IDENTITY under CONFIGURATION's store.

This only computes the path. It does not create the directory."
  (merge-pathnames
   (format nil "~A/" (lode-store-checkout-name identity))
   (lode-store-checkout-root configuration)))


;;;; -- Lode Checkouts --

(defclass lode-checkout ()
  ((identity
    :initarg       :identity
    :reader        lode-checkout-identity
    :type          lode-identity
    :documentation "The resolved identity this checkout materializes.")
   (source
    :initarg       :source
    :reader        lode-checkout-source
    :type          list
    :documentation "The detached source specification that created this checkout.")
   (directory
    :initarg       :directory
    :reader        lode-checkout-directory
    :type          pathname
    :documentation "The materialized directory that holds this checkout."))
  (:documentation
   "The explicit identity of one materialized checkout: source specification, full commit, and directory."))

(-> lode-checkout-p (t) boolean)
(defun lode-checkout-p (value)
  "Return true when VALUE is a materialized lode checkout."
  (typep value 'lode-checkout))

(-> lode-checkout-revision (lode-checkout) string)
(defun lode-checkout-revision (checkout)
  "Return the full commit CHECKOUT materializes."
  (lode-identity-commit (lode-checkout-identity checkout)))

(define-condition lode-checkout-error (autolith-error)
  ((pathname
    :initarg       :pathname
    :initform      nil
    :reader        lode-checkout-error-pathname
    :type          (option pathname)
    :documentation "The checkout pathname the failed operation addressed, when known.")
   (operation
    :initarg       :operation
    :reader        lode-checkout-error-operation
    :type          keyword
    :documentation "The checkout operation that failed, such as :read or :write."))
  (:documentation "A lode checkout could not be read, written, or validated.")
  (:report
   (lambda (condition stream)
     (format stream "Lode checkout ~A failed~@[ at ~A~]: ~A"
             (lode-checkout-error-operation condition)
             (lode-checkout-error-pathname condition)
             (autolith-error-message condition)))))

(defparameter *lode-checkout-marker-name* ".autolith-lode-checkout"
  "The file name of the marker that records a checkout's source and commit.")

(-> lode-store-checkout-marker-path (pathname) pathname)
(defun lode-store-checkout-marker-path (directory)
  "Return the checkout marker pathname inside DIRECTORY."
  (merge-pathnames *lode-checkout-marker-name* directory))

(-> lode-store-write-checkout-marker (pathname list string) null)
(defun lode-store-write-checkout-marker (directory specification commit)
  "Write the checkout marker for SPECIFICATION at COMMIT into DIRECTORY."
  (let ((form (list :lode-checkout
                    :version 1
                    :source (lode--source-spec-copy specification)
                    :commit commit)))
    (with-standard-io-syntax
      (with-open-file (stream (lode-store-checkout-marker-path directory)
                              :direction         :output
                              :if-exists         :supersede
                              :if-does-not-exist :create)
        (prin1 form stream)
        (terpri stream))))
  nil)

(-> lode-store--signal-checkout-error (pathname keyword string &rest t) null)
(defun lode-store--signal-checkout-error (directory operation control &rest arguments)
  "Signal a checkout failure at DIRECTORY described by CONTROL and ARGUMENTS."
  (error 'lode-checkout-error
         :message   (apply #'format nil control arguments)
         :pathname  directory
         :operation operation))

(-> lode-store--read-checkout-marker (pathname) t)
(defun lode-store--read-checkout-marker (directory)
  "Return the validated checkout marker form stored in DIRECTORY."
  (let ((marker-path (lode-store-checkout-marker-path directory))
        (form        nil))
    (handler-case
        (with-standard-io-syntax
          (let ((*read-eval* nil))
            (with-open-file (stream marker-path :direction :input)
              (setf form (read stream nil nil)))))
      (file-error (condition)
        (lode-store--signal-checkout-error
         directory ':read "The checkout marker at ~A cannot be read: ~A."
         marker-path condition))
      (stream-error (condition)
        (lode-store--signal-checkout-error
         directory ':read "The checkout marker at ~A cannot be read: ~A."
         marker-path condition)))
    (unless (and (proper-list-p form)
                 (eq (first form) ':lode-checkout))
      (lode-store--signal-checkout-error
       directory ':read "The checkout marker at ~A is not a lode checkout form."
       marker-path))
    (let ((options (rest form)))
      (unless (and (evenp (length options))
                   (eql (getf options :version) 1)
                   (stringp (getf options :commit))
                   (proper-list-p (getf options :source))
                   (member :source options :test #'eq)
                   (member :commit options :test #'eq))
        (lode-store--signal-checkout-error
         directory ':read
         "The checkout marker at ~A has an unsupported version or is incomplete."
         marker-path)))
    form))

(-> lode-store-read-checkout (configuration lode-identity list) (option lode-checkout))
(defun lode-store-read-checkout (configuration identity specification)
  "Return the checkout of SPECIFICATION at IDENTITY, or NIL when it is absent.

The marker must record SPECIFICATION and IDENTITY's commit. A different checkout
at the computed directory is a read failure rather than a reuse."
  (let* ((directory (lode-store-checkout-directory configuration identity))
         (pathname  (uiop:ensure-directory-pathname directory)))
    (when (uiop:directory-exists-p pathname)
      (let* ((marker        (lode-store--read-checkout-marker pathname))
             (options       (rest marker))
             (marker-source (getf options :source))
             (marker-commit (getf options :commit)))
        (unless (equal marker-source specification)
          (lode-store--signal-checkout-error
           pathname ':read
           "The checkout marker at ~A records source ~S, not ~S."
           (lode-store-checkout-marker-path pathname)
           marker-source
           specification))
        (unless (string-equal marker-commit (lode-identity-commit identity))
          (lode-store--signal-checkout-error
           pathname ':read
           "The checkout marker at ~A records commit ~A, not ~A."
           (lode-store-checkout-marker-path pathname)
           marker-commit
           (lode-identity-commit identity)))
        (make-instance 'lode-checkout
                       :identity  identity
                       :source    (lode--source-spec-copy specification)
                       :directory pathname)))))
