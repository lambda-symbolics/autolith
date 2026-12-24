(in-package #:autolith)

;;;; -- Lode Fetchers --
;;;
;;; One protocol fetches one lode source. The :git fetcher lives with the git
;;; commands, the :file fetcher reads a local lode in place, and the :http
;;; fetcher downloads and unpacks one archive. A live kind reads its location
;;; on each use, so its preflight warns and a missing live location is skipped.

;;;; -- Source Records --

(defclass lode-source-record ()
  ((kind
    :initarg       :kind
    :reader        lode-source-record-kind
    :type          keyword
    :documentation "The source-kind keyword of the fetched specification.")
   (location
    :initarg       :location
    :reader        lode-source-record-location
    :type          non-empty-string
    :documentation "The location string of the fetched specification.")
   (pathname
    :initarg       :pathname
    :reader        lode-source-record-pathname
    :type          pathname
    :documentation "The checkout or live directory the fetch produced.")
   (digest
    :initarg       :digest
    :reader        lode-source-record-digest
    :type          string
    :documentation "The SHA-256 content digest or the resolved git commit.")
   (live-p
    :initarg       :live-p
    :initform      nil
    :reader        lode-source-record-live-p
    :type          boolean
    :documentation "Whether each use reads the source in place."))
  (:documentation "One fetched lode source revision.

A live source keeps its pathname. Its digest names the content that activation
uses. A later fetch reports a different digest when the content changes."))

(-> lode--source-error (string &rest t) null)
(defun lode--source-error (control &rest arguments)
  "Signal a lode source failure described by CONTROL and ARGUMENTS."
  (error 'lode-declaration-error
         :message (apply #'format nil control arguments)
         :field   ':source))


;;;; -- Fetcher Protocol --

(defgeneric lode-fetcher-check (kind specification)
  (:documentation "Return SPECIFICATION after checking it for the fetcher KIND."))

(defgeneric lode-fetcher-versions (kind specification)
  (:documentation
   "Return candidate revisions for SPECIFICATION as (version . revision) pairs."))

(defgeneric lode-fetcher-fetch (kind specification revision &key configuration)
  (:documentation
   "Fetch REVISION of SPECIFICATION and return one source record.

CONFIGURATION supplies the store that a materialized fetcher writes to."))

(defgeneric lode-fetcher-preflight (kind specification)
  (:documentation
   "Return whether SPECIFICATION can be fetched and an optional warning.

The first value is true when the source can be fetched. The second value names
a warning that a live or unusual source deserves, or NIL."))

(defmethod lode-fetcher-preflight (kind specification)
  "Return true and no warning for a pinned source of KIND."
  (declare (ignore kind specification))
  (values t nil))

(defmacro define-lode-fetcher (kind &body clauses)
  "Define the fetcher methods of KIND.

Each clause is (:check (specification) BODY...), (:versions (specification)
BODY...), (:fetch (specification revision &key configuration) BODY...), or
(:preflight (specification) BODY...)."
  `(progn
     ,@(loop for clause in clauses
             for (operation lambda-list . body) = clause
             collect
             `(defmethod ,(ecase operation
                            (:check 'lode-fetcher-check)
                            (:versions 'lode-fetcher-versions)
                            (:fetch 'lode-fetcher-fetch)
                            (:preflight 'lode-fetcher-preflight))
                  ((kind (eql ,kind)) ,@lambda-list)
                ,@body))))

(-> lode-fetcher-registered-p (keyword) boolean)
(defun lode-fetcher-registered-p (kind)
  "Return true when KIND carries a method for each fetcher protocol operation."
  (and (compute-applicable-methods #'lode-fetcher-check (list kind '(:file "")))
       (compute-applicable-methods #'lode-fetcher-versions (list kind '(:file "")))
       (compute-applicable-methods #'lode-fetcher-fetch (list kind '(:file "") nil))
       t))


;;;; -- Local Sources --

(-> lode-source-pathname (string) pathname)
(defun lode-source-pathname (location)
  "Return the absolute local pathname that LOCATION names."
  (uiop:ensure-absolute-pathname
   (uiop:parse-native-namestring location)
   (uiop:getcwd)))

(-> lode-file-digest (pathname) string)
(defun lode-file-digest (pathname)
  "Return the SHA-256 hex digest of PATHNAME's bytes."
  ;; Use a heap buffer because the default stack buffer can exceed Windows guard pages.
  (let ((buffer (make-array (* 128 1024) :element-type '(unsigned-byte 8))))
    (string-downcase
     (ironclad:byte-array-to-hex-string
      (ironclad:digest-file ':sha256 pathname :buffer buffer)))))

(-> lode--directory-manifests (pathname) list)
(defun lode--directory-manifests (directory)
  "Return the ASDF manifests below DIRECTORY without changing the source registry."
  (let ((root                                             (platform-truename *platform* (uiop:ensure-directory-pathname directory)))
        (asdf/source-registry:*source-registry*           nil)
        (asdf/source-registry:*source-registry-parameter* nil))
    (asdf:initialize-source-registry
     `(:source-registry
       (:also-exclude ".cache" ".qlot" "vendor" "node_modules")
       (:tree ,root)
       :ignore-inherited-configuration))
    (remove-duplicates
     (loop for manifest being the hash-values of asdf/source-registry:*source-registry*
           when (uiop:subpathp manifest root)
             collect manifest)
     :test #'equal)))

(-> lode--manifest-pathnames (pathname) list)
(defun lode--manifest-pathnames (pathname)
  "Return the manifest files that one local lode location holds."
  (cond
    ((uiop:file-exists-p pathname)
     (list pathname))
    ((uiop:directory-exists-p pathname)
     (sort (lode--directory-manifests pathname) #'string< :key #'namestring))
    (t
     (lode--source-error "The lode source location ~A does not exist."
                         (namestring pathname)))))

(-> lode-source-digest (pathname) string)
(defun lode-source-digest (pathname)
  "Return the combined SHA-256 digest of one lode's manifest files."
  (let ((manifests (lode--manifest-pathnames pathname)))
    (unless manifests
      (lode--source-error "The lode source ~A holds no .asd manifest."
                          (namestring pathname)))
    (let ((joined (format nil "~{~A~%~}"
                          (mapcar #'lode-file-digest manifests))))
      (string-downcase
       (ironclad:byte-array-to-hex-string
        (ironclad:digest-sequence ':sha256 (utf8-string-to-octets joined)))))))


;;;; -- Local Source Fetcher --

(define-lode-fetcher :file
  (:check (specification)
    (let ((checked (lode-source-spec-check specification)))
      (unless (eq (lode-source-kind checked) ':file)
        (lode--source-error "A :file source specification must have kind :file, not ~S."
                            (lode-source-kind checked)))
      (let ((options (lode-source-options checked)))
        (when (or (member ':ref options :test #'eq)
                  (member ':hash options :test #'eq))
          (lode--source-error "A :file source does not accept :ref or :hash.")))
      checked))
  (:versions (specification)
    (let* ((checked  (lode-fetcher-check ':file specification))
           (location (lode-source-location checked))
           (pathname (lode-source-pathname location)))
      (unless (or (uiop:file-exists-p pathname)
                  (uiop:directory-exists-p pathname))
        (lode--source-error "The lode source location ~A does not exist." location))
      (list (cons nil (lode-source-digest pathname)))))
  (:fetch (specification revision &key configuration)
    (declare (ignore configuration revision))
    (let* ((checked  (lode-fetcher-check ':file specification))
           (location (lode-source-location checked))
           (pathname (lode-source-pathname location)))
      (make-instance 'lode-source-record
                     :kind     ':file
                     :location location
                     :pathname pathname
                     :digest   (lode-source-digest pathname)
                     :live-p   t)))
  (:preflight (specification)
    (let* ((checked  (lode-fetcher-check ':file specification))
           (location (lode-source-location checked))
           (pathname (lode-source-pathname location)))
      (cond
        ((or (uiop:file-exists-p pathname)
             (uiop:directory-exists-p pathname))
         (values t
                 (format nil "The :file source ~A is live: each use reads its manifest in place."
                         location)))
        (t
         (values nil
                 (format nil "The live :file source ~A does not exist and is skipped."
                         location)))))))


;;;; -- HTTP Archive Sources --

(-> lode-http--staging () pathname)
(defun lode-http--staging ()
  "Create and return one private directory for an archive download."
  (platform-make-temporary-directory *platform* (uiop:temporary-directory)
                                     "autolith-lode-http-"))

(-> lode-http--download (pathname list) pathname)
(defun lode-http--download (directory specification)
  "Download SPECIFICATION's archive into DIRECTORY and return its pathname."
  (let ((pathname (merge-pathnames "archive.tar" directory))
        (octets   (dexador:get (lode-source-location specification) :force-binary t)))
    (with-open-file (stream pathname
                            :direction         :output
                            :if-exists         :supersede
                            :if-does-not-exist :create
                            :element-type      '(unsigned-byte 8))
      (write-sequence octets stream))
    pathname))

(-> lode-http--verify-digest (list string) null)
(defun lode-http--verify-digest (specification digest)
  "Signal a source failure unless SPECIFICATION's optional :hash matches DIGEST."
  (let ((pin (getf (lode-source-options specification) ':hash)))
    (when (and pin
               (not (and (<= (length pin) (length digest))
                         (string-equal pin digest :end2 (length pin)))))
      (lode--source-error
       "The archive ~A has the digest ~A, which does not start with the pin ~A."
       (lode-source-location specification) digest pin))
    nil))

(-> lode-http--extract (pathname pathname) null)
(defun lode-http--extract (archive staging)
  "Extract ARCHIVE with isolated networking and writes confined to STAGING."
  (platform-call-with-command-sandbox
   *platform* (uiop:pathname-directory-pathname archive)
   (lambda (policy environment)
     (let ((result (run-sandboxed "tar" (list "-xf" (uiop:native-namestring archive))
                                  :policy              policy
                                  :working-directory   staging
                                  :environment         environment
                                  :clear-environment-p t
                                  :output-limit        4096
                                  :error-output-limit  4096)))
       (unless (eql (sandbox-result-exit-code result) 0)
         (lode--source-error "Cannot unpack ~A: ~A" archive
                             (cl-exec-sandbox:sandbox-result-error-output result)))))
   :writable-roots (list staging)
   :isolated-p     t))

(-> lode-http--unpack
    (list &key (:configuration configuration)
            (:archive pathname)
            (:digest string))
    pathname)
(defun lode-http--unpack (specification &key configuration archive digest)
  "Unpack ARCHIVE into the store and return its directory."
  (let* ((root   (lode-store-checkout-root configuration))
         (target (uiop:ensure-directory-pathname
                  (merge-pathnames
                   (format nil "~A-~A/"
                           (lode-store--slug (lode-source-location specification))
                           (subseq digest 0 (min 12 (length digest))))
                   root))))
    (ensure-directories-exist root)
    (unless (uiop:directory-exists-p target)
      (let ((staging (platform-make-temporary-directory
                      *platform* root "autolith-lode-http-")))
        (unwind-protect
             (progn
               (lode-http--extract archive staging)
               (handler-case
                   (rename-file staging target)
                 (file-error (condition)
                   (unless (uiop:directory-exists-p target)
                     (lode--source-error
                      "The archive checkout could not be published at ~A: ~A."
                      target condition)))))
          (platform-delete-directory-tree *platform* staging
                                          :validate t :if-does-not-exist ':ignore))))
    target))

(define-lode-fetcher :http
  (:check (specification)
    (let ((checked (lode-source-spec-check specification)))
      (unless (eq (lode-source-kind checked) ':http)
        (lode--source-error "An :http source specification must have kind :http, not ~S."
                            (lode-source-kind checked)))
      (let ((options (lode-source-options checked)))
        (when (member ':ref options :test #'eq)
          (lode--source-error "An :http source does not accept :ref."))
        (when (member ':hash options :test #'eq)
          (unless (lode--hex-string-p (getf options ':hash))
            (lode--source-error
             "An :http source :hash must be a 4 to 64 character hexadecimal string, not ~S."
             (getf options ':hash)))))
      checked))
  (:versions (specification)
    (let* ((checked   (lode-fetcher-check ':http specification))
           (directory (lode-http--staging)))
      (unwind-protect
           (let* ((archive (lode-http--download directory checked))
                  (digest  (lode-file-digest archive)))
             (lode-http--verify-digest checked digest)
             (list (cons nil digest)))
        (platform-delete-directory-tree *platform* directory
                                        :validate t :if-does-not-exist ':ignore))))
  (:fetch (specification revision &key configuration)
    (unless configuration
      (lode--source-error
       "An :http source needs a configuration to unpack into the store."))
    (let* ((checked   (lode-fetcher-check ':http specification))
           (directory (lode-http--staging)))
      (unwind-protect
           (let* ((archive (lode-http--download directory checked))
                  (digest  (lode-file-digest archive)))
             (lode-http--verify-digest checked digest)
             (unless (string-equal digest revision)
               (lode--source-error
                "The archive ~A changed from the resolved digest ~A to ~A."
                (lode-source-location checked) revision digest))
             (make-instance 'lode-source-record
                            :kind     ':http
                            :location (lode-source-location checked)
                            :pathname (lode-http--unpack checked
                                                         :configuration configuration
                                                         :archive       archive
                                                         :digest        digest)
                            :digest   digest
                            :live-p   nil))
        (platform-delete-directory-tree *platform* directory
                                        :validate t :if-does-not-exist ':ignore)))))


;;;; -- Fetching --

(-> lode-source-preflight (list) (values boolean (option string)))
(defun lode-source-preflight (specification)
  "Return whether SPECIFICATION can be fetched and an optional warning.

A live kind warns that its content is read in place. A live location that does
not exist is skipped: the first value is then false."
  (let* ((checked (lode-source-spec-check specification))
         (kind    (lode-source-kind checked)))
    (lode-fetcher-preflight kind checked)))

(-> lode-source-fetch
    (list &key (:configuration (option configuration)))
    lode-source-record)
(defun lode-source-fetch (specification &key configuration)
  "Fetch one lode source specification and return its record.

A :file specification reads a local lode in place and reports it as live. The
:git and :http fetchers materialize one revision into the store."
  (let* ((checked (lode-source-spec-check specification))
         (kind    (lode-source-kind checked)))
    (unless (lode-fetcher-registered-p kind)
      (lode--source-error "The ~A source kind carries no fetcher." kind))
    (let* ((versions (lode-fetcher-versions kind checked))
           (revision (rest (first versions))))
      (unless revision
        (lode--source-error "The ~A source ~A provides no revision."
                            kind (lode-source-location checked)))
      (lode-fetcher-fetch kind checked revision :configuration configuration))))
