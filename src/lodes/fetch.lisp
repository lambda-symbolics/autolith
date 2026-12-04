(in-package #:autolith)

;;;; -- Lode Source Fetching --
;;;;
;;;; The distribution client of docs/plugin-system.org starts with one live
;;;; fetcher. A :file source names a local lode and is read in place. The
;;;; location stays the source of truth, and the content digest names one
;;;; revision of it. The network fetchers need the resolution and permission
;;;; stages that this slice does not have.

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
    :documentation "The resolved local pathname of a live source.")
   (digest
    :initarg       :digest
    :reader        lode-source-record-digest
    :type          string
    :documentation "The SHA-256 content digest of the source's manifest files.")
   (live-p
    :initarg       :live-p
    :initform      nil
    :reader        lode-source-record-live-p
    :type          boolean
    :documentation "Whether each use reads the source in place."))
  (:documentation "One fetched lode source revision.

A live source keeps its pathname. Its digest names the content that activation
uses. A later fetch reports a different digest when the content changes."))

(-> lode-source-record-p (t) boolean)
(defun lode-source-record-p (value)
  "Return true when VALUE is a fetched lode source record."
  (typep value 'lode-source-record))

(-> lode--source-error (string &rest t) null)
(defun lode--source-error (control &rest arguments)
  "Signal a lode source failure described by CONTROL and ARGUMENTS."
  (error 'lode-declaration-error
         :message (apply #'format nil control arguments)
         :field   ':source))

(-> lode-source-pathname (string) pathname)
(defun lode-source-pathname (location)
  "Return the absolute local pathname that LOCATION names."
  (uiop:ensure-absolute-pathname
   (uiop:parse-native-namestring location)
   (uiop:getcwd)))

(-> lode-file-digest (pathname) string)
(defun lode-file-digest (pathname)
  "Return the SHA-256 hex digest of PATHNAME's bytes."
  (string-downcase
   (ironclad:byte-array-to-hex-string
    (ironclad:digest-file ':sha256 pathname))))

(-> lode--manifest-pathnames (pathname) list)
(defun lode--manifest-pathnames (pathname)
  "Return the manifest files that one local lode location holds."
  (cond
    ((uiop:file-exists-p pathname)
     (list pathname))
    ((uiop:directory-exists-p pathname)
     (sort (directory (merge-pathnames
                       "*.asd"
                       (uiop:ensure-directory-pathname pathname)))
           #'string<
           :key #'namestring))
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

(-> lode-source-fetch (list) lode-source-record)
(defun lode-source-fetch (specification)
  "Fetch one lode source specification and return its record.

A :file specification reads a local lode in place and reports it as live. The
other kinds need the distribution client's fetchers."
  (let ((specification (lode-source-spec-check specification)))
    (case (lode-source-kind specification)
      (:file
       (let* ((location (lode-source-location specification))
              (pathname (lode-source-pathname location)))
         (make-instance 'lode-source-record
                        :kind     ':file
                        :location location
                        :pathname pathname
                        :digest   (lode-source-digest pathname)
                        :live-p   t)))
      (otherwise
       (lode--source-error
        "The ~A fetcher is not implemented. Only :file sources are live."
        (lode-source-kind specification))))))
