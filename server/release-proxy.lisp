(in-package #:autolith)

;;;; -- GitHub Release Metadata --

(defparameter *release-proxy-metadata-url*
  "https://api.github.com/repos/lambda-symbolics/autolith/releases/latest"
  "Metadata for the latest public release.")

(defparameter *release-proxy-metadata-seconds* 300
  "Seconds between anonymous GitHub metadata requests.")

(defparameter *release-proxy-metadata-limit* (* 1024 1024)
  "Maximum encoded bytes accepted for one release metadata document.")

(defparameter *release-proxy-metadata-lock* (bordeaux-threads:make-lock "release metadata")
  "Serialize GitHub metadata refreshes across request threads.")

(defparameter *release-proxy-metadata-at* nil
  "Internal real time of the last completed metadata request, including failure.")

(defparameter *release-proxy-metadata* nil
  "Latest release snapshot, or NIL if the last refresh failed.")

(defparameter *release-proxy-catalog-url*
  "https://api.github.com/repos/lambda-symbolics/autolith/releases?per_page=20"
  "The first page of public releases in the GitHub repository.")

(defparameter *release-proxy-catalog-limit* (* 4 1024 1024)
  "Maximum encoded bytes accepted for the GitHub release list.")

(defparameter *release-proxy-catalog-at* nil
  "Internal real time of the last completed release list request, including failure.")

(defparameter *release-proxy-catalog* nil
  "A vector of stable release snapshots, or NIL if the last refresh failed.")

(defclass release-proxy-metadata ()
  ((tag
    :initarg       :tag
    :reader        release-proxy-metadata-tag
    :type          string
    :documentation "The public GitHub release tag.")
   (assets
    :initarg       :assets
    :reader        release-proxy-metadata-assets
    :type          hash-table
    :documentation "Encoded sizes by uploaded asset name."))
  (:documentation "Metadata for one GitHub release, without download URLs or bodies."))

(define-condition release-proxy-upstream-error (error)
  ((operation
    :initarg       :operation
    :reader        release-proxy-upstream-error-operation
    :type          keyword
    :documentation "The upstream operation that failed."))
  (:report (lambda (condition stream)
             (format stream "GitHub release ~A failed."
                     (release-proxy-upstream-error-operation condition))))
  (:documentation "An upstream failure safe to report without a signed URL."))

(-> release-proxy--close (t) null)
(defun release-proxy--close (body)
  "Close an owned upstream BODY without masking a request failure."
  (when (streamp body)
    ;; mallet:suppress no-ignore-errors -- cleanup must not mask a request failure
    (ignore-errors (close body :abort t)))
  nil)

(-> release-proxy--request ((or string quri:uri) keyword string) (values t integer hash-table))
(defun release-proxy--request (url method accept)
  "Return the body, status and headers of one anonymous GitHub request."
  (handler-bind ((dex:http-request-failed
                   (lambda (condition)
                     (release-proxy--close (dex:response-body condition)))))
    (multiple-value-bind (body status headers)
        (dex:request url :method              method
                         :headers             (list (cons "Accept" accept)
                                                    (cons "Accept-Encoding" "identity")
                                                    (cons "User-Agent" "Autolith-Release-Proxy"))
                         :basic-auth          nil
                         :bearer-auth         nil
                         :cookie-jar          nil
                         :max-redirects       0
                         :connect-timeout     nil
                         :read-timeout        nil
                         :keep-alive          nil
                         :use-connection-pool nil
                         :want-stream         (not (eq method ':head))
                         :force-binary        t
                         :proxy               nil
                         :insecure            nil
                         :verbose             nil)
      (values body status headers))))

(-> release-proxy--identity-encoding-p (hash-table) boolean)
(defun release-proxy--identity-encoding-p (headers)
  "Return true when HEADERS declare no content encoding."
  (let ((encoding (gethash "content-encoding" headers)))
    (or (null encoding)
        (and (stringp encoding) (string-equal encoding "identity")))))

(-> release-proxy--read-metadata (stream (integer 1)) t)
(defun release-proxy--read-metadata (stream limit)
  "Decode the GitHub metadata in STREAM within the byte LIMIT."
  (let* ((buffer   (make-array (1+ limit) :element-type '(unsigned-byte 8)))
         (received (read-sequence buffer stream)))
    (when (> received limit)
      (error 'release-proxy-upstream-error :operation ':metadata))
    (json-decode (sb-ext:octets-to-string buffer :end received :external-format ':utf-8)
                 :limits (make-json-limits :maximum-depth             32
                                           :maximum-number-characters 64))))

(-> release-proxy--metadata (t) (option release-proxy-metadata))
(defun release-proxy--metadata (document)
  "Extract a valid release tag and the sizes of uploaded assets from DOCUMENT."
  (when (json-object-p document)
    (let ((tag     (json-get document "tag_name"))
          (entries (json-get document "assets")))
      (when (and (stringp tag) (release-tag-valid-p tag)
                 (vectorp entries) (not (stringp entries)))
        (let ((assets (make-hash-table :test #'equal)))
          (loop for entry across entries
                when (json-object-p entry)
                  do (let ((name  (json-get entry "name"))
                           (size  (json-get entry "size"))
                           (state (json-get entry "state")))
                       (when (and (stringp name) (typep size '(integer 1))
                                  (stringp state) (string= state "uploaded"))
                         (setf (gethash name assets) size))))
          (make-instance 'release-proxy-metadata :tag tag :assets assets))))))

(-> release-proxy--fetch-metadata-document (string (integer 1)) t)
(defun release-proxy--fetch-metadata-document (url limit)
  "Fetch, decode and close one public GitHub metadata response."
  (multiple-value-bind (body status headers)
      (release-proxy--request url ':get "application/vnd.github+json")
    (unwind-protect
         (if (and (= status 200) (streamp body) (release-proxy--identity-encoding-p headers))
             (release-proxy--read-metadata body limit)
             (error 'release-proxy-upstream-error :operation ':metadata))
      (release-proxy--close body))))

(-> release-proxy--fetch-metadata () release-proxy-metadata)
(defun release-proxy--fetch-metadata ()
  "Fetch the metadata of the latest public GitHub release."
  (or (release-proxy--metadata
       (release-proxy--fetch-metadata-document *release-proxy-metadata-url* *release-proxy-metadata-limit*))
      (error 'release-proxy-upstream-error :operation ':metadata)))

(-> release-proxy-latest () (option release-proxy-metadata))
(defun release-proxy-latest ()
  "Return the current release snapshot, or NIL on upstream failure."
  (bordeaux-threads:with-lock-held (*release-proxy-metadata-lock*)
    (when (or (null *release-proxy-metadata-at*)
              (>= (- (get-internal-real-time) *release-proxy-metadata-at*)
                  (* *release-proxy-metadata-seconds* internal-time-units-per-second)))
      (setf *release-proxy-metadata*
            (handler-case (release-proxy--fetch-metadata)
              (error ()
                (format *error-output* "~&GitHub release metadata unavailable.~%")
                nil))
            *release-proxy-metadata-at* (get-internal-real-time)))
    *release-proxy-metadata*))

(-> release-proxy--fetch-catalog () vector)
(defun release-proxy--fetch-catalog ()
  "Return the stable releases on one GitHub page, in descending version order."
  (let ((document (release-proxy--fetch-metadata-document *release-proxy-catalog-url* *release-proxy-catalog-limit*)))
    (unless (and (vectorp document) (not (stringp document)) (<= (length document) 20))
      (error 'release-proxy-upstream-error :operation ':catalog))
    (coerce (stable-sort (loop for entry across document
                               for release = (and (json-object-p entry)
                                                  (json-false-p (gethash "draft" entry))
                                                  (json-false-p (gethash "prerelease" entry))
                                                  (release-proxy--metadata entry))
                               when release collect release)
                         (lambda (left right) (release-tag< right left))
                         :key #'release-proxy-metadata-tag)
            'vector)))

(-> release-proxy-catalog () (option vector))
(defun release-proxy-catalog ()
  "Return the shared release list, or NIL if the last refresh failed."
  (bordeaux-threads:with-lock-held (*release-proxy-metadata-lock*)
    (when (or (null *release-proxy-catalog-at*)
              (>= (- (get-internal-real-time) *release-proxy-catalog-at*)
                  (* *release-proxy-metadata-seconds* internal-time-units-per-second)))
      (setf *release-proxy-catalog*
            (handler-case (release-proxy--fetch-catalog)
              (error ()
                (format *error-output* "~&GitHub release list unavailable.~%")
                nil))
            *release-proxy-catalog-at* (get-internal-real-time)))
    *release-proxy-catalog*))


;;;; -- GitHub Asset Streams --

(defparameter *release-proxy-asset-base*
  "https://github.com/lambda-symbolics/autolith/releases/download/"
  "Public GitHub asset URL prefix for the release repository.")

(defparameter *release-proxy-asset-redirect-hosts*
  '("release-assets.githubusercontent.com" "objects.githubusercontent.com")
  "HTTPS hosts allowed to receive a redirected asset request.")

(defparameter *release-proxy-asset-redirects* 3
  "Maximum redirects followed for one asset request.")

(-> release-proxy--asset-redirect (t) quri:uri)
(defun release-proxy--asset-redirect (location)
  "Return LOCATION as a trusted GitHub asset URI or signal failure."
  (let ((uri (and (stringp location) (quri:uri location))))
    (unless (and uri
                 (equalp (quri:uri-scheme uri) "https")
                 (member (quri:uri-host uri) *release-proxy-asset-redirect-hosts* :test #'equalp)
                 (member (quri:uri-port uri) '(nil 443))
                 (null (quri:uri-userinfo uri))
                 (null (quri:uri-fragment uri)))
      (error 'release-proxy-upstream-error :operation ':redirect))
    uri))

(-> release-proxy-release-present-p (string) boolean)
(defun release-proxy-release-present-p (tag)
  "Check that GitHub has published the release named by the validated TAG."
  (handler-case
      (multiple-value-bind (body status)
          (release-proxy--request
           (format nil "https://github.com/lambda-symbolics/autolith/releases/tag/~A" tag)
           ':head "text/html")
        (release-proxy--close body)
        (case status
          (200
           t)
          (404
           nil)
          (otherwise
           (error 'release-proxy-upstream-error :operation ':release))))
    (dex:http-request-not-found ()
      nil)
    (error ()
      (error 'release-proxy-upstream-error :operation ':release))))

(-> release-proxy--content-length (hash-table) (integer 1))
(defun release-proxy--content-length (headers)
  "Extract the positive encoded Content-Length of a GitHub asset."
  (let* ((value  (gethash "content-length" headers))
         (length (typecase value
                   (integer
                    value)
                   (string
                    (parse-integer value :junk-allowed nil)))))
    (unless (typep length '(integer 1))
      (error 'release-proxy-upstream-error :operation ':asset-length))
    length))

(-> release-proxy-open-asset
    (string string &key (:head-p boolean))
    (values (option stream) (option (integer 1))))
(defun release-proxy-open-asset (tag name &key head-p)
  "Return the binary stream and encoded length for a historical asset.

Return NIL and its length for HEAD-P, or two NIL values if the asset is absent.
The caller owns a returned stream. TAG and NAME must be validated."
  (handler-case
      (let ((url (format nil "~A~A/~A" *release-proxy-asset-base* tag name)))
        (loop for remaining downfrom *release-proxy-asset-redirects*
              do (multiple-value-bind (body status headers)
                     (release-proxy--request url (if head-p ':head ':get) "application/octet-stream")
                   (unwind-protect
                        (cond
                          ((= status 200)
                           (unless (and (release-proxy--identity-encoding-p headers)
                                        (or head-p (streamp body)))
                             (error 'release-proxy-upstream-error :operation ':asset))
                           (let ((length (release-proxy--content-length headers)))
                             (return (values (unless head-p
                                               (prog1 body (setf body nil)))
                                             length))))
                          ((= status 404)
                           (return (values nil nil)))
                          ((and (plusp remaining) (member status '(301 302 303 307 308)))
                           (setf url (release-proxy--asset-redirect (gethash "location" headers))))
                          (t
                           (error 'release-proxy-upstream-error :operation ':asset)))
                     (release-proxy--close body)))))
    (dex:http-request-not-found ()
      (values nil nil))
    (release-proxy-upstream-error (condition)
      (error condition))
    (error ()
      (error 'release-proxy-upstream-error :operation ':asset))))
