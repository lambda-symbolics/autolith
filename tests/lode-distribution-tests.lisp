(in-package #:autolith)

;;;; -- Lode Distribution Tests --

(-> lode-distribution-tests--write-file (pathname string) pathname)
(defun lode-distribution-tests--write-file (pathname content)
  "Write CONTENT to PATHNAME and return PATHNAME."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname
                          :direction         :output
                          :if-exists         :supersede
                          :if-does-not-exist :create)
    (write-string content stream))
  pathname)

(-> test-lode-file-fetcher-digest () null)
(defun test-lode-file-fetcher-digest ()
  "Test that a :file source is live and that its digest follows its manifest."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let* ((directory (merge-pathnames "live-lode/" root))
           (manifest  (merge-pathnames "live-lode.asd" directory)))
      (lode-distribution-tests--write-file manifest "(defsystem \"live-lode\")\n")
      (let* ((specification (list :file (namestring directory)))
             (source        (lode-source-fetch specification)))
        (test-assert (lode-source-record-live-p source)
                     "a :file source is a live source")
        (test-assert (= (length (lode-source-record-digest source)) 64)
                     "a :file source reports a SHA-256 content digest")
        (test-assert (string= (lode-source-record-digest source)
                              (lode-source-digest directory))
                     "the record digest is the manifest digest")
        (test-assert (and (string= (lode-file-digest manifest)
                                   (string-downcase
                                    (ironclad:byte-array-to-hex-string
                                     (ironclad:digest-sequence
                                      ':sha256 (read-file-into-byte-vector manifest)))))
                          (= (length (lode-file-digest manifest)) 64))
                     "the file digest is the SHA-256 of the manifest bytes")
        (lode-distribution-tests--write-file
         manifest "(defsystem \"live-lode\" :version \"2\")\n")
        (let ((updated (lode-source-fetch specification)))
          (test-assert (not (string= (lode-source-record-digest source)
                                     (lode-source-record-digest updated)))
                       "changed manifest content changes the live digest")))
      (multiple-value-bind (available-p warning)
          (lode-source-preflight (list :file (namestring directory)))
        (test-assert available-p
                     "preflight accepts an existing live location")
        (test-assert (and warning (search "live" (string-downcase warning)))
                     "preflight warns that a :file source is live"))
      (multiple-value-bind (available-p warning)
          (lode-source-preflight
           (list :file (namestring (merge-pathnames "absent/" root))))
        (test-assert (not available-p)
                     "preflight skips a missing live location")
        (test-assert (and warning (search "skipped" (string-downcase warning)))
                     "preflight reports the skipped live location")))))
