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
                                     (ironclad:digest-file ':sha256 manifest))))
                          (= (length (lode-file-digest manifest)) 64))
                     "the file digest is the SHA-256 of the manifest bytes")
        (lode-distribution-tests--write-file
         manifest "(defsystem \"live-lode\" :version \"2\")\n")
        (let ((updated (lode-source-fetch specification)))
          (test-assert (not (string= (lode-source-record-digest source)
                                     (lode-source-record-digest updated)))
                       "changed manifest content changes the live digest"))))))

(-> test-lode-http-unpack-sandbox () null)
(defun test-lode-http-unpack-sandbox ()
  "Test that the archive sandbox permits extraction only in the staging directory."
  (unless (sandbox-supported-p ':network-isolated)
    (return-from test-lode-http-unpack-sandbox
      (test-withheld ':command-sandbox "HTTP lode extraction")))
  (with-test-configuration (configuration root)
    (let* ((download (merge-pathnames "download/" root))
           (archive  (merge-pathnames "archive.tar" download))
           (sandbox  (fdefinition 'platform-call-with-command-sandbox))
           (probed-p nil))
      (ensure-directories-exist download)
      (lode-distribution-tests--write-file (merge-pathnames "sample.asd" root) "sample")
      (uiop:run-program (list "tar" "-cf" (uiop:native-namestring archive) "sample.asd")
                        :directory root)
      (flet ((probe (platform workspace function &rest options)
               (apply sandbox platform workspace
                      (lambda (policy environment)
                        (test-assert (eq (cl-exec-sandbox:sandbox-policy-network policy) ':isolated)
                                     "The extraction sandbox isolates the network.")
                        (let ((result (run-sandboxed "tar" '("-xf" "archive.tar")
                                                     :policy              policy
                                                     :working-directory   download
                                                     :environment         environment
                                                     :clear-environment-p t)))
                          (test-assert (and (not (eql (sandbox-result-exit-code result) 0))
                                            (not (probe-file (merge-pathnames "sample.asd" download))))
                                       "The extractor cannot write beside the downloaded archive."))
                        (setf probed-p t)
                        (funcall function policy environment))
                      options)))
        (test-call-with-function-replacements
         (list (list 'platform-call-with-command-sandbox #'probe))
         (lambda ()
           (let ((checkout (lode-http--unpack '(:http "https://example.org/sample.tar")
                                              :configuration configuration
                                              :archive       archive
                                              :digest        (lode-file-digest archive))))
             (test-assert (and probed-p
                               (string= "sample" (uiop:read-file-string (merge-pathnames "sample.asd" checkout))))
                          "The confined extractor published the archive contents."))))))))
