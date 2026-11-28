;;;; -- Packaged Dependency Sources --

;;; Keep the source path stable as well as ASDF's output path. FASLs can
;;; contain source pathnames, so moving only the FASLs is not enough.

(require :asdf)
(asdf:initialize-source-registry '(:source-registry :ignore-inherited-configuration))
(let ((directory (uiop:pathname-directory-pathname *load-truename*)))
  (load (merge-pathnames "windows-stat.lisp" directory))
  (load (merge-pathnames "roots.lisp" directory)))
(require :sb-md5)

(defun release-dependencies--hex (bytes)
  "Encode a cache fingerprint as lowercase hexadecimal."
  (string-downcase (format nil "~{~2,'0X~}" (coerce bytes 'list))))

(defun release-dependencies--preference (file)
  "Read the numeric Quicklisp distribution priority in FILE."
  (parse-integer (uiop:read-file-line file)))

(defun release-dependencies--entries (bundle)
  "Return the sorted relative paths and content fingerprints of BUNDLE.

Normalize dist priority timestamps to ranks when there are no release or
system overrides. Archives and generated ASDF cache files are not inputs
when compiling the installed dependency sources."
  (let* ((dists      (uiop:subdirectories (merge-pathnames "dists/" bundle)))
         (priorities (unless (some (lambda (dist)
                                     (uiop:directory-exists-p (merge-pathnames "preferences/" dist)))
                                   dists)
                       (sort (remove-duplicates
                              (cons 0 (loop for dist in dists
                                            for file = (merge-pathnames "preference.txt" dist)
                                            when (probe-file file)
                                              collect (release-dependencies--preference file))))
                             #'<)))
         (default    (position 0 priorities))
         (entries    nil))
    (labels ((visit (directory)
               (dolist (file (uiop:directory-files directory))
                 (let* ((relative (uiop:enough-pathname file bundle))
                        (parts    (pathname-directory relative))
                        (rank     (and priorities
                                       (= (length parts) 3)
                                       (equal (second parts) "dists")
                                       (string= (file-namestring file) "preference.txt")
                                       (- (position (release-dependencies--preference file) priorities)
                                          default))))
                   (push (list (namestring relative)
                               (or rank (release-dependencies--hex (sb-md5:md5sum-file file))))
                         entries)))
               (dolist (child (uiop:subdirectories directory))
                 (let ((parts (pathname-directory (uiop:enough-pathname child bundle))))
                   (unless (or (and (= (length parts) 2)
                                    (member (second parts) '("cache" "tmp") :test #'string=))
                               (and (= (length parts) 4)
                                    (equal (second parts) "dists")
                                    (equal (fourth parts) "archives")))
                     (visit child))))))
      (visit bundle))
    (sort entries #'string< :key #'first)))

(defun release-dependencies--cache-key (entries)
  "Fingerprint the sources and the bundled SBCL's compiler configuration."
  ;; Rebuilding the same SBCL changes the core bytes, not the FASL format.
  (with-standard-io-syntax
    (release-dependencies--hex
     (sb-md5:md5sum-string
      (prin1-to-string
       (list 1 (lisp-implementation-version) (machine-type) (software-type)
             sb-fasl:+fasl-file-version+
             sb-fasl:+backend-fasl-file-implementation+
             (sort (mapcar #'symbol-name *features*) #'string<)
             entries))
      :external-format ':utf-8))))

(defun release-dependencies--publish (bundle entries target)
  "Copy ENTRIES into a staging directory and publish TARGET in one rename."
  (let ((root (uiop:pathname-parent-directory-pathname target)))
    (ensure-directories-exist root)
    (uiop:with-temporary-file (:directory root :prefix "stage-" :pathname marker)
      (let* ((stage (merge-pathnames (format nil "~A-directory/" (file-namestring marker)) root))
             (copy  (merge-pathnames ".qlot/" stage)))
        (unwind-protect
             (progn
               (dolist (entry entries)
                 (destructuring-bind (relative identity) entry
                   (let ((source      (merge-pathnames relative bundle))
                         (destination (merge-pathnames relative copy)))
                     (ensure-directories-exist destination)
                     (if (integerp identity)
                         (with-open-file (stream destination :direction ':output)
                           (format stream "~D~%" identity))
                         (progn
                           (uiop:copy-file source destination)
                           (autolith-script-clear-read-only destination)
                           #-win32
                           (autolith-script-set-file-mode
                            destination
                            (logior #o600 (logand #o100 (sb-posix:stat-mode
                                                         (sb-posix:stat source))))))))))
               (handler-case (rename-file stage target)
                 (file-error (condition)
                   (unless (probe-file (merge-pathnames ".qlot/setup.lisp" target))
                     (error condition)))))
          (when (uiop:directory-exists-p stage)
            (uiop:delete-directory-tree stage :validate t)))))))

(defun release-dependencies--prepare (source-root)
  "Return a stable Quicklisp setup pathname for this packaged SOURCE-ROOT."
  (let* ((bundle  (merge-pathnames ".qlot/" source-root))
         (root    (merge-pathnames "release-dependencies/" (autolith-application-root ':cache)))
         (entries (release-dependencies--entries bundle))
         (target  (merge-pathnames (format nil "~A/" (release-dependencies--cache-key entries)) root))
         (setup   (merge-pathnames ".qlot/setup.lisp" target)))
    (unless (probe-file setup)
      (release-dependencies--publish bundle entries target))
    ;; An interrupted copy cannot publish TARGET. If the cache was modified
    ;; or partially deleted later, build directly from the packaged sources.
    (if (and (probe-file setup)
             (equal entries (release-dependencies--entries (merge-pathnames ".qlot/" target))))
        setup
        (error "Incomplete or modified release dependency snapshot at ~A." target))))

(destructuring-bind (source-root) (uiop:command-line-arguments)
  (let* ((source (uiop:ensure-directory-pathname (uiop:parse-native-namestring source-root)))
         (setup  (merge-pathnames ".qlot/setup.lisp" source)))
    (unless (probe-file setup)
      (error "The release is missing its locked dependencies."))
    (format t "~A~%"
            (uiop:native-namestring
             (handler-case (release-dependencies--prepare source)
               (error (condition)
                 (format *error-output* "Cannot reuse release dependencies: ~A~%" condition)
                 setup))))))
