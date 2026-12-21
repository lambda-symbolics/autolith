;;;; -- Miser Build and Runtime Environment --

(defun autolith-miser--parent-directory (pathname)
  "Return the parent directory of PATHNAME."
  (let ((dir (pathname-directory pathname)))
    (make-pathname :directory (butlast dir)
                   :name      nil
                   :type      nil
                   :version   nil
                   :defaults  pathname)))

(defparameter *autolith-miser-source-root-default*
  (when *load-truename*
    (autolith-miser--parent-directory
     (make-pathname :name nil :type nil :version nil :defaults *load-truename*)))
  "The repository root captured when script/miser-env.lisp is loaded.")

(defun autolith-miser-source-root ()
  "Return the Autolith repository root directory."
  (let ((configured (miser-sys:getenv "AUTOLITH_SOURCE_ROOT")))
    (cond
      ((and configured (plusp (length configured)))
       (let ((last-char (char configured (1- (length configured)))))
         (pathname (if (or (char= last-char #\/) (char= last-char #\\))
                       configured
                       (concatenate 'string configured "/")))))
      (*autolith-miser-source-root-default*
       *autolith-miser-source-root-default*)
      (t
       *default-pathname-defaults*))))

(defun autolith-miser-root ()
  "Return the Miser checkout root containing build/libraries/."
  (let ((configured (miser-sys:getenv "AUTOLITH_MISER_ROOT")))
    (cond
      ((and configured (plusp (length configured)))
       (let ((last-char (char configured (1- (length configured)))))
         (pathname (if (or (char= last-char #\/) (char= last-char #\\))
                       configured
                       (concatenate 'string configured "/")))))
      ((miser-sys:executable-pathname)
       (autolith-miser--parent-directory
        (make-pathname :name nil :type nil :version nil
                       :defaults (miser-sys:executable-pathname))))
      (t
       (error "Set AUTOLITH_MISER_ROOT to the Miser checkout directory.")))))

(defun autolith-miser--load-asdf (&optional (miser-root (autolith-miser-root)))
  "Load Miser's ported ASDF if it is not already present."
  (let ((asdf-file (merge-pathnames "build/libraries/miser-asdf/asdf.lisp" miser-root)))
    (unless (probe-file asdf-file)
      (error "Miser's ported ASDF is missing at ~A. Run `sbcl --script tools/libraries.lisp` in ~A."
             asdf-file miser-root))
    (unless (find-package "ASDF")
      (load asdf-file :verbose nil :print nil)))
  nil)

(autolith-miser--load-asdf)

(defun autolith-miser-cache-root ()
  "Return a short tape cache directory suitable for Windows path limits."
  (let ((configured (miser-sys:getenv "AUTOLITH_MISER_CACHE")))
    (if (and configured (plusp (length configured)))
        (uiop:ensure-directory-pathname (pathname configured))
        (merge-pathnames "mt/" (uiop:temporary-directory)))))

(defun autolith-miser-configure (&key (source-root (autolith-miser-source-root))
                                      (miser-root  (autolith-miser-root)))
  "Load Miser's ported ASDF and register Autolith and its patched dependencies."
  (autolith-miser--load-asdf miser-root)
  (let* ((miser-libs    (merge-pathnames "build/libraries/" miser-root))
         (source-root   (uiop:ensure-directory-pathname source-root))
         (auto-deps     (merge-pathnames ".miser-deps/" source-root))
         (ports-dir     (merge-pathnames "ports/miser/" source-root))
         (cache-root    (autolith-miser-cache-root))
         (miser-patched
           (loop for dir in (uiop:subdirectories miser-libs)
                 for name = (first (last (pathname-directory dir)))
                 when (and (> (length name) 6)
                           (string= name "miser-" :end1 6)
                           (not (string= name "miser-asdf")))
                   collect dir))
         (miser-patched-bases
           (mapcar (lambda (dir)
                     (subseq (first (last (pathname-directory dir))) 6))
                   miser-patched))
         (miser-unpatched
           (loop for dir in (uiop:subdirectories miser-libs)
                 for name = (first (last (pathname-directory dir)))
                 unless (or (and (> (length name) 6)
                                 (string= name "miser-" :end1 6))
                            (member name '("tape" "coalton" "maxima" "screamer")
                                    :test #'string-equal)
                            (member name miser-patched-bases :test #'string-equal))
                   collect dir))
         (ql-root       (merge-pathnames "ql/" auto-deps))
         (git-root      (merge-pathnames "git/" auto-deps))
         (ql-dirs       (and (uiop:directory-exists-p ql-root)
                             (uiop:subdirectories ql-root)))
         (git-dirs      (and (uiop:directory-exists-p git-root)
                             (uiop:subdirectories git-root))))
    (asdf:initialize-source-registry
     `(:source-registry
       (:directory ,source-root)
       (:tree ,ports-dir)
       ,@(mapcar (lambda (dir) (list ':directory dir)) miser-ext:*module-directories*)
       ,@(mapcar (lambda (dir) (list ':directory dir)) miser-patched)
       ,@(mapcar (lambda (dir) (list ':tree dir)) ql-dirs)
       ,@(mapcar (lambda (dir) (list ':tree dir)) git-dirs)
       ,@(mapcar (lambda (dir) (list ':directory dir)) miser-unpatched)
       :ignore-inherited-configuration))
    (asdf:initialize-output-translations
     `(:output-translations
       (,(namestring miser-libs) (,(namestring (merge-pathnames "m/" cache-root)) :implementation))
       (,(namestring auto-deps)  (,(namestring (merge-pathnames "a/" cache-root)) :implementation))
       (,(namestring source-root) (,(namestring (merge-pathnames "s/" cache-root)) :implementation))
       (t (,(namestring (merge-pathnames "o/" cache-root)) :implementation))
       :ignore-inherited-configuration))
    (values source-root miser-root)))

(defun autolith-miser--find-windows-openssl (source-root)
  "Locate a matching Windows OpenSSL (libcrypto, libssl) DLL pair.

Matches bin/autolith-openssl.ps1: explicit environment variables,
AUTOLITH_OPENSSL_DIRECTORY, <source-root>/native/openssl, Git for Windows
derived from git.exe on PATH, and standard Windows install directories."
  (let ((explicit-crypto (miser-sys:getenv "AUTOLITH_OPENSSL_CRYPTO_LIBRARY"))
        (explicit-ssl    (miser-sys:getenv "AUTOLITH_OPENSSL_SSL_LIBRARY")))
    (when (and explicit-crypto (plusp (length explicit-crypto))
               explicit-ssl (plusp (length explicit-ssl)))
      (return-from autolith-miser--find-windows-openssl
        (values (uiop:native-namestring (uiop:parse-native-namestring explicit-crypto))
                (uiop:native-namestring (uiop:parse-native-namestring explicit-ssl))))))
  (let ((candidates nil))
    (let ((configured-dir (miser-sys:getenv "AUTOLITH_OPENSSL_DIRECTORY")))
      (when (and configured-dir (plusp (length configured-dir)))
        (push (uiop:ensure-directory-pathname (uiop:parse-native-namestring configured-dir))
              candidates)))
    (push (merge-pathnames "native/openssl/" (uiop:ensure-directory-pathname source-root))
          candidates)
    ;; Derive Git for Windows ucrt64/bin and mingw64/bin from git.exe on PATH.
    (let ((path-env (or (miser-sys:getenv "PATH") "")))
      (dolist (entry (uiop:split-string path-env :separator ";"))
        (when (plusp (length entry))
          (let* ((dir (ignore-errors
                        (uiop:ensure-directory-pathname (uiop:parse-native-namestring entry))))
                 (git (and dir (merge-pathnames "git.exe" dir))))
            (when (and git (probe-file git))
              (let* ((parts    (pathname-directory dir))
                     (leaf     (first (last parts)))
                     (parent   (butlast parts))
                     (git-root (if (and (string-equal leaf "bin")
                                        (member (first (last parent)) '("ucrt64" "mingw64")
                                                :test #'string-equal))
                                   (make-pathname :directory (butlast parent) :defaults dir)
                                   (make-pathname :directory parent :defaults dir))))
                (push (merge-pathnames "ucrt64/bin/" git-root) candidates)
                (push (merge-pathnames "mingw64/bin/" git-root) candidates)))))))
    (dolist (fallback '("C:/Program Files/Git/mingw64/bin/"
                        "C:/Program Files/Git/ucrt64/bin/"
                        "C:/Program Files/OpenSSL-Win64/bin/"
                        "C:/msys64/ucrt64/bin/"
                        "C:/msys64/mingw64/bin/"))
      (push (uiop:parse-native-namestring fallback) candidates))
    (dolist (dir (nreverse candidates))
      (when (uiop:directory-exists-p dir)
        (dolist (major '(4 3))
          (let ((crypto (merge-pathnames (format nil "libcrypto-~D-x64.dll" major) dir))
                (ssl    (merge-pathnames (format nil "libssl-~D-x64.dll" major) dir)))
            (when (and (probe-file crypto) (probe-file ssl))
              (return-from autolith-miser--find-windows-openssl
                (values (uiop:native-namestring (truename crypto))
                        (uiop:native-namestring (truename ssl))))))))))
  (values nil nil))

(defun autolith-miser-configure-openssl (source-root)
  "Configure CL+SSL with discovered Windows OpenSSL DLLs before loading Autolith."
  (when (uiop:os-windows-p)
    (multiple-value-bind (crypto ssl)
        (autolith-miser--find-windows-openssl source-root)
      (when (and crypto ssl)
        (asdf:load-system ':cl+ssl/config)
        (eval `(,(find-symbol "DEFINE-LIBCRYPTO-PATH" "CL+SSL/CONFIG") ,crypto))
        (eval `(,(find-symbol "DEFINE-LIBSSL-PATH" "CL+SSL/CONFIG") ,ssl)))))
  nil)
