;;;; -- Directory Roots --

;;; Per-user directory roots shared by the standalone build scripts.

(defun autolith-script-exclude-nested-contribs ()
  "Exclude nested SBCL contrib directories that repeat a top-level system file.

Some installations, such as the one from nixpkgs, keep each contrib both as
contrib/NAME.asd and as contrib/NAME/NAME.asd. ASDF scans the implementation
directory as a tree and warns about each such pair. Excluding the nested
directories leaves one definition of each contrib for the first search."
  (let ((contrib (merge-pathnames "contrib/" (uiop:lisp-implementation-directory))))
    (dolist (directory (uiop:subdirectories contrib))
      (let ((name (first (last (pathname-directory directory)))))
        (when (probe-file (make-pathname :name name :type "asd" :defaults contrib))
          (pushnew name asdf::*default-source-registry-exclusions* :test #'string=))))))

(autolith-script-exclude-nested-contribs)
(require :sb-posix)

(defun autolith-script-project-setup (source-root)
  "Select the locked setup, using the release snapshot during packaged builds."
  (let ((snapshot (uiop:getenvp "AUTOLITH_RELEASE_DEPENDENCY_SETUP")))
    (if snapshot
        (uiop:parse-native-namestring snapshot)
        (merge-pathnames ".qlot/setup.lisp" source-root))))

(defun autolith-script-inherited-dependencies-p ()
  "Return true if the environment provides the locked dependencies through ASDF.

AUTOLITH_DEPENDENCY_SOURCE with the value asdf selects this mode. The process
then uses the source registry and output translations that ASDF inherits
instead of a qlot setup."
  (and (equal (uiop:getenv "AUTOLITH_DEPENDENCY_SOURCE") "asdf") t))

(defun autolith-script-load-dependencies (setup)
  "Make the locked dependencies loadable and return the mode that provides them.

If the environment selects inherited dependencies, ignore SETUP, configure
ASDF from the environment and return :INHERITED. Otherwise load the qlot setup
file SETUP if it exists and return :LOCKED. Return NIL if neither provides the
dependencies."
  (cond
    ((autolith-script-inherited-dependencies-p)
     (autolith-script--configure-inherited-asdf)
     ':inherited)
    ((and setup (probe-file setup))
     (asdf:initialize-source-registry '(:source-registry :ignore-inherited-configuration))
     (load setup)
     ':locked)
    (t
     nil)))

(defun autolith-script-load-system (system)
  "Load SYSTEM through Quicklisp if a setup provides it, and through ASDF otherwise.

Quicklisp downloads a missing system from the global distribution. ASDF loads
only systems that the configured source registry already contains."
  (if (find-package '#:ql)
      (uiop:symbol-call '#:ql '#:quickload system :silent t)
      (asdf:load-system system))
  nil)

(defun autolith-script-register-repository-lodes (source-root)
  "Register the ASDF manifests of repository lodes beneath SOURCE-ROOT."
  (dolist (manifest (directory (merge-pathnames "lodes/*/*.asd" source-root)))
    (asdf:load-asd manifest))
  nil)

(defun autolith-script-preload-repository-lodes (source-root)
  "Load repository lode code before configuration without activating registrations.

Record each source directory for image provenance."
  (autolith-script-register-repository-lodes source-root)
  (dolist (manifest (directory (merge-pathnames "lodes/*/*.asd" source-root)))
    (asdf:load-system (pathname-name manifest))
    (pushnew (enough-namestring (uiop:pathname-directory-pathname manifest) source-root)
             (symbol-value (find-symbol "*RUNTIME-SOURCE-DIRECTORIES*" "AUTOLITH"))
             :test #'equal))
  nil)

(defun autolith-script--configure-inherited-asdf ()
  "Configure ASDF from the environment for inherited dependencies.

If ASDF names a file, load that ASDF, which compiled the provided FASLs. If
AUTOLITH_NIX_SOURCE_ROOT and AUTOLITH_ASDF_CACHE are both set, redirect the
output of that read-only source root to the writable cache. The inherited
output translations must then map the source root."
  (let ((asdf-file (uiop:getenvp "ASDF")))
    (when asdf-file
      (load asdf-file)))
  (let ((source-root (uiop:getenvp "AUTOLITH_NIX_SOURCE_ROOT"))
        (cache-root  (uiop:getenvp "AUTOLITH_ASDF_CACHE")))
    (when (and source-root cache-root)
      (let* ((source        (uiop:ensure-directory-pathname source-root))
             (configuration (asdf/output-translations:parse-output-translations-string
                             (uiop:getenv "ASDF_OUTPUT_TRANSLATIONS")))
             (entry
               (find-if (lambda (candidate)
                          (and (consp candidate)
                               (stringp (first candidate))
                               (uiop:pathname-equal
                                source
                                (uiop:ensure-directory-pathname (first candidate)))))
                        (rest configuration))))
        (unless entry
          (error "The ASDF output translations do not map the source root ~A." source-root))
        (setf (second entry) (format nil "~A//" cache-root))
        (asdf:initialize-output-translations configuration))))
  nil)

(defun autolith-script-configure-cffi ()
  "Load CFFI and add the Guix profile library directory when it exists."
  (autolith-script-load-system :cffi)
  (let ((directory   (merge-pathnames ".guix-profile/lib/" (user-homedir-pathname)))
        (directories (find-symbol "*FOREIGN-LIBRARY-DIRECTORIES*" "CFFI")))
    (when (probe-file directory)
      (pushnew directory (symbol-value directories) :test #'equal))))

(defun autolith-script-configure-locked-cffi ()
  "Configure CFFI and apply the selected OpenSSL DLL paths on Windows."
  (autolith-script-configure-cffi)
  (when (uiop:os-windows-p)
    (let* ((crypto-variable "AUTOLITH_OPENSSL_CRYPTO_LIBRARY")
           (ssl-variable    "AUTOLITH_OPENSSL_SSL_LIBRARY")
           (crypto          (uiop:getenvp crypto-variable))
           (ssl             (uiop:getenvp ssl-variable)))
      (when (or crypto ssl)
        (unless (and crypto ssl)
          (error "Set both ~A and ~A to select the OpenSSL DLLs." crypto-variable ssl-variable))
        (unless (and (uiop:absolute-pathname-p (uiop:parse-native-namestring crypto))
                     (uiop:absolute-pathname-p (uiop:parse-native-namestring ssl)))
          (error "Set ~A and ~A to absolute paths to the OpenSSL DLLs." crypto-variable ssl-variable))
        (autolith-script-load-system :cl+ssl/config)
        ;; CL+SSL/CONFIG requires literal path strings and is loaded above.
        (eval `(,(find-symbol "DEFINE-LIBCRYPTO-PATH" "CL+SSL/CONFIG") ,crypto))
        (eval `(,(find-symbol "DEFINE-LIBSSL-PATH" "CL+SSL/CONFIG") ,ssl))))))

(defun autolith-script-setenv (name value)
  "Set environment variable NAME to VALUE for this process and its children.

Windows keeps two environments: sb-posix:setenv updates the C runtime's copy,
while children and uiop:getenv see the process block, which the runtime only
updates for variables this process did not inherit. The block is set through
SetEnvironmentVariableW, found at run time so POSIX hosts never reference it."
  (sb-posix:setenv name value 1)
  (when (uiop:os-windows-p)
    (let ((address (sb-sys:find-foreign-symbol-address "SetEnvironmentVariableW")))
      (when address
        (sb-alien:alien-funcall
         (sb-alien:sap-alien (sb-sys:int-sap address)
                             (function sb-alien:int
                                       (sb-alien:c-string :external-format :ucs-2le)
                                       (sb-alien:c-string :external-format :ucs-2le)))
         name value))))
  nil)

(defun autolith-script-unsetenv (name)
  "Remove environment variable NAME for this process and its children."
  (sb-posix:unsetenv name)
  (when (uiop:os-windows-p)
    (let ((address (sb-sys:find-foreign-symbol-address "SetEnvironmentVariableW")))
      (when address
        (sb-alien:alien-funcall
         (sb-alien:sap-alien (sb-sys:int-sap address)
                             (function sb-alien:int
                                       (sb-alien:c-string :external-format :ucs-2le)
                                       (sb-alien:c-string :external-format :ucs-2le)))
         name nil))))
  nil)

(defun autolith-script-clear-read-only (pathname)
  "Clear the Windows read-only attribute of PATHNAME when it carries one.

A file an older build protected with chmod carries the attribute, and Windows
then refuses to rename over or delete it whatever its directory allows. POSIX
hosts have no such attribute and return at once."
  (when (and (uiop:os-windows-p) (probe-file pathname))
    (let ((get-address (sb-sys:find-foreign-symbol-address "GetFileAttributesW"))
          (set-address (sb-sys:find-foreign-symbol-address "SetFileAttributesW"))
          (native      (uiop:native-namestring pathname)))
      (when (and get-address set-address)
        (let ((attributes
                (sb-alien:alien-funcall
                 (sb-alien:sap-alien (sb-sys:int-sap get-address)
                                     (function (sb-alien:unsigned 32)
                                               (sb-alien:c-string :external-format :ucs-2le)))
                 native)))
          (when (and (/= attributes #xFFFFFFFF) (logtest attributes 1))
            (sb-alien:alien-funcall
             (sb-alien:sap-alien (sb-sys:int-sap set-address)
                                 (function sb-alien:int
                                           (sb-alien:c-string :external-format :ucs-2le)
                                           (sb-alien:unsigned 32)))
             native (logandc2 attributes 1)))))))
  nil)

(defun autolith-script-replace-file (source target)
  "Rename SOURCE over TARGET, first clearing a Windows read-only attribute on TARGET."
  (autolith-script-clear-read-only target)
  (uiop:rename-file-overwriting-target source target))

(defun autolith-script-set-file-mode (pathname mode)
  "Give PATHNAME POSIX MODE where modes exist.

Windows keeps the access list the private data root gives its files: chmod
there only sets the read-only attribute, which would block the replacement the
next build performs."
  (unless (uiop:os-windows-p)
    (sb-posix:chmod (uiop:native-namestring pathname) mode))
  nil)

(defun autolith-script-environment-directory (variable)
  "Return the absolute directory VARIABLE names, or NIL when unset or relative."
  (let ((value (uiop:getenv variable)))
    (when (and value (plusp (length value)))
      (let ((pathname
              (if (uiop:os-windows-p)
                  (uiop:ensure-directory-pathname
                   (uiop:parse-native-namestring value))
                  (uiop:parse-native-namestring
                   (if (char= (char value (1- (length value))) #\/)
                       value
                       (concatenate 'string value "/"))))))
        (when (uiop:absolute-pathname-p pathname)
          pathname)))))

(defun autolith-script-known-folder (variable)
  "Return the Windows shell folder that environment VARIABLE names."
  (or (autolith-script-environment-directory variable)
      (error "The ~A environment variable does not name an absolute directory."
             variable)))

(defun autolith-script-application-directory ()
  "Return the relative directory pathname named by AUTOLITH_DIRECTORY_NAME.

The default is autolith/ if the variable is unset or empty. Signal an error
if the value does not match the ASCII pattern ^[A-Za-z0-9][A-Za-z0-9._-]*$."
  (let ((name (uiop:getenv "AUTOLITH_DIRECTORY_NAME")))
    (cond
      ((or (null name) (zerop (length name)))
       (make-pathname :directory '(:relative "autolith")))
      ((and (char< (char name 0) (code-char 128))
            (alphanumericp (char name 0))
            (every (lambda (character)
                     (and (char< character (code-char 128))
                          (or (alphanumericp character)
                              (find character ".-_"))))
                   name))
       (make-pathname :directory (list :relative name)))
      (t
       (error "AUTOLITH_DIRECTORY_NAME ~S is not a portable directory name." name)))))

(defun autolith-application-root (kind)
  "Return Autolith's per-user directory of KIND, one of :config, :data, :state, or :cache."
  (let* ((directory (autolith-script-application-directory))
         (variable  (ecase kind
                      (:config
                       "XDG_CONFIG_HOME")
                      (:data
                       "XDG_DATA_HOME")
                      (:state
                       "XDG_STATE_HOME")
                      (:cache
                       "XDG_CACHE_HOME")))
         (xdg       (autolith-script-environment-directory variable)))
    (cond
      (xdg
       (merge-pathnames directory xdg))
      ((and (uiop:os-windows-p) (eq kind :config))
       (merge-pathnames directory (autolith-script-known-folder "APPDATA")))
      ((uiop:os-windows-p)
       (merge-pathnames (merge-pathnames (ecase kind
                                           (:data
                                            "data/")
                                           (:state
                                            "state/")
                                           (:cache
                                            "cache/"))
                                         directory)
                        (autolith-script-known-folder "LOCALAPPDATA")))
      (t
       (merge-pathnames directory
                        (merge-pathnames (ecase kind
                                           (:config
                                            ".config/")
                                           (:data
                                            ".local/share/")
                                           (:state
                                            ".local/state/")
                                           (:cache
                                            ".cache/"))
                                         (user-homedir-pathname)))))))

(defun autolith-script-sbcl-command ()
  "Return the SBCL executable in AUTOLITH_SBCL, or the one that runs this process."
  (or (uiop:getenvp "AUTOLITH_SBCL")
      (uiop:native-namestring sb-ext:*runtime-pathname*)))
