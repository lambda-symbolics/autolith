(in-package #:autolith)

;;;; -- AUI Release Stage --

(defparameter *release-aui-native-manifest* "share/aui/native-manifest"
  "Name of the optional manifest of packager-supplied GUI files.")

(-> release-aui--fail (string &rest t) nil)
(defun release-aui--fail (control &rest arguments)
  "Signal a stage error with the diagnostic formatted from CONTROL and ARGUMENTS."
  (error 'release-aui-error :message (apply #'format nil control arguments)))

(-> release-aui--root ((or string pathname)) pathname)
(defun release-aui--root (stage)
  "Return the absolute directory pathname of a standalone AUI STAGE."
  (let* ((path      (uiop:ensure-directory-pathname
                     (if (stringp stage) (uiop:parse-native-namestring stage) stage)))
         (directory (pathname-directory path)))
    (unless (and (uiop:absolute-pathname-p path) (not (wild-pathname-p path))
                 (rest directory) (every #'stringp (rest directory)))
      (release-aui--fail "The stage must be an absolute directory below the filesystem root: ~S."
                         stage))
    path))

(-> release-aui--native-target (string) (values string string string keyword))
(defun release-aui--native-target (platform)
  "Return the BUILD system, uname architecture, bridge suffix, and ABI for PLATFORM."
  (cond
    ((string= platform "x86_64-linux")
     (values "Linux" "x86_64" "so" ':glibc))
    ((string= platform "aarch64-linux")
     (values "Linux" "aarch64" "so" ':glibc))
    ((string= platform "x86_64-linux-musl")
     (values "Linux" "x86_64" "so" ':musl))
    ((string= platform "aarch64-linux-musl")
     (values "Linux" "aarch64" "so" ':musl))
    ((string= platform "arm64-darwin")
     (values "Darwin" "arm64" "dylib" ':darwin))
    ((string= platform "x86_64-darwin")
     (values "Darwin" "x86_64" "dylib" ':darwin))
    ((string= platform "x86_64-freebsd")
     (values "FreeBSD" "amd64" "so" ':freebsd))
    ((string= platform "x86_64-netbsd")
     (values "NetBSD" "amd64" "so" ':netbsd))
    ((string= platform "x86_64-openbsd")
     (values "OpenBSD" "amd64" "so" ':openbsd))
    (t
     (release-aui--fail "AUI is not supported on ~A." platform))))

(-> release-aui--required-paths (string) list)
(defun release-aui--required-paths (suffix)
  "Return the sorted set of paths from the pinned upstream stage for bridge SUFFIX."
  (list "bin/aui"
        (format nil "lib/aui/liblightfast.~A" suffix)
        "libexec/aui/aui"
        "share/aui/BUILD"
        "share/aui/LICENSE.lisp"
        "share/aui/assets/fonts/cmu-typewriter-OFL.txt"
        "share/aui/assets/fonts/cmu-typewriter-bold-italic.ttf"
        "share/aui/assets/fonts/cmu-typewriter-bold.ttf"
        "share/aui/assets/fonts/cmu-typewriter-italic.ttf"
        "share/aui/assets/fonts/cmu-typewriter-regular.ttf"
        "share/aui/assets/icon.png"
        "share/aui/assets/mascot-dark.png"
        "share/aui/assets/mascot.png"
        "share/aui/manifest"))

(-> release-aui--path-segment-p (string &optional integer) boolean)
(defun release-aui--path-segment-p (segment &optional (end (length segment)))
  "Return true if SEGMENT up to END is a literal, nonhidden pathname component."
  (and (plusp end)
       (char/= (char segment 0) #\.)
       (loop for index below end
             always (find (char segment index)
                          "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789._+-"))))

(-> release-aui--freebsd-epoch-segment-p (string) boolean)
(defun release-aui--freebsd-epoch-segment-p (segment)
  "Return true if SEGMENT is a package name followed by a comma and decimal epoch."
  (let ((comma (position #\, segment)))
    (and comma (< comma (1- (length segment)))
         (release-aui--path-segment-p segment comma)
         (loop for index from (1+ comma) below (length segment)
               always (find (char segment index) "0123456789")))))

(-> release-aui--path-p (string &key (:directory-p boolean)) boolean)
(defun release-aui--path-p (relative &key directory-p)
  "Return true for a literal relative filename or directory named by RELATIVE.

Allow a FreeBSD epoch in the package directory directly below the FreeBSD
license directory. If DIRECTORY-P, permit a path that ends at that directory."
  (let ((segments (uiop:split-string relative :separator "/")))
    (loop for tail on segments
          for segment = (first tail)
          for index from 0
          always (or (release-aui--path-segment-p segment)
                     (and (= index 4) (or directory-p (rest tail))
                          (equal (subseq segments 0 4) '("share" "aui" "licenses" "freebsd"))
                          (release-aui--freebsd-epoch-segment-p segment))))))

(-> release-aui--path-prefix-p (string string) boolean)
(defun release-aui--path-prefix-p (prefix relative)
  "Return true if RELATIVE is below the directory named by PREFIX."
  (and (< (length prefix) (length relative))
       (string= prefix relative :end2 (length prefix))
       (char= (char relative (length prefix)) #\/)))

(-> release-aui--inventory (pathname boolean) list)
(defun release-aui--inventory (root projected-p)
  "List the sorted regular GUI files below ROOT without following staged links.

If PROJECTED-P, ignore unrelated archive files outside the GUI prefixes."
  (let ((shared '("bin" "lib" "libexec" "share"))
        (owned  '("lib/aui" "libexec/aui" "share/aui"))
        (files  nil))
    (labels ((visible-p (relative)
               (or (string= relative "bin/aui")
                   (member relative shared :test #'string=)
                   (member relative owned :test #'string=)
                   (some (lambda (prefix) (release-aui--path-prefix-p prefix relative))
                         owned)))

             (walk (relative)
               (let* ((path   (uiop:parse-native-namestring
                               (if relative
                                   (concatenate 'string (uiop:native-namestring root) relative)
                                   (string-right-trim "/" (uiop:native-namestring root)))))
                      (status (platform-path-status *platform* path))
                      (kind   (and status (platform-file-status-kind status))))
                 (cond
                   ((eq kind ':directory)
                    (when (equal relative "bin/aui")
                      (release-aui--fail "Expected a regular file at ~A." relative))
                    (let ((previous files))
                      (dolist (name (platform-list-directory *platform* path))
                        (let ((child (if relative
                                         (concatenate 'string relative "/" name)
                                         name)))
                          (cond
                            ((visible-p child)
                             (unless (release-aui--path-p child :directory-p t)
                               (release-aui--fail "Invalid stage path: ~S." child))
                             (walk child))
                            ((not projected-p)
                             (release-aui--fail "Unexpected stage path: ~S." child)))))
                      (when (and (eq previous files) relative
                                 (not (and projected-p (member relative shared :test #'string=))))
                        (release-aui--fail "Unexpected empty stage directory: ~A." relative))))
                   ((and (eq kind ':file) relative
                         (not (member relative shared :test #'string=))
                         (not (member relative owned :test #'string=)))
                    (push relative files))
                   (t
                    (release-aui--fail "Expected a real directory or regular file at ~A, found ~S."
                                       (or relative root) kind))))))
      (walk nil))
    (sort files #'string<)))

(-> release-aui--read-lines (pathname string) list)
(defun release-aui--read-lines (root relative)
  "Read the UTF-8 lines of the inventoried regular file RELATIVE below ROOT."
  (handler-case
      (uiop:read-file-lines (merge-pathnames relative root) :external-format ':utf-8)
    (error (cause)
      (release-aui--fail "Could not read ~A: ~A" relative cause))))

(-> release-aui--build-fields (list) list)
(defun release-aui--build-fields (lines)
  "Parse exactly the printable key-value fields of format 1 BUILD LINES."
  (let ((required '("format" "aui" "autolith" "lightfast" "sbcl" "system"
                    "architecture" "native_target" "compiler" "build_os" "build_libc"))
        (fields   nil))
    (dolist (line lines)
      (let* ((separator (position #\= line))
             (key       (and separator (subseq line 0 separator))))
        (unless (and key (member key required :test #'string=)
                     (not (assoc key fields :test #'string=))
                     (< (1+ separator) (length line))
                     (every (lambda (character) (<= 32 (char-code character) 126)) line))
          (release-aui--fail "Malformed or repeated BUILD field: ~S." line))
        (push (cons key (subseq line (1+ separator))) fields)))
    (unless (= (length required) (length fields))
      (release-aui--fail "BUILD does not contain every format 1 field."))
    fields))

(-> release-aui--numeric-version-p (string) boolean)
(defun release-aui--numeric-version-p (version)
  "Return true if VERSION contains only nonempty dot-separated decimal numbers."
  (every (lambda (piece)
           (and (plusp (length piece))
                (every (lambda (character) (char<= #\0 character #\9)) piece)))
         (uiop:split-string version :separator ".")))

(-> release-aui--versioned-name-p (string string &key (:version-optional-p boolean)) boolean)
(defun release-aui--versioned-name-p (prefix name &key version-optional-p)
  "Return true if NAME starts with PREFIX and has a decimal version, if required."
  (and (uiop:string-prefix-p prefix name)
       (or (and version-optional-p (string= prefix name))
           (release-aui--numeric-version-p (subseq name (length prefix))))))

(-> release-aui--compiler-target-p (string keyword string) boolean)
(defun release-aui--compiler-target-p (target abi architecture)
  "Return true if compiler TARGET identifies ABI and the uname ARCHITECTURE."
  (let* ((parts       (uiop:split-string target :separator "-"))
         (machine     (first parts))
         (vendor      (second parts))
         (os          (third parts))
         (environment (nthcdr 3 parts)))
    (ecase abi
      ((:glibc :musl)
       (let ((linux-abi (list "linux" (if (eq abi ':musl) "musl" "gnu"))))
         (and (string= machine architecture)
              (or (equal (rest parts) linux-abi)
                  (and (equal (nthcdr 2 parts) linux-abi)
                       (plusp (length vendor))
                       (every (lambda (character)
                                (or (char<= #\a character #\z)
                                    (char<= #\0 character #\9)
                                    (char= character #\_)))
                              vendor))))))
      (:darwin
       (and (or (string= machine architecture)
                (and (string= architecture "arm64") (string= machine "aarch64")))
            (equal vendor "apple") os (null environment)
            (some (lambda (name)
                    (release-aui--versioned-name-p name os :version-optional-p t))
                  '("darwin" "macosx"))))
      (:freebsd
       (and (string= machine "x86_64") (equal vendor "unknown") os (null environment)
            (release-aui--versioned-name-p "freebsd" os)))
      (:netbsd
       (and (string= machine "x86_64") (null environment)
            (or (and (equal vendor "") (equal os "netbsd"))
                (and (equal vendor "unknown") os
                     (release-aui--versioned-name-p "netbsd" os :version-optional-p t)))))
      (:openbsd
       (and (not (null (member machine '("amd64" "x86_64") :test #'equal)))
            (equal vendor "unknown") os (null environment)
            (release-aui--versioned-name-p "openbsd" os))))))

(-> release-aui--build-libc-p (string &key (:abi keyword) (:system string) (:architecture string)) boolean)
(defun release-aui--build-libc-p (libc &key abi system architecture)
  "Return true if LIBC identifies ABI on SYSTEM and ARCHITECTURE."
  (ecase abi
    (:glibc
     (release-aui--versioned-name-p "glibc " libc))
    (:musl
     (string= libc (format nil "musl libc (~A)" architecture)))
    (:darwin
     (string= libc "libSystem"))
    ((:freebsd :netbsd :openbsd)
     (string= libc (format nil "~A base libc" system)))))

(-> release-aui--validate-build
    (list &key (:system string) (:architecture string) (:abi keyword) (:commits list) (:runtime-version string)) null)
(defun release-aui--validate-build (fields &key system architecture abi commits runtime-version)
  "Require upstream BUILD FIELDS to match SYSTEM, ARCHITECTURE, ABI, COMMITS, and RUNTIME-VERSION."
  (flet ((field (key)
           (rest (assoc key fields :test #'string=))))
    (dolist (entry (list* (cons "format" "1") (cons "system" system)
                         (cons "sbcl" (format nil "SBCL ~A" runtime-version))
                         (cons "architecture" architecture) commits))
      (let* ((key      (first entry))
             (expected (rest entry))
             (actual   (field key)))
        (unless (and (string= actual expected)
                     (or (not (member key '("aui" "autolith" "lightfast") :test #'string=))
                         (release-commit-valid-p actual)))
          (release-aui--fail "BUILD ~A is ~S, expected ~S." key actual expected))))
    (unless (release-aui--compiler-target-p (field "native_target") abi architecture)
      (release-aui--fail "BUILD native_target does not match ~A ~A (~(~A~)): ~S."
                         system architecture abi (field "native_target")))
    (unless (release-aui--build-libc-p (field "build_libc") :abi abi :system system :architecture architecture)
      (release-aui--fail "BUILD build_libc does not match ~A (~(~A~)): ~S."
                         system abi (field "build_libc"))))
  nil)

(-> release-aui--native-paths (list list) list)
(defun release-aui--native-paths (lines required)
  "Return separately recorded native and license paths from format 1 LINES."
  (let ((paths (rest lines)))
    (unless (and (equal (first lines) "format=1") paths)
      (release-aui--fail "The native manifest must contain format=1 and at least one path."))
    (loop for tail on paths
          for path = (first tail)
          for next = (second tail)
          unless (and (release-aui--path-p path)
                      (not (member path required :test #'string=))
                      (or (release-aui--path-prefix-p "lib/aui" path)
                          (release-aui--path-prefix-p "share/aui/licenses" path))
                      (or (null next) (string< path next)))
            do (release-aui--fail "Invalid, duplicate, or unsorted native manifest path: ~S." path))
    paths))

(-> release-aui-validate
    (pathname &key (:platform string) (:commits list) (:runtime-version string) (:projected-p boolean)) list)
(defun release-aui-validate (root &key platform commits runtime-version projected-p)
  "Validate the AUI stage at ROOT against PLATFORM, COMMITS, and RUNTIME-VERSION.

If PROJECTED-P, validate only the GUI portion of a full archive tree. Return the
sorted list of validated relative files, including both manifests when present."
  (multiple-value-bind (system architecture suffix abi) (release-aui--native-target platform)
    (let* ((required (release-aui--required-paths suffix))
           (files    (release-aui--inventory root projected-p))
           (record   (member *release-aui-native-manifest* files :test #'string=)))
      (dolist (path required)
        (unless (member path files :test #'string=)
          (release-aui--fail "Required AUI file is missing: ~A." path))
        (unless (plusp (platform-file-status-size
                        (platform-path-status *platform* (merge-pathnames path root))))
          (release-aui--fail "Required AUI file is empty: ~A." path)))
      (unless (equal required (release-aui--read-lines root "share/aui/manifest"))
        (release-aui--fail "The upstream AUI manifest does not match the sorted pinned paths."))
      (release-aui--validate-build
       (release-aui--build-fields (release-aui--read-lines root "share/aui/BUILD"))
       :system system :architecture architecture :abi abi :commits commits :runtime-version runtime-version)
      (let ((expected (if record
                          (sort (append required
                                        (list *release-aui-native-manifest*)
                                        (release-aui--native-paths
                                         (release-aui--read-lines root *release-aui-native-manifest*)
                                         required))
                                #'string<)
                          required)))
        (unless (equal files expected)
          (release-aui--fail "AUI inventory differs from the manifests. Missing: ~S. Extra: ~S."
                             (set-difference expected files :test #'string=)
                             (set-difference files expected :test #'string=))))
      (dolist (path '("bin/aui" "libexec/aui/aui"))
        (unless (platform-executable-file-p *platform* (merge-pathnames path root))
          (release-aui--fail "AUI program is not executable: ~A." path)))
      files)))

(-> release-aui-copy (pathname pathname list) null)
(defun release-aui-copy (stage release-root files)
  "Copy the validated relative FILES from STAGE to RELEASE-ROOT.

Preserve executability without copying special modes or links."
  (handler-case
      (dolist (path files)
        (let* ((source (merge-pathnames path stage))
               (target (merge-pathnames path release-root))
               (mode   (if (platform-executable-file-p *platform* source) #o755 #o644)))
          (ensure-directories-exist target)
          (with-open-stream (input (platform-open-regular-file *platform* source))
            (with-open-stream (output (platform-open-new-file *platform* target))
              (uiop:copy-stream-to-stream input output :element-type '(unsigned-byte 8))))
          (setf (platform-file-permissions *platform* target) mode)))
    (error (cause)
      (release-aui--fail "Could not copy the AUI stage: ~A" cause)))
  nil)

(define-condition release-aui-error (error)
  ((message
    :initarg       :message
    :reader        release-aui-error-message
    :type          string
    :documentation "The stage defect that prevented packaging."))
  (:report (lambda (condition stream)
             (write-string (release-aui-error-message condition) stream)))
  (:documentation "An invalid external AUI release stage."))
