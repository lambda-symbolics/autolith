(in-package #:autolith)

;;;; -- AUI Release Tests --

(defparameter *release-aui-tests-commit* "0123456789abcdef0123456789abcdef01234567"
  "The fixture commit for the upstream GUI and graphics bridge.")

(defparameter *release-aui-tests-paths*
  '("bin/aui" "lib/aui/liblightfast.so" "libexec/aui/aui" "share/aui/BUILD"
    "share/aui/LICENSE.lisp" "share/aui/assets/fonts/cmu-typewriter-OFL.txt"
    "share/aui/assets/fonts/cmu-typewriter-bold-italic.ttf"
    "share/aui/assets/fonts/cmu-typewriter-bold.ttf"
    "share/aui/assets/fonts/cmu-typewriter-italic.ttf"
    "share/aui/assets/fonts/cmu-typewriter-regular.ttf"
    "share/aui/assets/icon.png" "share/aui/assets/mascot-dark.png"
    "share/aui/assets/mascot.png" "share/aui/manifest")
  "The Linux file inventory of the upstream AUI stage.")

(defparameter *release-aui-tests-targets*
  '(("x86_64-linux" "so" "Linux" "x86_64" "x86_64-pc-linux-gnu" "glibc 2.39")
    ("aarch64-linux" "so" "Linux" "aarch64" "aarch64-linux-gnu" "glibc 2.39")
    ("x86_64-linux-musl" "so" "Linux" "x86_64" "x86_64-alpine-linux-musl" "musl libc (x86_64)")
    ("aarch64-linux-musl" "so" "Linux" "aarch64" "aarch64-alpine-linux-musl" "musl libc (aarch64)")
    ("arm64-darwin" "dylib" "Darwin" "arm64" "arm64-apple-darwin24.6.0" "libSystem")
    ("x86_64-darwin" "dylib" "Darwin" "x86_64" "x86_64-apple-darwin23.6.0" "libSystem")
    ("x86_64-freebsd" "so" "FreeBSD" "amd64" "x86_64-unknown-freebsd14.3" "FreeBSD base libc")
    ("x86_64-netbsd" "so" "NetBSD" "amd64" "x86_64--netbsd" "NetBSD base libc")
    ("x86_64-openbsd" "so" "OpenBSD" "amd64" "amd64-unknown-openbsd7.9" "OpenBSD base libc"))
  "The bridge suffix and native BUILD metadata for each AUI release platform.")

(-> release-aui-tests--commits (string) list)
(defun release-aui-tests--commits (commit)
  "Return the expected BUILD commits for fixture source COMMIT."
  (list (cons "aui" *release-aui-tests-commit*) (cons "autolith" commit)
        (cons "lightfast" *release-aui-tests-commit*)))

(-> release-aui-tests--build-lines (string &optional list) list)
(defun release-aui-tests--build-lines (commit &optional (target (first *release-aui-tests-targets*)))
  "Return the fixture BUILD record for COMMIT and TARGET."
  (destructuring-bind (platform suffix system architecture compiler-target libc) target
    (declare (ignore platform suffix))
    (append (list "format=1" "sbcl=SBCL 2.6.10" "compiler=fixture cc"
                  (format nil "system=~A" system)
                  (format nil "architecture=~A" architecture)
                  (format nil "native_target=~A" compiler-target)
                  (format nil "build_os=fixture ~A" system)
                  (format nil "build_libc=~A" libc))
            (loop for (key . value) in (release-aui-tests--commits commit)
                  collect (format nil "~A=~A" key value)))))

(-> release-aui-tests--replace-build-field (list string (option string)) list)
(defun release-aui-tests--replace-build-field (lines key value)
  "Replace KEY in BUILD LINES with VALUE, or omit it if VALUE is nil."
  (let ((other (remove-if (lambda (line)
                            (uiop:string-prefix-p (concatenate 'string key "=") line))
                          lines)))
    (if value (cons (format nil "~A=~A" key value) other) other)))

(-> release-aui-tests--write-lines (pathname list) pathname)
(defun release-aui-tests--write-lines (path lines)
  "Write LINES to fixture PATH and return PATH."
  (test-write-text path (format nil "~{~A~%~}" lines)))

(-> release-aui-tests--stage (pathname string &key (:native-p boolean) (:target list)) list)
(defun release-aui-tests--stage (stage commit &key native-p (target (first *release-aui-tests-targets*)))
  "Populate STAGE with the fixture for COMMIT and TARGET and return the sorted paths.

If NATIVE-P, include a packager-supplied native tool and its license."
  (let ((paths (substitute (format nil "lib/aui/liblightfast.~A" (second target))
                           "lib/aui/liblightfast.so" *release-aui-tests-paths* :test #'string=)))
    (dolist (path paths)
      (test-write-text (merge-pathnames path stage) path))
    (release-aui-tests--write-lines (merge-pathnames "share/aui/BUILD" stage)
                                    (release-aui-tests--build-lines commit target))
    (release-aui-tests--write-lines (merge-pathnames "share/aui/manifest" stage) paths)
    (dolist (program '("bin/aui" "libexec/aui/aui"))
      (test-fixture-set-file-mode *platform* (merge-pathnames program stage) #o751))
    (when native-p
      (let ((native (list "lib/aui/tools/magick"
                          (if (equal (first target) "x86_64-freebsd")
                              "share/aui/licenses/freebsd/openssl-3.5.10_1,1/SOURCE"
                              "share/aui/licenses/ImageMagick.txt"))))
        (dolist (path native)
          (test-write-text (merge-pathnames path stage) path))
        (test-fixture-set-file-mode *platform* (merge-pathnames (first native) stage) #o751)
        (release-aui-tests--write-lines (merge-pathnames "share/aui/native-manifest" stage)
                                        (cons "format=1" native))
        (setf paths (sort (append paths (cons "share/aui/native-manifest" native)) #'string<))))
    (with-open-file (stream (merge-pathnames "share/aui/assets/icon.png" stage)
                            :direction ':output :if-exists ':supersede
                            :element-type '(unsigned-byte 8))
      (write-sequence #(0 255 128 10) stream))
    paths))

(-> release-aui-tests--openbsd-port (package pathname) null)
(defun release-aui-tests--openbsd-port (package root)
  "Test the OpenBSD port query with flavors, subpackages, and mismatched identities."
  (let ((port-query (symbol-function (find-symbol "STAGE--OPENBSD-PORT" package)))
        (url        "https://cdn.openbsd.org/pub/OpenBSD/7.9/ports.tar.gz")
        (file       "/usr/local/lib/libfixture.so"))
    (uiop:with-current-directory (root)
      (test-write-text (merge-pathnames "ports/infrastructure/mk/bsd.port.mk" root) "fixture ports tree")
      (dolist (case '(("jpeg-3.1.4.1v0" "graphics/jpeg" "graphics/jpeg" "FLAVOR=" nil "jpeg-3.1.4.1v0")
                      ("harfbuzz-14.1.0" "devel/harfbuzz,-main" "devel/harfbuzz"
                       "FLAVOR=" "SUBPACKAGE=-main" "harfbuzz-14.1.0")
                      ("fixture-1.0" "graphics/fixture,-lib,first,second" "graphics/fixture"
                       "FLAVOR=first second" "SUBPACKAGE=-lib" "fixture-1.0")
                      ("jpeg-3.1.4.1v0" "graphics/jpeg" "graphics/jpeg" "FLAVOR=" nil "jpeg-3.1.4.1")))
        (destructuring-bind (owner pkgpath port flavor subpackage actual) case
          (let* ((ports      (merge-pathnames "ports/" root))
                 (directory  (merge-pathnames (format nil "~A/" port) ports))
                 (distinfo   (merge-pathnames "distinfo" directory))
                 (invocation nil))
            (test-call-with-function-replacements
             (list (list 'uiop:run-program
                         (lambda (command &rest options)
                           (declare (ignore options))
                           (cond
                             ((equal command (list "pkg_info" "-E" file))
                              (list (format nil "~A: ~A" file owner)))
                             ((equal command (list "pkg_info" "-qP" owner))
                              pkgpath)
                             ((equal command '("uname" "-r"))
                              "7.9")
                             ((equal command '("sh" "-c" "LC_ALL=C exec \"$1\" --version" "sh" "gtar"))
                              (values '("tar (GNU tar) 1.35") nil 0))
                             ((equal (first command) "env")
                              (setf invocation command)
                              actual)
                             (t
                              (error "Unexpected OpenBSD port query command: ~S" command))))))
             (lambda ()
               (progv (list (find-symbol "*STAGE-ABI*" package)) (list (intern "OPENBSD" package))
                 (if (equal owner actual)
                     (test-assert (equal (multiple-value-list (funcall port-query file))
                                         (list owner port (format nil "~A#ports/~A/distinfo" url port) distinfo))
                                  "The OpenBSD query returns the exact package identity and port distinfo")
                     (fiveam:signals error (funcall port-query file))))))
            (test-assert (equal invocation
                                (append (list "env" flavor)
                                        (when subpackage (list subpackage))
                                        (list "make" "-C" (namestring directory)
                                              "show-indexed=FULLPKGNAME" "show-indexed"
                                              (format nil "PORTSDIR=~A" ports))))
                         "The OpenBSD query sets FLAVOR and any SUBPACKAGE in the subprocess environment"))))))
  nil)

(-> test-aui-release-native-producer () null)
(defun test-aui-release-native-producer ()
  "Test the build environment and the BSD loader and source adapters."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let* ((package    (find-package '#:cl-user))
           (script     (asdf:system-relative-pathname :autolith "script/stage-aui-release.lisp"))
           (library    (test-write-text (merge-pathnames "libfixture.so" root) "fixture"))
           (synthetic  (format nil "[vdso]~C[vdso]" #\Tab))
           (real       (format nil "libfixture.so~C~A" #\Tab library))
           (trace      nil)
           (invocation nil))
      (test-call-with-function-replacements
       (list (list 'uiop:run-program
                   (lambda (command &rest options)
                     (declare (ignore options))
                     (cond
                       ((equal command '("uname" "-s"))
                        (throw 'stage-entry nil))
                       ((equal (second command) "ldd")
                        trace)
                       ((equal (first command) "env")
                        (setf invocation command))
                       (t
                        (error "Unexpected native producer command: ~S" command))))))
       (lambda ()
         (let ((*package* package))
           (catch 'stage-entry (load script)))
         (uiop:with-current-directory (root)
           (dolist (path '("lightfast/LICENSE.lisp" "fltk-release-1.4.5/COPYING"
                           "fltk-release-1.4.5/png/LICENSE" "fltk-release-1.4.5/jpeg/README"
                           "fltk-release-1.4.5/zlib/README" "colorlisp/LICENSE"
                           "colorlisp/vendor/licenses/grammar.txt"))
             (test-write-text (merge-pathnames path root) "Fixture license contents."))
           (progv (list (find-symbol "*DARWIN-P*" package)) (list t)
             (test-call-with-function-replacements
              (list (list (find-symbol "STAGE--COLORLISP-ROOT" package)
                          (lambda () (merge-pathnames "colorlisp/" root))))
              (lambda ()
                (funcall (symbol-function (find-symbol "STAGE--SOURCE-LICENSES" package))))))
           (test-assert (equal (uiop:read-file-string "lightfast/LICENSE.lisp")
                               (uiop:read-file-string "stage/share/aui/licenses/Lightfast"))
                        "The native stage includes the complete Lightfast source license"))
         (let ((run-aui (symbol-function (find-symbol "STAGE--RUN-AUI" package))))
           (uiop:with-current-directory (root)
             (test-write-text (merge-pathnames "autolith/release/lightfast-commit" root)
                              *release-aui-tests-commit*)
             (dolist (abi '("NETBSD" "OPENBSD"))
               (progv (list (find-symbol "*STAGE-ABI*" package)) (list (intern abi package))
                 (funcall run-aui '(("libssl.so" . #P"/usr/lib/libssl.so")
                                    ("libcrypto.so" . #P"/usr/lib/libcrypto.so"))
                          '("aui/script/lisp"))
                 (if (equal abi "NETBSD")
                     (progn
                        (test-assert (member "CPATH=/usr/X11R7/include" invocation :test #'equal)
                                     "The NetBSD build searches the native X11 headers")
                        (test-assert (member (format nil "LDFLAGS=-L~Aprefix/lib -L/usr/X11R7/lib -Wl,-rpath,/usr/X11R7/lib"
                                                     (uiop:getcwd))
                                             invocation :test #'equal)
                                     "The NetBSD link searches and records the native X11 directory"))
                     (test-assert (member "AUI_HEAP=1GB" invocation :test #'equal)
                                  "The first OpenBSD load uses the same heap size as the pinned save"))))))
         (progv (list (find-symbol "*STAGE-ABI*" package)) (list (intern "FREEBSD" package))
           (let ((collect-dependencies (symbol-function (find-symbol "STAGE--ELF-DEPENDENCIES" package))))
             (setf trace (list synthetic real))
             (test-assert (equal (funcall collect-dependencies library)
                                 (list (cons "libfixture.so" (namestring library))))
                          "A FreeBSD loader trace yields the real library without the vDSO")
             (dolist (bad (list (format nil "libmissing.so~Cnot found" #\Tab)
                                (format nil "[vdso]~Cnot found" #\Tab) "[vdso]"))
               (setf trace (list synthetic real bad))
               (fiveam:signals error (funcall collect-dependencies library)))))))
      (let* ((distfile (symbol-function (find-symbol "STAGE--BSD-DISTFILE" package)))
             (distinfo (merge-pathnames "distinfo" root))
             (archive  "brotli/1.2.1/google-brotli-v1.2.1_GH0.tar.gz")
             (digest   "98d35d11a78dc453aebb7d10c3748f3f73ff78c8267c0dc697b8631f67bf7e8f")
             (source   (format nil "SHA256 (~A) = ~A" archive digest))
             (testdata "SHA256 (brotli/1.2.1/testdata.txz) = 00a4375c03b7cf6bdb71ecb9ad6bec847f23affd52f27e75270efaf720219589"))
        (progv (list (find-symbol "*STAGE-ABI*" package)) (list (intern "FREEBSD" package))
          (release-aui-tests--write-lines distinfo (list testdata source))
          (test-assert (equal (multiple-value-list (funcall distfile distinfo "brotli" "sha256"))
                              (list archive digest))
                       "The Brotli source is selected with its exact distinfo digest")
          (release-aui-tests--write-lines distinfo (list testdata source source))
          (fiveam:signals error (funcall distfile distinfo "brotli" "sha256"))))
      (release-aui-tests--openbsd-port package root)
      (let* ((file   (merge-pathnames "MagickCore/random.c" root))
             (prefix '("#if defined(MAGICKCORE_HAVE_GETENTROPY)"))
             (suffix '("#endif" "status=getentropy(buffer,size);"))
             (adapt  (symbol-function (find-symbol "STAGE--ADAPT-OPENBSD-MAGICK" package))))
        (release-aui-tests--write-lines file (append prefix '("#include <sys/random.h>") suffix))
        (uiop:with-current-directory (root)
          (funcall adapt))
        (test-assert (equal (uiop:read-file-lines file) (append prefix '("#include <unistd.h>") suffix))
                     "OpenBSD uses unistd.h and calls getentropy")))))

(-> test-aui-release-stage-validation () null)
(defun test-aui-release-stage-validation ()
  "Test that only the pinned provenance, native target, and declared stage inventory are accepted."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let ((stage (merge-pathnames "stage/" root)))
      (flet ((validate (&key (platform "x86_64-linux") (tree stage))
               (release-aui-validate tree
                                     :platform        platform
                                     :commits         (release-aui-tests--commits *release-aui-tests-commit*)
                                     :runtime-version "2.6.10")))
        (dolist (target *release-aui-tests-targets*)
          (let* ((platform (first target))
                 (tree     (merge-pathnames (format nil "~A/" platform) root))
                 (expected (release-aui-tests--stage tree *release-aui-tests-commit*
                                                      :target target :native-p (equal platform "x86_64-freebsd"))))
            (test-assert (equal expected (validate :platform platform :tree tree)) platform)))
        (release-aui-tests--stage stage *release-aui-tests-commit*)
        (dolist (platform '("x86_64-linux-musl" "x86_64-freebsd"))
          (test-assert (test-caught-error 'release-aui-error (lambda () (validate :platform platform)))
                       platform))
        (dolist (case '(("x86_64-linux-musl" "native_target" "x86_64-alpine-linux-gnu")
                        ("x86_64-linux-musl" "native_target" "x86_64-alpine-linux-musleabi")
                        ("aarch64-linux-musl" "build_libc" "musl libc (x86_64)")
                        ("arm64-darwin" "native_target" "x86_64-apple-darwin24.6.0")
                        ("x86_64-freebsd" "architecture" "x86_64")
                        ("x86_64-freebsd" "native_target" "x86_64-unknown-freebsd14.3junk")
                        ("x86_64-netbsd" "native_target" "i386--netbsd")
                        ("x86_64-openbsd" "system" "NetBSD")
                        ("x86_64-openbsd" "native_target" "amd64-unknown-freebsd14.3")
                        ("x86_64-openbsd" "build_libc" "NetBSD base libc")))
          (destructuring-bind (platform key value) case
            (let* ((tree  (merge-pathnames (format nil "~A/" platform) root))
                   (build (merge-pathnames "share/aui/BUILD" tree))
                   (lines (uiop:read-file-lines build)))
              (release-aui-tests--write-lines build (release-aui-tests--replace-build-field lines key value))
              (test-assert (test-caught-error 'release-aui-error (lambda () (validate :platform platform :tree tree)))
                           (format nil "Reject ~A BUILD ~A=~S" platform key value))
              (release-aui-tests--write-lines build lines))))
        (let ((build (merge-pathnames "share/aui/BUILD" stage))
              (lines (release-aui-tests--build-lines *release-aui-tests-commit*)))
          (dolist (case '(("format" "2") ("aui" "1234") ("lightfast" "1234")
                          ("autolith" "1234") ("sbcl" "SBCL 2.6.9")
                          ("system" "Darwin") ("architecture" "aarch64")
                          ("native_target" "aarch64-linux-gnu")
                          ("native_target" "x86_64-linux-musl")
                          ("build_libc" "musl 1.2.5") ("build_libc" "glibc bogus")
                          ("compiler" "") ("build_os" nil)))
            (destructuring-bind (key value) case
              (release-aui-tests--write-lines build (release-aui-tests--replace-build-field lines key value))
              (test-assert (test-caught-error 'release-aui-error #'validate)
                           (format nil "Reject BUILD ~A=~S" key value))))
          (release-aui-tests--write-lines build (cons "format=1" lines))
          (test-assert (test-caught-error 'release-aui-error #'validate) "Reject duplicate BUILD fields")
          (release-aui-tests--write-lines build lines))
        (dolist (relative '("runtime/bin/sbcl" "libexec/autolith/.qlot/setup.lisp"
                            "bin/autolithd" "src/aui.lisp" ".qlot/setup.lisp"
                            "lib/aui/unlisted.so" "share/aui/.hidden"))
          (let ((extra (test-write-text (merge-pathnames relative stage) "extra")))
            (test-assert (test-caught-error 'release-aui-error #'validate) relative)
            (delete-file extra)
            (loop for parent = (uiop:pathname-directory-pathname extra)
                    then (uiop:pathname-parent-directory-pathname parent)
                  while (and (not (equal parent stage))
                             (null (platform-list-directory *platform* parent)))
                  do (platform-delete-directory-tree *platform* parent :validate t))))
        (let ((icon (merge-pathnames "share/aui/assets/icon.png" stage)))
          (test-write-text icon "")
          (test-assert (test-caught-error 'release-aui-error #'validate) "Reject empty required files")
          (delete-file icon)
          (test-assert (test-caught-error 'release-aui-error #'validate) "Reject missing required files")
          (release-aui-tests--stage stage *release-aui-tests-commit*))
        (let ((manifest (merge-pathnames "share/aui/manifest" stage)))
          (release-aui-tests--write-lines manifest (reverse *release-aui-tests-paths*))
          (test-assert (test-caught-error 'release-aui-error #'validate) "Reject an unsorted upstream manifest")
          (release-aui-tests--write-lines manifest *release-aui-tests-paths*))
        (let ((native-manifest (merge-pathnames "share/aui/native-manifest" stage)))
          (dolist (paths '(nil ("lib/aui/../outside") ("lib/aui/liblightfast.so")
                           ("libexec/aui/extra") ("lib/aui/tool" "lib/aui/tool")
                           ("share/aui/licenses/license" "lib/aui/tool") ("lib/aui/absent")))
            (release-aui-tests--write-lines native-manifest (cons "format=1" paths))
            (test-assert (test-caught-error 'release-aui-error #'validate)
                         (format nil "Reject native paths ~S" paths)))
          (delete-file native-manifest))
        (loop for index from 0
              for path in '("lib/aui/libfixture.so,1"
                            "share/aui/licenses/netbsd/openssl-3.5.10_1,1/SOURCE"
                            "share/aui/licenses/freebsd/openssl-3.5.10_1,1"
                            "share/aui/licenses/freebsd/openssl-3.5.10_1/SOURCE,1"
                            "share/aui/licenses/freebsd/openssl-3.5.10_1,/SOURCE"
                            "share/aui/licenses/freebsd/openssl-3.5.10_1,1,2/SOURCE"
                            "share/aui/licenses/freebsd/openssl-3.5.10_1,+1/SOURCE")
              for tree = (merge-pathnames (format nil "invalid-epoch-~D/" index) root)
              do (release-aui-tests--stage tree *release-aui-tests-commit*)
                 (test-write-text (merge-pathnames path tree) "fixture")
                 (release-aui-tests--write-lines (merge-pathnames "share/aui/native-manifest" tree)
                                                 (list "format=1" path))
                 (test-assert (test-caught-error 'release-aui-error (lambda () (validate :tree tree))) path))
        (with-test-fixture (':symbolic-links "AUI stage links")
          (let ((outside (test-write-text (merge-pathnames "outside" root) "outside")))
            (dolist (target (list outside (merge-pathnames "missing" root)
                                 (merge-pathnames "share/aui/LICENSE.lisp" stage)))
              (let ((icon (merge-pathnames "share/aui/assets/icon.png" stage)))
                (delete-file icon)
                (test-fixture-make-symbolic-link *platform* (namestring target) (namestring icon))
                (test-assert (test-caught-error 'release-aui-error #'validate) "Reject staged file links")
                (test-fixture-remove-link *platform* (namestring icon))
                (release-aui-tests--stage stage *release-aui-tests-commit*)))
            (let ((fonts (merge-pathnames "share/aui/assets/fonts/" stage)))
              (platform-delete-directory-tree *platform* fonts :validate t)
              (test-fixture-make-symbolic-link *platform* (namestring root)
                                               (string-right-trim "/" (namestring fonts)))
              (test-assert (test-caught-error 'release-aui-error #'validate) "Reject staged directory links")
              (test-fixture-remove-link *platform* (string-right-trim "/" (namestring fonts)))))))))
  nil)

(-> release-aui-tests--source (pathname) string)
(defun release-aui-tests--source (source)
  "Create a small release checkout at SOURCE and return its committed identity."
  (flet ((git (&rest arguments)
           (uiop:run-program (release-archive--identity-git-command source arguments)
                             :output ':string :error-output ':output)))
    (test-write-text (merge-pathnames "autolith.asd" source)
                     "(asdf:defsystem \"autolith\" :version \"1.2.3\")")
    (test-write-text (merge-pathnames "bin/autolith-release" source) "console launcher")
    (release-aui-tests--write-lines (merge-pathnames "sbcl.version" source) '("2.6.10"))
    (dolist (pin '("release/aui-commit" "release/lightfast-commit"))
      (release-aui-tests--write-lines (merge-pathnames pin source) (list *release-aui-tests-commit*)))
    (git "init" "--quiet" "--template=")
    (git "add" "--all")
    (git "-c" "user.name=Release Fixture" "-c" "user.email=fixture@localhost"
         "-c" "commit.gpgsign=false" "commit" "--quiet" "-m" "release source fixture")
    (test-write-text (merge-pathnames ".qlot/setup.lisp" source) "fixture dependency setup")
    (test-write-text (merge-pathnames "release/aui-commit" source) "uncommitted pin")
    (string-trim '(#\Newline #\Return) (git "rev-parse" "HEAD"))))

(-> release-aui-tests--archive-paths (pathname) list)
(defun release-aui-tests--archive-paths (archive)
  "Return the sorted regular member names below the top directory in fixture ARCHIVE."
  (sort (loop for line in (uiop:run-program (list "tar" "-tzf" (namestring archive))
                                          :output ':lines)
              unless (char= (char line (1- (length line))) #\/)
                collect (subseq line (1+ (position #\/ line))))
        #'string<))

(-> test-aui-release-archive () null)
(defun test-aui-release-archive ()
  "Test optional GUI packaging, isolation from headless files, and rejection before publication."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let* ((source       (merge-pathnames "source/" root))
           (stage        (merge-pathnames "stage/" root))
           (runtime      (merge-pathnames "runtime/" root))
           (sbcl-source  (merge-pathnames "sbcl-source/" root))
           (headless     (merge-pathnames "headless/" root))
           (gui          (merge-pathnames "gui/" root))
           (invalid      (merge-pathnames "invalid/" root))
           (damaged-copy (merge-pathnames "damaged-copy/" root))
           (native       (test-write-text (merge-pathnames "native" root) "fixture native input"))
           (commit       (release-aui-tests--source source))
           (target       (assoc "x86_64-freebsd" *release-aui-tests-targets* :test #'string=))
           (paths        (release-aui-tests--stage stage commit :target target :native-p t))
           (copy-stage   (symbol-function 'release-aui-copy)))
      (test-fixture-set-file-mode
       *platform*
       (release-aui-tests--write-lines (merge-pathnames "bin/sbcl" runtime)
                                       '("#!/bin/sh" "printf '2.6.10'"))
       #o755)
      (test-write-text (merge-pathnames "version.lisp-expr" sbcl-source) "fixture source")
      (with-test-environment
          (("AUTOLITH_RELEASE_RUNTIME" (namestring runtime))
           ("AUTOLITH_RELEASE_SBCL_SOURCE" (namestring sbcl-source))
           ("AUTOLITH_RELEASE_FFF_LIBRARY" (namestring native))
           ("AUTOLITH_RELEASE_COLORLISP_LIBRARY" (namestring native))
           ("AUTOLITH_RELEASE_SANDBOX_HELPER" (namestring native))
           ("AUTOLITH_RELEASE_PROCESS_GROUP_HELPER" (namestring native)))
        (test-call-with-function-replacements
          (list (list 'release-archive--platform (lambda () (first target))))
         (lambda ()
           (flet ((build (output &optional input)
                    (release-archive-build :source-root source :output-directory output :aui-stage input)))
             (let* ((headless-archive (build headless))
                    (gui-archive      (build gui stage))
                    (headless-paths   (release-aui-tests--archive-paths headless-archive))
                    (gui-paths        (release-aui-tests--archive-paths gui-archive)))
               (test-assert (equal gui-paths (sort (append paths (copy-list headless-paths)) #'string<))
                            "Only declared GUI files were added to the archive")
               (test-assert (member "bin/autolithd" headless-paths :test #'string=)
                            "The server is packaged without an AUI stage")
               (let* ((prefix   (format nil "~A/" (pathname-name (pathname (pathname-name gui-archive)))))
                      (unpacked (merge-pathnames "unpacked/" root))
                      (programs '("bin/aui" "libexec/aui/aui" "lib/aui/tools/magick"))
                      (image    "share/aui/assets/icon.png"))
                 (ensure-directories-exist (merge-pathnames "unused" unpacked))
                 (uiop:run-program
                  (append (list "tar" "-xzf" (namestring gui-archive) "-C" (namestring unpacked))
                          (mapcar (lambda (path) (concatenate 'string prefix path))
                                  (cons image programs))))
                 (dolist (program programs)
                   (test-assert (platform-executable-file-p *platform*
                                                            (merge-pathnames program (merge-pathnames prefix unpacked)))
                                program))
                 (with-open-file (stream (merge-pathnames image (merge-pathnames prefix unpacked))
                                         :element-type '(unsigned-byte 8))
                   (test-assert (equal '(0 255 128 10) (loop for byte = (read-byte stream nil)
                                                            while byte collect byte))
                                "The archive contains the unchanged binary data"))))
             (test-call-with-function-replacements
              (list (list 'release-aui-copy
                          (lambda (input target inventory)
                            (funcall copy-stage input target inventory)
                            (delete-file (merge-pathnames "share/aui/assets/icon.png" target))
                            nil)))
              (lambda ()
                (let ((condition (test-caught-error 'release-archive-error
                                                    (lambda () (build damaged-copy stage)))))
                  (test-assert (and condition (eq (release-archive-error-stage condition) ':aui-stage))
                               "Reject a damaged copied GUI tree")
                  (test-assert (null (platform-list-directory *platform* damaged-copy))
                               "Do not publish the archive or checksum after a failed copy"))))
             (release-aui-tests--write-lines
              (merge-pathnames "share/aui/BUILD" stage)
              (release-aui-tests--replace-build-field (release-aui-tests--build-lines commit target)
                                                      "native_target" "x86_64-unknown-openbsd7.9"))
             (let ((condition (test-caught-error 'release-archive-error
                                                 (lambda () (build invalid stage)))))
               (test-assert (and condition (eq (release-archive-error-stage condition) ':aui-stage))
                            "Reject a compiler ABI mismatch at the archive boundary")
               (test-assert (not (uiop:directory-exists-p invalid))
                            "Reject a bad stage before creating the output directory"))))))))
  nil)

(-> test-aui-release-qualification-lifecycle () null)
(defun test-aui-release-qualification-lifecycle ()
  "Test that qualification hides the fixture source and cleans up on success and failure."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let ((script        (asdf:system-relative-pathname :autolith "script/check-aui-release"))
          (source        (merge-pathnames "build source/" root))
          (release       (merge-pathnames "moved release/" root))
          (qualification (merge-pathnames "qualification/" root))
          (pictures      (merge-pathnames "pictures/" root))
          (temporary     (merge-pathnames "temporary/" root))
          (commands      (merge-pathnames "commands/" root))
          (home-record   (merge-pathnames "observed-home" root)))
      (test-write-text (merge-pathnames "marker" source) "build fixture")
      (ensure-directories-exist (merge-pathnames "unused" temporary))
      (dolist (program (list (merge-pathnames "bin/aui" release)
                             (merge-pathnames "bin/autolith" release)
                             (merge-pathnames "probe" qualification)))
        (test-fixture-set-file-mode *platform* (test-write-text program "") #o755))
      (release-script-tests--write-uname commands "Linux" "x86_64")
      (test-fixture-set-file-mode
       *platform*
       (test-write-text (merge-pathnames "xvfb-run" commands)
                        "#!/bin/sh
[ \"$1\" = -a ] || exit 90
shift
export AUI_TEST_XVFB=1
exec \"$@\"
")
       #o755)
      (test-write-text
       (merge-pathnames "check-stage" qualification)
       "set -eu
[ \"$AUI_TEST_XVFB\" = 1 ]
[ ! -e \"$AUI_TEST_SOURCE\" ]
[ \"$PWD/probe\" = \"$AUI_STAGE_PROBE\" ]
[ \"$AUTOLITH_NO_UPDATE_CHECK\" = 1 ]
[ -z \"${AUTOLITH_SBCL+x}${AUTOLITH_PROJECT_SETUP+x}${CL_SOURCE_REGISTRY+x}${ASDF_OUTPUT_TRANSLATIONS+x}${SBCL_HOME+x}\" ]
[ -x \"$1/bin/aui\" ] && [ -x \"$1/bin/autolith\" ]
case $HOME in \"${TMPDIR%/}/\"*) ;; *) exit 91 ;; esac
printf '%s' \"$HOME\" > \"$AUI_TEST_HOME_RECORD\"
touch \"$HOME/private\" \"$2/observed\"
exit \"$AUI_TEST_STATUS\"
")
      (dolist (expected '(0 42))
        (let ((screenshot (merge-pathnames "observed" pictures)))
          (with-test-environment
              (("PATH" (format nil "~A:~A" (namestring commands) (uiop:getenv "PATH")))
               ("TMPDIR" (namestring temporary))
               ("AUI_TEST_SOURCE" (namestring source))
               ("AUI_TEST_HOME_RECORD" (namestring home-record))
               ("AUI_TEST_STATUS" (write-to-string expected :base 10 :radix nil))
               ("AUTOLITH_SBCL" "fixture") ("AUTOLITH_PROJECT_SETUP" "fixture")
               ("CL_SOURCE_REGISTRY" "fixture") ("ASDF_OUTPUT_TRANSLATIONS" "fixture")
               ("SBCL_HOME" "fixture"))
            (multiple-value-bind (output ignored status)
                (uiop:run-program (list "bash" (namestring script) (namestring release)
                                        (namestring qualification) (namestring pictures)
                                        (namestring source))
                                  :output              ':string
                                  :error-output        ':output
                                  :ignore-error-status t)
              (declare (ignore ignored))
              (test-assert (eql expected status)
                           (format nil "Qualification status ~D: ~A" expected output))))
          (test-assert (probe-file screenshot) "The mock qualification ran with the moved release")
          (test-assert (equal "build fixture" (uiop:read-file-string (merge-pathnames "marker" source)))
                       "The original source was restored")
          (let ((private-home (uiop:read-file-string home-record)))
            (test-assert (not (uiop:directory-exists-p private-home))
                         "The private home was removed"))
          (delete-file screenshot)
          (delete-file home-record)))))
  nil)
