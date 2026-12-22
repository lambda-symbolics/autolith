(in-package #:autolith)

;;;; -- Release Script Tests --

(defparameter *release-script-tests-version* "0.11.0"
  "The semantic fixture version used by release boundary tests.")

(defparameter *release-script-tests-commit*
  "0123456789abcdef0123456789abcdef01234567"
  "The valid Git identity used by release boundary tests.")

(-> test-build-sandbox-packaged-helpers () null)
(defun test-build-sandbox-packaged-helpers ()
  "Build required helpers and export the selected Windows bundle to workers."
  (let* ((script   (asdf:system-relative-pathname :autolith "script/build-sandbox.lisp"))
         (existing (namestring script))
         (missing  (namestring (merge-pathnames "missing-sandbox-helper" script))))
    (dolist (platform '(:linux :darwin :freebsd :netbsd :openbsd))
      (dolist (case '((:existing :existing nil)
                      (:existing nil t)
                      (nil :existing t)
                      (:missing :existing t)
                      (:empty :existing t)))
        (destructuring-bind (process-group helper linux-build-p) case
          (flet ((path (value)
                   (case value
                     (:existing
                      existing)
                     (:missing
                      missing)
                     (:empty
                      ""))))
            (let ((*features* (cons platform
                                   (set-difference *features*
                                                   '(:linux :darwin :freebsd
                                                     :netbsd :openbsd :win32))))
                  (built-p    nil))
              (with-test-environment
                  (("CL_EXEC_SANDBOX_PROCESS_GROUP_HELPER" (path process-group))
                   ("CL_EXEC_SANDBOX_HELPER" (path helper)))
                (test-call-with-function-replacements
                 (list (list 'uiop:run-program
                             (lambda (&rest arguments)
                               (declare (ignore arguments))
                               (setf built-p t))))
                 (lambda () (load script))))
              (test-assert
               (eq built-p (if (eq platform ':linux)
                               linux-build-p
                               (not (eq process-group ':existing))))
               "Packaged helper detection respects platform requirements"))))))
    (dolist (explicit '(nil "" "explicit-helper.exe"))
      (let ((*features* (cons ':win32
                             (set-difference *features*
                                             '(:linux :darwin :freebsd
                                               :netbsd :openbsd :win32))))
            (selected   (namestring (merge-pathnames "selected-helper.exe" script)))
            (actions    nil))
        (with-test-environment (("CL_EXEC_SANDBOX_WINDOWS_HELPER" explicit))
          (test-call-with-function-replacements
           (list (list 'uiop:run-program
                       (lambda (command &rest options)
                         (declare (ignore options))
                         (let ((action (second (member "-Action" command :test #'equal))))
                           (push action actions)
                           (when (equal action "Resolve")
                             (format nil "~A~C~C" selected #\Return #\Newline))))))
           (lambda () (load script)))
          (test-assert (equal (reverse actions)
                              (if (and explicit (plusp (length explicit)))
                                  '("Validate")
                                  '("BuildInstall" "Resolve")))
                       "Windows helper setup validates overrides or resolves its installed bundle")
          (test-assert (equal (uiop:getenv "CL_EXEC_SANDBOX_WINDOWS_HELPER")
                              (if (and explicit (plusp (length explicit)))
                                  explicit
                                  selected))
                       "Windows test workers inherit the helper selection"))))))

(-> test-release-runtime-openbsd-linker () null)
(defun test-release-runtime-openbsd-linker ()
  "Evaluate the runtime linker flags at the OpenBSD release build boundary."
  (with-test-configuration (configuration)
    (let* ((root           (test-configuration-root configuration))
           (source         (merge-pathnames "source/" root))
           (temporary      (merge-pathnames "temporary/" root))
           (installation   (merge-pathnames "installation/" root))
           (bootstrap      (merge-pathnames "bootstrap/" root))
           (runtime-source (merge-pathnames "sbcl-2.6.6/" temporary))
           (runtime-config
             (merge-pathnames "src/runtime/Config.generic-openbsd" runtime-source))
           (script         (asdf:system-relative-pathname
                            :autolith "script/build-release-runtime.lisp"))
           (digest         (make-string 64 :initial-element #\0))
           (run-program    (symbol-function 'uiop:run-program))
           (make           (or (release-archive--command-pathname "gmake")
                               (release-archive--command-pathname "make"))))
      (test-write-text
       (merge-pathnames "sbcl.version" source) "2.6.6")
      (test-write-text
       (merge-pathnames "sbcl-minimum.version" source) "2.6.4")
      (test-write-text
       (merge-pathnames "sbcl-source.sha256" source) digest)
      (dolist (platform '("OpenBSD" "FreeBSD"))
        (test-write-text
         runtime-config (format nil "LINKFLAGS = -Wl,-z,wxneeded~%"))
        (let ((build-flags nil)
              (installed-p nil))
          (sb-ext:without-package-locks
            (test-call-with-function-replacements
             (list
              (list 'software-type (lambda () platform))
              (list 'machine-type (lambda () "x86-64"))
              (list 'uiop:command-line-arguments
                    (lambda ()
                      (mapcar #'namestring
                              (list source installation temporary bootstrap))))
              (list 'uiop:run-program
                    (lambda (command &rest options &key &allow-other-keys)
                      (declare (ignore options))
                      (cond
                        ((member (first command) '("sha256sum" "shasum" "sha256")
                                 :test #'string=)
                         digest)
                        ((equal (subseq command 0 (min 2 (length command)))
                                '("sh" "make.sh"))
                         (setf build-flags
                               (uiop:split-string
                                (funcall run-program
                                         (list (namestring make) "-s"
                                               "-f" (namestring runtime-config) "-f" "-")
                                         :input  (make-string-input-stream
                                                  (format nil "flags:~%~C@printf '%s\\n' '$(LINKFLAGS)'~%"
                                                          #\Tab))
                                         :output ':string)
                                :separator '(#\Space #\Newline))))
                        ((member "install.sh" command :test #'string=)
                         (setf installed-p t))
                        ((member "(write-string (lisp-implementation-version))"
                                 command :test #'string=)
                         (if installed-p "2.6.6" "2.4.0"))
                        ((member "(write (and (find :sb-thread *features*) t))"
                                 command :test #'string=)
                         "T"))))
              (list 'uiop:quit
                    (lambda (status &rest options)
                      (declare (ignore options))
                      (error "Runtime builder exited with status ~D." status))))
             (lambda ()
               (let ((*package* (find-package '#:cl-user)))
                 (with-test-environment (("AUTOLITH_HOST_BOOTSTRAP" nil)
                                         ("AUTOLITH_STATIC_MUSL" nil))
                   (load script))))))
          (test-assert installed-p "The release runtime reaches installation")
          (test-assert (member "-Wl,-z,wxneeded" build-flags :test #'string=)
                       "Runtime configuration retains the W^X linker setting")
          (test-assert
           (eq (not (null (member "-Wl,-z,nobtcfi" build-flags :test #'string=)))
               (string= platform "OpenBSD"))
           "Only OpenBSD release builds opt generated Lisp code out of IBT")))))
  nil)

(-> release-script-tests--run
    (list &key (:directory (option pathname)) (:environment list)
               (:ignore-error-status boolean) (:output t))
    t)
(defun release-script-tests--run
    (command &key directory environment ignore-error-status (output ':string))
  "Run COMMAND with optional ENVIRONMENT assignments and return its output.

Expected failures capture their diagnostics separately, so a tolerant caller
can assert on the exact failure message through the second return value."
  (uiop:run-program
   (if environment
       (append (list "env") environment command)
       command)
   :directory           directory
   :ignore-error-status ignore-error-status
   :output              output
   :error-output        (if ignore-error-status ':string ':output)))

(-> release-script-tests--pty-command (string string) list)
(defun release-script-tests--pty-command (command answer)
  "Return a platform PTY command running shell COMMAND and submitting ANSWER."
  (if (member :darwin *features*)
      (list "env"
            (format nil "AUTOLITH_TEST_PTY_COMMAND=~A" command)
            (format nil "AUTOLITH_TEST_PTY_ANSWER=~A" answer)
            "/usr/bin/expect"
            "-c"
            "set timeout 30; spawn -noecho /bin/sh -c \"$env(AUTOLITH_TEST_PTY_COMMAND)\"; expect -exact {[Y/n]}; send -- \"$env(AUTOLITH_TEST_PTY_ANSWER)\\r\"; expect eof; catch wait result; exit [lindex $result 3]")
      (list "env" "SHELL=/bin/sh" "script" "-q" "-e" "-c" command "/dev/null")))

(-> release-script-tests--chmod (string pathname) null)
(defun release-script-tests--chmod (mode pathname)
  "Apply numeric or symbolic MODE to PATHNAME."
  (release-script-tests--run
   (list "chmod" mode (namestring pathname))
   :output nil)
  nil)

(-> release-script-tests--host-tool (string) string)
(defun release-script-tests--host-tool (name)
  "Find NAME on PATH and return its absolute path quoted for a fixture shell."
  ;; Keep the name found on PATH so multicall tools dispatch to the right command.
  (test-fixture-shell-quote
   *platform*
   (release-script-tests--run
    (list "/bin/sh" "-c"
          "path=$(command -v \"$1\") || exit
case $path in
  /*) printf '%s' \"$path\" ;;
  *) printf '%s/%s' \"$PWD\" \"$path\" ;;
esac"
          "sh" name))))

(-> release-script-tests--fixture-chmod () string)
(defun release-script-tests--fixture-chmod ()
  "Return a chmod shim that strips the option separator before calling host chmod."
  (format nil "#!/bin/sh
recursive=
if [ \"${1:-}\" = -R ]; then
  recursive=-R
  shift
fi
mode=$1
shift
if [ \"${1:-}\" = -- ]; then
  shift
fi
if [ -n \"$recursive\" ]; then
  set -- \"$recursive\" \"$mode\" \"$@\"
else
  set -- \"$mode\" \"$@\"
fi
exec ~A \"$@\"
"
          (release-script-tests--host-tool "chmod")))

(-> release-script-tests--record
    (pathname string &key (:platform (option string)))
    pathname)
(defun release-script-tests--record (pathname tag &key platform)
  "Write a fixture release record with TAG and optional PLATFORM to PATHNAME."
  (test-write-text
   pathname
   (format nil "version=~A~%tag=~A~%commit=~A~@[~%platform=~A~]~%"
           *release-script-tests-version*
           tag
           *release-script-tests-commit*
           platform)))

(-> release-script-tests--fixture-curl () string)
(defun release-script-tests--fixture-curl ()
  "Return a curl substitute serving files from the test fixture root."
  (format nil
          "#!/bin/sh~%set -eu~%output=~%write_out=~%url=~%while [ \"$#\" -gt 0 ]; do~%  case $1 in~%    --output) output=$2; shift 2 ;;~%    --write-out) write_out=$2; shift 2 ;;~%    --retry|--proto|--max-time) shift 2 ;;~%    --*) shift ;;~%    *) url=$1; shift ;;~%  esac~%done~%case $url in~%  */latest|*/latest/*)~%    [ -n \"$write_out\" ]~%    [ -z \"${AUTOLITH_TEST_LATEST_PATH:-}\" ] || [ \"${url#https://example.invalid}\" = \"$AUTOLITH_TEST_LATEST_PATH\" ]~%    printf \"%s\" \"https://example.invalid/releases/${AUTOLITH_TEST_LATEST_TAG:-v0.11.0}\"~%    exit 0~%    ;;~%esac~%cp \"$AUTOLITH_TEST_RELEASE_FIXTURE/${url##*/}\" \"$output\"~%"))

(-> release-script-tests--install-linux-host-tools
    (pathname &key (:architecture string) (:libc string))
    pathname)
(defun release-script-tests--install-linux-host-tools
    (directory &key (architecture "x86_64") (libc "glibc"))
  "Install fixture commands reporting and satisfying one Linux release target."
  (let* ((directory (uiop:ensure-directory-pathname directory))
         (uname     (merge-pathnames "uname" directory))
         (ldd       (merge-pathnames "ldd" directory))
         (bwrap     (merge-pathnames "bwrap" directory))
         (chmod     (merge-pathnames "chmod" directory))
         (move      (merge-pathnames "mv" directory)))
    (test-write-text
     uname
     (format nil "#!/bin/sh
case ${1:-} in
  -s) printf 'Linux\\n' ;;
  -m) printf '~A\\n' ;;
  *) exit 64 ;;
esac
"
             architecture))
    (test-write-text
     ldd
     (format nil "#!/bin/sh
printf '~A\\n'
"
             (ecase (intern (string-upcase libc) '#:keyword)
               (:glibc
                "libc.so.6 => /lib/libc.so.6 /lib64/ld-linux-x86-64.so.2")
               (:musl
                "musl libc")
               (:unknown
                "unrecognized libc"))))
    (test-write-text bwrap "#!/bin/sh
exit 0
")
    (test-write-text chmod (release-script-tests--fixture-chmod))
    (test-write-text
     move
     (format nil "#!/bin/sh
force=
no_target=false
case ${1:-} in
  -Tf|-fT) force=-f; no_target=true; shift ;;
  -f) force=-f; shift ;;
  -T) no_target=true; shift ;;
esac
if [ \"${1:-}\" = -- ]; then
  shift
fi
if [ \"$no_target\" = true ]; then
  ~A -f \"$2\"
fi
if [ -n \"$force\" ]; then
  set -- -f \"$@\"
fi
exec ~A \"$@\"
"
             (release-script-tests--host-tool "rm")
             (release-script-tests--host-tool "mv")))
    (dolist (pathname (list uname ldd bwrap chmod move))
      (release-script-tests--chmod "755" pathname))
    directory))

(-> release-script-tests--readlink (pathname) string)
(defun release-script-tests--readlink (pathname)
  "Return the literal target stored in symbolic link PATHNAME."
  (string-trim
   '(#\Newline #\Return)
   (release-script-tests--run
    (list "readlink" (namestring pathname)))))

(-> release-script-tests--cleanup (pathname) null)
(defun release-script-tests--cleanup (root)
  "Remove test ROOT after restoring write permissions."
  (when (uiop:directory-exists-p root)
    (release-script-tests--run
     (list "chmod" "-R" "u+w" (namestring root))
     :ignore-error-status t
     :output              nil)
    (platform-delete-directory-tree *platform* root
                                    :validate          t
                                    :if-does-not-exist ':ignore))
  nil)

(-> release-script-tests--make-release
    (pathname pathname &key (:library-extension string)
                            (:platform (option string)))
    pathname)
(defun release-script-tests--make-release
    (source-root release-root &key (library-extension "so") platform)
  "Create a minimal packaged release fixture below RELEASE-ROOT."
  (dolist (relative
           (list "libexec/autolith/.qlot/setup.lisp"
                 "libexec/autolith/autolith.asd"
                 "libexec/autolith/script/install"
                 "libexec/sbcl-source/version.lisp-expr"
                 (format nil "lib/libfff_c.~A" library-extension)
                 (format nil "lib/libcolorlisp-tree-sitter.~A"
                         library-extension)
                 "runtime/bin/sbcl"
                 "libexec/cl-exec-sandbox-helper"
                 "libexec/cl-exec-sandbox-process-group"))
    (test-write-text
     (merge-pathnames relative release-root)
     ""))
  (dolist (program '("bin/autolith" "bin/autolithd"))
    (let ((launcher (merge-pathnames program release-root)))
      (ensure-directories-exist launcher)
      (uiop:copy-file (merge-pathnames "bin/autolith-release" source-root) launcher)
      (release-script-tests--chmod "755" launcher)))
  (uiop:copy-file
   (merge-pathnames "script/install" source-root)
   (merge-pathnames "libexec/autolith/script/install" release-root))
  (uiop:copy-file
   (merge-pathnames "script/launcher-cli.sh" source-root)
   (merge-pathnames "libexec/autolith/script/launcher-cli.sh" release-root))
  (release-script-tests--chmod
   "755" (merge-pathnames "libexec/autolith/script/install" release-root))
  (release-script-tests--chmod
   "755" (merge-pathnames "runtime/bin/sbcl" release-root))
  (release-script-tests--chmod
   "755" (merge-pathnames "libexec/cl-exec-sandbox-helper" release-root))
  (release-script-tests--chmod
   "755" (merge-pathnames "libexec/cl-exec-sandbox-process-group" release-root))
  (release-script-tests--record
   (merge-pathnames "RELEASE" release-root)
   (format nil "v~A" *release-script-tests-version*)
   :platform platform)
  release-root)

(-> release-script-tests--syntax (pathname) null)
(defun release-script-tests--syntax (source-root)
  "Check the remaining bootstrap shell boundaries and tracked Lisp programs."
  (dolist (relative '("bin/autolith"
                      "bin/autolithd"
                      "bin/autolith-release"
                      "bin/autolith-runtime"
                      "script/bootstrap"
                      "script/build-recovery"
                      "script/check"
                      "script/launcher-cli.sh"
                      "script/build-release"
                      "script/build-release-runtime"
                      "script/build-static-release-runtime"
                      "script/ci-package-release"
                      "script/validate-linux-release-artifact"))
    (release-script-tests--run
     (list "bash" "-n" (namestring (merge-pathnames relative source-root)))
     :output nil))
  (dolist (relative '("script/install" "script/prepare-openbsd-release"))
    (release-script-tests--run
     (list "sh" "-n" (namestring (merge-pathnames relative source-root)))
     :output nil))
  (dolist (relative '("script/build-release-runtime.lisp"
                      "script/build-static-release-runtime.lisp"
                      "script/runtime-requirement.lisp"
                      "script/validate-static-release.lisp"))
    (with-open-file (stream (merge-pathnames relative source-root)
                            :direction       ':input
                            :external-format ':utf-8)
      (let ((*read-eval* nil))
        (loop while (read stream nil nil))))
    (test-assert (probe-file (merge-pathnames relative source-root))
                 (format nil "release program ~A is readable Lisp" relative)))
  (multiple-value-bind (output error-output status)
      (release-script-tests--run
       (list (or (uiop:getenv "AUTOLITH_SBCL")
                 (namestring (truename (uiop:argv0)))
                 "sbcl")
             "--noinform" "--no-userinit" "--no-sysinit"
             "--script"
             (namestring
              (merge-pathnames "script/validate-static-release.lisp"
                               source-root)))
       :ignore-error-status t)
    (declare (ignore output error-output))
    (test-assert (not (zerop status))
                 "the static release smoke program rejects missing arguments"))
  (let* ((configuration (configuration-create :durable-p nil :defer-provider-validation-p t))
         (library       (search--validated-library-path configuration))
         (diagnostics   (make-string-output-stream)))
    (with-test-environment (("AUTOLITH_FFF_LIBRARY" (namestring library)))
      (test-assert
       (test-call-with-function-replacements
        (list (list 'uiop:command-line-arguments (lambda () (list (namestring source-root))))
              (list 'uiop:quit
                    (lambda (status &rest arguments)
                      (declare (ignore arguments))
                      (error "Static release validation exited with status ~D: ~A"
                             status (get-output-stream-string diagnostics)))))
        (lambda ()
          (let ((*standard-output* (make-broadcast-stream))
                (*error-output*    diagnostics))
            (load (merge-pathnames "script/validate-static-release.lisp" source-root)))))
       "the static release smoke program highlights Rust and searches files through the pinned native APIs")))
  (let ((bundled-version
          (string-trim '(#\Space #\Tab #\Newline #\Return)
                       (uiop:read-file-string (merge-pathnames "sbcl.version" source-root))))
        (bundled-source-sha256
          (string-trim '(#\Space #\Tab #\Newline #\Return)
                       (uiop:read-file-string (merge-pathnames "sbcl-source.sha256" source-root))))
        (release-source-identities
          (uiop:read-file-string (merge-pathnames "sbcl-source-releases.sha256" source-root))))
    (test-assert
     (search (format nil "~A  sbcl-~A-source.tar.bz2" bundled-source-sha256 bundled-version)
             release-source-identities)
     "the source catalog agrees with the bundled runtime source pin"))
  nil)

(-> release-script-tests--darwin-fff-library-path (pathname pathname) null)
(defun release-script-tests--darwin-fff-library-path (source-root root)
  "Exercise Darwin SDK library discovery before the fff Cargo build."
  (let* ((fixture          (merge-pathnames "darwin-fff-library-path/" root))
         (script-directory (merge-pathnames "script/" fixture))
         (script           (merge-pathnames "build-fff.lisp" script-directory))
         (native-directory (merge-pathnames "native/fff/" fixture))
         (commit           "0123456789abcdef0123456789abcdef01234567")
         (home             (merge-pathnames "home/" fixture))
         (cache-home       (merge-pathnames "cache/" fixture))
         (data-home        (merge-pathnames "data/" fixture))
         (checkout
           (merge-pathnames (format nil "autolith/build/fff/~A/" commit)
                            cache-home))
         (fixture-bin      (merge-pathnames "bin/" fixture))
         (xcrun            (merge-pathnames "xcrun" fixture-bin))
         (git              (merge-pathnames "git" fixture-bin))
         (cargo            (merge-pathnames "cargo" fixture-bin))
         (sdk              (merge-pathnames "MacOSX.sdk/" fixture))
         (sdk-library      (merge-pathnames "usr/lib/" sdk))
         (event-log        (merge-pathnames "library-path.log" fixture)))
    (let ((clifff-asd (asdf:system-source-file (asdf:find-system "clifff"))))
      (test-write-text
       (merge-pathnames ".qlot/setup.lisp" fixture)
       (format nil "(require :asdf)~%(asdf:load-asd ~S)~%"
               (namestring clifff-asd))))
    (ensure-directories-exist (merge-pathnames "placeholder" sdk-library))
    (ensure-directories-exist (merge-pathnames ".git/placeholder" checkout))
    (ensure-directories-exist script)
    (uiop:copy-file (merge-pathnames "script/build-fff.lisp" source-root)
                    script)
    (uiop:copy-file (merge-pathnames "script/roots.lisp" source-root)
                    (merge-pathnames "roots.lisp" script-directory))
    (test-write-text
     (merge-pathnames "commit" native-directory)
     (format nil "~A~%" commit))
    (test-write-text
     xcrun
     "#!/bin/sh
set -eu
[ \"$1\" = --show-sdk-path ]
printf '%s\\n' \"${AUTOLITH_TEST_SDK%/}\"
")
    (test-write-text
     git
     "#!/bin/sh
set -eu
case \"$*\" in
  *\"rev-parse HEAD\") printf '%s\\n' \"${AUTOLITH_TEST_FFF_COMMIT:?}\" ;;
esac
")
    (test-write-text
     cargo
     "#!/bin/sh
set -eu
mkdir -p target/release
printf '%s\\n' \"${LIBRARY_PATH:-}\" > \"${AUTOLITH_TEST_EVENT_LOG:?}\"
: > target/release/libfff_c.dylib
")
    (dolist (pathname (list xcrun git cargo))
      (release-script-tests--chmod "755" pathname))
    (multiple-value-bind (output error-output status)
        (release-script-tests--run
         (list (sbcl-command)
               "--noinform"
               "--no-sysinit"
               "--no-userinit"
               "--disable-debugger"
               "--eval" "(pushnew :darwin *features*)"
               "--script" (namestring script))
         :environment
         (list (format nil "HOME=~A" (namestring home))
               (format nil "XDG_CACHE_HOME=~A" (namestring cache-home))
               (format nil "XDG_DATA_HOME=~A" (namestring data-home))
               (format nil "PATH=~A:~A"
                       (string-right-trim "/" (namestring fixture-bin))
                       (or (uiop:getenv "PATH") ""))
               (format nil "AUTOLITH_TEST_SDK=~A" (namestring sdk))
               (format nil "AUTOLITH_TEST_FFF_COMMIT=~A" commit)
               (format nil "AUTOLITH_TEST_EVENT_LOG=~A"
                       (namestring event-log))
               "LIBRARY_PATH=/existing/lib")
         :ignore-error-status t)
      (test-assert
       (zerop status)
       (format nil "the Darwin fff build fixture succeeds:~%~A~%~A"
               output error-output)))
    (let ((library-path
            (string-trim '(#\Newline #\Return)
                         (uiop:read-file-string event-log))))
      (test-assert
       (string= library-path
                (format nil "/existing/lib:~A" (namestring sdk-library)))
       (format nil "the Darwin fff build appends the SDK library directory: ~A"
               library-path)))
    (test-assert
     (probe-file
      (merge-pathnames "autolith/native/fff/libfff_c.dylib" data-home))
     "the Darwin fff build publishes its private library")
    nil))

(-> release-script-tests--qlot-metadata-exclusions (pathname pathname) null)
(defun release-script-tests--qlot-metadata-exclusions (source-root root)
  "Exercise Windows Qlot metadata exclusions and temporary cleanup wiring."
  (let* ((home   (merge-pathnames "qlot-metadata-home/" root))
         (setup  (merge-pathnames "quicklisp/setup.lisp" home))
         (script (merge-pathnames "script/qlot-install.lisp" source-root)))
    (test-write-text
     setup
     "(defpackage #:ql
  (:use #:cl)
  (:export #:quickload))
(in-package #:ql)
(defun quickload (system &key silent)
  (declare (ignore silent))
  system)
(defpackage #:cffi (:use #:cl))
(in-package #:cffi)
(defvar *foreign-library-directories* nil)
(defpackage #:ql-minitar (:use #:cl))
(in-package #:ql-minitar)
(defun save-file (file size stream)
  (declare (ignore file size stream)))
(defpackage #:qlot/utils/asdf (:use #:cl))
(in-package #:qlot/utils/asdf)
(defvar *exclude-directories* '(\"existing-exclusion\"))
(defpackage #:qlot/utils/tmp (:use #:cl) (:export #:delete-tmp-directory))
(in-package #:qlot/utils/tmp)
(defun delete-tmp-directory (directory)
  (declare (ignore directory))
  (error \"The Windows cleanup adapter was not installed.\"))
(defvar *cleanup-command* nil)
(let ((original (fdefinition 'uiop:run-program)))
  (setf (fdefinition 'uiop:run-program)
        (lambda (&rest arguments)
          (if (equal (first (first arguments)) \"powershell.exe\")
              (setf *cleanup-command* (first arguments))
              (apply original arguments)))))
(defpackage #:qlot
  (:use #:cl)
  (:export #:install))
(in-package #:qlot)
(defvar *project-root* nil)
(defun install (&key jobs)
  (declare (ignore jobs))
  (let ((exclusions qlot/utils/asdf::*exclude-directories*))
    (assert *project-root*)
    (assert (member \"existing-exclusion\" exclusions :test #'equal))
    (assert (eql (not (null (member \"test-fixtures\" exclusions :test #'equal)))
                 (uiop:os-windows-p))))
  (when (uiop:os-windows-p)
    (qlot/utils/tmp:delete-tmp-directory #P\"qlot temporary/\")
    (let* ((command qlot/utils/tmp::*cleanup-command*)
           (script (second (member \"-File\" command :test #'equal))))
      (assert (probe-file script))
      (assert (equal (second (member \"-Path\" command :test #'equal))
                     (uiop:native-namestring #P\"qlot temporary/\")))))
  (format t \"metadata-install-ok~%\"))
")
    (dolist (windows-p '(nil t))
      (multiple-value-bind (output error-output status)
          (release-script-tests--run
           (list (sbcl-command)
                 "--noinform" "--no-sysinit" "--no-userinit" "--disable-debugger"
                 "--eval" "(require :asdf)"
                 "--eval" (format nil "(setf (symbol-function 'uiop:os-windows-p) (constantly ~S))"
                                  windows-p)
                 "--script" (namestring script))
           :environment         (list (format nil "HOME=~A" (namestring home)))
           :ignore-error-status t)
        (test-assert
         (and (zerop status) (search "metadata-install-ok" output))
         (format nil "Qlot metadata and cleanup adapters reach installation (Windows ~S):~%~A~%~A"
                 windows-p output error-output)))))
  nil)

(-> release-script-tests--bootstrap-dependency-order (pathname pathname) null)
(defun release-script-tests--bootstrap-dependency-order (source-root root)
  "Exercise bootstrap dependency order, subprocess output, and completion."
  (let* ((fixture             (merge-pathnames "bootstrap-dependency-order/" root))
         (script-directory    (merge-pathnames "script/" fixture))
         (home                (merge-pathnames "home/" fixture))
         (quicklisp-directory (merge-pathnames "quicklisp/" home))
         (qlot-directory      (merge-pathnames ".qlot/" fixture))
         (cache-home          (merge-pathnames "cache/" fixture))
         (registry-root       (merge-pathnames "registry/" fixture))
         (data-home           (merge-pathnames "data/" fixture))
         (state-home          (merge-pathnames "state/" fixture))
         (event-log           (merge-pathnames "events.log" fixture))
         (bootstrap           (merge-pathnames "bootstrap.lisp" script-directory))
         (fake-sbcl           (merge-pathnames "fake-sbcl" fixture)))
    (ensure-directories-exist (merge-pathnames "placeholder" quicklisp-directory))
    (ensure-directories-exist (merge-pathnames "placeholder" qlot-directory))
    (ensure-directories-exist bootstrap)
    (uiop:copy-file (merge-pathnames "script/bootstrap.lisp" source-root)
                    bootstrap)
    (test-write-text
     (merge-pathnames "roots.lisp" script-directory)
     (concatenate 'string
                  "(format t \"fixture startup stdout~%\")
(format *error-output* \"fixture startup stderr~%\")
(format *trace-output* \"fixture startup trace~%\")
(when (uiop:getenvp \"AUTOLITH_TEST_BOOTSTRAP_STARTUP_FAIL\")
  (error \"fixture bootstrap initialization failed\"))
"
                  (uiop:read-file-string (merge-pathnames "script/roots.lisp" source-root))))
    (dolist (relative '("first/bootstrap-registry-fixture.asd"
                        "second/bootstrap-registry-fixture.asd"))
      (test-write-text (merge-pathnames relative registry-root)
                       "(asdf:defsystem #:bootstrap-registry-fixture)"))
    (test-write-text
     (merge-pathnames "runtime-requirement.lisp" script-directory)
     "(defun autolith-require-minimum-runtime (pathname)
  (declare (ignore pathname))
  nil)
")
    (test-write-text (merge-pathnames "build-fff.lisp" script-directory) "nil")
    (test-write-text
     (merge-pathnames "build-sandbox.lisp" script-directory)
     "(uiop:run-program (list (uiop:getenv \"AUTOLITH_SBCL\") \"--script\" \"fixture-sandbox\")
                   :output :interactive :error-output :interactive)
(autolith-script-setenv \"AUTOLITH_TEST_SANDBOX_SELECTION\" \"installed\")
")
    (test-write-text
     (merge-pathnames "setup.lisp" quicklisp-directory)
     "(defpackage #:ql
  (:use #:cl)
  (:export #:quickload))
(in-package #:ql)

(defun record-event (event)
  (with-open-file (stream (uiop:getenv \"AUTOLITH_TEST_EVENT_LOG\")
                          :direction :output
                          :if-exists :append
                          :if-does-not-exist :create)
    (format stream \"~A~%\" event)))

(defun quickload (system &key silent)
  (declare (ignore silent))
  (when (eql system :cffi)
    (record-event \"global-cffi\")
    (unless (find-package \"CFFI\")
      (make-package \"CFFI\" :use '(\"CL\")))
    (setf (symbol-value
           (intern \"*FOREIGN-LIBRARY-DIRECTORIES*\" \"CFFI\"))
          nil))
  system)
")
    (test-write-text
     (merge-pathnames "setup.lisp" qlot-directory)
     "(defpackage #:ql
  (:use #:cl)
  (:export #:quickload))
(in-package #:ql)

(defun record-event (event)
  (with-open-file (stream (uiop:getenv \"AUTOLITH_TEST_EVENT_LOG\")
                          :direction :output
                          :if-exists :append
                          :if-does-not-exist :create)
    (format stream \"~A~%\" event)))

(record-event \"locked-setup\")
(dotimes (index 500)
  (format *error-output* \"fixture ASDF warning ~D~%\" index))

(let* ((setup (truename *load-truename*))
       (directory (uiop:pathname-directory-pathname setup))
       (root (uiop:pathname-parent-directory-pathname directory)))
  (pushnew root asdf:*central-registry* :test #'equal))

(defun quickload (system &key silent)
  (declare (ignore silent))
  (when (eql system :cffi)
    (record-event \"locked-cffi\")
    (unless (find-package \"CFFI\")
      (make-package \"CFFI\" :use '(\"CL\")))
    (setf (symbol-value
           (intern \"*FOREIGN-LIBRARY-DIRECTORIES*\" \"CFFI\"))
          nil))
  system)
")
    (test-write-text
     (merge-pathnames "colorlisp.asd" fixture)
     "(asdf:defsystem #:colorlisp
  :components ((:file \"colorlisp\")))
")
    (test-write-text
     (merge-pathnames "colorlisp.lisp" fixture)
     "(defpackage #:colorlisp
  (:use #:cl)
  (:export #:native-library-path))
(in-package #:colorlisp)

(defun native-library-path ()
  (unless (equal (uiop:getenv \"AUTOLITH_TEST_SANDBOX_SELECTION\") \"installed\")
    (error \"The sandbox selection was lost between bootstrap steps.\"))
  (when (uiop:getenvp \"AUTOLITH_TEST_COLORLISP_FAIL\")
    (error \"fixture ColorLisp build failed\"))
  nil)
")
    (test-write-text
     (merge-pathnames "clifff.asd" fixture) "(asdf:defsystem #:clifff)")
    (test-write-text
     fake-sbcl
     "#!/bin/sh
set -eu
printf 'subprocess %s\\n' \"$*\" >> \"${AUTOLITH_TEST_EVENT_LOG:?}\"
case \"$2\" in
  */bootstrap.lisp)
    exec \"${AUTOLITH_TEST_REAL_SBCL:?}\" \"$@\"
    ;;
  */qlot-install.lisp)
    printf 'fixture locked dependencies\\n'
    exit \"${AUTOLITH_TEST_QLOT_STATUS:?}\"
    ;;
  fixture-sandbox)
    printf 'fixture native sandbox stdout\\n'
    printf 'fixture native sandbox stderr\\n' >&2
    exit \"${AUTOLITH_TEST_SANDBOX_STATUS:?}\"
    ;;
  */build-fff.lisp)
    printf 'fixture git fetching\\n'
    printf 'fixture cargo warning\\n' >&2
    exit \"${AUTOLITH_TEST_FFF_STATUS:?}\"
    ;;
  */build-active.lisp)
    printf 'Performing compile-time optimization.. please wait.\\n'
    printf 'fixture compiler warning\\n' >&2
    printf 'Done.\\n'
    printf 'fixture active image validated\\n'
    ;;
esac
")
    (release-script-tests--chmod "755" fake-sbcl)
    (test-write-text
     (merge-pathnames "sbcl.version" fixture)
     (format nil "~A~%" (lisp-implementation-version)))
    (test-write-text
     (merge-pathnames "sbcl-minimum.version" fixture) "2.6.4")
    (flet ((run-bootstrap (fff-status &key (qlot-status 0) (sandbox-status 0)
                                       colorlisp-fail-p startup-fail-p terminal-p)
             (let* ((command (list (sbcl-command)
                                   "--noinform" "--no-sysinit" "--no-userinit" "--disable-debugger"
                                   "--script" (namestring bootstrap)))
                    (command (if terminal-p
                                 (if (member :darwin *features*)
                                     (append (list "script" "-q" "/dev/null") command)
                                     (list "env" "SHELL=/bin/sh" "script" "-q" "-e" "-c"
                                           (uiop:escape-sh-command command) "/dev/null"))
                                 command)))
               (release-script-tests--run command
                :environment
                (list (format nil "HOME=~A" (namestring home))
                      (format nil "XDG_CACHE_HOME=~A" (namestring cache-home))
                      (format nil "XDG_DATA_HOME=~A" (namestring data-home))
                      (format nil "XDG_STATE_HOME=~A" (namestring state-home))
                      (format nil "AUTOLITH_SBCL=~A" (namestring fake-sbcl))
                      (format nil "AUTOLITH_TEST_EVENT_LOG=~A" (namestring event-log))
                      (format nil "CL_SOURCE_REGISTRY=(:source-registry (:tree ~S) :inherit-configuration)"
                              (namestring registry-root))
                      (format nil "AUTOLITH_TEST_FFF_STATUS=~D" fff-status)
                      (format nil "AUTOLITH_TEST_REAL_SBCL=~A" (sbcl-command))
                      (format nil "AUTOLITH_TEST_QLOT_STATUS=~D" qlot-status)
                      (format nil "AUTOLITH_TEST_SANDBOX_STATUS=~D" sandbox-status)
                      (format nil "AUTOLITH_TEST_COLORLISP_FAIL=~A" (if colorlisp-fail-p "1" ""))
                      (format nil "AUTOLITH_TEST_BOOTSTRAP_STARTUP_FAIL=~A" (if startup-fail-p "1" ""))
                      "NO_COLOR=1")
                :ignore-error-status t))))
      (multiple-value-bind (output error-output status) (run-bootstrap 0)
        (test-assert
         (zerop status)
         (format nil "the bootstrap fixture succeeds:~%~A~%~A" output error-output))
        (test-assert
         (and (< (length output) 1200)
              (every (lambda (step) (search (format nil "~D/8" step) output))
                     '(1 2 3 4 5 6 7 8))
              (search "Done." output)
              (zerop (length error-output))
              (not (find #\Escape output))
              (not (search "fixture" output)))
         "successful Lisp warning floods and native output are captured behind bounded, plain step progress"))
      (multiple-value-bind (output error-output status) (run-bootstrap 0 :terminal-p t)
        (test-assert
         (and (zerop status) (find #\Return output) (find #\Escape output)
              (search "8/8" output) (search "Done." output)
              (<= (count #\Newline output) 3)
              (zerop (length error-output)))
         "terminal progress replaces one line at step boundaries even when NO_COLOR is set"))
      (multiple-value-bind (output error-output status) (run-bootstrap 42)
        (test-assert
         (and (= 42 status) (search "5/8" output) (search "exit status 42" output)
              (search "fixture git fetching" error-output)
              (search "fixture cargo warning" error-output)
              (not (search "fixture ASDF warning" error-output))
              (not (search "Done." output)))
         "a failed native step prints its own merged output and exit status"))
      (multiple-value-bind (output error-output status) (run-bootstrap 0 :qlot-status 53)
        (test-assert
         (and (= 53 status) (search "2/8" output) (search "exit status 53" output)
              (search "Retrying (3 of 3)" error-output)
              (search "fixture locked dependencies" error-output))
         "locked dependency retries are captured and the final failed status is preserved"))
      (multiple-value-bind (output error-output status) (run-bootstrap 0 :sandbox-status 23)
        (test-assert
         (and (plusp status) (search "4/8" output) (search "FAILED" output)
              (search "fixture native sandbox stdout" error-output)
              (search "fixture native sandbox stderr" error-output))
         "interactive native subprocess output is captured even when a Lisp-loaded step fails"))
      (multiple-value-bind (output error-output status) (run-bootstrap 0 :colorlisp-fail-p t)
        (test-assert
         (and (plusp status) (search "6/8" output) (search "FAILED" output)
              (search "fixture ColorLisp build failed" error-output)
              (not (search "fixture native sandbox" error-output)))
         "an in-process Lisp failure prints the diagnostics for its own step"))
      (multiple-value-bind (output error-output status) (run-bootstrap 0 :startup-fail-p t)
        (declare (ignore output))
        (test-assert
         (and (plusp status)
              (search "fixture startup stdout" error-output)
              (search "fixture startup stderr" error-output)
              (search "fixture startup trace" error-output)
              (search "fixture bootstrap initialization failed" error-output))
         "an initialization failure replays captured startup diagnostics and exits unsuccessfully")))
    (let* ((events       (uiop:read-file-string event-log))
           (qlot-install (search "script/qlot-install.lisp" events))
           (locked-setup (search "locked-setup" events))
           (locked-cffi  (search "locked-cffi" events)))
      (test-assert
       (and qlot-install
            locked-setup
            locked-cffi
            (< qlot-install locked-setup locked-cffi)
            (not (search "global-cffi" events)))
       (format nil
               "bootstrap materializes and activates locked dependencies before loading CFFI:~%~A"
               events))))
  nil)

(-> release-script-tests--source-launcher (pathname pathname) null)
(defun release-script-tests--source-launcher (source-root root)
  "Exercise source-image selection, bootstrap prompting, and forced source use."
  (let* ((fixture-root     (merge-pathnames "source-launcher/" root))
         (bin-directory    (merge-pathnames "bin/" fixture-root))
         (script-directory (merge-pathnames "script/" fixture-root))
         (data-home        (merge-pathnames "data/" fixture-root))
         (state-home       (merge-pathnames "state/" fixture-root))
         (home             (merge-pathnames "home/" fixture-root))
         (active-directory (merge-pathnames "autolith/active/" data-home))
         (active-core      (merge-pathnames "autolith-active.core" active-directory))
         (active-manifest  (merge-pathnames "manifest.sexp" active-directory))
         (launcher         (merge-pathnames "autolith" bin-directory))
         (active-source    (merge-pathnames "autolith-active" bin-directory))
         (bootstrap        (merge-pathnames "bootstrap" script-directory))
         (fake-sbcl        (merge-pathnames "fake-sbcl" fixture-root))
         (log              (merge-pathnames "launcher.log" fixture-root)))
    (uiop:ensure-all-directories-exist
     (list bin-directory script-directory data-home state-home home))
    (uiop:copy-file (merge-pathnames "bin/autolith" source-root) launcher)
    (uiop:copy-file (merge-pathnames "script/launcher-cli.sh" source-root)
                    (merge-pathnames "launcher-cli.sh" script-directory))
    (test-write-text active-source "")
    (test-write-text
     (merge-pathnames "sbcl.version" fixture-root)
     (format nil "2.6.6~%"))
    (test-write-text
     (merge-pathnames "sbcl-minimum.version" fixture-root) "2.6.4")
    (test-write-text
     (merge-pathnames "sbcl-source-releases.sha256" fixture-root)
     (format nil "~A  sbcl-2.6.6-source.tar.bz2~%"
             (make-string 64 :initial-element #\0)))
    (test-write-text
     fake-sbcl
     "#!/bin/sh
set -eu
printf 'SBCL %s\\n' \"$*\" >> \"$AUTOLITH_TEST_LOG\"
mode=UNKNOWN
probe=false
for argument in \"$@\"; do
  case $argument in
    --autolith-internal-active-image-probe) probe=true ;;
    */bin/autolith-active) mode=SOURCE ;;
    */autolith-active.core) mode=ACTIVE ;;
  esac
done
if [ \"$probe\" = true ]; then
  exit 0
fi
printf '%s %s\\n' \"$mode\" \"$*\"
case \" $* \" in
  *\" fixture-data-failure \"*) exit 1 ;;
  *\" fixture-session-crash \"*) exit 70 ;;
esac
")
    (test-write-text
     bootstrap
     "#!/bin/sh
set -eu
printf 'BOOTSTRAP\\n' >> \"$AUTOLITH_TEST_LOG\"
active=$XDG_DATA_HOME/autolith/active
mkdir -p \"$active\"
: > \"$active/autolith-active.core\"
printf '(:SBCL-GENERATIONS-IMAGE-MANIFEST :VERSION 2\\n)\\n' > \"$active/manifest.sexp\"
")
    (dolist (pathname (list launcher fake-sbcl bootstrap))
      (release-script-tests--chmod "755" pathname))
    (let* ((environment
             (list (format nil "XDG_DATA_HOME=~A" (namestring data-home))
                   (format nil "XDG_STATE_HOME=~A" (namestring state-home))
                   (format nil "AUTOLITH_SBCL=~A" (namestring fake-sbcl))
                   "AUTOLITH_ACTIVE_CORE="
                   "AUTOLITH_RECOVERY_CORE="
                   (format nil "AUTOLITH_TEST_LOG=~A" (namestring log))))
           (source-output
             (release-script-tests--run
              (list "sh" "-c" "umask 022; exec \"$@\"" "sh"
                    (namestring launcher) "--from-source" "fixture-argument")
              :environment environment)))
      (test-assert
       (and (search "SOURCE" source-output)
            (not (search "fast startup image" source-output))
            (not (search "--from-source" (uiop:read-file-string log))))
       "--from-source quietly bypasses images and is not forwarded")
      (let* ((managed-runtime
               (merge-pathnames "autolith/runtimes/2.6.6/installation/bin/sbcl" data-home))
             (recorded-command (merge-pathnames "autolith/runtimes/command" data-home))
             (recorded-runtime (merge-pathnames "recorded-sbcl" fixture-root))
             (path-directory   (merge-pathnames "path/" fixture-root))
             (path-runtime     (merge-pathnames "sbcl" path-directory)))
        (labels ((install-runtime (pathname version)
                   "Install a launcher fixture reporting VERSION and its selected pathname."
                   (test-write-text
                    pathname
                    (format nil
                            "#!/bin/sh~%if [ \"${1-}\" = --version ]; then printf 'SBCL ~A\\n'; exit 0; fi~%printf 'SELECTED=%s\\n' \"$0\"~%exec ~A \"$@\"~%"
                            version
                            (test-fixture-shell-quote *platform* (namestring fake-sbcl))))
                   (release-script-tests--chmod "755" pathname)))
          (install-runtime recorded-runtime "2.6.4")
          (install-runtime path-runtime "2.6.4")
          (unwind-protect
               (dolist (case '((t t t :recorded)
                               (nil t t :managed)
                               (nil t nil :managed)
                               (nil nil t :recorded)
                               (nil nil nil :path)
                               (nil :nonexecutable t :recorded)))
                 (destructuring-bind (explicit-p managed recorded-p expected) case
                   (if managed
                       (progn
                         (install-runtime managed-runtime "2.6.6")
                         (when (eq managed ':nonexecutable)
                           (release-script-tests--chmod "644" managed-runtime)))
                       (when (probe-file managed-runtime)
                         (delete-file managed-runtime)))
                   (if recorded-p
                       (test-write-text
                        recorded-command (format nil "~A~%" (namestring recorded-runtime)))
                       (when (probe-file recorded-command)
                         (delete-file recorded-command)))
                   (let* ((environment
                            (cons
                             (format nil "PATH=~A:~A" (namestring path-directory)
                                     (or (uiop:getenv "PATH") ""))
                             (substitute
                              (format nil "AUTOLITH_SBCL=~A"
                                      (if explicit-p (namestring recorded-runtime) ""))
                              (format nil "AUTOLITH_SBCL=~A" (namestring fake-sbcl))
                              environment :test #'equal)))
                          (selected
                            (ecase expected
                              (:managed
                               managed-runtime)
                              (:recorded
                               recorded-runtime)
                              (:path
                               path-runtime)))
                          (output (release-script-tests--run
                                   (list (namestring launcher) "--from-source")
                                   :environment environment)))
                    (test-assert
                     (let ((line (find-if (lambda (line) (uiop:string-prefix-p "SELECTED=" line))
                                          (uiop:split-string output :separator '(#\Newline)))))
                       (and line
                            (equal (platform-truename *platform* selected)
                                   (platform-truename *platform*
                                                      (platform-pathname (subseq line (length "SELECTED=")))))))
                     (format nil "source launcher runtime choice ~S selects ~A: ~A" case selected output)))))
            (dolist (pathname (list managed-runtime recorded-command recorded-runtime path-runtime))
              (when (probe-file pathname)
                (delete-file pathname))))))
      (let* ((recorded-command
               (merge-pathnames "autolith/runtimes/command" data-home))
             (missing-runtime       (merge-pathnames "missing-sbcl" fixture-root))
             (nonexecutable-runtime (merge-pathnames "nonexecutable-sbcl" fixture-root)))
        (test-write-text
         recorded-command (format nil "~A~%" (namestring fake-sbcl)))
        (test-write-text nonexecutable-runtime "")
        (release-script-tests--chmod "644" nonexecutable-runtime)
        (flet ((run-with-runtime (runtime &rest arguments)
                 (release-script-tests--run
                  (append (list (namestring launcher) "--from-source") arguments)
                  :environment
                  (substitute
                   (format nil "AUTOLITH_SBCL=~A" (namestring runtime))
                   (format nil "AUTOLITH_SBCL=~A" (namestring fake-sbcl))
                   environment :test #'equal))))
          (dolist (runtime (list missing-runtime nonexecutable-runtime fixture-root))
            (test-assert
             (search "SOURCE" (run-with-runtime runtime))
             "unavailable configured runtimes fall back to the executable registry runtime")))
        (delete-file recorded-command))
      (let* ((fallback-environment
               (list (format nil "HOME=~A" (namestring home))
                     "XDG_DATA_HOME=relative/data"
                     "XDG_STATE_HOME=relative/state"
                     (format nil "AUTOLITH_SBCL=~A" (namestring fake-sbcl))
                     (format nil "AUTOLITH_TEST_LOG=~A" (namestring log))))
             (output
               (release-script-tests--run
                (list (namestring launcher) "--from-source")
                :environment fallback-environment)))
        (test-assert
         (and (search "SOURCE" output)
              (not
               (uiop:directory-exists-p
                (merge-pathnames "relative/state/autolith/" fixture-root))))
         "the source launcher falls back from relative XDG base directories"))
      (multiple-value-bind (output error-output status)
          (release-script-tests--run
           (list (namestring launcher) "--from-source" "data" "import" "fixture-data-failure")
           :environment environment :ignore-error-status t)
        (declare (ignore error-output))
        (test-assert (and (= status 1) (not (search "/recovery/launcher.lisp" output)))
                     "a noninteractive data failure returns without starting recovery"))
      (let* ((cache-home  (merge-pathnames "cache/" fixture-root))
             (config-home (merge-pathnames "config/" fixture-root))
             (artifacts
               (list (merge-pathnames "autolith/generations/g1/autolith.core" data-home)
                     (merge-pathnames "autolith/runtimes/2.6.6/installation/bin/sbcl" data-home)
                     (merge-pathnames "autolith/lisp-images/worker.core" data-home)
                     (merge-pathnames "autolith/release-images" data-home)
                     (merge-pathnames "autolith/crashes/capsule.sexp" state-home)
                     (merge-pathnames "autolith/current-generation.sexp" state-home)
                     (merge-pathnames "autolith/provider-models.sexp" state-home)
                     (merge-pathnames "autolith/fff/index" cache-home)))
             (kept
               (list (merge-pathnames "autolith/conversations/c1/00000000000000000001.sexp"
                                      data-home)
                     (merge-pathnames "autolith/facts.sexp" data-home)
                     (merge-pathnames "autolith/image-commits/i1/reconstruct.lisp" data-home)
                     (merge-pathnames "autolith/auth.sexp" state-home)
                     (merge-pathnames "autolith/mutation-history/HEAD" state-home)
                     (merge-pathnames "autolith/mutations.sexp" state-home)
                     (merge-pathnames "autolith/preferences.sexp" state-home)
                     (merge-pathnames "autolith/init.lisp" config-home)))
             (uninstall-environment
               (append environment
                       (list (format nil "XDG_CACHE_HOME=~A" (namestring cache-home))
                             (format nil "XDG_CONFIG_HOME=~A" (namestring config-home))))))
        (flet ((populate ()
                 (dolist (pathname (append artifacts kept))
                   (test-write-text pathname "x"))
                 (test-write-text log "")))
          (populate)
          (multiple-value-bind (output error-output status)
              (release-script-tests--run
               (list (namestring launcher) "uninstall")
               :environment uninstall-environment :ignore-error-status t)
            (declare (ignore output))
            (test-assert
             (and (= status 64)
                  (search "--yes" error-output)
                  (every #'probe-file artifacts)
                  (zerop (length (uiop:read-file-string log))))
             "an unconfirmed uninstall without a terminal removes nothing"))
          (multiple-value-bind (output error-output status)
              (release-script-tests--run
               (list (namestring launcher) "uninstall" "--yes")
               :environment uninstall-environment :ignore-error-status t)
            (declare (ignore output))
            (test-assert
             (and (zerop status)
                  (notany #'probe-file artifacts)
                  (not (uiop:directory-exists-p (merge-pathnames "autolith/" cache-home)))
                  (every #'probe-file kept)
                  (search "source checkout" error-output)
                  (search (string-right-trim "/" (namestring (truename fixture-root)))
                          error-output)
                  (zerop (length (uiop:read-file-string log))))
             (format nil "a confirmed source uninstall removes artifacts and keeps user data: ~A"
                     error-output)))
          (multiple-value-bind (output error-output status)
              (release-script-tests--run
               (list (namestring launcher) "uninstall" "--yes")
               :environment uninstall-environment :ignore-error-status t)
            (declare (ignore output error-output))
            (test-assert
             (zerop status)
             "A second uninstall succeeds after the installation was removed."))
          (populate)
          (let* ((command
                   (format nil "env ~{~A~^ ~} ~A uninstall"
                           (mapcar #'uiop:escape-shell-token uninstall-environment)
                           (uiop:escape-shell-token (namestring launcher))))
                 (output
                   (with-input-from-string (input (format nil "n~%"))
                     (uiop:run-program
                      (release-script-tests--pty-command command "n")
                      :input               input
                      :output              ':string
                      :error-output        ':output
                      :ignore-error-status t))))
            (test-assert
             (and (search "Continue?" output)
                  (search "not removed" output)
                  (every #'probe-file artifacts))
             (format nil "declining the uninstall prompt removes nothing: ~A" output)))
          (dolist (pathname artifacts)
            (when (probe-file pathname)
              (delete-file pathname)))))
      (dolist (arguments '(("update") ("update" "extra")))
        (test-write-text log "")
        (multiple-value-bind (output error-output status)
            (release-script-tests--run
             (cons (namestring launcher) arguments)
             :environment         (append environment
                                          '("AUTOLITH_INSTALLATION_KIND=release"))
             :ignore-error-status t)
          (declare (ignore output))
          (test-assert
           (and (= status 64)
                (plusp (length error-output))
                (zerop (length (uiop:read-file-string log))))
           "source update rejects before invoking Lisp despite a release environment marker")))
      (multiple-value-bind (output error-output status)
          (release-script-tests--run
           (list (namestring launcher) "update" "--help")
           :environment environment :ignore-error-status t)
        (declare (ignore error-output))
        (test-assert
         (and (zerop status) (plusp (length output))
              (zerop (length (uiop:read-file-string log))))
         "update help exits without starting the source application"))
      (test-write-text log "")
      (let* ((command
               (format nil
                       "env ~{~A~^ ~} ~A fixture-argument"
                       (mapcar #'uiop:escape-shell-token environment)
                       (uiop:escape-shell-token (namestring launcher))))
             (output
               (with-input-from-string (input (format nil "y~%"))
                 (uiop:run-program
                  (release-script-tests--pty-command command "y")
                  :input               input
                  :output              ':string
                  :error-output        ':output
                  :ignore-error-status t)))
             (events (uiop:read-file-string log)))
        (test-assert
         (and (search "fast startup image is missing or stale" output)
              (search "BOOTSTRAP" events)
              (search "ACTIVE" output)
              (not (search "SOURCE" output)))
         (format nil
                 "accepting the interactive prompt bootstraps and starts the new image:~%terminal: ~A~%events: ~A"
                 output events)))
      (let ((output
              (release-script-tests--run
               (list (namestring launcher) "resume" "--pristine")
               :environment environment)))
        (test-assert
         (and (search "SOURCE" output)
              (search "--pristine" output)
              (not (search "ACTIVE" output)))
         "pristine startup bypasses an available active core and forwards its flag"))
      (dolist (arguments '(("--" "--recovery" "--from-source")
                           ("--model" "--from-source")
                           ("--model" "--recovery")))
        (let ((output (release-script-tests--run
                       (cons (namestring launcher) arguments)
                       :environment environment)))
          (test-assert
           (and (search "ACTIVE" output)
                (search (format nil "~{~A~^ ~}" arguments) output))
           "launcher-looking operands are forwarded to the active image")))
      (test-write-text log "")
      (test-write-text active-manifest
                       (format nil "(:SBCL-GENERATIONS-IMAGE-MANIFEST :VERSION 3~%)~%"))
      (let ((output
              (release-script-tests--run
               (list (namestring launcher) "fixture-argument")
               :environment (append environment
                                    (list "AUTOLITH_INSTALLATION_KIND=nix"
                                          (format nil "AUTOLITH_NIX_SOURCE_ROOT=~A"
                                                  (namestring fixture-root)))))))
        (test-assert
         (and (uiop:string-prefix-p "SOURCE " output)
              (not (search "--autolith-internal-active-image-probe" (uiop:read-file-string log))))
         "the source launcher loads source without probing a portable core"))
      (dolist (pathname (list active-core active-manifest))
        (when (probe-file pathname)
          (delete-file pathname)))
      (test-write-text log "")
      (let* ((command
               (format nil
                       "env ~{~A~^ ~} ~A fixture-argument"
                       (mapcar #'uiop:escape-shell-token environment)
                       (uiop:escape-shell-token (namestring launcher))))
             (output
               (with-input-from-string (input (format nil "n~%"))
                 (uiop:run-program
                  (release-script-tests--pty-command command "n")
                  :input               input
                  :output              ':string
                  :error-output        ':output
                  :ignore-error-status t)))
             (events (uiop:read-file-string log)))
        (test-assert
         (and (search "fast startup image is missing or stale" output)
              (search "SOURCE" output)
              (not (search "BOOTSTRAP" events)))
         (format nil
                 "declining the interactive prompt loads source without bootstrapping: ~A"
                 output))))
   nil))

(-> release-script-tests--launcher (pathname pathname) null)
(defun release-script-tests--launcher (source-root root)
  "Exercise packaged launcher validation and its machine-readable probe."
  (let* ((release-root
           (merge-pathnames
            (format nil "autolith-v~A/" *release-script-tests-version*)
            root))
         (launcher
           (merge-pathnames "bin/autolith" release-root))
         (host-bin (merge-pathnames "linux-host-bin/" root))
         (path     (format nil "~A:~A"
                           (string-right-trim "/" (namestring host-bin))
                           (or (uiop:getenv "PATH") "")))
         (environment
           (list "AUTOLITH_NO_UPDATE_CHECK=1"
                 (format nil "PATH=~A" path))))
    (release-script-tests--install-linux-host-tools host-bin)
    (release-script-tests--make-release source-root release-root
                                        :platform "x86_64-linux")
    (let ((output
            (release-script-tests--run
             (list (namestring launcher) "--autolith-release-probe")
             :environment environment)))
      (dolist (line
               (list
                (format nil "version=~A" *release-script-tests-version*)
                (format nil "tag=v~A" *release-script-tests-version*)
                (format nil "commit=~A" *release-script-tests-commit*)
                "platform=x86_64-linux"
                (format nil "source=~A"
                        (string-right-trim
                         "/"
                         (namestring
                          (truename
                           (merge-pathnames "libexec/autolith/" release-root)))))
                (format nil "runtime=~A"
                        (namestring
                         (truename
                          (merge-pathnames "runtime/bin/sbcl" release-root))))))
        (test-assert (find line
                           (uiop:split-string output
                                              :separator '(#\Newline #\Return))
                           :test #'string=)
                     (format nil "release probe reports ~A" line))))
    (release-script-tests--record
     (merge-pathnames "RELEASE" release-root)
     (format nil "v~A" *release-script-tests-version*)
     :platform "aarch64-linux")
    (multiple-value-bind (output error-output status)
        (release-script-tests--run
         (list (namestring launcher) "--autolith-release-probe")
         :environment         environment
         :ignore-error-status t)
      (declare (ignore output))
      (test-assert
       (and (not (eql status 0))
            (search "RELEASE platform aarch64-linux does not match host x86_64-linux."
                    error-output))
       "the release launcher rejects a mismatched platform record"))
    (release-script-tests--install-linux-host-tools host-bin :libc "musl")
    (release-script-tests--record
     (merge-pathnames "RELEASE" release-root)
     (format nil "v~A" *release-script-tests-version*))
    (multiple-value-bind (output error-output status)
        (release-script-tests--run
         (list (namestring launcher) "--autolith-release-probe")
         :environment         environment
         :ignore-error-status t)
      (declare (ignore output))
      (test-assert
       (and (not (eql status 0))
            (search "RELEASE lacks platform identity for this release variant."
                    error-output))
       "a musl launcher rejects legacy metadata without platform identity"))
    (release-script-tests--install-linux-host-tools host-bin)
    (release-script-tests--record
     (merge-pathnames "RELEASE" release-root)
     (format nil "v~A" *release-script-tests-version*)
     :platform "x86_64-linux")
    (let ((library
            (merge-pathnames "lib/libcolorlisp-tree-sitter.so" release-root)))
      (delete-file library)
      (multiple-value-bind (output error-output status)
          (release-script-tests--run
           (list (namestring launcher) "--autolith-release-probe")
           :environment         environment
           :ignore-error-status t
           :output              nil)
        (declare (ignore output error-output))
        (test-assert (not (eql status 0))
                     "the release launcher requires its private syntax library"))
      (test-write-text library ""))
    (release-script-tests--record
     (merge-pathnames "RELEASE" release-root)
     "v0.12.0")
    (multiple-value-bind (output error-output status)
        (release-script-tests--run
         (list (namestring launcher) "--autolith-release-probe")
         :environment         environment
         :ignore-error-status t)
      (declare (ignore output))
      (test-assert
       (and (not (eql status 0))
            (search "RELEASE has an inconsistent tag." error-output))
       "the release launcher rejects mismatched RELEASE metadata"))
    (delete-file (merge-pathnames "RELEASE" release-root)))
  nil)

(-> release-script-tests--launcher-darwin (pathname pathname) null)
(defun release-script-tests--launcher-darwin (source-root root)
  "Exercise Darwin packaged launcher validation and its machine-readable probe."
  (let* ((release-root
           (merge-pathnames
            (format nil "autolith-darwin-launcher-v~A/"
                    *release-script-tests-version*)
            root))
         (launcher
           (merge-pathnames "bin/autolith" release-root))
         (host-bin (merge-pathnames "darwin-host-bin/" root))
         (path     (format nil "~A:~A"
                           (string-right-trim "/" (namestring host-bin))
                           (or (uiop:getenv "PATH") "")))
         (environment
           (list "AUTOLITH_NO_UPDATE_CHECK=1"
                 (format nil "PATH=~A" path))))
    (release-script-tests--install-darwin-host-tools host-bin)
    (release-script-tests--make-release source-root release-root
                                        :library-extension "dylib"
                                        :platform          "arm64-darwin")
    (let ((output
            (release-script-tests--run
             (list (namestring launcher) "--autolith-release-probe")
             :environment environment)))
      (dolist (line
               (list
                (format nil "version=~A" *release-script-tests-version*)
                (format nil "tag=v~A" *release-script-tests-version*)
                (format nil "commit=~A" *release-script-tests-commit*)
                "platform=arm64-darwin"
                (format nil "source=~A"
                        (string-right-trim
                         "/"
                         (namestring
                          (truename
                           (merge-pathnames "libexec/autolith/" release-root)))))
                (format nil "runtime=~A"
                        (namestring
                         (truename
                          (merge-pathnames "runtime/bin/sbcl" release-root))))))
        (test-assert (find line
                           (uiop:split-string output
                                              :separator '(#\Newline #\Return))
                           :test #'string=)
                     (format nil "Darwin release probe reports ~A" line))))
    (dolist (translation '(:translated :native :unavailable :failed))
      (release-script-tests--install-darwin-host-tools host-bin "x86_64" translation)
      (multiple-value-bind (output error-output status)
          (release-script-tests--run
           (list (namestring launcher) "--autolith-release-probe")
           :environment environment :ignore-error-status t)
        (declare (ignore output))
        (test-assert (eq (zerop status) (eq translation ':translated))
                     (format nil "An arm64 release accepts a translated Intel caller, not a native Intel host (~A): ~A"
                             translation error-output))))
    (release-script-tests--install-darwin-host-tools host-bin)
    (let ((library
            (merge-pathnames "lib/libcolorlisp-tree-sitter.dylib"
                             release-root)))
      (delete-file library)
      (multiple-value-bind (output error-output status)
          (release-script-tests--run
           (list (namestring launcher) "--autolith-release-probe")
           :environment         environment
           :ignore-error-status t
           :output              nil)
        (declare (ignore output error-output))
        (test-assert (not (eql status 0))
                     "the Darwin release launcher requires its private syntax library"))
      (test-write-text library ""))
    (release-script-tests--install-darwin-host-tools host-bin "x86_64")
    (release-script-tests--record
     (merge-pathnames "RELEASE" release-root)
     (format nil "v~A" *release-script-tests-version*)
     :platform "x86_64-darwin")
    (let ((output
            (release-script-tests--run
             (list (namestring launcher) "--autolith-release-probe")
             :environment environment)))
      (test-assert
       (find "platform=x86_64-darwin"
             (uiop:split-string output :separator '(#\Newline #\Return))
             :test #'string=)
       "the Darwin x86-64 release launcher reports its platform"))
    (release-script-tests--install-darwin-host-tools host-bin "x86_64" ':translated)
    (multiple-value-bind (output error-output status)
        (release-script-tests--run
         (list (namestring launcher) "--autolith-release-probe")
         :environment environment :ignore-error-status t)
      (declare (ignore output))
      (test-assert (zerop status)
                   (format nil "An Intel release also runs through Rosetta: ~A" error-output)))
    (release-script-tests--install-darwin-host-tools host-bin "x86_64")
    (release-script-tests--record
     (merge-pathnames "RELEASE" release-root)
     (format nil "v~A" *release-script-tests-version*))
    (multiple-value-bind (output error-output status)
        (release-script-tests--run
         (list (namestring launcher) "--autolith-release-probe")
         :environment         environment
         :ignore-error-status t)
      (declare (ignore output))
      (test-assert
       (and (not (eql status 0))
            (search "RELEASE lacks platform identity for this release variant."
                    error-output))
       "the new Darwin x86-64 variant requires platform metadata"))
    (release-script-tests--record
     (merge-pathnames "RELEASE" release-root)
     "v0.12.0")
    (multiple-value-bind (output error-output status)
        (release-script-tests--run
         (list (namestring launcher) "--autolith-release-probe")
         :environment         environment
         :ignore-error-status t)
      (declare (ignore output))
      (test-assert
       (and (not (eql status 0))
            (search "RELEASE has an inconsistent tag." error-output))
       "the Darwin release launcher rejects mismatched RELEASE metadata"))
    (delete-file (merge-pathnames "RELEASE" release-root)))
  nil)

(-> release-script-tests--aui-upgrade
    (&key (:install-root pathname) (:installer pathname) (:tag string)
          (:headless-tag string) (:environment list))
    null)
(defun release-script-tests--aui-upgrade
    (&key install-root installer tag headless-tag environment)
  "Test AUI exposure through the selected launcher after a pre-AUI update."
  (let* ((prefix      (merge-pathnames "custom commands/" install-root))
         (launcher    (merge-pathnames "autolith" prefix))
         (aui         (merge-pathnames "aui" prefix))
         (current     (merge-pathnames "current" install-root))
         (direct      (merge-pathnames "current/bin/autolith" install-root))
         (new-release (format nil "releases/~A-x86_64-linux" tag))
         (old-release (format nil "releases/~A" headless-tag))
         (legacy      (merge-pathnames (format nil "~A/bin/autolith" old-release)
                                       install-root))
         (data        (merge-pathnames "fixture-data/" install-root))
         (path        (subseq (find-if (lambda (entry) (uiop:string-prefix-p "PATH=" entry))
                                       environment)
                              5))
         (environment
           (list* (format nil "XDG_DATA_HOME=~A" (namestring data))
                  "AUTOLITH_DIRECTORY_NAME=autolith"
                  (format nil "AUTOLITH_TEST_NEW_TAG=~A" tag)
                  (remove-if (lambda (entry) (uiop:string-prefix-p "AUTOLITH_BIN_DIR=" entry))
                             environment))))
    (ensure-directories-exist launcher)
    (release-script-tests--run
     (list "ln" "-s" (namestring direct) (namestring launcher)) :output nil)
    ;; Model the v0.77.3 updater's call to its bundled installer. Both return
    ;; after selecting the new archive. The new launcher is not run here.
    (test-write-text legacy "#!/bin/sh
set -eu
[ \"$#\" -eq 1 ] && [ \"$1\" = update ] || exit 64
install_release() {
  [ \"$1\" = --without-command-link ] && [ \"$2\" = --version ] || exit 64
  target=releases/$3-x86_64-linux
  ln -s \"$target\" \"$AUTOLITH_INSTALL_ROOT/.current.$$\"
  if ! mv -Tf -- \"$AUTOLITH_INSTALL_ROOT/.current.$$\" \"$AUTOLITH_INSTALL_ROOT/current\" 2>/dev/null &&
     ! mv -fh -- \"$AUTOLITH_INSTALL_ROOT/.current.$$\" \"$AUTOLITH_INSTALL_ROOT/current\" 2>/dev/null; then
    rm -f -- \"$AUTOLITH_INSTALL_ROOT/current\"
    mv -f -- \"$AUTOLITH_INSTALL_ROOT/.current.$$\" \"$AUTOLITH_INSTALL_ROOT/current\"
  fi
}
install_release --without-command-link --version \"$AUTOLITH_TEST_NEW_TAG\"
[ -x \"$AUTOLITH_INSTALL_ROOT/current/bin/autolith\" ]
")
    (release-script-tests--chmod "755" legacy)
    (let ((inner (merge-pathnames (format nil "~A/libexec/autolith/bin/autolith" new-release)
                                  install-root)))
      (test-write-text inner "#!/bin/sh
printf 'new launcher ran\\n'
")
      (release-script-tests--chmod "755" inner))
    (dolist (entry '("active/autolith-active.core" "recovery/autolith-recovery.core"))
      (test-write-text (merge-pathnames (format nil "autolith/~A" entry) data) "core"))
    (test-write-text (merge-pathnames "autolith/active/manifest.sexp" data)
                     (format nil "(:SBCL-GENERATIONS-IMAGE-MANIFEST :VERSION 2~%)~%"))
    (test-write-text (merge-pathnames "autolith/recovery/manifest.sexp" data)
                     (format nil "(:RECOVERY-IMAGE :VERSION 2~%)~%"))
    (test-write-text (merge-pathnames "autolith/release-images" data)
                     (format nil "~A:x86_64-linux~%" tag))
    (labels ((launch (command &optional extra-environment)
               (test-assert
                (string= (release-script-tests--run
                          (list (namestring command))
                          :environment (append environment extra-environment))
                         (format nil "new launcher ran~%"))
                "the selected launcher starts normally"))

             (aui-absent-p ()
               (and (not (probe-file aui))
                    (zerop (nth-value 2
                                      (release-script-tests--run
                                       (list "test" "!" "-L" (namestring aui))
                                       :ignore-error-status t)))))

             (legacy-update ()
               (release-script-tests--run (list "rm" "-f" (namestring current)) :output nil)
               (release-script-tests--run
                (list "ln" "-s" old-release (namestring current)) :output nil)
               (release-script-tests--run (list (namestring launcher) "update")
                                          :environment environment :output nil)
               (test-assert (string= (release-script-tests--readlink current) new-release)
                            "the legacy updater selects the new release")))
      (release-script-tests--run (list (namestring installer) "--version" tag "--without-command-link")
                                 :environment environment :output nil)
      (launch launcher)
      (test-assert (aui-absent-p) "an explicit no-link selection inhibits migration")
      (legacy-update)
      (test-assert (aui-absent-p) "the legacy updater only selects the release")
      (launch direct)
      (test-assert (aui-absent-p) "a direct launch does not authorize a command directory")
      (release-script-tests--run (list "ln" "-s" "missing-aui" (namestring aui)) :output nil)
      (launch launcher)
      (test-assert (string= (release-script-tests--readlink aui) "missing-aui")
                   "migration does not replace a dangling link")
      (release-script-tests--run (list "rm" "-f" (namestring aui)) :output nil)
      (let ((independent (merge-pathnames "independent commands/aui" install-root)))
        (test-write-text independent "#!/bin/sh
exit 0
")
        (release-script-tests--chmod "755" independent)
        (legacy-update)
        (launch launcher
                (list (format nil "PATH=~A:~A" (uiop:pathname-directory-pathname independent) path)))
        (test-assert (aui-absent-p) "migration does not shadow an independent PATH command"))
      (let ((mock-link (merge-pathnames "unwritable commands/ln" install-root)))
        ;; Simulate failed link creation even if the test runs as root.
        (test-write-text
         mock-link
         (format nil "#!/bin/sh~%[ \"${3:-}\" != \"$AUTOLITH_TEST_AUI_LINK\" ] || exit 1~%exec ~A \"$@\"~%"
                 (release-script-tests--host-tool "ln")))
        (release-script-tests--chmod "755" mock-link)
        (legacy-update)
        (launch launcher
                (list (format nil "PATH=~A:~A" (uiop:pathname-directory-pathname mock-link) path)
                      (format nil "AUTOLITH_TEST_AUI_LINK=~A"
                              (merge-pathnames "aui" (platform-truename *platform* prefix)))))
        (test-assert (aui-absent-p) "a failed link creation does not block startup"))
      (launch launcher)
      (test-assert
       (string= (release-script-tests--readlink aui)
                (namestring (merge-pathnames "current/bin/aui"
                                             (platform-truename *platform* install-root))))
       "first launch through the custom prefix exposes AUI after an old installer reselects the same archive")))
  nil)

(-> release-script-tests--installer (pathname pathname) null)
(defun release-script-tests--installer (source-root root)
  "Exercise binary installer download, verification, link updates, and unsupported platform rejection."
  (let* ((tag            (format nil "v~A" *release-script-tests-version*))
         (next-tag       "v0.12.0")
         (release-name
           (format nil "autolith-~A-x86_64-linux" tag))
         (release-root
           (merge-pathnames
            (format nil "autolith-v~A/" *release-script-tests-version*)
            root))
         (fixture-root   (merge-pathnames "fixture/" root))
         (fixture-source (merge-pathnames "fixture-source/" root))
         (fixture-bin    (merge-pathnames "fixture-bin/" root))
         (fixture-release
           (merge-pathnames (format nil "~A/" release-name) fixture-source))
         (archive
           (merge-pathnames (format nil "~A.tar.gz" release-name) fixture-root))
         (checksum
           (merge-pathnames (format nil "~A.tar.gz.sha256" release-name)
                            fixture-root))
         (install-root   (merge-pathnames "installation/" root))
         (bin-directory  (merge-pathnames "bin/" root))
         (aui-command    (merge-pathnames "aui" bin-directory))
         (curl           (merge-pathnames "curl" fixture-bin))
         (installer      (merge-pathnames "script/install" source-root)))
    (release-script-tests--make-release source-root release-root)
    (uiop:ensure-all-directories-exist
     (list fixture-root fixture-source fixture-bin fixture-release))
    (let* ((uname (merge-pathnames "uname" fixture-bin))
           (path
             (format nil "~A:~A"
                     (string-right-trim "/" (namestring fixture-bin))
                     (or (uiop:getenv "PATH") ""))))
        (test-write-text
         uname
         "#!/bin/sh
case ${1:-} in
  -s) printf 'SunOS\\n' ;;
  -m) printf 'amd64\\n' ;;
  *) exit 64 ;;
esac
")
        (release-script-tests--chmod "755" uname)
        (multiple-value-bind (output error-output status)
            (release-script-tests--run
             (list "/bin/sh" "-c"
                   (format nil "~A --version ~A 2>&1"
                           (namestring installer)
                           tag))
             :environment
             (list (format nil "HOME=~A" (namestring root))
                   (format nil "PATH=~A" path))
             :ignore-error-status t)
          (declare (ignore error-output))
          (test-assert
           (and (not (eql status 0))
                (search
                 "binary releases currently support Linux x86-64, Linux aarch64, macOS x86-64, macOS arm64, FreeBSD x86-64, NetBSD x86-64, and OpenBSD x86-64 only."
                 output))
           "the binary installer rejects unsupported platforms")))
    (release-script-tests--install-linux-host-tools fixture-bin)
    (release-script-tests--run
     (list "cp" "-a" (format nil "~A." (namestring release-root))
           (namestring fixture-release))
     :output nil)
    (let ((aui (merge-pathnames "bin/aui" fixture-release)))
      (test-write-text aui "#!/bin/sh
printf '%s\\n' \"$@\"
")
      (release-script-tests--chmod "755" aui))
    (let ((runtime (merge-pathnames "runtime/bin/sbcl" fixture-release)))
      (test-write-text runtime (format nil "#!/bin/sh~%exit 0~%"))
      (release-script-tests--chmod "755" runtime))
    (release-script-tests--chmod "a-w" fixture-release)
    (release-script-tests--run
     (list "tar" "-czf" (namestring archive)
           "-C" (namestring fixture-source) release-name)
     :output nil)
    (if (release-archive--command-pathname "sha256sum")
        (release-script-tests--run
         (list "sha256sum" (file-namestring archive))
         :directory fixture-root
         :output    checksum)
        (let ((output
                (release-script-tests--run
                 (list "shasum" "-a" "256" (file-namestring archive))
                 :directory fixture-root
                 :output    ':string)))
          (test-write-text checksum output)))
    (test-write-text
     curl (release-script-tests--fixture-curl))
    (release-script-tests--chmod "755" curl)
    ;; Test command ownership without inheriting independent commands on PATH.
    (dolist (name (cons (if (release-archive--command-pathname "sha256sum")
                           "sha256sum"
                           "shasum")
                        '("awk" "basename" "bash" "cp" "dirname" "find" "git" "grep" "gzip"
                          "ln" "ls" "mkdir" "mktemp" "openssl" "readlink" "rm" "rmdir"
                          "sed" "sh" "sort" "tar")))
      (let ((tool (merge-pathnames name fixture-bin)))
        (test-write-text tool
                         (format nil "#!/bin/sh~%exec ~A \"$@\"~%"
                                 (release-script-tests--host-tool name)))
        (release-script-tests--chmod "755" tool)))
    (let ((base-environment
             (list
                (format nil "PATH=~A" (namestring fixture-bin))
              (format nil "AUTOLITH_TEST_RELEASE_FIXTURE=~A"
                      (namestring fixture-root))
              "AUTOLITH_RELEASE_BASE_URL=https://example.invalid"
              (format nil "AUTOLITH_INSTALL_ROOT=~A"
                      (string-right-trim "/" (namestring install-root)))
              (format nil "AUTOLITH_BIN_DIR=~A"
                      (string-right-trim "/" (namestring bin-directory))))))
      (release-script-tests--run
       (list "sh" "-c" "umask 022; exec \"$@\"" "sh"
             (namestring installer) "--version" tag)
       :environment base-environment
       :output      nil)
      (test-assert
       (probe-file
         (merge-pathnames
          (format nil "releases/~A-x86_64-linux/bin/autolith" tag)
          install-root))
       "the installer publishes the requested release")
      (test-assert
       (string= (release-script-tests--readlink
                 (merge-pathnames "current" install-root))
                (format nil "releases/~A-x86_64-linux" tag))
       "the installer selects the requested version atomically")
      (test-assert
       (string= (release-script-tests--readlink
                 (merge-pathnames "autolith" bin-directory))
                (namestring (merge-pathnames "current/bin/autolith"
                                             install-root)))
       "the installer publishes the user command link")
      (test-assert
       (string= (release-script-tests--readlink aui-command)
                (namestring (merge-pathnames "current/bin/aui"
                                             (platform-truename *platform* install-root))))
       "the installer links the bundled AUI through the selected release")
      (test-assert
       (string= (release-script-tests--run (list (namestring aui-command) "two words"))
                (format nil "two words~%"))
       "the AUI command runs the selected executable")
      (let* ((fallback-home (merge-pathnames "installer-home/" root))
             (fallback-root
               (merge-pathnames
                ".local/share/autolith/installation/" fallback-home))
             (fallback-environment
               (append
                (remove-if
                 (lambda (entry)
                   (or (uiop:string-prefix-p "AUTOLITH_INSTALL_ROOT=" entry)
                       (uiop:string-prefix-p "AUTOLITH_BIN_DIR=" entry)))
                 base-environment)
                (list (format nil "HOME=~A" (namestring fallback-home))
                      "XDG_DATA_HOME=relative/data"
                      (format nil "AUTOLITH_BIN_DIR=~A"
                              (namestring bin-directory))))))
        (uiop:ensure-all-directories-exist (list fallback-home))
        (release-script-tests--run
         (list "sh" "-c" "umask 022; exec \"$@\"" "sh"
               (namestring installer) "--version" tag)
         :environment fallback-environment
         :output      nil)
        (test-assert
         (probe-file
          (merge-pathnames
           (format nil "releases/~A-x86_64-linux/bin/autolith" tag)
           fallback-root))
         "the installer falls back from a relative XDG data home")
        (dolist (relative '(".local/share/autolith/"
                            ".local/share/autolith/installation/"
                            ".local/share/autolith/installation/releases/"))
          (let ((directory (merge-pathnames relative fallback-home)))
            (test-assert
             (= #o700 (test-fixture-file-mode *platform* directory))
             "the installer creates application roots privately under umask 022")
            (release-script-tests--chmod "750" directory)))
        (release-script-tests--run
         (list "sh" "-c" "umask 022; exec \"$@\"" "sh"
               (namestring installer) "--version" tag)
         :environment fallback-environment
         :output      nil)
        (dolist (relative '(".local/share/autolith/"
                            ".local/share/autolith/installation/"
                            ".local/share/autolith/installation/releases/"))
          (test-assert
           (= #o750 (test-fixture-file-mode
                     *platform* (merge-pathnames relative fallback-home)))
           "the installer preserves modes on pre-existing application roots")))
      (release-script-tests--run
       (list (namestring installer) "--version" tag)
       :environment base-environment
       :output      nil)
      (let ((next-target (merge-pathnames (format nil "releases/~A/" next-tag)
                                          install-root)))
        (release-script-tests--run
         (list "cp" "-a"
                (namestring
                 (merge-pathnames
                  (format nil "releases/~A-x86_64-linux/" tag)
                  install-root))
               (namestring next-target))
         :output nil)
        (release-script-tests--run
         (list "chmod" "-R" "u+w" (namestring next-target))
         :output nil)
        (delete-file (merge-pathnames "bin/aui" next-target))
        (test-write-text
         (merge-pathnames "RELEASE" next-target)
         (format nil "version=~A~%tag=~A~%commit=~A~%"
                 (subseq next-tag 1)
                 next-tag
                 *release-script-tests-commit*))
        (let* ((oldest      (merge-pathnames "releases/v0.9.0/" install-root))
               (older       (merge-pathnames "releases/v0.9.1-x86_64-linux/" install-root))
               (newer       (merge-pathnames "releases/v0.10.0/" install-root))
               (unknown     (merge-pathnames "releases/v0.1.0/" install-root))
               (outside     (merge-pathnames "outside/" root))
               (shared-core (merge-pathnames "data/autolith/recovery/autolith-recovery.core" root))
               (obsolete    (merge-pathnames "recovery/autolith-recovery.core" oldest))
               (selected    (merge-pathnames "current/bin/autolith" install-root))
               (environment
                 (list* "AUTOLITH_RELEASE_LATEST_URL=https://example.invalid/latest"
                        (format nil "XDG_DATA_HOME=~A" (merge-pathnames "data/" root))
                        base-environment)))
          (dolist (entry (list (list oldest "v0.9.0" nil)
                               (list older "v0.9.1" "x86_64-linux")
                               (list newer "v0.10.0" nil)
                               (list unknown "v0.1.1" nil)
                               (list outside "v0.0.1" nil)))
            (destructuring-bind (directory release-tag platform) entry
              (let ((launcher (merge-pathnames "bin/autolith" directory)))
                (test-write-text launcher "#!/bin/sh
exit 0
")
                (release-script-tests--chmod "755" launcher)
                (release-script-tests--record (merge-pathnames "RELEASE" directory)
                                              release-tag :platform platform))))
          (test-write-text shared-core "shared recovery")
          (test-write-text obsolete "obsolete recovery")
          (release-script-tests--run
           (list "ln" "-s" (namestring outside)
                 (namestring (merge-pathnames "releases/v0.0.1" install-root)))
           :output nil)
          (release-script-tests--run
           (list "ln" "-s" (namestring outside)
                 (namestring (merge-pathnames "recovery/outside" oldest)))
           :output nil)
          (release-script-tests--chmod "555" (merge-pathnames "recovery/" oldest))
          (multiple-value-bind (output error-output status)
              (release-script-tests--run
               (list (namestring selected) "update")
               :environment         (cons "AUTOLITH_TEST_LATEST_TAG=v0.99.0" environment)
               :ignore-error-status t)
            (declare (ignore output error-output))
            (test-assert (and (not (eql status 0))
                              (probe-file obsolete)
                              (string= (release-script-tests--readlink
                                        (merge-pathnames "current" install-root))
                                       (format nil "releases/~A-x86_64-linux" tag)))
                         "a failed update leaves the current and older releases intact"))
          (release-script-tests--run
           (list (namestring (merge-pathnames "autolith" bin-directory)) "update")
           :environment (cons (format nil "AUTOLITH_TEST_LATEST_TAG=~A" next-tag) environment)
           :output      nil)
          (test-assert (not (or (probe-file obsolete) (probe-file (merge-pathnames "RELEASE" older))))
                       "retention removes older releases and their own recovery cores")
          (test-assert (probe-file (merge-pathnames "RELEASE" newer))
                       "retention keeps the second rollback slot in numeric version order")
          (test-assert (probe-file (merge-pathnames (format nil "releases/~A-x86_64-linux/RELEASE" tag)
                                                   install-root))
                       "retention keeps the previously selected installation")
          (test-assert (and (probe-file shared-core)
                            (probe-file (merge-pathnames "RELEASE" unknown))
                            (probe-file (merge-pathnames "releases/v0.0.1/RELEASE" install-root))
                            (probe-file (merge-pathnames "RELEASE" outside)))
                       "retention leaves shared recovery, unknown directories and link targets alone")))
      (test-assert
       (string= (release-script-tests--readlink
                 (merge-pathnames "current" install-root))
                (format nil "releases/~A" next-tag))
       "the installer replaces an existing selected release link")
      (test-assert
       (string= (release-script-tests--readlink
                 (merge-pathnames "autolith" bin-directory))
                (namestring (merge-pathnames "current/bin/autolith"
                                             install-root)))
       "no-link publication preserves the existing command prefix")
      (test-assert
       (zerop (nth-value 2
                         (release-script-tests--run
                          (list "test" "!" "-L" (namestring aui-command))
                          :ignore-error-status t)))
       "switching to a release without AUI removes the owned link")
      (let ((independent-aui (merge-pathnames "independent-aui" root)))
        (test-write-text independent-aui "#!/bin/sh
exit 0
")
        (release-script-tests--chmod "755" independent-aui)
        (release-script-tests--run
         (list "ln" "-s" (namestring independent-aui) (namestring aui-command))
         :output nil)
        (dolist (selected-tag (list tag next-tag))
          (release-script-tests--run
           (list (namestring installer) "--version" selected-tag)
           :environment base-environment
           :output      nil)
          (test-assert
           (string= (release-script-tests--readlink aui-command)
                    (namestring independent-aui))
           "selecting a release preserves an independent AUI link")))
      (release-script-tests--aui-upgrade
       :install-root install-root :installer installer :tag tag
       :headless-tag next-tag :environment base-environment)
      (release-script-tests--run
       (list (namestring installer))
       :environment
       (append
        (remove "AUTOLITH_RELEASE_BASE_URL=https://example.invalid"
                base-environment :test #'string=)
        '("AUTOLITH_RELEASE_BASE_URL=https://example.invalid/releases"
          "AUTOLITH_RELEASE_LATEST_URL=https://example.invalid/releases/latest"))
       :output nil)))
  nil)

(-> release-script-tests--install-darwin-host-tools
    (pathname &optional string (member :native :translated :unavailable :failed))
    pathname)
(defun release-script-tests--install-darwin-host-tools
    (directory &optional (architecture "arm64") (translation ':native))
  "Install fixture commands reporting and satisfying a Darwin release target."
  (let* ((directory (uiop:ensure-directory-pathname directory))
         (uname     (merge-pathnames "uname" directory))
         (sysctl    (merge-pathnames "sysctl" directory))
         (chmod     (merge-pathnames "chmod" directory))
         (move      (merge-pathnames "mv" directory)))
    (test-write-text
     uname
     (format nil "#!/bin/sh~%case ${1:-} in~%  -s) printf 'Darwin\\n' ;;~%  -m) printf '~A\\n' ;;~%  *) exit 64 ;;~%esac~%"
             architecture))
    (test-write-text
     sysctl
     (format nil "#!/bin/sh~%~A~%"
             (ecase translation
               (:native
                "printf '0\\n'")
               (:translated
                "printf '1\\n'")
               (:unavailable
                "exit 0")
               (:failed
                "exit 1"))))
    (test-write-text chmod (release-script-tests--fixture-chmod))
    (test-write-text
     move
     (format nil "#!/bin/sh
force=
if [ \"${1:-}\" = -f ]; then
  force=-f
  shift
fi
if [ \"${1:-}\" = -- ]; then
  shift
fi
if [ -n \"$force\" ]; then
  set -- -f \"$@\"
fi
exec ~A \"$@\"
"
             (release-script-tests--host-tool "mv")))
    (dolist (command (list uname sysctl chmod move))
      (release-script-tests--chmod "755" command))
    directory))

(-> release-script-tests--installer-darwin (pathname pathname) null)
(defun release-script-tests--installer-darwin (source-root root)
  "Exercise Darwin binary installer download, verification, and link updates."
  (let* ((tag            (format nil "v~A" *release-script-tests-version*))
         (release-name
           (format nil "autolith-~A-arm64-darwin" tag))
         (x86-release-name
           (format nil "autolith-~A-x86_64-darwin" tag))
         (release-root
           (merge-pathnames
            (format nil "autolith-darwin-v~A/" *release-script-tests-version*)
            root))
         (fixture-root   (merge-pathnames "fixture-darwin/" root))
         (fixture-source (merge-pathnames "fixture-darwin-source/" root))
         (fixture-bin    (merge-pathnames "fixture-darwin-bin/" root))
         (fixture-release
           (merge-pathnames (format nil "~A/" release-name) fixture-source))
         (x86-fixture-release
           (merge-pathnames (format nil "~A/" x86-release-name)
                            fixture-source))
         (archive
           (merge-pathnames (format nil "~A.tar.gz" release-name) fixture-root))
         (x86-archive
           (merge-pathnames (format nil "~A.tar.gz" x86-release-name)
                            fixture-root))
         (checksum
           (merge-pathnames (format nil "~A.tar.gz.sha256" release-name)
                            fixture-root))
         (x86-checksum
           (merge-pathnames (format nil "~A.tar.gz.sha256" x86-release-name)
                            fixture-root))
         (install-root   (merge-pathnames "darwin-installation/" root))
         (bin-directory  (merge-pathnames "darwin-bin/" root))
         (curl           (merge-pathnames "curl" fixture-bin))
         (installer      (merge-pathnames "script/install" source-root)))
    (release-script-tests--make-release source-root release-root
                                        :library-extension "dylib"
                                        :platform          "arm64-darwin")
    (uiop:ensure-all-directories-exist
     (list fixture-root fixture-source fixture-bin fixture-release
           x86-fixture-release))
    (release-script-tests--install-darwin-host-tools fixture-bin)
    (release-script-tests--run
     (list "cp" "-a" (format nil "~A." (namestring release-root))
           (namestring fixture-release))
     :output nil)
    (release-script-tests--run
     (list "cp" "-a" (format nil "~A." (namestring release-root))
           (namestring x86-fixture-release))
     :output nil)
    (release-script-tests--record
     (merge-pathnames "RELEASE" x86-fixture-release)
     tag
     :platform "x86_64-darwin")
    (release-script-tests--chmod "a-w" fixture-release)
    (release-script-tests--chmod "a-w" x86-fixture-release)
    (release-script-tests--run
     (list "tar" "-czf" (namestring archive)
           "-C" (namestring fixture-source) release-name)
     :output nil)
    (release-script-tests--run
     (list "tar" "-czf" (namestring x86-archive)
           "-C" (namestring fixture-source) x86-release-name)
     :output nil)
    (if (release-archive--command-pathname "sha256sum")
        (release-script-tests--run
         (list "sha256sum" (file-namestring archive))
         :directory fixture-root
         :output    checksum)
        (let ((output
                (release-script-tests--run
                 (list "shasum" "-a" "256" (file-namestring archive))
                 :directory fixture-root
                 :output    ':string)))
          (test-write-text checksum output)))
    (if (release-archive--command-pathname "sha256sum")
        (release-script-tests--run
         (list "sha256sum" (file-namestring x86-archive))
         :directory fixture-root
         :output    x86-checksum)
        (let ((output
                (release-script-tests--run
                 (list "shasum" "-a" "256" (file-namestring x86-archive))
                 :directory fixture-root
                 :output    ':string)))
          (test-write-text x86-checksum output)))
    (test-write-text
     curl (release-script-tests--fixture-curl))
    (release-script-tests--chmod "755" curl)
    (let* ((path (format nil "~A:~A"
                         (string-right-trim "/" (namestring fixture-bin))
                         (or (uiop:getenv "PATH") "")))
           (base-environment
             (list
              (format nil "PATH=~A" path)
              (format nil "AUTOLITH_TEST_RELEASE_FIXTURE=~A"
                      (namestring fixture-root))
              "AUTOLITH_RELEASE_BASE_URL=https://example.invalid"
              (format nil "AUTOLITH_INSTALL_ROOT=~A"
                      (string-right-trim "/" (namestring install-root)))
              (format nil "AUTOLITH_BIN_DIR=~A"
                      (string-right-trim "/" (namestring bin-directory))))))
      (multiple-value-bind (output error-output status)
          (release-script-tests--run
           (list (namestring installer) "--musl" "--version" tag)
           :environment         base-environment
           :ignore-error-status t
           :output              nil)
        (declare (ignore output))
        (test-assert
         (and (not (eql status 0))
              (search "libc selection is supported only on Linux."
                      error-output))
         "the Darwin installer rejects Linux libc selection"))
      (release-script-tests--run
       (list (namestring installer))
       :environment (list* (format nil "AUTOLITH_TEST_LATEST_TAG=~A" tag)
                           "AUTOLITH_TEST_LATEST_PATH=/latest/arm64-darwin"
                           base-environment)
       :output      nil)
      (test-assert
       (probe-file
         (merge-pathnames
          (format nil "releases/~A-arm64-darwin/bin/autolith" tag)
          install-root))
       "the Darwin installer publishes the requested release")
      (test-assert
       (string= (release-script-tests--readlink
                 (merge-pathnames "current" install-root))
                (format nil "releases/~A-arm64-darwin" tag))
       "the Darwin installer selects the version from the arm64 latest URL")
      (test-assert
       (string= (release-script-tests--readlink
                 (merge-pathnames "autolith" bin-directory))
                (namestring (merge-pathnames "current/bin/autolith"
                                             install-root)))
       "the Darwin installer publishes the user command link")
      (release-script-tests--run
       (list (namestring installer) "--version" tag)
       :environment base-environment
       :output      nil)
      (release-script-tests--install-darwin-host-tools fixture-bin "x86_64")
      (release-script-tests--run
       (list (namestring installer) "--version" tag)
       :environment base-environment
       :output      nil)
      (test-assert
       (probe-file
        (merge-pathnames
         (format nil "releases/~A-x86_64-darwin/bin/autolith" tag)
         install-root))
       "the Darwin x86-64 installer publishes the requested release")
      (test-assert
       (string= (release-script-tests--readlink
                 (merge-pathnames "current" install-root))
                (format nil "releases/~A-x86_64-darwin" tag))
       "the Darwin x86-64 installer selects the requested version")
      (release-script-tests--run
       (list (namestring installer) "--version" tag)
       :environment base-environment
       :output      nil)
      (release-script-tests--install-darwin-host-tools fixture-bin "x86_64" ':translated)
      (release-script-tests--run
       (list (namestring installer) "--version" tag)
       :environment base-environment :output nil)
      (test-assert
       (string= (release-script-tests--readlink (merge-pathnames "current" install-root))
                (format nil "releases/~A-arm64-darwin" tag))
       "An installer launched through Rosetta selects the native arm64 release.")))
  nil)

(-> release-script-tests--update-handoff (pathname pathname) null)
(defun release-script-tests--update-handoff (source-root root)
  "Exercise the update command and preservation of a custom installation prefix."
  (let* ((tag               (format nil "v~A" *release-script-tests-version*))
         (next-tag          "v0.12.0")
         (fixture-root      (merge-pathnames "update-handoff/" root))
         (install-root      (merge-pathnames "custom-installation/" fixture-root))
         (release-root      (merge-pathnames (format nil "releases/~A/" tag)
                                             install-root))
         (packaged-source   (merge-pathnames "libexec/autolith/" release-root))
         (inner-launcher    (merge-pathnames "bin/autolith" packaged-source))
         (bundled-installer (merge-pathnames "script/install" packaged-source))
         (launcher          (merge-pathnames "bin/autolith" release-root))
         (bin-directory     (merge-pathnames "custom-bin/" fixture-root))
         (command-link      (merge-pathnames "autolith" bin-directory))
         (data-home         (merge-pathnames "data/" fixture-root))
         (state-home        (merge-pathnames "state/" fixture-root))
         (fixture-bin       (merge-pathnames "fixture-bin/" fixture-root))
         (curl              (merge-pathnames "curl" fixture-bin))
         (updated-launcher  (merge-pathnames "updated-autolith" fixture-root))
         (log               (merge-pathnames "handoff.log" fixture-root)))
    (release-script-tests--make-release source-root release-root)
    (uiop:ensure-all-directories-exist
     (list bin-directory data-home state-home fixture-bin))
    (release-script-tests--install-linux-host-tools fixture-bin)
    (uiop:run-program
     (list "ln" "-s" (format nil "releases/~A" tag)
           (namestring (merge-pathnames "current" install-root))))
    (uiop:run-program
     (list "ln" "-s" (namestring (merge-pathnames "current/bin/autolith"
                                                   install-root))
           (namestring command-link)))
    (test-write-text
     inner-launcher
     "#!/bin/sh
set -eu
printf 'INNER_KIND=%s\\n' \"${AUTOLITH_INSTALLATION_KIND:-}\" >> \"$AUTOLITH_TEST_LOG\"
printf 'INNER_ROOT=%s\\n' \"${AUTOLITH_RELEASE_ROOT:-}\" >> \"$AUTOLITH_TEST_LOG\"
printf 'INNER_ARGS=%s\\n' \"$*\" >> \"$AUTOLITH_TEST_LOG\"
printf 'INNER_ARG=<%s>\\n' \"$@\" >> \"$AUTOLITH_TEST_LOG\"
printf 'INNER_ARGC=%s\\n' \"$#\" >> \"$AUTOLITH_TEST_LOG\"
")
    (test-write-text
     updated-launcher
     "#!/bin/sh
set -eu
printf 'UPDATED_ARGS=%s\\n' \"$*\" >> \"$AUTOLITH_TEST_LOG\"
printf 'UPDATED_ARG=<%s>\\n' \"$@\" >> \"$AUTOLITH_TEST_LOG\"
printf 'UPDATED_ARGC=%s\\n' \"$#\" >> \"$AUTOLITH_TEST_LOG\"
")
    (test-write-text
     bundled-installer
     "#!/bin/sh
set -eu
without=false
requested=
while [ \"$#\" -gt 0 ]; do
  case $1 in
    --without-command-link) without=true; shift ;;
    --reconcile-aui-from) [ -L \"$2\" ]; shift 2 ;;
    --version) requested=$2; shift 2 ;;
    *) exit 91 ;;
  esac
done
[ \"$without\" = true ]
[ \"$requested\" = \"$AUTOLITH_TEST_LATEST_TAG\" ]
printf 'INSTALL_ROOT=%s\\n' \"$AUTOLITH_INSTALL_ROOT\" >> \"$AUTOLITH_TEST_LOG\"
printf 'INSTALL_ARGS=without-command-link,%s\\n' \"$requested\" >> \"$AUTOLITH_TEST_LOG\"
[ \"${AUTOLITH_TEST_INSTALL_STATUS:-0}\" = 0 ] || exit \"$AUTOLITH_TEST_INSTALL_STATUS\"
target=$AUTOLITH_INSTALL_ROOT/releases/$requested
mkdir -p \"$target/bin\"
cp \"$AUTOLITH_TEST_UPDATED_LAUNCHER\" \"$target/bin/autolith\"
chmod 755 \"$target/bin/autolith\"
temporary=$AUTOLITH_INSTALL_ROOT/.current.$$
ln -s \"releases/$requested\" \"$temporary\"
mv -Tf \"$temporary\" \"$AUTOLITH_INSTALL_ROOT/current\"
")
    (test-write-text
     curl
     "#!/bin/sh
set -eu
printf 'DISCOVERY\\n' >> \"$AUTOLITH_TEST_LOG\"
[ \"${AUTOLITH_TEST_DISCOVERY_STATUS:-0}\" = 0 ] || exit \"$AUTOLITH_TEST_DISCOVERY_STATUS\"
printf 'https://example.invalid/releases/%s' \"$AUTOLITH_TEST_LATEST_TAG\"
")
    (test-write-text
     (merge-pathnames "runtime/bin/sbcl" release-root)
     "#!/bin/sh
printf 'RUNTIME=%s\\n' \"$*\" >> \"$AUTOLITH_TEST_LOG\"
")
    (dolist (pathname (list inner-launcher bundled-installer updated-launcher
                            curl))
      (release-script-tests--chmod "755" pathname))
    (let* ((active-root   (merge-pathnames "autolith/active/" data-home))
           (recovery-root (merge-pathnames "autolith/recovery/" data-home)))
      (dolist (pathname (list (merge-pathnames "autolith-active.core" active-root)
                              (merge-pathnames "autolith-recovery.core"
                                               recovery-root)))
        (test-write-text pathname "core"))
      (test-write-text
       (merge-pathnames "manifest.sexp" active-root)
       "(:SBCL-GENERATIONS-IMAGE-MANIFEST :VERSION 2)\n")
      (test-write-text
       (merge-pathnames "manifest.sexp" recovery-root)
       "(:RECOVERY-IMAGE :VERSION 2)\n")
      (test-write-text
       (merge-pathnames "autolith/release-images" data-home)
       (format nil "~A:x86_64-linux~%" tag)))
    (let* ((environment
             (list (format nil "PATH=~A:~A"
                           (string-right-trim "/" (namestring fixture-bin))
                           (or (uiop:getenv "PATH") ""))
                   (format nil "XDG_DATA_HOME=~A" (namestring data-home))
                   (format nil "XDG_STATE_HOME=~A" (namestring state-home))
                   (format nil "AUTOLITH_TEST_LOG=~A" (namestring log))
                   (format nil "AUTOLITH_TEST_UPDATED_LAUNCHER=~A"
                           (namestring updated-launcher))
                   "AUTOLITH_RELEASE_LATEST_URL=https://example.invalid/releases/latest"))
           (current      (merge-pathnames "current" install-root))
           (image-marker (merge-pathnames "autolith/release-images" data-home)))
      (labels ((select-original ()
                 (sb-posix:unlink (namestring current))
                 (sb-posix:symlink (format nil "releases/~A" tag)
                                   (namestring current))
                 (test-write-text log ""))

               (run-command (arguments &key (latest-tag next-tag)
                                         (discovery-status 0) (install-status 0)
                                         (expected-status 0) installed-p
                                         (discovered-p t) session-p)
                (select-original)
                (multiple-value-bind (output error-output status)
                    (release-script-tests--run
                     (cons (namestring command-link) arguments)
                     :environment
                     (append environment
                             (list (format nil "AUTOLITH_TEST_LATEST_TAG=~A"
                                           latest-tag)
                                   (format nil "AUTOLITH_TEST_DISCOVERY_STATUS=~D"
                                           discovery-status)
                                   (format nil "AUTOLITH_TEST_INSTALL_STATUS=~D"
                                           install-status)))
                     :ignore-error-status t)
                  (test-assert
                    (= expected-status status)
                   (format nil "~S exits as expected: ~A ~A"
                           arguments output error-output)))
                (let ((events (uiop:read-file-string log)))
                  (test-assert
                   (eq discovered-p (not (null (search "DISCOVERY" events))))
                   "update validates arguments before release discovery")
                  (test-assert
                   (and (eq session-p (not (null (search "INNER_ARGS=" events))))
                        (not (search "UPDATED_ARGS=" events)))
                   "only a session command starts a session, and an update starts none")
                  (unless session-p
                    (test-assert (not (search "RUNTIME=" events))
                                 "update-only never probes or rebuilds images")))
                (test-assert
                 (string= (release-script-tests--readlink current)
                          (format nil "releases/~A" (if installed-p next-tag tag)))
                 "successful installation selects the update; other outcomes preserve selection")))
        (delete-file image-marker)
        (run-command '("update") :installed-p t)
        (run-command '("update" "--") :installed-p t)
        (run-command '("update") :latest-tag tag)
        (run-command '("update") :latest-tag "v0.10.0")
        (run-command '("update") :discovery-status 22 :expected-status 1)
        (run-command '("update") :latest-tag "invalid-tag" :expected-status 1)
        (run-command '("update") :install-status 7 :expected-status 1)
        (dolist (tail '(("--unknown") ("extra") ("--help" "extra")
                        ("--" "--help") ("--recovery")
                        ("resume" "fixture-conversation")))
          (run-command (cons "update" tail) :expected-status 64 :discovered-p nil))
        (dolist (tail '(("--help") ("-h") ("--help" "--")))
          (run-command (cons "update" tail) :discovered-p nil))
        (run-command '("--immutable" "update")
                     :expected-status 64 :discovered-p nil)
        (test-write-text
         image-marker (format nil "~A:x86_64-linux~%" tag))
        (dolist (arguments '(nil ("resume" "fixture-conversation")
                             ("resume" "--" "--recovery" "--from-source")
                             ("--model" "--recovery" "resume" "two words" "")))
          (run-command arguments :session-p t :discovered-p nil)
          (let ((events (uiop:read-file-string log)))
            (test-assert
             (and (search (format nil "INNER_ARGC=~D~%" (length arguments)) events)
                  (search (format nil "~{INNER_ARG=<~A>~%~}" arguments) events))
             "the release launcher preserves every original argument")))
        (select-original)
        (release-script-tests--run
         (list (namestring launcher) "resume" "fixture-conversation")
         :environment (append environment
                              (list (format nil "AUTOLITH_TEST_LATEST_TAG=~A"
                                            next-tag)))
         :output      nil)))
    (let ((events (uiop:read-file-string log)))
      (test-assert
       (and (search "INNER_KIND=release" events)
            (search (format nil "INNER_ROOT=~A"
                            (string-right-trim
                             "/"
                             (namestring (truename release-root))))
                    events))
       "only the selected packaged topology receives release provenance"))
    (test-assert
     (string= (release-script-tests--readlink command-link)
              (namestring (merge-pathnames "current/bin/autolith" install-root)))
     "a custom command prefix remains untouched across an update"))
  nil)

(-> release-script-tests--uninstall (pathname pathname) null)
(defun release-script-tests--uninstall (source-root root)
  "Exercise packaged-release removal through the command link with user data kept."
  (let* ((tag           (format nil "v~A" *release-script-tests-version*))
         (fixture-root  (merge-pathnames "uninstall/" root))
         (install-root  (merge-pathnames "installation/" fixture-root))
         (release-root  (merge-pathnames (format nil "releases/~A/" tag) install-root))
         (bin-directory (merge-pathnames "bin/" fixture-root))
         (command-link  (merge-pathnames "autolith" bin-directory))
         (data-home     (merge-pathnames "data/" fixture-root))
         (state-home    (merge-pathnames "state/" fixture-root))
         (cache-home    (merge-pathnames "cache/" fixture-root))
         (config-home   (merge-pathnames "config/" fixture-root))
         (fixture-bin   (merge-pathnames "fixture-bin/" fixture-root))
         (log           (merge-pathnames "uninstall.log" fixture-root))
         (aui-link      (merge-pathnames "aui" bin-directory))
         (other-aui     (merge-pathnames "aui" fixture-bin))
         (other-target  (merge-pathnames "standalone-aui" fixture-root))
         (artifacts
           (list (merge-pathnames "autolith/active/autolith-active.core" data-home)
                 (merge-pathnames "autolith/recovery/autolith-recovery.core" data-home)
                 (merge-pathnames "autolith/release-images" data-home)
                 (merge-pathnames "autolith/crash-pointers/launcher-1.path" state-home)
                 (merge-pathnames "autolith/fff/index" cache-home)))
         (kept
           (list (merge-pathnames "autolith/conversations/c1/00000000000000000001.sexp"
                                  data-home)
                 (merge-pathnames "autolith/agendas.sexp" data-home)
                 (merge-pathnames "autolith/api-keys.sexp" state-home)
                 (merge-pathnames "autolith/permissions.sexp" state-home)
                 (merge-pathnames "autolith/init.lisp" config-home)))
         (environment
           (list (format nil "PATH=~A:~A"
                         (string-right-trim "/" (namestring fixture-bin))
                         (or (uiop:getenv "PATH") ""))
                 (format nil "HOME=~A" (namestring fixture-root))
                 (format nil "XDG_DATA_HOME=~A" (namestring data-home))
                 (format nil "XDG_STATE_HOME=~A" (namestring state-home))
                 (format nil "XDG_CACHE_HOME=~A" (namestring cache-home))
                 (format nil "XDG_CONFIG_HOME=~A" (namestring config-home))
                 (format nil "AUTOLITH_BIN_DIR=~A" (string-right-trim "/" (namestring bin-directory)))
                 (format nil "AUTOLITH_TEST_LOG=~A" (namestring log)))))
    (release-script-tests--make-release source-root release-root)
    (uiop:ensure-all-directories-exist (list bin-directory fixture-bin))
    (release-script-tests--install-linux-host-tools fixture-bin)
    (uiop:run-program
     (list "ln" "-s" (format nil "releases/~A" tag)
           (namestring (merge-pathnames "current" install-root))))
    (uiop:run-program
     (list "ln" "-s" (namestring (merge-pathnames "current/bin/autolith" install-root))
           (namestring command-link)))
    (uiop:run-program
     (list "ln" "-s"
           (namestring (merge-pathnames "current/bin/aui"
                                        (platform-truename *platform* install-root)))
           (namestring aui-link)))
    (test-write-text other-target "#!/bin/sh
exit 0
")
    (release-script-tests--chmod "755" other-target)
    (uiop:run-program (list "ln" "-s" (namestring other-target) (namestring other-aui)))
    (test-write-text
     (merge-pathnames "libexec/autolith/bin/autolith" release-root)
     "#!/bin/sh
printf 'INNER\\n' >> \"$AUTOLITH_TEST_LOG\"
")
    (release-script-tests--chmod
     "755" (merge-pathnames "libexec/autolith/bin/autolith" release-root))
    (dolist (pathname (append artifacts kept))
      (test-write-text pathname "x"))
    (test-write-text log "")
    (multiple-value-bind (output error-output status)
        (release-script-tests--run
         (list (namestring command-link) "uninstall")
         :environment environment :ignore-error-status t)
      (declare (ignore output))
      (test-assert
       (and (= status 64)
            (search "--yes" error-output)
            (probe-file command-link)
            (release-script-tests--readlink aui-link)
            (every #'probe-file artifacts))
       "an unconfirmed release uninstall without a terminal removes nothing"))
    (multiple-value-bind (output error-output status)
        (release-script-tests--run
         (list (namestring command-link) "uninstall" "--yes")
         :environment environment :ignore-error-status t)
      (declare (ignore output))
      (test-assert
       (and (zerop status)
            (not (uiop:directory-exists-p install-root))
            (not (probe-file command-link))
            (notany #'probe-file artifacts)
            (not (uiop:directory-exists-p (merge-pathnames "autolith/" cache-home)))
            (every #'probe-file kept)
            (search (string-right-trim "/" (namestring (truename fixture-root)))
                    error-output)
            (zerop (length (uiop:read-file-string log))))
       (format nil "a confirmed release uninstall removes the installation and keeps user data: ~A"
                error-output)))
    (test-assert
     (zerop (nth-value 2
                       (release-script-tests--run
                        (list "test" "!" "-L" (namestring aui-link))
                        :ignore-error-status t)))
     "uninstall removes the owned AUI link even if it is dangling")
    (test-assert
     (string= (release-script-tests--readlink other-aui) (namestring other-target))
     "uninstall keeps the independent AUI command on PATH"))
  nil)

(-> release-script-tests--musl-update-handoff (pathname pathname) null)
(defun release-script-tests--musl-update-handoff (source-root root)
  "Exercise the update command on a platform-qualified musl installation."
  (let* ((tag               (format nil "v~A" *release-script-tests-version*))
         (next-tag          "v0.12.0")
         (platform          "x86_64-linux-musl")
         (fixture-root      (merge-pathnames "musl-update-handoff/" root))
         (install-root      (merge-pathnames "installation/" fixture-root))
         (release-root
           (merge-pathnames (format nil "releases/~A-~A/" tag platform)
                            install-root))
         (packaged-source   (merge-pathnames "libexec/autolith/" release-root))
         (bundled-installer (merge-pathnames "script/install" packaged-source))
         (launcher          (merge-pathnames "bin/autolith" release-root))
         (data-home         (merge-pathnames "data/" fixture-root))
         (fixture-bin       (merge-pathnames "fixture-bin/" fixture-root))
         (curl              (merge-pathnames "curl" fixture-bin))
         (updated-launcher  (merge-pathnames "updated-autolith" fixture-root))
         (log               (merge-pathnames "handoff.log" fixture-root)))
    (release-script-tests--make-release
     source-root release-root :platform platform)
    (uiop:ensure-all-directories-exist (list data-home fixture-bin))
    (release-script-tests--install-linux-host-tools fixture-bin :libc "musl")
    (test-write-text
     curl (release-script-tests--fixture-curl))
    (release-script-tests--chmod "755" curl)
    (sb-posix:symlink
     (format nil "releases/~A-~A" tag platform)
     (namestring (merge-pathnames "current" install-root)))
    (test-write-text
     updated-launcher
     "#!/bin/sh
printf 'UPDATED_ARGS=%s\\n' \"$*\" >> \"$AUTOLITH_TEST_LOG\"
")
    (test-write-text
     bundled-installer
     "#!/bin/sh
set -eu
printf 'INSTALL_ARGS=%s\\n' \"$*\" >> \"$AUTOLITH_TEST_LOG\"
[ \"$1\" = --musl ]
[ \"$2\" = --without-command-link ]
[ \"$3\" = --reconcile-aui-from ]
[ -x \"$4\" ]
[ \"$5\" = --version ]
requested=$6
[ \"$requested\" = \"$AUTOLITH_TEST_LATEST_TAG\" ]
target=$AUTOLITH_INSTALL_ROOT/releases/${requested}-x86_64-linux-musl
mkdir -p \"$target/bin\"
cp \"$AUTOLITH_TEST_UPDATED_LAUNCHER\" \"$target/bin/autolith\"
chmod 755 \"$target/bin/autolith\"
temporary=$AUTOLITH_INSTALL_ROOT/.current.$$
ln -s \"releases/${requested}-x86_64-linux-musl\" \"$temporary\"
mv -Tf \"$temporary\" \"$AUTOLITH_INSTALL_ROOT/current\"
")
    (dolist (pathname (list bundled-installer updated-launcher))
      (release-script-tests--chmod "755" pathname))
    (let* ((active-root   (merge-pathnames "autolith/active/" data-home))
           (recovery-root (merge-pathnames "autolith/recovery/" data-home)))
      (dolist (pathname (list (merge-pathnames "autolith-active.core" active-root)
                              (merge-pathnames "autolith-recovery.core"
                                               recovery-root)))
        (test-write-text pathname "core"))
      (test-write-text
       (merge-pathnames "manifest.sexp" active-root)
       "(:SBCL-GENERATIONS-IMAGE-MANIFEST :VERSION 2)\n")
      (test-write-text
       (merge-pathnames "manifest.sexp" recovery-root)
       "(:RECOVERY-IMAGE :VERSION 2)\n")
      (test-write-text
       (merge-pathnames "autolith/release-images" data-home)
       (format nil "~A:~A~%" tag platform)))
    (release-script-tests--run
     (list (namestring launcher) "update")
     :environment
     (list
      (format nil "PATH=~A:~A"
              (string-right-trim "/" (namestring fixture-bin))
              (or (uiop:getenv "PATH") ""))
      (format nil "XDG_DATA_HOME=~A" (namestring data-home))
      (format nil "AUTOLITH_TEST_LOG=~A" (namestring log))
      (format nil "AUTOLITH_TEST_UPDATED_LAUNCHER=~A"
              (namestring updated-launcher))
      (format nil "AUTOLITH_TEST_LATEST_TAG=~A" next-tag)
      "AUTOLITH_RELEASE_LATEST_URL=https://example.invalid/releases/latest")
     :output nil)
    (let ((events (uiop:read-file-string log)))
      (test-assert
       (search (format nil
                        "INSTALL_ARGS=--musl --without-command-link --reconcile-aui-from ~A --version ~A"
                        (namestring launcher) next-tag)
               events)
       "a musl release preserves its variant during an update"))
    (test-assert
     (string=
      (release-script-tests--readlink
       (merge-pathnames "current" install-root))
      (format nil "releases/~A-~A" next-tag platform))
     "the musl updater selects the platform-qualified target"))
  nil)

(-> release-script-tests--image-marker-platform (pathname pathname) null)
(defun release-script-tests--image-marker-platform (source-root root)
  "Test that release images build quietly, report failures and rebuild for libc changes."
  (let* ((tag          (format nil "v~A" *release-script-tests-version*))
         (fixture-root (merge-pathnames "image-marker-platform/" root))
         (release-root (merge-pathnames "release/" fixture-root))
         (launcher     (merge-pathnames "bin/autolith" release-root))
         (inner-launcher
           (merge-pathnames "libexec/autolith/bin/autolith" release-root))
         (runtime      (merge-pathnames "runtime/bin/sbcl" release-root))
         (fixture-bin  (merge-pathnames "fixture-bin/" fixture-root))
         (data-home    (merge-pathnames "data/" fixture-root))
         (log          (merge-pathnames "sbcl.log" fixture-root))
         (temporary    (merge-pathnames "build-temp/" fixture-root))
         (marker       (merge-pathnames "autolith/release-images" data-home)))
    (release-script-tests--make-release
     source-root release-root :platform "x86_64-linux")
    (uiop:ensure-all-directories-exist (list fixture-bin data-home temporary))
    (release-script-tests--install-linux-host-tools fixture-bin)
    (test-write-text
     inner-launcher
     "#!/bin/sh
exit 0
")
    (test-write-text
     runtime
     "#!/bin/sh
set -eu
printf '%s\\n' \"$*\" >> \"$AUTOLITH_TEST_SBCL_LOG\"
target=
for argument in \"$@\"; do target=$argument; done
case \" $* \" in
  *'release-dependencies.lisp'*)
    printf '%s/.qlot/setup.lisp\\n' \"$target\"
    ;;
  *'build-recovery.lisp'*)
    test -n \"$AUTOLITH_RELEASE_DEPENDENCY_SETUP\"
    printf 'RAW RECOVERY BUILD OUTPUT\\n'
    mkdir -p \"$(dirname \"$target\")\"
    : > \"$target\"
    printf '(:RECOVERY-IMAGE :VERSION 2 :fixture t)\\n' > \"$(dirname \"$target\")/manifest.sexp\"
    ;;
  *'build-active.lisp'*)
    test -n \"$AUTOLITH_RELEASE_DEPENDENCY_SETUP\"
    printf 'RAW ACTIVE BUILD OUTPUT\\n'
    if [ \"${AUTOLITH_TEST_IMAGE_FAILURE:-0}\" = 1 ]; then
      printf 'fixture image compiler failure\\n' >&2
      exit 23
    fi
    mkdir -p \"$(dirname \"$target\")\"
    : > \"$target\"
    printf '(:SBCL-GENERATIONS-IMAGE-MANIFEST :VERSION 2 :fixture t)\\n' > \"$(dirname \"$target\")/manifest.sexp\"
    ;;
esac
")
    (dolist (pathname (list inner-launcher runtime))
      (release-script-tests--chmod "755" pathname))
    (labels ((environment ()
               (list
                "AUTOLITH_NO_UPDATE_CHECK=1"
                (format nil "PATH=~A:~A"
                        (string-right-trim "/" (namestring fixture-bin))
                        (or (uiop:getenv "PATH") ""))
                (format nil "XDG_DATA_HOME=~A" (namestring data-home))
                (format nil "TMPDIR=~A" (namestring temporary))
                (format nil "AUTOLITH_TEST_SBCL_LOG=~A" (namestring log))))

             (build-count ()
               (let ((content (uiop:read-file-string log)))
                 (loop with start = 0
                       for position = (search "build-" content :start2 start)
                       while position
                       count t
                       do (setf start (+ position 6))))))
      (multiple-value-bind (output diagnostics status)
          (release-script-tests--run
           (list (namestring launcher))
           :environment         (cons "AUTOLITH_TEST_IMAGE_FAILURE=1" (environment))
           :ignore-error-status t)
        (declare (ignore output))
        (test-assert (and (= status 23)
                          (search "fixture image compiler failure" diagnostics)
                          (search "RAW ACTIVE BUILD OUTPUT" diagnostics)
                          (not (probe-file marker))
                          (null (uiop:directory-files temporary)))
                     "failed image builds retain diagnostics and status without marking success"))
      (test-write-text log "")
      (let ((output (release-script-tests--run
                     (list (namestring launcher))
                     :environment (environment))))
        (test-assert (and (search *release-script-tests-version* output)
                          (search "0/2" output)
                          (search "1/2" output)
                          (search "2/2" output)
                          (not (search "RAW" output))
                          (null (uiop:directory-files temporary)))
                     "successful image builds show versioned progress and remove captured output"))
      (test-assert
       (and (string= (string-trim '(#\Newline #\Return)
                                  (uiop:read-file-string marker))
                     (format nil "~A:x86_64-linux" tag))
            (= (build-count) 2))
       "the first glibc launch builds and marks both saved images")
      (test-assert
       (and (zerop (length (release-script-tests--run
                            (list (namestring launcher))
                            :environment (environment))))
            (= (build-count) 2))
       "a launch with valid images skips the build and progress display")
      (release-script-tests--record
       (merge-pathnames "RELEASE" release-root)
       tag
       :platform "x86_64-linux-musl")
      (release-script-tests--install-linux-host-tools fixture-bin :libc "musl")
      (release-script-tests--run
       (list (namestring launcher))
       :environment (environment)
       :output      nil)
      (test-assert
       (and (string= (string-trim '(#\Newline #\Return)
                                  (uiop:read-file-string marker))
                     (format nil "~A:x86_64-linux-musl" tag))
            (= (build-count) 4))
       "switching one tag from glibc to musl rebuilds both saved images")))
  nil)

(-> release-script-tests--runtime-adapter (pathname pathname) null)
(defun release-script-tests--runtime-adapter (source-root root)
  "Exercise minimum-version runtime selection in the pinned-runtime adapter."
  (let* ((fixture-root    (merge-pathnames "runtime-adapter/" root))
         (bundled-version
           (string-trim '(#\Space #\Tab #\Newline #\Return)
                        (uiop:read-file-string (merge-pathnames "sbcl.version" source-root))))
         (bin-directory   (merge-pathnames "bin/" fixture-root))
         (tools-directory (merge-pathnames "tools/" fixture-root))
         (data-home       (merge-pathnames "data/" fixture-root))
         (adapter-target
           (merge-pathnames "autolith-runtime-target" bin-directory))
         (adapter         (merge-pathnames "autolith-runtime" bin-directory))
         (fake-curl       (merge-pathnames "curl" tools-directory))
         (fake-readlink   (merge-pathnames "readlink" tools-directory))
         (fake-sha256sum  (merge-pathnames "sha256sum" tools-directory))
         (fake-tar        (merge-pathnames "tar" tools-directory))
         (script          (merge-pathnames "script.lisp" fixture-root)))
    (uiop:ensure-all-directories-exist
     (list bin-directory tools-directory data-home))
    (uiop:copy-file (merge-pathnames "bin/autolith-runtime" source-root)
                    adapter-target)
    (dolist (name '("launcher-cli.sh" "runtime-probe.lisp" "runtime-requirement.lisp"))
      (let ((target (merge-pathnames (format nil "script/~A" name) fixture-root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames (format nil "script/~A" name) source-root)
                        target)))
    (release-script-tests--chmod "755" adapter-target)
    (sb-posix:symlink (namestring adapter-target) (namestring adapter))
    (test-write-text
     fake-readlink
     (format nil "#!/bin/sh
set -eu
case ${1-} in
  -f|--) exit 64 ;;
esac
exec ~A \"$@\"
"
             (release-script-tests--host-tool "readlink")))
    (release-script-tests--chmod "755" fake-readlink)
    (test-write-text
     fake-curl
     "#!/bin/sh
set -eu
output=
while [ \"$#\" -gt 0 ]; do
  case $1 in
    --output) output=$2; shift 2 ;;
    *) shift ;;
  esac
done
[ -n \"$output\" ]
printf 'fixture archive\n' > \"$output\"
")
    (test-write-text
     fake-sha256sum
     "#!/bin/sh
set -eu
printf '%s  %s\n' \"${AUTOLITH_TEST_SHA256:?}\" \"$1\"
")
    (test-write-text
     fake-tar
     "#!/bin/sh
set -eu
archive=
destination=
while [ \"$#\" -gt 0 ]; do
  case $1 in
    -C) destination=$2; shift 2 ;;
    *.tar.bz2) archive=$1; shift ;;
    *) shift ;;
  esac
done
[ -n \"$archive\" ]
[ -n \"$destination\" ]
name=${archive##*/}
version=${name#sbcl-}
version=${version%-source.tar.bz2}
mkdir -p \"$destination/sbcl-$version/src/code\"
printf '\"%s\"\n' \"$version\" > \"$destination/sbcl-$version/version.lisp-expr\"
: > \"$destination/sbcl-$version/src/code/list.lisp\"
")
    (dolist (pathname (list fake-curl fake-sha256sum fake-tar))
      (release-script-tests--chmod "755" pathname))
    (test-write-text
     (merge-pathnames "sbcl.version" fixture-root)
     (format nil "~A~%" bundled-version))
    (test-write-text
     (merge-pathnames "sbcl-minimum.version" fixture-root) "2.6.4")
    (test-write-text
     (merge-pathnames "sbcl-source-releases.sha256" fixture-root)
     (format nil "~A  sbcl-2.6.6-source.tar.bz2~%~A  sbcl-2.6.7-source.tar.bz2~%"
             (make-string 64 :initial-element #\0)
             (make-string 64 :initial-element #\1)))
    (test-write-text script (format nil "(quit)~%"))
    (flet ((fake-runtime (version)
             (let ((pathname
                     (merge-pathnames (format nil "sbcl-~A" version)
                                      fixture-root)))
               (test-write-text
                pathname
                (format nil
                        "#!/bin/sh
set -eu
case \" $* \" in
  *runtime-probe.lisp*) shift 3; exec ~A --noinform --no-userinit --no-sysinit --eval ~A \"$@\" ;;
  *' --script '*) printf 'ADAPTER-SCRIPT version=~A source=%s %s\\n' \"${AUTOLITH_SBCL_SOURCE_ROOT-}\" \"$*\" ;;
esac
"
                        (test-fixture-shell-quote *platform* (namestring sb-ext:*runtime-pathname*))
                        (test-fixture-shell-quote
                         *platform*
                         (format nil "(progn (require :asdf) (sb-ext:without-package-locks (setf (symbol-function 'lisp-implementation-version) (lambda () ~S))))"
                                 version))
                        version))
               (release-script-tests--chmod "755" pathname)
               pathname))
           (run-adapter (runtime &key install-p
                                    inherited-source
                                    (sha256
                                      (make-string 64 :initial-element #\1)))
             (multiple-value-bind (output error-output status)
                 (release-script-tests--run
                  (list "/bin/sh" "-c"
                        (format nil "~A~:[~; --install~] --script ~A 2>&1"
                                (namestring adapter)
                                install-p
                                (namestring script)))
                  :directory           fixture-root
                  :environment
                  (list (format nil "PATH=~A:~A"
                                (namestring tools-directory)
                                (or (uiop:getenv "PATH") ""))
                        (format nil "XDG_DATA_HOME=~A" (namestring data-home))
                        (format nil "AUTOLITH_SBCL=~A"
                                (if runtime (namestring runtime) ""))
                        (format nil "AUTOLITH_SBCL_SOURCE_ROOT=~A"
                                (or inherited-source ""))
                        (format nil "AUTOLITH_TEST_SHA256=~A" sha256))
                  :ignore-error-status t)
               (declare (ignore error-output))
               (values (or output "") status))))
      (dolist (version '("2.6.4" "2.6.5" "2.6.6" "2.6.4.guix"))
        (multiple-value-bind (output status)
            (run-adapter (fake-runtime version))
          (test-assert (and (zerop status) (search "ADAPTER-SCRIPT" output))
                       (format nil "the adapter accepts supported runtime ~A" version))))
      (let* ((runtime-four     (fake-runtime "2.6.4"))
             (bundled-runtime  (fake-runtime bundled-version))
             (managed-runtime
               (merge-pathnames (format nil "autolith/runtimes/~A/installation/bin/sbcl" bundled-version)
                                data-home))
             (recorded-command (merge-pathnames "autolith/runtimes/command" data-home))
             (path-runtime     (merge-pathnames "sbcl" tools-directory)))
        (uiop:copy-file runtime-four path-runtime)
        (release-script-tests--chmod "755" path-runtime)
        (unwind-protect
             (dolist (case '((t t t nil :recorded)
                             (nil t t nil :managed)
                             (nil t nil nil :managed)
                             (nil nil t nil :recorded)
                             (nil nil nil nil :path)
                             (nil nil nil t :path)
                             (nil :nonexecutable t nil :recorded)))
               (destructuring-bind (explicit-p managed recorded-p install-p expected) case
                 (if managed
                     (progn
                       (ensure-directories-exist managed-runtime)
                       (uiop:copy-file bundled-runtime managed-runtime)
                       (release-script-tests--chmod
                        (if (eq managed ':nonexecutable) "644" "755") managed-runtime))
                     (when (probe-file managed-runtime)
                       (delete-file managed-runtime)))
                 ;; The adapter publishes the command read-only, so replace
                 ;; it by removal rather than by overwriting it in place.
                 (when (probe-file recorded-command)
                   (delete-file recorded-command))
                 (when recorded-p
                   (test-write-text
                    recorded-command (format nil "~A~%" (namestring runtime-four))))
                 (multiple-value-bind (output status)
                     (run-adapter (and explicit-p runtime-four) :install-p install-p)
                   (let ((selected (ecase expected
                                     (:managed
                                      managed-runtime)
                                     (:recorded
                                      runtime-four)
                                     (:path
                                      path-runtime))))
                     (test-assert
                      (and (zerop status)
                           (search "ADAPTER-SCRIPT" output)
                           (equal (platform-truename *platform* selected)
                                  (platform-truename
                                   *platform*
                                   (platform-pathname
                                    (string-trim '(#\Newline #\Return)
                                                 (uiop:read-file-string recorded-command))))))
                      (format nil "adapter runtime choice ~S selects ~A, recorded ~A: ~A"
                              case selected (uiop:read-file-string recorded-command) output))))))
          (dolist (pathname (list managed-runtime recorded-command path-runtime))
            (when (probe-file pathname)
              (delete-file pathname)))))
      (multiple-value-bind (output status)
          (run-adapter (fake-runtime "2.6.7"))
        (test-assert (zerop status)
                     "the adapter accepts a newer runtime than the minimum")
        (test-assert (search "ADAPTER-SCRIPT" output)
                     "the adapter runs the script on a newer runtime")
        (test-assert
         (probe-file
          (merge-pathnames "autolith/runtimes/command" data-home))
         "the adapter records the accepted runtime command"))
      (multiple-value-bind (output status)
          (run-adapter (fake-runtime "2.6.7") :install-p t)
        (test-assert (and (zerop status) (search "ADAPTER-SCRIPT" output))
                     "the adapter installs tracked source for a newer runtime")
        (test-assert
         (string=
          (uiop:read-file-string
           (merge-pathnames "autolith/runtimes/2.6.7/source.identity"
                            data-home))
          (format nil "2.6.7 ~A~%"
                  (make-string 64 :initial-element #\1)))
         "the adapter records the independently tracked source identity")
        (test-assert
         (probe-file
          (merge-pathnames
           "autolith/runtimes/2.6.7/source/src/code/list.lisp"
           data-home))
         "the adapter publishes the matching read-only source tree"))
      (multiple-value-bind (output status)
          (run-adapter (fake-runtime "2.10.0"))
        (test-assert (and (zerop status) (search "ADAPTER-SCRIPT" output))
                     "the adapter compares version fields numerically"))
      (multiple-value-bind (output status)
          (run-adapter (fake-runtime "2.10.0") :install-p t)
        (test-assert (and (zerop status) (search "ADAPTER-SCRIPT" output))
                     "an untracked newer runtime can bootstrap without managed source"))
      (let* ((version    "2.10.0-local")
             (runtime    (fake-runtime version))
             (matching   (merge-pathnames "inherited-source/" fixture-root))
             (mismatched (merge-pathnames "mismatched-source/" fixture-root)))
        (test-write-text
         (merge-pathnames "version.lisp-expr" matching)
         (format nil "~S~%" version))
        (test-write-text
         (merge-pathnames "version.lisp-expr" mismatched)
         (format nil "~S~%" "2.6.6"))
        (dolist (entry (list (list (namestring matching) t)
                            (list (namestring mismatched) nil)
                            (list "inherited-source/" nil)
                            (list (namestring (merge-pathnames "missing-source/"
                                                             fixture-root))
                                  nil)))
          (destructuring-bind (inherited accepted-p) entry
            (multiple-value-bind (output status)
                (run-adapter runtime :inherited-source inherited)
              (test-assert
               (and (zerop status)
                    (search (format nil "version=~A source=~A " version
                                    (if accepted-p inherited ""))
                            output))
               (format nil "inherited implementation source ~S is ~:[rejected~;preserved~]"
                       inherited accepted-p))))))
      (let ((identity
              (merge-pathnames "autolith/runtimes/2.6.7/source.identity"
                               data-home)))
        (release-script-tests--chmod "600" identity)
        (test-write-text
         identity
         (format nil "2.6.7 ~A~%" (make-string 64 :initial-element #\0)))
        (release-script-tests--chmod "444" identity)
        (multiple-value-bind (output status)
            (run-adapter (fake-runtime "2.6.7")
                         :install-p t
                         :sha256    (make-string 64 :initial-element #\0))
          (declare (ignore output))
          (test-assert (not (zerop status))
                       "source installation rejects a mismatched archive digest")))
      (dolist (version '("2.6.8.termux" "2.6.6-local" "2.7.0.123-gabc" "2.6.6+build_1"))
        (multiple-value-bind (output status)
            (run-adapter (fake-runtime version) :install-p t)
          (test-assert (and (zerop status)
                            (search (format nil "version=~A source= " version) output))
                       (format nil "custom runtime ~A keeps its identity without mismatched source" version))))
      (dolist (version '("2.6.3.termux" "2.6" "2..8" "2.6.8." "2.6.8garbage"))
        (multiple-value-bind (output status)
            (run-adapter (fake-runtime version))
          (declare (ignore output))
          (test-assert (not (zerop status))
                       (format nil "the adapter rejects invalid or old runtime ~S" version))))
      (multiple-value-bind (output status)
          (run-adapter (fake-runtime "2.6.3"))
        (declare (ignore output))
        (test-assert (not (zerop status))
                     "the adapter rejects a runtime older than the minimum")))
    (let ((*package* (find-package "CL-USER")))
      (load (merge-pathnames "script/runtime-requirement.lisp" source-root)))
    (let ((at-least-p
            (fdefinition
             (find-symbol "AUTOLITH-VERSION-AT-LEAST-P" "CL-USER")))
          (require-runtime
            (fdefinition
             (find-symbol "AUTOLITH-REQUIRE-MINIMUM-RUNTIME" "CL-USER"))))
      (let ((minimum (string-trim '(#\Space #\Tab #\Newline #\Return)
                                  (uiop:read-file-string
                                   (merge-pathnames "sbcl-minimum.version" source-root)))))
        (dolist (case '(("2.6.3" nil) ("2.6.4" t) ("2.6.5" t) ("2.6.6" t)
                        ("2.10.0" t) ("2.6.4.guix" t) ("2.6.4-local" t)
                        ("2.6.4+build_1" t) ("1.9.9" nil) ("2.6.3.termux" nil)
                        ("" nil) ("2" nil) ("2.6" nil) ("2..6" nil)
                        ("2.6.4." nil) ("2.6.4-" nil) ("2.6.4+" nil)
                        ("2.6.4/guix" nil) ("2.6.4. ../bad" nil) ("2.6.4guix" nil)))
          (destructuring-bind (version accepted-p) case
            (test-assert (eq (not (null (funcall at-least-p version minimum))) accepted-p)
                         (format nil "runtime boundary ~S is ~:[rejected~;accepted~]" version accepted-p))))
        (funcall require-runtime (merge-pathnames "sbcl-minimum.version" source-root)))
      (test-assert
       (handler-case
           (progn
             (funcall require-runtime (merge-pathnames "missing-sbcl-minimum.version" fixture-root))
             nil)
         (file-error ()
           t))
       "a missing minimum policy file is rejected")
      (dolist (minimum '("" "garbage" "2..4" "2.6" "2.6.4.1"))
        (let ((pathname (merge-pathnames "malformed-sbcl-minimum.version" fixture-root)))
          (test-write-text pathname minimum)
          (test-assert
           (handler-case
               (progn
                 (funcall require-runtime pathname)
                 nil)
             (error ()
               t))
           (format nil "the runtime requirement rejects malformed minimum ~S"
                   minimum)))))
    nil))

(-> release-script-tests--write-uname (pathname string string) pathname)
(defun release-script-tests--write-uname (directory os architecture)
  "Install a uname fixture reporting OS and ARCHITECTURE."
  (let ((uname (merge-pathnames "uname"
                                (uiop:ensure-directory-pathname directory))))
    (test-write-text
     uname
     (format nil
             "#!/bin/sh
case ${1:-} in
  -s) printf '~A\\n' ;;
  -m) printf '~A\\n' ;;
  *) exit 64 ;;
esac
"
             os architecture))
    (release-script-tests--chmod "755" uname)
    uname))

(-> release-script-tests--write-checksum (pathname pathname) pathname)
(defun release-script-tests--write-checksum (archive checksum)
  "Write the SHA-256 checksum of ARCHIVE to CHECKSUM."
  (if (release-archive--command-pathname "sha256sum")
      (release-script-tests--run
       (list "sha256sum" (file-namestring archive))
       :directory (uiop:pathname-directory-pathname archive)
       :output    checksum)
      (let ((output
              (release-script-tests--run
               (list "shasum" "-a" "256" (file-namestring archive))
               :directory (uiop:pathname-directory-pathname archive)
               :output    ':string)))
        (test-write-text checksum output)))
  checksum)

(-> release-script-tests--write-release-archive
    (pathname pathname &key (:tag string) (:platform string)
                            (:record-platform (option string)))
    (values pathname pathname))
(defun release-script-tests--write-release-archive
    (release-root fixture-root &key tag platform record-platform)
  "Package RELEASE-ROOT as TAG's PLATFORM archive below FIXTURE-ROOT."
  (let* ((release-name   (format nil "autolith-~A-~A" tag platform))
         (fixture-source (merge-pathnames "source/" fixture-root))
         (fixture-release
           (merge-pathnames (format nil "~A/" release-name) fixture-source))
         (archive
           (merge-pathnames (format nil "~A.tar.gz" release-name) fixture-root))
         (checksum
           (merge-pathnames (format nil "~A.tar.gz.sha256" release-name)
                            fixture-root)))
    (release-script-tests--cleanup fixture-release)
    (dolist (pathname (list archive checksum))
      (when (probe-file pathname)
        (delete-file pathname)))
    (uiop:ensure-all-directories-exist (list fixture-root fixture-source))
    (release-script-tests--run
     (list "cp" "-a" (format nil "~A." (namestring release-root))
           (namestring fixture-release))
     :output nil)
    (release-script-tests--run
     (list "chmod" "-R" "u+w" (namestring fixture-release))
     :output nil)
    (release-script-tests--record
     (merge-pathnames "RELEASE" fixture-release)
     tag
     :platform record-platform)
    (release-script-tests--chmod "a-w" fixture-release)
    (release-script-tests--run
     (list "tar" "-czf" (namestring archive)
           "-C" (namestring fixture-source) release-name)
     :output nil)
    (release-script-tests--write-checksum archive checksum)
    (values archive checksum)))

(-> release-script-tests--installer-platform-identity (pathname pathname) null)
(defun release-script-tests--installer-platform-identity (source-root root)
  "Exercise installer platform validation and same-tag Linux variant isolation."
  (let* ((tag           (format nil "v~A" *release-script-tests-version*))
         (release-root  (merge-pathnames "identity-release/" root))
         (fixture-root  (merge-pathnames "identity-fixture/" root))
         (fixture-bin   (merge-pathnames "identity-bin/" root))
         (install-root  (merge-pathnames "identity-installation/" root))
         (bin-directory (merge-pathnames "identity-command-bin/" root))
         (curl          (merge-pathnames "curl" fixture-bin))
         (installer     (merge-pathnames "script/install" source-root)))
    (release-script-tests--make-release source-root release-root)
    (uiop:ensure-all-directories-exist
     (list fixture-root fixture-bin install-root bin-directory))
    (test-write-text
     curl (release-script-tests--fixture-curl))
    (release-script-tests--chmod "755" curl)
    (labels ((environment ()
               (list
                (format nil "PATH=~A:~A"
                        (string-right-trim "/" (namestring fixture-bin))
                        (or (uiop:getenv "PATH") ""))
                (format nil "AUTOLITH_TEST_RELEASE_FIXTURE=~A"
                        (namestring fixture-root))
                "AUTOLITH_RELEASE_BASE_URL=https://example.invalid"
                (format nil "AUTOLITH_INSTALL_ROOT=~A"
                        (string-right-trim "/" (namestring install-root)))
                (format nil "AUTOLITH_BIN_DIR=~A"
                        (string-right-trim "/" (namestring bin-directory)))))

             (install-fails (arguments diagnostic description)
               (multiple-value-bind (output error-output status)
                   (release-script-tests--run
                    (append (list (namestring installer)) arguments)
                    :environment         (environment)
                    :ignore-error-status t
                    :output              nil)
                 (declare (ignore output))
                 (test-assert
                  (and (not (eql status 0))
                       (search diagnostic error-output))
                  description))))
      (release-script-tests--write-release-archive
       release-root fixture-root
       :tag      tag
       :platform "aarch64-linux")
      (release-script-tests--install-linux-host-tools
       fixture-bin :architecture "aarch64")
      (install-fails
       (list "--version" tag)
       "unexpected platform identity or layout"
       "Linux aarch64 rejects a legacy archive without platform identity")
      (release-script-tests--write-release-archive
       release-root fixture-root
       :tag             tag
       :platform        "x86_64-linux"
       :record-platform "aarch64-linux")
      (release-script-tests--install-linux-host-tools fixture-bin)
      (install-fails
       (list "--version" tag)
       "unexpected platform identity or layout"
       "the installer rejects extracted platform metadata that mismatches the archive")
      (release-script-tests--write-release-archive
       release-root fixture-root
       :tag             tag
       :platform        "x86_64-linux"
       :record-platform "x86_64-linux")
      (release-script-tests--run
       (list (namestring installer) "--version" tag)
       :environment (environment)
       :output      nil)
      (release-script-tests--write-release-archive
       release-root fixture-root
       :tag      tag
       :platform "x86_64-linux-musl")
      (release-script-tests--install-linux-host-tools fixture-bin :libc "musl")
      (install-fails
       (list "--musl" "--version" tag)
       "unexpected platform identity or layout"
       "musl rejects a legacy archive without platform identity")
      (release-script-tests--write-release-archive
       release-root fixture-root
       :tag             tag
       :platform        "x86_64-linux-musl"
       :record-platform "x86_64-linux-musl")
      (release-script-tests--install-linux-host-tools fixture-bin)
      (install-fails
       (list "--musl" "--version" tag)
       "requested libc musl does not match detected libc glibc"
       "the installer rejects musl selection on a glibc host")
      (release-script-tests--install-linux-host-tools fixture-bin :libc "unknown")
      (install-fails
       (list "--version" tag)
       "Linux libc could not be identified as glibc or musl"
       "the installer fails closed on unknown Linux libc output")
      (release-script-tests--install-linux-host-tools fixture-bin :libc "musl")
      (release-script-tests--run
       (list (namestring installer) "--musl" "--version" tag)
       :environment (environment)
       :output      nil)
      (test-assert
       (and
        (probe-file
         (merge-pathnames
          (format nil "releases/~A-x86_64-linux/bin/autolith" tag)
          install-root))
        (probe-file
         (merge-pathnames
          (format nil "releases/~A-x86_64-linux-musl/bin/autolith" tag)
          install-root))
        (string=
         (release-script-tests--readlink
          (merge-pathnames "current" install-root))
         (format nil "releases/~A-x86_64-linux-musl" tag)))
       "glibc and musl installations of one tag remain distinct")
      (release-script-tests--install-linux-host-tools fixture-bin)
      (release-script-tests--run
       (list (namestring installer) "--version" tag)
       :environment (environment)
       :output      nil)
      (test-assert
       (string=
        (release-script-tests--readlink
         (merge-pathnames "current" install-root))
        (format nil "releases/~A-x86_64-linux" tag))
       "the installer can reselect the glibc variant without collision")))
  nil)

(-> release-script-tests--platform-ids () null)
(defun release-script-tests--platform-ids ()
  "Exercise canonical release platform identifiers."
  (dolist (case '(("Linux" "x86_64" "x86_64-linux")
                  ("Linux" "aarch64" "aarch64-linux")
                  ("Darwin" "x86_64" "x86_64-darwin")
                  ("Darwin" "arm64" "arm64-darwin")
                  ("FreeBSD" "x86_64" "x86_64-freebsd")
                  ("NetBSD" "x86_64" "x86_64-netbsd")
                  ("OpenBSD" "x86_64" "x86_64-openbsd")))
    (destructuring-bind (os architecture expected) case
      (test-assert
       (string= (release-archive--platform-id os architecture) expected)
       (format nil "~A/~A maps to ~A" os architecture expected))))
  (test-assert
   (string= (release-archive--platform-id "Linux" "x86_64" ':musl)
            "x86_64-linux-musl")
   "Linux/x86_64 with musl maps to x86_64-linux-musl")
  (test-assert
   (string= (release-archive--platform-id "Linux" "aarch64" ':musl)
            "aarch64-linux-musl")
   "Linux/aarch64 with musl maps to aarch64-linux-musl")
  (test-assert
   (eq (release-archive--linux-libc-output->identity
        "/lib/ld-musl-x86_64.so.1")
       ':musl)
   "musl ldd output establishes musl identity")
  (test-assert
   (eq (release-archive--linux-libc-output->identity
        "libc.so.6 => /lib/x86_64-linux-gnu/libc.so.6")
       ':glibc)
   "glibc ldd output establishes glibc identity")
  (test-assert
   (handler-case
       (progn
         (release-archive--linux-libc-output->identity "unknown")
         nil)
     (release-archive-error (condition)
       (search "Could not identify the Linux C library"
               (release-archive-error-cause condition))))
   "unrecognized ldd output is rejected")
  (dolist (case '(("SunOS" "amd64")
                  ("FreeBSD" "aarch64")))
    (destructuring-bind (os architecture) case
      (test-assert
       (handler-case
           (progn
             (release-archive--platform-id os architecture)
             nil)
         (release-archive-error (condition)
           (and (eq (release-archive-error-stage condition) ':prerequisites)
                (search "Binary releases currently support"
                        (release-archive-error-cause condition)))))
       (format nil "~A/~A is not a release target" os architecture))))
  (let ((old-platform (uiop:getenv "AUTOLITH_RELEASE_PLATFORM")))
    (unwind-protect
         (progn
           (platform-setenv "AUTOLITH_RELEASE_PLATFORM" "sparc-sunos")
           (test-assert
            (handler-case
                (progn
                  (release-archive--platform)
                  nil)
              (release-archive-error (condition)
                (search "AUTOLITH_RELEASE_PLATFORM names"
                        (release-archive-error-cause condition))))
            "release platform overrides must match the native host"))
      (if old-platform
          (platform-setenv "AUTOLITH_RELEASE_PLATFORM" old-platform)
          (platform-unsetenv "AUTOLITH_RELEASE_PLATFORM"))))
  (when (string-equal (software-type) "Linux")
    (let* ((old-libc (uiop:getenv "AUTOLITH_LIBC"))
           (detected (release-archive--linux-libc))
           (mismatch (if (eq detected ':musl) "glibc" "musl")))
      (unwind-protect
           (progn
             (platform-setenv "AUTOLITH_LIBC" mismatch)
             (test-assert
              (handler-case
                  (progn
                    (release-archive--linux-libc)
                    nil)
                (release-archive-error (condition)
                  (search "but this host uses"
                          (release-archive-error-cause condition))))
              "release libc overrides must match the native host"))
        (if old-libc
            (platform-setenv "AUTOLITH_LIBC" old-libc)
            (platform-unsetenv "AUTOLITH_LIBC")))))
  nil)

(-> release-script-tests--launcher-bsd (pathname pathname) null)
(defun release-script-tests--launcher-bsd (source-root root)
  "Exercise BSD packaged launcher validation without Bubblewrap."
  (dolist (spec '(("FreeBSD" "x86_64-freebsd")
                  ("NetBSD" "x86_64-netbsd")
                  ("OpenBSD" "x86_64-openbsd")))
    (destructuring-bind (os platform) spec
      (let* ((release-root
               (merge-pathnames (format nil "bsd-launcher-~A/" os) root))
             (launcher (merge-pathnames "bin/autolith" release-root))
             (host-bin (merge-pathnames (format nil "bsd-host-~A/" os) root))
             (path     (format nil "~A:~A"
                               (string-right-trim "/" (namestring host-bin))
                               (or (uiop:getenv "PATH") "")))
             (environment
               (list "AUTOLITH_NO_UPDATE_CHECK=1"
                     (format nil "PATH=~A" path))))
        (release-script-tests--write-uname host-bin os "amd64")
        (release-script-tests--make-release
         source-root release-root :platform platform)
        (let ((output
                (release-script-tests--run
                 (list (namestring launcher) "--autolith-release-probe")
                 :environment environment)))
          (test-assert
           (and (search (format nil "version=~A" *release-script-tests-version*)
                        output)
                (search (format nil "platform=~A" platform) output))
           (format nil "the ~A release launcher reports its platform" os)))
        (let ((library
                (merge-pathnames "lib/libcolorlisp-tree-sitter.so" release-root)))
          (delete-file library)
          (multiple-value-bind (output error-output status)
              (release-script-tests--run
               (list (namestring launcher) "--autolith-release-probe")
               :environment         environment
               :ignore-error-status t
               :output              nil)
            (declare (ignore output error-output))
            (test-assert (not (eql status 0))
                         (format nil
                                 "the ~A release launcher requires its private syntax library"
                                 os)))
          (test-write-text library ""))
        (let ((helper
                (merge-pathnames "libexec/cl-exec-sandbox-process-group"
                                 release-root)))
          (delete-file helper)
          (multiple-value-bind (output error-output status)
              (release-script-tests--run
               (list (namestring launcher) "--autolith-release-probe")
               :environment         environment
               :ignore-error-status t)
            (declare (ignore output))
            (test-assert
             (and (not (eql status 0))
                  (search "the private process-group helper is missing."
                          error-output))
             (format nil
                     "the ~A release launcher requires its packaged process-group helper"
                     os)))
          (test-write-text helper "")
          (release-script-tests--chmod "755" helper)))))
  nil)

(-> release-script-tests--installer-bsd (pathname pathname) null)
(defun release-script-tests--installer-bsd (source-root root)
  "Exercise FreeBSD, NetBSD, and OpenBSD amd64 installer publication."
  (let* ((tag          (format nil "v~A" *release-script-tests-version*))
         (release-root (merge-pathnames "bsd-release/" root))
         (installer    (merge-pathnames "script/install" source-root)))
    (release-script-tests--make-release source-root release-root)
    (dolist (spec '(("FreeBSD" "amd64" "x86_64-freebsd")
                    ("NetBSD" "amd64" "x86_64-netbsd")
                    ("OpenBSD" "amd64" "x86_64-openbsd")))
      (destructuring-bind (os architecture platform) spec
        (let* ((release-name (format nil "autolith-~A-~A" tag platform))
               (fixture-root
                 (merge-pathnames (format nil "fixture-~A/" platform) root))
               (fixture-source
                 (merge-pathnames (format nil "fixture-~A-source/" platform)
                                  root))
               (fixture-bin
                 (merge-pathnames (format nil "fixture-~A-bin/" platform) root))
               (fixture-release
                 (merge-pathnames (format nil "~A/" release-name)
                                  fixture-source))
               (archive
                 (merge-pathnames (format nil "~A.tar.gz" release-name)
                                  fixture-root))
               (checksum
                 (merge-pathnames (format nil "~A.tar.gz.sha256" release-name)
                                  fixture-root))
               (install-root
                 (merge-pathnames (format nil "~A-installation/" platform)
                                  root))
               (bin-directory
                 (merge-pathnames (format nil "~A-bin/" platform) root))
               (curl         (merge-pathnames "curl" fixture-bin)))
          (uiop:ensure-all-directories-exist
           (list fixture-root fixture-source fixture-bin fixture-release))
          (release-script-tests--write-uname fixture-bin os architecture)
          (release-script-tests--run
           (list "cp" "-a" (format nil "~A." (namestring release-root))
                 (namestring fixture-release))
           :output nil)
          (release-script-tests--chmod "a-w" fixture-release)
          (release-script-tests--run
           (list "tar" "-czf" (namestring archive)
                 "-C" (namestring fixture-source) release-name)
           :output nil)
          (release-script-tests--write-checksum archive checksum)
          (test-write-text
           curl (release-script-tests--fixture-curl))
          (release-script-tests--chmod "755" curl)
          (release-script-tests--run
           (list (namestring installer) "--version" tag)
           :environment
           (list
            (format nil "PATH=~A:~A"
                    (string-right-trim "/" (namestring fixture-bin))
                    (or (uiop:getenv "PATH") ""))
            (format nil "AUTOLITH_TEST_RELEASE_FIXTURE=~A"
                    (namestring fixture-root))
            "AUTOLITH_RELEASE_BASE_URL=https://example.invalid"
            (format nil "AUTOLITH_INSTALL_ROOT=~A"
                    (string-right-trim "/" (namestring install-root)))
            (format nil "AUTOLITH_BIN_DIR=~A"
                    (string-right-trim "/" (namestring bin-directory))))
           :output nil)
          (test-assert
           (probe-file
             (merge-pathnames
              (format nil "releases/~A-~A/bin/autolith" tag platform)
              install-root))
           (format nil "the ~A installer publishes the requested release" os))
          (test-assert
           (string= (release-script-tests--readlink
                     (merge-pathnames "current" install-root))
                    (format nil "releases/~A-~A" tag platform))
           (format nil "the ~A installer selects the requested version" os))))))
  nil)

(-> release-script-tests--portable-copy (pathname) null)
(defun release-script-tests--portable-copy (root)
  "Exercise recursive copy that preserves symbolic links."
  (let* ((source           (merge-pathnames "copy-source" root))
         (target           (merge-pathnames "copy-target" root))
         (source-directory (uiop:ensure-directory-pathname source))
         (target-directory (uiop:ensure-directory-pathname target))
         (file             (merge-pathnames "file.txt" source-directory))
         (link             (merge-pathnames "link.txt" source-directory)))
    (test-write-text file "payload")
    (sb-posix:symlink "file.txt" (namestring link))
    (release-archive--copy source target)
    (test-assert
     (probe-file (merge-pathnames "file.txt" target-directory))
     "portable copy preserves regular files")
    (test-assert
     (string= (sb-posix:readlink
               (namestring (merge-pathnames "link.txt" target-directory)))
              "file.txt")
     "portable copy preserves symbolic links without dereferencing them"))
  nil)

(-> release-script-tests--checksum-format (pathname) null)
(defun release-script-tests--checksum-format (root)
  "Exercise GNU-format SHA-256 checksum publication."
  (let* ((file     (merge-pathnames "payload.bin" root))
         (checksum (merge-pathnames "payload.bin.sha256" root)))
    (test-write-text file "autolith")
    (release-archive--checksum-file file checksum)
    (let* ((line   (string-trim '(#\Newline #\Return)
                                (uiop:read-file-string checksum)))
           (digest (first (uiop:split-string line :separator '(#\Space))))
           (name   (first (last (uiop:split-string line :separator '(#\Space))))))
      (test-assert (= (length digest) 64)
                   "checksum digest is SHA-256")
      (test-assert (string= name "payload.bin")
                   "checksum names the archived file")
      (test-assert (search "  " line)
                   "checksum uses GNU two-space format")
      (test-assert (string= digest (release-archive--sha256-digest file))
                   "checksum matches the computed digest")))
  nil)

(-> release-script-tests--runtime-bootstrap (pathname pathname) null)
(defun release-script-tests--runtime-bootstrap (source-root root)
  "Exercise pinned and host runtime bootstrap selection and validation."
  (let* ((fixture      (merge-pathnames "runtime-bootstrap/" root))
         (bin          (merge-pathnames "bin/" fixture))
         (installation (merge-pathnames "installation/" fixture))
         (log          (merge-pathnames "bootstrap.log" fixture))
         (curl-log     (merge-pathnames "curl.log" fixture))
         (sbcl         (merge-pathnames "sbcl" bin))
         (curl         (merge-pathnames "curl" bin))
         (ldd          (merge-pathnames "ldd" bin))
         (bash         (release-archive--command-pathname "bash"))
         (script       (merge-pathnames "script/build-release-runtime" source-root))
         (path         (format nil "~A:~A"
                               (string-right-trim "/" (namestring bin))
                               (uiop:getenv "PATH"))))
    (uiop:ensure-all-directories-exist (list bin installation))
    (release-script-tests--write-uname bin "FreeBSD" "amd64")
    (test-write-text
     sbcl
     (format nil "#!/bin/sh~%case \" $* \" in~%  *lisp-implementation-version*) printf '%s' \"${AUTOLITH_TEST_SBCL_VERSION:-2.6.6}\"; exit 0 ;;~%esac~%printf '%s\\n' \"$*\" > \"${AUTOLITH_TEST_BOOTSTRAP_LOG:?}\"~%exit 0~%"))
    (test-write-text
     curl
     (format nil "#!/bin/sh~%printf 'curl invoked\\n' > \"${AUTOLITH_TEST_CURL_LOG:?}\"~%exit 1~%"))
    (test-write-text
     ldd
     "#!/bin/sh
case ${AUTOLITH_TEST_LIBC:-glibc} in
  musl) printf 'musl libc\\n' ;;
  glibc) printf 'libc.so.6\\n' ;;
  *) printf 'unknown libc\\n'; exit 1 ;;
esac
")
    (dolist (pathname (list sbcl curl ldd))
      (release-script-tests--chmod "755" pathname))
    (labels ((environment (&rest extra)
               (append
                (list (format nil "PATH=~A" path)
                      (format nil "AUTOLITH_SBCL=~A" (namestring sbcl))
                      (format nil "AUTOLITH_TEST_BOOTSTRAP_LOG=~A"
                              (namestring log))
                      (format nil "AUTOLITH_TEST_CURL_LOG=~A"
                              (namestring curl-log)))
                extra))

             (run-bootstrap (&rest extra)
               (release-script-tests--run
                (list (namestring bash) (namestring script)
                      (namestring installation))
                :environment         (apply #'environment extra)
                :ignore-error-status t)))
      (multiple-value-bind (output error-output status)
          (run-bootstrap)
        (declare (ignore error-output))
        (test-assert (zerop status)
                     "BSD runtime bootstrap uses the host SBCL")
        (test-assert
         (search "Using host SBCL 2.6.6 as the FreeBSD bootstrap compiler."
                 output)
         "BSD runtime bootstrap reports the validated host compiler")
        (test-assert (not (probe-file curl-log))
                     "BSD runtime bootstrap does not download an official binary")
        (test-assert
         (and (probe-file log)
              (search "build-release-runtime.lisp" (uiop:read-file-string log)))
         "BSD runtime bootstrap invokes the runtime builder"))
      (when (probe-file log)
        (delete-file log))
      (multiple-value-bind (output error-output status)
          (run-bootstrap "AUTOLITH_TEST_SBCL_VERSION=2.6.5-85913ede1")
        (declare (ignore error-output))
        (test-assert
         (and (zerop status)
              (search "Using host SBCL 2.6.5-85913ede1 as the FreeBSD bootstrap compiler."
                      output)
              (not (probe-file curl-log))
              (probe-file log))
         "host runtime bootstrap accepts a release with a vendor suffix"))
      (when (probe-file log)
        (delete-file log))
      (multiple-value-bind (output error-output status)
          (run-bootstrap "AUTOLITH_TEST_SBCL_VERSION=1.9.9-foo")
        (let ((diagnostic (concatenate 'string (or output "")
                                       (or error-output ""))))
          (test-assert
           (and (not (zerop status))
                (search "needs host SBCL 2.0.0 or newer" diagnostic)
                (not (probe-file log)))
           "host runtime bootstrap rejects an unsupported compiler")))
      (release-script-tests--write-uname bin "Linux" "x86_64")
      (multiple-value-bind (output error-output status)
          (run-bootstrap)
        (declare (ignore error-output))
        (test-assert
         (and (zerop status)
              (search "Using host SBCL 2.6.6 as the Linux bootstrap compiler."
                      output)
              (not (probe-file curl-log))
              (probe-file log))
         "Linux x86-64 runtime bootstrap uses a validated host compiler"))
      (multiple-value-bind (output error-output status)
          (run-bootstrap "AUTOLITH_LIBC=musl")
        (let ((diagnostic (concatenate 'string (or output "")
                                       (or error-output ""))))
          (test-assert
           (and (not (zerop status))
                (search "expected musl but detected glibc" diagnostic))
           "runtime bootstrap rejects a mismatched libc override")))
      (multiple-value-bind (output error-output status)
          (run-bootstrap "AUTOLITH_TEST_LIBC=unknown")
        (let ((diagnostic (concatenate 'string (or output "")
                                       (or error-output ""))))
          (test-assert
           (and (not (zerop status))
                (search "could not identify the Linux C library" diagnostic))
           "runtime bootstrap rejects unrecognized libc output")))
      (when (probe-file curl-log)
        (delete-file curl-log))
      (multiple-value-bind (output error-output status)
          (run-bootstrap "AUTOLITH_LIBC=musl" "AUTOLITH_TEST_LIBC=musl")
        (declare (ignore error-output))
        (test-assert
         (and (zerop status)
              (search "Using host SBCL 2.6.6 as the Linux bootstrap compiler."
                      output)
              (not (probe-file curl-log)))
         "Linux musl runtime bootstrap uses a validated host compiler"))
      (release-script-tests--write-uname bin "Darwin" "x86_64")
      (multiple-value-bind (output error-output status)
          (run-bootstrap)
        (declare (ignore error-output))
        (test-assert
         (and (zerop status)
              (search "Using host SBCL 2.6.6 as the Darwin bootstrap compiler."
                      output)
              (not (probe-file curl-log))
              (probe-file log))
         "Darwin x86-64 runtime bootstrap uses a validated host compiler"))
      (release-script-tests--write-uname bin "SunOS" "amd64")
      (multiple-value-bind (output error-output status)
          (run-bootstrap)
        (let ((diagnostic (concatenate 'string (or output "")
                                       (or error-output ""))))
          (test-assert
           (and (not (zerop status))
                (search "currently supports Linux x86-64, Linux aarch64, macOS x86-64, macOS arm64, FreeBSD x86-64, NetBSD x86-64, and OpenBSD x86-64"
                        diagnostic))
           "runtime bootstrap rejects unsupported platforms")))
      (release-script-tests--write-uname bin "OpenBSD" "amd64")
      (multiple-value-bind (output error-output status)
          (release-script-tests--run
           (list (namestring bash) (namestring script)
                 (namestring installation))
           :environment
           (list (format nil "PATH=~A" path)
                 "AUTOLITH_SBCL=/no/such/sbcl")
           :ignore-error-status t)
        (let ((diagnostic (concatenate 'string (or output "")
                                       (or error-output ""))))
          (test-assert
           (and (not (zerop status))
                (search "needs a host SBCL on OpenBSD" diagnostic))
           "BSD runtime bootstrap requires a host SBCL"))))
    nil))

(-> release-script-tests--archive-helpers (pathname) null)
(defun release-script-tests--archive-helpers (root)
  "Exercise SHA-256 and GNU tar release helpers."
  (test-assert (not (release-archive--gnu-tar-required-p "Linux"))
               "Linux may use system tar for reproducible archives")
  (dolist (os '("Darwin" "FreeBSD" "NetBSD" "OpenBSD"))
    (test-assert (release-archive--gnu-tar-required-p os)
                 (format nil "~A requires GNU tar for reproducible archives" os)))
  (let ((record (merge-pathnames "release-record" root)))
    (release-archive--write-record
     record
     :version  "0.11.0"
     :tag      "v0.11.0"
     :commit   *release-script-tests-commit*
     :platform "aarch64-linux-musl")
    (test-assert
     (search "platform=aarch64-linux-musl"
             (uiop:read-file-string record))
     "release records preserve the exact archive platform"))
  (let ((missing (merge-pathnames "no-sandbox/" root)))
    (test-assert (null (release-archive--sandbox-helper missing))
                 "sandbox helper lookup is silent for an unrelated source root")
    (let* ((source-directory (symbol-function 'asdf:system-source-directory))
           (source-root      (asdf:system-source-directory :autolith))
           (library-root     (merge-pathnames "sandbox-library/" root))
           (helper           (merge-pathnames "build/cl-exec-sandbox-helper" library-root))
           (process-group    (merge-pathnames "build/cl-exec-sandbox-process-group" library-root)))
      (test-write-text helper "fixture helper")
      (test-write-text process-group "fixture process-group helper")
      (test-call-with-function-replacements
       (list
        (list 'asdf:system-source-directory
              (lambda (system)
                (if (eq system ':cl-exec-sandbox)
                    library-root
                    (funcall source-directory system)))))
       (lambda ()
         (test-assert
          (equal
           (platform-truename *platform* (release-archive--sandbox-helper source-root))
           (platform-truename *platform* helper))
          "sandbox helper lookup uses the locked ASDF dependency")
         (test-assert
          (equal
           (platform-truename *platform* (release-archive--process-group-helper source-root))
           (platform-truename *platform* process-group))
          "process-group helper lookup uses the locked ASDF dependency"))))
    (test-assert (null (release-archive--process-group-helper missing))
                 "process-group helper lookup is silent for an unrelated source root")
    (with-test-environment
        (("AUTOLITH_RELEASE_PROCESS_GROUP_HELPER"
          (namestring (merge-pathnames "release-record" root))))
      (test-assert
       (equal (platform-truename *platform* (release-archive--process-group-helper missing))
              (platform-truename *platform* (merge-pathnames "release-record" root)))
       "process-group helper lookup honours its environment override")))
  (let* ((bin    (merge-pathnames "sha256-only/" root))
         (empty  (merge-pathnames "no-digest/" root))
         (sha256 (merge-pathnames "sha256" bin))
         (saved  (or (uiop:getenv "PATH") "")))
    (uiop:ensure-all-directories-exist (list bin empty))
    (test-write-text sha256 "#!/bin/sh\nexit 0\n")
    (release-script-tests--chmod "755" sha256)
    (unwind-protect
         (progn
           (platform-setenv "PATH" (string-right-trim "/" (namestring bin)))
           (test-assert (string= (release-archive--sha256-command) "sha256")
                        "sha256 helper accepts sha256")
           (platform-setenv "PATH" (string-right-trim "/" (namestring empty)))
           (test-assert
            (handler-case
                (progn
                  (release-archive--sha256-command)
                  nil)
              (release-archive-error (condition)
                (and (eq (release-archive-error-stage condition) ':prerequisites)
                     (search "sha256sum, shasum, or sha256 is required."
                             (release-archive-error-cause condition)))))
            "sha256 helper names every accepted digest command"))
        (platform-setenv "PATH" saved)))
  (test-assert
   (equal *release-archive-extra-command-directories*
          '("/usr/local/bin" "/usr/pkg/bin" "/opt/local/bin" "/bin" "/usr/bin"))
   "gnu tar extra directories include BSD prefixes")
  (let* ((bin    (merge-pathnames "gnu-tar/" root))
         (extra  (merge-pathnames "gnu-tar-extra/" root))
         (empty  (merge-pathnames "gnu-tar-empty/" root))
         (gtar   (merge-pathnames "gtar" bin))
         (gnutar (merge-pathnames "gnutar" extra))
         (saved  (or (uiop:getenv "PATH") "")))
    (uiop:ensure-all-directories-exist (list bin extra empty))
    (test-write-text gtar "#!/bin/sh\nexit 0\n")
    (test-write-text gnutar "#!/bin/sh\nexit 0\n")
    (release-script-tests--chmod "755" gtar)
    (release-script-tests--chmod "755" gnutar)
    (unwind-protect
         (progn
           (platform-setenv "PATH" (string-right-trim "/" (namestring bin)))
           (test-assert
            (equal (namestring (truename (release-archive--gnu-tar-command)))
                   (namestring (truename gtar)))
            "gnu tar lookup finds gtar on PATH")
           (platform-setenv "PATH" (string-right-trim "/" (namestring empty)))
           (let ((*release-archive-extra-command-directories*
                   (list (string-right-trim "/" (namestring extra)))))
             (test-assert
              (equal (namestring (truename (release-archive--gnu-tar-command)))
                     (namestring (truename gnutar)))
              "gnu tar lookup finds gnutar outside PATH"))
           (let ((*release-archive-extra-command-directories* '()))
             (test-assert (null (release-archive--gnu-tar-command))
                          "gnu tar lookup is silent when gtar is absent"))
           (platform-setenv "PATH" (string-right-trim "/" (namestring bin)))
           (let ((command
                   (release-archive--tar-command
                    (merge-pathnames "release.tar" root)
                    :working-dir  root
                    :release-name "autolith-v0.0.0-x86_64-openbsd"
                    :commit-time  "0")))
             (test-assert (and (stringp (first command))
                               (plusp (length (first command))))
                          "tar command starts with a command pathname")
             (when (release-archive--gnu-tar-required-p (software-type))
               (test-assert
                (string= (namestring (platform-truename
                                      *platform*
                                      (platform-pathname (first command))))
                         (namestring (platform-truename *platform* gtar)))
                "tar command uses the discovered GNU tar pathname"))))
        (platform-setenv "PATH" saved)))
  nil)

(-> release-script-tests--linux-release-validator (pathname pathname) null)
(defun release-script-tests--linux-release-validator (source-root root)
  "Exercise fail-closed Linux release artifact validation boundaries."
  (let* ((validator
           (merge-pathnames "script/validate-linux-release-artifact" source-root))
         (fixture-root
           (uiop:ensure-directory-pathname
            (merge-pathnames "linux-release-validator/" root)))
         (release-name    "autolith-v0.11.0-x86_64-linux")
         (release-root
           (merge-pathnames (format nil "~A/" release-name) fixture-root))
         (release-record  (merge-pathnames "RELEASE" release-root))
         (runtime         (merge-pathnames "runtime/bin/sbcl" release-root))
         (fixture-bin     (merge-pathnames "fixture-bin/" fixture-root))
         (file-command    (merge-pathnames "file" fixture-bin))
         (readelf-command (merge-pathnames "readelf" fixture-bin))
         (environment
           (list
            (format nil "PATH=~A:~A"
                    (string-right-trim "/" (namestring fixture-bin))
                    (or (uiop:getenv "PATH") "")))))
    (loop for source in '("bin/autolith-release" "bin/autolith-release" "bin/autolithd")
          for relative in '("bin/autolith" "bin/autolithd" "libexec/autolith/bin/autolithd")
          for launcher = (merge-pathnames relative release-root)
          do (ensure-directories-exist launcher)
             (uiop:copy-file (merge-pathnames source source-root) launcher)
             (release-script-tests--chmod "755" launcher))
    (test-write-text
     runtime
     "#!/bin/sh
set -eu
script=
while [ \"$#\" -gt 0 ]; do
  if [ \"$1\" = --script ]; then
    shift
    script=$1
    shift
    break
  fi
  shift
done
case \"$script\" in
  */validate-static-release.lisp)
    [ \"$#\" -eq 1 ]
    [ \"$AUTOLITH_FFF_LIBRARY\" = \"$0\" ]
    [ \"$COLORLISP_NATIVE_LIBRARY\" = \"$0\" ]
    printf 'Static native smoke test passed.\\n' ;;
  */release-smoke.lisp)
    [ \"$#\" -eq 2 ]
    [ -x \"$1\" ]
    [ ! -e \"${0%/*}/release-smoke-fails\" ] ;;
  '') printf '%s' \"${AUTOLITH_TEST_RUNTIME_VERSION:-2.6.6}\" ;;
  *) exit 1 ;;
esac
")
    (test-write-text
     file-command
     "#!/bin/sh
for path do :; done
case \"$path\" in
  */bin/aui) printf '%s\\n' 'POSIX shell script, ASCII text executable' ;;
  */libexec/aui/aui) printf '%s\\n' \"${AUTOLITH_TEST_AUI_FILE_DESCRIPTION:-ELF 64-bit LSB pie executable, x86-64}\" ;;
  */lib/aui/libcolorlisp-tree-sitter.so) printf '%s\\n' 'ELF 64-bit LSB shared object, x86-64' ;;
  *) printf '%s\\n' \"${AUTOLITH_TEST_FILE_DESCRIPTION:-ELF 64-bit LSB pie executable, x86-64}\" ;;
esac
")
    (test-write-text
     readelf-command
     "#!/bin/sh
case $2 in
  */libexec/aui/aui|*/lib/aui/*)
    case $1:$2 in
      -h:*) printf '  Machine: %s\\n' \"${AUTOLITH_TEST_AUI_MACHINE:-Advanced Micro Devices X86-64}\" ;;
      -l:*/libexec/aui/aui) printf '  INTERP\\n      [Requesting program interpreter: %s]\\n' \"${AUTOLITH_TEST_AUI_INTERPRETER:-/lib/ld-musl-x86_64.so.1}\" ;;
      -d:*/libexec/aui/aui) printf '  (NEEDED) Shared library: [%s]\\n' liblightfast.so libc.musl-x86_64.so.1 ;;
    esac
    exit 0 ;;
esac
case $1 in
  -h) printf '  Machine: %s\\n' \"${AUTOLITH_TEST_MACHINE:-Advanced Micro Devices X86-64}\" ;;
  -l) [ \"${AUTOLITH_TEST_STATIC_HEADERS:-0}\" = 1 ] || printf '  INTERP\\n      [Requesting program interpreter: %s]\\n' \"${AUTOLITH_TEST_INTERPRETER:-/lib64/ld-linux-x86-64.so.2}\" ;;
  -d) [ -z \"${AUTOLITH_TEST_NEEDED:-}\" ] || printf '  0x0000000000000001 (NEEDED) Shared library: [%s]\\n' \"$AUTOLITH_TEST_NEEDED\" ;;
esac
")
    (dolist (pathname (list runtime file-command readelf-command))
      (release-script-tests--chmod "755" pathname))
    (labels ((archive-path (case-name &optional (name release-name))
               (merge-pathnames
                (format nil "~A/~A.tar.gz" case-name name)
                fixture-root))

             (make-archive (case-name &key extra-top-level
                                           (name release-name))
               (let ((archive (archive-path case-name name)))
                 (ensure-directories-exist archive)
                 (release-script-tests--run
                  (append (list "tar" "-czf" (namestring archive)
                                "-C" (namestring fixture-root) name)
                          (when extra-top-level
                            (list extra-top-level)))
                  :output nil)
                 archive))

             (validate (archive &key extra-environment)
               (release-script-tests--run
                (list (namestring validator) (namestring archive)
                      "x86_64-linux" "x86_64"
                      "/lib64/ld-linux-x86-64.so.2")
                :environment         (append extra-environment environment)
                :ignore-error-status t))

             (validate-static (archive &key extra-environment
                                            (platform "x86_64-linux"))
               (release-script-tests--run
                (list (namestring validator) (namestring archive)
                      platform "x86_64" "static")
                :environment         (append extra-environment environment)
                :ignore-error-status t))

             (assert-failure (archive description &key extra-environment)
               (multiple-value-bind (output error-output status)
                   (validate archive :extra-environment extra-environment)
                 (declare (ignore output error-output))
                 (test-assert (not (zerop status)) description))))
      (let ((missing (archive-path "missing"))
            (unsupported
              (test-write-text
               (archive-path "unsupported") "")))
        (assert-failure
         missing "Linux artifact validation rejects a missing archive")
        (multiple-value-bind (output error-output status)
            (release-script-tests--run
             (list (namestring validator) (namestring unsupported)
                   "sparc64-linux" "sparc64" "/lib/ld-linux.so.2")
             :ignore-error-status t)
          (declare (ignore output error-output))
          (test-assert (not (zerop status))
                       "Linux artifact validation rejects an unsupported architecture")))
      (release-script-tests--record
       release-record "v0.11.0" :platform "x86_64-linux")
      (let ((valid (make-archive "valid")))
        (multiple-value-bind (output error-output status)
            (validate valid)
          (declare (ignore output error-output))
          (test-assert (zerop status)
                       "Linux artifact validation accepts a matching archive"))
        (assert-failure
         valid "Linux artifact validation rejects a mismatched ELF machine"
         :extra-environment '("AUTOLITH_TEST_MACHINE=SPARC V9"))
        (assert-failure
         valid "Linux artifact validation rejects a mismatched interpreter"
         :extra-environment '("AUTOLITH_TEST_INTERPRETER=/wrong/loader"))
        (assert-failure
         valid "Linux artifact validation rejects a malformed runtime version"
         :extra-environment '("AUTOLITH_TEST_RUNTIME_VERSION=2.6"))
        (let ((failure-marker
                (test-write-text
                 (merge-pathnames "release-smoke-fails" (uiop:pathname-directory-pathname runtime))
                 "")))
          (unwind-protect
               (assert-failure
                (make-archive "failed-release-smoke")
                "Linux artifact validation rejects a failed release smoke check")
            (delete-file failure-marker))))
      (test-write-text
       (merge-pathnames "rogue" fixture-root) "outside release root")
      (assert-failure
       (make-archive "extra-top-level" :extra-top-level "rogue")
       "Linux artifact validation rejects extra top-level members")
      (release-script-tests--record
       release-record "v0.11.0" :platform "x86_64-linux")
      (with-open-file (stream release-record
                              :direction ':output
                              :if-exists ':append)
        (write-line "platform=aarch64-linux" stream))
      (assert-failure
       (make-archive "duplicate-platform")
       "Linux artifact validation rejects duplicate platform fields")
      (release-script-tests--record
       release-record "v0.11.0" :platform "aarch64-linux")
      (assert-failure
       (make-archive "mismatched-platform")
       "Linux artifact validation rejects mismatched platform metadata")
      (release-script-tests--record
       release-record "v0.11.0" :platform "x86_64-linux-musl")
      (multiple-value-bind (output error-output status)
          (validate-static
           (make-archive "mismatched-static-root")
           :platform "x86_64-linux-musl"
           :extra-environment
           '("AUTOLITH_TEST_FILE_DESCRIPTION=ELF 64-bit LSB executable, x86-64, statically linked"
             "AUTOLITH_TEST_STATIC_HEADERS=1"))
        (declare (ignore output error-output))
        (test-assert (not (zerop status))
                     "static validation rejects a mismatched archive root"))
      (release-script-tests--record
       release-record "v0.11.0" :platform "x86_64-linux")
      (let* ((musl-name   "autolith-v0.11.0-x86_64-linux-musl")
             (musl-root
               (merge-pathnames (format nil "~A/" musl-name) fixture-root))
             (musl-record (merge-pathnames "RELEASE" musl-root)))
        (release-script-tests--run
         (list "cp" "-RPp" (namestring release-root) (namestring musl-root))
         :output nil)
        (release-script-tests--record
         musl-record "v0.11.0" :platform "x86_64-linux-musl")
        (let ((static (make-archive "static" :name musl-name)))
          (multiple-value-bind (output error-output status)
              (validate-static
               static
               :platform "x86_64-linux-musl"
               :extra-environment
               '("AUTOLITH_TEST_FILE_DESCRIPTION=ELF 64-bit LSB executable, x86-64, statically linked"
                 "AUTOLITH_TEST_STATIC_HEADERS=1"))
            (declare (ignore error-output))
            (test-assert (zerop status)
                         "Linux artifact validation accepts a static musl archive")
            (test-assert (search "Static native smoke test passed." output)
                         "static Linux validation exercises the native smoke test"))
          (multiple-value-bind (output error-output status)
              (validate-static
               static
               :platform "x86_64-linux-musl"
               :extra-environment
               '("AUTOLITH_TEST_FILE_DESCRIPTION=ELF 64-bit LSB executable, x86-64, statically linked"
                 "AUTOLITH_TEST_STATIC_HEADERS=1"
                 "AUTOLITH_TEST_NEEDED=libc.so"))
            (declare (ignore output error-output))
            (test-assert (not (zerop status))
                         "static Linux validation rejects dynamic dependencies")))
        (let ((launcher  (merge-pathnames "bin/aui" musl-root))
              (image     (merge-pathnames "libexec/aui/aui" musl-root))
              (library   (merge-pathnames "lib/aui/liblightfast.so" musl-root))
              (colorlisp (merge-pathnames "lib/aui/libcolorlisp-tree-sitter.so" musl-root))
              (manifest  (merge-pathnames "share/aui/manifest" musl-root))
              (native    (merge-pathnames "share/aui/native-manifest" musl-root)))
          (dolist (file (list launcher image library))
            (test-write-text file "ELF fixture")
            (release-script-tests--chmod "755" file))
          (test-write-text manifest (format nil "bin/aui~%libexec/aui/aui~%lib/aui/liblightfast.so~%"))
          (test-write-text native (format nil "format=1~%lib/aui/libcolorlisp-tree-sitter.so~%"))
          (labels ((check-aui (name expected &key (static-headers "1") extra-environment)
                     (multiple-value-bind (output error-output status)
                         (validate-static
                          (make-archive name :name musl-name)
                          :platform          "x86_64-linux-musl"
                          :extra-environment
                          (list* (format nil "AUTOLITH_TEST_STATIC_HEADERS=~A" static-headers)
                                 "AUTOLITH_TEST_FILE_DESCRIPTION=ELF 64-bit LSB executable, x86-64, statically linked"
                                 extra-environment))
                       (declare (ignore output))
                       (test-assert (eql expected (zerop status))
                                    (format nil "Musl validation case ~A: ~A" name error-output)))))
            (check-aui "missing-dlopen-aui-library" nil)
            (test-write-text colorlisp "ELF fixture")
            (check-aui "static-server-dynamic-aui" t)
            (check-aui "non-elf-aui-image" nil
                       :extra-environment '("AUTOLITH_TEST_AUI_FILE_DESCRIPTION=POSIX shell script, ASCII text executable"))
            (check-aui "dynamic-server-dynamic-aui" nil :static-headers "0")
            (check-aui "foreign-aui-machine" nil :extra-environment '("AUTOLITH_TEST_AUI_MACHINE=AArch64"))
            (check-aui "foreign-aui-loader" nil :extra-environment '("AUTOLITH_TEST_AUI_INTERPRETER=/lib/ld-musl-aarch64.so.1"))
            (delete-file native)
            (check-aui "missing-aui-manifest" nil)
            (test-write-text native (format nil "format=1~%lib/aui/libcolorlisp-tree-sitter.so~%"))
            (delete-file library)
            (check-aui "missing-private-aui-library" nil)
            (release-script-tests--run (list "ln" "-s" "../../libexec/aui/aui" (namestring library))
                                       :output nil)
            (check-aui "symlinked-private-aui-library" nil)
            (delete-file library))
          (dolist (file (list launcher image colorlisp manifest native))
            (delete-file file))
          (dolist (directory '("libexec/aui/" "lib/aui/" "share/aui/"))
            (release-script-tests--run (list "rmdir" (namestring (merge-pathnames directory musl-root)))
                                       :output nil)))
        (release-script-tests--run
         (list "ln" "-s" "/bin/sh"
               (namestring (merge-pathnames "escaped-runtime" musl-root)))
         :output nil)
        (multiple-value-bind (output error-output status)
            (validate-static
             (make-archive "static-escaping-link" :name musl-name)
             :platform "x86_64-linux-musl"
             :extra-environment
             '("AUTOLITH_TEST_FILE_DESCRIPTION=ELF 64-bit LSB executable, x86-64, statically linked"
               "AUTOLITH_TEST_STATIC_HEADERS=1"))
          (declare (ignore output error-output))
          (test-assert (not (zerop status))
                       "static validation rejects escaping symbolic links")))
     nil)))

(-> release-script-tests--directory-name-agreement (pathname) null)
(defun release-script-tests--directory-name-agreement (source-root)
  "Check that the shell launchers and the runtime accept the same AUTOLITH_DIRECTORY_NAME values."
  (let ((helper (namestring (merge-pathnames "script/launcher-cli.sh" source-root))))
    (dolist (name (list "" "iilith" "Agent-2.next_1" "." ".." ".hidden" "-flag" "a/b"
                        "a b" "star*" (format nil "caf~C" (code-char 233))))
      (let ((runtime-name
              (with-test-environment (("AUTOLITH_DIRECTORY_NAME" name))
                (handler-case
                    (platform-application-directory-name)
                  (platform-error ()
                    nil)))))
        (multiple-value-bind (output error-output status)
            (release-script-tests--run
             (list "bash" "-c" "source \"$1\"; autolith_directory_name" "launcher-test" helper)
             :environment         (list (format nil "AUTOLITH_DIRECTORY_NAME=~A" name))
             :ignore-error-status t)
          (test-assert
           (if runtime-name
               (and (zerop status)
                    (string= output (format nil "~A~%" runtime-name)))
               (and (not (zerop status))
                    (search "is not a portable directory name" error-output)))
           (format nil "directory name ~S has the same validation result in the launcher and the runtime: ~A ~A"
                   name output error-output)))))
    nil))

(-> release-script-tests--launcher-preflight (pathname) null)
(defun release-script-tests--launcher-preflight (source-root)
  "Check shared launcher argument handling against the live Clingon catalog."
  (let ((helper (namestring (merge-pathnames "script/launcher-cli.sh" source-root))))
    (labels ((run-preflight (arguments &optional (kind "source"))
               (release-script-tests--run
                (append
                 (list "bash" "-c"
                       "set -eu; source \"$1\"; shift; autolith_launcher_parse \"$@\"; printf '%s\\n' \"$recovery_requested\" \"$from_source_requested\" \"$update_requested\"; if [ \"${#remaining_arguments[@]}\" -gt 0 ]; then printf '%s\\n' \"${remaining_arguments[@]}\"; fi"
                       "launcher-test" helper kind)
                 arguments)
                :ignore-error-status t))

             (check-forwarding (arguments &key recovery-p from-source-p forwarded)
               (multiple-value-bind (output error-output status)
                   (run-preflight arguments)
                 (test-assert
                  (and (zerop status)
                       (string= output
                                (format nil "~A~%~A~%false~%~{~A~%~}"
                                        (if recovery-p "true" "false")
                                        (if from-source-p "true" "false")
                                        forwarded)))
                  (format nil "launcher forwards ~S without consuming values: ~A ~A"
                          arguments output error-output))))

             (check-command (command)
               (dolist (option (clingon:command-options command))
                 (when (clingon:option-parameter option)
                   (dolist (name (remove nil
                                        (list
                                         (when (clingon:option-long-name option)
                                           (format nil "--~A"
                                                   (clingon:option-long-name option)))
                                         (when (clingon:option-short-name option)
                                           (format nil "-~A"
                                                   (clingon:option-short-name option))))))
                     (dolist (value '("--recovery" "--from-source" "update" "uninstall" "--"))
                       (let ((arguments (list name value)))
                         (check-forwarding arguments :forwarded arguments))))))
               (dolist (child (clingon:command-sub-commands command))
                 (check-command child))))
      (check-command (main--top-level-command))
      (check-forwarding nil)
      (dolist (arguments '(("--" "--recovery" "--from-source")
                           ("resume" "update")
                           ("resume" "uninstall")
                           ("--" "uninstall")
                           ("--model=--recovery" "resume" "two words")
                           ("--" "update")))
        (check-forwarding arguments :forwarded arguments))
      (check-forwarding '("--immutable" "--from-source" "resume" "saved")
                        :from-source-p t :forwarded '("--immutable" "resume" "saved"))
      (check-forwarding '("--pristine" "resume" "saved")
                        :from-source-p t
                        :forwarded     '("--pristine" "resume" "saved"))
      (check-forwarding '("resume" "saved" "--from-source")
                        :from-source-p t :forwarded '("resume" "saved"))
      (dolist (kind '("source" "nix"))
        (dolist (tail '(nil ("--") ("extra") ("--help" "extra")
                        ("--" "--help") ("--recovery") ("--from-source")))
          (multiple-value-bind (output error-output status)
              (run-preflight (cons "update" tail) kind)
            (test-assert
             (and (= status 64) (zerop (length output))
                  (plusp (length error-output)))
             "unmanaged updates and invalid arguments exit before startup")))
        (dolist (tail '(("--help") ("-h") ("--help" "--")))
          (multiple-value-bind (output error-output status)
              (run-preflight (cons "update" tail) kind)
            (declare (ignore error-output))
            (test-assert
             (and (zerop status) (search "Usage: autolith update" output))
             "update help exits successfully without startup")))
        (dolist (tail '(("extra") ("--yes" "extra") ("--" "--yes") ("--recovery")
                        ("--from-source") ("resume")))
          (multiple-value-bind (output error-output status)
              (run-preflight (cons "uninstall" tail) kind)
            (test-assert
             (and (= status 64) (zerop (length output))
                  (plusp (length error-output)))
             "malformed uninstall arguments exit before startup")))
        (dolist (tail '(("--help") ("-h") ("--yes" "--help") ("--help" "--")))
          (multiple-value-bind (output error-output status)
              (run-preflight (cons "uninstall" tail) kind)
            (declare (ignore error-output))
            (test-assert
             (and (zerop status) (search "Usage: autolith uninstall" output))
             "uninstall help exits successfully without startup")))
        (dolist (tail '(nil ("--yes") ("--yes" "--")))
          (multiple-value-bind (output error-output status)
              (run-preflight (cons "uninstall" tail) kind)
            (declare (ignore error-output))
            (test-assert
             (and (zerop status)
                  (string= output (format nil "false~%false~%false~%uninstall~%~{~A~%~}"
                                          tail)))
             "well-formed uninstall requests parse without acting"))))))
  nil)

(-> release-script-tests--update-dispatch () null)
(defun release-script-tests--update-dispatch ()
  "Verify update catalog discovery and safe dispatch when a launcher is bypassed."
  (let ((started-p nil))
    (test-assert
     (find "update" (clingon:command-sub-commands (main--top-level-command))
           :test #'string= :key #'command-name)
     "update is a discoverable Clingon command")
    (test-call-with-function-replacements
     (list
      (list 'uiop:quit (lambda (status &key urgent)
                         (declare (ignore urgent))
                         (throw 'update-dispatch-exit status)))
      (list 'worker-main (lambda () (setf started-p t)))
      (list 'main--start-session (lambda (&rest arguments)
                                  (declare (ignore arguments))
                                  (setf started-p t))))
     (lambda ()
       (dolist (tail '(nil ("--") ("extra") ("--unknown")
                       ("--help" "extra") ("--" "--help")
                       ("resume" "saved") ("--recovery") ("--worker")))
         (let ((*standard-output* (make-string-output-stream))
               (*error-output*    (make-string-output-stream)))
           (test-assert
            (eql 64 (catch 'update-dispatch-exit
                      (main (cons "update" tail))))
            "bypassing a launcher cannot update or start a session")))
       (dolist (tail '(("--help") ("-h") ("--help" "--")))
         (let ((*standard-output* (make-string-output-stream))
               (*error-output*    (make-string-output-stream)))
           (test-assert
            (eql 0 (catch 'update-dispatch-exit
                     (main-dispatch (cons "update" tail))))
            "direct dispatch supports update help")))))
    (test-assert
     (find "uninstall" (clingon:command-sub-commands (main--top-level-command))
           :test #'string= :key #'command-name)
     "uninstall is a discoverable Clingon command")
    (test-call-with-function-replacements
     (list
      (list 'uiop:quit (lambda (status &key urgent)
                         (declare (ignore urgent))
                         (throw 'update-dispatch-exit status)))
      (list 'worker-main (lambda () (setf started-p t)))
      (list 'main--start-session (lambda (&rest arguments)
                                  (declare (ignore arguments))
                                  (setf started-p t))))
     (lambda ()
       (dolist (tail '(nil ("--yes") ("extra") ("--unknown")))
         (let ((*standard-output* (make-string-output-stream))
               (*error-output*    (make-string-output-stream)))
           (test-assert
            (eql 64 (catch 'update-dispatch-exit
                      (main (cons "uninstall" tail))))
            "bypassing a launcher cannot uninstall or start a session")))
       (let ((*standard-output* (make-string-output-stream))
             (*error-output*    (make-string-output-stream)))
         (test-assert
          (eql 0 (catch 'update-dispatch-exit
                   (main-dispatch '("uninstall" "--help"))))
          "direct dispatch supports uninstall help"))))
    (test-assert (not started-p) "update and uninstall never fall through to a session"))
  nil)

(-> release-script-tests--models-command () null)
(defun release-script-tests--models-command ()
    "Verify the non-interactive model catalog command."
  (let* ((output (with-output-to-string (*standard-output*)
                    (main-dispatch '("models"))))
         (models (remove-if (lambda (line)
                              (zerop (length line)))
                            (uiop:split-string output :separator #(#\Newline))))
         (sorted (sort (copy-list models) #'string<)))
    (test-assert
     (equal models sorted)
     "models output is sorted")
    (test-assert
     (equal (length models)
            (length (remove-duplicates models :test #'string=)))
     "models output is deduplicated")
    (test-assert
     (member "chatgpt/gpt-5.6-luna" models :test #'string=)
     "models includes provider-qualified catalog entries without authentication")
    (test-assert
     (every (lambda (model)
              (and (plusp (length model))
                   (not (find #\Return model))))
            models)
     "models emits one plain identifier per line"))
  nil)

(-> release-script-tests--active-image-openssl (pathname pathname) null)
(defun release-script-tests--active-image-openssl (source-root root)
  "Test which OpenSSL DLL paths the builder and source launcher configure before loading Autolith."
  (let* ((fixture      (merge-pathnames "active-image-openssl/" root))
         (builder      (merge-pathnames "script/build-active.lisp" fixture))
         (launcher     (merge-pathnames "bin/autolith-active" fixture))
         (locked-setup (merge-pathnames ".qlot/setup.lisp" fixture))
         (home         (merge-pathnames "home/" fixture))
         (global-setup (merge-pathnames "quicklisp/setup.lisp" home))
         (crypto       (namestring (merge-pathnames "native libs/libcrypto-4-x64.dll" fixture)))
         (ssl          (namestring (merge-pathnames "native libs/libssl-4-x64.dll" fixture))))
    (dolist (name '("script/build-active.lisp" "script/roots.lisp"
                    "script/runtime-requirement.lisp" "bin/autolith-active"))
      (let ((target (merge-pathnames name fixture)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames name source-root) target)))
    (uiop:copy-file (merge-pathnames "sbcl-minimum.version" source-root)
                    (merge-pathnames "sbcl-minimum.version" fixture))
    (test-write-text (merge-pathnames "script/build-sandbox.lisp" fixture) "nil")
    (test-write-text
     locked-setup
     "(asdf:disable-output-translations)
(defpackage #:cffi (:use #:cl))
(defpackage #:ql (:use #:cl) (:export #:quickload))
(in-package #:ql)
(defparameter *config* (merge-pathnames \"config.lisp\" *load-truename*))
(defun quickload (system &key silent)
  (declare (ignore silent))
  (ecase system
    (:cffi
     (setf (symbol-value (intern \"*FOREIGN-LIBRARY-DIRECTORIES*\" \"CFFI\")) nil))
    (:cl+ssl/config (load *config*))))
")
    (ensure-directories-exist global-setup)
    (uiop:copy-file locked-setup global-setup)
    (test-write-text
     (merge-pathnames ".qlot/config.lisp" fixture)
     "(defpackage #:cl+ssl/config
  (:use #:cl)
  (:export #:define-libcrypto-path #:define-libssl-path))
(in-package #:cl+ssl/config)
(defvar *crypto* nil)
(defvar *ssl* nil)
(defmacro define-libcrypto-path (path)
  (check-type path string)
  `(setq *crypto* ,path))
(defmacro define-libssl-path (path)
  (check-type path string)
  `(setq *ssl* ,path))
")
    (test-write-text (merge-pathnames "autolith.asd" fixture)
                     "(asdf:defsystem #:autolith :components ((:file \"application\")))
(asdf:defsystem #:autolith/tui :depends-on (#:autolith))
(asdf:defsystem #:autolith/acp :depends-on (#:autolith))
(asdf:defsystem #:autolith/clients :depends-on (#:autolith/tui #:autolith/acp))")
    (test-write-text
     (merge-pathnames "application.lisp" fixture)
     "(defpackage #:autolith (:use #:cl) (:export #:active-image-save #:main))
(in-package #:autolith)
(let ((directories (find-symbol \"*FOREIGN-LIBRARY-DIRECTORIES*\" \"CFFI\")))
  (assert (and directories (boundp directories))))
(defparameter *openssl-paths*
  (when (find-package \"CL+SSL/CONFIG\")
    (mapcar (lambda (name) (symbol-value (find-symbol name \"CL+SSL/CONFIG\")))
            '(\"*CRYPTO*\" \"*SSL*\"))))
(defun active-image-save (source-root core &key (runtime-policy ':strict))
  (declare (ignore source-root core))
  (assert (eq runtime-policy ':strict))
  (let ((*print-pretty* nil))
    (format t \"~&openssl-paths: ~S~%\" *openssl-paths*)))
(defun main (arguments)
  (assert (equal arguments '(\"fixture-source\")))
  (active-image-save nil nil))
")
    (let ((builder-command  (list (namestring builder) "--child"
                                  (namestring (merge-pathnames "fixture.core" fixture))))
          (launcher-command (list (namestring launcher) "fixture-source")))
      (dolist (case (list (list builder-command t crypto ssl "" (list crypto ssl))
                          (list builder-command t "" "" "" nil)
                          (list builder-command nil crypto ssl "" nil)
                          (list builder-command t crypto "" "" :incomplete)
                          (list launcher-command t crypto ssl "" (list crypto ssl))
                          (list launcher-command t crypto ssl
                                (namestring (merge-pathnames "missing-setup.lisp" fixture)) nil)))
        (destructuring-bind (command windows-p selected-crypto selected-ssl project-setup expected) case
          (multiple-value-bind (output error-output status)
              (release-script-tests--run
               (append (list (sbcl-command)
                             "--noinform" "--no-sysinit" "--no-userinit" "--disable-debugger"
                             "--eval" "(require :asdf)"
                             "--eval" (format nil "(setf (symbol-function 'uiop:os-windows-p) (constantly ~S))"
                                              windows-p)
                             "--script")
                       command)
               :environment         (list "AUTOLITH_RELEASE_DEPENDENCY_SETUP="
                                          (format nil "AUTOLITH_PROJECT_SETUP=~A" project-setup)
                                          ;; Isolate the fixture system if the global setup leaves ASDF unchanged.
                                          (format nil "CL_SOURCE_REGISTRY=(:source-registry (:directory ~S) :ignore-inherited-configuration)"
                                                  (namestring fixture))
                                          (format nil "HOME=~A" (namestring home))
                                          (format nil "XDG_DATA_HOME=~A" (namestring fixture))
                                          (format nil "AUTOLITH_OPENSSL_CRYPTO_LIBRARY=~A" selected-crypto)
                                          (format nil "AUTOLITH_OPENSSL_SSL_LIBRARY=~A" selected-ssl))
               :ignore-error-status t)
            (test-assert
             (if (eq expected ':incomplete)
                 (and (not (zerop status))
                      (search (concatenate 'string "Set both AUTOLITH_OPENSSL_CRYPTO_LIBRARY "
                                           "and AUTOLITH_OPENSSL_SSL_LIBRARY")
                              error-output))
                 (and (zerop status)
                      (let ((*print-pretty* nil))
                        (search (format nil "openssl-paths: ~S" expected) output))))
             (format nil "Unexpected result from OpenSSL setup for ~S:~%~A~%~A" case output error-output)))))))
  nil)

(-> release-script-tests--dependency-snapshot (pathname pathname) null)
(defun release-script-tests--dependency-snapshot (source-root root)
  "Check snapshot reuse, invalidation, and fallback through the packaged script."
  (let* ((script (merge-pathnames "script/release-dependencies.lisp" source-root))
         (first  (merge-pathnames "dependencies/first/" root))
         (second (merge-pathnames "dependencies/second/" root))
         (cache  (merge-pathnames "dependencies/cache/" root)))
    (labels ((prepare (version)
               (string-trim '(#\Newline #\Return)
                             (uiop:run-program
                              (list "env" (format nil "XDG_CACHE_HOME=~A" (namestring cache))
                                    (sbcl-command) "--script" (namestring script) (namestring version))
                              :output ':string :error-output ':string))))
      (loop for version in (list first second)
            for preference in '(100 200)
            do (test-write-text (merge-pathnames ".qlot/setup.lisp" version) "(values)")
               (test-write-text (merge-pathnames ".qlot/dists/example/preference.txt" version)
                                (format nil "~D~%" preference))
               (test-write-text (merge-pathnames ".qlot/dists/example/software/a.lisp" version)
                                "(values 1)"))
      (let ((setup (prepare first)))
        (test-assert (and (probe-file setup) (search (namestring cache) setup)
                          (string= setup (prepare second)))
                     "a relocated dependency bundle retains the same cached source path")
        (test-write-text (merge-pathnames ".qlot/dists/example/software/a.lisp" second)
                         "(values 2)")
        (test-assert (not (string= setup (prepare second)))
                     "changed dependency sources select a new snapshot")
        (test-write-text (merge-pathnames ".qlot/dists/example/preferences/systems/a.txt" first)
                         "42")
        (let ((with-override (prepare first)))
          (test-assert (= 100 (parse-integer
                               (uiop:read-file-line
                                (merge-pathnames "dists/example/preference.txt"
                                                 (uiop:pathname-directory-pathname
                                                  (uiop:parse-native-namestring with-override))))))
                       "an explicit system override keeps dist priorities unnormalized"))
        (delete-file (merge-pathnames ".qlot/dists/example/preferences/systems/a.txt" first))
        (uiop:delete-empty-directory (merge-pathnames ".qlot/dists/example/preferences/systems/" first))
        (uiop:delete-empty-directory (merge-pathnames ".qlot/dists/example/preferences/" first))
        (test-write-text (uiop:parse-native-namestring setup) "(values :modified)")
        (test-assert (string= (namestring (merge-pathnames ".qlot/setup.lisp" first))
                              (prepare first))
                     "a modified cached snapshot falls back to the bundled sources"))))
  nil)

(-> release-script-tests--musl-package-routing (pathname pathname) null)
(defun release-script-tests--musl-package-routing (source-root root)
  "Test that the musl package wrapper builds AUI with the dynamic builder."
  (let* ((fixture (merge-pathnames "musl-package-routing/" root))
         (script  (merge-pathnames "script/ci-package-release" fixture))
         (tools   (release-script-tests--install-linux-host-tools
                   (merge-pathnames "tools/" fixture) :libc "musl"))
         (home    (merge-pathnames "home/" fixture))
         (data    (merge-pathnames "data/" fixture))
         (runtime (merge-pathnames "autolith/runtimes/2.6.10/" data))
         (server  (merge-pathnames "installation/bin/sbcl" runtime))
         (builder (merge-pathnames "static-build/installation/bin/sbcl" runtime)))
    (ensure-directories-exist script)
    (uiop:copy-file (merge-pathnames "script/ci-package-release" source-root) script)
    (test-write-text (merge-pathnames "sbcl.version" fixture) (format nil "2.6.10~%"))
    (test-write-text (merge-pathnames "quicklisp/setup.lisp" home) "")
    (test-write-text (merge-pathnames "static-build/libsbcl.a" runtime) "")
    (dolist (pathname (list server builder))
      (test-write-text pathname (format nil "#!/bin/sh~%exit 1~%"))
      (release-script-tests--chmod "755" pathname))
    (loop for (name . body)
            in '(("build-release-runtime" . "exit 1")
                 ("bootstrap" . "printf 'bootstrap=%s\\n' \"$AUTOLITH_SBCL\"")
                 ("build-static-release-runtime" . "printf 'static=%s\\n' \"$1\"")
                 ("stage-aui-release" . "[ \"$AUTOLITH_RELEASE_AUI_STAGE\" = \"$1\" ]; mkdir \"$1\"; printf 'aui=%s\\n' \"$AUTOLITH_SBCL\"")
                 ("build-release" . "[ -d \"$AUTOLITH_RELEASE_AUI_STAGE\" ]; printf 'archive=%s:%s:%s\\n' \"$1\" \"$AUTOLITH_STATIC_MUSL\" \"$AUTOLITH_BUILD_STATIC_NATIVE\""))
          for pathname = (merge-pathnames (format nil "script/~A" name) fixture)
          do (test-write-text pathname (format nil "#!/bin/sh~%set -eu~%~A~%" body))
             (release-script-tests--chmod "755" pathname))
    (let* ((output   (release-script-tests--run
                      (list "env" (format nil "PATH=~A:~A" (namestring tools) (uiop:getenv "PATH"))
                            (format nil "HOME=~A" (namestring home))
                            (format nil "TMPDIR=~A" (namestring fixture))
                            (format nil "XDG_DATA_HOME=~A" (string-right-trim "/" (namestring data)))
                            "AUTOLITH_PACKAGE_AUI=1" "bash" (namestring script) "package-output")))
           (observed (remove-if-not (lambda (line) (find #\= line))
                                    (uiop:split-string output :separator '(#\Newline))))
           (expected (list (format nil "bootstrap=~A" (namestring builder))
                           (format nil "static=~A" (namestring (merge-pathnames "installation" runtime)))
                           (format nil "aui=~A" (namestring builder))
                           "archive=package-output:1:1")))
      (test-assert (equal observed expected)
                   (format nil "musl package routes: expected ~S, observed ~S" expected observed))))
  nil)

(-> test-prepare-openbsd-release () null)
(defun test-prepare-openbsd-release ()
  "Test that OpenBSD release preparation restores transport before installing the GUI closure."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let* ((helper    (merge-pathnames "script/prepare-openbsd-release"
                                      (asdf:system-source-directory :autolith)))
           (tools     (merge-pathnames "bin/" root))
           (path      (string-right-trim "/" (namestring tools)))
           (commands  '("uname" "id" "pkg_info" "pkg_delete" "pkg_add" "rsync" "gtar"))
           (inventory (merge-pathnames "installed" root))
           (log       (merge-pathnames "events" root))
           (old       (format nil "pcre2-10.48 devel/pcre2~%"))
           (transport (format nil "rsync-3.4.1 net/rsync~%"))
           (release   "https://cdn.openbsd.org/pub/OpenBSD/7.9/packages/amd64/")
           (roots     "bash curl git gmake rust cmake zstd sbcl coreutils gtar-1.35p1 icu4c-78.3v0 cairo-1.18.4 pango-1.57.1 png-1.6.58 jpeg-3.1.4.1v0")
           (events    (list "pkg_info -A" "pkg_delete -I -X" "pkg_info -A"
                            (format nil "pkg_add ~A rsync-3.4.1" release)
                            "pkg_info -e rsync-3.4.1" "rsync --version"
                            (format nil "pkg_add ~A ~A" release roots)
                            "pkg_info -A" "gtar --version"))
           ;; The production helper appends /usr/local/bin. Check that every
           ;; command already resolves to its fixture before invoking it.
           (preflight (format nil "for tool in ~{~A~^ ~}; do
  [ -x \"$PATH/$tool\" ] && [ \"$(command -v \"$tool\")\" = \"$PATH/$tool\" ] || exit 99
done
exec /bin/sh \"$@\"" (append commands '("cat" "awk"))))
           (mock      "#!/bin/sh
set -eu
command=${0##*/}
case $command in
  uname)
    case $* in
      -s) echo \"${MOCK_SYSTEM:-OpenBSD}\" ;;
      -r) echo \"${MOCK_RELEASE:-7.9}\" ;;
      -m) echo \"${MOCK_ARCHITECTURE:-amd64}\" ;;
      *) exit 98 ;;
    esac ;;
  id)
    [ \"$*\" = -u ]
    echo \"${MOCK_UID:-0}\" ;;
  pkg_info)
    case $* in
      -A)
        echo 'pkg_info -A' >> events
        awk '{print $1, \"Fixture package summary\"}' installed ;;
      '-e rsync-3.4.1')
        echo \"pkg_info $*\" >> events
        awk '$1 == \"rsync-3.4.1\" || $1 == \"rsync-3.4.1-minimal\" {print \"inst:\" $1; found=1}
             END {exit !found}' installed ;;
      '-qf -e '*)
        echo \"pkg_info $*\" >> events
        [ \"$#\" -eq 3 ]
        name=$3
        awk -v name=\"$name\" '$1 == name {found=1} END {exit !found}' installed
        case $CASE in
          firmware-query-failure) exit 86 ;;
          firmware-missing-name) ;;
          firmware-wrong-name) echo '@name other-1.0' ;;
          firmware-duplicate-name) printf '@name %s\\n' \"$name\" \"$name\" ;;
          *) printf '@name %s\\n' \"$name\" ;;
        esac
        case $name in
          amd-firmware-20250708|vmm-firmware-1.16.3p12)
            case $CASE in
              firmware-unmarked) echo '@comment @option firmware' ;;
              firmware-marker-removed)
                if ! awk '$1 == \"gtar-1.35p1\" {found=1} END {exit !found}' installed; then
                  echo '@option firmware'
                fi ;;
              *) echo '@option firmware' ;;
            esac ;;
        esac ;;
      '-qP '*)
        if [ \"$CASE\" = origin-query-failure ] && [ \"$2\" = pcre2-10.44 ]; then
          echo devel/pcre2
          exit 85
        fi
        awk -v name=\"$2\" '$1 == name {print $2; found=1} END {exit !found}' installed ;;
      *) exit 98 ;;
    esac ;;
  pkg_delete)
    echo \"pkg_delete $*\" >> events
    [ \"$*\" = '-I -X' ]
    case $CASE in
      residual) ;;
      firmware-mixed)
        printf '%s\\n' amd-firmware-20250708 'pcre2-10.48 devel/pcre2' > installed ;;
      firmware-success|firmware-parity)
        printf '%s\\n' amd-firmware-20250708 vmm-firmware-1.16.3p12 > installed ;;
      firmware-late) : > installed ;;
      firmware-*) echo amd-firmware-20250708 > installed ;;
      *) : > installed ;;
    esac ;;
  pkg_add)
    echo \"pkg_add $PKG_PATH $*\" >> events
    if [ \"$*\" = rsync-3.4.1 ]; then
      awk '$1 != \"amd-firmware-20250708\" && $1 != \"vmm-firmware-1.16.3p12\" {exit 1}' installed
      case $CASE in
        rsync-flavor) echo 'rsync-3.4.1-minimal net/rsync,minimal' >> installed ;;
        *) echo 'rsync-3.4.1 net/rsync' >> installed ;;
      esac
    else
      [ \"$CASE\" != install-failure ] || exit 87
      cat gui >> installed
      echo 'gtar-1.35p1 archivers/gtar' >> installed
      if [ \"$CASE\" = firmware-late ]; then echo amd-firmware-20250708 >> installed; fi
    fi ;;
  rsync)
    echo \"rsync $*\" >> events
    [ \"$*\" = --version ]
    awk '$1 == \"rsync-3.4.1\" {found=1} END {exit !found}' installed
    echo 'rsync version 3.4.1' ;;
  gtar)
    echo \"gtar $*\" >> events
    [ \"$*\" = --version ]
    awk '$1 == \"gtar-1.35p1\" {found=1} END {exit !found}' installed
    echo 'tar (GNU tar) 1.35' ;;
  *) exit 98 ;;
esac
"))
      (dolist (command commands)
        (let ((file (merge-pathnames command tools)))
          (test-write-text file mock)
          (release-script-tests--chmod "755" file)))
      (dolist (command '("cat" "awk"))
        (let ((file (merge-pathnames command tools)))
          (test-write-text file
                           (format nil "#!/bin/sh~%exec ~A \"$@\"~%"
                                   (release-script-tests--host-tool command)))
          (release-script-tests--chmod "755" file)))
      ;; These pairs come from the signed 7.9 amd64 RELEASE packing lists.
      ;; Each parity case varies only the entries for PCRE2.
      (dolist (scenario '(("no-acknowledgement" nil nil 1 0 "Usage:")
                          ("system" "MOCK_SYSTEM=Linux" nil 1 0 "requires a disposable OpenBSD")
                          ("release" "MOCK_RELEASE=7.8" nil 1 0 "requires a disposable OpenBSD")
                          ("architecture" "MOCK_ARCHITECTURE=arm64" nil 1 0 "requires a disposable OpenBSD")
                          ("user" "MOCK_UID=1000" nil 1 0 "requires a disposable OpenBSD")
                          ("residual" nil nil 1 3 "not empty after reset" ("pcre2-10.48"))
                          ("rsync-flavor" nil nil 1 5 "inst:rsync-3.4.1-minimal")
                          ("install-failure" nil nil 1 8 "install failed (exit 87)")
                          ("success" "OPENBSD_RELEASE_EXPECTED=not-the-release-table"
                           ("pcre2-10.44 devel/pcre2") 0 9 "parity: 26/26")
                          ("missing" nil nil 1 9 "pcre2-10.44 (devel/pcre2): missing")
                          ("version" nil ("pcre2-10.48 devel/pcre2")
                           1 9 "wrong package: pcre2-10.48")
                          ("origin" nil ("pcre2-10.44 devel/not-pcre2")
                           1 9 "wrong primary pkgpath: devel/not-pcre2")
                          ("origin-query-failure" nil ("pcre2-10.44 devel/pcre2")
                           1 9 "Cannot read the primary pkgpath of pcre2-10.44")
                          ("ambiguity" nil ("pcre2-10.44 devel/pcre2" "pcre2-10.48 devel/pcre2")
                           1 9 "ambiguous matches: pcre2-10.44, pcre2-10.48")
                          ("firmware-success" nil ("pcre2-10.44 devel/pcre2") 0 9 "parity: 26/26"
                           ("amd-firmware-20250708" "vmm-firmware-1.16.3p12"
                            "amd-firmware-20250708" "vmm-firmware-1.16.3p12"))
                          ("firmware-parity" nil nil 1 9 "pcre2-10.44 (devel/pcre2): missing"
                           ("amd-firmware-20250708" "vmm-firmware-1.16.3p12"
                            "amd-firmware-20250708" "vmm-firmware-1.16.3p12"))
                          ("firmware-mixed" nil nil 1 3 "pcre2-10.48 is not firmware"
                           ("amd-firmware-20250708" "pcre2-10.48"))
                          ("firmware-unmarked" nil nil 1 3 "amd-firmware-20250708 is not firmware"
                           ("amd-firmware-20250708"))
                          ("firmware-query-failure" nil nil 1 3 "Cannot read the installed packing list"
                           ("amd-firmware-20250708"))
                          ("firmware-missing-name" nil nil 1 3 "Invalid installed packing list"
                           ("amd-firmware-20250708"))
                          ("firmware-wrong-name" nil nil 1 3 "Invalid installed packing list"
                           ("amd-firmware-20250708"))
                          ("firmware-duplicate-name" nil nil 1 3 "Invalid installed packing list"
                           ("amd-firmware-20250708"))
                          ("firmware-marker-removed" nil nil 1 9 "is no longer marked as firmware"
                           ("amd-firmware-20250708" "amd-firmware-20250708"))
                          ("firmware-late" nil nil 1 9 "No primary pkgpath for amd-firmware-20250708")))
        (destructuring-bind (name override pcre-packages expected-status event-count diagnostic
                             &optional packing-list-names)
            scenario
          (test-write-text inventory old)
          (test-write-text log "")
          (test-write-text
           (merge-pathnames "gui" root)
           (format nil "bzip2-1.0.8p0 archivers/bzip2
cairo-1.18.4 graphics/cairo
epoll-shim-0.0.20240608 devel/epoll-shim
fribidi-1.0.16p0 devel/fribidi
gettext-runtime-1.0 devel/gettext,-runtime
glew-2.3.1 graphics/glew
glfw-3.4p2 graphics/glfw
glib2-2.86.5 devel/glib2
graphite2-1.3.14 graphics/graphite2
harfbuzz-14.1.0 devel/harfbuzz,-main
icu4c-78.3v0 textproc/icu4c,-main
jpeg-3.1.4.1v0 graphics/jpeg
libb2-0.98.1v0 security/libb2
libffi-3.5.2p0 devel/libffi
libiconv-1.19 converters/libiconv
libxkbcommon-1.13.1 x11/xkbcommon
libxml-2.15.3 textproc/libxml
lzo2-2.10p2 archivers/lzo2
pango-1.57.1 devel/pango
png-1.6.58 graphics/png
py3-packaging-26.0 sysutils/py-packaging
python-3.13.13 lang/python/3,-main
sqlite3-3.51.3 databases/sqlite3
wayland-1.24.0p2 wayland/wayland
xz-5.8.3 archivers/xz
~{~A~%~}" pcre-packages))
          (multiple-value-bind (output error-output status)
              (release-script-tests--run
               (append (list "/usr/bin/env" "-i" (format nil "PATH=~A" path)
                             (format nil "CASE=~A" name)
                             "PKG_PATH=https://example.invalid/packages-stable/")
                       (when override (list override))
                       (list "/bin/sh" "-eu" "-c" preflight "sh" (namestring helper))
                       (unless (string= name "no-acknowledgement")
                         '("--disposable-ci-guest")))
               :directory           root
               :ignore-error-status t)
            (test-assert (and (eql status expected-status)
                              (or (search diagnostic output) (search diagnostic error-output)))
                         (format nil "OpenBSD ~A: expected exit ~D and ~S, got ~S:~%~A~A"
                                 name expected-status diagnostic status output error-output))
            (let* ((observed (uiop:read-file-lines log))
                   (queries  (remove-if-not (lambda (line) (uiop:string-prefix-p "pkg_info -qf -e " line))
                                            observed))
                   (expected (subseq events 0 event-count)))
              (test-assert (equal (remove-if (lambda (line) (member line queries :test #'equal)) observed)
                                  expected)
                           (format nil "OpenBSD ~A: expected ~S, got ~S" name expected observed))
              (test-assert (equal queries (mapcar (lambda (package) (format nil "pkg_info -qf -e ~A" package))
                                                 packing-list-names))
                           (format nil "OpenBSD ~A: unexpected packing-list queries ~S" name queries)))
            (cond
              ((zerop event-count)
               (test-assert (string= old (uiop:read-file-string inventory))
                            (format nil "OpenBSD ~A must leave the inventory intact" name)))
              ((string= name "firmware-success")
               (dolist (package '("amd-firmware-20250708" "vmm-firmware-1.16.3p12"))
                 (test-assert (and (search (format nil "Preserving installed OpenBSD firmware: ~A" package) output)
                                   (member package (uiop:read-file-lines inventory) :test #'string=))
                              (format nil "OpenBSD ~A must preserve and log ~A" name package))))
              ((string= name "install-failure")
               (test-assert (string= transport (uiop:read-file-string inventory))
                            "A later install failure must preserve the restored rsync package"))))))))
  nil)

(-> test-release-scripts () null)
(defun test-release-scripts ()
  "Test shell bootstrap boundaries through Common Lisp fixtures."
  (let* ((source-root (asdf:system-source-directory :autolith))
         (root
           (uiop:ensure-directory-pathname
            (merge-pathnames
             (format nil "autolith-release-script-tests-~A/" (make-identifier))
             (uiop:temporary-directory)))))
    (unwind-protect
         (progn
              (release-script-tests--syntax source-root)
              (release-script-tests--launcher-preflight source-root)
              (release-script-tests--directory-name-agreement source-root)
              (release-script-tests--update-dispatch)
              (release-script-tests--models-command)
              (release-script-tests--bootstrap-dependency-order source-root root)
              (release-script-tests--qlot-metadata-exclusions source-root root)
              (release-script-tests--darwin-fff-library-path
               source-root root)
              (release-script-tests--linux-release-validator source-root root)
           (release-script-tests--musl-package-routing source-root root)
           (release-script-tests--runtime-adapter source-root root)
           (release-script-tests--runtime-bootstrap source-root root)
           (release-script-tests--source-launcher source-root root)
           (release-script-tests--platform-ids)
           (release-script-tests--archive-helpers root)
           (release-script-tests--portable-copy root)
           (release-script-tests--checksum-format root)
           (release-script-tests--launcher source-root root)
           (release-script-tests--launcher-darwin source-root root)
           (release-script-tests--launcher-bsd source-root root)
           (release-script-tests--update-handoff source-root root)
           (release-script-tests--musl-update-handoff source-root root)
           (release-script-tests--uninstall source-root root)
           (release-script-tests--image-marker-platform source-root root)
           (release-script-tests--active-image-openssl source-root root)
           (release-script-tests--dependency-snapshot source-root root)
           (release-script-tests--installer source-root root)
           (release-script-tests--installer-platform-identity source-root root)
           (release-script-tests--installer-darwin source-root root)
           (release-script-tests--installer-bsd source-root root))
      (release-script-tests--cleanup root)))
  nil)

(-> test-release-archive-system-registration () null)
(defun test-release-archive-system-registration ()
  "Test that fresh ASDF images register the release archive system only on POSIX hosts."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let ((source (namestring (asdf:system-source-file "autolith")))
          (probe  (merge-pathnames "system-platform.lisp" root)))
      (dolist (windows-p '(nil t))
        (with-open-file (stream probe :direction ':output :if-exists ':supersede
                                     :external-format ':utf-8)
          (write-line "(require :asdf)" stream)
          (write-line "(asdf:load-system \"asdf\")" stream)
          (with-standard-io-syntax
            (prin1 `(let ((*features* (,(if windows-p 'adjoin 'remove)
                                       :win32 *features*)))
                      (asdf:initialize-source-registry
                       '(:source-registry
                         (:directory ,(namestring (uiop:pathname-directory-pathname source)))
                         :ignore-inherited-configuration))
                      (asdf:load-asd ,source)
                      (assert (eq (not (null (asdf:find-system "autolith/release-archive" nil)))
                                  ,(not windows-p))))
                   stream)))
        (multiple-value-bind (output error-output status)
            (uiop:run-program (list (sbcl-command) "--script"
                                    (uiop:native-namestring probe))
                              :output              ':string
                              :error-output        ':output
                              :ignore-error-status t)
          (declare (ignore error-output))
          (test-assert (eql status 0)
                       (format nil "~A release archive system registration: ~A"
                               (if windows-p "Windows" "POSIX") output))))))
  nil)
