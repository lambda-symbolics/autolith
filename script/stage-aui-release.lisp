;;;; -- Native AUI release producer --

(require :asdf)

(defparameter *source-root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname *load-truename*))
  "The checkout with the bootstrapped release dependencies.")

(defparameter *stage-system* nil
  "The native operating system that supplies the GUI ABI.")

(defparameter *stage-abi* nil
  "The native library ABI used to build and load the GUI.")

(defparameter *darwin-p* (uiop:os-macosx-p)
  "Whether to package for macOS rather than ELF.")

(defparameter *loader-variable*
  (if *darwin-p* "DYLD_LIBRARY_PATH" "LD_LIBRARY_PATH")
  "The loader variable for libraries that the saved image opens by filename.")

(defparameter *native-build-jobs* "4"
  "The parallelism for the native source builds.")

(defun stage--run (command &key (output ':interactive))
  "Run COMMAND with OUTPUT and require a successful exit."
  (uiop:run-program (mapcar (lambda (argument)
                              (if (pathnamep argument)
                                  (namestring argument)
                                  argument))
                            command)
                    :output       output
                    :error-output ':interactive))

(defun stage--output (&rest command)
  "Return the standard output of COMMAND without surrounding whitespace."
  (string-trim '(#\Space #\Tab #\Return #\Newline)
               (stage--run command :output ':string)))

(defun stage--lines (&rest command)
  "Return the nonempty output lines of COMMAND."
  (remove "" (stage--run command :output ':lines) :test #'string=))

(defun stage--bsd-p ()
  "Return true if the stage uses a BSD system ABI."
  (not (null (member *stage-abi* '(freebsd netbsd openbsd)))))

(load (merge-pathnames "script/stage-aui-licenses.lisp" *source-root*))

(defun stage--detect-abi ()
  "Identify the native loader ABI, using the system shell on Linux."
  (cond
    ((equal *stage-system* "Darwin")
     'darwin)
    ((equal *stage-system* "FreeBSD")
     'freebsd)
    ((equal *stage-system* "NetBSD")
     'netbsd)
    ((equal *stage-system* "OpenBSD")
     'openbsd)
    ((equal *stage-system* "Linux")
     (let ((trace (uiop:run-program '("ldd" "/bin/sh")
                                    :output              ':string
                                    :error-output        ':output
                                    :ignore-error-status t)))
       (cond
         ((search "ld-musl-" trace)
          'musl)
         ((uiop:string-prefix-p "glibc " (stage--output "getconf" "GNU_LIBC_VERSION"))
          'glibc)
         (t
          (error "Could not identify the native Linux loader: ~A" trace)))))
    (t
     (error "Native AUI staging is unavailable on ~A." *stage-system*))))

(defun stage--gnu-make ()
  "Return the name of the GNU make command on the build host."
  (if (stage--bsd-p) "gmake" "make"))

(defun stage--absolute (name)
  "Return the absolute namestring for NAME in the private build directory."
  (namestring (merge-pathnames name (uiop:getcwd))))

(defun stage--checkout (directory repository revision)
  "Fetch and check out only REVISION from REPOSITORY in DIRECTORY."
  (unless (and revision (= (length revision) 40)
               (every (lambda (character) (digit-char-p character 16)) revision))
    (error "Invalid Git revision for ~A: ~S" directory revision))
  (stage--run (list "git" "init" "--quiet" directory))
  (let ((git (list "git" "-C" directory)))
    (stage--run (append git (list "fetch" "--quiet" "--depth=1" "--no-tags" repository revision)))
    (stage--run (append git (list "checkout" "--quiet" "--detach" revision)))
    (unless (and (string= revision (apply #'stage--output (append git '("rev-parse" "HEAD"))))
                 (string= "" (apply #'stage--output (append git '("status" "--porcelain")))))
      (error "Expected a clean checkout of ~A at ~A." directory revision))))

(defun stage--snapshot-line (file)
  "Read one line from FILE in the private Autolith checkout."
  (uiop:read-file-line (merge-pathnames file "autolith/")))

(defun stage--client-revision (name)
  "Return the release revision of the client dependency NAME."
  (stage--snapshot-line (format nil "release/~A-commit" name)))

(defun stage--prepare-sources ()
  "Copy the locked dependency tree and check out the exact release sources."
  (let* ((root     (string-right-trim "/" (namestring *source-root*)))
         (revision (stage--output "git" "-c" (format nil "safe.directory=~A" root)
                                 "-C" root "rev-parse" "HEAD")))
    (stage--checkout "autolith" *source-root* revision)
    (dolist (name '("script/stage-aui-release" "script/stage-aui-release.lisp"
                    "script/stage-aui-licenses.lisp" "script/stage-aui-sbcl" "script/stage-aui-setup.lisp"
                    "sbcl.version" "qlfile" "qlfile.lock"))
      (stage--run (list "cmp" (merge-pathnames name *source-root*)
                       (merge-pathnames name "autolith/"))))
    (unless (string= (lisp-implementation-version) (stage--snapshot-line "sbcl.version"))
      (error "The build must run under the release SBCL."))
    (stage--run (list "cp" "-R" (merge-pathnames ".qlot" *source-root*) "autolith/"))
    (dolist (name '("aui" "lightfast"))
      (stage--checkout name (format nil "https://github.com/lambda-symbolics/~A.git" name)
                       (stage--client-revision name)))
    revision))

(defun stage--extract-verified (project tag sha256)
  "Verify the raw archive of PROJECT at TAG against SHA256 before extracting it."
  (let ((archive "native.tar.gz"))
    (stage--run (list "curl" "--fail" "--silent" "--show-error" "--location" "--retry" "3"
                     "--proto" "=https" "--output" archive
                     (format nil "https://codeload.github.com/~A/tar.gz/refs/tags/~A" project tag)))
    (let ((digest (first (uiop:split-string (stage--output "cmake" "-E" "sha256sum" archive)))))
      (unless (string= sha256 digest)
        (error "Archive digest for ~A at ~A is ~A, expected ~A." project tag digest sha256)))
    (stage--run (list "tar" "-xzf" archive))))

(defun stage--native-path (name)
  "Return the path of NAME under the install prefix for native dependencies."
  (merge-pathnames name (uiop:ensure-directory-pathname
                         (or (uiop:getenvp "AUI_NATIVE_PREFIX") (stage--absolute "prefix")))))

;; These archives extract to the FLTK and ImageMagick trees from nixpkgs
;; d482ef84049d9b7276b83a06e4e4d76983830097, as checked by their NAR hashes.
(defun stage--build-fltk ()
  "Build pinned static PIC archives for the Lightfast bridge."
  (stage--extract-verified "fltk/fltk" "release-1.4.5"
                           "7715e69ce081fa9ce6da48bb0dd3b07a4cf2cf937813814c04272f36fff593ea")
  (let ((options (if *darwin-p*
                     '("-DFLTK_USE_SYSTEM_LIBJPEG=OFF" "-DFLTK_USE_SYSTEM_LIBPNG=OFF"
                       "-DFLTK_USE_SYSTEM_ZLIB=OFF")
                     '("-DFLTK_BACKEND_WAYLAND=OFF" "-DFLTK_USE_PANGO=ON" "-DFLTK_GRAPHICS_CAIRO=ON"))))
    (stage--run
     (append (list "cmake" "-S" "fltk-release-1.4.5" "-B" "fltk-build"
                   (format nil "-DCMAKE_INSTALL_PREFIX=~A" (stage--native-path ""))
                   "-DCMAKE_BUILD_TYPE=Release" "-DCMAKE_POSITION_INDEPENDENT_CODE=ON"
                   "-DFLTK_BUILD_TEST=OFF" "-DFLTK_BUILD_GL=OFF" "-DFLTK_BUILD_FORMS=OFF"
                   "-DFLTK_BUILD_FLUID=OFF" "-DFLTK_BUILD_FLTK_OPTIONS=OFF")
             options)))
  (stage--run (list "cmake" "--build" "fltk-build" "--target" "install" "--parallel" *native-build-jobs*)))

(defun stage--adapt-openbsd-magick ()
  "Use the OpenBSD declaration of getentropy in the pinned ImageMagick source."
  (let* ((file  "MagickCore/random.c")
         (lines (uiop:read-file-lines file))
         (old   "#include <sys/random.h>"))
    (unless (= 1 (count old lines :test #'equal))
      (error "Expected one getentropy header to adapt in ~A." file))
    (with-open-file (stream file :direction ':output :if-exists ':supersede)
      (dolist (line lines)
        (write-line (if (equal line old) "#include <unistd.h>" line) stream)))))

(defun stage--build-magick ()
  "Build the ImageMagick CLI with compiled-in coders and the PNG and zlib delegates."
  (stage--extract-verified "ImageMagick/ImageMagick" "7.1.2-29"
                           "b05924ad73c6932ba62c9b32f338f0619b90b767162c8b767f3566556187a284")
  (uiop:with-current-directory ("ImageMagick-7.1.2-29/")
    (when (eq *stage-abi* 'openbsd)
      (stage--adapt-openbsd-magick))
    (stage--run
     '("./configure" "--disable-shared" "--disable-installed" "--disable-openmp" "--without-modules"
       "--without-magick-plus-plus" "--with-gcc-arch=generic" "--disable-hdri" "--with-quantum-depth=8"
       "--with-png" "--with-zlib" "--without-bzlib" "--without-x" "--without-zip" "--without-zstd"
       "--without-djvu" "--without-fontconfig" "--without-freetype" "--without-raqm" "--without-dmr"
       "--without-gvc" "--without-heic" "--without-jbig" "--without-jpeg" "--without-jxl" "--without-lcms"
       "--without-openjp2" "--without-lqr" "--without-lzma" "--without-openexr" "--without-pango"
       "--without-raw" "--without-tiff" "--without-webp" "--without-xml" "CFLAGS=-O2"))
    (stage--run (list (stage--gnu-make) "-j" *native-build-jobs* "utilities/magick"))
    (unless (search "Delegates (built-in): png zlib" (stage--output "utilities/magick" "-version"))
      (error "ImageMagick does not report the expected PNG and zlib delegates."))))


;;;; -- Native payload --

(defun stage--copy-file (source destination)
  "Copy the file contents of SOURCE to DESTINATION and create its parent directories."
  (ensure-directories-exist destination)
  (uiop:copy-file source destination))

(defun stage--copy-notices (source destination)
  "Copy standalone notices from SOURCE to DESTINATION with their relative paths."
  (let ((files (uiop:with-current-directory (source)
                 (stage--run '("find" "." "-type" "f" "-print0") :output ':string))))
    (loop for file in (uiop:split-string files :separator '(#\Nul))
          when (stage--notice-p file)
            do (stage--copy-file (merge-pathnames file source) (merge-pathnames file destination)))))

(defun stage--prepare-native-dependencies ()
  "Install the pinned dependencies and their licenses if the prefix is incomplete."
  ;; fltk-config embeds the absolute install prefix.
  (let ((prefix (namestring (stage--native-path "")))
        (marker (stage--native-path "installed-prefix")))
    (unless (and (probe-file marker) (equal prefix (uiop:read-file-line marker))
                 (probe-file (stage--native-path "bin/fltk-config"))
                 (or *darwin-p* (probe-file (stage--native-path "bin/magick")))
                 (uiop:directory-exists-p (stage--native-path "licenses/")))
      (stage--build-fltk)
      (ensure-directories-exist (stage--native-path "licenses/"))
      (stage--copy-notices "fltk-release-1.4.5/" (stage--native-path "licenses/FLTK/"))
      (unless *darwin-p*
        (stage--build-magick)
        (stage--copy-file "ImageMagick-7.1.2-29/utilities/magick" (stage--native-path "bin/magick"))
        (stage--copy-notices "ImageMagick-7.1.2-29/" (stage--native-path "licenses/ImageMagick/")))
      (with-open-file (stream marker :direction ':output :if-exists ':supersede)
        (write-line prefix stream)))))

(defun stage--license (source relative)
  "Install the notice SOURCE as RELATIVE under the native license directory."
  (stage--copy-file source (merge-pathnames relative "stage/share/aui/licenses/")))

(defun stage--debian-p ()
  "Return true if the build uses Debian package metadata."
  (not (null (probe-file "/usr/bin/dpkg-query"))))

(defun stage--colorlisp-root ()
  "Return the source directory of the locked ColorLisp system."
  (let ((system (stage--snapshot-line ".qlot/dists/colorlisp/installed/systems/colorlisp.txt")))
    (uiop:pathname-directory-pathname (merge-pathnames system "autolith/.qlot/"))))

(defun stage--build-musl-colorlisp ()
  "Build the shared ColorLisp library for the separate musl AUI executable."
  (stage--run (list (uiop:getenv "AUI_RELEASE_SBCL") "--noinform" "--no-sysinit" "--no-userinit"
                   "--script" (merge-pathnames "script/build-native.lisp" (stage--colorlisp-root))
                   "shared" (stage--absolute "stage/lib/aui/libcolorlisp-tree-sitter.so"))))

(defun stage--source-licenses ()
  "Install the cached native notices and the notices from the pinned Lisp sources."
  (ensure-directories-exist "stage/share/aui/licenses/")
  (stage--copy-notices (stage--native-path "licenses/") "stage/share/aui/licenses/")
  (stage--copy-notices "lightfast/" "stage/share/aui/licenses/Lightfast/")
  (stage--copy-notices (stage--colorlisp-root) "stage/share/aui/licenses/ColorLisp/"))

(defun stage--debian-owner (file)
  "Return the Debian package that provides FILE, including its multiarch suffix."
  (let* ((alternate  (and (uiop:string-prefix-p "/usr/lib/" file) (subseq file 4)))
         (candidates (if (and alternate (equal (probe-file file) (probe-file alternate)))
                         (list file alternate)
                         (list file))))
    (or (loop for path in candidates
              for command = (list "dpkg-query" "-S" path)
              for result = (uiop:run-program command
                                             :output              ':string
                                             :ignore-error-status t)
              for separator = (search ": " result)
              when separator
                return (subseq result 0 separator))
        (error "No Debian package provides ~A." file))))

(defun stage--debian-common-licenses (notice directory)
  "Install only the common license texts in DIRECTORY that the package NOTICE references."
  (loop for word in (uiop:split-string (uiop:read-file-string notice :external-format ':latin-1)
                                       :separator '(#\Space #\Tab #\Newline #\Return))
        for path = (string-trim "\"'`<>().,;:" word)
        for name = (when (uiop:string-prefix-p directory path) (subseq path (length directory)))
        when (and (stage--archive-token-p name) (uiop:file-exists-p path))
          do (stage--license path (merge-pathnames name "common-licenses/"))))

(defun stage--pacman-licenses (file)
  "Collect package-specific and standard license texts for FILE on local pacman builds."
  (let* ((package (stage--output "pacman" "-Qqo" file))
         (files   (uiop:directory-files (format nil "/usr/share/licenses/~A/" package)))
         (line    (find-if (lambda (field) (uiop:string-prefix-p "Licenses" field))
                          (stage--lines "pacman" "-Qi" package)))
         (colon   (and line (position #\: line))))
    (when colon
      (dolist (identifier (uiop:split-string (subseq line (1+ colon))))
        (unless (string= "" identifier)
          (let ((text (probe-file (format nil "/usr/share/licenses/spdx/~A.txt" identifier))))
            (when text
              (push text files))))))
    (dolist (text files)
      (stage--license text (format nil "~A/~A" package (file-namestring text))))))

(defun stage--linux-license (file)
  "Install the package notices for the resolved ELF library FILE."
  (if (stage--debian-p)
      (let* ((package (stage--debian-owner file))
             (base    (subseq package 0 (position #\: package)))
             (notice  (or (probe-file (format nil "/usr/share/doc/~A/copyright" package))
                          (probe-file (format nil "/usr/share/doc/~A/copyright" base)))))
        (when notice
          (stage--license notice base)
          (stage--debian-common-licenses notice "/usr/share/common-licenses/")))
      (stage--pacman-licenses file)))

(defun stage--elf-system-library-p (name path)
  "Return true if NAME at PATH belongs to the target system ABI."
  (not (null
        (case *stage-abi*
          (glibc
           (or (uiop:string-prefix-p "linux-vdso" name)
               (uiop:string-prefix-p "ld-linux-" name)
               (member name '("libc.so.6" "libm.so.6" "libdl.so.2" "libpthread.so.0" "librt.so.1"
                              "libresolv.so.2" "libutil.so.1" "libgcc_s.so.1" "libstdc++.so.6")
                       :test #'equal)))
          (musl
           (and path (uiop:string-prefix-p "/lib/ld-musl-" (namestring path))
                (or (uiop:string-prefix-p "ld-musl-" name)
                    (uiop:string-prefix-p "libc.musl-" name))))
          ((freebsd netbsd openbsd)
           (and path (uiop:absolute-pathname-p path)
                (let ((physical (probe-file path)))
                  (and physical
                       (member (uiop:pathname-directory-pathname physical)
                               (case *stage-abi*
                                   (netbsd
                                    '(#P"/lib/" #P"/usr/lib/" #P"/usr/libexec/" #P"/usr/X11R7/lib/"))
                                   (openbsd
                                    '(#P"/usr/lib/" #P"/usr/libexec/" #P"/usr/X11R6/lib/"))
                                   (freebsd
                                    '(#P"/lib/" #P"/libexec/" #P"/usr/lib/")))
                               :test #'equal)))))))))

(defun stage--elf-trace (file library-directory)
  "Return native loader trace lines for FILE, optionally with LIBRARY-DIRECTORY first."
  (let* ((command (append (list "env")
                          (when library-directory
                            (list (format nil "LD_LIBRARY_PATH=~A" library-directory)))
                          (list "ldd")
                          (case *stage-abi*
                             (freebsd
                              '("-f" "%o\\t%p\\n" "-f" "%o\\t%p\\n"))
                             (netbsd
                              '("-f" "%o\\t%m\\t%p\\n" "-f" "%o\\t%p\\n")))
                          (list (stage--absolute file))))
         (lines   (apply #'stage--lines command)))
    (or lines (error "No native loader trace for ~A." file))))

(defun stage--openbsd-trace-path (line)
  "Return the path from an OpenBSD loader table row, or NIL for its headers."
  (let ((fields (remove "" (uiop:split-string line :separator '(#\Space #\Tab)) :test #'equal)))
    (cond
      ((or (and (plusp (length line)) (not (find (char line 0) '(#\Space #\Tab)))
                (uiop:string-suffix-p line ":"))
           (equal (first fields) "Start"))
       nil)
      ((and (>= (length fields) 7) (equal (third fields) "exe"))
       nil)
      ((and (>= (length fields) 7)
            (member (third fields) '("rlib" "dlib" "ld.so") :test #'equal)
            (uiop:string-prefix-p "/" (seventh fields)))
       (subseq line (position #\/ line)))
      (t
       (error "Unexpected OpenBSD loader trace row: ~A" line)))))

(defun stage--netbsd-trace-entry (line)
  "Return the requested name and path from one NetBSD ldd row."
  (let ((fields (uiop:split-string line :separator '(#\Tab))))
    (ecase (length fields)
      (2
       (values (first fields) (second fields)))
      (3
       (destructuring-bind (stem version path) fields
         ;; NetBSD ldd uses a null string for the version of an unversioned .so.
         (values (if (equal version "(null)")
                     (format nil "lib~A.so" stem)
                     (format nil "lib~A.so.~A" stem version))
                 path))))))

(defun stage--elf-trace-entry (line)
  "Return the requested name and resolved path in one native loader trace LINE."
  (case *stage-abi*
    (openbsd
     (let ((path (stage--openbsd-trace-path line)))
       (values (and path (file-namestring path)) path)))
    (netbsd
     (stage--netbsd-trace-entry line))
    (freebsd
     (destructuring-bind (name path) (uiop:split-string line :separator '(#\Tab))
       ;; The kernel maps the vDSO. There is no library file to bundle.
       (unless (and (equal name "[vdso]") (equal path "[vdso]"))
         (values name path))))
    (otherwise
     (destructuring-bind (name &optional arrow path &rest address)
         (remove "" (uiop:split-string line :separator '(#\Space #\Tab)) :test #'equal)
       (declare (ignore address))
       (values (if (equal arrow "=>") name (file-namestring name)) (if (equal arrow "=>") path name))))))

(defun stage--elf-dependencies (file &optional library-directory)
  "Return filename and path pairs for the non-system loader closure of FILE."
  (loop for line in (stage--elf-trace file library-directory)
        nconc (multiple-value-bind (name path) (stage--elf-trace-entry line)
                (cond
                  ((or (null name)
                       (stage--elf-system-library-p name path)
                       (and (eq *stage-abi* 'openbsd) (equal (probe-file file) (probe-file path))))
                   nil)
                  ((and (equal name (file-namestring name)) (uiop:absolute-pathname-p path) (probe-file path))
                   (list (cons name path)))
                  (t
                   (error "Unresolved dependency of ~A: ~A" file line))))))

(defun stage--bundle-elf (openssl bridge)
  "Install and verify the ELF closure of the AUI executable, native libraries and ImageMagick."
  (let* ((library-directory "stage/lib/aui/")
         (image             "stage/libexec/aui/aui")
         (magick            (merge-pathnames "tools/magick" library-directory))
         (colorlisp         (when (eq *stage-abi* 'musl)
                              (merge-pathnames "libcolorlisp-tree-sitter.so" library-directory)))
         (seen              (make-hash-table :test #'equal)))
    (stage--copy-file (stage--native-path "bin/magick") magick)
    (stage--run (list "chmod" "755" magick))
    (dolist (dependency (append (remove-if (lambda (entry)
                                            (stage--elf-system-library-p (first entry) (rest entry)))
                                          openssl)
                                (mapcan #'stage--elf-dependencies
                                          (append (list bridge magick image)
                                                  (when colorlisp (list colorlisp))
                                                  (mapcar #'rest openssl)))))
      (destructuring-bind (name . path) dependency
        (let ((source (probe-file path))
              (prior  (gethash name seen)))
          (unless (and source (or (null prior) (equal prior source)))
            (error "Missing or conflicting library ~A at ~A." name path))
          (unless prior
            (let ((target (merge-pathnames name library-directory)))
              (setf (gethash name seen) source)
              (ecase *stage-abi*
                (glibc
                 (stage--linux-license (namestring source)))
                (musl
                 (stage--apk-license (namestring source)))
                ((freebsd netbsd openbsd)
                 (stage--bsd-license (namestring source))))
              (stage--copy-file source target)
              (when (eq *stage-abi* 'glibc)
                (stage--run (list "patchelf" "--set-rpath" "$ORIGIN" target))))))))
    ;; Do not rewrite the saved SBCL executable. The launcher supplies its path.
    (when (eq *stage-abi* 'glibc)
      (stage--run (list "patchelf" "--set-rpath" "$ORIGIN" bridge))
      (stage--run (list "patchelf" "--set-rpath" "$ORIGIN/.." magick)))
    (dolist (file (list* bridge magick image (uiop:directory-files library-directory)))
      (dolist (dependency (stage--elf-dependencies file (stage--absolute library-directory)))
        (destructuring-bind (name . path) dependency
          (unless (equal (probe-file path) (probe-file (merge-pathnames name library-directory)))
            (error "~A resolves ~A outside the stage at ~A." file name path)))))))

(defun stage--mach-dependencies (file)
  "Return the non-system Mach-O install names of FILE, excluding its own identity."
  (let ((identity (second (stage--lines "otool" "-D" file))))
    (loop for line in (rest (stage--lines "otool" "-L" file))
          for name = (string-trim '(#\Space #\Tab) (subseq line 0 (search " (compatibility" line)))
          unless (or (equal name identity) (uiop:string-prefix-p "/usr/lib/" name)
                     (uiop:string-prefix-p "/System/Library/" name))
            collect name)))

(defun stage--loader-name (file)
  "Return the Mach-O install name for FILE beside the library that opens it."
  (format nil "@loader_path/~A" (file-namestring file)))

(defun stage--relocate-dylib (file openssl)
  "Rewrite the identity and OpenSSL edges of FILE, then sign and verify it."
  (let ((changes (loop for name in (stage--mach-dependencies file)
                       for entry = (assoc (file-namestring name) openssl :test #'string=)
                       unless (and entry (probe-file name) (equal (probe-file name) (probe-file (rest entry))))
                         do (error "Unexpected dependency of ~A: ~A" file name)
                       append (list "-change" name (stage--loader-name (first entry))))))
    (stage--run (append (list "install_name_tool" "-id" (stage--loader-name file)) changes (list file)))
    (stage--run (list "codesign" "--force" "--sign" "-" file))
    (stage--run (list "codesign" "--verify" file))))

(defun stage--bundle-mach (openssl bridge)
  "Copy OpenSSL into the stage and relocate its libraries and BRIDGE."
  (let ((image-dependencies (stage--mach-dependencies "stage/libexec/aui/aui")))
    (when image-dependencies
      (error "The saved executable has non-system Mach-O dependencies: ~S" image-dependencies)))
  (stage--copy-notices (uiop:pathname-parent-directory-pathname
                        (uiop:pathname-directory-pathname (rest (first openssl))))
                       "stage/share/aui/licenses/OpenSSL/")
  (let ((libraries (loop for (name . source) in openssl
                         for target = (merge-pathnames name "stage/lib/aui/")
                         do (stage--copy-file source target)
                         collect target)))
    (dolist (file (cons bridge libraries))
      (stage--relocate-dylib file openssl))))


;;;; -- AUI build --

(defun stage--openssl-libdir ()
  "Return the library directory for the OpenSSL ABI selected on the build host."
  (uiop:ensure-directory-pathname
   (case *stage-abi*
     (darwin
      (format nil "~A/lib/" (stage--output "brew" "--prefix" "openssl@3")))
     (openbsd
      "/usr/lib/")
     (otherwise
      (stage--output "pkg-config" "--variable=libdir" "openssl")))))

(defun stage--bsd-ssl-library (library directory)
  "Return the resolved BSD dynamic library selected for LIBRARY in DIRECTORY."
  (or (probe-file (merge-pathnames (format nil "~A.so" library) directory))
      (let* ((prefix (format nil "~A.so." library))
             (files  (remove-if-not (lambda (path) (uiop:string-prefix-p prefix (file-namestring path)))
                                    (uiop:directory-files directory))))
        (unless (= 1 (length files))
          (error "Could not identify one ~A in ~A: ~S" library directory files))
        (probe-file (first files)))))

(defun stage--openssl ()
  "Return the filename and path pairs for one installed OpenSSL or LibreSSL ABI."
  (let* ((directory (stage--openssl-libdir))
         (suffix    (cond
                      (*darwin-p*
                       ".3.dylib")
                      ((probe-file (merge-pathnames "libssl.so.3" directory))
                       ".so.3")
                      (t
                       ".so.1.1"))))
    (loop for library in '("libssl" "libcrypto")
          for path = (if (stage--bsd-p)
                         (stage--bsd-ssl-library library directory)
                         (merge-pathnames (concatenate 'string library suffix) directory))
          unless (probe-file path)
            do (error "Missing TLS library: ~A" path)
          collect (cons (file-namestring path) path))))

(defun stage--run-aui (openssl command)
  "Run a pinned AUI build COMMAND with the selected sources and native tools."
  (destructuring-bind ((ssl-name . ssl-file) (crypto-name . crypto-file)) openssl
    (declare (ignore crypto-file))
    (stage--run
     (append (list "env")
             (case *stage-abi*
               (netbsd
                '("CPATH=/usr/X11R7/include"))
               (openbsd
                ;; The pinned script/build already requests this heap for the save.
                '("AUI_HEAP=1GB")))
             (list (format nil "AUTOLITH_SBCL=~A" (stage--absolute "autolith/script/stage-aui-sbcl"))
                   (format nil "AUTOLITH_PROJECT_SETUP=~A" (stage--absolute "autolith/script/stage-aui-setup.lisp"))
                   (format nil "AUI_OPENSSL_LIBDIR=~A" (uiop:pathname-directory-pathname ssl-file))
                   (format nil "LDFLAGS=-L~A~A" (stage--native-path "lib")
                           (if (eq *stage-abi* 'netbsd)
                               " -L/usr/X11R7/lib -Wl,-rpath,/usr/X11R7/lib"
                               ""))
                   (format nil "AUI_AUTOLITH_ROOT=~A" (stage--absolute "autolith"))
                   (format nil "AUI_LIGHTFAST_ROOT=~A" (stage--absolute "lightfast"))
                   (format nil "AUI_LIGHTFAST_REF=~A" (stage--client-revision "lightfast"))
                   (format nil "AUI_LOCKED_SETUP=~A" (stage--absolute "autolith/.qlot/setup.lisp"))
                   (format nil "FLTK_CONFIG=~A" (stage--native-path "bin/fltk-config"))
                   (format nil "AUI_SSL=~A" ssl-name)
                   (format nil "AUI_CRYPTO=~A" crypto-name))
             command))))

(defun stage--verify-build (revision bridge)
  "Require the expected provenance and exact copies of the native build outputs."
  (let ((actual   (uiop:read-file-lines "stage/share/aui/BUILD"))
        (expected (list (cons "aui" (stage--client-revision "aui"))
                        (cons "autolith" revision)
                        (cons "lightfast" (stage--client-revision "lightfast"))
                        (cons "sbcl" (format nil "SBCL ~A" (stage--snapshot-line "sbcl.version")))
                        (cons "system" *stage-system*)
                        (cons "architecture" (stage--output "uname" "-m"))
                        (cons "native_target" (stage--output "c++" "-dumpmachine")))))
    (loop for (key . value) in expected
          for line = (format nil "~A=~A" key value)
          unless (member line actual :test #'equal)
            do (error "AUI build provenance is missing ~A." line))
    (dolist (key '("compiler=" "build_os=" "build_libc="))
      (unless (= 1 (count-if (lambda (line) (and (uiop:string-prefix-p key line)
                                                (> (length line) (length key))))
                             actual))
        (error "Expected one nonempty AUI provenance value for ~A." key))))
  (stage--run '("cmp" "aui/build/aui" "stage/libexec/aui/aui"))
  (stage--run (list "cmp" (merge-pathnames (file-namestring bridge) "lightfast/build/") bridge)))

(defun stage--adapt-script (source target replace-line)
  "Write the executable TARGET after applying REPLACE-LINE at one site in SOURCE."
  (let* ((lines   (uiop:read-file-lines source))
         (changes (mapcar replace-line lines)))
    (unless (= 1 (count-if #'identity changes))
      (error "Expected one launch site to adapt in ~A." source))
    (with-open-file (stream target :direction ':output :if-exists ':supersede)
      (mapc (lambda (line replacement) (write-line (or replacement line) stream)) lines changes))
    (stage--run (list "chmod" "755" target))))

(defun stage--adapt-bsd-stage ()
  "Write the pinned stage script with the ELF bridge and BSD provenance enabled."
  (let* ((source "aui/script/stage")
         (target "aui/script/stage-bsd")
         (lines  (uiop:read-file-lines source))
         (bridge "  Linux) library=liblightfast.so ;;")
         (reject "  *) echo \"AUI release staging supports Linux and macOS.\" >&2; exit 64 ;;"))
    (unless (and (= 1 (count bridge lines :test #'equal))
                 (= 1 (count reject lines :test #'equal))
                 (= 1 (count "  Darwin)" lines :test #'equal)))
      (error "Unexpected platform clauses in ~A." source))
    (with-open-file (stream target :direction ':output)
      (dolist (line lines)
        (cond
          ((equal line bridge)
           (write-line "  FreeBSD|NetBSD|OpenBSD) library=liblightfast.so ;;" stream))
          ((equal line "  Darwin)")
           (write-line "  FreeBSD|NetBSD|OpenBSD)" stream)
           (write-line "    build_os=\"$(uname -s) $(uname -r)\"" stream)
           (write-line "    build_libc=\"$(uname -s) base libc\"" stream)
           (write-line "    ;;" stream)
           (write-line line stream))
          (t
           (write-line line stream)))))
    target))

(defun stage--write-launcher ()
  "Set the release loader path immediately before exec in the pinned launcher."
  (stage--adapt-script
   "aui/script/aui-release" "stage/bin/aui"
   (lambda (line)
     (when (string= line "exec \"$root/libexec/aui/aui\" \"$@\"")
       (format nil "export PATH=\"~A:$PATH\"~%export ~A=\"$root/lib/aui\"~%~A"
               (if *darwin-p* "/usr/bin" "$root/lib/aui/tools") *loader-variable* line)))))

(defun stage--write-manifest ()
  "Record the native additions to the pinned AUI stage."
  (uiop:with-current-directory ("stage/")
    (let ((special (stage--lines "find" "." "!" "-type" "f" "!" "-type" "d")))
      (when special
        (error "The AUI stage has files other than regular files and directories: ~S" special)))
    (let* ((files (stage--lines "find" "lib/aui" "share/aui/licenses" "-type" "f"))
           (added (set-difference files (uiop:read-file-lines "share/aui/manifest") :test #'string=)))
      (with-open-file (stream "share/aui/native-manifest" :direction ':output)
        (write-line "format=1" stream)
        (dolist (path (sort added #'string<))
          (write-line path stream))))))

(defun stage--create-output (path)
  "Create a fresh output directory at absolute PATH and return its physical pathname."
  (unless (and path (uiop:absolute-pathname-p path))
    (error "Expected an absolute output directory: ~S" path))
  (stage--run (list "mkdir" "--" path))
  (uiop:ensure-directory-pathname (probe-file path)))

(defun stage-main ()
  "Produce a native AUI stage with the dedicated release SBCL."
  (let* ((*stage-system* (stage--output "uname" "-s"))
         (*stage-abi*    (stage--detect-abi))
         (destination    (stage--create-output (first (uiop:command-line-arguments))))
         (bridge         (if *darwin-p* "stage/lib/aui/liblightfast.dylib" "stage/lib/aui/liblightfast.so")))
    (let ((revision (stage--prepare-sources))
          (openssl  (stage--openssl)))
      (stage--prepare-native-dependencies)
      (stage--run-aui openssl (list "bash" (if (stage--bsd-p) (stage--adapt-bsd-stage) "aui/script/stage")
                                   "stage"))
      (stage--verify-build revision bridge)
      (stage--source-licenses)
      (when (eq *stage-abi* 'musl)
        (stage--build-musl-colorlisp))
      (if *darwin-p*
          (stage--bundle-mach openssl bridge)
          (stage--bundle-elf openssl bridge))
      (stage--write-launcher)
      (stage--write-manifest)
      (stage--run (list "cp" "-R" "stage/." destination)))))

(stage-main)
