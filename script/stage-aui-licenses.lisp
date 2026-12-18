;;;; -- Native package notices --

(defparameter *stage--notice-members*
  '(("brotli" "LICENSE")
    ("bzip2" "LICENSE")
    ("cairo" "AUTHORS" "COPYING" "COPYING-LGPL-2.1" "COPYING-MPL-1.1" ("src/cairo.c"))
    ("expat" "COPYING" "AUTHORS")
    ("fontconfig" "AUTHORS" "COPYING")
    ("freetype" "docs/FTL.TXT" "LICENSE.TXT")
    ("fribidi" "AUTHORS" "COPYING" ("lib/fribidi.c"))
    ("gcc" "COPYING3" "COPYING.RUNTIME" ("libgcc/libgcc2.c") ("libstdc++-v3/include/std/iostream"))
    ("gettext" "AUTHORS" "gettext-runtime/intl/COPYING.LIB" ("gettext-runtime/intl/gettext.c"))
    ;; The GLib 2.84.4 gmodule/COPYING symlink names the LGPL text below.
    ("glib" "LICENSES/LGPL-2.1-or-later.txt" "gmodule/AUTHORS" ("gmodule/gmodule.c") ("glib/gmain.c"))
    ("graphite2" "COPYING" "LICENSE")
    ("harfbuzz" "AUTHORS" "COPYING")
    ("icu" "LICENSE")
    ("libiconv" "COPYING" "COPYING.LIB")
    ("libthai" "COPYING" ("src/thctype/thctype.c"))
    ("lzo" "COPYING" ("src/lzo_init.c"))
    ("libbsd" "COPYING")
    ("libeconf" "LICENSE")
    ("libedit" "COPYING")
    ("libffi" "LICENSE")
    ("libjpeg-turbo" "LICENSE.md" "README.ijg" ("src/jpeglib.h") ("src/turbojpeg.c"))
    ("libmd" "COPYING")
    ("libpng" "AUTHORS" "LICENSE")
    ("libx11" "AUTHORS" "COPYING")
    ("libxau" "AUTHORS" "COPYING")
    ("libxcb" "COPYING")
    ("libxcursor" "AUTHORS" "COPYING")
    ("libxdmcp" "AUTHORS" "COPYING")
    ("libxext" "AUTHORS" "COPYING")
    ("libxfixes" "AUTHORS" "COPYING")
    ("libxft" "AUTHORS" "COPYING")
    ("libxinerama" "COPYING")
    ("libxrender" "AUTHORS" "COPYING")
    ("ncurses" "AUTHORS" "COPYING")
    ("openssl" "AUTHORS.md" "LICENSE.txt" ("crypto/cryptlib.c"))
    ("pango" "COPYING" ("pango/pango-layout.c"))
    ("pcre2" "AUTHORS.md" "LICENCE.md" "COPYING")
    ("pixman" "COPYING")
    ("sqlite" ("sqlite3.h"))
    ("util-linux" "AUTHORS" "Documentation/licenses/COPYING.LGPL-2.1-or-later"
     "libblkid/COPYING" "libmount/COPYING" ("libblkid/src/probe.c") ("libmount/src/context.c"))
    ("xcb-util" "COPYING")
    ("zlib" "LICENSE")
    ("zstd" "LICENSE" "COPYING"))
  "Archive members that contain upstream notices. A list names a source header to extract.")

(defun stage--notice-fetch (url destination)
  "Fetch URL over HTTPS into DESTINATION."
  (stage--run (list "curl" "--fail" "--silent" "--show-error" "--location" "--retry" "3"
                    "--proto" "=https" "--output" destination url)))

(defun stage--notice-header (text)
  "Extract the leading C or C++ comments containing the notice from TEXT."
  (let* ((whitespace '(#\Space #\Tab #\Newline #\Return))
         (end        (loop with offset = 0
                           for start = (position-if-not (lambda (character) (member character whitespace))
                                                        text :start offset)
                           for finish = (cond
                                          ((null start)
                                           nil)
                                          ((eql start (search "/*" text :start2 start))
                                           (+ 2 (or (search "*/" text :start2 (+ start 2))
                                                    (error "Unterminated C notice header."))))
                                          ((eql start (search "//" text :start2 start))
                                           (or (position #\Newline text :start start) (length text))))
                           while finish
                           do (setf offset finish)
                           finally (return offset)))
         (header     (subseq text 0 end)))
    (unless (search "copyright" header :test #'char-equal)
      (error "The source header does not contain a copyright notice."))
    header))

(defun stage--notice-write (file text)
  "Write the nonempty notice TEXT to FILE."
  (unless (find-if (lambda (character) (not (find character '(#\Space #\Tab #\Newline #\Return)))) text)
    (error "Empty native notice for ~A." file))
  (ensure-directories-exist file)
  (with-open-file (stream file :direction ':output :external-format ':utf-8 :if-exists ':supersede)
    (write-string text stream)
    (terpri stream)))

(defun stage--notice-tar ()
  "Return the tar command used to list and extract source notices."
  (if (stage--bsd-p)
      (or (loop for command in '("gtar" "gnutar")
                when (multiple-value-bind (lines errors status)
                         (uiop:run-program (list "sh" "-c" "LC_ALL=C exec \"$1\" --version" "sh" command)
                                           :output ':lines :error-output nil :ignore-error-status t)
                       (declare (ignore errors))
                       (and (zerop status) (first lines)
                            (uiop:string-prefix-p "tar (GNU tar) " (first lines))))
                  return command)
          (error "GNU tar (gtar or gnutar) is required to extract BSD source notices."))
      "tar"))

(defun stage--notice-install-archive (archive members destination)
  "Copy the specified notice MEMBERS of ARCHIVE below DESTINATION."
  (let* ((tar     (stage--notice-tar))
         (entries (stage--lines tar "-tf" archive)))
    (dolist (entry members)
      (let* ((member  (if (consp entry) (first entry) entry))
             (suffix  (concatenate 'string "/" member))
             (matches (remove-if-not (lambda (line)
                                       (let ((slash (position #\/ line)))
                                         (and slash (equal (subseq line slash) suffix))))
                                     entries)))
        (unless (= 1 (length matches))
          (error "Expected one ~A in ~A, found ~S." member archive matches))
        (let ((text (stage--run (list tar "-xOf" archive (first matches)) :output ':string)))
          (stage--notice-write (merge-pathnames (if (consp entry)
                                                   (concatenate 'string member ".notice")
                                                   member)
                                               destination)
                               (if (consp entry) (stage--notice-header text) text)))))))

(defun stage--apk-fields (owner)
  "Return the installed APK fields of the exact binary package OWNER."
  (let ((fields nil))
    (dolist (line (append (uiop:read-file-lines "/lib/apk/db/installed") '("")))
      (cond
        ((equal line "")
         (let ((package (cdr (assoc #\P fields)))
               (version (cdr (assoc #\V fields))))
           (when (and package version (equal owner (format nil "~A-~A" package version)))
             (return-from stage--apk-fields fields)))
         (setf fields nil))
        ((and (> (length line) 2) (char= (char line 1) #\:)
              (find (char line 0) "PVocL"))
         (push (cons (char line 0) (subseq line 2)) fields)))))
  (error "No installed APK record for ~A." owner))

(defun stage--apk-owner (file)
  "Return the exact Alpine binary package that provides FILE."
  (let* ((answer (stage--output "/sbin/apk" "info" "--who-owns" file))
         (prefix (format nil "~A is owned by " file)))
    (unless (uiop:string-prefix-p prefix answer)
      (error "No exact APK owner for ~A: ~A" file answer))
    (subseq answer (length prefix))))

(defun stage--archive-token-p (value)
  "Return true if VALUE is a single safe archive or package name."
  (and (stringp value) (plusp (length value))
       (alphanumericp (char value 0))
       (every (lambda (character) (or (alphanumericp character) (find character ".+_-,"))) value)))

(defun stage--digest-p (value length)
  "Return true if VALUE is a hexadecimal digest of LENGTH characters."
  (and (stringp value) (= (length value) length) (every (lambda (character) (digit-char-p character 16)) value)))

(defun stage--apk-source-checksum (recipe)
  "Return the upstream archive filename and SHA512 from the APKBUILD at RECIPE."
  ;; The upstream source is the first literal checksum in the cataloged APKBUILDs.
  ;; Later entries identify distro patches. Do not execute package recipes.
  (let* ((lines  (uiop:read-file-lines recipe))
         (prefix "sha512sums=\"")
         (block  (member-if (lambda (line) (uiop:string-prefix-p prefix line)) lines))
         (entry  (and block (subseq (first block) (length prefix))))
         (fields (and entry (remove "" (uiop:split-string (if (equal entry "") (second block) entry)) :test #'equal))))
    (destructuring-bind (digest archive) fields
      (unless (and (stage--digest-p digest 128) (stage--archive-token-p archive))
        (error "Invalid upstream archive checksum entry in ~A." recipe))
      (values archive digest))))

(defun stage--apk-distfile-url (archive)
  "Return the Alpine distfile mirror URL for ARCHIVE and the installed branch."
  (let ((version (uiop:split-string (uiop:read-file-line "/etc/alpine-release") :separator '(#\.))))
    (unless (and (second version)
                 (every (lambda (part) (and (plusp (length part)) (every #'digit-char-p part)))
                        (subseq version 0 2)))
      (error "Invalid Alpine version: ~S" version))
    (format nil "https://distfiles.alpinelinux.org/distfiles/v~A.~A/~A" (first version) (second version) archive)))

(defun stage--apk-license (file)
  "Install the verified source notices for the Alpine package that provides FILE."
  (let* ((owner   (stage--apk-owner file))
         (fields  (stage--apk-fields owner))
         (origin  (rest (assoc #\o fields)))
         (commit  (rest (assoc #\c fields)))
         (license (rest (assoc #\L fields)))
         (members (rest (assoc origin *stage--notice-members* :test #'equal))))
    (unless (and members (stage--archive-token-p owner) (stage--archive-token-p origin)
                 (stage--digest-p commit 40) license)
      (error "No verified Alpine notice recipe for ~A, origin ~S at ~S." owner origin commit))
    (let* ((destination (merge-pathnames (format nil "apk/~A/~A/" origin commit) "stage/share/aui/licenses/"))
           (package     (merge-pathnames (format nil "packages/~A" owner) destination))
           (provenance  (merge-pathnames "SOURCE" destination)))
      (unless (probe-file provenance)
        (let* ((recipe     "native-notice.APKBUILD")
               (recipe-url (format nil "https://raw.githubusercontent.com/alpinelinux/aports/~A/main/~A/APKBUILD"
                                   commit origin)))
          (stage--notice-fetch recipe-url recipe)
          (multiple-value-bind (archive digest) (stage--apk-source-checksum recipe)
            (let* ((url    (stage--apk-distfile-url archive))
                   (target "native-notice.tar"))
              (stage--notice-fetch url target)
              (unless (string-equal digest (first (uiop:split-string (stage--output "sha512sum" target))))
                (error "Incorrect SHA512 for Alpine source ~A." url))
              (stage--notice-install-archive target members destination)
              (stage--notice-write provenance (format nil "apkbuild=~A~%archive=~A~%sha512=~A" recipe-url url digest))
              (delete-file target)))))
      (unless (probe-file package)
        (stage--notice-write package (format nil "package=~A~%origin=~A~%commit=~A~%license=~A" owner origin commit license))))))


;;;; -- BSD package provenance --

(defparameter *stage--bsd-notice-origins*
  '(("expat2" . "expat") ("freetype2" . "freetype") ("gettext-lib" . "gettext")
    ("gettext-runtime" . "gettext") ("glib2" . "glib") ("glib20" . "glib") ("icu4c" . "icu")
    ("jpeg" . "libjpeg-turbo") ("jpeg-turbo" . "libjpeg-turbo") ("lzo2" . "lzo") ("png" . "libpng"))
  "Port names that differ from their upstream archive name.")

(defparameter *stage--bsd-notice-members*
  '(("gettext" "COPYING" "AUTHORS" "gettext-runtime/intl/COPYING.LIB" "gettext-runtime/intl/AUTHORS"
     "gettext-runtime/libasprintf/COPYING.LIB" ("gettext-runtime/intl/gettext.c"))
    ("glib" "LICENSES/LGPL-2.1-or-later.txt" "docs/reference/AUTHORS" "gmodule/AUTHORS"
     "subprojects/gvdb/COPYING" ("glib/gmain.c") ("gmodule/gmodule.c"))
    ("jpegsrc" "README" ("jpeglib.h"))
    ("libdatrie" "AUTHORS" "COPYING" ("datrie/trie.c"))
    ("libiconv" "AUTHORS" "COPYING" "COPYING.LIB" "libcharset/AUTHORS" "libcharset/COPYING.LIB"
     ("lib/iconv.c") ("libcharset/lib/localcharset.c"))
    ("libthai" "AUTHORS" "COPYING" ("src/thwchar/thwchar.c"))
    ("lzo" "AUTHORS" "COPYING" ("src/lzo_init.c")))
  "Notice recipes for BSD archive layouts and additional BSD packages.")

(defparameter *stage--netbsd-pkgsrc-reference* "5aa941fc50c479b41d84e66117e32f8e4fc24a92"
  "The pkgsrc 2026Q3 snapshot checked against the installed package build records.")

(defparameter *stage--openbsd-ports-digests*
  '(("7.9" . "937aef3d19bc288a838bfa168733872c1a33064db7fe00caf60ea29d9476c6db"))
  "The SHA256 of each supported OpenBSD release ports archive.")

(defun stage--notice-path-p (path)
  "Return true if PATH is a relative path made up of safe archive tokens."
  (and (stringp path) (not (find #\, path))
       (every #'stage--archive-token-p (uiop:split-string path :separator '(#\/)))))

(defun stage--notice-checksum (algorithm path)
  "Return the lowercase hexadecimal digest of PATH for ALGORITHM."
  (or (first (uiop:split-string (stage--output (format nil "g~Asum" algorithm) path)))
      (error "No ~A digest for ~A." algorithm path)))

(defun stage--notice-lookup (key lines)
  "Return the sole value after KEY at the start of one of LINES, or NIL."
  (let ((matches (remove-if-not (lambda (line) (uiop:string-prefix-p key line)) lines)))
    (when (rest matches)
      (error "Multiple native metadata entries for ~A." key))
    (when matches
      (subseq (first matches) (length key)))))

(defun stage--bsd-upstream (port)
  "Return the catalog name of the upstream source for PORT."
  (let ((leaf (string-downcase (file-namestring port))))
    (if (and (eq *stage-abi* 'netbsd) (equal leaf "jpeg"))
        "jpegsrc"
        (or (rest (assoc leaf *stage--bsd-notice-origins* :test #'equal)) leaf))))

(defun stage--bsd-distfile (distinfo upstream algorithm)
  "Return the unambiguous archive path and digest for UPSTREAM in DISTINFO."
  (let* ((prefix (format nil "~A (" (string-upcase algorithm)))
         (matches
           (loop for line in (uiop:read-file-lines distinfo)
                 for end = (and (uiop:string-prefix-p prefix line) (search ") = " line))
                 for path = (and end (subseq line (length prefix) end))
                 for name = (and path (string-downcase (file-namestring path)))
                 when (and name (stage--notice-path-p path)
                             (cond
                                ((and (eq *stage-abi* 'freebsd) (equal upstream "brotli"))
                                 (and (uiop:string-prefix-p "google-brotli-v" name)
                                      (uiop:string-suffix-p name "_gh0.tar.gz")))
                               ((equal upstream "icu")
                                (uiop:string-prefix-p "icu4c-" name))
                               ((equal upstream "jpegsrc")
                                (uiop:string-prefix-p "jpegsrc.v" name))
                               (t
                                (uiop:string-prefix-p (format nil "~A-" upstream) name)))
                           (some (lambda (suffix) (uiop:string-suffix-p name suffix))
                                 '(".tar.gz" ".tar.xz" ".tar.bz2" ".tgz")))
                   collect (cons path (subseq line (+ end 4))))))
    (unless (= 1 (length matches))
      (error "Expected one ~A source archive in ~A, found ~S." upstream distinfo matches))
    (values (first (first matches)) (rest (first matches)))))

(defun stage--freebsd-port (file)
  "Return the installed package identity, immutable distinfo and port path for FILE."
  (let* ((owner       (stage--output "pkg" "which" "-q" file))
         (origin      (stage--output "pkg" "query" "%o" owner))
         (annotations (stage--lines "pkg" "query" "%At %Av" owner))
         (revision    (stage--notice-lookup "ports_top_git_hash " annotations)))
    (unless (and (stage--archive-token-p owner) (stage--notice-path-p origin)
                 (stage--digest-p revision 40)
                 (equal "no" (stage--notice-lookup "ports_top_checkout_unclean " annotations))
                 (equal "no" (stage--notice-lookup "port_checkout_unclean " annotations)))
      (error "No clean immutable FreeBSD ports identity for ~A." file))
    (let* ((base     (format nil "https://raw.githubusercontent.com/freebsd/freebsd-ports/~A/" revision))
           (makefile "native-notice.Makefile"))
      (stage--notice-fetch (format nil "~A~A/Makefile" base origin) makefile)
      (let* ((lines   (uiop:read-file-lines makefile))
             (gettext (and (equal origin "devel/gettext-runtime")
                           (member ".include \"${.CURDIR}/../gettext/Makefile.common\"" lines :test #'equal)))
             (line    (find-if (lambda (line) (uiop:string-prefix-p "MASTERDIR=" line)) lines))
             (master  (and line (string-trim '(#\Space #\Tab) (subseq line (length "MASTERDIR=")))))
             (parent  (format nil "~{~A~^/~}" (butlast (uiop:split-string origin :separator '(#\/)))))
             (port    (cond
                        (gettext
                         "devel/gettext")
                       ((null master)
                        origin)
                       ((uiop:string-prefix-p "${.CURDIR:H}/" master)
                        (format nil "~A/~A" parent (subseq master (length "${.CURDIR:H}/"))))
                       ((uiop:string-prefix-p "${.CURDIR}/../../" master)
                        (subseq master (length "${.CURDIR}/../../")))
                       (t
                        (error "Unsupported MASTERDIR in FreeBSD port ~A: ~A." origin master)))))
        (unless (stage--notice-path-p port)
          (error "Invalid FreeBSD source port: ~A." port))
        (values owner origin (format nil "~A~A/distinfo" base port) nil)))))

(defun stage--netbsd-port (file)
  "Return the installed NetBSD package identity and hash-matched pkgsrc distinfo for FILE."
  (let* ((owner  (stage--output "pkg_info" "-Fe" file))
         (origin (stage--output "pkg_info" "-Q" "PKGPATH" owner))
         (build  (stage--lines "pkg_info" "-qb" owner)))
    (unless (and (stage--archive-token-p owner) (stage--notice-path-p origin))
      (error "Invalid NetBSD package identity for ~A." file))
    (let ((base (format nil "https://raw.githubusercontent.com/NetBSD/pkgsrc/~A/~A/"
                        *stage--netbsd-pkgsrc-reference* origin)))
      (dolist (name '("Makefile" "distinfo"))
        (let ((checksum (stage--notice-lookup (format nil "~A/~A: " origin name) build))
              (path     (format nil "native-notice.~A" name)))
          (unless (stage--digest-p checksum 64)
            (error "No SHA256 build record for ~A/~A in ~A." origin name owner))
          (stage--notice-fetch (concatenate 'string base name) path)
          (unless (string-equal checksum (stage--notice-checksum "sha256" path))
            (error "The installed ~A does not match the recorded pkgsrc snapshot: ~A." owner name))))
      (values owner origin (concatenate 'string base "distinfo") "native-notice.distinfo"))))

(defun stage--openbsd-ports ()
  "Return the verified OpenBSD ports archive URL and local archive path."
  (let* ((release (stage--output "uname" "-r"))
         (tar     (stage--notice-tar))
         (digest  (rest (assoc release *stage--openbsd-ports-digests* :test #'equal)))
         (url     (format nil "https://cdn.openbsd.org/pub/OpenBSD/~A/ports.tar.gz" release))
         (path    "native-notice-ports.tar.gz"))
    (unless digest
      (error "No verified OpenBSD ports archive for ~A." release))
    (unless (probe-file "ports/infrastructure/mk/bsd.port.mk")
      (stage--notice-fetch url path)
      (unless (string-equal digest (stage--notice-checksum "sha256" path))
        (error "Incorrect SHA256 for ~A." url))
      (stage--run (list tar "-xzf" path)))
    (values url release)))

(defun stage--openbsd-port (file)
  "Return the installed OpenBSD package identity and matching release distinfo for FILE."
  (let* ((prefix (concatenate 'string file ": "))
         (owner  (stage--notice-lookup prefix (stage--lines "pkg_info" "-E" file)))
         (path   (and owner (stage--archive-token-p owner) (stage--output "pkg_info" "-qP" owner)))
         (parts  (and path (uiop:split-string path :separator '(#\,))))
         (port   (first parts)))
    (unless (and (stage--archive-token-p owner) (stage--notice-path-p port)
                 (every (lambda (part) (stage--archive-token-p
                                        (if (uiop:string-prefix-p "-" part) (subseq part 1) part)))
                        (rest parts)))
      (error "Invalid OpenBSD package identity for ~A: ~S ~S." file owner path))
    (multiple-value-bind (url release) (stage--openbsd-ports)
      (let* ((directory (merge-pathnames (format nil "ports/~A/" port) (uiop:getcwd)))
             (subpkg    (find-if (lambda (part) (uiop:string-prefix-p "-" part)) (rest parts)))
             (flavors   (remove subpkg (rest parts) :test #'equal))
             (actual    (apply #'stage--output
                               (append (list "env" (format nil "FLAVOR=~{~A~^ ~}" flavors))
                                       (when subpkg (list (format nil "SUBPACKAGE=~A" subpkg)))
                                       (list "make" "-C" directory "show-indexed=FULLPKGNAME" "show-indexed"
                                             (format nil "PORTSDIR=~A" (merge-pathnames "ports/" (uiop:getcwd))))))))
        (unless (equal owner actual)
          (error "OpenBSD ~A package ~A does not match release port ~A: ~A." release owner path actual))
        (values owner port (format nil "~A#ports/~A/distinfo" url port) (merge-pathnames "distinfo" directory))))))

(defun stage--bsd-distfile-url (archive)
  "Return the distro distfile mirror URL for a BSD ARCHIVE."
  (concatenate 'string
               (ecase *stage-abi*
                   (freebsd
                    "https://pkg.FreeBSD.org/ports-distfiles/")
                   (netbsd
                    "https://cdn.NetBSD.org/pub/pkgsrc/distfiles/")
                   (openbsd
                    "https://ftp.openbsd.org/pub/OpenBSD/distfiles/"))
               archive))

(defun stage--bsd-notice-members (upstream archive)
  "Return the notice members for UPSTREAM in the checksum-verified ARCHIVE."
  (cond
    ((equal upstream "pcre2")
     (if (equal (file-namestring archive) "pcre2-10.44.tar.gz")
         '("AUTHORS" "LICENCE")
         '("AUTHORS.md" "LICENCE.md" "deps/sljit/LICENSE")))
    (t
     (rest (or (assoc upstream *stage--bsd-notice-members* :test #'equal)
               (assoc upstream *stage--notice-members* :test #'equal))))))

(defun stage--bsd-license (file)
  "Install the verified source notices for the BSD package that provides FILE."
  (multiple-value-bind (owner origin source distinfo)
      (ecase *stage-abi*
        (freebsd
         (stage--freebsd-port file))
        (netbsd
         (stage--netbsd-port file))
        (openbsd
         (stage--openbsd-port file)))
    (let* ((upstream    (stage--bsd-upstream origin))
           (destination (merge-pathnames (format nil "~(~A~)/~A/" *stage-abi* owner) "stage/share/aui/licenses/"))
           (provenance  (merge-pathnames "SOURCE" destination)))
      (unless (probe-file provenance)
        (unless distinfo
          (setf distinfo "native-notice.distinfo")
          (stage--notice-fetch source distinfo))
        (let ((algorithm (if (eq *stage-abi* 'netbsd) "sha512" "sha256")))
          (multiple-value-bind (archive expected) (stage--bsd-distfile distinfo upstream algorithm)
            (let* ((members (stage--bsd-notice-members upstream archive))
                   (url     (stage--bsd-distfile-url archive))
                   (target  "native-notice.tar"))
              (unless members
                (error "No verified BSD notice recipe for ~A, port ~A." owner origin))
              (stage--notice-fetch url target)
              (let ((digest (if (eq *stage-abi* 'openbsd)
                                (stage--output "sha256" "-bq" target)
                                (stage--notice-checksum algorithm target))))
                (unless (string= expected digest)
                  (error "Incorrect ~A for ~A." algorithm url)))
              (stage--notice-install-archive target members destination)
              (stage--notice-write provenance
                                   (format nil "package=~A~%port=~A~%distinfo=~A~%archive=~A~%~A=~A"
                                           owner origin source url algorithm expected))
              (delete-file target))))))))
