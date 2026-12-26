;;;; -- Nix Lisp Sources --

;;; Write nix/sources.nix, the Lisp dependency graph of the Nix package.
;;;
;;; Run from any directory after ./script/bootstrap changes qlfile.lock:
;;;
;;;   ./bin/autolith-runtime --script script/lock-nix-sources.lisp
;;;
;;; The graph comes from the qlot dists in .qlot, which ./script/bootstrap
;;; installs from qlfile.lock. Each dist records its releases and the
;;; dependencies of each system. The script follows the dependencies of the
;;; Autolith systems through those dists. It records the source, the systems
;;; and the dependencies of every release that it reaches. Nix evaluation
;;; fails while nix/sources.nix and qlfile.lock disagree.

(require :sb-md5)
(require :asdf)


;;;; -- Policy --

(defparameter *lock-nix-sources-github-prefix* "https://github.com/"
  "The URL prefix of every git source that the Nix package can fetch.")

(defparameter *lock-nix-sources-package-roots*
  '("autolith" "autolith/tui" "autolith/acp"
    "autolith-structural" "autolith-debug" "autolith-lsp" "autolith-emacs")
  "The Autolith systems that the Nix package builds.")

(defparameter *lock-nix-sources-test-roots*
  '("autolith/repository-tests")
  "The Autolith systems that the flake checks build in addition to the package.")


;;;; -- Types --

(defstruct (lock-nix-sources-system (:conc-name lock-nix-sources-system-))
  "A system that a qlot dist provides."
  (name         "" :type string)
  (release      "" :type string)
  (dist         "" :type string)
  (file         "" :type string)
  (dependencies '() :type list)
  (preference   0 :type integer))

(defstruct (lock-nix-sources-release (:conc-name lock-nix-sources-release-))
  "A release that a qlot dist provides, with the fields of its releases.txt line."
  (name   "" :type string)
  (dist   "" :type string)
  (url    "" :type string)
  (md5    "" :type string)
  (prefix "" :type string))


;;;; -- Public Functions --

(defun lock-nix-sources-main ()
  "Write nix/sources.nix for the checkout that holds this script."
  (let* ((source-root   (uiop:pathname-parent-directory-pathname
                         (uiop:pathname-directory-pathname *load-truename*)))
         (lock-pathname (merge-pathnames "qlfile.lock" source-root))
         (lock          (lock-nix-sources--read-lock lock-pathname))
         (dists-root    (merge-pathnames ".qlot/dists/" source-root)))
    (lock-nix-sources--check-dists lock dists-root)
    (asdf:initialize-source-registry '(:source-registry :ignore-inherited-configuration))
    (load (merge-pathnames ".qlot/setup.lisp" source-root))
    (load (merge-pathnames "script/roots.lisp" source-root))
    (asdf:load-asd (merge-pathnames "autolith.asd" source-root))
    (autolith-script-register-repository-lodes source-root)
    (multiple-value-bind (systems releases)
        (lock-nix-sources--read-dists dists-root)
      (let* ((test-roots    (append *lock-nix-sources-package-roots*
                                    *lock-nix-sources-test-roots*))
             (package-graph (lock-nix-sources--graph *lock-nix-sources-package-roots* systems))
             (test-graph    (lock-nix-sources--graph test-roots systems))
             (sources       (make-hash-table :test 'equal)))
        (dolist (release (lock-nix-sources--graph-releases test-graph))
          (setf (gethash release sources)
                (lock-nix-sources--source (gethash release releases) lock)))
        (with-open-file (stream (merge-pathnames "nix/sources.nix" source-root)
                                :direction         ':output
                                :if-exists         ':supersede
                                :if-does-not-exist ':create)
          (lock-nix-sources--write :stream        stream
                                   :lock-hash     (lock-nix-sources--file-sha256 lock-pathname)
                                   :package-graph package-graph
                                   :test-graph    test-graph
                                   :systems       systems
                                   :sources       sources))
        (format t "~&Wrote ~D releases to nix/sources.nix.~%" (hash-table-count sources))))))


;;;; -- Lock --

(defun lock-nix-sources--class-symbols (text)
  "Return (PACKAGE SYMBOL) name pairs for the :CLASS symbols in the lock TEXT."
  (let ((symbols '())
        (start   0))
    (loop
      (let ((class (search ":class " text :start2 start)))
        (unless class
          (return symbols))
        (let* ((name-start (+ class (length ":class ")))
               (colon      (position #\: text :start name-start))
               (end        (position-if (lambda (character)
                                          (member character '(#\Space #\Newline #\Tab)))
                                        text :start colon)))
          (pushnew (list (string-upcase (subseq text name-start colon))
                         (string-upcase (subseq text (1+ colon) end)))
                   symbols
                   :test #'equal)
          (setf start end))))))

(defun lock-nix-sources--read-lock (pathname)
  "Return the forms of the qlot lock at PATHNAME.

Each :CLASS symbol names a qlot package that this script does not load, so the
packages and their exported symbols are created before the forms are read."
  (let ((text (uiop:read-file-string pathname)))
    (loop for (package-name symbol-name) in (lock-nix-sources--class-symbols text)
          for package = (or (find-package package-name) (make-package package-name :use '()))
          do (export (intern symbol-name package) package))
    (with-input-from-string (stream text)
      (let ((*read-eval* nil))
        (loop for form = (read stream nil stream)
              until (eq form stream)
              collect form)))))

(defun lock-nix-sources--check-dists (lock dists-root)
  "Signal an error unless each entry of LOCK has an installed dist of the same version."
  (loop for (name . specification) in lock
        for distinfo = (merge-pathnames (format nil "~A/distinfo.txt" name) dists-root)
        for installed = (and (probe-file distinfo)
                             (lock-nix-sources--distinfo-version distinfo))
        unless (equal installed (getf specification :version))
          do (error "The qlot dist ~A is ~A, but qlfile.lock locks ~A. Run ./script/bootstrap."
                    name (or installed "missing") (getf specification :version))))

(defun lock-nix-sources--distinfo-version (pathname)
  "Return the version field of the qlot distinfo.txt at PATHNAME, or NIL."
  (loop for line in (uiop:read-file-lines pathname)
        when (uiop:string-prefix-p "version: " line)
          return (subseq line (length "version: "))))


;;;; -- Dists --

(defun lock-nix-sources--read-dists (dists-root)
  "Return the systems and the releases of the qlot dists below DISTS-ROOT.

The first value maps each system name to the system of the dist with the
highest preference, as qlot resolves it. The second value maps the name of
each release that provides a resolved system to that release."
  (let ((systems  (make-hash-table :test 'equal))
        (releases (make-hash-table :test 'equal)))
    (dolist (directory (uiop:subdirectories dists-root))
      (let ((dist       (first (last (pathname-directory directory))))
            (preference (parse-integer (uiop:read-file-string
                                        (merge-pathnames "preference.txt" directory)))))
        (dolist (fields (lock-nix-sources--table (merge-pathnames "systems.txt" directory)))
          (destructuring-bind (release file name &rest dependencies) fields
            (let ((known (gethash name systems)))
              (when (or (null known)
                        (> preference (lock-nix-sources-system-preference known)))
                (setf (gethash name systems)
                      (make-lock-nix-sources-system :name         name
                                                    :release      release
                                                    :dist         dist
                                                    :file         file
                                                    :dependencies dependencies
                                                    :preference   preference))))))))
    (loop for system being the hash-values of systems
          for name = (lock-nix-sources-system-release system)
          for dist = (lock-nix-sources-system-dist system)
          for known = (gethash name releases)
          do (cond
               ((null known)
                (setf (gethash name releases)
                      (lock-nix-sources--find-release :dists-root dists-root
                                                      :dist       dist
                                                      :name       name)))
               ((string/= dist (lock-nix-sources-release-dist known))
                (error "The release ~A comes from both the ~A and the ~A dists."
                       name dist (lock-nix-sources-release-dist known)))))
    (values systems releases)))

(defun lock-nix-sources--find-release (&key dists-root dist name)
  "Return the release NAME from the releases.txt of DIST below DISTS-ROOT."
  (let ((fields (find name (lock-nix-sources--table
                            (merge-pathnames (format nil "~A/releases.txt" dist) dists-root))
                      :key #'first :test #'string=)))
    (unless fields
      (error "The qlot dist ~A lists no release ~A." dist name))
    (destructuring-bind (release url size md5 sha1 prefix &rest files) fields
      (declare (ignore size sha1 files))
      (make-lock-nix-sources-release :name   release
                                     :dist   dist
                                     :url    url
                                     :md5    md5
                                     :prefix prefix))))

(defun lock-nix-sources--table (pathname)
  "Return the fields of each line of the Quicklisp table at PATHNAME, without comments."
  (loop for line in (uiop:read-file-lines pathname)
        unless (or (zerop (length line)) (char= (char line 0) #\#))
          collect (remove "" (uiop:split-string line :separator " ") :test #'string=)))


;;;; -- Graph --

(defun lock-nix-sources--graph (roots systems)
  "Return a hash table that maps each release to the systems that ROOTS reach in it.

ROOTS name core and repository lode systems, whose dependencies come from their
ASDF manifests. Every other system comes from the resolved qlot dists in SYSTEMS."
  (let ((graph   (make-hash-table :test 'equal))
        (visited (make-hash-table :test 'equal)))
    (labels ((visit (name)
               (unless (or (gethash name visited)
                           (lock-nix-sources--builtin-system-p name))
                 (setf (gethash name visited) t)
                 (if (lock-nix-sources--autolith-system-p name)
                     (mapc #'visit (lock-nix-sources--autolith-dependencies name))
                     (let ((system (gethash name systems)))
                       (unless system
                         (error "No qlot dist provides the system ~A." name))
                       (pushnew name (gethash (lock-nix-sources-system-release system) graph)
                                :test #'string=)
                       (mapc #'visit (lock-nix-sources-system-dependencies system)))))))
      (mapc #'visit roots))
    (loop for release being the hash-keys of graph
          do (setf (gethash release graph)
                   (sort (gethash release graph) #'string<))
             (lock-nix-sources--check-system-files :release release
                                                   :names   (gethash release graph)
                                                   :systems systems))
    graph))

(defun lock-nix-sources--graph-releases (graph)
  "Return the keys of GRAPH, a release or build unit table, sorted."
  (sort (loop for release being the hash-keys of graph collect release) #'string<))

(defun lock-nix-sources--cyclic-releases (graph systems)
  "Return the releases of GRAPH that depend on themselves through other releases.

ASDF systems never form a cycle, but the releases that hold them can."
  (let ((edges (make-hash-table :test 'equal)))
    (loop for release being the hash-keys of graph
          do (setf (gethash release edges)
                   (lock-nix-sources--dependency-units :names   (gethash release graph)
                                                       :systems systems
                                                       :split   '()
                                                       :exclude release)))
    (loop for release in (lock-nix-sources--graph-releases graph)
          when (lock-nix-sources--reaches-p :from release :to release :edges edges)
            collect release)))

(defun lock-nix-sources--reaches-p (&key from to edges)
  "Return T if a path of one or more EDGES leads from FROM to TO."
  (let ((visited (make-hash-table :test 'equal)))
    (labels ((visit (node)
               (dolist (next (gethash node edges) nil)
                 (cond
                   ((string= next to)
                    (return-from lock-nix-sources--reaches-p t))
                   ((not (gethash next visited))
                    (setf (gethash next visited) t)
                    (visit next))))))
      (visit from)
      nil)))

(defun lock-nix-sources--unit-name (name systems split)
  "Return the name of the build unit of the system NAME.

A unit is a whole release, unless the release is in SPLIT. A release in SPLIT
builds one unit for each .asd file, named after the file."
  (let ((system (gethash name systems)))
    (if (member (lock-nix-sources-system-release system) split :test #'string=)
        (lock-nix-sources-system-file system)
        (lock-nix-sources-system-release system))))

(defun lock-nix-sources--units (graph systems split)
  "Return a hash table that maps each build unit of GRAPH to its systems."
  (let ((units (make-hash-table :test 'equal)))
    (loop for names being the hash-values of graph
          do (dolist (name names)
               (let ((unit (lock-nix-sources--unit-name name systems split)))
                 (when (and (gethash unit units)
                            (string/= (lock-nix-sources-system-release (gethash name systems))
                                      (lock-nix-sources--unit-release (gethash unit units)
                                                                      systems)))
                   (error "Two releases have a build unit named ~A." unit))
                 (push name (gethash unit units)))))
    (loop for unit being the hash-keys of units
          do (setf (gethash unit units) (sort (gethash unit units) #'string<)))
    units))

(defun lock-nix-sources--unit-release (names systems)
  "Return the release that holds the systems NAMES of one build unit."
  (lock-nix-sources-system-release (gethash (first names) systems)))

(defun lock-nix-sources--dependency-units (&key names systems split exclude)
  "Return the build units that the systems NAMES load, without the unit EXCLUDE.

Autolith systems in NAMES contribute the units of their own dependencies."
  (let ((dependencies '()))
    (labels ((add (name)
               (cond
                 ((lock-nix-sources--builtin-system-p name))
                 ((lock-nix-sources--autolith-system-p name)
                  (mapc #'add (lock-nix-sources--autolith-dependencies name)))
                 (t
                  (let ((unit (lock-nix-sources--unit-name name systems split)))
                    (unless (equal unit exclude)
                      (pushnew unit dependencies :test #'string=)))))))
      (dolist (name names)
        (if (lock-nix-sources--autolith-system-p name)
            (mapc #'add (lock-nix-sources--autolith-dependencies name))
            (mapc #'add (lock-nix-sources-system-dependencies (gethash name systems))))))
    (sort dependencies #'string<)))

(defun lock-nix-sources--check-acyclic (units systems split)
  "Signal an error if a build unit of UNITS depends on itself."
  (let ((edges (make-hash-table :test 'equal)))
    (loop for unit being the hash-keys of units
          do (setf (gethash unit edges)
                   (lock-nix-sources--dependency-units :names   (gethash unit units)
                                                       :systems systems
                                                       :split   split
                                                       :exclude unit)))
    (loop for unit being the hash-keys of units
          when (lock-nix-sources--reaches-p :from unit :to unit :edges edges)
            do (error "The build unit ~A depends on itself." unit))))

(defun lock-nix-sources--autolith-dependencies (name)
  "Return the names of the systems that the Autolith system NAME depends on here."
  (let ((dependencies '()))
    (labels ((collect (specification)
               (cond
                 ((and (consp specification) (eq (first specification) ':feature))
                  (when (uiop:featurep (second specification))
                    (collect (third specification))))
                 ((and (consp specification) (eq (first specification) ':version))
                  (collect (second specification)))
                 ((consp specification)
                  (error "The dependency ~S of ~A has no Nix mapping." specification name))
                 (t
                  (push (asdf:coerce-name specification) dependencies)))))
      (mapc #'collect (asdf:system-depends-on (asdf:find-system name))))
    (nreverse dependencies)))

(defun lock-nix-sources--check-system-files (&key release names systems)
  "Signal an error if a system of RELEASE is in a file that NAMES omit.

The Nix builder keeps only the .asd files named after the systems it builds."
  (dolist (name names)
    (let ((file (lock-nix-sources-system-file (gethash name systems))))
      (unless (member file names :test #'string=)
        (error "The system ~A of ~A is in ~A.asd, which no built system names."
               name release file)))))

(defun lock-nix-sources--autolith-system-p (name)
  "Return T if NAME belongs to a packaged core or repository lode system."
  (if (some (lambda (root)
              (or (string= name root)
                  (uiop:string-prefix-p (concatenate 'string root "/") name)))
            *lock-nix-sources-package-roots*)
      t
      nil))

(defun lock-nix-sources--builtin-system-p (name)
  "Return T if SBCL provides the system NAME without a qlot dist."
  (if (or (member name '("asdf" "uiop") :test #'string=)
          (uiop:string-prefix-p "sb-" name))
      t
      nil))


;;;; -- Sources --

(defun lock-nix-sources--source (release lock)
  "Return the Nix source fields of RELEASE as a plist.

A git release has :OWNER, :REPOSITORY, :REV and :HASH. A Quicklisp release has
:URL and :HASH. Both have :VERSION."
  (let ((entry (rest (assoc (lock-nix-sources-release-dist release) lock :test #'string=))))
    (if (and entry (string= (symbol-name (getf entry :class)) "SOURCE-GIT"))
        (lock-nix-sources--git-source (getf entry :initargs))
        (lock-nix-sources--archive-source release))))

(defun lock-nix-sources--git-source (initargs)
  "Return the Nix source fields of the locked git source with INITARGS."
  (let ((rev (getf initargs :ref)))
    (multiple-value-bind (owner repository)
        (lock-nix-sources--github-repository (getf initargs :remote-url))
      (format t "~&Hashing ~A/~A at ~A.~%" owner repository rev)
      (finish-output)
      (list :version    (format nil "git-~A" (subseq rev 0 12))
            :owner      owner
            :repository repository
            :rev        rev
            :hash       (lock-nix-sources--json-string
                         (lock-nix-sources--nix
                          (list "flake" "prefetch" "--json"
                                (format nil "github:~A/~A/~A" owner repository rev)))
                         "hash")))))

(defun lock-nix-sources--archive-source (release)
  "Return the Nix source fields of the Quicklisp archive of RELEASE."
  (let ((url    (lock-nix-sources-release-url release))
        (name   (lock-nix-sources-release-name release))
        (prefix (lock-nix-sources-release-prefix release)))
    (format t "~&Hashing ~A.~%" url)
    (finish-output)
    (list :version (if (uiop:string-prefix-p (format nil "~A-" name) prefix)
                       (subseq prefix (1+ (length name)))
                       prefix)
          :url     url
          :hash    (lock-nix-sources--archive-hash url (lock-nix-sources-release-md5 release)))))

(defun lock-nix-sources--github-repository (url)
  "Return the owner and the repository of the GitHub URL as two values."
  (let ((prefix *lock-nix-sources-github-prefix*))
    (unless (and (uiop:string-prefix-p prefix url)
                 (uiop:string-suffix-p url ".git"))
      (error "The Nix package fetches only GitHub sources, not ~A." url))
    (let* ((path  (subseq url (length prefix) (- (length url) (length ".git"))))
           (slash (position #\/ path)))
      (values (subseq path 0 slash) (subseq path (1+ slash))))))

(defun lock-nix-sources--archive-hash (url md5)
  "Return the SRI hash of the unpacked archive at URL after a check against MD5.

The MD5 comes from the qlot dist, so the hashed archive is the one that qlot
installed. The archive is checked as a file and hashed as the unpacked tree
that fetchzip builds."
  (let* ((output     (lock-nix-sources--nix (list "store" "prefetch-file" "--json"
                                                  "--hash-type" "sha256" url)))
         (store-path (lock-nix-sources--json-string output "storePath"))
         (actual     (format nil "~(~{~2,'0x~}~)"
                             (coerce (sb-md5:md5sum-file store-path) 'list))))
    (unless (string= actual md5)
      (error "The archive ~A has the MD5 ~A, but the qlot dist records ~A." url actual md5))
    (lock-nix-sources--json-string
     (lock-nix-sources--nix (list "flake" "prefetch" "--json" (format nil "tarball+~A" url)))
     "hash")))

(defun lock-nix-sources--file-sha256 (pathname)
  "Return the hexadecimal SHA-256 of the file at PATHNAME."
  (string-trim '(#\Newline)
               (lock-nix-sources--nix (list "hash" "file" "--type" "sha256" "--base16"
                                            (namestring pathname)))))

(defun lock-nix-sources--nix (arguments)
  "Run nix with ARGUMENTS and return its standard output."
  (uiop:run-program (list* "nix" "--extra-experimental-features" "nix-command flakes" arguments)
                    :output       ':string
                    :error-output ':interactive))

(defun lock-nix-sources--json-string (json key)
  "Return the string value of KEY in the flat JSON object text JSON."
  (let* ((marker (format nil "\"~A\":\"" key))
         (start  (search marker json)))
    (unless start
      (error "The nix output has no ~A: ~A" key json))
    (let ((value-start (+ start (length marker))))
      (subseq json value-start (position #\" json :start value-start)))))


;;;; -- Output --

(defun lock-nix-sources--write (&key stream lock-hash package-graph test-graph systems sources)
  "Write the Nix expression of the two graphs to STREAM.

The releases attribute set holds the build units of the package graph. The
testReleases attribute set holds each unit of the test graph that is absent
from the package graph or that builds other systems there. Both graphs split
the releases that are in a cycle of the test graph."
  (let* ((split         (lock-nix-sources--cyclic-releases test-graph systems))
         (package-units (lock-nix-sources--units package-graph systems split))
         (test-units    (lock-nix-sources--units test-graph systems split)))
    (lock-nix-sources--check-acyclic test-units systems split)
    (format stream "# Generated by script/lock-nix-sources.lisp from qlfile.lock. Do not edit.~%{~%")
    (format stream "  lock = \"~A\";~%" lock-hash)
    (lock-nix-sources--write-list stream "packageLibs"
                                  (lock-nix-sources--dependency-units
                                   :names   *lock-nix-sources-package-roots*
                                   :systems systems
                                   :split   split
                                   :exclude nil))
    (lock-nix-sources--write-list stream "testLibs"
                                  (lock-nix-sources--dependency-units
                                   :names   *lock-nix-sources-test-roots*
                                   :systems systems
                                   :split   split
                                   :exclude nil))
    (format stream "  releases = {~%")
    (dolist (unit (lock-nix-sources--graph-releases package-units))
      (lock-nix-sources--write-unit :stream  stream
                                    :unit    unit
                                    :units   package-units
                                    :systems systems
                                    :split   split
                                    :sources sources))
    (format stream "  };~%  testReleases = {~%")
    (dolist (unit (lock-nix-sources--graph-releases test-units))
      (unless (equal (gethash unit package-units) (gethash unit test-units))
        (lock-nix-sources--write-unit :stream  stream
                                      :unit    unit
                                      :units   test-units
                                      :systems systems
                                      :split   split
                                      :sources sources)))
    (format stream "  };~%}~%")))

(defun lock-nix-sources--write-unit (&key stream unit units systems split sources)
  "Write the Nix attribute of the build UNIT of UNITS to STREAM.

SOURCES maps each release to its Nix source fields."
  (let* ((names  (gethash unit units))
         (source (gethash (lock-nix-sources--unit-release names systems) sources)))
    (format stream "    ~S = {~%      version = ~S;~%" unit (getf source :version))
    (if (getf source :rev)
        (format stream "      github = {~%        owner = ~S;~%        repo = ~S;~%        rev = ~S;~%        hash = ~S;~%      };~%"
                (getf source :owner) (getf source :repository)
                (getf source :rev) (getf source :hash))
        (format stream "      url = ~S;~%      hash = ~S;~%"
                (getf source :url) (getf source :hash)))
    (lock-nix-sources--write-list stream "systems" names :indent 6)
    (lock-nix-sources--write-list stream "lispLibs"
                                  (lock-nix-sources--dependency-units :names   names
                                                                      :systems systems
                                                                      :split   split
                                                                      :exclude unit)
                                  :indent 6)
    (format stream "    };~%")))

(defun lock-nix-sources--write-list (stream name strings &key (indent 2))
  "Write the Nix list attribute NAME of STRINGS to STREAM at INDENT spaces."
  (format stream "~vA~A = [~{ ~S~} ];~%" indent "" name strings))

(lock-nix-sources-main)
