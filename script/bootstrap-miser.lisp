;;;; -- Fetch and Patch Autolith Dependencies for Miser --

(load (merge-pathnames "miser-env.lisp" *load-truename*))

(defun bootstrap-miser--read-file (pathname)
  "Return the full contents of PATHNAME as a string."
  (with-open-file (stream pathname :direction ':input :external-format ':utf-8)
    (let ((text (make-string (file-length stream))))
      (subseq text 0 (read-sequence text stream)))))

(defun bootstrap-miser--extract-between (text start-marker end-marker start)
  "Find START-MARKER at or after START and return (VALUES SUBSTRING NEXT-INDEX)."
  (let ((begin (search start-marker text :start2 start)))
    (when begin
      (let* ((content-start (+ begin (length start-marker)))
             (end           (search end-marker text :start2 content-start)))
        (when end
          (values (subseq text content-start end)
                  (+ end (length end-marker))))))))

(defun bootstrap-miser--parse-sources-nix (pathname)
  "Parse locked Quicklisp tarballs and GitHub repositories from nix/sources.nix.

Return two values: a list of (NAME URL) Quicklisp entries and a list of
(NAME OWNER REPO REV) GitHub entries."
  (let ((text     (bootstrap-miser--read-file pathname))
        (ql-list  nil)
        (git-list nil)
        (position 0))
    (loop
      (let ((url-pos (search "url = \"" text :start2 position))
            (gh-pos  (search "github = {" text :start2 position)))
        (cond
          ((and (null url-pos) (null gh-pos))
           (return))
          ((and url-pos (or (null gh-pos) (< url-pos gh-pos)))
           (multiple-value-bind (url next-pos)
               (bootstrap-miser--extract-between text "url = \"" "\"" url-pos)
             (when (and url (search "beta.quicklisp.org/archive/" url))
               (let* ((marker "/archive/")
                      (after  (+ (search marker url) (length marker)))
                      (slash  (position #\/ url :start after))
                      (name   (and slash (subseq url after slash))))
                 (when (and name (not (assoc name ql-list :test #'string=)))
                   (push (list name url) ql-list))))
             (setf position (or next-pos (length text)))))
          (t
           (let ((block-end (or (search "};" text :start2 gh-pos) (length text))))
             (multiple-value-bind (owner)
                 (bootstrap-miser--extract-between text "owner = \"" "\"" gh-pos)
               (multiple-value-bind (repo)
                   (bootstrap-miser--extract-between text "repo = \"" "\"" gh-pos)
                 (multiple-value-bind (rev)
                     (bootstrap-miser--extract-between text "rev = \"" "\"" gh-pos)
                   (when (and owner repo rev
                              (not (assoc repo git-list :test #'string=)))
                     (push (list repo owner repo rev) git-list)))))
             (setf position block-end))))))
    (values (nreverse ql-list) (nreverse git-list))))

(defun bootstrap-miser--miser-provided-names (miser-root)
  "Return the lowercase names of libraries that have a patched miser-* copy in Miser."
  (let ((libs (merge-pathnames "build/libraries/" miser-root)))
    (loop for dir in (uiop:subdirectories libs)
          for name = (first (last (pathname-directory dir)))
          when (and (> (length name) 6) (string= name "miser-" :end1 6))
            collect (subseq name 6))))

(defun bootstrap-miser--apply-patch (directory patch-file)
  "Apply PATCH-FILE in DIRECTORY if it has not already been applied."
  (when (probe-file patch-file)
    (let ((native-dir   (uiop:native-namestring directory))
          (native-patch (uiop:native-namestring patch-file)))
      (multiple-value-bind (out err reverse-status)
          (uiop:run-program (list "git" "-C" native-dir "apply" "--reverse" "--check" native-patch)
                            :output ':string :error-output ':string :ignore-error-status t)
        (declare (ignore out err))
        (unless (zerop reverse-status)
          (uiop:run-program (list "git" "-C" native-dir "apply" native-patch)
                            :output *standard-output* :error-output *error-output*)
          (format t "  patched ~A~%" (file-namestring patch-file)))))))

(defun bootstrap-miser--git-head (directory)
  "Return the current HEAD commit SHA of DIRECTORY, or NIL."
  (multiple-value-bind (output error-output status)
      (uiop:run-program (list "git" "-C" (uiop:native-namestring directory) "rev-parse" "HEAD")
                        :output ':string :error-output ':string :ignore-error-status t)
    (declare (ignore error-output))
    (when (zerop status)
      (string-trim '(#\Space #\Tab #\Newline #\Return) output))))

(defun bootstrap-miser--fetch-git (target owner repo rev patch-file)
  "Clone or update OWNER/REPO at REV into TARGET and apply PATCH-FILE if present."
  (let ((url         (format nil "https://github.com/~A/~A.git" owner repo))
        (native-dir  (uiop:native-namestring target))
        (current-rev (and (uiop:directory-exists-p target)
                          (bootstrap-miser--git-head target))))
    (unless (and current-rev (string-equal current-rev rev))
      (cond
        ((uiop:directory-exists-p target)
         (uiop:run-program (list "git" "-C" native-dir "checkout" "-q" "--" ".")
                           :output *standard-output* :error-output *error-output*)
         (uiop:run-program (list "git" "-C" native-dir "clean" "-fdq")
                           :output *standard-output* :error-output *error-output*))
        (t
         (ensure-directories-exist target)
         (uiop:run-program (list "git" "init" "-q" native-dir)
                           :output *standard-output* :error-output *error-output*)))
      (uiop:run-program (list "git" "-C" native-dir
                              "fetch" "--quiet" "--depth" "1" url rev)
                        :output *standard-output* :error-output *error-output*)
      (uiop:run-program (list "git" "-C" native-dir
                              "checkout" "--quiet" "FETCH_HEAD")
                        :output *standard-output* :error-output *error-output*)
      (format t "fetched git ~A (~A)~%" repo (subseq rev 0 (min 10 (length rev))))))
  (bootstrap-miser--apply-patch target patch-file))

(defun bootstrap-miser--fetch-ql (target name url patch-file)
  "Download and unpack Quicklisp archive URL into TARGET and apply PATCH-FILE."
  (unless (uiop:directory-exists-p target)
    (let* ((tmp-root (merge-pathnames (format nil "miser-ql-~A/" name) (uiop:temporary-directory)))
           (archive  (merge-pathnames "archive.tgz" tmp-root)))
      (ensure-directories-exist archive)
      (unwind-protect
           (progn
             (uiop:run-program (list "curl" "-fsSL" url "-o" (uiop:native-namestring archive))
                               :output *standard-output* :error-output *error-output*)
             (uiop:run-program (list "tar" "-xzf" (uiop:native-namestring archive)
                                     "-C" (uiop:native-namestring tmp-root))
                               :output *standard-output* :error-output *error-output*)
             (let ((extracted (first (uiop:subdirectories tmp-root))))
               (unless extracted
                 (error "Quicklisp archive ~A contained no directory." url))
               (ensure-directories-exist target)
               (rename-file extracted target)
               (format t "fetched ql ~A~%" name)))
        (when (uiop:directory-exists-p tmp-root)
          (uiop:delete-directory-tree tmp-root :validate t :if-does-not-exist ':ignore)))))
  (bootstrap-miser--apply-patch target patch-file))

(multiple-value-bind (source-root miser-root)
    (autolith-miser-configure)
  (let* ((sources-nix (merge-pathnames "nix/sources.nix" source-root))
         (deps-root   (merge-pathnames ".miser-deps/" source-root))
         (ql-root     (merge-pathnames "ql/" deps-root))
         (git-root    (merge-pathnames "git/" deps-root))
         (ql-patches  (merge-pathnames "ports/miser/patches/ql/" source-root))
         (git-patches (merge-pathnames "ports/miser/patches/git/" source-root))
         (provided    (bootstrap-miser--miser-provided-names miser-root)))
    (multiple-value-bind (ql-entries git-entries)
        (bootstrap-miser--parse-sources-nix sources-nix)
      (format t "Bootstrapping Miser dependencies (~D ql, ~D git)...~%"
              (length ql-entries) (length git-entries))
      (force-output)
      (dolist (entry ql-entries)
        (destructuring-bind (name url) entry
          (unless (member name provided :test #'string-equal)
            (bootstrap-miser--fetch-ql
             (merge-pathnames (format nil "~A/" name) ql-root)
             name url
             (merge-pathnames (format nil "~A.patch" name) ql-patches)))))
      (dolist (entry git-entries)
        (destructuring-bind (name owner repo rev) entry
          (unless (member name provided :test #'string-equal)
            (bootstrap-miser--fetch-git
             (merge-pathnames (format nil "~A/" name) git-root)
             owner repo rev
             (merge-pathnames (format nil "~A.patch" name) git-patches)))))
      (format t "Miser dependency bootstrap complete.~%")
      (force-output))))
