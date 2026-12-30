(in-package #:autolith)

;;;; -- Mandatory Tool Path Policy --

(defparameter *tool-path-blacklist* nil
  "Absolute directory pathnames or namestrings denied to native tools.

Configure this process-wide policy in trusted init.lisp. A leading ~/ expands
against the user's home directory. Full-access approval does not override it.
The server also requests kernel enforcement before starting extensions.")

(defvar *protected-folder-policy* ':uninitialized
  "The folder configuration at server startup, or :UNINITIALIZED before startup.")

(defvar *protected-folder-targets* nil
  "Configured roots with the canonical path and directory identity observed at startup.")

(defvar *protected-folder-warning* nil
  "The client warning if the server could not install the kernel policy.")

(-> tool-path-blacklist--directory ((or pathname string)) pathname)
(defun tool-path-blacklist--directory (entry)
  "Parse ENTRY as a native directory without interpreting Lisp pathname wildcards."
  (let* ((text (cond
                 ((and (stringp entry) (string= entry "~"))
                  (uiop:native-namestring (user-homedir-pathname)))
                 ((and (stringp entry) (uiop:string-prefix-p "~/" entry))
                  (concatenate 'string (uiop:native-namestring (user-homedir-pathname)) (subseq entry 2)))
                 ((pathnamep entry)
                  (uiop:native-namestring entry))
                 (t
                  entry)))
         (path (uiop:parse-native-namestring text)))
    (if (uiop:directory-pathname-p path)
        path
        (uiop:parse-native-namestring (concatenate 'string text "/")))))

(-> tool-path-blacklist--roots () list)
(defun tool-path-blacklist--roots ()
  "Validate and expand the configured directory roots without resolving links."
  (unless (and (proper-list-p *tool-path-blacklist*)
               (every (lambda (root) (typep root '(or non-empty-string pathname)))
                      *tool-path-blacklist*))
    (error 'configuration-error
           :message "The tool path blacklist must be a proper list of directory pathnames or nonempty strings."))
  (mapcar (lambda (root)
            (let ((directory (tool-path-blacklist--directory root)))
              (unless (uiop:absolute-pathname-p directory)
                (error 'configuration-error
                       :message "Tool path blacklist directories must be absolute (or begin with ~/)."))
              directory))
          *tool-path-blacklist*))

(-> tool-path-blacklist--match-p (list vector function &key (:recursive-p boolean)) boolean)
(defun tool-path-blacklist--match-p (tokens input test &key recursive-p)
  "Match TOKENS against INPUT. A star consumes any number of elements.
For recursive requests, accept any prefix of a possible match."
  ;; Track reachable input offsets instead of backtracking through adjacent stars.
  (let ((offsets '(0))
        (size    (length input)))
    (dolist (token tokens)
      (unless offsets
        (return-from tool-path-blacklist--match-p nil))
      (when (and recursive-p (member size offsets))
        (return-from tool-path-blacklist--match-p t))
      (setf offsets
            (if (eq token ':star)
                (loop for index from (first offsets) to size collect index)
                (loop for index in offsets
                      when (and (< index size) (funcall test token (aref input index)))
                        collect (1+ index)))))
    (and (member size offsets) t)))

(-> tool-path-blacklist--character-p ((or string character) character) boolean)
(defun tool-path-blacklist--character-p (token character)
  "Match CHARACTER against a literal, a question mark or a bracket class."
  (if (characterp token)
      (or (char= token #\?) (char= token character))
      (let* ((negative (char= (char token 0) #\!))
             (found
               (loop for index from (if negative 1 0) below (length token)
                     for start = (char token index)
                     thereis (if (and (< (+ index 2) (length token))
                                      (char= (char token (1+ index)) #\-))
                                 (char<= start character (char token (incf index 2)))
                                 (char= start character)))))
        (not (eq negative found)))))

(-> tool-path-blacklist--component-p (string t) boolean)
(defun tool-path-blacklist--component-p (pattern name)
  "Match a single component of a glob against NAME."
  (when (stringp name)
    (let ((tokens
            (loop for index from 0 below (length pattern)
                  for character = (char pattern index)
                  for end = (and (char= character #\[) (position #\] pattern :start (1+ index)))
                  collect (cond
                            ((char= character #\*)
                             ':star)
                            ((and end (> end (1+ index)))
                             (prog1 (subseq pattern (1+ index) end)
                               (setf index end)))
                            (t
                             character)))))
      (tool-path-blacklist--match-p tokens name #'tool-path-blacklist--character-p))))

(-> tool-path-blacklist--split (pathname (or pathname string)) (values pathname list))
(defun tool-path-blacklist--split (root entry)
  "Return the literal prefix of ROOT and the component patterns from string ENTRY."
  (let* ((parts (pathname-directory root))
         (start (and (stringp entry)
                     (position-if (lambda (part)
                                    (and (stringp part) (find-if (lambda (char) (find char "*?[")) part)))
                                  parts))))
    (if start
        (values (make-pathname :directory (subseq parts 0 start) :defaults root)
                (loop for part in (nthcdr start parts)
                      unless (stringp part)
                        do (error 'configuration-error :message "Use directory names after a folder wildcard.")
                      collect (if (string= part "**") ':star part)))
        (values root nil))))

(-> tool-path-blacklist--covers-p (pathname pathname list &key (:recursive-p boolean)) boolean)
(defun tool-path-blacklist--covers-p (path prefix patterns &key recursive-p)
  "Return whether PATH falls under PREFIX and PATTERNS or its tree could contain a match."
  (let* ((directory     (tool-path-blacklist--directory path))
         (directory-key (uiop:native-namestring directory))
         (prefix-key    (uiop:native-namestring prefix)))
    (or (and recursive-p (uiop:string-prefix-p directory-key prefix-key))
        (and (uiop:string-prefix-p prefix-key directory-key)
             (tool-path-blacklist--match-p
              (append patterns '(:star))
              (coerce (nthcdr (length (pathname-directory prefix)) (pathname-directory directory)) 'vector)
              #'tool-path-blacklist--component-p :recursive-p recursive-p)))))

(-> tool-path-blacklist--directory-identity (pathname) t)
(defun tool-path-blacklist--directory-identity (path)
  "Return the identity of existing directory PATH, or NIL for an absent root."
  (let ((status (platform-path-status *platform* path :follow-links-p t)))
    (when (and status (eq (platform-file-status-kind status) ':directory))
      (platform-file-status-identity status))))

(-> tool-path-blacklist--ancestor-identities (pathname) list)
(defun tool-path-blacklist--ancestor-identities (path)
  "Return identities by distance from PATH, with NIL for files and missing directories."
  (let ((identities
          (loop for directory = (uiop:pathname-directory-pathname path)
                  then (uiop:pathname-parent-directory-pathname directory)
                collect (tool-path-blacklist--directory-identity directory)
                until (<= (length (pathname-directory directory)) 1))))
    (if (uiop:directory-pathname-p path)
        identities
        (cons nil identities))))

(-> tool-path-blacklist--native-targets () list)
(defun tool-path-blacklist--native-targets ()
  "Resolve roots and record their identities before the OS can hide them."
  (loop for root in (tool-path-blacklist--roots)
        for entry in *tool-path-blacklist*
        do (when (nth-value 1 (tool-path-blacklist--split root entry))
             (error 'configuration-error
                    :message "Use literal protected directories. Native policies cannot cover future glob matches."))
        collect (let* ((target   (platform-truename *platform* root))
                       (identity (and (uiop:directory-pathname-p target)
                                      (rest (pathname-directory target))
                                      (tool-path-blacklist--directory-identity target))))
                  (unless identity
                    (error 'configuration-error
                           :message "Protect an existing directory other than the filesystem root."))
                  (list root target identity))))

(-> tool-path-blacklist-activate () null)
(defun tool-path-blacklist-activate ()
  "Freeze the tool policy once and report unavailable kernel protection to clients."
  (cond
    ((eq *protected-folder-policy* ':uninitialized)
     (tool-path-blacklist--roots)
     (setf *protected-folder-targets* nil
           *protected-folder-warning* nil)
     (handler-case
         (let ((targets (tool-path-blacklist--native-targets)))
           (when targets
             (setf *protected-folder-targets* targets)
             (platform-protect-folders *platform* (remove-duplicates (mapcar #'second targets) :test #'equal))))
       ((or configuration-error platform-error file-error sb-posix:syscall-error cl-exec-sandbox:sandbox-error) (condition)
         (setf *protected-folder-warning*
               (format nil "Could not ~A: ~A~%Native tools enforce the blacklist, but commands, Lisp and extensions may access those folders. Fix the cause and restart the world server."
                       (if *protected-folder-targets*
                           "activate kernel protection for the configured folders"
                           "resolve the protected folders")
                       (bounded-string (princ-to-string condition) :limit 2000)))))
     (setf *protected-folder-policy* (mapcar (lambda (entry)
                                               (if (stringp entry)
                                                   (copy-seq entry)
                                                   entry))
                                             *tool-path-blacklist*)))
    ((not (equal *protected-folder-policy* *tool-path-blacklist*))
     (error 'configuration-error :message "Restart the world server to change protected folders.")))
  nil)

(-> tool-path-blacklist--through-link-p (pathname) boolean)
(defun tool-path-blacklist--through-link-p (path)
  "Return true if a component of PATH is a symbolic link, even if its target cannot be resolved."
  (let ((name (string-right-trim "/" (uiop:native-namestring path))))
    (loop for end = (position #\/ name :start 1) then (position #\/ name :start (1+ end))
          for component = (uiop:parse-native-namestring (subseq name 0 end))
          for status = (handler-case (platform-path-status *platform* component)
                         (platform-error () nil))
          thereis (and status (eq (platform-file-status-kind status) ':symbolic-link))
          while (and end status))))

(-> tool-path-blacklist-check
    (pathname &key (:recursive-p boolean)) pathname)
(defun tool-path-blacklist-check (path &key recursive-p)
  "Return canonical PATH unless a configured directory forbids it.

Check the requested spelling as well as its current canonical target, including
existing ancestors of missing leaves. Compare directory identities to recognize
filesystem aliases whose native spelling differs. With RECURSIVE-P also refuse
requested trees containing a denied root. Resolution failures propagate."
  (let ((roots (tool-path-blacklist--roots)))
    (labels ((deny (root)
               (error 'tool-path-blacklisted
                      :pathname path :root root
                      :message "No such file or directory.")))
      (let ((rules (mapcar (lambda (root entry)
                             (multiple-value-bind (prefix patterns) (tool-path-blacklist--split root entry)
                               ;; Match installed aliases before asking the OS to resolve PATH.
                               (let ((installed (assoc prefix *protected-folder-targets* :test #'equal)))
                                 (when (or (tool-path-blacklist--covers-p path prefix patterns :recursive-p recursive-p)
                                           (and installed
                                                (tool-path-blacklist--covers-p path (second installed) patterns
                                                                               :recursive-p recursive-p)))
                                   (deny root))
                                 (list root prefix patterns installed))))
                           roots *tool-path-blacklist*)))
        (let* ((canonical (handler-case (canonical-pathname path)
                            (file-operation-failed (condition)
                              ;; The kernel can prevent resolution of an alias. Do not
                              ;; expose its target or mask unrelated permission failures.
                              (if (and rules (tool-path-blacklist--through-link-p path))
                                  (deny nil)
                                  (error condition)))))
               (directory (when rules (tool-path-blacklist--directory canonical)))
               (targets
                 (loop for (root prefix patterns installed) in rules
                       for target = (or (second installed)
                                        (handler-case (tool-path-blacklist--directory (canonical-pathname prefix))
                                          (file-error () (deny root))))
                       when (or (tool-path-blacklist--covers-p canonical prefix patterns :recursive-p recursive-p)
                                (tool-path-blacklist--covers-p canonical target patterns :recursive-p recursive-p)
                                (tool-path-blacklist--covers-p path target patterns :recursive-p recursive-p))
                         do (deny root)
                       collect (list root target patterns (third installed))))
               (ancestors (when rules (tool-path-blacklist--ancestor-identities canonical))))
          (loop for (root target patterns installed-identity) in targets
                for identity = (or installed-identity
                                   (handler-case (tool-path-blacklist--directory-identity target)
                                     (platform-error () (deny root))))
                for depth = (and identity (position identity ancestors :test #'equal))
                when (and depth
                          (tool-path-blacklist--match-p
                           (append patterns '(:star))
                           (coerce (last (pathname-directory directory) depth) 'vector)
                           #'tool-path-blacklist--component-p :recursive-p recursive-p))
                  do (deny root))
          canonical)))))

(define-condition tool-path-blacklisted (tool-error)
  ((pathname
    :initarg       :pathname
    :reader        tool-path-blacklisted-pathname
    :type          pathname
    :documentation "The requested path refused by the mandatory folder policy.")
   (root
    :initarg       :root
    :reader        tool-path-blacklisted-root
    :type          (option pathname)
    :documentation "The matched root, or NIL if the OS prevented resolution."))
  (:default-initargs :code ':not-found)
  (:documentation "A tool path is denied independently of command permissions."))

(-> tool-path-visible-p (pathname &key (:recursive-p boolean)) boolean)
(defun tool-path-visible-p (path &key recursive-p)
  "Return true if PATH can be shown, or traversed unfiltered when RECURSIVE-P is true."
  (or (null *tool-path-blacklist*)
      (handler-case
          (progn (tool-path-blacklist-check path :recursive-p recursive-p) t)
        ((or tool-path-blacklisted file-error platform-error) ()
          nil))))

(-> tool-directory-entry-path (pathname string) pathname)
(defun tool-directory-entry-path (directory name)
  "Return the literal native pathname of NAME in DIRECTORY."
  (uiop:parse-native-namestring (concatenate 'string (uiop:native-namestring directory) name)))

(-> tool-visible-directory-names (pathname &key (:limit (integer 0))) (values list boolean))
(defun tool-visible-directory-names (directory &key (limit most-positive-fixnum))
  "Return up to LIMIT visible names in DIRECTORY and whether more visible entries exist."
  (unless *tool-path-blacklist*
    (return-from tool-visible-directory-names (platform-list-directory *platform* directory :limit limit)))
  ;; Grow the enumeration only when discarded names might hide a full page.
  (loop for bound = (1+ limit) then (* 2 bound)
        do (multiple-value-bind (names more-p) (platform-list-directory *platform* directory :limit bound)
             (let ((visible nil)
                   (count   0))
               (dolist (name names)
                 (when (tool-path-visible-p (tool-directory-entry-path directory name))
                   (when (= count limit)
                     (return-from tool-visible-directory-names (values (nreverse visible) t)))
                   (push name visible)
                   (incf count)))
               (unless more-p
                 (return (values (nreverse visible) nil)))))))
