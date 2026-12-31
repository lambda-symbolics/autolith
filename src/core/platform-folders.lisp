(in-package #:autolith)

;;;; -- Mandatory Process Policy --

#+(or linux darwin openbsd)
(-> posix--check-protection (integer string) integer)
#+(or linux darwin openbsd)
(defun posix--check-protection (result operation)
  "Return RESULT or signal a failed native protection OPERATION."
  (when (minusp result)
    (error 'platform-error :operation ':protect-folders
                           :message   (format nil "~A failed (errno ~D)." operation (sb-alien:get-errno))))
  result)

#+(or linux darwin openbsd)
(defmethod platform-protect-folders :around ((platform posix-platform) directories)
  "Close the private launcher if this process cannot install the mandatory policy."
  (let ((installed-p nil))
    (unwind-protect
         (progn
           #+(or darwin openbsd)
           (setf *platform-workspace-launcher* (cl-exec-sandbox:prepare-workspace-launcher directories))
           (call-next-method)
           (setf installed-p t))
      (when (and (not installed-p) *platform-workspace-launcher*)
        (cl-exec-sandbox:close-workspace-launcher *platform-workspace-launcher*)
        (setf *platform-workspace-launcher* nil))))
  nil)


;;;; -- Linux Landlock --

#+linux
(-> landlock--call (integer string &rest integer) integer)
#+linux
(defun landlock--call (number name &rest arguments)
  "Invoke Linux syscall NUMBER with word-sized ARGUMENTS and check the result."
  (destructuring-bind (&optional (a 0) (b 0) (c 0) (d 0)) arguments
    (posix--check-protection
     (sb-alien:alien-funcall
      (sb-alien:extern-alien "syscall" (function sb-alien:long sb-alien:long sb-alien:long
                                                sb-alien:long sb-alien:long sb-alien:long sb-alien:long))
      number a b c d 0)
     name)))

#+linux
(-> landlock--allow (integer integer integer) null)
#+linux
(defun landlock--allow (ruleset descriptor rights)
  "Grant RIGHTS in RULESET to the object pinned by DESCRIPTOR."
  ;; struct landlock_path_beneath_attr is a packed u64 followed by an s32.
  (sb-alien:with-alien ((rule (array sb-alien:unsigned-long-long 2)))
    (setf (sb-alien:deref rule 0) rights
          (sb-alien:deref rule 1) descriptor)
    (landlock--call 445 "landlock_add_rule" ruleset 1
                    (sb-sys:sap-int (sb-alien:alien-sap rule)) 0))
  nil)

#+linux
(defvar *landlock-ancestor-names* nil
  "The sibling names visible at installation under ancestors that Landlock cannot list.")

#+linux
(defmethod platform-list-directory ((platform posix-platform) pathname &key (limit most-positive-fixnum))
  "Return the installed names for Landlock ancestors and enumerate other directories normally."
  (let ((entry (assoc (uiop:native-namestring pathname) *landlock-ancestor-names* :test #'string=)))
    (if entry
        (let ((names (rest entry)))
          (values (subseq names 0 (min limit (length names))) (> (length names) limit)))
        (call-next-method))))

#+linux
(-> landlock--visit-siblings (list function) list)
#+linux
(defun landlock--visit-siblings (directories function)
  "Call FUNCTION on allowed sibling trees and return the visible names at each ancestor."
  (let ((ancestors nil))
    (labels ((visit (parent branches)
               (let ((names   (platform-list-directory *platform* (uiop:parse-native-namestring parent)))
                     (visible nil))
                 ;; A case-folded or missing component must never become an allowed sibling.
                 (unless (every (lambda (parts) (member (first parts) names :test #'string=)) branches)
                   (error 'platform-error :operation ':protect-folders
                                          :message   "A protected directory has no exact directory entry."))
                 (dolist (name names)
                   (let ((path  (concatenate 'string parent name))
                         (tails (loop for (part . tail) in branches
                                      when (string= name part) collect tail)))
                     (unless (member nil tails)
                       (push name visible)
                       (if tails
                           (visit (concatenate 'string path "/") tails)
                           (funcall function path)))))
                 (push (cons parent (nreverse visible)) ancestors))))
      (visit "/" (loop for directory in directories collect (rest (pathname-directory directory)))))
    ancestors))

#+linux
(-> landlock--prepare-rules (integer list integer) list)
#+linux
(defun landlock--prepare-rules (ruleset directories rights)
  "Pin the same sibling objects for the world and workspace commands. Return their ancestor listings."
  (let ((descriptors nil)
        (rules       nil))
    (unwind-protect
         (flet ((allow (path)
                  ;; O_PATH with O_NOFOLLOW opens the link itself. Only grant the resolved
                  ;; target if it has an independent entry in an allowed branch.
                  (let ((descriptor (sb-posix:open path (logior #o10000000 sb-posix:o-nofollow))))
                    (push descriptor descriptors)
                    (let ((mode (sb-posix:stat-mode (sb-posix:fstat descriptor))))
                      (unless (sb-posix:s-islnk mode)
                        ;; Files support execute, write, read, truncate and ioctl.
                        (let ((grant (if (sb-posix:s-isdir mode) rights #xc007)))
                          (landlock--allow ruleset descriptor grant)
                          (push (cons descriptor grant) rules)))))))
             (prog1 (landlock--visit-siblings directories #'allow)
               (setf *platform-workspace-launcher*
                     (cl-exec-sandbox:prepare-workspace-launcher
                      directories :landlock-rights rights :landlock-rules rules))))
      (mapc #'sb-posix:close descriptors))))

#+linux
(defmethod platform-protect-folders ((platform posix-platform) directories)
  "Synchronize the Landlock domain across all SBCL threads before starting tools."
  (let ((version (landlock--call 444 "Landlock ABI detection" 0 0 1)))
    (when (< version 8)
      (error 'platform-error :operation ':protect-folders
                             :message   "Protected folders require Landlock ABI 8 with thread synchronization."))
    ;; Handle filesystem rights through IOCTL_DEV and, from ABI 9, RESOLVE_UNIX.
    (sb-alien:with-alien ((rights sb-alien:unsigned-long-long (if (>= version 9) #x1ffff #xffff)))
      (let ((ruleset (landlock--call 444 "landlock_create_ruleset"
                                     (sb-sys:sap-int (sb-alien:alien-sap (sb-alien:addr rights))) 8 0)))
        (unwind-protect
             (let ((ancestors (landlock--prepare-rules ruleset directories rights)))
               ;; PR_SET_NO_NEW_PRIVS is propagated by LANDLOCK_RESTRICT_SELF_TSYNC.
               (posix--check-protection
                (sb-alien:alien-funcall
                 (sb-alien:extern-alien "prctl" (function sb-alien:int sb-alien:int sb-alien:long
                                                          sb-alien:long sb-alien:long sb-alien:long))
                 38 1 0 0 0)
                "prctl(PR_SET_NO_NEW_PRIVS)")
               (landlock--call 446 "landlock_restrict_self(TSYNC)" ruleset 8)
               (setf *landlock-ancestor-names* ancestors))
          (sb-posix:close ruleset)))))
  nil)


;;;; -- OpenBSD Unveil --

#+openbsd
(defmethod platform-protect-folders ((platform posix-platform) directories)
  "Lock the unveil table and carry it through exec with explicit exec promises."
  (flet ((unveil (path permissions)
           (posix--check-protection
            (sb-alien:alien-funcall
             (sb-alien:extern-alien "unveil" (function sb-alien:int sb-alien:c-string sb-alien:c-string))
             path permissions)
            "unveil")))
    (unveil "/" "rwxc")
    (dolist (directory directories)
      (unveil (string-right-trim "/" (uiop:native-namestring directory)) ""))
    (unveil nil nil))
  (let ((promises "stdio rpath wpath cpath fattr flock getpw proc exec prot_exec tty error inet dns unix sendfd recvfd"))
    (posix--check-protection
     (sb-alien:alien-funcall
      (sb-alien:extern-alien "pledge" (function sb-alien:int sb-alien:c-string sb-alien:c-string))
      promises promises)
     "pledge"))
  nil)


;;;; -- FreeBSD MAC and NetBSD kauth --

#+(or freebsd netbsd)
(defmethod platform-protect-folders ((platform posix-platform) directories)
  "Apply a mandatory kernel policy to this process and its descendants."
  (handler-case (#+freebsd cl-exec-sandbox:freebsd-protect-directories
                 #+netbsd cl-exec-sandbox:netbsd-protect-directories
                 directories)
    (cl-exec-sandbox:sandbox-error (condition)
      (error 'platform-error :operation ':protect-folders
                             :message   (princ-to-string condition)))))


;;;; -- macOS Seatbelt --

#+darwin
(-> seatbelt--folder-profile (list) string)
#+darwin
(defun seatbelt--folder-profile (directories)
  "Return a Seatbelt profile that denies access to DIRECTORIES and their contents."
  (with-output-to-string (stream)
    (write-line "(version 1) (allow default)" stream)
    (dolist (directory directories)
      ;; SBCL can print base strings as #A arrays. Seatbelt accepts only quoted paths.
      (write-string "(deny file-read* file-write* process-exec (subpath \"" stream)
      (loop for character across (string-right-trim "/" (uiop:native-namestring directory))
            do (when (< (char-code character) 32)
                 (error 'platform-error :operation ':protect-folders
                                        :message   "Seatbelt paths cannot contain control characters."))
               (when (member character '(#\\ #\"))
                 (write-char #\\ stream))
               (write-char character stream))
      (write-line "\"))" stream))))

#+darwin
(defmethod platform-protect-folders ((platform posix-platform) directories)
  "Apply one Seatbelt profile to the current process and its descendants."
  (let ((profile (seatbelt--folder-profile directories)))
    (sb-alien:load-shared-object "/usr/lib/libsandbox.dylib")
    (sb-alien:with-alien ((diagnostic sb-alien:system-area-pointer (sb-sys:int-sap 0)))
      (unwind-protect
           (unless (zerop (sb-alien:alien-funcall
                           (sb-alien:extern-alien "sandbox_init"
                                                  (function sb-alien:int (sb-alien:c-string :external-format :utf-8)
                                                            sb-alien:unsigned-long-long (* sb-alien:system-area-pointer)))
                           profile 0 (sb-alien:addr diagnostic)))
             (let* ((code   (sb-alien:get-errno))
                    (detail (unless (zerop (sb-sys:sap-int diagnostic))
                              (sb-alien:deref (sb-alien:cast (sb-alien:addr diagnostic) (* sb-alien:c-string))))))
               (error 'platform-error :operation ':sandbox-init
                                      :code      code
                                      :message   (format nil "macOS Seatbelt sandbox_init failed (errno ~D): ~A"
                                                         code (or detail (sb-int:strerror code))))))
        (unless (zerop (sb-sys:sap-int diagnostic))
          (sb-alien:alien-funcall (sb-alien:extern-alien "sandbox_free_error"
                                                         (function sb-alien:void sb-alien:system-area-pointer))
                                  diagnostic)))))
  nil)
