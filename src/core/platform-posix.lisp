(in-package #:autolith)

;;;; -- POSIX Platform Adapter --

(defclass posix-platform (platform)
  ()
  (:documentation "The adapter for Linux, macOS, and BSD hosts built on SB-POSIX."))

(defmethod platform-file-uri ((platform posix-platform) pathname)
  "Encode POSIX path bytes, preserving literal backslashes as escaped filename characters."
  (concatenate 'string "file://" (platform--encode-uri-path (uiop:native-namestring pathname))))


;;;; -- Process Observations --


;;;; -- Failure Translation --

#+miser
(progn
  (cffi:defcfun ("mkdir" posix--c-mkdir) :int (path :string) (mode :uint32))
  (cffi:defcfun ("chmod" posix--c-chmod) :int (path :string) (mode :uint32))
  (cffi:defcfun ("setsid" posix--c-setsid) :int)
  (cffi:defcfun ("open" posix--c-open) :int (path :string) (flags :int) (mode :uint32))
  (cffi:defcfun ("close" posix--c-close) :int (fd :int)))

(defmethod platform-permission-error-code-p ((platform posix-platform) (code integer))
  "Recognize POSIX permission failures without exposing host errno values."
  #+sbcl
  (not (null (member code (list sb-posix:eacces sb-posix:eperm))))
  #+miser
  (not (null (member code '(1 13)))))

(-> posix--failure-reason (integer) platform-failure-reason)
(defun posix--failure-reason (errno)
  "Return the portable failure reason for ERRNO."
  #+sbcl
  (cond
    ((= errno sb-posix:enoent)
     ':missing)
    ((= errno sb-posix:eexist)
     ':exists)
    ((= errno sb-posix:econnrefused)
     ':refused)
    ((= errno sb-posix:enotdir)
     ':not-directory)
    ((= errno sb-posix:eloop)
     ':symbolic-link)
    (t
     ':failed))
  #+miser
  (cond
    ((= errno 2) ':missing)
    ((= errno 17) ':exists)
    ((member errno '(61 111)) ':refused)
    ((= errno 20) ':not-directory)
    ((member errno '(40 62)) ':symbolic-link)
    (t ':failed)))

#+sbcl
(-> posix--signal (keyword (option pathname) sb-posix:syscall-error) nil)
#+sbcl
(defun posix--signal (operation pathname condition)
  "Signal PLATFORM-ERROR for CONDITION raised by OPERATION on PATHNAME."
  (let ((errno (sb-posix:syscall-errno condition)))
    (error 'platform-error
           :message   (princ-to-string condition)
           :operation operation
           :pathname  pathname
           :reason    (posix--failure-reason errno)
           :code      errno)))

(-> posix--call (keyword (option pathname) function) t)
(defun posix--call (operation pathname function)
  "Call FUNCTION, translating native and ls-compat failures of OPERATION."
  (handler-case
      (funcall function)
    #+sbcl
    (sb-posix:syscall-error (condition)
      (posix--signal operation pathname condition))
    (ls-compat.posix:file-operation-failed (condition)
      (let ((code (ls-compat.posix:file-operation-failed-code condition)))
        (error 'platform-error
               :message   (ls-compat.posix:file-operation-failed-message condition)
               :operation operation
               :pathname  (file-error-pathname condition)
               :reason    (if code (posix--failure-reason code) ':failed)
               :code      code)))))

(-> posix--namestring (pathname) string)
(defun posix--namestring (pathname)
  "Return PATHNAME as the native namestring SB-POSIX expects."
  (uiop:native-namestring pathname))

(defmethod platform-ensure-directories-exist ((platform posix-platform) pathname)
  "Create absent parent directories through POSIX so failures retain their errno."
  (platform--ensure-directories-exist
   platform pathname
   (lambda (directory)
     (posix--call ':create directory
                  (lambda ()
                    #+sbcl
                    (sb-posix:mkdir (posix--namestring directory) #o777)
                    #+miser
                    (when (minusp (posix--c-mkdir (posix--namestring directory) #o777))
                      (let ((errno (miser-ffi:foreign-last-error)))
                        (error 'platform-error
                               :message   (format nil "mkdir failed with errno ~D" errno)
                               :operation ':create
                               :pathname  directory
                               :reason    (posix--failure-reason errno)
                               :code      errno))))))))

(defmethod platform-open-new-file ((platform posix-platform) pathname)
  "Create PATHNAME exclusively and return a binary output stream."
  (posix--call ':open pathname
               (lambda () (ls-compat.posix:open-new-file pathname))))


;;;; -- Capabilities and Processes --

(defmethod platform-supports-p ((platform posix-platform) capability)
  "Report POSIX facilities and the hosts supported by the image saver."
  (case capability
    (:forked-image-saver
     (and (member :sbcl *features*)
          (or (member :linux *features*)
              (member :darwin *features*))
          t))
    (otherwise
     (and (member capability '(:local-sockets :process-groups :detached-sessions))
          t))))

(defmethod platform-process-group-alive-p ((platform posix-platform)
                                           process-group-id)
  "Probe process group PROCESS-GROUP-ID with signal zero through ls-compat."
  (process-group-alive-p process-group-id))

(defmethod platform-terminate-process ((platform posix-platform) process-id
                                       &key force)
  "Signal PROCESS-ID with SIGTERM, or SIGKILL when FORCE."
  (posix--call ':terminate nil
               (lambda ()
                 (signal-process process-id (if force ':kill ':terminate))))
  nil)

(defmethod platform-terminate-process-group ((platform posix-platform)
                                             process-group-id &key force)
  "Signal process group PROCESS-GROUP-ID with SIGTERM, or SIGKILL when FORCE."
  (posix--call ':terminate nil
               (lambda ()
                 (signal-process-group process-group-id (if force ':kill ':terminate))))
  nil)

(defmethod platform-detach-session ((platform posix-platform))
  "Start a new session with SETSID."
  (posix--call ':detach nil
               (lambda ()
                 #+sbcl (sb-posix:setsid)
                 #+miser (when (minusp (posix--c-setsid))
                           (let ((errno (miser-ffi:foreign-last-error)))
                             (error 'platform-error
                                    :message   (format nil "setsid failed with errno ~D" errno)
                                    :operation ':detach
                                    :reason    (posix--failure-reason errno)
                                    :code      errno)))))
  nil)


;;;; -- Environment --

(defmethod platform-set-environment-variable ((platform posix-platform) name value)
  "Set or remove NAME in the environment shared by C code and children."
  (ls-compat.posix:set-environment-variable name value))


;;;; -- Files --

(-> posix--environment-directory (string pathname) pathname)
(defun posix--environment-directory (variable fallback)
  "Return absolute directory VARIABLE, or FALLBACK when it is unset or invalid."
  (let ((value (uiop:getenv variable)))
    (if (and (non-empty-string-p value) (char= (char value 0) #\/))
        (uiop:parse-native-namestring
         (if (char= (char value (1- (length value))) #\/)
             value
             (concatenate 'string value "/")))
        (uiop:ensure-directory-pathname fallback))))

(defmethod platform-application-root ((platform posix-platform) kind)
  "Place each root under its XDG base directory or the XDG default below home."
  (let* ((home     (user-homedir-pathname))
         (variable (ecase kind
                     (:config
                      "XDG_CONFIG_HOME")
                     (:data
                      "XDG_DATA_HOME")
                     (:state
                      "XDG_STATE_HOME")
                     (:cache
                      "XDG_CACHE_HOME")))
         (fallback (merge-pathnames (ecase kind
                                     (:config
                                      ".config/")
                                     (:data
                                      ".local/share/")
                                     (:state
                                      ".local/state/")
                                     (:cache
                                      ".cache/"))
                                   home)))
    (merge-pathnames (platform-application-directory)
                     (posix--environment-directory variable fallback))))

(defmethod platform-parse-namestring ((platform posix-platform) string)
  "Read STRING as a Unix namestring, as UIOP does for pathname designators."
  (declare (ignore platform))
  (uiop:parse-unix-namestring string))

(-> posix--mode (pathname) integer)
(defun posix--mode (pathname)
  "Return PATHNAME's current mode bits through ls-compat, following links."
  (posix--call ':protect pathname
               (lambda ()
                 (ls-compat.posix:file-mode pathname))))

(-> posix--change-mode (pathname integer) null)
(defun posix--change-mode (pathname mode)
  "Set PATHNAME's access and special permission bits with CHMOD."
  (posix--call ':protect pathname
               (lambda ()
                 #+sbcl
                 (sb-posix:chmod (posix--namestring pathname) (logand mode #o7777))
                 #+miser
                 (when (minusp (posix--c-chmod (posix--namestring pathname) (logand mode #o7777)))
                   (let ((errno (miser-ffi:foreign-last-error)))
                     (error 'platform-error
                            :message   (format nil "chmod failed with errno ~D" errno)
                            :operation ':protect
                            :pathname  pathname
                            :reason    (posix--failure-reason errno)
                            :code      errno)))))
  nil)

(defmethod platform-make-private ((platform posix-platform) pathname
                                  &key read-only-p)
  "Set mode 0700 on a directory, 0400 on a read-only file, and 0600 otherwise."
  (posix--change-mode pathname
                      (cond
                        ((= (logand (posix--mode pathname) #o170000) #o040000)
                         #o700)
                        (read-only-p
                         #o400)
                        (t
                         #o600))))

(defmethod platform-make-read-only ((platform posix-platform) pathname)
  "Set mode 0444 on PATHNAME."
  (posix--change-mode pathname #o444))

(defmethod platform-file-uri-pathname ((platform posix-platform) decoded-path)
  "Parse the decoded absolute POSIX path of a local file URI."
  (uiop:parse-native-namestring decoded-path))

(defmethod platform-file-permissions ((platform posix-platform) pathname)
  "Capture PATHNAME's permission bits."
  (declare (ignore platform))
  (posix--call ':protect pathname
               (lambda ()
                 (ls-compat.posix:file-permissions pathname))))

(defmethod (setf platform-file-permissions) (permissions (platform posix-platform) pathname)
  "Restore captured permission bits."
  (declare (ignore platform))
  (posix--call ':protect pathname
               (lambda ()
                 (setf (ls-compat.posix:file-permissions pathname) permissions)))
  permissions)

(defmethod platform-shell-session-delete-directory ((platform posix-platform) pathname)
  "Unlink substituted roots; recursively remove only an observed real directory."
  (let* ((name   (string-right-trim "/" (posix--namestring pathname)))
         (path   (uiop:parse-native-namestring name))
         (status (platform-path-status platform path :follow-links-p nil)))
    (when status
      (if (eq (platform-file-status-kind status) ':directory)
          (platform-delete-directory-tree platform (uiop:ensure-directory-pathname path)
                                          :validate t :if-does-not-exist ':ignore)
          (platform-delete-file platform path))))
  nil)

(defmethod platform-copy-file-permissions ((platform posix-platform)
                                           source target)
  "Copy SOURCE's permission bits onto TARGET."
  (declare (ignore platform))
  (posix--call ':protect target
               (lambda ()
                 (ls-compat.posix:copy-file-permissions source target))))

(defmethod platform-set-file-times ((platform posix-platform) pathname
                                    universal-time)
  "Set PATHNAME's access and modification times."
  (declare (ignore platform))
  (posix--call ':times pathname
               (lambda ()
                 (ls-compat.posix:set-file-times pathname universal-time))))

(defmethod platform-executable-file-p ((platform posix-platform) pathname)
  "Probe PATHNAME for execute permission."
  (ls-compat.posix:executable-path-p pathname))


;;;; -- Terminal and Shell --

(defmethod platform-watch-terminal-resize ((platform posix-platform) function)
  "Install FUNCTION as the SIGWINCH handler."
  #+sbcl
  (progn
    (sb-sys:enable-interrupt sb-unix:sigwinch
                             (lambda (signal code context)
                               (declare (ignore signal code context))
                               (funcall function)))
    ':sigwinch)
  #+miser
  (progn
    (declare (ignore function))
    ':none))

(defmethod platform-unwatch-terminal-resize ((platform posix-platform) token)
  "Restore the default SIGWINCH disposition."
  (ecase token
    #+sbcl
    (:sigwinch
     (sb-sys:enable-interrupt sb-unix:sigwinch :default))
    (:none nil))
  nil)

(defmethod platform-shell-command-line ((platform posix-platform) command)
  "Run COMMAND through the POSIX shell."
  (list "/bin/sh" "-c" command))

(-> posix--shell-session-program (string) string)
(defun posix--shell-session-program (name)
  "Resolve an executable through native POSIX PATH before starting the shell."
  (or (loop for directory in (uiop:split-string (or (uiop:getenv "PATH") "") :separator ":")
            for root = (if (string= directory "") (uiop:getcwd)
                           (uiop:ensure-directory-pathname directory))
            for candidate = (merge-pathnames name root)
            when (and (uiop:file-exists-p candidate)
                      (ls-compat.posix:executable-path-p candidate))
              ;; Multicall binaries such as GNU Coreutils dispatch on the invocation name.
              return (let ((directory (uiop:pathname-directory-pathname candidate)))
                       (uiop:native-namestring
                        (merge-pathnames (file-namestring candidate)
                                         (platform-truename *platform* directory)))))
      (error 'platform-capability-unavailable :capability ':shell-sessions
             :message                                     (format nil "Reusable shells require ~A on PATH." name))))

(defmethod platform-shell-session-programs ((platform posix-platform))
  "Snapshot native PATH resolution before commands can change shell state."
  (loop for name in '("bash" "mkfifo" "sleep" "rm" "mv" "cat" "printf" "pwd" "head")
        collect (list name (posix--shell-session-program name))))

(defmethod platform-shell-session-read-record ((platform posix-platform) pathname limit)
  "Reject links and special files at native open, then bound reads from the opened regular file."
  #+sbcl
  (posix--call
   ':shell-session-read pathname
   (lambda ()
     (let ((descriptor (sb-posix:open (posix--namestring pathname)
                                      (logior sb-posix:o-rdonly sb-posix:o-nofollow sb-posix:o-nonblock))))
       (unwind-protect
            (progn
              (unless (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:fstat descriptor)))
                (error 'platform-error :operation ':shell-session-read :reason ':invalid-record
                       :message "Shell protocol records must be regular files."))
              (with-open-stream (stream (sb-sys:make-fd-stream descriptor :input t :auto-close t
                                                                         :element-type '(unsigned-byte 8)))
                (setf descriptor nil)
                (let* ((bytes (make-array (1+ limit) :element-type '(unsigned-byte 8)))
                       (count (read-sequence bytes stream)))
                  (when (> count limit)
                    (error 'platform-error :operation ':shell-session-read :reason ':invalid-record
                           :message "Shell protocol record exceeded its byte limit."))
                  (utf8-octets-to-string (subseq bytes 0 count)))))
         (when descriptor (sb-posix:close descriptor))))))
  #+miser
  (posix--call
   ':shell-session-read pathname
   (lambda ()
     (let ((status (platform-path-status platform pathname :follow-links-p nil)))
       (unless (and status (eq (platform-file-status-kind status) ':regular))
         (error 'platform-error :operation ':shell-session-read :reason ':invalid-record
                :message "Shell protocol records must be regular files.")))
     (with-open-file (stream pathname :direction ':input :element-type '(unsigned-byte 8))
       (let* ((bytes (make-array (1+ limit) :element-type '(unsigned-byte 8)))
              (count (read-sequence bytes stream)))
         (when (> count limit)
           (error 'platform-error :operation ':shell-session-read :reason ':invalid-record
                  :message "Shell protocol record exceeded its byte limit."))
         (utf8-octets-to-string (subseq bytes 0 count)))))))

(defmethod platform-shell-session-command-line ((platform posix-platform) directory &key programs)
  "Use Bash for Nix environment declarations while leaving one-shot shells unchanged."
  (list (second (assoc "bash" programs :test #'string=)) "--noprofile" "--norc" "-c"
        (platform-shell-session-start-command platform directory :programs programs)))

(defmethod platform-shell-sessions-p ((platform posix-platform))
  "Support reusable shells with bounded FIFO output transport."
  t)

(defmethod platform-shell-session-start-command ((platform posix-platform) directory &key programs)
  "Run a persistent shell, sourcing complete private command frames serially."
  (let ((root   (uiop:escape-sh-token (uiop:native-namestring directory)))
        (fifo   (uiop:escape-sh-token (second (assoc "mkfifo" programs :test #'string=))))
        (pause  (uiop:escape-sh-token (second (assoc "sleep" programs :test #'string=))))
        (remove (uiop:escape-sh-token (second (assoc "rm" programs :test #'string=)))))
    (format nil "umask 077; ~A ~A/output ~A/error || exit; : > ~A/ready; while :; do while [ ! -f ~A/go ]; do ~A 0.02; done; ~A -f ~A/go; . ~A/frame; done"
            fifo root root root root pause remove root root)))

(defmethod platform-shell-session-frame
    ((platform posix-platform) control-directory directory &key merge-output-p programs)
  "Source the command in the same shell and report completion outside its output."
  (let ((root  (uiop:escape-sh-token (uiop:native-namestring control-directory)))
        (move  (uiop:escape-sh-token (second (assoc "mv" programs :test #'string=))))
        (print (uiop:escape-sh-token (second (assoc "printf" programs :test #'string=))))
        (pwd   (uiop:escape-sh-token (second (assoc "pwd" programs :test #'string=)))))
    (format nil "{ ~A. ~A/command; } > ~A/output ~A~%~A '%s' \"$?\" > ~A/status.pending~%~A -P > ~A/cwd~%~A ~A/status.pending ~A/status~%"
            (if directory
                (format nil "\\builtin cd ~A && "
                        (uiop:escape-sh-token (uiop:native-namestring directory)))
                "")
            root root (if merge-output-p "2>&1" (format nil "2> ~A/error" root))
            print root pwd root move root root)))

(defmethod platform-shell-session-reader-command
    ((platform posix-platform) directory &key merge-output-p programs)
  "Drain FIFOs with backpressure while the normal capture supervisor enforces limits."
  (let ((root  (uiop:escape-sh-token (uiop:native-namestring directory)))
        (cat   (uiop:escape-sh-token (second (assoc "cat" programs :test #'string=))))
        (pause (uiop:escape-sh-token (second (assoc "sleep" programs :test #'string=))))
        (head  (uiop:escape-sh-token (second (assoc "head" programs :test #'string=)))))
    (format nil "~A ~A/output & ~A wait; while [ ! -f ~A/status ]; do ~A 0.02; done; status=$(~A -c 4 ~A/status); case $status in ''|*[!0-9]*) exit 125;; esac; [ \"$status\" -le 255 ] || exit 125; exit \"$status\""
            cat root (if merge-output-p "" (format nil "~A ~A/error >&2 &" cat root)) root pause head root)))

(defmethod platform-open-url ((platform posix-platform) url)
  "Hand URL to the desktop launcher: open on macOS, xdg-open elsewhere."
  (declare (ignore platform))
  (platform--launch-quietly (list #+darwin "open" #-darwin "xdg-open" url)))


;;;; -- Local Sockets --

(defmethod platform-local-listener ((platform posix-platform) pathname
                                    &key (backlog 8))
  "Bind, privatize, and listen on a Unix stream socket at PATHNAME."
  (let ((listener (make-instance 'sb-bsd-sockets:local-socket :type ':stream)))
    (handler-case
        (progn
          (sb-bsd-sockets:socket-bind listener (posix--namestring pathname))
          (platform-make-private platform pathname)
          (sb-bsd-sockets:socket-listen listener backlog)
          listener)
      (error (condition)
        ; mallet:suppress no-ignore-errors -- closing the failed socket must not mask the original failure
        (ignore-errors (sb-bsd-sockets:socket-close listener))
        (error condition)))))

(defmethod platform-session-launch-command ((platform posix-platform) source-root)
  "Return the command for the server in SOURCE-ROOT."
  #+sbcl
  (let ((pathname (merge-pathnames "bin/autolithd" source-root)))
    (unless (platform-executable-file-p platform pathname)
      (error 'platform-error :operation ':launch :pathname pathname
             :message "The Autolith server launcher is unavailable."))
    (list (namestring pathname)))
  #+miser
  (let ((launcher (merge-pathnames "script/run-miser.lisp" source-root)))
    (unless (probe-file launcher)
      (error 'platform-error :operation ':launch :pathname launcher
             :message "The Autolith Miser launcher is unavailable."))
    (list (sbcl-command) (uiop:native-namestring launcher) "--autolith-daemon")))


;;;; -- Installation --

(setf *platform* (make-instance 'posix-platform))
