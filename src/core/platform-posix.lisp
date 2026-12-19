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

(defmethod platform-permission-error-code-p ((platform posix-platform) (code integer))
  "Recognize POSIX permission failures without exposing host errno values."
  (not (null (member code (list sb-posix:eacces sb-posix:eperm)))))

(-> posix--failure-reason (integer) platform-failure-reason)
(defun posix--failure-reason (errno)
  "Return the portable failure reason for ERRNO."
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
     ':failed)))

(-> posix--signal (keyword (option pathname) sb-posix:syscall-error) nil)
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
                  (lambda () (sb-posix:mkdir (posix--namestring directory) #o777))))))

(defmethod platform-open-new-file ((platform posix-platform) pathname)
  "Create PATHNAME exclusively and return a binary output stream."
  (posix--call ':open pathname
               (lambda () (ls-compat.posix:open-new-file pathname))))


;;;; -- Capabilities and Processes --

(defmethod platform-supports-p ((platform posix-platform) capability)
  "Report POSIX facilities and the hosts supported by the image saver."
  (case capability
    ((:forked-image-saver :worker-sandbox :fd-passing)
     (and (member :sbcl *features*)
          (or (member :linux *features*)
              (member :darwin *features*))
          t))
    (otherwise
     (and (member capability '(:local-sockets :process-groups :detached-sessions))
          t))))


;;;; -- Descriptor Transport --

(-> posix--fd-cloexec (integer) null)
(defun posix--fd-cloexec (fd)
  "Set FD_CLOEXEC on FD before exposing it to callers."
  (sb-posix:fcntl fd sb-posix:f-setfd 1)
  nil)

(defmethod platform-close-fd ((platform posix-platform) fd)
  (posix--call ':close nil (lambda () (sb-posix:close fd))))

(defmethod platform-fd-cloexec-p ((platform posix-platform) fd)
  (posix--call ':fcntl nil (lambda () (logbitp 0 (sb-posix:fcntl fd sb-posix:f-getfd)))))

(defmethod platform-fd-stream ((platform posix-platform) fd direction)
  (check-type direction (member :input :output))
  (sb-sys:make-fd-stream fd :input (eq direction ':input) :output (eq direction ':output)
                         :element-type '(unsigned-byte 8) :buffering ':none :auto-close t))

(defvar *posix-guest-launch-lock* (bt:make-lock "Guest descriptor inheritance")
  "Serialize guest launches while the selected socket is inheritable.")

(-> posix--guest-socket (integer) integer)
(defun posix--guest-socket (fd)
  "Return FD if it is a socket distinct from standard input, output and error."
  (unless (and (<= 3 fd #x7fffffff)
               (sb-posix:s-issock (sb-posix:stat-mode (sb-posix:fstat fd))))
    (error 'platform-error :operation ':guest :message "Expected a broker control socket."))
  fd)

(defmethod platform-launch-guest ((platform posix-platform) plan fd)
  (let ((command     (cons (uiop:native-namestring (cl-exec-sandbox:sandbox-plan-program plan))
                           (cl-exec-sandbox:sandbox-plan-arguments plan)))
        (directory   (cl-exec-sandbox:sandbox-plan-working-directory plan))
        ;; Bubblewrap applies its own --clearenv and --setenv arguments.
        (environment (cl-exec-sandbox:sandbox-plan-environment plan)))
    (posix--call
     ':guest nil
     (lambda ()
       (bt:with-lock-held (*posix-guest-launch-lock*)
         (posix--guest-socket fd)
         (unwind-protect
              (progn
                (sb-posix:fcntl fd sb-posix:f-setfd 0)
               ;; Give the guest its own process group for supervised shutdown.
                (uiop:launch-program command :directory directory :environment environment
                                            :use-posix-spawn nil
                                             :preserve-fds (list fd) :input ':stream :output ':stream
                                             :element-type '(unsigned-byte 8)
                                             :error-output ':interactive :wait nil))
           (posix--fd-cloexec fd)))))))

(defmethod platform-guest-fd ((platform posix-platform))
  (let ((value (uiop:getenvp "AUTOLITH_BROKER_FD")))
    (platform-unsetenv "AUTOLITH_BROKER_FD")
    (unless (and value (<= (length value) 10) (every #'digit-char-p value))
      (error 'platform-error :operation ':guest :message "Expected AUTOLITH_BROKER_FD."))
    (posix--call
     ':guest nil
     (lambda ()
       (let ((fd (posix--guest-socket (parse-integer value))))
         (posix--fd-cloexec fd)
         fd)))))

(defmethod platform-read-pipe ((platform posix-platform) fd buffer)
  (check-type buffer (simple-array (unsigned-byte 8) (*)))
  (when (zerop (length buffer))
    (error 'platform-error :operation ':read :message "A pipe read needs a nonempty buffer."))
  (posix--call
   ':read nil
   (lambda ()
     (let ((flags (sb-posix:fcntl fd sb-posix:f-getfl)))
       (unless (logtest flags sb-posix:o-nonblock)
         (sb-posix:fcntl fd sb-posix:f-setfl (logior flags sb-posix:o-nonblock))))
     (sb-sys:with-pinned-objects (buffer)
       (handler-case (sb-posix:read fd (sb-sys:vector-sap buffer) (length buffer))
         (sb-posix:syscall-error (condition)
           (if (member (sb-posix:syscall-errno condition)
                       (list sb-posix:eagain sb-posix:ewouldblock sb-posix:eintr))
               nil
               (error condition))))))))

(-> posix--descriptor-pair (platform keyword) (values integer integer))
(defun posix--descriptor-pair (platform kind)
  "Return two close-on-exec socket or pipe descriptors as separate values."
  (unless (platform-supports-p platform ':fd-passing)
    (platform--fd-unavailable))
  (cffi:with-foreign-object (pair :int 2)
    ;; Linux can set O_CLOEXEC in the creation syscall. Darwin requires fcntl.
    (when (minusp (ecase kind
                    (:socketpair
                     (cffi:foreign-funcall "socketpair" :int 1 :int #+linux #o2000001 #-linux 1
                                           :int 0 :pointer pair :int))
                    (:pipe
                     #+linux (cffi:foreign-funcall "pipe2" :pointer pair :int #o2000000 :int)
                     #-linux (cffi:foreign-funcall "pipe" :pointer pair :int))))
      (sb-posix:syscall-error kind))
    (let ((left  (cffi:mem-aref pair :int 0))
          (right (cffi:mem-aref pair :int 1))
          (ready nil))
      (unwind-protect
           (progn
             (posix--fd-cloexec left)
             (posix--fd-cloexec right)
             (setf ready t)
             (values left right))
        (unless ready
          (unwind-protect (sb-posix:close left)
            (sb-posix:close right)))))))

(defmethod platform-pipe ((platform posix-platform))
  (posix--call ':pipe nil (lambda () (posix--descriptor-pair platform ':pipe))))

(defmethod platform-socketpair ((platform posix-platform))
  (posix--call ':socketpair nil (lambda () (posix--descriptor-pair platform ':socketpair))))

;;; Darwin uses 32-bit lengths and 4-byte alignment for ancillary data even on arm64.
;;; Linux uses size_t and native word alignment for both lengths in msghdr.

(cffi:defcstruct posix--message
  (name :pointer)
  (name-length :uint32)
  (vectors :pointer)
  (vector-count #+darwin :int #-darwin :size)
  (control :pointer)
  (control-length #+darwin :uint32 #-darwin :size)
  (flags :int))

(cffi:defcstruct posix--message-vector
  (base :pointer)
  (length :size))

(defparameter *posix-control-alignment* #+darwin 4 #-darwin 8
  "The alignment of a native cmsghdr and its data.")

(defparameter *posix-control-level* #+darwin #xffff #-darwin 1
  "The native value of SOL_SOCKET.")

(-> posix--control-size (integer) integer)
(defun posix--control-size (length)
  "Return the aligned CMSG_SPACE for a message with CMSG_LEN of LENGTH."
  (* *posix-control-alignment* (ceiling length *posix-control-alignment*)))

(-> posix--control-write (cffi:foreign-pointer list) integer)
(defun posix--control-write (buffer descriptors)
  "Write SCM_RIGHTS into BUFFER and return the aligned size."
  (let* ((word   *posix-control-alignment*)
         (offset (+ word 8))
         (length (+ offset (* 4 (length descriptors)))))
    (setf (cffi:mem-ref buffer #+darwin :uint32 #-darwin :size) length
          (cffi:mem-ref buffer :int word) *posix-control-level*
          (cffi:mem-ref buffer :int (+ word 4)) 1)
    (loop for fd in descriptors
          for index from offset by 4
          do (setf (cffi:mem-ref buffer :int index) fd))
    (posix--control-size length)))

(-> posix--control-read (cffi:foreign-pointer integer) list)
(defun posix--control-read (buffer length)
  "Return every installed descriptor, including those in a truncated frame."
  (let ((word *posix-control-alignment*))
    (loop for start = 0 then (+ start (posix--control-size size))
          for offset = (+ start word 8)
          while (<= offset length)
          for size = (cffi:mem-ref buffer #+darwin :uint32 #-darwin :size start)
          while (>= size (+ word 8))
          when (and (= *posix-control-level* (cffi:mem-ref buffer :int (+ start word)))
                    (= 1 (cffi:mem-ref buffer :int (+ start word 4))))
            append (loop for index from offset by 4
                         while (<= (+ index 4) (min length (+ start size)))
                         collect (cffi:mem-ref buffer :int index)))))

(-> posix--message-call (integer cffi:foreign-pointer boolean) integer)
(defun posix--message-call (fd message send-p)
  "Transfer one native message. Retry interrupted operations before any progress."
  (loop for count = (if send-p
                        (cffi:foreign-funcall "sendmsg" :int fd :pointer message
                                              :int #+darwin #x80000 #-darwin #x4000 :ssize)
                        (cffi:foreign-funcall "recvmsg" :int fd :pointer message
                                              :int #+linux #x40000000 #-linux 0 :ssize))
        unless (minusp count) return count
        unless (= sb-posix:eintr (sb-alien:get-errno))
          do (sb-posix:syscall-error (if send-p 'sendmsg 'recvmsg))))

(-> posix--control-check (list) null)
(defun posix--control-check (descriptors)
  "Limit ancillary data to pipe ends. Reject control sockets and filesystem handles."
  (unless (and (proper-list-p descriptors)
               (<= (length descriptors) *platform-frame-descriptor-limit*)
               (every (lambda (fd)
                        (and (typep fd '(integer 0 #x7fffffff))
                             (sb-posix:s-isfifo (sb-posix:stat-mode (sb-posix:fstat fd)))))
                      descriptors))
    (platform--frame-error "A control frame may carry only bounded pipe descriptors."))
  nil)

(-> posix--message-transfer
    (integer (simple-array (unsigned-byte 8) (*)) &key (:send-p boolean) (:descriptors list)
     (:header-p boolean)) list)
(defun posix--message-transfer (fd bytes &key send-p descriptors header-p)
  "Transfer BYTES exactly and return descriptors received with the first header byte."
  (let ((received nil)
        (complete nil))
    (unwind-protect
         (cffi:with-foreign-objects ((message '(:struct posix--message))
                                     (vector '(:struct posix--message-vector))
                                     (buffer :uint64 132))
           ;; Receive enough ancillary data for a native SCM_MAX_FD message so
           ;; excess descriptors can be closed explicitly on either host.
           (cffi:foreign-funcall "memset" :pointer buffer :int 0 :size 1056 :pointer)
           (cffi:with-foreign-slots ((name name-length vectors vector-count control control-length flags)
                                     message (:struct posix--message))
             (setf name (cffi:null-pointer) name-length 0 vectors vector vector-count 1)
             (cffi:with-pointer-to-vector-data (data bytes)
               (loop with offset = 0
                     while (< offset (length bytes))
                     do (setf (cffi:foreign-slot-value vector '(:struct posix--message-vector) 'base)
                              (cffi:inc-pointer data offset)
                              (cffi:foreign-slot-value vector '(:struct posix--message-vector) 'length)
                              (- (length bytes) offset)
                              flags 0
                              control-length (cond
                                               ((not send-p)
                                                1056)
                                               ((and (zerop offset) descriptors)
                                                (posix--control-write buffer descriptors))
                                               (t
                                                0))
                              control (if (zerop control-length) (cffi:null-pointer) buffer))
                        (let ((count (posix--message-call fd message send-p)))
                          (unless send-p
                            (when (plusp control-length)
                              (setf received (append received (posix--control-read buffer control-length)))
                              (unless (and header-p (zerop offset) received)
                                (platform--frame-error "Unexpected ancillary data."))
                              (mapc #'posix--fd-cloexec received)
                              (posix--control-check received))
                            (when (logtest flags #+darwin #x30 #-darwin #x28)
                              (platform--frame-error "Truncated socket message.")))
                          (when (zerop count)
                            (if (and (not send-p) header-p (zerop offset))
                                (error 'end-of-file)
                                (platform--frame-error "Incomplete socket message.")))
                          (incf offset count)))))
           (setf complete t)
           received)
      (unless complete
        (mapc #'sb-posix:close received)))))

(defmethod platform-send-frame ((platform posix-platform) fd object &optional descriptors)
  (unless (platform-supports-p platform ':fd-passing)
    (platform--fd-unavailable))
  (posix--call
   ':frame nil
   (lambda ()
     (posix--control-check descriptors)
     (let* ((payload (platform--frame-encode object))
            (header  (make-array 5 :element-type '(unsigned-byte 8))))
       (dotimes (index 4)
         (setf (aref header index) (ldb (byte 8 (* 8 (- 3 index))) (length payload))))
       (setf (aref header 4) (length descriptors))
       (posix--message-transfer fd header :send-p t :descriptors descriptors)
       (posix--message-transfer fd payload :send-p t)))))

(defmethod platform-receive-frame ((platform posix-platform) fd)
  (unless (platform-supports-p platform ':fd-passing)
    (platform--fd-unavailable))
  (posix--call
   ':frame nil
   (lambda ()
     (let* ((header      (make-array 5 :element-type '(unsigned-byte 8)))
            (descriptors (posix--message-transfer fd header :header-p t))
            (complete    nil))
       (unwind-protect
            (let ((size (loop with length = 0
                              for index below 4
                              do (setf length (+ (ash length 8) (aref header index)))
                              finally (return length))))
              (unless (and (<= 1 size *platform-frame-byte-limit*)
                           (= (aref header 4) (length descriptors)))
                (platform--frame-error "Invalid frame size or descriptor count."))
              (let ((payload (make-array size :element-type '(unsigned-byte 8))))
                (posix--message-transfer fd payload)
                (multiple-value-prog1 (values (platform--frame-decode payload) descriptors)
                  (setf complete t))))
         (unless complete
           (mapc #'sb-posix:close descriptors)))))))


;;;; -- Process Groups --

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
  (posix--call ':detach nil (lambda () (sb-posix:setsid)))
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
                 (sb-posix:chmod (posix--namestring pathname) (logand mode #o7777))))
  nil)

(defmethod platform-make-private ((platform posix-platform) pathname
                                  &key read-only-p)
  "Set mode 0700 on a directory, 0400 on a read-only file, and 0600 otherwise."
  (posix--change-mode pathname
                      (cond
                        ((sb-posix:s-isdir (posix--mode pathname))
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
  (sb-sys:enable-interrupt sb-unix:sigwinch
                           (lambda (signal code context)
                             (declare (ignore signal code context))
                             (funcall function)))
  ':sigwinch)

(defmethod platform-unwatch-terminal-resize ((platform posix-platform) token)
  "Restore the default SIGWINCH disposition."
  (ecase token
    (:sigwinch
     (sb-sys:enable-interrupt sb-unix:sigwinch :default)))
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
                      (handler-case
                          (zerop (sb-posix:access (posix--namestring candidate) sb-posix:x-ok))
                        (sb-posix:syscall-error () nil)))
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
         (when descriptor (sb-posix:close descriptor)))))))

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
  (let ((pathname (merge-pathnames "bin/autolithd" source-root)))
    (unless (platform-executable-file-p platform pathname)
      (error 'platform-error :operation ':launch :pathname pathname
             :message "The Autolith server launcher is unavailable."))
    (list (namestring pathname))))


;;;; -- Installation --

(setf *platform* (make-instance 'posix-platform))
