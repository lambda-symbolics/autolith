(in-package #:autolith)

;;;; -- Platform Adapter Protocol --

(defclass platform ()
  ()
  (:documentation
   "The host operating-system adapter behind Autolith's platform protocol."))

(defvar *platform* nil
  "The host platform adapter installed by the loaded implementation file.")

(deftype platform-file-kind ()
  "The filesystem object kinds a platform file status distinguishes."
  '(member :file :directory :symbolic-link :socket :other))

(deftype platform-failure-reason ()
  "The portable discriminators a platform failure carries."
  '(member :missing :exists :not-regular :not-directory :symbolic-link
    :refused :failed))

(defclass platform-file-status ()
  ((kind
    :initarg       :kind
    :reader        platform-file-status-kind
    :type          platform-file-kind
    :documentation "The kind of filesystem object observed.")
   (identity
    :initarg :identity
    :reader  platform-file-status-identity
    :type    t
    :documentation
    "An EQUAL-comparable value naming the object, such as a device and inode pair.")
   (size
    :initarg       :size
    :reader        platform-file-status-size
    :type          (integer 0)
    :documentation "The object's size in octets.")
   (modification-time
    :initarg :modification-time
    :reader  platform-file-status-modification-time
    :type    integer
    :documentation
    "The content modification time in platform units, compared only for equality.")
   (change-time
    :initarg :change-time
    :reader  platform-file-status-change-time
    :type    integer
    :documentation
    "The metadata change time in platform units, compared only for equality.")
   (owned-p
    :initarg       :owned-p
    :reader        platform-file-status-owned-p
    :type          boolean
    :documentation "Whether the current user owns the object.")
   (private-p
    :initarg :private-p
    :reader  platform-file-status-private-p
    :type    boolean
    :documentation
    "Whether the current user owns the object and no other user may access it.")
   (read-only-p
    :initarg       :read-only-p
    :reader        platform-file-status-read-only-p
    :type          boolean
    :documentation "Whether the owner may not write the object's content."))
  (:documentation
   "One observation of a filesystem object's kind, identity, size, times, and privacy."))


;;;; -- Capabilities and Processes --


(defgeneric platform-process-resident-bytes (platform process-id)
  (:documentation
   "Return current resident octets for positive PROCESS-ID, or NIL if unavailable.
A measured zero is distinct from an unavailable or disappeared process."))

(defgeneric platform-process-parent-snapshot (platform)
  (:documentation
   "Return two values: an alist of (PID . PARENT-PID) and availability.
An available empty snapshot returns NIL and T. Failed snapshots return NIL and
NIL; process creation, exit and reparenting can race with this observation."))

(defgeneric platform-supports-p (platform capability)
  (:documentation
   "Return true when PLATFORM provides CAPABILITY.

The capabilities are :LOCAL-SOCKETS, stream sockets addressed by a filesystem
pathname; :PROCESS-GROUPS, signalling every process of a group at once;
:DETACHED-SESSIONS, leaving the controlling session so a process outlives its
terminal; :WORKER-SANDBOX, launching an isolated worker with a private environment;
:FD-PASSING, transferring pipe descriptors over connected local sockets;
and :FORKED-IMAGE-SAVER, saving an image from a forked copy of this
process. Operations behind an absent capability signal
PLATFORM-CAPABILITY-UNAVAILABLE."))

(defgeneric platform-process-alive-p (platform process-id)
  (:documentation
   "Return true when PROCESS-ID names a live process.

A process that exists but may not be signaled by the current user counts as
alive. A vanished process yields NIL without signaling."))

(defgeneric platform-process-group-alive-p (platform process-group-id)
  (:documentation
   "Return true when PROCESS-GROUP-ID still has a live member, as for
PLATFORM-PROCESS-ALIVE-P."))

(defgeneric platform-terminate-process (platform process-id &key force)
  (:documentation
   "Ask PROCESS-ID to stop, or end it immediately when FORCE is true.

Signal PLATFORM-ERROR with operation :TERMINATE when the request cannot be
delivered, including to a vanished process."))

(defgeneric platform-terminate-process-group (platform process-group-id
                                              &key force)
  (:documentation
   "Ask every member of PROCESS-GROUP-ID to stop, or end them when FORCE is true,
as for PLATFORM-TERMINATE-PROCESS."))

(defgeneric platform-detach-session (platform)
  (:documentation
   "Detach this process from its controlling session so it outlives that session.

Signal PLATFORM-ERROR with operation :DETACH when the process cannot detach."))

(defgeneric platform-session-launch-command (platform source-root)
  (:documentation "Return the stable launcher's executable and prefix arguments."))

(defgeneric platform-launch-detached-process
    (platform arguments &key directory output ticket)
  (:documentation
   "Launch ARGUMENTS as an owned process tree and write its output to OUTPUT.
Publish its launcher PID for handoff TICKET before letting the child run."))

(defgeneric platform-release-process (platform process)
  (:documentation "Release caller resources without terminating the process."))

(defgeneric platform-wait-process (platform process)
  (:documentation "Wait for PROCESS and release its operating-system resources."))

(defgeneric platform-process-object-pid (platform process)
  (:documentation "Return PROCESS's operating-system process ID."))

(defgeneric platform-process-object-alive-p (platform process)
  (:documentation "Return whether PROCESS is still running."))

(defgeneric platform-terminate-process-object (platform process &key force)
  (:documentation "Terminate PROCESS."))

(-> platform--signal-handoff-error (image-daemon:handoff-process-error) null)
(defun platform--signal-handoff-error (condition)
  "Translate an image-daemon process failure at the platform boundary."
  (error 'platform-error
         :operation (image-daemon:daemon-error-operation condition)
         :code      (image-daemon:handoff-process-error-code condition)
         :message   (image-daemon:daemon-error-message condition)))

(defmethod platform-launch-detached-process
    ((platform platform) arguments &key directory output ticket)
  "Start a detached handoff process through image-daemon."
  (declare (ignore platform))
  (handler-bind ((image-daemon:handoff-process-error #'platform--signal-handoff-error))
    (image-daemon:handoff-launch-supervised arguments ticket :directory directory :output output)))

(defmethod platform-release-process ((platform platform) process)
  "Release ownership of an image-daemon handoff process."
  (declare (ignore platform))
  (handler-bind ((image-daemon:handoff-process-error #'platform--signal-handoff-error))
    (image-daemon:handoff-process-release process)))

(defmethod platform-process-object-pid ((platform platform) process)
  "Return the handoff launcher's operating-system process ID."
  (declare (ignore platform))
  (image-daemon:handoff-process-id process))

(defmethod platform-process-object-alive-p ((platform platform) process)
  "Return whether the owned handoff process is still active."
  (declare (ignore platform))
  (handler-bind ((image-daemon:handoff-process-error #'platform--signal-handoff-error))
    (image-daemon:handoff-process-alive-p process)))

(defmethod platform-terminate-process-object ((platform platform) process &key force)
  "Terminate the owned handoff process."
  (declare (ignore platform))
  (handler-bind ((image-daemon:handoff-process-error #'platform--signal-handoff-error))
    (image-daemon:handoff-process-terminate process :force force)))

(defmethod platform-wait-process ((platform platform) process)
  "Wait for the owned handoff process to exit."
  (declare (ignore platform))
  (handler-bind ((image-daemon:handoff-process-error #'platform--signal-handoff-error))
    (image-daemon:handoff-process-wait process)))


;;;; -- Environment --

(defgeneric platform-set-environment-variable (platform name value)
  (:documentation
   "Set environment variable NAME to VALUE for this process and its children.

A NIL VALUE removes the variable. The change is visible to UIOP:GETENV, to C
libraries that read the environment, and to processes started afterwards."))

(-> platform-setenv (string string) null)
(defun platform-setenv (name value)
  "Set environment variable NAME to VALUE through the platform."
  (platform-set-environment-variable *platform* name value)
  nil)

(-> platform-unsetenv (string) null)
(defun platform-unsetenv (name)
  "Remove environment variable NAME through the platform."
  (platform-set-environment-variable *platform* name nil)
  nil)


;;;; -- Files --

(defgeneric platform-application-root (platform kind)
  (:documentation
   "Return Autolith's per-user directory of KIND as an absolute directory pathname.

KIND is :CONFIG, :DATA, :STATE, or :CACHE. An absolute XDG_CONFIG_HOME,
XDG_DATA_HOME, XDG_STATE_HOME, or XDG_CACHE_HOME variable places the root under
that base on every host; otherwise the host convention applies. The
subdirectories below each root are the same on every host."))

(defgeneric platform-parse-namestring (platform string)
  (:documentation
   "Parse STRING, a pathname a user or configuration supplied, into a pathname.

POSIX hosts read it as a Unix namestring, in which * ? and [ are wild; Windows
hosts read it natively, so drive letters and backslashes are understood and no
character is wild."))

(defgeneric platform-truename (platform pathname)
  (:documentation
   "Return PATHNAME's canonical name with every symbolic link resolved.

This is TRUENAME's contract on POSIX hosts, where TRUENAME resolves links
itself; SBCL's Windows TRUENAME leaves links in place, so that adapter asks the
kernel for the final path. Signal PLATFORM-ERROR with operation :RESOLVE and
reason :MISSING when PATHNAME does not exist."))

(-> platform-pathname ((or string pathname)) pathname)
(defun platform-pathname (designator)
  "Return DESIGNATOR as a pathname, parsing a string through PLATFORM-PARSE-NAMESTRING."
  (if (stringp designator)
      (platform-parse-namestring *platform* designator)
      designator))

(defparameter *platform-application-directory-name* "autolith"
  "This is the per-user directory name if AUTOLITH_DIRECTORY_NAME is unset or empty.")

(-> platform-application-directory-name () string)
(defun platform-application-directory-name ()
  "Return the name of the per-user directories.

The name is read from the AUTOLITH_DIRECTORY_NAME environment variable. If the
variable is unset or empty, the name is *PLATFORM-APPLICATION-DIRECTORY-NAME*.
Signal PLATFORM-ERROR with operation :ROOTS and reason :REFUSED if the
variable does not name one portable directory."
  (let ((name (uiop:getenv "AUTOLITH_DIRECTORY_NAME")))
    (cond
      ((not (non-empty-string-p name))
       *platform-application-directory-name*)
      ((platform--portable-directory-name-p name)
       name)
      (t
       (error 'platform-error
              :message   (format nil "AUTOLITH_DIRECTORY_NAME ~S is not a portable directory name." name)
              :operation ':roots
              :reason    ':refused)))))

(-> platform-application-directory () pathname)
(defun platform-application-directory ()
  "Return the relative directory pathname named by PLATFORM-APPLICATION-DIRECTORY-NAME."
  (make-pathname :directory (list ':relative (platform-application-directory-name))))

(-> platform--portable-directory-name-p (string) boolean)
(defun platform--portable-directory-name-p (name)
  "Return true if NAME matches the ASCII pattern ^[A-Za-z0-9][A-Za-z0-9._-]*$."
  (flet ((portable-character-p (character)
           (and (char< character (code-char 128))
                (or (alphanumericp character)
                    (find character ".-_")))))
    (and (plusp (length name))
         (char< (char name 0) (code-char 128))
         (alphanumericp (char name 0))
         (every #'portable-character-p name)
         t)))

(defgeneric platform-file-uri (platform pathname)
  (:documentation "Encode an absolute native pathname as a percent-escaped file URI."))

(-> platform--encode-uri-path (string) string)
(defun platform--encode-uri-path (name)
  "Percent-encode each UTF-8 path segment while preserving URI separators."
  (format nil "~{~A~^/~}"
          (mapcar (lambda (part) (quri:url-encode part :encoding ':utf-8))
                  (uiop:split-string name :separator "/"))))

(defgeneric platform-path-status (platform pathname &key follow-links-p)
  (:documentation
   "Return PATHNAME's current PLATFORM-FILE-STATUS, or NIL when nothing exists there.

With FOLLOW-LINKS-P a symbolic link is reported as its target and a dangling
link as absent; otherwise the link itself is reported with kind :SYMBOLIC-LINK.
Signal PLATFORM-ERROR with operation :STATUS for any other failure."))

(defgeneric platform-open-regular-file (platform pathname &key follow-links-p)
  (:documentation
   "Open regular file PATHNAME for non-blocking octet input.

Return two values: an octet input stream whose CLOSE releases the file, and
the status observed on the opened object. Unless FOLLOW-LINKS-P, refuse to
open through a symbolic link. Signal PLATFORM-ERROR with operation :OPEN, using
reason :NOT-REGULAR for anything but a regular file, :SYMBOLIC-LINK for a
refused link, and :MISSING for an absent path."))

(defgeneric platform-list-directory (platform pathname &key limit)
  (:documentation
   "Return the entry names in directory PATHNAME without opening any entry.

Return two values: at most LIMIT names, excluding the current and parent
directory entries and in the order the host enumerates them, and whether more
entries remained. Signal PLATFORM-ERROR with operation :LIST when PATHNAME
cannot be enumerated."))

(defgeneric platform-make-private (platform pathname &key read-only-p)
  (:documentation
   "Restrict existing PATHNAME to the current user.

A directory stays usable only by its owner; a file becomes owner-readable and,
unless READ-ONLY-P, owner-writable. Signal PLATFORM-ERROR with operation
:PROTECT when the restriction cannot be applied."))

(defgeneric platform-make-read-only (platform pathname)
  (:documentation
   "Apply the host's read-only file permissions to PATHNAME.

POSIX uses mode 0444; Windows withholds owner write access and keeps the file
private. Signal PLATFORM-ERROR with operation :PROTECT when the change cannot
be applied."))

(defgeneric platform-file-uri-pathname (platform decoded-path)
  (:documentation "Parse a decoded local file-URI path using the host's pathname syntax."))

(defgeneric platform-file-permissions (platform pathname)
  (:documentation "Return the host's restorable access-permission value for PATHNAME."))

(defgeneric platform-permission-error-code-p (platform code)
  (:documentation "Return true when native CODE denotes a permission refusal on PLATFORM.")
  (:method ((platform platform) code)
    (declare (ignore code))
    nil))

(defgeneric platform-open-new-file (platform pathname)
  (:documentation
   "Exclusively create PATHNAME for octet output, preserving native failure codes.
The caller owns the returned stream. Signal PLATFORM-ERROR on creation failure."))

(defgeneric platform-ensure-directories-exist (platform pathname)
  (:documentation "Create PATHNAME's absent parent directories, preserving native failure codes."))

(-> platform--ensure-directories-exist (platform pathname function) null)
(defun platform--ensure-directories-exist (platform pathname create)
  "Create PATHNAME's parents with native CREATE, tolerating concurrent directory creation."
  (labels ((ensure-directory (directory)
             (let ((status (platform-path-status platform directory :follow-links-p t)))
               (unless (and status (eq (platform-file-status-kind status) ':directory))
                 (unless status
                   (let ((parent (uiop:pathname-parent-directory-pathname directory)))
                     (when (and parent (not (equal parent directory)))
                       (ensure-directory parent))))
                 (handler-case (funcall create directory)
                   (platform-error (condition)
                     (let ((actual (when (eq (platform-error-reason condition) ':exists)
                                     (platform-path-status platform directory :follow-links-p t))))
                       (unless (and actual (eq (platform-file-status-kind actual) ':directory))
                         (error condition)))))))))
    (ensure-directory (uiop:pathname-directory-pathname pathname)))
  nil)

(defgeneric (setf platform-file-permissions) (permissions platform pathname)
  (:documentation "Restore PERMISSIONS obtained from the same host onto PATHNAME."))

(defgeneric platform-delete-file (platform pathname)
  (:documentation
   "Remove one file, handling host read-only attributes and restoring them on failure."))

(defgeneric platform-copy-file-permissions (platform source target)
  (:documentation
   "Give TARGET the access permissions SOURCE currently has.

Signal PLATFORM-ERROR with operation :PROTECT when either file is unavailable."))

(defgeneric platform-set-file-times (platform pathname universal-time)
  (:documentation
   "Set PATHNAME's access and modification times to UNIVERSAL-TIME.

Signal PLATFORM-ERROR with operation :TIMES when the times cannot be set."))

(defgeneric platform-publish-new-file (platform source target)
  (:documentation
   "Atomically make SOURCE's content appear at absent TARGET.

Signal PLATFORM-ERROR with operation :PUBLISH and reason :EXISTS when TARGET is
already occupied, leaving it untouched. Whether SOURCE remains afterwards is
platform-specific, so callers delete it only when it still exists."))

(defgeneric platform-replace-file (platform source target)
  (:documentation
   "Atomically rename SOURCE to exact TARGET, replacing any existing TARGET.

Neither pathname is merged with defaults. Signal PLATFORM-ERROR with operation
:REPLACE when the rename fails."))

(defgeneric platform-executable-file-p (platform pathname)
  (:documentation
   "Return true when PATHNAME names a file the current user may execute."))

(defgeneric platform-make-temporary-directory (platform parent prefix)
  (:documentation
   "Atomically create a private directory named PREFIX plus a random suffix
beneath PARENT and return it as a directory pathname.

Signal PLATFORM-ERROR with operation :CREATE when no directory could be made."))

(defgeneric platform-delete-directory-tree (platform pathname
                                            &key validate if-does-not-exist)
  (:documentation
   "Delete the directory tree at PATHNAME as UIOP:DELETE-DIRECTORY-TREE does.

VALIDATE and IF-DOES-NOT-EXIST keep their UIOP meanings. Windows first clears
the read-only attribute that git and other tools leave on files, since deleting
such a file is refused there while POSIX consults only the directory."))


;;;; -- Terminal and Shell --

(defgeneric platform-watch-terminal-resize (platform function)
  (:documentation
   "Call FUNCTION with no arguments whenever the controlling terminal changes size.

Return a token for PLATFORM-UNWATCH-TERMINAL-RESIZE. FUNCTION may run in an
interrupt context and must do no more than record the event."))

(defgeneric platform-unwatch-terminal-resize (platform token)
  (:documentation
   "Stop the resize notifications identified by TOKEN."))

(defgeneric platform-shell-command-line (platform command)
  (:documentation
   "Return the program and arguments that run shell COMMAND on this host."))

(defgeneric platform-shell-sessions-p (platform)
  (:documentation "Return whether this host supports supervised reusable shell sessions."))

(defmethod platform-shell-sessions-p ((platform platform))
  "Withhold reusable shells where the bounded pipe transport is unavailable."
  nil)

(defgeneric platform-shell-session-programs (platform)
  (:documentation "Resolve all reusable shell executables once, before entering its sandbox."))

(defgeneric platform-shell-session-read-record (platform pathname limit)
  (:documentation "Read at most LIMIT bytes from a regular protocol file without following links or blocking on special files."))

(defgeneric platform-shell-session-delete-directory (platform pathname)
  (:documentation "Delete an owned session root without traversing a top-level symbolic link."))

(defgeneric platform-shell-session-start-command (platform directory &key programs)
  (:documentation "Return the lifetime supervisor command using private DIRECTORY."))

(defgeneric platform-shell-session-command-line (platform directory &key programs)
  (:documentation "Return the resolved reusable shell executable and lifetime supervisor arguments."))

(defgeneric platform-shell-session-frame (platform control-directory directory &key merge-output-p programs)
  (:documentation "Frame one sourced command with out-of-band completion and cwd records."))

(defgeneric platform-shell-session-reader-command (platform directory &key merge-output-p programs)
  (:documentation "Return the trusted command draining session pipes into retained bounded capture."))

(defmethod platform-shell-session-start-command ((platform platform) directory &key programs)
  "Refuse reusable shells before allocating host resources."
  (declare (ignore directory programs))
  (error 'platform-capability-unavailable
         :capability ':shell-sessions
         :message    "Reusable shell sessions are unavailable on this host."))

(defgeneric platform-open-url (platform url)
  (:documentation
   "Hand web URL to the host's default browser without waiting for it.

Return true when the launcher started and NIL when it could not. Callers
validate that URL is an http or https URL before asking."))

(-> platform--launch-quietly (list) boolean)
(defun platform--launch-quietly (command)
  "Start COMMAND detached from this process's streams, reporting whether it began."
  (handler-case
      (progn
        (uiop:launch-program command
                             :input        nil
                             :output       nil
                             :error-output nil)
        t)
    (error ()
      nil)))


;;;; -- Command Sandboxes --

(defgeneric platform-call-with-command-sandbox
    (platform workspace function &key writable-roots read-roots grants backend proxy-port isolated-p)
  (:documentation
   "Call FUNCTION with a workspace sandbox policy and optional child environment.

Own temporary scopes and serialize overlapping host ACL changes until FUNCTION
returns or unwinds. Nonempty WRITABLE-ROOTS replace the default workspace write
scope with explicit owned directories. READ-ROOTS add existing read-only directories
on hosts that confine reads. FUNCTION accepts POLICY and ENVIRONMENT and must wait
for its command and descendants before returning. GRANTS are permission plists.
BACKEND optionally requires a particular filtered backend. PROXY-PORT belongs to
the channel broker. ISOLATED-P keeps internal operations off the network."))

(defmethod platform-call-with-command-sandbox ((platform platform) workspace function
                                               &key writable-roots read-roots grants backend proxy-port isolated-p)
  "Use explicit POSIX write scopes and private scratch space for owned operations."
  (declare (ignore read-roots))
  (let ((temporary (when writable-roots
                     (platform-make-temporary-directory
                      platform (uiop:temporary-directory) "autolith-command-"))))
    (unwind-protect
         (let* ((policy (platform--command-policy
                         :workspace      workspace
                         :writable-roots writable-roots
                         :temporary      temporary
                         :grants         grants
                         :backend        backend
                         :isolated-p     isolated-p))
                (proxy  (platform-proxy-environment policy proxy-port)))
           (funcall function policy
                    (append proxy
                            (when temporary
                              (loop for name in '("TMPDIR" "TMP" "TEMP")
                                    collect (format nil "~A=~A" name (namestring temporary))))
                            (when proxy
                              (list "LANG=en_US.UTF-8" (format nil "PATH=~A" (or (uiop:getenv "PATH") "/usr/bin:/bin")))))))
      (when temporary
        (platform-delete-directory-tree platform temporary
                                        :validate t :if-does-not-exist ':ignore)))))

(-> platform-command-sandbox-deny-roots (platform) list)
(defun platform-command-sandbox-deny-roots (platform)
  "Return canonical blacklist and private directory roots for PLATFORM."
  (remove-duplicates
   (mapcar #'canonical-pathname
           (append (tool-path-blacklist--roots)
                   (list (platform-application-root platform ':config)
                         (platform-application-root platform ':state))
                   (when *configuration*
                     (list (config :config-root) (config :state-root)))
                  (when *configuration*
                    (loop for key in '(:codex-auth-path :grok-bootstrap-auth-path)
                          for file = (config key)
                          when (and file (probe-file file)) collect file))
                  (loop for name in '(".ssh/" ".aws/" ".gnupg/" ".codex/" ".grok/")
                         for path = (merge-pathnames name (user-homedir-pathname))
                         when (uiop:directory-exists-p path)
                           collect path)))
   :test #'equal))

(-> platform--sandbox-network (list) keyword)
(defun platform--sandbox-network (grants)
  "Return the network permission of GRANTS and the configured baseline."
  (let ((network (if *configuration* (config :sandbox-default-network) ':isolated)))
    (dolist (grant grants)
      (let ((domains (getf grant :network-domains)))
        (unless (and (proper-list-p domains) (every #'sandbox-domain-pattern-p domains))
          (error 'platform-capability-unavailable :capability ':command-sandbox
                                                  :message "Use valid domain names or wildcard subdomains."))
        (when (and *configuration* (getf grant :unrestricted-p) (not (config :sandbox-allow-unrestricted-p)))
          (error 'platform-capability-unavailable :capability ':command-sandbox
                                                  :message "Unrestricted sandbox grants are disabled."))
        (cond
          ((or (getf grant :unrestricted-p) (eq (getf grant :network) ':enabled))
           (when (and *configuration* (not (config :sandbox-allow-full-network-p)))
             (error 'platform-capability-unavailable :capability ':command-sandbox
                                                     :message "Full network grants are disabled. Request domains instead."))
           (setf network ':enabled))
          ((and (not (eq network ':enabled)) (or domains (eq (getf grant :network) ':proxy-only)))
           (setf network ':proxy-only)))))
    (when (and (eq network ':proxy-only) (not (sandbox-supported-p ':network-proxy-only)))
      (error 'platform-capability-unavailable :capability ':command-sandbox
                                              :message "Proxy-only networking requires Linux with Bubblewrap and the cl-exec-sandbox helper."))
    network))

(-> platform-session-grants (list) list)
(defun platform-session-grants (grants)
  "Snapshot launch permissions. Domain lists belong to the live proxy, not the process."
  (let ((network (platform--sandbox-network grants)))
    (append (loop for grant in grants
                  if (not (getf grant :network-domains))
                    collect grant
                  else when (or (getf grant :read-roots) (getf grant :write-roots)
                                (getf grant :allow-metadata-write))
                         collect (list :read-roots (getf grant :read-roots)
                                       :write-roots (getf grant :write-roots)
                                       :allow-metadata-write (getf grant :allow-metadata-write)))
            (when (eq network ':proxy-only)
              (list '(:network :proxy-only))))))

(-> platform-proxy-environment (cl-exec-sandbox:sandbox-policy (option integer)) list)
(defun platform-proxy-environment (policy port)
  "Return broker proxy bindings for POLICY. Require a live PORT for proxy-only plans."
  (when (eq (cl-exec-sandbox:sandbox-policy-network policy) ':proxy-only)
    (unless (typep port '(integer 1 65535))
      (error 'platform-capability-unavailable :capability ':command-sandbox
                                              :message "Proxy-only networking requires a channel broker."))
    (loop for name in '("HTTP_PROXY" "HTTPS_PROXY" "ALL_PROXY" "http_proxy" "https_proxy" "all_proxy")
          collect (format nil "~A=http://127.0.0.1:~D" name port))))

(-> platform--check-sandbox-path (pathname list) pathname)
(defun platform--check-sandbox-path (path denied)
  "Reject paths below DENIED because filtered backends apply narrower rules last."
  (let ((canonical (canonical-pathname path)))
    (when (some (lambda (root) (pathname-within-p canonical root)) denied)
      (error 'platform-capability-unavailable
             :capability ':command-sandbox
             :message    (format nil "Choose a path outside the protected directory: ~A." path)))
    canonical))

(-> platform--sandbox-grant-paths (list keyword list &key (:approved-grants list)) list)
(defun platform--sandbox-grant-paths (grants key denied &key approved-grants)
  "Require new paths in GRANTS and omit missing paths only from APPROVED-GRANTS."
  (remove-duplicates
   (loop for group in (list grants approved-grants)
         for approved-p in '(nil t)
         append (loop for name in (loop for grant in group append (getf grant key))
                      for path = (uiop:parse-native-namestring name)
                      for canonical = (platform--check-sandbox-path path denied)
                      for exists-p = (probe-file path)
                      unless (and (uiop:absolute-pathname-p path) (or exists-p approved-p))
                        do (error 'platform-capability-unavailable
                                  :capability ':command-sandbox
                                  :message    (format nil "Request an existing absolute path instead of ~A." name))
                      when (and exists-p (not (uiop:pathname-equal path canonical)))
                        do (error 'platform-capability-unavailable
                                  :capability ':command-sandbox
                                  :message    (format nil "The grant target changed. Request its canonical path: ~A." canonical))
                      when exists-p collect canonical))
   :test #'equal))

(-> platform-check-command-sandbox
    (list &key (:backend t) (:isolated-p boolean) (:approved-grants list)) list)
(defun platform-check-command-sandbox (requests &key backend isolated-p approved-grants)
  "Check new REQUESTS against APPROVED-GRANTS and return the effective sandbox scopes."
  (let* ((grants     (append requests approved-grants))
         (network    (if isolated-p ':isolated (platform--sandbox-network grants)))
         (capability (cl-exec-sandbox:sandbox-filtered-capability :network network))
         (host       (cl-exec-sandbox:sandbox-capability-backend capability))
         (reason     (cl-exec-sandbox:sandbox-capability-reason capability)))
    (unless (and (cl-exec-sandbox:sandbox-capability-available-p capability)
                 (or (null backend) (eq backend host)))
      (error 'platform-capability-unavailable
             :capability ':command-sandbox
             :message    (format nil "Cannot use ~S with ~S networking (host ~S, ~S). ~A"
                                 (or backend host) network host reason
                                 (if (eq reason ':unsupported-network)
                                     "Request isolated networking without unrestricted access."
                                     "Check the host sandbox installation and backend selection."))))
    (let* ((denied       (platform-command-sandbox-deny-roots *platform*))
           (reads        (platform--sandbox-grant-paths requests ':read-roots denied :approved-grants approved-grants))
           (writes       (platform--sandbox-grant-paths requests ':write-roots denied :approved-grants approved-grants))
           (unrestricted (some (lambda (grant) (getf grant ':unrestricted-p)) grants))
           (metadata     (unless unrestricted
                           (set-difference '(".git" ".agents" ".codex")
                                           (loop for grant in grants
                                                 append (getf grant ':allow-metadata-write))
                                           :test #'string=))))
      (dolist (path writes)
        (when (intersection metadata (append (pathname-directory path) (list (file-namestring path)))
                            :test #'string-equal)
          (error 'platform-capability-unavailable
                 :capability ':command-sandbox
                 :message    "Request metadata access before writing protected metadata.")))
      (when (eq host ':appcontainer)
        (dolist (path (append denied reads writes))
          (when (or (not (pathname-device path))
                    (and (uiop:directory-pathname-p path) (equal (pathname-directory path) '(:absolute))))
            (error 'platform-capability-unavailable
                   :capability ':command-sandbox
                   :message    "Request a local path below a drive root for AppContainer."))
          (unless (probe-file path)
            (error 'platform-capability-unavailable
                   :capability ':command-sandbox
                   :message    (format nil "Create ~A before requesting an AppContainer deny rule." path)))))
      (list :denied denied :reads reads :writes writes :network network
            :unrestricted-p unrestricted :metadata metadata))))

(-> platform--command-policy
    (&key (:workspace pathname) (:writable-roots list) (:additional-writable-roots list)
          (:temporary (option pathname)) (:isolated-p boolean)
          (:read-roots list) (:grants list) (:backend t) (:appcontainer-p boolean))
    cl-exec-sandbox:sandbox-policy)
(defun platform--command-policy (&key workspace writable-roots additional-writable-roots
                                      temporary read-roots grants backend appcontainer-p isolated-p)
  "Compile baseline scopes, GRANTS and mandatory denies into one filtered policy."
  (let* ((scopes       (platform-check-command-sandbox nil :approved-grants grants
                                                          :backend backend :isolated-p isolated-p))
         (denied       (getf scopes ':denied))
         (unrestricted (getf scopes ':unrestricted-p))
         (metadata     (getf scopes ':metadata))
         (roots        (remove-duplicates
                        (loop for path in (append (or writable-roots (list workspace))
                                                  additional-writable-roots
                                                  (when temporary (list temporary)))
                              collect (platform--check-sandbox-path path denied))
                        :test #'equal))
         (scratch      (unless (or temporary appcontainer-p)
                         (remove-duplicates
                          (loop for path in (list #P"/tmp/" (uiop:temporary-directory))
                                collect (platform--check-sandbox-path path denied))
                          :test #'equal)))
         (writes       (append roots scratch (getf scopes ':writes)))
         (rules        (list (cl-exec-sandbox:make-filesystem-rule
                              :kind ':special :path ':workspace-roots :access ':write))))
    (flet ((add-path (path access)
             (push (cl-exec-sandbox:make-filesystem-rule :kind ':path :path path :access access)
                   rules)))
      (unless appcontainer-p
        (push (cl-exec-sandbox:make-filesystem-rule
               :kind ':special :path ':root :access (if unrestricted ':write ':read)) rules)
        (dolist (path scratch)
          (add-path path ':write)))
      (dolist (path read-roots)
        (add-path (platform--check-sandbox-path path denied) ':read))
      (unless unrestricted
        (dolist (path (getf scopes ':writes))
          (add-path path ':write))
        ;; A nested read rule revokes writes on both Seatbelt and bubblewrap.
        (dolist (path (getf scopes ':reads))
          (unless (some (lambda (root) (or (equal root path)
                                           (and (uiop:directory-pathname-p root)
                                                (uiop:subpathp path root))))
                        writes)
            (add-path path ':read))))
      (dolist (path denied)
        (add-path path ':deny)))
    (cl-exec-sandbox:make-sandbox-policy
     :workspace-roots          roots
     :filesystem-rules         (nreverse rules)
     :protected-metadata-names (if writable-roots (remove ".git" metadata :test #'string=) metadata)
     :network                  (getf scopes ':network)
     :mount-proc-p             (not appcontainer-p)
     :isolate-processes-p      (not appcontainer-p))))


;;;; -- Lisp Worker Sandboxes --

(-> platform--worker-environment (list pathname) list)
(defun platform--worker-environment (command temporary)
  "Return the runtime environment for COMMAND with private scratch and ASDF output."
  (let* ((directory (uiop:native-namestring temporary))
         (cache     (uiop:native-namestring (merge-pathnames "cache/" temporary)))
         (source    (uiop:getenvp "AUTOLITH_SBCL_SOURCE_ROOT"))
         (runtime   (supervised-process-command-environment command))
         (nix       (find-if (lambda (entry) (uiop:string-prefix-p "AUTOLITH_NIX_SOURCE_ROOT=" entry))
                             runtime)))
    ;; Source launches on Nix require the packaged source-to-FASL mapping.
    ;; The loader replaces the output for Autolith with AUTOLITH_ASDF_CACHE.
    (append (loop for name in '("HOME" "TMPDIR" "TMP" "TEMP")
                  collect (format nil "~A=~A" name directory))
            (list (format nil "XDG_CACHE_HOME=~A" cache)
                  (format nil "AUTOLITH_ASDF_CACHE=~A" cache))
            (unless nix
              (list (format nil "ASDF_OUTPUT_TRANSLATIONS=/:~A" cache)))
            (when source
              (list (format nil "AUTOLITH_SBCL_SOURCE_ROOT=~A" source)))
            (loop for entry in runtime
                  for name = (subseq entry 0 (position #\= entry))
                  unless (or (member name '("TMPDIR" "TMP" "TEMP" "AUTOLITH_ASDF_CACHE") :test #'equal)
                             (and (not nix) (equal name "ASDF_OUTPUT_TRANSLATIONS")))
                    collect entry))))

(-> platform-worker-plan
    (&key (:configuration configuration) (:command list) (:writable-roots list) (:grants list)
          (:backend t) (:temporary pathname) (:image-root (option pathname)) (:proxy-port (option integer)))
    cl-exec-sandbox:sandbox-plan)
(defun platform-worker-plan (&key configuration command writable-roots grants backend temporary image-root proxy-port)
  "Build a filtered worker plan for COMMAND. The caller owns TEMPORARY and the returned plan."
  (unless (platform-supports-p *platform* ':worker-sandbox)
    (error 'platform-capability-unavailable
           :capability ':worker-sandbox
           :message    "The worker launcher cannot hold the AppContainer ACL lock until process exit."))
  (let* ((*configuration* configuration)
         (workspace       (config :working-directory configuration))
         (scratch         (platform-truename *platform* temporary))
         (policy          (platform--command-policy
                           :workspace                 workspace
                           :additional-writable-roots writable-roots
                           :temporary                 scratch
                           :grants                    grants
                           :backend                   backend))
         (proxy           (platform-proxy-environment policy proxy-port)))
    ;; POSIX policies already include host reads for SBCL, ASDF, and the Nix store.
    ;; Never add a narrower runtime allow under a mandatory deny.
    (when image-root
      (platform--check-sandbox-path image-root (platform-command-sandbox-deny-roots *platform*)))
    (cl-exec-sandbox:sandbox-build-plan
     (first command) (rest command)
     :working-directory   workspace
     :policy              policy
     :environment         (append proxy (platform--worker-environment command scratch))
     ;; The outer helper sets CL_EXEC_SANDBOX_PROXY_ROUTES after env -i.
     ;; A second --clearenv inside Bubblewrap would erase the routing table.
     :clear-environment-p (null proxy))))

(-> platform-worker-plan-command (cl-exec-sandbox:sandbox-plan) list)
(defun platform-worker-plan-command (plan)
  "Return launch arguments for PLAN, including the private environment on Seatbelt."
  ;; Bubblewrap already encodes --clearenv and --setenv in its arguments.
  (let ((environment (cl-exec-sandbox:sandbox-plan-environment plan)))
    (append (when environment
              (list* "/usr/bin/env" "-i" environment))
            (list (uiop:native-namestring (cl-exec-sandbox:sandbox-plan-program plan)))
            (cl-exec-sandbox:sandbox-plan-arguments plan))))


;;;; -- Broker Guest Launch --

(defgeneric platform-launch-guest (platform plan fd)
  (:documentation "Launch PLAN with only FD inherited beyond standard I/O.
Return a UIOP process with input and output streams. The caller retains FD and PLAN."))

(defgeneric platform-guest-fd (platform)
  (:documentation "Consume AUTOLITH_BROKER_FD and return the close-on-exec control socket."))

(defmethod platform-launch-guest ((platform platform) plan fd)
  (declare (ignore plan fd))
  (platform--fd-unavailable))

(defmethod platform-guest-fd ((platform platform))
  (platform--fd-unavailable))

(-> platform-guest-plan
    (&key (:configuration configuration) (:command list) (:scratch pathname) (:fd integer)
          (:read-roots list))
    cl-exec-sandbox:sandbox-plan)
(defun platform-guest-plan (&key configuration command scratch fd read-roots)
  "Build a network-isolated plan for COMMAND with only private SCRATCH writable."
  (unless (platform-supports-p *platform* ':fd-passing)
    (platform--fd-unavailable))
  (let* ((*configuration* configuration)
         (workspace       (config :working-directory configuration))
         (private         (platform-truename *platform* scratch))
         (policy          (platform--command-policy :workspace private :temporary private
                                                    :read-roots read-roots :isolated-p t))
         (environment     (list "LANG=en_US.UTF-8" "PATH=/usr/bin:/bin"
                                (format nil "HOME=~A" (uiop:native-namestring private))
                                (format nil "TMPDIR=~A" (uiop:native-namestring private))
                                (format nil "AUTOLITH_BROKER_FD=~D" fd))))
    (when (or (pathname-within-p workspace private) (pathname-within-p private workspace))
      (error 'platform-error :operation ':guest
             :message "Choose a private guest directory outside the workspace."))
    (cl-exec-sandbox:sandbox-build-plan
     (first command) (rest command)
     :working-directory   workspace
     :policy              policy
     :environment         environment
     :clear-environment-p t)))


;;;; -- Local Sockets --

(defgeneric platform-local-listener (platform pathname &key backlog)
  (:documentation
   "Bind a private listening stream socket to filesystem PATHNAME.

Return the socket after it accepts up to BACKLOG pending connections. Signal
PLATFORM-CAPABILITY-UNAVAILABLE without the :LOCAL-SOCKETS capability."))

(defgeneric platform-socketpair (platform)
  (:documentation "Return two close-on-exec control socket descriptors as separate values."))

(defgeneric platform-pipe (platform)
  (:documentation "Return the read and write descriptors of a close-on-exec pipe as separate values."))

(defgeneric platform-read-pipe (platform fd buffer)
  (:documentation "Set FD to nonblocking mode and read into the nonempty simple octet vector BUFFER.
Return the byte count, zero at EOF or NIL if the caller should retry later."))

(defmethod platform-read-pipe ((platform platform) fd buffer)
  (declare (ignore fd buffer))
  (platform--fd-unavailable))

(defgeneric platform-close-fd (platform fd)
  (:documentation "Close the owned descriptor FD and signal PLATFORM-ERROR on failure."))

(defgeneric platform-fd-stream (platform fd direction)
  (:documentation "Return a binary stream that owns FD on success. DIRECTION is :INPUT or :OUTPUT."))

(defgeneric platform-fd-cloexec-p (platform fd)
  (:documentation "Return true if FD will close on exec."))

(defgeneric platform-send-frame (platform fd object &optional descriptors)
  (:documentation "Send one control OBJECT and copies of up to three pipe DESCRIPTORS over FD.
Serialize sends on each socket. Close the connection after any transport error."))

(defgeneric platform-receive-frame (platform fd)
  (:documentation "Return a control object and a list of owned pipe descriptors from FD.
Signal END-OF-FILE between frames and PLATFORM-ERROR for malformed or incomplete frames."))

(-> platform--fd-unavailable () nil)
(defun platform--fd-unavailable ()
  "Signal that the host lacks the descriptor transport."
  (error 'platform-capability-unavailable
         :capability ':fd-passing
         :message    "Descriptor passing requires Linux or macOS."))

(defmethod platform-socketpair ((platform platform))
  (platform--fd-unavailable))

(defmethod platform-pipe ((platform platform))
  (platform--fd-unavailable))

(defmethod platform-close-fd ((platform platform) fd)
  (declare (ignore fd))
  (platform--fd-unavailable))

(defmethod platform-fd-stream ((platform platform) fd direction)
  (declare (ignore fd direction))
  (platform--fd-unavailable))

(defmethod platform-fd-cloexec-p ((platform platform) fd)
  (declare (ignore fd))
  (platform--fd-unavailable))

(defmethod platform-send-frame ((platform platform) fd object &optional descriptors)
  (declare (ignore fd object descriptors))
  (platform--fd-unavailable))

(defmethod platform-receive-frame ((platform platform) fd)
  (declare (ignore fd))
  (platform--fd-unavailable))

(-> platform--frame-error (string) nil)
(defun platform--frame-error (message)
  "Reject a malformed control frame with MESSAGE."
  (error 'platform-error :operation ':frame :message message))

(defparameter *platform-frame-byte-limit* 1048576
  "The maximum UTF-8 size of one control object.")

(defparameter *platform-frame-descriptor-limit* 3
  "The number of pipe descriptors for child standard I/O.")

(-> platform--frame-token (string) (or symbol integer))
(defun platform--frame-token (token)
  "Decode one integer, boolean or existing keyword without interning peer input."
  (cond
    ((string= token "T")
     t)
    ((string= token "NIL")
     nil)
    ((uiop:string-prefix-p ":" token)
     (or (and (<= 2 (length token) 256)
              (every (lambda (ch) (or (alphanumericp ch) (find ch "-_*./?"))) (subseq token 1))
              (find-symbol (subseq token 1) :keyword))
         (platform--frame-error "Unknown control keyword.")))
    ((and (<= 1 (length token) 40)
          (digit-char-p (char token (1- (length token))))
          (every #'digit-char-p (subseq token (if (char= (char token 0) #\-) 1 0))))
     (let ((integer (parse-integer token)))
       (unless (typep integer '(signed-byte 128))
         (platform--frame-error "Control integer exceeds the limit."))
       integer))
    (t
     (platform--frame-error "Invalid control token."))))

(-> platform--frame-decode ((simple-array (unsigned-byte 8) (*))) t)
(defun platform--frame-decode (bytes)
  "Decode one bounded control form. Use the standard reader only for quoted strings."
  (let* ((*read-eval* nil)
         (*readtable* (copy-readtable nil))
         (text        (handler-case (sb-ext:octets-to-string bytes :external-format ':utf-8)
                        (sb-int:character-decoding-error ()
                          (platform--frame-error "Invalid control UTF-8."))))
         (size        (length text))
         (position    0))
    (labels ((peek ()
               (when (= position size)
                 (platform--frame-error "Incomplete control form."))
               (char text position))

             (next (depth)
               (when (> depth 64)
                 (platform--frame-error "The control form is too deeply nested."))
               (case (peek)
                 (#\(
                  (incf position)
                  (loop until (char= (peek) #\))
                        collect (next (1+ depth))
                        do (case (peek)
                             (#\Space
                              (incf position))
                             (#\)
                              nil)
                             (otherwise
                              (platform--frame-error "Missing control list separator.")))
                        finally (incf position)))
                 (#\"
                  (multiple-value-bind (string end)
                      (handler-case (read-from-string text t nil :start position :preserve-whitespace t)
                        (reader-error ()
                          (platform--frame-error "Malformed control string."))
                        (end-of-file ()
                          (platform--frame-error "Incomplete control string.")))
                    (setf position end)
                    string))
                 (otherwise
                  (let ((start position))
                    (setf position (or (position-if (lambda (ch) (find ch " )")) text :start start)
                                       size))
                    (platform--frame-token (subseq text start position)))))))
      (prog1 (next 0)
        (unless (= position size)
          (platform--frame-error "Trailing control data."))))))

(-> platform--frame-encode (t) (simple-array (unsigned-byte 8) (*)))
(defun platform--frame-encode (object)
  "Encode a bounded tree of lists, strings, integers, booleans and keywords."
  (let ((count 0))
    (labels ((check (value depth)
               (when (or (> depth 64) (> (incf count) *platform-frame-byte-limit*))
                 (platform--frame-error "The control object exceeds the size or depth limit."))
               (typecase value
                 (cons
                  (loop for tail = value then (rest tail)
                        while tail
                        do (unless (consp tail)
                             (platform--frame-error "Control lists must be proper."))
                           (check (first tail) (1+ depth))))
                 (string
                  (incf count (length value)))
                 (keyword
                  (incf count (length (symbol-name value))))
                 ((or boolean (signed-byte 128))
                  nil)
                 (otherwise
                  (platform--frame-error "Unsupported control value.")))))
      (check object 0)
      (when (> count *platform-frame-byte-limit*)
        (platform--frame-error "The control object exceeds the size limit.")))
    (let* ((text  (with-standard-io-syntax
                    (write-to-string object :readably nil :escape t :pretty nil)))
           (bytes (sb-ext:string-to-octets text :external-format ':utf-8)))
      (unless (and (<= (length bytes) *platform-frame-byte-limit*)
                   (equal (platform--frame-decode bytes) object))
        (platform--frame-error "Invalid or oversized control object."))
      bytes)))


;;;; -- Status Comparison --

(-> platform-file-status-same-object-p
    (platform-file-status platform-file-status)
    boolean)
(defun platform-file-status-same-object-p (left right)
  "Return true when LEFT and RIGHT observed the same filesystem object."
  (and (equal (platform-file-status-identity left)
              (platform-file-status-identity right))
       t))


;;;; -- Shared File Methods --

(-> platform--file-status (file-information) platform-file-status)
(defun platform--file-status (information)
  "Convert ls-compat INFORMATION to a platform file status."
  (make-instance 'platform-file-status
                 :kind              (file-information-kind information)
                 :identity          (file-information-identity information)
                 :size              (file-information-size information)
                 :modification-time (file-information-modification-time information)
                 :change-time       (file-information-change-time information)
                 :owned-p           (file-information-owned-p information)
                 :private-p         (file-information-private-p information)
                 :read-only-p       (file-information-read-only-p information)))

(-> platform--file-failure (keyword t file-error) nil)
(defun platform--file-failure (operation pathname condition)
  "Signal PLATFORM-ERROR for ls-compat file CONDITION raised by OPERATION on PATHNAME."
  (error 'platform-error
         :message   (princ-to-string condition)
         :operation operation
         :pathname  (and pathname (pathname pathname))
         :reason    (typecase condition
                      (file-operation-failed
                       (file-operation-failed-reason condition))
                      (not-regular-file
                       (if (eq (not-regular-file-kind condition) ':symbolic-link)
                           ':symbolic-link
                           ':not-regular))
                      (link-target-exists
                       ':exists)
                      (t
                       ':failed))
         :code      (and (typep condition 'file-operation-failed)
                         (file-operation-failed-code condition))))

(defmethod platform-path-status ((platform platform) pathname &key follow-links-p)
  "Observe PATHNAME through ls-compat, reporting a missing object as NIL."
  (declare (ignore platform))
  (handler-case
      (platform--file-status (file-information pathname :follow-links-p follow-links-p))
    (file-operation-failed (condition)
      (if (eq (file-operation-failed-reason condition) ':missing)
          nil
          (platform--file-failure ':status pathname condition)))))

(defmethod platform-open-regular-file ((platform platform) pathname &key follow-links-p)
  "Open regular file PATHNAME through ls-compat for non-blocking octet input."
  (declare (ignore platform))
  (handler-case
      (multiple-value-bind (stream information)
          (ls-compat.posix:open-regular-file pathname :follow-links-p follow-links-p)
        (values stream (platform--file-status information)))
    (file-error (condition)
      (platform--file-failure ':open pathname condition))))

(defmethod platform-list-directory ((platform platform) pathname
                                    &key (limit most-positive-fixnum))
  "Enumerate PATHNAME's entry names through ls-compat without inspecting them."
  (declare (ignore platform))
  (handler-case
      (directory-names pathname :limit limit)
    (file-error (condition)
      (platform--file-failure ':list pathname condition))))

(defmethod platform-publish-new-file ((platform platform) source target)
  "Hard-link SOURCE to absent TARGET through ls-compat, refusing an occupied TARGET."
  (declare (ignore platform))
  (handler-case
      (link-file source target)
    (file-error (condition)
      (platform--file-failure ':publish target condition)))
  nil)

(defmethod platform-truename ((platform platform) pathname)
  "Resolve PATHNAME through every symbolic link, junction included, with ls-compat."
  (declare (ignore platform))
  (handler-case
      (resolve-pathname pathname)
    (file-error (condition)
      (platform--file-failure ':resolve pathname condition))))


;;;; -- Anonymous Public HTTP --

(defgeneric platform-public-http-response (platform source)
  (:documentation "Open an anonymous GET of SOURCE, returning a binary stream and status.
Disable redirects, credentials, cookies, proxies and connection reuse. The caller
owns the response stream and must bound its body before allocating it."))

(defgeneric platform-http-supervision-required-p (platform)
  (:documentation "Return true when native HTTP calls require a supervised child for cancellation."))

(defmethod platform-http-supervision-required-p ((platform platform))
  "Use the portable socket transport in the calling process."
  (declare (ignore platform))
  nil)

(defmethod platform-public-http-response ((platform platform) source)
  "Open the streaming Dexador response without ambient authentication or proxies."
  (declare (ignore platform))
  (dex:request source :method ':get
                     :headers '(("Accept" . "application/json")
                                ("Accept-Encoding" . "gzip"))
                     :max-redirects 0 :connect-timeout nil :read-timeout nil
                     :keep-alive nil :use-connection-pool nil :want-stream t :force-binary t
                     :proxy nil :insecure nil :verbose nil))


;;;; -- Conditions --

(define-condition platform-error (autolith-error)
  ((operation
    :initarg       :operation
    :reader        platform-error-operation
    :type          keyword
    :documentation "The platform operation that failed, such as :OPEN or :PUBLISH.")
   (pathname
    :initarg       :pathname
    :initform      nil
    :reader        platform-error-pathname
    :type          (option pathname)
    :documentation "The pathname involved, when the operation named one.")
   (reason
    :initarg       :reason
    :initform      ':failed
    :reader        platform-error-reason
    :type          platform-failure-reason
    :documentation "The portable discriminator callers recover on.")
   (code
    :initarg       :code
    :initform      nil
    :reader        platform-error-code
    :type          (option integer)
    :documentation "The operating-system error number, when one was reported."))
  (:documentation "A platform operation failed in a way callers distinguish by reason."))

(define-condition platform-capability-unavailable (autolith-error)
  ((capability
    :initarg       :capability
    :reader        platform-capability-unavailable-capability
    :type          keyword
    :documentation "The capability this host withholds."))
  (:documentation "A capability is withheld on this host for a user-visible reason."))

(defmethod platform-process-resident-bytes ((platform platform) process-id)
  "Observe the resident bytes of PROCESS-ID."
  (ls-compat.posix:process-resident-bytes process-id))

(defmethod platform-process-parent-snapshot ((platform platform))
  "Observe parent relationships and whether the observation completed."
  (ls-compat.posix:process-parent-snapshot))

(defmethod platform-process-alive-p ((platform platform) process-id)
  "Probe PROCESS-ID with signal zero through ls-compat."
  (process-alive-p process-id))

(defmethod platform-delete-file ((platform platform) pathname)
  "Remove the exact native pathname through ls-compat."
  (handler-case (ls-compat.posix:remove-file pathname)
    (file-error (condition)
      (platform--file-failure ':delete pathname condition))))

(defmethod platform-replace-file ((platform platform) source target)
  "Rename SOURCE over TARGET through ls-compat."
  (handler-case (ls-compat.posix:replace-file source target)
    (file-error (condition)
      (platform--file-failure ':replace target condition))))

(defmethod platform-make-temporary-directory ((platform platform)
                                              parent prefix)
  "Create a private temporary directory through ls-compat."
  (handler-case (ls-compat.posix:make-temporary-directory parent prefix)
    (file-error (condition)
      (platform--file-failure ':create parent condition))))

(defmethod platform-delete-directory-tree ((platform platform) pathname
                                           &rest arguments
                                           &key validate if-does-not-exist)
  "Remove PATHNAME's tree through ls-compat with the caller's policy."
  (declare (ignore platform validate if-does-not-exist))
  (apply #'ls-compat.posix:delete-directory-tree pathname arguments))


;;;; -- Host Executables --

(-> sbcl-command () string)
(defun sbcl-command ()
  "Return the configured SBCL executable, or sbcl from PATH."
  (let ((configured-command (uiop:getenv "AUTOLITH_SBCL")))
    (if (non-empty-string-p configured-command)
        configured-command
        "sbcl")))
