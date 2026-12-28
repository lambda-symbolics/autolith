(in-package #:autolith)

;;;; -- Private Shell Capture Artifacts --

(defparameter *shell-log-capture-byte-limit* (* 64 1024 1024)
  "Maximum retained raw bytes per stream.")

(defparameter *shell-log-retention-age* (* 30 24 60 60)
  "The age in seconds at which the output of a finished command is deleted.")

(defparameter *shell-log-manifest-byte-limit* 16384
  "Maximum size of a manifest in bytes.")

(defvar *shell-log-active* (make-hash-table :test #'equal :synchronized t)
  "The leases of the capture directories used by running commands in this process.")

(define-condition shell-log-error (tool-error)
  ((path :initarg :path :initform nil :reader shell-log-error-path
         :documentation "Managed path involved in the failure."))
  (:documentation "Private shell capture could not be safely allocated or inspected."))

(defclass shell-log-artifact ()
  ((configuration :initarg :configuration :reader shell-log-artifact-configuration
                  :documentation "Configuration owning private storage.")
   (job :initarg :job :initform nil :reader shell-log-artifact-job
        :documentation "Optional live job, used to capture final detachment state.")
   (capture-directory :initarg :capture-directory :reader shell-log-capture-directory
                      :documentation "Caller-owned private capture directory.")
   (metadata :initarg :metadata :accessor shell-log-artifact-metadata
             :documentation "Portable durable capture manifest."))
  (:documentation "One invocation's private raw captures and durable ownership."))

(-> shell-log--fail (string &optional t) nil)
(defun shell-log--fail (message &optional path)
  "Signal a typed refusal before an unsafe filesystem operation."
  (error 'shell-log-error :message message :path path))

(-> shell-log--component-p (t) boolean)
(defun shell-log--component-p (value)
  "Accept only opaque identifiers safe in both native paths and URI segments."
  (and (stringp value) (plusp (length value)) (<= (length value) 128)
       (every (lambda (character)
                (or (find character "-_" :test #'char=)
                    (find character "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"
                          :test #'char=))) value)
       t))

(-> shell-log--capture-file-p (t) boolean)
(defun shell-log--capture-file-p (value)
  "Accept only the executor's plain basename, never a path or manifest name."
  (and (stringp value) (<= 1 (length value) 240)
       (not (member value '("." ".." "manifest.sexp" "owner.lock") :test #'string=))
       (every (lambda (character)
                (or (find character "-." :test #'char=)
                    (find character "_0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"
                          :test #'char=))) value)
       t))

(-> shell-log--safe-path (configuration pathname) pathname)
(defun shell-log--safe-path (configuration path)
  "Reject links and non-directory ancestors under the managed data root."
  (let ((root (uiop:ensure-directory-pathname (config :data-root configuration))))
    (unless (uiop:subpathp path root)
      (shell-log--fail "Shell log path escaped private storage." path))
    (let* ((inspection (ls-compat.files:confined-path-inspect
                        path root :root-policy ':root-inclusive))
           (status     (ls-compat.files:confined-path-inspection-status inspection)))
      (unless (member status '(:file :directory :missing))
        (shell-log--fail
         (or (ls-compat.files:confined-path-inspection-message inspection)
             "Shell log storage contains a link or special file.")
         (or (ls-compat.files:confined-path-inspection-failure-pathname inspection)
             path)))))
  path)

(-> shell-log--manifest-path (pathname) pathname)
(defun shell-log--manifest-path (directory)
  "Return the private portable manifest in DIRECTORY."
  (merge-pathnames "manifest.sexp" directory))

(-> shell-log--active-p (pathname) boolean)
(defun shell-log--active-p (directory)
  "Return true if a running command of any process uses the capture DIRECTORY."
  (let ((lease (gethash (namestring directory) *shell-log-active*))
        (path  (merge-pathnames "owner.lock" directory)))
    (if (and lease (lease-held-p lease))
        t
        (when-let ((status (platform-path-status *platform* path :follow-links-p nil)))
          (unless (eq (platform-file-status-kind status) ':file)
            (shell-log--fail "Unsafe shell log owner lock." path))
          (values (ls-flock:file-lock-busy-p path))))))

(-> shell-log--release-lease (shell-log-artifact) null)
(defun shell-log--release-lease (artifact)
  "Release the lease of the capture directory of ARTIFACT if it is held."
  (let ((key (namestring (shell-log-capture-directory artifact))))
    (when-let ((lease (gethash key *shell-log-active*)))
      (remhash key *shell-log-active*)
      (lease-release lease)))
  nil)

(-> shell-log--measure-captures (configuration pathname list) null)
(defun shell-log--measure-captures (configuration directory metadata)
  "Update the captures in METADATA with the state of the files in DIRECTORY."
  (let ((active-p      (eq (getf metadata :state) ':active))
        (interrupted-p (eq (getf metadata :state) ':interrupted)))
    (loop for captures on (getf metadata :captures)
          for capture = (first captures)
          do (unless (shell-log--capture-file-p (getf capture :file))
               (shell-log--fail "Invalid shell capture filename in manifest."))
             (let* ((path   (shell-log--safe-path
                             configuration (merge-pathnames (getf capture :file) directory)))
                    (status (handler-case
                                (platform-path-status *platform* path :follow-links-p nil)
                              (platform-error (condition)
                                (shell-log--fail
                                 (format nil "Cannot inspect shell capture: ~A" condition)
                                 path))))
                    (size   (if status (platform-file-status-size status) 0))
                    (limit  (getf metadata :capture-byte-limit)))
               (when (and status (not (eq (platform-file-status-kind status) ':file)))
                 (shell-log--fail "Shell capture is not a regular file." path))
               (cond
                 ((and limit (> size limit))
                  (setf (getf capture :oversized-p) t
                        (getf capture :complete-p) nil
                        (getf capture :observed-byte-count-known-p) nil
                        (getf capture :status) ':limit))
                 ((or active-p interrupted-p)
                  (setf (getf capture :complete-p) nil
                        (getf capture :observed-byte-count-known-p) nil
                        (getf capture :status) (if active-p ':capturing ':interrupted)))
                 ((null status)
                  (setf (getf capture :complete-p) nil
                        (getf capture :status) ':missing))
                 ((/= size (getf capture :byte-count 0))
                  (setf (getf capture :complete-p) nil
                        (getf capture :observed-byte-count-known-p) nil
                        (getf capture :status) ':interrupted)))
               (setf (getf capture :byte-count) size
                     (first captures) capture))))
  nil)

(-> shell-log--read-manifest (configuration pathname &key (:measure-p boolean)) list)
(defun shell-log--read-manifest (configuration directory &key (measure-p t))
  "Return the manifest of the capture in DIRECTORY.

If MEASURE-P is true, update the returned state and captures from the lease and
the files in DIRECTORY. The manifest file is not changed."
  (let* ((path     (shell-log--safe-path configuration (shell-log--manifest-path directory)))
         (metadata (task-continuity--read path)))
    (let ((root      (getf metadata :root-conversation))
          (execution (getf metadata :execution-id))
          (artifact  (getf metadata :artifact-id)))
      (unless (and (every #'shell-log--component-p (list root execution artifact))
                   (uiop:pathname-equal
                    directory
                    (merge-pathnames (format nil "~A/shell-log/~A/" execution artifact)
                                     (task--artifact-group-root configuration root))))
        (shell-log--fail "Shell capture identity disagrees with its directory." directory)))
    (when measure-p
      (when (and (eq (getf metadata :state) ':active) (not (shell-log--active-p directory)))
        (setf (getf metadata :state) ':interrupted
              (getf metadata :status) ':interrupted))
      (shell-log--measure-captures configuration directory metadata))
    metadata))

(-> shell-log--write-manifest (shell-log-artifact) pathname)
(defun shell-log--write-manifest (artifact)
  "Write the manifest of ARTIFACT and return the pathname of the file."
  (let ((metadata (shell-log-artifact-metadata artifact))
        (path     (shell-log--manifest-path (shell-log-capture-directory artifact))))
    (when (> (utf8-string-length (task--write-readable-sexp metadata))
             *shell-log-manifest-byte-limit*)
      (shell-log--fail "Shell capture ownership metadata exceeds its finite allowance."))
    (shell-log--safe-path (shell-log-artifact-configuration artifact) path)
    (task-continuity--write path metadata)
    (platform-make-private *platform* path)
    path))

(-> shell-log-reference (shell-log-artifact &optional keyword) string)
(defun shell-log-reference (artifact &optional (stream ':output))
  "Return a stable opaque raw stream reference, independent of filesystem paths."
  (unless (member stream '(:output :error))
    (shell-log--fail "Unknown shell log stream."))
  (let ((metadata (shell-log-artifact-metadata artifact)))
    (format nil "shell-log:~A/~A/~A/~(~A~)"
            (getf metadata :root-conversation) (getf metadata :execution-id)
            (getf metadata :artifact-id) stream)))

(-> shell-log-capture-byte-limit (shell-log-artifact) (integer 1))
(defun shell-log-capture-byte-limit (artifact)
  "Return the maximum number of bytes that ARTIFACT keeps for each stream."
  (getf (shell-log-artifact-metadata artifact) :capture-byte-limit))

(-> shell-log-allocate
    (tool-context &key (:job t) (:merge-output-p boolean) (:receive (option function)))
    shell-log-artifact)
(defun shell-log-allocate (context &key job (merge-output-p t) receive)
  "Create a private capture directory with a manifest and return the artifact.

The directory belongs to the execution of JOB, or to a new execution in the
conversation of CONTEXT if there is no job. RECEIVE is called with the artifact
as soon as the directory is leased. Interrupts are disabled during this call, so
RECEIVE cannot miss an artifact. The directory is deleted if the creation fails."
  (let* ((configuration        (tool-context-configuration context))
         (root                 (if job (session-job-root-conversation-identifier job)
                                   (conversation-identifier (tool-context-conversation context))))
         (execution            (if job (session-job-execution-identifier job) (daemon-random-token)))
         (identifier           (idsmall:integer->base58
                                (ironclad:octets-to-integer (ironclad:random-data 32))))
         (directory            (merge-pathnames (format nil "~A/shell-log/~A/" execution identifier)
                                                (task--artifact-group-root configuration root)))
         (allocation-started-p nil)
         (published-p          nil)
         (lease                nil))
    (unless (every #'shell-log--component-p (list root execution identifier))
      (shell-log--fail "Invalid private shell log execution identity."))
    (unwind-protect
         (handler-case
             (progn
               (shell-log--safe-path configuration directory)
               (setf allocation-started-p t)
               (ensure-directories-exist (merge-pathnames "manifest.sexp" directory))
               (loop for current = directory then (uiop:pathname-parent-directory-pathname current)
                     while (uiop:subpathp current (config :data-root configuration))
                     do (platform-make-private *platform* current)
                     when (equal current (config :data-root configuration)) do (return))
               (let ((artifact
                       (make-instance 'shell-log-artifact :configuration configuration :job job
                                      :capture-directory directory
                                      :metadata
                                      (list :version 1 :root-conversation root :execution-id execution
                                            :artifact-id identifier :state ':active
                                            :created-at         (get-universal-time)
                                            :job-id             (and job (session-job-identifier job))
                                            :parent-call-id     (and job (session-job-parent-call-id job))
                                            :detached-p         (and job (session-job-detached-p job))
                                            :completion-owner-conversation
                                            (and job (session-job-completion-owner-conversation job))
                                            :merge-output-p     merge-output-p
                                            :capture-byte-limit *shell-log-capture-byte-limit*))))
                 (setf lease (lease-acquire (merge-pathnames "owner.lock" directory)))
                 (platform-make-private *platform* (merge-pathnames "owner.lock" directory))
                 (shell-log--write-manifest artifact)
                 (sb-sys:without-interrupts
                   (setf (gethash (namestring directory) *shell-log-active*) lease
                         published-p t)
                   (when receive
                     (funcall receive artifact)))
                 artifact))
           (shell-log-error (condition)
             (error condition))
           (error (condition)
             (shell-log--fail (format nil "Could not allocate private shell capture: ~A" condition)
                              directory)))
      (unless published-p
        (when lease (lease-release lease))
        (when allocation-started-p
          (sb-sys:without-interrupts
            ; mallet:suppress no-ignore-errors -- best-effort removal of an unpublished capture during unwinding
            (ignore-errors
              (platform-delete-directory-tree *platform* directory :validate t))))))))

(-> shell-log--capture-metadata (shell-log-artifact t keyword) list)
(defun shell-log--capture-metadata (artifact capture stream)
  "Project generic capture evidence without exposing model-controlled paths."
  (when capture
    (let* ((path      (cl-exec-sandbox:sandbox-capture-path capture))
           (directory (shell-log-capture-directory artifact)))
      (unless (equal (uiop:pathname-directory-pathname path) directory)
        (shell-log--fail "Executor returned a capture outside its private directory." path))
      (shell-log--safe-path (shell-log-artifact-configuration artifact) path)
      (when (probe-file path) (platform-make-private *platform* path))
      (list :stream stream :reference (shell-log-reference artifact stream)
            :file                (file-namestring path)
            :byte-count          (cl-exec-sandbox:sandbox-capture-byte-count capture)
            :observed-byte-count (cl-exec-sandbox:sandbox-capture-observed-byte-count capture)
            :complete-p          (cl-exec-sandbox:sandbox-capture-complete-p capture)
            :truncated-p         (cl-exec-sandbox:sandbox-capture-truncated-p capture)
            :status              (cl-exec-sandbox:sandbox-capture-status capture)))))

(-> shell-log-record-capture (shell-log-artifact t &key (:closed-p boolean)) list)
(defun shell-log-record-capture (artifact result &key (closed-p t))
  "Write the captures of RESULT to the manifest of ARTIFACT and return the manifest.

If CLOSED-P is true, mark the captures as closed and release the lease of the
capture directory. The lease is also released if the manifest cannot be written."
  (unwind-protect
       (let ((metadata (copy-tree (shell-log-artifact-metadata artifact))))
         (setf (getf metadata :state) (if closed-p ':closed ':active)
               (getf metadata :exit-code) (cl-exec-sandbox:sandbox-result-exit-code result)
               (getf metadata :timed-out-p) (cl-exec-sandbox:sandbox-result-timed-out-p result)
               (getf metadata :cancelled-p) (cl-exec-sandbox:sandbox-result-cancelled-p result)
               (getf metadata :status) (cl-exec-sandbox:sandbox-result-status result)
               (getf metadata :captures)
               (remove nil (list (shell-log--capture-metadata
                                  artifact (cl-exec-sandbox:sandbox-result-output-capture result) ':output)
                                 (shell-log--capture-metadata
                                  artifact (cl-exec-sandbox:sandbox-result-error-capture result) ':error))))
         (when (shell-log-artifact-job artifact)
           (setf (getf metadata :detached-p)
                 (session-job-detached-p (shell-log-artifact-job artifact))))
         (when closed-p (setf (getf metadata :closed-at) (get-universal-time)))
         (setf (shell-log-artifact-metadata artifact) metadata)
         (shell-log--write-manifest artifact)
         (copy-tree metadata))
    (when closed-p
      (shell-log--release-lease artifact))))

(-> shell-log-release-artifact (shell-log-artifact) null)
(defun shell-log-release-artifact (artifact)
  "Mark the captures of ARTIFACT as interrupted unless they are already closed."
  (when (gethash (namestring (shell-log-capture-directory artifact)) *shell-log-active*)
    (unwind-protect
         (let ((metadata (copy-tree (shell-log-artifact-metadata artifact))))
           (setf (getf metadata :state) ':closed
                 (getf metadata :status) ':interrupted
                 (getf metadata :closed-at) (get-universal-time)
                 (getf metadata :captures)
                 (mapcar (lambda (capture)
                           (setf (getf capture :complete-p) nil
                                 (getf capture :observed-byte-count-known-p) nil
                                 (getf capture :status) ':interrupted)
                           capture)
                         (getf metadata :captures))
                 (shell-log-artifact-metadata artifact) metadata)
           (shell-log--write-manifest artifact))
      (shell-log--release-lease artifact)))
  nil)

(-> shell-log--public-metadata (list) list)
(defun shell-log--public-metadata (metadata)
  "Project bounded public evidence, excluding filenames and ancestor ownership."
  (unless (every #'shell-log--component-p
                 (list (getf metadata :root-conversation) (getf metadata :execution-id)
                       (getf metadata :artifact-id)))
    (shell-log--fail "Shell log manifest identity is invalid."))
  (let ((public
          (loop for key in '(:version :execution-id :artifact-id :state :created-at :closed-at
                             :merge-output-p :capture-byte-limit :exit-code :timed-out-p
                             :cancelled-p :status)
                append (list key (getf metadata key)))))
    (setf (getf public :captures)
          (loop for capture in (getf metadata :captures)
                for stream = (getf capture :stream)
                unless (member stream '(:output :error))
                  do (shell-log--fail "Shell log manifest stream is invalid.")
                collect
                (append
                 (list :stream    stream
                       :reference (format nil "shell-log:~A/~A/~A/~(~A~)"
                                          (getf metadata :root-conversation)
                                          (getf metadata :execution-id)
                                          (getf metadata :artifact-id) stream))
                 (loop for key in '(:byte-count :observed-byte-count :complete-p
                                    :truncated-p :status :oversized-p)
                       append (list key (getf capture key)))
                 (list :observed-byte-count-known-p
                       (getf capture :observed-byte-count-known-p t)))))
    (unless (and (<= (length (getf public :captures)) 2)
                 (<= (utf8-string-length (task--write-readable-sexp public)) 2048))
      (shell-log--fail "Shell log public metadata exceeds its bounded allowance."))
    public))

(-> shell-log--unavailable-metadata (session-job &optional pathname) list)
(defun shell-log--unavailable-metadata (job &optional directory)
  "Return a bounded missing-manifest diagnostic without exposing private paths."
  (list :execution-id (session-job-execution-identifier job)
        :artifact-id  (and directory (lastcar (pathname-directory directory)))
        :state ':unavailable :diagnostic "Shell log manifest is missing or unreadable."))

(-> shell-log-job-metadata (configuration session-job) list)
(defun shell-log-job-metadata (configuration job)
  "Return bounded public logs, preferring a terminal result over stale disk evidence.
  Reopen storage without replay when no terminal result is available."
  (let* ((result (and (job-terminal-p job) (job-result job)))
         (logs   (and (listp result) (getf result :shell-logs))))
    (when logs
      (return-from shell-log-job-metadata
        (list :shell-logs         (copy-tree (subseq logs 0 (min 16 (length logs))))
              :shell-logs-omitted (+ (getf result :shell-logs-omitted 0)
                                     (max 0 (- (length logs) 16)))))))
  (handler-case
      (let* ((root    (merge-pathnames
                       (format nil "~A/shell-log/" (session-job-execution-identifier job))
                       (task--artifact-group-root configuration
                                                  (session-job-root-conversation-identifier job))))
             (entries
               (progn
                 (shell-log--safe-path configuration root)
                 (loop for directory in (when (uiop:directory-exists-p root)
                                          (uiop:subdirectories root))
                       collect (handler-case
                                   (shell-log--public-metadata
                                    (shell-log--read-manifest configuration directory))
                                 (error () (shell-log--unavailable-metadata job directory))))))
             (ordered (sort entries #'> :key (lambda (entry) (or (getf entry :created-at) 0))))
             (count   (length ordered)))
        (list :shell-logs         (subseq ordered 0 (min 16 count))
              :shell-logs-omitted (max 0 (- count 16))))
    (error ()
      (list :shell-logs         (list (shell-log--unavailable-metadata job))
            :shell-logs-omitted 0))))
