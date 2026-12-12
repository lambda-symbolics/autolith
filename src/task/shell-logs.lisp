(in-package #:autolith)

;;;; -- Private Shell Capture Artifacts --

(defparameter *shell-log-capture-byte-limit* (* 64 1024 1024)
  "Maximum retained raw bytes per stream.")

(defparameter *shell-log-retention-byte-limit* (* 1024 1024 1024)
  "Maximum reserved capture bytes across private artifacts.")

(defparameter *shell-log-retention-age* (* 7 24 60 60)
  "Completed logs become age-eligible after this interval; sweep them during maintenance.")

(defparameter *shell-log-tombstone-count-limit* 512
  "Maximum retained pruned manifests; older references then report missing.")

(defparameter *shell-log-tombstone-age* (* 30 24 60 60)
  "Maximum tombstone age in seconds.")

(defparameter *shell-log-manifest-byte-limit* 16384
  "Maximum portable manifest bytes, separate from raw capture reservations.")

(defvar *shell-log-lock* (make-lock "shell log artifacts")
  "Serialize reservation, manifest publication and pruning.")

(defvar *shell-log-publication-lock* (make-lock "shell log publication scopes")
  "Guard publication scope state. Release before taking the shell log lock.")

(defparameter *shell-log-locked-root* nil
  "Private data root serialized by the current dynamic scope, or NIL.")

(defvar *shell-log-active* (make-hash-table :test #'equal)
  "Capture directories currently owned by running operations.")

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
   (capture-owner :initform (current-thread) :accessor shell-log-artifact-capture-owner
                  :documentation "Capture thread until native capture closure.")
   (native-owners :initform nil :accessor shell-log-artifact-native-owners
                  :documentation "Unfinished native cleanup and reader threads.")
   (publications :initform nil :accessor shell-log-artifact-publications
                 :documentation "Publication scopes registered before launch.")
   (metadata :initarg :metadata :accessor shell-log-artifact-metadata
             :documentation "Portable durable capture manifest."))
  (:documentation "One invocation's private raw captures and durable ownership."))

(-> shell-log--fail (string &optional t) nil)
(defun shell-log--fail (message &optional path)
  "Signal a typed refusal before an unsafe filesystem operation."
  (error 'shell-log-error :message message :path path :tool-name "shell.run"))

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

(defmacro with-shell-log-lock ((configuration) &body body)
  "Serialize lifecycle changes in this image and across processes sharing storage."
  (let ((path     (gensym "PATH"))
        (settings (gensym "CONFIGURATION")))
    `(let* ((,settings ,configuration)
            (,path (merge-pathnames "tasks/shell-log.lock" (config :data-root ,settings))))
       (with-lock-held (*shell-log-lock*)
         (shell-log--safe-path ,settings ,path)
         (call-with-file-lock ,path
           (lambda ()
             (platform-make-private *platform* ,path)
             (let ((*shell-log-locked-root* (config :data-root ,settings)))
               ,@body)))))))

(-> shell-log--release-owner (pathname) null)
(defun shell-log--release-owner (capture-directory)
  "Release the process lease and remove its local thread pin."
  (let ((entry (gethash (namestring capture-directory) *shell-log-active*)))
    (when (consp entry) (lease-release (rest entry)))
    (remhash (namestring capture-directory) *shell-log-active*))
  nil)

(-> shell-log--active-p (pathname) boolean)
(defun shell-log--active-p (directory)
  "Test a live local thread or a foreign process lease, never a stale heap pin."
  (let ((entry (gethash (namestring directory) *shell-log-active*))
        (path  (merge-pathnames "owner.lock" directory)))
    (when entry
      (if (and (consp entry)
               (if (typep (first entry) 'shell-log-artifact)
                   (shell-log--artifact-owned-p (first entry))
                   (thread-alive-p (first entry)))
               (lease-held-p (rest entry)))
          (return-from shell-log--active-p t)
          (shell-log--release-owner directory)))
    (when-let ((status (platform-path-status *platform* path :follow-links-p nil)))
      (unless (eq (platform-file-status-kind status) ':file)
        (shell-log--fail "Unsafe shell log owner lock." path))
      (values (ls-flock:file-lock-busy-p path)))))

(-> shell-log--measure-captures (configuration pathname list) integer)
(defun shell-log--measure-captures (configuration directory metadata)
  "Measure only safe regular capture files and report oversized storage truthfully."
  (let ((total         0)
        (active-p      (eq (getf metadata :state) ':active))
        (interrupted-p (eq (getf metadata :state) ':interrupted)))
    (unless (eq (getf metadata :state) ':pruned)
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
                 (unless (and (integerp limit) (plusp limit))
                   (shell-log--fail "Shell capture manifest has no finite byte allowance."))
                 (incf total size)
                 (cond
                   ((> size limit)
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
    total))

(-> shell-log--read-manifest (configuration pathname &key (:measure-p boolean)) list)
(defun shell-log--read-manifest (configuration directory &key (measure-p t))
  "Read bounded ownership metadata without inspecting or changing live ownership.
MEASURE-P requires the shell-log lock and reconciles ownership and capture sizes.
Disable measurement until resource resolution has checked ancestor ownership."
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
      (let ((live-p (shell-log--active-p directory)))
        (when (and (eq (getf metadata :state) ':active) (not live-p))
          (setf (getf metadata :state) ':interrupted
                (getf metadata :status) ':interrupted))
        (setf (getf metadata :accounted-bytes)
              (max (if (or (eq (getf metadata :state) ':pruned)
                           (and (eq (getf metadata :state) ':closed) (not live-p)))
                       0
                       (getf metadata :reserved-bytes 0))
                   (shell-log--measure-captures configuration directory metadata)))
        (shell-log-accounting-observe configuration metadata)))
    metadata))

(-> shell-log--write-manifest (shell-log-artifact &key (:before-publish (option function))) pathname)
(defun shell-log--write-manifest (artifact &key before-publish)
  "Publish ARTIFACT and its storage charge, running BEFORE-PUBLISH after invalidation."
  (let ((configuration (shell-log-artifact-configuration artifact))
        (directory     (shell-log-capture-directory artifact)))
    (shell-log-accounting-write
     configuration directory (shell-log-artifact-metadata artifact)
     :publish
     (lambda (metadata)
       (let ((path (shell-log--manifest-path directory)))
         (when (> (utf8-string-length (task--write-readable-sexp metadata))
                  *shell-log-manifest-byte-limit*)
           (shell-log--fail "Shell capture ownership metadata exceeds its finite allowance."))
         (shell-log--safe-path configuration path)
         (setf (shell-log-artifact-metadata artifact) metadata)
         (when before-publish (funcall before-publish))
         (task-continuity--write path metadata)
         (platform-make-private *platform* path)
         path)))))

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
  "Return the per-stream allowance reserved before ARTIFACT's launch."
  (getf (shell-log-artifact-metadata artifact) :capture-byte-limit))

(-> shell-log--group-directories (configuration pathname) list)
(defun shell-log--group-directories (configuration group)
  "Enumerate one task group's captures without traversing links."
  (shell-log--safe-path configuration group)
  (when (uiop:directory-exists-p group)
    (loop for execution in (uiop:subdirectories group)
          for logs = (merge-pathnames "shell-log/" execution)
          append (progn
                   (shell-log--safe-path configuration logs)
                   (when (uiop:directory-exists-p logs)
                     (loop for directory in (uiop:subdirectories logs)
                           collect (shell-log--safe-path configuration directory)))))))

(-> shell-log--directories (configuration) list)
(defun shell-log--directories (configuration)
  "Enumerate managed artifact directories without traversing links."
  (let ((root (merge-pathnames "tasks/" (config :data-root configuration))))
    (shell-log--safe-path configuration root)
    (when (uiop:directory-exists-p root)
      (loop for session in (uiop:subdirectories root)
            append (shell-log--group-directories configuration session)))))

(defparameter *shell-log-sync-evidence-cache* nil
  "Owner synchronous delivery indexes, freshly bound for each prune; NIL means uncached.")

(-> shell-log--note-sync-evidence (hash-table list) null)
(defun shell-log--note-sync-evidence (index record)
  "Index exact terminal capture/provider-call evidence from one committed record."
  (flet ((note (details marker)
           (when (and (proper-list-p details) (evenp (length details))
                      (proper-list-p (getf details :shell-logs)))
             (dolist (log (getf details :shell-logs))
               (when (and (proper-list-p log) (evenp (length log))
                          (eq (getf log :state) ':closed))
                 (pushnew marker
                          (gethash (list (getf log :execution-id) (getf log :artifact-id)) index)
                          :test #'equal))))))
    (case (first record)
      (:tool-result
       (when (member (getf (rest record) :status) '(:ok :error))
         (note (getf (rest record) :details) (getf (rest record) :call-id))))
      (:goal
       (dolist (gate (getf (rest record) :gates))
         (when (member (getf gate :status) '(:passed :failed))
           (note (getf gate :tool-details) ':goal))))))
  nil)

(-> shell-log--sync-evidence (pathname) hash-table)
(defun shell-log--sync-evidence (identity)
  "Return an index of delivery records from the active segment for locked IDENTITY."
  (let ((index  (make-hash-table :test #'equal))
        (active (conversation-storage-active-pathname identity)))
    (when active
      (conversation--map-storage-records-reverse
       identity (lambda (record) (shell-log--note-sync-evidence index record))
       :segment active :source-locked-p t))
    index))

(-> shell-log--cached-sync-evidence (configuration pathname boolean) hash-table)
(defun shell-log--cached-sync-evidence (configuration identity source-locked-p)
  "Return the cached index for IDENTITY or read it from the active segment."
  (flet ((scan ()
           (if source-locked-p
               (shell-log--sync-evidence identity)
               (call-with-file-lock
                (shell-log--safe-path configuration (conversation-picker-source-lock-pathname identity))
                (lambda () (shell-log--sync-evidence identity))))))
    (if *shell-log-sync-evidence-cache*
        (values (ensure-gethash (namestring identity) *shell-log-sync-evidence-cache* (scan)))
        (scan))))

(-> shell-log--sync-receipt-pathname (pathname list) pathname)
(defun shell-log--sync-receipt-pathname (identity key)
  "Locate one exact capture/provider-call receipt within its owner's storage."
  (merge-pathnames
   (make-pathname :name (fact-source-text-digest (task--write-readable-sexp key))
                  :type "sexp")
   (merge-pathnames "shell-delivery/" (conversation-storage-directory-pathname identity))))

(-> shell-log--sync-receipt-key (list) list)
(defun shell-log--sync-receipt-key (metadata)
  "Identify a synchronous capture and its exact provider call or mission gate."
  (list (getf metadata :execution-id) (getf metadata :artifact-id)
        (or (getf metadata :parent-call-id) ':goal)))

(-> shell-log--sync-receipt-p (configuration pathname list) boolean)
(defun shell-log--sync-receipt-p (configuration identity metadata)
  "Read bounded positive authority preserved before the owner's segment rotated."
  (let* ((key     (shell-log--sync-receipt-key metadata))
         (path    (shell-log--safe-path configuration
                   (shell-log--sync-receipt-pathname identity key)))
         (receipt (and (probe-file path) (task-continuity--read path))))
    (and (eql 1 (getf receipt :version))
         (equal (getf receipt :owner-conversation) (getf metadata :completion-owner-conversation))
         (equal (getf receipt :capture-call) key)
         (shell-log--delivery-recorded-p receipt)
         t)))

(-> shell-log--publish-sync-evidence (pathname string hash-table) null)
(defun shell-log--publish-sync-evidence (identity owner index)
  "Publish idempotent exact receipts before retiring their durable source records."
  (maphash
   (lambda (capture markers)
     (dolist (marker markers)
       (when (and (every #'shell-log--component-p capture)
                  (or (stringp marker) (eq marker ':goal)))
         (let* ((key  (append capture (list marker)))
                (path (shell-log--sync-receipt-pathname identity key))
                (root (uiop:pathname-directory-pathname identity)))
           (loop for current = path then (uiop:pathname-parent-directory-pathname current)
                 while (and current (uiop:subpathp current root))
                 for status = (platform-path-status *platform* current :follow-links-p nil)
                 when (and status (not (member (platform-file-status-kind status) '(:file :directory))))
                   do (shell-log--fail "Shell delivery storage contains a link or special file." current)
                 when (equal current root) do (return))
           (task-continuity--write
            path (list :version 1 :owner-conversation owner :capture-call key
                       :delivered-at (get-universal-time)))
           (platform-make-private *platform* (uiop:pathname-directory-pathname path))
           (platform-make-private *platform* path)))))
   index)
  nil)

(defparameter *shell-log-delivery-index-record-limit* 128
  "Maximum historical records indexed per owner during one allocation.")

(defparameter *shell-log-delivery-index-byte-limit* (* 1024 1024)
  "Soft byte budget per indexing batch; a readable form is never split.")

(-> shell-log--owner-identity (configuration string string) pathname)
(defun shell-log--owner-identity (configuration root owner)
  "Resolve exact primary or child owner storage, without loading its transcript."
  (unless (every #'shell-log--component-p (list root owner))
    (shell-log--fail "Invalid shell delivery owner identity."))
  (shell-log--safe-path
   configuration
   (if (equal owner root)
       (conversation-pathname-for-id configuration owner)
       (merge-pathnames
        (make-pathname :name owner :type "sexp")
        (merge-pathnames (format nil "~A/" owner)
                         (task--artifact-group-root configuration root))))))

(-> shell-log--index-segment (pathname pathname list) (values hash-table list))
(defun shell-log--index-segment (identity segment cursor)
  "Stream a bounded validated batch, resuming at CURSOR's durable byte position.

Only immutable historical segments are read. Use the conversation header,
record and sequence validators used by its streaming reader. Retain only this
batch's evidence. A single persisted form may exceed the soft byte budget."
  (let ((index (make-hash-table :test #'equal)))
    (multiple-value-bind (position next status count offset)
        (sexp-store:segment-visit
         (lambda (record) (shell-log--note-sync-evidence index record)) segment
         :header-function
         (lambda (pathname header)
           (let ((source (conversation--from-header identity pathname header)))
             (values (conversation-next-sequence source) (eql 1 (getf (rest header) :version)))))
         :record-sequence       (lambda (record) (getf (rest record) :seq))
         :validate-record       (lambda (pathname record)
                                  (unless (conversation--record-form-p record)
                                    (shell-log--fail "Invalid historical shell delivery record." pathname)))
         :validate-first-record #'conversation--validate-segment-first-record
         :start-position        (getf cursor :position 0)
         :next-sequence         (getf cursor :next-sequence)
         :batch-offset          (getf cursor :batch-offset 0)
         :maximum-records       *shell-log-delivery-index-record-limit*
         :maximum-octets        *shell-log-delivery-index-byte-limit*)
      (declare (ignore count))
      (values index (list :segment       (file-namestring segment)
                          :position      position
                          :next-sequence next
                          :batch-offset  offset
                          :complete-p    (not (eq status ':stopped)))))))

(-> shell-log--backfill-owner-step
    (configuration string string &key (:source-lock-held-p boolean)) boolean)
(defun shell-log--backfill-owner-step (configuration root owner &key source-lock-held-p)
  "Advance one lazy receipt-index batch outside the shell-log lock.

Return T when all historical segments are indexed or retention removed the
owner. Persist receipts before the cursor, so publication failures can only
repeat a bounded batch. SOURCE-LOCK-HELD-P requires the caller to hold the
owner's source lock, which excludes rotation and actual storage deletion."
  (let ((identity (shell-log--owner-identity configuration root owner)))
    (flet ((advance ()
             ;; Retention can finish while this pass waits for the source lock.
             (unless (conversation-storage-active-pathname identity)
               (return-from shell-log--backfill-owner-step t))
             (let* ((header  (conversation-peek-header identity))
                    (history (butlast (conversation-storage-pathnames identity)))
                    (path    (shell-log--safe-path configuration
                              (merge-pathnames "shell-delivery/index.sexp"
                                               (conversation-storage-directory-pathname identity))))
                    (cursor  (and (probe-file path) (task-continuity--read path))))
               (unless (equal owner (getf (rest header) :id))
                 (shell-log--fail "Shell delivery source owner disagrees with its identity." identity))
               (when cursor
                 (unless (and (eql 1 (getf cursor :version))
                              (equal owner (getf cursor :owner-conversation))
                              (stringp (getf cursor :segment))
                              (typep (getf cursor :position) '(integer 0))
                              (typep (getf cursor :batch-offset 0) '(integer 0))
                              (typep (getf cursor :next-sequence) '(integer 1)))
                   (shell-log--fail "Invalid shell delivery index cursor." path))
                 (setf history (member (getf cursor :segment) history
                                       :key #'file-namestring :test #'equal))
                 (unless history
                   (shell-log--fail "Shell delivery index source disappeared." path))
                 (when (getf cursor :complete-p)
                   (setf history (rest history) cursor nil)))
               (if (null history)
                   t
                   (let ((segment (shell-log--safe-path configuration (first history))))
                     (multiple-value-bind (index progress)
                         (shell-log--index-segment identity segment cursor)
                       (shell-log--publish-sync-evidence identity owner index)
                       (task-continuity--write
                        path (append (list :version 1 :owner-conversation owner) progress))
                       (platform-make-private *platform* (uiop:pathname-directory-pathname path))
                       (platform-make-private *platform* path)
                       (and (getf progress :complete-p) (null (rest history)) t)))))))
      (if source-lock-held-p
          (advance)
          (call-with-file-lock
           (shell-log--safe-path configuration (conversation-picker-source-lock-pathname identity))
           #'advance)))))

(-> shell-log--backfill-delivery
    (configuration &key (:root (option string)) (:owners list)
                       (:complete-p boolean) (:source-lock-held-p boolean))
    null)
(defun shell-log--backfill-delivery
    (configuration &key root owners complete-p source-lock-held-p)
  "Advance one receipt batch per unresolved owner outside the artifact lock.

Supply ROOT and OWNERS if SOURCE-LOCK-HELD-P is true. In that case the source
lock for every owner must already be held."
  (let ((pending (make-hash-table :test #'equal)))
    (with-shell-log-lock (configuration)
      (let ((directories (if root
                             (shell-log--group-directories configuration
                              (task--artifact-group-root configuration root))
                             (shell-log--directories configuration))))
        (dolist (directory directories)
          (let* ((metadata      (shell-log--scan-manifest configuration directory))
                 (capture-root  (getf metadata :root-conversation))
                 (capture-owner (getf metadata :completion-owner-conversation)))
            (when (and (or (null root) (equal root capture-root))
                       (or (null owners) (member capture-owner owners :test #'equal))
                       (member (getf metadata :state) '(:closed :interrupted))
                       (not (getf metadata :detached-p t))
                       (not (shell-log--delivery-recorded-p metadata))
                       (every #'shell-log--component-p (list capture-root capture-owner))
                       (not (shell-log--sync-receipt-p
                             configuration (shell-log--owner-identity configuration capture-root capture-owner)
                             metadata)))
              (setf (gethash (list capture-root capture-owner) pending) t))))))
    (maphash (lambda (identity present-p)
               (declare (ignore present-p))
               (loop for finished-p = (shell-log--backfill-owner-step
                                       configuration (first identity) (second identity)
                                       :source-lock-held-p source-lock-held-p)
                     until (or finished-p (not complete-p))))
             pending))
  nil)

(defmethod conversation-append-record :before ((conversation conversation) (record list))
  "Preserve exact committed delivery before rotation, without the shell-log lock.
Receipt publication failure vetoes rotation; partial receipts are already true."
  (when (and (conversation-persisted-p conversation)
             (conversation--compaction-record-p record))
    (shell-log--publish-sync-evidence
     (conversation-pathname conversation) (conversation-identifier conversation)
     (shell-log--sync-evidence (conversation-pathname conversation)))))

(-> shell-log--sync-delivered-p (configuration list &key (:source-locked-p boolean)) boolean)
(defun shell-log--sync-delivered-p (configuration metadata &key source-locked-p)
  "Require exact-owner durable tool or mission-gate evidence for terminal sync logs.
Match execution, artifact and originating provider call, including stale manifests.
Read one preserved receipt or the active segment, never the historical transcript."
  (let ((root      (getf metadata :root-conversation))
        (owner     (getf metadata :completion-owner-conversation))
        (execution (getf metadata :execution-id))
        (artifact  (getf metadata :artifact-id))
        (call-id   (getf metadata :parent-call-id)))
    (and (member (getf metadata :state) '(:closed :interrupted))
         (not (getf metadata :detached-p t))
         (every #'shell-log--component-p (list root owner))
         (handler-case
                 (let* ((identity
                          (if (equal owner root)
                              (conversation-pathname-for-id configuration owner)
                              (shell-log--safe-path
                               configuration
                               (merge-pathnames
                                (make-pathname :name owner :type "sexp")
                                (merge-pathnames (format nil "~A/" owner)
                                                 (task--artifact-group-root configuration root))))))
                        (header (conversation-peek-header identity)))
                   (and (equal owner (getf (rest header) :id))
                        (or (shell-log--sync-receipt-p configuration identity metadata)
                            (member (or call-id ':goal)
                                    (gethash (list execution artifact)
                                             (shell-log--cached-sync-evidence configuration identity source-locked-p))
                                    :test #'equal))
                        t))
               (error ()
                nil))
         t)))

(defparameter *shell-log-receipt-cache* nil
  "Exact owner receipt snapshots, freshly bound for each prune; NIL means uncached.")

(-> shell-log--delivery-recorded-p (list) boolean)
(defun shell-log--delivery-recorded-p (metadata)
  "Recognize positive delivery authority recorded before owner retention."
  (let ((time (getf metadata :delivered-at)))
    (and (integerp time) (plusp time))))

(-> shell-log--delivered-p (configuration list &key (:source-locked-p boolean)) boolean)
(defun shell-log--delivered-p (configuration metadata &key source-locked-p)
  "Require existing exact-owner synchronous evidence or a durable completion receipt."
  (or (shell-log--sync-delivered-p configuration metadata :source-locked-p source-locked-p)
      (let ((receipts (task--owner-receipts configuration (getf metadata :root-conversation)
                                           (getf metadata :completion-owner-conversation)
                                           :cache           *shell-log-receipt-cache*
                                           :source-locked-p source-locked-p)))
        (and receipts
             (gethash (task-completion--receipt (getf metadata :execution-id)) receipts)
             t))))

(-> shell-log--delivery-cleared-p (configuration list) boolean)
(defun shell-log--delivery-cleared-p (configuration metadata)
  "Return true if delivery is proven or no publication is pending for METADATA.
Return NIL if the source lock is busy."
  ;; We already hold the artifact lock. To remove an owner we take the source lock first.
  (let* ((root     (getf metadata :root-conversation))
         (owner    (getf metadata :completion-owner-conversation))
         (identity (and (every #'shell-log--component-p (list root owner))
                        (shell-log--owner-identity configuration root owner)))
         (lock     (and identity (conversation-storage-occupied-p identity)
                        (shell-log--safe-path configuration (conversation-picker-source-lock-pathname identity)))))
    (or (and lock
             (sb-sys:without-interrupts
               (let ((lease (handler-case (lease-acquire lock)
                              (file-lock-error ()
                                (return-from shell-log--delivery-cleared-p nil)))))
                 (unwind-protect
                      (sb-sys:with-local-interrupts
                        (shell-log--delivered-p configuration metadata :source-locked-p t))
                   (lease-release lease)))))
        (not (shell-log--publication-pending-p configuration metadata)))))

(-> shell-log--prunable-p (configuration pathname list) boolean)
(defun shell-log--prunable-p (configuration directory metadata)
  "Protect active I/O, publication, actual pending delivery and structured evidence."
  (declare (special *shell-log-evidence-pins*))
  (and (not (shell-log--active-p directory))
       (not (eq (getf metadata :state) ':active))
       (not (eq *shell-log-evidence-pins* ':all))
       (not (and *shell-log-evidence-pins*
                 (gethash (namestring directory) *shell-log-evidence-pins*)))
       (or (shell-log--delivery-recorded-p metadata)
           (shell-log--delivery-cleared-p configuration metadata))
       t))

(-> shell-log-persist-owner-delivery
    (configuration string list &key (:delete-function (option function))) null)
(defun shell-log-persist-owner-delivery (configuration root owners &key delete-function)
  "Preserve exact delivery for OWNERS of ROOT and call DELETE-FUNCTION under their source locks.

One pass over ROOT's captures serves every owner, so removing many owners
together reads each manifest once. Any inspection or publication failure
vetoes deletion. Without DELETE-FUNCTION, only persist the evidence. The
source locks precede the artifact lock, taken in one order; historical I/O
never holds the artifact lock."
  (unless (and owners
               (every #'shell-log--component-p (cons root owners))
               (not (member root owners :test #'equal)))
    (shell-log--fail "Invalid retained shell log owner identity."))
  (labels ((with-source-locks (remaining function)
             "Call FUNCTION holding the source lock of every owner in REMAINING."
             (if (null remaining)
                 (funcall function)
                 (call-with-file-lock
                  (shell-log--safe-path configuration
                   (conversation-picker-source-lock-pathname
                    (shell-log--owner-identity configuration root (first remaining))))
                  (lambda () (with-source-locks (rest remaining) function))))))
    (with-source-locks
     (sort (remove-duplicates (copy-list owners) :test #'equal) #'string<)
     (lambda ()
       (shell-log--backfill-delivery configuration :root root :owners owners :complete-p t
                                   :source-lock-held-p t)
       (with-shell-log-lock (configuration)
        (let ((*shell-log-receipt-cache*       (make-hash-table :test #'equal))
              (*shell-log-sync-evidence-cache* (make-hash-table :test #'equal))
              (group                           (task--artifact-group-root configuration root)))
          (dolist (directory (shell-log--group-directories configuration group))
            (let ((metadata (shell-log--read-manifest configuration directory :measure-p nil)))
              (unless metadata
                (shell-log--fail "Cannot read shell capture ownership before retention." directory))
              (when (and (equal root (getf metadata :root-conversation))
                         (member (getf metadata :completion-owner-conversation) owners :test #'equal))
                (let ((execution (getf metadata :execution-id))
                      (artifact  (getf metadata :artifact-id)))
                  (unless (and (every #'shell-log--component-p (list execution artifact))
                               (uiop:pathname-equal directory
                                 (merge-pathnames (format nil "~A/shell-log/~A/" execution artifact) group)))
                    (shell-log--fail "Shell capture identity disagrees with its directory." directory)))
                (when (and (member (getf metadata :state) '(:closed :interrupted))
                           (getf metadata :job-id) (getf metadata :captures)
                           (not (shell-log--delivery-recorded-p metadata))
                           (not (shell-log--active-p directory))
                           (shell-log--delivered-p configuration metadata :source-locked-p t))
                  (setf (getf metadata :delivered-at) (get-universal-time))
                  (shell-log--write-manifest
                   (make-instance 'shell-log-artifact :configuration configuration
                                   :capture-directory directory :metadata metadata))))))))
       (when delete-function
         (funcall delete-function)))))
  nil)

(-> shell-log--manifest-staging-p (pathname) boolean)
(defun shell-log--manifest-staging-p (file)
  "Recognize the private staging names used by sexp-store snapshot publication."
  (let ((name (pathname-name file)))
    (and (equal "staging" (pathname-type file))
         (stringp name) (<= 13 (length name) 24)
         (uiop:string-prefix-p ".sexp-store-" name)
         (every (lambda (character) (find character "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ"))
                (subseq name 12))
         t)))

(-> shell-log--scan-manifest (configuration pathname) list)
(defun shell-log--scan-manifest (configuration capture-directory)
  "Read a manifest, reclaiming interrupted unpublished allocations under the lock."
  (if (probe-file (shell-log--safe-path configuration (shell-log--manifest-path capture-directory)))
      (shell-log--read-manifest configuration capture-directory)
      (progn
        (unless (shell-log--active-p capture-directory)
          (unless (and (null (uiop:subdirectories capture-directory))
                       (every (lambda (file)
                                (and (or (string= "owner.lock" (file-namestring file))
                                         (shell-log--manifest-staging-p file))
                                     (shell-log--safe-path configuration file)
                                     (eq ':file (platform-file-status-kind
                                                 (platform-path-status *platform* file :follow-links-p nil)))))
                              (uiop:directory-files capture-directory)))
            (shell-log--fail "Unpublished shell log contains unexpected files." capture-directory))
          (platform-delete-directory-tree *platform* capture-directory :validate t))
        nil)))

(-> shell-log--prune-artifact (configuration pathname list) list)
(defun shell-log--prune-artifact (configuration directory metadata)
  "Remove authorized capture bytes and publish a tombstone in one accounting transaction."
  (let* ((metadata (copy-tree metadata))
         (artifact (make-instance 'shell-log-artifact :configuration configuration
                                  :capture-directory directory :metadata metadata)))
    (setf (getf metadata :state) ':pruned
          (getf metadata :reserved-bytes) 0
          (getf metadata :pruned-at) (get-universal-time)
          (shell-log-artifact-metadata artifact) metadata)
    (shell-log--write-manifest
     artifact :before-publish
     (lambda ()
       (dolist (capture (getf metadata :captures))
         (unless (shell-log--capture-file-p (getf capture :file))
           (shell-log--fail "Invalid shell capture filename in manifest."))
         (let ((path (shell-log--safe-path configuration
                                         (merge-pathnames (getf capture :file) directory))))
           (when (probe-file path) (platform-delete-file *platform* path))))))
    (shell-log-artifact-metadata artifact)))

(-> shell-log--trim-tombstones (configuration list) null)
(defun shell-log--trim-tombstones (configuration inventory)
  "Bound tombstones from INVENTORY collected under the same artifact lock."
  (let* ((entries
           (loop for (directory metadata) in inventory
                 when (eq (getf metadata :state) ':pruned)
                   collect (list directory metadata)))
         (count                     (length entries)))
    (dolist (entry (sort entries #'< :key (lambda (entry) (getf (second entry) :pruned-at 0))))
      (destructuring-bind (directory metadata) entry
        (when (or (> count *shell-log-tombstone-count-limit*)
                  (> (- (get-universal-time) (getf metadata :pruned-at 0))
                     *shell-log-tombstone-age*))
          (unless (and (null (uiop:subdirectories directory))
                       (every (lambda (file)
                                (and (or (member (file-namestring file) '("manifest.sexp" "owner.lock") :test #'string=)
                                         (shell-log--manifest-staging-p file))
                                     (shell-log--safe-path configuration file)
                                     (eq ':file (platform-file-status-kind
                                                 (platform-path-status *platform* file :follow-links-p nil)))))
                              (uiop:directory-files directory)))
            (shell-log--fail "Pruned shell log directory contains unexpected files." directory))
          (platform-delete-directory-tree *platform* directory :validate t)
          (decf count)))))
  nil)

(-> shell-log--reconcile-reservation (configuration pathname list) list)
(defun shell-log--reconcile-reservation (configuration directory metadata)
  "Charge measured bytes after an interrupted writer and its publication owner die.

Capture directories have no resume operation. Recovery allocates a new execution;
an existing writer or pending publication retains its original reservation."
  (when (and (member (getf metadata :state) '(:closed :interrupted))
             (plusp (getf metadata :reserved-bytes 0))
             (not (shell-log--active-p directory))
             (not (shell-log--publication-pending-p configuration metadata)))
    (setf (getf metadata :reserved-bytes) 0
          (getf metadata :accounted-bytes)
          (shell-log--measure-captures configuration directory metadata)
          (getf metadata :reservation-reclaimed-at) (get-universal-time))
    (shell-log--write-manifest
     (make-instance 'shell-log-artifact :configuration configuration
                    :capture-directory directory :metadata metadata)))
  metadata)

(-> shell-log--inventory (configuration) list)
(defun shell-log--inventory (configuration)
  "Return the directory, manifest and measured charge for every capture under the artifact lock."
  (shell-log-accounting--dirty configuration)
  (loop for directory in (shell-log--directories configuration)
        for metadata = (shell-log--scan-manifest configuration directory)
        when metadata
          collect (let ((reconciled (shell-log--reconcile-reservation configuration directory metadata)))
                    (list directory reconciled (getf reconciled :accounted-bytes 0)))))

(-> shell-log--prune (configuration) null)
(defun shell-log--prune (configuration)
  "Prune eligible captures by age and size under the knowledge and artifact locks."
  (let* ((*shell-log-receipt-cache*       (make-hash-table :test #'equal))
         (*shell-log-sync-evidence-cache* (make-hash-table :test #'equal))
         (inventory                       (shell-log--inventory configuration))
         (entries                         (loop for entry in inventory
                                                unless (eq (getf (second entry) :state) ':pruned) collect entry))
         (total                           (loop for entry in entries sum (third entry))))
    (dolist (entry (sort entries #'< :key (lambda (entry) (getf (second entry) :created-at 0))))
      (destructuring-bind (directory metadata accounted-bytes) entry
        (when (and (or (> total *shell-log-retention-byte-limit*)
                       (> (- (get-universal-time) (getf metadata :created-at 0))
                          *shell-log-retention-age*))
                   (shell-log--prunable-p configuration directory metadata))
          (setf (second entry) (shell-log--prune-artifact configuration directory metadata))
          (decf total accounted-bytes))))
    (shell-log--trim-tombstones configuration inventory)
    (shell-log-accounting-rebuild configuration inventory total)
    (when (> total *shell-log-retention-byte-limit*)
      (shell-log--fail "Private shell log storage is full; protected captures cannot be pruned.")))
  nil)

(-> shell-log-prune (configuration) null)
(defun shell-log-prune (configuration)
  "Warm delivery indexes outside retention locks, then prune authoritative evidence."
  (shell-log--backfill-delivery configuration)
  (shell-log-call-with-retention-lock configuration
                                      (lambda () (shell-log--prune configuration))))

(-> shell-log-allocate
    (tool-context &key (:job t) (:merge-output-p boolean) (:receive (option function)))
    shell-log-artifact)
(defun shell-log-allocate (context &key job (merge-output-p t) receive)
  "Allocate private execution-owned storage and persist ownership BEFORE launch.

Pruning runs with interrupts enabled, so garbage collection can proceed while
it reads manifests and owner evidence. RECEIVE, when supplied, gets the
artifact with interrupts disabled at the instant it is published, so a caller
that releases it from an UNWIND-PROTECT cleanup never misses a published
capture."
  (shell-log-call-with-allocation-lock
   (tool-context-configuration context)
   (* *shell-log-capture-byte-limit* (if merge-output-p 1 2))
   (lambda ()
    (let* ((configuration        (tool-context-configuration context))
           (root                 (if job (session-job-root-conversation-identifier job)
                                     (conversation-identifier (tool-context-conversation context))))
           (execution            (if job (session-job-execution-identifier job) (daemon-random-token)))
           (identifier           (idsmall:integer->base58
                                  (ironclad:octets-to-integer (ironclad:random-data 32))))
           (reservation          (* *shell-log-capture-byte-limit* (if merge-output-p 1 2)))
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
                                              :capture-byte-limit *shell-log-capture-byte-limit*
                                              :reserved-bytes     reservation))))
                   (setf lease (lease-acquire (merge-pathnames "owner.lock" directory)))
                   (platform-make-private *platform* (merge-pathnames "owner.lock" directory))
                   (shell-log--write-manifest artifact)
                   (sb-sys:without-interrupts
                     (with-lock-held (*shell-log-publication-lock*)
                       (setf (shell-log-artifact-publications artifact)
                             (remove-if-not #'shell-log--publication-live-p *shell-log-publications*))
                       (dolist (publication (shell-log-artifact-publications artifact))
                         (push artifact (shell-log-publication-artifacts publication))))
                    (setf (gethash (namestring directory) *shell-log-active*) (cons artifact lease)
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
          (remhash (namestring directory) *shell-log-active*)
          (when allocation-started-p
            (sb-sys:without-interrupts
              ; mallet:suppress no-ignore-errors -- best-effort removal of an unpublished capture during unwinding
              (ignore-errors
                (platform-delete-directory-tree *platform* directory :validate t))))))))))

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
  "Persist allocated filenames before launch or closed evidence on every unwind.
With CLOSED-P false, retain the active reservation and prevent pruning."
  (with-shell-log-lock ((shell-log-artifact-configuration artifact))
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
        (setf (shell-log-artifact-capture-owner artifact) nil)
        (shell-log--release-unowned artifact)))))

(-> shell-log-release-artifact (shell-log-artifact) null)
(defun shell-log-release-artifact (artifact)
  "Close abandoned capture data without changing an already closed outcome.
Release only when native writers and all live publication boundaries finish."
  (with-shell-log-lock ((shell-log-artifact-configuration artifact))
    (unwind-protect
         (when (shell-log-artifact-capture-owner artifact)
           (let ((metadata (copy-tree (shell-log-artifact-metadata artifact))))
             (setf (getf metadata :state) ':closed
                   (getf metadata :status) ':interrupted
                   (getf metadata :closed-at) (get-universal-time))
             (setf (getf metadata :captures)
                   (mapcar (lambda (capture)
                             (setf (getf capture :complete-p) nil
                                   (getf capture :observed-byte-count-known-p) nil
                                   (getf capture :status) ':interrupted)
                             capture)
                           (getf metadata :captures)))
             (setf (shell-log-artifact-metadata artifact) metadata)
             (shell-log--write-manifest artifact)))
      (setf (shell-log-artifact-capture-owner artifact) nil)
      (shell-log--release-unowned artifact)))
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
                (with-shell-log-lock (configuration)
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
