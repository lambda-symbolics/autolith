(in-package #:autolith)

;;;; -- Repository Presentation Groups --

(defclass world-repository-group ()
  ((key
    :initarg :key :reader world-repository-group-key
    :documentation "Canonical local Git identity, or the exact non-repository workspace.")
   (directory
    :initarg :directory :reader world-repository-group-directory
    :documentation "Validated originating folder displayed above this group's channels.")
   (origin-observed-p
    :initarg :origin-observed-p :initform nil :reader world-repository-group-origin-observed-p
    :type          boolean
    :documentation "Whether fresh verified Git metadata established this group's originating folder.")
   (channels
    :initarg :channels :accessor world-repository-group-channels
    :documentation "Channels in their supplied presentation order."))
  (:documentation "An ephemeral presentation group, independent of execution directories."))

(-> world-repository--git-output (string list) (option string))
(defun world-repository--git-output (directory arguments)
  "Read output-bounded Git metadata in DIRECTORY, returning NIL on unavailable metadata.

Only fixed metadata queries call this helper. No shell, permission picker, or
process-global environment change participates in presentation discovery."
  (handler-case
      (destructuring-bind (program &rest options) (cl-worktree:git-read-argv arguments)
        (let ((result
                (run-sandboxed
                 program options
                 :policy              (external-sandbox-policy)
                 :working-directory   (platform-pathname directory)
                 :environment         (git-process-environment)
                 :clear-environment-p t
                 :output-limit 65536 :error-output-limit 4096)))
          (when (and (eql 0 (sandbox-result-exit-code result))
                     (not (sandbox-result-output-truncated-p result))
                     (not (cl-exec-sandbox:sandbox-result-error-output-truncated-p result)))
            (sandbox-result-output result))))
    (error ()
      nil)))

(-> world-repository--canonical-directory (string) (option string))
(defun world-repository--canonical-directory (directory)
  "Return the platform's canonical name for an existing absolute directory."
  (handler-case
      (let ((path (platform-pathname directory)))
        (when (and (uiop:absolute-pathname-p path) (uiop:directory-exists-p path))
          (workspace-directory-name path)))
    (error () nil)))

(-> world-repository--describe (string) list)
(defun world-repository--describe (directory)
  "Describe DIRECTORY using the output-bounded runner and platform path adapter."
  (cl-worktree:describe-repository directory #'world-repository--git-output
                                   :canonicalize #'world-repository--canonical-directory))

(-> world-repository--origin (string list &key (:describe function)) (option string))
(defun world-repository--origin (directory metadata &key (describe #'world-repository--describe))
  "Resolve a verified origin, allowing the gather to reuse cached descriptions."
  (cl-worktree:repository-origin directory metadata #'world-repository--git-output
                                 :canonicalize #'world-repository--canonical-directory
                                 :describe     describe))

(-> world-repository-current-groups (list (option string)) list)
(defun world-repository-current-groups (groups current)
  "Put CURRENT's group first without performing discovery or changing GROUPS."
  (if-let ((home (find-if (lambda (group)
                            (find current (world-repository-group-channels group)
                                  :key #'channel-identifier :test #'equal))
                          groups)))
      (cons home (remove home groups))
      groups))

(-> world-repository-make-memo () list)
(defun world-repository-make-memo ()
  "Return an empty memo of Git metadata by workspace and of origins by repository."
  (list (make-hash-table :test #'equal) (make-hash-table :test #'equal)))

(-> world-repository-memo-mark-unobserved (list list) null)
(defun world-repository-memo-mark-unobserved (memo channels)
  "Record in MEMO that the workspaces of CHANNELS that MEMO does not contain have no Git metadata.

A gather with MEMO then does not ask Git about those workspaces. It groups
their channels by the stored repository identities."
  (dolist (channel channels)
    (ensure-gethash (channel-workspace channel) (first memo) nil))
  nil)

(-> world-repository-memo-unchanged-p (list list) boolean)
(defun world-repository-memo-unchanged-p (memo previous)
  "Return true if PREVIOUS contains every observation of MEMO unchanged."
  (loop for observed in memo
        for kept in previous
        always (loop for key being the hash-keys of observed using (hash-value value)
                     always (multiple-value-bind (earlier present-p) (gethash key kept)
                              (and present-p (equal value earlier))))))

(-> world-repository-groups (list (option string) &key (:memo list)) list)
(defun world-repository-groups (channels current &key (memo (world-repository-make-memo)))
  "Gather local repository presentation groups without changing channel workspaces.

Resolve each workspace and common identity once per MEMO, which a caller that
gathers again and again keeps for a while instead of asking Git each time.
Prefer fresh verified Git metadata, then the channel's durable originating
repository. Unattributed channels keep their exact workspace group. This
function never writes the world store or changes the supplied channel objects."
  (let ((descriptions (first memo))
        (origins      (second memo))
        (by-key       (make-hash-table :test #'equal))
        (groups       nil))
    (labels ((description (directory)
               "Memoize DIRECTORY's metadata for as long as MEMO lives."
               (multiple-value-bind (value present-p) (gethash directory descriptions)
                 (if present-p
                     value
                     (setf (gethash directory descriptions)
                           (handler-case (world-repository--describe directory)
                             (error () nil))))))

             (origin (directory metadata)
               "Memoize origin discovery, including failed observations."
               (let ((common (getf metadata :common)))
                 (multiple-value-bind (value present-p) (gethash common origins)
                   (if present-p
                       value
                       (setf (gethash common origins)
                             (handler-case
                                 (world-repository--origin directory metadata :describe #'description)
                               (error () nil))))))))
      ;; An observed main checkout is authoritative even when --separate-git-dir
      ;; makes worktree-list name the administrative directory instead.
      (dolist (channel channels)
        (let* ((metadata (description (channel-workspace channel)))
               (root     (cl-worktree:repository-primary-checkout metadata)))
          (when root
            (setf (gethash (getf metadata :common) origins) root))))
      ;; Complete the verified origin memo before saved members choose headings.
      (dolist (channel channels)
        (let* ((directory (channel-workspace channel))
               (metadata  (description directory)))
          (when metadata (origin directory metadata))))
      (dolist (channel channels)
        (let* ((directory (channel-workspace channel))
               (common    (getf (description directory) :common))
               (key       (cond
                            ((and common (gethash common origins))
                             (concatenate 'string "git:" common))
                            ((channel-repository-key channel)
                             (channel-repository-key channel))
                            (t
                             directory)))
               (group     (gethash key by-key)))
          (unless group
            (let* ((observed-origin (and (uiop:string-prefix-p "git:" key)
                                        (gethash (subseq key 4) origins)))
                   (origin          (or observed-origin (channel-repository-directory channel) directory)))
              (setf group (make-instance 'world-repository-group
                                         :key               key
                                         :directory         origin
                                         :origin-observed-p (not (null observed-origin))
                                         :channels          nil)
                    (gethash key by-key) group)
              (push group groups)))
          (push channel (world-repository-group-channels group))))
      (dolist (group groups)
        (setf (world-repository-group-channels group) (nreverse (world-repository-group-channels group))))
      (world-repository-current-groups (nreverse groups) current))))


;;;; -- Durable Repository Observations --

(-> world-repository-resolve-directory (string) list)
(defun world-repository-resolve-directory (directory)
  "Resolve DIRECTORY to a verified Git key and originating folder, or NIL."
  (handler-case
      (let* ((directory (world-workspace-name directory))
             (metadata  (world-repository--describe directory))
             (origin    (world-repository--origin directory metadata)))
        (when origin
          (list :key (concatenate 'string "git:" (getf metadata :common)) :directory origin)))
    (error () nil)))

;; Remove legacy recovery after the supported upgrade path starts at a release
;; that stored repository identities on channel creation and relocation.
(defparameter *world-repository-artifact-limit* 4096
  "Maximum task metadata files considered in one legacy attribution pass.")

(defparameter *world-repository-artifact-characters* 65536
  "Maximum characters accepted from one task worktree metadata file.")

(defparameter *world-repository-recovery-depth* 16
  "Maximum exact historical source links followed for a removed checkout.")

(-> world-repository--read-metadata (pathname (vector character)) list)
(defun world-repository--read-metadata (pathname buffer)
  "Read one bounded metadata form using a character BUFFER with a fill pointer."
  (handler-case
      (with-open-file (stream pathname :external-format ':utf-8)
        (setf (fill-pointer buffer) (array-total-size buffer))
        (let ((count (read-sequence buffer stream)))
          (when (< count (length buffer))
            (setf (fill-pointer buffer) count)
            (let* ((grammar (sexp-config:make-source-grammar
                             :label                        "repository metadata"
                             :line-comments-permitted-p    nil
                             ;; Readable snapshots may print base strings in array notation.
                             :readable-strings-permitted-p t
                             :whitespace-characters        '(#\Space #\Tab #\Newline #\Return)))
                   (form    (sexp-config:read-source buffer grammar)))
              (when (sexp-store:plist-schema-p form
                                              :required-keys  '(:version :owner :path :source)
                                              :keyword-keys-p t)
                form)))))
    (error () nil)))

(-> world-repository--task-sources (configuration) (values hash-table keyword))
(defun world-repository--task-sources (configuration)
  "Index exact task checkout/source pairs. Mark conflicting pairs as ambiguous.

Return the index and :COMPLETE, :SATURATED, or :UNAVAILABLE. On saturation or
an inventory error, return an empty index rather than using partial evidence."
  (let ((sources (make-hash-table :test #'equal)))
    (handler-case
        (let* ((root    (merge-pathnames "tasks/" (config :data-root configuration)))
               (pattern (merge-pathnames
                         (make-pathname :directory '(:relative :wild :wild)
                                        :name "worktree" :type "sexp") root))
               (files   (directory pattern)))
          (when (> (length files) *world-repository-artifact-limit*)
            (return-from world-repository--task-sources (values sources ':saturated)))
          (let ((buffer (make-array (1+ *world-repository-artifact-characters*)
                                    :element-type 'character :fill-pointer 0)))
            (dolist (file files)
              (let* ((metadata (world-repository--read-metadata file buffer))
                     (path     (getf metadata :path))
                     (source   (getf metadata :source)))
                (when (and (eql (getf metadata :version) 1)
                           (non-empty-string-p (getf metadata :owner))
                           (non-empty-string-p path) (non-empty-string-p source)
                           (uiop:absolute-pathname-p (platform-pathname path))
                           (uiop:absolute-pathname-p (platform-pathname source)))
                  (let* ((path     (world-workspace-name path))
                         (source   (world-workspace-name source))
                         (previous (gethash path sources)))
                    (setf (gethash path sources)
                          (if (or (eq previous ':ambiguous)
                                  (and previous (not (equal previous source))))
                              ':ambiguous source)))))))
          (values sources ':complete))
      (error ()
        (clrhash sources)
        (values sources ':unavailable)))))

(-> world-repository--recover (string hash-table list) list)
(defun world-repository--recover (directory sources channels)
  "Follow exact task source evidence for DIRECTORY, refusing cycles or conflicting origins."
  (let ((seen (make-hash-table :test #'equal)))
    (loop for source = (gethash directory sources)
          repeat *world-repository-recovery-depth*
          do (when (or (null source) (eq source ':ambiguous) (gethash directory seen))
               (return nil))
             (setf (gethash directory seen) t)
             (when-let ((resolved (world-repository-resolve-directory source))) (return resolved))
             (let ((identities
                     (remove-duplicates
                      (loop for channel in channels
                            when (and (equal source (channel-workspace channel))
                                      (channel-repository-key channel))
                              collect (list :key       (channel-repository-key channel)
                                            :directory (channel-repository-directory channel)))
                      :test #'equal)))
               (when (rest identities) (return nil))
               (when identities (return (first identities))))
             (setf directory source))))

(-> world-repository--commit-observations (configuration list) (option hash-table))
(defun world-repository--commit-observations (configuration observations)
  "Save observed identities if the channel, workspace and previous identity still match.

Return the replacements by channel identifier, or NIL if there are no observations."
  (when observations
    (world--transact
     configuration
     (lambda (world)
       (let ((records      nil)
             (replacements (make-hash-table :test #'equal)))
         (dolist (observation observations)
           (destructuring-bind (observed identity) observation
             (let ((current (world-channel-find world (channel-identifier observed))))
               (when (and current
                          (equal (channel-workspace current) (channel-workspace observed))
                          (equal (channel-repository-key current) (channel-repository-key observed))
                          (equal (channel-repository-directory current) (channel-repository-directory observed)))
                 (let ((updated (world--copy-channel
                                 current :repository-key (getf identity :key)
                                 :repository-directory   (getf identity :directory))))
                   (push (world--channel-record updated) records)
                   (setf (gethash (channel-identifier current) replacements) updated))))))
         (values (nreverse records) replacements))))))

(-> world-repository-remember (configuration list list) list)
(defun world-repository-remember (configuration channels groups)
  "Save verified Git identities from GROUPS and return channel replacements."
  (let ((observations nil))
    (dolist (group groups)
      (let ((key       (world-repository-group-key group))
            (directory (world-repository-group-directory group)))
        (when (and (uiop:string-prefix-p "git:" key) (world-repository-group-origin-observed-p group))
          (dolist (channel (world-repository-group-channels group))
            (unless (and (equal key (channel-repository-key channel))
                         (equal directory (channel-repository-directory channel)))
              (push (list channel (list :key key :directory directory)) observations))))))
    (if-let ((replacements (world-repository--commit-observations configuration observations)))
      (mapcar (lambda (channel)
                (gethash (channel-identifier channel) replacements channel)) channels)
      channels)))

(-> world-repository-repair (configuration) (values (integer 0) keyword))
(defun world-repository-repair (configuration)
  "Recover repository identities for unattributed channels whose workspaces are missing.

Return the number of updated channels and the metadata inventory status:
:COMPLETE, :SATURATED, or :UNAVAILABLE."
  (let* ((channels   (world-channels (world-load configuration)))
         (candidates (remove-if (lambda (channel)
                                 (or (channel-inbox-p channel)
                                     (channel-repository-key channel)
                                     (uiop:directory-exists-p (platform-pathname (channel-workspace channel)))))
                               channels)))
    (unless candidates
      (return-from world-repository-repair (values 0 ':complete)))
    (multiple-value-bind (sources status) (world-repository--task-sources configuration)
      (let* ((observations
               (loop for channel in candidates
                     for identity = (world-repository--recover (channel-workspace channel) sources channels)
                     when identity collect (list channel identity)))
             (replacements (world-repository--commit-observations configuration observations)))
        (values (if replacements (hash-table-count replacements) 0) status)))))
