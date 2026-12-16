(in-package #:autolith)

;;;; -- World Catalogue Service --

(defparameter *world-catalogue-page-limit* 128
  "The most records in a catalogue page.")

(defparameter *world-catalogue-page-bytes* (* 64 1024)
  "The target UTF-8 size of a readable catalogue page, except for a single larger row.")

(defparameter *world-catalogue-retained-snapshots* 4
  "The most completed revisions available for continuations.")

(defparameter *world-catalogue-repository-seconds* 30
  "The age in seconds after which a catalogue rebuild observes the Git repositories again.")

(defstruct world-catalogue-snapshot
  "A snapshot of the catalogue topology and live observations for paging."
  (revision 0 :type (integer 0) :read-only t)
  (topology-revision 0 :type (integer 0) :read-only t)
  (world nil :type (option world) :read-only t)
  (topology #() :type vector :read-only t)
  (statuses #() :type vector :read-only t)
  (runtime #() :type vector :read-only t)
  (hosted (make-hash-table :test #'equal) :type hash-table :read-only t))

(defstruct (world-catalogue-publication (:constructor world-catalogue--publication (read publish)))
  "Access the immutable root, with a short root mutex on unsupported backends."
  (read #'identity :type function :read-only t)
  (publish #'identity :type function :read-only t))

(-> world-catalogue--make-publication () world-catalogue-publication)
(defun world-catalogue--make-publication ()
  "Make an empty root. Use a mutex if the runtime has no Clockfree backend."
  (handler-case
      (let ((cell (clockfree:make-snapshot-cell nil)))
        (world-catalogue--publication (lambda () (values (clockfree:snapshot-read cell)))
                                      (lambda (snapshots) (clockfree:snapshot-publish cell snapshots))))
    (clockfree:unsupported-backend ()
      (let ((lock (make-lock "Autolith catalogue publication"))
            (root nil))
        (world-catalogue--publication (lambda () (with-lock-held (lock) root))
                                      (lambda (snapshots) (with-lock-held (lock) (setf root snapshots))))))))

(defclass world-catalogue ()
  ((configuration
    :initarg       :configuration
    :reader        world-catalogue-configuration
    :type          configuration
    :documentation "The durable world configuration of the server.")
   (statuses-function
    :initarg       :statuses-function
    :reader        world-catalogue-statuses-function
    :type          function
    :documentation "A function that returns the statuses of open channels. The optional second value is a table of activity by channel since the server started.")
   (lock
    :initform      (make-lock "Autolith catalogue revisions")
    :reader        world-catalogue-lock
    :documentation "The lock for revision counters and pending inbox invalidations.")
   (build-lock
    :initform      (make-lock "Autolith catalogue build")
    :reader        world-catalogue-build-lock
    :documentation "Serializes cache population. Invalidation does not acquire this lock.")
   (revision
    :initarg       :revision
    :initform      1
    :accessor      world-catalogue-revision
    :type          (integer 0)
    :documentation "The latest requested snapshot revision.")
   (topology-revision
    :initarg       :topology-revision
    :initform      1
    :accessor      world-catalogue-topology-revision
    :type          (integer 0)
    :documentation "The most recent revision requiring new topology.")
   (participant-world
    :initform      nil
    :accessor      world-catalogue-participant-world
    :type          (option world)
    :documentation "Durable fallback for mentions until a current topology is published. Protected by LOCK.")
   (resolution-world
    :initform      nil
    :accessor      world-catalogue-resolution-world
    :type          (option world)
    :documentation "Durable and hosted channels for lookups before the first page at this topology revision. Protected by LOCK.")
   (inbox-changes
    :initform      (list nil)
    :accessor      world-catalogue-inbox-changes
    :type          list
    :documentation "Channel IDs with changed inboxes. A NIL member marks all inboxes.")
   (publication
    :initform      (world-catalogue--make-publication)
    :reader        world-catalogue-publication
    :type          world-catalogue-publication
    :documentation "Recent immutable snapshots, newest first. Only the builder publishes them.")
   (pending
    :initform      (make-hash-table :test #'equal)
    :reader        world-catalogue-pending
    :type          hash-table
    :documentation "Cached pending delivery counts under BUILD-LOCK.")
   (repository-memo
    :initform      nil
    :accessor      world-catalogue-repository-memo
    :type          list
    :documentation "The time of the last Git observation or NIL, the durable identity inputs, and the Git observations. Protected by BUILD-LOCK.")
   (repository-refresh
    :initform      nil
    :accessor      world-catalogue-repository-refresh
    :type          t
    :documentation "The thread that observes the Git repositories again, or NIL. Protected by BUILD-LOCK.")
   (pathnames
    :initform      (make-hash-table :test #'equal)
    :reader        world-catalogue-pathnames
    :type          hash-table
    :documentation "Locator results keyed by precedence and channel identifier."))
  (:documentation "The durable world projection shared by terminal clients of the server."))

(-> world-catalogue-create (configuration &key (:statuses-function function) (:revision (integer 1))) world-catalogue)
(defun world-catalogue-create (configuration &key (statuses-function (constantly nil)) (revision 1))
  "Make a catalogue with no retained pages, starting both revision counters at REVISION."
  (make-instance 'world-catalogue :configuration    configuration
                                 :statuses-function statuses-function
                                 :revision          revision
                                 :topology-revision revision))

(-> world-catalogue--snapshots (world-catalogue) list)
(defun world-catalogue--snapshots (catalogue)
  "Read the published root independently of any in-progress build."
  (funcall (world-catalogue-publication-read (world-catalogue-publication catalogue))))

(-> world-catalogue-invalidate (world-catalogue list &key (:channel-id (option string))) null)
(defun world-catalogue-invalidate (catalogue domains &key channel-id)
  "Mark DOMAINS dirty. Supply CHANNEL-ID to invalidate a single inbox."
  (let ((domains (world-change-domains domains)))
    (with-lock-held ((world-catalogue-lock catalogue))
      (let ((revision (incf (world-catalogue-revision catalogue))))
        (when (member ':catalogue domains)
          (setf (world-catalogue-topology-revision catalogue) revision
                (world-catalogue-resolution-world catalogue) nil
                (world-catalogue-participant-world catalogue) nil))
        (when (member ':inbox domains)
          (setf (world-catalogue-inbox-changes catalogue)
                (world-catalogue--note-change channel-id (world-catalogue-inbox-changes catalogue)))))))
  nil)

(-> world-catalogue--note-change ((option string) list) list)
(defun world-catalogue--note-change (identifier changes)
  "Add IDENTIFIER to CHANGES without expanding an already global invalidation."
  (cond
    ((not identifier)
     (list nil))
    ((member nil changes)
     changes)
    (t
     (adjoin identifier changes :test #'equal))))

(-> world-catalogue-page
    (world-catalogue &key (:revision t) (:topology-revision t) (:offset t) (:limit t)
                     (:status-only-p t) (:details-p t) (:runtime-p t) (:request-id (unsigned-byte 64)))
    list)
(defun world-catalogue-page (catalogue &key revision topology-revision (offset 0)
                                            (limit *world-catalogue-page-limit*) status-only-p details-p runtime-p (request-id 0))
  "Return a bounded catalogue page, an unchanged reply, or a stale continuation reply.

Return :UNCHANGED-P at offset zero if REVISION is current. For a positive
OFFSET, use the retained snapshot for REVISION or return :STALE-P if none exists.
Return a :STATUS page if STATUS-ONLY-P is true and TOPOLOGY-REVISION matches the
revision of the snapshot topology. Otherwise, return a :FULL page. Add channel
metadata to full pages if DETAILS-P is true. Return hosted channel table fields
without topology if RUNTIME-P is true."
  (unless (and (typep offset '(and fixnum (integer 0)))
               (typep limit '(and fixnum (integer 1)))
               (or (null revision) (typep revision '(and fixnum (integer 1))))
               (or (null topology-revision) (typep topology-revision '(and fixnum (integer 1))))
               (typep status-only-p 'boolean)
               (typep details-p 'boolean)
               (typep runtime-p 'boolean)
               (typep request-id '(unsigned-byte 64)))
    (error 'world-error :operation ':catalogue :message "Invalid catalogue paging arguments."))
  (let ((continuation-p (plusp offset)))
    (flet ((reply (snapshot current topology)
             "Format a page, a stale reply, or an unchanged reply."
             (let* ((page-revision (if snapshot (world-catalogue-snapshot-revision snapshot) current))
                    (page-topology (if snapshot (world-catalogue-snapshot-topology-revision snapshot) topology))
                    (status-p      (or runtime-p (and status-only-p (eql page-topology topology-revision))))
                    (header        (list :kind (if status-p ':status ':full) :revision page-revision
                                         :topology-revision page-topology :offset offset)))
               (if snapshot
                   (world-catalogue--page-records catalogue snapshot :header        header
                                                                     :offset        offset
                                                                     :limit         (min limit *world-catalogue-page-limit*)
                                                                     :status-only-p status-p
                                                                     :details-p     details-p
                                                                     :runtime-p     runtime-p
                                                                     :request-id    request-id)
                   (append header (if continuation-p (list :stale-p t) (list :unchanged-p t))))))

           (select-page (build-p)
             "Return the snapshot and revision counters, or :BUILD if the build lock is needed."
             (let* ((snapshots (world-catalogue--snapshots catalogue))
                    (selected  (if continuation-p
                                   (find revision snapshots :key #'world-catalogue-snapshot-revision)
                                   (first snapshots))))
               (when (and continuation-p selected)
                 (return-from select-page (values selected nil nil)))
               (multiple-value-bind (current topology)
                   (with-lock-held ((world-catalogue-lock catalogue))
                     (values (world-catalogue-revision catalogue) (world-catalogue-topology-revision catalogue)))
                 (cond
                   (continuation-p
                    (values (unless build-p ':build) current topology))
                   ((eql revision current)
                    (values nil current topology))
                   ((and selected (= current (world-catalogue-snapshot-revision selected)))
                    (values selected current topology))
                   (build-p
                    (values (world-catalogue--snapshot catalogue) current topology))
                   (t
                    (values ':build current topology)))))))
      (if details-p
          (with-lock-held ((world-catalogue-build-lock catalogue))
            (multiple-value-call #'reply (select-page t)))
          (multiple-value-bind (snapshot current topology) (select-page nil)
            (if (eq snapshot ':build)
                (multiple-value-call #'reply
                  (with-lock-held ((world-catalogue-build-lock catalogue))
                    (select-page t)))
                (reply snapshot current topology)))))))

(-> world-catalogue-resolve (world-catalogue t &key (:channel-id t) (:participant-id t)) list)
(defun world-catalogue-resolve (catalogue designator &key channel-id participant-id)
  "Resolve DESIGNATOR from CHANNEL-ID, or resolve an exact PARTICIPANT-ID."
  (unless (and (if participant-id
                   (and (null designator) (non-empty-string-p participant-id))
                   (non-empty-string-p designator))
               (or (null channel-id) (non-empty-string-p channel-id)))
    (error 'world-error :operation ':resolve :message "Invalid channel designator or context."))
  (let* ((world   (world-catalogue--resolve-world catalogue))
         (channel (if participant-id
                      (let ((participant (world-participant-find world participant-id)))
                        (or (and participant (participant-residence participant)
                                 (world-channel-find world (participant-residence participant)))
                            (world-mux-reject ':not-found "No channel matches that participant identifier.")))
                      (let* ((residents (and channel-id (world-channel-residents world channel-id)))
                             (sender    (or (find ':agent residents :key #'participant-kind) (first residents))))
                        (or (world-channel-designated world designator :sender sender :error-p nil)
                            (world-mux-reject ':not-found "Unknown channel."))))))
    (list :channel-id (copy-seq (channel-identifier channel)) :path (world-channel-path world channel))))

(-> world-catalogue--current-world
    (world-catalogue &key (:participants-only-p boolean)) (values (option world) (integer 1)))
(defun world-catalogue--current-world (catalogue &key participants-only-p)
  "Return a current world if available and the requested topology revision.
Only participant lookups may use a world without the hosted channel projections."
  (let ((snapshot (first (world-catalogue--snapshots catalogue))))
    (with-lock-held ((world-catalogue-lock catalogue))
      (let ((revision (world-catalogue-topology-revision catalogue)))
        (values (if (and snapshot (= revision (world-catalogue-snapshot-topology-revision snapshot)))
                    (world-catalogue-snapshot-world snapshot)
                    (or (world-catalogue-resolution-world catalogue)
                        (when participants-only-p (world-catalogue-participant-world catalogue))))
                revision)))))

(-> world-catalogue-mention-world (world-catalogue) (option world))
(defun world-catalogue-mention-world (catalogue)
  "Read participant identities without building channel status or waiting for the builder."
  (multiple-value-bind (current revision) (world-catalogue--current-world catalogue :participants-only-p t)
    ;; Cache the durable fallback only if no invalidation raced the read outside the lock.
    (or current
        (handler-case
            (let ((world (world-load (world-catalogue-configuration catalogue))))
              (with-lock-held ((world-catalogue-lock catalogue))
                (when (= revision (world-catalogue-topology-revision catalogue))
                  (setf (world-catalogue-participant-world catalogue) world))))
          ((or autolith-error file-error) () nil)))))

(-> world-catalogue--resolve-world (world-catalogue) world)
(defun world-catalogue--resolve-world (catalogue)
  "Resolve against durable and hosted channels without gathering sidebar rows or reading histories."
  (multiple-value-bind (current revision) (world-catalogue--current-world catalogue)
    (or current
        (let* ((hosted (world-catalogue--copy-wire-value (funcall (world-catalogue-statuses-function catalogue))))
               (world  (world-channel--project (world-load (world-catalogue-configuration catalogue)) hosted)))
          (with-lock-held ((world-catalogue-lock catalogue))
            (when (= revision (world-catalogue-topology-revision catalogue))
              (setf (world-catalogue-resolution-world catalogue) world)))
          world))))

(-> world-catalogue--page-records
    (world-catalogue world-catalogue-snapshot &key (:header list) (:offset integer) (:limit integer)
                                               (:status-only-p boolean) (:details-p boolean) (:runtime-p boolean)
                                               (:request-id (unsigned-byte 64))) list)
(defun world-catalogue--page-records (catalogue snapshot &key header offset limit status-only-p details-p runtime-p (request-id 0))
  "Collect up to LIMIT rows from OFFSET within the page target.
Allow one larger row if the complete physical reply fits. Collect status rows
alone if STATUS-ONLY-P is true. Add channel details if DETAILS-P is true."
  (let* ((topology (if status-only-p #() (world-catalogue-snapshot-topology snapshot)))
         (statuses (if runtime-p (world-catalogue-snapshot-runtime snapshot) (world-catalogue-snapshot-statuses snapshot)))
         (split    (length topology))
         (total    (+ split (length statuses)))
         (bytes    (+ 2 (world-catalogue--record-bytes (append header (list :next-offset total :records nil)))))
         (records  nil)
         (index    offset))
    (unless (<= offset total)
      (error 'world-error :operation ':catalogue :message "Catalogue offset is out of range."))
    (flet ((page (rows through)
             "Build a page from reversed ROWS with the exclusive end offset THROUGH."
             (append header (list :next-offset (and (< through total) through) :records (reverse rows)))))
      (loop repeat limit while (< index total)
            do (let* ((entry   (if (< index split) (aref topology index) (aref statuses (- index split))))
                      (details (and details-p (eq (getf (rest entry) :kind) ':channel)))
                      (minimum (+ bytes (first entry) 1)))
                 ;; Only skip details if the base row already exceeds the remaining target.
                 (when (and records (> minimum *world-catalogue-page-bytes*))
                   (return))
                 (handler-case
                     (let* ((record (if details (world-catalogue--channel-details catalogue snapshot (rest entry))
                                        (rest entry)))
                            (size   (if details (world-catalogue--record-bytes record) (first entry))))
                       (when (and records (> (+ bytes size 1) *world-catalogue-page-bytes*))
                         (return))
                       (incf bytes (1+ size))
                       (push (world-catalogue--copy-wire-value record) records)
                       (incf index))
                   (world-frame-error (condition)
                     (unless records (error condition))
                     (return)))))
      (loop for result = (page records index)
            do (handler-case
                   (progn
                     (world-frame-size (list :reply :id request-id :result result))
                     (return result))
                 (world-frame-error (condition)
                   (unless (rest records) (error condition))
                   (pop records)
                   (decf index)))))))

(-> world-catalogue--channel-details (world-catalogue world-catalogue-snapshot list) list)
(defun world-catalogue--channel-details (catalogue snapshot record)
  "Add current picker metadata and hosted observations from SNAPSHOT to RECORD."
  (let* ((identifier (getf record :channel-id))
         (channel    (world-channel-find (world-catalogue-snapshot-world snapshot) identifier))
         (hosted     (gethash identifier (world-catalogue-snapshot-hosted snapshot)))
         (created    (channel-created-at channel))
         (model      (getf hosted :model))
         (metadata   (world-catalogue--picker-metadata catalogue identifier)))
    (append record
            (list :preview          (and metadata (conversation-picker-metadata-preview metadata))
                  :user-turn-count  (and metadata (world-catalogue--count (conversation-picker-metadata-user-turn-count metadata)))
                  :live-p           (not (null hosted))
                  :model            model
                  :created-at       created
                  :last-activity-at (max created (channel-updated-at channel)
                                         (or (and metadata (conversation-picker-metadata-source-write-date metadata)) 0))))))

(-> world-catalogue--picker-metadata (world-catalogue string) (option conversation-picker-metadata))
(defun world-catalogue--picker-metadata (catalogue identifier)
  "Read the picker sidecar for IDENTIFIER without rebuilding it from conversation records."
  (handler-case
      (let* ((paths    (conversation-pathnames-for-ids
                        (world-catalogue-configuration catalogue) (list identifier)
                        :cache (world-catalogue-pathnames catalogue)))
             (pathname (gethash identifier paths)))
        (when pathname (conversation-picker-metadata-read pathname)))
    (autolith-error () nil)
    (file-error () nil)))

(-> world-catalogue--runtime-statuses (list) vector)
(defun world-catalogue--runtime-statuses (hosted)
  "Project HOSTED observations into measured rows for the status table."
  (map 'vector
       (lambda (status)
         (let ((record (list* :kind ':status :channel-id (getf status :session-id)
                             (loop for key in '(:state :created-at :cwd :conversation-title
                                                :queued-input-count :steering-input-count
                                                :job-live-count :terminal-client-pids)
                                   append (list key (getf status key))))))
           (cons (world-catalogue--record-bytes record) record)))
       hosted))

(-> world-catalogue--hosted-details (list) hash-table)
(defun world-catalogue--hosted-details (hosted)
  "Capture only the hosted metadata that can appear in channel details."
  (let ((details (make-hash-table :test #'equal)))
    (dolist (status hosted)
      (let ((identifier (getf status :session-id))
            (model      (getf status :model)))
        (when (stringp identifier)
          (setf (gethash identifier details)
                (list :model (and (stringp model) (copy-seq model)))))))
    details))

(-> world-catalogue--record-bytes (list) (integer 0))
(defun world-catalogue--record-bytes (record)
  "Return the UTF-8 byte length of RECORD in the native wire format."
  (world-frame-size record :header-p nil))

(-> world-catalogue--copy-wire-value (t) t)
(defun world-catalogue--copy-wire-value (value)
  "Detach the mutable lists and strings in a catalogue wire value."
  (typecase value
    (cons
     (cons (world-catalogue--copy-wire-value (first value))
           (world-catalogue--copy-wire-value (rest value))))
    (string
     (copy-seq value))
    (t
     value)))

(-> world-catalogue--sized-records (list) vector)
(defun world-catalogue--sized-records (records)
  "Pair each owned record with its serialized size."
  (map 'vector (lambda (record) (cons (world-catalogue--record-bytes record) record)) records))

(-> world-catalogue--snapshot (world-catalogue) world-catalogue-snapshot)
(defun world-catalogue--snapshot (catalogue)
  "Build the captured revisions without holding the invalidation lock."
  (multiple-value-bind (revision topology inboxes)
      (with-lock-held ((world-catalogue-lock catalogue))
        (values (world-catalogue-revision catalogue)
                (world-catalogue-topology-revision catalogue)
                (shiftf (world-catalogue-inbox-changes catalogue) nil)))
    (let* ((snapshots (world-catalogue--snapshots catalogue))
           (previous  (first snapshots)))
      (when (and previous (= revision (world-catalogue-snapshot-revision previous)))
        (return-from world-catalogue--snapshot previous))
      (handler-case
          (multiple-value-bind (statuses activity) (funcall (world-catalogue-statuses-function catalogue))
            (let* ((hosted   (world-catalogue--copy-wire-value statuses))
                   (changed  (or (not previous) (/= topology (world-catalogue-snapshot-topology-revision previous))))
                   (world    (if changed
                                 (world-channel--project (world-load (world-catalogue-configuration catalogue)) hosted)
                                 (world-catalogue-snapshot-world previous)))
                   (records  (if changed (world-catalogue--topology catalogue world)
                                 (world-catalogue-snapshot-topology previous)))
                   (snapshot (make-world-catalogue-snapshot
                              :revision revision :topology-revision topology :world world :topology records
                              :runtime  (world-catalogue--runtime-statuses hosted)
                              :hosted   (world-catalogue--hosted-details hosted)
                              :statuses (world-catalogue--statuses catalogue world hosted
                                                                   :activity activity :inboxes inboxes))))
              (funcall (world-catalogue-publication-publish (world-catalogue-publication catalogue))
                       (cons snapshot (subseq snapshots 0 (min (length snapshots) (1- *world-catalogue-retained-snapshots*)))))
              snapshot))
        (error (condition)
          (with-lock-held ((world-catalogue-lock catalogue))
            (dolist (identifier inboxes)
              (setf (world-catalogue-inbox-changes catalogue)
                    (world-catalogue--note-change identifier (world-catalogue-inbox-changes catalogue)))))
          (error condition))))))

(-> world-catalogue--resident-agents (world) hash-table)
(defun world-catalogue--resident-agents (world)
  "Index resident agents by channel."
  (let ((agents (make-hash-table :test #'equal)))
    (loop for participant being the hash-values of (world--participant-table world)
          for residence = (participant-residence participant)
          when (and residence (eq (participant-kind participant) ':agent))
            do (setf (gethash residence agents) participant))
    agents))

(-> world-catalogue--awaited-agent-count (participant hash-table hash-table) (integer 0))
(defun world-catalogue--awaited-agent-count (participant agents statuses)
  "Count direct subscriptions from PARTICIPANT to active or working resident agents."
  (count-if (lambda (target)
              (and (not (equal target (participant-residence participant)))
                   (member (getf (gethash target statuses) :state) '(:active :working))
                   (gethash target agents)))
            (participant-subscriptions participant)))

(-> world-catalogue--statuses (world-catalogue world list &key (:activity (option hash-table)) (:inboxes list)) vector)
(defun world-catalogue--statuses (catalogue world hosted &key activity inboxes)
  "Return the current status, pending deliveries and activity since the server started for each channel."
  (let ((pending (world-catalogue-pending catalogue))
        (by-id   (make-hash-table :test #'equal))
        (agents  (world-catalogue--resident-agents world))
        (records nil))
    (world-catalogue--refresh-pending catalogue inboxes)
    (dolist (status hosted)
      (setf (gethash (getf status :session-id) by-id) status))
    (dolist (channel (world-channels world))
      (let* ((identifier (channel-identifier channel))
             (status     (gethash identifier by-id))
             (counts     (if activity
                             (gethash identifier activity '(0 0))
                             (list (getf status :message-count 0) (getf status :mention-count 0)))))
        (push (list :kind ':status :channel-id identifier :state (getf status :state)
                    :terminal-attached-p  (not (null (getf status :terminal-attached-p)))
                    :waiting-for-input-p  (not (null (getf status :waiting-for-input-p)))
                    :waiting-for-jobs-p   (not (null (getf status :waiting-for-jobs-p)))
                    :waiting-for-agents-p (and (eq (getf status :state) ':idle)
                                               (getf status :waiting-for-input-p)
                                               (gethash identifier agents)
                                               (plusp (world-catalogue--awaited-agent-count
                                                       (gethash identifier agents) agents by-id)))
                    :message-count        (world-catalogue--count (first counts))
                    :mention-count        (world-catalogue--count (second counts))
                    :pending              (gethash identifier pending 0))
              records)))
    (maphash (lambda (identifier status)
               (when (and (stringp identifier) (not (world-channel-find world identifier)))
                 (push (list :kind ':status :channel-id identifier :state (getf status :state)
                             :pending (gethash identifier pending 0))
                       records)))
             by-id)
    (world-catalogue--sized-records (nreverse records))))

(-> world-catalogue--count (t) (option (integer 0)))
(defun world-catalogue--count (value)
  "Return a nonnegative transport count, or NIL for an unobserved one."
  (when (typep value '(integer 0))
    (min value most-positive-fixnum)))

(-> world-catalogue--topology (world-catalogue world) vector)
(defun world-catalogue--topology (catalogue world)
  "Project display groups, canonical paths and participants without writing the world."
  (let* ((inbox        (world-inbox-channel world))
         (channels     (world-catalogue--channels catalogue world))
         (memo         (world-catalogue--repository-memo catalogue channels))
         (groups       (world-repository-groups channels nil :memo memo))
         (names        (make-hash-table :test #'equal))
         (paths        (world-channel-paths world))
         (participants (world-participants world)))
    (dolist (participant (reverse participants))
      (let ((residence (participant-residence participant))
            (name      (participant-name participant)))
        (when (and (eq (participant-kind participant) ':agent) residence
                   (not (string-equal name (conversation-identifier-display residence))))
          (setf (gethash residence names) name))))
    (world-catalogue--sized-records
     (nconc (world-catalogue--display-records channels :inbox inbox :groups groups :names names :paths paths)
            (loop for participant in participants
                  collect (list :kind ':participant :participant-id (participant-identifier participant)
                                :participant-kind (participant-kind participant)
                                :name             (participant-name participant)
                                :channel-id       (participant-residence participant)))))))

(-> world-catalogue--display-records
    (list &key (:inbox (option channel)) (:groups list) (:names hash-table) (:paths hash-table)) list)
(defun world-catalogue--display-records (channels &key inbox groups names paths)
  "Return display rows in tree order. Use positions in CHANNELS as channel ranks."
  (let ((ranks   (make-hash-table :test #'equal))
        (records nil))
    (loop for channel in channels for rank from 0
          do (setf (gethash (channel-identifier channel) ranks) rank))
    (when inbox
      (let ((identifier (channel-identifier inbox)))
        (push (list :kind ':home :channel-id identifier :channel-path (gethash identifier paths)) records)))
    (labels ((visit (tree depth)
               "Emit TREE in preorder. Use DEPTH for display and record the durable parent separately."
               (let* ((channel    (first tree))
                      (identifier (channel-identifier channel)))
                 (push (list :kind ':channel :channel-id identifier :parent (channel-parent channel)
                             :name          (gethash identifier names)
                             :display-id    (conversation-identifier-display identifier)
                             :title         (channel-title channel)
                             :path          (world-catalogue--short-path (channel-workspace channel))
                              :channel-path (gethash identifier paths)
                             :workspace (channel-workspace channel) :updated-at (channel-updated-at channel)
                             :depth depth :rank (gethash identifier ranks))
                       records)
                 (dolist (child (rest tree)) (visit child (1+ depth))))))
      (dolist (group groups)
        (let ((directory (world-repository-group-directory group)))
          (push (list :kind ':workspace :key (world-catalogue--group-key (world-repository-group-key group))
                      :name (world-workspace-leaf directory)
                      :path (world-catalogue--short-path directory))
                records)
          (dolist (tree (world-channel-forest (world-repository-group-channels group)))
            (visit tree 0)))))
    (nreverse records)))

(-> world-catalogue--repository-memo (world-catalogue list) list)
(defun world-catalogue--repository-memo (catalogue channels)
  "Return the kept Git observations used to group CHANNELS, without asking Git.

If CATALOGUE has no observations, if they aged out, or if the durable
repository identities of CHANNELS changed, observe the repositories on another
thread. Until that observation is kept, workspaces that were not observed
before are grouped by the stored repository identities. The build lock of
CATALOGUE must be held."
  (let* ((now        (get-internal-real-time))
         (identities (sort (loop for channel in channels
                                 collect (list (channel-identifier channel) (channel-workspace channel)
                                               (channel-repository-key channel)
                                               (channel-repository-directory channel)))
                           #'string< :key #'first))
         (kept       (or (world-catalogue-repository-memo catalogue)
                         (setf (world-catalogue-repository-memo catalogue)
                               (list nil identities (world-repository-make-memo))))))
    (unless (and (first kept) (equal identities (second kept))
                 (< (- now (first kept)) (* *world-catalogue-repository-seconds* internal-time-units-per-second)))
      (world-repository-memo-mark-unobserved (third kept) channels)
      (world-catalogue--observe-repositories catalogue channels identities))
    (third kept)))

(-> world-catalogue--observe-repositories (world-catalogue list list) null)
(defun world-catalogue--observe-repositories (catalogue channels identities)
  "Observe the Git repositories of CHANNELS on another thread, unless an observation is in progress.

Keep the new observations for IDENTITIES. Announce a catalogue change if they
differ from the kept observations. The build lock of CATALOGUE must be held."
  (unless (world-catalogue-repository-refresh catalogue)
    (setf (world-catalogue-repository-refresh catalogue)
          (make-thread
           (lambda ()
             (let ((started   (get-internal-real-time))
                   (memo      (world-repository-make-memo))
                   (changed-p nil))
               (unwind-protect
                    (progn
                      (world-repository-groups channels nil :memo memo)
                      (with-lock-held ((world-catalogue-build-lock catalogue))
                        (setf changed-p (not (world-repository-memo-unchanged-p
                                              memo (third (world-catalogue-repository-memo catalogue))))
                              (world-catalogue-repository-memo catalogue) (list started identities memo))))
                 (with-lock-held ((world-catalogue-build-lock catalogue))
                   (setf (world-catalogue-repository-refresh catalogue) nil)))
               (when changed-p
                 (world-change-notify (world-catalogue-configuration catalogue) :relay-p nil
                                                                                :domains '(:catalogue)))))
           :name "Autolith catalogue repositories")))
  nil)

(-> world-catalogue--channels (world-catalogue world) list)
(defun world-catalogue--channels (catalogue world)
  "Return channels except the inbox, newest history first."
  (let ((channels (remove-if #'channel-inbox-p (world-channels world)))
        (cached   (world-catalogue-pathnames catalogue))
        (active   (make-hash-table :test #'equal)))
    (conversation-pathnames-for-ids (world-catalogue-configuration catalogue) (mapcar #'channel-identifier channels)
                                    :cache cached :active-pathnames active)
    (maphash (lambda (key pathname)
               (declare (ignore pathname))
               (unless (world-channel-find world (rest key)) (remhash key cached)))
             cached)
    (mapcar #'rest
            (stable-sort
             (mapcar (lambda (channel)
                       (let* ((pathname (gethash (channel-identifier channel) active))
                              (date     (and pathname (file-write-date pathname))))
                         (cons (or date (channel-created-at channel)) channel)))
                     channels)
             #'> :key #'first))))

(-> world-catalogue--refresh-pending (world-catalogue list) null)
(defun world-catalogue--refresh-pending (catalogue changes)
  "Read only the affected delivery queues, or rebuild the index on a global change."
  (let* ((configuration (world-catalogue-configuration catalogue))
         (pending       (world-catalogue-pending catalogue))
         (directory     (merge-pathnames "world/inbox/" (config :data-root configuration))))
    (when (member nil changes)
      (clrhash pending)
      (setf changes (when (uiop:directory-exists-p directory)
                      (mapcar #'pathname-name (uiop:directory-files directory "*.sexp")))))
    (dolist (identifier changes)
      (let ((count (handler-case (length (world-inbox-deliveries configuration identifier))
                     (autolith-error () 0))))
        (if (plusp count)
            (setf (gethash identifier pending) count)
            (remhash identifier pending)))))
  nil)

(-> world-catalogue--group-key (string) string)
(defun world-catalogue--group-key (identity)
  "Derive an opaque, stable grouping key from a local workspace or Git identity."
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence ':sha256 (utf8-string-to-octets identity))))

(-> world-catalogue--short-path (string) string)
(defun world-catalogue--short-path (workspace)
  "Abbreviate WORKSPACE for display, using a tilde for the home directory."
  (let* ((home    (namestring (user-homedir-pathname)))
         (trimmed (string-right-trim "/" workspace)))
    (if (and (> (length home) 1) (uiop:string-prefix-p home workspace))
        (concatenate 'string "~/" (string-right-trim "/" (subseq workspace (length home))))
        trimmed)))
