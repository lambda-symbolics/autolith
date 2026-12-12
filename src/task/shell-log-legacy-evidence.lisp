(in-package #:autolith)

;;;; -- Legacy Tool Evidence Migration --

;;; Remove this migration once the oldest supported upgrade or import source
;;; has recorded shell-log provenance. Keep the durable journal projection.

(-> shell-log-legacy-evidence--file-stamp (pathname) list)
(defun shell-log-legacy-evidence--file-stamp (pathname)
  "Describe PATHNAME without opening its contents or acquiring transcript locks."
  (let ((status (platform-path-status *platform* pathname :follow-links-p t)))
    (list (namestring pathname)
          (when status
            (list (platform-file-status-kind status)
                  (platform-file-status-identity status)
                  (platform-file-status-size status)
                  (platform-file-status-modification-time status)
                  (platform-file-status-change-time status))))))

(-> shell-log-legacy-evidence--source-stamp (pathname) list)
(defun shell-log-legacy-evidence--source-stamp (identity)
  "Stamp every segment of IDENTITY, including rotation, replacement and append."
  (mapcar #'shell-log-legacy-evidence--file-stamp
          (conversation-storage-pathnames identity)))

(-> shell-log-legacy-evidence--record-references (configuration list) list)
(defun shell-log-legacy-evidence--record-references (configuration record)
  "Use actual stored metadata, never rendered text or the synthetic source call."
  (let* ((properties (rest record))
         (details    (getf properties :details)))
    (unless (and (get-properties properties '(:details))
                 (knowledge--properties-p details)
                 (not (getf details :omitted-p))
                 (eql 0 (getf details :shell-logs-omitted 0))
                 (or (not (equal (getf properties :tool) "shell.run"))
                     (get-properties details '(:shell-logs)))
                 (let ((logs (getf details :shell-logs)))
                   (and (proper-list-p logs)
                        (<= (length logs) 16)
                        (every (lambda (log)
                                 (and (knowledge--properties-p log) (consp (getf log :captures))))
                               logs))))
      (knowledge--fail ':unresolved-legacy-shell-evidence (getf properties :seq)
                       "The matching stored tool result has absent, omitted or unsupported metadata."))
    (sort (shell-log-result-evidence-references
           configuration
           (make-instance 'shell-command-tool-result
                          :content (getf properties :output) :details details :success-p t)
           :require-present-p nil)
          #'string<)))

(-> shell-log-legacy-evidence--resolve-owner (configuration pathname list) hash-table)
(defun shell-log-legacy-evidence--resolve-owner (configuration identity evidence)
  "Return exact capture sets by evidence ID after one owner scan.

Match tool name and full output digest, not the synthetic call ID. A digest
with a missing result, unreadable metadata or more than one distinct capture
set has no resolution. A proven empty set is an entry with a NIL value."
  (let ((requests (make-hash-table :test #'equal))
        (matches  (make-hash-table :test #'equal))
        (invalid  (make-hash-table :test #'equal))
        (resolved (make-hash-table :test #'equal)))
    (dolist (item evidence)
      (let ((source (getf item :source))
            (digest (getf item :digest)))
        (when (and digest (fact-source-digest-p digest))
          (push (getf item :id) (gethash (list (getf (rest source) :name) digest) requests)))))
    (when (and (plusp (hash-table-count requests))
               (shell-log--safe-path configuration (conversation-picker-source-lock-pathname identity))
               (conversation--map-storage-records-reverse
                identity
                (lambda (record)
                  (when (eq (first record) ':tool-result)
                    (let* ((properties (rest record))
                           (output     (getf properties :output))
                           (key        (and (stringp output)
                                            (list (getf properties :tool) (fact-source-text-digest output)))))
                      (when (and (gethash key requests) (not (gethash key invalid)))
                        (handler-case
                            (let ((references (shell-log-legacy-evidence--record-references configuration record)))
                              (multiple-value-bind (previous present-p) (gethash key matches)
                                (cond
                                  ((not present-p)
                                   (setf (gethash key matches) references))
                                  ((not (equal previous references))
                                   (setf (gethash key invalid) t)))))
                          ((or knowledge-error shell-log-error file-error) ()
                            (setf (gethash key invalid) t)))))))))
      (return-from shell-log-legacy-evidence--resolve-owner resolved))
    (maphash (lambda (key references)
               (unless (gethash key invalid)
                 (dolist (identifier (gethash key requests))
                   (setf (gethash identifier resolved) references))))
             matches)
    resolved))

(-> shell-log-legacy-evidence--owner-pathname (configuration string list) (option pathname))
(defun shell-log-legacy-evidence--owner-pathname (configuration owner roots)
  "Return the only stored identity for OWNER, or NIL if it is missing or ambiguous."
  (let* ((primary (merge-pathnames (make-pathname :name owner :type "sexp")
                                   (configuration-conversation-root configuration)))
         (matches (when (conversation-storage-active-pathname primary) (list primary))))
    (dolist (root roots)
      (when-let ((identity (conversation-task-pathname-for-id configuration owner :roots (list root))))
        (pushnew identity matches :test #'equal)))
    (when (= (length matches) 1)
      (first matches))))

(-> shell-log-legacy-evidence--commit
    (configuration list hash-table &key (:identity (option pathname)) (:stamp list)) (integer 0))
(defun shell-log-legacy-evidence--commit (configuration evidence resolved &key identity stamp)
  "Append provenance for still-matching EVIDENCE and return the number updated."
  (knowledge-transact
   configuration
   (lambda (base)
     (let* ((identifiers (loop for id being the hash-keys of resolved collect id))
            (current     (knowledge--log-evidence (knowledge-base-pathname base) identifiers
                                                  :revision (knowledge-base-revision base)))
            (records
              (loop for item in evidence
                    for identifier = (getf item :id)
                    for row = (gethash identifier current)
                    when (and (nth-value 1 (gethash identifier resolved))
                              (knowledge--legacy-tool-evidence-p row)
                              (equal (getf row :source) (getf item :source))
                              (equal (getf row :digest) (getf item :digest)))
                      collect (list :evidence-shell-logs-recorded :version *knowledge-format-version*
                                    :id identifier :shell-logs (gethash identifier resolved)))))
       (if (and identity (equal stamp (shell-log-legacy-evidence--source-stamp identity)))
           (values records (length records) t)
           (values nil 0 nil))))))

(-> shell-log-migrate-evidence (configuration) (values (integer 0) list))
(defun shell-log-migrate-evidence (configuration)
  "Record exact shell-log provenance for old tool evidence in CONFIGURATION.

Return the count appended and the IDs still unresolved at the end of the pass.
Each owner's updates are appended together. Retry this function after the
original transcript becomes available or an owner lease is released."
  (let* ((base    (knowledge-base-read configuration))
         (pending (knowledge--log-evidence (knowledge-base-pathname base) ':legacy
                                          :revision (knowledge-base-revision base)))
         (groups  (make-hash-table :test #'equal))
         (count   0))
    (when (zerop (hash-table-count pending))
      (return-from shell-log-migrate-evidence (values 0 nil)))
    (maphash (lambda (identifier evidence)
               (declare (ignore identifier))
               (let ((owner (getf (rest (getf evidence :source)) :conversation)))
                 (when (non-empty-string-p owner)
                   (handler-case
                       (push evidence (gethash (conversation-identifier-storage-component owner) groups))
                     (conversation-identifier-error () nil)))))
             pending)
    (when (plusp (hash-table-count groups))
      (let* ((tasks (merge-pathnames "tasks/" (config :data-root configuration)))
             (roots (when (uiop:directory-exists-p tasks) (uiop:subdirectories tasks))))
        (maphash
         (lambda (owner evidence)
           (handler-case
               (when-let ((identity (shell-log-legacy-evidence--owner-pathname configuration owner roots)))
                 (let ((lease (conversation-lease-acquire configuration owner :pathname identity)))
                   (unwind-protect
                        (when (equal identity (shell-log-legacy-evidence--owner-pathname configuration owner roots))
                          (let* ((stamp    (shell-log-legacy-evidence--source-stamp identity))
                                 (resolved (shell-log-legacy-evidence--resolve-owner configuration identity evidence)))
                            (when (plusp (hash-table-count resolved))
                              (incf count (shell-log-legacy-evidence--commit
                                           configuration evidence resolved :identity identity :stamp stamp)))))
                     (conversation-lease-release lease))))
             ((or conversation-error file-error file-lock-error shell-log-error) () nil)))
         groups)))
    (let* ((base      (knowledge-base-read configuration))
           (remaining (knowledge--log-evidence (knowledge-base-pathname base) ':legacy
                                               :revision (knowledge-base-revision base))))
      (values count (sort (loop for id being the hash-keys of remaining collect id) #'string<)))))
