(in-package #:autolith)

(-> convert-history/delivery (list) null)
(defun convert-history/delivery (request)
  "Retain ordinary subscription deliveries as notices in REQUEST."
  (let ((message (getf request :message)))
    (when (and (consp message) (eq (getf message :kind) ':subscription))
      (setf (getf message :kind) ':notice)))
  nil)

(-> convert-history/submission (list) null)
(defun convert-history/submission (fields)
  "Normalize submission provenance in FIELDS without changing client identities."
  (when-let ((submission (getf fields :submission)))
    (let ((source (getf submission :source)))
      (when (stringp source)
        (setf (getf submission :source)
              (find source '(:prompt :queue :steering) :key #'string-downcase :test #'equal))))
    (unless (user-message-submission-p submission)
      (error 'configuration-error :message "Invalid submission in saved input.")))
  nil)

(-> convert-history/inputs (list) null)
(defun convert-history/inputs (payload)
  "Update the submitted and reserved inputs in one pending or recovered PAYLOAD."
  (flet ((input (value)
           (when (consp value)
             (convert-history/submission (rest value)))))
    (dolist (work (cons (getf (getf payload :active-work) :work) (getf payload :work)))
      (input (second work))
      (convert-history/submission (nthcdr 2 work)))
    (dolist (entry (getf payload :steering-in-flight))
      (input (getf entry :input))
      (convert-history/delivery (getf entry :operation-request)))
    (mapc #'input (getf payload :steering)))
  nil)

(-> convert-history/snapshot (pathname) null)
(defun convert-history/snapshot (path)
  "Convert a pending input snapshot or recovery vault at PATH.
Files that are damaged or have an unsupported format are left unchanged."
  (handler-case
      (let* ((original    (snapshot-read path))
             (form        (copy-tree original))
             (fields      (rest form))
             (supported-p (and (equal (pathname-name path) (getf fields :conversation-id))
                               (case (first form)
                                 (:pending-inputs
                                  (convert-history/inputs fields)
                                  (input-state-from-form form (pathname-name path)))
                                 (:recovery-input-vault
                                  (and (application-recovery-input-vault/form-shape-p form)
                                       (loop for capture in (getf fields :captures)
                                             do (convert-history/inputs capture)
                                             always (application-recovery-input-vault/capture-from-form
                                                     capture path))))))))
        (when (and supported-p (not (equal form original)))
          (snapshot-write path form)))
    ;; Saved input is not critical, so a bad file does not stop the server.
    (error ()
      nil))
  nil)

(-> convert-history/result (list) null)
(defun convert-history/result (record)
  "Keep one category and preserve the order of the output and images in RECORD."
  (let ((fields (rest record)))
    (unless (getf fields :category)
      (setf (getf (rest record) :category)
            (ecase (getf fields :status)
              ((:success :ok)
               ':success)
              ((:failure :error)
               ':failure)
              (:mechanics
               ':mechanics)
              ((:neutral :none)
               ':neutral))))
    (when (and (getf fields :images)
               (not (plist-key-present-p fields :content-blocks))
               (not (plist-key-present-p fields :wire-json)))
      (setf (getf (rest record) :content-blocks)
            (append (when (non-empty-string-p (getf fields :output))
                      (list (list :text (getf fields :output))))
                    (loop for image in (getf fields :images) collect (list :image image))))
      (remf (rest record) :images)))
  nil)

(-> convert-history/record (list) list)
(defun convert-history/record (record)
  "Normalize a freshly read RECORD for replay under the current schema."
  (case (first record)
    (:message
     (convert-history/submission (rest record))
     (convert-history/delivery (getf (rest record) :operation-request)))
    (:tool-result
     (convert-history/result record))
    (:side-status
     (when (and (not (plist-key-present-p (rest record) :document))
                (plist-key-present-p (rest record) :spans))
       (let* ((spans  (getf (rest record) :spans))
              (styles (mapcar #'terminal-span-style spans))
              (level  (cond
                        ((and (eq (first styles) ':failure) (eq (second styles) ':notice))
                         ':warning)
                        ((member ':failure styles)
                         ':error)
                        ((member ':success styles)
                         ':success)
                        (t
                         ':info)))
              (parts  (loop for span in (application-spans-encode spans)
                            collect (document-span (getf span :style) (getf span :text)
                                                   :action (getf span :action)))))
         (remf (rest record) :spans)
         (setf (getf (rest record) :document) (document-line parts :level level)))))
    (:papercut
     (setf (getf (rest record) :issue-kind)
           (papercut/issue-kind (getf (rest record) :issue-kind ':other)))))
  record)

(-> convert-history/legacy-p (list) boolean)
(defun convert-history/legacy-p (record)
  "Return true if RECORD needs a current representation."
  (let ((fields (rest record)))
    (case (first record)
      (:tool-result
       (or (not (getf fields :category))
           (and (getf fields :images)
                (not (plist-key-present-p fields :content-blocks))
                (not (plist-key-present-p fields :wire-json)))))
      (:side-status
       (and (not (plist-key-present-p fields :document))
            (plist-key-present-p fields :spans)))
      (:message
       (or (stringp (getf (getf fields :submission) :source))
           (eq (getf (getf (getf fields :operation-request) :message) :kind) ':subscription)))
      (:papercut
       (not (typep (getf fields :issue-kind) 'papercut-issue-kind))))))

(-> convert-history/stale-selection-p (list) boolean)
(defun convert-history/stale-selection-p (record)
  "Return true if the out-of-sequence RECORD is a complete model selection."
  (let ((fields (rest record)))
    (and (eq (first record) ':configuration)
         (sexp-store:record-shape-p record)
         (typep (getf fields :time) 'timestamp)
         (non-empty-string-p (getf fields :model))
         (non-empty-string-p (getf fields :reasoning-effort))
         (or (null (getf fields :model-provider)) (non-empty-string-p (getf fields :model-provider))))))

(-> convert-history/segment-changes (pathname) list)
(defun convert-history/segment-changes (identity)
  "Return the segments to convert and the positions of stale selections in each.
Check the entire sequence before changing any segment of IDENTITY."
  (handler-case
      (loop with expected = 1
            for (path next) on (conversation-storage-pathnames identity)
            for start = (conversation-chunk-start-sequence path)
            for limit = (and next (conversation-chunk-start-sequence next))
            for header = nil
            for index = 0
            for legacy-p = nil
            for stale = nil
            do (unless (= start expected)
                 (return nil))
               (log-map
                (lambda (record)
                  (cond
                    ((zerop index)
                     (conversation/from-header identity path record)
                     (setf header record))
                    (t
                     (when (= index 1)
                       (conversation/validate-segment-first-record path header record))
                     (let ((sequence (conversation/window-sequence path record)))
                       (cond
                         ((and (= sequence expected) (not (eql expected limit)))
                          (incf expected)
                          (when (convert-history/legacy-p record)
                            (setf legacy-p t)))
                         ;; A stale writer can append to a sealed chunk at the checkpoint sequence.
                         ((and (<= start sequence expected) (convert-history/stale-selection-p record))
                          (push (list :index index :record record) stale))
                         (t
                          (return-from convert-history/segment-changes nil))))))
                  (incf index))
                path)
               (when (or (< index 2) (and stale (plist-key-present-p (rest header) :stale-configurations)))
                 (return nil))
            when (or legacy-p stale)
              collect (list path (nreverse stale)))
    ;; Unrelated damage must not prevent startup or authorize a partial repair.
    ((or conversation-invariant-error store-error) ()
      nil)))

(-> convert-history/log (pathname list) null)
(defun convert-history/log (path stale)
  "Convert complete records at PATH. Preserve STALE selections in the segment header."
  (let ((modified (file-write-date path))
        (count    0)
        (index    0)
        (pending  stale))
    (log-write-streaming
     path
     (lambda (emit)
       (log-map (lambda (record)
                  (when (and stale (zerop index))
                    (setf (getf (rest record) :stale-configurations) stale))
                  (cond
                    ((and pending (= index (getf (first pending) :index))
                          (equal record (getf (first pending) :record)))
                     (pop pending))
                    (t
                     (incf count)
                     (funcall emit (if (convert-history/legacy-p record)
                                       (convert-history/record record)
                                       record))))
                  (incf index))
                path))
     :prepare-function
     (lambda (temporary)
       (multiple-value-bind (position partial-p)
           (log-map (lambda (record)
                      (unless (convert-history/legacy-p record)
                        (decf count)))
                    temporary)
         (declare (ignore position))
         (unless (and (not partial-p) (zerop count) (null pending)
                      (or (null stale)
                          (equal stale (getf (rest (sexp-store:log-first temporary)) :stale-configurations))))
           (error 'configuration-error :message (format nil "Could not verify converted records for ~A." path))))
       ;; Workspace resumption depends on the modification time of the active segment.
       (ls-compat.posix:set-file-times temporary modified))))
  nil)

(-> convert-history/reports (pathname) null)
(defun convert-history/reports (path)
  "Rewrite the reports at PATH only if an older record needs conversion."
  (when (block scan
          (log-map (lambda (record)
                     (when (convert-history/legacy-p record)
                       (return-from scan t)))
                   path)
          nil)
    (convert-history/log path nil))
  nil)

(-> convert-history/task-groups (configuration list) null)
(defun convert-history/task-groups (configuration identities)
  "Separate old task directories by the recorded owner of each execution in IDENTITIES."
  (dolist (identity identities)
    (let ((owner (pathname-name identity)))
      (unless (identifier-p owner)
        (let* ((name    (string-downcase (task/trim owner)))
               (slug    (string-trim "-" (substitute-if-not #\- (lambda (c) (or (alphanumericp c) (char= c #\_)))
                                                            (subseq name 0 (min 64 (length name))))))
               (group   (if (plusp (length slug)) slug "conversation"))
               (old     (merge-pathnames (format nil "tasks/~A/" group) (config :data-root configuration)))
               (current (task/artifact-group-root configuration owner)))
          (when (and (not (equal current old)) (uiop:directory-exists-p old))
            (dolist (execution (uiop:subdirectories old))
              (let* ((metadata (merge-pathnames "continuity.sexp" execution))
                     (record   (and (probe-file metadata) (task-continuity/read metadata)))
                     (name     (lastcar (pathname-directory execution)))
                     (target   (merge-pathnames (make-pathname :directory (list :relative name)) current)))
                (unless (and (equal name (getf record :execution-id))
                             (non-empty-string-p (getf record :completion-owner-conversation))
                             (not (probe-file target)))
                  (error 'configuration-error :message (format nil "Resolve task ownership at ~A." execution)))
                (when (equal owner (getf record :completion-owner-conversation))
                  (ensure-directories-exist current)
                  (rename-file execution target)))))))))
  nil)

(-> convert-history/segments (configuration &optional list) null)
(defun convert-history/segments
    (configuration &optional (primary (conversation-storage-identities (configuration-conversation-root configuration))))
  "Check each conversation under its source lock. Rewrite only the affected segments."
  (dolist (identity (append primary
                            (conversation-storage-identities (configuration-inference-root configuration))
                            (conversation-task-pathnames (config :data-root configuration))))
    (call-with-file-lock
     (conversation-picker-source-lock-pathname identity)
     (lambda ()
       (loop for (path stale) in (convert-history/segment-changes identity)
             do (convert-history/log path stale)))))
  nil)

(-> convert-history (configuration) null)
(defun convert-history (configuration)
  "Convert older segments, reports and outstanding input for CONFIGURATION."
  (let ((reports (configuration-papercut-path configuration)))
    (when (probe-file reports)
      (call-with-file-lock (readable-state-lock-pathname reports "papercuts.lock")
                           (lambda () (convert-history/reports reports)))
      (sexp-store:store-read (papercut/store configuration))))
  (dolist (directory '("pending-inputs/" "recovery-input-vault/"))
    (let ((root (merge-pathnames directory (config :state-root configuration))))
      (when (uiop:directory-exists-p root)
        (mapc #'convert-history/snapshot (uiop:directory-files root "*.sexp")))))
  (let ((primary (conversation-storage-identities (configuration-conversation-root configuration))))
    (convert-history/task-groups configuration primary)
    (convert-history/segments configuration primary))
  nil)
