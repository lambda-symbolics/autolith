(in-package #:autolith)

(-> convert-history--delivery (list) null)
(defun convert-history--delivery (request)
  "Retain ordinary subscription deliveries as notices in REQUEST."
  (let ((message (getf request :message)))
    (when (and (consp message) (eq (getf message :kind) ':subscription))
      (setf (getf message :kind) ':notice)))
  nil)

(-> convert-history--submission (list) null)
(defun convert-history--submission (fields)
  "Normalize submission provenance in FIELDS without changing client identities."
  (when-let ((submission (getf fields :submission)))
    (let ((source (getf submission :source)))
      (when (stringp source)
        (setf (getf submission :source)
              (find source '(:prompt :queue :steering) :key #'string-downcase :test #'equal))))
    (unless (user-message-submission-p submission)
      (error 'configuration-error :message "Invalid submission in saved input.")))
  nil)

(-> convert-history--inputs (list) null)
(defun convert-history--inputs (payload)
  "Update the submitted and reserved inputs in one pending or recovered PAYLOAD."
  (flet ((input (value)
           (when (consp value)
             (convert-history--submission (rest value)))))
    (dolist (work (cons (getf (getf payload :active-work) :work) (getf payload :work)))
      (input (second work))
      (convert-history--submission (nthcdr 2 work)))
    (dolist (entry (getf payload :steering-in-flight))
      (input (getf entry :input))
      (convert-history--delivery (getf entry :operation-request)))
    (mapc #'input (getf payload :steering)))
  nil)

(-> convert-history--snapshot (pathname) null)
(defun convert-history--snapshot (path)
  "Convert a pending input snapshot or recovery vault at PATH.
Files that are damaged or have an unsupported format are left unchanged."
  (handler-case
      (let* ((original    (snapshot-read path))
             (form        (copy-tree original))
             (fields      (rest form))
             (supported-p (and (equal (pathname-name path) (getf fields :conversation-id))
                               (case (first form)
                                 (:pending-inputs
                                  (convert-history--inputs fields)
                                  (input-state-from-form form (pathname-name path)))
                                 (:recovery-input-vault
                                  (and (application-recovery-input-vault--form-shape-p form)
                                       (loop for capture in (getf fields :captures)
                                             do (convert-history--inputs capture)
                                             always (application-recovery-input-vault--capture-from-form
                                                     capture path))))))))
        (when (and supported-p (not (equal form original)))
          (snapshot-write path form)))
    ;; Saved input is not critical, so a bad file does not stop the server.
    (error ()
      nil))
  nil)

(-> convert-history--result (list) null)
(defun convert-history--result (record)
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

(-> convert-history--record (list) list)
(defun convert-history--record (record)
  "Normalize a freshly read RECORD for replay under the current schema."
  (case (first record)
    (:message
     (convert-history--submission (rest record))
     (convert-history--delivery (getf (rest record) :operation-request)))
    (:tool-result
     (convert-history--result record))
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
           (papercut--issue-kind (getf (rest record) :issue-kind ':other)))))
  record)

(-> convert-history--legacy-p (list) boolean)
(defun convert-history--legacy-p (record)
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

(-> convert-history--log (pathname) null)
(defun convert-history--log (path)
  "Convert complete records at PATH and verify the temporary log before publication."
  (let ((modified (file-write-date path))
        (count    0))
    ;; Most segments already use the current format. Stop the scan at the first change.
    (when (block scan
            (log-map (lambda (record)
                       (when (convert-history--legacy-p record)
                         (return-from scan t)))
                     path)
            nil)
      (log-write-streaming
       path
       (lambda (emit)
         (log-map (lambda (record)
                    (incf count)
                    (funcall emit (if (convert-history--legacy-p record)
                                      (convert-history--record record)
                                      record)))
                  path))
       :prepare-function
       (lambda (temporary)
         (multiple-value-bind (position partial-p)
             (log-map (lambda (record)
                        (unless (convert-history--legacy-p record)
                          (decf count)))
                      temporary)
           (declare (ignore position))
           (unless (and (not partial-p) (zerop count))
             (error 'configuration-error :message (format nil "Could not verify converted records for ~A." path))))
         ;; Workspace resumption depends on the modification time of the active segment.
         (ls-compat.posix:set-file-times temporary modified)))))
  nil)

(-> convert-history--task-groups (configuration list) null)
(defun convert-history--task-groups (configuration identities)
  "Separate old task directories by the recorded owner of each execution in IDENTITIES."
  (dolist (identity identities)
    (let ((owner (pathname-name identity)))
      (unless (identifier-p owner)
        (let* ((name    (string-downcase (task--trim owner)))
               (slug    (string-trim "-" (substitute-if-not #\- (lambda (c) (or (alphanumericp c) (char= c #\_)))
                                                            (subseq name 0 (min 64 (length name))))))
               (group   (if (plusp (length slug)) slug "conversation"))
               (old     (merge-pathnames (format nil "tasks/~A/" group) (config :data-root configuration)))
               (current (task--artifact-group-root configuration owner)))
          (when (and (not (equal current old)) (uiop:directory-exists-p old))
            (dolist (execution (uiop:subdirectories old))
              (let* ((metadata (merge-pathnames "continuity.sexp" execution))
                     (record   (and (probe-file metadata) (task-continuity--read metadata)))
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

(-> convert-history (configuration) null)
(defun convert-history (configuration)
  "Convert older segments, reports and outstanding input for CONFIGURATION."
  (let ((reports (configuration-papercut-path configuration)))
    (when (probe-file reports)
      (call-with-file-lock (readable-state-lock-pathname reports "papercuts.lock")
                           (lambda () (convert-history--log reports)))
      (sexp-store:store-read (papercut--store configuration))))
  (dolist (directory '("pending-inputs/" "recovery-input-vault/"))
    (let ((root (merge-pathnames directory (config :state-root configuration))))
      (when (uiop:directory-exists-p root)
        (mapc #'convert-history--snapshot (uiop:directory-files root "*.sexp")))))
  (let ((primary (conversation-storage-identities (configuration-conversation-root configuration))))
    (convert-history--task-groups configuration primary)
    (dolist (identity (append primary
                              (conversation-storage-identities (configuration-inference-root configuration))
                              (conversation-task-pathnames (config :data-root configuration))))
      (dolist (path (conversation-storage-pathnames identity))
        (call-with-file-lock (conversation-picker-source-lock-pathname identity)
                             (lambda () (convert-history--log path))))))
  nil)
