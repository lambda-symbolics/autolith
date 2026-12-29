;;;; -- Offline World Conversion --
;;; Load this script with the current runtime and pass the configuration of a
;;; trusted offline copy to CONVERT-WORLD. Remove it after the next release.
(in-package #:autolith)

(-> convert-world--fail (pathname string &optional (option string)) nil)
(defun convert-world--fail (path message &optional identifier)
  "Signal a conversion error for PATH and the optional participant IDENTIFIER."
  (error 'world-error :pathname path :operation ':convert :identifier identifier :message message))

(-> convert-world--read (pathname) world)
(defun convert-world--read (path)
  "Fold the copied log at PATH and settle legacy names and residences."
  (let ((world      (make-instance 'world))
        (channels   (make-hash-table :test #'equal))
        (residences (make-hash-table :test #'equal))
        (unhoused   (make-hash-table :test #'equal))
        (renamed    (make-hash-table :test #'equal))
        (header-p   t))
    (when (probe-file path)
      (log-map
       (lambda (record)
         (if header-p
             (progn
               (unless (sexp-store:record-check record :tag ':world :versions (list *world-format-version*))
                 (convert-world--fail path "Invalid world header in the offline copy."))
               (setf header-p nil))
             (progn
               (when (eq (first record) ':participant)
                 (let* ((fields    (rest record))
                        (id        (getf fields :id))
                        (name      (getf fields :name))
                        (residence (getf fields :residence)))
                   (unless (world--name-p name)
                     (convert-world--fail path "Invalid participant name in the offline copy." id))
                   (if (and (world-handle-p name) (not (world-handle-reserved-p name)))
                       (remhash id renamed)
                       (setf (gethash id renamed) name
                             (getf (rest record) :name) (world-handle-base name)))
                   (unless (plist-key-present-p fields :name-source)
                     (setf (getf (rest record) :name-source) ':explicit))
                   (if (and (eq (getf fields :kind) ':agent) (null residence))
                       (setf (gethash id unhoused) t
                             (getf (rest record) :residence) id)
                       (progn
                         (remhash id unhoused)
                         (when (non-empty-string-p residence)
                           (setf (gethash id residences) residence))))))
               (world--reduce-record path world record)
               (when (eq (first record) ':channel)
                 (setf (gethash (getf (rest record) :id) channels) record)))))
       path)
      (when header-p
        (convert-world--fail path "The copied world log has no header.")))
    (labels ((restore-channel (identifier visiting)
               "Restore recorded channel metadata and ancestors, or require manual settlement."
               (or (world-channel-find world identifier)
                   (let ((record (gethash identifier channels)))
                     (unless (and record (not (member identifier visiting :test #'equal)))
                       (convert-world--fail path "Settle this residence on the old version before conversion." identifier))
                     (when-let ((parent (getf (rest record) :parent)))
                       (restore-channel parent (cons identifier visiting)))
                     (world--reduce-record path world record)
                     (world-channel-find world identifier)))))
      (maphash
       (lambda (id ignored)
         (declare (ignore ignored))
         (when-let ((participant (world-participant-find world id)))
           (let* ((previous (gethash id residences))
                  (home     (cond
                              ((world-channel-find world id)
                               id)
                              ((and previous (or (world-channel-find world previous) (gethash previous channels)))
                               previous)
                              ((gethash id channels)
                               id))))
             (unless home
               (convert-world--fail path "Settle this archived agent on the old version before conversion." id))
             (restore-channel home nil)
             (setf (gethash id (world--participant-table world))
                   (world--copy-participant participant :residence home)))))
       unhoused))
    (let ((participants
            (sort (loop for id being the hash-keys of renamed
                        for participant = (world-participant-find world id)
                        when participant collect participant)
                  #'string< :key #'participant-identifier)))
      (dolist (participant participants)
        (remhash (participant-identifier participant) (world--participant-table world)))
      (dolist (participant participants)
        (let* ((id   (participant-identifier participant))
               (name (world-unique-handle world (world-handle-base (gethash id renamed)))))
          (setf (gethash id (world--participant-table world))
                (world--copy-participant participant :name name)))))
    (handler-case
        (world--check-integrity path world)
      (world-error (cause)
        (convert-world--fail path (format nil "Settle the copied world on the old version before conversion: ~A" cause))))))

(-> convert-world--delivery (pathname list) null)
(defun convert-world--delivery (path record)
  "Convert a pending delivery RECORD from PATH and validate the current schema."
  (unless (and (consp record) (eq (first record) ':delivery)
               (sexp-store:plist-schema-p (rest record) :keyword-keys-p t))
    (convert-world--fail path "Invalid pending delivery in the offline copy."))
  (let ((fields (rest record)))
    (when (eq (getf fields :kind) ':subscription)
      (setf (getf (rest record) :kind) ':notice))
    (when-let ((submission (getf fields :submission)))
      (unless (sexp-store:plist-schema-p submission :keyword-keys-p t)
        (convert-world--fail path "Invalid delivery submission in the offline copy."))
      (when (stringp (getf submission :source))
        (setf (getf submission :source)
              (find (getf submission :source) '(:prompt :queue :steering)
                    :key #'string-downcase :test #'equal)))))
  (unless (world-delivery--record-p record)
    (convert-world--fail path "Invalid pending delivery in the offline copy."))
  nil)

(-> convert-world--snapshot (pathname keyword) list)
(defun convert-world--snapshot (path kind)
  "Prepare the inbox or outbox snapshot at PATH for strict reading."
  (let ((form (snapshot-read path)))
    (unless (and (consp form) (eq (first form) kind)
                 (sexp-store:plist-schema-p (rest form) :keyword-keys-p t))
      (convert-world--fail path "Invalid pending snapshot in the offline copy."))
    (let ((fields (rest form)))
      (ecase kind
        (:inbox
         (unless (proper-list-p (getf fields :deliveries))
           (convert-world--fail path "Invalid inbox deliveries in the offline copy."))
         (dolist (delivery (getf fields :deliveries))
           (convert-world--delivery path delivery)))
        (:outbox
         (unless (proper-list-p (getf fields :pending))
           (convert-world--fail path "Invalid outbox deliveries in the offline copy."))
         (dolist (entry (getf fields :pending))
           (unless (consp entry)
             (convert-world--fail path "Invalid outbox entry in the offline copy."))
           (convert-world--delivery path (rest entry))))))
    (unless (ecase kind
              (:inbox
               (world-inbox--form-p form))
              (:outbox
               (world-outbox--form-p form)))
      (convert-world--fail path "Invalid pending snapshot in the offline copy."))
    form))

(-> convert-world (configuration) null)
(defun convert-world (configuration)
  "Convert the world and pending deliveries in the offline copy at CONFIGURATION."
  (let* ((path      (configuration-world-path configuration))
         (world     (convert-world--read path))
         (records   (world--records world))
         (snapshots nil))
    (dolist (kind '(:inbox :outbox))
      (let ((directory (merge-pathnames (format nil "world/~(~A~)/" kind) (config :data-root configuration))))
        (when (uiop:directory-exists-p directory)
          (dolist (snapshot (uiop:directory-files directory "*.sexp"))
            (push (cons snapshot (convert-world--snapshot snapshot kind)) snapshots)))))
    ;; Validate every copied file before replacing any of them.
    (when (probe-file path)
      (log-write-streaming path
                           (lambda (emit)
                             (funcall emit (list :world :version *world-format-version*))
                             (dolist (record records)
                               (funcall emit record))))
      (let ((actual (world--check-integrity path (sexp-store:store-read (world--store configuration)))))
        (unless (null (set-exclusive-or records (world--records actual) :test #'equal))
          (convert-world--fail path "The saved world differs from the converted world."))))
    (dolist (snapshot snapshots)
      (snapshot-write (first snapshot) (rest snapshot))
      (unless (equal (rest snapshot) (snapshot-read (first snapshot)))
        (convert-world--fail (first snapshot) "The saved snapshot differs from the converted deliveries."))))
  nil)
