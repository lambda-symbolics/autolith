(in-package #:autolith)

;;;; -- Lode Boot --

(defparameter *lode-state-file-name* "plugins.sexp"
  "The file that records persisted lode states.")

(defparameter *lode-enabled-file-name* "enabled.sexp"
  "The legacy file that recorded enabled lode systems.")

(defparameter *lode-disabled-file-name* "disabled.sexp"
  "The legacy file that recorded explicitly disabled lode systems.")

(-> lode-state-file (configuration) pathname)
(defun lode-state-file (configuration)
  "Return the persisted lode state file under CONFIGURATION's lode store."
  (merge-pathnames *lode-state-file-name* (lode-store-root configuration)))

(-> lode-enabled-set-file (configuration) pathname)
(defun lode-enabled-set-file (configuration)
  "Return the legacy enabled set file under CONFIGURATION's lode store."
  (merge-pathnames *lode-enabled-file-name* (lode-store-root configuration)))

(-> lode-disabled-set-file (configuration) pathname)
(defun lode-disabled-set-file (configuration)
  "Return the legacy disabled set file under CONFIGURATION's lode store."
  (merge-pathnames *lode-disabled-file-name* (lode-store-root configuration)))

(-> lode-state--read-form (pathname string) t)
(defun lode-state--read-form (file description)
  "Return the first form in FILE or signal LODE-DECLARATION-ERROR."
  (handler-case
      (with-standard-io-syntax
        (with-open-file (stream file :direction :input)
          (read stream nil nil)))
    (error (condition)
      (error 'lode-declaration-error
             :message (format nil "The ~A ~A could not be read: ~A"
                              description (file-namestring file) condition)
             :field   :systems))))

(-> lode--read-legacy-set
    (pathname &key (:marker keyword) (:field keyword) (:description string))
    list)
(defun lode--read-legacy-set (file &key marker field description)
  "Return the system names in legacy FILE, or NIL when FILE is absent."
  (if (probe-file file)
      (let ((form (lode-state--read-form file description)))
        (unless (and (proper-list-p form)
                     (eq (first form) marker)
                     (proper-list-p (rest form))
                     (evenp (length (rest form))))
          (error 'lode-declaration-error
                 :message (format nil "The ~A is not a ~S form."
                                  description marker)
                 :field   field))
        (let ((systems (getf (rest form) :systems)))
          (unless (and (proper-list-p systems)
                       (every #'non-empty-string-p systems))
            (error 'lode-declaration-error
                   :message (format nil "The ~A must list nonempty system names."
                                    description)
                   :field   field))
          (mapcar #'copy-seq systems)))
      nil))

(-> lode-state--read-entries (pathname) list)
(defun lode-state--read-entries (file)
  "Return the (SYSTEM . STATE) entries in lode state FILE."
  (let ((form (lode-state--read-form file "lode state file")))
    (unless (and (proper-list-p form)
                 (eq (first form) :lode-plugins)
                 (proper-list-p (rest form))
                 (evenp (length (rest form))))
      (error 'lode-declaration-error
             :message "The lode state file is not a lode plugins form."
             :field   :systems))
    (unless (eql (getf (rest form) :version) 1)
      (error 'lode-declaration-error
             :message (format nil "The lode state file version is ~S, not 1."
                              (getf (rest form) :version))
             :field   :version))
    (let ((records (getf (rest form) :systems))
          (seen    (make-hash-table :test #'equal))
          (entries nil))
      (unless (proper-list-p records)
        (error 'lode-declaration-error
               :message "The lode state :systems value must be a proper list."
               :field   :systems))
      (dolist (record records)
        (unless (and (proper-list-p record)
                     (evenp (length record)))
          (error 'lode-declaration-error
                 :message "A lode state record must be a proper plist."
                 :field   :systems))
        (let ((system (getf record :system))
              (state  (getf record :state)))
          (unless (non-empty-string-p system)
            (error 'lode-declaration-error
                   :message (format nil "A lode state record needs a nonempty :SYSTEM string, not ~S."
                                    system)
                   :field   :systems))
          (unless (member state '(:enabled :disabled))
            (error 'lode-declaration-error
                   :message (format nil "The lode state for ~S must be :ENABLED or :DISABLED, not ~S."
                                    system state)
                   :field   :systems
                   :system  system))
          (when (gethash system seen)
            (error 'lode-declaration-error
                   :message (format nil "The lode state repeats system ~S." system)
                   :field   :systems
                   :system  system))
          (setf (gethash system seen) t)
          (push (cons (copy-seq system) state) entries)))
      (sort entries #'string< :key #'first))))

(-> lode-state--write (configuration list) list)
(defun lode-state--write (configuration entries)
  "Atomically write ENTRIES to CONFIGURATION's lode state file and return them."
  (let* ((entries (sort (copy-list entries) #'string< :key #'first))
         (file    (lode-state-file configuration))
         (temp    (merge-pathnames "plugins.sexp.tmp" (lode-store-root configuration))))
    (ensure-directories-exist file)
    (with-standard-io-syntax
      (with-open-file (stream temp
                              :direction         :output
                              :if-exists         :supersede
                              :if-does-not-exist :create)
        (write-string "(:LODE-PLUGINS :VERSION 1 :SYSTEMS (" stream)
        (if entries
            (progn
              (terpri stream)
              (dolist (entry entries)
                (format stream "  (:SYSTEM ~S :STATE ~S)~%"
                        (car entry) (cdr entry)))
              (write-string "))" stream)
              (terpri stream))
            (progn
              (write-string "))" stream)
              (terpri stream)))))
    (uiop:rename-file-overwriting-target temp file)
    entries))

(-> lode-state--migrate (configuration) list)
(defun lode-state--migrate (configuration)
  "Migrate legacy enabled and disabled set files to the unified state file."
  (let* ((enabled-file  (lode-enabled-set-file configuration))
         (disabled-file (lode-disabled-set-file configuration))
         (enabled       (lode--read-legacy-set enabled-file
                                               :marker      :lode-enabled
                                               :field       :enabled
                                               :description "legacy enabled set file"))
         (disabled      (lode--read-legacy-set disabled-file
                                               :marker      :lode-disabled
                                               :field       :disabled
                                               :description "legacy disabled set file"))
         (seen          (make-hash-table :test #'equal))
         (entries       nil))
    (dolist (system disabled)
      (unless (gethash system seen)
        (setf (gethash system seen) t)
        (push (cons (copy-seq system) :disabled) entries)))
    (dolist (system enabled)
      (unless (gethash system seen)
        (setf (gethash system seen) t)
        (push (cons (copy-seq system) :enabled) entries)))
    (let ((written (lode-state--write configuration entries)))
      (dolist (file (list enabled-file disabled-file))
        (when (probe-file file)
          (let ((target (merge-pathnames
                         (format nil "~A.migrated" (file-namestring file))
                         (uiop:pathname-directory-pathname file))))
            (uiop:rename-file-overwriting-target file target))))
      written)))

(-> lode-state-entries (configuration) list)
(defun lode-state-entries (configuration)
  "Return CONFIGURATION's persisted (SYSTEM . STATE) entries.

  Migrate legacy enabled and disabled set files when the unified file is absent."
  (let ((file (lode-state-file configuration)))
    (cond
      ((probe-file file)
       (lode-state--read-entries file))
      ((or (probe-file (lode-enabled-set-file configuration))
           (probe-file (lode-disabled-set-file configuration)))
       (lode-state--migrate configuration))
      (t
       nil))))

(-> lode-state (configuration string) (option (member :enabled :disabled)))
(defun lode-state (configuration system)
  "Return SYSTEM's persisted lode state, or NIL when untracked."
  (rest (assoc system (lode-state-entries configuration) :test #'string=)))

(-> (setf lode-state)
    ((option (member :enabled :disabled)) configuration string)
    (option (member :enabled :disabled)))
(defun (setf lode-state) (state configuration system)
  "Persist SYSTEM's lode STATE. NIL removes the record."
  (unless (non-empty-string-p system)
    (error 'lode-declaration-error
           :message (format nil "A lode state needs a nonempty system name, not ~S."
                            system)
           :field   :systems))
  (unless (or (null state) (member state '(:enabled :disabled)))
    (error 'lode-declaration-error
           :message (format nil "A lode state must be :ENABLED, :DISABLED, or NIL, not ~S."
                            state)
           :field   :systems))
  (let* ((entries   (lode-state-entries configuration))
         (remaining (remove system entries :key #'first :test #'string=)))
    (when state
      (push (cons (copy-seq system) state) remaining))
    (lode-state--write configuration remaining)
    state))

(-> lode-enabled-set (configuration) list)
(defun lode-enabled-set (configuration)
  "Return the enabled lode system names."
  (loop for (system . state) in (lode-state-entries configuration)
        when (eq state :enabled)
          collect system))

(-> lode-disabled-set (configuration) list)
(defun lode-disabled-set (configuration)
  "Return the explicitly disabled lode system names."
  (loop for (system . state) in (lode-state-entries configuration)
        when (eq state :disabled)
          collect system))

(-> lode-declaration-find (string) (option lode-declaration))
(defun lode-declaration-find (system)
  "Return the declaration of SYSTEM, or NIL."
  (find system (lode-declaration-list)
        :key  (lambda (declaration) (lode-declaration-system declaration))
        :test #'string=))

(-> lode-boot-order (list) list)
(defun lode-boot-order (systems)
  "Return SYSTEMS in activation-dependency order.

Only SYSTEMS are ordered. A dependency outside SYSTEMS is left to the
manager's active-run check."
  (let ((remaining (copy-list systems))
        (ordered   nil)
        (enabled   (mapcar (lambda (system) (string-downcase (string system))) systems)))
    (labels ((visit (system)
               (let ((name (string-downcase (string system))))
                 (when (member name remaining :test #'string=)
                   (let ((manifest (asdf:find-system name nil)))
                     (when manifest
                       (dolist (dependency (autolith-asdf:activation-depends-on manifest))
                         (when (member (string-downcase (string dependency)) enabled
                                       :test #'string=)
                           (visit dependency)))))
                   (setf remaining (remove name remaining :test #'string=))
                   (push name ordered)))))
      (dolist (system systems)
        (visit system)))
    (nreverse ordered)))

(-> lode-boot (configuration &key (:registry (option tool-registry)))
    (values list list))
(defun lode-boot (configuration &key registry)
  "Activate the enabled lode set in dependency order.

  Return the active runs and the failures. An already active lode is left
  active. A failed run or a failed config hook does not stop the remaining
  activations."
      (let ((runs     nil)
            (failures nil))
        (dolist (system (lode-boot-order (lode-enabled-set configuration)))
         (let ((existing (lode-run-for system)))
           (unless (and existing
                        (eq (autolith-manager:run-status existing) ':active))
             (handler-case
                 (let ((run (lode-activate system
                                           :registry      registry
                                           :configuration configuration)))
                   (if (eq (autolith-manager:run-status run) ':active)
                       (progn
                         (push run runs)
                         (let ((declaration (lode-declaration-find system)))
                           (when (and declaration (lode-declaration-config declaration))
                             (handler-case
                                 (funcall (lode-declaration-config declaration))
                               (error (condition)
                                 (push (list system condition) failures))))))
                       (push (list system run) failures)))
               (error (condition)
                 (push (list system condition) failures))))))
       (values (nreverse runs) (nreverse failures))))

(-> lode-install-declared (configuration) (values list list))
(defun lode-install-declared (configuration)
    "Verify and enable untracked declared lodes.

  Return the newly enabled system names and the install failures. Each
  declaration contributes at most one install attempt, and a blocking
  verification leaves the system untracked."
      (let ((seen      nil)
            (installed nil)
            (failures  nil))
        (dolist (declaration (lode-declaration-list))
          (let ((system (lode-declaration-system declaration)))
            (unless (or (member system seen :test #'string=)
                        (lode-state configuration system))
              (push system seen)
              (handler-case
                  (let ((report (lode-declaration-verification-report
                                 configuration declaration)))
                    (if (lode-verification-blocking-p report)
                        (push (list system report) failures)
                        (progn
                          (setf (lode-state configuration system) :enabled)
                          (push system installed))))
                (error (condition)
                  (push (list system condition) failures))))))
        (values (nreverse installed) (nreverse failures))))

(-> lode-startup (configuration &key (:registry (option tool-registry)))
    (values list list))
(defun lode-startup (configuration &key registry)
  "Install newly declared lodes and activate the enabled set.

  Return the active runs and the combined install and activation failures."
  (multiple-value-bind (installed install-failures)
      (lode-install-declared configuration)
    (declare (ignore installed))
    (multiple-value-bind (runs boot-failures)
        (lode-boot configuration :registry registry)
      (values runs (append install-failures boot-failures)))))

(-> lode-rebuild (configuration &key (:registry (option tool-registry)))
    (values list list))
(defun lode-rebuild (configuration &key registry)
  "Rebuild the image lineage with the lode definitions present.
Return the boot runs and the replay failures. A mutation that needs a system
the environment does not hold fails the build; the caller then boots the
pristine image."
  (let ((failures (image-state-load configuration)))
    (if failures
        (values nil failures)
        (multiple-value-bind (runs boot-failures)
            (lode-boot configuration :registry registry)
          (values runs boot-failures)))))
