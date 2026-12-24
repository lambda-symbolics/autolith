(in-package #:autolith)

;;;; -- Lode Boot --

(defparameter *lode-state-file-name* "plugins.sexp"
  "The file that records persisted lode states.")

(-> lode-state-file (configuration) pathname)
(defun lode-state-file (configuration)
  "Return the enabled lode settings file below the configuration root."
  (merge-pathnames *lode-state-file-name* (config :config-root configuration)))

(-> lode-state--read-form (pathname string) t)
(defun lode-state--read-form (file description)
  "Return the first form in FILE or signal LODE-DECLARATION-ERROR."
  (handler-case
      (with-standard-io-syntax
        (let ((*read-eval* nil))
          (with-open-file (stream file :direction ':input)
            (read stream nil nil))))
    (error (condition)
      (error 'lode-declaration-error
             :message (format nil "The ~A ~A could not be read: ~A"
                              description (file-namestring file) condition)
             :field   ':systems))))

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
         (temp    (merge-pathnames "plugins.sexp.tmp"
                                   (uiop:pathname-directory-pathname file))))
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

(-> lode-state-entries (configuration) list)
(defun lode-state-entries (configuration)
  "Return CONFIGURATION's persisted (SYSTEM . STATE) entries."
  (let ((file (lode-state-file configuration)))
    (when (probe-file file)
      (lode-state--read-entries file))))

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

(-> lode--start
    (configuration string &key (:registry (option tool-registry))
     (:mode (member :activate :boot :install))
     (:resolved-system (option asdf:system)) (:manifest-lookup (option function)))
    autolith-manager:activation-run)
(defun lode--start (configuration system &key registry (mode ':boot) resolved-system manifest-lookup)
  "Activate SYSTEM and complete the lifecycle transition selected by MODE.

Boot and install run the configuration hook. Install enables the lode, and
explicit activation clears a disabled mark. If the transition fails after
activation, remove the active run's contributions."
  (let ((run (lode-activate system :configuration   configuration
                                   :registry        registry
                                   :resolved-system resolved-system
                                   :manifest-lookup manifest-lookup)))
    (when (lode--active-run-p run)
      (handler-case
          (progn
            (unless (eq mode ':activate)
              (when-let ((declaration (lode-declaration-find system)))
                (when-let ((hook (lode-declaration-config declaration)))
                  (funcall hook))))
            (ecase mode
              (:activate
               (when (eq (lode-state configuration system) ':disabled)
                 (setf (lode-state configuration system) nil)))
              (:boot
               nil)
              (:install
               (setf (lode-state configuration system) ':enabled))))
        (serious-condition (condition)
          (let ((failures (handler-case (lode-deactivate run :registry registry)
                            (serious-condition (cleanup) (list cleanup)))))
            (error 'lode-installation-error :system system :cause condition
                   :cleanup-failures failures)))))
    run))

(-> lode--boot (configuration list &key (:registry (option tool-registry)))
    (values list list))
(defun lode--boot (configuration entries &key registry)
  "Start ENTRIES in activation dependency order and return runs and failures.

Each entry pairs a system name with its persisted state, or NIL for a new lode."
  (setf entries (remove ':disabled entries :key #'rest))
  (let ((visited  (make-hash-table :test #'equal))
        (runs     nil)
        (failures nil))
    (labels ((visit (entry)
               (destructuring-bind (system . state) entry
                 (unless (or (gethash system visited) (lode--active-run-p (lode-run-for system)))
                   (setf (gethash system visited) t)
                   (handler-case
                       (progn
                         ;; Persisted names alone do not authorize host execution.
                         (unless (lode-declaration-find system)
                           (lode--missing-system system nil))
                         (when (and (not *lode-guest-p*) (lode-guest-declaration system))
                           (when (or (eq (config :sandbox-guest-mode configuration) ':off)
                                     (not (platform-supports-p *platform* ':fd-passing))
                                     (not (application--command-sandbox-available-p))
                                     (not (active-image-current-core configuration)))
                             (lode-guest-unavailable system))
                           ;; Delay discovery until the channel broker can authorize it.
                           (return-from visit nil))
                         (multiple-value-bind (lode lookup)
                             (with-extension-registry-transaction
                               (lode-register-declared-system system :configuration configuration))
                           (when (typep lode 'autolith-asdf:system)
                             (dolist (dependency (autolith-asdf:activation-depends-on lode))
                               (when-let ((dependency-entry (assoc dependency entries :test #'equal)))
                                 (visit dependency-entry))))
                           (let ((run (lode--start configuration system
                                                   :registry        registry
                                                   :mode            (if state ':boot ':install)
                                                   :resolved-system lode
                                                   :manifest-lookup lookup)))
                             (if (lode--active-run-p run)
                                 (push run runs)
                                 (push (list system run) failures)))))
                     (serious-condition (condition)
                       (push (list system condition) failures)))))))
      (map nil #'visit entries))
    (values (nreverse runs) (nreverse failures))))

(-> lode-boot (configuration &key (:registry (option tool-registry)))
    (values list list))
(defun lode-boot (configuration &key registry)
  "Activate the enabled lodes and return the new runs and failures."
  (lode--boot configuration (lode-state-entries configuration) :registry registry))

(-> lode-startup (configuration &key (:registry (option tool-registry)))
    (values list list))
(defun lode-startup (configuration &key registry)
  "Activate enabled and newly declared lodes and return the new runs and failures."
  (let ((entries (lode-state-entries configuration)))
    (dolist (declaration (lode-declaration-list))
      (let ((system (lode-declaration-system declaration)))
        (unless (assoc system entries :test #'equal)
          (push (cons system nil) entries))))
    (lode--boot configuration (nreverse entries) :registry registry)))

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
