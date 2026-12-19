(in-package #:autolith)

;;;; -- Lode Boot --

(defparameter *lode-enabled-file-name* "enabled.sexp"
  "The file that records the enabled lode systems.")

(-> lode-enabled-set-file (configuration) pathname)
(defun lode-enabled-set-file (configuration)
  "Return the enabled set file under CONFIGURATION's lode store."
  (merge-pathnames *lode-enabled-file-name* (lode-store-root configuration)))

(-> lode-enabled-set (configuration) list)
(defun lode-enabled-set (configuration)
  "Return the enabled lode system names."
  (let ((file (lode-enabled-set-file configuration)))
    (if (probe-file file)
        (with-standard-io-syntax
          (with-open-file (stream file :direction :input)
            (let ((form (read stream nil nil)))
              (unless (and (consp form) (eq (first form) :lode-enabled))
                (error 'lode-declaration-error
                       :message "The enabled set file is not a lode enabled form."
                       :field   ':enabled))
              (let ((systems (getf (rest form) :systems)))
                (unless (and (proper-list-p systems)
                             (every #'non-empty-string-p systems))
                  (error 'lode-declaration-error
                         :message "The enabled set must list nonempty system names."
                         :field   ':enabled))
                (mapcar #'copy-seq systems)))))
        nil)))

(-> (setf lode-enabled-set) (list configuration) list)
(defun (setf lode-enabled-set) (systems configuration)
  "Write the enabled lode system names and return them."
  (let* ((file (lode-enabled-set-file configuration))
         (temp (merge-pathnames "enabled.sexp.tmp" (lode-store-root configuration))))
    (ensure-directories-exist file)
    (with-standard-io-syntax
      (with-open-file (stream temp
                              :direction         :output
                              :if-exists         :supersede
                              :if-does-not-exist :create)
        (prin1 (list :lode-enabled
                     :version 1
                     :systems (mapcar #'copy-seq systems))
               stream)
        (terpri stream)))
    (uiop:rename-file-overwriting-target temp file)
    systems))

(defparameter *lode-disabled-file-name* "disabled.sexp"
  "The file that records explicitly disabled lode systems.")

(-> lode-disabled-set-file (configuration) pathname)
(defun lode-disabled-set-file (configuration)
  "Return the disabled set file under CONFIGURATION's lode store."
  (merge-pathnames *lode-disabled-file-name* (lode-store-root configuration)))

(-> lode-disabled-set (configuration) list)
(defun lode-disabled-set (configuration)
  "Return the explicitly disabled lode system names."
  (let ((file (lode-disabled-set-file configuration)))
    (if (probe-file file)
        (with-standard-io-syntax
          (with-open-file (stream file :direction :input)
            (let ((form (read stream nil nil)))
              (unless (and (consp form) (eq (first form) :lode-disabled))
                (error 'lode-declaration-error
                       :message "The disabled set file is not a lode disabled form."
                       :field   :disabled))
              (let ((systems (getf (rest form) :systems)))
                (unless (and (proper-list-p systems)
                             (every #'non-empty-string-p systems))
                  (error 'lode-declaration-error
                         :message "The disabled set must list nonempty system names."
                         :field   :disabled))
                (mapcar #'copy-seq systems)))))
        nil)))

(-> (setf lode-disabled-set) (list configuration) list)
(defun (setf lode-disabled-set) (systems configuration)
  "Write the explicitly disabled lode system names and return them."
  (let* ((file (lode-disabled-set-file configuration))
         (temp (merge-pathnames "disabled.sexp.tmp" (lode-store-root configuration))))
    (ensure-directories-exist file)
    (with-standard-io-syntax
      (with-open-file (stream temp
                              :direction         :output
                              :if-exists         :supersede
                              :if-does-not-exist :create)
        (prin1 (list :lode-disabled
                     :version 1
                     :systems (mapcar #'copy-seq systems))
               stream)
        (terpri stream)))
    (uiop:rename-file-overwriting-target temp file)
    systems))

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
    (let* ((disabled (lode-disabled-set configuration))
           (enabled  (remove-if (lambda (system)
                                  (member system disabled :test #'string=))
                                (lode-enabled-set configuration)))
           (runs     nil)
           (failures nil))
      (dolist (system (lode-boot-order enabled))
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
  "Verify and enable declared lodes not yet in the enabled set.

  Return the newly enabled system names and the install failures. Each
  declaration contributes at most one install attempt, and a blocking
  verification leaves the system disabled."
    (let ((enabled   (lode-enabled-set configuration))
          (disabled  (lode-disabled-set configuration))
          (seen      nil)
          (installed nil)
          (failures  nil))
      (dolist (declaration (lode-declaration-list))
        (let ((system (lode-declaration-system declaration)))
          (unless (or (member system seen :test #'string=)
                      (member system enabled :test #'string=)
                      (member system disabled :test #'string=))
           (push system seen)
           (handler-case
               (let ((report (lode-declaration-verification-report
                              configuration declaration)))
                 (if (lode-verification-blocking-p report)
                     (push (list system report) failures)
                     (progn
                       (setf enabled
                             (sort (adjoin system enabled :test #'string=) #'string<))
                       (setf (lode-enabled-set configuration) enabled)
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
