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

Return the active runs and the failures. A failed run or a failed config hook
does not stop the remaining activations."
  (let ((runs     nil)
        (failures nil))
    (dolist (system (lode-boot-order (lode-enabled-set configuration)))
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
          (push (list system condition) failures))))
    (values (nreverse runs) (nreverse failures))))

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
