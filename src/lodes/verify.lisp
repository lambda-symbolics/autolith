(in-package #:autolith)

;;;; -- Lode Install Verification --

(define-condition lode-verification-error (autolith-error)
  ((system
    :initarg       :system
    :initform      nil
    :reader        lode-verification-error-system
    :type          (option string)
    :documentation "The lode system the failed verification addresses.")
   (stage
    :initarg       :stage
    :reader        lode-verification-error-stage
    :type          (member :manifest :worker :result)
    :documentation "The verification phase that failed.")
   (detail
    :initarg       :detail
    :initform      nil
    :reader        lode-verification-error-detail
    :type          (option string)
    :documentation "Bounded worker diagnostics, when available."))
  (:documentation "One lode could not be verified.")
  (:report
   (lambda (condition stream)
     (format stream "Lode verification ~A failed~@[ for ~S~]: ~A~@[~%Detail: ~A~]"
             (lode-verification-error-stage condition)
             (lode-verification-error-system condition)
             (autolith-error-message condition)
             (lode-verification-error-detail condition)))))

(defclass lode-verification-step ()
  ((name
    :initarg       :name
    :reader        lode-verification-step-name
    :type          keyword
    :documentation "The verified step: :load, :test, or :activation.")
   (status
    :initarg       :status
    :reader        lode-verification-step-status
    :type          (member :ok :failed :skipped)
    :documentation "The step outcome.")
   (report
    :initarg       :report
    :initform      nil
    :reader        lode-verification-step-report
    :type          (option string)
    :documentation "Why the step failed or was skipped."))
  (:documentation "One step of one lode verification."))

(defclass lode-verification-report ()
  ((system
    :initarg       :system
    :reader        lode-verification-report-system
    :type          non-empty-string
    :documentation "The verified lode system name.")
   (steps
    :initarg       :steps
    :initform      nil
    :reader        lode-verification-report-steps
    :type          list
    :documentation "The steps in execution order."))
  (:documentation "The verification outcome of one lode."))

(-> lode-verification-step (lode-verification-report keyword) (option lode-verification-step))
(defun lode-verification-step (report name)
  "Return REPORT's step named NAME, or NIL."
  (find name (lode-verification-report-steps report)
        :test #'eq
        :key  #'lode-verification-step-name))

(-> lode-verification-passed-p (lode-verification-report) boolean)
(defun lode-verification-passed-p (report)
  "Return true when no verification step of REPORT failed."
  (every (lambda (step)
           (not (eq (lode-verification-step-status step) ':failed)))
         (lode-verification-report-steps report)))

(-> lode-verification-blocking-p (lode-verification-report) boolean)
(defun lode-verification-blocking-p (report)
  "Return true when REPORT must block enabling the lode."
  (not (lode-verification-passed-p report)))


;;;; -- Worker Script --

(-> lode-verification--library-root (string string) pathname)
(defun lode-verification--library-root (name system-name)
  "Return the source directory that holds the library NAME."
  (let ((root (handler-case (asdf:system-source-directory name)
                (error () nil))))
    (unless root
      (error 'lode-verification-error
             :stage   ':worker
             :system  system-name
             :message (format nil "The ~A library is unavailable to the verification worker."
                              name)))
    root))

(-> lode-verification--designated-name (t) list)
(defun lode-verification--designated-name (designator)
  "Return the system name DESIGNATOR names, as a fresh list, or NIL."
  (typecase designator
    (string
     (list designator))
    (symbol
     (when (and designator (not (keywordp designator)))
       (list (symbol-name designator))))
    (otherwise
     nil)))

(-> lode-verification--dependency-names (t) list)
(defun lode-verification--dependency-names (entry)
  "Return every system name the ASD dependency ENTRY names, in order."
  (typecase entry
    (cons
     (case (first entry)
       (:feature
          (mapcan #'lode-verification--dependency-names (rest (rest entry))))
       (:version
        (lode-verification--designated-name (second entry)))
       (:require
        nil)
       (otherwise
        (lode-verification--designated-name (first entry)))))
    (otherwise
     (lode-verification--designated-name entry))))

(-> lode-verification--manifest-dependency-names (pathname) list)
(defun lode-verification--manifest-dependency-names (manifest-path)
  "Return the dependencies of every system in MANIFEST-PATH without loading it."
  (let ((*read-eval* nil))
    (with-open-file (stream manifest-path)
      (loop for form = (read stream nil nil)
            while form
            when (and (consp form)
                      (symbolp (first form))
                      (string= (symbol-name (first form)) "DEFSYSTEM"))
              append (loop for key in '(:depends-on :defsystem-depends-on)
                           append (let ((tail (member key (cddr form) :test #'eq)))
                                    (when (rest tail)
                                      (mapcan #'lode-verification--dependency-names
                                              (second tail)))))))))

(-> lode-verification--dependency-roots (pathname) list)
(defun lode-verification--dependency-roots (manifest-path)
  "Return the source directories of the dependencies the runtime resolves."
  (let ((names (lode-verification--manifest-dependency-names manifest-path))
        (roots nil)
        (seen  (make-hash-table :test #'equal)))
    (loop while names
          for name = (pop names)
          do (unless (gethash name seen)
               (setf (gethash name seen) t)
               (let ((system (handler-case (asdf:find-system name nil)
                               (error () nil))))
                 (when system
                   (let ((root (handler-case (asdf:system-source-directory system)
                                 (error () nil))))
                     (when root
                       (pushnew (namestring root) roots :test #'string=)))
                   (dolist (entry (append (asdf:system-depends-on system)
                                         (asdf:system-defsystem-depends-on system)))
                     (dolist (dependency (lode-verification--dependency-names entry))
                         (pushnew dependency names :test #'equal)))))))
    (nreverse roots)))

(-> lode-verification--runner-source-form (list) list)
(defun lode-verification--runner-source-form (roots)
  "Return the worker form that finds systems only below ROOTS."
  `(asdf:initialize-source-registry
     (list :source-registry
           '(:also-exclude ".cache" ".qlot" "vendor" "node_modules")
           ,@(mapcar (lambda (root) `(list :tree ,root)) roots)
           :ignore-inherited-configuration)))

(-> lode-verification--runner-test-op-form () list)
(defun lode-verification--runner-test-op-form ()
  "Return the worker form that recognizes a declared test-op."
  '(defun lode-verification-worker-test-op-p (system)
     "Return true when SYSTEM declares a test-op."
     (some (lambda (entry)
             (and (consp entry)
                  (symbolp (first entry))
                  (string= (symbol-name (first entry)) "TEST-OP")))
           (asdf/component:component-in-order-to system))))

(-> lode-verification--runner-main-form (&rest t) list)
(defun lode-verification--runner-main-form (&rest arguments)
  "Return the worker form that verifies one lode and writes the outcome."
  (destructuring-bind (manifest-path result-path checkout-root fasl-root system-name)
      arguments
    (declare (ignore checkout-root fasl-root))
   `(let ((steps nil))
      (labels ((add (name status &optional report)
                   (push (list :step :name name :status status :report report) steps)))
        (let ((system   nil)
              (loaded-p nil))
          (handler-case
              (progn
                (asdf:load-asd ,manifest-path)
                (setf system (asdf:find-system ,system-name))
                (unless (and system (typep system 'autolith-asdf:system))
; mallet:suppress error-without-custom-condition -- the lode preflight reports a manifest shape error
                  (error "The source does not provide the declared lode system ~S."
                         ,system-name))
                (let ((asdf:*compile-file-failure-behaviour* :error))
                  (asdf:load-system ,system-name))
                (add :load :ok)
                (setf loaded-p t))
            (error (condition)
              (add :load :failed (princ-to-string condition))))
          (if (not loaded-p)
              (progn
                (add :test :skipped "the load failed")
                (add :activation :skipped "the load failed"))
              (progn
                (handler-case
                    (if (lode-verification-worker-test-op-p system)
                        (progn (asdf:test-system ,system-name) (add :test :ok))
                        (add :test :skipped "the system defines no test-op"))
                  (error (condition)
                    (add :test :failed (princ-to-string condition))))
                (handler-case
                    (if (or (autolith-asdf:activation system)
                            (autolith-asdf:capabilities system))
                        (let* ((package  (find-package "AUTOLITH"))
                               (activate (and package (find-symbol "LODE--VERIFY-ACTIVATION" package)))
                               (context  (list :lode-verification t)))
                          (if (and activate (fboundp activate))
                              (funcall activate ,system-name context)
                              (let* ((manager (make-instance 'autolith-manager:manager))
                                     (run     (autolith-manager:activate manager system :context context)))
                                (unless (eq (autolith-manager:run-status run) ':active)
; mallet:suppress error-without-custom-condition -- the worker records a portable failure report
                                  (error "The activation run ended as ~A." (autolith-manager:run-status run)))
                                (autolith-manager:deactivate manager run)))
                          (add :activation :ok))
                        (add :activation :skipped
                             "the lode declares no activation and no capabilities"))
                  (error (condition)
                    (add :activation :failed (princ-to-string condition))))))
          (let ((outcome (list :lode-verification
                               :version 1
                               :system ,system-name
                               :steps  (nreverse steps))))
            (with-open-file (stream ,result-path
                                    :direction         ':output
                                    :if-exists         ':supersede
                                    :if-does-not-exist ':create)
              (with-standard-io-syntax
                (prin1 outcome stream)
                (terpri stream))))
          (sb-ext:exit :code 0))))))

(-> lode-verification--write-runner (&rest t) null)
(defun lode-verification--write-runner (&rest arguments)
  "Write the standalone verification worker script to SCRIPT-PATH."
  (destructuring-bind (script-path manifest-path result-path fasl-root
                         autolith-asdf-root autolith-manager-root checkout-root dependency-roots system-name)
      arguments
   (let ((forms
           (list '(require :asdf)
                  (lode-preflight--runner-output-form fasl-root)
                  (lode-verification--runner-source-form
                     (append (list autolith-asdf-root autolith-manager-root checkout-root) dependency-roots))
                  '(asdf:load-system "autolith-asdf")
                   '(asdf:load-system "autolith-manager")
                 (lode-verification--runner-test-op-form)
                 (lode-verification--runner-main-form
                  manifest-path result-path checkout-root fasl-root system-name))))
     (with-open-file (stream script-path
                             :direction         ':output
                             :if-exists         ':supersede
                             :if-does-not-exist ':create)
       (with-standard-io-syntax
         (let ((*package*      (find-package '#:autolith))
               (*print-pretty* nil))
           (dolist (form forms)
             (prin1 form stream)
             (terpri stream)))))
     nil)))


;;;; -- Report Data --

(-> lode-verification--step-form-p (t) boolean)
(defun lode-verification--step-form-p (form)
  "Return true when FORM is one complete portable verification step."
  (and (consp form)
       (eq (first form) ':step)
       (proper-list-p (rest form))
       (keywordp (getf (rest form) ':name))
       (member (getf (rest form) ':status) '(:ok :failed :skipped))
       (let ((report (getf (rest form) ':report)))
         (or (null report) (stringp report)))))

(-> lode-verification--report-form-p (t) boolean)
(defun lode-verification--report-form-p (form)
  "Return true when FORM is one complete portable verification report."
  (and (consp form)
       (eq (first form) ':lode-verification)
       (proper-list-p (rest form))
       (eql (getf (rest form) ':version) 1)
       (non-empty-string-p (getf (rest form) ':system))
       (let ((steps (getf (rest form) ':steps)))
         (and (proper-list-p steps)
              (every #'lode-verification--step-form-p steps)))))

(-> lode-verification--report-from-form (t string) lode-verification-report)
(defun lode-verification--report-from-form (form system-name)
  "Return the verification report described by FORM."
  (unless (lode-verification--report-form-p form)
    (error 'lode-verification-error
           :stage   ':result
           :system  system-name
           :message "The verification worker returned a malformed report."))
  (unless (string-equal (getf (rest form) ':system) system-name)
    (error 'lode-verification-error
           :stage   ':result
           :system  system-name
           :message (format nil "The verification worker reported the system ~S."
                            (getf (rest form) ':system))))
  (make-instance
   'lode-verification-report
   :system system-name
   :steps  (mapcar (lambda (step)
                     (make-instance 'lode-verification-step
                                    :name   (getf (rest step) ':name)
                                    :status (getf (rest step) ':status)
                                    :report (getf (rest step) ':report)))
                   (getf (rest form) ':steps))))


;;;; -- Verification --

(-> lode-verify (configuration lode-checkout string) lode-verification-report)
(defun lode-verify (configuration checkout system-name)
  "Verify one lode in a disposable worker and return its report."
  (let* ((manifest-path    (lode-preflight--manifest-path checkout system-name))
         (asdf-root        (lode-verification--library-root "autolith-asdf" system-name))
         (manager-root     (lode-verification--library-root "autolith-manager" system-name))
         (checkout-root    (lode-checkout-directory checkout))
         (dependency-roots (lode-verification--dependency-roots manifest-path))
         (verify-root      (merge-pathnames "plugins/verify/"
                                            (config :cache-root configuration))))
    (ensure-directories-exist verify-root)
    (let ((private-directory
            (platform-make-temporary-directory *platform* verify-root
                                               "autolith-lode-verify-")))
      (unwind-protect
           (let* ((script-path (merge-pathnames "verify-runner.lisp" private-directory))
                  (result-path (merge-pathnames "result.sexp" private-directory))
                  (fasl-root   (merge-pathnames "fasl/" private-directory)))
             (ensure-directories-exist fasl-root)
             (lode-verification--write-runner script-path manifest-path result-path fasl-root
                                              asdf-root manager-root checkout-root
                                              dependency-roots system-name)
             (multiple-value-bind (exit-code output error-output status)
                 (lode-preflight--run-worker
                  configuration private-directory script-path
                  :read-roots (append (list asdf-root manager-root checkout-root) dependency-roots))
               (declare (ignore output status))
               (unless (eql exit-code 0)
                 (error 'lode-verification-error
                        :stage   ':worker
                        :system  system-name
                        :message (format nil "The verification worker exited with ~A."
                                         exit-code)
                        :detail  (lode-preflight--output-excerpt error-output)))
               (multiple-value-bind (form complete-p)
                   (if (probe-file result-path)
                       (snapshot-read result-path)
                       (values nil nil))
                 (unless complete-p
                   (error 'lode-verification-error
                          :stage   ':result
                          :system  system-name
                          :message "The verification worker left no complete report."))
                 (lode-verification--report-from-form form system-name))))
        (platform-delete-directory-tree *platform* private-directory
                                        :validate t :if-does-not-exist ':ignore)))))
