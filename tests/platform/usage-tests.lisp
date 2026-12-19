(in-package #:autolith)

;;;; -- Process Usage Observations --

(-> test-platform-usage () null)
(defun test-platform-usage ()
  "Exercise native process observations and unavailable-query contracts."
  (dolist (pid '(0 -1 nil "1"))
    (test-assert (null (platform-process-resident-bytes *platform* pid))
                 "Invalid process IDs are unavailable, never process-group queries"))
  (test-assert (typep (platform-process-resident-bytes *platform* (current-process-id))
                      '(integer 1))
               "The current process has a native resident-byte observation")
  (multiple-value-bind (parents available-p)
      (platform-process-parent-snapshot *platform*)
    (test-assert available-p "Native process-parent enumeration is available")
    (test-assert (assoc (current-process-id) parents)
                 "Native process snapshot includes the current process"))
  nil)


;;;; -- Command Sandboxes --

(-> test-platform-command-sandbox () null)
(defun test-platform-command-sandbox ()
  "Test that broad grants cannot override private scopes or unsupported backends."
  (with-test-configuration (configuration root)
    (let* ((*configuration*        configuration)
           (workspace              (merge-pathnames "project/" root))
           (shared                 (merge-pathnames "shared/" root))
           (private                (merge-pathnames "private/" shared))
           (nested                 (merge-pathnames "nested/" private))
           (*tool-path-blacklist*  (list private))
           (grants                 (list (list :write-roots (list (uiop:native-namestring shared))
                                               :allow-metadata-write '(".git")))))
      (dolist (path (list workspace nested (config :config-root) (config :state-root)))
        (ensure-directories-exist path))
      (test-assert (handler-case
                       (progn
                         (platform-check-command-sandbox grants :backend ':unknown)
                         nil)
                     (platform-capability-unavailable ()
                       t))
                   "An unavailable backend must fail before approval.")
      (when (sandbox-supported-p ':network-isolated)
        (platform-call-with-command-sandbox
         *platform* workspace
         (lambda (policy environment)
           (declare (ignore environment))
           (let ((rules (cl-exec-sandbox:sandbox-policy-filesystem-rules policy))
                 (names (cl-exec-sandbox:sandbox-policy-protected-metadata-names policy)))
             (flet ((access (path)
                      (let ((rule (find path rules :key #'cl-exec-sandbox:filesystem-rule-path
                                                   :test #'equal)))
                        (when rule
                          (cl-exec-sandbox:filesystem-rule-access rule)))))
               (test-assert (and (eq (access shared) ':write)
                                 (eq (access private) ':deny)
                                 (eq (access (config :state-root)) ':deny)
                                 (eq (access (config :config-root)) ':deny))
                            "Mandatory denies apply inside a writable parent.")
               (test-assert (and (not (member ".git" names :test #'string=))
                                 (member ".agents" names :test #'string=))
                            "Metadata exemptions apply to the requested names."))))
         :grants grants)
        (test-assert (handler-case
                         (progn
                           (platform-check-command-sandbox
                            (list (list :read-roots (list (uiop:native-namestring nested)))))
                           nil)
                       (platform-capability-unavailable ()
                         t))
                     "A more specific rule cannot expose a protected subtree."))))
  nil)
