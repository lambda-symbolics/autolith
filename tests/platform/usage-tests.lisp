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
      (if (not (sandbox-supported-p ':network-isolated))
          (test-withheld ':network-isolated "Inspect filesystem rules in an isolated sandbox.")
          (progn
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
                         "A more specific rule cannot expose a protected subtree.")))))
  nil)

(-> test-platform-network-policy () null)
(defun test-platform-network-policy ()
  "Test that network defaults and grants require the corresponding backend support."
  (with-test-configuration (base root)
    (let ((domains '((:network-domains ("example.org") :scope :session))))
      (flet ((refused-p (grants)
               (handler-case (progn (platform-check-command-sandbox grants) nil)
                 (platform-capability-unavailable ()
                   t))))
        (let ((*configuration* (configuration-copy base :sandbox-allow-full-network-p nil
                                                       :sandbox-allow-unrestricted-p nil)))
          (test-assert (refused-p '((:network :enabled))) "Full network grants require permission.")
          (test-assert (refused-p '((:unrestricted-p t))) "Unrestricted grants require permission."))
        (let ((policy (cl-exec-sandbox:make-sandbox-policy :network ':proxy-only)))
          (test-assert (handler-case (progn (platform-proxy-environment policy nil) nil)
                         (platform-capability-unavailable ()
                           t))
                       "Proxy-only launches require a broker port."))
        (let ((*configuration* (configuration-copy base :sandbox-default-network ':proxy-only)))
          (if (sandbox-supported-p ':network-proxy-only)
              (progn
                (test-assert (equal (platform-session-grants nil) (platform-session-grants domains))
                             "New domains on a proxy do not change launch permissions.")
                (platform-call-with-command-sandbox
                 *platform* root
                 (lambda (policy environment)
                   (test-assert
                    (and (eq (cl-exec-sandbox:sandbox-policy-network policy) ':proxy-only)
                         (loop for name in '("HTTP_PROXY" "HTTPS_PROXY" "ALL_PROXY" "http_proxy" "https_proxy" "all_proxy")
                               always (member (format nil "~A=http://127.0.0.1:8123" name) environment :test #'equal)))
                    "The command gets only the designated proxy routes."))
                 :proxy-port 8123))
              (test-assert (refused-p nil) "The default proxy cannot fall back to another network mode.")))
        (let ((*configuration* base))
          (test-assert (refused-p '((:network-domains ("*")))) "The sandbox rejects a bare wildcard.")
          (if (sandbox-supported-p ':network-proxy-only)
              (test-assert (eq (getf (platform-check-command-sandbox domains) :network) ':proxy-only)
                           "A domain grant upgrades isolation to proxy-only access.")
              (test-assert (refused-p domains) "Domain grants require managed proxy support.")))
        (if (sandbox-supported-p ':network-enabled)
            (let ((*configuration* (configuration-copy base :sandbox-default-network ':enabled)))
              (test-assert (eq (getf (platform-check-command-sandbox nil) :network) ':enabled)
                           "The configured network applies without grants."))
            (test-withheld ':network-enabled "Apply the enabled network baseline.")))))
  nil)
