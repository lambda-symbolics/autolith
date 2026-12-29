(in-package #:autolith)

;;;; -- Sandbox Policy --

(-> platform-command-sandbox-deny-roots (platform) list)
(defun platform-command-sandbox-deny-roots (platform)
  "Return canonical blacklist and private directory roots for PLATFORM."
  (remove-duplicates
   (mapcar #'canonical-pathname
           (append (tool-path-blacklist--roots)
                   (list (platform-application-root platform ':config)
                         (platform-application-root platform ':state))
                   (when *configuration*
                     (list (config :config-root) (config :state-root)))
                  (when *configuration*
                    (loop for key in '(:codex-auth-path :grok-bootstrap-auth-path)
                          for file = (config key)
                          when (and file (probe-file file)) collect file))
                  (loop for name in '(".ssh/" ".aws/" ".gnupg/" ".codex/" ".grok/")
                         for path = (merge-pathnames name (user-homedir-pathname))
                         when (uiop:directory-exists-p path)
                           collect path)))
   :test #'equal))

(-> platform--sandbox-network (list) keyword)
(defun platform--sandbox-network (grants)
  "Return the network permission of GRANTS and the configured baseline."
  (let ((network (if *configuration* (config :sandbox-default-network) ':isolated)))
    (dolist (grant grants)
      (let ((domains (getf grant :network-domains)))
        (unless (and (proper-list-p domains) (every #'sandbox-domain-pattern-p domains))
          (error 'platform-capability-unavailable :capability ':command-sandbox
                                                  :message "Use valid domain names or wildcard subdomains."))
        (when (and *configuration* (getf grant :unrestricted-p) (not (config :sandbox-allow-unrestricted-p)))
          (error 'platform-capability-unavailable :capability ':command-sandbox
                                                  :message "Unrestricted sandbox grants are disabled."))
        (cond
          ((or (getf grant :unrestricted-p) (eq (getf grant :network) ':enabled))
           (when (and *configuration* (not (config :sandbox-allow-full-network-p)))
             (error 'platform-capability-unavailable :capability ':command-sandbox
                                                     :message "Full network grants are disabled. Request domains instead."))
           (setf network ':enabled))
          ((and (not (eq network ':enabled)) (or domains (eq (getf grant :network) ':proxy-only)))
           (setf network ':proxy-only)))))
    (when (and (eq network ':proxy-only) (not (sandbox-supported-p ':network-proxy-only)))
      (error 'platform-capability-unavailable :capability ':command-sandbox
                                              :message "Proxy-only networking requires macOS Seatbelt or Linux with Bubblewrap and the cl-exec-sandbox helper."))
    network))

(-> platform-session-grants (list) list)
(defun platform-session-grants (grants)
  "Snapshot launch permissions. Domain lists belong to the live proxy, not the process."
  (let ((network (platform--sandbox-network grants)))
    (append (loop for grant in grants
                  if (not (getf grant :network-domains))
                    collect grant
                  else when (or (getf grant :read-roots) (getf grant :write-roots)
                                (getf grant :allow-metadata-write))
                         collect (list :read-roots (getf grant :read-roots)
                                       :write-roots (getf grant :write-roots)
                                       :allow-metadata-write (getf grant :allow-metadata-write)))
            (when (eq network ':proxy-only)
              (list '(:network :proxy-only))))))

(-> platform-proxy-environment (cl-exec-sandbox:sandbox-policy (option integer)) list)
(defun platform-proxy-environment (policy port)
  "Return broker proxy bindings for POLICY. Require a live PORT for proxy-only plans."
  (when (eq (cl-exec-sandbox:sandbox-policy-network policy) ':proxy-only)
    (unless (typep port '(integer 1 65535))
      (error 'platform-capability-unavailable :capability ':command-sandbox
                                              :message "Proxy-only networking requires a channel broker."))
    (loop for name in '("HTTP_PROXY" "HTTPS_PROXY" "ALL_PROXY" "http_proxy" "https_proxy" "all_proxy")
          collect (format nil "~A=http://127.0.0.1:~D" name port))))

(-> platform--check-sandbox-path (pathname list) pathname)
(defun platform--check-sandbox-path (path denied)
  "Reject paths below DENIED because filtered backends apply narrower rules last."
  (let ((canonical (canonical-pathname path)))
    (when (some (lambda (root) (pathname-within-p canonical root)) denied)
      (error 'platform-capability-unavailable
             :capability ':command-sandbox
             :message    (format nil "Choose a path outside the protected directory: ~A." path)))
    canonical))

(-> platform--sandbox-grant-paths (list keyword list &key (:approved-grants list)) list)
(defun platform--sandbox-grant-paths (grants key denied &key approved-grants)
  "Require new paths in GRANTS and omit missing paths only from APPROVED-GRANTS."
  (remove-duplicates
   (loop for group in (list grants approved-grants)
         for approved-p in '(nil t)
         append (loop for name in (loop for grant in group append (getf grant key))
                      for path = (uiop:parse-native-namestring name)
                      for canonical = (platform--check-sandbox-path path denied)
                      for exists-p = (probe-file path)
                      unless (and (uiop:absolute-pathname-p path) (or exists-p approved-p))
                        do (error 'platform-capability-unavailable
                                  :capability ':command-sandbox
                                  :message    (format nil "Request an existing absolute path instead of ~A." name))
                      when (and exists-p (not (uiop:pathname-equal path canonical)))
                        do (error 'platform-capability-unavailable
                                  :capability ':command-sandbox
                                  :message    (format nil "The grant target changed. Request its canonical path: ~A." canonical))
                      when exists-p collect canonical))
   :test #'equal))

(-> platform-check-command-sandbox
    (list &key (:backend t) (:isolated-p boolean) (:approved-grants list)) list)
(defun platform-check-command-sandbox (requests &key backend isolated-p approved-grants)
  "Check new REQUESTS against APPROVED-GRANTS and return the effective sandbox scopes."
  (let* ((grants     (append requests approved-grants))
         (network    (if isolated-p ':isolated (platform--sandbox-network grants)))
         (capability (cl-exec-sandbox:sandbox-filtered-capability :network network))
         (host       (cl-exec-sandbox:sandbox-capability-backend capability))
         (reason     (cl-exec-sandbox:sandbox-capability-reason capability)))
    (unless (and (cl-exec-sandbox:sandbox-capability-available-p capability)
                 (or (null backend) (eq backend host)))
      (error 'platform-capability-unavailable
             :capability ':command-sandbox
             :message    (format nil "Cannot use ~S with ~S networking (host ~S, ~S). ~A"
                                 (or backend host) network host reason
                                 (if (eq reason ':unsupported-network)
                                     "Request isolated networking without unrestricted access."
                                     "Check the host sandbox installation and backend selection."))))
    (let* ((denied       (platform-command-sandbox-deny-roots *platform*))
           (reads        (platform--sandbox-grant-paths requests ':read-roots denied :approved-grants approved-grants))
           (writes       (platform--sandbox-grant-paths requests ':write-roots denied :approved-grants approved-grants))
           (unrestricted (some (lambda (grant) (getf grant ':unrestricted-p)) grants))
           (metadata     (unless unrestricted
                           (set-difference '(".git" ".agents" ".codex")
                                           (loop for grant in grants
                                                 append (getf grant ':allow-metadata-write))
                                           :test #'string=))))
      (dolist (path writes)
        (when (intersection metadata (append (pathname-directory path) (list (file-namestring path)))
                            :test #'string-equal)
          (error 'platform-capability-unavailable
                 :capability ':command-sandbox
                 :message    "Request metadata access before writing protected metadata.")))
      (when (eq host ':appcontainer)
        (dolist (path (append denied reads writes))
          (when (or (not (pathname-device path))
                    (and (uiop:directory-pathname-p path) (equal (pathname-directory path) '(:absolute))))
            (error 'platform-capability-unavailable
                   :capability ':command-sandbox
                   :message    "Request a local path below a drive root for AppContainer."))
          (unless (probe-file path)
            (error 'platform-capability-unavailable
                   :capability ':command-sandbox
                   :message    (format nil "Create ~A before requesting an AppContainer deny rule." path)))))
      (list :denied denied :reads reads :writes writes :network network
            :unrestricted-p unrestricted :metadata metadata))))

(-> platform--command-policy
    (&key (:workspace pathname) (:writable-roots list) (:additional-writable-roots list)
          (:temporary (option pathname)) (:isolated-p boolean)
          (:read-roots list) (:grants list) (:backend t) (:appcontainer-p boolean))
    cl-exec-sandbox:sandbox-policy)
(defun platform--command-policy (&key workspace writable-roots additional-writable-roots
                                      temporary read-roots grants backend appcontainer-p isolated-p)
  "Compile baseline scopes, GRANTS and mandatory denies into one filtered policy."
  (let* ((scopes       (platform-check-command-sandbox nil :approved-grants grants
                                                          :backend backend :isolated-p isolated-p))
         (denied       (getf scopes ':denied))
         (unrestricted (getf scopes ':unrestricted-p))
         (metadata     (getf scopes ':metadata))
         (roots        (remove-duplicates
                        (loop for path in (append (or writable-roots (list workspace))
                                                  additional-writable-roots
                                                  (when temporary (list temporary)))
                              collect (platform--check-sandbox-path path denied))
                        :test #'equal))
         (scratch      (unless (or temporary appcontainer-p)
                         (remove-duplicates
                          (loop for path in (list #P"/tmp/" (uiop:temporary-directory))
                                collect (platform--check-sandbox-path path denied))
                          :test #'equal)))
         (writes       (append roots scratch (getf scopes ':writes)))
         (rules        (list (cl-exec-sandbox:make-filesystem-rule
                              :kind ':special :path ':workspace-roots :access ':write))))
    (flet ((add-path (path access)
             (push (cl-exec-sandbox:make-filesystem-rule :kind ':path :path path :access access)
                   rules)))
      (unless appcontainer-p
        (push (cl-exec-sandbox:make-filesystem-rule
               :kind ':special :path ':root :access (if unrestricted ':write ':read)) rules)
        (dolist (path scratch)
          (add-path path ':write)))
      (dolist (path read-roots)
        (add-path (platform--check-sandbox-path path denied) ':read))
      (unless unrestricted
        (dolist (path (getf scopes ':writes))
          (add-path path ':write))
        ;; A nested read rule revokes writes on both Seatbelt and bubblewrap.
        (dolist (path (getf scopes ':reads))
          (unless (some (lambda (root) (or (equal root path)
                                           (and (uiop:directory-pathname-p root)
                                                (uiop:subpathp path root))))
                        writes)
            (add-path path ':read))))
      (dolist (path denied)
        (add-path path ':deny)))
    (cl-exec-sandbox:make-sandbox-policy
     :workspace-roots          roots
     :filesystem-rules         (nreverse rules)
     :protected-metadata-names (if writable-roots (remove ".git" metadata :test #'string=) metadata)
     :network                  (getf scopes ':network)
     :mount-proc-p             (not appcontainer-p)
     :isolate-processes-p      (not appcontainer-p))))
