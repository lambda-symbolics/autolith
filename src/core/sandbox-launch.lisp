(in-package #:autolith)

;;;; -- Command Sandboxes --

(defmethod platform-call-with-command-sandbox ((platform platform) workspace function
                                               &key writable-roots read-roots grants backend proxy-port isolated-p)
  "Use explicit POSIX write scopes and private scratch space for owned operations."
  (declare (ignore read-roots))
  (let ((temporary (when writable-roots
                     (platform-make-temporary-directory
                      platform (uiop:temporary-directory) "autolith-command-"))))
    (unwind-protect
         (let* ((policy (platform--command-policy
                         :workspace      workspace
                         :writable-roots writable-roots
                         :temporary      temporary
                         :grants         grants
                         :backend        backend
                         :isolated-p     isolated-p))
                (proxy  (platform-proxy-environment policy proxy-port)))
           (funcall function policy
                    (append proxy
                            (when temporary
                              (loop for name in '("TMPDIR" "TMP" "TEMP")
                                    collect (format nil "~A=~A" name (namestring temporary))))
                            (when proxy
                              (list "LANG=en_US.UTF-8" (format nil "PATH=~A" (or (uiop:getenv "PATH") "/usr/bin:/bin")))))))
      (when temporary
        (platform-delete-directory-tree platform temporary
                                        :validate t :if-does-not-exist ':ignore)))))


;;;; -- Lisp Worker Sandboxes --

(-> platform--worker-environment (list pathname) list)
(defun platform--worker-environment (command temporary)
  "Return the runtime environment for COMMAND with private scratch and ASDF output."
  (let* ((directory (uiop:native-namestring temporary))
         (cache     (uiop:native-namestring (merge-pathnames "cache/" temporary)))
         (source    (uiop:getenvp "AUTOLITH_SBCL_SOURCE_ROOT"))
         (runtime   (supervised-process-command-environment command))
         (nix       (find-if (lambda (entry) (uiop:string-prefix-p "AUTOLITH_NIX_SOURCE_ROOT=" entry))
                             runtime)))
    ;; Source launches on Nix require the packaged source-to-FASL mapping.
    ;; The loader replaces the output for Autolith with AUTOLITH_ASDF_CACHE.
    (append (loop for name in '("HOME" "TMPDIR" "TMP" "TEMP")
                  collect (format nil "~A=~A" name directory))
            (list (format nil "XDG_CACHE_HOME=~A" cache)
                  (format nil "AUTOLITH_ASDF_CACHE=~A" cache))
            (unless nix
              (list (format nil "ASDF_OUTPUT_TRANSLATIONS=/:~A" cache)))
            (when source
              (list (format nil "AUTOLITH_SBCL_SOURCE_ROOT=~A" source)))
            (loop for entry in runtime
                  for name = (subseq entry 0 (position #\= entry))
                  unless (or (member name '("TMPDIR" "TMP" "TEMP" "AUTOLITH_ASDF_CACHE") :test #'equal)
                             (and (not nix) (equal name "ASDF_OUTPUT_TRANSLATIONS")))
                    collect entry))))

(-> platform-worker-plan
    (&key (:configuration configuration) (:command list) (:writable-roots list) (:grants list)
          (:backend t) (:temporary pathname) (:image-root (option pathname)) (:proxy-port (option integer)))
    cl-exec-sandbox:sandbox-plan)
(defun platform-worker-plan (&key configuration command writable-roots grants backend temporary image-root proxy-port)
  "Build a filtered worker plan for COMMAND. The caller owns TEMPORARY and the returned plan."
  (unless (platform-supports-p *platform* ':worker-sandbox)
    (error 'platform-capability-unavailable
           :capability ':worker-sandbox
           :message    "The worker launcher cannot hold the AppContainer ACL lock until process exit."))
  (let* ((*configuration* configuration)
         (workspace       (config :working-directory configuration))
         (scratch         (platform-truename *platform* temporary))
         (policy          (platform--command-policy
                           :workspace                 workspace
                           :additional-writable-roots writable-roots
                           :temporary                 scratch
                           :grants                    grants
                           :backend                   backend))
         (proxy           (platform-proxy-environment policy proxy-port)))
    ;; POSIX policies already include host reads for SBCL, ASDF, and the Nix store.
    ;; Never add a narrower runtime allow under a mandatory deny.
    (when image-root
      (platform--check-sandbox-path image-root (platform-command-sandbox-deny-roots *platform*)))
    (cl-exec-sandbox:sandbox-build-plan
     (first command) (rest command)
     :working-directory   workspace
     :policy              policy
     :environment         (append proxy (platform--worker-environment command scratch))
     ;; The outer helper sets CL_EXEC_SANDBOX_PROXY_ROUTES after env -i.
     ;; A second --clearenv inside Bubblewrap would erase the routing table.
     :clear-environment-p (null proxy))))

(-> platform-worker-plan-command (cl-exec-sandbox:sandbox-plan) list)
(defun platform-worker-plan-command (plan)
  "Return launch arguments for PLAN, including the private environment on Seatbelt."
  ;; Bubblewrap already encodes --clearenv and --setenv in its arguments.
  (let ((environment (cl-exec-sandbox:sandbox-plan-environment plan)))
    (append (when environment
              (list* "/usr/bin/env" "-i" environment))
            (list (uiop:native-namestring (cl-exec-sandbox:sandbox-plan-program plan)))
            (cl-exec-sandbox:sandbox-plan-arguments plan))))


;;;; -- Broker Guest Launch --

(-> platform-guest-plan
    (&key (:configuration configuration) (:command list) (:scratch pathname) (:fd integer)
          (:read-roots list))
    cl-exec-sandbox:sandbox-plan)
(defun platform-guest-plan (&key configuration command scratch fd read-roots)
  "Build a network-isolated plan for COMMAND with only private SCRATCH writable."
  (unless (platform-supports-p *platform* ':fd-passing)
    (platform--fd-unavailable))
  (let* ((*configuration* configuration)
         (workspace       (config :working-directory configuration))
         (private         (platform-truename *platform* scratch))
         (policy          (platform--command-policy :workspace private :temporary private
                                                    :read-roots read-roots :isolated-p t))
         (environment     (list "LANG=en_US.UTF-8" "PATH=/usr/bin:/bin"
                                (format nil "HOME=~A" (uiop:native-namestring private))
                                (format nil "TMPDIR=~A" (uiop:native-namestring private))
                                (format nil "AUTOLITH_BROKER_FD=~D" fd))))
    (when (or (pathname-within-p workspace private) (pathname-within-p private workspace))
      (error 'platform-error :operation ':guest
             :message "Choose a private guest directory outside the workspace."))
    (cl-exec-sandbox:sandbox-build-plan
     (first command) (rest command)
     :working-directory   workspace
     :policy              policy
     :environment         environment
     :clear-environment-p t)))
