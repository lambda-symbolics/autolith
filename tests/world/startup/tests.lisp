(in-package #:autolith)

;;;; -- Detached World Startup Tests --

(-> test-world-startup-site-arguments () null)
(defun test-world-startup-site-arguments ()
  "Test that the launch arguments include the configured site root."
  (let* ((site-container
           (uiop:ensure-directory-pathname
            (merge-pathnames
             (format nil "autolith-handoff-site-tests-~A/" (make-identifier))
             (uiop:temporary-directory))))
         (site-root     (merge-pathnames "site/" site-container))
         (configuration nil)
         (root          nil))
    (unwind-protect
         (progn
           (ensure-directories-exist site-root)
           (setf configuration
                 (test-configuration
                  :site-config-root
                  (uiop:ensure-directory-pathname
                    (platform-truename *platform* site-root)))
                 root (test-configuration-root configuration))
           (let ((handoff-pathname (merge-pathnames "handoff.sexp" root)))
             (dolist (enabled-p '(nil t))
               (let ((arguments
                       (world-startup--arguments
                        configuration handoff-pathname
                        :permission-mode ':auto
                        :immutable-p     enabled-p
                        :pristine-p      enabled-p)))
                 (test-assert
                  (equal arguments
                         (append
                          (platform-session-launch-command *platform* (config :source-root configuration))
                          (list "--permissions" "auto")
                          (when enabled-p
                            (list "--immutable" "--pristine"))
                          (list "--site-config-root"
                                (namestring
                                   (config :site-config-root configuration))
                                "--world-startup"
                                (namestring handoff-pathname))))
                  "The detached launch arguments include the site root and launch modes.")))))
      (when root
        (platform-delete-directory-tree *platform* root
                                        :validate          t
                                        :if-does-not-exist ':ignore))
      (platform-delete-directory-tree *platform* site-container
                                      :validate          t
                                      :if-does-not-exist ':ignore)))
  nil)

(-> test-world-startup-spawn () null)
(defun test-world-startup-spawn ()
  "Release the launched process only after the caller accepts readiness."
  (with-test-configuration (configuration)
    (configuration-ensure-directories configuration)
    (let* ((process  (make-symbol "TEST-WORLD-STARTUP-PROCESS"))
           (pathname nil)
           (locator  nil)
           (events   nil)
           (*world-startup-launch-function*
             (lambda (launch-configuration &key handoff-pathname &allow-other-keys)
               (declare (ignore launch-configuration))
               (setf pathname handoff-pathname)
               (push ':launch events)
               process))
           (*world-startup-wait-function*
             (lambda (wait-configuration launch-id old-pid &key alive-p)
               (declare (ignore alive-p))
               (let ((ticket (rest (world-startup-selection wait-configuration (namestring pathname)))))
                 (test-assert (and (equal (getf ticket :launch-id) launch-id)
                                   (= (getf ticket :old-pid) old-pid (current-process-id)))
                              "Readiness requires the launch ID and process of the owned launch."))
               (push ':wait events)
               (setf locator (list :host "127.0.0.1" :port 12345 :launch-id launch-id :server-id "world"))))
           (*world-startup-stop-function*
             (lambda (stopped-process ticket-pathname)
               (push (list ':stop stopped-process ticket-pathname) events))))
      (test-call-with-function-replacements
       (list (list 'platform-release-process
                   (lambda (platform released-process)
                     (declare (ignore platform))
                     (push (list ':release released-process) events))))
       (lambda ()
         (let ((result (world-startup-spawn-fresh
                        configuration :ready-function (lambda (ready)
                                                        (push (list ':ready ready) events)))))
           (test-assert (and (equal result locator)
                             (equal (reverse events)
                                    (list ':launch ':wait (list ':ready locator) (list ':release process))))
                        "The caller receives the locator before the process is released."))
         (setf events nil)
         (block abandon
           (world-startup-spawn-fresh
            configuration :ready-function (lambda (ready)
                                            (push (list ':ready ready) events)
                                            (return-from abandon nil))))
         (test-assert (and (equal (reverse events)
                                  (list ':launch ':wait (list ':ready locator) (list ':stop process pathname)))
                           (not (probe-file pathname)))
                      "Abandoning startup stops the owned process and removes its ticket.")))))
  nil)

(-> test-world-startup-readiness () null)
(defun test-world-startup-readiness ()
  "Test that only the live replacement for the owned launch satisfies readiness."
  (with-test-configuration (configuration)
    (configuration-ensure-directories configuration)
    (let ((locator '(:host "127.0.0.1" :port 12345 :launch-id "fixture-launch" :server-id "world")))
      (world-startup-publish-endpoint configuration locator)
      (dolist (case '(("fixture-launch" 10 t (:pid 20) t)
                      ("fixture-launch" 20 t (:pid 20) nil)
                      ("fixture-launch" 10 t (:pid 20 :stopping-p t) nil)
                      ("fixture-launch" 10 t nil nil)
                      ("fixture-launch" 10 nil (:pid 20) nil)
                      ("other-launch" 10 t (:pid 20) nil)))
        (destructuring-bind (launch-id old-pid running-p status accepted-p) case
          (test-call-with-function-replacements
           (list (list 'world-server-running-p (constantly running-p))
                 (list 'world-startup--locator-status
                       (lambda (published)
                         (test-assert (equal published locator) "Probe the published locator.")
                         status)))
           (lambda ()
             (test-assert (equal (world-startup--wait-for-fresh configuration launch-id old-pid)
                                 (and accepted-p locator))
                          "Readiness requires a live replacement with the owned launch ID.")))))))
  nil)

(-> test-world-startup-process-ownership () null)
(defun test-world-startup-process-ownership ()
  "Test that startup checks the supervisor, launcher and replacement for liveness."
  (dolist (case '((t nil nil nil t)
                  (nil 11 nil (11) t)
                  (nil nil 22 (22) t)
                  (nil 11 nil (-11) t)
                  (nil nil 22 (-22) t)
                  (nil nil nil nil nil)))
      (destructuring-bind (root-alive-p launcher-pid replacement-pid live-pids expected) case
        (test-call-with-function-replacements
         (list (list 'world-startup--process-object-alive-p
                     (lambda (process) (declare (ignore process)) root-alive-p))
               (list 'image-daemon:handoff-ticket-launcher-pid
                     (lambda (pathname) (declare (ignore pathname)) launcher-pid))
               (list 'image-daemon:handoff-ticket-replacement-pid
                     (lambda (pathname &key validate)
                       (declare (ignore pathname validate)) replacement-pid))
               (list 'world-startup--pid-alive-p
                     (lambda (pid) (not (null (member pid live-pids))))))
         (lambda ()
           (test-assert (eq (world-startup--replacement-alive-p ':process #P"handoff") expected)
                        "Launch ownership includes the process, launcher and replacement groups.")))))
  nil)
