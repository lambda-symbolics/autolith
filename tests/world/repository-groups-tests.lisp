(in-package #:autolith)

;;;; -- Local Repository Group Tests --

(-> world-repository-tests--git (pathname list) string)
(defun world-repository-tests--git (directory arguments)
  "Run a bounded Git fixture command in the disposable test root."
  (let ((result
          (run-sandboxed
           "git" (append '("--no-pager" "--no-optional-locks"
                           "-c" "core.hooksPath=" "-c" "core.fsmonitor=false"
                           "-c" "commit.gpgsign=false" "-c" "user.name=Fixture"
                           "-c" "user.email=fixture@example.invalid")
                         arguments)
           :policy (external-sandbox-policy) :working-directory directory
             :environment (git-process-environment) :clear-environment-p t
           :timeout 10 :output-limit 65536 :error-output-limit 4096)))
    (test-assert (eql 0 (sandbox-result-exit-code result))
                 (format nil "Git fixture ~S: ~A" arguments (cl-exec-sandbox:sandbox-result-error-output result)))
    (sandbox-result-output result)))

(-> world-repository-tests--channel (string pathname &key (:parent (option string))) channel)
(defun world-repository-tests--channel (identifier directory &key parent)
  "Return a channel executing in DIRECTORY, optionally under PARENT."
  (make-instance 'channel :identifier identifier :owner "user"
                         :workspace (world-workspace-name directory)
                         :parent parent :created-at 1 :updated-at 1))

(-> world-repository-tests--initialize (pathname) pathname)
(defun world-repository-tests--initialize (directory)
  "Create one committed repository owned exclusively by the test fixture."
  (ensure-directories-exist directory)
  (world-repository-tests--git directory '("init" "-q"))
  (world-repository-tests--git directory '("commit" "--allow-empty" "-qm" "fixture"))
  directory)

(-> test-world-repository-groups () null)
(defun test-world-repository-groups ()
  "Exercise real main/linked grouping, gather batching, and host attribution policy."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let* ((main   (world-repository-tests--initialize (merge-pathnames "main/" root)))
           (linked (merge-pathnames "linked/" root)))
      (world-repository-tests--git main (list "worktree" "add" "-qb" "linked" (namestring linked)))
      (let* ((channels (list (world-repository-tests--channel "child" linked :parent "main")
                             (world-repository-tests--channel "main" main)))
             (groups   (world-repository-groups channels "child")))
        (test-assert (= 1 (length groups)) "Main and linked workspaces form one local repository group.")
        (test-assert (equal '("child" "main")
                            (mapcar #'channel-identifier (world-repository-group-channels (first groups))))
                     "Grouping preserves supplied member order.")
        (test-assert (string= (world-workspace-name main)
                              (world-repository-group-directory (first groups)))
                     "The originating main folder supplies the heading."))
      (let* ((other         (merge-pathnames "other/" root))
             (child         (world-repository-tests--channel "linked" linked))
             (outside       (world-repository-tests--channel "outside" other))
             (primary       (world-repository-tests--channel "primary" main))
             (third         (world-repository-tests--channel "third" (merge-pathnames "third/" root)))
             (outside-next  (world-repository-tests--channel "outside-next" other))
             (channels      (list child outside primary third outside-next))
             (outside-group (list outside outside-next)))
        (let ((expected (list (list child primary) outside-group (list third))))
          (test-assert (equal expected
                              (mapcar #'world-repository-group-channels (world-repository-groups channels "absent")))
                       "Without a current channel, groups and members follow their first appearance.")
          (test-assert (equal (cons outside-group (remove outside-group expected))
                              (mapcar #'world-repository-group-channels
                                      (world-repository-groups channels "outside-next")))
                       "A later member promotes its group without reordering other groups or members.")))
      (let ((describe-function (symbol-function 'world-repository--describe))
            (git-output        (symbol-function 'world-repository--git-output))
            (descriptions      (make-hash-table :test #'equal))
            (main-entries      0))
        (test-call-with-function-replacements
         (list (list 'world-repository--describe
                     (lambda (directory)
                       (incf (gethash directory descriptions 0))
                       (funcall describe-function directory)))
               (list 'world-repository--git-output
                     (lambda (directory arguments)
                       (when (equal arguments '("worktree" "list" "--porcelain" "-z"))
                         (incf main-entries))
                       (funcall git-output directory arguments))))
         (lambda ()
           (let ((groups (world-repository-groups
                          (loop for id in '("one" "two" "three")
                                collect (world-repository-tests--channel id linked)) "one")))
             (test-assert (= 1 (length groups)) "linked-only channels recover the main folder from Git")
             (test-assert (= 1 main-entries) "one common identity requires one worktree-list query")
             (test-assert (loop for count being the hash-values of descriptions always (= 1 count))
                          "each workspace, including the discovered origin, is resolved once per gather")))))
      (let* ((primary (world-repository-tests--channel "separate-main" (merge-pathnames "separate/" root)))
             (child   (world-repository-tests--channel "separate-child" (merge-pathnames "separate-linked/" root)))
             (common  (world-workspace-name (merge-pathnames "arbitrary-admin/" root)))
             (private (world-workspace-name (merge-pathnames "worktrees/linked/" (pathname common)))))
        (test-call-with-function-replacements
         (list (list 'world-repository--describe
                     (lambda (directory)
                       (if (equal directory (channel-workspace primary))
                           (list :common common :private common :root directory)
                           (list :common common :private private :root directory))))
               (list 'world-repository--git-output (constantly nil)))
         (lambda ()
           (let ((unresolved (first (world-repository-groups (list child) "separate-child")))
                 (observed   (world-repository-groups (list child primary) "separate-child")))
             (test-assert (string= (channel-workspace child) (world-repository-group-key unresolved))
                          "An unresolved origin falls back to the exact workspace.")
             (test-assert (and (= 1 (length observed))
                               (string= (channel-workspace primary)
                                        (world-repository-group-directory (first observed))))
                          "An observed main checkout supplies the separate-dir group's heading.")))))))
  nil)

(-> test-world-catalogue-repository-refresh () null)
(defun test-world-catalogue-repository-refresh ()
  "Test that a catalogue page does not wait for the Git observation of the workspaces.
Test that the observation invalidates the catalogue if it changes the groups."
  (with-test-configuration (configuration root)
    (let* ((main      (world-workspace-name (ensure-directories-exist (merge-pathnames "main/" root))))
           (linked    (world-workspace-name (ensure-directories-exist (merge-pathnames "linked/" root))))
           (common    (world-workspace-name (merge-pathnames "main/.git/" root)))
           (private   (world-workspace-name (merge-pathnames "main/.git/worktrees/linked/" root)))
           (reader    (current-thread))
           (waited-p  nil)
           (gate      (sb-thread:make-semaphore))
           (catalogue (world-catalogue-create configuration))
           (listener  (world-change-listen configuration
                                           (lambda (domains) (world-catalogue-invalidate catalogue domains)))))
      (world-channel-register configuration "bmain" :workspace main)
      (world-channel-register configuration "blinked" :workspace linked)
      (flet ((group-count ()
               (count ':workspace (getf (world-catalogue-page catalogue) :records)
                      :key (lambda (record) (getf record :kind)))))
        (unwind-protect
             (test-call-with-function-replacements
              (list (list 'world-repository--git-output (constantly nil))
                    (list 'world-repository--describe
                          (lambda (directory)
                            (if (eq (current-thread) reader)
                                (setf waited-p t)
                                (sb-thread:wait-on-semaphore gate))
                            (list :common common :private (if (equal directory main) common private)
                                  :root directory))))
              (lambda ()
                (let ((revision (world-catalogue-revision catalogue)))
                  (test-assert (and (= 2 (group-count)) (not waited-p))
                               "A page groups unobserved workspaces separately and does not wait for Git.")
                  (sb-thread:signal-semaphore gate 2)
                  (test-assert (task-tests--wait-until (lambda () (> (world-catalogue-revision catalogue) revision)) 10)
                               "An observation that changes the groups invalidates the catalogue."))
                (test-assert (= 1 (group-count)) "The next page groups both workspaces under the observed repository.")))
          (world-change-unlisten listener)))))
  nil)

(-> test-world-repository-group-refresh () null)
(defun test-world-repository-group-refresh ()
  "Recheck missing, invalid and changed Git metadata without sticky discovery state."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let* ((main    (merge-pathnames "main/" root))
           (nested  (merge-pathnames "nested/" main))
           (missing (merge-pathnames "missing/" root)))
      (ensure-directories-exist nested)
      (let ((channels (list (world-repository-tests--channel "main" main)
                            (world-repository-tests--channel "nested" nested))))
        (test-assert (= 2 (length (world-repository-groups channels "main")))
                     "non-repositories retain exact workspace groups")
        (world-repository-tests--initialize main)
        (test-assert (= 1 (length (world-repository-groups channels "main")))
                     "the next gather sees a repository created after a negative lookup")
        (with-test-environment (("GIT_DIR" (namestring missing))
                                ("GIT_WORK_TREE" (namestring missing)))
          (test-assert (= 1 (length (world-repository-groups channels "main")))
                       "process-local metadata queries ignore inherited Git selectors")
          (test-assert (string= (uiop:getenv "GIT_DIR") (namestring missing))
                       "discovery never changes the host process environment"))
        (platform-delete-directory-tree *platform* (merge-pathnames ".git/" main) :validate t)
        (test-assert (= 2 (length (world-repository-groups channels "main")))
                     "positive repository identity is rechecked after metadata disappears")
        (with-open-file (stream (merge-pathnames ".git" main) :direction ':output
                                :if-does-not-exist                       ':create)
          (write-line "gitdir: no-such-administration" stream))
        (test-assert (= 2 (length (world-repository-groups channels "main")))
                     "invalid pointers fall back independently for each exact workspace")
        (test-assert (equal (world-workspace-name missing)
                            (world-repository-group-key
                             (first (world-repository-groups
                                     (list (world-repository-tests--channel "missing" missing)) "missing"))))
                     "a channel whose directory disappeared retains its workspace group")
        (test-call-with-function-replacements
         (list (list 'world-repository--git-output
                     (lambda (directory arguments)
                       (declare (ignore directory arguments))
                       nil)))
         (lambda ()
           (test-assert (= 2 (length (world-repository-groups channels "main")))
                        "unavailable metadata does not prevent other groups from rendering"))))))
  (with-test-configuration (configuration root)
    (let* ((main   (world-repository-tests--initialize (merge-pathnames "durable-main/" root)))
           (linked (merge-pathnames "durable-worktree/workspace/" root))
           (other  (world-repository-tests--initialize (merge-pathnames "other-repository/" root))))
      (world-repository-tests--git main (list "worktree" "add" "-qb" "durable" (namestring linked)))
      (let ((home (world-channel-register configuration "durable-root" :workspace (namestring main))))
        (let* ((child  (world-channel-register configuration "durable-child"
                                                           :parent    (channel-identifier home)
                                                           :workspace (namestring linked)))
               (key    (channel-repository-key child))
               (origin (channel-repository-directory child)))
          (test-assert (and key (equal origin (world-workspace-name main)))
                       "A channel captures the originating repository when created in a linked worktree.")
          (world-repository-tests--git main (list "worktree" "remove" "--force" (namestring linked)))
          (platform-delete-directory-tree *platform* main :validate t)
          (let* ((loaded (world-channel-find (world-load configuration) "durable-child"))
                 (group  (first (world-repository-groups (list loaded) nil))))
            (test-assert (and (equal key (world-repository-group-key group))
                              (equal origin (world-repository-group-directory group)))
                         "Reloaded attribution survives removal of both the child checkout and originating folder."))
          (let ((moved (world-channel-update configuration "durable-child" :workspace (namestring other))))
            (test-assert (and (channel-repository-key moved)
                              (not (equal key (channel-repository-key moved))))
                         "Explicit relocation replaces attribution with the new local repository."))
          (let ((moved (world-channel-update configuration "durable-child"
                                             :workspace (namestring (merge-pathnames "unresolved/" root)))))
            (test-assert (and (null (channel-repository-key moved))
                              (null (channel-repository-directory moved)))
                         "Explicit relocation to an unresolved workspace clears unrelated attribution."))))))
  (with-test-configuration (configuration root)
    (let* ((main    (world-repository-tests--initialize (merge-pathnames "observed-main/" root)))
           (missing (merge-pathnames "removed/workspace/" root)))
      (let ((inbox (world-ensure-inbox configuration)))
        (let ((legacy
                (test-call-with-function-replacements
                 (list (list 'world-repository-resolve-directory
                             (lambda (directory) (declare (ignore directory)) nil)))
                 (lambda ()
                   (world-channel-register configuration "first-observed"
                                                           :parent (channel-identifier inbox) :workspace (namestring main))))))
          (let* ((channels   (list legacy))
                 (remembered (world-repository-remember configuration channels
                                                       (world-repository-groups channels nil)))
                 (bytes      (uiop:read-file-string (configuration-world-path configuration))))
            (test-assert (and (null (channel-repository-key legacy))
                              (channel-repository-key (first remembered)))
                         "First positive resolution persists a replacement without mutating the old channel.")
            (world-repository-remember configuration remembered (world-repository-groups remembered nil))
            (test-assert (equal bytes (uiop:read-file-string (configuration-world-path configuration)))
                         "Repeated positive resolution does not append duplicate facts.")))
        (dolist (action '(:relocate :delete))
          (let* ((identifier (format nil "stale-~A" action))
                 (legacy
                   (test-call-with-function-replacements
                    (list (list 'world-repository-resolve-directory
                                (lambda (directory) (declare (ignore directory)) nil)))
                    (lambda () (world-channel-register configuration identifier
                                                                        :parent    (channel-identifier inbox)
                                                                        :workspace (namestring main)))))
                 (channels   (list legacy))
                 (groups     (world-repository-groups channels nil)))
            (ecase action
              (:relocate
               (world-channel-update configuration identifier :workspace (namestring missing)))
              (:delete
               (world-channels-delete configuration (list identifier) :participants (list identifier))))
            (world-repository-remember configuration channels groups)
            (let ((current (world-channel-find (world-load configuration) identifier)))
              (test-assert (ecase action
                             (:relocate
                              (and current (equal (channel-workspace current) (world-workspace-name missing))
                                   (null (channel-repository-key current))))
                             (:delete
                              (null current)))
                           "An old positive catalogue cannot overwrite relocation or resurrect a deleted channel.")))))))
  (dolist (reverse-p '(nil t))
    (with-test-configuration (configuration root)
      (let* ((main     (merge-pathnames "new-main/" root))
             (admin    (merge-pathnames "stable-admin/" root))
             (old-main (world-workspace-name (merge-pathnames "old-main/" root)))
             (removed  (merge-pathnames "removed-child/" root)))
        (ensure-directories-exist admin)
        (world-repository-tests--git root (list "init" "-q" "--separate-git-dir" (namestring admin)
                                               (namestring main)))
        (world-repository-tests--git main '("commit" "--allow-empty" "-qm" "fixture"))
        (let ((key (concatenate 'string "git:" (world-workspace-name admin))))
          (let ((inbox (world-ensure-inbox configuration)))
            (let* ((channels
                     (test-call-with-function-replacements
                      (list (list 'world-repository-resolve-directory
                                  (lambda (directory)
                                    (declare (ignore directory))
                                    (list :key key :directory old-main))))
                      (lambda ()
                        (list (world-channel-register configuration "removed-origin"
                                                                  :parent    (channel-identifier inbox)
                                                                  :workspace (namestring removed))
                              (world-channel-register configuration "live-origin"
                                                                  :parent    (channel-identifier inbox)
                                                                  :workspace (namestring main))))))
                   (channels (if reverse-p (reverse channels) channels))
                   (groups   (world-repository-groups channels nil)))
              (test-assert (and (= 1 (length groups))
                                (world-repository-group-origin-observed-p (first groups))
                                (equal (world-workspace-name main)
                                       (world-repository-group-directory (first groups))))
                           "A verified separate-admin origin wins over stale saved origins in either channel order.")
              (world-repository-remember configuration channels groups)
              (test-assert (every (lambda (channel)
                                    (and (equal old-main (channel-repository-directory channel))
                                         (equal (world-workspace-name main)
                                                (channel-repository-directory
                                                 (world-channel-find (world-load configuration)
                                                                     (channel-identifier channel))))))
                                  channels)
                           "Fresh group provenance updates both durable pairs without changing old observations.")
              (let* ((fallbacks
                       (test-call-with-function-replacements
                        (list (list 'world-repository-resolve-directory
                                    (lambda (directory) (list :key key :directory directory))))
                        (lambda ()
                          (loop for identifier in '("fallback-one" "fallback-two")
                                for name in '("missing-one/" "missing-two/")
                                collect (world-channel-register configuration identifier
                                                                             :parent    (channel-identifier inbox)
                                                                             :workspace (namestring (merge-pathnames name root)))))))
                     (fallbacks (if reverse-p (reverse fallbacks) fallbacks))
                     (groups    (world-repository-groups fallbacks nil))
                     (bytes     (uiop:read-file-string (configuration-world-path configuration))))
                (test-assert (and (= 1 (length groups))
                                  (not (world-repository-group-origin-observed-p (first groups)))
                                  (eq fallbacks (world-repository-remember configuration fallbacks groups))
                                  (equal bytes (uiop:read-file-string (configuration-world-path configuration)))
                                  (every (lambda (channel)
                                           (equal (channel-repository-directory channel)
                                                  (channel-repository-directory
                                                   (world-channel-find (world-load configuration)
                                                                       (channel-identifier channel)))))
                                         fallbacks))
                             "Fallback-only grouping never reconciles discordant saved origins by presentation order."))))))))
  nil)
