(in-package #:autolith)

;;;; -- Workspace Agenda Tests --


(-> test-agenda-command () null)
(defun test-agenda-command ()
  "Test /agenda presents current entries, statuses, identifiers, and links."
  (with-test-configuration (configuration)
    (let* ((state       (agenda-load configuration))
           (fact
             (fact-remember configuration
                              :title   "Command-linked fact"
                              :content "Visible through its stable identifier."
                              :tags    '("agenda")))
           (item
             (agenda-add :configuration    configuration
                         :state            state
                         :text             "inspect the current agenda"
                         :status           ':doing
                         :fact-identifiers (list (node-identifier fact))))
           (application (make-instance 'application :configuration configuration
                                                    :conversation  (conversation-create configuration)
                                                    :world-server  (test-world-server configuration))))
      (test-assert (eq ':ok (application-lisp-evaluation-status
                             (application-lisp-evaluate "(agenda)" :application application)))
                   "agenda runs from the Lisp prompt")
      (let ((output (format nil "~{~A~%~}" (test-client-notices application))))
        (test-assert (and (search "agenda" output)
                          (search "[doing]" output)
                          (search "inspect the current agenda" output)
                          (search (agenda-item-identifier item) output)
                          (search (node-identifier fact) output))
                     "agenda shows complete current-workspace entry information"))
      (test-assert (search "(agenda)" (application-operation-help application "agenda"))
                   "interactive help documents agenda")))
  nil)

(-> test-agenda-persistence () null)
(defun test-agenda-persistence ()
  "Test that agenda changes are stored and that they only apply to one workspace."
  (with-test-configuration (configuration root)
    (let ((source (merge-pathnames "source/" root))
          (other  (merge-pathnames "other/" root)))
      (ensure-directories-exist (merge-pathnames "marker" source))
      (ensure-directories-exist (merge-pathnames "marker" other))
      (let* ((source-configuration
               (configuration-copy configuration :working-directory source))
             (state (agenda-load source-configuration))
             (fact
               (fact-remember
                source-configuration
                :title   "Release procedure"
                :content "Publish the verified release artifacts."
                :tags    '("release")))
             (item
               (agenda-add :configuration source-configuration
                           :state         state
                           :text          "ship the release"
                           :status        ':todo
                           :fact-identifiers
                           (list (node-identifier fact))
                           :now           10))
             (note
               (agenda-add :configuration source-configuration
                           :state         state
                           :text          "keep compatibility"
                           :status        ':note
                           :now           20)))
        (agenda-update source-configuration
                       state
                       (agenda-item-identifier item)
                       :status ':doing
                       :now    30)
        (let ((loaded (agenda-load source-configuration)))
          (test-assert
           (equal (mapcar #'agenda-item-status
                          (workspace-agenda-items
                           (agenda-current source-configuration loaded)))
                  '(:doing :note))
           "agenda items retain order and updated status across reload")
          (let ((loaded-item
                  (first
                   (workspace-agenda-items
                    (agenda-current source-configuration loaded)))))
            (test-assert
             (equal (agenda-item-fact-identifiers loaded-item)
                    (list (node-identifier fact)))
             "agenda items retain stable fact links across reload")
            (fact-remember
             source-configuration
             :identifier (node-identifier fact)
             :title      "Release procedure"
             :content    "Publish only signed verified release artifacts."
             :tags       '("release"))
            (test-assert
             (string= (fact-content
                       (fact-find
                        source-configuration
                        (first
                         (agenda-item-fact-identifiers loaded-item))))
                      "Publish only signed verified release artifacts.")
             "replacing a fact preserves agenda links through its stable id"))
          (test-assert
           (null (agenda-remove (configuration-copy source-configuration :working-directory other)
                                loaded
                                (agenda-item-identifier note)))
           "items of other workspaces are not removed")
          (test-assert
           (agenda-remove source-configuration loaded (agenda-item-identifier note))
           "an item of the current workspace is removed"))
        (test-assert (test-fixture-permissions-p
                      *platform*
                      (configuration-agenda-path source-configuration)
                      ':private-file)
                     "agenda state is private to the current user"))))
  nil)

(-> test-agenda-malformed-state () null)
(defun test-agenda-malformed-state ()
  "Test malformed agenda state cannot evaluate reader forms."
  (with-test-configuration (configuration)
    (let* ((pathname                    (configuration-agenda-path configuration))
           (*agenda-reader-evaluated-p* nil))
      (declare (special *agenda-reader-evaluated-p*))
      (ensure-directories-exist pathname)
      (with-open-file (stream pathname
                              :direction         ':output
                              :if-exists         ':supersede
                              :if-does-not-exist ':create)
        (write-string
         "#.(setf autolith::*agenda-reader-evaluated-p* t)"
         stream))
      (handler-bind ((agenda-load-warning #'muffle-warning))
        (test-assert (null (agenda-state-records
                            (agenda-load configuration)))
                     "malformed agenda state loads as empty"))
      (test-assert (null *agenda-reader-evaluated-p*)
                   "agenda state disables reader evaluation")))
  nil)
