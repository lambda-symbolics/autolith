(in-package #:autolith)

;;;; -- Persistent Fact Tests --

(-> fact-tests--configuration-in-workspace
    (configuration pathname)
    configuration)
(defun fact-tests--configuration-in-workspace (configuration workspace)
  "Return CONFIGURATION's roots with WORKSPACE selected."
  (configuration-copy configuration :working-directory workspace))

(-> test-fact-persistence () null)
(defun test-fact-persistence ()
  "Test fact replay, scope selection, search, replacement, and tombstones."
  (let* ((configuration   (test-configuration))
         (root            (test-configuration-root configuration))
         (other-workspace (merge-pathnames "other-workspace/" root))
         (other           (fact-tests--configuration-in-workspace
                           configuration
                           other-workspace)))
    (unwind-protect
         (progn
           (ensure-directories-exist other-workspace)
           (let* ((workspace-fact
                    (fact-remember
                     configuration
                     :title               "Build command"
                     :content             "Run ./script/check before every commit."
                     :tags                '("tests" "workflow")
                     :source-conversation "first"))
                  (global-fact
                    (fact-remember
                     configuration
                     :title               "Response preference"
                     :content             "Keep final answers concise."
                     :scope               :global
                     :tags                '("style")
                     :source-conversation "first"))
                  (other-fact
                    (fact-remember
                     other
                     :title               "Other project"
                     :content             "This belongs elsewhere."
                     :tags                nil
                     :source-conversation "second")))
             (test-assert (every #'identifier-p
                                 (mapcar #'node-identifier
                                         (list workspace-fact global-fact other-fact)))
                          "new facts persist native short identities")
             (test-assert (= 3 (length (remove-duplicates
                                        (mapcar #'node-identifier
                                                (list workspace-fact global-fact other-fact))
                                        :test #'string=)))
                          "allocation excludes identities from other fact scopes")
             (test-assert (string= (fact-short-identifier workspace-fact)
                                   (identifier-display (node-identifier workspace-fact)))
                          "native fact references display their stored identity")
             (test-assert (= (length (fact-list configuration)) 2)
                          "relevant fact selection includes global and current workspace")
             (test-assert (= (length (fact-list other)) 2)
                          "another workspace sees its own and global facts")
             (test-assert (= (length (fact-list configuration
                                                   :visibility ':all))
                             3)
                          "all-scope fact listing crosses workspaces")
             (test-assert
              (not (find (node-identifier other-fact)
                         (fact-list configuration)
                         :test #'string=
                         :key  #'node-identifier))
              "unrelated workspace fact is absent from relevant selection")
             (test-assert
              (equal (mapcar #'node-identifier
                             (fact-search configuration "script WORKFLOW"))
                     (list (node-identifier workspace-fact)))
              "fact search matches all terms across content and tags")
             (test-assert
              (equal (mapcar #'node-identifier
                             (fact-search configuration "which (script) workflow?"))
                     (list (node-identifier workspace-fact)))
              "fact search ignores punctuation around question words")
             (test-assert
              (handler-case
                  (progn
                    (fact-remember
                     configuration
                     :identifier "missing-fact"
                     :title      "Missing"
                     :content    "This replacement must fail."
                     :tags       nil)
                    nil)
                (knowledge-error ()
                  t))
              "replacement rejects an unknown fact identifier")
             (test-assert
              (handler-case
                  (progn
                    (fact-search configuration "   ")
                    nil)
                (fact-error ()
                  t))
              "fact search rejects an empty query")
             (test-assert
              (handler-case
                  (progn
                    (fact-remember
                     configuration
                     :title   "Oversized"
                     :content (make-string (1+ *fact-content-limit*)
                                           :initial-element #\x)
                     :tags    nil)
                    nil)
                (fact-error ()
                  t))
              "fact bodies have a hard size bound")
             (let ((replacement
                     (fact-remember
                      configuration
                      :identifier          (node-identifier workspace-fact)
                      :title               "Repository check"
                      :content             "Run the complete ./script/check command."
                      :tags                '("tests")
                      :source-conversation "third")))
               (test-assert (string= (fact-source-conversation replacement)
                                     "third")
                            "replacement records retain their newest source"))
             (fact-forget configuration (node-identifier global-fact))
             (test-assert (null (fact-find configuration
                                            (node-identifier global-fact)))
                          "fact tombstones remove active recall")
             (let* ((matches (fact-rank configuration "Repository script"))
                    (best    (first matches))
                    (conversation
                      (conversation-create configuration
                                           :identifier "fact-context")))
               (test-assert
                (and best
                     (string= (fact-title (fact-match-fact best))
                              "Repository check")
                     (plusp (fact-match-score best)))
                "fact ranking favors weighted title and content matches")
               (conversation-append-user-message conversation
                                                 "Check the repository script")
               (let* ((request
                        (make-instance 'request-context
                                       :configuration   configuration
                                       :conversation    conversation
                                       :tool-namespaces #()))
                      (contribution (find "related-facts" (fact-related-context request)
                                          :key  #'context-contribution-identifier
                                          :test #'string=))
                      (evidence
                        (and contribution
                             (context-contribution-evidence contribution))))
                 (test-assert
                  (and evidence
                       (search "Repository check" evidence)
                       (not (search "Other project" evidence)))
                  "request-local recall offers ranked relevant fact metadata")))
             (with-open-file (stream (configuration-fact-path configuration)
                                     :direction       ':output
                                     :if-exists       ':append
                                     :external-format ':utf-8)
               (write-string "#.(error \"reader evaluation ran\")" stream))
             (let* ((conversation
                      (conversation-create configuration
                                           :identifier "fact-corruption"))
                    (*context-contributors* nil))
               (conversation-append-user-message conversation "repository script")
               (register-context-contributor "related-facts"
                                             'fact-related-context
                                             :source ':built-in)
               (let ((delivery
                       (context-resolve-request configuration conversation #())))
                 (test-assert
                  (string= (first (first
                                    (context-delivery-failures delivery)))
                           "related-facts")
                  "malformed fact data degrades to context diagnostics without reader evaluation")))))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-fact-context-notices () null)
(defun test-fact-context-notices ()
  "Exercise delivered fact counts and dim, per-input terminal notices."
  (with-test-configuration (configuration)
    (let* ((*context-contributors*        nil)
           (*context-resolver*            (cl-llm-provider-api:make-context-resolver))
           (*context-last-deliveries*     (make-hash-table :test #'equal))
           (*context-last-delivery-order* nil)
           (*fact-context-result-limit*   2)
           (conversation                  (conversation-create configuration))
           (terminal                      (make-instance 'recording-terminal :columns 120))
           (ui                            (terminal-ui-create :terminal terminal))
           (application                   (make-instance 'application
                                                         :configuration configuration
                                                         :conversation  conversation
                                                         :ui            ui))
           (observer                      (application-agent-observer application
                                                                      :user-message-input "granite"))
           (callback                      (agent--provider-event-callback observer))
           (present                       (symbol-function 'application-present))
           (notices                       nil)
           (counts                        nil))
      (loop for index from 1 to 3
            do (fact-remember configuration
                                :title   (format nil "Reference ~D" index)
                                :content "Saved context."
                                :tags    '("granite")
                                :scope   (if (= index 1) ':global ':workspace)))
      (register-context-contributor "related-facts" 'fact-related-context
                                    :source ':built-in)
      (labels ((notify (&key compaction-p)
                 "Resolve a request and forward its selected presentation events."
                 (let ((delivery (context-resolve-request
                                  configuration conversation #()
                                  :compaction-p compaction-p)))
                   (context-delivery-notify
                    delivery
                    (lambda (event)
                      (push (fact-context-event-count event) counts)
                      (funcall callback event)))
                   delivery)))
        (test-call-with-function-replacements
         (list (list 'application-present
                     (lambda (application entry &rest options)
                       (push entry notices)
                       (apply present application entry options))))
         (lambda ()
           (unwind-protect
                (progn
                  (terminal-ui-start ui)
                  (multiple-value-bind (item record)
                      (conversation-append-user-message conversation "granite")
                    (declare (ignore item))
                    (agent-observer-status
                     observer :user-message-persisted
                     (list :sequence (getf (rest record) :seq)
                           :time     (getf (rest record) :time))))
                  (agent-observer-status observer :provider-request-started nil)
                  (notify)
                  (let* ((summary         (first (first notices)))
                         (output          (recording-terminal-output terminal))
                         (input-position  (search "granite" output))
                         (notice-position (search (terminal-span-text summary) output)))
                    (test-assert (and input-position notice-position
                                      (< input-position notice-position))
                                 "the fact notice is visible below the triggering input")
                    (test-assert (eq (terminal-span-style summary) ':dim)
                                 "the fact notice uses dim presentation"))
                  (agent-observer-status observer :provider-request-started nil)
                  (notify)
                  (funcall callback (make-instance 'provider-retry-event
                                                   :attempt 1 :maximum-attempts 2
                                                   :delay 0))
                  (notify)
                  (test-assert (and (= (length notices) 1)
                                    (equal counts '(2 2 2)))
                               "requests and retries expose the capped count without repeated notices")
                  (let ((*context-advice-token-budget* 0))
                    (notify))
                  (notify :compaction-p t)
                  (test-assert (equal counts '(2 2 2))
                               "omitted advice and compaction do not announce facts")
                  (conversation-append-user-message conversation "granite")
                  (agent-observer-status observer :steering-applied nil)
                  (let ((*fact-context-result-limit* 1))
                    (notify))
                  (test-assert (and (= (length notices) 2)
                                    (= (first counts) 1))
                               "a new input gets its own notice with the current offered count")
                  (conversation-append-user-message conversation "basalt")
                  (agent-observer-status observer :steering-applied nil)
                  (notify)
                  (test-assert (and (= (length notices) 2)
                                    (= (length counts) 4))
                               "input without matching facts produces no notice"))
             (terminal-ui-stop ui)))))))
  nil)
