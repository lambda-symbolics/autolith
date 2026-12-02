(in-package #:autolith)

;;;; -- Fact Resource Test Support --

(-> fact-resource-tests--edit
    (tool-registry tool-context &key (:uri string) (:revision (option string)) (:operation json-object))
    tool-result)
(defun fact-resource-tests--edit (registry context &key uri revision operation)
  "Apply one fact resource OPERATION with an optional observed revision."
  (test-resource-call
   registry context
   :namespace "resource"
   :name      "edit"
   :arguments (append (list "uri" uri "operations" (vector operation))
                      (when revision (list "base-revision" revision)))))

(-> fact-resource-tests--observation
    (conversation non-empty-string)
    fact-observation)
(defun fact-resource-tests--observation (conversation alias)
  "Return CONVERSATION's typed fact observation for ALIAS."
  (let ((state (resource-observation-state-find
                (conversation-resource-observations conversation) alias 'fact-observation-state)))
    (unless state
      (error "Missing fact observation state ~A." alias))
    (resource-observation-state-observation state)))

(-> fact-resource-tests--uri-identifier (non-empty-string) non-empty-string)
(defun fact-resource-tests--uri-identifier (uri)
  "Return the stable fact identifier represented by canonical item URI."
  (let ((prefix "fact:id/"))
    (unless (uiop:string-prefix-p prefix uri)
      (error "Fact item URI ~S is not canonical." uri))
    (resource-item-decode-identifier "fact" "fact" (subseq uri (length prefix)))))

(-> fact-resource-tests--receipt-uri (tool-result string) non-empty-string)
(defun fact-resource-tests--receipt-uri (result verb)
  "Return the exact item URI named by an assertion or replacement receipt."
  (let* ((content (tool-result-content result))
         (text    (subseq content 0 (position #\Newline content)))
         (prefix  (concatenate 'string verb " fact:id/")))
    (unless (and (tool-result-success-p result) (uiop:string-prefix-p prefix text))
      (error "Expected a ~A receipt, got ~A." verb text))
    (let ((end (or (search ". " text) (1- (length text)))))
      (subseq text (1+ (length verb)) end))))

(-> fact-resource-tests--persist-identifier
    (configuration non-empty-string &key (:title non-empty-string) (:content non-empty-string))
    fact)
(defun fact-resource-tests--persist-identifier
    (configuration identifier &key title content)
  "Persist and return one fixture with exact stable IDENTIFIER."
  (let ((now (knowledge-now)))
    (knowledge-transact
     configuration
     (lambda (base)
       (declare (ignore base))
       (values (list (list :fact-updated :id identifier :created-at now :updated-at now
                           :scope ':workspace :workspace (knowledge--workspace configuration)
                           :title title :content content))
               nil t))))
  (fact-find configuration identifier))


;;;; -- Fact Resource Tests --

(-> test-fact-personal-resources () null)
(defun test-fact-personal-resources ()
  "Exercise durable personal ownership and shared authority through resource tools."
  (with-test-configuration (configuration root)
    (let* ((registry (make-default-tool-registry))
           (human    (world-participant-create configuration :kind ':human :name "person"
                                               :home (list :workspace (namestring root))))
           (top      (world-participant-create configuration :kind ':agent :name "primary"
                                             :home     (list :workspace (namestring root))
                                               :parent (participant-identifier human)))
           (child    (world-participant-create configuration :kind ':agent :name "helper"
                                             :home     (list :workspace (namestring root))
                                               :parent (participant-identifier top)))
           (sibling  (world-participant-create configuration :kind ':agent :name "sibling"
                                             :home     (list :workspace (namestring root))
                                               :parent (participant-identifier top))))
      (labels ((context (participant &key (configuration configuration))
                 "Reconstruct an ordinary runtime for a durable participant."
                 (make-instance 'tool-context :configuration configuration :worker nil
                                :conversation (conversation-create configuration)
                                :agent        (make-instance 'agent :configuration configuration
                                                             :participant-state
                                                             (make-instance 'participant-state :identity participant))))

               (read-resource (context uri)
                 "Read one fact through ordinary lookup and invocation."
                 (test-resource-call registry context :namespace "resource" :name "read" :arguments (list "uri" uri)))

               (edit-resource (context uri operation)
                 "Read then mutate one resource using its exact observed revision."
                 (let ((read (read-resource context uri)))
                   (test-assert (tool-result-success-p read) (tool-result-content read))
                   (fact-resource-tests--edit
                    registry context :uri uri :operation operation
                    :revision (test-resource-field (tool-result-content read) "Revision: "))))

               (remember (context uri title)
                 "Create one test fact through the public resource boundary."
                 (edit-resource context uri (json-object "op" "fact-assert" "title" title "content" title))))
        (let* ((top-context     (context top))
               (child-context   (context child))
               (sibling-context (context sibling)))
          (dolist (uri '("fact:global" "fact:workspace"))
            (test-assert (tool-result-success-p (remember top-context uri "direct shared guidance"))
                         "a human-parented agent may create shared facts")
            (test-assert (tool-result-success-p (remember child-context uri "nested shared guidance"))
                         "an agent-parented agent may also create shared facts"))
          (test-assert (tool-result-success-p (remember child-context "fact:personal" "private quartz"))
                       "child agents may create their own personal facts")
          (test-assert (tool-result-success-p (remember top-context "fact:personal" "primary personal"))
                       "top-level agents also have personal facts")
          (let* ((*fact-owner*    (participant-identifier child))
                 (personal        (first (fact-list configuration :visibility ':personal)))
                 (identifier      (node-identifier personal))
                 (uri             (resource-item-uri "fact" identifier))
                 (moved-directory (merge-pathnames "moved/" root)))
            (test-assert (equal (fact-owner personal) (participant-identifier child))
                         "personal records store the durable participant identifier")
            (dolist (other (list top-context sibling-context))
              (test-assert (not (tool-result-success-p (read-resource other uri)))
                           "foreign personal records are unavailable through their exact URI"))
            (test-assert (not (search "private quartz"
                                     (tool-result-content (read-resource sibling-context "fact:all"))))
                         "shared collections do not disclose another participant's personal fact")
            (ensure-directories-exist (merge-pathnames "marker" moved-directory))
            (let* ((moved-configuration (configuration-copy configuration :working-directory moved-directory))
                   (reloaded            (world-participant-find (world-load configuration) (participant-identifier child)))
                   (new-context         (context reloaded :configuration moved-configuration)))
              (test-assert (tool-result-success-p (read-resource new-context uri))
                           "personal ownership survives runtime reconstruction, a new conversation and workspace move")
              (test-assert (tool-result-success-p
                            (edit-resource new-context uri
                                            (json-object "op" "fact-replace" "title" "quartz revised"
                                                        "content" "private quartz revised")))
                           "the reconstructed owner may replace its fact")
              (let ((promotion (edit-resource new-context uri
                                                (json-object "op" "fact-replace" "title" "promoted"
                                                            "content" "promoted" "scope" "global"))))
                (test-assert (not (tool-result-success-p promotion))
                             "replacement cannot publish personal facts into a shared scope")))
            (let* ((global     (first (fact-list configuration :visibility ':global)))
                   (shared-uri (resource-item-uri "fact" (node-identifier global))))
              (test-assert
               (handler-case
                   (progn (fact-remember configuration :title "shared derivation" :content "shared"
                                                         :scope ':global :premises (list identifier))
                          nil)
                 (knowledge-error () t))
               "shared records cannot depend on personal premises")
              (let ((dependent (fact-remember configuration :title "personal derivation" :content "derived"
                                                              :scope    ':personal
                                                              :premises (list (node-identifier global)))))
                (test-assert (eq (fact-assessment-status
                                  (fact-assess (fact-assessor-create configuration) dependent)) ':current)
                             "personal records may cite shared global premises"))
              (test-assert (tool-result-success-p
                            (edit-resource child-context shared-uri (json-object "op" "fact-retract")))
                           "the nested agent may forget an exact shared item"))
            (let ((defined (edit-resource child-context "fact:relevant"
                                          (json-object "op" "predicate-define" "predicate" "example.shared"
                                                       "arguments" (vector (json-object "name" "subject" "type" "entity"))))))
              (test-assert (tool-result-success-p defined) (tool-result-content defined)))
            (let* ((conversation (tool-context-conversation child-context))
                   (request      (make-instance 'request-context :configuration  configuration
                                                                :conversation conversation :participant child
                                                                :tool-namespaces #())))
              (conversation-append-user-message conversation "private quartz")
              (test-assert (fact-related-context request)
                           "automatic recall includes the requesting participant's personal records")
              (test-assert
               (null (fact-related-context
                      (make-instance 'request-context :configuration configuration :conversation conversation
                                                      :participant sibling :tool-namespaces #())))
               "automatic recall does not expose another participant's personal records"))
            (test-assert (tool-result-success-p
                          (edit-resource child-context uri (json-object "op" "fact-retract")))
                         "owners may forget their personal fact")
            (test-assert (null (fact-find configuration identifier))
                         "forget appends a durable tombstone")))))
    nil))

(-> test-fact-resources () null)
(defun test-fact-resources ()
  "Test scoped collections and canonical exact fact reads."
  (test-fact-personal-resources)
  (let* ((base-configuration   (test-configuration))
         (root                 (test-configuration-root base-configuration))
         (first-workspace      (merge-pathnames "fact-first/"root))
         (second-workspace     (merge-pathnames "fact-second/"root))
         (configuration        nil)
         (second-configuration nil)
         (empty-configuration  (test-configuration))
         (empty-root           (test-configuration-root empty-configuration))
         (registry             (make-default-tool-registry)))
    (ensure-directories-exist (merge-pathnames "marker" first-workspace))
    (ensure-directories-exist (merge-pathnames "marker" second-workspace))
    (setf configuration
          (configuration-copy base-configuration
                                :working-directory first-workspace)
          second-configuration
          (configuration-copy base-configuration
                                :working-directory second-workspace))
    (unwind-protect
         (let* ((first-conversation
                  (conversation-create configuration
                                       :identifier "fact-resource-first"))
                (second-conversation
                  (conversation-create configuration
                                       :identifier "fact-resource-second"))
                (empty-conversation
                  (conversation-create empty-configuration
                                       :identifier "fact-resource-empty"))
                (first-context
                  (make-instance 'tool-context
                                 :configuration configuration
                                 :worker        nil
                                 :conversation  first-conversation))
                (second-context
                  (make-instance 'tool-context
                                 :configuration configuration
                                 :worker        nil
                                 :conversation  second-conversation))
                (other-workspace-context
                  (make-instance 'tool-context
                                 :configuration second-configuration
                                 :worker        nil
                                 :conversation  second-conversation))
                (empty-context
                  (make-instance 'tool-context
                                 :configuration empty-configuration
                                 :worker        nil
                                 :conversation  empty-conversation))
                (workspace-fact
                  (fact-remember
                   configuration
                   :title               "First workspace guidance"
                   :content             "Use the first workspace release procedure in full."
                   :tags                '("first" "release")
                   :source-conversation "fact-resource-first"))
                (global-fact
                  (fact-remember
                   configuration
                   :title               "Global response preference"
                   :content             "Keep persistent answers direct and evidence based."
                   :scope               ':global
                   :tags                '("global" "style")
                   :source-conversation "fact-resource-first"))
                (other-fact
                  (fact-remember
                   second-configuration
                   :title               "Second workspace secret"
                   :content             "Only the second workspace collection may list this."
                   :tags                '("second")
                   :source-conversation "fact-resource-second"))
                (reserved-facts
                  (loop for identifier in '("relevant" "workspace" "global")
                        collect
                        (fact-resource-tests--persist-identifier
                         configuration
                         identifier
                         :title   (format nil "Reserved identifier ~A" identifier)
                         :content "This exact fact must not be shadowed by a collection URI.")))
                (encoded-fact
                  (fact-resource-tests--persist-identifier
                   configuration
                   "stable/id % žluť"
                   :title   "Percent-encoded identifier"
                   :content "Canonical exact URIs support every persisted string identifier.")))
           (labels ((call (context namespace name &rest arguments)
                      "Execute one fact resource fixture call."
                      (test-resource-call registry context
                                                   :namespace namespace
                                                   :name      name
                                                   :arguments arguments))

                    (read-resource (context uri &rest arguments)
                      "Read URI under CONTEXT with optional ARGUMENTS."
                      (apply #'call context "resource" "read"
                             "uri" uri arguments))

                    (edit-resource (context uri alias operation)
                      "Apply one revision-gated fact resource OPERATION."
                      (call context "resource" "edit"
                            "uri" uri
                            "base-revision" alias
                            "operations" (vector operation)))

                    (revision (result)
                      "Return RESULT's model-visible resource revision alias."
                      (test-resource-field
                       (tool-result-content result) "Revision: ")))
             (let* ((relevant          (read-resource first-context "fact:relevant"))
                    (workspace         (read-resource first-context "fact:workspace"))
                    (global            (read-resource first-context "fact:global"))
                    (relevant-content  (tool-result-content relevant))
                    (workspace-content (tool-result-content workspace))
                    (global-content    (tool-result-content global)))
               (test-assert (and (tool-result-success-p relevant)
                                 (tool-result-success-p workspace)
                                 (tool-result-success-p global))
                            "every reserved fact collection is readable")
               (test-assert
                (and (search (node-identifier workspace-fact) relevant-content)
                     (search (node-identifier global-fact) relevant-content)
                     (not (search (node-identifier other-fact) relevant-content)))
                "fact:relevant contains global and current-workspace facts only")
               (test-assert
                (and (search (node-identifier workspace-fact) workspace-content)
                     (not (search (node-identifier global-fact) workspace-content))
                     (not (search (node-identifier other-fact) workspace-content)))
                "fact:workspace is confined to the current workspace")
               (test-assert
                (and (search (node-identifier global-fact) global-content)
                     (not (search (node-identifier workspace-fact) global-content))
                     (not (search (node-identifier other-fact) global-content)))
                "fact:global contains global facts only")
               (test-assert
                 (and (search (resource-item-uri "fact" (node-identifier workspace-fact)) relevant-content)
                      (search "\"tags\"" relevant-content)
                      (search "\"excerpt\"" relevant-content))
                 "collection entries include exact item URIs, tags, and excerpts"))
             (let* ((other-workspace
                      (read-resource other-workspace-context "fact:workspace"))
                    (content (tool-result-content other-workspace)))
               (test-assert
                (and (search (node-identifier other-fact) content)
                     (not (search (node-identifier workspace-fact) content)))
                "fact:workspace follows the calling configuration"))
             (let* ((uri     (resource-item-uri "fact" (node-identifier other-fact)))
                    (exact   (read-resource first-context uri))
                    (content (tool-result-content exact))
                    (alias   (revision exact))
                    (observation
                      (fact-resource-tests--observation first-conversation alias)))
               (test-assert (tool-result-success-p exact)
                            "exact fact reads remain scope-independent")
               (test-assert
                (and (search (fact-title other-fact) content)
                     (search (fact-content other-fact) content)
                     (search (fact-workspace other-fact) content)
                     (search "source conversation:" content))
                "exact fact reads return full content and metadata")
               (test-assert (and (typep observation 'fact-observation)
                                 (eq (getf (resource-observation-metadata observation) :kind) ':item)
                                 (string=
                                  (resource-observation-uri observation)
                                  (resource-item-uri
                                   "fact"                                   (node-identifier other-fact)))
                                 (search
                                  (format nil "URI: ~A"
                                          (resource-item-uri
                                           "fact"                                           (node-identifier other-fact)))
                                  content))
                            "exact item reads retain the canonical URI in the observation")
               (let ((edit
                       (edit-resource
                        first-context uri alias
                        (json-object "op" "replace-lines"
                                     "start-line" 1
                                     "end-line" 1
                                     "content" "mutated"))))
                 (test-assert
                  (and (not (tool-result-success-p edit))
                       (string= (fact-content
                                 (fact-find configuration
                                              (node-identifier other-fact)))
                                (fact-content other-fact)))
                  "exact fact resources reject non-fact operations")))
             (dolist (fact reserved-facts)
               (let* ((identifier (node-identifier fact))
                      (uri        (resource-item-uri "fact"identifier))
                      (exact      (read-resource first-context uri))
                      (collection (read-resource
                                   first-context
                                   (format nil "fact:~A"identifier))))
                 (test-assert
                  (and (tool-result-success-p exact)
                       (search (fact-title fact)
                               (tool-result-content exact))
                       (search (format nil "URI: ~A" uri)
                               (tool-result-content exact))
                       (tool-result-success-p collection)
                       (search (format nil "collection: ~A" identifier)
                               (tool-result-content collection)))
                  "canonical item URIs prevent reserved collection names from shadowing exact facts")))
             (let* ((identifier (node-identifier encoded-fact))
                    (uri        (resource-item-uri "fact"identifier))
                    (exact      (read-resource first-context uri)))
               (test-assert
                (and (tool-result-success-p exact)
                     (search (fact-title encoded-fact)
                             (tool-result-content exact)))
                "canonical exact URIs round-trip percent-encoded persisted identifiers"))
             (dolist (uri '("fact:id/""fact:id/raw/slash"))
              (test-assert
               (not (tool-result-success-p
                     (read-resource first-context uri)))
               "malformed canonical exact fact URIs fail closed"))
             (let* ((revision-fact
                      (fact-remember
                       configuration
                       :title   "Revision fixture"
                       :content "First exact snapshot."
                       :tags    '("revision")))
                    (uri          (resource-item-uri "fact" (node-identifier revision-fact)))
                    (before-read  (read-resource first-context uri))
                    (before-alias (revision before-read))
                    (before-observation
                      (fact-resource-tests--observation
                       first-conversation before-alias)))
               (fact-remember
                configuration
                :identifier (node-identifier revision-fact)
                :title      "Revision fixture"
                :content    "Second exact snapshot."
                :tags       '("revision"))
               (let* ((after-read  (read-resource first-context uri))
                      (after-alias (revision after-read))
                      (after-observation
                        (fact-resource-tests--observation
                         first-conversation after-alias)))
                 (test-assert
                  (and (not (string= before-alias after-alias))
                       (not (string=
                             (resource-observation-revision before-observation)
                             (resource-observation-revision after-observation))))
                  "exact fact content changes produce a new snapshot identity")))
             (let* ((empty       (read-resource empty-context "fact:relevant"))
                    (empty-again (read-resource empty-context "fact:relevant"))
                    (alias       (revision empty))
                    (again-alias (revision empty-again))
                    (observation
                      (fact-resource-tests--observation empty-conversation alias)))
               (test-assert (and (tool-result-success-p empty)
                                 (search "count: 0" (tool-result-content empty)))
                            "empty fact collections return a complete readable snapshot")
               (test-assert (string= alias again-alias)
                            "an unchanged empty collection reuses its exact snapshot alias")
               (test-assert
                 (equal (getf (fact-observation-snapshot observation) :workspace)
                        (knowledge--workspace empty-configuration))
                 "an empty relevant observation is tied to its workspace"))
             (let* ((first-read   (read-resource first-context "fact:global"))
                    (second-read  (read-resource second-context "fact:global"))
                    (first-alias  (revision first-read))
                    (second-alias (revision second-read))
                    (first-observation
                      (fact-resource-tests--observation
                       first-conversation first-alias))
                    (second-observation
                      (fact-resource-tests--observation
                       second-conversation second-alias)))
               (test-assert (not (string= first-alias second-alias))
                            "resource revision aliases are isolated by conversation")
               (test-assert
                (string= (resource-observation-revision first-observation)
                         (resource-observation-revision second-observation))
                "equal collection snapshots have equal content-addressed identity")
               (test-assert
                (null (fifo-cache-get
                       (conversation-resource-observations second-conversation)
                       first-alias))
                "one conversation cannot resolve another conversation's alias"))
             (let ((line-window
                     (read-resource first-context "fact:relevant"                                    "start-line" 1)))
               (test-assert
                (and (not (tool-result-success-p line-window))
                     (search "line windows" (tool-result-content line-window)))
                "fact resources reject workspace line-window arguments"))
             (let* ((forgotten
                      (fact-remember
                       configuration
                       :title   "Temporary fact"                       :content "Forget this exact test fixture."
                       :tags    nil))
                    (forgotten-uri
                       (resource-item-uri "fact" (node-identifier forgotten))))
               (fact-forget configuration (node-identifier forgotten))
               (let ((forgotten-read
                       (read-resource first-context forgotten-uri))
                     (missing-read
                        (read-resource first-context "fact:id/missing-stable-id")))
                 (test-assert
                  (and (not (tool-result-success-p forgotten-read))
                       (search "No accessible fact" (tool-result-content forgotten-read)))
                  "forgotten exact facts no longer resolve")
                 (test-assert
                  (and (not (tool-result-success-p missing-read))
                       (search "No accessible fact" (tool-result-content missing-read)))
                  "missing exact fact identifiers fail clearly")))
             (let ((sample (merge-pathnames "sample.lisp" first-workspace)))
               (with-open-file (stream sample
                                       :direction         ':output
                                       :if-exists         ':supersede
                                       :if-does-not-exist ':create)
                 (write-line "(in-package #:autolith)" stream))
               (read-resource first-context "workspace:sample.lisp")
               (read-resource first-context "agenda:current"))
             (let* ((expiry-conversation
                      (conversation-create configuration
                                           :identifier "fact-resource-expiry"))
                    (expiry-context
                      (make-instance 'tool-context
                                     :configuration configuration
                                     :worker        nil
                                     :conversation  expiry-conversation))
                    (workspace-read
                      (read-resource expiry-context "workspace:sample.lisp"))
                    (agenda-read
                      (read-resource expiry-context "agenda:current"))
                    (old-read        (read-resource expiry-context "fact:global"))
                    (workspace-alias (revision workspace-read))
                    (agenda-alias    (revision agenda-read))
                    (old-alias       (revision old-read))
                    (states
                      (conversation-resource-observations expiry-conversation)))
               (let ((*fact-resource-maximum-observations* 1))
                 (fact-remember
                  configuration
                  :title   "New global snapshot"
                  :content "Change collection identity for retention testing."
                  :scope   ':global
                  :tags    '("retention"))
                 (read-resource expiry-context "fact:global")
                 (test-assert
                  (null (resource-observation-state-find
                         states old-alias 'fact-observation-state))
                  "fact observation retention expires the oldest fact alias")
                 (test-assert
                  (and (typep (fifo-cache-get states workspace-alias)
                              'workspace-file-observation-state)
                       (typep (fifo-cache-get states agenda-alias)
                              'agenda-observation-state))
                  "fact observation expiry preserves workspace and agenda states")))
             (let* ((all-read (read-resource first-context "fact:all"))
                    (search-read
                      (read-resource first-context "fact:all"                                     "query" "response preference"))
                    (limited-read
                      (read-resource first-context "fact:all"                                     "max-results" 1)))
               (test-assert
                (and (tool-result-success-p all-read)
                     (search (node-identifier workspace-fact)
                             (tool-result-content all-read))
                     (search (node-identifier other-fact)
                             (tool-result-content all-read)))
                "fact:all crosses workspace scopes")
               (test-assert
                (and (tool-result-success-p search-read)
                     (search (node-identifier global-fact)
                             (tool-result-content search-read))
                     (not (search (node-identifier workspace-fact)
                                  (tool-result-content search-read))))
                "fact collection query preserves weighted lexical search")
               (test-assert
                (and (tool-result-success-p limited-read)
                     (search "showing 1;" (tool-result-content limited-read)))
                "fact collection max-results bounds returned entries"))))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)
      (platform-delete-directory-tree *platform* empty-root
                                      :validate          t
                                      :if-does-not-exist ':ignore)))
  nil)

(-> test-fact-resource-mutations () null)
(defun test-fact-resource-mutations ()
  "Test guarded fact resource edits and validation."
  (let* ((base-configuration     (test-configuration))
         (root                   (test-configuration-root base-configuration))
         (workspace              (merge-pathnames "fact-mutations/"root))
         (switched-workspace     (merge-pathnames "fact-mutations-switched/"root))
         (configuration          nil)
         (switched-configuration nil)
         (registry               (make-default-tool-registry)))
    (ensure-directories-exist (merge-pathnames "marker" workspace))
    (ensure-directories-exist (merge-pathnames "marker" switched-workspace))
    (setf configuration
          (configuration-copy base-configuration
                                :working-directory workspace)
          switched-configuration
          (configuration-copy base-configuration
                                :working-directory switched-workspace))
    (unwind-protect
         (let* ((conversation
                  (conversation-create configuration
                                       :identifier "fact-resource-mutations"))
                (other-conversation
                  (conversation-create configuration
                                       :identifier "fact-resource-other"))
                (context
                  (make-instance 'tool-context
                                 :configuration configuration
                                 :worker        nil
                                 :conversation  conversation))
                (other-context
                  (make-instance 'tool-context
                                 :configuration configuration
                                 :worker        nil
                                 :conversation  other-conversation))
                (switched-context
                  (make-instance 'tool-context
                                 :configuration switched-configuration
                                 :worker        nil
                                 :conversation  conversation))
                (unregistered-context
                   (make-instance 'tool-context
                                  :configuration configuration
                                  :worker        nil
                                  :conversation  conversation
                                  :agent         (allocate-instance
                                                  (find-class 'agent)))))
           (labels ((read-resource (selected-context uri)
                      "Read one complete fact resource."
                      (test-resource-call
                       registry selected-context
                       :namespace "resource"
                       :name      "read"
                       :arguments (list "uri" uri)))

                    (revision (result)
                      "Return RESULT's transient revision alias."
                      (test-resource-field
                       (tool-result-content result) "Revision: "))

                    (exact-uri (result)
                       "Return the URI named by RESULT's assertion receipt."
                       (fact-resource-tests--receipt-uri result "Asserted"))

                    (edit-resource (selected-context uri alias operation)
                      "Apply one guarded fact resource OPERATION."
                      (fact-resource-tests--edit registry selected-context
                                                   :uri       uri
                                                   :revision  alias
                                                   :operation operation))

                    (store-revision ()
                      "Return the revision of the canonical fact store."
                      (knowledge-base-revision (knowledge-base-read configuration))))
             (let* ((workspace-before
                      (read-resource context "fact:workspace"))
                    (relevant-before
                      (read-resource context "fact:relevant"))
                    (global-before
                      (read-resource context "fact:global"))
                    (workspace-after
                      (read-resource switched-context "fact:workspace"))
                    (relevant-after
                      (read-resource switched-context "fact:relevant"))
                    (global-after
                      (read-resource switched-context "fact:global"))
                    (before (store-revision))
                    (stale-creation
                      (edit-resource
                       switched-context
                       "fact:workspace"                       (revision workspace-before)
                       (json-object
                         "op" "fact-assert" "title" "Rejected cross-workspace creation"
                        "content" "An alias from another workspace must be stale."))))
               (test-assert
                (and (not (string= (revision workspace-before) (revision workspace-after)))
                     (not (string= (revision relevant-before) (revision relevant-after)))
                     (not (string= (revision global-before) (revision global-after)))
                     (not (tool-result-success-p stale-creation))
                     (= before (store-revision)))
                "collection observations cannot authorize writes after a workspace switch"))
             (let* ((fixture
                      (fact-resource-tests--persist-identifier
                       configuration
                       "relevant"
                       :title   "Reserved mutation fixture"
                       :content "Canonical exact item operations must reach this fact."))
                    (uri      (resource-item-uri
                               "fact"                               (node-identifier fixture)))
                    (observed (read-resource context uri))
                    (replaced
                      (edit-resource
                       context uri (revision observed)
                       (json-object
                        "op" "fact-replace"                        "title" "Reserved mutation replacement"
                        "content" "The reserved identifier remained exact.")))
                    (forgotten
                      (and (tool-result-success-p replaced)
                           (edit-resource
                            context uri (revision (read-resource context uri))
                            (json-object "op" "fact-retract")))))
               (test-assert
                (and (tool-result-success-p replaced)
                     forgotten
                     (tool-result-success-p forgotten)
                     (null (fact-find configuration "relevant")))
                "canonical exact item URIs replace and forget reserved identifiers"))
             (let* ((workspace-read
                      (read-resource context "fact:workspace"))
                    (created
                      (edit-resource
                       context "fact:workspace"(revision workspace-read)
                       (json-object
                         "op" "fact-assert" "title" "Resource workspace fact"
                         "content" "Created through the guarded resource protocol."
                        "tags" (json-array "resource" "workspace"))))
                    (uri  (and (tool-result-success-p created)
                               (exact-uri created)))
                    (identifier
                      (and uri (fact-resource-tests--uri-identifier uri)))
                    (fact (and identifier
                                 (fact-find configuration identifier))))
               (test-assert
                (and (tool-result-success-p created)
                     uri
                     fact
                     (uiop:string-prefix-p "fact:id/"uri)
                     (string= (fact-resource-tests--uri-identifier uri)
                              (node-identifier fact))
                     (eq (fact-scope fact) ':workspace)
                     (string= (fact-workspace fact)
                              (namestring workspace))
                     (equal (fact-tags fact) '("resource" "workspace"))
                     (string= (fact-source-conversation fact)
                              "fact-resource-mutations"))
                "fact:workspace creates an attributed workspace fact")
               (let* ((replaced
                        (edit-resource
                          context uri (revision (read-resource context uri))
                          (json-object "op" "fact-replace" "title" "Resource replacement"
                                       "content" "The stable fact moved to global scope."
                                       "tags" (json-array "replacement")
                           "scope" "global")))
                      (replacement (fact-find configuration identifier)))
                 (test-assert
                  (and (tool-result-success-p replaced)
                       replacement
                       (string= (node-identifier replacement) identifier)
                       (eq (fact-scope replacement) ':global)
                       (null (fact-workspace replacement))
                       (string= (fact-source-conversation replacement)
                                "fact-resource-mutations"))
                  "fact-replace preserves stable identity and scope behavior")
                 (let* ((forgotten
                          (edit-resource
                            context uri (revision (read-resource context uri))
                            (json-object "op" "fact-retract")))
                        (history (knowledge-base-claim-history (knowledge-base-read configuration) identifier)))
                    (test-assert
                     (and (tool-result-success-p forgotten)
                          (null (fact-find configuration identifier))
                          (getf history :forgotten-at))
                     "retracting a fact removes it from the inventory and retains its tombstone"))))
             (let* ((global-read (read-resource context "fact:global"))
                    (created
                      (edit-resource
                        context "fact:global" (revision global-read)
                       (json-object
                         "op" "fact-assert" "title" "Resource global fact"
                         "content" "This guidance applies across workspaces.")))
                    (uri         (and (tool-result-success-p created)
                                      (exact-uri created)))
                    (fact
                      (and uri
                           (fact-find
                            configuration
                            (fact-resource-tests--uri-identifier uri)))))
               (test-assert
                (and (tool-result-success-p created)
                     fact
                     (eq (fact-scope fact) ':global)
                     (null (fact-workspace fact)))
                "fact:global creates a global fact from collection scope"))
             (let* ((now               1000)
                    (*knowledge-clock* (lambda () now))
                    (fixture           (fact-remember configuration :title "Stale fact fixture"
                                                      :content "Snapshot A." :source-conversation "writer-a"))
                    (identifier        (node-identifier fixture))
                    (uri               (resource-item-uri "fact" identifier))
                    (alias             (revision (read-resource context uri))))
               (incf now)
               (fact-remember configuration :identifier identifier :content "Snapshot B."
                              :source-conversation "writer-b")
               (let* ((before (store-revision))
                      (stale  (edit-resource context uri alias
                                             (json-object "op" "fact-replace" "content" "Rejected."))))
                 (test-assert (and (not (tool-result-success-p stale))
                                   (search "changed since" (tool-result-content stale))
                                   (= before (store-revision)))
                              "stale exact edits append nothing"))
               (decf now)
               (fact-remember configuration :identifier identifier :content "Snapshot A."
                              :source-conversation "writer-a")
               (test-assert
                (tool-result-success-p
                 (edit-resource context uri alias (json-object "op" "fact-replace" "content" "Accepted.")))
                "an exact ABA snapshot revives its content-addressed observation"))
             (let* ((workspace-read
                      (read-resource context "fact:workspace"))
                    (global-read (read-resource context "fact:global"))
                    (item        (first (fact-list configuration :visibility ':all)))
                    (item-uri    (resource-item-uri "fact" (node-identifier item)))
                    (item-read   (read-resource context item-uri))
                    (before      (store-revision))
                    (results
                      (list
                       (edit-resource
                         context "fact:workspace" (revision global-read)
                        (json-object
                          "op" "fact-assert" "title" "Mismatched alias"
                         "content" "This must not append."))
                       (edit-resource
                         context "fact:relevant" (revision (read-resource context "fact:relevant"))
                         (json-object "op" "fact-assert" "scope" "personal"
                                      "content" "This must not append."))
                       (edit-resource
                         context "fact:workspace" (revision workspace-read)
                         (json-object "op" "fact-retract"))
                       (edit-resource
                         context item-uri nil
                         (json-object "op" "fact-retract"))
                       (edit-resource
                         context item-uri (revision item-read)
                         (json-object "op" "fact-assert" "title" "Invalid item creation"
                                      "content" "This must not append."))
                       (edit-resource
                         context "fact:workspace" (revision workspace-read)
                        (json-object
                          "op" "fact-assert" "title" "Missing complete content")))))
               (test-assert
                (and (every (lambda (result)
                              (not (tool-result-success-p result)))
                            results)
                     (= before (store-revision)))
                "invalid fact URI-operation combinations and content append nothing"))
             (let* ((expiring
                      (fact-remember
                       configuration
                       :title   "Expiring item"
                       :content "Its resource alias will expire."
                       :tags    nil))
                    (uri      (resource-item-uri "fact" (node-identifier expiring)))
                    (observed (read-resource other-context uri))
                    (alias    (revision observed)))
               (let ((*fact-resource-maximum-observations* 1))
                 (let ((other
                         (fact-remember
                          configuration
                          :title   "Replacement observation"
                           :content "Force another fact observation." :tags nil)))
                   (read-resource
                    other-context
                    (resource-item-uri "fact" (node-identifier other))))
                 (test-assert
                  (not
                   (tool-result-success-p
                    (edit-resource
                     other-context uri alias
                     (json-object
                       "op" "fact-replace" "title" "Expired edit"
                      "content" "This must not append."))))
                  "expired fact resource aliases cannot mutate")))
             (let ((denied (edit-resource
                            unregistered-context "fact:workspace" nil
                            (json-object
                             "op" "fact-assert" "title" "Denied unregistered fact"
                             "content" "An unregistered agent cannot modify shared facts."))))
               (test-assert
                (and (not (tool-result-success-p denied))
                     (eq (tool-result-error-code denied) ':access-denied))
                "an unregistered agent cannot modify shared facts"))
             (let* ((edit-tool (tool-registry-find registry "resource" "edit"))
                    (operations
                      (json-get
                       (json-get
                        (json-get (tool-parameters edit-tool) "properties")
                        "operations")
                       "items"))
                    (variants  (json-get operations "oneOf"))
                    (fact-variants
                      (remove-if-not
                       (lambda (variant)
                         (let* ((properties (json-get variant "properties"))
                                (op         (json-get properties "op"))
                                (values     (and op (json-get op "enum"))))
                           (and values
                                (search "fact-"(aref values 0)))))
                       (coerce variants 'list))))
               (test-assert
                (and (= (length fact-variants) 3)
                     (every (lambda (variant)
                              (json-false-p (gethash "additionalProperties" variant)))
                            fact-variants))
                "resource.edit advertises three closed fact operation variants")))
          (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
   nil))

(-> test-fact-resource-filtered-read-write () null)
(defun test-fact-resource-filtered-read-write ()
  "Test that a filtered collection read provides a usable write revision."
  (let* ((base-configuration (test-configuration))
         (root               (test-configuration-root base-configuration))
         (workspace          (merge-pathnames "fact-filtered-read-write/"root))
         (configuration
           (progn
             (ensure-directories-exist (merge-pathnames "marker" workspace))
             (configuration-copy base-configuration :working-directory workspace)))
         (conversation
           (conversation-create configuration :identifier "fact-filtered-read-write"))
         (context
           (make-instance 'tool-context
                          :configuration configuration
                          :worker        nil
                          :conversation  conversation))
         (registry           (make-default-tool-registry)))
    (unwind-protect
         (let* ((matching-fact
                  (fact-remember
                   configuration
                   :title   "Matching filtered revision probe"
                   :content "needle"))
                (unmatched-fact
                  (fact-remember
                   configuration
                   :title   "Unmatched filtered revision probe"
                   :content "This fact must still affect the collection revision."))
                (read-result
                  (test-resource-call
                   registry context
                   :namespace "resource"
                   :name      "read"
                   :arguments (list "uri" "fact:workspace"                                    "query" "needle"
                                    "max-results" 10)))
                (revision
                  (test-resource-field
                   (tool-result-content read-result) "Revision: "))
                (unfiltered-result
                  (test-resource-call
                   registry context
                   :namespace "resource"
                   :name      "read"
                   :arguments (list "uri" "fact:workspace")))
                (filtered-again-result
                  (test-resource-call
                   registry context
                   :namespace "resource"
                   :name      "read"
                   :arguments (list "uri" "fact:workspace"                                    "query" "needle"
                                    "max-results" 10)))
                (write-result
                  (fact-resource-tests--edit
                   registry context
                   :uri       "fact:workspace"                   :revision  revision
                   :operation (json-object
                                "op" "fact-assert" "title" "Filtered revision probe"
                               "content" "A filtered collection observation permits a guarded write."))))
           (test-assert
            (and (tool-result-success-p read-result)
                 (search (node-identifier matching-fact)
                         (tool-result-content read-result))
                 (not (search (node-identifier unmatched-fact)
                              (tool-result-content read-result))))
            "filtered fact collection reads expose only matching facts")
           (test-assert
            (and (tool-result-success-p unfiltered-result)
                 (search (node-identifier unmatched-fact)
                         (tool-result-content unfiltered-result)))
            "unfiltered fact collection reads expose hidden facts")
           (test-assert
            (and (tool-result-success-p filtered-again-result)
                 (search (node-identifier matching-fact)
                         (tool-result-content filtered-again-result))
                 (not (search (node-identifier unmatched-fact)
                              (tool-result-content filtered-again-result))))
            "repeated filtered reads retain their requested presentation")
           (test-assert (tool-result-success-p write-result)
                        "a filtered fact collection revision permits an assertion"))
      (platform-delete-directory-tree *platform* root
                                      :validate          t
                                      :if-does-not-exist ':ignore)))
  nil)

(-> test-fact-resource-sources () null)
(defun test-fact-resource-sources ()
  "Test cited evidence and premises through fact resource edits and reads."
  (with-test-configuration (base root)
    (let* ((workspace     (merge-pathnames "sourced/" root))
           (configuration (progn
                            (ensure-directories-exist workspace)
                            (configuration-copy base :working-directory workspace)))
           (registry      (make-default-tool-registry))
           (conversation  (conversation-create configuration
                                               :identifier "fact-sources"))
           (context       (make-instance 'tool-context
                                         :configuration configuration
                                         :worker        nil
                                         :conversation  conversation))
           (notes         (test-write-text
                           (merge-pathnames "NOTES.md" workspace)
                           (format nil "Deploy with make release-prod after tagging.~%"))))
      (conversation-append-user-message
       conversation "Please always use tabs for indentation here.")
      (labels ((read-resource (uri)
                 "Read one complete fact resource."
                 (test-resource-call
                  registry context
                  :namespace "resource"
                  :name      "read"
                  :arguments (list "uri" uri)))

               (revision (result)
                 "Return RESULT's transient revision alias."
                 (test-resource-field
                  (tool-result-content result) "Revision: "))

               (edit (uri operation)
                 "Apply OPERATION to a fresh observation of URI."
                 (fact-resource-tests--edit registry context
                                              :uri       uri
                                              :revision  (revision (read-resource uri))
                                              :operation operation))

               (remember (title content &rest fields)
                 "Create a workspace fact with optional evidence FIELDS."
                 (edit "fact:workspace"
                       (apply #'json-object "op" "fact-assert" "title" title "content" content fields)))

               (created-uri (result)
                 "Return the exact URI of a created fact."
                 (fact-resource-tests--receipt-uri result "Asserted"))

               (failure-p (result text)
                 "Return true when RESULT failed and mentions TEXT."
                 (and (not (tool-result-success-p result))
                      (search text (tool-result-content result))
                      t)))
        (let* ((deploy            (remember "Deploy command"
                                            "Deploy with make release-prod."
                                            "sources"
                                            (vector (json-object "file" "NOTES.md"
                                                                 "quote" "make")
                                                    (json-object "user" "tabs"))))
               (deploy-uri        (created-uri deploy))
               (deploy-identifier (fact-resource-tests--uri-identifier deploy-uri))
               (derived           (remember "Release day"
                                            "Releases need a tag and make release-prod."
                                            "premises" (vector deploy-uri)))
               (derived-uri       (created-uri derived)))
          (test-assert (and (tool-result-success-p deploy)
                            (= 2 (length (fact-sources
                                          (fact-find configuration deploy-identifier)))))
                       "fact-assert records a verified file quote and user statement")
          (test-assert (search "sources:" (tool-result-content (read-resource deploy-uri)))
                       "an exact fact read lists its sources")
          (test-assert (and (tool-result-success-p derived)
                            (search "premises:" (tool-result-content
                                                 (read-resource derived-uri))))
                       "a premise named by its fact URI is recorded and shown")
          (test-assert (search "relied on by:" (tool-result-content
                                                (read-resource deploy-uri)))
                       "an exact fact read names the facts derived from it")
          (dolist (case
                   (list (list (remember "Wrong" "Wrong."
                                         "basis" "observation"
                                         "sources" (vector (json-object "file" "NOTES.md"
                                                                        "quote" "make release-staging")))
                               "does not occur")
                         (list (remember "Invented" "Invented."
                                         "sources" (vector (json-object "user" "always use spaces")))
                               "user's words")))
            (destructuring-bind (result text) case
              (let ((fact (fact-find configuration (fact-resource-tests--uri-identifier (created-uri result)))))
                (test-assert
                 (and (tool-result-success-p result)
                      (search text (tool-result-content result))
                      (search "Recorded as a model proposal" (tool-result-content result))
                      (null (fact-sources fact))
                      (equal (mapcar (lambda (support) (getf support :basis)) (fact-supports fact))
                             '(:model-proposal)))
                 "an unverified citation records a proposal without unsupported evidence"))))
          (dolist (case
                   (list
                    (list "a source naming two kinds"
                          (remember "Ambiguous" "Ambiguous."
                                    "sources" (vector (json-object
                                                       "file" "NOTES.md"
                                                       "url" "https://example.com")))
                          "exactly one of")
                    (list "an unknown premise"
                          (remember "Orphan" "Orphan."
                                    "premises" (vector "no-such-fact"))
                          "does not exist")))
            (destructuring-bind (label result text) case
              (test-assert (failure-p result text)
                           (format nil "~A is rejected correctively" label))))
          (test-write-text notes (format nil "Deploy with make ship.~%"))
          (test-assert (search deploy-uri (tool-result-content (read-resource derived-uri)))
                       "a derived fact links to the cited premise")
          (let* ((sources  (fact-sources (fact-find configuration deploy-identifier)))
                 (restated (edit deploy-uri (json-object "op" "fact-replace" "tags" (vector "deploy")))))
            (test-assert (and (tool-result-success-p restated)
                              (equal sources (fact-sources (fact-find configuration deploy-identifier))))
                         "replacing without sources keeps the original evidence snapshots"))
          (let ((replaced (edit deploy-uri
                                (json-object "op" "fact-replace" "title" "Deploy command"
                                             "content" "Deploy with make ship."
                                             "sources" (vector (json-object
                                                                "file" "NOTES.md"
                                                                "quote" "with make ship"))))))
            (test-assert (and (tool-result-success-p replaced)
                              (equal "with make ship"
                                     (getf (rest (first (fact-sources
                                                         (fact-find configuration deploy-identifier)))) :quote)))
                         "replacement selects the current evidence snapshot"))
          (let ((forgotten (edit deploy-uri (json-object "op" "fact-retract"))))
            (test-assert (and (tool-result-success-p forgotten)
                              (not (tool-result-success-p (read-resource deploy-uri)))
                              (search deploy-uri (tool-result-content (read-resource derived-uri))))
                         "retracting a premise does not erase the dependent's recorded link"))))))
  nil)

(-> test-fact-knowledge-resources () null)
(defun test-fact-knowledge-resources ()
  "Test typed assertion, derivation and provenance through the canonical fact resources."
  (with-test-configuration (base root)
    (let* ((workspace     (merge-pathnames "facts/" root))
           (configuration (progn
                            (ensure-directories-exist workspace)
                            (configuration-copy base :working-directory workspace)))
           (registry      (make-default-tool-registry))
           (conversation  (conversation-create configuration :identifier "fact-facts"))
           (context       (make-instance 'tool-context
                                         :configuration configuration
                                         :worker        nil
                                         :conversation  conversation))
           (schedule      (test-write-text
                           (merge-pathnames "schedule.txt" workspace)
                           (format nil "Design review at 13:00 UTC on 22 October.~%"))))
      (conversation-append-user-message conversation "It takes half an hour to get there.")
      (labels ((read-resource (uri &rest arguments)
                 "Read URI with optional ARGUMENTS and return the result."
                 (test-resource-call registry context
                                              :namespace "resource"
                                              :name      "read"
                                              :arguments (list* "uri" uri arguments)))

               (content (result)
                 "Return RESULT's text."
                 (tool-result-content result))

               (edit (operation)
                 "Apply one operation to fact:relevant against a fresh revision."
                 (fact-resource-tests--edit
                  registry context :uri "fact:relevant" :operation operation
                  :revision (test-resource-field (content (read-resource "fact:relevant")) "Revision: ")))

               (define (predicate arguments &optional key template)
                 "Return a predicate-define operation."
                 (apply #'json-object "op" "predicate-define" "predicate" predicate
                        "arguments"
                        (map 'vector (lambda (argument)
                                       (json-object "name" (first argument)
                                                    "type" (second argument)))
                             arguments)
                        (append (and key (list "key" (coerce key 'vector)))
                                (and template (list "template" template))))))
        (test-assert (search "count: 0" (content (read-resource "fact:relevant")))
                     "an empty knowledge base lists no facts")
        (dolist (operation
                 (list (define "event.start" '(("event" "entity") ("time" "instant"))
                               '("event") "{event} starts at {time}")
                       (define "event.travel" '(("event" "entity") ("duration" "duration")) '("event"))
                       (define "event.buffer" '(("event" "entity") ("duration" "duration")) '("event"))
                       (define "event.departure" '(("event" "entity") ("time" "instant"))
                               '("event") "leave for {event} at {time}")
                       (json-object "op" "fact-assert" "predicate" "event.start"
                                    "arguments" (vector "review" "2026-10-22T13:00:00Z")
                                    "sources" (vector (json-object "file" "schedule.txt" "quote" "review at 13:00")))
                       (json-object "op" "fact-assert" "predicate" "event.travel"
                                    "arguments" (vector "review" "PT30M")
                                    "sources" (vector (json-object "user" "half an hour")))
                       (json-object "op" "fact-assert" "predicate" "event.buffer"
                                    "arguments" (vector "review" "PT10M"))))
          (let ((result (edit operation)))
            (test-assert (tool-result-success-p result) (content result))))
        (test-define-rule
         configuration
         :id                  "departure"
         :premises            '(("event.start" "?event" "?start")
                                ("event.travel" "?event" "?travel")
                                ("event.buffer" "?event" "?buffer"))
         :bindings            '(("?leave" ("-" "?start" ("+" "?travel" "?buffer"))))
         :conclusion          '("event.departure" "?event" "?leave")
         :source-conversation (conversation-identifier conversation))
        (let* ((facts     (content (read-resource "fact:relevant")))
               (line      (find-if (lambda (line) (search "leave for review" line))
                                   (uiop:split-string facts :separator '(#\Newline))))
               (departure (and line (json-get (json-decode line) "id"))))
          (test-assert (and line (search "\"derived\":\"workspace departure v1\"" line)
                            (search "\"basis\":[\"observation+user-assertion+model-proposal\"]"
                                    line))
                       "the derived departure is listed with its rule and bases")
          (let ((why (content (read-resource (resource-item-uri "fact" departure)))))
            (test-assert (and (search "departure v1" why)
                              (search "schedule.txt" why)
                              (search "half an hour" why))
                         "an exact fact read explains the derivation down to its evidence")))
        (test-assert (search "event.start(event entity, time instant) v1 workspace key event"
                             (content (read-resource "fact:predicates")))
                     "fact:predicates lists the vocabulary")
        (let ((blocked (edit (json-object "op" "predicate-retire" "predicate" "event.start"))))
          (test-assert (and (not (tool-result-success-p blocked))
                            (search "uses it" (content blocked)))
                       "a predicate with a live fact or rule cannot retire"))
        (edit (define "event.old" '(("event" "entity"))))
        (let* ((asserted  (edit (json-object "op" "fact-assert" "predicate" "event.old" "arguments" #("review"))))
               (uri       (fact-resource-tests--receipt-uri asserted "Asserted"))
               (forgotten (fact-resource-tests--edit
                           registry context :uri uri :revision (test-resource-field (content (read-resource uri)) "Revision: ")
                           :operation (json-object "op" "fact-retract")))
               (retired   (fact-resource-tests--edit
                           registry context :uri "fact:relevant"
                           :operation            (json-object "op" "predicate-retire" "predicate" "event.old")))
               (base      (knowledge-base-read configuration)))
          (test-assert (and (tool-result-success-p forgotten)
                            (tool-result-success-p retired)
                            (not (search "event.old" (content (read-resource "fact:predicates"))))
                            (null (knowledge-base-schema base "event.old" :workspace (knowledge--workspace configuration)))
                            (knowledge-base-claim-history base (fact-resource-tests--uri-identifier uri)))
                       "historical references do not pin a predicate or disappear on retirement"))
        (test-assert (search "Only fact collections search"
                             (content (read-resource "fact:predicates" "query" "release")))
                     "a query on a view that cannot search is ignored with a note")
        (test-assert (search "count: 4 (showing 1;"
                             (content (read-resource "fact:relevant" "query" "review" "max-results" 1)))
                     "a query and max-results narrow the listing")
        (test-assert (search "First look: 4 facts hold now"
                             (content (read-resource "fact:changes")))
                     "the first fact:changes read records what this conversation saw")
        (test-write-text schedule
                                    (format nil "Design review at 14:00 UTC on 22 October.~%"))
        (let ((moved (edit (json-object "op" "fact-assert" "predicate" "event.start"
                                        "arguments" (vector "review" "2026-10-22T14:00:00Z")
                                        "sources" (vector (json-object
                                                           "file" "schedule.txt"
                                                           "quote" "review at 14:00"))))))
          (test-assert (tool-result-success-p moved) (content moved)))
        (let ((changes (content (read-resource "fact:changes"))))
          (test-assert (search "changed: leave for review at 2026-10-22 13:20 UTC, was leave for review at 2026-10-22 12:20 UTC"
                               changes)
                       "fact:changes reports the moved departure since the last read"))
        (test-assert (search "Nothing changed since" (content (read-resource "fact:changes")))
                     "each change is reported once")
        (dolist (case (list (list "an undefined predicate"
                                  (edit (json-object "op" "fact-assert" "predicate" "room.size"
                                                     "arguments" (vector "a" 1)))
                                  "Define predicate \"room.size\"")
                            (list "an unknown basis"
                                  (edit (json-object "op" "fact-assert" "predicate" "event.buffer"
                                                     "arguments" (vector "review" "PT5M")
                                                     "basis" "rumor"))
                                  "basis must be")))
          (destructuring-bind (label result text) case
            (test-assert (and (not (tool-result-success-p result))
                              (search text (content result)))
                         (format nil "~A fails correctively" label))))
        (flet ((asserted-bases (result)
                 "Return the bases of the supports of the claim RESULT asserted."
                 (let* ((uri   (fact-resource-tests--receipt-uri result "Asserted"))
                        (claim (fact-resource-tests--uri-identifier uri))
                        (base  (knowledge-base-read configuration)))
                   (sort (remove-duplicates
                          (mapcar (lambda (support)
                                    (getf (knowledge-base-support base support) :basis))
                                  (getf (knowledge-base-claim base claim) :supports)))
                         #'string<))))
          (let ((unretrieved (edit (json-object "op" "fact-assert" "predicate" "event.buffer"
                                                "arguments" (vector "standup" "PT5M")
                                                "basis" "observation"
                                                "sources" (vector (json-object
                                                                   "url" "https://example.com/agenda"
                                                                   "quote" "five minutes early")
                                                           (json-object "file" "schedule.txt" "quote" "UTC"))))))
            (test-assert (and (search "https://example.com/agenda was not retrieved with that text in this conversation"
                                      (content unretrieved))
                              (equal (asserted-bases unretrieved) '(:model-proposal)))
                         "a page this conversation never retrieved supports only the model's proposal"))
          (test-call-with-function-replacements
           (list (list 'web-gist--retrieve
                       (lambda (url)
                         (declare (ignore url))
                         "Agenda: be five minutes early to standup.")))
           (lambda ()
             (let* ((fetch-context (make-instance 'tool-context
                                                 :configuration configuration :worker nil
                                                 :conversation conversation :call-id "fetch-1"))
                    (result        (test-resource-call
                                    registry fetch-context
                                    :namespace "web_extra"
                                    :name      "gist"
                                    :arguments (list "url" "https://example.com/agenda"))))
               (conversation-append-tool-result conversation "fetch-1"
                                                :tool-name "web_extra.gist"
                                                :output    (tool-result-content result)
                                                :success-p (tool-result-success-p result)))))
          (let ((retrieved (edit (json-object "op" "fact-assert" "predicate" "event.buffer"
                                              "arguments" (vector "standup" "PT5M")
                                              "sources" (vector (json-object
                                                                 "url" "https://example.com/agenda"
                                                                 "quote" "five minutes early"))))))
            (test-assert (and (not (search "not retrieved" (content retrieved)))
                              (member :observation (asserted-bases retrieved)))
                         "a page retrieved in this conversation with the quoted text is an observation"))
          (let ((raised (edit (json-object "op" "fact-assert" "predicate" "event.buffer"
                                           "arguments" (vector "retro" "PT5M")
                                           "basis" "observation"
                                           "sources" (vector (json-object "user" "half an hour"))))))
            (test-assert (and (search "The user source supports it as user-assertion, not observation."
                                      (content raised))
                              (equal (asserted-bases raised) '(:user-assertion)))
                         "a requested basis never exceeds what its source establishes")))
        (let* ((result  (test-resource-call
                         registry context :namespace "resource" :name "edit"
                         :arguments (list "uri" "fact:relevant"
                                          "operations" (vector (define "batch.probe" '(("label" "string")))
                                                               (json-object "op" "fact-retract")
                                                               (json-object "op" "fact-assert" "predicate" "batch.probe"
                                                                            "arguments" (vector "probe")
                                                                            "content" "Batch successful assertion.")))))
               (defined (search "1. Defined batch.probe" (content result)))
               (failed  (search "2. Failed:" (content result)))
               (written (search "3. Asserted fact:id/" (content result))))
          (test-assert (and (tool-result-success-p result)
                            defined failed written (< defined failed written)
                            (find "Batch successful assertion." (fact-list configuration)
                                  :key #'fact-content :test #'equal))
                       "a collection batch without a revision keeps ordered successes despite an operation failure")))))
  (fact-resource-tests--check-url-receipts)
  (fact-resource-tests--check-url-receipts :long-p t)
  (fact-resource-tests--check-url-receipts :long-p t :spill-p nil)
  nil)

(-> fact-resource-tests--check-url-receipts
    (&key (:long-p boolean) (:spill-p boolean)) null)
(defun fact-resource-tests--check-url-receipts (&key long-p (spill-p t))
  "Test completed retrievals, retained quotations, authenticity, and original observation times."
  (with-test-configuration (base root)
    (let* ((configuration     (configuration-copy base :working-directory root :knowledge-mode ':active))
           (registry          (make-default-tool-registry :configuration configuration))
           (conversation      (conversation-create configuration))
           (context           (make-instance 'tool-context :configuration configuration :worker nil
                                                          :conversation conversation))
           (url               "https://example.com/ready")
           (text              (if long-p
                                  (let ((prefix "The report is ready for publication.")
                                        (suffix "The appendix is verified."))
                                    (concatenate 'string prefix
                                                 (make-string (- 9000 (length prefix) (length suffix))
                                                              :initial-element #\Space)
                                                 suffix))
                                  "The report is ready for publication."))
           (now               100000)
           (*knowledge-clock* (lambda () now)))
      (knowledge-define-schema configuration
                               (knowledge-make-schema :predicate "site.ready"
                                                      :arguments '((:name "site" :type :entity))))
      (labels ((assert-fact (&optional quote (page "page"))
                 "Assert from URL through a fresh resource revision and return its evaluated node."
                 (let* ((read   (test-resource-call registry context
                                                             :namespace  "resource"
                                                             :name       "read"
                                                              :arguments (list "uri" "fact:relevant")))
                        (source (if quote (json-object "url" url "quote" quote)
                                    (json-object "url" url)))
                        (result (test-resource-call
                                 registry context
                                 :namespace  "resource"
                                 :name       "edit"
                                  :arguments (list "uri" "fact:relevant"
                                                   "base-revision" (test-resource-field
                                                                    (tool-result-content read) "Revision: ")
                                                  "operations" (vector (json-object
                                                                        "op" "fact-assert" "predicate" "site.ready"
                                                                        "arguments" (vector page)
                                                                        "sources" (vector source)))))))
                   (test-assert (tool-result-success-p result) "the sourced assertion is recorded")
                   (view-node
                    (knowledge-view-current configuration)
                    (knowledge-claim-identifier (list "site.ready" page) :scope ':workspace
                                                :workspace                      (knowledge--workspace configuration)))))

               (retrieve (call-id &key fail-p corrupt-p)
                 "Fetch a scripted page and persist its actual result, optionally failing or corrupting it."
                 (test-call-with-function-replacements
                  (append
                   (unless spill-p
                     (list (list 'tool--spill-result-text
                                 (lambda (context name output)
                                   (declare (ignore context name output))
                                   nil))))
                   (list (list 'web-gist--retrieve
                               (lambda (requested)
                                 (test-assert (equal requested url) "the retriever receives the exact URL")
                                 (when fail-p
                                   (error 'tool-error :tool-name "web_extra.gist" :message "Unavailable."))
                                 text))))
                  (lambda ()
                    (let* ((fetch-context (make-instance 'tool-context
                                                        :configuration configuration :worker nil
                                                        :conversation conversation :call-id call-id))
                           (result        (test-resource-call registry fetch-context
                                                                       :namespace "web_extra"
                                                                       :name      "gist"
                                                                       :arguments (list "url" url))))
                      (conversation-append-tool-result
                       conversation call-id :tool-name "web_extra.gist"
                       :output                         (if corrupt-p "Different result, ready for publication." (tool-result-content result))
                       :success-p                      (tool-result-success-p result))
                      (when (and long-p (not fail-p))
                        (test-assert (and (< (length (tool-result-content result)) 8300)
                                          (not (search "The appendix is verified."
                                                       (tool-result-content result))))
                                     "the durable presentation contains only a bounded prefix and notice"))
                      result)))))
        ;; A successful write mentioning a source is not a retrieval, quoted or unquoted.
        (conversation-append-provider-item
         conversation (json-object "type" "function_call" "call_id" "write-1"
                                   "namespace" "resource" "name" "edit"
                                   "arguments" (json-encode (json-object "url" url))))
        (conversation-append-tool-result conversation "write-1" :tool-name "resource.edit"
                                         :output text :success-p t)
        (dolist (quote (list nil "ready for publication"))
          (test-assert (not (fact-observed-p (assert-fact quote)))
                       "a fact write cannot certify its own source"))
        (retrieve "failed" :fail-p t)
        (test-assert (not (fact-observed-p (assert-fact)))
                     "a failed retrieval supplies no observation")
        (retrieve "corrupt" :corrupt-p t)
        (test-assert (not (fact-observed-p (assert-fact)))
                     "a result with a different digest does not satisfy the receipt")
        (retrieve "fetched")
        (test-assert (fact-observed-p (assert-fact "ready for publication"))
                     "a completed matching retrieval supports an observation")
        (test-assert (null (fact-knowledge--url-receipt conversation url "not in the retrieved page"))
                     "the quote must occur in the identified result")
        (when long-p
          (test-assert (eql spill-p
                            (fact-observed-p
                             (assert-fact "The appendix is verified." "appendix")))
                       "a tail quotation requires verified retained overflow content")
          (test-assert (not (fact-observed-p
                             (assert-fact "characters omitted" "notice")))
                       "the presentation notice is not retrieved evidence"))
        (incf now 10)
        (test-assert (= 100000
                        (getf (fact-knowledge--url-receipt
                               conversation url "ready for publication" :configuration configuration)
                              :observed-at))
                     "receipt resolution preserves the original retrieval time")
        (setf now (+ 100001 *knowledge-url-lifetime*))
        (let* ((fact         (assert-fact "ready for publication"))
               (view         (knowledge-view-current configuration))
               (supports     (fact-supports fact))
               (observations (remove-if-not (lambda (support) (eq (getf support :basis) ':observation)) supports))
               (observation  (first observations))
               (evidence     (and observation
                                  (knowledge-base-evidence-record (knowledge-view-base view)
                                                                  (getf observation :evidence)))))
          (test-assert (and (= (length observations) 1)
                            (eq (getf observation :state) ':expired)
                            (eql (getf evidence :observed-at) 100000)
                            (eql (getf evidence :valid-until) (+ 100000 *knowledge-url-lifetime*))
                            (some (lambda (support)
                                    (and (eq (getf support :basis) ':model-proposal)
                                         (eq (getf support :state) ':current)
                                         (null (knowledge-support-evidence-identifiers support))))
                                  supports)
                            (not (fact-admissible-p view fact)))
                       "re-citing a receipt neither renews its observation nor makes the proposal admissible"))
        (retrieve "refetched")
        (let ((fact (assert-fact "ready for publication")))
          (test-assert (fact-admissible-p (knowledge-view-current configuration) fact)
                       "fetching the page again restores admissible evidence"))
        (when (and long-p spill-p)
          (let* ((receipt (fact-knowledge--url-receipt
                           conversation url "The appendix is verified." :configuration configuration))
                 (object  (rlm-context-object-find configuration
                                                   (subseq (getf receipt :content-object) 8))))
            (test-assert (= now (getf receipt :observed-at))
                         "fresh retrieval evidence has the new retrieval time")
            (with-open-file (stream (rlm-context-object-pathname object)
                                    :direction ':output :if-exists ':supersede)
              (write-string "Corrupted retained content." stream))
            (test-assert (null (fact-knowledge--url-receipt
                                conversation url "The appendix is verified."
                                :configuration configuration))
                         "corrupt retained content cannot certify a quotation"))))))
  nil)

(-> test-fact-diagnoses-resource () null)
(defun test-fact-diagnoses-resource ()
  "Test that resource.read presents visible saved diagnoses and resource.edit denies writes."
  (with-test-configuration (base root)
    (let* ((other-root    (ensure-directories-exist (merge-pathnames "other/" root)))
           (configuration (configuration-copy base :working-directory root))
           (other         (configuration-copy base :working-directory other-root))
           (registry      (make-default-tool-registry :configuration configuration))
           (context       (make-instance 'tool-context :configuration configuration :worker nil
                                                      :conversation (conversation-create configuration)))
           (hypotheses    (vector (json-object "id" "late"
                                              "predicts" #(#("report.ready" "?report"))
                                              "repair" "Refresh the report.")))
           (probes        (vector (json-object "tool" "report.status"
                                              "arguments" (json-object "report" "?report") "cost" 2))))
      (knowledge-define-schema configuration
                               (knowledge-make-schema :predicate "report.ready"
                                                      :arguments '((:name "report" :type :entity)))
                               :scope ':global)
      (dolist (entry (list (cons configuration "current-report") (cons other "other-report")))
        (knowledge-define-diagnosis (first entry) :id (rest entry) :parameters '("?report")
                                                 :hypotheses hypotheses :probes probes))
      (let* ((read (test-resource-call registry context :namespace "resource" :name "read"
                                                       :arguments '("uri" "fact:diagnoses")))
             (text (tool-result-content read)))
        (test-assert (and (tool-result-success-p read)
                          (every (lambda (part) (search part text))
                                 '("current-report" "?report" "report.ready" "Refresh the report." "report.status"))
                          (not (search "other-report" text)))
                     "the read includes the saved definition and excludes another workspace")
        (let ((edit (fact-resource-tests--edit
                     registry context :uri       "fact:diagnoses"
                                      :revision  (test-resource-field text "Revision: ")
                                      :operation (json-object "op" "fact-assert" "content" "unwritable"))))
          (test-assert (eq (tool-result-error-code edit) ':access-denied)
                       "the view does not grant fact write authority")))))
  nil)

(-> test-fact-rule-definition () null)
(defun test-fact-rule-definition ()
  "Test that resource edits publish valid rules and their schemas in one transaction."
  (with-test-configuration (base root)
    (let* ((configuration (configuration-copy base :working-directory root))
           (workspace     (knowledge--workspace configuration))
           (registry      (make-default-tool-registry :configuration configuration))
           (conversation  (conversation-create configuration))
           (context       (make-instance 'tool-context :configuration configuration :worker nil
                                                      :conversation conversation))
           (statement     "The review is drafted and its phase is pending."))
      (conversation-append-user-message conversation statement)
      (labels ((read-resource (uri)
                 "Read a fact resource through the tool registry."
                 (test-resource-call registry context :namespace "resource" :name "read" :arguments (list "uri" uri)))

               (edit (operation)
                 "Apply a fact edit against a fresh collection observation."
                 (let ((read (read-resource "fact:relevant")))
                   (fact-resource-tests--edit
                    registry context :uri "fact:relevant" :operation operation
                                     :revision (test-resource-field (tool-result-content read) "Revision: "))))

               (rule (id premise conclusion &rest fields)
                 "Return a rule-define operation with one premise."
                 (apply #'json-object "op" "rule-define" "id" id "premises" (vector premise)
                        "conclusion" conclusion fields))

               (schema (predicate &optional (type "entity"))
                 "Return a one-argument predicate proposal."
                 (json-object "predicate" predicate "arguments" (vector (json-object "name" "report" "type" type)))))
        (knowledge-define-schema configuration
                                 (knowledge-make-schema :predicate "report.draft"
                                                        :arguments '((:name "report" :type :entity))))
        (knowledge-define-schema configuration
                                 (knowledge-make-schema :predicate "report.phase"
                                                        :arguments '((:name "report" :type :entity)
                                                                     (:name "phase" :type :string))
                                                        :key       '("report")))
        (loop for (predicate arguments) in '(("report.draft" #("review"))
                                             ("report.phase" #("review" "pending")))
              for result = (edit (json-object "op" "fact-assert" "predicate" predicate "arguments" arguments
                                             "sources" (vector (json-object "user" statement))))
              do (test-assert (tool-result-success-p result) (tool-result-content result)))
        (let* ((draft    #("report.draft" "?report"))
               (sent     #("report.sent" "?report"))
               (define   (rule "send-report" draft sent "predicates" (vector (schema "report.sent"))))
               (result   (edit define))
               (facts    (tool-result-content (read-resource "fact:relevant")))
               (current  (knowledge-tests--reread configuration))
               (revision (knowledge-base-revision current)))
          (test-assert (and (tool-result-success-p result)
                            (knowledge-base-schema current "report.sent" :workspace workspace)
                            (search "workspace send-report v1" facts)
                            (search "report.sent" facts))
                       "the rule and its missing schema persist and the conclusion is derived")
          (test-assert (and (search "Derived:" (tool-result-content result))
                            (search "report.sent" (tool-result-content result))
                            (search "review" (tool-result-content result)))
                       "the rule definition reports its new conclusion in the same response")
          (let ((repeat (edit define)))
            (test-assert (and (tool-result-success-p repeat)
                              (= revision (knowledge-base-revision (knowledge-tests--reread configuration))))
                         "repeating the definition does not write another version"))
          (dolist (case (list (list (rule "invalid-rule" draft #("report.rollback" "?unbound")
                                         "predicates" (vector (schema "report.rollback")))
                                   "must be bound")
                              (list (rule "cyclic-rule" sent draft) "cycle")
                              (list (rule "conflicting-rule" draft #("report.phase" "?report" "approved"))
                                    "conflicting conclusions")
                              (list (rule "schema-overwrite" draft sent
                                          "predicates" (vector (schema "report.draft" "string")))
                                    "not replace existing")
                              (list (rule "global-rule" draft sent "scope" "global") "scope")))
            (destructuring-bind (operation reason) case
              (let* ((rejected (edit operation))
                     (after    (knowledge-tests--reread configuration)))
                (test-assert (and (not (tool-result-success-p rejected))
                                  (search reason (tool-result-content rejected) :test #'char-equal)
                                  (= revision (knowledge-base-revision after))
                                  (not (knowledge-base-rule after (gethash "id" operation) :workspace workspace))
                                  (not (knowledge-base-schema after "report.rollback" :workspace workspace)))
                             (format nil "~A is rejected without persisting changes: ~A"
                                      (gethash "id" operation) (tool-result-content rejected))))))
          (let* ((created  (edit (json-object "op" "fact-assert" "predicate" "report.draft"
                                              "arguments" #("second")
                                              "sources" (vector (json-object "user" statement)))))
                 (uri      (fact-resource-tests--receipt-uri created "Asserted"))
                 (observed (read-resource uri))
                 (replaced (fact-resource-tests--edit
                            registry context :uri uri
                            :revision             (test-resource-field (tool-result-content observed) "Revision: ")
                            :operation            (json-object "op" "fact-replace" "predicate" "report.draft"
                                                               "arguments" #("third")
                                                               "sources" (vector (json-object "user" statement)))))
                 (batch    (test-resource-call
                            registry context :namespace "resource" :name "edit"
                            :arguments (list "uri" "fact:relevant"
                                             "operations" (vector (json-object "op" "fact-retract")
                                                                  (json-object "op" "fact-assert" "predicate" "report.draft"
                                                                               "arguments" #("fourth")
                                                                               "sources" (vector (json-object "user" statement)))))))
                 (conflict (edit (json-object "op" "fact-assert" "predicate" "report.phase"
                                              "arguments" #("review" "approved")
                                              "sources" (vector (json-object "user" statement))))))
            (dolist (case (list (list created "second") (list replaced "third") (list batch "fourth")))
              (test-assert (and (tool-result-success-p (first case))
                                (search "Derived:" (tool-result-content (first case)))
                                (search "report.sent" (tool-result-content (first case)))
                                (search (second case) (tool-result-content (first case))))
                           "a typed write reports its new conclusion immediately"))
            (test-assert (search "Failed:" (tool-result-content batch))
                         "partial success retains the failed operation alongside feedback")
            (test-assert (and (tool-result-success-p conflict)
                              (search "Conflict:" (tool-result-content conflict))
                              (search "report.phase" (tool-result-content conflict)))
                         "a conflicting typed assertion reports the conflict immediately"))))))
  nil)
