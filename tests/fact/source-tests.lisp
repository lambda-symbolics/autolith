(in-package #:autolith)

;;;; -- Sourced Fact Tests --

(-> fact-source-tests--workspace (configuration pathname)
    (values configuration pathname))
(defun fact-source-tests--workspace (configuration root)
  "Return CONFIGURATION working in a fresh workspace below ROOT, and that workspace."
  (let ((workspace (merge-pathnames "workspace/" root)))
    (ensure-directories-exist workspace)
    (values (fact-tests--configuration-in-workspace configuration workspace)
            workspace)))

(-> fact-source-tests--error-p (function) boolean)
(defun fact-source-tests--error-p (function)
  "Return true when FUNCTION signals a fact validation error."
  (handler-case
      (progn
        (funcall function)
        nil)
    (fact-error () t)
    (knowledge-error () t)))

(-> test-fact-source-records () null)
(defun test-fact-source-records ()
  "Test durable sources: observation, placement, replay, replacement, and validation."
  (with-test-configuration (base root)
    (multiple-value-bind (configuration workspace)
        (fact-source-tests--workspace base root)
      (let* ((notes    (test-write-text
                        (merge-pathnames "docs/notes.txt" workspace)
                        (format nil "Deploy with~%    make release-prod~%after tagging.")))
             (observed (fact-source-observe-file
                        notes
                        :quote "with make   release-prod"
                        :time  (get-universal-time)))
             (sourced  (fact-remember configuration
                                        :title    "Deploy command"
                                        :content  "Deploy with make release-prod."
                                         :sources (list observed))))
        (test-assert (equal (getf (rest observed) :path)
                            (uiop:native-namestring notes))
                     "an observed file source starts absolute")
        (let ((source (first (fact-sources sourced))))
          (test-assert (and (equal (getf (rest source) :path) "docs/notes.txt")
                            (eq (getf (rest source) :relative) t))
                       "a workspace fact records files inside it relatively")
          (test-assert (equal (fact-sources
                               (fact-find configuration (node-identifier sourced)))
                              (fact-sources sourced))
                       "sources survive a fresh read of the fact store")
          (test-assert (equal (fact-source-file-pathname
                               source (fact-workspace sourced))
                              notes)
                       "a relative source resolves against its fact's workspace"))
        (let ((kept (fact-remember configuration
                                     :identifier (node-identifier sourced)
                                     :title      "Deploy command"
                                     :content    "Deploy with make release-prod after tagging.")))
          (test-assert (equal (fact-sources kept) (fact-sources sourced))
                       "a replacement that omits sources keeps them"))
        (let ((global (fact-remember configuration
                                       :identifier (node-identifier sourced)
                                       :scope      ':global
                                       :title      "Deploy command"
                                       :content    "Deploy with make release-prod."
                                       :sources    (list observed))))
          (test-assert (let ((source (first (fact-sources global))))
                         (and (equal (getf (rest source) :path)
                                     (uiop:native-namestring notes))
                              (null (getf (rest source) :relative))))
                       "moving a fact to global scope records its files absolutely"))
        (let ((dropped (fact-remember configuration
                                        :identifier (node-identifier sourced)
                                        :title      "Deploy command"
                                        :content    "Deploy with make release-prod."
                                        :sources    nil)))
          (test-assert (null (fact-sources dropped))
                       "an explicit empty source list removes the sources"))
        (test-assert (fact-source-tests--error-p
                      (lambda ()
                        (fact-source-observe-file notes
                                                    :quote "make release-staging"
                                                    :time  (get-universal-time))))
                     "a quote absent from the file is rejected")
        (test-assert (fact-source-tests--error-p
                      (lambda ()
                        (fact-source-observe-file notes
                                                    :quote "make"
                                                    :time  (get-universal-time))))
                     "a quote too short to identify a passage is rejected")
        (test-assert (fact-source-tests--error-p
                      (lambda ()
                        (fact-source-observe-file
                         (merge-pathnames "missing.txt" workspace)
                         :time (get-universal-time))))
                     "a missing file cannot be cited"))))
  nil)

(-> test-fact-premise-records () null)
(defun test-fact-premise-records ()
  "Test derived facts: premise digests, rebinding, scope, and cycles."
  (with-test-configuration (base root)
    (multiple-value-bind (configuration workspace)
        (fact-source-tests--workspace base root)
      (declare (ignore workspace))
      (let* ((other     (fact-tests--configuration-in-workspace
                         base (merge-pathnames "other/" root)))
             (meeting   (fact-remember configuration
                                         :title   "Meeting time"
                                         :content "The review meets at 13:00."))
             (travel    (fact-remember configuration
                                         :scope   ':global
                                         :title   "Travel time"
                                         :content "The office is 30 minutes away."))
             (departure (fact-remember configuration
                                         :title    "Departure"
                                         :content  "Leave at 12:20."
                                         :premises (list (node-identifier meeting)
                                                         (node-identifier travel))))
             (foreign   (fact-remember other
                                         :title   "Elsewhere"
                                         :content "Another workspace fact.")))
        (test-assert (equal (mapcar (lambda (premise) (getf premise :digest))
                                    (fact-premises departure))
                            (list (fact-revision-digest meeting) (fact-revision-digest travel)))
                     "premises record the exact revisions they were derived from")
        (fact-remember configuration
                         :identifier (node-identifier meeting)
                         :title      "Meeting time"
                         :content    "The review meets at 14:00.")
        (test-assert (equal (getf (first (fact-premises
                                          (fact-find configuration
                                                       (node-identifier departure))))
                                  :digest)
                            (fact-content-digest "Meeting time"
                                                   "The review meets at 13:00."))
                     "replacing a premise leaves the derived fact's record unchanged")
        (let ((restated (fact-remember configuration
                                         :identifier (node-identifier departure)
                                         :title      "Departure"
                                         :content    "Leave at 13:20.")))
          (test-assert (equal (getf (first (fact-premises restated)) :digest)
                              (fact-content-digest "Meeting time"
                                                     "The review meets at 13:00."))
                       "a replacement that omits premises keeps the recorded versions"))
        (let ((rebound (fact-remember configuration
                                        :identifier (node-identifier departure)
                                        :title      "Departure"
                                        :content    "Leave at 13:20."
                                        :premises   (list (node-identifier meeting)
                                                          (node-identifier travel)))))
          (test-assert (equal (getf (first (fact-premises rebound)) :digest)
                              (fact-content-digest "Meeting time"
                                                     "The review meets at 14:00."))
                       "supplying premises again rebinds them to their current text"))
        (dolist (case
                 (list
                  (list "a missing premise"
                        (lambda ()
                          (fact-remember configuration
                                           :title "Orphan" :content "Derived from nothing."
                                           :premises (list "no-such-fact"))))
                  (list "a fact as its own premise"
                        (lambda ()
                         (fact-remember configuration
                                          :identifier (node-identifier meeting)
                                          :title      "Meeting time"
                                          :content    "Circular."
                                          :premises   (list (node-identifier meeting)))))
                  (list "a premise cycle"
                        (lambda ()
                          (fact-remember configuration
                                           :identifier (node-identifier meeting)
                                           :title      "Meeting time"
                                           :content    "Circular."
                                           :premises   (list (node-identifier departure)))))
                  (list "a global fact relying on a workspace fact"
                        (lambda ()
                         (fact-remember configuration
                                          :scope    ':global
                                          :title "Global" :content "Too broad."
                                          :premises (list (node-identifier meeting)))))
                  (list "a premise from another workspace"
                        (lambda ()
                          (fact-remember configuration
                                           :title "Mixed" :content "Wrong workspace."
                                           :premises (list (node-identifier foreign)))))))
          (destructuring-bind (label function) case
            (test-assert (fact-source-tests--error-p function)
                         (format nil "~A is rejected" label)))))))
  nil)

(-> fact-source-tests--status (configuration fact) (values keyword list))
(defun fact-source-tests--status (configuration fact)
  "Return FACT's status and evidence states from a fresh assessment pass."
  (let ((assessment (fact-assess (fact-assessor-create configuration)
                                 (fact-find configuration
                                              (node-identifier fact)))))
    (values (fact-assessment-status assessment)
            (mapcar (lambda (reason)
                      (getf reason :state))
                    (fact-assessment-reasons assessment)))))

(-> fact-source-tests--cite (configuration pathname &key (:quote (option string)) (:title string))
    fact)
(defun fact-source-tests--cite (configuration pathname &key quote title)
  "Remember a fact titled TITLE that cites PATHNAME, optionally by QUOTE."
  (fact-remember configuration
                   :title   title
                   :content (format nil "~A is documented." title)
                   :sources (list (fact-source-observe-file
                                   pathname
                                   :quote quote
                                   :time  (get-universal-time)))))

(-> fact-source-tests--shared-observations () null)
(defun fact-source-tests--shared-observations ()
  "Exercise shared reads, pass lifetime, failures, bounds and distinct evidence policies."
  (with-test-configuration (base root)
    (multiple-value-bind (configuration workspace)
        (fact-source-tests--workspace base root)
      (let* ((path     (test-write-text
                        (merge-pathnames "shared.txt" workspace) "The server listens on port 8080."))
             (source   (fact-source-observe-file path :quote "listens on port 8080" :time 1))
             (fact     (fact-remember configuration :title "Port" :content "Port 8080."
                                                       :sources (list source)))
             (evidence (knowledge-observe-file path :quote    "listens on port 8080"
                                                   :workspace (namestring workspace)))
             (reader   (symbol-function 'fact-source-read-file))
             (reads    0))
        (knowledge-define-schema configuration
                                 (knowledge-make-schema
                                  :predicate "server.port"
                                  :arguments '((:name "port" :type :string))))
        (knowledge-assert configuration '("server.port" "8080")
                          :evidence evidence :basis ':observation)
        (test-call-with-function-replacements
         (list (list 'fact-source-read-file
                     (lambda (pathname)
                       (incf reads)
                       (funcall reader pathname))))
         (lambda ()
           (dotimes (pass 2)
             (setf reads 0)
             (let ((assessor (fact-assessor-create configuration)))
               (when (zerop pass)
                 (test-write-text path "Changed surrounding prose; listens on port 8080."))
               (test-assert (eq (fact-assessment-status (fact-assess assessor fact))
                                (if (zerop pass) ':current ':stale))
                            "a fresh evidence pass detects a changed file digest")
               (test-assert (= reads 1) "each evidence pass shares one file read")
               (test-assert (if (zerop pass)
                                (view-holds (fact-assessor-view assessor) '("server.port" "8080"))
                                (null (view-holds (fact-assessor-view assessor) '("server.port" "8080"))))
                            "typed and prose facts use the same observed file revision")))
           (setf reads 0)
           (let ((assessor (fact-assessor-create configuration)))
             (fact-assess assessor fact)
             (test-assert (= reads 1) "an unchanged warm view shares its validation read"))))
        (dolist (failure '(:missing :unreadable :too-large :not-text))
          (test-call-with-function-replacements
           (list (list 'fact-source-read-file
                       (lambda (pathname)
                         (declare (ignore pathname))
                         (values nil failure))))
           (lambda ()
             (test-assert (eq (fact-source-tests--status configuration fact)
                              (if (eq failure ':missing) ':stale ':unverified))
                          "fact assessment distinguishes absent and unreadable files"))))
        (let ((sources (source-observation-context-create :file-limit 1 :character-limit 100)))
          (let ((first (source-observation-context-file sources path)))
            (test-write-text path "Different content in a later pass.")
            (test-assert (eq first (source-observation-context-file sources path))
                         "an admitted observation is never replaced in its pass")
            (test-assert (not (equal (source-observation-digest first)
                                    (source-observation-digest
                                     (source-observation-context-file
                                      (source-observation-context-create) path))))
                         "fresh contexts do not reuse earlier observations"))
          (setf reads 0)
          (test-call-with-function-replacements
           (list (list 'fact-source-read-file
                       (lambda (pathname)
                         (incf reads)
                         (funcall reader pathname))))
           (lambda ()
             (loop repeat 3
                   do (test-assert
                       (eq (source-observation-failure
                            (source-observation-context-file sources (merge-pathnames "other.txt" workspace)))
                           ':observation-limit)
                       "a full pass refuses new sources without evicting an earlier observation"))
             (test-assert (zerop reads) "count saturation never rereads a refused source")
             (test-assert (= (hash-table-count (source-observation-context-files sources)) 1)
                          "count saturation bounds retained entries"))))
        (let* ((sources (source-observation-context-create :character-limit 2))
               (first   (source-observation-context-file sources path)))
          (test-assert (and (eq (source-observation-failure first) ':observation-limit)
                            (null (source-observation-text first))
                            (zerop (source-observation-context-characters sources))
                            (eq first (source-observation-context-file sources path)))
                       "text saturation retains a stable failure without retaining oversized text")))))
  nil)

(-> test-fact-source-status () null)
(defun test-fact-source-status ()
  "Test that cited files keep, lose, or cannot confirm their facts' support."
  (fact-source-tests--shared-observations)
  (with-test-configuration (base root)
    (multiple-value-bind (configuration workspace)
        (fact-source-tests--workspace base root)
      (let* ((config-file (test-write-text
                           (merge-pathnames "config.toml" workspace)
                           (format nil "[server]~%port = 8080~%host = \"local\"~%")))
             (readme      (test-write-text
                           (merge-pathnames "README" workspace)
                           (format nil "The server listens on port 8080.~%")))
             (quoted      (fact-source-tests--cite configuration config-file
                                                     :title "Port" :quote "port = 8080"))
             (whole       (fact-source-tests--cite configuration config-file
                                                     :title "Whole file"))
             (alternatives
               (fact-remember
                configuration
                :title   "Port with two sources"
                :content "The port is 8080."
                :sources (list (fact-source-observe-file
                                config-file :quote "port = 8080" :time 1)
                               (fact-source-observe-file
                                readme :quote "listens on port 8080" :time 1))))
             (statement
               (fact-remember
                configuration
                :title   "Preference"
                :content "Prefers tabs."
                :sources (list (list :user :quote "I always want tabs, please"
                                     :conversation "c" :observed-at 1)
                               (list :url :url "https://example.com/style"
                                     :quote nil :observed-at 1))))
             (mixed
               (fact-remember
                configuration
                :title   "Port the user confirmed"
                :content "The port is 8080, as the user said."
                :sources (list (fact-source-observe-file
                                config-file :quote "port = 8080" :time 1)
                               (list :user :quote "the port is 8080"
                                     :conversation "c" :observed-at 1))))
             (plain       (fact-remember configuration
                                           :title "Plain" :content "Nothing cited.")))
        (dolist (fact (list quoted whole alternatives statement mixed plain))
          (test-assert (eq (fact-source-tests--status configuration fact) ':current)
                       (format nil "~A starts current" (fact-title fact))))
        (test-write-text config-file (format nil "# edited~%[server]~%port = 8080~%"))
        (dolist (fact (list quoted whole))
          (test-assert (eq (fact-source-tests--status configuration fact) ':stale)
                       "a file digest change makes both whole-file and quoted evidence stale"))
        (fact-remember configuration :identifier (node-identifier whole) :tags '("config"))
        (test-assert (eq (fact-source-tests--status configuration whole) ':stale)
                     "retagging does not reobserve a changed source")
        (test-assert (eq (fact-source-tests--status configuration mixed) ':current)
                     "a holding user source can still support a fact when its file source changes")
        (test-assert (eq (fact-source-tests--status configuration alternatives) ':current)
                     "a second holding file source keeps a fact current")
        (delete-file readme)
        (let ((assessment (fact-assess (fact-assessor-create configuration) alternatives)))
          (test-assert (and (eq (fact-assessment-status assessment) ':stale)
                            (search "config.toml" (fact-assessment-summary assessment))
                            (search "README" (fact-assessment-summary assessment)))
                       "a fact with no holding alternatives names both failed sources"))
        (with-open-file (stream config-file :direction ':output :if-exists ':supersede
                                            :element-type '(unsigned-byte 8))
          (write-sequence (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(#xff #xfe #x00))
                          stream))
        (test-assert (eq (fact-source-tests--status configuration quoted) ':unverified)
                     "an unreadable cited file leaves its fact unverified"))))
  nil)

(-> test-fact-premise-status () null)
(defun test-fact-premise-status ()
  "Test that derived facts follow their premises' changes and staleness."
  (with-test-configuration (base root)
    (multiple-value-bind (configuration workspace)
        (fact-source-tests--workspace base root)
      (let* ((schedule  (test-write-text
                         (merge-pathnames "schedule.txt" workspace)
                         (format nil "Review at 13:00 in room 4.~%")))
             (meeting   (fact-source-tests--cite configuration schedule
                                                   :title "Meeting" :quote "Review at 13:00"))
             (travel    (fact-remember configuration
                                         :title "Travel" :content "30 minutes to the office."))
             (departure (fact-remember configuration
                                         :title "Departure" :content "Leave at 12:20."
                                         :premises (list (node-identifier meeting)
                                                         (node-identifier travel))))
             (reminder  (fact-remember configuration
                                         :title "Reminder" :content "Set an alarm for 12:10."
                                         :premises (list (node-identifier departure)))))
        (test-assert (eq (fact-source-tests--status configuration reminder) ':current)
                     "a chain of derived facts starts current")
        (test-write-text schedule (format nil "Review at 14:00 in room 4.~%"))
        (dolist (fact (list departure reminder))
          (test-assert (eq (fact-source-tests--status configuration fact) ':stale)
                       "staleness propagates through the premise chain"))
        (test-write-text schedule (format nil "Review at 13:00 in room 4.~%"))
        (test-assert (eq (fact-source-tests--status configuration reminder) ':current)
                     "restoring the cited file revision restores the chain")
        (fact-remember configuration
                         :identifier (node-identifier travel)
                         :title "Travel" :content "45 minutes to the office.")
        (test-assert (equal (multiple-value-list
                             (fact-source-tests--status configuration departure))
                            '(:stale (:changed)))
                     "a replaced premise makes the derived fact stale")
        (fact-remember configuration
                         :identifier (node-identifier departure)
                         :title "Departure" :content "Leave at 12:20."
                         :tags       '("travel"))
        (test-assert (equal (multiple-value-list
                             (fact-source-tests--status configuration departure))
                            '(:stale (:changed)))
                     "retagging a stale derived fact does not make it current")
        (fact-remember configuration
                         :identifier (node-identifier departure)
                         :title "Departure" :content "Leave at 12:05."
                         :premises   (list (node-identifier meeting)
                                           (node-identifier travel)))
        (test-assert (eq (fact-source-tests--status configuration departure) ':current)
                     "rebinding the premises after recomputing makes it current")
        (fact-forget configuration (node-identifier meeting))
        (test-assert (equal (multiple-value-list
                             (fact-source-tests--status configuration departure))
                            '(:stale (:missing)))
                     "a forgotten premise makes the derived fact stale")
        (let ((assessor (fact-assessor-create configuration)))
          (test-assert (equal (mapcar #'node-identifier
                                      (fact-assessor-dependents
                                       assessor (node-identifier departure)))
                              (list (node-identifier reminder)))
                       "dependents are the facts derived directly from a fact")))))
  nil)

(-> fact-source-tests--recall (configuration conversation)
    (values (option context-contribution) list))
(defun fact-source-tests--recall (configuration conversation)
  "Resolve one request for CONVERSATION and return its fact advice and events."
  (let* ((*context-contributors*        nil)
         (*context-resolver*            (cl-llm-provider-api:make-context-resolver))
         (*context-last-deliveries*     (make-hash-table :test #'equal))
         (*context-last-delivery-order* nil)
         (events                        nil))
    (register-context-contributor "related-facts" 'fact-related-context :source ':built-in)
    (let ((delivery (context-resolve-request configuration conversation #())))
      (context-delivery-notify delivery (lambda (event)
                                          (push event events)))
      (values (find "related-facts" (context-delivery-contributions delivery)
                    :key  #'context-contribution-identifier
                    :test #'string=)
              events))))

(-> test-fact-recall-status () null)
(defun test-fact-recall-status ()
  "Test stale recalled facts and their delivered identifiers."
  (with-test-configuration (base root)
    (multiple-value-bind (configuration workspace)
        (fact-source-tests--workspace base root)
      (let* ((conversation (conversation-create configuration))
             (notes        (test-write-text
                            (merge-pathnames "NOTES.md" workspace)
                            (format nil "Deploy with make release-prod after tagging.~%"))))
        (fact-remember configuration
                         :title   "Deploy approvals"
                         :content "Deploys need one approval.")
        (conversation-append-user-message conversation "how do I deploy?")
        (multiple-value-bind (plain events)
            (fact-source-tests--recall configuration conversation)
          (test-assert (and plain
                            (not (search "\"status\"" (context-contribution-evidence plain)))
                            (not (search "Entries with a status"
                                         (context-contribution-instruction plain)))
                            (zerop (fact-context-event-stale-count (first events))))
                       "facts without evidence are recalled exactly as before"))
        (fact-remember configuration
                         :title   "Deploy command"
                         :content "Deploy with make release-prod."
                         :sources (list (fact-source-observe-file
                                         notes :quote "make release-prod" :time 1)))
        (test-write-text notes (format nil "Deploy with make ship.~%"))
        (multiple-value-bind (advice events)
            (fact-source-tests--recall configuration conversation)
          (let ((text (context-contribution-evidence advice)))
            (test-assert (and (search "\"status\":\"stale\"" text) (search "NOTES.md" text))
                         "a stale recalled fact names its changed source"))
          (test-assert (and (= (fact-context-event-count (first events)) 2)
                            (= (fact-context-event-stale-count (first events)) 1)
                            (zerop (fact-context-event-unverified-count (first events))))
                       "the presentation event counts the stale fact"))
        (multiple-value-bind (advice events)
            (fact-source-tests--recall configuration conversation)
          (let* ((event  (first events))
                 (ids    (fact-context-event-identifiers event))
                 (details
                   (let ((received nil))
                     (funcall
                      (agent--provider-event-callback
                       (make-instance 'callback-agent-observer
                                      :status-callback
                                      (lambda (status data)
                                        (when (eq status ':related-facts)
                                          (setf received data)))))
                      event)
                     received))
                 (notice (application--related-facts-notice
                          (getf details :count) :ids (getf details :ids))))
            (test-assert (equal ids (getf details :ids))
                         "the observer forwards delivered fact references")
            (test-assert (equal ids (fact-context-contribution-identifiers advice))
                         "delivery preserves the recalled fact identities")
            (test-assert (= (length ids) (fact-context-event-count event))
                         "each delivered fact has a visible reference")
            (dolist (id ids)
              (multiple-value-bind (resolved status)
                  (fact-resolve configuration id)
                (test-assert (and (search id (terminal--spans-text notice)) resolved (eq status ':found))
                             "each reference in the notice resolves to a recalled fact")
                (test-assert
                  (find (list ':insert (format nil "(fact ~S)" id)) notice
                       :test #'equal
                       :key  (lambda (span)
                               (when (termdown:widget-p span)
                                 (termdown:widget-action span))))
                 "each recalled fact has an executable click-to-insert lookup"))))))))
  nil)

(-> fact-source-tests--text ((or string list)) string)
(defun fact-source-tests--text (entry)
  "Return the plain text of a transcript ENTRY."
  (if (stringp entry)
      entry
      (terminal--spans-text entry)))

(-> test-fact-commands () null)
(defun test-fact-commands ()
  "Test (facts), (fact), and (forget) as a person uses them."
  (with-test-configuration (base root)
    (multiple-value-bind (configuration workspace)
        (fact-source-tests--workspace base root)
      (let* ((conversation (conversation-create configuration))
             (application  (make-instance 'application
                                          :configuration configuration
                                          :conversation  conversation)))
        (test-assert (search "no facts are recorded"
                             (fact-source-tests--text (application-facts-entry application)))
                     "the terminal lists an empty inventory")
        (let* ((notes       (test-write-text (merge-pathnames "NOTES.md" workspace)
                                             (format nil "Deploy with make release-prod after tagging.~%")))
               (identifiers (list "abcd1111-0000-4000-8000-000000000000"
                                  "abcd2222-0000-4000-8000-000000000000"))
               (deploy      nil)
               (style       nil))
          (test-call-with-function-replacements
           (list (list 'fact--generate-identifier
                       (lambda (configuration active)
                         (declare (ignore configuration active))
                         (pop identifiers))))
           (lambda ()
             (setf deploy (fact-remember configuration :title "Deploy command"
                                         :content             "Deploy with make release-prod."
                                         :sources             (list (fact-source-observe-file
                                                                     notes :quote "make release-prod" :time 1)))
                   style  (fact-remember configuration :title "Indentation" :content "Use tabs."))))
          (let* ((release     (fact-remember configuration :title "Release day"
                                             :content             "Tag, then make release-prod."
                                             :premises            (list (node-identifier deploy))))
                 (deploy-uri  (resource-item-uri "fact" (node-identifier deploy)))
                 (style-uri   (resource-item-uri "fact" (node-identifier style)))
                 (release-uri (resource-item-uri "fact" (node-identifier release)))
                 (ambiguity   (fact-source-tests--text (application-fact-entry application "abcd"))))
            (test-assert (and (search "ambiguous" ambiguity)
                              (search deploy-uri ambiguity) (search style-uri ambiguity))
                         "an ambiguous prefix offers canonical exact links")
            (test-write-text notes (format nil "Deploy with make ship.~%"))
            (let ((listing   (fact-source-tests--text (application-facts-entry application)))
                  (filtered  (fact-source-tests--text (application-facts-entry application :query "tabs?")))
                  (explained (fact-source-tests--text (application-fact-entry application deploy-uri)))
                  (derived   (fact-source-tests--text (application-fact-entry application release-uri))))
              (test-assert (and (search "Deploy command" listing) (search "Release day" listing)
                                (search "Indentation" filtered) (not (search "Deploy command" filtered)))
                           "terminal inventory can be narrowed by query")
              (test-assert (and (search "status: stale" explained)
                                (search "file NOTES.md" explained)
                                (search "make release-prod" explained)
                                (search release-uri explained)
                                (search deploy-uri derived))
                           "exact terminal inspection shows evidence in both directions"))
            (let ((forgotten (fact-source-tests--text (application-fact-forget-entry application deploy-uri))))
              (test-assert (and (search "forgot" forgotten) (search release-uri forgotten)
                                (null (fact-find configuration (node-identifier deploy))))
                           "forgetting an exact fact identifies its dependent")))))))
  nil)

(-> test-fact-premise-export () null)
(defun test-fact-premise-export ()
  "Test that a workspace export carries the global facts its facts rely on."
  (with-test-configuration (base root)
    (with-test-configuration (target target-root)
      (let* ((source      (test-data-transfer--workspace
                           base (merge-pathnames "project/" root)))
             (notes       (test-write-text
                           (merge-pathnames "project/NOTES.md" root)
                           (format nil "Deploy with make release-prod after tagging.~%")))
             (policy      (fact-remember source :scope ':global
                                           :title      "Release policy"
                                           :content    "Releases happen on Tuesdays."))
             (calendar    (fact-remember source :scope ':global
                                           :title      "Release calendar"
                                           :content    "Next release is on Tuesday."
                                           :premises   (list (node-identifier policy))))
             (plan        (fact-remember source
                                           :title    "Release plan"
                                           :content  "Tag on Monday with make release-prod."
                                           :sources  (list (fact-source-observe-file
                                                            notes :quote "make release-prod" :time 1))
                                           :premises (list (node-identifier calendar))))
             (path        (merge-pathnames "workspace.sexp" root))
             (destination (merge-pathnames "moved/" target-root)))
        (fact-remember source :scope ':global
                         :title "Unrelated" :content "Not a dependency.")
        (test-assert (= (getf (data-export path
                                           :workspace     (config :working-directory source)
                                           :configuration source)
                              :facts)
                        3)
                     "the export includes the premise chain and nothing unrelated")
        (test-write-text (merge-pathnames "NOTES.md" destination)
                         (format nil "Deploy with make release-prod after tagging.~%"))
        (data-import path :workspace (namestring destination) :configuration target)
        (let ((relocated (test-data-transfer--workspace target destination)))
          (test-assert (eq (fact-source-tests--status relocated plan) ':current)
                       "an imported workspace fact finds its relative source and premises")))))
  nil)
