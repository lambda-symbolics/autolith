(in-package #:autolith)

;;;; -- Papercut Resource Test Support --

(-> papercut-resource-tests/operation (string &rest t) json-object)
(defun papercut-resource-tests/operation (name &rest fields)
  "Return one JSON papercut resource operation named NAME with FIELDS."
  (apply #'json-object "op" name fields))

(-> papercut-resource-tests/persist
    (configuration non-empty-string
     &key (:title non-empty-string) (:content non-empty-string))
    papercut)
(defun papercut-resource-tests/persist (configuration identifier &key title content)
  "Persist one active report with exact IDENTIFIER for URI encoding tests."
  (let ((papercut
          (make-instance 'papercut
                         :identifier          identifier
                         :reported-at         (get-universal-time)
                         :workspace           (papercut/workspace configuration)
                         :title               title
                         :content             content
                         :source-conversation "papercut-resource-fixture")))
    (with-lock-held (*papercut-lock*)
      (papercut/transact
       configuration
       (lambda (active)
         (declare (ignore active))
         (values (list (papercut/record papercut)) nil t))))
    papercut))


;;;; -- Papercut Resource Tests --

(-> test-papercut-resources () null)
(defun test-papercut-resources ()
  "Test papercut collection and exact-item reads, edits, confinement, and schemas."
  (let* ((base-configuration (test-configuration))
         (root               (test-configuration-root base-configuration))
         (first-workspace    (merge-pathnames "papercut-first/" root))
         (configuration      (configuration-copy base-configuration :working-directory first-workspace))
         (registry           (make-default-tool-registry)))
    (ensure-directories-exist (merge-pathnames "marker" first-workspace))
    (unwind-protect
         (let* ((first-conversation
                  (conversation-create
                   configuration :identifier "papercut-resource-first"))
                (first-context
                  (make-instance 'tool-context
                                 :configuration configuration
                                 :worker        nil
                                 :conversation  first-conversation)))
           (labels ((call (context namespace name &rest arguments)
                      "Execute one papercut resource fixture call."
                      (test-resource-call
                       registry context :namespace namespace
                                        :name      name
                                        :arguments arguments))

                    (read-resource (context uri &rest arguments)
                      "Read URI for CONTEXT with optional ARGUMENTS."
                      (apply #'call context "resource" "read"
                             "uri" uri arguments))

                    (revision (result)
                      "Return RESULT's model-visible resource revision alias."
                      (test-resource-field
                       (tool-result-content result) "Revision: "))

                    (edit-resource (context uri base operation &rest more)
                      "Edit URI at BASE with OPERATION and optional extras."
                      (call context "resource" "edit"
                            "uri" uri
                            "base-revision" base
                            "operations"
                            (coerce (cons operation more) 'vector))))
             (let ((empty-read (read-resource first-context "papercut:current")))
               (test-assert (tool-result-success-p empty-read)
                            "resource.read observes the empty papercut collection")
               (test-assert
                (search "active papercuts: 0" (tool-result-content empty-read))
                "empty papercut collection rendering reports zero active items")
               (dolist (arguments '(("start-line" 99) ("line-count" 1)
                                    ("start-line" 99 "line-count" 1)))
                 (let ((window-read
                         (apply #'read-resource first-context "papercut:current" arguments)))
                   (test-assert
                    (and (tool-result-success-p window-read)
                         (equal (tool-result-content empty-read)
                                (tool-result-content window-read)))
                    "papercut collection reads ignore line windows")))
               (test-assert
                (not (tool-result-success-p
                      (read-resource first-context "papercut:other")))
                "papercut resources reject unsupported collection identifiers")
               (test-assert
                (not (tool-result-success-p
                      (read-resource first-context "papercut:id/missing")))
                "exact papercut resources reject missing active reports")
               (let* ((papercut
                        (let ((*autolith-version*               "0.49.1")
                              (*active-image-commit-identifier* "private-build-137"))
                          (papercut-report configuration :title "Resource papercut"
                                           :content             "Complete resource report content."
                                           :tool "local.fixture" :issue-kind ':performance
                                           :job-ids '("exec:19") :execution-ids '("B4JFq84")
                                           :inference-trace-ids '("trace-34"))))
                      (uri      (resource-item-uri "papercut" (papercut-identifier papercut))))
                 (let* ((item-read     (read-resource first-context uri))
                        (item-revision (revision item-read)))
                   (test-assert
                    (and (tool-result-success-p item-read)
                         (every (lambda (value) (search value (tool-result-content item-read)))
                                '("0.49.1" "private-build-137" "local.fixture" "performance"
                                  "exec:19" "B4JFq84" "trace-34"))
                         (search "Complete resource report content."
                                 (tool-result-content item-read))
                         (search "assessment: unassessed"
                                 (tool-result-content item-read)))
                    "exact papercut reads expose complete reports and assessment state")
                   (let ((window-read
                           (read-resource first-context uri "start-line" 99 "line-count" 1)))
                     (test-assert
                      (and (tool-result-success-p window-read)
                           (equal (tool-result-content item-read)
                                  (tool-result-content window-read)))
                      "exact papercut reads ignore line windows and return the full report"))
                   (test-assert
                    (not (tool-result-success-p
                          (edit-resource
                           first-context
                           "papercut:current"
                           (revision
                            (read-resource first-context "papercut:current"))
                           (papercut-resource-tests/operation
                            "papercut-assess"
                            "verdict" "worse"
                            "note" "Wrong target."))))
                    "papercut:current rejects exact-item assessment operations")
                   (let* ((worse
                            (edit-resource
                             first-context
                             uri
                             item-revision
                             (papercut-resource-tests/operation
                              "papercut-assess"
                              "verdict" "worse"
                              "note" "The attempted fix increased failures.")))
                          (worse-revision (revision worse)))
                     (test-assert
                      (and (tool-result-success-p worse)
                           (search "assessment: worse"
                                   (tool-result-content worse))
                           (search "The attempted fix increased failures."
                                   (tool-result-content worse))
                           (eq (papercut-assessment-verdict
                                (papercut-find
                                 configuration (papercut-identifier papercut)))
                               ':worse))
                      "papercut-assess appends and renders the latest outcome")
                     (test-assert
                      (not (tool-result-success-p
                            (edit-resource
                             first-context
                             uri
                             item-revision
                             (papercut-resource-tests/operation
                              "papercut-assess"
                              "verdict" "unchanged"
                              "note" "Stale assessment."))))
                      "papercut assessments require the latest item revision")
                     (let ((collection
                             (read-resource first-context "papercut:current")))
                       (test-assert
                        (and (search "assessment: worse"
                                     (tool-result-content collection))
                             (search "0.49.1" (tool-result-content collection))
                             (search *autolith-version* (tool-result-content collection))
                             (search "The attempted fix increased failures."
                                     (tool-result-content collection)))
                        "papercut collections expose unfavorable outcomes"))
                     (test-assert
                      (not (tool-result-success-p
                            (edit-resource
                             first-context
                             uri
                             worse-revision
                             (papercut-resource-tests/operation
                              "papercut-close"
                              "resolution" "Outcome remains unfavorable."))))
                      "resource closure rejects worse latest assessments")
                     (test-assert
                      (not (tool-result-success-p
                            (edit-resource
                             first-context
                             uri
                             worse-revision
                             (papercut-resource-tests/operation
                              "papercut-assess"
                              "verdict" "unknown"
                              "note" "Invalid verdict."))))
                      "resource assessments reject unknown verdicts")
                     (let* ((improved
                              (edit-resource
                               first-context
                               uri
                               worse-revision
                               (papercut-resource-tests/operation
                                "papercut-assess"
                                "verdict" "improved"
                                "note" "Follow-up confirms the fix.")))
                            (improved-revision (revision improved)))
                       (test-assert
                        (and (tool-result-success-p improved)
                             (search "assessment: improved"
                                     (tool-result-content improved)))
                        "a later improved resource assessment supersedes worse")
                       (papercut-report
                        configuration
                        :title   "Independent collection change"
                        :content "This must not stale an exact assessed report.")
                       (let ((closed
                               (edit-resource
                                first-context
                                uri
                                improved-revision
                                (papercut-resource-tests/operation
                                 "papercut-close"
                                 "resolution" "Implemented through resources."))))
                         (test-assert (tool-result-success-p closed)
                                      "improved exact papercuts may be closed")
                         (test-assert
                          (and (search *autolith-version* (tool-result-content closed))
                               (search "Implemented through resources." (tool-result-content closed)))
                          "The closure includes the release and resolution.")
                         (test-assert
                          (null (papercut-find
                                 configuration (papercut-identifier papercut)))
                          "papercut-close removes the report from active state")
                         (test-assert
                          (not (tool-result-success-p
                                (read-resource first-context uri)))
                          "closed exact papercut resources become unavailable")
                         (test-assert
                          (not (tool-result-success-p
                                (edit-resource
                                 first-context
                                 uri
                                 improved-revision
                                 (papercut-resource-tests/operation
                                  "papercut-close"
                                  "resolution" "Close twice."))))
                          "closed exact reports reject reuse of their old revision"))))))
              (let* ((identifier "custom/id å")
                     (fixture
                       (papercut-resource-tests/persist
                        configuration identifier :title   "Encoded identifier"
                                                 :content "Encoded body."))
                     (uri        (resource-item-uri "papercut" identifier))
                     (read       (read-resource first-context uri)))
                (test-assert
                  (and (tool-result-success-p read)
                      (search (papercut-title fixture) (tool-result-content read)))
                  "canonical papercut item URIs resolve persisted encoded IDs"))
              (let* ((item          (first (papercut-list configuration)))
                     (uri           (resource-item-uri "papercut" (papercut-identifier item)))
                     (base          (revision (read-resource first-context uri)))
                     (assess        (papercut-resource-tests/operation "papercut-assess"
                                                                       "verdict" "worse" "note" "Fixture"))
                     (invalid-extra
                      (edit-resource first-context uri base
                                     (papercut-resource-tests/operation "papercut-assess"
                                                                         "verdict" "worse" "note" "Fixture"
                                                                         "resolution" "Not accepted.")))
                     (invalid-count (edit-resource first-context uri base assess assess)))
                (test-assert
                 (and (not (tool-result-success-p invalid-extra))
                      (not (tool-result-success-p invalid-count)))
                 "papercut edits enforce closed variants and one operation per call"))
              (let* ((resource-edit
                       (tool-registry-find registry "resource" "edit"))
                     (operations
                       (gethash "items"
                                (gethash "operations"
                                         (gethash "properties"
                                                  (tool-parameters resource-edit)))))
                     (properties (gethash "properties" operations))
                     (names      (gethash "enum" (gethash "op" properties)))
                     (verdicts   (gethash "enum" (gethash "verdict" properties))))
                 (test-assert
                  (and (find "papercut-assess" names :test #'string=)
                       (find "papercut-close" names :test #'string=)
                       (equalp verdicts #("improved" "worse" "unchanged" "too-early"))
                       (json-false-p (gethash "additionalProperties" operations)))
                  "The closed resource.edit schema lists papercut operations and verdicts"))))
          (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
   nil))
