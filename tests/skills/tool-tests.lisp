(in-package #:autolith)

;;;; -- Skill Tool Tests --

(-> skill-tool-tests--write (pathname string string) pathname)
(defun skill-tool-tests--write (root relative-path content)
  "Write CONTENT beneath ROOT at RELATIVE-PATH and return its pathname."
  (test-write-text (merge-pathnames relative-path root) content))

(-> skill-tool-tests--call
    (tool-registry tool-context string)
    tool-result)
(defun skill-tool-tests--call (registry context name)
  "Call skill.load through REGISTRY with exact NAME."
  (tool-registry-execute-call
   registry
   (json-object
    "namespace" "skill"
    "name" "load"
    "arguments" (json-encode (json-object "name" name)))
   context))

(-> test-skill-provider-context () null)
(defun test-skill-provider-context ()
  "Test that only requests with skill.load receive the catalog."
  (with-test-configuration (configuration)
    (let* ((conversation                    (conversation-create configuration :identifier "skill-provider"))
           (registry                        (skill-augment-tool-registry (make-instance 'tool-registry)))
           (*request-context-tool-registry* registry)
           (ordinary                        (learn-tool-schemas (make-learn-tool registry nil))))
      (skill-tool-tests--write (skill-global-root configuration) "probe/SKILL.sexp"
                               (skill-tests--definition "probe" "Example skill." "Probe instructions."))
      (flet ((catalog (schemas &key compaction-p)
               (skill-context-contributor
                (make-instance 'request-context :configuration   configuration
                                                :conversation    conversation
                                                :tool-namespaces schemas
                                                :compaction-p    compaction-p))))
        (let ((entries (catalog ordinary)))
          (test-assert (and (= (length entries) 1)
                            (search "probe" (context-contribution-instruction (first entries))))
                       "An ordinary request contains the skill catalog."))
        (test-assert (null (catalog (tool-registry-provider-schemas registry)))
                     "A restricted request does not contain the catalog.")
        (test-assert (null (catalog ordinary :compaction-p t)) "A compaction request does not contain the catalog."))))
  nil)

(-> test-skill-source-resource () null)
(defun test-skill-source-resource ()
  "Test that global skill sources support validated creation and revisioned edits."
  (with-test-configuration (configuration)
    (let* ((registry     (make-default-tool-registry))
           (conversation (conversation-create configuration))
           (context      (make-instance 'tool-context :configuration configuration
                                                     :worker nil :conversation conversation :registry registry))
           (root         (skill-global-root configuration))
           (pathname     (merge-pathnames "editable/SKILL.md" root))
           (uri          "skill-source:editable")
           (initial      (skill-tests--agent-definition "editable" "An editable skill." "First body.")))
      (labels ((read-source ()
                 (test-resource-call registry context :namespace "resource" :name "read"
                                                  :arguments (list "uri" uri)))

               (revision (result)
                 (test-resource-field (tool-result-content result) "Revision: "))

               (edit (base operation)
                 (test-resource-call registry context :namespace "resource" :name "edit"
                                                  :arguments (list "uri" uri "base-revision" base
                                                                   "operations" (vector operation))))

               (create (content)
                 (test-resource-call
                  registry context :namespace "resource" :name "edit"
                  :arguments (list "uri" uri "create-new" (json-boolean t)
                                   "operations" (vector (json-object "op" "replace-empty" "content" content)))))

               (replace-line (line content)
                 (json-object "op" "replace-lines" "start-line" line "end-line" line "content" content)))
        (test-assert (and (not (tool-result-success-p (create "invalid frontmatter")))
                          (not (probe-file pathname)))
                     "invalid Markdown creation leaves no skill source")
        (test-assert (tool-result-success-p (create initial))
                     "create a validated Markdown skill without a read or a revision")
        (test-assert (not (tool-result-success-p (create (concatenate 'string initial "Other body."))))
                     "refuse to overwrite the skill in create mode")
        (let* ((read (read-source))
               (base (revision read))
               (line (position "First body." (text--split-lines initial) :test #'string=)))
          (test-assert (string= initial (uiop:read-file-string pathname)) "creation writes the supplied source")
          (test-assert (not (tool-result-success-p (edit base (replace-line 1 "invalid frontmatter"))))
                       "invalid prospective definitions are refused")
          (test-assert (string= initial (uiop:read-file-string pathname)) "validation failure preserves source")
          (let ((*workspace-file-resource-publish-function*
                  (lambda (source target)
                    (declare (ignore source))
                    (error 'file-error :pathname target))))
            (test-assert (not (tool-result-success-p (edit base (replace-line (1+ line) "Second body."))))
                         "failed atomic publication is reported"))
          (test-assert (and (string= initial (uiop:read-file-string pathname))
                            (= 1 (length (uiop:directory-files (uiop:pathname-directory-pathname pathname)))))
                       "failed publication preserves the original and removes its temporary file")
          (test-assert (tool-result-success-p (edit base (replace-line (1+ line) "Second body.")))
                       "edit an observed line using the original revision")
          (test-assert (skill-catalog-find (skill-catalog-for-configuration configuration) "editable")
                       "the edited skill is discoverable"))
        (let* ((markdown (revision (read-source)))
               (source   (skill-tests--definition "editable" "Native skill." "Native body."))
               (native   (skill-tool-tests--write root "editable/SKILL.sexp" source))
               (read     (read-source)))
          (test-assert (search "Native body." (tool-result-content read)) "native source takes precedence")
          (test-assert (not (tool-result-success-p (edit markdown (replace-line 1 "stale Markdown"))))
                       "native precedence invalidates a Markdown observation")
          (let ((line (position-if (lambda (text) (search "Native body." text)) (text--split-lines source))))
            (let ((result (edit (revision read)
                                (replace-line (1+ line) (format nil " :instructions ~S)" "New native body.")))))
              (test-assert (tool-result-success-p result)
                           (format nil "Edit and validate the native definition: ~A" (tool-result-content result)))))
          (test-assert (and (search "New native body." (uiop:read-file-string native))
                            (search "Second body." (uiop:read-file-string pathname)))
                       "editing the native source does not overwrite Markdown")))))
  nil)

(-> test-skill-load-tool () null)
(defun test-skill-load-tool ()
  "Test that each load reads the current instructions or reports a lookup or read failure."
  (with-test-configuration (configuration)
    (let* ((root     (skill-global-root configuration))
           (registry (skill-augment-tool-registry (make-instance 'tool-registry)))
           (context  (make-instance 'tool-context :configuration configuration
                                                  :conversation  (conversation-create configuration)
                                                  :worker nil :registry registry)))
      (dolist (body '("Original instructions." "Revised instructions."))
        (skill-tool-tests--write root "alpha/SKILL.sexp"
                                 (skill-tests--definition "alpha" "Example skill." body))
        (let ((result (skill-tool-tests--call registry context "alpha")))
          (test-assert (and (tool-result-success-p result) (equal (tool-result-content result) body))
                       "A new load returns the current body.")))
      (test-assert (eq (tool-result-error-code (skill-tool-tests--call registry context "Alpha"))
                       ':unknown-skill)
                   "Skill names are case-sensitive.")
      (let ((*skill-instruction-character-limit* 8))
        (test-assert (eq (tool-result-error-code (skill-tool-tests--call registry context "alpha"))
                         ':skill-read-error)
                     "An oversized skill fails at load time."))))
  nil)

(-> test-skill-description-resource () null)
(defun test-skill-description-resource ()
  "Test that skill:NAME returns the full description without the instructions."
  (with-test-configuration (configuration)
    (let* ((description (format nil "~A END-OF-DESCRIPTION"
                                (make-string 400 :initial-element #\d)))
           (registry    (make-default-tool-registry :configuration configuration))
           (context     (make-instance 'tool-context
                                       :configuration configuration
                                       :worker        nil
                                       :conversation  (conversation-create
                                                       configuration :identifier "skill-resource")
                                       :registry      registry)))
      (unwind-protect
           (flet ((read-uri (uri)
                    (tool-registry-execute-call
                     registry
                     (json-object "namespace" "resource" "name" "read"
                                  "arguments" (json-encode (json-object "uri" uri)))
                     context)))
             (skill-tool-tests--write
              (skill-global-root configuration) "long/SKILL.sexp"
              (skill-tests--definition "long" description "LONG-SKILL-BODY"))
             (let ((result (read-uri "skill:long")))
               (test-assert
                (and (tool-result-success-p result)
                     (search description (tool-result-content result))
                     (not (search "LONG-SKILL-BODY" (tool-result-content result))))
                "skill:NAME returns the whole description and no instructions"))
             (test-assert (not (tool-result-success-p (read-uri "skill:missing")))
                          "an unknown skill name fails"))
        (tool-registry-close-runtime-state registry))))
  nil)
