(in-package #:autolith)

;;;; -- Agenda Resource Test Support --

(-> agenda-resource-tests--operation (string &rest t) json-object)
(defun agenda-resource-tests--operation (name &rest fields)
  "Return one JSON agenda resource operation named NAME with FIELDS."
  (apply #'json-object "op" name fields))

(-> agenda-resource-tests--current-item (configuration) agenda-item)
(defun agenda-resource-tests--current-item (configuration)
  "Return CONFIGURATION's sole current workspace agenda item."
  (with-recursive-lock-held (*agenda-lock*)
    (let* ((record (agenda-current configuration (agenda-load configuration)))
           (items  (and record (workspace-agenda-items record))))
      (unless (= (length items) 1)
        (error "Expected one current agenda item, got ~D." (length items)))
      (first items))))


;;;; -- Agenda Resource Tests --

(-> test-agenda-resource-long-text () null)
(defun test-agenda-resource-long-text ()
  "Test that long agenda additions and replacements survive exact readback."
  (with-test-configuration (base-configuration root)
    (let* ((workspace     (merge-pathnames "agenda-long/" root))
           (configuration (configuration-copy base-configuration :working-directory workspace))
           (registry      (make-default-tool-registry))
           (context       (make-instance 'tool-context
                                         :configuration configuration
                                         :worker        nil
                                         :conversation  (conversation-create configuration)))
           (original      (format nil "  λ~%~{word~D ~}~%complete tail  "
                                  (loop for index below 120 collect index)))
           (replacement   (concatenate 'string original
                                       (make-string 700 :initial-element #\x)
                                       (string #\Newline) "replacement tail  ")))
      (ensure-directories-exist (merge-pathnames "marker" workspace))
      (flet ((call (name &rest arguments)
               (test-resource-call registry context :namespace "resource"
                                                    :name      name
                                                    :arguments arguments)))
        (let ((identifier nil))
          (dolist (text (list original replacement))
            (let* ((read      (call "read" "uri" "agenda:current"))
                   (revision  (test-resource-field (tool-result-content read) "Revision: "))
                   (operation (if identifier
                                  (agenda-resource-tests--operation
                                   "agenda-update" "id" identifier "text" text)
                                  (agenda-resource-tests--operation "agenda-add" "text" text)))
                   (edited    (call "edit" "uri" "agenda:current" "base-revision" revision
                                   "operations" (vector operation)))
                   (item      (agenda-resource-tests--current-item configuration))
                   (reread    (call "read" "uri" "agenda:current")))
              (test-assert (tool-result-success-p edited)
                           "long agenda additions and replacements succeed through resource.edit")
              (test-assert (string= text (agenda-item-text item))
                           "freshly loaded agenda text matches the complete submitted text")
              (test-assert (and (tool-result-success-p reread)
                                (search text (tool-result-content reread)))
                           "resource.read returns the complete persisted agenda text")
              (setf identifier (agenda-item-identifier item))))))))
  nil)

(-> test-agenda-resources () null)
(defun test-agenda-resources ()
  "Test agenda:current revision gating, confinement, compatibility, and schemas."
  (let* ((base-configuration   (test-configuration))
         (root                 (test-configuration-root base-configuration))
         (first-workspace      (merge-pathnames "agenda-first/" root))
         (second-workspace     (merge-pathnames "agenda-second/" root))
         (configuration        nil)
         (second-configuration nil)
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
                  (conversation-create configuration :identifier "agenda-resource-first"))
                (second-conversation
                  (conversation-create configuration :identifier "agenda-resource-second"))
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
                (moved-context
                  (make-instance 'tool-context
                                 :configuration second-configuration
                                 :worker        nil
                                 :conversation  first-conversation)))
           (labels ((call (context namespace name &rest arguments)
                      "Execute one agenda resource fixture call."
                      (test-resource-call registry context
                                                   :namespace namespace
                                                   :name      name
                                                   :arguments arguments))

                    (read-agenda (context)
                      "Read agenda:current for CONTEXT."
                      (call context "resource" "read" "uri" "agenda:current"))

                    (revision (result)
                      "Return RESULT's model-visible resource revision alias."
                      (test-resource-field
                       (tool-result-content result) "Revision: "))

                    (edit-agenda (context base operation &rest more-operations)
                      "Edit agenda:current at BASE with OPERATION and optional extras."
                      (call context "resource" "edit"
                            "uri" "agenda:current"
                            "base-revision" base
                            "operations"
                            (coerce (cons operation more-operations) 'vector))))
             (let* ((empty-read     (read-agenda first-context))
                    (empty-revision (revision empty-read)))
               (test-assert (tool-result-success-p empty-read)
                            "resource.read observes an empty current agenda")
               (test-assert
                (search "The workspace agenda is empty."
                        (tool-result-content empty-read))
                "empty agenda resource read uses the existing readable rendering")
               (test-assert
                (not (tool-result-success-p
                      (call first-context "resource" "read"
                            "uri" "agenda:other")))
                "agenda identifiers other than current fail clearly")
               (test-assert
                (not (tool-result-success-p
                      (call first-context "resource" "read"
                            "uri" "agenda:current" "start-line" 1)))
                "agenda resource reads reject workspace line windows")
               (let* ((fact
                        (fact-remember configuration
                                         :title   "Agenda resource attachment"
                                         :content "Validate stable fact links."
                                         :scope   ':workspace
                                         :tags    '("agenda-resource")))
                      (fact-id      (node-identifier fact))
                      (add-result
                        (edit-agenda
                         first-context empty-revision
                         (agenda-resource-tests--operation
                          "agenda-add"
                          "text" "Implement agenda resources"
                          "status" "doing"
                          "fact-ids" (json-array fact-id))))
                      (add-revision (revision add-result))
                      (item         (agenda-resource-tests--current-item configuration)))
                 (test-assert (tool-result-success-p add-result)
                              "agenda-add applies against an observed empty revision")
                 (test-assert
                  (and (string= (agenda-item-text item)
                                "Implement agenda resources")
                       (eq (agenda-item-status item) ':doing)
                       (equal (agenda-item-fact-identifiers item)
                              (list fact-id)))
                  "agenda-add preserves text, status, and fact validation")
                 (test-assert
                  (search (agenda-item-identifier item)
                          (tool-result-content add-result))
                  "agenda-add returns a fresh complete readable observation")
                 (test-assert
                  (not (tool-result-success-p
                        (edit-agenda
                         second-context add-revision
                         (agenda-resource-tests--operation
                          "agenda-update"
                          "id" (agenda-item-identifier item)
                          "status" "done"))))
                  "agenda revision aliases are isolated by conversation")
                 (test-assert
                  (not (tool-result-success-p
                        (edit-agenda
                         moved-context add-revision
                         (agenda-resource-tests--operation
                          "agenda-update"
                          "id" (agenda-item-identifier item)
                          "status" "done"))))
                  "agenda revision aliases cannot cross current workspaces")
                 (let* ((update-result
                          (edit-agenda
                           first-context add-revision
                           (agenda-resource-tests--operation
                            "agenda-update"
                            "id" (agenda-item-identifier item)
                            "text" "Finish agenda resource integration"
                            "status" "blocked"
                            "fact-ids" (json-array))))
                        (update-revision (revision update-result))
                        (updated         (agenda-resource-tests--current-item configuration)))
                   (test-assert (tool-result-success-p update-result)
                                "agenda-update applies one validated field set")
                   (test-assert
                    (and (string= (agenda-item-text updated)
                                  "Finish agenda resource integration")
                         (eq (agenda-item-status updated) ':blocked)
                         (null (agenda-item-fact-identifiers updated)))
                    "agenda-update changes fields and detaches facts")
                   (test-assert
                    (not (tool-result-success-p
                          (edit-agenda
                           first-context update-revision
                           (agenda-resource-tests--operation
                            "agenda-update"
                            "id" (agenda-item-identifier updated)))))
                    "agenda-update requires at least one changed field")
                   (test-assert
                    (not (tool-result-success-p
                          (edit-agenda
                           first-context update-revision
                           (agenda-resource-tests--operation
                            "agenda-remove"
                            "id" (agenda-item-identifier updated)
                            "text" "unexpected"))))
                    "agenda operations reject fields outside their closed variant")
                   (test-assert
                    (not (tool-result-success-p
                          (edit-agenda
                           first-context update-revision
                           (agenda-resource-tests--operation
                            "replace-lines"
                            "start-line" 1
                            "end-line" 1
                            "content" "wrong resource"))))
                    "agenda resources reject workspace operation variants")
                   (test-assert
                    (not (tool-result-success-p
                          (edit-agenda
                           first-context update-revision
                           (agenda-resource-tests--operation
                            "agenda-remove"
                            "id" (agenda-item-identifier updated))
                           (agenda-resource-tests--operation
                            "agenda-remove"
                            "id" (agenda-item-identifier updated)))))
                    "agenda resources accept exactly one operation per call")
                   (let ((remove-result
                           (edit-agenda
                            first-context update-revision
                            (agenda-resource-tests--operation
                             "agenda-remove"
                             "id" (agenda-item-identifier updated)))))
                     (test-assert (tool-result-success-p remove-result)
                                  "agenda-remove deletes an observed current item")
                     (test-assert
                      (search "The workspace agenda is empty."
                              (tool-result-content remove-result))
                      "agenda-remove returns a fresh empty observation"))))
               (let* ((empty-alias (revision (read-agenda first-context)))
                      (temporary-item
                        (with-recursive-lock-held (*agenda-lock*)
                          (let ((state (agenda-load configuration)))
                            (agenda-add
                             :configuration    configuration
                             :state            state
                             :text             "temporary ABA mutation"
                             :status           ':todo
                             :fact-identifiers nil)))))
                 (test-assert
                  (not (tool-result-success-p
                        (edit-agenda
                         first-context empty-alias
                         (agenda-resource-tests--operation
                          "agenda-add" "text" "stale resource mutation"))))
                  "an agenda alias is stale while the exact snapshot differs")
                 (with-recursive-lock-held (*agenda-lock*)
                   (agenda-remove configuration
                                  (agenda-load configuration)
                                  (agenda-item-identifier temporary-item)))
                 (let ((returned-alias (revision (read-agenda first-context))))
                   (test-assert
                    (string= returned-alias empty-alias)
                    "the exact returning agenda snapshot reuses its content alias"))
                 (let ((aba-edit
                         (edit-agenda
                          first-context empty-alias
                          (agenda-resource-tests--operation
                           "agenda-add" "text" "content-addressed ABA"))))
                   (test-assert
                    (tool-result-success-p aba-edit)
                    "an old alias is valid again when the exact agenda snapshot returns")
                   (let ((aba-item
                           (agenda-resource-tests--current-item configuration)))
                     (test-assert
                      (tool-result-success-p
                       (edit-agenda
                        first-context (revision aba-edit)
                        (agenda-resource-tests--operation
                         "agenda-remove" "id"
                         (agenda-item-identifier aba-item))))
                      "the ABA regression cleans up through its refreshed revision"))))
              (let* ((resource-edit
                       (tool-registry-find registry "resource" "edit"))
                     (operation-schema
                       (json-get
                        (json-get
                         (json-get (tool-parameters resource-edit) "properties")
                         "operations")
                        "items"))
                     (properties (json-get operation-schema "properties"))
                     (names      (json-get (json-get properties "op") "enum")))
                 (test-assert
                  (and (find "replace-lines" names :test #'string=)
                       (find "agenda-add" names :test #'string=)
                       (find "agenda-update" names :test #'string=)
                       (find "agenda-remove" names :test #'string=))
                  "resource.edit lists workspace and agenda operations")
                 (test-assert
                  (json-false-p (gethash "additionalProperties" operation-schema))
                  "resource.edit rejects unknown operation fields in the schema"))))
          (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
   nil))
