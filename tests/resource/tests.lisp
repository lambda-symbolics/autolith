(in-package #:autolith)

;;;; -- Resource Protocol Fixtures --

(defclass test-resource (resource)
  ((identifier
    :initarg       :identifier
    :reader        test-resource-identifier
    :type          non-empty-string
    :documentation "The identifier resolved by a test resolver.")
   (marker
    :initarg       :marker
    :reader        test-resource-marker
    :type          keyword
    :documentation "The resolver marker retained by this fixture."))
  (:documentation "A resource used to test registry dispatch."))

(defclass test-unimplemented-edit-resource (resource)
  ()
  (:documentation "An edit-capable resource with no model edit implementation."))

(defmethod resource-capabilities ((resource test-unimplemented-edit-resource) context)
  "Advertise editing without supplying the model-facing adapter."
  (declare (ignore resource context))
  '(:edit))

(defclass test-resource-resolver (resource-resolver)
  ((marker
    :initarg       :marker
    :reader        test-resource-resolver-marker
    :type          keyword
    :documentation "The marker copied into resolved test resources.")
   (last-context
    :initform      nil
    :accessor      test-resource-resolver-last-context
    :type          t
    :documentation "The exact authority context received by the last resolution."))
  (:documentation "A resolver recording explicit context for protocol tests."))

(defmethod resource-resolver-edit-schema ((resolver test-resource-resolver))
  "Return the operation used by the resource dispatch fixture."
  (declare (ignore resolver))
  (values '("fixture") nil))

(defmethod resource-resolver-resolve
    ((resolver test-resource-resolver) identifier context)
  "Resolve IDENTIFIER while retaining the exact test authority CONTEXT."
  (setf (test-resource-resolver-last-context resolver) context)
  (make-instance 'test-resource
                 :uri        (format nil "~A:~A"
                                     (resource-resolver-scheme resolver)
                                     identifier)
                 :identifier identifier
                 :marker     (test-resource-resolver-marker resolver)))

(defmethod resource-capabilities ((resource test-resource) context)
  "Permit fixture reads and edits under any test CONTEXT."
  (declare (ignore resource context))
  '(:read :edit))

(defmethod resource-tool-read
    ((resource test-resource) (tool resource-read-tool)
     (context tool-context) (arguments hash-table))
  "Return fixture content through generic model-facing resource dispatch."
  (declare (ignore tool))
  (tool-success
   (format nil "read ~A at ~A in ~A"
           (test-resource-identifier resource)
           (tool-argument arguments "start-line")
           (conversation-identifier (tool-context-conversation context)))))

(defmethod resource-tool-edit
    ((resource test-resource) (tool resource-edit-tool)
     (context tool-context) (arguments hash-table))
  "Return fixture edit arguments through generic model-facing resource dispatch."
  (declare (ignore tool context))
  (tool-success
   (format nil "edited ~A from ~A with ~D operations"
           (test-resource-identifier resource)
           (tool-argument arguments "base-revision")
           (length (tool-argument arguments "operations")))))


;;;; -- Resource Protocol Tests --

(-> test-resource-protocol () null)
(defun test-resource-protocol ()
  "Exercise per-agent resolver ownership and generic library tool dispatch."
  (let* ((first-tools  (make-instance 'tool-registry))
         (second-tools (make-instance 'tool-registry)))
    (test-assert
     (not (eq (tool-registry-resource-registry first-tools)
              (tool-registry-resource-registry second-tools)))
     "resource resolver registries remain isolated per agent tool registry"))
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (registry      (make-default-tool-registry))
         (resolver      (make-instance 'test-resource-resolver
                                       :scheme "test"
                                       :marker ':tool-dispatch))
         (conversation
           (conversation-create configuration :identifier "resource-dispatch"))
         (context       (make-instance 'tool-context
                                       :configuration configuration
                                       :worker        nil
                                       :conversation  conversation)))
    (unwind-protect
         (progn
           (test-assert
            (handler-case
                (resource-tool-edit
                 (make-instance 'test-unimplemented-edit-resource :uri "unimplemented:item")
                 (tool-registry-find registry "resource" "edit")
                 context (json-object))
              (resource-operation-unsupported ()
                t))
            "unimplemented edits signal unsupported before parsing arguments")
           (resource-registry-register
            (tool-registry-resource-registry registry) resolver)
           (dolist (uri '("missing-separator" "unknown:item"))
             (let ((result
                     (tool-registry-execute-call
                      registry
                      (json-object "namespace" "resource" "name" "read"
                                   "arguments"
                                   (json-encode (json-object "uri" uri)))
                      context)))
               (test-assert (not (tool-result-success-p result))
                            "generic URI failures cross the tool boundary")))
           (let ((result
                   (tool-registry-execute-call
                    registry
                    (json-object
                     "namespace" "resource"
                     "name" "read"
                     "arguments"
                     (json-encode
                      (json-object "uri" "test:alpha" "start-line" 7)))
                    context)))
             (test-assert
              (and (tool-result-success-p result)
                   (string= (tool-result-content result)
                            "read alpha at 7 in resource-dispatch"))
              "resource.read dispatches registered schemes through resource methods"))
           (let ((result
                   (tool-registry-execute-call
                    registry
                    (json-object
                     "namespace" "resource"
                     "name" "edit"
                     "arguments"
                     (json-encode
                      (json-object
                       "uri" "test:alpha"
                       "base-revision" "fixture-revision"
                       "operations" (vector (json-object "op" "fixture")))))
                    context)))
             (test-assert
              (and (tool-result-success-p result)
                   (string= (tool-result-content result)
                            "edited alpha from fixture-revision with 1 operations"))
              "resource.edit dispatches registered schemes through resource methods"))
           (test-assert (eq (test-resource-resolver-last-context resolver) context)
                        "resource tool dispatch preserves the exact authority context"))
      (tool-registry-close-runtime-state registry)
      (platform-delete-directory-tree *platform* root
                                      :validate          t
                                      :if-does-not-exist ':ignore)))
  nil)

(-> test-resource-tool-descriptions-follow-registry () null)
(defun test-resource-tool-descriptions-follow-registry ()
  "Test that resolver registration updates the resource tool descriptions and edit schema."
  (let* ((registry (make-resource-registry))
         (schema   (tool-object-schema (json-object) '()))
         (read     (make-instance 'resource-read-tool
                                  :namespace         "resource"
                                  :name              "read"
                                  :description       "Read a model-addressable resource."
                                  :parameters        schema
                                  :resource-registry registry))
         (edit     (make-instance 'resource-edit-tool
                                  :namespace         "resource"
                                  :name              "edit"
                                  :description       "Edit a model-addressable resource."
                                  :resource-registry registry)))
    (resource-registry-register
     registry (make-instance 'workspace-file-resolver :scheme "workspace"))
    (resource-registry-register
     registry (make-instance 'channel-resolver :scheme "channel"))
    (test-assert (and (search "workspace:PATH" (tool-description read))
                      (search "channel:current" (tool-description read)))
                 "the read description documents every registered scheme")
    (test-assert (not (search "agenda:" (tool-description read)))
                 "the read description omits unregistered schemes")
    (test-assert (and (search "replace-lines(start-line, end-line, content)" (tool-description edit))
                      (not (search "channel:" (tool-description edit))))
                 "the edit description documents only editable schemes")
    (flet ((operation-properties ()
             "Return the properties of one operation in the current edit schema."
             (let* ((parameters (json-get (tool-provider-schema edit) "parameters"))
                    (operations (json-get (json-get parameters "properties") "operations")))
               (json-get (json-get operations "items") "properties"))))
      (resource-registry-register
       registry (make-instance 'agenda-resolver :scheme "agenda"))
      (test-assert (and (search "agenda:current" (tool-description read))
                        (search "agenda-add(text)" (tool-description edit)))
                   "a scheme registered later joins both descriptions")
      (let ((properties (operation-properties)))
        (test-assert (and (find "agenda-update" (json-get (json-get properties "op") "enum") :test #'equal)
                          (= (json-get (json-get properties "fact-ids") "maxItems") *agenda-item-fact-limit*))
                     "the provider schema publishes the new agenda operation and its fact limit"))
      (resource-registry-register
       registry (make-instance 'fact-resolver :scheme "fact" :knowledge-p nil))
      (let ((premises (json-get (operation-properties) "premises")))
        (test-assert (and (equal (json-get (json-get premises "items") "type") "string")
                          (= (json-get premises "maxItems") *fact-premise-count-limit*))
                     "the plain fact resolver publishes a bounded list of premise IDs"))
      (resource-registry-register
       registry (make-instance 'fact-resolver :scheme "fact" :knowledge-p t))
      (let ((properties (operation-properties)))
        (test-assert (and (find "rule-define" (json-get (json-get properties "op") "enum") :test #'equal)
                          (json-value-equal-p (json-get (json-get properties "premises") "items") (json-object)))
                     "replacing the fact resolver publishes rule operations and structured premises"))))
  nil)
