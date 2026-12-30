(in-package #:autolith)

(defclass learn-tool (tool)
  ((targets
    :initarg       :targets
    :reader        learn-tool-targets
    :type          list
    :documentation "The tools offered for this request, including discovered MCP tools.")
   (procedures-p
    :initarg       :procedures-p
    :reader        learn-tool-procedures-p
    :type          boolean
    :documentation "Whether this registry permits workspace procedure calls."))
  (:documentation "A request-local catalog for discovery and direct dispatch."))

(defparameter *learn-tool-page-size* 16
  "The maximum number of full schemas to return in one discovery result.")

(defparameter *learn-tool-page-limit* 16000
  "The maximum number of characters per page. The web.run schema needs about 12,000.")

(-> learn-tool--description (list boolean) string)
(defun learn-tool--description (targets procedures-p)
  "List the names in TARGETS by namespace. Mention stored procedures if PROCEDURES-P is true."
  (let ((groups (make-hash-table :test #'equal)))
    (dolist (tool targets)
      (push (tool-name tool) (gethash (tool-namespace tool) groups)))
    (with-output-to-string (stream)
      (write-string "Look up descriptions and argument schemas. Call use directly if you know the arguments." stream)
      (dolist (namespace (sort (loop for key being the hash-keys of groups collect key) #'string<))
          (format stream "~%~A: ~{~A~^ ~}" namespace (sort (gethash namespace groups) #'string<)))
      ;; The number of procedures would change this text and invalidate the prompt cache.
      (when procedures-p
        (format stream "~%Look up procedure to list the stored procedures of this workspace.")))))

(-> make-learn-tool (tool-registry (option model-provider)) learn-tool)
(defun make-learn-tool (registry provider)
  "Capture the operations available to PROVIDER without expanding their schemas."
  (let* ((procedures-p (tool-registry-procedures-p registry))
         (targets
           (append (loop for tool in (tool-registry-tools registry)
                         unless (and (typep tool 'web-run-tool)
                                     (not (and provider (provider-standalone-web-search-endpoint provider))))
                           collect tool)
                   (mcp-tool-registry-discovered-tools registry))))
    (make-instance 'learn-tool
                   :namespace    "tool"
                   :name         "learn"
                   :targets      targets
                   :procedures-p procedures-p
                   :description  (learn-tool--description targets procedures-p)
                   :parameters
                   (tool-object-schema
                    (json-object "namespace" (tool-string-property "The namespace to inspect.")
                                 "query" (tool-string-property "Filter names and descriptions by substring.")
                                 "offset" (json-object "type" "integer" "minimum" 0
                                                       "description" "Continue at the returned next_offset."))
                    '("namespace")))))

(-> learn-tool-schemas (learn-tool) vector)
(defun learn-tool-schemas (tool)
  "Return the two standalone functions for an ordinary request."
  (vector (tool-provider-schema tool)
          (json-object "type" "function" "name" "use" "strict" (json-false)
                       "description" "Call a tool by its exact namespace.name with a JSON object of arguments."
                       "parameters"
                       (tool-object-schema
                        (json-object "name" (tool-string-property "Use namespace.name, such as resource.read, or learn for discovery.")
                                     "arguments" (json-object "type" "object" "additionalProperties" (json-boolean t)))
                        '("name" "arguments")))))

(-> learn-tool--schema (tool tool-context) json-object)
(defun learn-tool--schema (tool context)
  "Return the canonical name, documentation and argument schema for TOOL in CONTEXT."
  (let* ((agent       (tool-context-agent context))
         (declaration (tool-provider-schema tool))
         (schema      (if (and agent (typep tool 'web-run-tool))
                          (provider-request-web-run-schema (agent-provider agent) declaration)
                          declaration)))
    (json-object "name" (tool-canonical-name tool)
                 "description" (json-get schema "description")
                 "parameters" (json-get schema "parameters"))))

(defmethod tool-execute ((tool learn-tool) (context tool-context) (arguments hash-table))
  "Return one page of matching tool schemas without activating any tools."
  (let ((namespace (tool-argument arguments "namespace" :required t))
        (query     (tool-argument arguments "query"))
        (offset    (or (tool-argument arguments "offset") 0)))
    (unless (and (non-empty-string-p namespace) (typep query '(option string)) (typep offset '(integer 0)))
      (return-from tool-execute
        (tool-mechanics "Pass a namespace, an optional query string and a nonnegative integer offset."
                        :code ':invalid-arguments)))
    (learn-tool--page tool context :namespace namespace :query query :offset offset)))

(-> learn-tool--page (learn-tool tool-context &key (:namespace string) (:query (option string)) (:offset (integer 0)))
    tool-result)
(defun learn-tool--page (tool context &key namespace query offset)
  "Return the matching schemas for NAMESPACE and QUERY from OFFSET."
  (let* ((targets (append (when (and (learn-tool-procedures-p tool) (string= namespace "procedure"))
                            (procedure-tools (tool-context-configuration context)))
                          (learn-tool-targets tool)))
         (matches
           (sort (loop for target in targets
                       when (and (string= namespace (tool-namespace target))
                                 (or (not query)
                                     (search query (tool-canonical-name target) :test #'char-equal)
                                     (search query (tool-description target) :test #'char-equal)))
                         collect target)
                 #'string< :key #'tool-name))
         (count   (length matches))
         (start   (min offset count))
         (end     (min count (+ start *learn-tool-page-size*)))
         (schemas (map 'vector (lambda (target) (learn-tool--schema target context)) (subseq matches start end))))
    (learn-tool--page-result schemas start count)))

(-> learn-tool--page-result (vector (integer 0) (integer 0)) tool-result)
(defun learn-tool--page-result (schemas start count)
  "Return complete SCHEMAS from START. Include the next offset if fewer than COUNT have been returned."
  (loop for size = (length schemas) then (ceiling size 2)
        for end = (+ start size)
        for page = (json-object "total" count "tools" (subseq schemas 0 size))
        do (when (< end count)
             (setf (gethash "next_offset" page) end))
           (let ((text (json-encode page)))
             (when (<= (length text) *learn-tool-page-limit*)
               (return (tool-success text :limit *learn-tool-page-limit*))))
           (when (<= size 1)
             (let* ((schema (aref schemas 0))
                    (uri    (and *tool-result-overflow-function*
                                 (funcall *tool-result-overflow-function* (json-encode schema)))))
               (unless uri
                 (return (tool-failure "Could not store the oversized tool schema.")))
               (setf (gethash "tools" page)
                     (vector (json-object "name" (json-get schema "name") "schema_uri" uri)))
               (return (tool-success (json-encode page) :limit *learn-tool-page-limit*))))))

(-> tool-resolve-target (string list) (option tool))
(defun tool-resolve-target (name targets)
  "Return the unique target with canonical NAME. Dots can occur in either component."
  (let ((match nil))
    (dolist (target targets match)
      (when (string= name (tool-canonical-name target))
        (when match
          (error 'tool-error :message (format nil "Ambiguous tool name ~A." name)))
        (setf match target)))))

(-> learn-tool-resolve (learn-tool configuration json-object) (option tool))
(defun learn-tool-resolve (catalog configuration call)
  "Resolve CALL against CATALOG. Replace a use envelope with the exact target and its arguments."
  (let* ((direct-p (non-empty-string-p (json-get call "namespace")))
         (name     (json-get call "name"))
         (envelope (and (not direct-p) (json-string= name "use") (json-decode (json-get call "arguments"))))
         (target   (if envelope (json-get envelope "name") (function-call-canonical-name call))))
    (unless (or direct-p envelope)
      (return-from learn-tool-resolve (and (json-string= name "learn") catalog)))
    (when (and envelope
               (not (and (non-empty-string-p target) (or (position #\. target) (string= target "learn"))
                         (json-object-p (json-get envelope "arguments")))))
      (error 'tool-error :message "Pass namespace.name or learn and a JSON object of arguments to use."))
    (when (and envelope (member target '("learn" "functions.learn") :test #'string=))
      (setf (gethash "name" call) "learn"
            (gethash "arguments" call) (json-encode (json-get envelope "arguments")))
      (return-from learn-tool-resolve catalog))
    (let ((tool (or (tool-resolve-target target (learn-tool-targets catalog))
                    (when (and (learn-tool-procedures-p catalog) (uiop:string-prefix-p "procedure." target))
                      (let ((id (subseq target (length "procedure."))))
                        (tool-resolve-target target (procedure-tools configuration id)))))))
      (when envelope
        (unless tool
          (error 'tool-error :message (format nil "Unknown tool ~A." target)))
        (setf (gethash "namespace" call) (tool-namespace tool)
              (gethash "name" call)      (tool-name tool)
              (gethash "arguments" call) (json-encode (json-get envelope "arguments"))))
      tool)))
