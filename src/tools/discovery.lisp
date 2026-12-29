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

(-> learn-tool--description (list (integer 0)) string)
(defun learn-tool--description (targets procedure-count)
  "List the names in TARGETS by namespace and summarize the procedure catalog."
  (let ((groups (make-hash-table :test #'equal)))
    (dolist (tool targets)
      (push (tool-name tool) (gethash (tool-namespace tool) groups)))
    (when (plusp procedure-count)
      (push (format nil "~D procedures" procedure-count) (gethash "procedure" groups)))
    (with-output-to-string (stream)
      (write-string "Look up descriptions and argument schemas. Call use directly if you know the arguments." stream)
      (dolist (namespace (sort (loop for key being the hash-keys of groups collect key) #'string<))
          (format stream "~%~A: ~{~A~^ ~}" namespace (sort (gethash namespace groups) #'string<))))))

(-> make-learn-tool (configuration tool-registry (option model-provider)) learn-tool)
(defun make-learn-tool (configuration registry provider)
  "Capture the operations available to PROVIDER without expanding their schemas."
  (let* ((procedures-p (typep (tool-registry-find registry "procedure" "run") 'procedure-run-tool))
         (discovered   (mcp-tool-registry-discovered-tools registry))
         (targets
           (append (loop for tool in (tool-registry-tools registry)
                         unless (or (typep tool '(or mcp-search-tool mcp-call-tool mcp-provider-tool procedure-run-tool))
                                    (and (typep tool 'web-run-tool)
                                         (not (and provider (provider-standalone-web-search-endpoint provider)))))
                           collect tool)
                   discovered)))
    (make-instance 'learn-tool
                   :namespace    "tool"
                   :name         "learn"
                   :targets      targets
                   :procedures-p procedures-p
                   :description  (learn-tool--description targets (if procedures-p (procedure-tool-count configuration) 0))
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
                        (json-object "name" (tool-string-property "The full name, such as resource.read.")
                                     "arguments" (json-object "type" "object" "additionalProperties" (json-boolean t)))
                        '("name" "arguments")))))

(-> learn-tool--schema (tool) json-object)
(defun learn-tool--schema (tool)
  "Return the canonical name, documentation and argument schema of TOOL."
  (let ((schema (if (typep tool 'web-run-tool)
                    (web-run-provider-schema)
                    (tool-provider-schema tool))))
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
         (schemas (map 'vector #'learn-tool--schema (subseq matches start end))))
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

(-> learn-tool-resolve (learn-tool configuration json-object) (option tool))
(defun learn-tool-resolve (catalog configuration call)
  "Resolve CALL against CATALOG. A procedure name can contain additional dots."
  (let ((namespace (json-get call "namespace"))
        (name      (json-get call "name")))
    (cond
      ((not (non-empty-string-p namespace))
       (and (json-string= name "learn") catalog))
      (t
       (or (find (function-call-canonical-name call) (learn-tool-targets catalog)
                 :key #'tool-canonical-name :test #'string=)
           (and (learn-tool-procedures-p catalog) (string= namespace "procedure")
                (find name (procedure-tools configuration name) :key #'tool-name :test #'string=)))))))

(-> tool-use-unwrap (json-object) (option string))
(defun tool-use-unwrap (call)
  "Replace a bare use envelope in CALL with the canonical call. Return a problem on malformed input."
  (when (and (not (non-empty-string-p (json-get call "namespace")))
             (json-string= (json-get call "name") "use"))
    (let* ((envelope  (json-decode (json-get call "arguments")))
           (name      (json-get envelope "name"))
           (arguments (json-get envelope "arguments"))
           (dot       (and (stringp name) (position #\. name))))
      (cond
        ((and dot (< 0 dot (1- (length name))) (json-object-p arguments) (= 2 (hash-table-count envelope)))
         (remhash "responses_wire_name" call)
         (setf (gethash "namespace" call) (subseq name 0 dot)
               (gethash "name" call)      (subseq name (1+ dot))
               (gethash "arguments" call) (json-encode arguments))
         nil)
        (t
         "Pass name as namespace.name and arguments as a JSON object to use.")))))
