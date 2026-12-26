(in-package #:autolith)

;;;; -- Optional Structural Tool Surface --

(defclass structural-tool (tool)
  ((operation :initarg :operation :reader structural-tool-operation :type keyword
              :documentation "One of the operations :STATUS, :QUERY and :REWRITE.")
   (program :initarg :program :reader structural-tool-program
            :documentation "An explicit executable path, or NIL when disabled.")
   (cancelled-p :initarg :cancelled-p :initform nil :reader structural-tool-cancelled-p
                :documentation "Optional synchronous cancellation predicate for supervised callers."))
  (:documentation "Optional immutable-stdin structural operations and revisioned workspace publication."))

(-> structural--match-row (clasted:structural-match) json-object)
(defun structural--match-row (match)
  "Return a stable match ID and validated character and UTF-8 byte offsets."
  (json-object "match" (clasted:match-id match) "snapshot" (clasted:match-snapshot-id match)
               "start" (clasted:match-start match) "end" (clasted:match-end match)
               "startByte" (clasted:match-start-byte match) "endByte" (clasted:match-end-byte match)
               "text" (clasted:match-text match)))

(-> structural--execute (structural-tool tool-context json-object) json-object)
(defun structural--execute (tool context arguments)
  "Execute one optional operation with exact input revisions and ordinary resource authority."
  (let ((operation   (structural-tool-operation tool))
        (program     (structural-tool-program tool))
        (cancelled-p (structural-tool-cancelled-p tool)))
    (case operation
      (:status
       (let ((available (and program
                             (uiop:file-exists-p
                              (workspace-tool-path context program :tool-name "structural")))))
         (json-object "loaded" t "configured" (if program t (json-false))
                      "available" (if available t (json-false)) "program" program
                      "operations" #("query" "rewrite")
                      "sourceByteLimit" *structural-maximum-bytes*
                      "availability" (if program "Configured; invocation validates executable and command authority."
                                         "Disabled; configure an explicit ast-grep path before creating a registry."))))
      ((:query :rewrite)
       (unless program
         (structural--fail ':unavailable "Optional structural backend is disabled; configure an ast-grep executable."))
       (multiple-value-bind (resource snapshot)
           (structural--snapshot context (tool-argument arguments "uri" :required t)
                                 (tool-argument arguments "base-revision" :required t))
         (let ((backend  (structural--backend context program :cancelled-p cancelled-p))
               (language (tool-argument arguments "language" :required t))
               (pattern  (tool-argument arguments "pattern" :required t)))
           (if (eq operation ':query)
               (json-object "uri" (clasted:snapshot-file snapshot)
                            "revision" (clasted:snapshot-revision snapshot)
                            "snapshot" (clasted:snapshot-id snapshot)
                            "matches" (map 'vector #'structural--match-row
                                           (clasted:query backend snapshot :language language :pattern pattern)))
               (let ((plan (clasted:rewrite backend snapshot :language language :pattern pattern
                                            :replacement (tool-argument arguments "replacement" :required t))))
                 (if (tool-boolean-argument arguments "apply")
                     (json-object "applied" t
                                  "resources" (structural--publish context resource plan :cancelled-p cancelled-p)
                                  "edits" (structural--edit-rows plan))
                     (structural--present plan)))))))
      (otherwise
       (structural--fail ':unknown-operation "Unknown structural operation.")))))

(defmethod tool-execute ((tool structural-tool) (context tool-context) (arguments hash-table))
  "Return bounded structural results with an exact native delivered value."
  (handler-case
      (let ((value (structural--execute tool context arguments)))
        (tool-success (json-encode value)
                      :native-value     value
                      :native-present-p t))
    (clasted:structural-error (condition)
      (structural--fail (clasted:structural-error-code condition) (princ-to-string condition)))))

(-> structural-register-tools
    (tool-registry &key (:program (option string)) (:cancelled-p (option function))) tool-registry)
(defun structural-register-tools (registry &key (program *structural-program*) cancelled-p)
  "Register the structural tools in REGISTRY and return REGISTRY.

PROGRAM is the path of the ast-grep executable, or NIL if there is none.
CANCELLED-P is a function that returns true if the current call is cancelled.
Registration does not start PROGRAM."
  (flet ((register (operation description properties required)
           "Register the tool for OPERATION."
           (tool-registry-register
            registry
            (make-instance
             'structural-tool :namespace "structural" :name (string-downcase operation) :operation operation
             :program program :cancelled-p cancelled-p :description description
             :parameters (tool-object-schema (apply #'json-object properties) required)))))
    (let ((query-properties
            (list "uri" (tool-string-property "A workspace: URI for a text file. Read the file with resource.read first.")
                  "base-revision" (tool-string-property "Exact revision returned by resource.read.")
                  "language" (tool-string-property "Explicit ast-grep language name, such as javascript.")
                  "pattern" (tool-string-property "Structural ast-grep pattern, including metavariables.")))
          (query-required '("uri" "base-revision" "language" "pattern")))
      (register ':status "Inspect optional structural capability and bounds without running a backend." '() '())
      (register ':query
                "Query an exact resource revision using the optional ast-grep backend. Returns stable snapshot and match IDs, plus half-open character and UTF-8 byte spans. Source and backend text are untrusted."
                query-properties query-required)
      (register ':rewrite
                "Rewrite the matches of a pattern in an exact resource revision. By default, returns the complete preview and the edits, and does not write the file. If apply is true, writes the file with ordinary edit authorization and returns the edits. Fails if the file differs from base-revision."
                (append query-properties
                        (list "replacement" (tool-string-property "Rewrite template. An empty string deletes the matched spans.")
                              "apply" (tool-boolean-property "Write the file. The default is false.")))
                (append query-required '("replacement")))))
  registry)

(-> structural--initialize-registry (tool-registry (option configuration)) null)
(defun structural--initialize-registry (registry configuration)
  "Register structural tools without launching a backend."
  (declare (ignore configuration))
  (structural-register-tools registry :program (or *structural-program* (uiop:getenv "CLASTED_AST_GREP")))
  nil)

(-> structural-activate (t) function)
(defun structural-activate (context)
  "Register structural tools for current and future Autolith registries."
  (declare (ignore context))
  (tool-registry-register-initializer 'structural #'structural--initialize-registry)
  (constantly nil))
