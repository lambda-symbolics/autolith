(in-package #:autolith)

;;;; -- Default Tool Set --

(-> default-tools--register
    (tool-registry list &key (:correction-metadata-p boolean)) tool)
(defun default-tools--register (registry specification &key (correction-metadata-p t))
  "Create and register one default tool with optional correction metadata."
  (destructuring-bind
      (class namespace name description parameters
       &rest initialization-arguments)
      specification
    (when correction-metadata-p
      (setf (gethash "corrects_previous" (json-get parameters "properties"))
            (tool-boolean-property "Set true if correcting the preceding tool call.")))
    (tool-registry-register
     registry
     (apply #'make-instance
            class
            :namespace              namespace
            :name                   name
            :description            description
            :parameters             parameters
             :correction-metadata-p correction-metadata-p
            initialization-arguments))))

(-> default-tools--worker-host-tools-property () json-object)
(defun default-tools--worker-host-tools-property ()
  "Return the explicit bounded worker callback capability schema."
  (json-object
   "type" "array"
   "items" (json-object "type" "string" "minLength" 1)
   "maxItems" 64
   "description" "Supply exact host tool names to allow callbacks. The original authority applies."))

(-> default-tools--required-form-schema (string) json-object)
(defun default-tools--required-form-schema (description)
  "Return a closed schema containing FORMS, compilation mode, REPL, and async policy."
  (let ((properties
          (json-object
           "forms" (tool-forms-property description)
           "compile" (tool-boolean-property
                      "Compile before executing; defaults to false.")
           "repl" (tool-string-property
                   "The persistent REPL name; defaults to default.")
            "host-tools" (default-tools--worker-host-tools-property)
           "async" (tool-boolean-property
                    "Run as a background job. Defaults to false."))))
    (tool-object-schema properties '("forms"))))

(-> default-tools--lisp-system-schema () json-object)
(defun default-tools--lisp-system-schema ()
  "Return the shared schema for loading a system or running its tests."
  (tool-object-schema
   (json-object
    "system" (tool-string-property "The ASDF system name.")
    "asd" (tool-string-property
            "The path to the exact ASD file.")
    "repl" (tool-string-property
            "The persistent REPL name; defaults to default.")
    "async" (tool-boolean-property
              "Run as a background job. Defaults to false."))
   '("system")))

(-> default-tools--lisp-repl-control-schema
    (&key (:include-image boolean))
    json-object)
(defun default-tools--lisp-repl-control-schema (&key include-image)
  "Return the shared schema for named REPL lifecycle operations."
  (let ((properties
          (json-object
           "repl" (tool-string-property
                   "The persistent REPL name; defaults to default."))))
    (when include-image
      (setf (gethash "image" properties)
            (tool-string-property
             "The pristine or saved worker image; defaults to pristine.")))
    (tool-object-schema properties nil)))

(-> default-tools--resource-operation-schema (&key (:knowledge-p boolean)) json-object)
(defun default-tools--resource-operation-schema (&key (knowledge-p t))
  "Return the closed resource.edit operation schema for KNOWLEDGE-P."
  (labels ((line-property ()
             "Return the schema of a positive original line number."
             (json-object "type" "integer" "minimum" 1))

           (anchor-property ()
             "Return the schema of a four-digit hexadecimal anchor."
             (json-object "type" "string" "pattern" "^[0-9A-Fa-f]{4}$"))

           (string-property ()
             "Return the schema of a string."
             (json-object "type" "string"))

           (enum-property (values)
             "Return the schema of a string in VALUES."
             (json-object "type" "string" "enum" (coerce values 'vector)))

           (array-property (items &optional maximum)
             "Return the array schema for ITEMS and optional MAXIMUM."
             (let ((schema (json-object "type" "array" "items" items)))
               (when maximum
                 (setf (gethash "maxItems" schema) maximum))
               schema)))
    (let ((bases      '("observation" "user-assertion" "assumption" "model-proposal"))
          (properties
            (json-object
             "op" (enum-property
                   (append '("replace-lines" "delete-lines" "insert-before" "insert-after" "replace-empty"
                             "scratchpad-delete" "agenda-add" "agenda-update" "agenda-remove"
                             "fact-assert" "fact-replace" "fact-retract" "papercut-assess" "papercut-close")
                           (when knowledge-p
                             '("predicate-define" "predicate-retire" "rule-define" "contract-define"
                               "contract-retire" "diagnosis-retire"))))
             "start-line" (line-property)
             "end-line" (line-property)
             "line" (line-property)
             "start-anchor" (anchor-property)
             "end-anchor" (anchor-property)
             "anchor" (anchor-property)
             "content" (string-property)
             "id" (string-property)
             "text" (string-property)
             "status" (enum-property '("todo" "doing" "blocked" "done" "note"))
             "fact-ids" (array-property (string-property) *agenda-item-fact-limit*)
             "title" (string-property)
             "tags" (array-property
                     (json-object "type" "string" "minLength" 1 "maxLength" *fact-tag-limit*)
                     *fact-tag-count-limit*)
             "scope" (enum-property '("personal" "global" "workspace"))
             "sources" (array-property
                        (tool-object-schema
                         (json-object "file" (string-property) "url" (string-property)
                                      "user" (string-property) "quote" (string-property))
                         nil)
                        *fact-source-count-limit*)
             "premises" (if knowledge-p
                            (array-property (json-object))
                            (array-property (string-property) *fact-premise-count-limit*))
             "reason" (string-property)
             "verdict" (enum-property '("improved" "worse" "unchanged" "too-early"))
             "note" (string-property)
             "diagnostic" (default-tools--diagnostic-property)
             "resolution" (string-property))))
      (when knowledge-p
        (setf (gethash "predicate" properties) (string-property)
              (gethash "arguments" properties) (array-property (json-object))
              (gethash "key" properties) (array-property (string-property))
              (gethash "template" properties) (string-property)
              (gethash "description" properties) (string-property)
              (gethash "guards" properties) (array-property (json-object))
              (gethash "bindings" properties) (array-property (json-object))
              (gethash "conclusion" properties) (array-property (json-object))
              (gethash "predicates" properties) (array-property (json-object "type" "object"))
              (gethash "tool" properties) (string-property)
              (gethash "when" properties) (json-object "type" "object")
              (gethash "requires" properties) (array-property (json-object))
              (gethash "effects" properties) (array-property (json-object))
              (gethash "observes" properties) (array-property (json-object))
              (gethash "accepts" properties) (array-property (enum-property bases))
              (gethash "negated" properties) (json-object "type" "boolean")
              (gethash "basis" properties) (enum-property bases)
              (gethash "valid-from" properties) (string-property)
              (gethash "valid-until" properties) (string-property)
              (gethash "support" properties) (string-property)))
      (tool-object-schema properties '("op")))))

(-> default-tools--register-workspace (tool-registry &key (:knowledge-p boolean)) tool-registry)
(defun default-tools--register-workspace (registry &key (knowledge-p t))
  "Register the default resource and image-inspection tools in REGISTRY.

KNOWLEDGE-P enables proposition proofs and structured views in fact: resources."
  (tool-registry-describe-namespace
   registry "resource"
   "Revision-gated observation and structured editing of model-addressable resources.")
  (tool-registry-describe-namespace
   registry "fs"
   "Local image inspection.")
  (let ((resource-registry (tool-registry-resource-registry registry)))
    (resource-registry-register
     resource-registry
     (make-instance 'workspace-file-resolver :scheme "workspace"))
    (resource-registry-register
     resource-registry
     (make-instance 'scratchpad-resolver :scheme "scratchpad"))
    (resource-registry-register
     resource-registry
     (make-instance 'agenda-resolver :scheme "agenda"))
    (resource-registry-register
     resource-registry
     (make-instance 'fact-resolver :scheme "fact" :knowledge-p knowledge-p))
    (resource-registry-register
     resource-registry
     (make-instance 'papercut-resolver :scheme "papercut"))
    (resource-registry-register
     resource-registry
     (make-instance 'inference-trace-resolver :scheme "inference"))
    (resource-registry-register
     resource-registry
     (make-instance 'context-object-resolver :scheme "context"))
    (resource-registry-register
     resource-registry
     (make-instance 'channel-resolver :scheme "channel"))
    (resource-registry-register
     resource-registry
     (make-instance 'shell-log-resolver :scheme "shell-log"))
    (dolist
        (specification
         (list
          (list
           'resource-read-tool
           "resource" "read"
           "Read a model-addressable resource."
           (tool-object-schema
            (json-object
             "uri" (tool-string-property
                    "A resource URI, SCHEME:IDENTIFIER with a listed scheme, or a native file path; a relative path without a scheme means workspace:PATH.")
             "start-line" (tool-integer-property
                           "The first line to return, starting at 1. This option is ignored on fact resources and rejected on other resources without line windows.")
             "line-count" (tool-integer-property
                             "The number of lines requested. The default is 400 and the maximum is 1000. Only lines listed in the Visible lines field can be edited. This option is ignored on fact resources and rejected on other resources without line windows.")
             "byte-offset" (tool-integer-property
                            "Zero-based byte offset for a shell-log: range or search page; defaults to 0.")
             "byte-count" (tool-integer-property
                           "Raw bytes in a shell-log: range; default and maximum 4096. Larger values return 4096 bytes with a note; continue from the reported next byte offset.")
             "start-sequence" (tool-integer-property
                                "The first durable record sequence a channel history window returns; without it the window ends at the newest record.")
             "record-count" (tool-integer-property
                              "How many records a channel history window returns; default 20, maximum 200.")
             "query" (tool-string-property
                          "A fact or channel history query, a definition name or selector, or literal shell-log: text.")
              "max-results" (tool-integer-property
                              "The result limit for facts, definitions, channel history, or shell-log: search (maximum 50)."))
            '("uri"))
           :resource-registry resource-registry)
          (list
           'resource-edit-tool
           "resource" "edit"
            "Edit a resource. Read docs/agent-reference/tools.org under the source root for operation signatures."
            (tool-object-schema
             (json-object
              "uri" (json-object "type" "string")
              "base-revision" (tool-string-property "Use the revision from resource.read. Omit for writable fact collections.")
              "operations" (json-object
                            "type" "array"
                            "minItems" 1
                            "items" (default-tools--resource-operation-schema
                                     :knowledge-p knowledge-p)))
             '("uri" "operations"))
           :resource-registry resource-registry)
          (list
           'fs-view-image-tool
           "fs" "view-image"
           "View one local PNG, JPEG, GIF, or WebP image when visual inspection is needed; the image is returned directly to the model. Read source, text, HTML, PDF, and other files through resource.read instead. Paths outside the workspace and source roots require full-access approval. Save screenshots and renders into the workspace to avoid that approval."
           (tool-object-schema
            (json-object
             "path" (tool-string-property
                     "The image path, absolute or workspace-relative. Paths outside the workspace and source roots require full-access approval."))
            '("path")))))
      (default-tools--register registry specification)))
  registry)

(-> default-tools--register-shell (tool-registry) tool-registry)
(defun default-tools--register-shell (registry)
  "Register external commands and supported owner-local reusable shells."
  (tool-registry-describe-namespace registry "shell"
                                    "Authorized external commands, defaulting to the workspace directory.")
  (let* ((supported-p (platform-shell-sessions-p *platform*))
         (pool        (when supported-p
                        (or (tool-registry-runtime-binding registry 'shell-session-pool)
                            (tool-registry-bind-runtime registry 'shell-session-pool
                                                        (make-instance 'shell-session-pool)))))
         (description "Run one authorized external command, synchronously or as an inspectable job. Retain private raw output and return exit/status metadata, a bounded head/tail preview, and shell-log: references for later ranges or search. Use PowerShell syntax on Windows and POSIX shell syntax elsewhere.")
         (properties
           (json-object
            "command" (tool-string-property "The shell command line to execute.")
            "description" (tool-string-property "An optional short description used to label the live command row.")
            "directory" (tool-string-property "The working directory; defaults to the workspace.")
            "separate-output" (tool-boolean-property "Capture stdout/stderr separately; defaults to false (merged output). Separate streams have no reconstructed interleaving.")
            "async" (tool-boolean-property "Run as a background job and return at once. In the primary session its completion wakes you, so do not poll it. Defaults to false."))))
    (when supported-p
      (setf (gethash "session" properties)
            (tool-string-property "Optional owner-local persistent shell name. Variables, functions and cwd survive commands. After exit or cancellation, explicitly shell.reset before reuse.")
            (gethash "directory" properties)
            (tool-string-property "The working directory; defaults to the workspace, or the current named shell directory.")
            description (concatenate 'string description
                                     " Supply session to reuse one shell process; omit it for a one-shot command.")))
    (default-tools--register
     registry (list 'shell-run-tool "shell" "run" description
                    (tool-object-schema properties '("command")) :session-pool pool))
    (when supported-p
      (dolist (operation '(:sessions :reset :close))
        (default-tools--register
         registry
         (list 'shell-session-tool "shell" (string-downcase (symbol-name operation))
               (ecase operation
                 (:sessions
                  "List this agent's named shell sessions, live/dead state and current directories.")
                 (:reset
                  "Stop and replace one named shell. Discard variables/functions and recreate it in the workspace or supplied directory.")
                 (:close
                  "Stop and forget one named shell and all its descendant processes."))
               (if (eq operation ':sessions)
                   (tool-object-schema (json-object) nil)
                   (tool-object-schema
                    (if (eq operation ':reset)
                        (json-object "session" (tool-string-property "The owner-local shell name.")
                                     "directory" (tool-string-property "The initial working directory; defaults to the workspace."))
                        (json-object "session" (tool-string-property "The owner-local shell name.")))
                    '("session")))
               :operation operation :session-pool pool)))))
  registry)

(-> default-tools--register-web (tool-registry) tool-registry)
(defun default-tools--register-web (registry)
  "Register the web search and web page retrieval tools in REGISTRY."
  (default-tools--register
   registry
   (list
    'web-run-tool
    "web" "run"
    *web-run-description*
     (web-run-parameters))
    ;; The subscription backend validates this provider-reserved schema exactly.
   :correction-metadata-p nil)
  (default-tools--register
   registry
   (list
    'web-gist-tool
    "web_extra" "gist"
    "Retrieve one HTML, Markdown, or plain-text page over HTTP or HTTPS, following redirects. HTML is converted to Markdown; Markdown and plain text are returned as text. Supply a known URL from the user or search results. JSON responses, such as REST API replies, are refused, so fetch those with shell.run instead."
    (web-gist-parameters)))
  registry)

(-> default-tools--register-search (tool-registry worker) tool-registry)
(defun default-tools--register-search (registry worker)
  "Register indexed workspace search tools using WORKER in REGISTRY."
  (tool-registry-describe-namespace
   registry "search"
   "Fast indexed workspace path and content discovery through fff.")
  (dolist
      (specification
       (list
        (list
         'search-files-tool
         "search" "files"
         "Fuzzy-search indexed workspace file paths. Use a short one- or two-term topic, filename, or path query."
         (tool-object-schema
          (json-object
           "query" (tool-string-property
                    "A short fuzzy filename, topic, or path query.")
           "page" (tool-integer-property
                   "Zero-based result page; default 0.")
           "max-results" (tool-integer-property
                          "Results per page from 1 to 100; default 20."))
          '("query"))
         :engine worker)
        (list
         'search-glob-tool
         "search" "glob"
         "Filter indexed workspace paths with one literal glob such as **/*.lisp."
         (tool-object-schema
          (json-object
           "pattern" (tool-string-property
                      "One literal glob matched against workspace-relative paths.")
           "page" (tool-integer-property
                   "Zero-based result page; default 0.")
           "max-results" (tool-integer-property
                          "Results per page from 1 to 100; default 20."))
          '("pattern"))
         :engine worker)
        (list
         'search-content-tool
         "search" "content"
           "Search indexed workspace contents. Provide exactly one of query or patterns. Path filters go in constraints, for example '*.lisp src/ docs/ !tests/'."
         (let ((schema
                 (tool-object-schema
                  (json-object
                   "query" (tool-string-property
                              "Search text. One path filter may be written inline, for example '*.lisp symbol'; put several in constraints. A Lisp special variable name such as *limit* is searched as text.")
                   "patterns" (json-object
                               "type" "array"
                               "description" "Non-empty literal alternatives searched in one pass."
                               "minItems" 1
                               "items" (json-object "type" "string"
                                                    "minLength" 1))
                   "mode" (json-object
                           "type" "string"
                           "enum" #("plain" "regex" "fuzzy")
                           "description" "Single-query matching mode; default plain.")
                   "constraints" (tool-string-property
                                    "Optional space-separated path filters. Directories and file paths are alternatives, as are *.ext filters, and !filters exclude, so '*.lisp src/ tests/ !tests/fixtures/' searches Lisp files under src/ or tests/ outside tests/fixtures/. A file path must name an existing file. Valid with query or patterns.")
                   "file-offset" (tool-integer-property
                                  "Pagination cursor from next-file-offset; default 0.")
                   "max-results" (tool-integer-property
                                  "Target number of matches per page, from 1 to 100; default 20. All retained matches for a file appear on the same page, so the total may exceed this target by up to max-matches-per-file.")
                   "max-matches-per-file" (tool-integer-property
                                           "Matches retained per file from 1 to 100; default 20. The result names files that had more.")
                   "context" (tool-integer-property
                              "Lines before and after each match from 0 to 10; default 0."))
                  nil)))
           (setf (gethash "oneOf" schema)
                 (vector
                  (json-object "type" "object" "required" #("query"))
                  (json-object "type" "object" "required" #("patterns"))))
           schema)
         :engine worker)))
    (default-tools--register registry specification))
  registry)

(-> default-tools--register-papercut (tool-registry) tool-registry)
(defun default-tools--register-papercut (registry)
  "Register the model-facing papercut report tool in REGISTRY."
  (default-tools--register
   registry
   (list
    'papercut-report-tool
    "papercut" "report"
    "Report a concrete defect or repeated friction in the running Autolith harness or its tools that prevents reliable work. Not for project source bugs or test, build, or CI failures, even when developing Autolith itself: record those in the task plan or agenda, or a project tracker only when authorized. A project failure alone is not evidence of a harness defect. Do not use this for routine progress or ordinary uncertainty. Include enough diagnostic context for the user to understand and reproduce the problem. Report each problem once: Autolith compares the report with the active papercuts of this workspace and answers with the existing report instead of recording a repeat, and the acknowledgement stays in the conversation."
    (tool-object-schema
     (json-object
      "title" (tool-string-property
                "A concise description of the problem, at most 200 characters.")
      "content" (tool-string-property
                  "The complete private local report for the user, at most 8000 characters.")
      "diagnostic" (default-tools--diagnostic-property)
      "issue-kind" (cl-llm-provider-api:provider-enum-schema
                    '("broken_tool" "misleading_success" "authorization" "performance" "other")
                    "Explicit issue category; omit when unknown.")
      "tool" (tool-string-property "Affected builtin tool name; omit when unknown."))
     '("title" "content"))))
  registry)

(-> default-tools--register-agenda (tool-registry) tool-registry)
(defun default-tools--register-agenda (registry)
  "Register workspace agenda transport in REGISTRY."
  (tool-registry-describe-namespace
   registry "agenda"
   "Short persistent tasks and notes keyed by workspace directory.")
  (default-tools--register
   registry
   (list
    'agenda-transport-tool
    "agenda" "transport"
    "Enumerate or inspect workspace agendas, or copy or move one agenda to an existing workspace directory. Move rekeys an agenda after its repository changes location."
    (tool-object-schema
     (json-object
      "operation" (json-object
                   "type" "string"
                   "enum" #("workspaces" "view" "copy" "move")
                   "description" "workspaces lists known keys; view reads one; copy merges into a target while retaining the source; move merges and removes the source key.")
      "source-directory" (tool-string-property
                          "The source workspace key. Required for view, copy, and move; it may name a repository path that no longer exists.")
      "target-directory" (tool-string-property
                          "An existing destination workspace for copy or move; defaults to the current workspace."))
     '("operation"))))
  registry)

(-> default-tools--register-procedure (tool-registry) tool-registry)
(defun default-tools--register-procedure (registry)
  "Register the tools defining and running procedures in REGISTRY."
  (tool-registry-describe-namespace
   registry "procedure"
   "Lisp functions that are stored in the workspace and run in the active image.")
  (default-tools--register
   registry
   (list 'procedure-define-tool
         "procedure" "define"
          "Define or replace a procedure of the workspace. Procedures are Common Lisp LAMBDA forms that have keyword parameters, documentation strings and bodies. Procedure bodies run in the AUTOLITH package of the active image. They can contain any Lisp. Call tools as functions with keyword arguments, such as (resource.read :uri \"workspace:README.org\"). Tool functions return the result text. They signal TOOL-ERROR if a call fails. Active procedures are listed in the request context."
         (tool-object-schema
          (json-object
           "id" (tool-string-property
                 "The name of the procedure. The name contains lowercase letters, digits, hyphens and dots.")
           "source" (tool-string-property
                     "The LAMBDA form, such as (lambda (&key quarter) \"Write the report of QUARTER.\" ...)."))
          '("id" "source"))))
  (default-tools--register
   registry
   (list 'procedure-run-tool
         "procedure" "run"
         "Call a procedure with keyword arguments. The tool calls have the permissions of this conversation. The result contains the values and the output of the procedure."
         (tool-object-schema
          (json-object
           "id" (tool-string-property "The name of the procedure.")
           "arguments" (json-object "type" "object"
                                    "description" "The keyword arguments by name, such as {\"quarter\": \"q3\"}."))
          '("id"))))
  registry)

(-> default-tools--register-diagnosis (tool-registry) tool-registry)
(defun default-tools--register-diagnosis (registry)
  "Register the tool testing hypotheses with probes in REGISTRY."
  (tool-registry-describe-namespace
   registry "diagnosis"
   "Use facts and probe calls to distinguish causes.")
  (let ((pattern-array
          (json-object "type" "array"
                       "items" (json-object "type" "array"
                                            "items" (json-object
                                                     "description" "A predicate, then values or parameters such as ?service.")
                                            "description" "One fact pattern, or [\"not\", PATTERN]."))))
    (default-tools--register
     registry
     (list 'diagnosis-run-tool
           "diagnosis" "run"
            "Test up to 4 hypotheses against known facts and up to 3 tool probes. Use contracts to observe probe results. Report deciding facts and surviving possibilities. See docs/agent-reference/knowledge.org under the source root."
           (tool-object-schema
            (json-object
             "diagnosis" (tool-string-property "The name of a saved diagnosis to run.")
             "bindings" (json-object "type" "object"
                                       "description" "The values of the diagnosis parameters.")
             "hypotheses" (json-object
                           "type" "array"
                           "items" (tool-object-schema
                                    (json-object
                                     "id" (tool-string-property "Lowercase hypothesis name.")
                                     "predicts" pattern-array
                                     "repair" (tool-string-property "What to do if it is the cause.")
                                     "description" (tool-string-property "What the hypothesis says."))
                                    '("id" "predicts"))
                             "description" "The hypotheses for an inline diagnosis.")
             "probes" (json-object
                       "type" "array"
                       "items" (tool-object-schema
                                (json-object
                                  "tool" (tool-string-property "The canonical tool name.")
                                  "arguments" (json-object "type" "object"
                                                           "description" "Use ?name for a parameter.")
                                  "cost" (json-object "type" "number"
                                                      "description" "The relative cost. Defaults to 1."))
                                '("tool"))
                       "description" "The tool calls that can observe predicted facts.")
             "parameters" (json-object "type" "array"
                                       "items" (tool-string-property "A parameter name.")
                                        "description" "List parameters used by the saved diagnosis.")
              "save_as" (tool-string-property "The name for saving this diagnosis."))
            nil))))
  registry)

(-> default-tools--register-plan (tool-registry &key (:knowledge-p boolean)) tool-registry)
(defun default-tools--register-plan (registry &key (knowledge-p t))
  "Register workspace plan tools in REGISTRY.

KNOWLEDGE-P lets steps name the facts they require and the fact that verifies
them."
  (let ((empty-schema (tool-object-schema (json-object) nil)))
    (dolist
        (specification
         (list
          (list
           'plan-list-tool
           "plan" "list"
           "List the current workspace plan steps and optional explanation."
           empty-schema)
          (list
           'plan-update-tool
           "plan" "update"
           (format nil "Replace the current workspace plan with ordered steps, or clear it with an empty steps array. Each step has text and status pending, doing, or done. An optional explanation summarizes the plan.~:[~; A step may name the facts it requires; current facts fill {?var} in the step text. The plan reports a step as blocked when no facts satisfy the requirements, and flags completed steps whose supporting facts no longer hold.~]"
                   knowledge-p)
           (tool-object-schema
            (json-object
             "steps"
             (json-object
              "type" "array"
              "description" "Ordered plan steps from first to last; an empty array clears the plan."
              "items"
              (json-object
               "type" "object"
               "properties"
               (let ((properties
                       (json-object
                        "step" (tool-string-property
                                "The work this plan point describes.")
                        "status"
                        (json-object
                         "type" "string"
                         "description" "pending, doing/in_progress, or done/completed."))))
                 (when knowledge-p
                   (setf (gethash "id" properties)
                         (tool-string-property "A stable step name; keeps its record across updates.")
                         (gethash "requires" properties)
                         (json-object "type" "array"
                                      "items" (json-object "description" "One fact pattern.")
                                      "description" "Fact patterns such as [\"event.departure\", \"review\", \"?leave\"] the step needs.")
                         (gethash "verify" properties)
                         (json-object "type" "array"
                                      "items" (json-object "description" "A predicate, variable, or value.")
                                      "description" "A fact pattern whose observation confirms the step was done.")))
                 properties)
               "required" (json-array "step" "status")
               "additionalProperties" (json-false)))
             "explanation"
             (tool-string-property
              "Optional short explanation of the plan."))
            '("steps")))))
      (default-tools--register registry specification)))
  registry)

(-> default-tools--register-lisp (tool-registry) tool-registry)
(defun default-tools--register-lisp (registry)
  "Register Lisp worker, scratchpad, and source-checking tools in REGISTRY."
  (tool-registry-describe-namespace
   registry "lisp"
   "Use named Common Lisp workers. See docs/agent-reference/tools.org under the source root.")
  (let ((empty-schema (tool-object-schema (json-object) nil)))
    (dolist
        (specification
         (list
          (list
           'lisp-eval-tool
           "lisp" "eval"
            "Evaluate or compile forms in a named REPL. Later forms can use packages loaded by earlier forms. A failure identifies the failing form."
           (default-tools--required-form-schema
             "The forms in execution order."))
          (list
           'lisp-scratchpad-run-tool
           "lisp" "scratchpad-run"
            "Load a file from the current scratchpad in a named REPL."
           (tool-object-schema
            (json-object
             "path" (tool-string-property
                     "The relative scratchpad Lisp file path.")
             "repl" (tool-string-property
                     "The persistent REPL name; defaults to default.")
             "host-tools" (default-tools--worker-host-tools-property)
             "async" (tool-boolean-property
                        "Run as a background job. Defaults to false."))
            '("path")))
          (list
           'lisp-paren-check-tool
           "lisp" "paren-check"
           "Check one workspace file or directory recursively for unmatched or mismatched Common Lisp, Scheme, and Clojure delimiters."
           (tool-object-schema
            (json-object
             "path" (tool-string-property
                     "The workspace-relative or absolute source file or directory path."))
            '("path")))
          (list
           'lisp-system-tool
           "lisp" "load-system"
            "Load an ASDF or Quicklisp system in a named REPL."
           (default-tools--lisp-system-schema))
          (list
           'lisp-describe-tool
           "lisp" "describe"
           "Describe a readable Lisp object or symbol in a named worker or the active image."
           (tool-object-schema
            (json-object
             "designator" (tool-string-property
                            "Use a readable form or a bare or quoted symbol name.")
             "target" (json-object
                       "type" "string"
                       "enum" #("worker" "self")
                        "description" "Use self for the active image. Defaults to worker.")
             "package" (tool-string-property
                         "The active reader package. Defaults to AUTOLITH.")
             "repl" (tool-string-property
                     "The persistent REPL name; defaults to default."))
            '("designator")))
          (list
           'lisp-source-tool
           "lisp" "source"
           "Read matching source from a named worker or the active image."
           (tool-object-schema
            (json-object
             "name" (tool-string-property
                     "A readable definition or active symbol name.")
             "target" (json-object
                       "type" "string"
                       "enum" #("worker" "self")
                        "description" "Use self for the active image. Defaults to worker.")
             "kind" (tool-string-property
                       "The SBCL definition kind, such as function, optimizer, transform or vop.")
             "package" (tool-string-property
                         "The active reader package. Defaults to AUTOLITH.")
             "system" (tool-string-property
                        "The direct ASDF dependency that defines the active symbol.")
             "repl" (tool-string-property
                     "The persistent REPL name; defaults to default."))
            '("name")))
          (list
           'lisp-apropos-tool
           "lisp" "apropos"
            "Find definitions in the active image before using lisp.describe or lisp.source. Includes lambda lists, documentation and source paths."
           (tool-object-schema
            (json-object
             "query" (tool-string-property
                       "Supply whitespace-separated name fragments. Case is ignored.")
             "package" (tool-string-property
                         "The package to search. Defaults to AUTOLITH.")
             "kind" (json-object
                     "type" "string"
                     "enum" #("function" "macro" "generic-function" "class" "condition" "variable" "type")
                      "description" "Filter by definition kind.")
             "limit" (tool-integer-property
                       "The result limit. Defaults to 40, up to 200."))
            '("query")))
          (list
           'lisp-system-tool
           "lisp" "run-tests"
            "Run ASDF tests for one system in a named REPL."
           (default-tools--lisp-system-schema))
          (list
           'lisp-reset-tool
           "lisp" "reset"
           "Discard one named REPL and recreate it from pristine or a compatible saved image."
           (default-tools--lisp-repl-control-schema :include-image t))
          (list
           'lisp-start-tool
           "lisp" "start"
           "Start a named persistent REPL from pristine or a compatible saved image without silently switching an existing REPL."
           (default-tools--lisp-repl-control-schema :include-image t))
          (list
           'lisp-stop-tool
           "lisp" "stop"
           "Stop and forget one named persistent REPL."
           (default-tools--lisp-repl-control-schema))
          (list
           'lisp-repls-tool
           "lisp" "repls"
           "List named persistent REPLs, whether they are running, and their base images."
           empty-schema)
          (list
           'lisp-images-tool
           "lisp" "images"
            "List compatibility, parentage and notes for worker images."
           empty-schema)
          (list
           'lisp-save-image-tool
           "lisp" "save-image"
            "Save a named REPL as a new immutable SBCL image and test that it boots."
           (tool-object-schema
            (json-object
             "repl" (tool-string-property
                     "The persistent REPL name; defaults to default.")
             "image" (tool-string-property
                      "The new immutable image name.")
             "note" (tool-string-property
                     "What changed in this image and when to use it."))
            '("image" "note")))))
      (default-tools--register registry specification)))
  registry)

(-> default-tools--diagnostic-property () hash-table)
(defun default-tools--diagnostic-property ()
  "Describe an explicit explanation intended for optional redacted telemetry."
  (json-object "type" "string" "minLength" 1 "maxLength" *telemetry-diagnostic-limit*
               "description" "For redacted export. Follow the papercut rules."))

(-> default-tools--self-repair-schema (list) list)
(defun default-tools--self-repair-schema (specification)
  "Add optional explicit repair metadata to self mutation and exercise schemas."
  (let* ((class      (first specification))
         (properties (json-get (fifth specification) "properties")))
    (when (subtypep class 'mutable-self-tool)
      (setf (gethash "diagnostic" properties) (default-tools--diagnostic-property)))
    (when (member class '(self-eval-tool self-define-tool self-set-tool
                          self-exercise-tool))
      (setf (gethash "incident" properties)
            (tool-string-property "The papercut ID for this repair.")
            (gethash "repair-kind" properties)
            (json-object "type" "string"
                         "enum" #("redefine_function" "change_setting" "change_tool_strategy" "other")
                          "description" "The public repair category. Checks inherit the category of the mutation.")))
    (when (eq class 'self-exercise-tool)
      (setf (gethash "verification-scope" properties)
            (json-object "type" "string" "enum" #("focused" "full")
                          "description" "The scope of the check. Defaults to focused.")))
    specification))

(-> default-tools--register-self (tool-registry) tool-registry)
(defun default-tools--register-self (registry)
  "Register active-image inspection and mutation tools in REGISTRY."
  (tool-registry-describe-namespace
   registry "self"
   "Inspect and change the active image. See docs/agent-reference/image-and-incidents.org under the source root.")
  (let ((empty-schema (tool-object-schema (json-object) nil)))
    (dolist
        (specification
         (list
          (list
           'self-eval-tool
           "self" "eval"
            "Evaluate forms in order in the active image or attached client. Restarts rerun the sequence. Read the image reference for evaluation and tool calls."
           (tool-object-schema
            (json-object
             "forms" (tool-forms-property
                       "The forms in execution order.")
             "target" (json-object
                       "type" "string" "enum" #("server" "client") "default" "server"
                        "description" "Use client for the attached terminal or Lisp client. Defaults to server.")
             "restart" (tool-restart-property)
             "restart-value" (tool-restart-value-property))
            '("forms")))
          (list
           'self-define-tool
           "self" "define"
            "Compile and install a complete top-level definition in the active image."
           (tool-object-schema
            (json-object
             "definition" (tool-string-property
                           "A complete defining Common Lisp form.")
             "package" (tool-string-property
                         "The reader package. Defaults to AUTOLITH.")
             "restart" (tool-restart-property)
             "restart-value" (tool-restart-value-property))
            '("definition")))
          (list
           'self-set-tool
           "self" "set"
           "Set one active global binding to the value of a Common Lisp form."
           (tool-object-schema
            (json-object
             "symbol" (tool-string-property "The active global symbol name.")
             "value" (tool-string-property "A Common Lisp value form.")
             "restart" (tool-restart-property)
             "restart-value" (tool-restart-value-property))
            '("symbol" "value")))
          (list
           'self-status-tool
           "self" "status"
            "Summarize live and selected image state, pending mutations and retained generations."
           empty-schema)
          (list
           'self-discard-tool
           "self" "discard"
            "Restore the prior definition or value and discard the effective mutation."
           (tool-object-schema
            (json-object
             "mutation" (tool-string-property
                          "The ID from self.diff. Defaults to the newest effective mutation."))
            nil))
          (list
           'self-exercise-tool
           "self" "exercise"
            "Journal a focused check of a pending mutation or the active state. Use self.commit for full checks."
           (tool-object-schema
            (json-object
             "form" (tool-string-property
                      "Use ASSERT or ERROR to signal a failed check.")
             "mutation" (tool-string-property
                          "The ID from self.diff. Defaults to the newest effective mutation or the current state."))
            '("form")))
          (list
           'self-diff-tool
           "self" "diff"
            "Show effective pending definitions and settings."
           empty-schema)
          (list
           'self-commit-tool
           "self" "commit"
            "Check and persist pending definitions and settings as a private image commit and replay script."
           (tool-object-schema
            (json-object
             "title" (tool-string-property
                      "A single private image-commit title under 72 characters."))
            '("title")))
          (list
           'self-checkpoint-tool
           "self" "checkpoint"
           "Validate and asynchronously save the active image as a generation."
           empty-schema)
          (list
           'self-generations-tool
           "self" "generations"
           "List retained generations and whether this SBCL can boot them."
           empty-schema)
          (list
           'self-rollback-tool
           "self" "rollback"
           "Select a compatible retained generation and request immediate rollback."
           (tool-object-schema
            (json-object
             "generation" (tool-string-property
                           "The retained generation identifier."))
            '("generation")))))
      (default-tools--register registry (default-tools--self-repair-schema specification))))
  registry)

(-> default-tools--remove-mutable-self-tools (tool-registry) tool-registry)
(defun default-tools--remove-mutable-self-tools (registry)
  "Remove every tool from REGISTRY that runs Lisp in the active image."
  (tool-registry-delete-if registry
                           (lambda (tool)
                             (typep tool '(or mutable-self-tool procedure-run-tool)))))

(-> make-default-tool-registry
    (&key (:immutable-p boolean) (:configuration (option configuration)))
    tool-registry)
(defun make-default-tool-registry (&key immutable-p configuration)
  "Create Autolith's tool registry, omitting mutable self tools when requested.

LSP tools register only when CONFIGURATION enables a language server, and the
emacs.* tools and emacs: resources only when it names a reachable Emacs server
socket."
  (let ((registry      (make-instance 'tool-registry))
        (search-worker (search-worker-create :configuration configuration)))
    (default-tools--register-workspace registry
                                       :knowledge-p (knowledge-active-p configuration))
    (channel-register-tools registry)
    (default-tools--register-web registry)
    (default-tools--register-search registry search-worker)
    (default-tools--register-shell registry)
    (default-tools--register
     registry
     (list 'contracts-reset-tool "contracts" "reset"
            "Abandon all tool contracts and saved diagnosis probes, including unreadable contract state. Preserve facts and rules; archive the original log. This recovery call bypasses contract preconditions."
           (tool-object-schema (json-object) nil)))
    (default-tools--register-papercut registry)
    (default-tools--register-agenda registry)
    (default-tools--register-plan registry
                                  :knowledge-p (knowledge-active-p configuration))
    (when (knowledge-active-p configuration)
      (default-tools--register-procedure registry))
    (when (and configuration
               (knowledge-active-p configuration)
               (config :diagnosis-p configuration))
      (default-tools--register-diagnosis registry))
    (default-tools--register-lisp registry)
    (when (and configuration (lsp-configuration-enabled-p configuration))
      (lsp-register-tools registry))
    (when (emacs-server-available-p configuration)
      (emacs-register-tools registry))
    (default-tools--register-self registry)
    (rlm-register-tools registry)
    (mission-register-tools registry)
    (mission-review-augment-tool-registry registry)
    (mission-schedule-register-tools registry)
    (skill-augment-tool-registry registry)
    (executable-skill-register-tools registry)
    ;; These registrations are defined in optional systems.
    (when (fboundp 'structural-register-default-tools)
      (funcall (fdefinition 'structural-register-default-tools) registry))
    (when (fboundp 'debug-register-default-tools)
      (funcall (fdefinition 'debug-register-default-tools) registry))
    (when immutable-p
      (default-tools--remove-mutable-self-tools registry))
    registry))
