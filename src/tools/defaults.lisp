(in-package #:autolith)

;;;; -- Default Tool Set --

(-> default-tools/register
    (tool-registry list &key (:correction-metadata-p boolean)) tool)
(defun default-tools/register (registry specification &key (correction-metadata-p t))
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

(-> default-tools/worker-host-tools-property () json-object)
(defun default-tools/worker-host-tools-property ()
  "Return the explicit bounded worker callback capability schema."
  (json-object
   "type" "array"
   "items" (json-object "type" "string" "minLength" 1)
   "maxItems" 64
   "description" "Supply exact host tool names to allow callbacks. The original authority applies."))

(-> default-tools/required-form-schema (string) json-object)
(defun default-tools/required-form-schema (description)
  "Return a closed schema containing FORMS, compilation mode, REPL, and async policy."
  (let ((properties
          (json-object
           "forms" (tool-forms-property description)
           "compile" (tool-boolean-property
                      "Compile before executing; defaults to false.")
           "repl" (tool-string-property
                   "The persistent REPL name; defaults to default.")
            "host-tools" (default-tools/worker-host-tools-property)
           "async" (tool-boolean-property
                    "Run as a background job. Defaults to false."))))
    (tool-object-schema properties '("forms"))))

(-> default-tools/lisp-system-schema () json-object)
(defun default-tools/lisp-system-schema ()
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

(-> default-tools/lisp-repl-control-schema
    (&key (:include-image boolean))
    json-object)
(defun default-tools/lisp-repl-control-schema (&key include-image)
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

(-> default-tools/register-workspace (tool-registry &key (:knowledge-p boolean)) tool-registry)
(defun default-tools/register-workspace (registry &key (knowledge-p t))
  "Register the default resource and image-inspection tools in REGISTRY.

KNOWLEDGE-P enables proposition proofs and structured views in fact: resources."
  (let ((resource-registry (tool-registry-resource-registry registry)))
    (resource-registry-register
     resource-registry
     (make-instance 'workspace-file-resolver :scheme "workspace"))
    (resource-registry-register
     resource-registry
     (make-instance 'asdf-source-resolver :scheme "asdf"))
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
    (default-tools/register
     registry
     (list
      'resource-read-tool
      "resource" "read"
      "Read a resource."
      (tool-object-schema
       (json-object
        "uri" (tool-string-property
               "Use a resource URI or a relative or absolute file path.")
        "select" (json-object
                  "type" "array" "minItems" 1
                  "description" "Select text lines by number, inclusive [first,last] or literal substring. Combine matches in file order."
                  "items" (json-object "anyOf"
                                       (vector (json-object "type" "integer" "minimum" 1)
                                               (json-object "type" "string" "minLength" 1)
                                               (json-object "type" "array" "minItems" 2 "maxItems" 2
                                                            "items" (json-object "type" "integer" "minimum" 1)))))
        "context" (json-object "type" "integer" "minimum" 0
                               "description" "Include this many lines on either side of substring matches in select.")
        "start-line" (tool-integer-property
                      "The first line of the window, starting at 1.")
        "end-line" (json-object "type" "integer" "minimum" 1
                                "description" "The last source line to include. Use line-count to limit returned rows further.")
        "line-count" (tool-integer-property
                      "The row limit, up to 1000. Defaults to 400 unless end-line is given.")
        "max-chars" (json-object "type" "integer" "minimum" 1
                                 "description" "Set the character budget for complete numbered text rows, excluding the file header. For example, use 13000 for a larger page.")
        "byte-offset" (tool-integer-property
                       "The zero-based shell-log byte offset. Defaults to 0.")
        "byte-count" (tool-integer-property
                      "The shell-log byte count. Defaults to 4096, the maximum.")
        "start-sequence" (tool-integer-property
                          "The first channel record sequence. Omit for the latest window.")
        "record-count" (tool-integer-property
                        "The number of channel records. Defaults to 20, up to 200.")
        "query" (tool-string-property
                 "Search facts, catalogs, channel history or literal log text.")
        "max-results" (tool-integer-property
                       "The search result limit, up to 50."))
       '("uri"))
      :resource-registry resource-registry))
    (tool-registry-register
     registry
     (make-instance 'resource-edit-tool
                    :namespace             "resource"
                    :name                  "edit"
                    :description           "Edit a resource. Specify the name of each operation in the op field."
                    :correction-metadata-p t
                    :resource-registry     resource-registry)))
  (default-tools/register
   registry
   (list
    'fs-view-image-tool
    "fs" "view-image"
    "View one local PNG, JPEG, GIF, or WebP image when visual inspection is needed; the image is returned directly to the model. Read source, text, HTML, PDF, and other files through resource.read instead. Paths outside the workspace and source roots require full-access approval. Save screenshots and renders into the workspace to avoid that approval."
    (tool-object-schema
     (json-object
      "path" (tool-string-property
              "The image path, absolute or workspace-relative. Paths outside the workspace and source roots require full-access approval."))
     '("path"))))
  registry)

(-> default-tools/register-shell-run (tool-registry shell-session-pool) tool)
(defun default-tools/register-shell-run (registry pool)
  "Register shell.run in REGISTRY with the same POOL as the session controls."
  (let* ((*extension-registration-source* ':builtin)
         (description                     "Run one authorized POSIX shell command, synchronously or as an inspectable job. Never run ls. Use resource.read to list directories and read files. Retain private raw output and return exit/status metadata, a bounded head/tail preview, and shell-log: references for later ranges or search. Supply session to reuse one shell process. Omit it for a one-shot command.")
         (properties
           (json-object
            "command" (tool-string-property "The shell command line to execute.")
            "description" (tool-string-property "An optional short description used to label the live command row.")
            "directory" (tool-string-property "The working directory defaults to the workspace or the current named shell directory.")
            "session" (tool-string-property "Optional owner-local persistent shell name. Variables, functions and cwd survive commands. After exit or cancellation, use shell.reset before reuse.")
            "separate-output" (tool-boolean-property "Capture stdout/stderr separately; defaults to false (merged output). Separate streams have no reconstructed interleaving.")
            "async" (tool-boolean-property "Run as a background job and return at once. In the primary session its completion wakes you, so do not poll it. Defaults to false."))))
    (default-tools/register
     registry (list 'shell-run-tool "shell" "run" description
                    (tool-object-schema properties '("command")) :session-pool pool))))

(-> default-tools/set-shell-run (tool-registry boolean) null)
(defun default-tools/set-shell-run (registry enabled-p)
  "Add or remove shell.run in REGISTRY without replacing open shell sessions."
  (let ((current (tool-registry-find registry "shell" "run")))
    (cond
      ((and enabled-p (not current))
       (when-let ((pool (tool-registry-runtime-binding registry 'shell-session-pool)))
         (default-tools/register-shell-run registry pool)))
      ((and (not enabled-p) (typep current 'shell-run-tool))
       (tool-registry-delete-if registry (lambda (tool) (eq tool current))))))
  nil)

(-> default-tools/register-shell (tool-registry &optional (option configuration)) tool-registry)
(defun default-tools/register-shell (registry &optional configuration)
  "Register shell session controls and the command tool if enabled in CONFIGURATION."
  (let ((pool (or (tool-registry-runtime-binding registry 'shell-session-pool)
                  (tool-registry-bind-runtime registry 'shell-session-pool
                                              (make-instance 'shell-session-pool)))))
    (default-tools/set-shell-run registry (or (null configuration) (config :shell-run-p configuration)))
    (dolist (operation '(:sessions :reset :close))
      (default-tools/register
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
             :operation operation :session-pool pool))))
  registry)

(-> default-tools/register-web-search
    (tool-registry (option configuration)) tool-registry)
(defun default-tools/register-web-search (registry configuration)
  "Register SearXNG search in REGISTRY only if CONFIGURATION has an endpoint."
  (let ((*extension-registration-source* ':builtin))
    (if (and configuration (config :searxng-endpoint configuration))
        (default-tools/register
         registry
         (list 'web-search-tool "web_extra" "search"
               "Search the web through the configured SearXNG instance. Return JSON search results, including titles, URLs and snippets. Use web_extra.gist to retrieve a result page."
               (web-search-parameters)))
        (tool-registry-delete-if registry (lambda (tool) (typep tool 'web-search-tool)))))
  registry)

(-> default-tools/register-web (tool-registry (option configuration)) tool-registry)
(defun default-tools/register-web (registry configuration)
  "Register the configured web search and web page retrieval tools in REGISTRY."
  (tool-registry-register
   registry
   (make-instance 'web-run-tool
                  :namespace   "web"
                  :name        "run"
                  :description "Search the web, find current information, and open results."))
  (default-tools/register
   registry
   (list
    'web-gist-tool
    "web_extra" "gist"
    "Retrieve one HTML, Markdown, or plain-text page over HTTP or HTTPS, then return it as text. Supply a known URL from the user or search results. JSON responses such as REST API replies are unsupported."
    (web-gist-parameters)))
  (default-tools/register-web-search registry configuration))

(-> default-tools/register-search (tool-registry worker) tool-registry)
(defun default-tools/register-search (registry worker)
  "Register indexed workspace search tools using WORKER in REGISTRY."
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
         "Search the workspace or a loaded ASDF dependency. Provide exactly one of query or patterns."
         (let ((schema
                 (tool-object-schema
                  (json-object
                   "root" (tool-string-property
                           "Use asdf:SYSTEM for literal search in declared dependency sources, without path filters. Omit for workspace search.")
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
                                    "Use one string, for example \"src/\" or \"*.lisp src/ tests/ !tests/fixtures/\". Separate filters with spaces. Paths are alternatives, as are extensions. Prefix exclusions with !. File paths must exist. Valid with query or patterns.")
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
    (default-tools/register registry specification))
  registry)

(-> papercut-ids-property (string) json-object)
(defun papercut-ids-property (description)
  "Return the schema for a list of local evidence identifiers."
  (json-object "type" "array" "items" (json-object "type" "string" "minLength" 1)
               "description" description))

(-> default-tools/register-papercut (tool-registry) tool-registry)
(defun default-tools/register-papercut (registry)
  "Register the model-facing papercut report tool in REGISTRY."
  (default-tools/register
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
      "diagnostic" (papercut-diagnostic-property)
      "issue-kind" (cl-llm-provider-api:provider-enum-schema
                    '("broken_tool" "misleading_success" "authorization" "performance" "other")
                    "Explicit issue category; omit when unknown.")
      "tool" (tool-string-property "Affected tool name, if known.")
      "job-ids" (papercut-ids-property "Related full job IDs, such as exec:12.")
      "execution-ids" (papercut-ids-property "Related execution IDs.")
      "inference-trace-ids" (papercut-ids-property "Related trace IDs without the inference: prefix."))
     '("title" "content"))))
  registry)

(-> default-tools/register-procedure (tool-registry) tool-registry)
(defun default-tools/register-procedure (registry)
  "Register procedure definition in REGISTRY."
  (default-tools/register
   registry
   (list 'procedure-define-tool
         "procedure" "define"
          "Define or replace a procedure of the workspace. Procedures are Common Lisp LAMBDA forms that have keyword parameters, documentation strings and bodies. Procedure bodies run in the AUTOLITH package of the active image. They can contain any Lisp. Call tools as functions with keyword arguments, such as (resource.read :uri \"workspace:README.org\"). Tool functions return the result text. They signal TOOL-ERROR if a call fails. Discover procedures with learn in the procedure namespace."
         (tool-object-schema
          (json-object
           "id" (tool-string-property
                 "The name of the procedure. The name contains lowercase letters, digits, hyphens and dots.")
           "source" (tool-string-property
                     "The LAMBDA form, such as (lambda (&key quarter) \"Write the report of QUARTER.\" ...)."))
          '("id" "source"))))
  registry)

(-> default-tools/register-diagnosis (tool-registry) tool-registry)
(defun default-tools/register-diagnosis (registry)
  "Register the tool testing hypotheses with probes in REGISTRY."
  (let ((pattern-array
          (json-object "type" "array"
                       "items" (json-object "type" "array"
                                            "items" (json-object
                                                     "description" "A predicate, then values or parameters such as ?service.")
                                            "description" "One fact pattern, or [\"not\", PATTERN]."))))
    (default-tools/register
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

(-> default-tools/register-plan (tool-registry &key (:knowledge-p boolean)) tool-registry)
(defun default-tools/register-plan (registry &key (knowledge-p t))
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
      (default-tools/register registry specification)))
  registry)

(-> default-tools/register-lisp (tool-registry) tool-registry)
(defun default-tools/register-lisp (registry)
  "Register Lisp worker, scratchpad, and source-checking tools in REGISTRY."
  (let ((empty-schema (tool-object-schema (json-object) nil)))
    (dolist
        (specification
         (list
          (list
           'lisp-eval-tool
           "lisp" "eval"
            "Evaluate or compile forms in a named REPL. Later forms can use packages loaded by earlier forms. A failure identifies the failing form."
           (default-tools/required-form-schema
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
             "host-tools" (default-tools/worker-host-tools-property)
             "async" (tool-boolean-property
                        "Run as a background job. Defaults to false."))
            '("path")))
          (list
           'lisp-paren-check-tool
           "lisp" "paren-check"
            "Check Common Lisp, Scheme, and Clojure files for unmatched or mismatched delimiters. Directories are checked recursively."
            (tool-object-schema
             (json-object
              "path" (json-object
                      "description" "One path or an array of paths. Use workspace-relative or absolute paths."
                      "anyOf" (vector (json-object "type" "string" "minLength" 1)
                                      (json-object "type" "array" "minItems" 1
                                                   "items" (json-object "type" "string" "minLength" 1)))))
             '("path")))
          (list
           'lisp-system-tool
           "lisp" "load-system"
            "Load an ASDF or Quicklisp system in a named REPL."
           (default-tools/lisp-system-schema))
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
           (default-tools/lisp-system-schema))
          (list
           'lisp-reset-tool
           "lisp" "reset"
           "Discard one named REPL and recreate it from pristine or a compatible saved image."
           (default-tools/lisp-repl-control-schema :include-image t))
          (list
           'lisp-start-tool
           "lisp" "start"
           "Start a named persistent REPL from pristine or a compatible saved image without silently switching an existing REPL."
           (default-tools/lisp-repl-control-schema :include-image t))
          (list
           'lisp-stop-tool
           "lisp" "stop"
           "Stop and forget one named persistent REPL."
           (default-tools/lisp-repl-control-schema))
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
      (default-tools/register registry specification)))
  registry)

(-> default-tools/self-repair-schema (list) list)
(defun default-tools/self-repair-schema (specification)
  "Add optional explicit repair metadata to self mutation and exercise schemas."
  (let* ((class      (first specification))
         (properties (json-get (fifth specification) "properties")))
    (when (subtypep class 'mutable-self-tool)
      (setf (gethash "diagnostic" properties) (papercut-diagnostic-property)))
    (when (member class '(self-eval-tool self-define-tool self-exercise-tool))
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

(-> default-tools/register-self (tool-registry) tool-registry)
(defun default-tools/register-self (registry)
  "Register active-image inspection and mutation tools in REGISTRY."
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
            "Compile and install a complete top-level definition in the active image. Use a DEFPARAMETER form to change the value of a global variable."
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
           'self-status-tool
           "self" "status"
            "Summarize live and selected image state and pending mutations."
           empty-schema)
          (list
           'self-discard-tool
           "self" "discard"
            "Restore the prior definition and discard the effective mutation."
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
            "Show effective pending definitions."
           empty-schema)
          (list
           'self-commit-tool
           "self" "commit"
            "Check and persist pending definitions and settings as a private image commit and replay script."
           (tool-object-schema
            (json-object
             "title" (tool-string-property
                      "A single private image-commit title under 72 characters."))
            '("title")))))
      (default-tools/register registry (default-tools/self-repair-schema specification))))
  registry)

(-> default-tools/remove-mutable-self-tools (tool-registry) tool-registry)
(defun default-tools/remove-mutable-self-tools (registry)
  "Remove every tool from REGISTRY that runs Lisp in the active image."
  (tool-registry-delete-if registry
                           (lambda (tool)
                             (typep tool '(or mutable-self-tool procedure-tool)))))

(-> make-default-tool-registry
    (&key (:immutable-p boolean) (:configuration (option configuration)))
    tool-registry)
(defun make-default-tool-registry (&key immutable-p configuration)
  "Create the core registry and apply active lode initializers.

Omit mutable self tools and calls to stored procedures when IMMUTABLE-P is true."
  (let* ((knowledge-p                     (knowledge-active-p configuration))
         (registry                        (make-instance 'tool-registry
                                                        :procedures-p (and knowledge-p (not immutable-p))))
         (*extension-registration-source* ':builtin)
         (search-worker                   (search-worker-create :configuration configuration)))
    (default-tools/register-workspace registry :knowledge-p knowledge-p)
    (channel-register-tools registry)
    (default-tools/register-web registry configuration)
    (default-tools/register-search registry search-worker)
    (default-tools/register-shell registry configuration)
    (default-tools/register-papercut registry)
    (lode-register-tools registry)
    (lode-change-register-tools registry)
    (default-tools/register-plan registry :knowledge-p knowledge-p)
    (when knowledge-p
      (default-tools/register-procedure registry))
    (when (and configuration
               knowledge-p
               (config :diagnosis-p configuration))
      (default-tools/register-diagnosis registry))
    (default-tools/register-lisp registry)
    (default-tools/register-self registry)
    (rlm-register-tools registry)
    (mission-register-tools registry)
    (mission-review-augment-tool-registry registry)
    (mission-schedule-register-tools registry)
    (skill-augment-tool-registry registry)
    (when immutable-p
      (default-tools/remove-mutable-self-tools registry))
    (lode-apply-installations registry configuration)))
