(in-package #:autolith)

;;;; -- Native Search Tests --

(-> search-tests/configuration (pathname) configuration)
(defun search-tests/configuration (workspace)
  "Return an isolated search configuration rooted beside WORKSPACE."
  (configuration-copy (test-configuration) :working-directory workspace))

(-> search-tests/write-file (pathname string) null)
(defun search-tests/write-file (pathname content)
  "Write CONTENT to PATHNAME for one native search fixture."
  (test-write-text pathname content)
  nil)

(-> search-tests/bootstrap-source-commit (configuration) string)
(defun search-tests/bootstrap-source-commit (configuration)
  "Return the fff revision selected by CONFIGURATION's bootstrap source."
  (string-trim
   '(#\Space #\Tab #\Newline #\Return)
   (uiop:read-file-string
    (merge-pathnames "native/fff/commit"
                     (config :source-root configuration)))))

(-> test-search-tools () null)
(defun test-search-tools ()
  "Exercise the clifff adapter and all three indexed workspace operations."
  (let* ((default-configuration
           (configuration-create
            :source-root       (asdf:system-source-directory :autolith)
            :working-directory (asdf:system-source-directory :autolith)))
         (configured-library (uiop:getenv "AUTOLITH_FFF_LIBRARY"))
         (library
           (if (non-empty-string-p configured-library)
               (pathname configured-library)
               (merge-pathnames (format nil "native/fff/~A"
                                        (fff-library-file-name))
                                (config :data-root
                                 default-configuration))))
         (previous-library   (uiop:getenv "AUTOLITH_FFF_LIBRARY"))
         (workspace-root     (uiop:ensure-directory-pathname
                              (merge-pathnames
                               (format nil "autolith-search-tests-~A/"
                                       (make-identifier))
                               (uiop:temporary-directory))))
         (configuration      nil)
         (registry           nil))
    (unwind-protect
         (progn
           (test-assert (probe-file library)
                        "bootstrap installs the private fff library")
           (test-assert
            (string= (search-tests/bootstrap-source-commit
                      default-configuration)
                     *fff-source-commit*)
            "bootstrap and runtime use one pinned fff source revision")
           (unless configured-library
             (test-assert
              (fff-library-current-p library *fff-source-commit*)
              "bootstrap installs a manifest matching the pinned fff source"))
           (platform-setenv "AUTOLITH_FFF_LIBRARY" (namestring library))
           (ensure-directories-exist workspace-root)
           (search-tests/write-file
            (merge-pathnames "src/model-selection.lisp" workspace-root)
            (format nil "first context line~%AUTOLITH_FFF_PRIMARY~%last context line~%"))
           (search-tests/write-file
            (merge-pathnames "docs/search-guide.org" workspace-root)
            (format nil "AUTOLITH_FFF_SECONDARY~%"))
           (search-tests/write-file
            (merge-pathnames "src/specials.lisp" workspace-root)
            (format nil "(defvar *autolith-fff-special* 1)~%"))
           (setf configuration (search-tests/configuration workspace-root)
                 registry (make-default-tool-registry))
           (let* ((conversation
                    (conversation-create configuration :identifier "fff-search"))
                  (context
                    (make-instance 'tool-context
                                   :configuration configuration
                                   :worker        nil
                                   :conversation  conversation
                                   :registry      registry))
                  (files-tool (tool-registry-find registry "search" "files"))
                  (glob-tool  (tool-registry-find registry "search" "glob"))
                  (content-tool
                     (tool-registry-find registry "search" "content")))
              (test-assert (and files-tool glob-tool content-tool)
                          "three native search tools are registered")
             (test-assert
              (eq (search-tool-engine files-tool)
                  (search-tool-engine content-tool))
              "one registry shares one isolated index across search operations")
             (let* ((root                            "asdf:cl-llm-provider-api")
                    (uri                             (concatenate 'string root "/src/request.lisp"))
                    (directory                       (asdf:system-source-directory :cl-llm-provider-api))
                    (*workspace-tool-readable-roots* (list directory)))
               (flet ((call (namespace name &rest arguments)
                        (test-resource-call registry context :namespace namespace :name name :arguments arguments)))
                 (let* ((search (call "search" "content" "root" root "context" 1
                                      "patterns" #("(defclass wire-request " "(defclass wire-request")))
                        (read   (call "resource" "read" "uri" uri "select" #("(defclass wire-request" 1)))
                        (rows   (getf (getf (tool-result-details read) :resource-read) :lines))
                        (line   (first (second rows))))
                   (test-assert (and (tool-result-success-p read) (= 2 (length rows))
                                     (search "(defclass wire-request" (third (second rows))))
                                "The primary URI resolves a source file of a loaded secondary system.")
                   (test-assert (and (tool-result-success-p search)
                                     (search (format nil "~A:~D:0" uri line) (tool-result-content search))
                                     (search "wire-request-model" (tool-result-content search)))
                                "Literal alternatives return the readable URI, matching line and context.")
                   (test-assert (not (tool-result-success-p
                                      (call "resource" "edit" "uri" uri "base-revision"
                                            (test-resource-field (tool-result-content read) "Revision: ")
                                            "operations" (vector (json-object "op" "delete-lines"
                                                                              "start-line" 1 "end-line" 1)))))
                                "Dependency resources are read-only."))
                 (dolist (invalid '("asdf:cl-llm-provider-api/%2e%2e/src/request.lisp"
                                    "asdf:cl-llm-provider-api/cl-llm-provider-api.asd"
                                    "asdf:autolith/src/tools/search.lisp"))
                   (test-assert (not (tool-result-success-p (call "resource" "read" "uri" invalid)))
                                "Only declared Lisp sources of dependencies are readable."))
                 (let ((*resource-readable-schemes* '("workspace")))
                   (test-assert (not (tool-result-success-p (call "search" "content" "root" root "query" "wire-request")))
                                "A restricted search cannot read dependency sources."))
                 (let ((*tool-path-blacklist* (list directory)))
                   (test-assert (not (tool-result-success-p (call "resource" "read" "uri" uri)))
                                "The folder policy applies to dependency reads.")
                   (test-assert (not (tool-result-success-p (call "search" "content" "root" root "query" "wire-request")))
                                "The folder policy applies to dependency searches."))))
             (let* ((*tool-path-blacklist* (list (merge-pathnames "docs/" workspace-root)))
                    (page                  (search-worker-request (search-tool-engine files-tool) configuration
                                                                  :operation ':structured-files
                                                                  :arguments '("**/*" :glob-p t :page 1 :page-size 1)))
                    (result                (test-resource-call registry context :namespace "search" :name "content"
                                                               :arguments '("patterns" #("AUTOLITH_FFF_SECONDARY" "AUTOLITH_FFF_PRIMARY")
                                                                            "max-results" 1))))
               (test-assert (and (= 2 (getf page :total-files) (getf page :total-matched))
                                 (null (getf page :next-page))
                                 (string= "src/specials.lisp" (getf (first (getf page :items)) :path)))
                            "Count and page only visible paths for file search and completion.")
               (test-assert (and (tool-result-success-p result)
                                 (search "src/model-selection.lisp" (tool-result-content result))
                                 (not (search "docs/search-guide.org" (tool-result-content result))))
                            "Skip unavailable branches before consuming a page of content matches."))
             (let ((result (test-resource-call registry context
                                               :namespace "search"
                                               :name      "files"
                                               :arguments (list "query" "model selection"))))
               (test-assert (tool-result-success-p result)
                            (format nil
                                    "search.files completes through clifff: ~A"
                                    (tool-result-content result)))
               (test-assert (search "src/model-selection.lisp"
                                    (tool-result-content result))
                            "search.files returns fuzzy workspace-relative paths"))
             (let ((result (test-resource-call registry context
                                               :namespace "search"
                                               :name      "glob"
                                               :arguments (list "pattern" "**/*.lisp"))))
               (test-assert (tool-result-success-p result)
                            "search.glob completes through the shared index")
               (test-assert (search "src/model-selection.lisp"
                                    (tool-result-content result))
                            "search.glob filters indexed relative paths"))
             (let ((result (test-resource-call registry context
                                               :namespace "search"
                                               :name      "content"
                                               :arguments (list "query" "AUTOLITH_FFF_PRIMARY"
                                                                "context" 1))))
               (test-assert (tool-result-success-p result)
                            "search.content completes through the content index")
               (test-assert
                (and (search "src/model-selection.lisp:2:"
                             (tool-result-content result))
                     (search "first context line"
                             (tool-result-content result))
                     (search "last context line"
                             (tool-result-content result)))
                (format nil "search.content renders locations and bounded context: ~S"
                        (tool-result-content result))))
             (flet ((filtered (&rest filters)
                      (tool-result-content
                       (application-operation/call-tool context content-tool
                                                        (list* :query "AUTOLITH_FFF_" filters)))))
               (let ((expected (filtered :constraints "docs/"))
                     (nested   (test-resource-call registry context :namespace "search" :name "content"
                                                   :arguments (list "query" "AUTOLITH_FFF_" "constraints"
                                                                    (json-object "path" "docs/")))))
                 (test-assert (and (search "docs/search-guide.org" expected)
                                   (not (search "src/model-selection.lisp" expected))
                                   (string= expected (filtered :constraints.path "docs/"))
                                   (string= expected (tool-result-content nested)))
                              "Dotted and nested paths select the same directory as the string filter.")
                 (test-assert (string= expected (filtered :constraints "docs/" :constraints.path "src/"))
                              "The declared filter takes precedence over the alias.")))
             (let ((result
                     (test-resource-call registry context
                                         :namespace "search"
                                         :name      "content"
                                         :arguments (list "patterns" #("AUTOLITH_FFF_PRIMARY"
                                                                       "AUTOLITH_FFF_SECONDARY")
                                                          "constraints" "*.lisp"))))
               (test-assert (tool-result-success-p result)
                            "search.content searches literal alternatives in one pass")
               (test-assert (and (search "src/model-selection.lisp"
                                         (tool-result-content result))
                                 (not (search "docs/search-guide.org"
                                              (tool-result-content result))))
                            "search.content honors separate pattern constraints"))
             (dolist (case
                       (list
                         (list "missing selector" nil :missing-required-arguments)
                        (list "both selectors"
                              (list "query" "AUTOLITH_FFF_PRIMARY"
                                    "patterns" #("AUTOLITH_FFF_SECONDARY"))
                              "exactly one of query or patterns")
                        (list "a non-string path"
                              (list "query" "AUTOLITH_FFF_" "constraints.path" 42)
                              :invalid-arguments)
                        (list "a null path"
                              (list "query" "AUTOLITH_FFF_" "constraints" (json-object "path" nil))
                              :invalid-arguments)
                        (list "additional nested filters"
                              (list "query" "AUTOLITH_FFF_" "constraints"
                                    (json-object "path" "docs/" "exclude" "search-guide.org"))
                              :invalid-arguments)
                        (list "mode with patterns"
                              (list "patterns" #("AUTOLITH_FFF_PRIMARY")
                                    "mode" "plain")
                              "mode applies only")))
              (destructuring-bind (label arguments expected) case
                (let ((result
                        (test-resource-call registry context
                                            :namespace "search"
                                            :name      "content"
                                            :arguments arguments)))
                   (test-assert
                    (and (not (tool-result-success-p result))
                         (if (keywordp expected)
                             (eq expected (tool-result-error-code result))
                             (search expected (tool-result-content result))))
                    (format nil "search.content rejects ~A" label)))))
            (tool-registry-close-runtime-state registry)
            (test-assert
             (null (worker-process (search-tool-engine files-tool)))
             "closing a registry stops and clears its isolated watcher")))
      (when registry
        (ignore-errors (tool-registry-close-runtime-state registry)))
      (if previous-library
          (platform-setenv "AUTOLITH_FFF_LIBRARY" previous-library)
          (platform-unsetenv "AUTOLITH_FFF_LIBRARY"))
      (platform-delete-directory-tree *platform* workspace-root
                                      :validate          t
                                      :if-does-not-exist ':ignore)
      (when configuration
        (platform-delete-directory-tree
         *platform*
         (test-configuration-root configuration)
         :validate          t
         :if-does-not-exist ':ignore))))
  nil)

(-> test-search-worker-source-root () null)
(defun test-search-worker-source-root ()
  "Test that a missing helper is reported by search execution rather than construction."
  (with-test-configuration (configuration root)
    (let ((source-root (asdf:system-source-directory :autolith))
          (setting     (configuration-setting configuration :source-root)))
      (configuration-set configuration setting source-root :source ':override)
      (test-assert (typep (search-worker-create :configuration configuration) 'worker)
                   "the helper script resolves below the configured source root")
      (configuration-set configuration setting root :source ':override)
      (let ((worker (search-worker-create :configuration configuration)))
        (unwind-protect
             (progn
               (test-assert (null (worker-process worker))
                            "A missing installation does not prevent lazy worker construction.")
               (test-assert
                (handler-case
                    (progn
                      (search-worker-request worker configuration :operation ':files :arguments '("query"))
                      nil)
                  (search-error (condition)
                    (equal (search-error-pathname condition)
                           (merge-pathnames "bin/autolith-search-worker" root))))
                "A search request reports the missing helper path."))
          (worker-close worker)))))
  nil)
