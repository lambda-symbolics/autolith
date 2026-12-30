(in-package #:autolith)

;;;; -- clifff Worker Adapter --

(-> search-worker--source-root ((option configuration)) pathname)
(defun search-worker--source-root (configuration)
  "Return the tracked source root that holds the helper script.

Use the launcher-supplied root in CONFIGURATION when available. Otherwise, use
ASDF's source directory. In a saved image, that directory names the build tree,
which may no longer exist."
  (if configuration
      (config :source-root configuration)
      (asdf:system-source-directory :autolith)))

(-> search-worker-create (&key (:configuration (option configuration))) worker)
(defun search-worker-create (&key configuration)
  "Create a lazy supervised clifff helper for CONFIGURATION without starting it."
  (let* ((source-root  (search-worker--source-root configuration))
         (script       (merge-pathnames "bin/autolith-search-worker" source-root))
         (sbcl-command (sbcl-command)))
    (make-worker
     :command (list sbcl-command "--noinform" "--script" (namestring script)))))

(-> search-worker--cache-directory (configuration) pathname)
(defun search-worker--cache-directory (configuration)
  "Return CONFIGURATION's private fff database directory."
  (merge-pathnames "fff/" (config :cache-root configuration)))

(-> search-worker--log-path (configuration) pathname)
(defun search-worker--log-path (configuration)
  "Return CONFIGURATION's private diagnostic log for the fff helper."
  (merge-pathnames "worker.log" (search-worker--cache-directory configuration)))

(-> search-worker-request
    (worker configuration &key (:operation keyword) (:arguments list))
    (or string list))
(defun search-worker-request (worker configuration &key operation arguments)
  "Search the visible files of CONFIGURATION or use the index for an unrestricted workspace."
  (let ((root (tool-path-blacklist-check (config :working-directory configuration))))
    ;; An alias can appear below any root after the recursive watcher starts.
    (when *tool-path-blacklist*
      (return-from search-worker-request (search-tree-request root operation arguments))))
  ;; Channel construction does not require the installation. Existing helpers
  ;; can also serve requests after the script has been removed.
  (unless (worker-process worker)
    (let ((script (merge-pathnames "bin/autolith-search-worker"
                                   (search-worker--source-root configuration))))
      (unless (probe-file script)
        (error 'search-error
               :message   (format nil "The private fff helper is missing at ~A." script)
               :operation ':worker
               :pathname  script
               :cause     nil))))
  (handler-case
      (worker-request
       worker
       :library-path    (search--validated-library-path configuration)
       :base-path       (config :working-directory configuration)
       :cache-directory (search-worker--cache-directory configuration)
       :log-pathname    (search-worker--log-path configuration)
       :operation       operation
       :arguments       arguments)
    (clifff-error (condition)
      (error 'search-error
             :message   (princ-to-string condition)
             :operation (clifff-error-operation condition)
             :pathname  (or (clifff-error-pathname condition)
                            (config :working-directory configuration))
             :cause     (or (clifff-error-cause condition) condition)))))

(defmethod tool-runtime-identity ((tool search-tool))
  "Return the isolated clifff worker shared by this search tool family."
  (search-tool-engine tool))

(defmethod tool-runtime-close ((tool search-tool))
  "Stop TOOL's isolated clifff worker."
  (worker-close (search-tool-engine tool))
  nil)


;;;; -- Tool Execution --

(-> search-tool--execute-files (search-tool tool-context hash-table
                                 &key (:argument-name string) (:glob-p boolean))
    tool-result)
(defun search-tool--execute-files (tool context arguments &key argument-name glob-p)
  "Search workspace paths with the required ARGUMENT-NAME and matching mode."
  (let ((query (tool-string-argument arguments argument-name :required t))
        (page  (tool-integer-argument arguments "page" :fallback 0 :maximum #xffffffff))
        (maximum-results
          (tool-integer-argument
           arguments "max-results"
           :fallback *search-default-result-limit*
           :minimum  1
           :maximum  *search-maximum-result-limit*)))
    (when (find #\Newline query)
      (let ((tool-name (tool-canonical-name tool)))
        (error 'tool-error
               :message (format nil "~A ~A must fit on one line." tool-name argument-name))))
    (tool-success
     (search-worker-request
      (search-tool-engine tool)
      (tool-context-configuration context)
      :operation ':files
      :arguments (list query
                       :glob-p    glob-p
                       :page      page
                       :page-size maximum-results)))))

(defmethod tool-execute ((tool search-files-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Find workspace paths by fuzzy match."
  (search-tool--execute-files tool context arguments :argument-name "query" :glob-p nil))

(defmethod tool-execute ((tool search-glob-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Find workspace paths that match a glob."
  (search-tool--execute-files tool context arguments :argument-name "pattern" :glob-p t))

(defmethod tool-execute ((tool search-content-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Search workspace files or the declared sources of one loaded dependency."
  (let* ((query       (tool-string-argument arguments "query"))
         (patterns    (tool-argument arguments "patterns"))
         (root        (tool-string-argument arguments "root" :empty-p nil))
         (constraints (tool-string-argument arguments "constraints" :fallback ""))
         (mode-name   (tool-string-argument arguments "mode" :fallback "plain"))
         (options     (search-tool--common-content-options arguments)))
    (when (eq (null query) (null patterns))
      (error 'tool-error :message "search.content requires exactly one of query or patterns."))
    (when (and patterns (nth-value 1 (gethash "mode" arguments)))
      (error 'tool-error :message "search.content mode applies only to a single query."))
    (when (or patterns root)
      (setf patterns
            (handler-case (clifff:validate-literal-patterns (if query (list query) patterns))
              (clifff:clifff-error (condition)
                (error 'tool-error :message (princ-to-string condition))))))
    (tool-success
     (cond
       (root
        (unless (and (string= mode-name "plain") (zerop (length constraints)))
          (error 'tool-error :message "Use literal ASDF searches without path filters."))
        (apply #'search-tool--asdf-content context root patterns options))
       (patterns
        (search-worker-request
         (search-tool-engine tool) (tool-context-configuration context)
         :operation ':structured-multi-content
         :arguments (list* patterns :constraints constraints options)))
       (t
        (let ((mode (cond
                      ((string= mode-name "plain")
                       ':plain)
                      ((string= mode-name "regex")
                       ':regex)
                      ((string= mode-name "fuzzy")
                       ':fuzzy)
                      (t
                       (error 'tool-error :message "search.content mode must be plain, regex, or fuzzy.")))))
          (search-worker-request
           (search-tool-engine tool) (tool-context-configuration context)
           :operation ':structured-content
           :arguments (list* query :constraints constraints :mode mode options))))))))
