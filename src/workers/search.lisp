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
    string)
(defun search-worker-request (worker configuration &key operation arguments)
  "Execute one isolated clifff request for CONFIGURATION."
  (tool-path-blacklist-check (config :working-directory configuration) :tool-name "search")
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
  "Search indexed paths using the required ARGUMENT-NAME and matching mode."
  (let ((query (search-tool--string-argument tool arguments argument-name :required t))
        (page  (search-tool--bounded-integer arguments "page" :maximum #xffffffff))
        (maximum-results
          (search-tool--bounded-integer
           arguments "max-results"
           :fallback *search-default-result-limit*
           :minimum  1
           :maximum  *search-maximum-result-limit*)))
    (when (find #\Newline query)
      (let ((tool-name (tool-canonical-name tool)))
        (error 'tool-error
               :message   (format nil "~A ~A must fit on one line." tool-name argument-name)
               :tool-name tool-name)))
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
  "Fuzzy-search indexed workspace paths through isolated clifff."
  (search-tool--execute-files tool context arguments :argument-name "query" :glob-p nil))

(defmethod tool-execute ((tool search-glob-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Glob indexed workspace paths through isolated clifff."
  (search-tool--execute-files tool context arguments :argument-name "pattern" :glob-p t))

(defmethod tool-execute ((tool search-content-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Search indexed contents for one query or several literal patterns."
  (let* ((query-value    (tool-argument arguments "query"))
         (patterns-value (tool-argument arguments "patterns"))
         (query-p        (not (null query-value)))
         (patterns-p     (not (null patterns-value))))
    (unless (not (eq query-p patterns-p))
      (error 'tool-error
             :message   "search.content requires exactly one of query or patterns."
             :tool-name "search.content"))
    (if patterns-p
        (let* ((patterns (and (vectorp patterns-value)
                              (coerce patterns-value 'list)))
               (constraints
                 (search-tool--string-argument tool arguments "constraints")))
          (when (nth-value 1 (gethash "mode" arguments))
            (error 'tool-error
                   :message   "search.content mode applies only to a single query."
                   :tool-name "search.content"))
          (setf patterns
                (handler-case (clifff:validate-literal-patterns patterns)
                  (clifff:clifff-error (condition)
                    (error 'tool-error :message  (princ-to-string condition)
                                      :tool-name "search.content"))))
          (tool-success
           (search-worker-request
            (search-tool-engine tool)
            (tool-context-configuration context)
            :operation ':structured-multi-content
            :arguments (append (list patterns :constraints constraints)
                               (search-tool--common-content-options arguments)))))
        (let* ((query     (search-tool--string-argument tool arguments "query"
                                                        :required t))
               (constraints
                 (search-tool--string-argument tool arguments "constraints"))
               (mode-name (search-tool--string-argument tool arguments "mode"
                                                        :fallback "plain"))
               (mode      (cond
                            ((string= mode-name "plain")
                             ':plain)
                            ((string= mode-name "regex")
                             ':regex)
                            ((string= mode-name "fuzzy")
                             ':fuzzy)
                            (t
                             (error 'tool-error
                                    :message
                                    "search.content mode must be plain, regex, or fuzzy."
                                    :tool-name "search.content")))))
          (tool-success
           (search-worker-request
            (search-tool-engine tool)
            (tool-context-configuration context)
            :operation ':structured-content
            :arguments (append (list query :constraints constraints :mode mode)
                               (search-tool--common-content-options arguments))))))))
