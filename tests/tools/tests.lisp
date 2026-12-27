(in-package #:autolith)

;;;; -- Runtime Test Boundary --

(defclass tool-test-runtime-tool (tool)
  ((runtime-identity
    :initarg       :runtime-identity
    :reader        tool-test-runtime-identity
    :type          t
    :documentation "The shared test runtime identity.")
   (close-function
    :initarg       :close-function
    :reader        tool-test-runtime-close-function
    :type          function
    :documentation "The callback recording runtime closure.")
   (resume-function
    :initarg       :resume-function
    :reader        tool-test-runtime-resume-function
    :type          function
    :documentation "The callback recording runtime restart.")
   (close-priority
    :initarg       :close-priority
    :initform      0
    :reader        tool-test-runtime-close-priority
    :type          integer
    :documentation "The deterministic test runtime dependency priority."))
  (:documentation "A tool exposing deterministic ephemeral-runtime callbacks."))

(defmethod tool-runtime-identity ((tool tool-test-runtime-tool))
  "Return TOOL's shared test runtime identity."
  (tool-test-runtime-identity tool))

(defmethod tool-runtime-close ((tool tool-test-runtime-tool))
  "Invoke TOOL's deterministic close callback."
  (funcall (tool-test-runtime-close-function tool))
  nil)

(defmethod tool-runtime-close-priority ((tool tool-test-runtime-tool))
  "Return TOOL's deterministic dependency priority."
  (tool-test-runtime-close-priority tool))

(defmethod tool-runtime-resume
    ((tool tool-test-runtime-tool) (registry tool-registry))
  "Invoke TOOL's deterministic resume callback."
  (declare (ignore registry))
  (funcall (tool-test-runtime-resume-function tool))
  nil)


;;;; -- Native JSON Boundaries --

(defclass tool-test-text-decoder (tool)
  ((sources :initform nil :accessor tool-test-decoder-sources
            :documentation "Textual inputs received by this custom decoder."))
  (:documentation "A custom textual decoder without native opt-in."))

(defmethod tool-decode-arguments ((tool tool-test-text-decoder) source)
  "Record SOURCE and apply the ordinary textual decoder."
  (push source (tool-test-decoder-sources tool))
  (call-next-method))

(defclass tool-test-native-decoder (tool-test-text-decoder) ()
  (:documentation "A custom decoder explicitly opting into native input."))

(defmethod tool-decode-native-arguments ((tool tool-test-native-decoder) arguments)
  "Detach ARGUMENTS without invoking the textual specialization."
  (declare (ignore tool))
  (json-normalize arguments))

(-> test-tool-native-dispatch () null)
(defun test-tool-native-dispatch ()
  "Exercise native ingress, correction metadata and custom decoder dispatch."
  (let* ((registry   (make-instance 'tool-registry))
         (context    (make-instance 'tool-context :registry registry :call-id "native-call"))
         (schema     (tool-object-schema (json-object "label" (tool-string-property "Label")) nil))
         (ordinary   (make-instance 'tool :namespace "native" :name "ordinary"
                                    :description "Capture native input." :parameters schema
                                    :correction-metadata-p t))
         (textual    (make-instance 'tool-test-text-decoder
                                    :namespace "native" :name "textual"
                                    :description "Capture custom text." :parameters schema))
         (opted-in   (make-instance 'tool-test-native-decoder
                                    :namespace "native" :name "opted-in"
                                    :description "Capture custom native input." :parameters schema))
         (job-input  (json-object "limit" 1))
         (received   nil)
         (executions 0))
    (dolist (tool (list ordinary textual opted-in))
      (tool-registry-register registry tool))
    (task-augment-tool-registry registry)
    (test-call-with-function-replacements
     (list (list 'tool-execute-with-contracts
                 (lambda (tool execution-context arguments)
                   (declare (ignore tool))
                   (test-assert (eq execution-context context)
                                "native dispatch supplies the original capability context")
                   (incf executions)
                   (setf received arguments)
                   (tool-success "executed")))
           (list 'task-json-normalize
                 (lambda (arguments)
                  (when (eq arguments job-input)
                     (json-object "limit" 2)))))
     (lambda ()
        (let* ((arguments (json-object "label" "input" "corrects_previous" t))
               (call      (json-object "namespace" "native" "name" "ordinary"
                                       "call_id" "native-call" "arguments" arguments))
               (result    (tool-registry-execute-native-call registry call context)))
          (test-assert (tool-result-success-p result) "native input reaches contract dispatch")
          (test-assert (and (string= (gethash "label" received) "input")
                            (gethash "corrects_previous" arguments)
                            (not (nth-value 1 (gethash "corrects_previous" received))))
                       "native dispatch consumes correction metadata without mutating caller arguments"))
       (let ((before executions))
         (test-assert
          (not (tool-result-success-p
                (tool-registry-execute-call
                 registry (json-object "namespace" "native" "name" "ordinary"
                                       "native" t "arguments" (json-object)) context)))
          "provider metadata cannot select native decoding")
         (test-assert (= executions before) "invalid textual ingress never executes"))
       (test-assert
        (tool-result-success-p
         (tool-registry-execute-native-call
          registry (json-object "namespace" "native" "name" "ordinary") context))
        "absent native arguments default to an empty object")
       (test-assert
        (eq (tool-result-error-code
             (tool-registry-execute-native-call
              registry (json-object "namespace" "native" "name" "ordinary"
                                    "arguments" (json-object "unknown" t)) context))
            ':unknown-arguments)
        "native calls pass through shared schema mechanics")
       (dolist (tool (list textual opted-in))
         (test-assert
          (tool-result-success-p
           (tool-registry-execute-native-call
            registry (json-object "namespace" "native" "name" (tool-name tool)
                                   "arguments" (json-object "label" "input")) context))
          "custom decoder calls reach shared dispatch"))
       (test-assert (and (= (length (tool-test-decoder-sources textual)) 1)
                         (stringp (first (tool-test-decoder-sources textual)))
                         (null (tool-test-decoder-sources opted-in)))
                    "custom textual decoding is retained unless explicitly opted in")
       (test-assert
        (and (tool-result-success-p
              (tool-registry-execute-native-call
               registry (json-object "namespace" "job" "name" "list"
                                     "arguments" job-input) context))
             (eql (gethash "limit" received) 2))
        "native job dispatch forwards arguments through the task JSON policy"))))
  nil)

(-> test-tool-native-result-boundaries () null)
(defun test-tool-native-result-boundaries ()
  "Test that delivered native data is detached from producer data. Test that result changes invalidate native data."
  (let* ((source (json-object "value" "delivered"))
         (result (tool-success (json-encode source) :native-value source :native-present-p t)))
    (setf (gethash "value" source) "changed")
    (test-assert (and (tool-result-native-present-p result)
                      (string= (gethash "value" (tool-result-native-value result)) "delivered"))
                 "native results detach the delivered snapshot from producer mutation")
    (tool-result-append-notes result '("Adjusted an argument."))
    (test-assert (and (not (tool-result-native-present-p result))
                      (null (tool-result-native-value result)))
                 "result annotations invalidate native data"))
  (let ((result (tool-success "text" :content-blocks '("text"))))
    (tool-result-append-notes result '("Adjusted an argument."))
    (test-assert (= 2 (length (tool-result-content-blocks result)))
                 "a note is added to the content blocks"))
  (dolist (spill-p '(nil t))
    (let* ((value   (json-object "body" (make-string 9000 :initial-element #\x)))
           (offered nil)
           (*tool-result-overflow-function*
             (lambda (text)
               (setf offered text)
               (when spill-p "context:native-result")))
           (result  (tool-success (json-encode value) :native-value value :native-present-p t)))
      (test-assert (and offered (not (tool-result-native-present-p result))
                        (null (tool-result-native-value result)))
                   "clipped and spilled results do not expose hidden complete native data")))
  (let ((result (tool-success "arbitrary report" :native-value (json-object) :native-present-p t)))
    (test-assert (not (tool-result-native-present-p result))
                 "arbitrary reports have no available native data"))
  nil)


;;;; -- Subsystem Tests --

(defclass tool-test-overflow-tool (tool)
  ()
  (:documentation "A tool returning one deliberately oversized result."))

(defmethod tool-execute ((tool tool-test-overflow-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Return a deterministic result far above the bounded result limit."
  (declare (ignore tool context))
  (tool-success (tool-tests--overflow-text)))

(-> tool-tests--overflow-text () string)
(defun tool-tests--overflow-text ()
  "Return deterministic content larger than the bounded result limit."
  (with-output-to-string (stream)
    (loop for line from 1 to 700
          do (format stream "overflow line ~D~%" line))))

(-> test-tool-result-overflow () null)
(defun test-tool-result-overflow ()
  "Test oversized tool results staying readable through context objects."
  (let* ((registry      (make-default-tool-registry))
         (configuration (test-configuration))
         (root          (test-configuration-root configuration)))
    (unwind-protect
         (let* ((conversation (conversation-create configuration
                                                   :identifier "tool-overflow"))
                (context      (make-instance 'tool-context
                                             :configuration configuration
                                             :worker        nil
                                             :conversation  conversation))
                (full-text    (tool-tests--overflow-text)))
           (tool-registry-register
            registry
            (make-instance 'tool-test-overflow-tool
                           :namespace   "test"
                           :name        "overflow"
                           :description "Return an oversized test result."
                           :parameters  (json-object
                                         "type" "object"
                                         "properties" (json-object)
                                         "additionalProperties" (json-false))))
           (let* ((result       (tool-registry-execute-call
                                 registry
                                 (json-object "namespace" "test"
                                              "name" "overflow"
                                              "arguments" "{}")
                                 context))
                  (content      (tool-result-content result))
                  (marker       "read the complete result at context:")
                  (marker-start (search marker content)))
             (test-assert (tool-result-success-p result)
                          "oversized tool results still succeed")
             (test-assert (< (length content) (length full-text))
                          "oversized tool results stay bounded")
             (test-assert marker-start
                          "truncation notices name a durable context URI")
             (let* ((digest-start (+ marker-start (length marker)))
                    (digest-end   (or (position-if-not
                                       (lambda (character)
                                         (find character "0123456789abcdef"))
                                       content
                                       :start digest-start)
                                      (length content)))
                    (digest       (subseq content digest-start digest-end)))
               (multiple-value-bind (object stored)
                   (rlm-context-object-find configuration digest)
                 (test-assert (and object (string= stored full-text))
                              "the spilled context object holds the complete result"))
               (let ((window (tool-registry-execute-call
                              registry
                              (json-object
                               "namespace" "resource"
                               "name" "read"
                               "arguments"
                               (json-encode
                                (json-object "uri" (format nil "context:~A" digest)
                                             "start-line" 695
                                             "line-count" 10)))
                              context)))
                 (test-assert (and (tool-result-success-p window)
                                   (search "overflow line 700"
                                           (tool-result-content window)))
                              "the discarded tail stays readable at the context URI"))))
           (let ((small (tool-registry-execute-call
                         registry
                         (json-object "namespace" "missing"
                                      "name" "operation"
                                      "arguments" "{}")
                         context)))
             (test-assert (null (search "context:" (tool-result-content small)))
                          "small results carry no overflow notice")))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> tool-tests--web-gist-call (tool-registry tool-context json-object) tool-result)
(defun tool-tests--web-gist-call (registry context arguments)
  "Dispatch one web_extra.gist call with JSON ARGUMENTS."
  (tool-registry-execute-call
   registry
   (json-object "namespace" "web_extra" "name" "gist"
                "arguments" (json-encode arguments))
   context))

(-> test-web-gist-tool () null)
(defun test-web-gist-tool ()
  "Test web_extra.gist registration, JSON argument validation, and result delivery."
  (with-test-configuration (configuration)
    (let* ((registry (make-default-tool-registry))
           (tool     (tool-registry-find registry "web_extra" "gist"))
           (context  (make-instance
                      'tool-context :configuration configuration :worker nil
                      :conversation (conversation-create configuration)))
           (fetched  nil))
      (test-assert tool "the default registry contains web_extra.gist")
      (test-assert
       (gethash "url" (json-get (tool-parameters tool) "properties"))
       "web_extra.gist declares its url argument")
      (test-call-with-function-replacements
       (list (list 'fetch-gist:markdown-from-url
                   (lambda (url)
                     (push url fetched)
                     (format nil "# Example Page~%~%Content."))))
       (lambda ()
         (let* ((url    "https://example.com/docs")
                (result (tool-tests--web-gist-call registry context (json-object "url" url))))
           (test-assert
            (and (tool-result-success-p result)
                 (equal fetched (list url))
                 (search "Content." (tool-result-content result)))
            "a JSON URL reaches the retriever and its result reaches the caller"))
         (let ((fetch-count (length fetched)))
           (dolist (arguments
                    (list (json-object)
                          (json-object "url" "")
                          (json-object "url" 42)
                          (json-object "url" nil)))
             (test-assert
              (not (tool-result-success-p
                    (tool-tests--web-gist-call registry context arguments)))
              "invalid or missing JSON arguments produce a failed tool call"))
           (test-assert (= fetch-count (length fetched))
                        "invalid JSON arguments are rejected before retrieval"))))))
  nil)

(-> test-web-gist-retrieval () null)
(defun test-web-gist-retrieval ()
  "Exercise the pinned fetch-gist API, native HTTP failures, and result bounds."
  (with-test-configuration (configuration)
    (let* ((registry       (make-default-tool-registry))
           (context        (make-instance
                            'tool-context :configuration configuration :worker nil
                            :conversation (conversation-create configuration)))
           (url            "https://example.com/page")
           (large-markdown (make-string 12000 :initial-element #\a)))
      (test-call-with-function-replacements
       (list (list 'dex:get
                   (lambda (requested &rest options)
                     (declare (ignore options))
                     (error 'dexador.error:http-request-not-found
                            :body "missing page" :status 404 :headers (json-object)
                            :uri (quri:uri requested) :method ':get))))
       (lambda ()
         (let ((result (tool-tests--web-gist-call
                        registry context (json-object "url" url))))
           (test-assert
            (and (not (tool-result-success-p result))
                 (search "web_extra.gist" (tool-result-content result))
                 (search "404" (tool-result-content result)))
            "native Dexador HTTP failures become named tool failures"))))
      (test-call-with-function-replacements
       (list (list 'dex:get
                   (lambda (requested &rest options)
                     (declare (ignore options))
                     (values large-markdown 200
                             (json-object "content-type" "text/markdown")
                             (quri:uri requested)))))
       (lambda ()
         (let* ((result  (tool-tests--web-gist-call
                          registry context (json-object "url" url)))
                (content (tool-result-content result)))
           (test-assert
            (and (tool-result-success-p result)
                 (< (length content) (length large-markdown))
                 (search "context:" content))
            "large page results include a bounded excerpt and context URI"))))))
  nil)

(-> tool-tests--web-search-call (tool-registry tool-context json-object) tool-result)
(defun tool-tests--web-search-call (registry context arguments)
  "Dispatch one web_extra.search call with JSON ARGUMENTS."
  (tool-registry-execute-call
   registry
   (json-object "namespace" "web_extra" "name" "search"
                "arguments" (json-encode arguments))
   context))

(-> tool-tests--web-search-load-configuration (configuration) configuration)
(defun tool-tests--web-search-load-configuration (configuration)
  "Load preferences and environment values using the isolated roots of CONFIGURATION."
  (configuration-create :source-root       (config :source-root configuration)
                        :working-directory (config :working-directory configuration)
                        :config-root       (config :config-root configuration)
                        :data-root         (config :data-root configuration)
                        :state-root        (config :state-root configuration)
                        :cache-root        (config :cache-root configuration)
                        :model "gpt-6.1-sol" :telemetry-enabled-p nil))

(-> test-web-search-registration () null)
(defun test-web-search-registration ()
  "Test that settings changes add and remove SearXNG search registration."
  (with-test-environment (("AUTOLITH_SEARXNG_ENDPOINT" nil))
    (with-test-configuration (configuration)
      (let* ((registry    (make-default-tool-registry :configuration configuration))
             (application (make-instance 'application :configuration configuration
                                         :tool-registry              registry
                                         :conversation               (conversation-create configuration)
                                         :world-server               (test-world-server configuration))))
        (test-assert (null (tool-registry-find registry "web_extra" "search"))
                     "an unset endpoint omits search from the registry")
        (test-assert (null (tool-registry-find (make-default-tool-registry) "web_extra" "search"))
                     "a registry without configuration omits search")
        (dolist (endpoint '("http://localhost:8080/" "https://search.example/proxy/search"))
          (application--builtin-settings-command application :searxng-endpoint endpoint)
          (test-assert (and (tool-registry-find registry "web_extra" "search")
                            (tool-registry-resolve registry "web_extra.search")
                            (tool-registry-find (make-default-tool-registry :configuration configuration)
                                                "web_extra" "search"))
                       "configured search is registered for current and new registries")
          (test-assert (equal (config :searxng-endpoint configuration) endpoint)
                       "the settings command stores the endpoint"))
        (let ((fresh (tool-tests--web-search-load-configuration configuration)))
          (test-assert (equal (config :searxng-endpoint fresh) "https://search.example/proxy/search")
                       "a fresh configuration reads the saved endpoint"))
        (dolist (endpoint '(nil "" "   "))
          (application--builtin-settings-command application :searxng-endpoint "http://localhost:8080/search")
          (application--builtin-settings-command application :searxng-endpoint endpoint)
          (test-assert (and (null (config :searxng-endpoint configuration))
                            (null (tool-registry-find registry "web_extra" "search")))
                       "clearing the setting removes the current search registration"))
        (dolist (endpoint '(42 "search.example" "ftp://search.example/" "https:///search"
                            "http://user:secret@search.example/" "https://search.example/?token=x"
                            "https://search.example/#fragment" "http://bad host/search"))
          (test-assert
           (handler-case
               (progn (application--builtin-settings-command application :searxng-endpoint endpoint) nil)
             (setting-invalid () t))
           "invalid endpoints are rejected through settings"))
        (with-test-environment (("AUTOLITH_SEARXNG_ENDPOINT" "http://localhost:8080/search"))
          (let ((from-environment (tool-tests--web-search-load-configuration configuration)))
            (test-assert
             (tool-registry-find (make-default-tool-registry :configuration from-environment)
                                 "web_extra" "search")
             "the endpoint environment variable enables search"))))))
  nil)

(-> test-web-search-tool () null)
(defun test-web-search-tool ()
  "Test that search dispatch encodes requests and delivers SearXNG JSON results."
  (with-test-configuration (configuration)
    (setf (config :searxng-endpoint configuration) "https://search.example/proxy/search")
    (let* ((registry (make-default-tool-registry :configuration configuration))
           (context  (make-instance 'tool-context :configuration configuration :worker nil))
           (requests nil)
           (document (json-object "query" "čaj & lisp +" "results"
                                  (vector (json-object "title" "Tea and Lisp"
                                                       "url" "https://example.com/tea"
                                                       "content" "A search snippet."))
                                  "suggestions" #("Common Lisp tea"))))
      (test-call-with-function-replacements
       (list (list 'dexador:get
                   (lambda (url &rest options)
                     (push (list url options) requests)
                     (values (json-encode document) 200))))
       (lambda ()
         (let* ((result     (tool-tests--web-search-call
                             registry context (json-object "query" "čaj & lisp +" "page" 2
                                                           "language" "cs" "time-range" "month")))
                (url        (quri:uri (first (first requests))))
                (parameters (quri:url-decode-params (quri:uri-query url))))
           (test-assert (and (tool-result-success-p result)
                             (string= (quri:uri-host url) "search.example")
                             (string= (quri:uri-path url) "/proxy/search"))
                        "search uses the configured instance and path")
           (test-assert (equal parameters '(("q" . "čaj & lisp +") ("format" . "json")
                                            ("pageno" . "2") ("language" . "cs")
                                            ("time_range" . "month")))
                        "query text and optional filters reach SearXNG as encoded parameters")
           (test-assert (equalp (json-decode (tool-result-content result)) document)
                        "results and search metadata reach the caller"))
         (tool-tests--web-search-call registry context (json-object "query" "default page"))
         (test-assert (equal (cdr (assoc "pageno" (quri:url-decode-params
                                                   (quri:uri-query (quri:uri (first (first requests)))))
                                        :test #'equal))
                             "1")
                      "search defaults to the first page")
         (let ((count (length requests)))
           (dolist (arguments (list (json-object) (json-object "query" "")
                                    (json-object "query" "   ") (json-object "query" 42)
                                    (json-object "query" "q" "page" 0)
                                    (json-object "query" "q" "page" "two")
                                    (json-object "query" "q" "language" 42)
                                    (json-object "query" "q" "time-range" "week")))
             (test-assert (not (tool-result-success-p
                                (tool-tests--web-search-call registry context arguments)))
                          "invalid search arguments fail before the HTTP request"))
           (test-assert (= count (length requests)) "invalid arguments send no HTTP requests"))
         (setf (config :searxng-endpoint configuration) nil)
         (test-assert (not (tool-result-success-p
                            (tool-tests--web-search-call registry context (json-object "query" "stale"))))
                      "a stale tool invocation fails if the endpoint has been cleared")))))
  nil)

(-> test-web-search-failures () null)
(defun test-web-search-failures ()
  "Test that empty results succeed and HTTP, JSON and transport failures are reported."
  (with-test-configuration (configuration)
    (setf (config :searxng-endpoint configuration) "http://localhost:8080/search")
    (let ((registry (make-default-tool-registry :configuration configuration))
          (context  (make-instance 'tool-context :configuration configuration :worker nil)))
      (dolist (case '(("{\"results\":[]}" 200 t)
                      ("not json" 200 nil) ("{}" 200 nil)
                      ("{\"results\":\"invalid\"}" 200 nil)
                      ("[]" 200 nil) ("{\"results\":[]}" 503 nil)))
        (destructuring-bind (body status success-p) case
          (test-call-with-function-replacements
           (list (list 'dexador:get
                       (lambda (url &rest options)
                         (declare (ignore url options))
                         (values body status))))
           (lambda ()
             (test-assert (eq (tool-result-success-p
                               (tool-tests--web-search-call registry context (json-object "query" "q")))
                             success-p)
                          "search validates the response status and JSON shape")))))
      (dolist (failure '(:http :transport))
        (test-call-with-function-replacements
         (list (list 'dexador:get
                     (lambda (url &rest options)
                       (declare (ignore options))
                       (if (eq failure ':http)
                           (error 'dexador.error:http-request-forbidden
                                  :body "private response body" :status 403
                                  :headers (json-object) :uri (quri:uri url) :method ':get)
                           (error 'simple-error :format-control "private transport detail")))))
         (lambda ()
           (let* ((result  (tool-tests--web-search-call registry context (json-object "query" "q")))
                  (content (tool-result-content result)))
             (test-assert (and (not (tool-result-success-p result))
                               (search "SearXNG" content)
                               (not (search "private" content))
                               (or (not (eq failure ':http)) (search "403" content)))
                          "HTTP and transport conditions become bounded named tool failures")))))))
  nil)

(-> test-tool-registry () null)
(defun test-tool-registry ()
  "Test tool schemas, dispatch failure handling, and runtime lifecycle cleanup."
  (let* ((registry      (make-default-tool-registry))
         (configuration (test-configuration))
         (root          (test-configuration-root configuration)))
    (unwind-protect
         (let* ((conversation (conversation-create configuration
                                                   :identifier "tool-registry"))
                (context      (make-instance 'tool-context
                                             :configuration configuration
                                             :worker        nil
                                             :conversation  conversation))
                (unknown-call (json-object
                               "namespace" "missing"
                               "name" "operation"
                               "arguments" "{}"))
                (result       (tool-registry-execute-call
                               registry unknown-call context)))
           (let ((immutable-registry
                   (make-default-tool-registry :immutable-p t)))
             (dolist (name '("status" "diff"))
               (test-assert (tool-registry-find immutable-registry "self" name)
                            (format nil "immutable mode retains self.~A" name)))
             (test-assert
              (and (tool-registry-find immutable-registry "lisp" "describe")
                   (tool-registry-find immutable-registry "lisp" "source"))
              "immutable mode retains active-image inspection through Lisp targets")
             (dolist (name '("eval" "define" "set"
                             "discard" "exercise" "commit"))
               (test-assert
                (null (tool-registry-find immutable-registry "self" name))
                (format nil "immutable mode omits self.~A" name))))
           (let ((old-registry (make-instance 'tool-registry))
                 (new-registry (make-instance 'tool-registry)))
             (labels ((register-name (candidate canonical-name)
                        (let ((separator (position #\. canonical-name)))
                          (tool-registry-register
                           candidate
                           (make-instance
                            'tool
                            :namespace   (subseq canonical-name 0 separator)
                            :name        (subseq canonical-name (1+ separator))
                            :description "Tool capability diff test."
                            :parameters  (tool-object-schema (json-object) nil))))))
               (dolist (name '("z.last" "a.keep" "m.remove"))
                 (register-name old-registry name))
               (dolist (name '("y.add" "a.keep" "b.add"))
                 (register-name new-registry name)))
             (multiple-value-bind (added removed)
                 (tool-registry-capability-diff old-registry new-registry)
               (test-assert
                (equal added '("b.add" "y.add"))
                "tool registry diffs additions in deterministic lexical order")
               (test-assert
                (equal removed '("m.remove" "z.last"))
                "tool registry diffs removals in deterministic lexical order")))
           (test-assert
            (and (tool-registry-find registry "resource" "read")
                 (tool-registry-find registry "resource" "edit")
                 (null (tool-registry-find registry "fs" "read"))
                 (null (tool-registry-find registry "fs" "edit")))
            "existing-file access is exposed only through the resource protocol")
           (test-assert (not (tool-result-success-p result))
                        "unknown provider calls produce a correlated tool failure")
           (test-assert (eq (tool-result-error-code result) ':invalid-arguments)
                        "Invalid tool calls carry a stable failure category.")
           (dolist (correction-p '(nil t))
             (let* ((probe-registry (make-instance 'tool-registry))
                    (executed-p     nil)
                    (received       nil)
                    (schema         (tool-object-schema
                                     (json-object "path" (tool-string-property "Path")) '("path"))))
               (tool-registry-register
                probe-registry
                (make-instance 'tool :namespace "probe" :name "contract"
                                    :description "Exercise argument mechanics projection."
                                    :parameters schema :correction-metadata-p correction-p))
               (test-call-with-function-replacements
                (list (list 'tool-execute-with-contracts
                            (lambda (tool context arguments)
                              (declare (ignore tool context))
                              (setf executed-p t received arguments)
                              (tool-success "executed"))))
                (lambda ()
                  (let* ((result  (tool-registry-execute-call
                                   probe-registry
                                   (json-object "namespace" "probe" "name" "contract"
                                                "arguments" "{\"pah\":\"workspace:probe\"}") context))
                         (content (tool-result-content result))
                         (retry   (json-decode (subseq content (position #\{ content)))))
                    (test-assert (and (not executed-p)
                                      (eq (tool-result-error-code result) ':unknown-arguments))
                                 "argument mechanics rejects before dispatch")
                    (test-assert (and (equal (json-get retry "namespace") "probe")
                                      (equal (json-get retry "name") "contract")
                                      (equal (json-get (json-get retry "arguments") "path") "workspace:probe"))
                                 "mechanics retry carries tool identity and supplied value"))
                  (let ((result (tool-registry-execute-call
                                 probe-registry
                                 (json-object "namespace" "probe" "name" "contract"
                                              "arguments" "{\"path\":\"workspace:probe\",\"corrects_previous\":false}") context)))
                    (test-assert (eq executed-p correction-p)
                                 "correction metadata is permitted only for opted-in tools")
                    (if correction-p
                        (test-assert (and (tool-result-success-p result)
                                          (not (nth-value 1 (gethash "corrects_previous" received))))
                                     "opted-in correction metadata is consumed before dispatch")
                        (test-assert (eq (tool-result-error-code result) ':unknown-arguments)
                                     "ordinary closed schemas reject correction metadata")))))))
           (test-assert (eq (tool-result-error-code (tool-failure "private report")) ':tool-failure)
                        "Every directly returned failure receives a content-independent fallback code.")
           (let* ((commands
                    (json-object
                     "search_query"
                     (json-array
                      (json-object "q" "current UTC date"))))
                  (provider (provider-create configuration))
                  (request  (web--search-request context provider commands)))
              (test-assert
               (string=
                (provider-standalone-web-search-endpoint provider)
                "https://chatgpt.com/backend-api/codex/alpha/search")
               "web.run derives the standalone provider search endpoint")
             (test-assert
              (string= (json-get
                        (aref (json-get (json-get request "commands")
                                        "search_query")
                              0)
                        "q")
                       "current UTC date")
              "web.run passes Codex search commands to provider search")
             (test-assert
              (json-false-p (gethash "external_web_access" (json-get request "settings")))
              "cached web.run requests forbid direct web access")
             (let ((live-request
                     (web--search-request
                      context
                      (provider-create (configuration-copy configuration :web-search-mode ':live))
                      commands)))
               (test-assert
                (eq (json-get (json-get live-request "settings")
                              "external_web_access") t)
                "live web.run requests permit direct web access"))
             (let ((indexed-request
                     (web--search-request
                      context
                      (provider-create (configuration-copy configuration :web-search-mode ':indexed))
                      commands)))
               (test-assert
                (string= (json-get (json-get indexed-request "settings")
                                   "external_web_access")
                         "indexed")
                "indexed web.run requests select Codex's indexed search mode"))
             (let ((parameters
                     (tool-parameters (tool-registry-find registry "web" "run"))))
               (test-assert
                (gethash "search_query" (json-get parameters "properties"))
                "web.run declares Codex's search-query command")
               (test-assert
                (gethash "time" (json-get parameters "properties"))
                "web.run declares Codex's time command"))))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  (let* ((registry     (make-instance 'tool-registry))
         (empty-schema (tool-object-schema (json-object) nil))
         (replaceable
           (make-instance 'tool
                          :namespace   "second"
                          :name        "replaceable"
                          :description "Original registered tool."
                          :parameters  empty-schema))
         (first
           (make-instance 'tool
                          :namespace   "first"
                          :name        "one"
                          :description "Later namespace tool."
                          :parameters  empty-schema))
         (second
           (make-instance 'tool
                          :namespace   "second"
                          :name        "two"
                          :description "Later tool in the first namespace."
                          :parameters  empty-schema))
         (replacement
           (make-instance 'tool
                          :namespace   "second"
                          :name        "replaceable"
                          :description "Replacement registered tool."
                          :parameters  empty-schema)))
    (dolist (tool (list replaceable first second replacement))
      (tool-registry-register registry tool))
    (test-assert
     (and (eq (tool-registry-find registry "second" "replaceable") replacement)
          (equal (mapcar #'tool-canonical-name (tool-registry-tools registry))
                 '("second.replaceable" "first.one" "second.two")))
     "replacement lookup changes the object without moving its presentation position")
    (let ((projection (tool-registry-tools registry)))
      (setf (first projection) first)
      (test-assert
       (equal (mapcar #'tool-canonical-name (tool-registry-tools registry))
              '("second.replaceable" "first.one" "second.two"))
       "the public tool list is detached from registry storage"))
    (let ((schemas (tool-registry-provider-schemas registry)))
      (test-assert
       (and (equalp
             (map 'vector (lambda (schema) (json-get schema "name")) schemas)
             #("second" "first"))
            (equalp
             (map 'vector
                  (lambda (schema) (json-get schema "name"))
                  (json-get (aref schemas 0) "tools"))
             #("replaceable" "two")))
       "provider schemas preserve first-seen namespace and tool order"))
    (test-assert
     (zerop (length (tool-registry-provider-schemas registry :canonical-names nil)))
     "an explicit empty selection advertises no tools"))
  (let ((registry         (make-instance 'tool-registry))
        (runtime-identity (list ':shared-runtime))
        (close-count      0)
        (resume-count     0)
        (events           nil))
    (flet ((make-runtime-tool (name)
             "Return one test tool sharing the lexical runtime counters."
             (make-instance
              'tool-test-runtime-tool
              :namespace        "test"
              :name             name
              :description      "Exercise the runtime lifecycle protocol."
              :parameters       (tool-object-schema (json-object) nil)
              :runtime-identity runtime-identity
              :close-function
              (lambda ()
                (incf close-count)
                (push (list name ':close) events))
              :resume-function
              (lambda ()
                (incf resume-count)
                (push (list name ':resume) events)))))
      (tool-registry-register registry (make-runtime-tool "first"))
      (tool-registry-register registry (make-runtime-tool "second"))
      (tool-registry-close-runtime-state registry)
      (tool-registry-resume-runtime-state registry)
      (test-assert (= close-count 1)
                   "a shared tool runtime closes exactly once per registry")
      (test-assert (= resume-count 1)
                   "a shared tool runtime resumes exactly once per registry")
      (test-assert
       (equal (nreverse events)
              '(("second" :close) ("first" :resume)))
       "runtime operations select the representative for their traversal direction")))
  (let ((registry     (make-instance 'tool-registry))
        (close-order  nil)
        (resume-order nil)
        (failure      nil))
    (flet ((make-runtime-tool
               (&key name identity priority close-function resume-function)
             "Return one independently identified close-test tool."
             (make-instance
              'tool-test-runtime-tool
              :namespace        "failure-test"
              :name             name
              :description      "Exercise complete runtime cleanup after failure."
              :parameters       (tool-object-schema (json-object) nil)
              :runtime-identity identity
              :close-priority   priority
              :close-function   close-function
              :resume-function  resume-function)))
      (tool-registry-register
       registry
       (make-runtime-tool
        :name     "failure"
        :identity (list ':failure)
        :priority 50
        :close-function
        (lambda ()
          (push ':failure close-order)
          (error "expected runtime close failure"))
        :resume-function
        (lambda () (push ':failure resume-order))))
      (tool-registry-register
       registry
       (make-runtime-tool
        :name            "later"
        :identity        (list ':later)
        :priority        100
        :close-function  (lambda () (push ':later close-order))
        :resume-function (lambda () (push ':later resume-order))))
      (setf failure
            (handler-case
                (progn
                  (tool-registry-close-runtime-state registry)
                  nil)
              (error (condition)
                condition)))
      (test-assert failure
                   "runtime closure reports the first cleanup failure")
      (test-assert (equal (nreverse close-order) '(:later :failure))
                   "runtime closure unwinds dependencies and survives a failure")
      (tool-registry-resume-runtime-state registry)
      (test-assert (equal (nreverse resume-order) '(:failure :later))
                   "runtime restart restores dependencies before dependents")))
  nil)

(-> test-tool-argument-name-correction () null)
(defun test-tool-argument-name-correction ()
  "Test that underscore-spelled argument names are corrected to declared names."
  (let* ((configuration (test-configuration))
         (conversation  (conversation-create configuration
                                              :identifier "tool-argument-name-correction"))
         (context       (make-instance 'tool-context
                                       :configuration configuration
                                       :worker        nil
                                       :conversation  conversation))
         (registry      (make-instance 'tool-registry))
         (executed-p    nil)
         (received      nil)
         (schema        (tool-object-schema
                         (json-object
                            "path"    (tool-string-property "Path")
                            "count"   (tool-integer-property "Count")
                            "flag"    (tool-boolean-property "Flag")
                          "options" (tool-object-schema
                                      (json-object "deep-name" (tool-string-property "Deep name"))
                                      '("deep-name"))
                          "rows"    (json-object "type" "array"
                                                 "items" (tool-object-schema
                                                           (json-object "row-id" (tool-string-property "Row id"))
                                                           '("row-id"))))
                         '("path"))))
    (tool-registry-register
     registry
     (make-instance 'tool :namespace "probe" :name "contract"
                    :description "Exercise underscore argument name correction."
                    :parameters  schema))
    (test-call-with-function-replacements
     (list (list 'tool-execute-with-contracts
                 (lambda (tool context arguments)
                   (declare (ignore tool context))
                   (setf executed-p t received arguments)
                   (tool-success "executed"))))
     (lambda ()
       (let ((result (tool-registry-execute-call
                      registry
                      (json-object "namespace" "probe" "name" "contract"
                                   "arguments" "{\"path\":\"workspace:probe\",\"options\":{\"deep_name\":\"x\"},\"rows\":[{\"row_id\":\"1\"}]}")
                      context)))
         (test-assert (tool-result-success-p result)
                      "underscore-spelled names are corrected and the call executes")
         (test-assert executed-p
                      "the corrected call reaches dispatch")
         (test-assert (equal (json-get received "path") "workspace:probe")
                      "declared names survive the correction")
         (test-assert (equal (json-get (json-get received "options") "deep-name") "x")
                      "nested object names are corrected")
         (test-assert (equal (json-get (aref (json-get received "rows") 0) "row-id") "1")
                      "array item names are corrected"))
       (let ((result (tool-registry-execute-call
                      registry
                      (json-object "namespace" "probe" "name" "contract"
                                   "arguments" "{\"path\":\"workspace:probe\",\"count\":\"7\"}")
                      context)))
         (test-assert (tool-result-success-p result)
                      "a declared integer accepts its decimal text")
         (test-assert (eql (json-get received "count") 7)
                      "the decimal text becomes an integer argument"))
       (let ((result (tool-registry-execute-call
                      registry
                      (json-object "namespace" "probe" "name" "contract"
                                   "arguments" "{\"path\":\"workspace:probe\",\"count\":\"7.5\"}")
                      context)))
         (test-assert (tool-result-success-p result)
                      "a non-integer spelling still reaches dispatch")
         (test-assert (equal (json-get received "count") "7.5")
                      "only exact decimal text becomes an integer"))
       (let ((result (tool-registry-execute-call
                      registry
                      (json-object "namespace" "probe" "name" "contract"
                                   "arguments" "{\"path\":\"workspace:probe\",\"flag\":\"true\"}")
                      context)))
         (test-assert (tool-result-success-p result)
                      "a declared boolean accepts its JSON spelling")
         (test-assert (json-true-p (json-get received "flag"))
                      "the true spelling becomes a JSON boolean"))
       (let ((result (tool-registry-execute-call
                      registry
                      (json-object "namespace" "probe" "name" "contract"
                                   "arguments" "{\"path\":\"workspace:probe\",\"flag\":\"maybe\"}")
                      context)))
         (test-assert (tool-result-success-p result)
                      "a non-boolean spelling still reaches dispatch")
         (test-assert (equal (json-get received "flag") "maybe")
                      "only exact JSON spellings become booleans"))
       (let ((result (tool-registry-execute-call
                      registry
                      (json-object "namespace" "probe" "name" "contract"
                                   "arguments" "{\"path\":\"workspace:probe\",\"options\":{\"deep_name\":\"under\",\"deep-name\":\"declared\"}}")
                      context)))
         (test-assert (tool-result-success-p result)
                      "a call carrying both spellings still executes")
         (test-assert (equal (json-get (json-get received "options") "deep-name") "declared")
                      "the declared spelling wins when both arrive"))
       (let ((result (tool-registry-execute-call
                      registry
                      (json-object "namespace" "probe" "name" "contract"
                                   "arguments" "{\"path\":\"workspace:probe\",\"pah_pah\":\"x\"}")
                      context)))
         (test-assert (eq (tool-result-error-code result) ':unknown-arguments)
                      "an undeclared underscore name is still rejected"))
       (tool-registry-register
        registry
        (make-instance 'tool :namespace "probe" :name "boolean-branch"
                       :description "Exercise a boolean schema branch."
                       :parameters
                       (json-object
                        "type" "object"
                        "properties" (json-object
                                      "path" (tool-string-property "Path")
                                      "deep-name" (tool-string-property "Deep name"))
                        "required" (vector "path")
                        "additionalProperties" (json-false)
                        "oneOf" (vector (json-false)
                                        (json-object "type" "object")))))
       (let ((result (tool-registry-execute-call
                      registry
                      (json-object "namespace" "probe" "name" "boolean-branch"
                                   "arguments" "{\"path\":\"workspace:probe\",\"deep_name\":\"x\"}")
                      context)))
         (test-assert (tool-result-success-p result)
                      "a boolean schema branch does not abort name correction")
         (test-assert (equal (json-get received "deep-name") "x")
                      "names are still corrected alongside a boolean branch"))))))

(-> test-workspace-tools () null)
(defun test-workspace-tools ()
  "Test workspace image inspection and bounded shell commands."
  (let* ((registry           (make-default-tool-registry))
         (base-configuration (test-configuration))
         (root               (test-configuration-root base-configuration))
         (configuration
           (configuration-copy base-configuration :working-directory root)))
    (unwind-protect
         (let ((conversation (conversation-create configuration
                                                  :identifier "workspace")))
           (labels ((run (namespace name &rest arguments)
                      "Execute NAMESPACE.NAME with ARGUMENTS through the registry."
                      (tool-registry-execute-call
                       registry
                       (json-object "namespace" namespace
                                    "name" name
                                    "arguments" (json-encode
                                                 (apply #'json-object
                                                        arguments)))
                       (make-instance 'tool-context
                                      :configuration configuration
                                      :worker        nil
                                      :conversation  conversation
                                      :command-authorization-function
                                      (lambda (command directory)
                                        (declare (ignore command directory))
                                        ':full-access)))))

             (let* ((image-path  (merge-pathnames "tool-image.png" root))
                    (image       (test-conversation--write-tiny-png image-path))
                    (result      (run "fs" "view-image"
                                      "path" (namestring image)))
                    (attachments (test-tool-result-images result)))
               (test-assert
                (and (tool-result-success-p result)
                     (= (length attachments) 1)
                     (probe-file
                      (image-attachment-pathname (first attachments))))
                "fs.view-image validates and privately preserves a local image")
               (test-assert
                (search "1x1, image/png" (tool-result-content result))
                "fs.view-image reports the prepared image metadata"))
             (let ((result (run "shell" "run"
                               "command" (test-fixture-shell-command
                                          *platform* "echo autolith-shell-works && exit 3"
                                          "Write-Output autolith-shell-works; exit 3"))))
               (test-assert (and (not (tool-result-success-p result))
                                 (eq (tool-result-error-code result) ':nonzero-exit))
                            "shell.run reports a nonzero command completion as failure")
               (test-assert (eql 3 (getf (tool-result-details result) :exit-code))
                            "shell.run reports nonzero exit codes")
               (test-assert (search "autolith-shell-works"
                                    (tool-result-content result))
                            "shell.run captures combined output"))
             (let* ((result
                      (run "shell" "run"
                           "command" (test-fixture-shell-command
                                      *platform* "printf '\\374\\022\\023\\265\\n'"
                                      "$s=[Console]::OpenStandardOutput(); $s.Write([byte[]](252,18,19,181,10),0,5); $s.Flush()")))
                    (content (tool-result-content result)))
               (test-assert (tool-result-success-p result)
                            "shell.run completes after invalid UTF-8 output")
               (test-assert
                (search (string (code-char #xFFFD)) content)
                "shell.run replaces invalid output bytes without losing status"))
             (let* ((target (merge-pathnames "denied-command.txt" root))
                    (result
                      (tool-registry-execute-call
                       registry
                       (json-object
                        "namespace" "shell"
                        "name" "run"
                        "arguments"
                        (json-encode
                         (json-object
                          "command"
                          (format nil "printf denied > ~A"
                                  (uiop:escape-shell-token
                                   (namestring target))))))
                       (make-instance 'tool-context
                                      :configuration configuration
                                      :worker        nil
                                      :conversation  conversation))))
               (test-assert (not (tool-result-success-p result))
                            "shell.run denies execution without authorization")
               (test-assert (not (probe-file target))
                            "a denied shell command has no side effects"))
             (let* ((inside (merge-pathnames "sandboxed-command.txt" root))
                    (outside
                      (merge-pathnames
                       (format nil "autolith-blocked-~A.txt" (make-identifier))
                       (user-homedir-pathname)))
                    (sandbox-configuration
                      (configuration-copy configuration
                                            :working-directory root)))
               (unwind-protect
                    (if (application--command-sandbox-available-p)
                        (let ((result
                                (tool-registry-execute-call
                                 registry
                                 (json-object
                                  "namespace" "shell"
                                  "name" "run"
                                  "arguments"
                                  (json-encode
                                   (json-object
                                    "command"
                                    (format nil
                                            (test-fixture-shell-command
                                             *platform* "printf ok > ~A; printf blocked > ~A"
                                             "[IO.File]::WriteAllText(~A,'ok'); [IO.File]::WriteAllText(~A,'blocked')")
                                            (test-fixture-shell-quote *platform* (namestring inside))
                                            (test-fixture-shell-quote *platform* (namestring outside))))))
                                 (make-instance
                                  'tool-context
                                  :configuration sandbox-configuration
                                  :worker        nil
                                  :conversation  conversation
                                  :command-authorization-function
                                  (lambda (command directory)
                                    (declare (ignore command directory))
                                    ':sandboxed)))))
                          (test-assert (probe-file inside)
                                       "the command sandbox permits workspace writes")
                          (let* ((home (platform-truename *platform* (user-homedir-pathname)))
                                 (temporary-home-p
                                   (and (test-fixture-available-p *platform* ':posix-shell)
                                        (or (uiop:subpathp home (platform-truename *platform* #p"/tmp/"))
                                            (uiop:subpathp
                                             home
                                             (platform-truename *platform* (uiop:temporary-directory)))))))
                            (test-assert
                             (eq (not (null (probe-file outside))) (not (null temporary-home-p)))
                             "the sandbox permits temporary roots and rejects other host writes")
                            (test-assert
                             (eq (tool-result-success-p result) (not (null temporary-home-p)))
                             "Rejected host writes produce a failed shell result")))
                        (test-withheld ':command-sandbox
                                       "sandboxed shell commands"))
                 (when (probe-file outside)
                   (delete-file outside))))
             (let ((result (run "shell" "run"
                                "command" "sleep 5"
                                "timeout-seconds" 1)))
                (test-assert (not (tool-result-success-p result))
                             "shell.run stops runaway commands"))))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-workspace-tool-outside-paths () null)
(defun test-workspace-tool-outside-paths ()
  "Test tool paths outside the workspace and source roots follow full-access approval."
  (with-test-configuration (base-configuration root)
    (let* ((workspace     (merge-pathnames "workspace/" root))
           (configuration (configuration-copy base-configuration :working-directory workspace))
           (sibling-asd   (merge-pathnames "sibling/sibling.asd" root))
           (registry      (make-default-tool-registry))
           (requests      nil))
      (flet ((context (decision)
               "Return a tool context whose command authorization answers DECISION."
               (make-instance 'tool-context
                              :configuration configuration
                              :worker        nil
                              :conversation  nil
                              :registry      registry
                              :command-authorization-function
                              (lambda (command directory)
                                (declare (ignore directory))
                                (push command requests)
                                decision)))
             (asd-path (context)
               "Resolve the sibling ASD as lisp.load-system does."
               (lisp-tool-asd-pathname context
                                       (json-object "asd" (uiop:native-namestring sibling-asd))
                                       "lisp.load-system")))
        (unwind-protect
             (let ((sibling-native nil))
               (ensure-directories-exist workspace)
               (ensure-directories-exist sibling-asd)
               (with-open-file (stream sibling-asd :direction ':output :if-exists ':supersede)
                 (write-line "(asdf:defsystem #:sibling)" stream))
               (setf sibling-native (uiop:native-namestring (truename sibling-asd)))
               (test-assert (uiop:pathname-equal (asd-path (context ':full-access))
                                                 (truename sibling-asd))
                            "full access lets lisp.load-system load an ASD outside the workspace")
               (test-assert (equal requests
                                   (list (format nil "lisp.load-system -- ~A"
                                                 (uiop:escape-shell-token sibling-native))))
                            "the approval request names the tool and the exact path")
               (dolist (decision '(:deny :sandboxed))
                 (test-assert
                  (handler-case (progn (asd-path (context decision)) nil)
                    (tool-error (condition)
                      (search "requires full-access approval" (princ-to-string condition))))
                  (format nil "a ~(~A~) decision refuses an outside path" decision)))
               (let* ((full-access (context ':full-access))
                      (tool        (tool-registry-find registry "lisp" "paren-check")))
                 (setf requests nil)
                 (test-assert
                  (and (tool-result-success-p
                        (tool-execute tool full-access (json-object "path" sibling-native)))
                       (= (length requests) 1))
                  "lisp.paren-check checks an approved file outside the workspace")
                 (let ((*workspace-tool-readable-roots* (list workspace)))
                   (dolist (target (list sibling-native
                                         (uiop:native-namestring
                                          (uiop:pathname-directory-pathname
                                           (truename sibling-asd)))))
                     (test-assert
                      (tool-result-success-p
                       (tool-execute tool full-access (json-object "path" target)))
                      (format nil "lisp.paren-check checks approved ~A outside a bound workspace"
                              target))))
                 (let* ((other                           (test-write-text (merge-pathnames "other/unbalanced file.lisp" root)
                                                                          "(defun incomplete ()"))
                        (other-native                    (uiop:native-namestring (platform-truename *platform* other)))
                        (scanner                         (symbol-function 'lisp-paren-check-path))
                        (observed                        nil)
                        (*workspace-tool-readable-roots* (list workspace)))
                   (flet ((check (path)
                            "Dispatch a path argument through the tool registry."
                            (tool-registry-execute-call
                             registry (json-object "namespace" "lisp" "name" "paren-check"
                                                   "arguments" (json-encode (json-object "path" path)))
                             full-access)))
                     (setf requests nil)
                     (test-call-with-function-replacements
                      (list (list 'lisp-paren-check-path
                                  (lambda (path &key readable-roots)
                                    (push readable-roots observed)
                                    (funcall scanner path :readable-roots readable-roots))))
                      (lambda ()
                        (dolist (invalid (list #() (vector sibling-native "") (vector sibling-native 4)))
                          (test-assert (not (tool-result-success-p (check invalid)))
                                       "Malformed batches fail."))
                        (test-assert (and (null requests) (null observed))
                                     "Validation precedes approval and scanning.")
                        (let* ((result (check (vector other-native sibling-native)))
                               (report (tool-result-content result))
                               (broken (search "unbalanced file.lisp" report))
                               (clean  (search "sibling.asd" report)))
                          (test-assert
                           (and (not (tool-result-success-p result)) broken clean (< broken clean)
                                (search "No unmatched or mismatched delimiters found" report :start2 clean))
                           "The batch reports a delimiter error and still checks the next path."))))
                     (test-assert
                      (equal (reverse requests)
                             (mapcar (lambda (path)
                                       (format nil "lisp.paren-check -- ~A" (uiop:escape-shell-token path)))
                                     (list other-native sibling-native)))
                      "Each external path requires a separate approval.")
                     (test-assert
                      (equal (mapcar (lambda (roots) (mapcar #'uiop:native-namestring roots))
                                     (reverse observed))
                             (loop for path in (list other sibling-asd)
                                   collect (list (uiop:native-namestring
                                                  (uiop:pathname-directory-pathname (platform-truename *platform* path)))
                                                 (uiop:native-namestring workspace))))
                      "Each external path adds a readable root only to its own scan.")))
                 (setf requests nil)
                 (workspace-tool-path full-access (uiop:native-namestring workspace))
                 (test-assert (null requests)
                              "paths inside the workspace need no approval")
                 (test-assert
                  (handler-case
                      (progn (workspace-tool-confined-path full-access sibling-native)
                             nil)
                    (tool-error ()
                      t))
                  "the sandbox's confined path stays inside the roots even with full access")))
          (tool-registry-close-runtime-state registry)))))
  nil)
