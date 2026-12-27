(in-package #:autolith)

;;;; -- Ollama Cloud Web Tests --

(-> ollama-web-tests--call
    (tool-registry tool-context &key (:url (option string)) (:commands (option json-object)))
    tool-result)
(defun ollama-web-tests--call (registry context &key url commands)
  "Invoke web_extra.gist for URL or web.run with COMMANDS through the tool registry."
  (tool-registry-execute-call
   registry
   (json-object "namespace" (if url "web_extra" "web")
                "name" (if url "gist" "run")
                "call_id" "ollama-web-test"
                "arguments" (json-encode (if url (json-object "url" url) commands)))
   context))

(-> ollama-web-tests--with-provider (configuration function function) *)
(defun ollama-web-tests--with-provider (configuration transport function)
  "Invoke FUNCTION with an Ollama Cloud provider, registry and no-agent tool context."
  (with-test-environment (("OLLAMA_API_KEY" "fixture-not-a-real-key"))
    (let* ((provider (make-instance 'ollama-cloud-provider
                                    :configuration      configuration
                                    :credential-manager (ollama-cloud-credential-manager-create configuration)
                                    :http-function      transport))
           (registry (make-default-tool-registry :configuration configuration))
           (context  (make-instance 'tool-context
                                    :configuration configuration
                                    :conversation  (conversation-create configuration)
                                    :call-id       "ollama-web-test"
                                    :worker        nil)))
      (test-call-with-function-replacements
       (list (list 'configuration-model-selected-p (constantly t))
             (list 'provider-create (constantly provider)))
       (lambda () (funcall function provider registry context))))))

(-> ollama-web-tests--retrievals (tool-context) list)
(defun ollama-web-tests--retrievals (context)
  "Return the durable gist observations in the test conversation."
  (let ((records nil))
    (conversation-map-records-reverse
     (tool-context-conversation context)
     (lambda (record)
       (when (eq (first record) ':web-retrieval)
         (push record records))))
    records))

(-> test-ollama-web-requests () null)
(defun test-ollama-web-requests ()
  "Test that commands in a mixed batch are sent in order to the native endpoints with authorization."
  (with-test-configuration (configuration)
    (setf (config :web-search-mode configuration) ':live)
    (let ((requests nil)
          (page     "https://example.test/article"))
      (ollama-web-tests--with-provider
       configuration
       (lambda (url &key method headers content want-stream)
         (test-assert (and (eq method ':post) (not want-stream)
                           (equal (rest (assoc "Authorization" headers :test #'string-equal))
                                  "Bearer fixture-not-a-real-key"))
                      "web requests use authenticated POST without streaming")
         (push (list url (json-decode content)) requests)
         (values (if (uiop:string-suffix-p url "/web_fetch")
                     "{\"title\":\"A page\",\"content\":\"Page body.\",\"links\":[\"https://example.test/next\"]}"
                     "{\"results\":[{\"title\":\"A result\",\"url\":\"https://example.test/source\",\"content\":\"Snippet.\"}]}")
                 200 nil))
       (lambda (provider registry context)
         (test-assert (equal (provider-standalone-web-search-endpoint provider)
                             "https://ollama.com/api/web_search")
                      "search uses the native API base")
         (let* ((result (ollama-web-tests--call
                         registry context
                         :commands (json-object
                                    "search_query" (vector (json-object "q" "first")
                                                           (json-object "q" "second" "max_results" 10))
                                    "open" (vector (json-object "ref_id" page)))))
                (output (tool-result-content result)))
           (test-assert (and (tool-result-success-p result)
                             (search "https://example.test/source" output)
                             (search "Snippet." output) (search page output)
                             (search "Page body." output)
                             (search "https://example.test/next" output))
                        "a mixed batch returns search results and page content with direct source URLs"))
         (test-assert
          (equalp (reverse requests)
                  (list (list "https://ollama.com/api/web_search" (json-object "query" "first" "max_results" 3))
                        (list "https://ollama.com/api/web_search" (json-object "query" "second" "max_results" 10))
                        (list "https://ollama.com/api/web_fetch" (json-object "url" page))))
          "each query has its own search request and open uses the fetch endpoint")))))
  nil)

(-> test-ollama-web-policy () null)
(defun test-ollama-web-policy ()
  "Test that the declared options match the supported commands and that failures omit response bodies."
  (with-test-configuration (configuration)
    (let ((requests 0)
          (status   403)
          (body     "{\"error\":\"private response body\"}")
          (query    (json-object "search_query" (vector (json-object "q" "needle"))))
          (url      "https://example.test/article"))
      (setf (config :web-search-mode configuration) ':live
            (config :knowledge-mode configuration)   ':passive)
      (ollama-web-tests--with-provider
       configuration
       (lambda (endpoint &key method headers content want-stream)
         (declare (ignore endpoint method headers content want-stream))
         (incf requests)
         (values body status nil))
       (lambda (provider registry context)
         (let* ((namespaces (vector (json-object "type" "namespace" "name" "web"
                                                 "tools" (vector (tool-provider-schema
                                                                  (tool-registry-find registry "web" "run"))))))
                (projected  (provider-request-tool-namespaces provider namespaces))
                (function   (aref (json-get (aref projected 0) "tools") 0))
                (fields     (json-get (json-get function "parameters") "properties"))
                (search     (json-get (json-get (json-get fields "search_query") "items") "properties")))
           (test-assert (and (= 2 (hash-table-count fields))
                             (json-object-p (json-get fields "open"))
                             (= 10 (json-get (json-get search "max_results") "maximum")))
                        "the native declaration describes its search and open options")
           (dolist (mode '(:disabled :cached :indexed))
             (setf (config :web-search-mode configuration) mode)
             (test-assert (and (zerop (length (provider-request-tool-namespaces provider namespaces)))
                               (not (tool-result-success-p
                                      (ollama-web-tests--call registry context :commands query))))
                          "modes that do not authorize live search omit web.run and reject native web calls")))
         (setf (config :web-search-mode configuration) ':live)
         (dolist (commands
                  (list (json-object)
                        (json-object "click" (vector (json-object "ref_id" url "id" 0)))
                        (json-object "search_query" (vector (json-object "q" "needle" "recency" 1)))
                        (json-object "search_query" (vector (json-object "q" "  ")))
                        (json-object "search_query" (vector (json-object "q" "needle" "max_results" 11)))
                        (json-object "search_query" (make-array 5 :initial-element (json-object "q" "needle")))
                        (json-object "search_query" (json-get query "search_query")
                                     "open" (vector (json-object "ref_id" "turn0search0")))
                        (json-object "open" (vector (json-object "ref_id" url "lineno" 1)))))
           (test-assert (not (tool-result-success-p (ollama-web-tests--call registry context :commands commands)))
                        "unsupported or malformed commands fail before any part of the batch is sent"))
         (dolist (invalid (list "file:///page" "https://user@example.test/page"
                                (format nil "~A~C" url (code-char 127))))
           (test-assert (not (tool-result-success-p
                              (ollama-web-tests--call
                               registry context :commands (json-object "open" (vector (json-object "ref_id" invalid))))))
                        "open rejects unsupported schemes, embedded credentials and controls"))
         (test-assert (zerop requests) "policy failures issue no HTTP requests")
         (let* ((open   (json-object "open" (vector (json-object "ref_id" url))))
                (result (ollama-web-tests--call registry context :commands query))
                (output (tool-result-content result)))
           (test-assert (and (not (tool-result-success-p result)) (search "HTTP 403" output)
                             (not (search "private response body" output)))
                        "native HTTP failures omit the response body")
           (setf status 200)
           (dolist (invalid '("{}" "{\"error\":\"private response body\"}"))
             (setf body invalid)
             (dolist (commands (list query open))
               (test-assert (not (tool-result-success-p (ollama-web-tests--call registry context :commands commands)))
                            "invalid successful HTTP responses fail at tool dispatch"))))
         (let ((direct-requests 0)
               (native-requests requests))
           (test-call-with-function-replacements
            (list (list 'fetch-gist:fetch-url
                        (lambda (requested)
                          (incf direct-requests)
                          (test-assert (equal requested url) "gist requests the supplied URL directly")
                          (values "{}" 200 (json-object "content-type" "application/json") nil))))
            (lambda ()
              (test-assert (not (tool-result-success-p (ollama-web-tests--call registry context :url url)))
                           "direct gist refuses JSON even with Ollama Cloud selected")))
           (test-assert (and (= 1 direct-requests) (= native-requests requests)
                             (null (ollama-web-tests--retrievals context)))
                        "failed web calls do not write gist observations or send a native gist request"))))))
  nil)
