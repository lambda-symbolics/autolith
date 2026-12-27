(in-package #:autolith)

;;;; -- Ollama Cloud Web Tools --

(-> ollama-web--require-live (ollama-cloud-provider) null)
(defun ollama-web--require-live (provider)
  "Require explicit live access before sending a query or URL to Ollama Cloud."
  (unless (eq (config :web-search-mode (provider-configuration provider)) ':live)
    (error 'tool-error :message "Ollama Cloud web tools require live web search mode."))
  nil)

(defmethod provider--standalone-web-search-base ((provider ollama-cloud-provider))
  "Return the native API base URL if live search is enabled, or NIL otherwise."
  (when (eq (config :web-search-mode (provider-configuration provider)) ':live)
    *ollama-cloud-api-base-url*))

(defmethod provider-standalone-web-search-path ((provider ollama-cloud-provider))
  "Return the native Ollama Cloud search path relative to the API base."
  "/web_search")

(-> ollama-web--batch-schema (json-object string) json-object)
(defun ollama-web--batch-schema (item description)
  "Describe a non-empty batch of up to four commands of one kind."
  (let ((schema (web--array-schema item description)))
    (setf (gethash "minItems" schema) 1
          (gethash "maxItems" schema) 4)
    schema))

(defmethod provider-request-web-run-schema ((provider ollama-cloud-provider) declaration)
  "Describe the search and direct URL retrieval operations supported by Ollama Cloud."
  (declare (ignore declaration))
  (let ((parameters
          (tool-object-schema
           (json-object
            "search_query"
            (ollama-web--batch-schema
             (tool-object-schema
              (json-object "q" (tool-string-property "Non-blank search query.")
                           "max_results" (json-object "type" "integer" "minimum" 1 "maximum" 10
                                                      "description" "Results per query, default 3."))
              '("q"))
             "Search the live web for one to four queries.")
            "open"
            (ollama-web--batch-schema
             (tool-object-schema
              (json-object "ref_id" (tool-string-property "Absolute HTTP or HTTPS URL without userinfo."))
              '("ref_id"))
             "Retrieve one to four pages by their direct URLs."))
           nil)))
    (setf (gethash "minProperties" parameters) 1)
    (json-object
     "type" "function"
     "name" "run"
     "description" "Search the live web or retrieve pages by absolute HTTP(S) URL via Ollama Cloud. Cite the returned source URLs in Markdown links."
     "parameters" parameters)))

(-> ollama-web--url-p (t) boolean)
(defun ollama-web--url-p (value)
  "Return true for an absolute HTTP(S) URL with a host and without userinfo or controls."
  (and (non-empty-string-p value)
       (notany (lambda (character)
                 (let ((code (char-code character)))
                   (or (<= code 32) (<= 127 code 159))))
               value)
       (handler-case
           (let ((uri (quri:uri value)))
             (and (member (quri:uri-scheme uri) '("http" "https") :test #'equalp)
                  (non-empty-string-p (quri:uri-host uri))
                  (null (quri:uri-userinfo uri))
                  t))
         (quri:uri-error ()
           nil))))

(-> ollama-web--require-fields (t list string) null)
(defun ollama-web--require-fields (object allowed description)
  "Reject non-objects and any fields outside ALLOWED for DESCRIPTION."
  (unless (json-object-p object)
    (error 'tool-error :message (format nil "~A requires an object." description)))
  (loop for key being the hash-keys of object
        unless (member key allowed :test #'equal)
          do (error 'tool-error
                    :message (format nil "Unsupported option for ~A: ~A." description key)))
  nil)

(-> ollama-web--commands (json-object string) vector)
(defun ollama-web--commands (arguments name)
  "Return batch NAME, or an empty vector if it was omitted."
  (multiple-value-bind (batch supplied-p) (gethash name arguments)
    (unless supplied-p
      (return-from ollama-web--commands #()))
    (unless (and (vectorp batch) (not (stringp batch)) (<= 1 (length batch) 4))
      (error 'tool-error :message (format nil "~A requires an array of one to four commands." name)))
    batch))

(-> ollama-web--validate-batch (json-object) (values vector vector))
(defun ollama-web--validate-batch (arguments)
  "Return two validated command vectors: search queries and pages to open."
  (ollama-web--require-fields arguments '("search_query" "open") "Ollama Cloud web.run")
  (let ((queries (ollama-web--commands arguments "search_query"))
        (pages   (ollama-web--commands arguments "open")))
    (when (and (zerop (length queries)) (zerop (length pages)))
      (error 'tool-error :message "Ollama Cloud web.run requires search_query or open."))
    (loop for query across queries
          do (ollama-web--require-fields query '("q" "max_results") "search_query")
             (let ((text (json-get query "q")))
               (unless (and (stringp text) (not (every #'serapeum:whitespacep text)))
                 (error 'tool-error :message "search_query requires a non-blank string q.")))
             (unless (typep (gethash "max_results" query 3) '(integer 1 10))
               (error 'tool-error :message "max_results must be an integer from 1 through 10.")))
    (loop for page across pages
          do (ollama-web--require-fields page '("ref_id") "open")
             (unless (ollama-web--url-p (json-get page "ref_id"))
               (error 'tool-error :message "open requires an absolute HTTP or HTTPS URL in ref_id.")))
    (values queries pages)))

(-> ollama-web--call (ollama-cloud-provider function) string)
(defun ollama-web--call (provider function)
  "Run a native web operation and report provider failures without the response body."
  (handler-case (ollama-cloud-call-with-client provider function)
    (provider-error (condition)
      (let ((status (provider-error-status condition)))
        (error 'tool-error
               :message (if status
                            (format nil "Ollama Cloud web request failed (HTTP ~D)." status)
                            "Ollama Cloud web request failed."))))))

(-> ollama-web--write-source (stream string json-object) null)
(defun ollama-web--write-source (stream url document)
  "Write the source URL, title and content to STREAM."
  (format stream "~A~%Source: ~A~%~A~%"
          (or (json-get document "title") url) url (or (json-get document "content") ""))
  nil)

(-> ollama-web--fetch (cl-llm-provider-api:ollama-cloud-provider string string) string)
(defun ollama-web--fetch (client api-key url)
  "Fetch URL natively and render the page and its available links as text."
  (let ((document (cl-llm-provider-api:ollama-web-fetch client url :api-key api-key)))
    (with-output-to-string (stream)
      (ollama-web--write-source stream url document)
      (let ((links (json-get document "links")))
        (when (and (vectorp links) (not (stringp links)))
          (loop for link across links
                when (non-empty-string-p link)
                  do (format stream "Link: ~A~%" link)))))))

(defmethod provider-web-run ((provider ollama-cloud-provider) &key context endpoint commands)
  "Execute each validated search or direct open using the native Ollama Cloud API."
  (declare (ignore context endpoint))
  (ollama-web--require-live provider)
  (multiple-value-bind (queries pages) (ollama-web--validate-batch commands)
    (tool-success
     (ollama-web--call
      provider
      (lambda (client api-key)
        (with-output-to-string (stream)
          (loop for query across queries
                for text = (json-get query "q")
                for document = (cl-llm-provider-api:ollama-web-search
                                client text :api-key api-key
                                :max-results         (gethash "max_results" query 3))
                do (format stream "Search: ~A~%" text)
                   (let ((results (json-get document "results")))
                     (if (plusp (length results))
                         (loop for result across results
                               do (ollama-web--write-source stream (json-get result "url") result))
                         (format stream "No results.~%")))
                   (terpri stream))
          (loop for page across pages
                do (write-string (ollama-web--fetch client api-key (json-get page "ref_id")) stream)
                   (terpri stream))))))))
