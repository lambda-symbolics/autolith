(in-package #:autolith)

;;;; -- SearXNG Search --

(defclass searxng-endpoint-setting (string-setting)
  ()
  (:default-initargs :type '(option string))
  (:documentation "An optional HTTP or HTTPS search URL without credentials."))

(defclass web-search-tool (tool)
  ()
  (:documentation "A web search tool backed by the configured SearXNG instance."))

(defmethod setting-coerce ((setting searxng-endpoint-setting) value configuration)
  "Trim endpoint text and store empty text as NIL."
  (declare (ignore setting configuration))
  (if (stringp value)
      (let ((text (string-trim '(#\Space #\Tab #\Return #\Newline) value)))
        (unless (zerop (length text)) text))
      value))

(defmethod setting-validate ((setting searxng-endpoint-setting) value configuration)
  "Require an absolute HTTP or HTTPS endpoint, or an unset value."
  (call-next-method)
  (let ((endpoint (setting-coerce setting value configuration)))
    (when (and endpoint (not (web-search--endpoint-p endpoint)))
      (setting-reject setting "[invalid endpoint]"
                      "Use an absolute HTTP or HTTPS URL without credentials, a query or a fragment.")))
  nil)

(defmethod tool-execute ((tool web-search-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Search the configured SearXNG endpoint and return its JSON response."
  (declare (ignore tool))
  (let ((endpoint (config :searxng-endpoint (tool-context-configuration context))))
    (unless endpoint
      (error 'tool-error :tool-name "web_extra.search"
             :message               "Configure searxng-endpoint in (settings) before searching."))
    (let ((url (web-search--request-url endpoint arguments)))
      (handler-case
          (multiple-value-bind (body status)
              (dexador:get url :headers '(("Accept" . "application/json"))
                               :force-string t :keep-alive nil
                               :connect-timeout nil :read-timeout nil)
            (unless (and (integerp status) (<= 200 status 299))
              (web-search--http-error status))
            (let ((document (json-decode body)))
              (unless (and (json-object-p document)
                           (vectorp (json-get document "results"))
                           (not (stringp (json-get document "results"))))
                (error 'tool-error :tool-name "web_extra.search"
                       :message               "SearXNG returned no JSON results array. Enable the json search format on the instance."))
              (tool-success (json-encode document))))
        (tool-error (condition) (error condition))
        (http-request-failed (condition)
          (web-search--http-error (response-status condition)))
        (error ()
          (error 'tool-error :tool-name "web_extra.search"
                 :message               "SearXNG could not be reached or returned invalid JSON. Enable the json search format on the instance."))))))

(-> web-search-parameters () json-object)
(defun web-search-parameters ()
  "Return the web_extra.search parameter schema."
  (tool-object-schema
   (json-object
    "query" (tool-string-property "The web search query.")
    "page" (tool-integer-property "The search page number, starting at 1. Defaults to 1.")
    "language" (tool-string-property "An optional SearXNG language code.")
    "time-range" (tool-string-property "An optional time filter: day, month or year."))
   '("query")))

(-> web-search--endpoint-p (string) boolean)
(defun web-search--endpoint-p (endpoint)
  "Return true for an absolute credential-free HTTP or HTTPS ENDPOINT."
  (handler-case
      (let ((uri (quri:uri endpoint)))
        (and (member (quri:uri-scheme uri) '("http" "https") :test #'string-equal)
             (non-empty-string-p (quri:uri-host uri))
             (not (quri:uri-userinfo uri))
             (not (quri:uri-query uri))
             (not (quri:uri-fragment uri))
             (not (find-if (lambda (character)
                             (or (<= (char-code character) 32)
                                 (= (char-code character) 127)))
                           endpoint))
             t))
    (error () nil)))

(-> web-search--request-url (string json-object) string)
(defun web-search--request-url (endpoint arguments)
  "Append validated and encoded SearXNG search arguments to ENDPOINT."
  (let ((query      (tool-argument arguments "query" :required t))
        (page       (gethash "page" arguments 1))
        (language   (tool-argument arguments "language"))
        (time-range (tool-argument arguments "time-range")))
    (unless (and (stringp query)
                 (plusp (length (string-trim '(#\Space #\Tab #\Return #\Newline) query)))
                 (typep page '(integer 1))
                 (or (null language) (non-empty-string-p language))
                 (or (null time-range)
                     (member time-range '("day" "month" "year") :test #'equal)))
      (error 'tool-error :tool-name "web_extra.search"
             :message               "Supply a nonempty query, a positive page number, an optional language code and a time-range of day, month or year."))
    (let ((uri (quri:uri endpoint)))
      (setf (quri:uri-query uri)
            (url-encode-params
             (append (list (cons "q" query) (cons "format" "json")
                           (cons "pageno" (princ-to-string page)))
                     (when language (list (cons "language" language)))
                     (when time-range (list (cons "time_range" time-range))))))
      (quri:render-uri uri))))

(-> web-search--http-error (t) nil)
(defun web-search--http-error (status)
  "Signal a named search failure for HTTP STATUS."
  (error 'tool-error :tool-name "web_extra.search"
         :message               (format nil "SearXNG returned HTTP ~A. Check the endpoint and enable the json search format on the instance."
                                        status)))

(define-setting :searxng-endpoint (searxng-endpoint-setting)
  :label                          "SearXNG endpoint"
  :group                          :model
  :scope                          :durable
  :environment                    "AUTOLITH_SEARXNG_ENDPOINT"
  :default                        nil
  :documentation                  "The HTTP or HTTPS search URL of a SearXNG instance, such as http://localhost:8080/search. Empty text or NIL disables web_extra.search. The instance must allow the json search format.")
