(in-package #:autolith)

;;;; -- Public Catalog Fixtures --

(defclass model-catalog-test-context ()
  ((configuration :initarg :configuration :reader model-catalog-test-configuration
                  :documentation "The saved-core configuration for neutral supervised HTTP."))
  (:documentation "An explicit catalog owner independent of telemetry or provider configuration."))

(defmethod model-catalog-context-active-p ((context model-catalog-test-context))
  "Authorize this synchronous test context."
  (declare (ignore context))
  t)

(defmethod model-catalog-context-fetch ((context model-catalog-test-context) source)
  "Use the real bounded HTTP reader without telemetry's consent adapter."
  (model-catalog--worker-fetch source (model-catalog-test-configuration context)))

(-> test-model-catalog--http-fixture
    (keyword (option string) function
     &key (:port (integer 0 65535)) (:on-request (option function)))
    t)
(defun test-model-catalog--http-fixture (mode body function &key (port 0) on-request)
  "Call FUNCTION with a local HTTP source and port. Return the values of FUNCTION.
Call ON-REQUEST after reading the request headers, if supplied."
  (let* ((listener (usocket:socket-listen "127.0.0.1" port :reuse-address     t
                                                                :element-type '(unsigned-byte 8)))
         (port     (usocket:get-local-port listener))
         (lock     (bt:make-lock))
         (server   nil))
    (flet ((close-listener ()
             "Close the listener if it is open."
             (when listener
               (usocket:socket-close listener)
               (setf listener nil))))
      (unwind-protect
           (progn
             (if (eq mode ':unreachable)
                 (close-listener)
                 (setf server
                       (bt:make-thread
                        (lambda ()
                          (let ((connection nil))
                            (unwind-protect
                                 (progn
                                   (unwind-protect
                                        (setf connection (usocket:socket-accept listener))
                                     (bt:with-lock-held (lock)
                                       (close-listener)))
                                   (let* ((stream (usocket:socket-stream connection))
                                          (text   (flexi-streams:make-flexi-stream stream :external-format ':utf-8))
                                          (crlf   (format nil "~C~C" #\Return #\Newline)))
                                     (when (read-line text nil nil)
                                       (loop for line = (read-line text nil nil)
                                             while (and line (plusp (length (string-trim '(#\Return) line)))))
                                       (when on-request (funcall on-request))
                                       (case mode
                                         (:stalled
                                          (sleep 0.4))
                                         (:redirect
                                          (write-sequence
                                           (babel:string-to-octets
                                            (format nil "HTTP/1.1 302 Found~ALocation: ~A~AContent-Length: 0~AConnection: close~A~A"
                                                    crlf body crlf crlf crlf crlf)
                                            :encoding ':utf-8) stream)
                                          (finish-output stream))
                                         (otherwise
                                          (let ((bytes (babel:string-to-octets body :encoding ':utf-8)))
                                            (write-sequence
                                             (babel:string-to-octets
                                              (format nil "HTTP/1.1 200 OK~AContent-Type: application/json~AContent-Length: ~D~AConnection: close~A~A"
                                                      crlf crlf (length bytes) crlf crlf crlf)
                                              :encoding ':utf-8) stream)
                                            (write-sequence bytes stream)
                                            (finish-output stream)))))))
                              (when connection (usocket:socket-close connection)))))
                        :name "standalone model catalog HTTP fixture")))
             (funcall function (format nil "http://127.0.0.1:~D/api.json" port) port))
        (unwind-protect
             (when server
               (bt:with-lock-held (lock)
                 ;; Close an empty connection to release a server waiting in SOCKET-ACCEPT.
                 (when listener
                   (usocket:socket-close (usocket:socket-connect "127.0.0.1" port))))
               (bt:join-thread server))
          (close-listener))))))

(-> test-model-catalog-standalone-http () null)
(defun test-model-catalog-standalone-http ()
  "Resolve real fixture HTTP membership and retain warm or cold state on network failure."
  (dolist (warm-p '(nil t))
    (dolist (mode '(:unreachable :stalled))
      (with-test-configuration (configuration)
        (let* ((root       (config :cache-root configuration))
               (catalog    (model-catalog-create :cache-root root))
               (context    (make-instance 'model-catalog-test-context :configuration configuration))
               (port       0)
               (saved      nil)
               (fetched-at nil))
          (when warm-p
            (test-model-catalog--http-fixture
             ':ready (test-model-catalog--fixture '("fixture-new-model"))
             (lambda (source source-port)
               (let ((*model-catalog-sources* (list source)))
                 (setf port source-port)
                 (model-catalog--refresh catalog context nil)
                 (test-assert (model-catalog-known-p catalog "fixture-new-model")
                              "A new model from an actual models.dev-shaped HTTP response is known.")
                 (setf saved (uiop:read-file-string (model-catalog--path catalog))
                       fetched-at (model-catalog-fetched-at catalog)
                       catalog (model-catalog-create :cache-root root))
                 (model-catalog--load catalog)
                 (test-assert (model-catalog-known-p catalog "fixture-new-model")
                              "A separate standalone owner reloads last-good disk membership.")))))
          (test-model-catalog--http-fixture
           mode nil
           (lambda (source source-port)
             (declare (ignore source-port))
             (let ((*model-catalog-sources* (list source)))
               (model-catalog--refresh catalog context nil)
              (test-assert (eq (model-catalog-known-p catalog "fixture-new-model") warm-p)
                           "Warm failures use cache; cold failures do not invent membership.")
              (test-assert (not (model-catalog-known-p catalog "fixture-unlisted-model"))
                           "An unlisted model stays unknown.")
              (test-assert (eql (model-catalog-fetched-at catalog) fetched-at)
                           "Failure does not renew freshness.")
              (test-assert (if warm-p
                               (equal saved (uiop:read-file-string (model-catalog--path catalog)))
                               (not (probe-file (model-catalog--path catalog))))
                           "Failures preserve last-good cache and leave cold starts without one.")))
           :port port)))))
  ;; Exercise the native transport's process boundary on every host as well.
  (with-test-configuration (configuration)
    (let ((body     (concatenate 'string (test-model-catalog--fixture '("child-model"))
                                 (make-string 10000 :initial-element #\Space)))
          (children nil)
          (launch   (symbol-function 'uiop:launch-program)))
      (test-call-with-function-replacements
       (list (list 'platform-http-supervision-required-p
                   (lambda (platform) (declare (ignore platform)) t))
             (list 'uiop:launch-program
                   (lambda (command &rest options)
                     (let ((process (apply launch command options)))
                       (when (and (listp command) (member "--model-catalog-worker" command :test #'equal))
                         (push process children))
                       process))))
       (lambda ()
         (dolist (mode '(:ready :oversized :stalled))
           (test-model-catalog--http-fixture
            mode body
            (lambda (source port)
              (declare (ignore port))
              (let* ((*model-catalog-maximum-bytes* (if (eq mode ':oversized) 32 (* 16 1024 1024)))
                     (result                        (model-catalog--worker-fetch source configuration)))
                (test-assert (if (eq mode ':ready) (equal result body) (null result))
                             "The private worker returns a complete bounded body or no result.")))))
         (test-assert (= (length children) 3) "Each neutral request starts exactly one saved-core worker.")
         (test-assert (every (lambda (process) (not (uiop:process-alive-p process))) children)
                      "Successful, oversized and timed-out workers are all reaped.")))))
  (with-test-configuration (configuration)
    (let ((contacted-p nil))
      (test-model-catalog--http-fixture
       ':ready (test-model-catalog--fixture '("redirect-target-model"))
       (lambda (target target-port)
         (declare (ignore target-port))
         (test-model-catalog--http-fixture
          ':redirect target
          (lambda (source port)
            (declare (ignore port))
            (test-assert (null (model-catalog--worker-fetch source configuration))
                         "A redirect is rejected before fetching its target."))))
       :on-request (lambda () (setf contacted-p t)))
      (test-assert (not contacted-p) "Redirect targets receive no request.")))
  nil)

(-> test-model-catalog--fixture (list) string)
(defun test-model-catalog--fixture (identifiers)
  "Return a small public models.dev fixture without access to any provider endpoint."
  (let ((models (make-hash-table :test #'equal)))
    (dolist (identifier identifiers)
      (setf (gethash identifier models) (json-object "id" identifier)))
    (json-encode (json-object "public-provider" (json-object "models" models)))))

(-> test-model-catalog-parser () null)
(defun test-model-catalog-parser ()
  "Accept exact native and canonical IDs; reject malformed or changed schemas."
  (let* ((text    "{\"p\":{\"models\":{\"native/v1\":{\"id\":\"native/v1\",\"canonical_model_id\":\"lab/base\",\"extra\":[]}}},\"q\":{\"models\":{\"native/v1\":{\"id\":\"native/v1\"},\"UPPER\":{\"id\":\"UPPER\"}}}}")
         (catalog (model-catalog-parse text)))
    (test-assert (= (hash-table-count catalog) 3) "Union deduplicates native and canonical IDs.")
    (dolist (identifier '("native/v1" "lab/base" "UPPER"))
      (test-assert (gethash identifier catalog) "Exact native and canonical IDs are public."))
    (dolist (identifier '("native/v1-private" "upper" "tenant/native/v1" "native/v1 "))
      (test-assert (null (gethash identifier catalog)) "No prefix or case normalization."))
    (multiple-value-bind (identifiers providers) (model-catalog-parse text :providers '("p"))
      (let ((record (gethash "native/v1" (gethash "models" (gethash "p" providers)))))
        (test-assert (and (= (hash-table-count identifiers) 3)
                          (null (gethash "q" providers))
                          (equal (gethash "id" record) "native/v1")
                          (not (nth-value 1 (gethash "extra" record)))
                          (not (nth-value 1 (gethash "canonical_model_id" record))))
                     "Only the requested providers keep model records, without unread metadata."))))
  (dolist (identifier '("Claude Haiku 5.5" "lab/model name"))
    (test-assert (gethash identifier (model-catalog-parse (test-model-catalog--fixture (list identifier))))
                 "Public IDs with internal spaces preserve their exact spelling."))
  (dolist (text '("" "{" "[]" "{}" "{\"p\":[]}" "{\"p\":{}}"
                  "{\"p\":{\"models\":[]}}" "{\"p\":{\"models\":{}}}"
                  "{\"p\":{\"models\":{\"x\":[]}}}"
                  "{\"p\":{\"models\":{\"x\":{\"id\":\"y\"}}}}"
                  "{\"p\":{\"models\":{\"x\":{\"id\":\"x\",\"canonical_model_id\":null}}}}"
                  "{\"p\":{\"models\":{\"x\":{\"id\":\"x\",\"canonical_model_id\":\" bad name\"}}}}"
                  "{\"p\":{\"models\":{\" x\":{\"id\":\" x\"}}}}"
                  "{\"p\":{\"models\":{\"x\":{\"id\":\"x\"}}},\"bad\":{\"models\":null}}"))
    (test-assert (handler-case (progn (model-catalog-parse text) nil) (error () t))
                 "Invalid input never yields a partial catalog."))
  (dolist (identifier (list "" (make-string 257 :initial-element #\a) "non ascii é"
                            (format nil "control~C" #\Newline)))
    (test-assert
     (handler-case (progn (model-catalog-parse (test-model-catalog--fixture
                                                   (list identifier))) nil)
       (error () t)) "IDs have a printable ASCII size bound."))
  (let ((*model-catalog-maximum-bytes* 32))
    (test-assert (handler-case
                    (progn (model-catalog-parse (make-string 33 :initial-element #\Space)) nil)
                  (model-catalog-invalid () t)) "Raw input has a hard byte limit."))
  nil)

(-> test-model-catalog--wait-for-input (t) t)
(defun test-model-catalog--wait-for-input (listener)
  "Wait up to five seconds, resuming interruptions with their remaining budget."
  (loop with timeout = 5
        do (multiple-value-bind (ready remaining)
               (usocket:wait-for-input listener :timeout timeout :ready-only t)
             (when (or ready (not (plusp remaining)))
               (return ready))
             (setf timeout remaining))))

(-> test-model-catalog-http-stream () null)
(defun test-model-catalog-http-stream ()
  "Read an actual application/json HTTP response as bounded UTF-8 bytes."
  (with-test-configuration (configuration)
    (dolist (oversized '(nil t))
      (let* ((body         "{\"p\":{\"models\":{\"public-model\":{\"id\":\"public-model\"}},\"metadata\":\"é\"}}")
             (bytes        (babel:string-to-octets body :encoding :utf-8))
             (listener     (usocket:socket-listen "127.0.0.1" 0 :reuse-address t
                                                 :element-type                 '(unsigned-byte 8)))
             (server       nil)
             (server-error nil))
        (unwind-protect
             (progn
               (setf server
                     (bt:make-thread
                      (lambda ()
                        (handler-case
                            (when (test-model-catalog--wait-for-input listener)
                              (let* ((connection (usocket:socket-accept listener))
                                     (stream     (usocket:socket-stream connection))
                                     (text       (flexi-streams:make-flexi-stream stream :external-format :utf-8))
                                     (crlf       (format nil "~C~C" #\Return #\Newline)))
                                (unwind-protect
                                     (progn
                                       (loop for line = (read-line text nil nil)
                                             while (and line (plusp (length (string-trim '(#\Return) line)))))
                                       (write-sequence
                                        (babel:string-to-octets
                                         (format nil "HTTP/1.1 200 OK~AContent-Type: application/json; charset=utf-8~AContent-Length: ~D~AConnection: close~A~A"
                                                 crlf crlf (length bytes) crlf crlf crlf)
                                         :encoding :utf-8) stream)
                                       (write-sequence bytes stream)
                                       (finish-output stream))
                                  (usocket:socket-close connection))))
                          (error (condition) (setf server-error condition))))
                      :name "public catalog HTTP fixture"))
               (let* ((source                        (format nil "http://127.0.0.1:~D/api.json"
                                                             (usocket:get-local-port listener)))
                      (*model-catalog-maximum-bytes* (if oversized (1- (length bytes)) (length bytes))))
                 (if oversized
                     (test-assert
                      (if (platform-http-supervision-required-p *platform*)
                          (null (model-catalog--worker-fetch source configuration))
                          (handler-case (progn (model-catalog--worker-fetch source configuration) nil)
                            (model-catalog-invalid () t)))
                      "The real HTTP stream enforces the byte limit.")
                     (test-assert (equal (model-catalog--worker-fetch source configuration) body)
                                  "JSON content type does not change the binary stream contract.")))
               (bt:join-thread server)
               (test-assert (null server-error) "The local HTTP fixture completes without an error."))
          (when server (ignore-errors (bt:join-thread server)))
          (usocket:socket-close listener)))))
  nil)

(-> test-model-catalog-source-fallback () null)
(defun test-model-catalog-source-fallback ()
  "Prefer the primary source, fall back on transport or schema failure, and reload either cache."
  (test-assert (equal *model-catalog-sources*
                      '("https://models.autolith.org/api.json" "https://models.dev/api.json"))
               "Default catalog sources prefer models.autolith.org with models.dev as fallback.")
  ;; Unreachable primary falls back to secondary, publishes the winning source and reloads.
  (with-test-configuration (configuration)
    (let* ((root    (config :cache-root configuration))
           (catalog (model-catalog-create :cache-root root))
           (context (make-instance 'model-catalog-test-context :configuration configuration)))
      (test-model-catalog--http-fixture
       ':unreachable nil
       (lambda (dead-source dead-port)
         (declare (ignore dead-port))
         (test-model-catalog--http-fixture
          ':ready (test-model-catalog--fixture '("fallback-model"))
          (lambda (source source-port)
            (declare (ignore source-port))
            (let ((*model-catalog-sources* (list dead-source source)))
              (model-catalog--refresh catalog context nil)
              (test-assert (model-catalog-known-p catalog "fallback-model")
                           "An unreachable first source falls back to the next valid source.")
              (let ((cache (json-decode (uiop:read-file-string (model-catalog--path catalog)))))
                (test-assert (equal (gethash "source" cache) source)
                             "Published cache records the source that succeeded."))
              (let ((reloaded (model-catalog-create :cache-root root)))
                (model-catalog--load reloaded)
                (test-assert (model-catalog-known-p reloaded "fallback-model")
                             "A cache published from the fallback source reloads cleanly.")))))))))
  ;; Invalid JSON or schema-invalid response from primary falls back to secondary.
  (dolist (invalid '("{broken" "{}"))
    (with-test-configuration (configuration)
      (let* ((root    (config :cache-root configuration))
             (catalog (model-catalog-create :cache-root root))
             (context (make-instance 'model-catalog-test-context :configuration configuration)))
        (test-model-catalog--http-fixture
         ':ready invalid
         (lambda (bad-source bad-port)
           (declare (ignore bad-port))
           (test-model-catalog--http-fixture
            ':ready (test-model-catalog--fixture '("valid-fallback-model"))
            (lambda (good-source good-port)
              (declare (ignore good-port))
              (let ((*model-catalog-sources* (list bad-source good-source)))
                (model-catalog--refresh catalog context nil)
                (test-assert (model-catalog-known-p catalog "valid-fallback-model")
                             "Invalid data from the first source falls back to the next valid source.")))))))))
  ;; A valid primary response short-circuits without contacting secondary.
  (with-test-configuration (configuration)
    (let ((catalog   (model-catalog-create :cache-root (config :cache-root configuration)))
          (context   (make-instance 'model-catalog-test-context :configuration configuration))
          (requested nil))
      (model-catalog--refresh
       catalog context
       (lambda (active-context source)
         (declare (ignore active-context))
         (push source requested)
         (test-model-catalog--fixture '("primary-model"))))
      (test-assert (equal requested (list (first *model-catalog-sources*)))
                   "A valid primary response stops before requesting fallback sources.")
      (test-assert (model-catalog-known-p catalog "primary-model")
                   "A valid primary response populates membership.")))
  ;; Existing last-good caches from either default source reload cleanly.
  (dolist (source *model-catalog-sources*)
    (with-test-configuration (configuration)
      (let* ((catalog (model-catalog-create :cache-root (config :cache-root configuration)))
             (path    (model-catalog--path catalog))
             (body    (test-model-catalog--fixture '("cached-source-model"))))
        (ensure-directories-exist path)
        (with-open-file (stream path :direction ':output :if-exists ':supersede
                                     :external-format ':utf-8)
          (write-string (json-encode (json-object "version" 1 "source" source
                                                  "fetched_at" (get-universal-time) "body" body))
                        stream))
        (model-catalog--load catalog)
        (test-assert (model-catalog-known-p catalog "cached-source-model")
                     "A cached catalog from any configured public source reloads cleanly."))))
  ;; Revoking the context after the first source fails stops before trying fallback sources.
  (with-test-configuration (configuration)
    (let ((catalog   (model-catalog-create :cache-root (config :cache-root configuration)))
          (context   (make-instance 'model-catalog-test-context :configuration configuration))
          (active-p  t)
          (requested nil))
      (test-call-with-function-replacements
       (list (list 'model-catalog-context-active-p
                   (lambda (candidate)
                     (declare (ignore candidate))
                     active-p)))
       (lambda ()
         (model-catalog--refresh
          catalog context
          (lambda (active-context source)
            (declare (ignore active-context))
            (push source requested)
            (setf active-p nil)
            nil))))
      (test-assert (equal requested (list (first *model-catalog-sources*)))
                   "Revoking context during the first source prevents fallback requests.")))
  nil)
