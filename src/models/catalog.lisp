(in-package #:autolith)

;;;; -- Public Model Catalog --

(defstruct (model-catalog (:constructor model-catalog-create))
  "Last-good public membership, cache and refresh lifecycle under an owner's lock.
IDENTIFIERS holds every public model ID. PROVIDERS holds the compact records of
only the provider keys listed in RETAINED-PROVIDERS."
  cache-root (lock (bt:make-lock "model catalog"))
  identifiers providers retained-providers loaded fetched-at attempt-at thread timer
  (wakeup (bt:make-condition-variable :name "model catalog timer"))
  retired-threads)

(defgeneric model-catalog-context-active-p (context)
  (:documentation "Check CONTEXT's authorization epoch while holding the catalog lock."))

(defgeneric model-catalog-context-fetch (context source)
  (:documentation "Fetch SOURCE through CONTEXT's authorized, bounded transport."))

(-> model-catalog-known-p (model-catalog t) boolean)
(defun model-catalog-known-p (catalog identifier)
  "Return true only for an exact ID in CATALOG's validated public membership."
  (and (model-catalog-identifiers catalog)
       (gethash identifier (model-catalog-identifiers catalog)) t))

(defparameter *model-catalog-sources*
  '("https://models.autolith.org/api.json" "https://models.dev/api.json")
  "Fixed public catalog sources in preference order. The first valid response wins.")

(defparameter *model-catalog-maximum-bytes* (* 16 1024 1024)
  "Maximum UTF-8 size of the public catalog.")

(defvar *model-catalog-fetch-function* nil
  "Scoped test transport. Receives an authorized context and source URL and returns catalog JSON.")

(defparameter *model-catalog-poll-seconds* 60
  "Interval for checking the daily refresh and failure backoff, including idle sessions.")

(-> model-catalog--timer
    (model-catalog &key (:context t) (:fetch (option function)) (:interval real))
    null)
(defun model-catalog--timer (catalog &key context fetch interval)
  "Wake periodically while CONTEXT remains active; retirement interrupts the wait."
  (let ((*model-catalog-fetch-function* fetch))
    (loop
      (bt:with-lock-held ((model-catalog-lock catalog))
        (unless (model-catalog-context-active-p context) (return))
        (bt:condition-wait (model-catalog-wakeup catalog)
                           (model-catalog-lock catalog) :timeout interval)
        (unless (model-catalog-context-active-p context) (return)))
      (model-catalog-ensure catalog context)))
  nil)

(define-condition model-catalog-invalid (error)
  ((reason :initarg :reason :reader model-catalog-invalid-reason
           :documentation "A fixed description of the invalid public input."))
  (:documentation "The public catalog or cache does not satisfy its schema.")
  (:report (lambda (condition stream)
             (format stream "Invalid public model catalog: ~A."
                     (model-catalog-invalid-reason condition)))))

(-> model-catalog--id-p (t) boolean)
(defun model-catalog--id-p (value)
  "Accept exact printable ASCII IDs, including internal spaces, without normalization."
  (and (stringp value) (<= 1 (length value) 256)
       (not (char= (char value 0) #\Space))
       (not (char= (char value (1- (length value))) #\Space))
       (every (lambda (character) (<= 32 (char-code character) 126)) value) t))

(-> model-catalog--reject (string) nil)
(defun model-catalog--reject (reason)
  "Reject public data with a fixed diagnostic, without echoing arbitrary input."
  (error 'model-catalog-invalid :reason reason))

(-> model-catalog--limits ((integer 0)) json-limits)
(defun model-catalog--limits (maximum)
  "Bound JSON parsing and encoding, including ignored public metadata."
  (make-json-limits :maximum-characters maximum :maximum-depth 32
                   :maximum-nodes 2000000 :maximum-string-characters maximum
                   :maximum-aggregate-string-characters maximum
                   :maximum-object-key-characters 4096 :maximum-object-members 100000
                   :maximum-array-elements              100000))

(defparameter *model-catalog-record-fields*
  '("id" "name" "description" "status" "tool_call" "reasoning" "reasoning_options"
    ("modalities" "output") ("limit" "context"))
  "The model record fields that a retained provider keeps.
A list names a JSON object field and the members of that object that it keeps.")

(-> model-catalog-parse (string &key (:providers list)) (values hash-table hash-table))
(defun model-catalog-parse (text &key providers)
  "Return the exact native/canonical ID set and the compact records of PROVIDERS.
Every provider has a models object. Every model record has an ID equal to its key.
Optional canonical_model_id must be a valid ID. The second value maps each
provider key in PROVIDERS that the catalog contains to a models object. Those
model records keep only *MODEL-CATALOG-RECORD-FIELDS*. Other public metadata
is ignored.

The decoding runs in a separate thread, which ends before this function returns.
SBCL scans the stacks and registers of live threads conservatively. A
collection after the parse therefore cannot find stale references to the
decoded JSON tree."
  (let* ((maximum *model-catalog-maximum-bytes*)
         (thread  (bt:make-thread
                   (lambda ()
                     (handler-case
                         (multiple-value-list
                          (model-catalog--parse-tree text :providers providers :maximum maximum))
                       (error (condition)
                         condition)))
                   :name "model catalog parser"))
         (result  (bt:join-thread thread)))
    (if (typep result 'condition)
        (error result)
        (values-list result))))

(-> model-catalog--parse-tree (string &key (:providers list) (:maximum (integer 0)))
    (values hash-table hash-table))
(defun model-catalog--parse-tree (text &key providers maximum)
  "Return the values of MODEL-CATALOG-PARSE for TEXT and PROVIDERS.
MAXIMUM limits the size of TEXT in UTF-8 octets."
  (unless (and (<= (length text) maximum)
               (<= (babel:string-size-in-octets text :encoding :utf-8) maximum))
    (model-catalog--reject "size limit"))
  (let ((root        (json-decode text :limits (model-catalog--limits maximum)))
        (identifiers (make-hash-table :test #'equal))
        (retained    (make-hash-table :test #'equal))
        (entries     0))
    (unless (and (hash-table-p root) (plusp (hash-table-count root)))
      (model-catalog--reject "provider object required"))
    (maphash
     (lambda (provider record)
       (unless (and (hash-table-p record) (hash-table-p (gethash "models" record)))
         (model-catalog--reject "models object required"))
       (let ((models (and (member provider providers :test #'equal)
                          (make-hash-table :test #'equal))))
         (maphash
          (lambda (key model)
            (incf entries)
            (unless (and (<= entries 100000) (model-catalog--id-p key)
                         (hash-table-p model) (equal key (gethash "id" model)))
              (model-catalog--reject "invalid model record"))
            (setf (gethash (model-catalog--compact key) identifiers) t)
            (multiple-value-bind (canonical present) (gethash "canonical_model_id" model)
              (when present
                (unless (model-catalog--id-p canonical)
                  (model-catalog--reject "invalid canonical ID"))
                (setf (gethash (model-catalog--compact canonical) identifiers) t)))
            (when (> (hash-table-count identifiers) 100000)
              (model-catalog--reject "ID count limit"))
            (when models
              (setf (gethash (model-catalog--compact key) models)
                    (model-catalog--select model *model-catalog-record-fields*))))
          (gethash "models" record))
         (when models
           (setf (gethash (model-catalog--compact provider) retained)
                 (let ((object (make-hash-table :test #'equal :size 1)))
                   (setf (gethash "models" object) models)
                   object)))))
     root)
    (unless (plusp (hash-table-count identifiers))
      (model-catalog--reject "empty model catalog"))
    (values identifiers retained)))

(-> model-catalog--select (hash-table list) hash-table)
(defun model-catalog--select (object fields)
  "Return a compact copy of the members of OBJECT that FIELDS name.
A string in FIELDS keeps that member whole. A list keeps the member named by
its first element and only the nested members named by the rest."
  (let ((result (make-hash-table :test #'equal :size (length fields))))
    (dolist (field fields)
      (let ((name (if (consp field) (first field) field)))
        (multiple-value-bind (value present) (gethash name object)
          (when present
            (setf (gethash name result)
                  (if (and (consp field) (hash-table-p value))
                      (model-catalog--select value (rest field))
                      (model-catalog--compact value)))))))
    result))

(-> model-catalog--compact (t) t)
(defun model-catalog--compact (value)
  "Return VALUE with every string, vector and object copied to its compact form.
The JSON decoder returns adjustable strings, which carry a separate array header."
  (typecase value
    (string
     (coerce value 'simple-string))
    (hash-table
     (let ((result (make-hash-table :test #'equal :size (hash-table-count value))))
       (maphash (lambda (key member)
                  (setf (gethash (model-catalog--compact key) result)
                        (model-catalog--compact member)))
                value)
       result))
    (vector
     (map 'simple-vector #'model-catalog--compact value))
    (t
     value)))

(-> model-catalog--path (model-catalog) pathname)
(defun model-catalog--path (controller)
  "Locate the shared last-good public catalog cache."
  (merge-pathnames "models/models-dev.json"
                   (model-catalog-cache-root controller)))

(-> model-catalog--read-file (pathname (integer 0)) string)
(defun model-catalog--read-file (path maximum)
  "Read UTF-8 only after checking the file byte bound."
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((size (file-length stream)))
      (when (> size maximum) (model-catalog--reject "cache size limit"))
      (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
        (unless (= (read-sequence bytes stream) size)
          (model-catalog--reject "incomplete cache"))
        (babel:octets-to-string bytes :encoding :utf-8)))))

(-> model-catalog--cache-limit () (integer 0))
(defun model-catalog--cache-limit ()
  "Allow JSON string escaping plus the fixed cache metadata envelope."
  (+ (* 2 *model-catalog-maximum-bytes*) 1024))

(-> model-catalog--load (model-catalog) null)
(defun model-catalog--load (controller)
  "Load and validate the cache once, only while holding consent and its lock."
  (unless (model-catalog-loaded controller)
    (setf (model-catalog-loaded controller) t)
    (when (model-catalog--read-cache controller)
      (model-catalog--collect-garbage)))
  nil)

(-> model-catalog--read-cache (model-catalog) boolean)
(defun model-catalog--read-cache (controller)
  "Install the validated contents of the cache file of CONTROLLER.
Return T if the cache file was parsed, and NIL otherwise. A missing, unreadable
or damaged cache leaves CONTROLLER unchanged."
  (and
   ; mallet:suppress no-ignore-errors -- a missing, unreadable or damaged cache leaves the catalog cold
   (ignore-errors
    (let* ((maximum (model-catalog--cache-limit))
           (cache   (json-decode (model-catalog--read-file
                                  (model-catalog--path controller) maximum)
                                :limits (model-catalog--limits maximum)))
           (time    (and (hash-table-p cache) (gethash "fetched_at" cache)))
           (body    (and (hash-table-p cache) (gethash "body" cache))))
      (unless (and (hash-table-p cache)
                   (member (gethash "source" cache) *model-catalog-sources* :test #'equal)
                   (eql (gethash "version" cache) 1)
                   (typep time '(integer 0)) (<= time (get-universal-time))
                   (stringp body))
        (model-catalog--reject "cache metadata mismatch"))
      (multiple-value-bind (identifiers providers)
          (model-catalog-parse body :providers (model-catalog-retained-providers controller))
        (setf (model-catalog-identifiers controller) identifiers
              (model-catalog-providers controller) providers
              (model-catalog-fetched-at controller) time)
        t)))
   t))

(-> model-catalog--publish
    (model-catalog &key (:source string) (:body string) (:time (integer 0)))
    null)
(defun model-catalog--publish (controller &key source body time)
  "Atomically publish one validated last-good catalog with its source and time metadata."
  (let* ((path      (model-catalog--path controller))
         (temporary (make-pathname :name (string-downcase
                                          (format nil "models-dev-~{~2,'0X~}"
                                                  (coerce (ironclad:random-data 8) 'list)))
                                   :type "tmp" :defaults path))
         (maximum   (model-catalog--cache-limit))
         (content   (json-encode (json-object "version" 1 "source" source
                                            "fetched_at" time "body" body)
                                 :limits (model-catalog--limits maximum))))
    (ensure-directories-exist path)
    (unwind-protect
         (progn
           (with-open-file (stream temporary :direction ':output :if-exists ':error
                                             :external-format :utf-8)
             (write-string content stream) (finish-output stream))
           (uiop:rename-file-overwriting-target temporary path))
      (when (probe-file temporary) (delete-file temporary))))
  nil)

(-> model-catalog--http-fetch (string) (option string))
(defun model-catalog--http-fetch (source)
  "Read one anonymous, complete, byte-bounded response from SOURCE."
  (multiple-value-bind (stream status)
      (platform-public-http-response *platform* source)
    (unwind-protect
         (when (eql status 200)
           (let ((bytes (make-array 0 :element-type '(unsigned-byte 8)
                                     :adjustable t :fill-pointer 0)))
             (loop for byte = (read-byte stream nil nil)
                   while byte
                   do (when (>= (length bytes) *model-catalog-maximum-bytes*)
                        (model-catalog--reject "size limit"))
                      (vector-push-extend byte bytes))
             (babel:octets-to-string bytes :encoding :utf-8)))
      (when (streamp stream) (close stream)))))

(-> model-catalog--worker-fetch (string &optional (option configuration)) (option string))
(defun model-catalog--worker-fetch (source &optional configuration)
  "Fetch SOURCE, supervising native blocking transports."
  (if (platform-http-supervision-required-p *platform*)
      (let* ((configuration (or configuration (make-configuration :provider-validation-p nil)))
             (record        (supervised-process-create)))
        (supervised-process-request
         record (list source *model-catalog-maximum-bytes*)
         :start   (lambda (install)
                    (let ((command (active-image-process-command configuration '("--model-catalog-worker"))))
                      (funcall install
                               (uiop:launch-program
                                command
                                :input :stream :output :stream :error-output nil
                                :external-format :utf-8
                                :environment     (supervised-process-command-environment command)))))))
      (model-catalog--http-fetch source)))

(-> model-catalog--worker-main () nil)
(defun model-catalog--worker-main ()
  "Serve one private anonymous catalog request without loading user state."
  (let ((input *standard-input*) (output *standard-output*))
    (let ((*standard-output* (make-broadcast-stream))
          (*error-output*    (make-broadcast-stream))
          (*trace-output*    (make-broadcast-stream))
          (*debug-io*        (make-two-way-stream (make-string-input-stream "") (make-broadcast-stream))))
      (let ((result
              (handler-case
                  (let ((request (supervised-process-read-data input)))
                    (when (and (listp request) (= (length request) 2)
                               (stringp (first request))
                               (typep (second request) `(integer 0 ,*model-catalog-maximum-bytes*)))
                      (let ((*model-catalog-maximum-bytes* (second request)))
                        (model-catalog--http-fetch (first request)))))
                (error () nil))))
        (let ((*print-readably* t) (*print-pretty* nil))
          (write result :stream output) (terpri output) (finish-output output)))))
  (uiop:quit 0))

(-> model-catalog--try-sources (model-catalog t (option function)) (option list))
(defun model-catalog--try-sources (controller context fetch)
  "Return (SOURCE BODY IDENTIFIERS PROVIDERS) for the first usable source."
  (block nil
    (dolist (source *model-catalog-sources*)
      (unless (bt:with-lock-held ((model-catalog-lock controller))
                (model-catalog-context-active-p context))
        (return nil))
      (let ((body
              ;; A transport failure selects the next source and keeps the last-good catalog.
              ; mallet:suppress no-ignore-errors -- transport failure selects the next source
              (ignore-errors
                (if fetch
                    (funcall fetch context source)
                    (model-catalog-context-fetch context source)))))
        (when (stringp body)
          (multiple-value-bind (identifiers providers)
              (handler-case (model-catalog-parse
                             body :providers (model-catalog-retained-providers controller))
                ((or model-catalog-invalid json-error) ()
                  (values nil nil)))
            (when identifiers
              (return (list source body identifiers providers)))))))))

(-> model-catalog--refresh (model-catalog t (option function)) null)
(defun model-catalog--refresh (controller context fetch)
  "Try each source outside the owner's lock; publish only while the original CONTEXT is active."
  (let ((result (model-catalog--try-sources controller context fetch)))
    (bt:with-lock-held ((model-catalog-lock controller))
      (when (model-catalog-context-active-p context)
        (let ((time (get-universal-time)))
          (setf (model-catalog-attempt-at controller) time)
          (when result
            (destructuring-bind (source body identifiers providers) result
              ;; Keep valid membership even when the last-good disk cache cannot be updated.
              ; mallet:suppress no-ignore-errors -- the disk cache write is best effort
              (ignore-errors (model-catalog--publish controller :source source :body body :time time))
              (setf (model-catalog-identifiers controller) identifiers
                    (model-catalog-providers controller) providers
                    (model-catalog-fetched-at controller) time))))))
    (when result
      (model-catalog--collect-garbage)))
  nil)

(-> model-catalog--collect-garbage () null)
(defun model-catalog--collect-garbage ()
  "Collect every heap generation.
A catalog parse allocates about 300 MB. Collections during the parse promote the
decoded JSON tree to older generations, which the nursery collections do not
reclaim. Without a full collection, that tree stays resident after it is dead."
  (sb-ext:gc :full t)
  nil)

(-> model-catalog-ensure (model-catalog t) null)
(defun model-catalog-ensure (controller context)
  "Load once and start one refresh; back off five minutes after a failed completion."
  (bt:with-lock-held ((model-catalog-lock controller))
    (when (model-catalog-context-active-p context)
      (model-catalog--load controller)
      (unless (model-catalog-timer controller)
        (let ((fetch    *model-catalog-fetch-function*)
              (interval *model-catalog-poll-seconds*))
          (setf (model-catalog-timer controller)
                (bt:make-thread (lambda () (model-catalog--timer controller :context context
                                                                          :fetch fetch :interval interval))
                                :name "model catalog refresh timer"))))
      (let ((thread (model-catalog-thread controller))
            (now    (get-universal-time)))
        (when (and (or (null thread) (not (bt:thread-alive-p thread)))
                   (or (null (model-catalog-fetched-at controller))
                       (>= (- now (model-catalog-fetched-at controller)) 86400))
                   (or (null (model-catalog-attempt-at controller))
                       (>= (- now (model-catalog-attempt-at controller)) 300)))
          (let ((fetch *model-catalog-fetch-function*))
            (setf (model-catalog-thread controller)
                  (bt:make-thread
                   (lambda () (model-catalog--refresh controller context fetch))
                   :name "public model catalog")))))))
  nil)

(-> model-catalog-retire (model-catalog) null)
(defun model-catalog-retire (catalog)
  "Retire CATALOG's threads under its lock after revoking their context. Join outside it."
  (when (model-catalog-timer catalog)
    (push (model-catalog-timer catalog) (model-catalog-retired-threads catalog))
    (setf (model-catalog-timer catalog) nil)
    (bt:condition-notify (model-catalog-wakeup catalog)))
  (when (model-catalog-thread catalog)
    (push (model-catalog-thread catalog) (model-catalog-retired-threads catalog))
    (setf (model-catalog-thread catalog) nil))
  nil)

(-> model-catalog-join (model-catalog) null)
(defun model-catalog-join (controller)
  "Join revoked catalog threads outside the consent lock before shutdown or saving."
  (let ((threads (bt:with-lock-held ((model-catalog-lock controller))
                   (copy-list (model-catalog-retired-threads controller)))))
    (dolist (thread threads)
      ; mallet:suppress no-ignore-errors -- joining a retired thread is best-effort shutdown cleanup
      (ignore-errors (bt:join-thread thread)))
    (bt:with-lock-held ((model-catalog-lock controller))
      (setf (model-catalog-retired-threads controller)
            (set-difference (model-catalog-retired-threads controller)
                            threads :test #'eq))))
  nil)
