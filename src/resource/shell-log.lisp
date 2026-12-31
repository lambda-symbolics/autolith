(in-package #:autolith)

;;;; -- Authorized Byte-Window Shell Log Resources --

(defparameter *shell-log-resource-maximum-bytes* 4096
  "Largest raw byte window rendered by one resource read.")

(defparameter *shell-log-resource-scan-bytes* (* 1024 1024)
  "Maximum raw bytes examined per search page.")

(defparameter *shell-log-resource-maximum-results* 50
  "Maximum bounded excerpts returned per search page, matching resource.read.")

(defclass shell-log-resource (read-only-resource)
  ((directory :initarg :directory :reader shell-log-resource-directory
              :documentation "Private managed artifact directory.")
   (metadata :initarg :metadata :reader shell-log-resource-metadata
             :documentation "Manifest observed during authorized resolution.")
   (stream :initarg :stream :reader shell-log-resource-stream
           :documentation "The selected output or error stream."))
  (:documentation "A read-only private raw capture with bounded text rendering."))

(defclass shell-log-resolver (resource-resolver) ()
  (:documentation "Resolve exact references to retained shell captures."))

(defmethod resource-resolver-read-documentation ((resolver shell-log-resolver))
  "Document shell-log: reads."
  (declare (ignore resolver))
  "For shell-log: output, use start-line, end-line or line-count, byte-offset and byte-count, or query for literal search. Resume at the next byte offset.")

(defmethod resource-resolver-resolve
    ((resolver shell-log-resolver) identifier (context tool-context))
  "Resolve exact capture identity segments within managed storage."
  (let* ((uri           (format nil "~A:~A" (resource-resolver-scheme resolver) identifier))
         (parts         (uiop:split-string identifier :separator "/"))
         (configuration (tool-context-configuration context)))
    (unless (and (= (length parts) 4) (every #'shell-log--component-p parts)
                 (member (fourth parts) '("output" "error") :test #'string=))
      (error 'tool-error
             :message (format nil "Malformed shell-log URI ~A; use shell-log:ROOT/EXECUTION/ARTIFACT/output or .../error exactly as shell.run reported it."
                              uri)))
    (destructuring-bind (root execution artifact stream) parts
      (let* ((directory     (merge-pathnames
                             (format nil "~A/shell-log/~A/" execution artifact)
                             (task--artifact-group-root configuration root)))
             (manifest-path (shell-log--manifest-path directory))
             (metadata
               (progn
                 (shell-log--safe-path configuration directory)
                 (if (probe-file manifest-path)
                     (shell-log--read-manifest configuration directory :measure-p nil)
                     (list :root-conversation root :execution-id execution
                           :artifact-id artifact :state ':missing)))))
        (unless (and (equal root (getf metadata :root-conversation))
                     (equal execution (getf metadata :execution-id))
                     (equal artifact (getf metadata :artifact-id)))
          (error 'resource-access-denied :uri uri :operation ':read))
        (unless (eq (getf metadata :state) ':missing)
          (setf metadata (shell-log--read-manifest configuration directory)))
        (make-instance 'shell-log-resource :uri uri :directory directory
                       :metadata metadata
                       :stream   (if (string= stream "output") ':output ':error))))))

(-> shell-log-resource--capture (shell-log-resource) list)
(defun shell-log-resource--capture (resource)
  "Return the selected stream's portable evidence."
  (find (shell-log-resource-stream resource)
        (getf (shell-log-resource-metadata resource) :captures)
        :key (lambda (capture) (getf capture :stream))))

(-> shell-log-resource--path (shell-log-resource t) pathname)
(defun shell-log-resource--path (resource file)
  "Return the path of FILE in the capture directory of RESOURCE."
  ;; A persisted filename is data, not a native path designator.
  (unless (shell-log--capture-file-p file)
    (shell-log--fail "Invalid shell capture filename in manifest."))
  (merge-pathnames file (shell-log-resource-directory resource)))

(-> shell-log-resource--deleted-result (shell-log-resource) tool-result)
(defun shell-log-resource--deleted-result (resource)
  "Return a result that explains why the output of RESOURCE cannot be read."
  (tool-success
   (format nil "URI: ~A~%This shell output is no longer stored. Shell output is deleted after ~D days. Run the command again if you need the output."
           (resource-uri resource) (floor *shell-log-retention-age* (* 24 60 60)))))

(-> shell-log-resource--read-bytes
    (configuration pathname &key (:offset integer) (:count integer)
                                (:start-line (integer 1)) (:line-count (option (integer 1))))
    (values vector integer integer))
(defun shell-log-resource--read-bytes (configuration path &key (offset 0) (count 4096) (start-line 1) line-count)
  "Read up to COUNT bytes and LINE-COUNT lines. Count lines from OFFSET.
Return the unchanged octets, current file size and next byte position."
  (shell-log--safe-path configuration path)
  (multiple-value-bind (stream status)
      (platform-open-regular-file *platform* path :follow-links-p nil)
    (declare (ignore status))
    (unwind-protect
         (let* ((size  (file-length stream))
                (start (min size offset)))
           (file-position stream start)
           (loop while (and (> start-line 1) (< start size))
                 do (when (= (read-byte stream) 10)
                      (decf start-line))
                    (incf start))
           (let* ((bytes (make-array (min count (- size start)) :element-type '(unsigned-byte 8)))
                  (read  (read-sequence bytes stream)))
             (when line-count
               (loop with remaining = line-count
                     for index below read
                     when (and (= (aref bytes index) 10) (zerop (decf remaining)))
                       do (setf read (1+ index))
                          (return)))
             (values (if (= read (length bytes)) bytes (subseq bytes 0 read))
                     size (+ start read))))
      (close stream))))

(-> shell-log-resource--search
    (configuration pathname &key (:query string) (:offset integer) (:maximum integer)) list)
(defun shell-log-resource--search (configuration path &key query (offset 0) (maximum 20))
  "Search raw UTF-8 query bytes within a finite scan budget, independent of lines.
The next offset resumes without skipping matches spanning the scan boundary."
  (let* ((needle (utf8-string-to-octets query))
         (length (length needle)))
    (unless (<= 1 length 256)
      (error 'tool-error
             :message "Shell log search query must contain 1 to 256 UTF-8 bytes."))
    (multiple-value-bind (bytes size end)
        (shell-log-resource--read-bytes
         configuration path :offset offset
         :count                     (+ *shell-log-resource-scan-bytes* (1- length)))
      (let* ((start    (min offset size))
             (scan-end (min (length bytes) *shell-log-resource-scan-bytes*))
             (position 0)
             (next     (+ start scan-end))
             (matches  nil))
        (loop for match = (search needle bytes :start2 position)
              while (and match (< match scan-end) (< (length matches) maximum))
              do (let ((excerpt-start (max 0 (- match 64)))
                       (excerpt-end   (min (length bytes) (+ match 136))))
                   (push (list :byte-offset (+ start match)
                               :text        (cl-exec-sandbox:decode-capture-bytes
                                             (subseq bytes excerpt-start excerpt-end))) matches)
                   (setf position (1+ match))
                   (when (= (length matches) maximum)
                     (setf next (+ start position)) (return))))
        (values (list :matches (nreverse matches) :byte-count size
                      :scanned-byte-count (- end start)
                      :next-byte-offset   (and (< next size) next)))))))

(defmethod resource-whole-text
    ((resource shell-log-resource) (context tool-context) &key maximum-bytes tool-name)
  "Return the complete text of the selected stream within the UTF-8 limit for TOOL-NAME."
  (let* ((capture (shell-log-resource--capture resource))
         (size    (getf capture :byte-count)))
    (unless (and (eq (getf (shell-log-resource-metadata resource) :state) ':closed)
                 (getf capture :complete-p) (not (getf capture :truncated-p)))
      (shell-log--fail
       (format nil "No complete capture is available for ~A. Use resource.read to check the status."
               (resource-uri resource))))
    (flet ((check-limit (count)
             (when (> count maximum-bytes)
               (shell-log--fail
                (format nil "Shell log ~A exceeds the ~:D-byte limit for ~A. Use resource.read for excerpts."
                        (resource-uri resource) maximum-bytes tool-name)))))
      (check-limit size)
      (multiple-value-bind (bytes actual-size)
          (handler-case
              (shell-log-resource--read-bytes (tool-context-configuration context)
                                              (shell-log-resource--path resource (getf capture :file))
                                              :count size)
            ((or platform-error file-error stream-error) ()
              (shell-log--fail (format nil "Cannot read shell log ~A." (resource-uri resource)))))
        (unless (= size actual-size (length bytes))
          (shell-log--fail (format nil "The size of shell log ~A changed during the read." (resource-uri resource))))
        (let ((text (cl-exec-sandbox:decode-capture-bytes bytes)))
          ;; Replacement characters can take more bytes than the malformed input.
          (check-limit (utf8-string-length text))
          text)))))

(defmethod resource-tool-read
    ((resource shell-log-resource) (tool resource-read-tool)
     (context tool-context) (arguments hash-table))
  "Read a line or byte window or a literal search page from the selected capture."
  (declare (ignore tool))
  (dolist (key '("start-sequence" "record-count"))
    (when (nth-value 1 (gethash key arguments))
      (error 'tool-error
             :message "Use line or byte windows for shell logs instead of channel records.")))
  (let* ((metadata      (shell-log-resource-metadata resource))
         (capture       (shell-log-resource--capture resource))
         (configuration (tool-context-configuration context))
         (offset        (tool-integer-argument arguments "byte-offset" :fallback 0))
         (start         (tool-integer-argument arguments "start-line" :fallback 1 :minimum 1))
         (lines         (when (or (gethash "start-line" arguments) (gethash "end-line" arguments)
                                  (gethash "line-count" arguments))
                          (resource-read-line-count arguments start
                                                    :default *workspace-file-resource-default-line-count*
                                                    :maximum *workspace-file-resource-maximum-line-count*)))
         (count         (tool-integer-argument
                         arguments "byte-count"
                         :fallback 4096
                         :maximum  *shell-log-resource-maximum-bytes*))
         (maximum       (tool-integer-argument
                         arguments "max-results"
                         :fallback 20
                         :minimum  1
                         :maximum  *shell-log-resource-maximum-results*))
         (query         (tool-string-argument arguments "query" :empty-p nil))
         (file          (getf capture :file)))
    (when (and lines query)
      (error 'tool-error :message "Use byte-offset to resume a shell log search, or omit query to read lines."))
    (when (eq (getf metadata :state) ':missing)
      (return-from resource-tool-read (shell-log-resource--deleted-result resource)))
    (unless file
      (return-from resource-tool-read
        (tool-success (format nil "URI: ~A~%The command has not stored this output stream." (resource-uri resource)))))
    (let ((path (shell-log-resource--path resource file)))
      (shell-log--safe-path configuration path)
      (unless (probe-file path)
        (return-from resource-tool-read (shell-log-resource--deleted-result resource)))
      (if query
          (let ((result (shell-log-resource--search configuration path :query query
                                                   :offset offset :maximum maximum)))
            (tool-success
             (with-output-to-string (output)
               (format output "URI: ~A~%Capture status: ~A; complete: ~A~%Total bytes: ~D~%Scanned bytes: ~D~%Next byte offset: ~A~%"
                       (resource-uri resource) (getf capture :status) (getf capture :complete-p)
                       (getf result :byte-count) (getf result :scanned-byte-count)
                       (getf result :next-byte-offset))
               (dolist (match (getf result :matches))
                 (format output "~D: ~A~%" (getf match :byte-offset) (getf match :text))))))
          (multiple-value-bind (bytes size next)
              (shell-log-resource--read-bytes configuration path :offset offset :count count
                                                                 :start-line start :line-count lines)
            (tool-success
             (format nil "URI: ~A~%Capture status: ~A; complete: ~A; truncated: ~A~%Total retained bytes: ~D; observed bytes: ~A~%Byte offset: ~D; returned bytes: ~D~%Next byte offset: ~A~%Content:~%~A"
                     (resource-uri resource) (getf capture :status) (getf capture :complete-p)
                     (getf capture :truncated-p) size
                     (if (getf capture :observed-byte-count-known-p t)
                         (getf capture :observed-byte-count 0)
                         "unknown (capture interrupted or still active)")
                     (- next (length bytes)) (length bytes) (and (< next size) next)
                     (cl-exec-sandbox:decode-capture-bytes bytes))))))))
