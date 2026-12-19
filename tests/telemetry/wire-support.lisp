(in-package #:autolith)

;;;; -- Captured OTLP Traces --

(-> test-telemetry--spans (string) vector)
(defun test-telemetry--spans (body)
  "Decode the projected spans of a captured mock upload."
  (let* ((envelope (json-decode body))
         (resource (aref (json-get envelope "resourceSpans") 0))
         (scope    (aref (json-get resource "scopeSpans") 0)))
    (json-get scope "spans")))

(-> test-telemetry--strings (hash-table) list)
(defun test-telemetry--strings (array)
  "Decode an OTLP array of strings."
  (loop for item across (json-get array "values")
        for value = (json-get item "stringValue")
        do (test-assert (and (= 1 (hash-table-count item)) (stringp value))
                        "Each array element is an OTLP string.")
        collect value))

(-> test-telemetry--typed-value (hash-table) list)
(defun test-telemetry--typed-value (encoded)
  "Return the OTLP type and decoded value as a pair."
  (test-assert (= 1 (hash-table-count encoded)) "Each attribute has exactly one value type.")
  (loop for type being the hash-keys of encoded using (hash-value value)
        return (list type
                     (cond
                       ((equal type "arrayValue")
                        (test-telemetry--strings value))
                       ((equal type "boolValue")
                        (test-assert (or (json-true-p value) (json-false-p value))
                                     "An OTLP boolean is a JSON boolean.")
                        value)
                       (t
                        (test-assert (and (member type '("stringValue" "intValue") :test #'equal)
                                          (stringp value))
                                     "The exporter encodes strings and integers as JSON strings.")
                        value)))))

(-> test-telemetry--attribute (hash-table string) t)
(defun test-telemetry--attribute (span name)
  "Return the decoded value of NAME in SPAN or NIL if it is absent."
  (let ((entry (find name (json-get span "attributes") :test #'equal
                     :key (lambda (item) (json-get item "key")))))
    (when entry
      (second (test-telemetry--typed-value (json-get entry "value"))))))

(-> test-telemetry--assert-attributes (hash-table list) null)
(defun test-telemetry--assert-attributes (span expected)
  "Compare SPAN with the complete set of (NAME TYPE VALUE) rows in EXPECTED."
  (let ((attributes (make-hash-table :test #'equal)))
    (loop for entry across (json-get span "attributes")
          for name = (json-get entry "key")
          do (test-assert (null (gethash name attributes))
                          (format nil "The attribute ~A occurs only once." name))
             (setf (gethash name attributes) (test-telemetry--typed-value (json-get entry "value"))))
    (loop for (name . pair) in expected
          do (test-assert (equal (gethash name attributes) pair)
                          (format nil "The type and value of ~A match the expected export." name))
             (remhash name attributes))
    (test-assert (zerop (hash-table-count attributes)) "The span has no extra attributes."))
  nil)

(-> test-telemetry--operation (hash-table) string)
(defun test-telemetry--operation (span)
  "Return the GenAI operation or the local span name and reject unknown operations."
  (let ((operation (test-telemetry--attribute span "gen_ai.operation.name"))
        (name      (json-get span "name")))
    (test-assert (if operation
                     (member operation '("chat" "execute_tool" "invoke_agent") :test #'equal)
                     (member name '("autolith.run" "autolith.report" "autolith.repair" "autolith.check"
                                    "autolith.assessment" "autolith.closure") :test #'equal))
                 (format nil "The span ~S has a recognized operation or local name." name))
    (or operation name)))

(-> test-telemetry--select (string string) list)
(defun test-telemetry--select (body operation)
  "Select spans by GenAI operation or local span name."
  (loop for span across (test-telemetry--spans body)
        when (equal (test-telemetry--operation span) operation)
          collect span))
