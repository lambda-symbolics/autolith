(in-package #:autolith)

(defparameter *acp-job-structured-response-limit* 262144
  "The UTF-8 byte limit of an ACP structured job transcript outcome.")

(-> acp-extension-job--update (list) hash-table)
(defun acp-extension-job--update (record)
  "Render a native job transcript row with the original ACP tool identity."
  (let* ((kind      (getf record :kind))
         (data      (getf record :data))
         (projected (case kind
                      ((:tool-call :tool-result)
                       (let ((fields (copy-list data)))
                         (setf (getf fields :call-id) (format nil "~D:~A" (getf data :turn-sequence) (getf data :call-id)))
                         (if (eq kind ':tool-call)
                             (setf (getf fields :arguments) (agentcomms:json-decode (getf data :arguments)))
                             (setf (getf fields :text) (getf data :output)))
                         (list :kind kind :data fields)))
                      (otherwise
                       record))))
    (or (acp-record-update projected :job-p t)
        (error 'acp-extension-unavailable :reason "The job transcript includes an unsupported record."))))

(-> acp-extension-job-structured-page (list) list)
(defun acp-extension-job-structured-page (page)
  "Return the longest prefix of the native PAGE that fits the ACP outcome bound."
  (let* ((start   (getf page :offset))
         (total   (getf page :total))
         (cursor  start)
         (updates nil)
         (bytes   0))
    (labels ((value (updates end)
               "Return the editor page ending just before END."
               (list :format "acp-session-update" :updates updates :offset start :total total
                     :next-offset (if (= end total) ':null end) :complete (= end total)))

             (size (object)
               "Measure OBJECT after JSON encoding to UTF-8."
               (utf8-string-length (agentcomms:json-encode object))))
      (dolist (record (getf page :records))
        (let* ((update   (acp-extension-job--update record))
               (end      (1+ cursor))
               (added    (+ (size (acp-extension-value update)) (if updates 1 0)))
               (envelope (size (acp-extension-result ':ok :value (value nil end)))))
          (when (> (+ envelope bytes added) *acp-job-structured-response-limit*)
            (unless updates
              (agentcomms:acp-invalid-params "A structured transcript update exceeds the response limit."))
            (return))
          (incf bytes added)
          (push update updates)
          (setf cursor end)))
      (when (> (size (acp-extension-result ':ok :value (value nil cursor))) *acp-job-structured-response-limit*)
        (agentcomms:acp-invalid-params "The structured transcript page exceeds the response limit."))
      (value (nreverse updates) cursor))))
