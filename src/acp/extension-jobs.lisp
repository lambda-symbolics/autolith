(in-package #:autolith)

(defparameter *application-client-job-structured-response-limit*
  262144
  "Maximum UTF-8 bytes in the ACP outcome for a structured job transcript.")

(defmethod application-client--job-structured-window
           ((application application) job &key offset limit)
  "Count the transcript and admit a prefix by the UTF-8 size of the ACP response."
  (declare (ignore application))
  (let ((candidates nil) (array-bytes 2))
    (labels ((page (updates &key start end total)
               "Return the native response for a prefix ending at END."
               (list :format "acp-session-update" :updates updates
                     :offset start :next-offset (if (= end total) ':null end)
                     :total total :complete (= end total)))

             (size (value)
               "Return the UTF-8 size of the ACP JSON encoding of VALUE."
               (utf8-string-length (agentcomms:json-encode value))))
      (multiple-value-bind (total start)
          (application-client--transcript-page
           (application-client--job-transcript-path job)
           :offset    offset
           :limit     limit
           :mapper    (lambda (conversation emit)
                        (acp-replay--map-records
                         conversation
                         (lambda (record turn-sequence)
                           (when-let ((producer (acp-replay--record-producer record turn-sequence)))
                             (funcall emit 1 producer)))))
           :collector (lambda (producer first last)
                        (declare (ignore first last))
                        (let* ((update (funcall producer))
                               (bytes  (+ (size update) (if candidates 1 0))))
                          (push (cons update bytes) candidates)
                          ;; Keep the first candidate that exceeds the array budget.
                          (<= (incf array-bytes bytes) *application-client-job-structured-response-limit*))))
        (let ((cursor start) (bytes 0) (updates nil))
          (loop for (update . added-bytes) in (nreverse candidates)
                for end = (1+ cursor)
                for envelope = (size (acp-extension-result
                                      ':ok :value (page nil :start start :end end :total total)))
                do (incf bytes added-bytes)
                   (when (> (+ envelope bytes) *application-client-job-structured-response-limit*)
                     (unless updates
                       (agentcomms:acp-invalid-params
                        "A structured transcript update exceeds the response limit."))
                     (return))
                   (push (application-client--json-data update) updates)
                   (setf cursor end))
          (page (nreverse updates) :start start :end cursor :total total))))))
