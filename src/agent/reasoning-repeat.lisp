(in-package #:autolith)

;;;; -- Per-Generation Reasoning Repetition --

(defparameter *reasoning-repeat-interrupt-p* nil
  "Interrupt a supported stream at six exact copies only after local validation.
By default, record the first three-copy and six-copy matches without interruption.")

(-> reasoning-repeat-detector (function) function)
(defun reasoning-repeat-detector (report)
  "Return a consumer of reasoning deltas for one attempt. Pass NIL to finish.
Call REPORT with the copy count, period and word position at each first hit.
Words compare exactly. Only whitespace separates them, even across deltas."
  (let ((words     (make-array (* 6 1024)))
        (keys      (make-array 1024 :initial-element nil))
        (positions (make-hash-table :test #'equal))
        (pending   (make-string-output-stream))
        (count     0)
        (target    3))
    (labels ((word (offset)
               (aref words (mod (- count offset 1) (length words))))

             (copies-p (period)
               ;; The eight-word index only selects candidates. Check every word.
               (and (>= count (* period target))
                    (loop for index below (* period (1- target))
                          always (string= (word index) (word (+ index period))))))

             (record-word (text)
               (setf (aref words (mod count (length words))) text)
               (incf count)
               (when (>= count 8)
                 (let* ((key  (loop for index below 8 collect (word index)))
                        (slot (mod count (length keys)))
                        (old  (aref keys slot)))
                   (loop for earlier in (gethash key positions)
                         for period = (- count earlier)
                         when (and (>= period 96) (copies-p period))
                           do (funcall report target period count)
                              (setf target (when (= target 3) 6))
                              (return))
                   ;; Evict after checking the inclusive upper bound.
                   (when old
                     (unless (setf (gethash old positions)
                                   (cl:delete (- count 1024) (gethash old positions)))
                       (remhash old positions)))
                   (setf (aref keys slot) key)
                   (push count (gethash key positions)))))

             (boundary ()
               (let ((text (get-output-stream-string pending)))
                 (when (plusp (length text))
                   (record-word text)))))
      (lambda (delta)
        (when target
          (if delta
              (loop for character across delta
                    while target
                    do (if (serapeum:whitespacep character)
                           (boundary)
                           (write-char character pending)))
              (boundary)))
        nil))))


;;;; -- Chat Recovery --

(define-condition reasoning-repeat-error (cl-llm-provider-api:provider-repetition-error) ()
  (:documentation "The current generation repeated a long reasoning span six times."))

(defparameter *reasoning-repeat-projection* nil
  "Bind a function to capture or replay one Chat projection for the active turn.")

(defmethod provider-request-object :around
    ((provider openai-compatible-provider) (conversation conversation)
     (tool-namespaces vector) &key goal-context compaction-p)
  "Capture the complete Chat request after provider-specific projection."
  (declare (ignore goal-context))
  (if (and *reasoning-repeat-projection* (not compaction-p))
      (funcall *reasoning-repeat-projection* conversation (lambda () (call-next-method)))
      (call-next-method)))

(-> reasoning-repeat--retry-request (hash-table string) hash-table)
(defun reasoning-repeat--retry-request (request instruction)
  "Copy REQUEST and append INSTRUCTION after all temporary context."
  (let ((copy (alexandria:copy-hash-table request)))
    (setf (gethash "messages" copy)
          (concatenate 'vector (json-get request "messages")
                       (vector (json-object "role" "user" "content" instruction))))
    copy))

(-> reasoning-repeat-stream
    (conversation function integer &key (:retry-instruction function)) t)
(defun reasoning-repeat-stream (conversation stream-turn request-number &key retry-instruction)
  "Call STREAM-TURN with a fresh reasoning detector per Chat attempt.
Report matches in CONVERSATION under REQUEST-NUMBER. Call RETRY-INSTRUCTION
once when the provider or the local detector interrupts a looping generation."
  (let ((request  nil)
        (delivery nil)
        (detector nil)
        (attempt  0)
        (retry-p  nil)
        (live-p   nil))
    (labels ((report (copies period position)
               (conversation-append-provider-metadata
                conversation (list :request-number request-number :attempt attempt
                                   :reasoning-copies copies :period period :word-position position))
               (when (and live-p *reasoning-repeat-interrupt-p* (= copies 6))
                 (error 'reasoning-repeat-error
                        :code    "reasoning_repeat"
                        :message (if retry-p
                                     "The model repeated its reasoning again after one retry."
                                     "The model repeated its reasoning six times."))))

             (project (target project-request)
               (unless (eq target conversation)
                 (return-from project (funcall project-request)))
               (flush-detector)
               (incf attempt)
               (if retry-p
                   (values request delivery)
                   (progn
                     (multiple-value-setq (request delivery) (funcall project-request))
                     (values request delivery))))

             (flush-detector ()
               (setf live-p nil)
               (when detector
                 (funcall detector nil)
                 (setf detector nil)))

             (observe (event)
               (typecase event
                 (reasoning-delta-event
                  (when (plusp attempt)
                    (unless detector
                      (setf detector (reasoning-repeat-detector #'report)))
                    (setf live-p t)
                    (funcall detector (reasoning-delta-event-text event))
                    (setf live-p nil)))
                 (provider-attempt-failed-event
                  (flush-detector))))

             (generate ()
               (unwind-protect (funcall stream-turn #'observe)
                 (flush-detector))))
      (let ((*reasoning-repeat-projection* #'project))
        (handler-case (generate)
          (cl-llm-provider-api:provider-repetition-error (condition)
            (unless (and request retry-instruction)
              (error condition))
            ;; Leave the retry outside the handler. A second loop must escape.
            (incf request-number)
            (setf retry-p t
                  attempt 0
                  request (reasoning-repeat--retry-request request (funcall retry-instruction)))
            (let ((*provider-maximum-transient-retries* 0))
              (generate))))))))
