(in-package #:autolith)

(-> reasoning-test-span (integer integer) string)
(defun reasoning-test-span (period copies)
  "Return COPIES of a span of PERIOD distinct words."
  (with-output-to-string (stream)
    (loop repeat copies do
      (loop for index below period do (format stream "Word~D. " index)))))

(-> test-reasoning-repeat-detection () t)
(defun test-reasoning-repeat-detection ()
  "Test that only exact spans within the period bounds count across deltas."
  (flet ((detect (text)
           (let* ((hits nil)
                  (feed (reasoning-repeat-detector (lambda (&rest hit) (push hit hits)))))
             (loop for start from 0 below (length text) by 13 do
               (funcall feed (subseq text start (min (+ start 13) (length text)))))
             (funcall feed nil)
             (reverse hits))))
    (fiveam:is (equal '((3 96 288) (6 96 576))
                      (detect (string-right-trim " " (reasoning-test-span 96 6)))))
    (fiveam:is (equal '((3 1024 3072) (6 1024 6144))
                      (detect (reasoning-test-span 1024 7))))
    (fiveam:is (null (detect (reasoning-test-span 1025 6))))
    (fiveam:is (null (detect (reasoning-test-span 95 3))))
    (let ((text (reasoning-test-span 392 3)))
      (setf (char text 6) #\Tab)
      (fiveam:is (equal '((3 392 1176)) (detect (concatenate 'string text "Done."))))
      (dolist (change '((0 #\w) (5 #\!)))
        (let ((variant (copy-seq text)))
          (setf (char variant (first change)) (second change))
          (fiveam:is (null (detect variant))))))))

(-> test-agent-terminal-completions () null)
(defun test-agent-terminal-completions ()
  "Test that an empty reply without a wakeup fails before replay or another request."
  (with-test-configuration (configuration)
    (dolist (items (list nil (list (agent-test-message "   "))
                         (list (json-object "type" "reasoning" "text" "unfinished"))))
      (let* ((conversation (conversation-create configuration))
             (result       (agent-test-result "empty" items :turn-completion (if items ':end ':continue)))
             (provider     (make-instance 'scripted-provider :results (list result)))
             (agent        (agent-create :configuration configuration :provider provider
                                         :conversation conversation :tool-registry (agent-test-registry)
                                         :worker ':unused)))
        (fiveam:is (equal "empty_completion"
                          (handler-case (agent-run-user-turn agent "Answer now.")
                            (provider-error (condition)
                              (provider-error-code condition)))))
        (fiveam:is (equal '(1) (scripted-provider-input-counts provider)))
        (fiveam:is (= 1 (length (conversation-input-items conversation)))))))
  nil)

(-> reasoning-test-response ((or integer (eql :repetition)) string) stream)
(defun reasoning-test-response (copies answer)
  "Return a Chat stream with COPIES of a reasoning span or a provider repetition stop."
  (make-string-input-stream
   (if (eq copies ':repetition)
       (format nil "data: {\"choices\":[{\"delta\":{\"content\":\"partial\"},\"finish_reason\":\"stop\",\"stop_reason\":\"repetition_detected\"}]}~%~%data: [DONE]~%~%")
       (format nil "data: {\"id\":\"attempt\",\"choices\":[{\"index\":0,\"delta\":{\"reasoning_content\":~A}}]}~%~%data: {\"id\":\"attempt\",\"choices\":[{\"index\":0,\"delta\":{\"content\":~A},\"finish_reason\":\"stop\"}]}~%~%data: [DONE]~%~%"
               (json-encode (reasoning-test-span 96 copies)) (json-encode answer)))))

(-> test-agent-reasoning-recovery () null)
(defun test-agent-reasoning-recovery ()
  "Test that Chat recovery changes only the tail and stops after one retry."
  (with-test-configuration (configuration)
    (with-test-environment (("AUTOLITH_TEST_CHAT_KEY" "fixture"))
      (dolist (scenario '((nil 6) (t 3) (t 6 3) (t 6 6) (nil :repetition 3) (nil :repetition :repetition)))
        (let* ((*reasoning-repeat-interrupt-p* (first scenario))
               (copies                         (rest scenario))
               (requests                       nil)
               (conversation                   (conversation-create configuration))
               (provider
                 (openai-compatible-provider-create
                  configuration :name "chat-recovery" :family ':fixture
                  :api-key-environment-variable "AUTOLITH_TEST_CHAT_KEY"))
               (agent
                 (agent-create :configuration configuration :provider provider
                               :conversation conversation :tool-registry (agent-test-registry)
                               :worker ':unused)))
          (flet ((respond (adapter request &rest options)
                   (declare (ignore adapter options))
                   (push request requests)
                   (values (reasoning-test-response (pop copies) (reasoning-test-span 96 6)) 200 nil))
                 (run-turn ()
                   (agent-run-user-turn agent "Answer now.")))
            (test-call-with-function-replacements
             (list (list 'provider--open-response-stream #'respond))
             (lambda ()
               (case (third scenario)
                 (6
                  (fiveam:signals reasoning-repeat-error (run-turn)))
                 (:repetition
                  (fiveam:is (equal "reasoning_repeat"
                                    (handler-case (run-turn)
                                      (provider-error (condition) (provider-error-code condition))))))
                 (otherwise
                  (fiveam:is (equal (reasoning-test-span 96 6)
                                    (provider-result-assistant-text (run-turn)))))))))
          (fiveam:is (null copies))
          (let ((records (test-conversation-records (conversation-pathname conversation))))
            (fiveam:is
             (equal (loop for count in (rest scenario) for number from 1
                          when (integerp count) append (if (= count 6) (list number number) (list number)))
                    (loop for record in records when (eq (first record) ':provider)
                          append (let ((data (getf (rest record) :metadata)))
                                   (when (getf data :reasoning-copies)
                                     (list (getf data :request-number)))))))
            (when (member (third scenario) '(6 :repetition))
              (fiveam:is (= 1 (length (conversation-input-items conversation))))
              (fiveam:is (equal '(1 2)
                                (loop for record in records when (eq (first record) ':provider)
                                      append (let ((data (getf (rest record) :metadata)))
                                               (when (and (getf data :failure) (getf data :attempt))
                                                 (list (getf data :request-number)))))))))
          (when (third scenario)
            (destructuring-bind (retry original) requests
              (let* ((messages (json-get retry "messages"))
                     (prefix   (alexandria:copy-hash-table retry)))
                (setf (gethash "messages" prefix) (subseq messages 0 (1- (length messages))))
                (fiveam:is (equalp original prefix))
                (fiveam:is (equal "user" (json-get (aref messages (1- (length messages))) "role"))))))))))
  nil)
