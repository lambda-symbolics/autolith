(in-package #:autolith)

;;;; -- Headless Operation Admission --

(define-condition application-client-operation-unavailable (error)
  ()
  (:documentation "An operation cannot be invoked without terminal ownership.")
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (write-string "This operation requires terminal ownership or has no headless adapter." stream))))

(define-condition application-client-operation-busy (error)
  ()
  (:documentation "An operation cannot run during an active turn.")
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (write-string "The operation cannot run while the channel is busy." stream))))

(-> application-client-operation-terminal-p (application-operation) boolean)
(defun application-client-operation-terminal-p (operation)
  "Return whether OPERATION always requires terminal ownership."
  (and (typep operation 'application-command-operation)
       (eq (application-command-terminal-behavior
            (application-operation-backend operation)) ':exclusive)))

(-> application-client-operation--model-p (application-operation) boolean)
(defun application-client-operation--model-p (operation)
  "Return true if OPERATION is the built-in model command."
  (and (typep operation 'application-command-operation)
       (eq (application-command-definition-name (application-operation-backend operation))
           'application--builtin-model-command)))

(-> application-client-operation--explicit-model-p (application-command-invocation) boolean)
(defun application-client-operation--explicit-model-p (invocation)
  "Return true if INVOCATION contains a model ID and an optional provider."
  (let ((arguments (application-command-invocation-arguments invocation)))
    (and (non-empty-string-p (first arguments))
         (or (null (rest arguments))
             (and (= (length arguments) 3)
                  (eq (second arguments) ':provider)
                  (non-empty-string-p (third arguments)))))))

(-> application-client-operation-admitted-p
    (application-operation &optional t) boolean)
(defun application-client-operation-admitted-p (operation &optional (arguments nil supplied-p))
  "Return whether OPERATION supports headless use of decoded ARGUMENTS."
  (or (typep operation 'application-tool-operation)
      (and (typep operation 'application-command-operation)
           (not (application-client-operation-terminal-p operation))
           (or (not supplied-p)
               (if (application-client-operation--model-p operation)
                   (application-client-operation--explicit-model-p arguments)
                   (not (application-command-terminal-owner-p
                         (application-operation-backend operation) arguments)))))))

(-> application-client-operation-queueable-p (application-operation &optional t) boolean)
(defun application-client-operation-queueable-p (operation &optional (arguments nil supplied-p))
  "Return true if OPERATION can be admitted while the channel is busy.
If ARGUMENTS are omitted, use the registered command policy."
  (and (typep operation 'application-command-operation)
       (if supplied-p
           (and (application-client-operation-admitted-p operation arguments)
                (not (null (member (application-operation-active-turn-action operation arguments)
                                   '(:execute :apply)))))
           (and (application-client-operation-admitted-p operation)
                (not (null (member (application-command-busy-behavior (application-operation-backend operation))
                                   '(:inspect :execute :apply :apply-interactive))))))))

(-> application-client-operation-find (application string) application-operation)
(defun application-client-operation-find (application name)
  "Find registered NAME and require at least one headless invocation form."
  (let ((operation (application-operation-find application name)))
    (unless (and operation (application-client-operation-admitted-p operation))
      (error 'application-client-operation-unavailable))
    operation))

(-> application-client-operation--invoke-presented (application-operation application t) t)
(defun application-client-operation--invoke-presented (operation application arguments)
  "Invoke OPERATION with ARGUMENTS. Enable command interactions if available to the owner."
  (let ((*application-command-interactive-p*
          (and *application-interaction-owner*
               (not (application-client-operation--model-p operation))
               (some (lambda (kind)
                       (application-interaction-available-p
                        application kind :owner *application-interaction-owner*))
                     '(:picker :onboarding :auth :facts)))))
    (application-operation-invoke operation application arguments
                                  :context (and (typep operation 'application-tool-operation)
                                                (application-tool-context application)))))

(-> application-client-operation--native-result (application-operation application t) t)
(defun application-client-operation--native-result (operation application arguments)
  "Invoke OPERATION with ARGUMENTS and return a result for the native client."
  (let ((result (application-client-operation--invoke-presented operation application arguments)))
    (cond
      ((and result (json-false-p result))
       ':false)
      ((or (and result (typep operation 'application-tool-operation))
           (typep result '(or hash-table (and vector (not string)))))
       (handler-case (application-client--json-data result)
         ((or application-client-invalid-argument portable-value-error) ()
           '(:error (:message "The operation result cannot be sent.")))))
      (t
       result))))

(-> application-client-permission-modes nil list)
(defun application-client-permission-modes ()
  "Return the available channel permission mode IDs in catalogue order."
  (mapcar #'first (application--permission-mode-catalogue)))
