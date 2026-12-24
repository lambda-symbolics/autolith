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

(-> application-client-operation-find (application string) application-operation)
(defun application-client-operation-find (application name)
  "Find registered NAME and require at least one headless invocation form."
  (let ((operation (application-operation-find application name)))
    (unless (and operation (application-operation-admitted-p operation))
      (error 'application-client-operation-unavailable))
    operation))

(-> application-client-operation--invoke-presented (application-operation application t) t)
(defun application-client-operation--invoke-presented (operation application arguments)
  "Invoke OPERATION with ARGUMENTS. Enable command interactions if available to the owner."
  (let ((*application-command-interactive-p*
          (and *application-interaction-owner*
               (some (lambda (kind)
                       (application-interaction-available-p
                        application kind :owner *application-interaction-owner*))
                     '(:picker :auth :facts :approval)))))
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
