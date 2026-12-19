(in-package #:autolith)

;;;; -- Guest Tool Calls --

(-> broker-tool-result-encode (tool-result) list)
(defun broker-tool-result-encode (result)
  "Return the bounded textual outcome of RESULT and its portable metadata."
  (let ((frame (list (tool-result-category result) (tool-result-success-p result)
                     (tool-result-denied-p result) (tool-result-error-code result)
                     (tool-result-content result) (tool-result-details result))))
    ;; Include the final envelope and UTF-8 expansion in both size checks.
    (flet ((fits-p ()
             (handler-case (platform--frame-encode (list :ok frame))
               (platform-error ()
                 nil))))
      (unless (fits-p)
        (setf (sixth frame) nil)
        (unless (fits-p)
          (setf frame (list :failure nil nil :result-too-large
                            "The tool result exceeds the Guest reply limit." nil))
          (platform--frame-encode (list :ok frame)))))
    frame))

(-> broker-tool-result-decode (t) tool-result)
(defun broker-tool-result-decode (frame)
  "Validate FRAME and reconstruct its tool outcome without reading any host objects."
  (unless (and (proper-list-p frame) (= (length frame) 6)
               (member (first frame) '(:success :failure :neutral :mechanics))
               (typep (second frame) 'boolean) (typep (third frame) 'boolean)
               (typep (fourth frame) '(option keyword)) (stringp (fifth frame)))
    (error 'broker-protocol-error :operation ':tool))
  (destructuring-bind (category success-p denied-p code content details) frame
    (make-instance 'tool-result :category category :success-p success-p :denied-p denied-p
                                :error-code code :content content :details details)))

(-> broker-guest-tool-p (json-object) boolean)
(defun broker-guest-tool-p (call)
  "Return true for calls that require the broker registry and the original tool context."
  (let ((namespace (json-get call "namespace"))
        (name      (json-get call "name")))
    (or (equal namespace "lisp")
        (and (equal namespace "resource") (member name '("read" "edit") :test #'equal) t)
        (and (equal namespace "shell") (equal name "run")))))

(-> broker-guest-tool-call (json-object function function) tool-result)
(defun broker-guest-tool-call (call send-event receive-frame)
  "Request execution of CALL in the original host context and decode its reply."
  (funcall send-event (list :tool (json-encode call)))
  (broker-tool-result-decode (funcall receive-frame)))

(-> broker-guest-execute-tool (function json-object tool-context) tool-result)
(defun broker-guest-execute-tool (request-function call context)
  "Execute only the expected CALL once in CONTEXT and return the original result."
  (unless (broker-guest-tool-p call)
    (error 'broker-protocol-error :operation ':tool))
  (let* ((expected (list :tool (json-encode call)))
         (result   nil)
         (*broker-guest-event-function*
           (lambda (frame send receive)
             (declare (ignore receive))
             (unless (and (null result) (equal frame expected))
               (error 'broker-protocol-error :operation ':tool))
             (setf result (tool-registry-execute-call (tool-context-registry context) call context))
             (funcall send (broker-tool-result-encode result)))))
    (funcall request-function expected)
    (or result (error 'broker-protocol-error :operation ':tool))))


;;;; -- Guest Lode Tools --

(defclass broker-lode-tool (tool)
  ((application
    :initarg       :application
    :reader        broker-lode-tool-application
    :type          application
    :documentation "The channel application that owns this proxy."))
  (:documentation "A guest tool schema with no host implementation of the lode handler."))

(-> broker-lode-application (tool-context) (option application))
(defun broker-lode-application (context)
  "Return the application that owns the broker of CONTEXT, if any."
  (let ((broker (agent-observer-authority-broker (tool-context-observer context))))
    (when (typep broker 'in-process-authority-broker)
      (authority-broker-application broker))))

(defmethod tool-execute ((tool broker-lode-tool) (context tool-context) (arguments hash-table))
  "Run TOOL in the owning guest and accept only a portable tool result."
  (let* ((application (broker-lode-tool-application tool))
         (registry    (tool-context-registry context))
         (namespace   (tool-namespace tool))
         (name        (tool-name tool))
         (call        (json-object "namespace" namespace "name" name "arguments" (json-encode arguments))))
    (unless (and (eq registry (application-tool-registry application))
                 (eq tool (tool-registry-find registry namespace name))
                 (eq (tool-context-conversation context) (application-conversation application))
                 (application--guest-active-p application))
      (lode-guest-unavailable namespace))
    (application-guest-call
     application
     (lambda (request)
       (let ((*broker-guest-event-function* nil))
         (broker-tool-result-decode (funcall request (list :tool (json-encode call)))))))))
