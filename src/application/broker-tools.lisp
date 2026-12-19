(in-package #:autolith)

;;;; -- Guest Tool Calls --

(-> broker-tool-result-encode (tool-result) list)
(defun broker-tool-result-encode (result)
  "Return the bounded textual outcome of RESULT and its portable metadata."
  (let ((frame (list (tool-result-category result) (tool-result-success-p result)
                     (tool-result-denied-p result) (tool-result-error-code result)
                     (tool-result-content result) (tool-result-details result))))
    ;; Some tools also return live objects in their optional details.
    (handler-case (platform--frame-encode (list :ok frame))
      (platform-error ()
        (setf (sixth frame) nil)))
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
