(in-package #:autolith)

;;;; -- Guest Replies --

(define-condition broker-operation-error (autolith-error)
  ((code
    :initarg       :code
    :reader        broker-operation-error-code
    :type          keyword
    :documentation "The failure code from a complete Guest reply."))
  (:documentation "A Guest operation failed after a synchronized exchange.")
  (:report (lambda (condition stream)
             (format stream "Guest operation failed (~A): ~A"
                     (broker-operation-error-code condition) (autolith-error-message condition)))))

(-> broker-operation-reply (function) (simple-array (unsigned-byte 8) (*)))
(defun broker-operation-reply (function)
  "Encode one terminal reply before writing any bytes. Propagate transport faults."
  (let ((reply (handler-case (list :ok (funcall function))
                 (broker-protocol-error (condition)
                   (error condition))
                 (tool-authority-denied ()
                   '(:error :denied "The Guest operation was denied."))
                 (error ()
                   '(:error :operation-failed "The Guest could not complete this operation.")))))
    (handler-case (platform--frame-encode reply)
      (platform-error ()
        (platform--frame-encode '(:error :invalid-result "The Guest result cannot fit in a control frame."))))))

(-> broker-guest--write-frame (stream (simple-array (unsigned-byte 8) (*))) null)
(defun broker-guest--write-frame (stream bytes)
  "Write the length of the encoded frame followed by BYTES to STREAM."
  (loop for shift downfrom 24 to 0 by 8 do (write-byte (ldb (byte 8 shift) (length bytes)) stream))
  (write-sequence bytes stream)
  (finish-output stream))

(-> broker-guest--send (stream t) null)
(defun broker-guest--send (stream object)
  "Write a bounded control object to the Guest request or reply pipe."
  (broker-guest--write-frame stream (platform--frame-encode object)))

(-> broker-guest--receive (stream) t)
(defun broker-guest--receive (stream)
  "Read one bounded message from STREAM without evaluating reader forms."
  (let ((size 0))
    (loop repeat 4 do (setf size (+ (ash size 8) (read-byte stream))))
    (unless (<= 1 size *platform-frame-byte-limit*)
      (error 'broker-protocol-error :operation ':guest))
    (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
      (unless (= size (read-sequence bytes stream))
        (error 'broker-protocol-error :operation ':guest))
      (platform--frame-decode bytes))))

(-> broker-guest--reply (keyword function function) t)
(defun broker-guest--reply (operation send receive)
  "Dispatch events and read exactly one terminal reply for OPERATION."
  (loop for reply = (funcall receive)
        for size = (and (proper-list-p reply) (length reply))
        do (cond
             ((and (eql size 2) (eq (first reply) ':ok))
              (return (second reply)))
             ((and (eql size 3) (eq (first reply) ':error)
                   (keywordp (second reply)) (stringp (third reply)))
              (error 'broker-operation-error :code (second reply) :message (third reply)))
             ((and (eql size 2) (eq (first reply) ':event) *broker-guest-event-function*)
              (funcall *broker-guest-event-function* (second reply) send receive))
             (t
              (error 'broker-protocol-error :operation operation)))))

(-> broker-guest--request (t list) t)
(defun broker-guest--request (process request)
  "Exchange one REQUEST with PROCESS and return the Guest result."
  (flet ((send (frame)
           (broker-guest--send (uiop:process-info-input process) frame))

         (receive ()
           (broker-guest--receive (uiop:process-info-output process))))
    (send request)
    (broker-guest--reply (first request) #'send #'receive)))
