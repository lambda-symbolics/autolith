(in-package #:autolith)

;;;; -- Broker Control Connection --

(defvar *broker-guest-event-function* nil
  "The current handler for guest events. It receives the frame and the send and receive functions.")

(defclass remote-authority-broker (authority-broker)
  ((socket
    :initarg       :socket
    :accessor      remote-authority-broker-socket
    :type          (option integer)
    :documentation "The owned control descriptor or NIL after disconnect.")
   (lock
    :initform      (make-lock "Broker control exchange")
    :reader        remote-authority-broker-lock
    :documentation "The lock that pairs each request with exactly one response."))
  (:documentation "A client of one channel-bound authority server."))

(define-condition broker-protocol-error (autolith-error)
  ((operation
    :initarg       :operation
    :reader        broker-protocol-error-operation
    :documentation "The failed control operation."))
  (:documentation "The broker connection is closed or a control message is invalid.")
  (:report (lambda (condition stream)
             (format stream "Invalid or closed broker connection during ~S."
                     (broker-protocol-error-operation condition)))))

(-> broker--close-descriptors (list) null)
(defun broker--close-descriptors (descriptors)
  "Release each owned descriptor once, even if a previous close failed."
  (broker-process--close-pipes nil descriptors))

(-> remote-authority-broker--disconnect (remote-authority-broker) null)
(defun remote-authority-broker--disconnect (broker)
  "Close BROKER while the caller owns the exchange lock."
  (when-let ((socket (remote-authority-broker-socket broker)))
    (setf (remote-authority-broker-socket broker) nil)
    (platform-close-fd *platform* socket))
  nil)

(-> remote-authority-broker-close (remote-authority-broker) null)
(defun remote-authority-broker-close (broker)
  "Disconnect BROKER and relinquish its supervised processes."
  (with-lock-held ((remote-authority-broker-lock broker))
    (remote-authority-broker--disconnect broker)))

(-> remote-authority-broker--call (remote-authority-broker keyword &rest t) (values t list))
(defun remote-authority-broker--call (broker operation &rest arguments)
  "Return the response value and any owned pipe descriptors for OPERATION."
  (with-lock-held ((remote-authority-broker-lock broker))
    (let ((socket     (remote-authority-broker-socket broker))
          (complete-p nil)
          (response   nil)
          (pipes      nil))
      (unless socket
        (error 'broker-protocol-error :operation operation))
      ;; An interrupted exchange cannot safely reuse the next reply.
      (unwind-protect
           (progn
           (handler-case
               (progn
                 (platform-send-frame *platform* socket (cons operation arguments))
                 (multiple-value-setq (response pipes) (platform-receive-frame *platform* socket)))
             ((or platform-error stream-error) ()
               (error 'broker-protocol-error :operation operation)))
             (when (and (proper-list-p response) (= (length response) 3)
                        (eq (first response) ':error) (eq (second response) ':refused)
                        (stringp (third response)) (null pipes))
               (setf complete-p t)
               (error 'tool-authority-denied :tool-name "broker"
                                             :message (format nil "The broker refused ~S." operation)))
             (unless (and (proper-list-p response) (= (length response) 2) (eq (first response) ':ok)
                          (if (eq operation ':spawn)
                              (and (non-empty-string-p (second response)) (= (length pipes) 3))
                              (null pipes)))
               (error 'broker-protocol-error :operation operation))
             (setf complete-p t)
             (values (second response) pipes))
        (unless complete-p
          (unwind-protect (broker--close-descriptors pipes)
            (remote-authority-broker--disconnect broker)))))))

(defmethod authority-broker-request ((broker remote-authority-broker) channel grant)
  (values (remote-authority-broker--call broker ':request channel grant)))

(defmethod authority-broker-grants ((broker remote-authority-broker) channel &key consume-once-p)
  (values (remote-authority-broker--call broker ':grants channel consume-once-p)))

(defmethod authority-broker-clear-grants ((broker remote-authority-broker) channel)
  (values (remote-authority-broker--call broker ':clear-grants channel)))

(defmethod authority-broker-permission-mode ((broker remote-authority-broker) channel)
  (values (remote-authority-broker--call broker ':mode channel)))

(defmethod authority-broker-sandbox-backend ((broker remote-authority-broker))
  (values (remote-authority-broker--call broker ':backend)))

(defmethod authority-broker-spawn-command ((broker remote-authority-broker) channel program arguments)
  (remote-authority-broker--call broker ':spawn channel program arguments))

(defmethod authority-broker-wait-process ((broker remote-authority-broker) handle &key no-hang-p)
  ;; Never block the control socket on a child. The caller can cancel from
  ;; another thread and the server can detect disconnects during a wait.
  (loop for status = (remote-authority-broker--call broker ':wait handle)
        when (or status no-hang-p) return status
        do (sleep 0.02)))

(defmethod authority-broker-cancel-process ((broker remote-authority-broker) handle)
  (values (remote-authority-broker--call broker ':cancel handle)))


;;;; -- Channel Server --

(-> broker--dispatch (&key (:broker in-process-authority-broker) (:channel string)
                           (:handles hash-table) (:turns hash-table) (:request list))
    (values t &optional list))
(defun broker--dispatch (&key broker channel handles turns request)
  "Dispatch REQUEST for CHANNEL. Return the result and any guest pipe ends."
  (let ((operation (first request))
        (argument  (second request)))
    (flet ((require-request (arity &optional (valid-p t))
             (unless (and (= (length request) arity) valid-p)
               (error 'broker-protocol-error :operation operation))))
      (when (and (member operation '(:request :grants :clear-grants :mode :spawn)) (not (equal argument channel)))
        (error 'broker-protocol-error :operation operation))
      (case operation
        ((:provider-start :provider-next :provider-cancel)
         (unless (equal argument channel)
           (error 'broker-protocol-error :operation operation))
         (authority-broker-permission-mode broker channel)
         (values (broker-provider-dispatch :broker broker :channel channel :turns turns :request request)))
        (:backend
         (require-request 1)
         (authority-broker-sandbox-backend broker))
        (:mode
         (require-request 2)
         (authority-broker-permission-mode broker channel))
        (:request
         (require-request 3 (sandbox-grant-p (third request)))
         (authority-broker-request broker channel (third request)))
        (:clear-grants
         (require-request 2)
         (authority-broker-permission-mode broker channel)
         (authority-broker-clear-grants broker channel))
        (:grants
         (require-request 3 (typep (third request) 'boolean))
         (authority-broker-permission-mode broker channel)
         (authority-broker-grants broker channel :consume-once-p (third request)))
        (:spawn
         (require-request 4 (and (non-empty-string-p (third request))
                                 (proper-list-p (fourth request)) (every #'stringp (fourth request))))
         (multiple-value-bind (handle pipes)
             (authority-broker-spawn-command broker channel (third request) (fourth request))
           (setf (gethash handle handles) t)
           (values handle pipes)))
        ((:wait :cancel)
         (require-request 2 (and (stringp argument) (gethash argument handles)))
         (let ((status (if (eq operation ':wait)
                           (authority-broker-wait-process broker argument :no-hang-p t)
                           (authority-broker-cancel-process broker argument))))
           (when status
             (remhash argument handles))
           status))
        (otherwise
         (error 'broker-protocol-error :operation ':unknown))))))

(-> authority-broker-serve
    (in-process-authority-broker string integer &key (:permission-turn-function (option function))) null)
(defun authority-broker-serve (broker channel socket &key permission-turn-function)
  "Serve CHANNEL until disconnect. Obtain the current Host turn separately for each request."
  (let ((handles (make-hash-table :test #'equal))
        (turns   (make-hash-table :test #'equal)))
    (unwind-protect
         (handler-case
             (loop
               (multiple-value-bind (request incoming) (platform-receive-frame *platform* socket)
                 (when incoming
                   (broker--close-descriptors incoming)
                   (error 'broker-protocol-error :operation ':unexpected-descriptors))
                 (unless (and (consp request) (proper-list-p request))
                   (error 'broker-protocol-error :operation ':request))
                 ;; Never serialize host conditions or include transport errors
                 ;; in the handler for ordinary request failures.
                 (multiple-value-bind (reply pipes)
                     (handler-case
                         (multiple-value-bind (result descriptors)
                           (let ((*application-permission-turn* (when permission-turn-function
                                                                  (funcall permission-turn-function))))
                             (broker--dispatch :broker broker :channel channel :handles handles
                                               :turns turns :request request))
                           (values (list :ok result) descriptors))
                       (error ()
                        (values '(:error :refused "The broker refused the operation.") nil)))
                   (unwind-protect
                        (platform-send-frame *platform* socket reply pipes)
                     (broker--close-descriptors pipes)))))
           (end-of-file ()
             nil))
      (unwind-protect
           (unwind-protect (platform-close-fd *platform* socket)
             (broker-provider-close turns))
        (let ((failure nil))
          (loop for handle being the hash-keys of handles
                do (handler-case (authority-broker-cancel-process broker handle)
                     (error (condition)
                       (setf failure condition))))
          (when failure
            (error failure))))))
  nil)
