(in-package #:autolith)

;;;; -- Shared Subscription Boundaries --

(defclass client-subscription-test-client (channel-subscription)
  ((call-function :initform nil :accessor client-subscription-test-call-function
                  :documentation "Optional controlled request implementation.")
   (present-function :initform nil :accessor client-subscription-test-present-function
                     :documentation "Optional synchronous presentation barrier.")
   (events :initform nil :accessor client-subscription-test-events
           :documentation "Events presented in reverse delivery order."))
  (:documentation "A frontend with controllable request and presentation boundaries."))

(defmethod channel-subscription-present-event ((client client-subscription-test-client) event)
  "Complete presentation before recording the delivered event."
  (let ((function (client-subscription-test-present-function client)))
    (when function (funcall function event)))
  (push event (client-subscription-test-events client))
  nil)

(-> client-subscription-tests--start (function) (values t t cons))
(defun client-subscription-tests--start (function)
  "Start FUNCTION and return its thread, completion semaphore and tagged outcome cell."
  (let* ((done    (sb-thread:make-semaphore))
         (outcome (list nil nil))
         (thread
           (make-thread
            (lambda ()
              (unwind-protect
                   (handler-case (setf (first outcome) ':ok
                                       (second outcome) (funcall function))
                     (error (condition)
                       (setf (first outcome) ':error
                             (second outcome) condition)))
                (sb-thread:signal-semaphore done)))
            :name "Subscription boundary caller")))
    (values thread done outcome)))

(-> client-subscription-tests--finished (string) list)
(defun client-subscription-tests--finished (operation)
  "Return a settlement for OPERATION on a channel that still has work."
  (list :event :topic ':work-finished :operation-id operation
        :data (list :outcome ':done :idle-p nil)))

(-> client-subscription-tests--call (function) null)
(defun client-subscription-tests--call (function)
  "Call FUNCTION with a frontend whose operation IDs are known to the test."
  (let* ((client (make-instance 'client-subscription-test-client
                                :connection nil :identifier "channel" :topics '(:state :work-finished))))
    (test-call-with-function-replacements
     (list (list 'world-mux-begin-call
                 (lambda (connection method &key channel-id route fields wait-for-recovery-p)
                   (declare (ignore connection channel-id route fields wait-for-recovery-p))
                   (make-world-mux-ticket :identifier 1 :method method :operation-id "client:1")))
           (list 'world-mux-await-call
                 (lambda (connection ticket)
                   (declare (ignore connection))
                   (funcall (client-subscription-test-call-function client)
                            (world-mux-ticket-method ticket)
                            (list :operation-id (world-mux-ticket-operation-id ticket))))))
     (lambda ()
       (unwind-protect (funcall function client)
         (channel-subscription-close client)))))
  nil)

(-> test-client-subscription-exact-completion () null)
(defun test-client-subscription-exact-completion ()
  "Test that only the matching operation settles the caller after presentation."
  (client-subscription-tests--call
   (lambda (client)
     (let ((submitted (sb-thread:make-semaphore))
           (entered   (sb-thread:make-semaphore))
           (release   (sb-thread:make-semaphore))
           (delivery  nil))
       (setf (client-subscription-test-call-function client)
             (lambda (method fields)
               (test-assert (and (eq method ':submit) (equal (getf fields :operation-id) "client:1"))
                            "the queued submission has the identity expected by the waiter")
               (sb-thread:signal-semaphore submitted)
               '(:status :admitted))
             (client-subscription-test-present-function client)
             (lambda (event)
               (when (equal (getf (rest event) :operation-id) "client:1")
                 (sb-thread:signal-semaphore entered)
                 (sb-thread:wait-on-semaphore release))))
       (multiple-value-bind (thread done outcome)
           (client-subscription-tests--start (lambda () (channel-subscription-await-submission client "one")))
         (unwind-protect
              (progn
                (test-assert (sb-thread:wait-on-semaphore submitted :timeout 3) "the request is admitted")
                (channel-subscription-event client '(:event :topic :state :data (:state :idle)))
                (channel-subscription-event client (client-subscription-tests--finished "other:1"))
                (setf delivery (make-thread (lambda ()
                                              (channel-subscription-event client
                                                                          (client-subscription-tests--finished "client:1")))))
                (test-assert (sb-thread:wait-on-semaphore entered :timeout 3) "the matching completion reaches presentation")
                (test-assert (not (sb-thread:wait-on-semaphore done :timeout 0.05))
                             "other events and unfinished presentation do not settle the request")
                (sb-thread:signal-semaphore release)
                (test-assert (sb-thread:wait-on-semaphore done :timeout 3) "the matching delivery settles the request")
                (test-assert (and (equal outcome '(:ok (:outcome :done :idle-p nil)))
                                  (= 3 (length (client-subscription-test-events client))))
                             "the operation reports its own outcome even while the channel has work"))
           (sb-thread:signal-semaphore release)
           (channel-subscription-close client)
           (when delivery (join-thread delivery))
           (join-thread thread)))))))

(-> test-client-subscription-early-completion () null)
(defun test-client-subscription-early-completion ()
  "Test that a settlement may arrive before the submission reply."
  (client-subscription-tests--call
   (lambda (client)
     (setf (client-subscription-test-call-function client)
           (lambda (method fields)
             (declare (ignore method))
             (channel-subscription-event client (client-subscription-tests--finished (getf fields :operation-id)))
             '(:status :admitted)))
     (multiple-value-bind (thread done outcome)
         (client-subscription-tests--start (lambda () (channel-subscription-await-submission client "early")))
       (unwind-protect
            (progn
              (test-assert (sb-thread:wait-on-semaphore done :timeout 3) "the early settlement releases the caller")
              (test-assert (equal outcome '(:ok (:outcome :done :idle-p nil))) "the caller receives the early outcome"))
         (channel-subscription-close client)
         (join-thread thread))))))

(-> test-client-subscription-closure-wakes-waiter () null)
(defun test-client-subscription-closure-wakes-waiter ()
  "Test that detach, connection loss, and cursor reset release an unsettled waiter."
  (dolist (kind '(:detach :loss :reset-required))
    (client-subscription-tests--call
     (lambda (client)
       (let ((submitted (sb-thread:make-semaphore)))
         (setf (client-subscription-test-call-function client)
               (lambda (method fields)
                 (declare (ignore method fields))
                 (sb-thread:signal-semaphore submitted)
                 '(:status :admitted)))
         (multiple-value-bind (thread done outcome)
             (client-subscription-tests--start (lambda () (channel-subscription-await-submission client "pending")))
           (unwind-protect
                (progn
                  (test-assert (sb-thread:wait-on-semaphore submitted :timeout 3) "a submission awaits settlement")
                  (ecase kind
                    (:detach
                     (channel-subscription-close client))
                    (:loss
                     (channel-subscription--close client :wire-p t :reason ':lost))
                    (:reset-required
                     (channel-subscription--prepare client '(:status :reset-required) nil)))
                  (test-assert (sb-thread:wait-on-semaphore done :timeout 3) "the unknown outcome releases the caller")
                  (test-assert (and (eq (first outcome) ':error)
                                    (typep (second outcome) 'channel-subscription-unavailable))
                               "the caller learns that the outcome is unavailable"))
             (channel-subscription-close client)
             (join-thread thread)))))))
  nil)
