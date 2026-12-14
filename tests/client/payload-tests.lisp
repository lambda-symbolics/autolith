(in-package #:autolith)

;;;; -- Captured Payload Tests --

(-> client-payload-tests--route (world-mux-connection string) world-mux-route)
(defun client-payload-tests--route (connection identifier)
  "Register an in-memory route on CONNECTION."
  (let ((route (make-world-mux-route :connection connection :identifier identifier :channel-id "channel"
                                    :principal "owner" :request-id 1 :ready-p t)))
    (setf (gethash identifier (world-mux-connection-routes connection)) route)
    route))

(-> test-client-payload-lifecycle () null)
(defun test-client-payload-lifecycle ()
  "Test that captured values are immutable, route-bound, bounded and released on terminal paths."
  (let* ((*world-mux-payload-capture-budget* (make-world-mux-payload-budget :limit 1))
         (connection                         (make-world-mux-connection :physical-ready-p t :capabilities '(:payload-hydration)
                                                                        :hello '(:capabilities (:payload-hydration))))
         (route                              (client-payload-tests--route connection "1"))
         (other                              (client-payload-tests--route connection "2"))
         (text                               (make-string 70000 :initial-element #\λ))
         (components                         (list :interactions (list (list :id "dialog" :content text))
                                                   :streams      (list (json-object "data" (vector nil (json-false) "\"\\水")))))
         (reference                          (world-mux-payload-capture route components)))
    (unwind-protect
         (progn
           (setf (char text 0) #\x)
           (test-assert (test-caught-error 'world-mux-request-error
                                           (lambda () (world-mux-payload-capture other '(:interactions nil))))
                        "The aggregate capture budget applies across routes.")
           (test-assert (test-caught-error 'world-mux-request-error
                                           (lambda () (world-mux-payload-read other (list :payload-id (getf reference :payload-id)
                                                                                        :offset       0))))
                        "A reference is unavailable on another route.")
           (test-assert (test-caught-error 'world-frame-error
                                           (lambda () (world-mux-payload-hydrate
                                                       connection (list :payload-reference reference) :route other)))
                        "References from another request are rejected before fetching data.")
           (test-call-with-function-replacements
            (list (list 'world-mux-call
                        (lambda (candidate method &key channel-id fields route wait-for-recovery-p connection-id)
                          (declare (ignore candidate method channel-id route wait-for-recovery-p connection-id))
                          (world-mux-payload-read (gethash (getf fields :subscription-id)
                                                          (world-mux-connection-routes connection))
                                                  fields))))
            (lambda ()
              (let* ((result (world-mux-payload-hydrate connection (list :payload-reference reference) :route route))
                     (copied (getf (first (getf result :interactions)) :content)))
                (test-assert (and (= 70000 (length copied)) (char= #\λ (char copied 0)))
                             "Mutating the producer input does not change the captured value."))))
           (test-assert (and (null (world-mux-route-payload route))
                             (zerop (world-mux-payload-budget-used *world-mux-payload-capture-budget*)))
                        "Completion releases the capture and permit.")
           (dolist (terminal '(:offset :release :close :encode))
             (setf reference (world-mux-payload-capture route '(:interactions ("content"))))
             (case terminal
               (:offset
                (test-assert (test-caught-error 'world-mux-request-error
                                                (lambda () (world-mux-payload-read route (list :payload-id (getf reference :payload-id)
                                                                                             :offset       1))))
                             "Out-of-order offsets terminate the transfer."))
               (:release
                (world-mux-payload-read route (list :payload-id (getf reference :payload-id) :offset 0 :release-p t)))
               (:close
                (with-lock-held ((world-mux-connection-lock connection))
                  (world-mux--finish-route-locked route ':closed))
                (setf (world-mux-route-close-reason route) nil))
               (:encode
                (let ((*world-mux-payload-octet-limit* 4))
                  (test-assert (test-caught-error 'world-frame-error
                                                  (lambda () (world-mux-payload-read route (list :payload-id (getf reference :payload-id)
                                                                                               :offset       0))))
                               "Encoding failure terminates the transfer."))))
             (test-assert (and (null (world-mux-route-payload route))
                               (zerop (world-mux-payload-budget-used *world-mux-payload-capture-budget*)))
                          "Terminal paths release the capture and permit.")))
      (world-mux-payload-discard route)
      (world-mux-payload-discard other)))
  nil)

(-> client-payload-tests--subscribe
    (world-mux-connection &key (:identifier integer) (:fields list) (:components list)) null)
(defun client-payload-tests--subscribe (connection &key identifier fields components)
  "Commit a real mux cut with captured COMPONENTS for a duplex transport test."
  (let* ((name    (getf fields :subscription-id))
         (channel (getf fields :channel-id))
         (route   (make-world-mux-route :connection connection :identifier name :channel-id channel
                                       :request-id identifier :principal "owner" :topics (getf fields :topics)))
         (large-p (equal channel "large")))
    (with-lock-held ((world-mux-connection-lock connection))
      (setf (gethash name (world-mux-connection-routes connection)) route))
    (world-mux-route-commit
     route (append (list :status ':fresh :epoch "epoch" :cursor 0 :record-sequence 0 :judgments nil
                         :snapshot (list :state (list :interactions nil) :history '(:records nil)))
                   (when large-p (list :payload-reference (world-mux-payload-capture route components)))))
    nil))

(-> test-client-payload-duplex () null)
(defun test-client-payload-duplex ()
  "Test that hydration uses duplex requests and that another route progresses during a paused query."
  (with-test-configuration (configuration)
    (let* ((listener   (world-server--open-listener 0))
           (port       (nth-value 1 (sb-bsd-sockets:socket-name listener)))
           (host       (make-instance 'world-server :configuration configuration))
           (server     (world-mux-server-create host :identity '(:server-id "payload-world")))
           (connection nil)
           (accepted   nil)
           (acceptor   nil)
           (subscriber nil)
           (result     nil)
           (failure    nil)
           (paused     (sb-thread:make-semaphore))
           (release    (sb-thread:make-semaphore))
           (progress   (sb-thread:make-semaphore))
           (done       (sb-thread:make-semaphore))
           (paused-p   nil)
           (components (list :streams      (list (list :id "stream" :data (make-string 150000 :initial-element #\λ)))
                             :interactions (list (list :id "dialog" :revision 1 :content "complete"))))
           (dispatch   (symbol-function 'world-mux--dispatch-server)))
      (unwind-protect
           (test-call-with-function-replacements
            (list (list 'world-mux--dispatch-server
                        (lambda (candidate method &key identifier fields handle)
                          (case method
                            (:subscribe
                             (client-payload-tests--subscribe candidate :identifier identifier :fields fields :components components)
                             (values nil nil t nil))
                            (:payload-read
                             (unless paused-p
                               (setf paused-p t)
                               (sb-thread:signal-semaphore paused)
                               (sb-thread:wait-on-semaphore release))
                             (values (world-mux-payload-read
                                      (world-mux--server-route candidate fields) fields)
                                     nil nil nil))
                            (:state
                             (let* ((route     (world-mux--server-route candidate fields))
                                    (reference (world-mux-payload-capture route (list :interactions (getf components :interactions)))))
                               (values (list :interactions nil :payload-reference reference) nil nil nil)))
                            (otherwise
                             (funcall dispatch candidate method :identifier identifier :fields fields :handle handle))))))
            (lambda ()
              (setf acceptor (make-thread
                              (lambda () (setf accepted (world-mux-accept server (sb-bsd-sockets:socket-accept listener))))
                              :name "Payload duplex acceptor")
                    connection (world-mux-connect (list :port port :server-id "payload-world")))
              (setf subscriber
                    (make-thread
                     (lambda ()
                       (unwind-protect
                            (handler-case
                                (setf result (multiple-value-list
                                              (world-mux-subscribe connection :channel-id "large" :topics '(:transcript))))
                              (error (condition) (setf failure condition)))
                         (sb-thread:signal-semaphore done)))
                     :name "Payload duplex subscriber"))
              (test-assert (sb-thread:wait-on-semaphore paused :timeout 10) "The first hydration query reaches the server worker.")
              (let* ((small        (world-mux-subscribe connection :channel-id "small" :topics '(:transcript)
                                                       :event-function (lambda (event)
                                                                         (declare (ignore event))
                                                                         (sb-thread:signal-semaphore progress))))
                     (server-route (gethash (world-mux-route-identifier small) (world-mux-connection-routes accepted))))
                (world-mux-route-publish server-route ':transcript :cursor 1 :data '(:op :insert :records nil))
                (test-assert (sb-thread:wait-on-semaphore progress :timeout 10)
                             "Delivery to another route completes while the hydration query worker is paused."))
              (sb-thread:signal-semaphore release)
              (test-assert (sb-thread:wait-on-semaphore done :timeout 10) "The hydrated subscription completes over the socket.")
              (when failure (error failure))
              (let* ((route        (first result))
                     (cut          (second result))
                     (snapshot     (getf cut :snapshot))
                     (server-route (gethash (world-mux-route-identifier route) (world-mux-connection-routes accepted))))
                (test-assert (and (equalp (getf components :streams) (getf snapshot :streams))
                                  (equal (getf components :interactions) (getf (getf snapshot :state) :interactions))
                                  (null (world-mux-route-payload server-route)))
                             "Both native components are complete before readiness and the capture is released.")
                (test-assert (equal (getf components :interactions)
                                    (getf (world-mux-call connection ':state :channel-id "large" :route route) :interactions))
                             "Explicit state requests use the same hydrated read path."))))
        (sb-thread:signal-semaphore release)
        (when connection (world-mux-close connection))
        (when subscriber (sb-thread:join-thread subscriber :default nil))
        (when acceptor (sb-thread:join-thread acceptor :default nil))
        (when accepted (world-mux-await-closed accepted))
        (sb-bsd-sockets:socket-close listener))))
  nil)
