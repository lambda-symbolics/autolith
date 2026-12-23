(in-package #:autolith)

;;;; -- Client Evaluation Tests --

(-> client-evaluation-tests--failure (function) (values (option keyword) (option string)))
(defun client-evaluation-tests--failure (function)
  "Call FUNCTION and return the code and message of the CLIENT-EVALUATION-ERROR it signals, or NIL."
  (handler-case (progn (funcall function) (values nil nil))
    (client-evaluation-error (condition)
      (values (tool-error-code condition) (autolith-error-message condition)))))

(-> test-client-evaluation-request () null)
(defun test-client-evaluation-request ()
  "Test a client turns an evaluation request into its answer, for forms that run and forms that fail."
  (dolist (case '((("(+ 1 2)") t "3")
                  (("(defparameter *client-evaluation-probe* 41)"
                    "(1+ *client-evaluation-probe*)")
                   t "42")
                  (("(error \"boom\")") nil "boom")
                  (("(+ 1 2)" "(error \"second\")") nil "Form 2 of 2 failed")))
    (destructuring-bind (forms succeeded-p fragment) case
      (let ((answer (client-evaluate-request (list :evaluation :id "e1" :forms forms))))
        (test-assert (and (equal (getf answer :evaluation) "e1")
                          (eq (getf answer :succeeded-p) succeeded-p)
                          (search fragment (getf answer :text)))
                     (format nil "~S answers ~:[a failure~;its result~] naming ~S"
                             forms succeeded-p fragment)))))
  (let* ((answers   nil)
         (evaluator (make-instance 'client-evaluator
                                   :delivery (lambda (packet)
                                               (push packet answers)))))
    (client-evaluator-start evaluator '(:evaluation :id "e2" :forms ("(* 6 7)")))
    (test-assert (task-tests--wait-until (lambda () (null *client-evaluator-active*)) 10)
                 "an evaluator finishes a request on a thread of its own")
    (test-assert (and (typep answers '(cons list null))
                      (client-evaluation-reply-p (first answers))
                      (search "42" (getf (rest (first answers)) :text)))
                 "the finished answer is delivered once, as the packet the channel accepts"))
  (let* ((answers   nil)
         (evaluator (make-instance 'client-evaluator
                                   :delivery (lambda (packet)
                                               (push packet answers))))
         (evaluated 0))
    (test-call-with-function-replacements
     (list (list 'self-evaluate-sources
                 (lambda (&rest arguments) (declare (ignore arguments)) (incf evaluated) "unexpected")))
     (lambda ()
       (dolist (request '((:other :id "e" :forms ("(+ 1 2)"))
                          (:evaluation :forms ("(+ 1 2)"))
                          (:evaluation :id "" :forms ("(+ 1 2)"))
                          (:evaluation :id 3 :forms ("(+ 1 2)"))
                          (:evaluation :id "e" :id "other" :forms ("(+ 1 2)"))
                          (:evaluation :id "e" :forms 3)
                          (:evaluation :id "e" :forms ("(+ 1 2)" . "tail"))
                          (:evaluation :id "e" :forms ("(+ 1 2)") :restart 3)
                          (:evaluation :id "e" :forms ("(+ 1 2)") :restart-value nil)
                          (:evaluation :id "e" :forms)
                          (:evaluation . 3)))
         (test-assert (and (not (client-evaluation-request-p request))
                           (eq (client-evaluation-tests--failure
                                (lambda () (client-evaluate-request request))) ':invalid-request))
                      "Malformed or unidentified evaluation envelopes are refused before reading their forms.")
         (client-evaluator-start evaluator request))
       (test-assert (and (zerop evaluated) (null answers))
                    "An evaluator neither evaluates nor answers malformed envelopes."))))
  (client-evaluation-tests--consecutive-requests)
  (client-evaluation-tests--abandon-handoff)
  (client-evaluation-tests--lifecycle)
  nil)

(-> client-evaluation-tests--consecutive-requests () null)
(defun client-evaluation-tests--consecutive-requests ()
  "Submit the next request after the first reply is visible but before its writer returns."
  (let* ((published (sb-thread:make-semaphore))
         (release   (sb-thread:make-semaphore))
         (finished  (sb-thread:make-semaphore))
         (reply     nil)
         (owner     (make-instance 'client-evaluator
                                   :delivery (lambda (packet)
                                               (cond
                                                 ((equal (getf (rest packet) :evaluation) "first")
                                                  (sb-thread:signal-semaphore published)
                                                  (sb-thread:wait-on-semaphore release :timeout 10))
                                                 ((equal (getf (rest packet) :evaluation) "second")
                                                  (setf reply (rest packet))
                                                  (sb-thread:signal-semaphore finished)))))))
    (unwind-protect
         (progn
           (client-evaluator-start owner '(:evaluation :id "first" :forms ("(+ 1 2)")))
           (test-assert (sb-thread:wait-on-semaphore published :timeout 5)
                        "The first answer is visible to the caller.")
           (client-evaluator-start owner '(:evaluation :id "second" :forms ("(error \"boom\")")))
           (client-evaluator-cancel owner "first")
           (test-assert (eq (client-evaluator-start owner '(:evaluation :id "third" :forms ("42"))) ':busy)
                        "A stalled writer admits at most one successor.")
           (sb-thread:signal-semaphore release)
           (test-assert (and (sb-thread:wait-on-semaphore finished :timeout 5)
                             (not (getf reply :succeeded-p)) (search "boom" (getf reply :text)))
                        (format nil "The consecutive request must run its own forms; received ~S." reply)))
      (sb-thread:signal-semaphore release)
      (client-evaluator-close owner)
      (test-assert (task-tests--wait-until (lambda () (null *client-evaluator-active*)) 5)
                   "The final request releases shared capacity.")))
  nil)

(-> client-evaluation-tests--abandon-handoff () null)
(defun client-evaluation-tests--abandon-handoff ()
  "Closing or cancelling a successor before its writer returns discards it without running Lisp."
  (dolist (action '(:close :cancel))
    (let* ((gate      (sb-thread:make-semaphore))
           (published (sb-thread:make-semaphore))
           (calls     0)
           (owner     (make-instance 'client-evaluator
                                     :delivery (lambda (packet)
                                                 (declare (ignore packet))
                                                 (sb-thread:signal-semaphore published)
                                                 (sb-thread:wait-on-semaphore gate :timeout 10)))))
      (test-call-with-function-replacements
       (list (list 'self-evaluate-sources
                   (lambda (&rest arguments) (declare (ignore arguments)) (incf calls) "answer")))
       (lambda ()
         (unwind-protect
              (progn
                (client-evaluator-start owner '(:evaluation :id "one" :forms ("1")))
                (test-assert (sb-thread:wait-on-semaphore published :timeout 5) "First answer published.")
                (test-assert (eq (client-evaluator-start owner '(:evaluation :id "two" :forms ("2"))) ':accepted)
                             "The same writer accepts a follow-up.")
                (ecase action
                  (:close
                   (client-evaluator-close owner))
                  (:cancel
                   (client-evaluator-cancel owner "two"))))
           (sb-thread:signal-semaphore gate)
           (test-assert (task-tests--wait-until (lambda () (null *client-evaluator-active*)) 5)
                        "The abandoned handoff releases capacity when the writer returns.")
           (client-evaluator-close owner))
         (test-assert (= calls 1) "Abandoned queued forms were never evaluated.")))))
  nil)

(-> test-client-evaluation-native-route () null)
(defun test-client-evaluation-native-route ()
  "Test that only the originating route can answer an evaluation.
Test that cancellation releases the waiter and that evaluation events are not retained for replay."
  (with-test-configuration (configuration)
    (let* ((application (make-instance 'application :configuration configuration))
           (hub         (application-client-hub application))
           (connection  (make-world-mux-connection :capabilities '(:evaluation)))
           (route       (make-world-mux-route :connection connection :principal "editor"
                                              :fields '(:evaluates-p t) :topics '(:evaluation :evaluation-cancelled)))
           (other       (make-world-mux-route :connection connection :principal "editor"
                                              :fields '(:evaluates-p t) :topics '(:evaluation :evaluation-cancelled)))
           (published   (sb-thread:make-semaphore))
           (events      nil))
      (setf (client-hub-routes hub) (list other route))
      (test-call-with-function-replacements
       (list
             (list 'world-mux-route-publish
                   (lambda (candidate topic &key cursor data operation-id)
                     (declare (ignore cursor operation-id))
                     (push (list candidate topic data) events)
                     (when (eq topic ':evaluation)
                       (sb-thread:signal-semaphore published))
                     t)))
       (lambda ()
         (dolist (action '(:answer :cancelled :client-left))
           (let* ((finished (sb-thread:make-semaphore))
                  (result   nil)
                  (waiter   (make-thread
                             (lambda ()
                               (unwind-protect
                                   (let ((*application-client-route*      route)
                                         (*application-interaction-owner* "editor"))
                                     (setf result
                                           (handler-case (application-evaluate-on-client application '("(+ 1 2)"))
                                             (client-evaluation-error (condition)
                                               (tool-error-code condition)))))
                                 (sb-thread:signal-semaphore finished)))
                             :name "Native client evaluation test"))
                  (ready-p  nil))
             (unwind-protect
                  (progn
                    (setf ready-p (sb-thread:wait-on-semaphore published :timeout 5))
                    (test-assert ready-p "An evaluator receives the pending request.")
                    (when ready-p
                     (destructuring-bind (recipient topic data) (first events)
                       (let ((identifier (getf data :id)))
                         (test-assert (and (eq recipient route) (eq topic ':evaluation)
                                           (equal (getf data :forms) '("(+ 1 2)")))
                                      "Only the initiating route receives the requested forms.")
                         (ecase action
                           (:answer
                            (test-assert (not (application-answer-evaluation
                                               application identifier :route other :succeeded-p t :text "forged"))
                                         "A sibling route cannot answer an evaluation.")
                            (test-assert (not (application-answer-evaluation
                                               application identifier :route route :text "invalid"))
                                         "The owner must explicitly report success or failure.")
                            (test-assert (application-answer-evaluation
                                          application identifier :route route :succeeded-p t :text "3")
                                         "The owner can answer once.")
                            (test-assert (not (application-answer-evaluation
                                               application identifier :route route :succeeded-p t :text "duplicate"))
                                         "A second answer cannot replace the first."))
                           (:cancelled
                            (application-client-cancel-evaluations application)
                            (test-assert (equal (first events)
                                                (list route :evaluation-cancelled (list :id identifier)))
                                         "Cancellation notifies only the evaluator of this request."))
                           (:client-left
                            (client-hub--route-cleanup application route ':disconnected)))
                         (test-assert (sb-thread:wait-on-semaphore finished :timeout 5)
                                      "An answer or lifecycle transition releases the waiter.")
                         (test-assert (equal result (if (eq action ':answer) "3" action))
                                      "The caller receives the matching result or cancellation reason.")))))
               (unless ready-p
                 (client-hub--route-cleanup application route ':disconnected))
               (application-client-cancel-evaluations application)
               (join-thread waiter))))))
      (test-assert (null (client-hub-evaluations hub)) "Completed requests release their pending state.")
      (test-assert (zerop (deque-count (client-hub-journal hub)))
                   "Evaluation source, answers and cancellation events are absent from replay.")))
  nil)

(-> test-self-eval-client-target () null)
(defun test-self-eval-client-target ()
  "Test self.eval sends its forms to the client only when asked, and journals only the active image's."
  (with-test-configuration (configuration)
    (let* ((asked    nil)
           (registry (make-default-tool-registry))
           (observer (callback-agent-observer-create
                      :client-evaluation-callback
                      (lambda (sources &key restart-name restart-value-source)
                        (push (list sources restart-name restart-value-source) asked)
                        "Values:
from the client")))
           (context  (make-instance 'tool-context
                                    :configuration configuration
                                    :worker        nil
                                    :conversation  (conversation-create configuration
                                                                        :identifier "client-eval")
                                    :observer      observer)))
      (labels ((run (run-context &rest arguments)
                 "Execute self.eval with ARGUMENTS through the registry in RUN-CONTEXT."
                 (tool-registry-execute-call
                  registry
                  (json-object "namespace" "self"
                               "name" "eval"
                               "arguments" (json-encode (apply #'json-object arguments)))
                  run-context))

               (journaled ()
                 "Return how many records the mutation journal holds."
                 (length (test-mutation-journal-records configuration))))
        (let ((before (journaled))
              (result (run context "forms" (vector "(+ 1 2)") "target" "client"
                                   "restart" "CONTINUE")))
          (test-assert (and (tool-result-success-p result)
                            (search "from the client" (tool-result-content result)))
                       "target client returns what the client answered")
          (test-assert (equal asked '((("(+ 1 2)") "CONTINUE" nil)))
                       "the client receives the forms and the chosen restart")
          (test-assert (= (journaled) before)
                       "a client evaluation leaves the mutation journal alone"))
        (dolist (arguments (list (list "forms" (vector "(+ 1 2)"))
                                 (list "forms" (vector "(+ 1 2)") "target" "server")))
          (let ((before (journaled))
                (result (apply #'run context arguments)))
            (test-assert (and (tool-result-success-p result)
                              (search "3" (tool-result-content result))
                              (= (length asked) 1)
                              (> (journaled) before))
                         (format nil "~S evaluates in the active image and journals it"
                                 (rest (rest arguments))))))
        (test-assert (not (tool-result-success-p
                           (run context "forms" (vector "(+ 1 2)") "target" "browser")))
                     "an unknown target is refused")
        (let ((result (run (make-instance 'tool-context
                                          :configuration configuration
                                          :worker        nil
                                          :conversation  (tool-context-conversation context))
                           "forms" (vector "(+ 1 2)") "target" "client")))
          (test-assert (and (not (tool-result-success-p result))
                            (search "No attached client evaluates Lisp"
                                    (tool-result-content result)))
                       "without a presenting observer there is no client to ask")))))
  nil)

(-> client-evaluation-tests--abandoned-owner () list)
(defun client-evaluation-tests--abandoned-owner ()
  "Start gated work and return a weak reference to its abandoned owner."
  (let ((owner (make-instance 'client-evaluator))
        (other (make-instance 'client-evaluator)))
    (client-evaluator-start owner '(:evaluation :id "abandoned" :forms ("(values)")))
    (client-evaluator-cancel other "abandoned")
    (test-assert (eq owner (client-evaluator-work-owner *client-evaluator-active*))
                 "Cancellation from another evaluator cannot abandon this owner.")
    (client-evaluator-close owner)
    (list (#+sbcl sb-ext:make-weak-pointer #+miser miser-ext:make-weak-pointer owner))))

(-> client-evaluation-tests--lifecycle () null)
(defun client-evaluation-tests--lifecycle ()
  "Check global admission, abandoned-owner collection, busy replies and eventual slot release."
  (let ((gate    (sb-thread:make-semaphore))
        (started (sb-thread:make-semaphore))
        (calls   0))
    (test-call-with-function-replacements
     (list (list 'self-evaluate-sources
                 (lambda (&rest arguments)
                   (declare (ignore arguments))
                   (incf calls)
                   (sb-thread:signal-semaphore started)
                   (sb-thread:wait-on-semaphore gate :timeout 10)
                   (make-string (* 2 *self-evaluation-character-limit*) :initial-element #\x))))
     (lambda ()
       (unwind-protect
            (let* ((weak         nil)
                   (control      (make-instance 'client-evaluator))
                   (control-weak (#+sbcl sb-ext:make-weak-pointer
                                  #+miser miser-ext:make-weak-pointer control))
                   (replies      nil)
                   (other        (make-instance 'client-evaluator
                                                :delivery (lambda (packet)
                                                            (push packet replies))))
                   (broken       (make-instance 'client-evaluator
                                                :delivery (lambda (packet)
                                                            (declare (ignore packet))
                                                            (error "The transport is gone.")))))
              (join-thread
               (make-thread (lambda ()
                              (setf weak (client-evaluation-tests--abandoned-owner))
                              nil)
                            :name "evaluation owner producer"))
              (test-assert (sb-thread:wait-on-semaphore started :timeout 5)
                           "The original image worker is running after its owner closes.")
              (test-assert (and *client-evaluator-active*
                                (null (client-evaluator-work-owner *client-evaluator-active*)))
                           "Abandoned work holds capacity without a delivery owner.")
              (#+sbcl sb-ext:gc #+miser miser-ext:gc :full t)
              (test-assert (eq control (#+sbcl sb-ext:weak-pointer-value
                                        #+miser miser-ext:weak-pointer-value control-weak))
                           "The positive control deliberately retains its owner across collection.")
              (test-assert (every (lambda (pointer)
                                    (null (#+sbcl sb-ext:weak-pointer-value
                                           #+miser miser-ext:weak-pointer-value pointer)))
                                  weak)
                           "A blocked worker does not retain its previous owner.")
              (dotimes (index 3)
                (test-assert
                 (eq (client-evaluator-start
                      other (list :evaluation :id (format nil "busy-~D" index) :forms '("(values)")))
                     ':busy)
                 "New requests are refused as busy instead of starting more workers."))
              (test-assert (and (= calls 1)
                                (= 3 (length replies))
                                (every (lambda (packet)
                                         (and (client-evaluation-reply-p packet)
                                              (null (getf (rest packet) :succeeded-p))))
                                       replies)
                                (not (client-evaluator-closed-p other)))
                           "Each refused request is answered as busy through its owner's delivery.")
              (client-evaluator-start broken '(:evaluation :id "broken" :forms ("(values)")))
              (test-assert (client-evaluator-closed-p broken)
                           "A delivery that fails closes its owner."))
         (sb-thread:signal-semaphore gate)
         (test-assert (task-tests--wait-until (lambda () (null *client-evaluator-active*)) 5)
                      "Only actual worker exit releases shared capacity.")))))
  nil)
