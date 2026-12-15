(in-package #:autolith)

;;;; -- Semantic Interaction Tests --

(-> interaction-tests--route (string &key (:approves-p boolean)) world-mux-route)
(defun interaction-tests--route (principal &key (approves-p t))
  "Return a test subscription of PRINCIPAL with the given approval role."
  (make-world-mux-route :principal  principal
                        :connection (make-world-mux-connection :capabilities '(:interactions :protected-interactions))
                        :topics     '(:interaction-opened :interaction-updated :interaction-settled)
                        :fields     (list :approves-p approves-p)))

(-> interaction-tests--answer (application list keyword &key (:value t) (:principal string) (:route t)) keyword)
(defun interaction-tests--answer
    (application descriptor action &key (value ':null) (principal "owner") (route *application-client-route*))
  "Return the status or error code for an answer to DESCRIPTOR."
  (handler-case
      (getf (application-interaction-answer application principal
                                            :route          route
                                            :interaction-id (getf descriptor :id)
                                            :revision       (getf descriptor :revision)
                                            :action         action
                                            :value          value)
            :status)
    (application-interaction-error (condition)
      (application-interaction-error-code condition))))

(-> interaction-tests--run (function) null)
(defun interaction-tests--run (function)
  "Call FUNCTION with an application, a topic waiter, and a route setter."
  (with-test-configuration (configuration)
    (let* ((application                (make-instance 'application :configuration configuration))
           (hub                        (application-client-hub application))
           (owner                      (interaction-tests--route "owner"))
           (approver                   (interaction-tests--route "approver"))
           (*application-client-route* owner)
           (available                  (sb-thread:make-semaphore))
           (events                     (make-deque)))
      (setf (client-hub-routes hub) (list owner))
      (test-call-with-function-replacements
       (list (list 'application-interaction-publish-locked
                   (lambda (application topic data
                            &key operation-id audience interaction-kind owner route retain-p protected-p)
                     (declare (ignore application operation-id interaction-kind owner route))
                     (deque-push-back events (list topic data audience retain-p protected-p))
                     (sb-thread:signal-semaphore available)
                     nil)))
       (lambda ()
         (flet ((event (topic)
                  "Return the publication of TOPIC and its delivery metadata."
                  (unless (sb-thread:wait-on-semaphore available :timeout 5)
                    (error "No interaction publication arrived for ~A." topic))
                  (with-lock-held ((client-hub-lock hub))
                    (destructuring-bind (actual data audience retain-p protected-p) (deque-pop-front events)
                      (test-assert (eq actual topic) "the interaction publication is in protocol order")
                      (values data audience retain-p protected-p))))

                (admit (identifiers)
                  "Replace the admitted routes with those for IDENTIFIERS."
                  (with-lock-held ((client-hub-lock hub))
                    (setf (client-hub-routes hub)
                          (loop for identifier in identifiers
                                collect (if (equal identifier "owner") owner approver)))
                    (application-interactions-admission-changed-locked application))))
           (funcall function application #'event #'admit))))))
  nil)

(-> interaction-tests--call-with-debugger (application function) t)
(defun interaction-tests--call-with-debugger (application function)
  "Call FUNCTION under the debugger of APPLICATION. The restart dialog selects the restart."
  (application-lisp-call-with-debugger
   function
   :application      application
   :return-values-p  t
   :restart-selector (lambda (condition restarts)
                       (application-lisp--select-restart application condition restarts))))

(-> interaction-tests--produce (application function function) list)
(defun interaction-tests--produce (application producer client)
  "Return values of PRODUCER after CLIENT answers on a separate thread."
  (let ((result nil)
        (worker nil)
        (route  *application-client-route*))
    (unwind-protect
         (progn
           (setf worker
                 (make-thread
                  (lambda ()
                    (let ((*application-interaction-owner* "owner")
                          (*application-client-route*      route))
                      (setf result (multiple-value-list (funcall producer)))))
                  :name "Semantic interaction producer"))
           (funcall client)
           (join-thread worker)
           result)
      (application-interactions-cancel application)
      (when (and worker (thread-alive-p worker))
        (join-thread worker)))))

(-> test-semantic-interaction-claims () null)
(defun test-semantic-interaction-claims ()
  "Test that only the first valid answer from the owner route claims a revision.
Test that disconnect preserves an accepted durable answer and discards a protected answer."
  (interaction-tests--run
   (lambda (application event admit)
     (let* ((hub    (application-client-hub application))
            (dialog (application-interaction-open
                     application :owner "owner" :kind ':onboarding :title "Example"
                     :actions       '((:id :submit) (:id :cancel) (:id :impossible))
                     :answer-schema '((:action :submit :schema (:type :string :max-length 3))
                                      (:action :cancel :schema (:type :null))
                                      (:action :impossible :schema (:type :string :enum nil)))))
            (opened (funcall event ':interaction-opened)))
       (test-assert (eq ':conflict (interaction-tests--answer application opened ':cancel :principal "other"))
                    "another principal cannot claim this revision")
       (let ((sibling (interaction-tests--route "owner")))
         (with-lock-held ((client-hub-lock hub))
           (push sibling (client-hub-routes hub)))
         (test-assert (eq ':conflict (interaction-tests--answer application opened ':cancel :route sibling))
                      "an eligible sibling route cannot claim this revision"))
       (test-assert (eq ':invalid-arguments (interaction-tests--answer application opened ':submit :value "long"))
                    "invalid answers do not claim the revision")
       (test-assert (eq ':invalid-arguments (interaction-tests--answer application opened ':impossible :value "x"))
                    "an explicit empty enumeration accepts no value")
       (test-assert (eq ':accepted (interaction-tests--answer application opened ':submit :value "yes"))
                    "the first valid answer claims the revision")
       (test-assert (eq ':conflict (interaction-tests--answer application opened ':cancel))
                    "the same revision cannot be answered twice")
       (test-assert (equal (funcall event ':interaction-settled)
                           (list :id (getf opened :id) :revision 1 :status ':accepted))
                    "settlement does not contain the answer")
       (funcall admit nil)
       (test-assert (equal '(:submit "yes" :accepted) (multiple-value-list (application-interaction-await dialog)))
                    "an admitted durable acknowledgement survives disconnect")
       (test-assert (not (application-interaction-revise dialog :title "Later"))
                    "an acknowledged interaction cannot reopen after disconnect")
       (funcall admit '("owner"))
       (let* ((page       (application-interaction-open
                           application :owner "owner" :kind ':page :title "Device sign-in" :protected-p t
                           :content (list :body "Synthetic private device instructions.")
                           :actions '((:id :cancel)) :answer-schema '((:action :cancel :schema (:type :null)))))
              (descriptor (world-frame-decode (world-frame-encode (funcall event ':interaction-opened))))
              (sibling    (interaction-tests--route "owner")))
         (with-lock-held ((client-hub-lock hub))
           (push sibling (client-hub-routes hub)))
         (test-assert (eq ':conflict (interaction-tests--answer application descriptor ':cancel :route sibling))
                      "A sibling route cannot cancel a private device challenge.")
         (test-assert (eq ':accepted (interaction-tests--answer application descriptor ':cancel))
                      "The owner route can cancel a private device challenge after a wire round trip.")
         (funcall event ':interaction-settled)
         (test-assert (eq ':cancelled (application-interaction-close page))
                      "A completed poll cannot override an accepted cancellation."))
       (let ((protected (application-interaction-open
                         application :owner "owner" :kind ':onboarding :title "Protected"
                         :protected-p t :actions '((:id :submit))
                         :answer-schema '((:action :submit
                                           :schema (:type :object :required ("enabled" "none" "items")
                                                    :properties (("enabled" (:type :boolean))
                                                                 ("none" (:type :null))
                                                                 ("items" (:type :array :max-items 2 :items (:type :boolean))))))))))
         (multiple-value-bind (descriptor audience retain-p protected-p) (funcall event ':interaction-opened)
           (test-assert (and (getf descriptor :protected-p) (equal audience '("owner")) (not retain-p) protected-p)
                        "protected descriptors use private nonretained delivery")
           (with-lock-held ((client-hub-lock hub))
            (test-assert (null (application-interactions-snapshot-locked
                                application "owner" :route *application-client-route*))
                         "a protected interaction is absent even from its owner snapshot"))
           (let* ((value   (json-object "enabled" (json-false) "items" (vector t (json-false))))
                  (invalid (json-object "enabled" nil "none" nil "items" #())))
             (setf (gethash "none" value) nil)
             (test-assert (eq ':invalid-arguments
                              (interaction-tests--answer application descriptor ':submit :value invalid))
                          "A collection null cannot satisfy a boolean property.")
             (test-assert (eq ':accepted
                              (interaction-tests--answer application descriptor ':submit
                                                         :value (getf (rest (world-frame-decode
                                                                             (world-frame-encode (list :reply :result value))))
                                                                      :result)))
                          "The owner can answer a protected interaction with native null, false and arrays."))
           (multiple-value-bind (data audience retain-p protected-p) (funcall event ':interaction-settled)
             (test-assert (and (equal data (list :id (getf descriptor :id) :revision 1 :status ':accepted))
                               (equal audience '("owner")) (not retain-p) protected-p)
                          "a protected settlement is private and contains no answer")))
         (funcall admit nil)
         (test-assert (equal '(nil nil :disconnected) (multiple-value-list (application-interaction-await protected)))
                      "disconnect discards a protected answer that the producer has not taken")))))
  nil)

(-> test-semantic-approval-admission () null)
(defun test-semantic-approval-admission ()
  "Test that eligible approvers can see and answer a shared approval.
Test that losing the last approver denies an unanswered approval.
Test that channel deletion is owned by the submitting route if an owner is present."
  (interaction-tests--run
   (lambda (application event admit)
     (flet ((approve (&optional (kind ':command))
              "Ask for an approval of KIND."
              (application-select-approval application :kind kind :title "Approve"
                                           :entry (make-string 8192 :initial-element #\x)
                                           :items '((:name "Allow" :value :allow)))))
       (test-assert
        (equal '(:allow)
               (interaction-tests--produce
                application #'approve
                (lambda ()
                  (let* ((descriptor (funcall event ':interaction-opened))
                         (hub        (application-client-hub application)))
                    (test-assert (string= (make-string 8192 :initial-element #\x)
                                          (getf (getf descriptor :content) :entry))
                                 "Approvers receive the complete request beyond 4096 characters.")
                    (with-lock-held ((client-hub-lock hub))
                      (test-assert (equal (list descriptor) (application-interactions-snapshot-locked
                                                             application "approver" :route (interaction-tests--route "approver")))
                                   "a new eligible approver can see the descriptor before route commit")
                      (test-assert (not (application-interactions-snapshot-locked
                                         application "owner" :route (interaction-tests--route "owner" :approves-p nil)))
                                   "a sibling without approval authority cannot see it"))
                    (funcall admit '("approver"))
                    (test-assert (eq ':conflict (interaction-tests--answer application descriptor ':choose :value "allow"))
                                 "a departed approver cannot settle the revision")
                    (let ((route (with-lock-held ((client-hub-lock hub)) (first (client-hub-routes hub)))))
                      (test-assert (eq ':accepted (interaction-tests--answer application descriptor ':choose
                                                                            :principal "approver" :route route :value "allow"))
                                   "another admitted approver can settle it"))
                    (funcall event ':interaction-settled)
                    (funcall admit nil)))))
        "the producer obtains the native selected value")
       (funcall admit '("owner"))
       (test-assert (equal '(nil)
                           (interaction-tests--produce
                            application #'approve
                            (lambda ()
                              (funcall event ':interaction-opened)
                              (funcall admit nil))))
                    "loss of the last approver denies an unanswered approval")
       (dolist (owner '("owner" nil))
         (funcall admit '("owner"))
         (test-assert
          (equal '(:allow)
                 (interaction-tests--produce
                  application
                  (lambda ()
                    (let ((*application-interaction-owner* owner))
                      (approve ':channel-deletion)))
                  (lambda ()
                    (let* ((descriptor   (funcall event ':interaction-opened))
                           (hub          (application-client-hub application))
                           (second-route (interaction-tests--route "owner")))
                      (with-lock-held ((client-hub-lock hub))
                        (push second-route (client-hub-routes hub)))
                      (test-assert
                       (eq (if owner ':conflict ':accepted)
                           (interaction-tests--answer application descriptor ':choose
                                                      :route second-route :value "allow"))
                       "Only approvals without a submitting owner are accepted from the second route.")
                      (if owner
                          (test-assert
                           (eq ':accepted
                               (interaction-tests--answer application descriptor ':choose :value "allow"))
                           "Approval from the submitting route is accepted."))
                      (funcall event ':interaction-settled)))))
          "The selected native value is returned for channel deletion.")))))
  nil)

(-> test-semantic-picker-revisions () null)
(defun test-semantic-picker-revisions ()
  "Test that complete catalogues use local search and oversized catalogues use revisioned pages.
Test that a current choice returns a native value and preemption returns without a choice."
  (interaction-tests--run
   (lambda (application event admit)
     (declare (ignore admit))
     (let ((items (loop for index below 40 collect (list :name  (format nil "Entry ~D" index)
                                                         :value (format nil "value-~D" index)))))
       (setf (getf (nth 29 items) :description) (make-string 2000 :initial-element #\x))
       (flet ((produce (&optional budget initial-value)
                "Select one entry under the chosen framing budget."
                (let ((*world-frame-octet-limit* (if (eq budget ':octets) 4096 *world-frame-octet-limit*))
                      (*world-frame-value-limit* (if (eq budget ':values) 256 *world-frame-value-limit*)))
                  (application--pick-identifier application :items items :search-p t :initial-value initial-value))))
         (test-assert
          (equal '("value-39" :accepted)
                 (interaction-tests--produce
                  application #'produce
                  (lambda ()
                    (let* ((opened  (world-frame-decode (world-frame-encode (funcall event ':interaction-opened))))
                           (content (getf opened :content))
                           (choices (getf content :choices)))
                      (test-assert (and (= 40 (length choices)) (getf content :search-p)
                                        (null (channel-view-interaction--action-schema opened ':search)))
                                   "The complete catalogue is searchable without a server search action.")
                      (interaction-tests--answer application opened ':choose :value (getf (first (last choices)) :id))))))
          "The complete catalogue returns the native selected value.")
         (funcall event ':interaction-settled)
         (dolist (budget '(:octets :values))
           (test-assert
            (equal '("value-39" :accepted)
                   (interaction-tests--produce
                    application (lambda () (produce budget))
                    (lambda ()
                      (let ((opened (funcall event ':interaction-opened)))
                        (test-assert (< (length (getf (getf opened :content) :choices)) 40)
                                     "An actual framing budget requires a page.")
                        (test-assert (eq ':accepted (interaction-tests--answer application opened ':search :value "39"))
                                     "The search answer is accepted.")
                        (funcall event ':interaction-settled)
                        (let* ((updated (funcall event ':interaction-updated))
                               (choices (getf (getf updated :content) :choices)))
                          (test-assert (and (equal (getf opened :id) (getf updated :id))
                                            (= 2 (getf updated :revision)) (= 1 (length choices)))
                                       "Search opens the filtered page under the same identity.")
                          (test-assert (eq ':conflict (interaction-tests--answer application opened ':cancel))
                                       "A stale revision cannot dismiss the current picker.")
                          (test-assert (eq ':accepted (interaction-tests--answer application updated ':choose
                                                                                :value (getf (first choices) :id)))
                                       "An opaque choice identifies the selected entry."))))))
            "The paged picker returns the native value.")
           (funcall event ':interaction-settled))
         (test-assert
          (equal '("value-29" :accepted)
                 (interaction-tests--produce
                  application (lambda () (produce ':octets "value-30"))
                  (lambda ()
                    (let ((opened (funcall event ':interaction-opened)))
                      (interaction-tests--answer application opened ':previous)
                      (funcall event ':interaction-settled)
                      (let* ((updated (funcall event ':interaction-updated))
                             (choices (getf (getf updated :content) :choices)))
                        (test-assert (equal "Entry 29" (getf (first (last choices)) :label))
                                     "A smaller previous page ends immediately before the current page.")
                        (interaction-tests--answer application updated ':choose :value (getf (first (last choices)) :id)))))))
          "Paging backwards does not skip the adjacent choice.")
         (funcall event ':interaction-settled)
         (test-assert (equal '(nil :preempted)
                             (interaction-tests--produce
                              application #'produce
                              (lambda ()
                                (funcall event ':interaction-opened)
                                (application-interactions-cancel application :owner "owner" :reason ':preempted))))
                      "Preemption wakes the picker without applying a choice.")
         (funcall event ':interaction-settled)))))
  (interaction-tests--run
   (lambda (application event admit)
     (declare (ignore admit))
     (let ((items '((:name "Left" :value "left") (:name "Right" :value "right"))))
       (test-assert
        (equal '("right" :accepted)
               (interaction-tests--produce
                application
                (lambda ()
                  (application--pick-identifier
                   application :items items
                   :remove-function
                   (lambda (item)
                     (if (eq ':remove (application-select-approval
                                       application :title "Remove?" :entry (getf item :name)
                                       :items '((:name "Keep" :value :keep) (:name "Remove" :value :remove))))
                         (setf items (remove item items :test #'equal)))
                     items)))
                (lambda ()
                  (let* ((parent   (funcall event ':interaction-opened))
                         (choices  (getf (getf parent :content) :choices))
                         (target   (getf (first choices) :id))
                         (survivor (getf (second choices) :id)))
                    (interaction-tests--answer application parent ':remove :value target)
                    (funcall event ':interaction-settled)
                    (let* ((approval (funcall event ':interaction-opened))
                           (hub      (application-client-hub application))
                           (snapshot (with-lock-held ((client-hub-lock hub))
                                       (application-interactions-snapshot-locked
                                        application "owner" :route *application-client-route*))))
                      (test-assert (equal snapshot (list approval parent)) "Put the approval above the pending parent.")
                      (test-assert (eq ':conflict (interaction-tests--answer application (second snapshot) ':remove :value target))
                                   "Reject a repeated intermediate answer from a snapshot.")
                      (interaction-tests--answer application approval ':choose :value "remove")
                      (funcall event ':interaction-settled))
                    (let ((updated (funcall event ':interaction-updated)))
                      (test-assert (and (equal (getf parent :id) (getf updated :id))
                                        (equal (mapcar (lambda (choice) (getf choice :id))
                                                       (getf (getf updated :content) :choices))
                                               (list survivor)))
                                   "Revise the parent and preserve the surviving opaque identity.")
                      (interaction-tests--answer application updated ':choose :value survivor))))))
        "Continue browsing after confirmed removal.")
       (funcall event ':interaction-settled))))
  nil)

(-> test-semantic-restart-arguments () null)
(defun test-semantic-restart-arguments ()
  "Test that restart arguments and diagnosis updates respect owner and revision boundaries."
  (interaction-tests--run
   (lambda (application event admit)
     (declare (ignore admit))
     (dolist (cancel-p '(nil t))
       (let ((result
               (interaction-tests--produce
                application
                (lambda ()
                  (let ((owner sb-thread:*current-thread*))
                    (interaction-tests--call-with-debugger
                     application
                     (lambda ()
                       (restart-case (error "Restart argument probe")
                         (use-value (value)
                            (list value (eq owner sb-thread:*current-thread*))))))))
                (lambda ()
                  (let* ((opened (funcall event ':interaction-opened))
                         (choice (find-if (lambda (item) (getf item :argument-schema))
                                          (getf (getf opened :content) :choices))))
                    (test-assert (equal (getf choice :id) (getf (getf opened :content) :default-id))
                                 "Prefer the live restart that expects arguments.")
                    (test-assert (search "Restart argument probe"
                                         (application-spans-text (getf (getf opened :content) :description-spans)))
                                 "Include the condition in the owned debugger descriptor.")
                    (test-assert (eq ':accepted (interaction-tests--answer application opened ':choose
                                                                          :value (getf choice :id)))
                                 "the live restart can be chosen by its public identifier")
                    (funcall event ':interaction-settled)
                    (let ((arguments (funcall event ':interaction-updated)))
                      (test-assert (and (equal (getf arguments :id) (getf opened :id))
                                        (= 2 (getf arguments :revision)))
                                   "the argument form is the next revision of the restart dialog")
                      (test-assert (eq ':accepted (if cancel-p
                                                      (interaction-tests--answer application arguments ':cancel)
                                                      (interaction-tests--answer application arguments ':submit
                                                                                 :value (concatenate 'string (make-string 17000 :initial-element #\Space) "42"))))
                                   "the argument form accepts the selected action")))))))
         (funcall event ':interaction-settled)
         (if cancel-p
             (test-assert (eq ':aborted (second result)) "dismissing arguments aborts the operation")
             (test-assert (and (eq ':ok (second result)) (equal '((42 t)) (first result)))
                          "the chosen restart runs with its argument on the owner thread"))))))
  (interaction-tests--run
   (lambda (application event admit)
     (declare (ignore admit))
     (let ((sessions nil)
           (started  (sb-thread:make-semaphore)))
       (test-call-with-function-replacements
        (list (list 'application-debugger-start-diagnosis
                    (lambda (session configuration &key changed-function)
                      (declare (ignore configuration))
                      (setf (application-debugger-diagnosis-state session) ':running
                            (application-debugger-changed-function session) changed-function)
                      (push session sessions)
                      (sb-thread:signal-semaphore started)
                      session)))
        (lambda ()
          (interaction-tests--produce
           application
           (lambda ()
             (interaction-tests--call-with-debugger application (lambda () (error "Diagnosis probe"))))
           (lambda ()
             (let* ((opened       (funcall event ':interaction-opened))
                    (old-callback nil))
               (interaction-tests--answer application opened ':diagnose)
               (funcall event ':interaction-settled)
               (funcall event ':interaction-updated)
               (sb-thread:wait-on-semaphore started)
               (let* ((session  (first sessions))
                      (proposal (make-instance 'recovery :kind ':return-values :report "Return a value"
                                                        :return-source "17")))
                 (setf old-callback (application-debugger-changed-function session))
                 (validate-recovery (application-debugger-portable-snapshot session) proposal)
                 (with-lock-held ((application-debugger-lock session))
                   (push proposal (application-debugger-proposals session)))
                 (application-debugger--changed session)
                 (let ((progress (funcall event ':interaction-updated)))
                   (test-assert (find "Autolith recoveries" (getf (getf progress :content) :choices)
                                      :test #'equal :key (lambda (item) (getf item :group)))
                                "Offer validated recoveries before diagnosis completes.")
                   (interaction-tests--answer application progress ':cancel-diagnosis)))
               (funcall event ':interaction-settled)
               (let ((ordinary (funcall event ':interaction-updated)))
                 (interaction-tests--answer application ordinary ':diagnose))
               (funcall event ':interaction-settled)
               (let ((running (funcall event ':interaction-updated)))
                 (sb-thread:wait-on-semaphore started)
                 (test-assert (and (not (eq (first sessions) (second sessions)))
                                   (not (find "Autolith recoveries" (getf (getf running :content) :choices)
                                              :test #'equal :key (lambda (item) (getf item :group)))))
                              "Start again with a fresh diagnosis and no old recoveries.")
                 (funcall old-callback)
                 (let ((session (first sessions)))
                   (with-lock-held ((application-debugger-lock session))
                     (setf (application-debugger-diagnosis-state session) ':complete
                           (application-debugger-explanation session) "Completed diagnosis"))
                   (application-debugger--changed session))
                 (let ((complete (funcall event ':interaction-updated)))
                   (test-assert (= (1+ (getf running :revision)) (getf complete :revision))
                                "An old callback cannot revise the next diagnosis.")
                   (test-assert (eq ':conflict (interaction-tests--answer application running ':cancel-diagnosis))
                                "Reject answers to an older progress revision.")
                   (interaction-tests--answer application complete ':back)))
               (funcall event ':interaction-settled)
               (let* ((ordinary (funcall event ':interaction-updated))
                      (abort    (find-if (lambda (item)
                                           (search "abort-user-operation" (application-client-choice-description item)))
                                         (getf (getf ordinary :content) :choices))))
                 (interaction-tests--answer application ordinary ':choose :value (getf abort :id)))
               (funcall event ':interaction-settled))))
          (test-assert (eq ':closed (getf (funcall event ':interaction-settled) :status))
                       "Close a chosen restart after the intermediate settlement."))))))
  nil)
