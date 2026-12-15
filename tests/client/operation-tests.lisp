(in-package #:autolith)

;;;; -- Native Application Methods --

(-> client-operation-tests--error-code (function) (option keyword))
(defun client-operation-tests--error-code (function)
  "Return the public error code from FUNCTION, or NIL on success."
  (handler-case (progn (funcall function) nil)
    (world-mux-request-error (condition)
      (world-mux-request-error-code condition))))

(-> client-operation-tests--native-queues () null)
(defun client-operation-tests--native-queues ()
  "Test that native results and presentations match on both queues."
  (with-test-configuration (configuration)
    (dolist (lane '(:idle :boundary :promoted))
      (dolist (mode '(:nil :false :vector :unencodable :invalid :failed :cancelled))
        (let* ((application                            (make-instance 'application :configuration configuration))
               (controller                             (make-instance 'application-input-controller
                                                                      :application application :main-thread (current-thread)))
               (route                                  (make-world-mux-route :principal "native-owner" :connection (make-world-mux-connection)))
               (hub                                    (application-client-hub application))
               (events                                 nil)
               (presentations                          nil)
               (calls                                  0)
               (escaped-p                              nil)
               (publish                                (symbol-function 'application-clients-publish))
               (*application-client-route*             route)
               (*application-interaction-owner*        "native-owner")
               (*application-interaction-operation-id* "native-operation"))
          (setf (application-input-controller application) controller
                (client-hub-routes hub) (list route)
                (application-input-controller-active-p controller) (not (eq lane ':idle)))
          (test-call-with-function-replacements
           (list (list 'application-input-controller--publish-counts (constantly nil))
                 (list 'application-client--persist-queue-locked (constantly t))
                 (list 'application-world-before-turn (constantly nil))
                 (list 'application-present
                       (lambda (candidate spans)
                         (declare (ignore candidate))
                         (push spans presentations)))
                 (list 'application-clients-publish
                       (lambda (candidate event &rest arguments)
                         (push event events)
                         (apply publish candidate event arguments)))
                 (list 'application-command-execute
                       (lambda (command candidate invocation)
                         (declare (ignore command))
                         (incf calls)
                         (test-assert (and (eq invocation *application-command-presentation-invocation*)
                                           (not *application-command-presentation-pending-p*)
                                           (equal "native-owner" *application-interaction-owner*)
                                           (eq route *application-client-route*)
                                           (equal "native-operation" *application-interaction-operation-id*))
                                      "The submission owner and presentation invocation are bound on both paths.")
                         (application-present candidate (list (terminal-span ':plain "native result")))
                         (case mode
                           (:invalid
                            (error 'application-command-invalid-choice :message "Synthetic invalid choice."))
                           (:failed
                            (error 'configuration-error :message "Synthetic operation failure."))
                           (otherwise
                            (values ':continue
                                    (case mode
                                      (:false
                                       (json-false))
                                      (:vector
                                       #("value"))
                                      (:unencodable
                                       #(:unavailable)))))))))
           (lambda ()
             (let* ((reply      (application-client-dispatch application ':invoke
                                                             '(:operation "permissions" :arguments (:ask))
                                                             :admit-function
                                                             (lambda (operation invocation &key queue-p)
                                                               (application-client-invoke-work application operation invocation :queue-p queue-p))))
                    (identifier (getf reply :submission-id))
                    (queue      (if (eq lane ':idle)
                                    (application-input-controller-work-items controller)
                                    (application-input-controller-pending-apply-items controller)))
                    (work       (deque-ref queue 0)))
               (test-assert (equal identifier (getf (application-input-controller--work-submission work) :id))
                            "The admitted submission identity is available on both paths.")
               (test-assert (application-client--queued-submission controller identifier)
                            "Native queued work can be found for cancellation.")
               (setf presentations nil)
               (let ((*application-client-route*             nil)
                     (*application-interaction-owner*        "other-owner")
                     (*application-interaction-operation-id* "other-operation"))
                 (handler-case
                     (cond
                       ((eq mode ':cancelled)
                        (application-client--cancel-submission application controller identifier))
                       ((eq lane ':boundary)
                        (application-input-controller--apply-pending-commands controller))
                       (t
                        (deque-pop-front queue)
                        (application-input-controller--run-work controller work)))
                   (configuration-error ()
                     (setf escaped-p t))))
               (let* ((finished (remove-if-not (lambda (event) (eq (first event) ':work-finished)) events))
                      (data     (rest (first finished)))
                      (outcome  (case mode
                                  ((:invalid :failed)
                                   ':failed)
                                  (:cancelled
                                   ':cancelled)
                                  (otherwise
                                   ':done)))
                      (expected (case mode
                                  (:false
                                   ':false)
                                  (:vector
                                   #("value"))
                                  (:unencodable
                                   '(:error (:message "The operation result cannot be sent.")))
                                  (:invalid
                                   '(:error (:code :invalid-arguments :message "Invalid command arguments.")))
                                  (:failed
                                   '(:error (:message "The operation failed."))))))
                 (test-assert (and (= 1 (length finished)) (eq outcome (getf data :outcome))
                                   (eq ':client-operation (getf data :kind))
                                   (equalp expected (getf data :result))
                                   (eq (not (eq mode ':cancelled)) (not (null (member :result data))))
                                   (eq escaped-p (eq mode ':failed))
                                   (= calls (if (eq mode ':cancelled) 0 1))
                                   (= (length presentations) calls)
                                   (every (lambda (spans) (equalp spans (list (terminal-span ':plain "native result"))))
                                          presentations)
                                   (not (gethash identifier (client-hub-submissions hub))))
                            (format nil "The result, presentation and settlement are correct for ~A ~A." lane mode))))))))))
  nil)

(-> client-operation-tests--with-queued-input (function) t)
(defun client-operation-tests--with-queued-input (function)
  "Call FUNCTION with an application and controller containing three owned inputs."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration))
           (application  (make-instance 'application :configuration configuration :conversation conversation :ui nil))
           (controller   (make-instance 'application-input-controller
                                        :application application :main-thread (current-thread)))
           (hub          (application-client-hub application))
           (*application-client-route*
             (make-world-mux-route :channel-id "queue-channel"
                                   :connection (make-world-mux-connection :scope "queue-owner"))))
      (setf (application-input-controller application) controller
            (application-input-controller-live-vault-sync-p controller) t
            (application-input-controller-steering-promotion-prefix-count controller) 1)
      (dolist (identifier '("target" "competitor" "survivor"))
        (deque-push-back
         (application-input-controller-work-items controller)
         (list ':message (user-message-input-create :text      identifier
                                                   :submission (list :id identifier :client "queue-owner" :source ':prompt))))
        (setf (gethash identifier (client-hub-submissions hub))
              (list :scope "queue-owner" :operation-id identifier :source ':prompt :visible-p t)))
      (application-input-controller--publish-counts controller)
      (funcall function application controller))))

(-> client-operation-tests--with-pending-publication (function &key (:count (integer 1)) (:characters (integer 1))) t)
(defun client-operation-tests--with-pending-publication (function &key (count 12) (characters 8192))
  "Call FUNCTION with COUNT owned queued inputs, one foreign input and a detached publication."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration))
           (application  (make-instance 'application :configuration configuration :conversation conversation :ui nil))
           (controller   (make-instance 'application-input-controller :application application :main-thread (current-thread)))
           (hub          (application-client-hub application))
           (connection   (make-world-mux-connection :server (world-mux-server-create nil :identity nil)
                                                     :physical-ready-p t :principal "pending-owner" :scope "pending-scope"))
           (route        (make-world-mux-route :connection connection :identifier "pending-route" :request-id 1
                                               :channel-id (conversation-identifier conversation) :principal "pending-owner"
                                               :topics '(:state :transcript :pending-input))))
      (setf (application-input-controller application) controller
            (gethash "pending-route" (world-mux-connection-routes connection)) route)
      (dotimes (index 4)
        (conversation-append-user-message conversation (format nil "History ~D" index)))
      (loop for index from 0 to count
            for identifier = (format nil "pending-~D" index)
            do (deque-push-back
                (application-input-controller-work-items controller)
                (list ':message (user-message-input-create :text      (make-string characters :initial-element #\λ)
                                                          :submission (list :id     identifier
                                                                            :client (if (= index count) "foreign-owner" "pending-owner")
                                                                            :source ':prompt))))
               (setf (gethash identifier (client-hub-submissions hub))
                     (list :scope (if (= index count) "foreign-scope" "pending-scope") :visible-p t)))
      (application-client-note-pending-input controller 1 (application-client--pending-locked controller))
      (funcall function application controller route))))

(-> test-client-pending-publication () null)
(defun test-client-pending-publication ()
  "Test that publication reads preserve text and reject unauthorized or stale requests."
  (client-operation-tests--with-pending-publication
   (lambda (application controller route)
     (let* ((hub                        (application-client-hub application))
            (publication                (fourth (client-hub-pending-input-publication hub)))
            (*application-client-route* route)
            (fields                     (list :publication publication :offset 0 :limit 2)))
       (push route (client-hub-routes hub))
       (let* ((page (getf (rest (world-frame-decode
                                 (world-frame-encode (list :reply :id 1 :result
                                                            (application-client-pending-page application fields))))) :result))
              (next (application-client-pending-page application (list :publication publication :offset (getf page :next-offset)))))
         (test-assert (and (equal (mapcar (lambda (entry) (getf entry :submission-id)) (getf page :entries))
                                  '("pending-0" "pending-1"))
                           (equal (mapcar (lambda (entry) (getf entry :submission-id)) (getf next :entries)) '("pending-2"))
                           (= 3 (getf page :total)) (null (getf next :next-offset)))
                      "Metadata pages contain only owned entries in FIFO order.")
         (let ((text (application-client-pending-page
                      application (list :publication publication :input-id "pending-0" :offset 17 :limit 19))))
           (test-assert (and (string= (getf text :text) (make-string 19 :initial-element #\λ))
                            (= 17 (getf text :offset)) (= 36 (getf text :end)) (= 10000 (getf text :characters)))
                        "Text ranges preserve exact characters and offsets.")))
       (test-assert (= 10000 (length (getf (application-client-pending-page
                                            application (list :publication publication :input-id "pending-0" :limit 20000)) :text)))
                    "A caller may request a text range larger than the default page.")
       (let* ((*world-frame-octet-limit* 1024)
              (page                      (application-client-pending-page
                                          application (list :publication publication :input-id "pending-0" :limit 20000))))
         (test-assert (and (< 0 (length (getf page :text)) 10000)
                           (= (getf page :end) (getf page :next-offset))
                           (string= (getf page :text) (make-string (getf page :end) :initial-element #\λ)))
                      "A large requested range is reduced to an exact frame-bounded prefix with continuation."))
       (test-assert (eq ':not-found
                        (client-operation-tests--error-code
                         (lambda () (application-client-pending-page
                                     application (list :publication publication :input-id "pending-3")))))
                    "A foreign identity is unavailable even with the current token.")
       (setf (getf (world-mux-route-fields route) :watches-p) t)
       (test-assert (eq ':permission-denied (client-operation-tests--error-code
                                             (lambda () (application-client-pending-page application fields))))
                    "A watch subscription cannot read private pending entries.")
       (setf (getf (world-mux-route-fields route) :watches-p) nil
             (application-input-controller-published-pending-generation controller) 2)
       (test-assert (and (eq ':conflict (client-operation-tests--error-code
                                         (lambda () (application-client-pending-page application fields))))
                         (eq ':conflict (client-operation-tests--error-code
                                         (lambda () (application-client-recall application '(:input-id "pending-0") nil))))
                         (= 4 (deque-count (application-input-controller-work-items controller))))
                    "Publication lag is retryable before a read or a recall changes the queue.")
       (application-client-note-pending-input controller 2 (application-client--pending-locked controller))
       (test-assert (eq ':conflict (client-operation-tests--error-code
                                    (lambda () (application-client-pending-page application fields))))
                    "A token from an earlier accepted publication is stale.")
       (setf (application-input-controller application)
             (make-instance 'application-input-controller :application application :main-thread (current-thread)))
       (test-assert (eq ':conflict (client-operation-tests--error-code
                                    (lambda () (application-client-pending-page application fields))))
                    "Replacing the controller invalidates its publication.")))
   :count 3 :characters 10000)
  nil)

(-> test-client-pending-pressure () null)
(defun test-client-pending-pressure ()
  "Test that compact pending data fits after byte or metadata pressure."
  (dolist (metadata-p '(nil t))
    (dolist (status '(:fresh :reset-required :resumed))
      (client-operation-tests--with-pending-publication
       (lambda (application controller route)
         (let* ((*world-frame-octet-limit*  (if metadata-p 1048576 32768))
                (*world-frame-value-limit*  (if metadata-p 2048 262144))
                (hub                        (application-client-hub application))
                (connection                 (world-mux-route-connection route))
                (target                     (make-instance 'world-channel-target :application application
                                                                                :incarnation  "pending-test"
                                                                                :lock         (make-lock "pending admission")
                                                                                :admit-p      (constantly t)))
                (*application-client-route* route)
                (count                      (if metadata-p 800 12)))
           (test-assert (application-client-subscribe
                         application :route route :epoch (case status
                                                          (:reset-required
                                                           "old-epoch")
                                                          (:resumed
                                                           (client-hub-epoch hub)))
                                     :cursor (when (eq status ':resumed) 0))
                        "Compact pending data fits in the subscription reply.")
           (let* ((packet  (world-frame-decode (world-mux-item-payload
                                                (first (world-mux-queue-head (world-mux-connection-output connection))))))
                  (cut     (getf (rest packet) :result))
                  (pending (getf (if (eq status ':resumed) (getf cut :state) (getf (getf cut :snapshot) :state)) :pending-input)))
             (test-assert (and (eq status (getf cut :status)) (= (1+ count) (getf pending :queued))
                               (= count (getf (getf pending :entry-counts) :queued))
                               (= 3 (length (getf pending :entries))) (getf pending :entries-more-p)
                               (stringp (getf pending :publication))
                               (every (lambda (entry) (and (<= (length (getf entry :preview)) 128)
                                                          (eq metadata-p (getf entry :preview-complete-p))))
                                      (getf pending :entries)))
                          "Compact cuts keep public counts, owned totals and the first three short previews.")
             (unless (eq status ':resumed)
               (test-assert (getf (getf (getf cut :snapshot) :history) :records)
                            "History is selected again after compact pending state fits.")))
           (let ((state (world-mux-dispatch-channel target route ':state :request-id 9)))
             (test-assert (stringp (getf (getf state :pending-input) :publication))
                          "Explicit state uses the accepted publication after pressure."))
           (setf (world-mux-route-ready-p route) t)
           (application-client-note-pending-input controller 2 (application-client--pending-locked controller))
           (let* ((item  (first (last (world-mux-queue-head (world-mux-connection-output connection)))))
                  (event (rest (world-frame-decode (world-mux-item-payload item)))))
             (test-assert (and (eq ':pending-input (getf event :topic))
                               (stringp (getf (getf event :data) :publication))
                               (null (world-mux-route-close-reason route)))
                          "The live pending replacement is compacted before route retirement."))))
       :count (if metadata-p 800 12) :characters (if metadata-p 1 8192))))
  nil)

(-> test-client-queue-removal-publication () null)
(defun test-client-queue-removal-publication ()
  "Test that recall and cancellation persist once and publish the committed generation.
Test that active submission identities are private to their writable scope."
  (client-operation-tests--with-queued-input
   (lambda (application controller)
     (setf (application-input-controller-active-work controller)
           (deque-pop-front (application-input-controller-work-items controller)))
     (dolist (case '(("queue-owner" nil "target") ("other-owner" nil nil) ("queue-owner" t nil) (nil nil nil)))
       (destructuring-bind (scope watches-p expected) case
         (let* ((route   (when scope
                           (make-world-mux-route :connection (make-world-mux-connection :scope scope)
                                                 :fields     (list :watches-p watches-p))))
                (pending (application-client-pending-input application :recall-route route)))
           (test-assert (equal (getf pending :active-submission-id) expected)
                        "The active submission identity is available to the writable owner scope.")
           (test-assert (equal (loop for key in '(:queued :steering :applying) collect (getf pending key)) '(2 0 0))
                        "The queue counts are identical for all scopes.")
           (test-assert (equal (mapcar (lambda (entry) (getf entry :preview)) (getf pending :entries))
                               (when expected '("competitor" "survivor")))
                        "Owned editable previews are in FIFO order."))))
     (remhash "target" (client-hub-submissions (application-client-hub application)))
     (test-assert (null (getf (application-client-pending-input application :recall-route *application-client-route*)
                              :active-submission-id))
                  "Registered ownership is required even if the active work contains the submission identity.")))
  (dolist (operation '(:recall :cancel))
    (dolist (scenario '(nil :snapshot :vault :competing))
      (client-operation-tests--with-queued-input
       (lambda (application controller)
         (let* ((configuration (application-configuration application))
                (conversation  (application-conversation application))
                (pathname      (configuration-pending-inputs-path configuration (conversation-pathname conversation)))
                (writer        (symbol-function 'snapshot-write))
                (sync          (symbol-function 'application-recovery-input-vault--sync-pending-locked))
                (note          (symbol-function 'application-client-note-pending-input))
                (settle        (symbol-function 'application-client--settle-submission))
                (generation    (application-input-controller-publication-generation controller))
                (failure-p     (not (null (member scenario '(:snapshot :vault)))))
                (writes        0)
                (syncs         0)
                (notes         0)
                (fail-p        scenario)
                (failed-p      nil)
                (receipt       nil))
           (test-call-with-function-replacements
            (list
             (list 'snapshot-write
                   (lambda (target form &rest arguments)
                     (when (equal target pathname)
                       (incf writes)
                       (when (eq fail-p ':snapshot)
                         (setf fail-p nil)
                         (error 'configuration-error :message "Injected queue snapshot failure.")))
                     (apply writer target form arguments)))
             (list 'application-recovery-input-vault--sync-pending-locked
                   (lambda (&rest arguments)
                     (incf syncs)
                     (when (eq fail-p ':vault)
                       (setf fail-p nil)
                       (error 'configuration-error :message "Injected queue vault failure."))
                     (apply sync arguments)))
             (list 'application-client--settle-submission
                   (lambda (target identifier outcome &rest arguments)
                     (apply settle target identifier outcome arguments)
                     (when (and (eq scenario ':competing) (equal identifier "target"))
                       (setf receipt
                             (with-lock-held ((application-input-controller-publication-lock controller))
                               (with-lock-held ((application-input-controller-lock controller))
                                 (multiple-value-list
                                  (application-client--commit-queue-removal
                                   controller (application-client--queued-submission controller "competitor"))))))
                       (funcall settle target "competitor" ':cancelled))))
             (list 'application-client-note-pending-input
                   (lambda (&rest arguments)
                     (incf notes)
                     (let* ((lock      (application-input-controller-lock controller))
                            (available (sb-thread:grab-mutex lock :waitp nil)))
                       (unwind-protect
                            (test-assert available "The controller lock is released before publishing counts.")
                         (when available
                           (sb-thread:release-mutex lock))))
                     (apply note arguments))))
            (lambda ()
              (handler-case
                  (ecase operation
                    (:recall
                     (test-assert
                      (eq ':recalled (getf (application-client-recall application '(:input-id "target") nil) :status))
                      "The queued input is returned to the draft."))
                    (:cancel
                     (test-assert
                      (eq ':cancelled (application-client--cancel-submission application controller "target"))
                      "The queued input is cancelled.")))
                (configuration-error ()
                  (setf failed-p t)))
              (when receipt
                (test-assert (= notes 0) "The old notification is rejected after a competing commit.")
                (application-input-controller--publish-counts
                 controller :generation (first receipt) :notification (second receipt)))))
           (test-assert (eq failure-p failed-p) "Only the injected persistence failure escapes.")
           (test-assert (and (= writes (if scenario 2 1))
                             (= syncs (if (member scenario '(:vault :competing)) 2 1))
                             (= notes (if failure-p 0 1))
                             (= (application-input-controller-publication-generation controller)
                                (+ generation (if scenario 2 1))))
                        "Each committed removal or rollback persists once.")
           (test-assert (and (= (application-input-controller-steering-promotion-prefix-count controller)
                               (if failure-p 1 0))
                             (eq failure-p
                                 (not (null (gethash "target" (client-hub-submissions
                                                               (application-client-hub application)))))))
                        "The promotion prefix and settlement agree with the committed removal.")
           (multiple-value-bind (form complete-p) (snapshot-read pathname)
             (let* ((state    (input-state-from-form form (conversation-identifier conversation)))
                    (texts    (mapcar (lambda (work) (user-message-input-text (second work)))
                                      (getf state :work-items)))
                    (expected (cond
                                (failure-p
                                 '("target" "competitor" "survivor"))
                                (receipt
                                 '("survivor"))
                                (t
                                 '("competitor" "survivor")))))
               (test-assert (and complete-p (equal texts expected))
                            "The durable queue contains the committed inputs in order."))))))))
  nil)

(-> test-client-operation-admission () null)
(defun test-client-operation-admission ()
  "Test that clients can invoke explicit commands without opening a picker."
  (with-test-configuration (configuration)
    (let ((application (make-instance 'application :configuration configuration))
          (admissions  nil))
      (flet ((admit (operation invocation &key queue-p)
               "Observe one decoded operation without running it."
               (push (list (application-operation-name operation)
                           (application-command-invocation-arguments invocation)
                           queue-p)
                     admissions)
               '(:submission-id "accepted")))
        (dolist (fields '((:operation "permissions" :arguments (:ask))
                          (:input "(permissions :auto)")
                          (:input "(model \"example\")")))
          (test-assert (equal '(:submission-id "accepted")
                              (application-client-dispatch application ':invoke fields :admit-function #'admit))
                       "the dispatch reply is the admission result"))
        (dolist (case '((:unsupported       (:operation "permissions" :arguments nil))
                        (:unsupported       (:operation "auth" :arguments ("chatgpt")))
                        (:unsupported       (:operation "model" :arguments nil))
                        (:unsupported       (:operation "model" :arguments (:provider "chatgpt")))
                        (:unsupported       (:operation "model" :arguments (nil :provider "chatgpt")))
                        (:unsupported       (:operation "model" :arguments ("")))
                        (:invalid-arguments (:input "(permissions (quote :ask))"))
                        (:invalid-arguments (:operation "permissions" :arguments (:ask) :input "(permissions)"))
                        (:invalid-arguments (:input "(permissions :ask) (permissions :auto)"))))
          (destructuring-bind (code fields) case
            (test-assert (eq code (client-operation-tests--error-code
                                   (lambda ()
                                     (application-client-dispatch application ':invoke fields
                                                                  :admit-function #'admit))))
                         "invalid or terminal-owned input does not reach admission")))
        (test-assert (equal '(("model" ("example") t) ("permissions" (:auto) t) ("permissions" (:ask) t))
                            admissions)
                     "only explicit changes reached queue admission"))
      (let ((*application-interaction-owner* "client")
            (events                          nil))
        (flet ((invoke (operation invocation &key queue-p)
                 "Invoke the admitted command on behalf of the client."
                 (test-assert queue-p "clients can queue explicit model changes")
                 (application-client-operation--invoke-presented operation application invocation)))
          (test-call-with-function-replacements
           (list (list 'application-interaction-available-p (constantly t))
                 (list 'application-set-model
                       (lambda (candidate model &key provider)
                         (declare (ignore candidate))
                         (push (list model provider) events)
                         nil))
                 (list 'application--pick-reasoning-effort
                       (lambda (candidate)
                         (declare (ignore candidate))
                         (push ':picker events)
                         nil))
                (list 'application-set-reasoning-effort
                      (lambda (candidate effort)
                        (declare (ignore candidate))
                        (push effort events)
                        nil))
                (list 'application-present (constantly nil))
                (list 'channel-subscription-call
                      (lambda (view method &rest fields)
                        (declare (ignore view))
                        (case method
                          (:models
                           '(:model "example" :provider "chatgpt"
                             :items ((:id "first" :provider "other" :selection-id "other/first" :credential-stored-p t)
                                     (:id "example" :provider "chatgpt" :selection-id "chatgpt/example"))))
                          (:settings
                           '(:items ((:name "reasoning-effort" :value "high" :options ("low" "high")))))
                          (otherwise
                           (application-client-dispatch application method fields :admit-function #'invoke))))))
          (lambda ()
            (let* ((terminal (make-instance 'recording-terminal :columns 80 :rows 24))
                   (ui       (terminal-ui-create :terminal terminal :editor (line-editor-create)))
                   (view     (make-instance 'channel-view :connection (make-world-mux-connection)
                                                          :identifier "models" :topics nil :read-only-p nil))
                   (inputs   '(:submit :submit :submit :escape :detach)))
              (setf (channel-view-ui view) ui
                    (channel-view-interactions view) (channel-view-interactions-create ui #'error))
              (test-call-with-function-replacements
               (list (list 'channel-view--step
                           (lambda (target)
                             (assert inputs)
                             (let ((event (pop inputs)))
                               (if (eq event ':detach)
                                   (channel-view-interactions-close (channel-view-interactions target))
                                   (channel-view--pick-event target event)))
                             nil)))
               (lambda ()
                 (test-assert (eq (channel-view-pick-model view) ':result) "Enter selects the current model.")
                 (test-assert (eq (channel-view-pick-model view :provider "OTHER" :effort-p t) ':result)
                              "A provider filter restricts the choices before effort selection.")
                 (test-assert (eq (channel-view-pick-model view) ':cancelled) "Escape cancels selection.")
                 (test-assert (eq (channel-view-pick-model view) ':disconnected) "Detach closes the picker.")))))))
        (test-assert (equal events '("high" ("first" "other") ("example" "chatgpt")))
                     "The client applies the selected models and the requested effort in order."))))
  (client-operation-tests--native-queues)
  nil)

(-> test-client-operation-catalog-authority () null)
(defun test-client-operation-catalog-authority ()
  "Project registered choices and distinguish busy command admission from idle-only tools."
  (with-test-configuration (configuration)
    (let* ((registry    (make-instance 'tool-registry))
           (application (make-instance 'application :configuration configuration
                                                    :tool-registry registry))
           (command     (application-command-find "permissions"))
           (tool        (make-instance 'application-operation-test-tool
                                       :namespace   "client-test"
                                       :name        "echo"
                                       :description "Exercise idle-only tool admission."
                                       :parameters  (tool-object-schema (json-object) nil)))
           (tool-name   (tool-canonical-name tool))
           (controller  (make-instance 'application-input-controller
                                       :application application :main-thread (current-thread))))
      (tool-registry-register registry tool)
      (setf (application-input-controller application) controller)
      (flet ((name (item) (getf item :name))
             (admit (operation arguments &key queue-p)
               "Refuse idle-only work at the transport admission boundary."
               (declare (ignore operation arguments))
               (unless queue-p
                 (error 'application-client-operation-busy))))
        (let* ((providers (application-client-dispatch application ':auth-providers nil))
               (items     (getf providers :items)))
          (test-assert (equal (getf providers :current) (configuration-model-provider-name configuration))
                       "The client can preselect the current provider.")
          (loop for (provider methods) in '(("chatgpt" (:browser :device-code))
                                            ("openai-api" (:api-key))
                                            ("copilot" (:device-code))
                                            ("vertex-anthropic" (:adc)))
                do (test-assert (equal methods (getf (find provider items :key #'name :test #'equal) :methods))
                                (format nil "The client can select the sign-in flow for ~A." provider))))
        (let* ((catalogue (application-client-dispatch application ':operations nil))
               (items     (getf catalogue :items)))
          (test-assert (getf (find tool-name items :key #'name :test #'equal) :admitted-p)
                       "a registered tool is admissible while idle")
          (test-assert (not (find "auth" items :key #'name :test #'equal))
                       "a terminal-owned command is not offered for native invocation")
          (test-assert (and (find "(help :commands)" (getf catalogue :completions) :key #'name :test #'equal)
                            (find "(auth" (getf catalogue :completions) :key #'name :test #'equal))
                       "the completions contain the help subjects and the terminal-owned commands"))
        (test-call-with-function-replacements
         (list (list 'application-input-controller-busy-p (constantly t)))
         (lambda ()
           (let* ((items (getf (application-client-dispatch application ':operations nil) :items))
                  (row   (find "permissions" items :key #'name :test #'equal)))
             (test-assert (and row (getf row :admitted-p) (not (getf row :accepts-empty-p)))
                          "permission changes can queue even while busy")
             (test-assert (equal (getf row :choices) (application-command-static-options command))
                          "choices are derived from command registration")
             (test-assert (not (getf (find tool-name items :key #'name :test #'equal) :admitted-p))
                          "the tool is not admissible while busy")
             (test-assert (eq ':busy (client-operation-tests--error-code
                                      (lambda ()
                                        (application-client-dispatch application ':invoke
                                                                     (list :operation tool-name :arguments nil)
                                                                     :admit-function #'admit))))
                          "the tool requires idle-only admission")))))))
  nil)

(-> test-client-upload-scope () null)
(defun test-client-upload-scope ()
  "Stage images in chunks and hand off scoped references at durable acceptance."
  (with-test-configuration (configuration root)
    (let* ((application (make-instance 'application :configuration configuration))
           (owner       (application-client-upload-store-create :configuration configuration))
           (stranger    (application-client-upload-store-create :configuration configuration))
           (bytes       (base64-string-to-usb8-array *test-conversation-tiny-png*))
           (split       12)
           (first-chunk (usb8-array-to-base64-string (subseq bytes 0 split)))
           (last-chunk  (usb8-array-to-base64-string (subseq bytes split)))
           (spool       (application-client-upload--root configuration)))
      (flet ((upload (&rest fields)
               "Stage one chunk through the native dispatch."
               (application-client-dispatch application ':upload fields :channel-id "owner" :upload-store owner)))
        (unwind-protect
             (let* ((partial (upload :name "tiny.png" :content first-chunk :more-p t))
                    (id      (getf partial :resource-id)))
               (test-assert (and (getf partial :more-p) (= split (getf partial :size)))
                            "the first chunk returns its cumulative size")
               (flet ((handoff (store channel identifiers)
                        "Attempt to accept the identified uploads without retaining them."
                        (application-client-upload-handoff store channel identifiers :function #'identity)))
                 (test-assert (eq ':conflict (client-operation-tests--error-code
                                              (lambda () (handoff owner "owner" (list id)))))
                              "partial images cannot be handed off")
                 (test-assert (eq ':conflict (client-operation-tests--error-code
                                              (lambda ()
                                                (upload :resource-id id :offset (1+ split) :content last-chunk))))
                              "a wrong offset does not advance the upload")
                 (let ((ready (upload :resource-id id :offset split :content last-chunk)))
                   (test-assert (and (equal id (getf ready :resource-id))
                                     (equal "image/png" (getf ready :mime))
                                     (= (length bytes) (getf ready :size))
                                     (not (getf ready :more-p)))
                                "the final chunk completes the same image reference"))
                 (dolist (scope (list (list stranger "owner") (list owner "other")))
                   (test-assert (eq ':not-found (client-operation-tests--error-code
                                                 (lambda () (handoff (first scope) (second scope) (list id)))))
                                "another connection or channel cannot use the reference"))
                 (test-assert (eq ':invalid-arguments (client-operation-tests--error-code
                                                       (lambda () (handoff owner "owner" (list id id)))))
                              "duplicate IDs are refused without consuming the reference")
                 (catch 'acceptance-failed
                   (application-client-upload-handoff
                    owner "owner" (list id)
                    :function (lambda (pathnames)
                                (application-client-upload-drop owner "owner" (list id))
                                (test-assert (probe-file (first pathnames)) "drop cannot discard a reserved image")
                                (test-assert (eq ':busy (client-operation-tests--error-code
                                                         (lambda () (handoff owner "owner" (list id)))))
                                             "a concurrent handoff cannot use a reserved reference")
                                (throw 'acceptance-failed nil))))
                 (let ((source
                         (application-client-upload-handoff
                          owner "owner" (list id)
                          :function
                          (lambda (pathnames)
                            (let ((source (first pathnames)))
                              (with-open-file (stream source :element-type '(unsigned-byte 8))
                                (let ((actual (make-array (file-length stream) :element-type '(unsigned-byte 8))))
                                  (read-sequence actual stream)
                                  (test-assert (equalp bytes actual) "retry receives the complete image bytes")))
                              (test-assert
                               (eq ':not-found (client-operation-tests--error-code
                                                (lambda ()
                                                  (application-client-upload-reinstate-pathnames
                                                   owner "owner" (list source (merge-pathnames "missing.png" root))))))
                               "recall fails when any queued image cannot be copied")
                              (test-assert (= 1 (length (uiop:directory-files spool))) "failed recall discards its copies")
                              (let ((restored (application-client-upload-reinstate-pathnames owner "owner" (list source))))
                                (test-assert (and (= 1 (length restored)) (not (equal id (first restored))))
                                             "recall issues a fresh reference")
                                (application-client-upload-drop owner "other" restored)
                                (test-assert (= 2 (length (uiop:directory-files spool)))
                                             "another channel cannot drop the recalled copy")
                                (application-client-upload-drop owner "owner" restored)
                                (test-assert (= 1 (length (uiop:directory-files spool))) "rollback discards the copy"))
                              source)))))
                   (test-assert (not (probe-file source)) "acceptance removes the staged source")
                   (test-assert (eq ':not-found (client-operation-tests--error-code
                                                 (lambda () (handoff owner "owner" (list id)))))
                                "an accepted reference cannot be reused")))
               (upload :name "partial.png" :content first-chunk :more-p t)
               (let ((id (getf (upload :name "ready.png" :content *test-conversation-tiny-png*) :resource-id)))
                 (catch 'disconnect
                   (application-client-upload-handoff
                    owner "owner" (list id)
                    :function (lambda (pathnames)
                                (application-client-upload-store-close owner)
                                (test-assert (and (probe-file (first pathnames)) (= 1 (length (uiop:directory-files spool))))
                                             "disconnect discards unreserved sources but retains the active handoff")
                                (throw 'disconnect nil))))
                 (test-assert (null (uiop:directory-files spool)) "unwinding after disconnect discards the active source")))
          (application-client-upload-store-close owner)
          (application-client-upload-store-close stranger)))))
  nil)

(-> test-client-setting-revision () null)
(defun test-client-setting-revision ()
  "Refuse stale setting edits and return the revision needed to retry."
  (with-test-configuration (configuration)
    (let ((application (make-instance 'application :configuration configuration))
          (name        "turn-timestamps-p"))
      (test-call-with-function-replacements
       (list (list 'application-clients-publish-state (constantly nil)))
       (lambda ()
         (let* ((before (find name (getf (application-client-dispatch application ':settings nil) :items)
                              :key (lambda (item) (getf item :name)) :test #'equal))
                (value  (not (getf before :value)))
                (after  (application-client-dispatch application ':set-setting
                                                     (list :name name :value value :revision (getf before :revision)))))
           (test-assert (and (eq value (getf after :value))
                             (not (equal (getf before :revision) (getf after :revision))))
                        "a matching revision applies the native boolean and returns a new revision")
           (test-assert
            (handler-case
                (progn
                  (application-client-dispatch application ':set-setting
                                               (list :name name :value (not value) :revision (getf before :revision)))
                  nil)
              (world-mux-request-error (condition)
                (and (eq ':conflict (world-mux-request-error-code condition))
                     (equal (getf after :revision) (getf (world-mux-request-error-details condition) :revision)))))
            "stale edits report the current revision without applying the update")
           (test-assert (eq value (application-turn-timestamps-p application)) "the applied value is authoritative"))
         (let ((oversized (/ (ash 1 256))))
           (setf (config :cost-limit configuration) oversized)
           (let* ((reply (list :reply :id 1 :result (application-client-dispatch application ':settings nil)))
                  (page  (getf (rest (world-frame-decode (world-frame-encode reply))) :result))
                  (row   (find "cost-limit" (getf page :items)
                               :key (lambda (item) (getf item :name)) :test #'equal)))
             (test-assert (and row (null (getf row :value)) (null (getf row :adjustable-p))
                               (non-empty-string-p (getf row :reason)))
                          "an oversized cost limit is unavailable in an encodable settings reply")
             (test-assert (eq ':permission-denied
                              (client-operation-tests--error-code
                               (lambda ()
                                 (application-client-dispatch application ':set-setting
                                                              (list :name "cost-limit" :value 0
                                                                    :revision (getf row :revision))))))
                          "the native setting editor cannot change the unavailable value")
             (test-assert (= oversized (config :cost-limit configuration))
                          "the local cost limit is preserved")))))))
  nil)

(-> test-client-usage-frame-bounds () null)
(defun test-client-usage-frame-bounds ()
  "Test the numeric boundary for channel usage and job rows."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration :identifier "usage-bounds"))
           (application  (make-instance 'application :configuration configuration
                                                     :conversation  conversation))
           (oversized    (ash 1 256))
           (largest      (1- oversized))
           (usage        (list (list "input_tokens" oversized) (list "output_tokens" largest)
                               (list "cached_input_tokens" 0)))
           (state-usage  (application-client--usage application usage))
           (job-row      (application-client--job-row
                          (list :job-id "one" :state ':running :progress (list :usage usage)))))
      (test-assert (equal (list :input nil :output largest :cached 0)
                          (getf job-row :usage))
                   "the job row omits out-of-range counts and preserves zero and the boundary")
      (test-assert (and (null (getf state-usage :input)) (null (getf state-usage :context-used))
                        (null (getf state-usage :context-measured-p))
                        (eql (getf state-usage :output) largest) (eql (getf state-usage :cached) 0))
                   "channel state treats oversized input as unavailable without losing bounded counts")))
  nil)
