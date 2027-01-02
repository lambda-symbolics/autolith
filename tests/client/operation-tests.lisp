(in-package #:autolith)

;;;; -- Native Application Methods --

(-> client-operation-tests/error-code (function) (option keyword))
(defun client-operation-tests/error-code (function)
  "Return the public error code from FUNCTION, or NIL on success."
  (handler-case (progn (funcall function) nil)
    (world-mux-request-error (condition)
      (world-mux-request-error-code condition))))

(-> client-operation-tests/native-queues () null)
(defun client-operation-tests/native-queues ()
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
           (list (list 'application-input-controller/publish-counts (constantly nil))
                 (list 'application-client/persist-queue-locked (constantly t))
                 (list 'application-world-before-turn (constantly nil))
                 (list 'application-present-document
                       (lambda (candidate document &key transcript-p)
                         (declare (ignore candidate transcript-p))
                         (push document presentations)))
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
                         (application-present-document candidate (document-line "native result"))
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
               (test-assert (equal identifier (getf (application-input-controller/work-submission work) :id))
                            "The admitted submission identity is available on both paths.")
               (test-assert (application-client/queued-submission controller identifier)
                            "Native queued work can be found for cancellation.")
               (setf presentations nil)
               (let ((*application-client-route*             nil)
                     (*application-interaction-owner*        "other-owner")
                     (*application-interaction-operation-id* "other-operation"))
                 (handler-case
                     (cond
                       ((eq mode ':cancelled)
                        (application-client/cancel-submission application controller identifier))
                       ((eq lane ':boundary)
                        (application-input-controller/apply-pending-commands controller))
                       (t
                        (deque-pop-front queue)
                        (application-input-controller/run-work controller work)))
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
                                   (every (lambda (document) (equal document (document-line "native result")))
                                          presentations)
                                   (not (gethash identifier (client-hub-submissions hub))))
                            (format nil "The result, presentation and settlement are correct for ~A ~A." lane mode))))))))))
  nil)

(-> client-operation-tests/with-queued-input (function) t)
(defun client-operation-tests/with-queued-input (function)
  "Call FUNCTION with an application and controller containing three owned inputs."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration))
           (application  (make-instance 'application :configuration configuration :conversation conversation))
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
      (application-input-controller/publish-counts controller)
      (funcall function application controller))))

(-> test-client-queue-removal-publication () null)
(defun test-client-queue-removal-publication ()
  "Test that recall and cancellation persist once and publish the committed generation.
Test that active identities and editable entries are private to their writable scope.
Test that aggregate counts include other scopes and exclude internal operation work."
  (client-operation-tests/with-queued-input
   (lambda (application controller)
     (setf (application-input-controller-active-work controller)
           (deque-pop-front (application-input-controller-work-items controller)))
     (dolist (case '(("other-owner" "foreign" nil)
                     ("queue-owner" "owned-steer" t)
                     ("other-owner" "foreign-steer" t)
                     ("queue-owner" "later-steer" t)))
       (destructuring-bind (scope identifier steer-p) case
         (let ((input (user-message-input-create :text        identifier
                                                  :submission (list :id identifier :client scope
                                                                    :source (if steer-p ':steering ':prompt)))))
           (deque-push-back
            (if steer-p (application-input-controller-steering-items controller)
                (application-input-controller-work-items controller))
            (if steer-p (agent-steering-input-create :identifier identifier :content input) (list ':message input)))
           (setf (gethash identifier (client-hub-submissions (application-client-hub application)))
                 (list :scope scope :visible-p t)))))
     (deque-push-back (application-input-controller-work-items controller) (list ':operation-request nil))
     (test-assert (equal (with-lock-held ((application-input-controller-lock controller))
                           (application-input-controller/pending-input-counts-locked controller))
                         '(:queued 4 :steering 3 :applying 0))
                  "The controller counts internal operations as queued work.")
     (dolist (case '(("queue-owner" nil "target" ("competitor" "survivor" "owned-steer" "later-steer"))
                     ("other-owner" nil nil ("foreign" "foreign-steer"))
                     ("queue-owner" t nil nil) (nil nil nil nil)))
       (destructuring-bind (scope watches-p expected entries) case
         (let* ((route   (when scope
                           (make-world-mux-route :connection (make-world-mux-connection :scope scope)
                                                 :fields     (list :watches-p watches-p))))
                (pending (application-client-pending-input application :recall-route route)))
           (test-assert (equal (getf pending :active-submission-id) expected)
                        "The active submission identity is available to the writable owner scope.")
           (test-assert (equal (loop for key in '(:queued :steering :applying) collect (getf pending key)) '(3 3 0))
                        "The aggregate counts include editable submissions from both scopes without internal operations.")
           (test-assert (equal (mapcar (lambda (entry) (getf entry :text)) (getf pending :entries)) entries)
                        "Owned editable entries are in FIFO order."))))
     (flet ((recall (ids)
              "Withdraw the steering messages identified by IDS as a draft."
              (application-client-cancel-input application (list :submission-id ids :return-draft-p t) nil)))
       (dolist (case '((:conflict ("owned-steer"))
                       (:conflict ("owned-steer" "competitor"))
                       (:not-found ("owned-steer" "foreign-steer"))))
         (test-assert (eq (first case) (client-operation-tests/error-code (lambda () (recall (second case)))))
                      "An incomplete or mixed steering list cannot withdraw any input."))
       (let ((generation (application-input-controller-publication-generation controller))
             (hub        (application-client-hub application))
             (steering   (application-input-controller-steering-items controller)))
         (recall '("owned-steer" "later-steer"))
         (test-assert (and (= (1+ generation) (application-input-controller-publication-generation controller))
                           (= 1 (deque-count steering))
                           (equal "foreign-steer" (agent-steering-input-identifier (deque-ref steering 0)))
                           (not (gethash "owned-steer" (client-hub-submissions hub)))
                           (not (gethash "later-steer" (client-hub-submissions hub))))
                      "One publication settles both owned steers and leaves the foreign steer pending.")))
     (remhash "target" (client-hub-submissions (application-client-hub application)))
     (test-assert (null (getf (application-client-pending-input application :recall-route *application-client-route*)
                              :active-submission-id))
                  "Registered ownership is required even if the active work contains the submission identity.")))
  (dolist (operation '(:recall :cancel))
    (dolist (scenario '(nil :snapshot :vault :competing))
      (client-operation-tests/with-queued-input
       (lambda (application controller)
         (let* ((configuration (application-configuration application))
                (conversation  (application-conversation application))
                (pathname      (configuration-pending-inputs-path configuration (conversation-pathname conversation)))
                (writer        (symbol-function 'snapshot-write))
                (sync          (symbol-function 'application-recovery-input-vault/sync-pending-locked))
                (note          (symbol-function 'application-client-note-pending-input))
                (settle        (symbol-function 'application-client/settle-submission))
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
             (list 'application-recovery-input-vault/sync-pending-locked
                   (lambda (&rest arguments)
                     (incf syncs)
                     (when (eq fail-p ':vault)
                       (setf fail-p nil)
                       (error 'configuration-error :message "Injected queue vault failure."))
                     (apply sync arguments)))
             (list 'application-client/settle-submission
                   (lambda (target identifier outcome &rest arguments)
                     (apply settle target identifier outcome arguments)
                     (when (and (eq scenario ':competing) (equal identifier "target"))
                       (setf receipt
                             (with-lock-held ((application-input-controller-publication-lock controller))
                               (with-lock-held ((application-input-controller-lock controller))
                                 (multiple-value-list
                                  (application-client/commit-queue-removal
                                   controller (list (application-client/queued-submission controller "competitor")))))))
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
                      (eq ':cancelled (getf (application-client-cancel-input
                                             application '(:submission-id "target" :return-draft-p t) nil) :status))
                      "The queued input is returned to the draft."))
                    (:cancel
                     (test-assert
                      (eq ':cancelled (application-client/cancel-submission application controller "target"))
                      "The queued input is cancelled.")))
                (configuration-error ()
                  (setf failed-p t)))
              (when receipt
                (test-assert (= notes 0) "The old notification is rejected after a competing commit.")
                (application-input-controller/publish-counts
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
                        (:invalid-arguments (:input "(permissions (quote :ask))"))
                        (:invalid-arguments (:operation "permissions" :arguments (:ask) :input "(permissions)"))
                        (:invalid-arguments (:input "(permissions :ask) (permissions :auto)"))))
          (destructuring-bind (code fields) case
            (test-assert (eq code (client-operation-tests/error-code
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
                 (application-client-operation/invoke-presented operation application invocation)))
          (test-call-with-function-replacements
           (list (list 'application-interaction-available-p (constantly t))
                 (list 'application-set-model
                       (lambda (candidate model &key provider)
                         (declare (ignore candidate))
                         (push (list model provider) events)
                         nil))
                (list 'application-set-reasoning-effort
                      (lambda (candidate effort)
                        (declare (ignore candidate))
                        (push effort events)
                        nil))
                (list 'application-present-document (constantly nil))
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
                (list (list 'channel-view/step
                            (lambda (target)
                              (assert inputs)
                              (let ((event (pop inputs)))
                                (if (eq event ':detach)
                                    (channel-view-interactions-close (channel-view-interactions target))
                                    (channel-view/pick-event target event)))
                              nil)))
                (lambda ()
                  (test-assert (eq (channel-view-pick-model view) ':result) "Enter selects the current model.")
                  (test-assert (eq (channel-view-pick-model view :provider "OTHER" :effort-p t) ':result)
                               "A provider filter restricts the choices before effort selection.")
                  (test-assert (eq (channel-view-pick-model view) ':cancelled) "Escape cancels selection.")
                  (test-assert (eq (channel-view-pick-model view) ':disconnected) "Detach closes the picker.")))))))
        (test-assert (equal events '("high" ("first" "other") ("example" "chatgpt")))
                     "The client applies the selected models and the requested effort in order."))))
  (client-operation-tests/native-queues)
  nil)

(-> test-client-operation-catalog-authority () null)
(defun test-client-operation-catalog-authority ()
  "Test that commands and their choices are offered during a turn, and that idle-only tools are not."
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
      (flet ((name (item) (getf item :name)))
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
                          "the tool is not admissible while busy")))))))
  nil)

(-> test-client-image-content () null)
(defun test-client-image-content ()
  "Test that native image reads return retained bytes only in the owning conversation."
  (with-test-configuration (configuration root)
    (let* ((source       (test-conversation/write-tiny-png (merge-pathnames "original-image.png" root)))
           (bytes        (base64-string-to-usb8-array *test-conversation-tiny-png*))
           (size         (length bytes))
           (user-channel (conversation-create configuration))
           (tool-channel (conversation-create configuration))
           (user-record  (nth-value 1 (conversation-append-user-message
                                       user-channel (user-message-input-create :image-pathnames (list source)))))
           (user-image   (first (getf (rest user-record) :images)))
           (tool-image   (image-input-prepare source (conversation-image-artifact-root tool-channel))))
      (conversation-append-user-message tool-channel "Inspect the image.")
      (conversation-append-provider-item
       tool-channel
       (json-object "type" "function_call" "call_id" "view-1"
                    "namespace" "fs" "name" "view-image" "arguments" "{}"))
      (conversation-append-tool-result tool-channel "view-1" :tool-name "fs.view-image"
                                       :output                          "Viewed the image."
                                       :image-attachments (list tool-image) :success-p t)
      (platform-delete-file *platform* source)
      (let* ((user-id         (getf user-image :id))
             (tool-id         (image-attachment-identifier tool-image))
             (user-channel-id (conversation-identifier user-channel))
             (tool-channel-id (conversation-identifier tool-channel))
             (user-app        (make-instance 'application :configuration configuration
                                             :conversation               (conversation-load-by-id configuration user-channel-id)))
             (tool-app        (make-instance 'application :configuration configuration
                                             :conversation               (conversation-load-by-id configuration tool-channel-id))))
        (labels ((read-content (application channel-id &rest fields)
                   "Read a chunk through native dispatch."
                   (application-client-dispatch application ':image-content fields :channel-id channel-id))

                 (assert-chunk (reply image-id &key offset next eof-p)
                   "Compare public metadata and the decoded slice of the fixture."
                   (test-assert (and (equal image-id (getf reply :image-id))
                                     (equal "image/png" (getf reply :mime))
                                     (eql size (getf reply :size))
                                     (eql offset (getf reply :offset))
                                     (eql next (getf reply :next-offset))
                                     (member :eof-p reply)
                                     (eq eof-p (getf reply :eof-p)))
                                "The reply identifies the image and the exact chunk boundaries.")
                   (let ((content (getf reply :content)))
                     (test-assert (and (stringp content)
                                       (if (= offset next)
                                           (string= "" content)
                                           (equalp (subseq bytes offset next)
                                                   (base64-string-to-usb8-array content))))
                                  "The decoded chunk matches the selected bytes.")
                     (test-assert (not (search (file-namestring source) (prin1-to-string reply)))
                                  "The reply does not contain the original image name or path.")))

                 (assert-error (expected application channel-id &rest fields)
                   "Compare the native error code for one request."
                   (test-assert (eq expected (client-operation-tests/error-code
                                              (lambda () (apply #'read-content application channel-id fields))))
                                (format nil "Image content request ~S returns ~S." fields expected))))
          (dolist (owner (list (list user-app user-channel-id user-id tool-id)
                               (list tool-app tool-channel-id tool-id user-id)))
            (destructuring-bind (application channel-id image-id foreign-id) owner
              (let ((first-chunk (read-content application channel-id :image-id image-id :limit 1)))
                (assert-chunk first-chunk image-id :offset 0 :next 1 :eof-p nil)
                (assert-chunk (read-content application channel-id :image-id image-id
                                            :offset (getf first-chunk :next-offset) :limit 262144)
                              image-id :offset 1 :next size :eof-p t))
              (assert-error ':not-found application channel-id :image-id foreign-id)))
          (assert-chunk (read-content user-app user-channel-id :image-id user-id)
                        user-id :offset 0 :next size :eof-p t)
          (assert-chunk (read-content user-app user-channel-id :image-id user-id :offset size)
                        user-id :offset size :next size :eof-p t)
          (assert-error ':not-found user-app user-channel-id :image-id (make-identifier))
          (assert-error ':invalid-arguments user-app user-channel-id)
          (dolist (id (list "" nil 7 "../original-image.png" (namestring source)))
            (assert-error ':invalid-arguments user-app user-channel-id :image-id id))
          (dolist (offset (list -1 nil "0" 1/2 (1+ size)))
            (assert-error ':invalid-arguments user-app user-channel-id :image-id user-id :offset offset))
          (dolist (limit '(nil -1 0 "1" 1/2 262145))
            (assert-error ':invalid-arguments user-app user-channel-id :image-id user-id :limit limit))
          (platform-delete-file *platform* (image-attachment-pathname tool-image))
          (assert-error ':unavailable tool-app tool-channel-id :image-id tool-id)))))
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
           (spool       (application-client-upload/root configuration)))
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
                 (test-assert (eq ':conflict (client-operation-tests/error-code
                                              (lambda () (handoff owner "owner" (list id)))))
                              "partial images cannot be handed off")
                 (test-assert (eq ':conflict (client-operation-tests/error-code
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
                   (test-assert (eq ':not-found (client-operation-tests/error-code
                                                 (lambda () (handoff (first scope) (second scope) (list id)))))
                                "another connection or channel cannot use the reference"))
                 (test-assert (eq ':invalid-arguments (client-operation-tests/error-code
                                                       (lambda () (handoff owner "owner" (list id id)))))
                              "duplicate IDs are refused without consuming the reference")
                 (catch 'acceptance-failed
                   (application-client-upload-handoff
                    owner "owner" (list id)
                     :function (lambda (entries)
                                 (application-client-upload-drop owner "owner" (list id))
                                 (test-assert (probe-file (application-client-upload-entry-pathname (first entries))) "drop cannot discard a reserved image")
                                (test-assert (eq ':busy (client-operation-tests/error-code
                                                         (lambda () (handoff owner "owner" (list id)))))
                                             "a concurrent handoff cannot use a reserved reference")
                                (throw 'acceptance-failed nil))))
                 (let ((source
                         (application-client-upload-handoff
                          owner "owner" (list id)
                          :function
                          (lambda (entries)
                            (let ((source (application-client-upload-entry-pathname (first entries))))
                              (with-open-file (stream source :element-type '(unsigned-byte 8))
                                (let ((actual (make-array (file-length stream) :element-type '(unsigned-byte 8))))
                                  (read-sequence actual stream)
                                  (test-assert (equalp bytes actual) "retry receives the complete image bytes")))
                              (test-assert
                               (eq ':not-found (client-operation-tests/error-code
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
                   (test-assert (eq ':not-found (client-operation-tests/error-code
                                                 (lambda () (handoff owner "owner" (list id)))))
                                "an accepted reference cannot be reused")))
               (upload :name "partial.png" :content first-chunk :more-p t)
               (let ((id (getf (upload :name "ready.png" :content *test-conversation-tiny-png*) :resource-id)))
                 (catch 'disconnect
                   (application-client-upload-handoff
                    owner "owner" (list id)
                     :function (lambda (entries)
                                 (application-client-upload-store-close owner)
                                 (test-assert (and (probe-file (application-client-upload-entry-pathname (first entries))) (= 1 (length (uiop:directory-files spool))))
                                             "disconnect discards unreserved sources but retains the active handoff")
                                (throw 'disconnect nil))))
                 (test-assert (null (uiop:directory-files spool)) "unwinding after disconnect discards the active source")))
          (application-client-upload-store-close owner)
          (application-client-upload-store-close stranger)))))
  nil)

(-> test-client-file-uploads () null)
(defun test-client-file-uploads ()
  "Test that uploaded files survive submission and reopening as paths without their contents."
  (with-test-configuration (configuration root)
    (let* ((conversation (conversation-create configuration))
           (application  (make-instance 'application :configuration configuration :conversation conversation))
           (store        (application-client-upload-store-create :configuration configuration))
           (original     (merge-pathnames "client-only/notes.md" root))
           (markdown     (format nil "# Uploaded document~%The body is only in the file.~%"))
           (saved        nil))
      (ensure-directories-exist original)
      (with-open-file (stream original :direction ':output :external-format ':utf-8)
        (write-string markdown stream))
      (platform-delete-file *platform* original)
      (unwind-protect
           (let ((identifiers nil))
             (dolist (fixture (list (list "notes.md" markdown) (list "notes.md" "Another file.") (list "empty.txt" "")))
               (destructuring-bind (name content) fixture
                 (let* ((bytes   (utf8-string-to-octets content))
                        (split   (min 5 (length bytes)))
                        (partial (application-client-dispatch
                                  application ':upload
                                  (list :name name :kind ':file :mime "text/markdown"
                                        :content (usb8-array-to-base64-string (subseq bytes 0 split))
                                        :more-p  (< split (length bytes)))
                                  :channel-id "files" :upload-store store))
                        (id      (getf partial :resource-id)))
                   (when (< split (length bytes))
                     (application-client-dispatch
                      application ':upload
                      (list :resource-id id :offset split :content (usb8-array-to-base64-string (subseq bytes split)))
                      :channel-id "files" :upload-store store))
                   (push id identifiers))))
             (application-client-upload-handoff
              store "files" (nreverse identifiers)
              :function (lambda (entries)
                          (let* ((input (application-client-upload-input configuration "Read the attachments." entries))
                                 (text  (user-message-input-text input)))
                            (setf saved (mapcar #'application-client-upload-entry-pathname entries))
                            (test-assert (and (every (lambda (path) (search (namestring path) text)) saved)
                                              (not (search markdown text))
                                              (not (search (namestring original) text)))
                                         "The message contains server paths instead of file contents or a client path.")
                            (conversation-append-user-message conversation input))))
             (application-client-upload-store-close store)
             (let* ((reopened (conversation-load-by-id configuration (conversation-identifier conversation)))
                    (record   (find ':message (test-conversation-records (conversation-pathname reopened)) :key #'first))
                    (text     (getf (rest record) :content)))
               (test-assert (= 3 (length (remove-duplicates saved :test #'equal)))
                            "Equal original filenames have distinct stored paths.")
               (loop for path in saved
                     for expected in (list markdown "Another file." "")
                     do (test-assert (and (uiop:subpathp path (merge-pathnames "attachments/" (config :data-root configuration)))
                                          (search (namestring path) text)
                                          (string= expected (uiop:read-file-string path :external-format ':utf-8)))
                                     "The reopened message has a readable path to the exact saved bytes."))))
        (application-client-upload-store-close store))))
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
           (test-assert (eq value (application-turn-timestamps-p application)) "the applied value is authoritative"))))))
  nil)

(-> test-client-setting-values () null)
(defun test-client-setting-values ()
  "Test that setting rows contain the types and values and that fixed settings and invalid values are refused."
  (with-test-configuration (configuration root)
    (let ((application (make-instance 'application :configuration configuration
                                                   :world-server  (test-world-server configuration)
                                                   :conversation  (conversation-create configuration)))
          (path        (namestring root)))
      (flet ((row (name)
               "Return the setting row called NAME."
               (find name (getf (application-client-dispatch application ':settings nil) :items)
                     :key (lambda (item) (getf item :name)) :test #'equal))

             (change (name value)
               "Set NAME to VALUE and return the new row."
               (application-client-dispatch application ':set-setting (list :name name :value value))))
        (loop for (name type adjustable-p) in '(("model" "choice" t) ("context-window" "derived" nil)
                                                ("edit-diff-tool" "choice" t)
                                                ("turn-timestamps-p" "boolean" t) ("working-directory" "pathname" nil))
              for row = (row name)
              do (test-assert (and (equal type (getf row :type)) (eq adjustable-p (getf row :adjustable-p)))
                              (format nil "The row of ~A has the type ~A." name type)))
        (test-assert (null (set-exclusive-or '(nil t) (getf (row "turn-timestamps-p") :options)))
                     "A boolean setting offers both values.")
        (let ((tool (find "diff-so-fancy" (getf (row "edit-diff-tool") :options) :test #'equal)))
          (test-assert (and tool (equal (getf (change "edit-diff-tool" tool) :value) tool)
                            (eq (config :edit-diff-tool configuration) ':diff-so-fancy)
                            (test-caught-error 'setting-invalid (lambda () (change "edit-diff-tool" "other")))
                            (eq (getf (preferences-load-values configuration) :edit-diff-tool) ':diff-so-fancy))
                       "Only a supported tool can replace the saved choice."))
        (test-assert (equal (list path) (getf (change "extra-skill-roots" (vector path)) :value))
                     "An array of skill roots is accepted.")
        (test-assert (eq ':permission-denied (client-operation-tests/error-code
                                              (lambda () (change "working-directory" "/"))))
                     "A fixed setting is refused.")
        (let ((model (getf (row "model") :value)))
          (test-assert (and (test-caught-error 'setting-invalid (lambda () (change "model" "not-a-registered-model")))
                            (equal model (getf (row "model") :value))
                            (null (getf (preferences-load-values configuration) :model)))
                       "An unknown model is rejected before the default changes.")))))
  nil)

(-> test-client-model-credentials () null)
(defun test-client-model-credentials ()
  "Test that model rows tell whether a credential is stored, without a refresh of the credential."
  (provider-selection-tests/with-providers
   (lambda ()
     (with-test-configuration (configuration)
       (let ((application (make-instance 'application :configuration configuration)))
         (test-call-with-function-replacements
          (list (list 'provider-credential-status
                      (lambda (configuration registration &key refresh-p)
                        (declare (ignore configuration))
                        (test-assert (not refresh-p) "The catalogue does not refresh credentials.")
                        (if (string= (provider-registration-name registration) "selection-a")
                            ':available
                            (error "The credential cannot be read.")))))
          (lambda ()
            (let ((items (getf (application-client-dispatch application ':models nil) :items)))
              (loop for (provider stored-p) in '(("selection-a" t) ("selection-b" nil))
                    do (test-assert
                        (eq stored-p (getf (find (format nil "~A/shared" provider) items
                                                 :key (lambda (item) (getf item :selection-id)) :test #'equal)
                                           :credential-stored-p))
                        (format nil "The row of ~A shows the state of its credential." provider))))))))))
  nil)
