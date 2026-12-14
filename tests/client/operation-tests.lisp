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
                 (list 'application-present (constantly nil)))
           (lambda ()
             (application-client-dispatch application ':invoke
                                          '(:operation "model" :arguments ("example" :provider "chatgpt"))
                                          :admit-function #'invoke))))
        (test-assert (equal events '(("example" "chatgpt")))
                     "an interactive client can select a model and provider without an effort picker"))))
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
        (let ((items (getf (application-client-dispatch application ':operations nil) :items)))
          (test-assert (getf (find tool-name items :key #'name :test #'equal) :admitted-p)
                       "a registered tool is admissible while idle")
          (test-assert (not (find "auth" items :key #'name :test #'equal))
                       "a terminal-owned command is not offered for native invocation"))
        (dotimes (index 65)
          (tool-registry-register registry
                                  (make-instance 'application-operation-test-tool
                                                 :namespace   "page"
                                                 :name        (format nil "item~D" index)
                                                 :description "Test completion paging."
                                                 :parameters  (tool-object-schema (json-object) nil))))
        (let* ((fields '(:input "(PAGE.)" :cursor 6))
               (first  (application-client-dispatch application ':complete fields))
               (next   (application-client-dispatch application ':complete
                                                    (list* :offset (getf first :next-offset) fields))))
          (test-assert (and (= 64 (length (getf first :items)))
                            (equal (getf first :revision) (getf next :revision))
                            (equal (mapcar #'name (getf next :items)) '("(page.item64)"))
                            (null (getf next :next-offset)))
                       "Completion offsets count matches after cursor and case filtering."))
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
