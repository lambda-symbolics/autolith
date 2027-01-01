(in-package #:autolith)

;;;; -- Channel Deletion Tests --

(-> channel-deletion-tests/subscribe
    (world-mux-connection list &key (:fields list) (:close-function (option function))) world-mux-route)
(defun channel-deletion-tests/subscribe (connection opened &key fields close-function)
  "Subscribe to the exact incarnation returned in OPENED."
  (world-mux-subscribe connection :channel-id     (getf opened :channel-id)
                                  :topics         (when (getf fields :approves-p)
                                                    *application-interaction-topics*)
                                  :fields         (list* :incarnation (getf opened :incarnation) fields)
                                  :close-function close-function))

(-> channel-deletion-tests/call (world-mux-route keyword &optional list) list)
(defun channel-deletion-tests/call (route method &optional fields)
  "Send METHOD on the exact native channel route."
  (world-mux-call (world-mux-route-connection route) method :route     route
                                                           :channel-id (world-mux-route-channel-id route)
                                                           :fields     fields))

(-> channel-deletion-tests/error (function) (option world-mux-request-error))
(defun channel-deletion-tests/error (function)
  "Return the native refusal received by FUNCTION, or NIL if the request succeeds."
  (handler-case (progn (funcall function) nil)
    (world-mux-request-error (condition) condition)))

(-> channel-deletion-tests/fields (list) list)
(defun channel-deletion-tests/fields (scope)
  "Return the mutation fields from a resolved SCOPE."
  (list :source   (getf scope :source)
        :target   (getf scope :target)
        :channels (getf scope :channels)))

(-> test-delete-channel-targets () null)
(defun test-delete-channel-targets ()
  "Test the durable removal of an unrelated channel."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests/persisted-conversation configuration "delete-source" 1000)
     (world-tests/persisted-conversation configuration "delete-other-one" 1001)
     (world-tests/persisted-conversation configuration "delete-other-two" 1002)
     (let ((opened (world-server-open server '(:channel "delete-source"))))
       (world-server-tests/call-with-mux
        server
        (lambda (connection)
          (let ((route (channel-deletion-tests/subscribe connection opened :fields '(:approves-p t))))
            (test-assert (find "delete" (getf (channel-deletion-tests/call route ':operations) :items)
                               :key (lambda (row) (getf row :name)) :test #'equal)
                         "The server catalogue advertises the canonical command.")
            (dolist (target '("delete-other" "no-such-channel" "inbox"))
              (test-assert (channel-deletion-tests/error
                            (lambda () (channel-deletion-tests/call route ':resolve-channel-deletion (list :target target))))
                           "Deletion cannot resolve an ambiguous, unknown or protected target."))
            (let* ((scope   (channel-deletion-tests/call route ':resolve-channel-deletion '(:target "delete-other-o")))
                   (receipt (channel-deletion-tests/call route ':delete-channel
                                                          (channel-deletion-tests/fields scope))))
              (test-assert (and (eq (getf receipt :status) ':deleted)
                                (equal "delete-source" (getf receipt :source))
                                (equal "delete-other-one" (getf receipt :target))
                                (non-empty-string-p (getf receipt :operation-id))
                                (not (get-properties receipt '(:destination))))
                           "The receipt identifies the unrelated deletion without a destination.")
              (let ((world (world-load configuration)))
                (test-assert (and (not (world-channel-find world "delete-other-one"))
                                  (world-channel-find world "delete-other-two")
                                  (equal "delete-source" (getf (channel-deletion-tests/call route ':state) :session-id)))
                             "Only the selected channel is removed, and the source route can still query state.")))))
        :capabilities '(:approvals)))))
  nil)

(-> test-terminal-delete-scope () null)
(defun test-terminal-delete-scope ()
  "Test that you can page through the affected channels without selecting them."
  (let* ((terminal (make-instance 'recording-terminal :columns 80 :rows 10))
         (ui       (terminal-ui-create :terminal terminal :editor (line-editor-create)))
         (view     (make-instance 'channel-view :connection (make-world-mux-connection)
                                                :identifier "parent" :topics nil :read-only-p nil))
         (channels (cons "parent" (loop for index from 1 to 7 collect (format nil "child-~D" index))))
         (events   '(:page-down :page-up :submit)))
    (setf (channel-view-ui view) ui
          (channel-view-interactions view) (channel-view-interactions-create ui #'error))
    (flet ((step-dialog (target)
             "Check the visible page and send the next event to TARGET."
             (let ((event (pop events)))
               (assert event)
               (test-assert (= 2 (length (selector-items (terminal-ui-selector ui))))
                            "Only Cancel and Delete are selectable.")
               (test-assert (some (lambda (row) (search (if (eq event ':page-up) "child-7" "child-1") row))
                                  (terminal-ui-fullscreen/frame ui nil))
                            "The first and last children are visible on their respective pages.")
               (channel-view/pick-event target event))
             nil))
      (test-call-with-function-replacements
       (list (list 'channel-view/step #'step-dialog))
       (lambda ()
         (test-assert (not (channel-view/confirm-delete view (list :target "parent" :channels channels)))
                      "Enter after paging cancels deletion."))))
    (test-assert (null events) "The dialog stayed open until Enter."))
  nil)

(-> test-terminal-delete-confirmation () null)
(defun test-terminal-delete-confirmation ()
  "Test Cancel and confirmed Delete on a fresh channel before its first message."
  (world-server-tests/call
   (lambda (server configuration root)
     (let* ((inbox        (channel-identifier (world-ensure-inbox configuration)))
            (source       (world-server-tests/call-with-mux
                           server (lambda (connection)
                                    (world-client-open connection
                                                       :directory (world-tests/workspace root "terminal-delete")
                                                       :new-p     t))))
            (host         (world-server/find-host server source))
            (conversation (application-conversation (world-host-application host)))
            (pathname     (conversation-pathname conversation)))
       (flet ((fresh-p ()
                "Return whether the hosted conversation has no durable record."
                (and (not (conversation-persisted-p conversation))
                     (not (conversation-storage-occupied-p pathname))
                     (not (world-channel-find (world-load configuration) source)))))
         (test-assert (fresh-p) "The new hosted channel has no conversation or world record.")
         (world-server-tests/call-with-terminal-client
          configuration source
          (lambda (type-event await-exit view)
            (let ((ui (channel-view-ui view)))
              (flet ((picker-p ()
                       "Return whether the terminal is asking for local confirmation."
                       (with-terminal-ui-locked (ui)
                         (not (null (terminal-ui-selector ui)))))
                     (ask ()
                       "Submit the literal Delete command through the terminal composer."
                       (funcall type-event '(:insert "(delete)"))
                       (funcall type-event ':submit)))
                (ask)
                (test-assert (task-tests/wait-until #'picker-p 10)
                             "The terminal asks for confirmation before submitting Delete.")
                (test-assert (fresh-p) "Resolving the confirmation does not persist the channel.")
                (funcall type-event ':submit)
                (test-assert (task-tests/wait-until (lambda () (not (picker-p))) 10)
                             "Submit on the initial choice dismisses the picker.")
                (test-assert (and (fresh-p) (eq host (world-server/find-host server source)))
                             "Cancel leaves the fresh channel hosted without persisting it.")
                (ask)
                (test-assert (task-tests/wait-until #'picker-p 10)
                             "The exact source can still ask for Delete.")
                (funcall type-event ':down)
                (funcall type-event ':submit)
                (multiple-value-bind (exit ended-p) (funcall await-exit)
                  (test-assert (and ended-p (equal exit (list ':deleted-switch :session-id inbox)))
                               "Explicit Delete follows the destination in the physical receipt."))))))
        (test-assert (and (not (world-channel-find (world-load configuration) source))
                          (not (conversation-storage-occupied-p pathname))
                          (task-tests/wait-until (lambda () (not (world-server/find-host server source))) 10))
                     "The confirmed channel and its storage and host are removed.")
        (world-server-tests/call-with-mux
         server
         (lambda (connection)
           (let ((error (channel-deletion-tests/error
                         (lambda () (world-mux-call connection ':resolve :fields (list :designator source))))))
             (test-assert (and error (eq (world-mux-request-error-code error) ':not-found))
                          "The deleted channel no longer resolves in the catalogue."))))))))
  nil)

(-> test-delete-channel-hosted () null)
(defun test-delete-channel-hosted ()
  "Test headless current and ancestor Delete with no interaction capability."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests/persisted-conversation configuration "delete-current" 1000)
     (world-tests/persisted-conversation configuration "delete-root" 1001)
     (world-tests/child-conversation configuration "delete-child" :root "delete-root" :parent "delete-root"
                                                                    :name "delete-helper" :created-at 1002)
     (let ((inbox (channel-identifier (world-inbox-channel (world-load configuration)))))
       (world-server-tests/call-with-mux
        server
        (lambda (connection)
           ;; A world feed on the same connection receives the host-state change.
           (world-mux-subscribe connection :topics '(:world-changed))
          (dolist (row '(("delete-current" nil ("delete-current"))
                         ("delete-child" "delete-root" ("delete-root" "delete-child"))))
            (destructuring-bind (source designator expected) row
              (let* ((opened (world-server-open server (list :channel source)))
                     (ready  (sb-thread:make-semaphore))
                     (resume (sb-thread:make-semaphore))
                     (closed (sb-thread:make-semaphore))
                     (reason nil)
                     (delete (symbol-function 'world-channels-delete))
                     (route  (channel-deletion-tests/subscribe
                               connection opened :close-function (lambda (value)
                                                                   (setf reason value)
                                                                   (sb-thread:signal-semaphore closed))))
                     (scope  (channel-deletion-tests/call route ':resolve-channel-deletion
                                                            (when designator (list :target designator)))))
                (test-assert (and (equal source (getf scope :source))
                                  (equal (first expected) (getf scope :target))
                                  (equal expected (getf scope :channels)))
                             "Resolution names the exact ordered durable subtree.")
                (test-call-with-function-replacements
                 (list (list 'world-channels-delete
                             (lambda (configuration ids &rest arguments)
                               (sb-thread:signal-semaphore ready)
                               (unless (sb-thread:wait-on-semaphore resume :timeout 15)
                                 (error 'configuration-error :message "The fixture did not release deletion."))
                               (apply delete configuration ids arguments))))
                 (lambda ()
                   (let ((ticket (world-mux-begin-call
                                  connection ':delete-channel :channel-id source :route route
                                                               :fields (channel-deletion-tests/fields scope))))
                     (unwind-protect
                          (progn
                            (test-assert (sb-thread:wait-on-semaphore ready :timeout 10)
                                         "The server reaches durable deletion.")
                            (test-assert (and (sb-thread:wait-on-semaphore closed :timeout 5)
                                              (consp reason) (eq (getf reason :reason) ':deletion-pending)
                                              (equal (getf (getf reason :data) :operation-id) (world-mux-ticket-operation-id ticket)))
                                         "The submitting route closes with the exact pending operation ID before deletion.")
                            (test-assert (every (lambda (id) (world-channel-find (world-load configuration) id)) expected)
                                         "The provisional close is not durable success."))
                       (sb-thread:signal-semaphore resume))
                     (test-assert (equal (world-mux-await-call connection ticket)
                                         (list :status ':deleted :source source :target (first expected)
                                               :operation-id (world-mux-ticket-operation-id ticket) :destination inbox))
                                  "The physical receipt reports the completed deletion and exact inbox."))))
                (test-assert (notany (lambda (id) (world-channel-find (world-load configuration) id)) expected)
                             "The receipt arrives after the exact scope disappears from durable state."))))
          (let* ((opened (world-server-open server (list :channel inbox)))
                 (route  (channel-deletion-tests/subscribe connection opened)))
            (test-assert (equal inbox (getf (channel-deletion-tests/call route ':state) :session-id))
                         "The exact receipt destination can be attached.")))))))
  nil)

(-> test-delete-channel-hosted-refusals () null)
(defun test-delete-channel-hosted-refusals ()
  "Test fresh and recorded channel deletion refusals and their retained state."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests/persisted-conversation configuration "delete-guard" 1000)
     (let ((opened (world-server-open server '(:channel "delete-guard"))))
        (world-server-tests/call-with-mux
         server
         (lambda (connection)
           (let* ((route (channel-deletion-tests/subscribe connection opened :fields '(:watches-p t)))
                  (scope (channel-deletion-tests/call route ':resolve-channel-deletion))
                  (error (channel-deletion-tests/error
                          (lambda () (channel-deletion-tests/call route ':delete-channel
                                                                    (channel-deletion-tests/fields scope))))))
             (test-assert (and error (eq (world-mux-request-error-code error) ':permission-denied)
                               (world-channel-find (world-load configuration) "delete-guard"))
                          "A watch subscription cannot remove the source."))))
       (world-server-tests/call-with-mux
        server
        (lambda (connection)
          (let* ((route      (channel-deletion-tests/subscribe connection opened :fields '(:approves-p t)))
                 (scope      (channel-deletion-tests/fields
                              (channel-deletion-tests/call route ':resolve-channel-deletion)))
                 (controller (application-input-controller
                              (world-host-application (world-server/find-host server "delete-guard")))))
            (flet ((check-conflict (fields)
                     "Require a conflict and verify that the source route can still report state."
                     (let ((error (channel-deletion-tests/error
                                   (lambda () (channel-deletion-tests/call route ':delete-channel fields)))))
                       (test-assert (and error (eq (world-mux-request-error-code error) ':conflict)
                                         (equal "delete-guard" (getf (channel-deletion-tests/call route ':state) :session-id)))
                                    "The guard refuses before retiring the exact source route."))))
              (let ((watch (channel-deletion-tests/subscribe connection opened :fields '(:watches-p t))))
                (unwind-protect (check-conflict scope)
                  (world-mux-unsubscribe watch)))
              (test-input-controller-begin-external-work controller)
              (unwind-protect (check-conflict scope)
                (test-input-controller-finish-external-work controller))
              (world-tests/child-conversation configuration "delete-new-child" :root "delete-guard" :parent "delete-guard"
                                                                                :name "new-child" :created-at 1001)
              (check-conflict scope)
              (let ((world (world-load configuration)))
                (test-assert (and (world-channel-find world "delete-guard")
                                  (world-channel-find world "delete-new-child"))
                             "A new descendant invalidates the resolved scope without deleting either channel.")))))
        :capabilities '(:approvals)))))
  (world-server-tests/call
   (lambda (server configuration root)
     (let* ((opened       (world-server-open server (list :directory (world-tests/workspace root "fresh-delete-guards")
                                                           :new-p    t)))
            (source       (getf opened :channel-id))
            (host         (world-server/find-host server source))
            (application  (world-host-application host))
            (conversation (application-conversation application))
            (pathname     (conversation-pathname conversation))
            (controller   (application-input-controller application)))
       (flet ((fresh-p ()
                "Return whether the live source has no durable conversation or world record."
                (and (not (conversation-persisted-p conversation))
                     (not (conversation-storage-occupied-p pathname))
                     (not (world-channel-find (world-load configuration) source)))))
         (world-server-tests/call-with-mux
          server
          (lambda (connection)
            (let* ((route    (channel-deletion-tests/subscribe connection opened :fields '(:approves-p t)))
                   (implicit (channel-deletion-tests/call route ':resolve-channel-deletion))
                   (explicit (channel-deletion-tests/call route ':resolve-channel-deletion (list :target source)))
                   (scope    (channel-deletion-tests/fields implicit)))
              (test-assert (and (equal implicit explicit)
                                (equal scope (list :source source :target source :channels (list source)))
                                (fresh-p))
                           "Implicit and exact-ID previews identify the fresh singleton without writing.")
              (let* ((watch (channel-deletion-tests/subscribe connection opened :fields '(:watches-p t)))
                     (error (channel-deletion-tests/error
                             (lambda () (channel-deletion-tests/call watch ':delete-channel scope)))))
                (unwind-protect
                     (test-assert (and error (eq (world-mux-request-error-code error) ':permission-denied)
                                       (fresh-p))
                                  "A watch route cannot promote or delete a fresh source.")
                  (world-mux-unsubscribe watch)))
              (let ((error (channel-deletion-tests/error
                            (lambda () (channel-deletion-tests/call route ':delete-channel scope)))))
                (test-assert (and error (eq (world-mux-request-error-code error) ':conflict)
                                  (fresh-p) (eq host (world-server/find-host server source)))
                             "A missing inbox refuses before promotion and leaves the host live."))
              (world-ensure-inbox configuration)
              (test-call-with-function-replacements
               (list (list 'world-register-conversation
                           (lambda (&rest arguments)
                             (declare (ignore arguments))
                             (error 'task-error :message "Injected registration failure."))))
               (lambda ()
                 (let ((error (channel-deletion-tests/error
                               (lambda () (channel-deletion-tests/call route ':delete-channel scope)))))
                   (test-assert (and error (eq (world-mux-request-error-code error) ':conflict)
                                     (getf (world-mux-request-error-details error) :source-available-p)
                                     (conversation-persisted-p conversation)
                                     (not (world-channel-find (world-load configuration) source))
                                     (eq host (world-server/find-host server source))
                                     (world-host-live-p host))
                                "Registration failure preserves the persisted source and reports its live host."))))
              (conversation-append-user-message conversation "Keep this work.")
              (let ((watch (channel-deletion-tests/subscribe connection opened :fields '(:watches-p t))))
                (unwind-protect
                     (let ((error (channel-deletion-tests/error
                                   (lambda () (channel-deletion-tests/call route ':delete-channel scope)))))
                       (test-assert (and error (eq (world-mux-request-error-code error) ':conflict)
                                         (world-channel-find (world-load configuration) source)
                                         (eq host (world-server/find-host server source)))
                                    "A second attachment refuses deletion after promotion and keeps the host."))
                  (world-mux-unsubscribe watch)))
              (test-assert (test-input-controller-begin-external-work controller)
                           "The fixture starts external work on the fresh host.")
              (unwind-protect
                   (let ((error (channel-deletion-tests/error
                                 (lambda () (channel-deletion-tests/call route ':delete-channel scope)))))
                     (test-assert (and error (eq (world-mux-request-error-code error) ':conflict)
                                       (eq host (world-server/find-host server source))
                                       (equal source (getf (channel-deletion-tests/call route ':state) :session-id)))
                                  "Active work refuses deletion without retiring the source route."))
                (test-input-controller-finish-external-work controller))
              (let* ((reloaded (conversation-load-by-id configuration source))
                     (items    (conversation-input-items reloaded)))
                (test-assert (and (= (length items) 1)
                                  (equal "Keep this work."
                                         (json-get (aref (json-get (first items) "content") 0) "text")))
                             "The message that arrived after refusal remains in durable storage."))))
          :capabilities '(:approvals))))))
  nil)

(-> test-delete-channel-commit-boundary () null)
(defun test-delete-channel-commit-boundary ()
  "Test the physical refusal before publication and the receipt after publication despite cleanup failure."
  (world-server-tests/call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests/persisted-conversation configuration "commit-delete" 1000)
     (let* ((source "commit-delete")
            (opened (world-server-open server (list :channel source)))
            (inbox  (world-tests/inbox configuration)))
       (world-server-tests/call-with-mux
        server
        (lambda (connection)
          (let* ((route (channel-deletion-tests/subscribe connection opened :fields '(:approves-p t)))
                 (scope (channel-deletion-tests/fields (channel-deletion-tests/call route ':resolve-channel-deletion))))
            (test-call-with-function-replacements
             (list (list 'world-channels-delete
                         (lambda (&rest arguments)
                           (declare (ignore arguments))
                           (error 'task-error :message "Private preparation detail."))))
             (lambda ()
               (let* ((ticket    (world-mux-begin-call connection ':delete-channel :channel-id source :route route :fields scope))
                      (error     (channel-deletion-tests/error (lambda () (world-mux-await-call connection ticket))))
                      (reason    (with-lock-held ((world-mux-connection-lock connection))
                                   (world-mux-route-received-close-reason route)))
                      (operation (world-mux-ticket-operation-id ticket)))
                 (test-assert (and (eq (getf reason :reason) ':deletion-pending)
                                   (equal (getf (getf reason :data) :operation-id) operation)
                                   error (eq (world-mux-request-error-code error) ':conflict)
                                   (equal (world-mux-request-error-details error)
                                          (list :operation-id operation :source source :source-available-p t))
                                   (not (search "Private preparation detail" (princ-to-string error))))
                              "A precommit failure after pending close names only the exact recoverable source."))))
            (let* ((reopened (world-server-open server (list :channel source)))
                   (route    (channel-deletion-tests/subscribe connection reopened :fields '(:approves-p t))))
              (test-assert (equal source (getf (channel-deletion-tests/call route ':state) :session-id))
                           "The exact source can be reopened after refusal.")
              (test-call-with-function-replacements
               (list (list 'task-worktree-discard
                           (lambda (&rest arguments)
                             (declare (ignore arguments))
                             (error 'task-error :message "Injected cleanup failure."))))
               (lambda ()
                 (let* ((ticket  (world-mux-begin-call connection ':delete-channel :channel-id source :route route :fields scope))
                        (receipt (world-mux-await-call connection ticket)))
                   (test-assert (equal receipt (list :status ':deleted :source source :target source
                                                    :operation-id (world-mux-ticket-operation-id ticket) :destination inbox))
                                "The physical success receipt includes the exact inbox despite failed cleanup.")))))))
        :capabilities '(:approvals))
       (test-assert (and (not (world-channel-find (world-load configuration) source))
                         (uiop:directory-files (channel/removal-root configuration) "*.sexp"))
                    "Publication removes the channel and retains the work needed for recovery.")
       (channel-remove-recover configuration)
       (test-assert (and (not (world-channel-find (world-load configuration) source))
                         (not (uiop:directory-files (channel/removal-root configuration) "*.sexp")))
                    "Recovery finishes cleanup without restoring the deleted channel."))))
  nil)
