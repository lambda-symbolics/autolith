(in-package #:autolith)

;;;; -- Channel Deletion Tests --

(-> channel-deletion-tests--subscribe (world-mux-connection list &key (:fields list) (:topics list)
                                                            (:close-function (option function))
                                                            (:event-function (option function))) world-mux-route)
(defun channel-deletion-tests--subscribe (connection opened &key fields topics close-function event-function)
  "Subscribe to the exact incarnation returned in OPENED."
  (world-mux-subscribe connection :channel-id     (getf opened :channel-id)
                                  :topics         (if (getf fields :approves-p)
                                                      (append topics *application-interaction-topics*)
                                                      topics)
                                  :fields         (list* :incarnation (getf opened :incarnation) fields)
                                  :close-function close-function
                                  :event-function event-function))

(-> channel-deletion-tests--call (world-mux-route keyword &optional list) list)
(defun channel-deletion-tests--call (route method &optional fields)
  "Send METHOD on the exact native channel route."
  (world-mux-call (world-mux-route-connection route) method :route     route
                                                           :channel-id (world-mux-route-channel-id route)
                                                           :fields     fields))

(-> channel-deletion-tests--error (function) (option world-mux-request-error))
(defun channel-deletion-tests--error (function)
  "Return the native refusal received by FUNCTION, or NIL if the request succeeds."
  (handler-case (progn (funcall function) nil)
    (world-mux-request-error (condition) condition)))

(-> channel-deletion-tests--confirmation (list) list)
(defun channel-deletion-tests--confirmation (scope)
  "Return the mutation fields from a resolved SCOPE."
  (list :source   (getf scope :source)
        :target   (getf scope :target)
        :channels (getf scope :channels)))

(-> test-delete-channel-targets () null)
(defun test-delete-channel-targets ()
  "Test raw Delete refusal and durable removal of an unrelated channel."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests--persisted-conversation configuration "delete-source" 1000)
     (world-tests--persisted-conversation configuration "delete-other-one" 1001)
     (world-tests--persisted-conversation configuration "delete-other-two" 1002)
     (let ((opened (world-server-open server '(:channel "delete-source")))
           (events (make-deque))
           (lock   (make-lock "Delete test events")))
       (world-server-tests--call-with-mux
        server
        (lambda (connection)
          (let ((route (channel-deletion-tests--subscribe
                        connection opened :fields '(:approves-p t) :topics '(:work-finished)
                                          :event-function (lambda (event)
                                                            (with-lock-held (lock)
                                                              (deque-push-back events (getf (rest event) :data)))))))
            (test-assert (find "delete" (getf (channel-deletion-tests--call route ':operations) :items)
                               :key (lambda (row) (getf row :name)) :test #'equal)
                         "The server catalogue advertises the canonical command.")
            (dolist (target '("delete-other" "no-such-channel" "inbox"))
              (test-assert (channel-deletion-tests--error
                            (lambda () (channel-deletion-tests--call route ':resolve-channel-deletion (list :target target))))
                           "Deletion cannot resolve an ambiguous, unknown or protected target."))
            (let* ((scope   (channel-deletion-tests--call route ':resolve-channel-deletion '(:target "delete-other-o")))
                   (receipt (channel-deletion-tests--call route ':delete-channel
                                                          (channel-deletion-tests--confirmation scope))))
              (test-assert (and (eq (getf receipt :status) ':deleted)
                                (equal "delete-source" (getf receipt :source))
                                (equal "delete-other-one" (getf receipt :target))
                                (non-empty-string-p (getf receipt :operation-id))
                                (not (get-properties receipt '(:destination))))
                           "The receipt identifies the unrelated deletion without a destination.")
              (let ((world (world-load configuration)))
                (test-assert (and (not (world-channel-find world "delete-other-one"))
                                  (world-channel-find world "delete-other-two")
                                  (equal "delete-source" (getf (channel-deletion-tests--call route ':state) :session-id)))
                             "Only the selected channel is removed, and the source route can still query state.")))
            (dolist (fields '((:operation "delete" :arguments ("delete-other-two"))
                              (:input "(delete \"delete-other-two\")")))
              (let ((refusal (channel-deletion-tests--error
                              (lambda () (channel-deletion-tests--call route ':invoke fields)))))
                (test-assert (and refusal (eq (world-mux-request-error-code refusal) ':invalid-arguments))
                             "Raw named and source invocations receive immediate physical refusals.")))
            (let* ((reply      (channel-deletion-tests--call route ':evaluate '(:source "(delete \"delete-other-two\")")))
                   (submission (getf reply :submission-id)))
              (test-assert (and submission
                                (task-tests--wait-until
                                 (lambda ()
                                   (with-lock-held (lock)
                                     (loop until (deque-empty-p events)
                                           for data = (deque-pop-front events)
                                           thereis (equal submission (getf data :submission-id)))))
                                 10))
                           "Standalone Lisp settles on the exact source route.")
              (test-assert (world-channel-find (world-load configuration) "delete-other-two")
                           "None of the refused paths removes the other channel.")
              (test-assert (getf (channel-deletion-tests--call route ':invoke '(:input "(status)")) :submission-id)
                           "The source still admits commands after standalone Lisp attempts Delete."))))
        :capabilities '(:approvals)))))
  nil)

(-> test-terminal-delete-confirmation () null)
(defun test-terminal-delete-confirmation ()
  "Test that the terminal defaults to Cancel and follows the inbox only after Delete."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests--persisted-conversation configuration "terminal-delete" 1000)
     (let ((source "terminal-delete")
           (inbox  (world-tests--inbox configuration)))
       (world-server-open server (list :channel source))
       (world-server-tests--call-with-terminal-client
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
              (test-assert (task-tests--wait-until #'picker-p 10)
                           "The terminal asks for confirmation before submitting Delete.")
              (test-assert (world-channel-find (world-load configuration) source)
                           "The channel is durable while confirmation is unanswered.")
              (funcall type-event ':submit)
              (test-assert (task-tests--wait-until (lambda () (not (picker-p))) 10)
                           "Submit on the initial choice dismisses the picker.")
              (test-assert (world-channel-find (world-load configuration) source)
                           "The default choice does not delete the channel.")
              (ask)
              (test-assert (task-tests--wait-until #'picker-p 10)
                           "The exact source can still ask for Delete.")
              (funcall type-event ':down)
              (funcall type-event ':submit)
              (multiple-value-bind (exit ended-p) (funcall await-exit)
                (test-assert (and ended-p (equal exit (list ':deleted-switch :session-id inbox)))
                             "Explicit Delete follows the destination in the physical receipt."))
              (test-assert (not (world-channel-find (world-load configuration) source))
                           "The confirmed channel was removed from durable state."))))))))
  nil)

(-> test-delete-channel-hosted () null)
(defun test-delete-channel-hosted ()
  "Test headless current and ancestor Delete with no interaction capability."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests--persisted-conversation configuration "delete-current" 1000)
     (world-tests--persisted-conversation configuration "delete-root" 1001)
     (world-tests--child-conversation configuration "delete-child" :root "delete-root" :parent "delete-root"
                                                                    :name "delete-helper" :created-at 1002)
     (let ((inbox (channel-identifier (world-inbox-channel (world-load configuration)))))
       (world-server-tests--call-with-mux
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
                     (route  (channel-deletion-tests--subscribe
                               connection opened :close-function (lambda (value)
                                                                   (setf reason value)
                                                                   (sb-thread:signal-semaphore closed))))
                     (scope  (channel-deletion-tests--call route ':resolve-channel-deletion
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
                                                               :fields (channel-deletion-tests--confirmation scope))))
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
                 (route  (channel-deletion-tests--subscribe connection opened)))
            (test-assert (equal inbox (getf (channel-deletion-tests--call route ':state) :session-id))
                         "The exact receipt destination can be attached.")))))))
  nil)

(-> test-delete-channel-hosted-refusals () null)
(defun test-delete-channel-hosted-refusals ()
  "Test a watch route, stale scope, and active route and work guards."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests--persisted-conversation configuration "delete-guard" 1000)
     (let ((opened (world-server-open server '(:channel "delete-guard"))))
        (world-server-tests--call-with-mux
         server
         (lambda (connection)
           (let* ((route (channel-deletion-tests--subscribe connection opened :fields '(:watches-p t)))
                  (scope (channel-deletion-tests--call route ':resolve-channel-deletion))
                  (error (channel-deletion-tests--error
                          (lambda () (channel-deletion-tests--call route ':delete-channel
                                                                    (channel-deletion-tests--confirmation scope))))))
             (test-assert (and error (eq (world-mux-request-error-code error) ':permission-denied)
                               (world-channel-find (world-load configuration) "delete-guard"))
                          "A watch subscription cannot remove the source."))))
       (world-server-tests--call-with-mux
        server
        (lambda (connection)
          (let* ((route      (channel-deletion-tests--subscribe connection opened :fields '(:approves-p t)))
                 (scope      (channel-deletion-tests--confirmation
                              (channel-deletion-tests--call route ':resolve-channel-deletion)))
                 (controller (application-input-controller
                              (world-host-application (world-server--find-host server "delete-guard")))))
            (flet ((check-conflict (fields)
                     "Require a conflict and verify that the source route can still report state."
                     (let ((error (channel-deletion-tests--error
                                   (lambda () (channel-deletion-tests--call route ':delete-channel fields)))))
                       (test-assert (and error (eq (world-mux-request-error-code error) ':conflict)
                                         (equal "delete-guard" (getf (channel-deletion-tests--call route ':state) :session-id)))
                                    "The guard refuses before retiring the exact source route."))))
              (let ((watch (channel-deletion-tests--subscribe connection opened :fields '(:watches-p t))))
                (unwind-protect (check-conflict scope)
                  (world-mux-unsubscribe watch)))
              (test-input-controller-begin-external-work controller)
              (unwind-protect (check-conflict scope)
                (test-input-controller-finish-external-work controller))
              (world-tests--child-conversation configuration "delete-new-child" :root "delete-guard" :parent "delete-guard"
                                                                                :name "new-child" :created-at 1001)
              (check-conflict scope)
              (let ((world (world-load configuration)))
                (test-assert (and (world-channel-find world "delete-guard")
                                  (world-channel-find world "delete-new-child"))
                             "A new descendant invalidates the resolved scope without deleting either channel.")))))
        :capabilities '(:approvals)))))
  nil)

(-> test-delete-channel-commit-boundary () null)
(defun test-delete-channel-commit-boundary ()
  "Test the physical refusal before publication and the receipt after publication despite cleanup failure."
  (world-server-tests--call
   (lambda (server configuration root)
     (declare (ignore root))
     (world-tests--persisted-conversation configuration "commit-delete" 1000)
     (let* ((source "commit-delete")
            (opened (world-server-open server (list :channel source)))
            (inbox  (world-tests--inbox configuration)))
       (world-server-tests--call-with-mux
        server
        (lambda (connection)
          (let* ((route (channel-deletion-tests--subscribe connection opened :fields '(:approves-p t)))
                 (scope (channel-deletion-tests--confirmation (channel-deletion-tests--call route ':resolve-channel-deletion))))
            (test-call-with-function-replacements
             (list (list 'world-channels-delete
                         (lambda (&rest arguments)
                           (declare (ignore arguments))
                           (error 'task-error :message "Private preparation detail."))))
             (lambda ()
               (let* ((ticket    (world-mux-begin-call connection ':delete-channel :channel-id source :route route :fields scope))
                      (error     (channel-deletion-tests--error (lambda () (world-mux-await-call connection ticket))))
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
                   (route    (channel-deletion-tests--subscribe connection reopened :fields '(:approves-p t))))
              (test-assert (equal source (getf (channel-deletion-tests--call route ':state) :session-id))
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
                         (uiop:directory-files (channel--removal-root configuration) "*.sexp"))
                    "Publication removes the channel and retains the work needed for recovery.")
       (channel-remove-recover configuration)
       (test-assert (and (not (world-channel-find (world-load configuration) source))
                         (not (uiop:directory-files (channel--removal-root configuration) "*.sexp")))
                    "Recovery finishes cleanup without restoring the deleted channel."))))
  nil)
