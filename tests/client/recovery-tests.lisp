(in-package #:autolith)

;;;; -- Client Recovery Tests --

(-> client-recovery-tests--call (function) null)
(defun client-recovery-tests--call (function)
  "Call FUNCTION with the connection, identifier and target of a live test channel."
  (with-test-configuration (configuration root)
    (let ((configuration (configuration-copy configuration :working-directory root))
          (channel       "client-recovery"))
      (world-tests--persisted-conversation configuration channel 1000)
      (onboarding-state-record configuration (onboarding-pages configuration) ':completed)
      (world-server-tests--call-with-server
       configuration
       (lambda (server)
         (let ((connection (world-mux-connect (world-server-locator server)
                                              :capabilities '(:approvals :evaluation))))
           (unwind-protect
                (multiple-value-bind (identifier started-p incarnation)
                    (world-client-open connection :channel channel)
                  (declare (ignore started-p))
                  (funcall function connection identifier
                           (world-server-channel-target server identifier :incarnation incarnation)))
             (world-mux-close connection)))))))
  nil)

(-> client-recovery-tests--request-error (function) (option keyword))
(defun client-recovery-tests--request-error (function)
  "Call FUNCTION and return the public code of a refused request, or NIL on success."
  (handler-case (progn (funcall function) nil)
    (world-mux-request-error (condition)
      (world-mux-request-error-code condition))))

(-> client-recovery-tests--record-texts (list) list)
(defun client-recovery-tests--record-texts (records)
  "Extract the visible text of each transcript record in order."
  (mapcar (lambda (record) (application-client-data-text (getf record :data))) records))

(-> client-recovery-tests--append-results (conversation) null)
(defun client-recovery-tests--append-results (conversation)
  "Append tool results to CONVERSATION with distinct visible and private fields."
  (conversation-append-tool-result
   conversation "split"
   :tool-name "shell.run" :output (format nil "αβ~%bad")
   :details   '(:output-streams ((:stream :stdout :head "α" :tail "β" :omitted-bytes 42 :reference "private")
                                 (:stream :stderr :head "bad" :tail "" :omitted-bytes 0))
                :shell-logs ("private-log") :capture-diagnostic "private-diagnostic"))
  (conversation-append-tool-result
   conversation "edit"
   :tool-name "resource.edit" :output "edited" :success-p t
   :details   '(:resource-edit (:delimiter-warning-p t :summary "private")))
  (conversation-append-tool-result
   conversation "failure"
   :tool-name "lisp.eval" :output (format nil "Error~%~%Backtrace:~%frame")
   :details   '(:evaluation (:backtrace "frame" :output "private")))
  (conversation-append-tool-result
   conversation "hidden"
   :tool-name "lisp.eval" :output "failed"
   :details   '(:evaluation (:backtrace "private")))
  (conversation-append-tool-result
   conversation "mismatch"
   :tool-name "shell.run" :output "redacted"
   :details   '(:output-streams ((:stream :combined :head "private" :tail "" :omitted-bytes 0))))
  (conversation-append-tool-result
   conversation "nested"
   :tool-name "procedure.example" :output "value" :success-p t
   :details   '(:shell-calls ((:details (:shell-logs ("private"))))))
  nil)

(-> client-recovery-tests--results (list) list)
(defun client-recovery-tests--results (records)
  "Return the tool results in RECORDS in transcript order."
  (loop for record in records when (eq (getf record :kind) ':tool-result) collect (getf record :data)))

(-> client-recovery-tests--mentions (list) list)
(defun client-recovery-tests--mentions (records)
  "Collect the mention bindings of annotated records in transcript order."
  (loop for record in records
        for mentions = (getf (getf record :data) :mentions)
        when mentions collect mentions))

(-> client-recovery-tests--register-child (world-mux-connection configuration conversation) null)
(defun client-recovery-tests--register-child (connection configuration child)
  "Register CHILD and check the relayed change on CONNECTION."
  (multiple-value-bind (route cut) (world-mux-subscribe connection :topics '(:world-changed))
    (world-mux-unsubscribe route)
    ;; A separate client process has no local listeners.
    (let ((*world-change-listeners* nil))
      (world-register-conversation configuration child))
    (let ((changed-p nil))
      (world-mux-unsubscribe
       (world-mux-subscribe
        connection :topics '(:world-changed) :epoch (getf cut :epoch) :cursor (getf cut :cursor)
        :event-function
        (lambda (event)
          (let ((domains (getf (getf (rest event) :data) :domains)))
            (when (and (member ':catalogue domains) (member ':inbox domains))
              (setf changed-p t))))))
      (test-assert changed-p "The sidebar event includes the catalogue and inbox changes.")))
  nil)

(-> client-recovery-tests--notices (list list) null)
(defun client-recovery-tests--notices (live replay)
  "Test that the colors and clickable fact references survive a reset."
  (let* ((terminal (make-instance 'recording-terminal :columns 120 :rows 20 :styled-p t))
         (notices  (loop for record in replay when (eq (getf record :kind) ':notice) collect record)))
    (test-assert (and (equal notices (subseq live 0 3))
                      (not (search "private" (prin1-to-string notices))))
                 "The live and replayed notices contain the same public data.")
    (with-terminal-ui (ui (terminal-ui-create :terminal terminal))
      (terminal-ui-connect-transcript-actions ui)
      (terminal-channel-records-reset (terminal-channel-records-create ui) notices nil)
      (let* ((viewport (terminal-ui-viewport ui))
             (facts    (clinedi:transcript-viewport-row-display viewport 0))
             (cache    (loop for index below (clinedi:transcript-viewport-row-count viewport)
                             for row = (clinedi:transcript-viewport-row-display viewport index)
                             when (search (terminal-style-sequence ':failure) row) return row))
             (column   (search "m-12345" (clinedi:transcript-viewport-row-text viewport 0))))
        (test-assert (and (search (terminal-style-sequence ':notice) facts)
                          (not (search (terminal-style-sequence ':strong) facts))
                          cache (search (terminal-style-sequence ':notice) cache))
                     "The fact count uses the notice color and the cache warning has a distinct failure marker.")
        (test-assert column "The related fact is visible.")
        (when column
          (terminal-ui-process-event ui (list ':click (1+ column) 1))
          (terminal-ui-process-event ui (list ':release (1+ column) 1))
          (test-assert (string= "(fact \"m-12345\")" (line-editor-text (terminal-ui-editor ui)))
                       "Clicking the identifier inserts the full lookup.")))))
  nil)

(-> test-client-route-transcript-recovery () null)
(defun test-client-route-transcript-recovery ()
  "Test that history honors the cut, live delivery follows it, and reattachment can resume or reset."
  (client-recovery-tests--call
   (lambda (connection channel target)
     (let* ((application  (world-channel-target-application target))
            (conversation (application-conversation application))
            (human        (world-human-participant (world-load (application-configuration application))))
            (label        (format nil "@~A" (participant-name human)))
            (mention-text (format nil "~A and ~A, @unknown-participant" label label))
            (bindings     (list (list (list :label label :participant-id (participant-identifier human)))))
            (fields       (list :incarnation (world-channel-target-incarnation target) :watches-p t))
            (notice-text  (document-text (application--related-facts-notice 1 :ids '("m-12345"))))
            (cache-notice (application--prompt-cache-miss-notice
                           '(:cached-tokens 10 :prompt-tokens 100 :lost-tokens 80)))
            (cache-text   (document-text cache-notice))
            (delivered    (sb-thread:make-semaphore))
            (prepared     nil)
            (live         nil)
            (replayed     nil)
            (epoch        nil)
            (cursor       nil))
       (multiple-value-bind (route cut)
           (world-mux-subscribe
            connection :channel-id channel :topics '(:transcript) :fields fields
            :prepare-function
            (lambda (cut)
              (agent-observer-status (application-agent-observer application) ':related-facts
                                     '(:count 1 :ids ("m-12345") :facts ("private")))
              (application-side-status-present application "prompt-cache" cache-notice)
              (application-side-status-present application "other" (document-line cache-text))
              (client-recovery-tests--append-results conversation)
              (conversation-append-user-message conversation mention-text)
              (conversation-append-user-message conversation "After the cut")
              (setf prepared
                    (world-mux-call connection ':history :channel-id channel
                                    :fields                          (list :after nil :through-record-sequence
                                                                           (getf cut :record-sequence)))))
            :event-function
            (lambda (event)
              (let* ((envelope (rest event))
                     (records  (getf (getf envelope :data) :records))
                     (texts    (client-recovery-tests--record-texts records)))
                (setf live (append live records))
                (when (member "After the cut" texts :test #'equal)
                  (setf cursor (getf envelope :cursor))
                  (sb-thread:signal-semaphore delivered)))))
         (unwind-protect
              (let* ((snapshot (getf (getf cut :snapshot) :history))
                     (texts    (client-recovery-tests--record-texts (getf snapshot :records))))
                (test-assert (and (eq (getf cut :status) ':fresh)
                                  (member "hello from client-recovery" texts :test #'equal)
                                  (not (member notice-text texts :test #'equal))
                                  (not (member "After the cut" texts :test #'equal))
                                  (equal (client-recovery-tests--record-texts (getf prepared :records))
                                         '("hello from client-recovery")))
                             "The snapshot and bounded history exclude records published after the cut.")
                (unless (sb-thread:wait-on-semaphore delivered :timeout 5)
                  (error "The post-cut transcript was not delivered."))
                (setf epoch (getf cut :epoch))
                (let* ((results (client-recovery-tests--results live))
                       (history (world-mux-call connection ':history :channel-id channel :fields '(:after nil))))
                  (test-assert (and (equal (client-recovery-tests--record-texts live)
                                           (list notice-text cache-text cache-text (format nil "αβ~%bad") "edited"
                                                 (format nil "Error~%~%Backtrace:~%frame")
                                                 "failed" "redacted" "value" mention-text "After the cut"))
                                    (> cursor (getf cut :cursor)))
                               "The live notice precedes the durable results and message, each delivered once.")
                  (dolist (records (list live (getf history :records)))
                    (test-assert (equal (client-recovery-tests--mentions records) bindings)
                                 "Live delivery and history bind a repeated label once to its participant.")
                    (test-assert
                     (equal (loop for record in records
                                  when (and (eq (getf record :kind) ':notice)
                                            (eq (first (getf record :id)) ':durable))
                                    collect (getf (getf record :data) :level))
                            '(:error :info))
                     "Only the cache notice has error severity, even for identical text."))
                  (test-assert
                   (equal (mapcar (lambda (data) (getf data :details)) results)
                          '((:output-streams
                             ((:stream :stdout :head "α" :tail "β" :omitted-bytes 42)
                              (:stream :stderr :head "bad" :tail "" :omitted-bytes 0)))
                            (:resource-edit (:delimiter-warning-p t))
                            (:evaluation (:backtrace "frame"))
                            nil nil nil))
                   "The live results include only the visible sections and the delimiter warning.")
                  (test-assert (and (equal results (client-recovery-tests--results (getf history :records)))
                                    (not (search "private" (write-to-string results))))
                               "The history page and the live results agree and exclude private data.")))
           (world-mux-unsubscribe route)))
       (conversation-append-user-message conversation "While detached")
       (multiple-value-bind (route cut)
           (world-mux-subscribe
            connection :channel-id channel :topics '(:transcript) :fields fields :epoch epoch :cursor cursor
            :event-function (lambda (event)
                              (push (getf (rest event) :data) replayed)))
         (unwind-protect
              (test-assert (and (eq (getf cut :status) ':resumed)
                                (null (getf cut :snapshot))
                                (equal (mapcan (lambda (data)
                                                 (client-recovery-tests--record-texts (getf data :records)))
                                               (reverse replayed))
                                       '("While detached")))
                           "Same-epoch replay delivers only the missed record before attach returns.")
           (world-mux-unsubscribe route)))
       (multiple-value-bind (route cut)
           (world-mux-subscribe connection :channel-id channel :topics '(:transcript) :fields fields
                                           :epoch "old-client-epoch" :cursor cursor)
         (unwind-protect
              (let* ((page   (getf (getf cut :snapshot) :history))
                     (texts  (client-recovery-tests--record-texts (getf page :records)))
                     (before (position "hello from client-recovery" texts :test #'equal))
                     (notice (position notice-text texts :test #'equal))
                     (after  (position "After the cut" texts :test #'equal))
                     (missed (position "While detached" texts :test #'equal)))
                (client-recovery-tests--notices live (getf page :records))
                (test-assert (equal (client-recovery-tests--mentions (getf page :records)) bindings)
                             "The reset snapshot resolves the message against the current topology.")
                (test-assert (equal (client-recovery-tests--results live)
                                    (client-recovery-tests--results (getf page :records)))
                             "The reset snapshot includes the same tool results as live delivery.")
                (test-assert (and (eq (getf cut :status) ':reset-required)
                                  (equal (getf cut :epoch) epoch)
                                  before notice after missed (< before notice after missed))
                             "A foreign epoch returns a replacement snapshot in transcript order."))
           (world-mux-unsubscribe route)))
       (let* ((configuration (application-configuration application))
              (offline       (conversation-create configuration :parent-identifier channel :agent-name "peer"))
              (identifier    (conversation-identifier offline))
              (request       (list :summary mention-text :message (list :mentions '("delivery-id")))))
         (conversation-append-user-message offline "Delivery wrapper" :operation-request request)
         (flet ((history ()
                  "Read one record from the offline child."
                  (world-mux-call connection ':history :channel-id identifier :fields '(:limit 1)))

                (resolve-child ()
                  "Look up the child by the exact channel ID."
                  (world-mux-call connection ':resolve :fields (list :designator identifier))))
           (test-assert (eq ':not-found (client-recovery-tests--request-error #'history))
                        "History is unavailable before registration.")
           (test-assert (eq ':not-found (client-recovery-tests--request-error #'resolve-child))
                        "The child is absent from the catalogue before registration.")
           (client-recovery-tests--register-child connection configuration offline)
           (test-assert (equal (client-recovery-tests--mentions (getf (history) :records)) bindings)
                        "The offline message contains the mentions from the visible summary.")
           (test-assert (equal (getf (resolve-child) :channel-id) identifier)
                        "The catalogue includes the child after registration."))))))
  nil)

(-> client-recovery-tests--completions (channel-view application) null)
(defun client-recovery-tests--completions (view application)
  "Exercise operation menus and token previews in an attached composer."
  (let* ((ui      (channel-view-ui view))
         (editor  (terminal-ui-editor ui))
         (calls   nil)
         (preview nil)
         (fresh-p nil)
         (more-p  nil))
    (flet ((matches (text)
             (with-terminal-ui-locked (ui)
               (line-editor-set-text editor text :cursor (1- (length text)))
               (mapcar (lambda (item) (getf item :name)) (terminal-ui--reconcile-completions ui))))
           (complete (subscription method &rest fields)
             (declare (ignore subscription method))
             (push (getf fields :kind) calls)
             (when (and preview (eq (getf fields :kind) ':mention))
               (with-terminal-ui-locked (ui)
                 (test-assert (equal preview
                                     (mapcar #'terminal--spans-text
                                             (terminal-ui--completion-rows ui (terminal-columns (terminal-ui-terminal ui)))))
                              "The suggestion rows are visible while the next token lookup is pending.")))
             (case (getf fields :kind)
               (:mention
                (list :items (list (list :name (if fresh-p "@peer-new" "@peer")))))
               (:path
                (list :items  (list* (list :name (if fresh-p "peer-new.lisp" "peer.lisp"))
                                     (when (> (getf fields :limit) 64)
                                       (list (list :name "peer-next.lisp"))))
                      :more-p (and more-p (= (getf fields :limit) 64)))))))
      (test-call-with-function-replacements
       (list (list 'channel-subscription-call #'complete))
       (lambda ()
         (let ((names (matches "()")))
           (test-assert (and (member "(status)" names :test #'equal)
                             (not (member "(usage)" names :test #'equal))
                             (not (member "(permissions :ask)" names :test #'equal)))
                        "The first menu shows primary names."))
         (test-assert (and (member "(usage)" (matches "(Usa)") :test #'equal)
                           (member "(permissions :ask)" (matches "(permissions :a)") :test #'equal))
                      "A longer prefix reveals aliases and finite choices before the paired closer.")
         (channel-view--complete view :refresh-p t)
         (with-terminal-ui-locked (ui)
           (line-editor-set-text editor "try @pe" :cursor 7))
         (channel-view--complete view)
         (with-terminal-ui-locked (ui)
           (test-assert (and (equal calls '(:path :mention))
                             (equal (mapcar (lambda (item) (getf item :name)) (terminal-ui--reconcile-completions ui))
                                    '("@peer" "@peer.lisp")))
                        "Only the token needs remote lookups, with mentions before files."))
         (setf preview (with-terminal-ui-locked (ui)
                         (mapcar #'terminal--spans-text
                                 (terminal-ui--completion-rows ui (terminal-columns (terminal-ui-terminal ui))))))
         (dolist (text '("try @pee" "try @pe"))
           (terminal-ui-set-input ui text)
           (channel-view--complete view))
         (setf preview nil fresh-p t)
         (terminal-ui-set-input ui "")
         (channel-view--complete view)
         (terminal-ui-set-input ui "try @pe")
         (channel-view--complete view)
         (with-terminal-ui-locked (ui)
           (test-assert (equal (mapcar (lambda (item) (getf item :name)) (terminal-ui--reconcile-completions ui))
                               '("@peer-new" "@peer-new.lisp"))
                        "Retyping the same token after clearing the composer fetches fresh suggestions."))
         (setf more-p t)
         (terminal-ui-set-input ui "")
         (channel-view--complete view)
         (terminal-ui-set-input ui "try @pe")
         (channel-view--complete view)
         (with-terminal-ui-locked (ui)
           (funcall (terminal-ui-completion-more-function ui)))
         (channel-view--complete-more view)
         (with-terminal-ui-locked (ui)
           (test-assert (equal (mapcar (lambda (item) (getf item :name)) (terminal-ui--reconcile-completions ui))
                               '("@peer-new" "@peer-new.lisp" "@peer-next.lisp"))
                        "A larger window replaces the paths and keeps the mentions first."))))
      (matches "(late.echo)")
      (tool-registry-register (application-tool-registry application)
                              (make-instance 'application-operation-test-tool
                                             :namespace   "late"
                                             :name        "echo"
                                             :description "Test a late registration."
                                             :parameters  (tool-object-schema (json-object) nil)))
      (channel-subscription-present-event view (list ':event :topic ':state :data (channel-subscription-call view ':state)))
      (channel-view--refresh-completions view)
      (test-assert (equal (matches "(late.echo)") '("(late.echo)"))
                   "The same draft matches a newly registered tool after a state event.")
      (test-assert (and (eq (input-port-complete-type view "(permissions)") ':command)
                        (equal (multiple-value-list (input-port-complete-type view "(+ 1")) '(:lisp nil)))
                   "The view classifies a command call and incomplete Lisp without a request.")
      (with-terminal-ui-locked (ui)
        (line-editor-set-text editor ""))))
  nil)

(-> test-channel-view-input-fairness () null)
(defun test-channel-view-input-fairness ()
  "Test that a second route can process keys and detach while a watcher is blocked in presentation."
  (client-recovery-tests--call
   (lambda (connection channel target)
     (let* ((application   (world-channel-target-application target))
            (incarnation   (world-channel-target-incarnation target))
            (started       (sb-thread:make-semaphore))
            (release       (sb-thread:make-semaphore))
            (connection-id (getf (world-mux-connection-hello connection) :connection-id))
            (terminal      (make-instance 'scripted-terminal :columns 90
                                          :events                     '((:insert "x") (:insert "y") :detach)))
            (screen        (world-terminal-screen-create :terminal terminal))
            (view          (channel-view-create connection channel screen :incarnation incarnation))
            (view-id       nil)
            (watch         nil))
       (unwind-protect
            (progn
              (setf watch
                    (world-mux-subscribe
                     connection :channel-id channel :topics '(:transcript)
                     :fields         (list :incarnation incarnation :watches-p t)
                     :event-function (lambda (event)
                                       (declare (ignore event))
                                       (sb-thread:signal-semaphore started)
                                       (sb-thread:wait-on-semaphore release))))
              (test-call-with-function-replacements
               (list (list 'terminal--terminal-mode-or-nil (constantly t))
                     (list 'terminal-input-ready-p (constantly t))
                     (list 'platform-watch-terminal-resize (constantly nil)))
               (lambda ()
                 (sb-sys:with-deadline (:seconds 10)
                   (test-assert
                    (null (channel-view-run
                           view :attached-function
                           (lambda ()
                             (setf view-id (world-mux-route-identifier (channel-subscription-route view)))
                             (client-recovery-tests--completions view application)
                             (application-present-document application (document-line "Pause the watcher"))
                             (unless (sb-thread:wait-on-semaphore started :timeout 5)
                               (error "The watcher's presentation callback did not start.")))))
                    "The terminal processes detach while the watcher's callback is blocked."))))
              (test-assert (equal (line-editor-text (terminal-ui-editor (channel-view-ui view))) "xy")
                           "Both queued keys reached the local editor in order before detachment.")
              (test-assert
               (eq (client-recovery-tests--request-error
                    (lambda () (world-mux-call connection ':state :channel-id channel
                                               :fields                        (list :subscription-id view-id))))
                   ':invalid-arguments)
               "The detached route is no longer admitted by the server.")
              (test-assert
               (and (getf (world-mux-call connection ':state :channel-id channel :route watch) :workspace)
                    (equal connection-id (getf (world-mux-connection-hello connection) :connection-id))
                    (eq (client-recovery-tests--request-error
                         (lambda () (world-mux-call connection ':submit :channel-id channel :route watch
                                                    :fields '(:text "(+ 1 2)"))))
                        ':permission-denied))
               "The watcher can read on the same connection but cannot submit work."))
         (sb-thread:signal-semaphore release)
         (when watch (world-mux-unsubscribe watch))
         (channel-subscription-close view)
         (world-terminal-screen-close screen)))))
  nil)

(-> test-channel-view-accepted-setup-failure () null)
(defun test-channel-view-accepted-setup-failure ()
  "Test that a failed setup preserves the primary condition, local bindings and route ownership."
  (client-recovery-tests--call
   (lambda (connection channel target)
     (let* ((configuration (application-configuration (world-channel-target-application target)))
            (local         (make-hash-table :test #'eq))
            (channel-keys  (make-hash-table :test #'eq))
            (terminal      (stream-terminal-create
                            :keybinds              local
                            :columns               90
                            :input-file-descriptor -1
                            :input-stream          (make-string-input-stream (make-string 6 :initial-element (code-char 1)))
                            :output-stream         (make-broadcast-stream)))
            (screen        (world-terminal-screen-create :terminal terminal))
            (view          (channel-view-create connection channel screen :read-only-p t
                                                 :incarnation                          (world-channel-target-incarnation target)))
            (pane          (terminal-ui-terminal (channel-view-ui view)))
            (cause         (make-condition 'simple-error :format-control "Setup failed."))
            (cleanup       (make-condition 'simple-error :format-control "Cleanup failed."))
            (stop          (symbol-function 'terminal-ui-stop))
            (attempts      nil)
            (subscription  nil))
       (setf (gethash ':end local) (cons "Ctrl-A" nil)
             (gethash ':left channel-keys) (cons "Ctrl-A" nil)
             (config :keybinds configuration) channel-keys)
       (unwind-protect
            (test-call-with-function-replacements
             (list (list 'terminal--terminal-mode-or-nil (constantly t))
                   (list 'platform-watch-terminal-resize (constantly t))
                   (list 'platform-unwatch-terminal-resize
                         (lambda (&rest arguments)
                           (declare (ignore arguments))
                           (push ':resize-watch attempts)
                           (error cleanup)))
                   (list 'terminal-ui-stop
                         (lambda (ui)
                           (prog1 (funcall stop ui)
                             (when (eq ui (channel-view-ui view))
                               (push ':terminal attempts)
                               (error cleanup))))))
             (lambda ()
               (test-assert
                (eq cause
                    (handler-case
                        (channel-view-run
                         view :attached-function
                         (lambda ()
                           (setf subscription
                                 (world-mux-route-identifier (channel-subscription-route view)))
                            ;; Use the editing reader for the string stream without native terminal mode.
                           (setf (terminal-interactive-p terminal) t)
                           (test-assert (eq (terminal-read-event pane) ':end)
                                        "The pane uses the local Ctrl-A binding while attached.")
                           (error cause)))
                      (error (condition) condition)))
                "The setup error is signalled as itself despite failures during cleanup.")
               (test-assert (eq (terminal-read-event pane) ':end)
                            "The pane decodes Ctrl-A with local bindings after the route closes.")
               (test-assert (and subscription
                                 (member ':resize-watch attempts)
                                 (member ':terminal attempts)
                                 (eq (client-recovery-tests--request-error
                                      (lambda () (world-mux-call connection ':state :channel-id channel
                                                                 :fields                        (list :subscription-id subscription))))
                                     ':invalid-arguments)
                                 (getf (world-mux-call connection ':status) :server-id))
                            "Cleanup attempts both local releases and removes only the failed route.")))
         (channel-subscription-close view)
         (world-terminal-screen-close screen)))))
  nil)

(-> test-channel-view-form-recovery () null)
(defun test-channel-view-form-recovery ()
  "Test that unsupported forms and failed callbacks appear before later transcript updates."
  (client-recovery-tests--call
   (lambda (connection identifier target)
     (declare (ignore target))
     (let* ((screen (world-terminal-screen-create :terminal (make-instance 'scripted-terminal :columns 90)))
            (view   (channel-view-create connection identifier screen))
            (ui     (channel-view-ui view)))
       (unwind-protect
            (progn
              (channel-subscription-attach view)
              (let* ((route     (channel-subscription-route view))
                     (before    (length (channel-record-test--contents ui)))
                     (extension (list :future-server-form
                                      :data (json-object "payload" (vector "not-visible" nil (json-false)))))
                     (record    '(:id (:record 1001) :order (1001 0) :kind :future-record :data (:payload "opaque")))
                     (packets   (loop for (topic data) in
                                     '((:future-topic (:payload "topic"))
                                       (:transcript (:op :future-operation :payload "operation"))
                                       (:state (:usage "invalid usage")))
                                     for cursor from 1
                                     collect (list :event
                                                   :channel-id      identifier
                                                   :subscription-id (world-mux-route-identifier route)
                                                   :epoch           (autolith-protocol::world-mux-route-epoch route)
                                                   :cursor          cursor :topic topic :data data))))
                (autolith-protocol::world-mux--deliver route (list :unhandled extension))
                (let ((*error-output* (make-string-output-stream)))
                  (dolist (packet packets)
                    (autolith-protocol::world-mux--deliver route packet)))
                (channel-subscription-present-event view
                                                    (list :event :topic ':transcript :data (list :op ':insert :records (list record))))
                (channel-subscription-present-event
                 view (list :event :topic ':transcript :data
                            (list :op ':insert :records (list (channel-record-test--record 1002 "After recovery.")))))
                (let* ((chunks    (nthcdr before (channel-record-test--contents ui)))
                       (originals (append (list extension) packets (list record))))
                  (test-assert (equalp originals
                                       (mapcar (lambda (text)
                                                 (world-frame-decode (client-protocol-tests--raw-frame text)))
                                               (subseq chunks 0 (length originals))))
                               "The transcript contains every original unsupported or failed form in delivery order.")
                  (test-assert (and (search "After recovery." (first (last chunks)))
                                    (null (channel-view-resync-p view))
                                    (null (channel-view-exit view))
                                    (null (world-mux-route-close-reason route))
                                    (= 3 (world-mux-route-cursor route)))
                               "Later supported updates apply on the same route after fallback."))))
         (channel-subscription-close view)
         (world-terminal-screen-close screen)))))
  nil)

(-> test-channel-view-semantic-status () null)
(defun test-channel-view-semantic-status ()
  "Test that the view applies public status and clears private rows across route changes."
  (let* ((*terminal-theme*       (terminal-theme-find ':autolith))
         (*terminal-style-table* (terminal-theme-style-table *terminal-theme*))
         (connection             (make-world-mux-connection))
         (screen                 (world-terminal-screen-create :terminal (make-instance 'scripted-terminal :columns 90)))
         (view                   (channel-view-create connection "status" screen))
         (watch                  (channel-view-create connection "status" screen :read-only-p t))
         (ui                     (channel-view-ui view))
         (job                    '(:kind :job :id "job" :index 1 :tool "test" :description "Work" :state :running))
         (child                  '(:kind :child :id "child" :index 2 :agent "helper" :state :queued
                                   :request-count 0 :assignment ""))
         (judgments              '((:id "judgment" :label "shell command" :elapsed-ms 250)))
         ;; The attachment crosses the world frame so that every state key is a declared wire keyword.
         (fresh                  (getf (rest (world-frame-decode
                                              (world-frame-encode
                                               (list :reply :result
                                                     (list :status ':fresh :judgments judgments
                                                           :snapshot (list :state (list :terminal-theme "almighty" :compacting-p t
                                                                                          :annealing-progress '(:phase "review" :completed 3 :total 8 :status :running)
                                                                                        :session-id "status" :modeline-title-p t
                                                                                        :title "Channel" :activities (list job child)
                                                                                        :model "model" :effort "high" :git-branch "main"
                                                                                        :usage                '(:context-used 200 :context-limit 1000 :compaction-limit 800)
                                                                                        :live-job-count       1)))))))
                                       :result)))
    (flet ((deliver (topic data)
             "Present one semantic event to the writable view."
             (channel-subscription-present-event view (list ':event :topic topic :data data))))
      (unwind-protect
           (progn
             (channel-subscription-prepare-attachment view fresh)
             (channel-subscription-attachment-ready view fresh "old-connection")
             (test-assert (and (eq (terminal-theme-name *terminal-theme*) ':autolith)
                               (= 200 (terminal-ui-context-used ui))
                               (terminal-ui-context-estimated-p ui)
                               (equal (mapcar #'terminal-span-style (terminal-ui-idle-status-details ui))
                                      '(:status-model :status-dim :status-effort :status-dim :status-branch
                                        :status-dim :status-accent))
                               (terminal-ui-compacting-p ui)
                               (equal (getf (terminal-ui-annealing-snapshot ui) :phase) "review")
                               (equal (getf (first (terminal-ui-command-activities ui)) :id) "job")
                               (equal (getf (first (terminal-ui-agent-activities ui)) :id) "child")
                               (equal (getf (first (terminal-ui-judgments ui)) :label) "shell command"))
                          "A fresh cut installs public rows and the writable route's private status.")
             (deliver ':activities '(:activities nil :live-job-count 0))
             (test-assert (and (null (terminal-ui-command-activities ui))
                               (null (terminal-ui-agent-activities ui))
                               (zerop (getf (channel-view-state view) :live-job-count))
                               (equal (getf (channel-view-state view) :title) "Channel")
                               (terminal-ui-compacting-p ui))
                          "A live activity replacement clears only the activity rows and count.")
             (deliver ':state '(:turn-state :running :activity "thinking" :model "model" :effort "high"
                                :worked-seconds 10 :elapsed-ms 5000
                                :usage (:context-used 400 :context-limit 1000 :compaction-limit 800 :context-measured-p t)))
             (test-assert (and (= 400 (terminal-ui-context-used ui)) (= 800 (terminal-ui-context-compaction-limit ui))
                               (not (terminal-ui-context-estimated-p ui)) (equal "thinking" (terminal-ui-status ui))
                               (= 10 (terminal-ui-status-worked-seconds ui)))
                          "A live measurement replaces the estimate alongside the timed activity.")
             (deliver ':transcript '(:op :insert :records ((:id (:record 1) :order (1 0) :kind :thought
                                                            :data (:text "Check" :start 0 :end 5 :active-p t)))))
             (deliver ':transcript '(:op :append :id (:record 1) :offset 5 :text " versions" :retain-from 0))
             (test-assert (and (null (channel-record-test--contents ui))
                               (some (lambda (row) (search "Check versions" (terminal-ui--raw-spans-text row)))
                                     (terminal-ui-preview-rows ui)))
                          "Live reasoning appears in the prompt preview, outside the transcript.")
             (deliver ':transcript (list :op ':insert :records (list (channel-record-test--record 2 "Reply" :active-p t))))
             (let ((chunks (channel-record-test--contents ui)))
               (test-assert (and (null (terminal-ui-preview-rows ui)) (= 2 (length chunks))
                                 (search "Check versions" (first chunks)) (search "Reply" (second chunks)))
                            "The first reply moves the summary into the transcript ahead of the reply."))
             (let ((resume '(:status :resumed :judgments nil :state
                             (:terminal-theme "autolith" :compacting-p nil :activities nil :model "model" :effort "low"
                              :usage (:context-used 600 :context-limit 1200 :compaction-limit 900)))))
               (channel-subscription-prepare-attachment view resume)
               (deliver ':judgments judgments)
               (deliver ':state (list :activities (list job) :compacting-p t))
               (channel-subscription-attachment-ready view resume "new-connection")
               (test-assert (and (eq (terminal-theme-name *terminal-theme*) ':autolith)
                                 (= 600 (terminal-ui-context-used ui)) (= 1200 (terminal-ui-context-window ui))
                                 (= 900 (terminal-ui-context-compaction-limit ui)) (null (terminal-ui-status ui))
                                 (null (terminal-ui-command-activities ui))
                                 (not (terminal-ui-compacting-p ui)))
                            "The ready cut supersedes the retained public event."))
             (channel-subscription-prepare-attachment watch fresh)
             (channel-subscription-attachment-ready watch fresh "watch-connection")
             (channel-subscription-present-event watch (list ':event :topic ':judgments :data judgments))
             (test-assert (and (terminal-ui-compacting-p (channel-view-ui watch))
                               (null (terminal-ui-judgments (channel-view-ui watch))))
                          "A watcher shows public status and excludes private rows."))
        (channel-subscription-close watch)
        (channel-subscription-close view)
        (world-terminal-screen-close screen))))
  nil)

(-> test-main-world-client-cleanup-cause () null)
(defun test-main-world-client-cleanup-cause ()
  "Test that launcher cleanup attempts all owners without obscuring the exit or original error."
  (with-test-configuration (configuration)
    (dolist (phase '(:exit :detach :primary-error))
      (let* ((connection (make-world-mux-connection))
             (panel      (world-sidebar-create (constantly nil)))
             (screen     (world-terminal-screen-create :panel    panel
                                                       :terminal (make-instance 'scripted-terminal :columns 80)))
             (exit       (when (eq phase ':exit) '(:status 7 :message "finished")))
             (cause      (make-condition 'simple-error :format-control "Original attachment failure."))
             (attempts   nil)
             (relayed    nil))
        (flet ((fail-cleanup (stage)
                 "Record STAGE and signal an error containing private details."
                 (push stage attempts)
                 (error "Private cleanup detail.")))
          (unwind-protect
               (test-call-with-function-replacements
                (list (list 'world-startup-connect (constantly connection))
                      (list 'world-client-sidebar (constantly panel))
                      (list 'world-terminal-client-screen-create (constantly screen))
                      (list 'terminal--terminal-mode-or-nil (constantly t))
                      (list 'main--call-with-channel-loading
                            (lambda (screen title function &key &allow-other-keys)
                              (declare (ignore screen title))
                              (funcall function nil)))
                      (list 'world-client-open (lambda (&rest arguments)
                                                 (declare (ignore arguments))
                                                 (values "bfirst1" nil "incarnation")))
                      (list 'main--attach-world-channel
                            (lambda (connection channel mode &key attached-function &allow-other-keys)
                              (declare (ignore connection channel mode))
                              (funcall attached-function)
                              (when (eq phase ':primary-error) (error cause))
                              exit))
                      (list 'world-terminal-client-screen-release
                            (lambda (screen) (declare (ignore screen)) (fail-cleanup "client-screen")))
                      (list 'world-mux-close
                            (lambda (connection) (declare (ignore connection)) (fail-cleanup "world-connection")))
                      (list 'world-sidebar-stop
                            (lambda (panel) (declare (ignore panel)) (fail-cleanup "sidebar")))
                      (list 'world-terminal-relay-exit
                            (lambda (result mode &key session-id)
                              (declare (ignore mode))
                              (setf relayed (list result session-id)))))
                (lambda ()
                  (if (eq phase ':primary-error)
                      (test-assert (and (eq cause (handler-case (main--run-world-client configuration)
                                                    (error (condition) condition)))
                                        (null relayed))
                                   "The original error propagates without relaying an exit.")
                      (multiple-value-bind (success metadata) (main--run-world-client configuration)
                        (let ((failures (getf metadata :cleanup-failures)))
                          (test-assert (and success
                                            (equal relayed (list exit "bfirst1"))
                                            (equal (mapcar (lambda (entry) (getf entry :stage)) failures)
                                                   '("client-screen" "world-connection" "sidebar"))
                                            (every (lambda (entry)
                                                     (equal (getf entry :condition-type) "SIMPLE-ERROR"))
                                                   failures)
                                            (not (search "Private cleanup detail" (write-to-string metadata))))
                                       "Exit and detach preserve the result and relay only class-level diagnostics."))))
                  (test-assert (equal (reverse attempts) '("client-screen" "world-connection" "sidebar"))
                               "Each owner is offered cleanup despite the earlier failures.")))
            (world-terminal-screen-close screen))))))
  nil)
