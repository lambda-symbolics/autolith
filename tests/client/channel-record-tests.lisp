(in-package #:autolith)

(-> channel-record-test--record (integer string &key (:active-p boolean) (:format keyword)) list)
(defun channel-record-test--record (sequence text &key active-p ((:format source-format) ':plain))
  "Make one semantic record for a terminal test."
  (list :id (list ':record sequence) :order (list sequence 0) :cursor (list ':cut sequence)
        :kind ':message :time 0
        :data (list :role ':assistant :format source-format :text text :start 0 :end (length text) :active-p active-p)))

(-> channel-record-test--contents (fullscreen-terminal-ui) list)
(defun channel-record-test--contents (ui)
  "Return the plain chunks of the transcript in UI."
  (let ((viewport (fullscreen-terminal-ui-viewport ui)))
    (loop for index below (clinedi:transcript-viewport-chunk-count viewport)
          collect (clinedi:transcript-viewport-chunk-text viewport index))))

(-> test-terminal-channel-record-stream () null)
(defun test-terminal-channel-record-stream ()
  "Test that a view trims the stream by character offset and reflows at its own width."
  (let* ((narrow-ui (terminal-ui-create :terminal     (make-instance 'recording-terminal :columns 26 :rows 20)
                                        :fullscreen-p t))
         (wide-ui   (terminal-ui-create :terminal     (make-instance 'recording-terminal :columns 70 :rows 20)
                                        :fullscreen-p t))
         (seed      (channel-record-test--record 1 "αβ" :active-p t :format ':markdown))
         (delta     '(:op :append :id (:record 1) :offset 2
                      :text " **a sufficiently long phrase to wrap**" :retain-from 2)))
    (dolist (ui (list narrow-ui wide-ui))
      (let ((renderer (terminal-channel-records-create ui)))
        (terminal-channel-records-reset renderer nil (list seed))
        (let ((before (channel-record-test--contents ui)))
          (test-assert (eq ':resync (terminal-channel-records-apply
                                     renderer '(:op :append :id (:record 1) :offset 1 :text "gap" :retain-from 0)))
                       "a discontinuous append requests resync")
          (test-assert (equal before (channel-record-test--contents ui)) "a discontinuous append changes no rows"))
        (test-assert (eq ':applied (terminal-channel-records-apply renderer delta)) "the next character offset applies")
        (let ((text (first (channel-record-test--contents ui))))
          (test-assert (and (search "a sufficiently" text) (not (search "αβ" text)))
                       "the authoritative retained suffix is visible")
          (test-assert (not (uiop:string-suffix-p text (format nil "~%~%")))
                       "An unfinished message has no trailing separator row."))))
    (test-assert (> (clinedi:transcript-viewport-row-count (fullscreen-terminal-ui-viewport narrow-ui))
                    (clinedi:transcript-viewport-row-count (fullscreen-terminal-ui-viewport wide-ui)))
                 "each view wraps the same source at its own width"))
  nil)

(-> test-terminal-channel-record-script () null)
(defun test-terminal-channel-record-script ()
  "Test that a script emits live text once across finalization under a durable ID."
  (let* ((terminal (make-instance 'recording-terminal :columns 80 :rows 24))
         (ui       (terminal-ui-create :terminal terminal :fullscreen-p nil))
         (renderer (terminal-channel-records-create ui))
         (seed     (channel-record-test--record 2 "seed" :active-p t))
         (final    (channel-record-test--record 3 "seedtail"))
         (notice   (channel-record-test--record 4 "independent")))
    (terminal-channel-records-reset renderer (list (channel-record-test--record 1 "history")) (list seed))
    (test-assert (string= "" (recording-terminal-output terminal)) "a script seeds without printing")
    (terminal-channel-records-apply renderer '(:op :append :id (:record 2) :offset 4 :text "tail" :retain-from 0))
    (test-assert (string= "tail" (recording-terminal-output terminal)) "a script prints only the fresh delta")
    (terminal-channel-records-apply renderer (list :op ':replace :remove-ids '((:record 2))
                                                  :records (list final notice)
                                                  :streams '((:id (:record 2) :records ((:record 3))))))
    (let ((text (recording-terminal-output terminal)))
      (test-assert (and (search "independent" text) (not (search "seedtail" text)))
                   "mapped finished text is skipped and unrelated records print"))
    (test-assert (eq ':resync (terminal-channel-records-apply
                               renderer '(:op :append :id (:record 2) :offset 8 :text "late" :retain-from 0)))
                 "a finished stream no longer accepts deltas"))
  nil)

(-> channel-record-test--completion (terminal-channel-records fullscreen-terminal-ui list) null)
(defun channel-record-test--completion (renderer ui call)
  "Test that a job result replaces its handoff, even across a history page boundary."
  (let* ((handoff (application-transcript--durable
                   "scope" '(:tool-result :seq 2 :tool "shell.run" :call-id "a" :status :ok :output ""
                             :details (:tool-execution :handed-off-p t :job (:id "exec:7" :state :running)))))
         (notice  (application-transcript--durable
                   "scope" '(:message :seq 3 :role :user :automatic-p t :content "private envelope"
                             :job-completion
                             (:job-id "exec:7" :outcome :success :summary "private summary"
                              :transcript-shell
                              (:details (:shell-logs "private logs" :output-streams
                                         ((:stream :combined :head "workdir" :tail "" :omitted-bytes 0))))))))
         (resume  (application-transcript--durable
                   "scope" (list :message :seq 4 :role ':user :automatic-p t
                                 :content *application-job-completion-continuation-prompt*))))
    (test-assert (null (application-transcript--durable
                        "scope" '(:message :seq 5 :role :user :automatic-p t :content "private prompt")))
                 "An unclassified automatic input is private.")
    (test-assert (not (search "private" (prin1-to-string notice)))
                 "The projected notice includes only public output.")
    (terminal-channel-records-reset renderer (list call handoff) nil)
    (terminal-channel-records-apply renderer (list :op ':insert :records (list notice resume)))
    (let ((live (channel-record-test--contents ui)))
      (test-assert (and (= 2 (length live)) (search "pwd" (first live)) (search "✓" (first live))
                        (search "workdir" (first live))
                        (search (application--continuation-label *application-job-completion-continuation-prompt*)
                                (second live)))
                   "The completed invocation precedes the continuation hint.")
      (terminal-channel-records-reset renderer (list notice resume) nil)
      (let ((unmatched (first (channel-record-test--contents ui))))
        (test-assert (and (search "exec:7" unmatched) (search "workdir" unmatched))
                     "An unmatched job notice shows its identity and output."))
      (terminal-channel-records-prepend renderer (list call handoff))
      (let ((paged (channel-record-test--contents ui)))
        (test-assert (and (= 2 (length paged)) (equal (first live) (first paged)))
                     "Loading the call moves the output to the invocation exactly once.")))
    (let ((yield (application-transcript--durable "scope" '(:assistant-yield :seq 6 :job-count 1))))
      (setf (getf (getf yield :data) :author) "Mira")
      (terminal-channel-records-apply renderer (list :op ':insert :records (list yield)))
      (test-assert (search "Mira" (first (last (channel-record-test--contents ui)))) "The live yield names the agent.")
      (terminal-channel-records-reset renderer (list yield) nil)
      (test-assert (search "Mira" (first (channel-record-test--contents ui))) "The replayed yield names the agent.")))
  nil)

(-> channel-record-test--tool-outcomes () null)
(defun channel-record-test--tool-outcomes ()
  "Test that live and replayed results update the call in place and clicking inserts its arguments."
  (let* ((terminal (make-instance 'recording-terminal :columns 100 :rows 20 :styled-p t))
         (call     (application-transcript--durable
                    "scope" (list :provider-item :seq 1 :wire-json
                                  (json-encode (json-object "type" "function_call" "call_id" "a"
                                                            "namespace" "shell" "name" "run"
                                                            "arguments" "{\"command\":\"pwd\"}")))))
         (success  (application-transcript--durable
                    "scope" '(:tool-result :seq 2 :tool "shell.run" :call-id "a" :status :ok :output "")))
         (failure  (application-transcript--durable
                    "scope" '(:tool-result :seq 3 :tool "shell.run" :call-id "a" :status :error :output "refused"))))
    (with-terminal-ui (ui (terminal-ui-create :terminal terminal :fullscreen-p t))
      (terminal-ui-connect-transcript-actions ui)
      (let ((renderer (terminal-channel-records-create ui)))
        (terminal-channel-records-reset renderer (list call) nil)
        (terminal-channel-records-apply renderer (list :op ':insert :records (list success)))
        (let ((chunks (channel-record-test--contents ui)))
          (test-assert (and (= 1 (length chunks)) (search "✓" (first chunks)) (search "pwd" (first chunks))
                            (search (terminal-style-sequence ':success)
                                    (clinedi:transcript-viewport-row-display (fullscreen-terminal-ui-viewport ui) 0)))
                       "Success colors the invocation without adding an empty output block."))
        (channel-record-test--completion renderer ui call)
        (terminal-channel-records-reset renderer (list call failure) nil)
        (let ((chunks (channel-record-test--contents ui)))
          (test-assert (and (= 1 (length chunks)) (search "!" (first chunks)) (search "refused" (first chunks)))
                       "Replay attaches a failure to the original invocation."))
        (terminal-ui-set-input ui "Explain ")
        (terminal-ui-process-event ui '(:click 4 1))
        (terminal-ui-process-event ui '(:release 4 1))
        (test-assert (string= "Explain (shell.run :command \"pwd\")" (line-editor-text (terminal-ui-editor ui)))
                     "Clicking the call inserts the original arguments at the cursor.")
        (let* ((call    (application-transcript--record
                         "scope" :order '(5 0) :kind ':tool-call
                         :data (list :name "lisp.eval" :call-id (application-transcript--call-id "scope" "error")
                                     :arguments (json-object "code" "(error)"))))
               (failure (application-transcript--durable
                         "scope" (list :tool-result :seq 6 :tool "lisp.eval" :call-id "error" :status ':error
                                       :output  (format nil "Condition details~%~%Backtrace:~%evaluation frame")
                                       :details '(:evaluation (:backtrace "evaluation frame"))))))
          (terminal-channel-records-reset renderer (list call failure) nil)
          (let ((text     (format nil "~{~A~%~}" (channel-record-test--contents ui)))
                (viewport (fullscreen-terminal-ui-viewport ui)))
            (test-assert (and (search "Condition details" text) (search "evaluation frame" text))
                         "Filtered evaluation details retain the failure text and the backtrace.")
            (test-assert (loop for index below (clinedi:transcript-viewport-row-count viewport)
                               for row = (clinedi:transcript-viewport-row-display viewport index)
                               thereis (and (search "evaluation frame" row) (search (terminal-style-sequence ':dim) row)))
                         "The projected backtrace has the dim style.")))
        (dolist (arguments (list (json-object "items" (vector t nil (json-false))) ':null))
          (let ((record (application-transcript--record
                         "scope" :order '(4 0) :kind ':tool-call
                         :data (list :name "sample.echo" :call-id "b" :arguments arguments))))
            (setf record (getf (rest (world-frame-decode (world-frame-encode (list :reply :result record)))) :result))
            (terminal-channel-records-reset renderer (list record) nil)
            (terminal-ui-set-input ui "")
            (terminal-ui-process-event ui '(:click 4 1))
            (terminal-ui-process-event ui '(:release 4 1))
            (test-assert (string= (if (eq arguments ':null) "" "(sample.echo :items (vector t :null nil))")
                                  (line-editor-text (terminal-ui-editor ui)))
                         "A click preserves null and false but skips an incomplete call."))))))
  nil)

(-> channel-record-test--local-operations () null)
(defun channel-record-test--local-operations ()
  "Test that a second view shows the same command heading, Lisp prompt and results as the first."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration))
           (application  (make-instance 'application :configuration configuration :conversation conversation :ui nil))
           (invocation   (application-operation--command-invocation (application-command-find "status") nil))
           (terminal     (make-instance 'recording-terminal :columns 80 :rows 24 :styled-p t)))
      (application-command--call-with-presentation
       invocation (lambda ()
                    (application-present application (list (terminal-span ':plain "ready")))
                    (application-present application (list (terminal-span ':plain "next")))))
      (application-transcript-local
       application :kind ':input :data (application-transcript--text ':lisp "(search.content :query \"x\")"))
      (application-lisp--publish-output
       application (application-lisp-evaluation-create
                    :status      ':ok
                    :output      "progress"
                    :values      (list "matches" "T" (list (terminal-span ':notice "↪ job")))
                    :value-kinds '(:text :lisp :handoff)))
      (dolist (status '(:ok :aborted :error))
        (application-lisp--publish-output
         application (application-lisp-evaluation-create :status status :output "" :condition "stopped")))
      (with-terminal-ui (ui (terminal-ui-create :terminal terminal :fullscreen-p t))
        (let ((renderer (terminal-channel-records-create ui))
              (records  (getf (application-client-history-load conversation :application application) :records)))
          (terminal-channel-records-reset renderer nil nil)
          (terminal-channel-records-apply renderer (list :op ':insert :records records))
          (let ((live (channel-record-test--contents ui)))
            (test-assert (and (= 10 (length live))
                              (every #'search '("› (status)" "next" "* (search.content" "· output" "⇒ matches" "⇒ T"
                                                "↪ job" "⇒ no values" "! aborted" "! error") live)
                              (not (search "⇒" (seventh live)))
                              (search "└ ready" (first live)) (not (search "›" (second live)))
                              (search "progress" (fourth live)))
                         "Only the first command result has a heading. Lisp values and conditions have distinct markers.")
            (terminal-channel-records-reset renderer records nil)
            (test-assert (equal live (channel-record-test--contents ui)) "Both views show the same results.")
            (dolist (style '(:lisp-prompt :syntax-number :success :failure))
              (test-assert (loop with viewport = (fullscreen-terminal-ui-viewport ui)
                                 for index below (clinedi:transcript-viewport-row-count viewport)
                                 thereis (search (terminal-style-sequence style)
                                                 (clinedi:transcript-viewport-row-display viewport index)))
                           (format nil "The second view includes the ~A style." style))))))))
  nil)

(-> channel-record-test--operation-history () null)
(defun channel-record-test--operation-history ()
  "Test that reopened history shows public operation summaries and links idle notices to the sender."
  (with-test-configuration (configuration)
    (let ((conversation (conversation-create configuration))
          (terminal     (make-instance 'recording-terminal :columns 80 :rows 24 :styled-p t)))
      (conversation-append-user-message conversation "private request"
                                        :operation-request '(:operation "inspect" :summary "public summary"))
      (conversation-append-user-operation conversation :kind ':lisp :source "(private)" :status ':ok :result "private")
      (conversation-append-user-message
       conversation "private delivery"
       :operation-request '(:operation "channel" :summary "done"
                            :message (:event :idle-subscription :sender "bfirst1" :sender-name "Lee")))
      (with-terminal-ui (ui (terminal-ui-create :terminal terminal :fullscreen-p t))
        (terminal-ui-connect-transcript-actions ui)
        (let* ((renderer (terminal-channel-records-create ui))
               (records  (getf (application-client-history-load conversation) :records)))
          (test-assert (and (= 2 (length records)) (not (search "private" (prin1-to-string records))))
                       "History omits private requests, delivery text and local operation logs.")
          (terminal-channel-records-reset renderer (rest records) nil)
          (test-assert (and (search "◇ @Lee" (first (channel-record-test--contents ui)))
                            (equal '(:open-mention "bfirst1") (terminal-ui-fullscreen--click-action ui 4 1)))
                       "The idle notice links to the sender by ID.")
          (terminal-channel-records-prepend renderer (list (first records)))
          (let ((entry (first (channel-record-test--contents ui))))
            (test-assert (and (search "▸ inspect" entry) (search "public summary" entry))
                         "The earlier page shows the operation name and public summary."))))))
  nil)

(-> test-terminal-channel-record-history () null)
(defun test-terminal-channel-record-history ()
  "Test that history recovers the exclusive cursor and preserves the visible row when it fits."
  (channel-record-test--tool-outcomes)
  (channel-record-test--local-operations)
  (channel-record-test--operation-history)
  (let* ((ui                                      (terminal-ui-create :terminal    (make-instance 'recording-terminal :columns 40 :rows 10)
                                                                     :fullscreen-p t))
         (renderer                                (terminal-channel-records-create ui))
         (older                                   (channel-record-test--record 1 "older"))
         (current                                 (channel-record-test--record 2 "current"))
         (large                                   (channel-record-test--record 3 (make-string 300 :initial-element #\x)))
         (*fullscreen-transcript-character-limit* 220))
    (terminal-channel-records-reset renderer (list older current large) nil)
    (test-assert (equal (getf large :cursor) (terminal-channel-records-before renderer nil))
                 "the oldest retained record supplies the exclusive cursor")
    (let ((before (channel-record-test--contents ui)))
      (test-assert (not (terminal-channel-records-prepend renderer (list older current) :initial-p t))
                   "An initial prepend is rejected if it would discard the newest rows.")
      (test-assert (equal before (channel-record-test--contents ui)) "the initial refusal changes no rows"))
    (terminal-channel-records-reset renderer (list current) nil)
    (let ((viewport (fullscreen-terminal-ui-viewport ui)))
      (clinedi:transcript-viewport-layout viewport 1)
      (clinedi:transcript-viewport-scroll-to-top viewport)
      (let ((before (clinedi:transcript-viewport-row-text viewport 0)))
        (test-assert (terminal-channel-records-prepend renderer (list older))
                     "An explicit history request prepends older records.")
        (test-assert (string= before (clinedi:transcript-viewport-row-text
                                      viewport (clinedi:transcript-viewport-top viewport)))
                     "the same retained row is at the top after prepend"))))
  nil)
