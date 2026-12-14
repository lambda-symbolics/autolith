(in-package #:autolith)

;;;; -- Prompt-Cache Miss Tests --

(-> prompt-cache-tests--usage ((option integer) (option integer)) list)
(defun prompt-cache-tests--usage (input cached)
  "Return portable usage with optional INPUT and CACHED counters."
  (append (list (list "output_tokens" 10))
          (and input (list (list "input_tokens" input)))
          (and cached (list (list "cached_input_tokens" cached)))))

(-> test-prompt-cache-miss-detection () null)
(defun test-prompt-cache-miss-detection ()
  "Test anomalies measured on cached-prefix progression, their causes, and their lost reuse."
  (let ((baseline (make-instance 'prompt-cache-baseline
                                 :prompt-tokens 40000
                                 :cached-tokens 40000
                                 :completed-at  1000
                                 :model         "model-a")))
    (dolist (case '((:model-changed 1010 "model-b" 41000 0 40000 10)
                    (:idle 1400 "model-a" 41000 100 39900 400)
                    (:prompt-shrank 1010 "model-a" 8000 0 40000 10)
                    (:unknown 1010 "model-a" 41000 19999 20001 10)))
      (destructuring-bind (cause started-at model input cached lost idle) case
        (let ((miss (prompt-cache-miss-detect
                     baseline (prompt-cache-tests--usage input cached)
                     :started-at started-at :model model)))
          (test-assert
           (and miss
                 (eq (getf miss :kind) ':shrunk)
                (eq (getf miss :cause) cause)
                (= (getf miss :lost-tokens) lost)
                (= (getf miss :prompt-tokens) input)
                (= (getf miss :cached-tokens) cached)
                (eql (getf miss :idle-seconds) idle))
           (format nil "~A accompanies measured lost cache reads" cause)))))
    (dolist (case '((40000 nil 41000 39000 "mostly cached")
                    (40000 nil 41000 20000 "threshold boundary")
                    (40000 nil 41000 0 "unknown previous cache counter")
                    (40000 nil 41000 nil "missing current cache counter")
                    (40000 30000 nil 0 "missing current input counter")
                    (500 0 600 0 "below the stall minimum")))
      (destructuring-bind (previous previous-cached input cached description) case
        (test-assert
         (null (prompt-cache-miss-detect
                (make-instance 'prompt-cache-baseline
                               :prompt-tokens previous :cached-tokens previous-cached
                               :completed-at 1000 :model "model-a")
                (prompt-cache-tests--usage input cached)
                :started-at 1010 :model "model-a"))
         description)))
    (test-assert
     (null (prompt-cache-miss-detect nil (prompt-cache-tests--usage 41000 0)))
     "no baseline means no comparative report")
    (let ((miss (prompt-cache-miss-detect
                 (make-instance 'prompt-cache-baseline :prompt-tokens 40000 :cached-tokens 40000)
                 (prompt-cache-tests--usage 41000 0)
                 :started-at 1010 :model "model-a")))
      (test-assert
       (and miss (eq (getf miss :cause) ':resumed)
            (null (getf miss :idle-seconds)))
       "a resumed baseline reports session provenance, not cache expiry"))
    ;; Each case: previous cached reads, current input, current cached reads,
    ;; the expected anomaly kind, and the reuse it lost.
    (dolist (case '((63872 73000 63872 nil 0)
                    (63872 73000 63900 nil 0)
                    (63872 73000 64000 nil 0)
                    (63872 73000 70000 nil 0)
                    (63872 73000 60000 :shrunk 3872)
                    (63872 71000 63872 nil 0)
                    (69000 73000 69000 nil 0)
                    (69000 73000 68000 :shrunk 1000)
                    (72000 140000 72000 nil 0)
                    (nil 73000 63872 nil 0)
                    (1024 73000 1024 nil 0)
                    (0 73000 0 nil 0)
                    (1024 73000 20000 nil 0)))
      (destructuring-bind (previous-cached input cached kind lost) case
        (let ((miss (prompt-cache-miss-detect
                     (make-instance 'prompt-cache-baseline
                                    :prompt-tokens 72000 :cached-tokens previous-cached
                                    :completed-at 1000 :model "model-a")
                     (prompt-cache-tests--usage input cached)
                     :started-at 1010 :model "model-a")))
          (test-assert
           (if kind
               (and miss
                    (eq (getf miss :kind) kind)
                    (= (getf miss :lost-tokens) lost)
                    (eql (getf miss :previous-cached-tokens) previous-cached)
                    (eq (getf miss :cause) ':unknown))
               (null miss))
           (format nil "cache reads ~S yield ~S" case kind)))))
    (let ((miss (prompt-cache-miss-detect
                 baseline
                 (append (prompt-cache-tests--usage 41000 0)
                         (list
                          (list "attribution"
                                (list
                                 (list "request_fields"
                                       (list
                                        (list "instructions"
                                              (list (list "cached_tokens" 5627)
                                                    (list "input_tokens" 5738)))
                                        (list "tools"
                                              (list (list "cached_tokens" 0)
                                                    (list "input_tokens" 9221)))))))))
                 :started-at 1010
                 :model      "model-a")))
      (test-assert
       (and miss
             (= (getf miss :instructions-uncached) 111)
             (= (getf miss :tools-uncached) 9221))
       "server attribution reports uncached instructions and tools")))
  nil)

(-> test-prompt-cache-small-losses () null)
(defun test-prompt-cache-small-losses ()
  "Accumulate small cache losses without confusing a partial recovery with stagnation."
  (let ((baseline (prompt-cache-baseline-create (prompt-cache-tests--usage 100000 99000)))
        (reports  nil))
    (loop for request from 1 to 60
          for usage = (prompt-cache-tests--usage (+ 100000 (* 10 request))
                                                 (- 99000 (* 64 request)))
          do (let ((miss (prompt-cache-miss-detect baseline usage)))
               (when miss
                 (push (getf miss :lost-tokens) reports))
               (setf baseline (prompt-cache-baseline-advance
                               baseline usage :reported-p (not (null miss))))))
    (test-assert (= 3840 (reduce #'+ reports))
                 "sixty losses of 64 cached tokens report every lost token")
    (test-assert (every (lambda (lost) (>= lost *prompt-cache-block-tokens*)) reports)
                 "each report covers at least one cache block")
    (let ((grown (prompt-cache-baseline-advance
                  baseline (prompt-cache-tests--usage 101000 100000))))
      (test-assert (= 100000 (prompt-cache-baseline-cached-tokens grown))
                   "growing reads become the new reference")))
  (let ((baseline (prompt-cache-baseline-create (prompt-cache-tests--usage 120000 99000))))
    (loop for (input cached lost) in '((120000 98936 nil)
                                       (121000 98968 nil)
                                       (121000 98904 nil)
                                       (121000 98840 128))
          for usage = (prompt-cache-tests--usage input cached)
          do (let ((miss (prompt-cache-miss-detect baseline usage)))
               (test-assert
                (if lost
                    (and (eq (getf miss :kind) ':shrunk)
                         (= (getf miss :lost-tokens) lost))
                    (null miss))
                "partial recovery resets loss accumulation and is never reported as stalled")
               (setf baseline (prompt-cache-baseline-advance
                               baseline usage :reported-p (not (null miss)))))))
  (dolist (case '((98970 "recovery below the retained peak")
                  (99000 "recovery to the retained peak")))
    (destructuring-bind (recovered description) case
      (let* ((prefix   '(:header "stable" :items (("history" 400000))))
             (grown    '(:header "stable" :items (("history" 400000) ("exchange" 40000))))
             (baseline (prompt-cache-baseline-create
                        (prompt-cache-tests--usage 100000 99000) :prefix prefix))
             (declined (prompt-cache-tests--usage 108000 98936))
             (recovery (prompt-cache-tests--usage 109000 recovered)))
        (test-assert (null (prompt-cache-miss-detect baseline declined :prefix grown))
                     "a small decline stays quiet")
        (setf baseline (prompt-cache-baseline-advance baseline declined :prefix grown))
        (test-assert (null (prompt-cache-miss-detect baseline declined :prefix grown))
                     "shared history growth without a mapped cache ending cannot establish a stall")
        (test-assert (null (prompt-cache-miss-detect baseline recovery :prefix grown))
                     (format nil "~A after a small decline is not a stall" description))
        (setf baseline (prompt-cache-baseline-advance baseline recovery :prefix grown))
        (let ((miss (prompt-cache-miss-detect
                     baseline (prompt-cache-tests--usage 109000 (- recovered 128))
                     :prefix grown)))
          (test-assert (and (eq (getf miss :kind) ':shrunk)
                            (= (getf miss :lost-tokens) 128))
                       "a later loss is measured from the recovered reads")))))
  nil)

(-> test-prompt-cache-baseline-from-conversation () null)
(defun test-prompt-cache-baseline-from-conversation ()
  "Test the baseline seeded from a conversation's newest persisted usage."
  (with-test-configuration (configuration)
    (let ((conversation
            (conversation-create configuration :identifier "cache-baseline")))
      (test-assert
       (null (prompt-cache-baseline-from-conversation conversation))
       "an empty conversation seeds no baseline")
      (conversation-append-user-message conversation "first")
      (conversation-append-provider-metadata
       conversation
       (list :request-number 1 :usage (prompt-cache-tests--usage 1500 0)))
      (conversation-append-provider-metadata
       conversation
       (list :request-number 2 :usage (prompt-cache-tests--usage 3000 1400)))
      (conversation-append-provider-metadata
       conversation
       (list :request-number 3 :usage nil))
      (let ((baseline (prompt-cache-baseline-from-conversation conversation)))
        (test-assert
         (and baseline
              (= (prompt-cache-baseline-prompt-tokens baseline) 3000)
              (null (prompt-cache-baseline-completed-at baseline))
              (null (prompt-cache-baseline-model baseline)))
         "the newest usage with a prompt size seeds an untimed baseline"))))
  nil)

(-> test-prompt-cache-prefix-progression () null)
(defun test-prompt-cache-prefix-progression ()
  "Exercise shared prefix measurements through request projection and application notices."
  (with-test-configuration (configuration)
    (let* ((configuration                   (configuration-copy configuration :model                 "gpt-6.2-sol"
                                                                              :model-provider        "openai-api"
                                                                              :provider-validation-p nil
                                                                              :idle-compaction-p     nil))
           (conversation                    (conversation-create configuration :identifier "cache-prefix"))
           (provider                        (openai-api-provider-create configuration))
           (credentials                     (make-instance 'oauth-credentials :access-token "public-cache-fixture"))
           (other-key                       (make-instance 'oauth-credentials :access-token "other-cache-fixture"))
           (terminal                        (make-instance 'recording-terminal :columns 100))
           (ui                              (terminal-ui-create :terminal terminal))
           (application                     (make-instance 'application :configuration configuration
                                                                         :conversation conversation :ui ui))
           (observer                        (application-agent-observer application))
           (status                          (callback-agent-observer-status-callback observer))
           (*context-contributors*          nil)
           (*context-request-contributions* nil))
      (setf (model-provider-registration provider) (provider-registration-find "openai-api"))
      (unwind-protect
           (labels ((project (tail &key (key credentials) change)
                      "Observe the final request without opening a connection."
                      (with-test-environment (("AUTOLITH_CONTEXT_WINDOW" "128000"))
                        (let* ((prefix                              nil)
                               (*provider-cache-request-prefix*     nil)
                               (*provider-cache-prefix-function*    (lambda (value) (setf prefix value)))
                               (*provider-context-request*          (provider-context-request-create provider conversation #()))
                               (*provider-maximum-output-tokens*    nil)
                               (*provider-mission-output-allowance* 512)
                               (request                             (provider-request-object provider conversation #()
                                                                                           :goal-context tail)))
                          (test-call-with-function-replacements
                           (list (list 'provider-prepare-stream-request
                                       (lambda (adapter request key)
                                         (declare (ignore adapter key))
                                         (when change (funcall change request))
                                         request))
                                 (list 'provider-post-event-stream
                                       (lambda (endpoint body &key headers)
                                         (declare (ignore endpoint body headers))
                                         (values (make-string-input-stream "") 200 nil))))
                           (lambda ()
                             (with-open-stream
                                 (stream (provider-open-response-stream provider request :credentials  key
                                                                                         :conversation conversation))
                               nil)))
                          prefix)))

                    (exchange (identifier &key (persistence ':durable))
                      "Append a call and its text output with the requested lifetime."
                      (conversation-append-provider-item
                       conversation (json-object "type" "function_call" "call_id" identifier
                                                 "name" "inspect" "arguments" "{}")
                       :persistence persistence)
                      (conversation-append-provider-item
                       conversation (json-object "type" "function_call_output" "call_id" identifier
                                                 "output" (make-string 20000 :initial-element #\x))
                       :persistence persistence))

                    (complete (input cached prefix)
                      "Complete a request carrying its usage and measured PREFIX."
                      (recording-terminal-reset terminal)
                      (funcall status :provider-request-started nil)
                      (funcall status :provider-request-completed
                               (list :usage        (prompt-cache-tests--usage input cached)
                                     :cache-prefix prefix)))

                    (noticed-p ()
                      "Return whether a cache notice was presented."
                      (let ((output (clinedi:ansi-strip (recording-terminal-output terminal))))
                        (not (null (or (search "cache miss" output)
                                       (search "cache stalled" output)))))))
             (terminal-ui-start ui)
             (setf (application-cache-miss-notices-p application) t)
             (conversation-append-user-message conversation (make-string 8000 :initial-element #\h))
             (let* ((first (project "first temporary tail"))
                    (usage (prompt-cache-tests--usage 12000 1024)))
               (complete 12000 1024 first)
               (test-assert
                (equal (rest (assoc "max_output_tokens" (getf (getf first :wire) :fields) :test #'equal))
                       (provider-cache-prefix--entry 512))
                "the cache observer sees the output limit added by mission headroom")
               (let ((stall (getf first :stall)))
                 (test-assert (and (eq (getf stall :state) ':mapped)
                                   (eql (getf stall :initial-end) 1)
                                   (eql (getf stall :end) 2))
                              "the initial developer prompt shifts both mapped Sol endings"))
               (exchange "durable")
               (let ((second (project "second temporary tail")))
                 (complete 12000 1024 second)
                 (test-assert (not (noticed-p)) "newly offered history is not shared growth")
                 (let* ((baseline (application-prompt-cache-baseline application))
                        (current  (project "third temporary tail"))
                        (growth   (- (provider-cache-prefix-characters second)
                                     (provider-cache-prefix-characters first)))
                        (miss     (prompt-cache-miss-detect baseline usage :prefix current)))
                   (test-assert (and (eq (getf miss :kind) ':stalled)
                                     (null (getf miss :lost-tokens))
                                     (eql growth (getf miss :history-growth-characters)))
                                "flat eligible reads report exactly the shared durable exchange")
                   (let ((*prompt-cache-stall-minimum-characters* growth))
                     (test-assert (eq (getf (prompt-cache-miss-detect baseline usage :prefix current) :kind)
                                      ':stalled)
                                  "a qualified stall counts at the character threshold"))
                   (let ((*prompt-cache-stall-ratio* (/ (1+ growth) (provider-cache-prefix-characters first))))
                     (test-assert (null (prompt-cache-miss-detect baseline usage :prefix current))
                                  "growth one character below the ratio threshold does not report"))
                   (dolist (counts '((12000 0) (12000 1023) (1023 1024) (12000 nil) (nil 1024)))
                     (destructuring-bind (input cached) counts
                       (let* ((unwitnessed (prompt-cache-tests--usage input cached))
                              (reference   (prompt-cache-baseline-create unwitnessed :prefix first))
                              (next        (prompt-cache-baseline-advance reference unwitnessed :prefix second)))
                         (test-assert (null (prompt-cache-miss-detect next unwitnessed :prefix current))
                                      "unwitnessed, subminimum and inconsistent reads cannot qualify an ending"))))
                   (let* ((unknown (prompt-cache-baseline-advance baseline nil :prefix current))
                          (reseed  (prompt-cache-baseline-advance unknown usage :prefix current)))
                     (test-assert
                      (and (null (prompt-cache-miss-detect reseed usage :prefix current))
                           (eql 128 (getf (prompt-cache-miss-detect
                                           unknown (prompt-cache-tests--usage 12000 896) :prefix current)
                                          :lost-tokens)))
                      "missing usage clears stall credit without erasing measured loss"))
                   (let* ((grown (prompt-cache-tests--usage 12000 1052))
                          (next  (prompt-cache-baseline-advance baseline grown :prefix current)))
                     (test-assert (and (null (prompt-cache-miss-detect baseline grown :prefix current))
                                       (null (prompt-cache-miss-detect next grown :prefix current)))
                                  "advancing reads reseed the stall reference"))
                   (let ((different-key (project "third temporary tail" :key other-key)))
                     (test-assert (and (eq (getf (getf different-key :stall) :state) ':mapped)
                                       (null (prompt-cache-miss-detect baseline usage :prefix different-key)))
                                  "the same mapped ending under another bearer key is not comparable"))
                   (dolist (field '("prompt_cache_retention" "model" "tools" "instructions"))
                    (let ((changed (project "third temporary tail"
                                            :change (lambda (request)
                                                      (setf (gethash field request) "unsupported")))))
                      (test-assert (null (getf changed :stall))
                                   (format nil "changing the final ~A makes the mapping unknown" field))))
                   (dolist (change '(:missing-instructions :reordered-input))
                     (let ((changed
                             (project "third temporary tail"
                                      :change (lambda (request)
                                                (ecase change
                                                  (:missing-instructions
                                                   (remhash "instructions" request))
                                                  (:reordered-input
                                                   (let ((input (copy-seq (json-get request "input"))))
                                                     (rotatef (aref input 0) (aref input 1))
                                                     (setf (gethash "input" request) input))))))))
                       (test-assert (null (getf changed :stall))
                                    (format nil "Changing the final request (~A) makes the durable mapping unknown." change))))
                   (let* ((message
                            (json-object "type" "message" "role" "assistant"
                                         "content" (json-array (json-object "type" "output_text" "text" "Source"
                                                                            "annotations" #("annotation")))))
                          (annotated
                            (project "third temporary tail"
                                     :change (lambda (request)
                                               (setf (gethash "input" request)
                                                     (concatenate 'vector (json-get request "input") (vector message)))))))
                     (test-assert (null (getf annotated :stall))
                                  "annotations even after the selected ending make the policy unknown"))
                   (let ((no-ending
                           (project nil :change (lambda (request) (setf (gethash "input" request) #())))))
                     (test-assert (eq (getf (getf no-ending :stall) :state) ':no-ending)
                                  "understood input with no eligible ending differs from unknown"))
                   (exchange "ephemeral" :persistence ':next-response)
                   (let ((ephemeral (project "third temporary tail")))
                     (test-assert (and (null (getf ephemeral :stall))
                                       (null (prompt-cache-miss-detect baseline usage :prefix ephemeral)))
                                  "an ephemeral exchange moves the ending beyond the durable mapping"))
                   (conversation-clear-ephemeral-input-items conversation)
                   (complete 12000 1024 current)
                   (test-assert (noticed-p) "qualified shared growth reaches the notice ledger")
                   (let ((counts (remove-if-not (lambda (span) (eq ':code (terminal-span-style span)))
                                                (application--prompt-cache-miss-notice miss))))
                     (test-assert
                      (equal (mapcar #'terminal-span-text counts)
                             (mapcar #'application--token-count-description '(1024 12000)))
                      "stall notices present only measured cache and input token quantities"))
                   (complete 15000 1024 (project "a different request-local tail"))
                   (test-assert (not (noticed-p)) "reporting a stall resets its accumulated growth")
                   (conversation-append-user-message conversation "New turn")
                   (let ((later (project "late developer tail")))
                     (test-assert (and (eq (getf (getf later :stall) :state) ':mapped)
                                       (null (prompt-cache-miss-detect baseline usage :prefix later)))
                                  "a former tool ending is not guaranteed after a new user ending"))))))
        (ignore-errors (terminal-ui-stop ui)))))
  nil)

(-> test-prompt-cache-request-observation () null)
(defun test-prompt-cache-request-observation ()
  "Carry the projected prefix through a real agent loop without provider transport."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration :identifier "cache-observation"))
           (provider     (provider-create configuration))
           (agent        (agent-create :configuration configuration :provider provider
                                       :conversation conversation :worker ':unused))
           (completed    nil)
           (observer
             (callback-agent-observer-create
              :status-callback
              (lambda (status details)
                (when (eq status ':provider-request-completed)
                  (setf completed (getf details :cache-prefix)))))))
      (test-call-with-function-replacements
       (list
        (list 'provider-stream-turn
              (lambda (provider conversation &key tool-namespaces event-callback
                                                  goal-context compaction-p)
                (declare (ignore event-callback))
                (provider-cache-prefix-observe provider (provider-request-object provider conversation tool-namespaces :goal-context goal-context :compaction-p compaction-p))                (make-instance 'provider-result
                                                                                                                                                                                               :response-id     "cache-observation"
                                                                                                                                                                                               :output-items nil :tool-calls nil
                                                                                                                                                                                               :usage           (prompt-cache-tests--usage 1000 0)
                                                                                                                                                                                               :turn-completion ':end))))
       (lambda ()
         (agent-run-user-turn agent "observe this request" :tools-p nil :observer observer)))
      (test-assert
       (and completed (= (length (getf completed :items)) 1)
            (plusp (provider-cache-prefix-characters completed)))
       "agent completion carries the fingerprinted user history, excluding temporary context")
      (test-assert (and (getf (getf completed :wire) :items)
                        (assoc "model" (getf (getf completed :wire) :fields) :test #'string=))
                   "agent completion carries the plan of the final request")))
  nil)

(-> test-prompt-cache-one-response-prefix () null)
(defun test-prompt-cache-one-response-prefix ()
  "Measure reusable prefixes through real product projections with one-response exchanges."
  (with-test-configuration (configuration)
    (let ((*context-contributors*          nil)
          (*context-request-contributions* nil))
       (dolist (provider
                (list (provider-create configuration)
                      (openai-compatible-provider-create
                       configuration :name                "cache-chat"
                                     :family              ':openai
                                     :headers             nil
                                     :reasoning-parameter nil
                                     :stream-usage-p      t)
                      (anthropic-provider-create configuration)
                      (test-vertex-gemini-provider configuration)))
         (let ((conversation (conversation-create configuration)))
           (labels ((project ()
                      "Return the observed prefix and actual request for this conversation."
                      (let* ((prefix                          nil)
                             (*provider-cache-request-prefix* nil)
                             (*provider-cache-prefix-function*
                               (lambda (value) (setf prefix value)))
                             (request                         (provider-request-object
                                                               provider conversation #() :goal-context "temporary")))
                        (provider-cache-prefix-observe provider request)
                        (values prefix request)))

                    (assistant (text)
                      "Append a durable assistant message that may merge with a tool call."
                      (conversation-append-provider-item
                       conversation
                       (json-object "type" "message" "role" "assistant"
                                    "content" (json-array
                                               (json-object "type" "output_text" "text" text))))))
             (conversation-append-user-message conversation "Durable history.")
             (assistant "Working.")
             (conversation-append-provider-item
              conversation (json-object "type" "function_call" "call_id" "temporary-call"
                                        "name" "inspect" "arguments" "{}")
              :persistence ':next-response)
             (conversation-append-provider-item
              conversation (json-object "type" "function_call_output" "call_id" "temporary-call"
                                        "output" "temporary result")
              :persistence ':next-response)
              ;; Repeated text belongs to distinct durable history items.
             (assistant "Working.")
             (let ((expected (json-encode (provider-request-object
                                            provider conversation #() :goal-context "temporary"))))
               (multiple-value-bind (previous observed-request) (project)
                 (test-assert
                  (and (string= expected (json-encode observed-request))
                       (string= expected
                                (json-encode (provider-request-object
                                              provider conversation #() :goal-context "temporary"))))
                  (format nil "~A cache measurement preserves the payload and conversation input"
                          (class-name (class-of provider))))
                 (test-assert
                  (and (= (length (getf previous :items)) 2)
                       (plusp (getf previous :volatile-items)))
                  "the reusable history ends before the one-response exchange")
                 (conversation-clear-ephemeral-input-items conversation)
                 (let* ((current (project))
                        (change  (provider-cache-wire-change (getf previous :wire)
                                                            (getf current :wire))))
                   (test-assert
                    (and (provider-cache-prefix-extends-p previous current)
                         (null (getf change :fields))
                         (null (getf change :first-changed-item)))
                    (format nil "~A omits one-response exchanges without mutating its reusable prefix"
                             (class-name (class-of provider))))))))))))
  nil)

(-> test-prompt-cache-miss-notices () null)
(defun test-prompt-cache-miss-notices ()
  "Exercise compact colored cache-miss notices through the request lifecycle."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (conversation
           (conversation-create configuration :identifier "cache-miss-ui"))
         (terminal      (make-instance 'recording-terminal :columns 40 :styled-p t))
         (ui            (terminal-ui-create :terminal terminal))
         (application   (make-instance 'application
                                       :configuration configuration
                                       :conversation  conversation
                                       :ui            ui)))
    (unwind-protect
         (let* ((observer (application-agent-observer application))
                (send-status
                  (callback-agent-observer-status-callback observer)))
           (labels ((notice-p ()
                     "Return whether the terminal painted a cache-miss notice."
                     (let ((output (clinedi:ansi-strip (recording-terminal-output terminal))))
                       (not (null (or (search "cache miss" output)
                                      (search "cache stalled" output))))))

                    (notice-counts-p (lost total)
                      "Return whether the rendered notice includes the lost and total token counts."
                      (let ((output (clinedi:ansi-strip (recording-terminal-output terminal))))
                        (and (notice-p)
                             (search (application--token-count-description lost) output)
                             (search (application--token-count-description total) output))))

                    (request (usage)
                      "Run one request lifecycle completing with USAGE."
                      (recording-terminal-reset terminal)
                      (funcall send-status :provider-request-started nil)
                      (funcall send-status
                               :provider-request-completed
                               (list :request-number 1 :usage usage))))
             (terminal-ui-start ui)
             (conversation-append-user-message conversation "history")
             (conversation-append-provider-metadata
              conversation
              (list :request-number 1
                    :usage          (prompt-cache-tests--usage 30000 0)))
             (request (prompt-cache-tests--usage 31000 0))
             (test-assert (not (notice-p))
                          "disabled notices are omitted")
             (test-assert
              (= (prompt-cache-baseline-prompt-tokens
                  (application-prompt-cache-baseline application))
                 31000)
              "every completed request advances the baseline")
             (setf (application-cache-miss-notices-p application) t)
             (request (prompt-cache-tests--usage 32000 31500))
             (test-assert (not (notice-p))
                          "cache hits are not reported")
             (setf (application-prompt-cache-baseline application)
                   (make-instance 'prompt-cache-baseline
                                  :prompt-tokens 32000
                                  :cached-tokens 32000
                                  :completed-at  (- (get-universal-time) 900)
                                  :model         (config :model configuration)))
             (request (prompt-cache-tests--usage 33000 0))
             (test-assert (notice-counts-p 32000 33000)
                          "an idle miss reports measured lost cache reads")
             (let* ((spans  (application--prompt-cache-miss-notice
                              '(:kind :shrunk :lost-tokens 32000 :cached-tokens 0
                                :prompt-tokens 33000)))
                    (counts (remove-if-not
                             (lambda (span) (eq ':code (terminal-span-style span))) spans)))
               (test-assert (and (eq ':failure (terminal-span-style (first spans)))
                                 (string= "! " (terminal-span-text (first spans))))
                            "the cache-miss ledger entry begins with a red exclamation mark")
               (test-assert (equal (mapcar #'terminal-span-text counts)
                                   (mapcar #'application--token-count-description '(32000 0 33000)))
                            "the renderer reports lost reuse, cache reads and input"))
             (test-assert
              (equal (terminal-span-text
                      (first (last (application--prompt-cache-miss-notice
                                    '(:kind :shrunk :lost-tokens 32000 :cached-tokens 0
                                      :prompt-tokens 33000
                                      :wire-change (:fields ("tools") :first-changed-item 4
                                                    :items 9 :breakpoints-moved-p t))))))
                     " · request tools changed, item 5 of 9 changed, cache markers moved")
              "the notice names what changed in the request as sent")
             (test-assert
              (and (equal (terminal-span-text
                           (first (last (application--prompt-cache-miss-notice
                                         '(:kind :stalled :cached-tokens 16384
                                           :prompt-tokens 37566
                                           :history-growth-characters 16900
                                           :wire-change (:fields nil :first-changed-item nil
                                                         :items 46 :breakpoints-moved-p nil))))))
                          " · request prefix intact")
                   (null (application--wire-change-description nil)))
              "a repeated reusable prefix reads as intact, and no comparison says nothing")
             (setf (application-prompt-cache-baseline application)
                   (make-instance 'prompt-cache-baseline
                                  :prompt-tokens 72000
                                  :cached-tokens 63872
                                  :completed-at  (get-universal-time)
                                  :model         (config :model configuration)))
             (request (append
                       (prompt-cache-tests--usage 73000 63872)
                       (list
                        (list "attribution"
                              (list
                               (list "request_fields"
                                     (list
                                      (list "instructions"
                                            (list (list "cached_tokens" 5738)
                                                  (list "input_tokens" 5738)))
                                      (list "tools"
                                            (list (list "cached_tokens" 9221)
                                                  (list "input_tokens" 9221))))))))))
             (test-assert (not (notice-p))
                          "full-input growth alone cannot establish a stalled reusable prefix")
             (funcall send-status :compaction-completed nil)
             (test-assert
              (null (application-prompt-cache-baseline application))
              "compaction drops the baseline its rewrite invalidated")
             (request (prompt-cache-tests--usage 9000 0))
             (test-assert (not (notice-p))
                          "the first request after compaction is expected")
             (let ((resumed
                     (conversation-create configuration
                                          :identifier "cache-miss-resumed")))
               (conversation-append-user-message resumed "older history")
               (conversation-append-provider-metadata
                resumed
                (list :request-number 1
                      :usage          (prompt-cache-tests--usage 20000 19000)))
               (setf (application-conversation application) resumed)
               (request (prompt-cache-tests--usage 21000 20000))
               (test-assert (not (notice-p))
                            "the first request after loading a conversation establishes a fresh baseline")
               (request (prompt-cache-tests--usage 22000 0))
               (test-assert (notice-counts-p 20000 22000)
                            "later misses compare against requests from this session")
               (setf (application-conversation application)
                     (conversation-load (conversation-pathname resumed)))
               (request (prompt-cache-tests--usage 23000 22000))
               (test-assert (not (notice-p))
                            "resuming the same conversation again starts a fresh cache window")
               (request (prompt-cache-tests--usage 24000 0))
               (test-assert (notice-counts-p 22000 24000)
                            "same-conversation resume suppresses only its first request"))))
      (ignore-errors (terminal-ui-stop ui))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)
