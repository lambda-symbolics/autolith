(in-package #:autolith)

;;;; -- Papercut Tests --

(-> papercut-tests/call
    (tool-registry tool-context string &rest t)
    tool-result)
(defun papercut-tests/call (registry context canonical-name &rest arguments)
  "Execute CANONICAL-NAME through REGISTRY and CONTEXT."
  (let ((separator (position #\. canonical-name)))
    (unless separator
      (error "A test tool name must contain a namespace: ~A" canonical-name))
    (tool-registry-execute-call
     registry
     (json-object
      "namespace" (subseq canonical-name 0 separator)
      "name" (subseq canonical-name (1+ separator))
      "arguments" (json-encode (apply #'json-object arguments)))
     context)))

(-> papercut-tests/error-p (function) boolean)
(defun papercut-tests/error-p (function)
  "Return true when FUNCTION signals PAPERCUT-ERROR."
  (handler-case
      (progn
        (funcall function)
        nil)
    (papercut-error ()
      t)))

(-> test-papercut-assessment-state () null)
(defun test-papercut-assessment-state ()
  "Test append-only papercut assessment replay, validation, and closure policy."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration)))
    (unwind-protect
         (let* ((report
                  (let ((*autolith-version* "0.50.0"))
                    (papercut-report
                     configuration
                     :title   "Assessment target"
                     :content "Measure whether the intervention helped.")))
                (identifier (papercut-identifier report)))
           (test-assert
            (and (null (papercut-assessment-verdict report))
                 (null (papercut-assessment-note report))
                 (null (papercut-assessed-at report)))
            "new and legacy papercuts begin unassessed")
           (dolist (verdict '(:worse :unchanged :too-early))
             (let* ((note     (format nil "Latest outcome is ~A." verdict))
                    (replayed (progn
                                (test-papercut-assess configuration identifier
                                                      :verdict verdict
                                                      :note    note)
                                (papercut-find configuration identifier))))
               (test-assert
                (and (eq (papercut-assessment-verdict replayed) verdict)
                     (string= (papercut-assessment-note replayed) note)
                     (typep (papercut-assessed-at replayed) 'timestamp))
                "assessment replay retains the latest verdict, note, and timestamp")
               (test-assert
                (papercut-tests/error-p
                 (lambda ()
                   (papercut-mark-closed
                    configuration identifier
                    :resolution "This outcome does not permit closure.")))
                "worse, unchanged, and too-early assessments prevent closure")))
           (test-assert
            (not (tool-result-success-p
                  (test-papercut-assess configuration identifier
                                        :verdict ':unknown
                                        :note    "Invalid verdict.")))
            "papercut assessments reject unknown verdicts")
           (test-assert
            (not (tool-result-success-p
                  (test-papercut-assess
                   configuration identifier
                   :verdict ':improved
                   :note    (make-string (1+ *papercut-assessment-note-limit*)
                                         :initial-element #\x))))
            "papercut assessment notes have a hard size bound")
           (let ((*autolith-version* "0.51.0"))
             (test-papercut-assess configuration identifier
                                   :verdict ':improved
                                   :note    "The intervention now works reliably."))
           (let ((replayed (papercut-find configuration identifier)))
             (test-assert
              (and (eq (papercut-assessment-verdict replayed) ':improved)
                   (equal (getf (papercut-metadata replayed) :autolith-version) "0.50.0")
                   (equal (papercut-assessment-version replayed) "0.51.0"))
              "Replay distinguishes the reporting release from the latest assessment release."))
           (let ((*autolith-version* "0.52.0"))
             (papercut-mark-closed configuration identifier :resolution "Latest assessment confirms the fix."))
           (let ((closure (first (last (sexp-store:log-read (configuration-papercut-path configuration))))))
             (test-assert (and (eq (first closure) ':papercut-closed)
                               (equal (getf (rest closure) :autolith-version) "0.52.0"))
                          "The closure records its own release."))
           (test-assert (null (papercut-find configuration identifier))
                        "improved papercuts may be closed")
           (test-assert
            (not (tool-result-success-p
                  (test-papercut-assess configuration identifier
                                        :verdict ':improved
                                        :note    "Closed reports cannot be reassessed.")))
            "closed papercuts cannot be assessed")
           (let ((path (configuration-papercut-path configuration)))
             (sexp-store:log-append
              path (list :papercut :version 1 :id "historical" :reported-at (get-universal-time)
                         :workspace (papercut/workspace configuration) :issue-kind ':other
                         :title "Historical report" :content "No build data was recorded."))
             (sexp-store:log-append
              path (list :papercut-assessed :version 1 :id "historical" :assessed-at (get-universal-time)
                         :verdict ':improved :note "Verified on an unknown release."))
             (let ((historical (papercut-find configuration "historical")))
               (test-assert (and (null (papercut-metadata historical))
                                 (null (papercut-assessment-version historical)))
                            "Replay leaves the versions of historical records unknown."))
             (sexp-store:log-append
              path (list :papercut-closed :version 1 :id "historical" :closed-at (get-universal-time)
                         :resolution "Verified.")))
           (let ((legacy
                   (papercut-report
                    configuration
                    :title   "Legacy closure"
                    :content "No assessment was recorded.")))
             (papercut-mark-closed
              configuration
              (papercut-identifier legacy)
              :resolution "Legacy closure remains valid.")
             (test-assert
              (null (papercut-find configuration (papercut-identifier legacy)))
              "unassessed legacy papercuts may be closed")))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration)))
    (unwind-protect
         (let ((report
                 (papercut-report
                  configuration
                  :title   "Invalid persisted closure"
                  :content "Replay must enforce assessment closure policy.")))
           (with-lock-held (*papercut-lock*)
             (sexp-store:log-append
              (configuration-papercut-path configuration)
              (papercut/assessed-record
               (papercut-identifier report)
               :verdict     ':worse
               :note        "It regressed."
               :assessed-at (get-universal-time)))
             (sexp-store:log-append
              (configuration-papercut-path configuration)
              (papercut/closed-record
               (papercut-identifier report) "Invalid closure."
               (get-universal-time))))
           (test-assert
            (papercut-tests/error-p
             (lambda () (papercut-list configuration)))
            "replay rejects closures following unfavorable assessments"))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-papercuts () null)
(defun test-papercuts ()
  "Test papercut persistence, model reporting, presentation, and commands."
  (test-papercut-assessment-state)
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (registry      (make-default-tool-registry))
         (conversation  (conversation-create configuration
                                             :identifier "papercut-tool"))
         (context       (make-instance 'tool-context
                                       :configuration configuration
                                       :worker        nil
                                       :conversation  conversation
                                       :registry      registry))
         (terminal      (make-instance 'recording-terminal :columns 80))
         (ui            (terminal-ui-create :terminal terminal))
         (presenter     (make-instance 'terminal-transcript-presenter :ui ui))
         (application   (make-instance 'application
                                       :configuration configuration
                                       :conversation  conversation
                                       :tool-registry registry
                                       :world-server  (test-world-server configuration))))
    (unwind-protect
         (progn
           (let* ((first
                    (papercut-report
                     configuration
                     :title               "Provider retry is opaque"
                     :content             "The provider failed twice without a useful diagnostic."
                     :source-conversation "first"))
                  (second
                    (papercut-report
                     configuration
                     :title               "Recovery image cannot start"
                     :content             "The recovery image exits before it can accept a request."
                     :source-conversation "second")))
             (test-assert (= (length (papercut-list configuration)) 2)
                          "papercut reports persist in the current workspace")
             (multiple-value-bind (repeat duplicate-p)
                 (papercut-report
                  configuration
                  :title               "Provider retry remains opaque"
                  :content             "The provider failed twice again without any useful diagnostic."
                  :source-conversation "third")
               (test-assert (and duplicate-p
                                 (string= (papercut-identifier repeat)
                                          (papercut-identifier first))
                                 (= (length (papercut-list configuration)) 2))
                            "a report whose words largely repeat an active one returns it unrecorded"))
             (multiple-value-bind (repeat duplicate-p)
                 (papercut-report
                  configuration
                  :title               "Recovery image cannot start!"
                  :content             "Completely different words describe the same old title here."
                  :source-conversation "third")
               (test-assert (and duplicate-p
                                 (string= (papercut-identifier repeat)
                                          (papercut-identifier second)))
                            "a title matching an active report word for word returns it"))
             (let ((title   "Opaque provider retries")
                   (content "Two failed provider attempts twice gave no useful diagnostic in the transcript."))
               (multiple-value-bind (repeat duplicate-p)
                   (papercut-report configuration :title title :content content
                                                  :source-conversation "first")
                 (test-assert (and duplicate-p
                                   (string= (papercut-identifier repeat)
                                            (papercut-identifier first)))
                              "a rewritten repeat from the same conversation is still absorbed"))
               (multiple-value-bind (fresh duplicate-p)
                   (papercut-report configuration :title title :content content
                                                  :source-conversation "elsewhere")
                 (test-assert (not duplicate-p)
                              "the looser session similarity does not apply across conversations")
                 (papercut-mark-closed
                  configuration (papercut-identifier fresh)
                  :resolution "Only cross-conversation similarity was under test.")))
             (let ((*papercut-clock*
                     (let ((later (+ (get-universal-time)
                                     (* 2 *papercut-duplicate-window-seconds*))))
                       (lambda () later))))
               (multiple-value-bind (aged duplicate-p)
                   (papercut-report
                    configuration
                    :title               "Provider retry is opaque"
                    :content             "The provider failed twice without a useful diagnostic."
                    :source-conversation "later")
                 (test-assert (and (not duplicate-p)
                                   (not (string= (papercut-identifier aged)
                                                 (papercut-identifier first))))
                              "reports older than the duplicate window no longer absorb repeats")
                 (papercut-mark-closed
                  configuration (papercut-identifier aged)
                  :resolution "Only the duplicate window was under test.")))
             (test-assert (papercut-find configuration (papercut-identifier first))
                          "papercut reports can be found by their full identifier")
             (multiple-value-bind (resolved status matches)
                 (papercut-resolve
                  configuration
                  (papercut-short-identifier first))
               (test-assert (and (eq status ':found)
                                 (null matches)
                                 resolved
                                 (string= (papercut-identifier resolved)
                                          (papercut-identifier first)))
                            "unique papercut identifier prefixes resolve exactly"))
             (test-assert
              (handler-case
                  (progn
                    (papercut-report
                     configuration
                     :title   ""
                     :content "This report must be rejected.")
                    nil)
                (papercut-error ()
                  t))
              "papercut titles reject empty strings")
             (test-assert
              (handler-case
                  (progn
                    (papercut-report
                     configuration
                     :title   "Oversized"
                     :content (make-string (1+ *papercut-content-limit*)
                                           :initial-element #\x))
                    nil)
                (papercut-error ()
                  t))
              "papercut bodies have a hard size bound")
             (test-assert (papercut-find configuration (papercut-identifier second))
                          "multiple papercut reports retain distinct identifiers")
             (let ((closed
                     (papercut-report
                      configuration
                      :title   "Obsolete report"
                      :content "This report is ready to close.")))
               (papercut-mark-closed
                configuration
                (papercut-identifier closed)
                :resolution "The underlying problem was fixed.")
               (test-assert
                (and (= (length (papercut-list configuration)) 2)
                     (null (papercut-find
                            configuration (papercut-identifier closed))))
                "papercut closure tombstones remove reports from active state")
               (test-assert
                (handler-case
                    (progn
                      (papercut-mark-closed
                       configuration
                       (papercut-identifier closed)
                       :resolution "Duplicate closure must fail.")
                      nil)
                  (papercut-error ()
                    t))
                "papercuts cannot be closed more than once")))
           (dolist (invalid '(("job-ids" "exec:12") ("job-ids" #("exec:12" 13))
                              ("execution-ids" #("../private")) ("inference-trace-ids" #("trace/1"))))
             (test-assert
              (not (tool-result-success-p
                    (papercut-tests/call registry context "papercut.report"
                                         "title" "Invalid reference" "content" "Invalid local evidence."
                                         (first invalid) (second invalid))))
              "Evidence fields require arrays of identifiers."))
           (let* ((result
                    (papercut-tests/call
                     registry
                     context
                     "papercut.report"
                     "title" "Provider limit"
                     "job-ids" #("exec:12" "exec:13")
                     "execution-ids" #("B4JFq84")
                     "inference-trace-ids" #("trace-17")
                     "content" "The provider returned a rate limit twice."))
                  (report
                    (find "Provider limit"
                          (papercut-list configuration)
                          :test #'string=
                          :key  #'papercut-title))
                  (tool (tool-registry-find registry "papercut" "report")))
             (test-assert (tool-result-success-p result)
                          "papercut.report returns a successful tool result")
             (let ((metadata (papercut-metadata report)))
               (test-assert
                (and (equal (papercut-source-conversation report) (conversation-identifier conversation))
                     (equal (getf metadata :job-ids) '("exec:12" "exec:13"))
                     (equal (getf metadata :execution-ids) '("B4JFq84"))
                     (equal (getf metadata :inference-trace-ids) '("trace-17"))
                     (equal (getf metadata :source-commit) (getf (rest (image-running-build-record)) :source-commit))
                     (equal (getf metadata :os) (software-type))
                     (equal (getf metadata :architecture) (machine-type))
                     (equal (getf metadata :lisp-version) (lisp-implementation-version)))
                "Reports retain their local evidence and runtime after replay."))
             (test-assert (and report
                               (search (papercut-identifier report)
                                       (tool-result-content result))
                               (not (search (papercut-content report)
                                            (tool-result-content result))))
                          "papercut.report acknowledges with an identifier without echoing the body")
             (test-assert (and tool (eq (tool-conversation-persistence tool) ':durable))
                          "papercut reports are stored in the conversation")
             (let ((repeat
                     (papercut-tests/call
                      registry
                      context
                      "papercut.report"
                      "title" "Provider limit"
                      "content" "The provider returned a rate limit twice.")))
               (test-assert (and (tool-result-success-p repeat)
                                 (search (papercut-identifier report)
                                         (tool-result-content repeat))
                                 (search "already-reported:" (tool-result-content repeat))
                                 (= 1 (count "Provider limit"
                                             (papercut-list configuration)
                                             :test #'string=
                                             :key  #'papercut-title)))
                            "papercut.report answers a repeat with the existing report and records nothing")
               (let* ((record
                        (list :tool-result
                              :tool "papercut.report"
                              :status ':ok
                              :output (tool-result-content repeat)))
                      (text (terminal/spans-text
                             (conversation-record-entry presenter record))))
                 (test-assert (and (search "! PAPERCUT ALREADY REPORTED" text)
                                   (not (search "! PAPERCUT RECORDED" text)))
                              "repeated reports are presented as already reported")))
             (let* ((record
                      (list :tool-result
                            :tool "papercut.report"
                            :status ':ok
                            :output (tool-result-content result)))
                    (text (terminal/spans-text (conversation-record-entry presenter record))))
               (test-assert
                (and (search "! PAPERCUT RECORDED" text)
                     (search (papercut-identifier report) text))
                "successful papercut reports are visible cards that contain the identifier")))
           (terminal-ui-start ui)
           (test-assert (eq ':ok (application-lisp-evaluation-status
                                  (application-lisp-evaluate "(papercuts)" :application application)))
                        "papercuts runs from the Lisp prompt")
           (let* ((report (first (papercut-list configuration)))
                  (evaluation
                    (application-lisp-evaluate
                     (papercut-call-source report)
                     :application application)))
             (test-assert
              (eq (application-lisp-evaluation-status evaluation) ':ok)
              "the displayed papercut call evaluates successfully"))
           (let* ((report (first (papercut-list configuration)))
                  (source
                    (format nil "(papercut-close ~S)"
                            (papercut-short-identifier report)))
                  (evaluation
                    (application-lisp-evaluate source :application application)))
             (test-assert
              (eq (application-lisp-evaluation-status evaluation) ':ok)
              "the canonical papercut-close call evaluates successfully")
             (test-assert
              (null (papercut-find configuration (papercut-identifier report)))
              "the canonical papercut-close call persists a closure tombstone")))
      (ignore-errors (terminal-ui-stop ui))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)
