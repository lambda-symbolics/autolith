(in-package #:autolith)

;;;; -- Shell Capture Resource Fixtures --

(-> shell-log-tests--context (configuration string) tool-context)
(defun shell-log-tests--context (configuration identifier)
  "Create a standalone requesting conversation without a runtime."
  (make-instance 'tool-context :configuration configuration :worker nil
                 :conversation (conversation-create configuration :identifier identifier)))

(-> shell-log-tests--job (task-orchestrator string string &key (:detached-p boolean)) tool-execution-job)
(defun shell-log-tests--job (orchestrator identifier owner &key detached-p)
  "Create an ordinary shell execution owned by OWNER."
  (make-instance 'tool-execution-job :identifier identifier :index 1 :payload nil :pool nil
                 :owner-identifiers nil :root-identifier owner :orchestrator orchestrator
                 :execution-identifier (make-identifier) :tool-name "shell.run"
                 :summary "Shell capture fixture" :detached-p detached-p
                 :completion-owner-conversation owner))

(-> shell-log-tests--capture (shell-log-artifact vector &optional keyword) t)
(defun shell-log-tests--capture (artifact bytes &optional (stream ':output))
  "Write exact fixture octets and return closed generic capture evidence."
  (let* ((path    (merge-pathnames (if (eq stream ':output) "output.bin" "error.bin")
                                   (shell-log-capture-directory artifact)))
         (capture (make-instance 'cl-exec-sandbox:sandbox-capture :path path)))
    (with-open-file (output path :direction ':output :if-exists ':supersede
                                :element-type '(unsigned-byte 8))
      (write-sequence bytes output))
    (setf (cl-exec-sandbox:sandbox-capture-byte-count capture) (length bytes)
          (cl-exec-sandbox:sandbox-capture-observed-byte-count capture) (length bytes)
          (cl-exec-sandbox:sandbox-capture-complete-p capture) t
          (cl-exec-sandbox:sandbox-capture-status capture) ':complete)
    capture))

(-> shell-log-tests--finish (shell-log-artifact vector &key (:error-bytes (option vector))) list)
(defun shell-log-tests--finish (artifact bytes &key error-bytes)
  "Publish merged or separated fixture captures through the generic result boundary."
  (shell-log-record-capture
   artifact
   (make-instance 'cl-exec-sandbox:sandbox-result
                  :output-capture (shell-log-tests--capture artifact bytes)
                  :error-capture  (and error-bytes (shell-log-tests--capture artifact error-bytes ':error))
                  :exit-code 7 :timed-out-p nil :cancelled-p nil :status ':exited)))

(-> shell-log-tests--resolve (shell-log-artifact tool-context &optional keyword) shell-log-resource)
(defun shell-log-tests--resolve (artifact context &optional (stream ':output))
  "Reopen a reference through the authorized resolver rather than retained objects."
  (resource-resolver-resolve (make-instance 'shell-log-resolver :scheme "shell-log")
                             (subseq (shell-log-reference artifact stream) 10) context))

(-> shell-log-tests--read (shell-log-resource tool-context hash-table) tool-result)
(defun shell-log-tests--read (resource context arguments)
  "Invoke the model-facing bounded resource adapter."
  (resource-tool-read
   resource (make-instance 'resource-read-tool
                           :namespace "resource" :name "read" :description "Read shell capture."
                           :parameters        (tool-object-schema (json-object) '())
                           :resource-registry (make-resource-registry))
   context arguments))

(-> shell-log-tests--public-inventory () null)
(defun shell-log-tests--public-inventory ()
  "Exercise bounded job metadata, public projection and missing-manifest recovery."
  (with-test-configuration (configuration)
    (let* ((*shell-log-active*             (make-hash-table :test #'equal))
           (*shell-log-capture-byte-limit* 32)
           (context                        (shell-log-tests--context configuration "shell-inventory"))
           (orchestrator                   (task-orchestrator-create))
           (job                            (shell-log-tests--job orchestrator "inventory-job" "shell-inventory"))
           (latest                         nil)
           (base-time                      (get-universal-time)))
      (unwind-protect
           (progn
             (loop for index from 1 to 17
                   for artifact = (shell-log-allocate context :job job)
                   do (shell-log-tests--finish artifact (utf8-string-to-octets "x"))
                      (setf (getf (shell-log-artifact-metadata artifact) :created-at)
                            (+ base-time index)
                            latest artifact)
                      (shell-log--write-manifest artifact))
             (let* ((metadata (shell-log-job-metadata configuration job))
                    (logs     (getf metadata :shell-logs)))
               (test-assert (and (= 16 (length logs)) (= 1 (getf metadata :shell-logs-omitted)))
                            "Job inspection exposes bounded newest logs and explicit omissions")
               (test-assert (equal (getf (first logs) :artifact-id)
                                   (getf (shell-log-artifact-metadata latest) :artifact-id))
                            "Newest public inventory follows durable creation order")
               (test-assert
                (every (lambda (log)
                         (and (not (getf log :owner-execution-ids))
                              (not (getf log :completion-owner-conversation))
                              (every (lambda (capture) (not (getf capture :file)))
                                     (getf log :captures)))) logs)
                "Public inventory omits private filenames and ancestor ownership")
               (test-assert (< (length (utf8-string-to-octets (task--write-readable-sexp metadata)))
                               (* 64 1024))
                            "Public shell metadata fits below the tool metadata bound"))
             (let* ((missing-job (shell-log-tests--job orchestrator "missing-job" "shell-inventory"))
                    (artifact    (shell-log-allocate context :job missing-job)))
               (shell-log-tests--finish artifact (utf8-string-to-octets "x"))
               (platform-delete-file *platform* (shell-log--manifest-path
                                                 (shell-log-capture-directory artifact)))
               (test-assert
                (eq ':unavailable (getf (first (getf (shell-log-job-metadata configuration missing-job)
                                                    :shell-logs)) :state))
                "Missing manifests are bounded diagnostics rather than terminal inspection failures")))
        (task-orchestrator-close orchestrator))))
  nil)

(-> shell-log-tests--reference-handoff () null)
(defun shell-log-tests--reference-handoff ()
  "Share one exact retained reference across independent conversations."
  (with-test-configuration (configuration)
    (let* ((*shell-log-active*             (make-hash-table :test #'equal))
           (*shell-log-capture-byte-limit* 32)
           (orchestrator                   (task-orchestrator-create))
           (registry                       (make-default-tool-registry :configuration configuration))
           (child
             (make-instance 'agent
                            :configuration configuration
                            :provider      (make-instance 'model-provider)
                            :conversation  (conversation-create configuration :identifier "shell-receiver")
                            :tool-registry registry
                            :worker        nil))
           (producer
             (make-instance 'agent
                            :configuration configuration
                            :conversation  (conversation-create configuration :identifier "shell-producer")))
           (context
            (make-instance 'tool-context :configuration configuration :agent producer
                           :worker nil :conversation (agent-conversation producer)))
           (artifact                       (shell-log-allocate context))
           (approval-requests              0))
      (flet ((refuse-approval (operation arguments)
               (declare (ignore operation arguments))
               (incf approval-requests)
               ':deny))
        (let ((observer
               (callback-agent-observer-create :command-authorization-callback
                                               #'refuse-approval
                                               :tool-authorization-callback
                                               #'refuse-approval)))
          (flet ((read-log (reference arguments &key restricted-p)
                   (setf (gethash "uri" arguments) reference)
                   (let* ((call (agent-test-direct-call :namespace "resource" :name "read"
                                                        :arguments (json-encode arguments)))
                          (tool (tool-registry-find registry "resource" "read"))
                          (plan (first (agent--tool-call-plans child (list call) :restricted-tools (list tool)))))
                     (getf (agent--execute-tool-plan child plan :observer observer :tool-restriction-p restricted-p)
                           :result))))
            (unwind-protect
                (progn
                 (shell-log-tests--finish artifact
                                          (utf8-string-to-octets "shared diagnostics"))
                 (let* ((reference (shell-log-reference artifact))
                        (range
                         (read-log reference
                          (json-object "byte-offset" 7 "byte-count" 4)))
                        (query
                         (read-log reference
                          (json-object "query" "diagnostics" "max-results" 1))))
                   (test-assert
                    (and (tool-result-success-p range)
                         (search "returned bytes: 4" (tool-result-content range))
                         (search (format nil "Content:~%diag")
                                 (tool-result-content range)))
                    "A conversation reads a bounded byte window from a shared reference")
                   (test-assert
                    (and (tool-result-success-p query)
                         (search "7: shared diagnostics" (tool-result-content query)))
                    "A conversation searches the shared reference by byte offset")
                   (let ((restricted-range
                          (read-log reference
                           (json-object "byte-offset" 7 "byte-count" 4) :restricted-p t))
                         (restricted-query
                          (read-log reference
                           (json-object "query" "diagnostics" "max-results" 1)
                           :restricted-p t)))
                     (test-assert
                      (and (tool-result-success-p restricted-range)
                           (search (format nil "Content:~%diag")
                                   (tool-result-content restricted-range)))
                      "An exact shell-log reference can be read in a restricted frame")
                     (test-assert
                      (and (tool-result-success-p restricted-query)
                           (search "7: shared diagnostics"
                                   (tool-result-content restricted-query)))
                      "An exact shell-log reference can be searched in a restricted frame")))
                 (test-assert (zerop approval-requests)
                              "Log reads do not ask for approval"))
              (task-orchestrator-close orchestrator)))))))
  nil)


;;;; -- Durable Storage and Inspection --

(-> shell-log-tests--pre-executor-failure () null)
(defun shell-log-tests--pre-executor-failure ()
  "Check that a command that fails before the start releases the capture."
  (with-test-configuration (configuration)
    (let* ((*shell-log-active*           (make-hash-table :test #'equal))
           (context                      (shell-log-tests--context configuration "shell-preflight"))
           (orchestrator                 (task-orchestrator-create))
           (job                          (shell-log-tests--job orchestrator "preflight-job" "shell-preflight"))
           (*tool-execution-current-job* job))
      (unwind-protect
           (progn
             (test-assert
              (handler-case
                  (progn
                    (workspace-tool-run-shell-command
                     "exit 0"                    (config :working-directory configuration)
                     :policy       ':invalid-policy
                     :output-limit 32
                     :context      context)
                    nil)
                (error () t))
              "An invalid policy is refused before the command starts")
             (let ((log (first (getf (shell-log-job-metadata configuration job) :shell-logs))))
               (test-assert (and (zerop (hash-table-count *shell-log-active*))
                                 (eq ':interrupted (getf log :status))
                                 (null (getf log :captures)))
                            "The capture is released and marked as interrupted")))
        (task-orchestrator-close orchestrator))))
  nil)

(-> test-shell-log-private-allocation () null)
(defun test-shell-log-private-allocation ()
  "Test that private captures have a manifest and an own execution identity."
  (with-test-configuration (configuration)
    (let* ((*shell-log-active* (make-hash-table :test #'equal))
           (context            (shell-log-tests--context configuration "shell-owner"))
           (first              (shell-log-allocate context))
           (second             (shell-log-allocate context :merge-output-p nil)))
      (test-assert (probe-file (shell-log--manifest-path (shell-log-capture-directory first)))
                   "The manifest exists before the command starts")
      (test-assert (not (equal (getf (shell-log-artifact-metadata first) :execution-id)
                               (getf (shell-log-artifact-metadata second) :execution-id)))
                   "Two commands without a job have different execution identities")
      (test-assert (= 0 (logand #o077 (platform-file-permissions
                                       *platform* (shell-log-capture-directory first))))
                   "Private capture directories exclude group and other access")))
  (shell-log-tests--public-inventory)
  (shell-log-tests--pre-executor-failure)
  nil)

(-> test-shell-log-byte-windows-and-search () null)
(defun test-shell-log-byte-windows-and-search ()
  "Read exact raw ranges and bounded search pages, including the shared fifty-result cap."
  (with-test-configuration (configuration)
    (let* ((*shell-log-active*              (make-hash-table :test #'equal))
           (*shell-log-capture-byte-limit*  256)
           (*shell-log-resource-scan-bytes* 16)
           (context                         (shell-log-tests--context configuration "shell-windows"))
           (artifact                        (shell-log-allocate context))
           (bytes                           (make-array 96 :element-type '(unsigned-byte 8) :initial-element 120)))
      (replace bytes (utf8-string-to-octets "needle") :start1 14)
      (replace bytes (utf8-string-to-octets "needle") :start1 50)
      (setf (aref bytes 30) 255 (aref bytes 31) 195 (aref bytes 32) 169)
      (replace bytes (utf8-string-to-octets (format nil "~%second~%third~%")) :start1 34)
      (shell-log-tests--finish artifact bytes)
      (let* ((resource (shell-log-tests--resolve artifact context))
             (path     (merge-pathnames "output.bin" (shell-log-capture-directory artifact))))
        (multiple-value-bind (range size next)
            (shell-log-resource--read-bytes configuration path :offset 29 :count 4)
          (test-assert (equalp range (subseq bytes 29 33))
                       "Binary ranges preserve invalid bytes and UTF-8 boundaries")
          (test-assert (and (= size 96) (= next 33)) "Byte ranges report truthful positions"))
        (let ((result (shell-log-tests--read resource context
                                             (json-object "byte-offset" 30 "byte-count" 3))))
          (test-assert (tool-result-success-p result) "Invalid UTF-8 renders without losing retained raw bytes")
          (test-assert (< (length (tool-result-content result)) 7000) "Resource text is bounded inline"))
        (let ((result (shell-log-tests--read resource context
                                             (json-object "start-line" 2 "end-line" 3 "line-count" 1))))
          (test-assert (and (tool-result-success-p result)
                            (uiop:string-suffix-p (tool-result-content result) (format nil "second~%")))
                       "Shell log line windows count lines after malformed and multibyte output"))
        (let ((offset 0) (found nil))
          (loop
            for page = (shell-log-resource--search configuration path :query "needle"
                                                   :offset offset :maximum 1)
            do (setf found (append found (mapcar (lambda (match) (getf match :byte-offset))
                                                 (getf page :matches))))
               (test-assert (<= (getf page :scanned-byte-count) 21) "Search scans finite byte budgets")
            while (getf page :next-byte-offset)
            do (test-assert (> (getf page :next-byte-offset) offset) "Search pagination always progresses")
               (setf offset (getf page :next-byte-offset)))
          (test-assert (equal found '(14 50)) "Search recovers middle and boundary-spanning matches exactly"))
        (let ((*shell-log-resource-scan-bytes* 1024))
          (dolist (maximum '(20 30 50))
            (test-assert
             (tool-result-success-p
              (shell-log-tests--read resource context (json-object "query" "x" "max-results" maximum)))
             "Resource reads accept explicit search limits through fifty"))
          (let* ((page  (shell-log-resource--search configuration path :query "x" :maximum 50))
                 (next  (shell-log-resource--search configuration path :query "x" :maximum 50
                                                   :offset (getf page :next-byte-offset)))
                 (found (mapcar (lambda (match) (getf match :byte-offset))
                                (append (getf page :matches) (getf next :matches)))))
            (test-assert (= 50 (length (getf page :matches))) "Explicit fifty-result pages honor their bound")
            (test-assert (equal found (loop for byte across bytes for index from 0
                                           when (= byte 120) collect index))
                         "Larger pages resume without dropping or repeating matches")
            (test-assert (null (getf next :next-byte-offset)) "The final search page reaches the end")))
        (dolist (case '(("max-results" 51 "query" "x") ("byte-count" 4097)))
          (destructuring-bind (key value &rest more) case
            (let* ((*resource-tool-notes* nil)
                   (result                (shell-log-tests--read
                                           resource context
                                           (apply #'json-object key value more))))
              (test-assert (and (tool-result-success-p result)
                                (= 1 (length *resource-tool-notes*)))
                           (format nil "~A above its limit is reduced with a note" key))))))))
  nil)

(-> test-shell-log-rlm-inputs () null)
(defun test-shell-log-rlm-inputs ()
  "Test that RLM frames and root contexts receive the complete selected shell stream."
  (with-test-configuration (configuration)
    (let* ((context  (make-instance 'tool-context :configuration configuration :worker nil
                                    :conversation (conversation-create configuration)
                                    :registry     (make-default-tool-registry :configuration configuration)))
           (artifact (shell-log-allocate context :merge-output-p nil))
           (text     (concatenate 'string (make-string 4095 :initial-element #\x) "界 end"))
           (bytes    (utf8-string-to-octets text))
           (provider (make-instance 'rlm-inference-test-provider
                                    :results (list (rlm-inference-test-result "frame" "ok" 10))))
           (tool     (rlm-infer-tool-create :provider provider))
           (view     (json-object "label" "patch" "uri" (shell-log-reference artifact)))
           (request  (json-object "task" "Review the patch." "views" (json-array view) "capabilities" "none")))
      (shell-log-tests--finish artifact bytes :error-bytes #(255 33))
      (let ((*resource-readable-schemes* '("workspace")))
        (fiveam:is (tool-result-denied-p (tool-execute tool context request))))
      (let* ((*rlm-view-maximum-bytes* (length bytes))
             (result                   (tool-execute tool context request)))
        (test-assert (tool-result-success-p result) (tool-result-content result))
        (fiveam:is (search text (rlm-map-test--trailing-user-text
                                 (first (rlm-inference-test-provider-input-snapshots provider))))))
      (let ((*rlm-view-maximum-bytes* (1- (length bytes))))
        (fiveam:signals tool-error (tool-execute tool context request)))
      (let* ((call     (agent-test-direct-call
                        :call-id "read" :namespace "env" :name "eval"
                        :arguments (json-encode (json-object "form" "(finish (context-slice 0 (context-length)))"))))
             (root     (make-instance 'rlm-litmus-provider
                                      :window-limit 100000
                                      :root-results (list (agent-test-result "root" (list call)))))
             (complete (rlm-complete-tool-create :provider root))
             (input    (json-object "uri" (shell-log-reference artifact ':error)))
             (request  (json-object "task" "Return the error stream." "context" input)))
        (let ((*rlm-context-maximum-bytes* 3))
          (fiveam:signals tool-error (tool-execute complete context request)))
        (let* ((*rlm-view-maximum-bytes*    1)
               (*rlm-context-maximum-bytes* 4)
               (result                      (tool-execute complete context request))
               (*read-eval*                 nil))
          (test-assert (tool-result-success-p result) (tool-result-content result))
          (fiveam:is (equal (coerce '(#\Replacement_Character #\!) 'string)
                            (getf (read-from-string (tool-result-content result)) :value)))))))
  nil)

(-> test-shell-log-resource-authority () null)
(defun test-shell-log-resource-authority ()
  "Allow exact reference handoff while rejecting traversal and symbolic-link substitution."
  (with-test-configuration (configuration root)
    (let* ((*shell-log-active*             (make-hash-table :test #'equal))
           (*shell-log-capture-byte-limit* 256)
           (owner                          (shell-log-tests--context configuration "shell-authority"))
           (artifact                       (shell-log-allocate owner)))
      (shell-log-tests--finish artifact (utf8-string-to-octets "private diagnostics"))
      (dolist (identifier '("shell-authority/../x/output" "shell-authority/x/y/../../output"
                            "shell-authority/x/y/%2e%2e"))
        (test-assert
         (handler-case
             (progn (resource-resolver-resolve (make-instance 'shell-log-resolver :scheme "shell-log")
                                               identifier owner) nil)
           ((or resource-access-denied tool-error) () t))
         "URI identifiers cannot introduce traversal"))
      (test-assert
       (handler-case
           (progn (resource-resolver-resolve (make-instance 'shell-log-resolver :scheme "shell-log")
                                             "shell-authority/x/terminal.sexp" owner) nil)
         (tool-error (condition)
           (and (search "Malformed shell-log URI" (princ-to-string condition)) t)))
       "a URI of the wrong shape is reported as malformed, with the shape to use")
      (let* ((path   (merge-pathnames "output.bin" (shell-log-capture-directory artifact)))
             (secret (merge-pathnames "secret.bin" root)))
        (with-open-file (stream secret :direction ':output :if-exists ':supersede)
          (write-string "foreign" stream))
        (platform-delete-file *platform* path)
        (test-fixture-make-symbolic-link *platform* (namestring secret) (namestring path))
        (test-assert
         (handler-case
             (progn (shell-log-tests--read (shell-log-tests--resolve artifact owner)
                                           owner (json-object)) nil)
           (shell-log-error () t))
         "Capture symlinks are refused before opening foreign bytes"))))
  (shell-log-tests--reference-handoff)
  nil)

(-> shell-log-tests--delete-finished (configuration) (integer 0))
(defun shell-log-tests--delete-finished (configuration)
  "Run the deletion with an age that makes the output of all finished commands old."
  (let ((*shell-log-retention-age* -60))
    (shell-log-delete-expired configuration)))

(-> test-shell-log-expiry () null)
(defun test-shell-log-expiry ()
  "Test that old output is deleted and that a read of the output still succeeds."
  (with-test-configuration (configuration)
    (let* ((*shell-log-active* (make-hash-table :test #'equal))
           (context            (shell-log-tests--context configuration "shell-expiry"))
           (finished           (shell-log-allocate context :merge-output-p nil))
           (running            (shell-log-allocate context)))
      (shell-log-tests--finish finished (utf8-string-to-octets "stdout")
                               :error-bytes (utf8-string-to-octets "stderr failure"))
      (unwind-protect
           (progn
             (shell-log-maintain configuration)
             (test-assert
              (search "stderr failure"
                      (tool-result-content
                       (shell-log-tests--read (shell-log-tests--resolve finished context ':error)
                                              context (json-object))))
              "Recent output is kept")
             (let ((*shell-log-retention-age* -60))
               (shell-log-maintain configuration)
               (test-assert (probe-file (shell-log-capture-directory finished))
                            "A second search does not start before the interval has passed")
               (let ((*shell-log-retention-interval* -60))
                 (shell-log-maintain configuration)))
             (test-assert (not (probe-file (uiop:pathname-parent-directory-pathname
                                            (uiop:pathname-parent-directory-pathname
                                             (shell-log-capture-directory finished)))))
                          "Old output and the directories that are then empty are deleted")
             (test-assert (probe-file (shell-log-capture-directory running))
                          "The output of a running command is kept")
             (fiveam:signals shell-log-error
               (resource-whole-text (shell-log-tests--resolve finished context ':error) context
                                    :maximum-bytes 256 :tool-name "rlm"))
             (dolist (arguments (list (json-object) (json-object "query" "failure")))
               (test-assert (tool-result-success-p
                             (shell-log-tests--read (shell-log-tests--resolve finished context ':error)
                                                    context arguments))
                            "A read of deleted output returns an explanation instead of an error")))
        (shell-log-release-artifact running))))
  nil)

(-> test-shell-log-capture-failure-metadata () null)
(defun test-shell-log-capture-failure-metadata ()
  "Persist actual retained/observed bytes and incomplete execution outcomes."
  (with-test-configuration (configuration)
    (let* ((*shell-log-active*             (make-hash-table :test #'equal))
           (*shell-log-capture-byte-limit* 32)
           (context                        (shell-log-tests--context configuration "shell-failures")))
      (dolist (status '(:timeout :cancelled :launch-failed :interrupted))
        (let* ((artifact (shell-log-allocate context))
               (capture  (shell-log-tests--capture artifact (utf8-string-to-octets "partial"))))
          (setf (cl-exec-sandbox:sandbox-capture-observed-byte-count capture) 100
                (cl-exec-sandbox:sandbox-capture-complete-p capture) nil
                (cl-exec-sandbox:sandbox-capture-truncated-p capture) t
                (cl-exec-sandbox:sandbox-capture-status capture) ':limit)
          (let* ((metadata (shell-log-record-capture
                            artifact (make-instance 'cl-exec-sandbox:sandbox-result
                                                     :output-capture capture :exit-code nil
                                                     :status status :timed-out-p (eq status ':timeout)
                                                     :cancelled-p (eq status ':cancelled))))
                 (record   (first (getf metadata :captures))))
            (fiveam:signals shell-log-error
              (resource-whole-text (shell-log-tests--resolve artifact context) context
                                   :maximum-bytes 32 :tool-name "rlm"))
            (test-assert (and (eq status (getf metadata :status))
                             (= 7 (getf record :byte-count))
                             (= 100 (getf record :observed-byte-count))
                             (not (getf record :complete-p)) (getf record :truncated-p))
                         "Portable manifests preserve storage loss separately from execution failure"))))))
  nil)

(-> test-shell-log-cross-process-lifecycle () null)
(defun test-shell-log-cross-process-lifecycle ()
  "Test that a capture of another process is active until that process ends."
  (with-test-configuration (configuration root)
    (let* ((context (shell-log-tests--context configuration "shell-process"))
           (ready   (merge-pathnames "capture.sexp" root))
           (worker  nil))
      (unwind-protect
           (progn
             (setf worker
                   (nth-value
                    1
                    (test-conversation--worker-eval
                     configuration
                     (format nil
                             "(let* ((configuration ~A)
         (context (make-instance 'tool-context :configuration configuration :worker nil
                    :conversation (conversation-create configuration :identifier \"shell-process\")))
         (artifact (shell-log-allocate context))
         (path (merge-pathnames \"output.bin\" (shell-log-capture-directory artifact)))
         (capture (make-instance 'cl-exec-sandbox:sandbox-capture :path path)))
    (with-open-file (output path :direction ':output :element-type '(unsigned-byte 8))
      (write-sequence (utf8-string-to-octets \"live bytes\") output))
    (shell-log-record-capture artifact
      (make-instance 'cl-exec-sandbox:sandbox-result :output-capture capture
                     :exit-code nil :timed-out-p nil :cancelled-p nil :status ':running)
      :closed-p nil)
    (task-continuity--write ~S (list :reference (shell-log-reference artifact))))"
                             (test-conversation--child-configuration-form configuration) ready))))
             (let ((reference (getf (task-continuity--read ready) :reference)))
               (flet ((resolve ()
                        "Return the resource of the capture of the other process."
                        (resource-resolver-resolve
                         (make-instance 'shell-log-resolver :scheme "shell-log")
                         (subseq reference 10) context)))
                 (test-assert (eq ':active (getf (shell-log-resource-metadata (resolve)) :state))
                              "The capture of a running command of another process is active")
                 (test-assert
                  (search "live bytes" (tool-result-content
                                        (shell-log-tests--read (resolve) context (json-object))))
                  "The output of the running command can be read")
                 (lisp-worker-stop worker)
                 (setf worker nil)
                 (let ((metadata (shell-log-resource-metadata (resolve))))
                   (test-assert (and (eq ':interrupted (getf metadata :state))
                                     (not (getf (first (getf metadata :captures)) :complete-p)))
                                "The capture is interrupted and incomplete after the process has ended")))))
        (when worker (lisp-worker-stop worker)))))
  nil)
