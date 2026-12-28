(in-package #:autolith)

;;;; -- Capture Retention at the Knowledge Storage Boundary --

(-> shell-log-evidence-tests--schema (configuration) list)
(defun shell-log-evidence-tests--schema (configuration)
  "Define a global keyed observation schema for disposable retention cases."
  (let ((schema (knowledge-make-schema
                 :predicate "capture.value"
                 :arguments '((:name "item" :type :entity) (:name "value" :type :string))
                 :key       '("item"))))
    (knowledge-define-schema configuration schema :scope ':global)
    schema))

(-> shell-log-evidence-tests--observation
    (shell-log-artifact &key (:stream keyword) (:valid-until (option timestamp))) list)
(defun shell-log-evidence-tests--observation (artifact &key (stream ':output) valid-until)
  "Construct trusted exact stream evidence without copying raw capture bytes."
  (knowledge-make-evidence
   :source (list :tool :name "shell.run" :conversation
                 (getf (shell-log-artifact-metadata artifact) :root-conversation)
                 :shell-logs (list (shell-log-reference artifact stream)))
   :observed-at (knowledge-now) :valid-until valid-until
   :digest (fact-source-text-digest "captured") :adapter "capture-test/1"))

(-> test-shell-log-structured-evidence-pins () null)
(defun test-shell-log-structured-evidence-pins ()
  "Retain entire artifacts across workspaces and future validity until the last support ends."
  (with-test-configuration (configuration root)
    (let* ((*shell-log-active*             (make-hash-table :test #'equal))
           (*shell-log-capture-byte-limit* 16)
           (schema                         (shell-log-evidence-tests--schema configuration))
           (context                        (shell-log-tests--context configuration "structured-capture"))
           (artifact                       (shell-log-allocate context :merge-output-p nil))
           (elsewhere                      (configuration-copy configuration
                                                                :working-directory (merge-pathnames "other/" root))))
      (ensure-directories-exist (merge-pathnames "other/" root))
      (shell-log-tests--finish artifact #(111) :error-bytes #(101))
      (let* ((evidence (shell-log-evidence-tests--observation artifact :stream ':error))
             (first    (knowledge-assert
                        elsewhere (knowledge-make-proposition schema '("foreign" "observed"))
                        :evidence evidence :basis ':observation))
             (future   (knowledge-assert
                        configuration (knowledge-make-proposition schema '("future" "observed"))
                        :evidence evidence :basis ':observation :valid-from (+ (knowledge-now) 3600))))
        (shell-log-tests--delete-finished configuration)
        (test-assert (and (probe-file (merge-pathnames "output.bin" (shell-log-capture-directory artifact)))
                          (probe-file (merge-pathnames "error.bin" (shell-log-capture-directory artifact))))
                     "A foreign-workspace reference to one stream protects both raw streams")
        (test-knowledge-retract elsewhere first)
        (shell-log-tests--delete-finished configuration)
        (test-assert (probe-file (shell-log-capture-directory artifact))
                     "Future-valid support retains evidence before its applicability window")
        (test-knowledge-retract configuration future)
        (shell-log-tests--delete-finished configuration)
        (test-assert (not (probe-file (shell-log-capture-directory artifact)))
                     "Retraction of the final support releases the containing artifact"))))
  nil)

(-> test-shell-log-evidence-expiry-and-replacement () null)
(defun test-shell-log-evidence-expiry-and-replacement ()
  "Release old observations on replacement and expired raw evidence on the next prune."
  (with-test-configuration (configuration)
    (let* ((*shell-log-active*             (make-hash-table :test #'equal))
           (*shell-log-capture-byte-limit* 16)
           (schema                         (shell-log-evidence-tests--schema configuration))
           (context                        (shell-log-tests--context configuration "capture-expiry"))
           (old                            (shell-log-allocate context))
           (new                            nil)
           (now                            (knowledge-now)))
      (shell-log-tests--finish old #(111))
      (setf new (shell-log-allocate context))
      (shell-log-tests--finish new #(110))
      (knowledge-replace-observation
       configuration (knowledge-make-proposition schema '("sensor" "old"))
       (shell-log-evidence-tests--observation old))
      (knowledge-replace-observation
       configuration (knowledge-make-proposition schema '("sensor" "new"))
       (shell-log-evidence-tests--observation new :valid-until (+ now 10)))
      (shell-log-tests--delete-finished configuration)
      (test-assert (and (not (probe-file (shell-log-capture-directory old)))
                        (probe-file (shell-log-capture-directory new)))
                   "Source replacement releases superseded evidence but retains the replacement")
      (test-call-with-function-replacements
       (list (list 'knowledge-now (lambda () (+ now 11))))
       (lambda () (shell-log-tests--delete-finished configuration)))
      (test-assert (not (probe-file (shell-log-capture-directory new)))
                   "Expired evidence releases its final raw dependency")))
  nil)

(-> test-shell-log-file-evidence-pins () null)
(defun test-shell-log-file-evidence-pins ()
  "Test that old output is kept while a fact cites the file of the output."
  (with-test-configuration (configuration)
    (let* ((*shell-log-active* (make-hash-table :test #'equal))
           (schema             (shell-log-evidence-tests--schema configuration))
           (context            (shell-log-tests--context configuration "capture-file-pin"))
           (artifact           (shell-log-allocate context :merge-output-p nil)))
      (shell-log-tests--finish artifact #(1 2 3 4) :error-bytes #(4 3 2 1))
      (let* ((path  (merge-pathnames "error.bin" (shell-log-capture-directory artifact)))
             (claim (knowledge-assert
                     configuration (knowledge-make-proposition schema '("file" "observed"))
                     :evidence (knowledge-observe-file path) :basis ':observation)))
        (shell-log-tests--delete-finished configuration)
        (test-assert (probe-file path) "The cited file is kept")
        (test-knowledge-retract configuration claim)
        (shell-log-tests--delete-finished configuration)
        (test-assert (not (probe-file path)) "The file is deleted after the fact is retracted"))))
  nil)

(-> test-shell-log-reference-authority () null)
(defun test-shell-log-reference-authority ()
  "Test that only the structured details of a tool result cite stored output."
  (with-test-configuration (configuration)
    (let* ((*shell-log-active* (make-hash-table :test #'equal))
           (schema             (shell-log-evidence-tests--schema configuration))
           (context            (shell-log-tests--context configuration "capture-authority"))
           (artifact           (shell-log-allocate context)))
      (shell-log-tests--finish artifact #(120))
      (let* ((public (shell-log--public-metadata (shell-log-artifact-metadata artifact)))
             (result (shell-command-result "captured" (list :shell-logs (list public)) t))
             (wrong  (copy-list public)))
        (test-assert (equal (shell-log-result-evidence-references configuration result)
                            (list (shell-log-reference artifact)))
                     "The details of a tool result contain the reference of the stored stream")
        (setf (getf wrong :execution-id) "another-execution")
        (test-assert
         (handler-case
             (progn (shell-log-result-evidence-references
                     configuration (shell-command-result "captured" (list :shell-logs (list wrong)) t))
                    nil)
           (knowledge-error () t))
         "A reference that does not match the other details is refused"))
      (knowledge-assert configuration (knowledge-make-proposition schema '("excerpt" "observed"))
                        :evidence (knowledge-observe
                                   :source '(:tool :name "other" :shell-logs nil)
                                   :excerpt (shell-log-reference artifact) :adapter "copy/1")
                        :basis    ':observation)
      (shell-log-tests--delete-finished configuration)
      (test-assert (not (probe-file (shell-log-capture-directory artifact)))
                   "A reference in the text of an excerpt does not keep the output")))
  nil)

(-> shell-log-evidence-tests--worker-call (t string) list)
(defun shell-log-evidence-tests--worker-call (worker form)
  "Evaluate one control form in a disposable contender and require transport success."
  (let ((response (lisp-worker-request worker ':eval (list :forms (list form)))))
    (test-assert (eq (getf (rest response) :status) ':ok)
                 (format nil "Evidence contender completed: ~S" response))
    response))

(-> shell-log-evidence-tests--start-writer
    (&key (:worker t) (:configuration configuration) (:proposition list) (:evidence list) (:pause-p boolean)) list)
(defun shell-log-evidence-tests--start-writer (&key worker configuration proposition evidence pause-p)
  "Start a writer in WORKER. If PAUSE-P is true, pause after validation."
  (shell-log-evidence-tests--worker-call
   worker
   (format nil
               "(let* ((configuration ~A)
                       (ready (sb-thread:make-semaphore))
                       (resume (sb-thread:make-semaphore))
                       (done (sb-thread:make-semaphore))
                       (state (list :ready ready :resume resume :done done :result nil))
                       (validate (symbol-function 'shell-log-validate-evidence-records)))
                  (defparameter *shell-log-evidence-race-fixture* state)
                  (when ~S
                    (setf (symbol-function 'shell-log-validate-evidence-records)
                          (lambda (configuration base records)
                            (funcall validate configuration base records)
                            (sb-thread:signal-semaphore ready)
                            (unless (sb-thread:wait-on-semaphore resume :timeout 30)
                              (error \"The paused evidence commit was not resumed\")))))
                  (sb-thread:make-thread
                   (lambda ()
                     (unwind-protect
                          (handler-case
                              (progn
                                (unless ~S (sb-thread:signal-semaphore ready))
                                (setf (getf state :result)
                                      (knowledge-assert configuration '~S :evidence '~S
                                                        :basis ':observation :scope ':global)))
                            (knowledge-error () (setf (getf state :result) ':refused))
                            (error (condition) (setf (getf state :result) (princ-to-string condition))))
                       (setf (symbol-function 'shell-log-validate-evidence-records) validate)
                       (sb-thread:signal-semaphore done))))
                  (unless (sb-thread:wait-on-semaphore ready :timeout 30)
                    (error \"The evidence writer never reached its admission boundary\")))"
               (test-conversation--child-configuration-form configuration)
               pause-p pause-p proposition evidence)))

(-> test-shell-log-evidence-commit-prune-races () null)
(defun test-shell-log-evidence-commit-prune-races ()
  "Serialize cross-process fact commits with final evidence checks and raw deletion in both orders."
  (dolist (commit-first-p '(t nil))
    (with-test-configuration (configuration)
      (let* ((*shell-log-active*             (make-hash-table :test #'equal))
             (*shell-log-capture-byte-limit* 16)
             (schema                         (shell-log-evidence-tests--schema configuration))
             (context                        (shell-log-tests--context configuration "capture-evidence-race"))
             (artifact                       (shell-log-allocate context))
             (worker                         nil)
             (pruner                         nil)
             (prune-result                   nil)
             (ready                          (sb-thread:make-semaphore))
             (resume                         (sb-thread:make-semaphore))
             (done                           (sb-thread:make-semaphore)))
        (shell-log-tests--finish artifact #(120))
        (let ((evidence    (shell-log-evidence-tests--observation artifact))
              (proposition (knowledge-make-proposition schema '("contender" "observed"))))
          (labels ((start-prune ()
                     "Start pruning in this process, recording completion separately from admission."
                     (setf pruner
                           (make-thread
                            (lambda ()
                              (unwind-protect
                                   (handler-case (progn (shell-log-tests--delete-finished configuration)
                                                        (setf prune-result t))
                                     (error (condition) (setf prune-result condition)))
                                (sb-thread:signal-semaphore done))))))

                   (finish-prune ()
                     "Join the local contender and preserve its actual condition on failure."
                     (test-assert (sb-thread:wait-on-semaphore done :timeout 30)
                                  "The pruning contender completed")
                     (join-thread pruner)
                     (test-assert (eq prune-result t)
                                  (format nil "Pruning completed without a lock or storage failure: ~A" prune-result))))
            ;; Start the process before either contender holds the retention locks.
            (setf worker (nth-value 1 (test-conversation--worker-eval configuration "nil")))
            (unwind-protect
                 (if commit-first-p
                     (progn
                       (shell-log-evidence-tests--start-writer
                        :worker worker :configuration configuration :proposition proposition
                        :evidence evidence :pause-p t)
                       (start-prune)
                       (shell-log-evidence-tests--worker-call
                        worker
                        "(sb-thread:signal-semaphore (getf *shell-log-evidence-race-fixture* :resume))")
                       (finish-prune)
                       (shell-log-evidence-tests--worker-call
                        worker
                        "(progn
                           (unless (sb-thread:wait-on-semaphore (getf *shell-log-evidence-race-fixture* :done) :timeout 30)
                             (error \"Evidence commit did not finish\"))
                           (unless (stringp (getf *shell-log-evidence-race-fixture* :result))
                             (error \"Evidence commit failed\")))")
                       (test-assert (probe-file (shell-log-capture-directory artifact))
                                    "A committed cross-process fact pins raw storage before the final deletion check"))
                     (let ((delete-directory (symbol-function 'shell-log--delete-directory)))
                       (test-call-with-function-replacements
                        (list (list 'shell-log--delete-directory
                                    (lambda (configuration directory)
                                      (sb-thread:signal-semaphore ready)
                                      (unless (sb-thread:wait-on-semaphore resume :timeout 30)
                                        (error "The paused deletion was not resumed"))
                                      (funcall delete-directory configuration directory))))
                        (lambda ()
                          (start-prune)
                          (test-assert (sb-thread:wait-on-semaphore ready :timeout 30)
                                       "Pruning reached the locked final eligibility decision")
                          (shell-log-evidence-tests--start-writer
                           :worker worker :configuration configuration :proposition proposition
                           :evidence evidence)
                          (sb-thread:signal-semaphore resume)
                          (finish-prune)
                          (shell-log-evidence-tests--worker-call
                           worker
                           "(progn
                              (unless (sb-thread:wait-on-semaphore (getf *shell-log-evidence-race-fixture* :done) :timeout 30)
                                (error \"The excluded evidence writer did not finish\"))
                              (unless (eq ':refused (getf *shell-log-evidence-race-fixture* :result))
                                (error \"A new support adopted raw evidence after deletion\")))")
                          (test-assert (and (not (probe-file (shell-log-capture-directory artifact)))
                                            (zerop (hash-table-count
                                                    (knowledge-base-supports (knowledge-base-read configuration)))))
                                       "Deletion wins atomically, and subsequent support adoption refuses missing raw evidence")))))
              (sb-thread:signal-semaphore resume)
              (when worker (lisp-worker-stop worker))
              (when (and pruner (thread-alive-p pruner)) (join-thread pruner))))))))
  nil)

(-> test-shell-log-managed-file-write-validation () null)
(defun test-shell-log-managed-file-write-validation ()
  "Refuse missing or mismatched managed FILE dependencies while accepting ordinary files."
  (with-test-configuration (configuration root)
    (let* ((*shell-log-active*             (make-hash-table :test #'equal))
           (*shell-log-capture-byte-limit* 16)
           (schema                         (shell-log-evidence-tests--schema configuration))
           (context                        (shell-log-tests--context configuration "managed-file-validation"))
           (artifact                       (shell-log-allocate context))
           (directory                      (shell-log-capture-directory artifact)))
      (shell-log-tests--finish artifact #(120))
      (let ((path (merge-pathnames "output.bin" directory)))
        (dolist (case '((t nil nil) (t t t) (nil nil t)))
          (destructuring-bind (relative-p anchored-p managed-p) case
            (let ((evidence
                    (knowledge-make-evidence
                     :source    (list :file     :path (if relative-p
                                                        (uiop:unix-namestring (uiop:subpathp path root))
                                                        (uiop:native-namestring path))
                                      :relative relative-p)
                     :workspace (and anchored-p (namestring root))
                     :observed-at 100000 :digest (fact-source-text-digest "captured")
                     :adapter   "file-contract/1")))
              (test-assert
               (equal (shell-log--file-evidence-reference configuration (rest evidence)
                                                         :require-present-p t)
                      (and managed-p (shell-log-reference artifact)))
               (format nil "FILE dependency identity with relative=~S workspace=~S"
                       relative-p anchored-p))))))
      (flet ((assert-file (path item)
               "Observe PATH and assert one fresh support through the actual append boundary."
               (knowledge-assert
                configuration (knowledge-make-proposition schema (list item "observed"))
                :evidence (knowledge-observe-file path) :basis ':observation)))
        (let ((wrong (merge-pathnames "not-a-capture.bin" directory)))
          (with-open-file (stream wrong :direction ':output) (write-string "ordinary" stream))
          (test-assert (handler-case (progn (assert-file wrong "mismatch") nil)
                         (knowledge-error () t))
                       "A file inside a managed artifact must match its manifest capture exactly")
          (platform-delete-file *platform* wrong))
        (let* ((path     (merge-pathnames "output.bin" directory))
               (observed (knowledge-observe-file path)))
          (platform-delete-file *platform* (shell-log--manifest-path directory))
          (test-assert
           (handler-case
               (progn (knowledge-assert
                       configuration (knowledge-make-proposition schema '("missing" "observed"))
                       :evidence observed :basis ':observation)
                      nil)
             (knowledge-error () t))
           "A missing managed manifest cannot turn an old FILE dependency into an ordinary file"))
        (test-assert (zerop (hash-table-count
                             (knowledge-base-supports (knowledge-base-read configuration))))
                     "Invalid managed dependencies append no supporting claims")
        (let ((ordinary (merge-pathnames "notes/shell-log/ordinary.txt" root)))
          (ensure-directories-exist ordinary)
          (with-open-file (stream ordinary :direction ':output) (write-string "ordinary" stream))
          (test-assert (stringp (assert-file ordinary "ordinary"))
                       "An unrelated file under a similarly named directory is ordinary evidence")))))
  nil)
