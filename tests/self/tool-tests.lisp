(in-package #:autolith)

;;;; -- Subsystem Tests --

(-> test-pristine-image-state () null)
(defun test-pristine-image-state ()
  "Test pristine startup never reads or replays the selected private commit."
  (with-test-configuration (configuration)
    (let ((*image-state-initialized-p*       nil)
          (*active-image-commit-identifier*  "previous-commit")
          (*active-image-history-commit*     "previous-history")
          (*active-image-lineage-identifier* nil))
      (test-call-with-function-replacements
       (list (list 'image-commit--pointer-state
                   (lambda (active-configuration)
                     (declare (ignore active-configuration))
                     (error "Pristine startup read the private commit pointer."))))
       (lambda ()
         (test-assert (null (image-state-load configuration :pristine-p t))
                      "pristine startup succeeds without reading private state")
         (test-assert
          (and *image-state-initialized-p*
               (null *active-image-commit-identifier*)
               (null *active-image-history-commit*)
               (stringp *active-image-lineage-identifier*)
               (null (image-commit-current configuration)))
          "pristine startup starts a fresh lineage without a private parent")))))
  nil)

(-> test-self-git-command (configuration list) string)
(defun test-self-git-command (configuration arguments)
  "Run Git with ARGUMENTS in the source root of CONFIGURATION and return the output."
  (uiop:run-program
   (append (list "git" "-C" (namestring (config :source-root configuration))) arguments)
   :output ':string :error-output ':output))

(-> test-self-target () integer)
(defun test-self-target ()
  "Return the baseline value used by active-image mutation tests."
  0)

(defvar *test-self-setting* :baseline
  "The mutable binding used by private image-commit replay tests.")

(defvar *test-discard-setting* :baseline
  "The mutable binding used by exploratory discard tests.")

(-> test-application-command-definition-source
    (&key (:definition-name symbol)
          (:name string)
          (:aliases list)
          (:action keyword)
          (:value t)
          (:description string)
          (:tip string))
    string)
(defun test-application-command-definition-source
    (&key definition-name name aliases action value description tip)
  "Return one complete application command definition for self-tool tests."
  (format nil
          "(define-application-command ~S~%~
             ~2T(:name ~S~%~
             ~3T:aliases ~S~%~
             ~3T:argument nil~%~
             ~3T:description ~S~%~
             ~3T:tip ~S~%~
             ~3T:busy-behavior :apply~%~
             ~3T:terminal-behavior :shared)~%~
             ~2T(application)~%~
             ~2T~S~%~
             ~2T(declare (ignore application))~%~
             ~2T(values ~S ~S))"
          definition-name
          name
          aliases
          description
          tip
          description
          action value))

(defvar *test-self-definition-reader-side-effect-p* nil
  "Whether a self.define test payload executed during reading.")

(-> test-self-definition-reader-boundary () null)
(defun test-self-definition-reader-boundary ()
  "Test self.define rejects reader evaluation before mutation state exists."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (records-before
           (length (test-mutation-journal-records configuration))))
    (unwind-protect
         (progn
           (setf *test-self-definition-reader-side-effect-p* nil)
           (test-assert
            (handler-case
                (progn
                  (self-install-definition
                   configuration
                   "#.(progn (setf *test-self-definition-reader-side-effect-p* t) '(defun test-self-definition-reader-target () 99))")
                  nil)
              (reader-error ()
                t))
            "self.define rejects read-time evaluation")
           (test-assert
            (null *test-self-definition-reader-side-effect-p*)
            "rejected reader evaluation has no active-image side effect")
           (test-assert
            (= records-before
               (length (test-mutation-journal-records configuration)))
            "rejected reader evaluation creates no partial mutation record"))
      (setf *test-self-definition-reader-side-effect-p* nil)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-mutation-journal-tail-repair () null)
(defun test-mutation-journal-tail-repair ()
  "Test interrupted mutation journal tails are ignored and repaired before append."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (pathname      (configuration-journal-path configuration)))
    (unwind-protect
         (progn
           (mutation-journal-append
            configuration
            '(:mutation :id "complete-before" :result :pending))
           (with-open-file (stream pathname
                                   :direction         ':output
                                   :if-exists         ':append
                                   :if-does-not-exist ':error
                                   :external-format   ':utf-8)
             (write-string "(:mutation :id \"interrupted" stream)
             (finish-output stream))
           (let ((records (test-mutation-journal-records configuration)))
             (test-assert
              (equal (mapcar (lambda (record) (getf (rest record) :id)) records)
                     '("complete-before"))
              "an interrupted final mutation record is ignored while reading"))
           (mutation-journal-append
            configuration
            '(:mutation :id "complete-after" :result :durable))
           (multiple-value-bind (records incomplete-final-form-p)
               (log-read pathname)
             (test-assert
              (and (not incomplete-final-form-p)
                   (equal (mapcar (lambda (record) (getf (rest record) :id))
                                  records)
                          '("complete-before" "complete-after")))
              "the next mutation append atomically repairs the interrupted tail"))
           (mutation-journal-append
            configuration
            '(:mutation :id "context-id" :repair-context (:incident-id "old")))
           (mutation-journal-append
            configuration
            '(:mutation :mutation "context-id" :repair-context (:incident-id "new")))
           (mutation-journal-append
            configuration
            '(:mutation :id "another-id" :repair-context (:incident-id "unrelated")))
           (test-call-with-function-replacements
            (list (list 'log-read
                        (lambda (&rest arguments)
                          (declare (ignore arguments))
                          (error "Journal queries must not materialize history."))))
            (lambda ()
              (let ((identifiers nil))
                (mutation-journal-query
                 configuration
                 (lambda (record) (push (getf (rest record) :id) identifiers)))
                (test-assert
                 (equal (nreverse identifiers)
                        '("complete-before" "complete-after" "context-id" nil "another-id"))
                 "journal reducers consume complete records in append order"))
              (test-assert
               (equal (self-repair--journal-context configuration "context-id")
                      '(:incident-id "new"))
               "repair context uses the last exact identity or mutation match")))
           (with-open-file (stream pathname :direction ':output :if-exists ':append)
             (write-string ")" stream))
           (test-assert
            (handler-case
                (progn (mutation-journal-query configuration (constantly nil)) nil)
              (source-mutation-error () t))
            "a malformed complete suffix is not treated as an interrupted tail")
           (test-assert
            (handler-case
                (progn (self-repair--journal-context configuration "context-id") nil)
              (source-mutation-error () t))
            "an identity match does not bypass a corrupt suffix"))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(defclass test-self-printed-value ()
  ((stream :initform nil :accessor test-self-printed-value-stream
           :documentation "The stream received by the custom printer."))
  (:documentation "A value whose printer produces large incremental output."))

(defmethod print-object ((value test-self-printed-value) stream)
  "Record STREAM and emit more text than the self capture budget."
  (setf (test-self-printed-value-stream value) stream)
  (dotimes (index 100000)
    (write-char #\x stream)))

(-> test-self-capture-bounds () null)
(defun test-self-capture-bounds ()
  "Test bounded capture, value printing, nested calls, and restart propagation."
  (let ((*self-evaluation-character-limit* 64)
        (printed                           (make-instance 'test-self-printed-value)))
    (multiple-value-bind (rendered output metadata)
        (self-capture-evaluation
         (lambda ()
           (test-assert (typep *standard-output* 'bounded-output-stream)
                        "evaluation writes directly to a bounded stream")
           (dotimes (index 100000)
             (write-char #\a *standard-output*)
             (write-char #\b *error-output*)
             (write-char #\c *trace-output*))
           (test-assert (= 64 (length (bounded-output-stream-text *standard-output*)))
                        "large incremental output retains only its budget")
           (values printed (make-string 100000 :initial-element #\y) 42)))
      (test-assert (= 3 (length rendered)) "multiple value arity is preserved")
      (test-assert (and (getf metadata :output-truncated-p)
                        (getf metadata :values-truncated-p))
                   "capture reports output and value truncation separately")
      (test-assert (and (typep (test-self-printed-value-stream printed)
                               'bounded-output-stream)
                        (= 64 (bounded-output-stream-capacity
                               (test-self-printed-value-stream printed))))
                   "custom value printer receives a bounded stream")
      (test-assert (and (<= (length output) 76)
                        (<= (reduce #'+ rendered :key #'length) 100)
                        (<= (length (self-evaluation-result rendered output)) 76))
                   "output, aggregate values, and final formatting are bounded"))
    (multiple-value-bind (rendered output metadata)
        (self-capture-evaluation (lambda () (values)))
      (test-assert (and (null rendered) (string= "" output)
                        (not (getf metadata :output-truncated-p))
                        (not (getf metadata :values-truncated-p)))
                   "no values and empty output remain distinguishable"))
    (multiple-value-bind (rendered output)
        (self-capture-evaluation (lambda () (values nil 0 "text")))
      (test-assert (equal '("NIL" "0" "\"text\"") rendered)
                   "small values keep worker printer semantics")
      (test-assert (string= "" output) "value rendering is not captured output"))
    (let ((*print-pretty*                    t)
          (*self-evaluation-character-limit* 64))
      (multiple-value-bind (rendered output metadata)
          (apply #'self-capture-evaluation
                 (list (lambda ()
                         (apply #'values
                                (loop repeat 24
                                      collect (make-string 1000 :initial-element #\z))))))
        (test-assert (string= "" output)
                     "pretty value rendering does not leak into output")
        (test-assert (<= (reduce #'+ rendered :key #'length) 64)
                     "many truncated values share one aggregate budget")
        (test-assert (getf metadata :values-truncated-p)
                     "aggregate value truncation is reported")))
    (multiple-value-bind (rendered output)
        (self-capture-evaluation
         (lambda ()
           (write-string "outer")
           (multiple-value-bind (inner inner-output)
               (self-capture-evaluation (lambda () (write-string "inner") (values 7 8)))
             (test-assert (equal '("7" "8") inner) "nested values are independent")
             (test-assert (string= "inner" inner-output) "nested output is independent"))
           (write-string "end")
           :outer))
      (test-assert (and (equal '(":OUTER") rendered) (string= "outerend" output))
                   "nested evaluation restores outer capture"))
    (let ((condition (make-condition 'simple-error :format-control "capture failure")))
      (test-assert
       (eq condition (handler-case
                         (self-capture-evaluation (lambda () (error condition)))
                       (error (caught) caught)))
       "capture propagates the original condition object"))
    (flet ((correctable ()
             (restart-case (error "Choose a result")
               (use-value (value) :report "Supply a value." (values value :resumed))
               (continue () :report "Continue." (values :continued)))))
      (test-assert
       (handler-case
           (progn (self-capture-evaluation
                   (lambda () (self-call-with-restarts #'correctable))) nil)
         (self-correctable-error (condition)
           (and (member "USE-VALUE" (self-correctable-error-restart-names condition)
                        :test #'string-equal)
                (member "CONTINUE" (self-correctable-error-restart-names condition)
                        :test #'string-equal))))
       "capture preserves selectable restart diagnostics")
      (test-assert
       (equal '("23" ":RESUMED")
              (self-capture-evaluation
               (lambda () (self-call-with-restarts #'correctable
                                                  :restart-name         "USE-VALUE"
                                                  :restart-value-source "23"))))
       "value restart preserves multiple resumed values")
      (test-assert
       (equal '(":CONTINUED")
              (self-capture-evaluation
               (lambda () (self-call-with-restarts #'correctable :restart-name "CONTINUE"))))
       "no-argument restart returns normally")))
  nil)

(-> test-self-tools () null)
(defun test-self-tools ()
  "Test active definition installation, inspection and rollback."
  (test-self-capture-bounds)
  (let* ((configuration          (test-configuration))
         (root                   (test-configuration-root configuration))
         (previous-function      (symbol-function 'test-self-target))
         (implementation-package (find-package '#:sb-ext))
         (implementation-name
           (format nil "AUTOLITH-ACTIVE-IMAGE-TEST-~A"
                   (string-upcase (make-identifier))))
         (implementation-source
           nil)
         (implementation-key     nil)
         (implementation-record  nil))
      (setf *image-state-initialized-p* nil
            *active-image-commit-identifier* nil
            *active-image-history-commit* nil
            *active-image-lineage-identifier* nil)
      (image-state-load configuration)
      (unwind-protect
         (progn
           (setf implementation-source
                 (format nil "(defun ~A () 4242)" implementation-name))
           (self-install-definition
            configuration
            "(defun test-self-target () \"Return the installed test value.\" 42)")
           (test-assert (= (test-self-target) 42)
                        "self definition installation mutates the active image")
           (let ((records
                   (remove-if-not
                    (lambda (record)
                      (and (eq (first record) :mutation)
                           (eq (getf (rest record) :kind) :definition)
                           (string= (getf (rest record) :target)
                                    (definition-key
                                     '(defun test-self-target () 0)))))
                    (test-mutation-journal-records configuration))))
             (test-assert (= (length records) 2)
                          "definition installation journals two state records")
             (test-assert
              (and (non-empty-string-p (getf (rest (first records)) :id))
                   (string= (getf (rest (first records)) :id)
                            (getf (rest (second records)) :id)))
              "definition journal states share one stable mutation identifier"))
           (test-assert
            (search "Return the installed test value."
                    (self-inspect-symbol 'test-self-target))
            "active-image inspection exposes function documentation")
           (test-assert (sb-ext:package-locked-p implementation-package)
                        "the selected SBCL implementation package begins locked")
           (self-install-definition configuration
                                    implementation-source
                                    :package implementation-package)
           (multiple-value-bind (symbol status)
               (find-symbol implementation-name implementation-package)
             (declare (ignore status))
             (setf implementation-key
                   (definition-key (list 'defun symbol nil 4242)))
             (test-assert (and symbol
                               (fboundp symbol)
                               (= (funcall symbol) 4242))
                          "self definition installation can instrument an SBCL package"))
           (test-assert (sb-ext:package-locked-p implementation-package)
                        "active SBCL instrumentation restores the package lock")
           (setf implementation-record
                 (find-if
                  (lambda (candidate)
                    (and (eq (first candidate) :mutation)
                         (eq (getf (rest candidate) :kind) :definition)
                         (string= (or (getf (rest candidate) :package) "")
                                  "SB-EXT")
                         (eq (getf (rest candidate) :result) :installed)))
                  (test-mutation-journal-records configuration)))
           (test-assert implementation-record
                        "active implementation mutations journal their package")
           (let ((script (merge-pathnames "implementation-replay.lisp" root)))
             (image-commit-write-script
              script
              :identifier "implementation-replay"
              :title      "Replay implementation instrumentation"
              :entries
              (list (image-commit--record->entry implementation-record)))
             (call-with-package-unlocked
              implementation-package
              (lambda ()
                (let ((symbol (find-symbol implementation-name
                                           implementation-package)))
                  (when symbol
                    (when (fboundp symbol)
                      (fmakunbound symbol))
                    (unintern symbol implementation-package)))))
             (load script)
             (let ((symbol (find-symbol implementation-name
                                        implementation-package)))
               (test-assert (and symbol
                                 (fboundp symbol)
                                 (= (funcall symbol) 4242)
                                 (sb-ext:package-locked-p
                                  implementation-package))
                            "private replay reconstructs a locked-package definition")))
           (let* ((source-root     (merge-pathnames "source/" root))
                  (source-pathname (merge-pathnames "src/nested/sample.lisp" source-root))
                  (source-configuration
                    (test-configuration-for-source-root source-root)))
             (ensure-directories-exist source-pathname)
             (with-open-file (stream source-pathname
                                     :direction         ':output
                                     :if-exists         ':supersede
                                     :if-does-not-exist ':create
                                     :external-format   ':utf-8)
               (format stream
                       "(in-package #:autolith)~%~%(defun test-self-target () ~
                        \"Tracked source documentation.\" 0)~%"))
             (let* ((definitions
                      (self-tracked-definitions source-configuration
                                                'test-self-target))
                    (rendered
                      (self-render-tracked-definitions definitions
                                                       'test-self-target)))
               (test-assert (= (length definitions) 1)
                            "tracked source inspection finds the complete definition")
               (test-assert (search "src/nested/sample.lisp" rendered)
                            "tracked source inspection reports its nested repository path")
               (test-assert (search "Tracked source documentation." rendered)
                            "tracked source inspection returns exact definition text")))
           (let* ((conversation
                    (conversation-create configuration
                                         :identifier "self-describe"))
                  (context
                    (make-instance 'tool-context
                                   :configuration configuration
                                   :worker        nil
                                   :conversation  conversation))
                  (registry (make-default-tool-registry))
                  (result
                    (tool-execute
                     (tool-registry-find registry "lisp" "describe")
                     context
                     (json-object "designator" "TEST-SELF-TARGET"
                                  "target" "self"))))
             (test-assert
               (and (tool-result-success-p result)
                    (search "Return the installed test value."
                            (tool-result-content result)))
               "lisp.describe target self describes the installed definition"))
           (let* ((conversation
                    (conversation-create configuration
                                         :identifier "self-sbcl-source"))
                  (context
                    (make-instance 'tool-context
                                   :configuration configuration
                                   :worker        nil
                                   :conversation  conversation))
                  (result
                    (tool-execute
                     (tool-registry-find (make-default-tool-registry)
                                         "lisp"
                                         "source")
                     context
                     (json-object "name" "CL:MAPCAR"
                                  "target" "self"
                                  "kind" "function"))))
              (test-assert
               (and (tool-result-success-p result)
                    (search "src/code/list.lisp"
                            (tool-result-content result)))
               "lisp.source target self falls back to matching active SBCL source"))
           (let* ((conversation
                    (conversation-create configuration
                                         :identifier "self-dependency-source"))
                  (context
                    (make-instance 'tool-context
                                   :configuration configuration
                                   :worker        nil
                                   :conversation  conversation))
                  (result
                    (tool-execute
                     (tool-registry-find (make-default-tool-registry)
                                         "lisp"
                                         "source")
                     context
                     (json-object
                      "name" "SBCL-WORKERS:SBCL-WORKER-CREATE"
                      "target" "self"))))
              (test-assert
               (and (tool-result-success-p result)
                    (search "sbcl-workers:source/workers.lisp"
                            (tool-result-content result))
                    (search "(defun sbcl-worker-create"
                            (tool-result-content result)))
               "lisp.source target self reads exact pinned dependency source"))
           (test-assert
            (handler-case
                (progn
                  (self-dependency-definitions
                   'sbcl-workers:sbcl-worker-create
                   (find-package '#:sbcl-workers)
                   :system-name "not-an-autolith-dependency")
                  nil)
              (source-mutation-error ()
                t))
            "dependency source inspection rejects systems outside Autolith")
           (test-assert
            (equal (definition-signature
                    '(defmethod sample-operation ((left string) right) left))
                   (definition-signature
                    '(defmethod sample-operation ((value string) ignored) value)))
            "method identity ignores parameter names while retaining specializers")
           (test-assert
            (definition-form-p '(defun (setf sample-value) (value object)
                                  (declare (ignore object))
                                  value))
            "definition identity accepts SETF function names")
           (test-assert (definition-form-p '(defparameter *sample-value* 42))
                        "durable definitions include mutable global parameters")
           (test-assert
            (not (definition-form-p '(defconstant constant-trial 42)))
            "durable definitions reject Common Lisp constants")
           (test-assert
            (not (definition-form-p '(define-constant constant-trial 42)))
            "durable definitions reject compatibility constant macros"))
       (setf (symbol-function 'test-self-target) previous-function)
       (remhash (definition-key '(defun test-self-target () 0))
                *exploratory-definitions*)
       (when implementation-key
         (remhash implementation-key *exploratory-definitions*))
       (call-with-package-unlocked
        implementation-package
        (lambda ()
          (let ((symbol (find-symbol implementation-name
                                     implementation-package)))
            (when symbol
              (when (fboundp symbol)
                (fmakunbound symbol))
              (unintern symbol implementation-package)))))
       (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-self-definition-installation-rollback () null)
(defun test-self-definition-installation-rollback ()
  "Test failed definition installation restores exact live and cached state."
  (let* ((*package*                         (find-package '#:autolith))
         (*image-state-initialized-p*       nil)
         (*active-image-commit-identifier*  nil)
         (*active-image-history-commit*     nil)
         (*active-image-lineage-identifier* nil)
         (configuration                     (test-configuration))
         (root                              (test-configuration-root configuration))
         (existing-name                     'test-self-atomic-existing)
         (new-name                          'test-self-atomic-new)
         (existing-identifier
           (context--definition-identifier existing-name))
         (new-identifier                    (context--definition-identifier new-name))
         (baseline-source
           "(define-context-contributor test-self-atomic-existing (context) (declare (ignore context)) :baseline)")
         (replacement-source
           "(define-context-contributor test-self-atomic-existing (context) (declare (ignore context)) :replacement)")
         (new-source
           "(define-context-contributor test-self-atomic-new (context) (declare (ignore context)) :new)")
         (baseline-definition               (self-read-form baseline-source))
         (new-definition                    (self-read-form new-source))
         (existing-target                   (definition-key baseline-definition))
         (new-target                        (definition-key new-definition))
         (original-journal-function         (symbol-function 'mutation-journal-append))
         (original-register-function
           (symbol-function 'register-context-contributor)))
    (image-state-load configuration)
    (unwind-protect
         (progn
           (when (fboundp existing-name)
             (fmakunbound existing-name))
           (when (fboundp new-name)
             (fmakunbound new-name))
           (unregister-context-contributor existing-identifier)
           (unregister-context-contributor new-identifier)
           (remhash existing-target *exploratory-definitions*)
           (remhash new-target *exploratory-definitions*)
           (self--install-definition baseline-definition baseline-source)
           (let ((baseline-registration
                   (context--registration-snapshot existing-identifier)))
             (setf (symbol-function 'mutation-journal-append)
                   (lambda (checked-configuration record)
                     (if (and (eq (getf (rest record) :kind) :definition)
                              (eq (getf (rest record) :result) :installed))
                         (error "Injected installed-journal failure.")
                         (funcall original-journal-function
                                  checked-configuration
                                  record))))
             (test-assert
              (handler-case
                  (progn
                    (self-install-definition configuration replacement-source)
                    nil)
                (error ()
                  t))
              "an installed-journal failure rejects the exploratory definition")
             (test-assert
              (eq (funcall (symbol-function existing-name) nil) :baseline)
              "failed installation restores the exact preceding function")
             (test-assert
              (equal (context--registration-snapshot existing-identifier)
                     baseline-registration)
              "failed installation restores the preceding side registration")
             (test-assert
              (string= (gethash existing-target *exploratory-definitions*)
                       baseline-source)
              "failed installation restores the preceding exploratory source")
             (setf (symbol-function 'mutation-journal-append)
                   original-journal-function))
           (setf (symbol-function 'register-context-contributor)
                 (lambda (identifier function-designator &key source)
                   (declare (ignore identifier function-designator source))
                   (error "Injected registration failure.")))
           (test-assert
            (handler-case
                (progn
                  (self-install-definition configuration new-source)
                  nil)
              (error ()
                t))
            "a partial defining-form failure rejects the new definition")
           (test-assert (not (fboundp new-name))
                        "partial installation restores an unbound function")
           (test-assert (null (context--registration-snapshot new-identifier))
                        "partial installation removes a new side registration")
           (test-assert
            (not (nth-value 1
                            (gethash new-target *exploratory-definitions*)))
            "failed installation does not invent an exploratory source")
           (test-assert
            (equal
             (loop for record in (test-mutation-journal-records configuration)
                   when (and (eq (first record) :mutation)
                             (member (getf (rest record) :target)
                                     (list existing-target new-target)
                                     :test #'string=))
                     collect (getf (rest record) :result))
             '(:pending :failed :pending :failed))
            "each rejected definition journals pending and failed states"))
      (setf (symbol-function 'mutation-journal-append)
            original-journal-function
            (symbol-function 'register-context-contributor)
            original-register-function)
      (unregister-context-contributor existing-identifier)
      (unregister-context-contributor new-identifier)
      (when (fboundp existing-name)
        (fmakunbound existing-name))
      (when (fboundp new-name)
        (fmakunbound new-name))
      (remhash existing-target *exploratory-definitions*)
      (remhash new-target *exploratory-definitions*)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-self-application-command-definitions () null)
(defun test-self-application-command-definitions ()
  "Test command definition identity, rollback, discard, and private replay."
  (let* ((*package*                    (find-package '#:autolith))
         (configuration                (test-configuration))
         (root                         (test-configuration-root configuration))
         (registry-snapshot            (application-command--registry-snapshot))
         (definition-names
           '(test-self-command-existing
             test-self-command-new
             test-self-command-collision-owner
             test-self-command-collision-rejected
             test-self-command-replay))
         (function-snapshots
           (loop for name in definition-names
                 collect
                 (list name (function-binding-snapshot name))))
         (existing-baseline-source
           (test-application-command-definition-source
            :definition-name 'test-self-command-existing
            :name            "self-command-existing"
            :aliases         nil
            :action          ':continue
            :description     "Return the baseline command action."
            :tip             "Use (self-command-existing) for the baseline action."))
         (existing-replacement-source
           (test-application-command-definition-source
            :definition-name 'test-self-command-existing
            :name            "self-command-existing"
            :aliases         '("self-command-existing-alias")
            :action          ':continue
            :value           ':replacement
            :description     "Return the replacement command action."
            :tip             "Use (self-command-existing) for the replacement action."))
         (new-source
           (test-application-command-definition-source
            :definition-name 'test-self-command-new
            :name            "self-command-new"
            :aliases         nil
            :action          ':continue
            :description     "Return the new command action."
            :tip             "Use (self-command-new) for the new action."))
         (collision-owner-source
           (test-application-command-definition-source
            :definition-name 'test-self-command-collision-owner
            :name            "self-command-collision-owner"
            :aliases         '("self-command-collision")
            :action          ':continue
            :description     "Own the colliding command alias."
            :tip             "Use (self-command-collision-owner) for the owner."))
         (collision-rejected-source
           (test-application-command-definition-source
            :definition-name 'test-self-command-collision-rejected
            :name            "self-command-collision"
            :aliases         nil
            :action          ':continue
            :description     "Attempt to collide with an existing alias."
            :tip             "This colliding command must never become effective."))
         (replay-source
           (test-application-command-definition-source
            :definition-name 'test-self-command-replay
            :name            "self-command-replay"
            :aliases         '("self-command-replay-alias")
            :action          ':continue
            :description     "Return the replayed command action."
            :tip             "Use (self-command-replay) after private replay."))
         (existing-baseline-definition
           (self-read-form existing-baseline-source :read-eval nil))
         (existing-replacement-definition
           (self-read-form existing-replacement-source :read-eval nil))
         (new-definition               (self-read-form new-source :read-eval nil))
         (collision-rejected-definition
           (self-read-form collision-rejected-source :read-eval nil))
         (replay-definition            (self-read-form replay-source :read-eval nil))
         (targets
           (mapcar
            #'definition-key
            (list existing-baseline-definition
                  new-definition
                  collision-rejected-definition
                  replay-definition)))
         (previous-state-initialized-p *image-state-initialized-p*)
         (previous-commit-identifier   *active-image-commit-identifier*)
         (previous-history-commit      *active-image-history-commit*)
         (previous-lineage-identifier  *active-image-lineage-identifier*))
    (unwind-protect
         (progn
           (dolist (name definition-names)
             (unregister-application-command name :source ':runtime)
             (when (fboundp name)
               (fmakunbound name)))
           (dolist (target targets)
             (remhash target *exploratory-definitions*))
           (setf *image-state-initialized-p* nil
                 *active-image-commit-identifier* nil
                 *active-image-history-commit* nil
                 *active-image-lineage-identifier* nil)
           (image-state-load configuration)
           (test-assert
            (definition-form-p existing-baseline-definition)
            "application commands are supported top-level definitions")
           (test-assert
            (equal (definition-signature existing-baseline-definition)
                   (definition-signature existing-replacement-definition))
            "command definition identity survives metadata changes")
           (test-assert
            (not
             (equal (definition-signature existing-baseline-definition)
                    '(defun test-self-command-existing)))
            "command definitions remain distinct from same-named functions")
           (let* ((tracked-root (merge-pathnames "tracked/" root))
                  (tracked-pathname
                    (merge-pathnames "src/application/commands.lisp" tracked-root))
                  (tracked-configuration
                    (test-configuration-for-source-root tracked-root)))
             (ensure-directories-exist tracked-pathname)
             (with-open-file (stream tracked-pathname
                                     :direction         ':output
                                     :if-exists         ':supersede
                                     :if-does-not-exist ':create
                                     :external-format   ':utf-8)
               (format stream "(in-package #:autolith)~2%~A~%"
                       replay-source))
             (let ((definitions
                     (self-tracked-definitions
                      tracked-configuration
                      'test-self-command-replay)))
               (test-assert
                (and (= (length definitions) 1)
                     (string= (tracked-definition-source (first definitions)) replay-source))
                "tracked source inspection finds application command definitions")))
           (eval existing-baseline-definition)
           (let ((baseline-binding
                   (fdefinition 'test-self-command-existing))
                 (baseline-registration
                   (application-command--registration-snapshot
                    'test-self-command-existing
                    ':runtime))
                 (baseline-command
                   (application-command-find "self-command-existing")))
             (self-install-definition
              configuration
              existing-replacement-source)
             (test-assert
              (eq (nth-value 1 (funcall
                                (fdefinition 'test-self-command-existing)
                                nil))
                  ':replacement)
              "self.define installs replacement command behavior")
             (test-assert
              (eq (application-command-definition-name
                   (application-command-find
                    "self-command-existing-alias"))
                  'test-self-command-existing)
              "self.define publishes replacement command metadata")
             (self-discard-mutation configuration nil)
             (test-assert
              (eq (fdefinition 'test-self-command-existing)
                  baseline-binding)
              "discard restores an existing command's exact function")
             (test-assert
              (equal
               (application-command--registration-snapshot
                'test-self-command-existing
                ':runtime)
               baseline-registration)
              "discard restores an existing command's exact runtime registration")
             (test-assert
              (and (eq (application-command-find "self-command-existing")
                       baseline-command)
                   (null
                    (application-command-find
                     "self-command-existing-alias")))
              "discard restores the preceding command projection"))
           (self-install-definition configuration new-source)
           (test-assert
            (and (fboundp 'test-self-command-new)
                 (eq
                  (application-command-definition-name
                   (application-command-find "self-command-new"))
                  'test-self-command-new))
            "self.define installs a new command and registration")
           (self-discard-mutation configuration nil)
           (test-assert
            (and (not (fboundp 'test-self-command-new))
                 (null
                  (application-command--registration-snapshot
                   'test-self-command-new
                   ':runtime))
                 (null (application-command-find "self-command-new")))
            "discard removes a new command's function and registration")
           (eval (self-read-form collision-owner-source :read-eval nil))
           (let ((owner-command
                   (application-command-find "self-command-collision")))
             (test-assert
              (handler-case
                  (progn
                    (self-install-definition
                     configuration
                     collision-rejected-source)
                    nil)
                (error ()
                  t))
              "identifier collision rejects a new command definition")
             (test-assert
              (and
               (not (fboundp 'test-self-command-collision-rejected))
               (null
                (application-command--registration-snapshot
                 'test-self-command-collision-rejected
                 ':runtime))
               (eq (application-command-find "self-command-collision")
                   owner-command)
               (not
                (nth-value
                 1
                 (gethash
                  (definition-key collision-rejected-definition)
                  *exploratory-definitions*))))
              "collision rollback restores the exact function, registry, and cache"))
           (let ((script (merge-pathnames "command-replay.lisp" root)))
             (image-commit-write-script
              script
              :identifier "command-replay"
              :title      "Replay one application command"
              :entries
              (list
               (list :kind    ':definition
                     :id      "command-replay-definition"
                     :target  (definition-key replay-definition)
                     :package "AUTOLITH"
                     :source  replay-source)))
             (load script)
             (load script))
           (test-assert
            (= (loop for registration in (application-command--registry-snapshot)
                     for command = (application-command-registration-command registration)
                     count (and (eq (application-command-registration-source registration) ':runtime)
                                (eq (application-command-definition-name command) 'test-self-command-replay)))
               1)
            "private replay replaces rather than duplicates command registration")
           (test-assert
            (and
             (eq
              (application-command-definition-name
               (application-command-find
                "self-command-replay-alias"))
              'test-self-command-replay)
             (eq
              (funcall
               (application-command-handler
                (application-command-find "self-command-replay"))
               nil)
              ':continue))
            "private replay reconstructs command metadata and behavior"))
      (application-command--registry-restore registry-snapshot)
      (dolist (snapshot function-snapshots)
        (function-binding-restore (first snapshot) (second snapshot)))
      (dolist (target targets)
        (remhash target *exploratory-definitions*))
      (setf *image-state-initialized-p* previous-state-initialized-p
            *active-image-commit-identifier* previous-commit-identifier
            *active-image-history-commit* previous-history-commit
            *active-image-lineage-identifier* previous-lineage-identifier)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-self-restart-selection () null)
(defun test-self-restart-selection ()
  "Test restart discovery and selection through the active-image tools."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration)))
    (unwind-protect
         (let* ((conversation (conversation-create configuration
                                                   :identifier "restarts"))
                (context      (make-instance 'tool-context
                                             :configuration configuration
                                             :worker        nil
                                             :conversation  conversation))
                (registry     (make-default-tool-registry)))
           (labels ((run (&rest arguments)
                      "Execute self.eval with ARGUMENTS through the registry."
                      (tool-registry-execute-call
                       registry
                       (json-object "namespace" "self"
                                    "name" "eval"
                                    "arguments" (json-encode
                                                 (apply #'json-object
                                                        arguments)))
                       context)))
             (test-assert
              (tool-result-success-p
               (run "forms"
                    (vector "(assert (eq *package* (find-package \"AUTOLITH\")))"
                            "(assert (fboundp 'application-prompt-cache-request-model))"
                            "(assert (eq 'autolith:application-prompt-cache-request-model 'autolith::application-prompt-cache-request-model))")))
              "self.eval reads and evaluates internal symbols in AUTOLITH")
             (let ((result (run "forms"
                                (vector "(cerror \"Keep going anyway.\" \"Deliberate stop.\")"))))
               (test-assert (not (tool-result-success-p result))
                            "correctable conditions fail without a restart")
               (test-assert (search "Available restarts"
                                    (tool-result-content result))
                            "failures enumerate the available restarts")
               (test-assert (search "CONTINUE" (tool-result-content result))
                            "the continue restart is offered"))
             (test-assert (tool-result-success-p
                           (run "forms"
                                (vector "(cerror \"Keep going anyway.\" \"Deliberate stop.\")")
                                "restart" "CONTINUE"))
                          "selecting continue completes the operation")
             (let ((result (run "forms"
                                (vector "(restart-case (error \"Needs a value.\") (use-value (value) value))")
                                "restart" "USE-VALUE"
                                "restart-value" "(* 6 7)")))
               (test-assert (and (tool-result-success-p result)
                                 (search "42" (tool-result-content result)))
                            "value restarts receive the evaluated value"))
             (test-assert (not (tool-result-success-p
                                (run "forms"
                                     (vector "(cerror \"Keep going.\" \"Stop.\")")
                                     "restart" "NO-SUCH-RESTART")))
                          "unknown restart names still fail with the menu")
             (let ((late (run "forms"
                              (vector "(defpackage #:self-eval-late (:use #:cl) (:export #:answer))"
                                      "(defun self-eval-late:answer () 42)"
                                      "(self-eval-late:answer)"))))
               (test-assert (and (tool-result-success-p late)
                                 (search "42" (tool-result-content late)))
                            "a later form uses a package an earlier form created"))
             (unwind-protect
                  (progn
                    (test-assert
                     (tool-result-success-p
                      (run "forms"
                           (vector "(defpackage #:self-eval-private (:use #:cl))"
                                   "(defun self-eval-private::answer () 42)"
                                   "(assert (= (self-eval-private::answer) 42))")))
                     "explicit internal qualification works in foreign packages")
                    (test-assert
                     (not (tool-result-success-p
                           (run "forms" (vector "(self-eval-private:answer)"))))
                     "foreign packages require exports for single-colon references"))
               (when (find-package '#:self-eval-private)
                 (delete-package '#:self-eval-private)))
             (let ((failed (run "forms" (vector "1" "(error \"second form failed\")" "3"))))
               (test-assert (and (not (tool-result-success-p failed))
                                 (search "Form 2 of 3 failed: second form failed"
                                         (tool-result-content failed)))
                            "a failing form of several is named by its position"))
             (test-assert (not (tool-result-success-p (run "forms" "(+ 1 2)")))
                          "forms must be an array rather than one string")))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-self-discard () null)
(defun test-self-discard ()
  "Test exact layered restoration and append-only exploratory discard state."
  (let* ((configuration                (test-configuration))
         (root                         (test-configuration-root configuration))
         (previous-function            (symbol-function 'test-self-target))
         (previous-setting             *test-discard-setting*)
         (previous-state-initialized-p *image-state-initialized-p*)
         (previous-commit-identifier   *active-image-commit-identifier*)
         (previous-history-commit      *active-image-history-commit*)
         (previous-lineage-identifier  *active-image-lineage-identifier*))
    (unwind-protect
         (let* ((conversation
                  (conversation-create configuration :identifier "self-discard"))
                (context
                  (make-instance 'tool-context
                                 :configuration configuration
                                 :worker        nil
                                 :conversation  conversation))
                (registry      (make-default-tool-registry))
                (diff-tool     (tool-registry-find registry "self" "diff"))
                (exercise-tool (tool-registry-find registry "self" "exercise"))
                (discard-tool  (tool-registry-find registry "self" "discard")))
           (setf *image-state-initialized-p* nil
                 *active-image-commit-identifier* nil
                 *active-image-history-commit* nil
                 *active-image-lineage-identifier* nil)
           (image-state-load configuration)
           (self-install-definition configuration "(defparameter *test-discard-setting* :first)")
           (let ((result
                   (tool-execute
                    exercise-tool
                    context
                    (json-object
                     "form"
                     "(assert (eq *test-discard-setting* :first))"))))
             (test-assert
              (and (tool-result-success-p result)
                   (search "passed for mutation" (tool-result-content result)))
              "self.exercise reports a focused passing assertion"))
           (test-assert
            (handler-case
                (progn
                  (tool-execute exercise-tool
                                context
                                (json-object "form" "(assert nil)"))
                  nil)
              (error ()
                t))
            "self.exercise propagates a focused assertion failure")
           (let ((exercise-records
                   (remove-if-not
                    (lambda (record)
                      (and (eq (first record) :mutation)
                           (eq (getf (rest record) :kind) :exercise)))
                    (test-mutation-journal-records configuration))))
             (test-assert
              (equal (mapcar (lambda (record)
                               (getf (rest record) :result))
                             exercise-records)
                     '(:pending :passed :pending :failed))
              "focused exercise evidence is append-only and records outcomes"))
           (self-install-definition configuration "(defparameter *test-discard-setting* :second)")
           (let ((diff (tool-execute diff-tool context (json-object))))
             (test-assert
              (and (search "Installed mutations: 2"
                           (tool-result-content diff))
                   (search "Effective changes: 1"
                           (tool-result-content diff))
                   (search ":second" (tool-result-content diff))
                   (not (search ":first" (tool-result-content diff))))
              "self.diff collapses layered edits to their effective state"))
           (tool-execute discard-tool context (json-object))
           (test-assert (eq *test-discard-setting* :first)
                        "self.discard restores an exact previous object value")
           (test-assert (= (length (image-commit-pending-records configuration))
                           1)
                        "discarding a layered set exposes its preceding mutation")
           (tool-execute discard-tool context (json-object))
           (test-assert (eq *test-discard-setting* :baseline)
                        "discarding the first set restores its baseline binding")
           (self-install-definition
            configuration
            "(defun test-self-target () \"Return first discard layer.\" 1)")
           (self-install-definition
            configuration
            "(defun test-self-target () \"Return second discard layer.\" 2)")
           (tool-execute discard-tool context (json-object))
           (test-assert (= (test-self-target) 1)
                        "self.discard peels back a layered definition")
           (test-assert
            (search "Return first discard layer."
                    (gethash (definition-key '(defun test-self-target () 0))
                             *exploratory-definitions*))
            "a layered discard exposes the preceding exploratory source")
           (let* ((effective
                    (image-commit-effective-pending-records configuration))
                  (identifier (getf (rest (first effective)) :id)))
             (tool-execute discard-tool
                           context
                           (json-object "mutation" identifier)))
           (test-assert (= (test-self-target) 0)
                        "an identified definition discard restores its exact function")
           (test-assert
            (null (gethash (definition-key '(defun test-self-target () 0))
                           *exploratory-definitions*))
            "discarding the first definition clears its exploratory source")
           (self-install-definition
            configuration
            "(defun test-new-discard-target () \"Exist only briefly.\" 3)")
           (test-assert (fboundp 'test-new-discard-target)
                        "the new exploratory definition is installed")
           (tool-execute discard-tool context (json-object))
           (test-assert (not (fboundp 'test-new-discard-target))
                        "discarding a new definition restores an unbound function")
           (test-assert (null (image-commit-pending-records configuration))
                        "completed discards leave no commit candidates")
           (let ((result
                   (tool-execute
                    exercise-tool
                    context
                    (json-object
                     "form"
                     "(assert (eq *test-discard-setting* :baseline))"))))
             (test-assert
              (and (tool-result-success-p result)
                   (search "current active state"
                           (tool-result-content result)))
              "self.exercise verifies restored state after discard"))
           (test-assert
            (handler-case
                (progn
                  (tool-execute exercise-tool
                                context
                                (json-object "form" "t"
                                             "mutation" "absent"))
                  nil)
              (source-mutation-error ()
                t))
            "self.exercise rejects an unknown mutation identifier")
           (test-assert
            (handler-case
                (progn
                  (tool-execute discard-tool
                                context
                                (json-object "mutation" "absent"))
                  nil)
              (source-mutation-error ()
                t))
            "self.discard rejects an unknown mutation identifier"))
      (setf (symbol-function 'test-self-target) previous-function
            *test-discard-setting* previous-setting
            *image-state-initialized-p* previous-state-initialized-p
            *active-image-commit-identifier* previous-commit-identifier
            *active-image-history-commit* previous-history-commit
            *active-image-lineage-identifier* previous-lineage-identifier)
      (when (fboundp 'test-new-discard-target)
        (fmakunbound 'test-new-discard-target))
      (clrhash *exploratory-undo-actions*)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-image-commit-proposed-forms-check () null)
(defun test-image-commit-proposed-forms-check ()
  "Test the default commit gate reads proposed definitions without the suite."
  (flet ((record (identifier proposed)
           (list :mutation :id identifier :kind :definition
                 :target identifier :proposed proposed)))
    (test-assert
     (search "2 proposed forms"
             (image-commit-proposed-forms-check
              (list (record "a" "(defun mutation-checker-test-a () 1)")
                    (record "b" "(defun mutation-checker-test-b () 2)"))
              nil))
     "the structural gate reads every proposed definition form")
    (test-assert
     (search "0 proposed forms"
             (image-commit-proposed-forms-check
              (list (record "removal" nil))
              nil))
     "records without proposed sources pass the structural gate")
    (test-assert
     (handler-case
         (progn (image-commit-proposed-forms-check
                 (list (record "broken" "(defun broken ("))
                 nil)
                nil)
       (image-commit-error (condition)
         (and (eq (image-commit-error-stage condition) ':validation)
              (search "broken" (autolith-error-message condition)))))
     "unreadable proposed definitions fail commit validation")
    (test-assert
     (handler-case
         (progn (image-commit-proposed-forms-check
                 (list (record "hostile" "#.(error \"never evaluated\")"))
                 nil)
                nil)
       (image-commit-error () t))
     "the structural gate never evaluates reader forms"))
  nil)

(-> test-convert-private-image () null)
(defun test-convert-private-image ()
  "Migrate synthetic legacy selections without evaluating them in the converter."
  (load (asdf:system-relative-pathname :autolith "script/convert-image.lisp"))
  (let ((convert (symbol-function 'convert-image)))
    (dolist (version '(1 2))
      (with-test-configuration (configuration root)
        (let* ((old-id       (make-identifier))
               (directory    (if (= version 1)
                                 (image-commit--directory configuration old-id)
                                 (merge-pathnames "original/" root)))
               (manifest     (merge-pathnames "manifest.sexp" directory))
               (script       (merge-pathnames "reconstruct.lisp" directory))
               (pointer-path (configuration-current-image-commit-path configuration))
               (entries      (list (list :kind    ':definition
                                         :id      "define-setting"
                                         :target  (definition-key '(defparameter *test-self-setting* 6))
                                         :package "AUTOLITH"
                                         :source  "(defparameter *test-self-setting* 6)")
                                   (list :kind   ':set
                                         :id     "adjust-setting"
                                         :target "AUTOLITH::*TEST-SELF-SETTING*"
                                         :source "(1+ *test-self-setting*)"))))
          (image-commit--write-string-atomically script "(error \"Do not load the old script.\")")
          (image-commit--write-form-atomically
           manifest
           (image-commit--manifest-form :identifier                    old-id
                                        :title                         "Legacy setting"
                                        :script-pathname               script
                                        :entries                       entries
                                        :consumed-mutation-identifiers '("define-setting" "adjust-setting")
                                        :journal-position              19
                                        :created-at                    1))
          (let* ((history (when (= version 2)
                            (image-history-commit configuration
                                                  :identifier        old-id
                                                  :title             "Retain legacy fixture"
                                                  :manifest-pathname manifest
                                                  :script-pathname   script)))
                 (pointer (append (list :current-image-commit :version version :id old-id)
                                  (when history (list :history-commit history))))
                 (fail-p  t)
                 (*image-commit-replay-probe-function*
                   (lambda (probe-configuration replay identifier)
                     (test-assert (equal (read-portable-form pointer-path) pointer)
                                  "conversion probes before replacing the old selection")
                     (when fail-p
                       (error 'image-commit-error :message  "Injected conversion probe failure."
                                                  :pathname replay
                                                  :stage    ':replay-probe))
                     (let ((*test-self-setting*  0)
                           (*image-replay-skips* nil))
                       (image-commit-replay
                        probe-configuration
                        (image-commit--load-directory (uiop:pathname-directory-pathname replay) identifier))
                       (test-assert (= *test-self-setting* 7)
                                    "converted assignment evaluates after its preceding definition")
                       (test-assert (null *image-replay-skips*) "converted definitions replay"))
                     nil)))
            (image-commit--write-form-atomically pointer-path pointer)
            (test-assert
             (handler-case (progn (funcall convert configuration) nil)
               (image-commit-error (condition)
                 (eq (image-commit-error-stage condition) ':replay-probe)))
             "the conversion propagates a replay probe failure")
            (test-assert (equal (read-portable-form pointer-path) pointer)
                         "a failed replay probe leaves the old pointer selected")
            (setf fail-p nil)
            (let* ((converted (funcall convert configuration))
                   (selected  (read-portable-form pointer-path))
                   (restored  (image-commit-load configuration (getf (rest selected) :id)
                                                 :history-commit (getf (rest selected) :history-commit))))
              (test-assert (and (eql (getf (rest selected) :version) 2)
                                (string= (image-commit-parent-identifier restored) old-id)
                                (equal (image-commit-entries restored) (image-commit-entries converted))
                                (every #'image-commit--entry-p (image-commit-entries restored))
                                (= (image-commit-journal-position restored) 19)
                                (equal (image-commit-consumed-mutation-identifiers restored)
                                       '("define-setting" "adjust-setting")))
                           "strict selection loads the converted definitions and journal metadata")
              (test-assert (null (funcall convert configuration)) "a converted selection needs no second conversion")
              (with-test-configuration (moved)
                (let* ((history-root  (configuration-mutation-history-root moved))
                       (moved-pointer (configuration-current-image-commit-path moved))
                       (identifier    (image-commit-identifier converted))
                       (directory     (image-commit--directory moved identifier)))
                  (ensure-directories-exist history-root)
                  (uiop:run-program
                   (list "git" "clone" "--quiet" "--no-local"
                         (namestring (configuration-mutation-history-root configuration))
                         (namestring history-root))
                   :output ':string :error-output ':output)
                  (image-commit--write-form-atomically moved-pointer selected)
                  (test-assert (not (probe-file directory)) "the moved cache starts empty")
                  (multiple-value-bind (selected-id history-id)
                      (image-commit--pointer-state moved)
                    (let ((commit               (image-commit-load moved selected-id :history-commit history-id))
                          (*test-self-setting*  0)
                          (*image-replay-skips* nil))
                      (test-assert (uiop:pathname-equal (image-commit-script-pathname commit)
                                                        (merge-pathnames "reconstruct.lisp" directory))
                                   "restoration resolves the script in the moved directory")
                      (image-commit-replay moved commit)
                      (test-assert (= *test-self-setting* 7)
                                   "the relocated snapshot replays from Git without the old cache")))))))))))
  nil)

(-> test-image-commit-pending-fold () null)
(defun test-image-commit-pending-fold ()
  "Exercise pending order, discard baselines, and consumption through diff and commit."
  (with-test-configuration (configuration)
    (let* ((*image-state-initialized-p*          t)
           (*active-image-lineage-identifier*    "fold-fixture")
           (*active-image-commit-identifier*     nil)
           (*active-image-history-commit*        nil)
           (*image-replay-skips*                 nil)
           (*exploratory-undo-actions*           (make-hash-table :test #'equal))
           (*image-commit-replay-probe-function* (constantly nil))
           (context                              (make-instance 'tool-context :configuration configuration))
           (registry                             (make-default-tool-registry))
           (diff                                 (tool-registry-find registry "self" "diff"))
           (commit                               (tool-registry-find registry "self" "commit"))
           (query                                (symbol-function 'mutation-journal-query))
           (queries                              0))
      (labels ((record (identifier target &key previous proposed)
                 "Append an installed synthetic definition to this lineage."
                 (mutation-journal-append
                  configuration
                  (list :mutation :kind ':definition :result ':installed
                        :id identifier :lineage *active-image-lineage-identifier*
                        :target target :previous previous :proposed proposed :package "AUTOLITH"))))
        (let ((parent (image-commit--publish-snapshot
                       configuration
                       :identifier           (make-identifier)
                       :title                "Seed fold fixture"
                       :entries              '((:kind :definition :id "base" :target "A"
                                                :package "AUTOLITH" :source "(defparameter *fold-a* 1)"))
                       :mutation-identifiers '("consumed")
                       :journal-position     0)))
          (setf *active-image-commit-identifier* (image-commit-identifier parent)
                *active-image-history-commit* (image-commit-history-commit parent)))
        (record "consumed" "ignored" :proposed "(defparameter *fold-ignored* 0)")
        (record "discarded" "B" :previous "(defparameter *fold-b* 3)" :proposed "(defparameter *fold-b* 9)")
        (mutation-journal-append
         configuration
         (list :mutation :kind ':discard :result ':discarded
               :id "discarded" :lineage *active-image-lineage-identifier*))
        (record "b-first" "B" :previous "(defparameter *fold-b* 0)" :proposed "(defparameter *fold-b* 2)")
        (record "a-revert" "A" :previous "(defparameter *fold-a* 2)" :proposed "(defparameter *fold-a* 1)")
        (record "c-only" "C" :proposed "(defparameter *fold-c* 1)")
        (record "b-last" "B" :previous "(defparameter *fold-b* 2)" :proposed "(defparameter *fold-b* 3)")
        (test-call-with-function-replacements
         (list (list 'mutation-journal-query
                     (lambda (configuration reducer)
                       (incf queries)
                       (funcall query configuration reducer))))
         (lambda ()
           (let* ((result (tool-execute diff context (json-object)))
                  (text   (tool-result-content result))
                  (c      (search "c-only" text))
                  (b      (search "b-last" text)))
             (test-assert (= queries 1) "self.diff reads the pending journal once")
             (test-assert (and c b (< c b) (search "Installed mutations: 4" text)
                               (search "Effective changes: 2" text))
                          "self.diff uses the committed and surviving baselines in last occurrence order"))
           (setf queries 0)
           (let ((result (tool-execute commit context (json-object "title" "Commit fold fixture"))))
             (test-assert (tool-result-success-p result) "the pending snapshot commits")
             (test-assert (= queries 2) "self.commit folds pending records once and reserves its verification ID separately"))))
        (let ((published (image-commit-current configuration)))
          (test-assert (equal (mapcar (lambda (entry) (getf entry :id)) (image-commit-entries published))
                              '("a-revert" "c-only" "b-last"))
                       "replay entries retain the last occurrence order")
          (test-assert (equal (image-commit-consumed-mutation-identifiers published)
                              '("consumed" "b-first" "a-revert" "c-only" "b-last"))
                       "the commit consumes all surviving IDs, including superseded and reverted changes")
          (test-assert (null (image-commit-pending-records configuration)) "published records no longer appear as pending")))))
  nil)

(-> test-durable-self-mutation () null)
(defun test-durable-self-mutation ()
  "Test private live-mutation commits, replay, and recovery."
  (let* ((source-root
           (uiop:ensure-directory-pathname
            (merge-pathnames
             (format nil "autolith-durable-tests-~A/" (make-identifier))
             (uiop:temporary-directory))))
         (configuration                (test-configuration-for-source-root source-root))
         (outside-workspace
           (uiop:ensure-directory-pathname
            (merge-pathnames "unrelated-workspace/"
                             (uiop:temporary-directory))))
         (source-pathname              (merge-pathnames "src/definitions.lisp" source-root))
         (previous-function            (symbol-function 'test-self-target))
         (previous-setting             *test-self-setting*)
         (previous-state-initialized-p *image-state-initialized-p*)
         (previous-commit-identifier   *active-image-commit-identifier*)
         (previous-history-commit      *active-image-history-commit*)
         (previous-lineage-identifier  *active-image-lineage-identifier*)
         (*image-commit-replay-probe-function*
           (lambda (checked-configuration script identifier)
             (declare (ignore checked-configuration identifier))
             (test-assert (probe-file script)
                          "private replay is written before its clean probe")
             nil)))
    (unwind-protect
         (progn
           (ensure-directories-exist source-pathname)
           (with-open-file (stream source-pathname
                                   :direction         ':output
                                   :if-exists         ':supersede
                                   :if-does-not-exist ':create
                                   :external-format   ':utf-8)
             (format stream
                     "(in-package #:autolith)~%~%(defun test-self-target () \"Return the durable baseline.\" 0)~%"))
           (test-self-git-command configuration '("init" "--quiet"))
           (test-self-git-command configuration
                                  '("config" "user.name" "Autolith Test"))
           (test-self-git-command
            configuration
            '("config" "user.email" "autolith-test@example.invalid"))
           (test-self-git-command configuration '("add" "src/definitions.lisp"))
           (test-self-git-command configuration
                                  '("commit" "--quiet" "--no-gpg-sign" "-m" "Create baseline"))
           (let* ((conversation
                    (conversation-create configuration
                                         :identifier "durable-mutation"))
                  (context
                    (make-instance 'tool-context
                                   :configuration configuration
                                   :worker        nil
                                   :conversation  conversation))
                  (outside-configuration
                    (configuration-copy configuration
                                        :source-root       source-root
                                        :working-directory outside-workspace))
                  (outside-context
                    (make-instance 'tool-context
                                   :configuration outside-configuration
                                   :worker        nil
                                   :conversation  conversation))
                  (registry    (make-default-tool-registry))
                  (diff-tool   (tool-registry-find registry "self" "diff"))
                  (commit-tool (tool-registry-find registry "self" "commit")))
              (setf *image-state-initialized-p* nil
                    *active-image-commit-identifier* nil
                    *active-image-history-commit* nil
                    *active-image-lineage-identifier* nil)
              (test-assert (null (image-state-load configuration))
                           "startup initializes an empty private mutation lineage")
              (test-assert (null (image-commit-current configuration))
                           "empty startup begins without a private image commit")
              (let* ((current-source
                       "(defun test-self-target () \"Return the v0.31.1 committed value.\" 10)")
                     (identifier        (make-identifier))
                     (directory         (image-commit--directory configuration identifier))
                     (script-pathname   (merge-pathnames "reconstruct.lisp" directory))
                     (manifest-pathname (merge-pathnames "manifest.sexp" directory))
                     (entries
                       (list (list :kind    ':definition
                                   :id      "definition-test-self-target"
                                   :target  (definition-key
                                             '(defun test-self-target () 0))
                                   :package "AUTOLITH"
                                   :source  current-source))))
                (image-commit-write-script
                 script-pathname
                 :identifier identifier
                 :title      "Selected private commit"
                 :entries    entries)
                (image-commit--write-form-atomically
                 manifest-pathname
                 (image-commit--manifest-form
                  :identifier        identifier
                  :parent-identifier nil
                  :title             "Selected private commit"
                  :source-commit     nil
                  :script-pathname   script-pathname
                  :entries           entries
                  :consumed-mutation-identifiers
                  '("definition-test-self-target")
                  :journal-position  0
                  :created-at        (get-universal-time)))
                (let ((history-commit
                        (image-history-commit
                         configuration
                         :identifier        identifier
                         :title             "Selected private commit"
                         :manifest-pathname manifest-pathname
                         :script-pathname   script-pathname)))
                  (image-commit--write-form-atomically
                   (configuration-current-image-commit-path configuration)
                   (list :current-image-commit
                         :version 2
                         :id             identifier
                         :manifest       (namestring manifest-pathname)
                         :history-commit history-commit)))
                (setf (symbol-function 'test-self-target) previous-function
                      *image-state-initialized-p* nil
                      *active-image-commit-identifier* nil
                      *active-image-history-commit* nil
                      *active-image-lineage-identifier* nil)
                (test-assert (null (image-state-load configuration))
                             "startup replays a selected commit")
                (test-assert (= (test-self-target) 10)
                             "the committed definition is replayed")
                (test-assert
                 (string= (image-commit-definition-source
                           configuration
                           (definition-key '(defun test-self-target () 0)))
                          current-source)
                 "rollback resolves the committed definition source")
                (self-install-definition
                 configuration
                 "(defun test-self-target () \"Return a discarded value.\" 12)")
                (let ((record (first (image-commit-pending-records configuration))))
                  (test-assert record
                               "an installation over a commit stages a reversible mutation")
                  (self-discard-mutation configuration
                                         (getf (rest record) :id)))
                (test-assert (= (test-self-target) 10)
                             "discard restores the committed definition")
                (self-install-definition configuration "(defun test-self-target () 12)")
                (self-install-definition configuration current-source)
                (test-assert (null (image-commit-effective-diff-records configuration))
                             "a stack of mutations that ends with the committed definition has no effect")
                (self-discard-mutation configuration nil)
                (self-discard-mutation configuration nil))
             (self-install-definition
              configuration "(defparameter *test-self-setting* :committed-setting)")
             (self-install-definition
              configuration
              "(defun test-self-target () \"Return the staged value.\" 86)")
             (let ((diff
                     (tool-execute diff-tool context (json-object))))
               (test-assert
                (and (tool-result-success-p diff)
                     (search "Return the staged value."
                             (tool-result-content diff))
                     (search ":committed-setting"
                             (tool-result-content diff)))
                "self.diff shows pending reconstructible image mutations"))
             (with-open-file (stream source-pathname
                                     :direction       ':output
                                     :if-exists       ':append
                                     :external-format ':utf-8)
               (format stream "~%;; A user-made repository change.~%"))
             (let* ((head-before
                      (string-trim
                       '(#\Space #\Tab #\Newline #\Return)
                       (test-self-git-command configuration '("rev-parse" "HEAD"))))
                    (parent-before
                      (image-commit-identifier
                       (image-commit-current configuration)))
                    (result
                      (tool-execute
                       commit-tool
                       outside-context
                       (json-object
                        "title" "Persist staged live mutations")))
                    (committed (image-commit-current configuration))
                    (script
                      (uiop:read-file-string
                       (image-commit-script-pathname committed)))
                    (head-after
                      (string-trim
                       '(#\Space #\Tab #\Newline #\Return)
                       (test-self-git-command configuration '("rev-parse" "HEAD")))))
               (test-assert (tool-result-success-p result)
                            "self.commit persists staged live mutations")
               (test-assert
                (string= (or (image-commit-parent-identifier committed) "")
                         parent-before)
                "self.commit advances the active private lineage")
               (test-assert
                (and (search "Return the staged value." script)
                     (search ":committed-setting" script))
                "self.commit writes a complete executable replay script")
               (test-assert
                (uiop:subpathp (image-commit-manifest-pathname committed)
                               (config :data-root configuration))
                "self.commit writes only beneath private Autolith data")
               (test-assert
                (uiop:subpathp
                 (configuration-current-image-commit-path configuration)
                 (config :state-root configuration))
                "self.commit selects its result beneath private Autolith state")
               (test-assert (string= head-before head-after)
                            "self.commit never changes workspace Git history")
               (test-assert
                (search "A user-made repository change."
                        (uiop:read-file-string source-pathname))
                "self.commit leaves tracked workspace changes untouched"))
             (test-assert
              (null (image-commit-pending-records configuration))
              "self.commit consumes every successful staged mutation")
             (let* ((committed  (image-commit-current configuration))
                    (identifier (image-commit-identifier committed))
                    (canonical-directory
                      (image-commit-directory committed))
                    (history-directory
                      (image-history--artifact-directory
                       configuration identifier)))
               (platform-delete-directory-tree
                *platform*
                history-directory :validate t :if-does-not-exist ':ignore)
               (platform-delete-directory-tree
                *platform*
                canonical-directory :validate t :if-does-not-exist ':ignore)
               (setf (symbol-function 'test-self-target) previous-function
                     *test-self-setting* :baseline
                     *image-state-initialized-p* nil
                     *active-image-commit-identifier* nil
                     *active-image-history-commit* nil
                     *active-image-lineage-identifier* nil)
               (test-assert (null (image-state-load configuration))
                            "private startup replay loads without failures")
               (test-assert
                (and (probe-file
                      (merge-pathnames "manifest.sexp" canonical-directory))
                     (probe-file
                      (merge-pathnames "reconstruct.lisp"
                                       canonical-directory)))
                "startup restores deleted replay artifacts from Git objects"))
             (test-assert (= (test-self-target) 86)
                          "startup replay reconstructs committed definitions")
             (test-assert (eq *test-self-setting* :committed-setting)
                          "startup replay reconstructs committed global state")
             (test-assert
              (handler-case
                  (progn
                    (tool-execute
                     commit-tool
                     context
                     (json-object "title" "Commit nothing"))
                    nil)
                (image-commit-error ()
                  t))
              "self.commit refuses an empty private commit")
             (image-commit-publish
              configuration
              :title "Retain a failing replay entry"
              :mutation-records
              '((:mutation :kind :definition :id "broken-replay"
                 :target   "AUTOLITH::*TEST-SELF-BROKEN-REPLAY*"
                 :proposed "(defparameter *test-self-broken-replay* (error \"Injected private replay failure.\"))")))
             (setf *image-state-initialized-p* nil
                   *active-image-commit-identifier* nil
                   *active-image-history-commit* nil
                   *active-image-lineage-identifier* nil)
             (let* ((failures (image-state-load configuration))
                    (application
                      (make-instance 'application
                                     :configuration configuration
                                     :conversation  conversation
                                     :provider      nil
                                     :tool-registry registry
                                     :worker        nil
                                     :agent         nil)))
               (setf (application-mutation-replay-failures application)
                     failures)
               (test-assert
                (and (= (length failures) 1)
                     (search "Injected private replay failure."
                             (rest (first failures)))
                     (equal (application-mutation-replay-failures application)
                            failures))
                "selected private replay failures remain visible at startup"))))
      (setf (symbol-function 'test-self-target) previous-function
            *test-self-setting* previous-setting
            *image-state-initialized-p* previous-state-initialized-p
            *active-image-commit-identifier* previous-commit-identifier
            *active-image-history-commit* previous-history-commit
            *active-image-lineage-identifier* previous-lineage-identifier)
      (platform-delete-directory-tree *platform* source-root
                                      :validate          t
                                      :if-does-not-exist ':ignore)))
  nil)

(-> test-image-replay--dependency-baseline (configuration) null)
(defun test-image-replay--dependency-baseline (configuration)
  "Test that replay compares an override with the exact dependency method."
  (let* ((*package*      (find-package '#:autolith))
         (name           'cl-llm-provider-api:provider-request-output-paths)
         (provider       (make-instance 'cl-llm-provider-api:responses-api-provider))
         (pathname       (merge-pathnames "dependency-request.lisp" (config :source-root configuration)))
         (wire-system    (asdf:find-system "cl-llm-provider-api/wire"))
         (component      (asdf:find-component wire-system '("src" "request")))
         (component-path (symbol-function 'asdf:component-pathname))
         (context        (make-instance 'image-replay-context :configuration configuration)))
    (labels ((method-form (path)
               "Return the method definition that declares PATH."
               `(defmethod ,name ((provider cl-llm-provider-api:responses-api-provider))
                  "Return the configured output path."
                  (declare (ignore provider))
                  '((,path))))

             (install-tracked (path)
               "Write and load the fixture method that declares PATH."
               (with-open-file (stream pathname :direction ':output :if-exists ':supersede
                                                :external-format ':utf-8)
                 (write (method-form path) :stream stream :readably t))
               (load pathname))

             (replay (entry baseline)
               "Return the dispatch result followed by the skip reasons."
               (let ((*image-replay-context* context)
                     (*image-replay-skips*   nil))
                 (self-replay-definition (getf entry :package) (getf entry :source)
                                         :home-package (getf entry :home-package)
                                         :tracked      baseline)
                 (cons (funcall name provider) (mapcar #'image-replay-skip-reason *image-replay-skips*)))))
      (let* ((override (method-form "private"))
             (restore  (self--definition-state-undo-action override nil *package*))
             (entry    (list :kind         ':definition
                             :package      (package-name *package*)
                             :home-package (package-name (symbol-package name))
                             :source       (write-to-string override :readably t))))
        (unwind-protect
             (test-call-with-function-replacements
              (list (list 'asdf:component-pathname
                          (lambda (item)
                            (if (eq item component)
                                pathname
                                (funcall component-path item)))))
              (lambda ()
                (install-tracked "before")
                (let* ((published (image-commit--complete-entry configuration entry))
                       (baseline  (getf published :tracked)))
                  (test-assert (and (stringp baseline)
                                    (self--definition-sources-equal-p
                                     baseline (write-to-string (method-form "before") :readably t)
                                     *package*))
                               "publication records the exact dependency method")
                  (test-assert (equal (replay published baseline) '((("private"))))
                               "the override runs if the dependency method matches the baseline")
                  (install-tracked "after")
                  (test-assert (equal (replay published baseline) '((("after")) :tracked-changed))
                               "the updated dependency method runs if the baseline changed")
                  (test-assert (equal (replay published nil) '((("after")) :tracked-appeared))
                               "the dependency method runs if the old entry recorded no baseline")
                  (delete-file pathname)
                  (test-assert (and (not (get-properties (image-commit--complete-entry configuration entry)
                                                        '(:tracked)))
                                    (equal (replay published baseline) '((("private")))))
                               "missing dependency source leaves the baseline unknown"))))
          (funcall restore)))))
  nil)

(-> test-image-replay-stale-definitions () null)
(defun test-image-replay-stale-definitions ()
  "Test private replay skips definitions whose tracked base moved and keeps the rest."
  (let* ((source-root
           (uiop:ensure-directory-pathname
            (merge-pathnames
             (format nil "autolith-replay-tests-~A/" (make-identifier))
             (uiop:temporary-directory))))
         (configuration                (test-configuration-for-source-root source-root))
         (source-pathname              (merge-pathnames "src/definitions.lisp" source-root))
         (package                      (find-package '#:autolith))
         (previous-function            (symbol-function 'test-self-target))
         (previous-state-initialized-p *image-state-initialized-p*)
         (previous-commit-identifier   *active-image-commit-identifier*)
         (previous-history-commit      *active-image-history-commit*)
         (previous-lineage-identifier  *active-image-lineage-identifier*)
         (previous-skips               *image-replay-skips*)
         (tracked-source
           (format nil
                   "(defun test-self-target ()~%  \"Return the tracked baseline.\"~%  0)"))
         (reformatted-tracked-source
           "(defun test-self-target ()   \"Return the tracked baseline.\"   0)")
         (moved-source
           "(defun test-self-target () \"Return the moved baseline.\" 0)")
         (override-source
           "(defun test-self-target () \"Return the private override.\" 7)")
         (fresh-source
           "(defun test-self-replay-fresh () \"Return the private addition.\" 11)")
         (override-key
           (let ((*package* package))
             (definition-key (self-read-form override-source
                                             :read-eval nil
                                             :package   package))))
         (*image-commit-replay-probe-function*
           (lambda (checked-configuration script identifier)
             (declare (ignore checked-configuration script identifier))
             nil)))
    (labels ((write-tracked (source)
               "Write SOURCE as the only tracked definition file."
               (ensure-directories-exist source-pathname)
               (with-open-file (stream source-pathname
                                       :direction         ':output
                                       :if-exists         ':supersede
                                       :if-does-not-exist ':create
                                       :external-format   ':utf-8)
                 (format stream "(in-package #:autolith)~2%~A~%" source)))

             (reset ()
               "Restore the baseline function and forget exploratory sources."
               (setf (symbol-function 'test-self-target) previous-function)
               (when (fboundp 'test-self-replay-fresh)
                 (fmakunbound 'test-self-replay-fresh))
               (let ((*package* package))
                 (dolist (source (list override-source fresh-source))
                   (remhash (definition-key
                             (self-read-form source
                                             :read-eval nil
                                             :package   package))
                            *exploratory-definitions*))))

             (replay (context source &rest arguments)
               "Replay SOURCE under CONTEXT, returning the recorded skips."
               (let ((*image-replay-context* context)
                     (*image-replay-skips*   nil)
                     (*package*              package))
                 (apply #'self-replay-definition "AUTOLITH" source arguments)
                 *image-replay-skips*))

             (context (lineage image)
               "Return a replay context for LINEAGE and IMAGE source revisions."
               (make-instance 'image-replay-context
                              :configuration         configuration
                              :lineage-source-commit lineage
                              :image-source-commit   image))

             (installed-value (source)
               "Return the live value of the function SOURCE defines, or NIL."
               (if (search "fresh" source)
                   (and (fboundp 'test-self-replay-fresh)
                        (funcall 'test-self-replay-fresh))
                   (funcall 'test-self-target)))

             (manifest-entry (commit)
               "Return COMMIT's replay entry for the override target."
               (find-if (lambda (entry)
                          (image-commit--entry-matches-p
                           entry :definition override-key))
                        (image-commit-entries commit))))
      (unwind-protect
           (progn
             (write-tracked tracked-source)
             (test-image-replay--dependency-baseline configuration)
             (dolist (case
                      (list
                       (list "a matching recorded base replays"
                             (context "a" "a") override-source
                             (list :tracked reformatted-tracked-source) 7 nil)
                       (list "a changed tracked definition is skipped"
                             (context "a" "a") override-source
                             (list :tracked moved-source) 0 ':tracked-changed)
                       (list "a removed tracked definition is skipped"
                             (context "a" "a") fresh-source
                             (list :tracked "(defun test-self-replay-fresh () 0)")
                             nil ':tracked-removed)
                       (list "a newly tracked definition is skipped"
                             (context "a" "a") override-source
                             (list :tracked nil) 0 ':tracked-appeared)
                       (list "a new name with no recorded base replays"
                             (context "a" "a") fresh-source
                             (list :tracked nil) 11 nil)
                       (list "a legacy entry replays on its lineage revision"
                             (context "a" "a") override-source nil 7 nil)
                       (list "a legacy entry is skipped on a moved revision"
                             (context "a" "b") override-source nil 0
                             ':revision-moved)
                       (list "a legacy new name replays on a moved revision"
                             (context "a" "b") fresh-source nil 11 nil)
                       (list "a legacy entry replays under an unknown image revision"
                             (context "a" nil) override-source nil 7 nil)
                       (list "a replay without context installs as before"
                             nil override-source
                             (list :tracked moved-source) 7 nil)))
               (destructuring-bind (label context source arguments expected reason)
                   case
                 (reset)
                 (let ((skips (apply #'replay context source arguments)))
                   (test-assert (eql (installed-value source) expected)
                                (format nil "~A: live definition" label))
                   (test-assert
                    (if reason
                        (and (= (length skips) 1)
                             (eq (image-replay-skip-reason (first skips)) reason)
                             (search "was skipped" (image-replay-skip-message
                                                    (first skips)))
                             (string= (image-replay-skip-key (first skips))
                                      (let ((*package* package))
                                        (definition-key
                                         (self-read-form source
                                                         :read-eval nil
                                                         :package   package)))))
                        (null skips))
                    (format nil "~A: skip record" label)))))
             (reset)
             (setf *image-state-initialized-p* nil
                   *active-image-commit-identifier* nil
                   *active-image-history-commit* nil)
             (test-assert (null (image-state-load configuration :pristine-p t))
                          "a fresh lineage starts without private state")
             (self-install-definition configuration override-source)
             (let* ((commit
                      (image-commit-publish
                       configuration
                       :title "Override the tracked baseline"
                       :mutation-records
                       (image-commit-effective-pending-records configuration)))
                    (entry  (manifest-entry commit))
                    (script (uiop:read-file-string
                             (image-commit-script-pathname commit))))
               (test-assert
                (and entry
                     (get-properties entry '(:tracked))
                     (self--definition-sources-equal-p
                      (getf entry :tracked) tracked-source package))
                "publication records the tracked source the override shadows")
               (test-assert (search ":tracked" script)
                            "the replay script carries the recorded tracked base")
               (write-tracked moved-source)
               (reset)
               (let ((failures (image-state-load configuration)))
                 (test-assert
                  (and (null failures)
                       (= (funcall 'test-self-target) 0)
                       (= (length *image-replay-skips*) 1)
                       (eq (image-replay-skip-reason (first *image-replay-skips*))
                           ':tracked-changed)
                       (string= (image-replay-skip-key (first *image-replay-skips*))
                                override-key)
                       (string= *active-image-commit-identifier*
                                (image-commit-identifier commit)))
                  "startup skips and records the override once tracked source moved")
                 (test-assert (null (image-commit-base-entries configuration))
                              "a skipped override leaves the next commit's base entries"))
               (write-tracked tracked-source)
               (reset)
               (let ((failures (image-state-load configuration)))
                 (test-assert
                  (and (null failures)
                       (= (funcall 'test-self-target) 7)
                       (null *image-replay-skips*)
                       (= (length (image-commit-base-entries configuration)) 1))
                  "startup replays the override while tracked source matches"))
               (self-install-definition configuration fresh-source)
               (let* ((reads            0)
                      (read-file-string (symbol-function 'uiop:read-file-string))
                      (counting-read
                        (list 'uiop:read-file-string
                              (lambda (pathname &rest arguments)
                                (when (string= (file-namestring pathname)
                                               "definitions.lisp")
                                  (incf reads))
                                (apply read-file-string pathname arguments))))
                      (publication-reads
                        (test-call-with-function-replacements
                         (list counting-read)
                         (lambda ()
                           (image-commit-publish
                            configuration
                            :title "Add a private definition"
                            :mutation-records
                            (image-commit-effective-pending-records configuration))
                           (shiftf reads 0)))))
                 (reset)
                 (test-call-with-function-replacements
                  (list counting-read)
                  (lambda ()
                    (image-state-load configuration)))
                 (test-assert
                  (and (= (funcall 'test-self-target) 7)
                       (= (funcall 'test-self-replay-fresh) 11)
                       (null *image-replay-skips*))
                  "startup replays every definition of a multi-definition commit")
                 (test-assert (= publication-reads 1)
                              "publication reads the tracked source once")
                 (test-assert (= reads 1)
                              "startup replay reads the tracked source once"))
               (write-tracked moved-source)
               (reset)
               (image-state-load configuration)
               (test-assert (= (length *image-replay-skips*) 1)
                            "startup skips the override once tracked source moves again")
               (let* ((registry (make-default-tool-registry))
                      (result   (tool-execute
                                 (tool-registry-find registry "self" "commit")
                                 (make-instance 'tool-context
                                                :configuration configuration
                                                :worker        nil
                                                :conversation
                                                (conversation-create configuration))
                                 (json-object "title" "Drop stale private definitions"))))
                 (test-assert (and (tool-result-success-p result)
                                   (search "dropped 1 skipped definition"
                                           (tool-result-content result)))
                              "a commit with nothing pending drops the skipped definition")
                 (test-assert (null (manifest-entry (image-commit-current configuration)))
                              "the new private commit omits the stale override"))
               (reset)
               (test-assert (and (null (image-state-load configuration))
                                 (null *image-replay-skips*)
                                 (= (funcall 'test-self-target) 0)
                                 (= (funcall 'test-self-replay-fresh) 11))
                            "the next start replays the rest without skipping anything")))
        (reset)
        (setf *image-state-initialized-p* previous-state-initialized-p
              *active-image-commit-identifier* previous-commit-identifier
              *active-image-history-commit* previous-history-commit
              *active-image-lineage-identifier* previous-lineage-identifier
              *image-replay-skips* previous-skips)
        (platform-delete-directory-tree *platform* source-root
                                        :validate          t
                                        :if-does-not-exist ':ignore))))
  nil)

(-> test-self-replay-foreign-home () null)
(defun test-self-replay-foreign-home ()
  "Test replay skips stale definitions whose names moved to a library."
  (let ((*image-replay-skips* nil)
        (original             (symbol-function
                               'provider--call-with-transport-normalization)))
    (test-assert
     (null (self-replay-definition
            "AUTOLITH"
            "(defun provider--call-with-transport-normalization (attempt-function) attempt-function)"))
     "a library-owned definition is not installed")
    (test-assert
     (eq original (symbol-function
                   'provider--call-with-transport-normalization))
     "the library definition survives the stale replay")
    (test-assert
     (let ((skip (first *image-replay-skips*)))
       (and skip
            (eq (image-replay-skip-reason skip) ':owner-moved)
            (search "provider--call-with-transport-normalization"
                    (image-replay-skip-message skip))
            (search "CL-LLM-PROVIDER-API" (image-replay-skip-message skip))))
     "the skip names the definition and its owning package"))
  (let ((*image-replay-skips* nil))
    (unwind-protect
         (progn
           (self-replay-definition
            "AUTOLITH"
            "(defun self-replay-home-test-function () :installed)")
           (test-assert
            (eq (funcall (symbol-function
                          (find-symbol "SELF-REPLAY-HOME-TEST-FUNCTION"
                                       '#:autolith)))
                ':installed)
            "definitions home in the target package still replay")
           (test-assert (null *image-replay-skips*)
                        "home definitions are not reported as skipped"))
      (let ((symbol (find-symbol "SELF-REPLAY-HOME-TEST-FUNCTION"
                                 '#:autolith)))
        (when symbol
          (fmakunbound symbol)
          (unintern symbol '#:autolith)))))
  (let ((*image-replay-skips* nil))
    (test-assert
     (null (self-replay-definition
            "AUTOLITH"
            "(defparameter #:uninterned-replay-target (error \"must not install\"))"
            :home-package nil))
     "an uninterned target is skipped even with explicit ownership metadata")
    (test-assert
     (and *image-replay-skips*
          (eq (image-replay-skip-reason (first *image-replay-skips*))
              ':uninterned-target))
     "an uninterned target reports its missing replay identity"))
  (test-assert
   (not (definition-foreign-home-p
         (list 'defmethod 'print-object nil)
         (find-package '#:autolith)))
   "methods on foreign generics stay replayable")
  nil)

(-> test-self--foreign-definition (keyword symbol keyword) list)
(defun test-self--foreign-definition (kind symbol value)
  "Build a fixture definition of KIND under foreign SYMBOL returning VALUE."
  (ecase kind
    (:function
     `(defun ,symbol () ',value))
    (:setf
     `(defun (setf ,symbol) (value object)
        (declare (ignore value object)) ',value))
    (:variable
     `(defparameter ,symbol ',value))
    (:method
     `(defmethod ,symbol ((object t)) (declare (ignore object)) ',value))))

(-> test-self-foreign-definition-lifecycle () null)
(defun test-self-foreign-definition-lifecycle ()
  "Test foreign definitions across installation, discard, replay and failure."
  (let* ((configuration                     (test-configuration))
         (root                              (test-configuration-root configuration))
         (package                           (find-package '#:sb-ext))
         (*image-state-initialized-p*       nil)
         (*active-image-commit-identifier*  nil)
         (*active-image-history-commit*     nil)
         (*active-image-lineage-identifier* nil)
         (*exploratory-definitions*         (make-hash-table :test #'equal))
         (*exploratory-undo-actions*        (make-hash-table :test #'equal))
         (*image-replay-skips*              nil))
    (unwind-protect
         (progn
           (image-state-load configuration)
           (dolist (kind '(:function :setf :variable :method))
             (let* ((symbol
                      (call-with-package-unlocked
                       package
                       (lambda ()
                         (intern (format nil "AUTOLITH-FOREIGN-~A" (make-identifier))
                                 package))))
                    (baseline    (test-self--foreign-definition kind symbol ':original))
                    (replacement (test-self--foreign-definition kind symbol ':replacement))
                    (source      (write-to-string replacement :readably t))
                    (script      (merge-pathnames "foreign-replay.lisp" root)))
               (flet ((observe ()
                        (ecase kind
                          (:function
                           (funcall symbol))
                          (:setf
                           (funcall (fdefinition (list 'setf symbol)) nil nil))
                          (:variable
                           (symbol-value symbol))
                          (:method
                           (funcall symbol nil)))))
                 (unwind-protect
                      (progn
                        (call-with-package-unlocked package (lambda () (eval baseline)))
                        (self-install-definition configuration source)
                        (test-assert (eq (observe) ':replacement)
                                     "a foreign target is replaced from the Autolith reader package")
                        (test-assert (sb-ext:package-locked-p package)
                                     "installation restores the foreign package lock")
                        (let* ((record (first (image-commit-effective-pending-records configuration)))
                               (entry  (image-commit--record->entry record)))
                          (test-assert (equal (getf entry :home-package) "SB-EXT")
                                       "replay entries retain the mutation's actual owner")
                          (image-commit-write-script script :identifier "foreign-replay"
                                                     :title             "Replay foreign definition"
                                                     :entries           (list entry)))
                        (self-discard-mutation configuration nil)
                        (test-assert (eq (observe) ':original)
                                     "discard restores a locked foreign target")
                        (load script)
                        (test-assert (eq (observe) ':replacement)
                                     "the rendered script reinstalls the intentional foreign definition")
                        (test-assert (null *image-replay-skips*)
                                     "intentional foreign replacements are not skipped")
                        (test-assert (sb-ext:package-locked-p package)
                                     "discard and replay restore the foreign package lock")
                        (unless (eq kind ':method)
                          (let ((*image-replay-skips* nil))
                            (self-replay-definition
                             "AUTOLITH"
                             (write-to-string (test-self--foreign-definition kind symbol ':wrong))
                             :home-package "AUTOLITH")
                            (test-assert (and *image-replay-skips*
                                              (eq (observe) ':replacement))
                                         "recorded ownership changes skip stale replacements")))
                        (when (eq kind ':variable)
                          (test-assert
                           (handler-case
                               (progn
                                 (self-install-definition
                                  configuration
                                  (format nil "(defparameter ~S (error ~S))"
                                          symbol "expected foreign installation failure"))
                                 nil)
                             (error () t))
                           "failed foreign installation propagates its condition")
                          (test-assert (and (eq (observe) ':replacement)
                                            (sb-ext:package-locked-p package))
                                       "failed installation restores value and lock")))
                   (call-with-package-unlocked
                    package
                    (lambda ()
                      (when (fboundp symbol)
                        (fmakunbound symbol))
                      (when (fboundp (list 'setf symbol))
                        (fmakunbound (list 'setf symbol)))
                      (when (boundp symbol)
                        (makunbound symbol))
                      (unintern symbol package))))))))
      (platform-delete-directory-tree *platform* root
                                      :validate          t
                                      :if-does-not-exist ':ignore)))
  nil)

(-> test-self-source-optional-components () null)
(defun test-self-source-optional-components ()
  "Test that source lookup respects optional systems after moving the source root."
  (with-test-configuration (configuration root)
    (declare (ignore configuration))
    (let* ((original-root        (merge-pathnames "original/" root))
           (moved-root           (merge-pathnames "moved/" root))
           (source-configuration (test-configuration-for-source-root moved-root))
           (identifier           (make-identifier))
           (loaded-name          (format nil "autolith/source-reader-~A-loaded" identifier))
           (unloaded-name        (format nil "autolith/source-reader-~A-unloaded" identifier))
           (unowned-pathname     (merge-pathnames "src/unowned.lisp" moved-root))
           (source               "(defun test-source-reader-shared () :shared)")
           (unreadable           "(defun test-source-reader-unavailable () autolith-absent-optional-reader:value)"))
      (unwind-protect
           (progn
             (test-assert (null (find-package "AUTOLITH-ABSENT-OPTIONAL-READER"))
                          "optional reader fixture has no dependency package")
             (dolist (directory (list original-root moved-root))
               (dolist (entry (list (cons "src/shared.lisp" source)
                                   (cons "src/foreign.lisp" unreadable)
                                   (cons "src/gated.lisp" unreadable)))
                 (let ((pathname (merge-pathnames (first entry) directory)))
                   (ensure-directories-exist pathname)
                   (with-open-file (stream pathname :direction ':output :if-exists ':supersede)
                     (format stream "(in-package #:autolith)~%~A~%" (rest entry))))))
             (eval `(asdf:defsystem ,loaded-name
                      :pathname   ,original-root
                      :components ((:file "src/shared")
                                   (:file       "src/gated"
                                    :if-feature :autolith-absent-source-reader-feature))))
             (eval `(asdf:defsystem ,unloaded-name
                      :pathname   ,original-root
                      :components ((:file "src/shared") (:file "src/foreign"))))
             (test-assert
              (null (self-tracked-definitions source-configuration
                                             'test-source-reader-shared))
              "an unloaded optional system contributes no source definitions")
             (asdf:load-system loaded-name)
             (let ((definitions (self-tracked-definitions source-configuration
                                                          'test-source-reader-shared)))
               (test-assert
                (and (= 1 (length definitions))
                     (string= source (tracked-definition-source (first definitions)))
                     (string= "src/shared.lisp"
                              (tracked-definition-relative-pathname (first definitions))))
                "loaded optional source is exact even when an unloaded system shares it"))
             (test-assert
              (null (self-tracked-definitions source-configuration
                                             'test-source-reader-unavailable))
              "unloaded dependency and feature-gated source are not read")
             (with-open-file (stream unowned-pathname :direction ':output)
               (write-string unreadable stream))
             (test-assert
              (handler-case
                  (progn
                    (self-tracked-definitions source-configuration
                                              'test-source-reader-shared)
                    nil)
                (reader-error () t))
              "a malformed non-optional tracked file still fails source lookup"))
        (asdf:clear-system loaded-name)
        (asdf:clear-system unloaded-name)
        (when (fboundp 'test-source-reader-shared)
          (fmakunbound 'test-source-reader-shared)))))
  nil)

(-> test-lisp-source-undefined-name () null)
(defun test-lisp-source-undefined-name ()
  "Name the requested symbol when lisp.source finds nothing in the active image."
  (test-self-source-optional-components)
  (with-test-configuration (configuration)
    (let* ((conversation
             (conversation-create configuration
                                  :identifier "lisp-source-undefined"))
           (context
             (make-instance 'tool-context
                            :configuration configuration
                            :worker        nil
                            :conversation  conversation))
           (registry (make-default-tool-registry))
           (message
             (handler-case
                 (progn
                   (tool-execute
                    (tool-registry-find registry "lisp" "source")
                    context
                    (json-object "name" "NO-SUCH-DEFINITION-FOR-LISP-SOURCE-TEST"
                                 "target" "self"))
                   nil)
               (tool-error (condition)
                 (autolith-error-message condition))))
           (near-miss
             (handler-case
                 (progn
                   (tool-execute
                    (tool-registry-find registry "lisp" "source")
                    context
                    (json-object "name" "self-symbol-suggestion-texts"
                                 "target" "self"
                                 "package" "autolith"))
                   nil)
               (tool-error (condition)
                 (autolith-error-message condition)))))
      (test-assert (and message
                        (search "NO-SUCH-DEFINITION-FOR-LISP-SOURCE-TEST" message))
                   "an undefined name fails with the requested symbol in the message")
      (test-assert (and message (search "lisp.apropos" message))
                   "the failure points at name search as the next step")
      (test-assert (and near-miss
                        (search "Closest defined names:" near-miss)
                        (search "self-symbol-suggestion-text" near-miss))
                   "a near miss proposes the closest defined names and accepts a lowercase package")))
  nil)

(-> test-lisp-apropos () null)
(defun test-lisp-apropos ()
  "Find active-image names and their tracked source through lisp.apropos."
  (with-test-configuration (configuration)
    (let* ((conversation
             (conversation-create configuration :identifier "lisp-apropos"))
           (context
             (make-instance 'tool-context
                            :configuration configuration
                            :worker        nil
                            :conversation  conversation))
           (tool (tool-registry-find (make-default-tool-registry)
                                     "lisp" "apropos")))
      (let ((content
              (tool-result-content
               (tool-execute tool context
                             (json-object "query" "apropos render")))))
        (test-assert (search "lisp-apropos-render  function  src/self/apropos.lisp"
                             content)
                     "a matching function lists its kind and tracked source file"))
      (let ((content
              (tool-result-content
               (tool-execute tool context
                             (json-object "query" "apropos" "kind" "variable")))))
        (test-assert (and (search "*lisp-apropos-default-limit*  variable" content)
                          (not (search "lisp-apropos-render" content)))
                     "a kind filter keeps only names carrying that definition kind"))
      (let ((content
              (tool-result-content
               (tool-execute tool context
                             (json-object "query" "apropos" "limit" 1)))))
        (test-assert (search "(showing the first 1)" content)
                     "a limit below the match count is reported"))
      (test-assert (search "No defined name in AUTOLITH matches"
                           (tool-result-content
                            (tool-execute tool context
                                          (json-object "query" "zqxj-no-such-fragment"))))
                   "a query without matches says so and suggests alternatives")
      (test-assert (handler-case
                       (progn
                         (tool-execute tool context
                                       (json-object "query" "apropos" "kind" "widget"))
                         nil)
                     (tool-error (condition)
                       (search "Unknown definition kind" (autolith-error-message condition))))
                   "an unknown kind filter is rejected with the accepted kinds")))
  nil)

(-> test-lisp-describe-designators () null)
(defun test-lisp-describe-designators ()
  "Accept quoted designators and reject undefined names with near misses in lisp.describe."
  (with-test-configuration (configuration)
    (let* ((conversation
             (conversation-create configuration :identifier "lisp-describe-names"))
           (context
             (make-instance 'tool-context
                            :configuration configuration
                            :worker        nil
                            :conversation  conversation))
           (tool (tool-registry-find (make-default-tool-registry) "lisp" "describe")))
      (dolist (designator '("'self-resolve-symbol"
                            "#'self-resolve-symbol"
                            " 'autolith::self-resolve-symbol"))
        (test-assert (search "Function binding: yes"
                             (tool-result-content
                              (tool-execute tool context
                                            (json-object "designator" designator
                                                         "target" "self"))))
                     "a quoted or function-quoted designator describes the symbol itself"))
      (let ((message
              (handler-case
                  (progn
                    (tool-execute tool context
                                  (json-object "designator" "self-resolve-symbols"
                                               "target" "self"))
                    nil)
                (tool-error (condition)
                  (autolith-error-message condition)))))
        (test-assert (and message
                          (search "SELF-RESOLVE-SYMBOLS" message)
                          (search "self-resolve-symbol" message))
                     "an undefined name fails and names the closest defined symbols"))))
  nil)

(-> test-image-commit-skipped-entry-key () null)
(defun test-image-commit-skipped-entry-key ()
  "Test a journal target spelled with its package still matches the replay skip key."
  (let* ((package    (find-package '#:autolith))
         (source     "(defun test-self-target () 7)")
         (definition (self-read-form source :read-eval nil :package package))
         (*image-replay-skips*
           (list (make-instance 'image-replay-skip
                                :definition         definition
                                :key                (let ((*package* package))
                                                      (definition-key definition))
                                :source             source
                                :tracked            nil
                                :tracked-recorded-p nil
                                :reason             ':revision-moved
                                :message            "skipped"))))
    (dolist (case (list (list "(defun autolith::test-self-target)" source t)
                        (list "(defun test-self-target)" source t)
                        (list "(defun autolith::test-self-replay-fresh)"
                              "(defun test-self-replay-fresh () 11)" nil)))
      (destructuring-bind (target entry-source expected) case
        (test-assert (eq expected
                         (image-commit--entry-skipped-p
                          (list :kind :definition :target target
                                :package "AUTOLITH" :source entry-source)))
                     (format nil "~A with source ~S ~:[is not~;is~] skipped"
                             target entry-source expected)))))
  nil)
