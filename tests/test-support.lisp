(in-package #:autolith)

;;;; -- Shared Test Support --

(defparameter *tests-running-p* nil
  "Whether TEST-ASSERT should record its result in the current FiveAM test.")

(defparameter *test-conversation-tiny-png*
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR4nGP4z8DwHwAFAAH/iZk9HQAAAABJRU5ErkJggg=="
  "A one-pixel PNG used to exercise durable image input.")

(-> test-tiny-png-part-p (json-object) boolean)
(defun test-tiny-png-part-p (part)
  "Return true if PART contains the original PNG fixture byte for byte."
  (equal (json-get part "image_url")
         (concatenate 'string "data:image/png;base64," *test-conversation-tiny-png*)))

(-> application-transcript--notice (list) list)
(defun application-transcript--notice (spans)
  "Build a plain notice fixture with ranges and actions from SPANS."
  (let ((offset 0) (ranges nil) (links nil))
    (dolist (span (application-spans-encode spans))
      (let* ((style  (getf span :style))
             (kind   (or (second (assoc style *application-notice-kinds*)) style))
             (end    (+ offset (length (getf span :text))))
             (action (getf span :action)))
        (unless (eq style ':plain)
          (push (list :start offset :end end :kind kind) ranges))
        (when action
          (push (list :start offset :end end
                      (ecase (first action)
                        (:insert
                         ':insert-text)
                        (:copy
                         ':copy-text)
                        (:open-url
                         ':url))
                      (second action)) links))
        (setf offset end)))
    (list :format ':plain :text (terminal--spans-text spans) :level ':info
          :ranges (nreverse ranges) :links (nreverse links))))

(-> test-fake-sbcl-version (&optional string) string)
(defun test-fake-sbcl-version (&optional (version (lisp-implementation-version)))
  "Return shell code for a fake SBCL. The code prints VERSION if the argument is --version."
  (format nil "if [ \"${1-}\" = --version ]; then echo 'SBCL ~A'; exit 0; fi~%" version))

(-> test-assert (t string) null)
(defun test-assert (value description)
  "Record a FiveAM assertion, or signal directly outside a registered test."
  (if *tests-running-p*
      (fiveam:is-true value "~A" description)
      (unless value
        (error "Test failed: ~A" description)))
  nil)

(-> test-define-rule
    (configuration &key (:id string) (:premises sequence) (:guards sequence)
                         (:bindings sequence) (:conclusion t) (:description (option string))
                         (:scope fact-scope) (:source-conversation (option string)))
    (values string integer boolean))
(defun test-define-rule (configuration &key id premises guards bindings conclusion description
                                            (scope ':workspace) source-conversation)
  "Install a rule fixture. Return its ID, version and whether a version was added."
  (let ((workspace (knowledge--owner configuration scope))
        (viewer    (knowledge--workspace configuration)))
    (values-list
     (knowledge-transact
      configuration
      (lambda (base)
        (knowledge--plan-rule-definition
         base (list :id id :premises premises :guards guards :bindings bindings
                    :conclusion conclusion :description description)
         :scope scope :workspace workspace :viewer viewer :source-conversation source-conversation))))))

(-> test-entry-text ((or string list)) string)
(defun test-entry-text (entry)
  "Return the plain text of a presented transcript ENTRY."
  (if (stringp entry) entry (terminal--spans-text entry)))

(-> test-client-notices (t) list)
(defun test-client-notices (application)
  "Return the text of the notices in the client history of APPLICATION."
  (let ((history (getf (application-client-history-snapshot application) :history)))
    (loop for record in (getf history :records)
          for text = (application-client-data-text (getf record :data))
          when (and (eq (getf record :kind) ':notice) text) collect text)))

(-> test-document-spans (list) list)
(defun test-document-spans (document)
  "Return the inline spans in the blocks of DOCUMENT in order."
  (let ((spans nil))
    (labels ((walk (value)
               "Collect the spans in VALUE."
               (cond
                 ((and (consp value) (eq (first value) ':kind))
                  (push value spans))
                 ((consp value)
                  (mapc #'walk value)))))
      (walk (getf document :blocks)))
    (nreverse spans)))

(-> test-document-span-p (list keyword string) boolean)
(defun test-document-span-p (document kind text)
  "Return true if DOCUMENT contains a span of KIND whose text contains TEXT."
  (and (find-if (lambda (span)
                  (and (eq (getf span :kind) kind) (search text (getf span :text))))
                (test-document-spans document))
       t))

(-> side-status-tests--records (conversation) list)
(defun side-status-tests--records (conversation)
  "Return the display records from the fixture's durable history."
  (let ((records nil))
    (conversation-map-records-reverse
     conversation
     (lambda (record)
       (when (eq (first record) ':side-status)
         (push record records))))
    records))

(-> test-terminal-row-text (list) string)
(defun test-terminal-row-text (row)
  "Return ROW's concatenated terminal span and widget label text."
  (apply #'concatenate 'string
         (mapcar (lambda (item)
                   (if (termdown:widget-p item)
                       (termdown:widget-label item)
                       (terminal-span-text item)))
                 row)))

(-> test-call-with-function-replacements (list function) t)
(defun test-call-with-function-replacements (replacements function)
  "Call FUNCTION while REPLACEMENTS temporarily replace global functions."
  (surgeon:call-with-function-replacements replacements function))

(-> test-vertex-gemini-provider (configuration) vertex-gemini-provider)
(defun test-vertex-gemini-provider (configuration)
  "Create a Vertex provider for GenerateContent tests that do not send requests."
  (vertex-gemini-provider-create
   (configuration-copy configuration :model          "gemini-3.5-flash"
                                     :model-provider "vertex-gemini"
                                     :vertex-project "test-project")))

(-> test-request-history (model-provider json-object) list)
(defun test-request-history (provider request)
  "Return PROVIDER's declared wire history as serialized items."
  (map 'list #'json-encode (provider-request-history provider request)))

(-> test-compaction-request (model-provider conversation &key (:forced-p boolean)) json-object)
(defun test-compaction-request (provider conversation &key (forced-p t))
  "Return the request PROVIDER makes to compact CONVERSATION, checked against an ordinary one.

FORCED-P checks whether the tool's wire name appears again in the forced
choice. The request repeats the ordinary instructions, tool declarations,
parallel call setting and history, which lets the provider read them from its
cache. A service renders the parallel call setting into the tool section."
  (let* ((tools      (concatenate
                      'vector
                      (json-array
                       (json-object "type" "namespace" "name" "fs" "description" "Files."
                                    "tools" (json-array
                                             (json-object
                                              "name" "read" "description" "Read a file."
                                              "parameters" (tool-object-schema (json-object)
                                                                               nil)))))
                      (continuation-tool-namespaces)))
         (ordinary   (provider-request-object provider conversation tools))
         (compaction (let ((*provider-tool-choice* *continuation-submit-tool*))
                       (provider-request-object provider conversation tools :compaction-p t)))
         (name       (json-encode (second *continuation-submit-tool*)))
         (encoded    (json-encode compaction)))
    (test-assert (= (if forced-p 2 1)
                    (loop for start = (search name encoded)
                            then (search name encoded :start2 (1+ start))
                          while start
                          count t))
                 "a compaction request declares the submit tool and uses the expected tool choice")
    (test-assert (every (lambda (field)
                          (string= (json-encode (gethash field ordinary))
                                   (json-encode (gethash field compaction))))
                        '("instructions" "system" "systemInstruction" "tools"
                          "parallel_tool_calls"))
                 "a compaction request repeats the ordinary instructions, tool declarations and parallel call setting")
    (let ((shared (1- (length (test-request-history provider compaction)))))
      (test-assert (equal (subseq (test-request-history provider ordinary) 0 shared)
                          (subseq (test-request-history provider compaction) 0 shared))
                   "a compaction request repeats the ordinary history before its own instructions"))
    compaction))

(-> test-conversation-with-native-window
    (configuration conversation list &key (:family keyword) (:continuation list)) conversation)
(defun test-conversation-with-native-window
    (configuration conversation window &key family continuation)
  "Store native WINDOW in CONVERSATION as an earlier version did and return it reloaded.

No request produces a native window any more. A test of a conversation that
still holds one writes the stored record and reads the conversation back."
  (conversation-append-record
   conversation (list :native-compaction :family family
                      :through-seq       (1- (conversation-next-sequence conversation))
                      :wire-json         (json-encode (coerce window 'vector))
                      :summary           (continuation-render continuation)
                      :continuation      continuation))
  (conversation-load-by-id configuration (conversation-identifier conversation)))

(-> test-object-contains-string-p (t string) boolean)
(defun test-object-contains-string-p (root needle)
  "Return true when an ordinary object reachable from ROOT contains NEEDLE."
  (let ((seen (make-hash-table :test #'eq)))
    (labels ((visit (value)
               "Search VALUE without invoking application accessors."
               (cond
                 ((stringp value)
                  (not (null (search needle value))))
                 ((or (null value)
                      (numberp value)
                      (characterp value)
                      (symbolp value)
                      (pathnamep value)
                      (functionp value))
                  nil)
                 ((gethash value seen)
                  nil)
                 ((consp value)
                  (setf (gethash value seen) t)
                  (or (visit (first value))
                      (visit (rest value))))
                 ((hash-table-p value)
                  (setf (gethash value seen) t)
                  (loop for key being the hash-keys of value
                          using (hash-value child)
                        thereis
                        (or (visit key) (visit child))))
                 ((vectorp value)
                  (setf (gethash value seen) t)
                  (loop for child across value
                        thereis (visit child)))
                 ((or (typep value 'condition)
                      (typep value 'standard-object))
                  (setf (gethash value seen) t)
                  (handler-case
                      (loop for slot in (class-slots (class-of value))
                            for name = (slot-definition-name slot)
                            thereis
                            (and
                             (slot-boundp value name)
                             (visit (slot-value value name))))
                    (error ()
                      nil)))
                 (t
                  nil))))
      (and (visit root) t))))

(defvar *test-temporary-root* nil
  "The process-global fixture parent owned by the current test run.
Use SYMBOL-GLOBAL-VALUE so configuration fixtures in child threads share it.")

(-> test-temporary-base () pathname)
(defun test-temporary-base ()
  "Return the fixture base, short enough for Darwin's Unix socket paths."
  #+darwin #P"/private/tmp/"
  #-darwin (uiop:temporary-directory))

(-> test-make-temporary-root (&optional (or null pathname)) pathname)
(defun test-make-temporary-root (&optional parent)
  "Atomically create a short, private test directory below PARENT or the fixture base."
  (uiop:ensure-directory-pathname
   (platform-truename *platform*
                      (platform-make-temporary-directory
                       *platform*
                       (or parent (test-temporary-base))
                       #+darwin "a-"
                       #-darwin "autolith-tests-"))))

(-> test-call-with-temporary-root (function &key (:temporary-root (or null pathname))) t)
(defun test-call-with-temporary-root (function &key temporary-root)
  "Call FUNCTION with an owned fixture root and delete it on every exit.
TEMPORARY-ROOT transfers ownership of an existing directory to this scope.
Otherwise create a fresh root, nested below any enclosing run. Restore the
process-global fixture parent on exit; parallel runs need separate processes."
  (let* ((previous (sb-ext:symbol-global-value '*test-temporary-root*))
         (root     (or temporary-root (test-make-temporary-root previous))))
    (unwind-protect
         (progn
           (setf (sb-ext:symbol-global-value '*test-temporary-root*) root)
           (funcall function root))
      (setf (sb-ext:symbol-global-value '*test-temporary-root*) previous)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore))))

(-> make-configuration (&rest t) configuration)
(defun make-configuration (&rest overrides &key (provider-validation-p t) &allow-other-keys)
  "Return a test configuration with OVERRIDES applied to setting defaults.

Ignore the environment and preferences file. Apply overrides in setting
order, with the model before its reasoning effort. PROVIDER-VALIDATION-P NIL
defers model checks until the provider registry is available."
  (setinka:make-configuration
   :overrides             (configuration--overrides overrides '(:provider-validation-p))
   :validation-deferred-p (not provider-validation-p)))

(-> test-configuration (&key (:site-config-root (option pathname))
                           (:telemetry-defaults-p boolean)) configuration)
(defun test-configuration (&key site-config-root telemetry-defaults-p)
  "Return an isolated configuration, disabling telemetry unless testing its defaults."
  (let* ((parent      (sb-ext:symbol-global-value '*test-temporary-root*))
         (root        (test-make-temporary-root parent))
         (source-root (asdf:system-source-directory :autolith)))
    (apply
     #'make-configuration
     :source-root              source-root
     :working-directory        source-root
     :config-root              (merge-pathnames "config/" root)
     :site-config-root         site-config-root
     :model                    "gpt-6.1-sol"
     :onboarding-p             nil
     :data-root                (merge-pathnames "data/" root)
     :state-root               (merge-pathnames "state/" root)
     :cache-root               (merge-pathnames "cache/" root)
     :codex-auth-path          (merge-pathnames "missing-auth.json" root)
     :grok-bootstrap-auth-path (merge-pathnames "missing-grok-auth.json" root)
     (append (unless telemetry-defaults-p (list :telemetry-enabled-p nil))
             (let ((active-core (uiop:getenv "AUTOLITH_TEST_ACTIVE_CORE")))
               (when (non-empty-string-p active-core)
                 (list :active-image-core (uiop:parse-native-namestring active-core))))))))

(-> test-active-core-environment () list)
(defun test-active-core-environment ()
  "Return environment entries giving a launched Autolith this run's active core.

Launcher cases that are not about core selection boot the core the check runner
built instead of loading the system; outside the runner this is empty."
  (let ((active-core (uiop:getenv "AUTOLITH_TEST_ACTIVE_CORE")))
    (when (non-empty-string-p active-core)
      (list (format nil "AUTOLITH_ACTIVE_CORE=~A" active-core)))))

(-> test-configuration-root (configuration) pathname)
(defun test-configuration-root (configuration)
  "Return the common temporary root containing CONFIGURATION's data directory."
  (uiop:pathname-parent-directory-pathname
   (config :data-root configuration)))


;;;; -- Reusable Test Fixtures --

(-> test-call-with-configuration (function) t)
(defun test-call-with-configuration (function)
  "Call FUNCTION with a fresh configuration and its canonical temporary root.
Delete that root on every exit and return all values produced by FUNCTION."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration)))
    (unwind-protect
         (funcall function configuration root)
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore))))

(defmacro with-test-configuration ((configuration &optional root) &body body)
  "Bind CONFIGURATION and optional ROOT around BODY with automatic cleanup.
ROOT is a canonical temporary directory. BODY's bindings and setup run inside
the cleanup boundary, and all of BODY's values are returned."
  (let ((root-name (or root (gensym "ROOT"))))
    `(test-call-with-configuration
      (lambda (,configuration ,root-name)
        ,@(unless root `((declare (ignore ,root-name))))
        ,@body))))

(-> test-world-server (configuration) world-server)
(defun test-world-server (configuration)
  "Build a world server with a catalogue and no listener."
  (let ((server (make-instance 'world-server :configuration configuration)))
    (setf (world-server-catalogue server) (world-catalogue-create configuration))
    server))

(-> test-call-with-environment (list function) t)
(defun test-call-with-environment (bindings function)
  "Call FUNCTION with process environment BINDINGS, restoring them on every exit.
Each binding is (NAME VALUE); NIL removes NAME and a string sets it, including
an empty string. Nested calls restore their enclosing values. Environment
changes are process-global, so concurrent tests require separate processes."
  (let ((originals
          (mapcar (lambda (binding)
                    (destructuring-bind (name value) binding
                      (check-type name string)
                      (check-type value (or null string))
                      (list name (uiop:getenv name))))
                  bindings)))
    (labels ((install (bindings)
               "Install BINDINGS in this process's environment."
               (dolist (binding bindings)
                 (destructuring-bind (name value) binding
                   (test-set-environment-value name value)))))
      (unwind-protect
           (progn
             (install bindings)
             (funcall function))
        (install originals)))))

(defmacro with-test-environment (bindings &body body)
  "Evaluate each (NAME VALUE) in BINDINGS once, then run BODY in that environment.
NIL removes a variable. Restore prior values, including absence, on every exit
and return all of BODY's values. Use process isolation for parallel execution."
  `(test-call-with-environment
    (list ,@(mapcar (lambda (binding) `(list ,@binding)) bindings))
    (lambda () ,@body)))

(defmacro with-terminal-ui ((variable ui-form) &body body)
  "Bind VARIABLE to the value of UI-FORM, start this terminal interface and evaluate BODY.
The terminal interface is stopped on every exit. Returns the values of BODY."
  `(let ((,variable ,ui-form))
     (unwind-protect
          (progn
            (terminal-ui-start ,variable)
            (locally
                ,@body))
       (terminal-ui-stop ,variable))))

(-> test-configuration-for-source-root (pathname) configuration)
(defun test-configuration-for-source-root (source-root)
  "Return an isolated configuration whose tracked source is SOURCE-ROOT."
  (let ((state-root (merge-pathnames ".autolith-test-state/" source-root)))
    (make-configuration
     :source-root       source-root
     :working-directory source-root
     :config-root       (merge-pathnames "config/" state-root)
     :data-root         (merge-pathnames "data/" state-root)
     :state-root        (merge-pathnames "state/" state-root)
     :cache-root        (merge-pathnames "cache/" state-root)
     :codex-auth-path   (merge-pathnames "missing-auth.json" state-root)
     :grok-bootstrap-auth-path
     (merge-pathnames "missing-grok-auth.json" state-root))))

(-> test-run-program-with-environment (list list) (values integer string))
(defun test-run-program-with-environment (command environment)
  "Run COMMAND with ENVIRONMENT entries replacing this process's variables.

ENVIRONMENT holds NAME=VALUE strings. Return the exit status and the combined
output."
  (flet ((variable-name (entry)
           "Return the variable ENTRY assigns."
           (subseq entry 0 (position #\= entry))))
    (let* ((names     (mapcar #'variable-name environment))
           (inherited (remove-if (lambda (entry)
                                   (member (variable-name entry) names
                                           :test #'string=))
                                 (sb-ext:posix-environ)))
           (output    (make-string-output-stream))
           (process   (sb-ext:run-program (first command) (rest command)
                                          :search      t
                                          :environment (append environment inherited)
                                          :input       nil
                                          :output      output
                                          :error       ':output
                                          :wait        t)))
      (values (sb-ext:process-exit-code process)
              (get-output-stream-string output)))))


;;;; -- Host Fixtures --

(defgeneric test-fixture-permission-denials-p (platform)
  (:documentation "Return true if PLATFORM denies this process access to a file without permission bits."))

(-> test-withheld (keyword string) null)
(defun test-withheld (facility description)
  "Record the checks described by DESCRIPTION as skipped, because this host has no FACILITY."
  (when *tests-running-p*
    (fiveam:skip "~A: this host has no ~(~A~)" description facility))
  nil)

(defmacro with-permission-denials ((description) &body body)
  "Run BODY if this host denies access to files without permission bits. Otherwise record DESCRIPTION as skipped."
  `(if (test-fixture-permission-denials-p *platform*)
       (progn ,@body)
       (test-withheld ':permission-denials ,description)))

(defgeneric test-fixture-make-symbolic-link (platform target link)
  (:documentation
   "Create symbolic LINK pointing at TARGET, both native namestrings."))

(defgeneric test-fixture-remove-link (platform link)
  (:documentation
   "Remove symbolic LINK, a native namestring, leaving its target alone."))

(defgeneric test-fixture-make-fifo (platform pathname)
  (:documentation
   "Create a FIFO at PATHNAME that only the current user may open."))

(defgeneric test-fixture-device-node (platform)
  (:documentation
   "Return the pathname of a character device such as /dev/null."))

(defgeneric test-fixture-permissions-p (platform pathname permissions)
  (:documentation
   "Return true when PATHNAME carries PERMISSIONS, a TEST-FILE-PERMISSIONS.

:PRIVATE-FILE and :PRIVATE-DIRECTORY mean POSIX modes #o600 and #o700.
:READ-ONLY means mode #o444."))

(defgeneric test-fixture-file-mode (platform pathname)
  (:documentation "Return PATHNAME's POSIX permission bits."))

(defgeneric test-fixture-set-file-mode (platform pathname mode)
  (:documentation "Set PATHNAME's POSIX permission bits to MODE."))

(defgeneric test-fixture-supervised-request-cancellation (platform delay)
  (:documentation "Exercise a readerless full pipe with DELAY seconds of I/O scheduling."))

(defgeneric test-fixture-call-with-descriptor-input (platform content function)
  (:documentation
   "Call FUNCTION with a descriptor-backed character input stream holding CONTENT."))

(defgeneric test-fixture-run-forked (platform function)
  (:documentation
   "Run FUNCTION in a forked child and return the child's exit status.

FUNCTION returns the status to exit with; a child whose FUNCTION signals exits
with status 1. Return NIL when the child did not exit normally."))

(defgeneric test-fixture-call-with-forked-holder (platform holder-function
                                                  function)
  (:documentation
   "Call FUNCTION while a forked child that ran HOLDER-FUNCTION stays alive.

FUNCTION receives true when the child reported that HOLDER-FUNCTION completed.
The child then exits without unwinding, so FUNCTION's caller observes kernel
cleanup after a dead holder. Return whether the child was reaped and whether
it exited cleanly."))

(defgeneric test-fixture-call-with-pseudo-terminal (platform function)
  (:documentation
   "Call FUNCTION with the descriptor of a pseudo-terminal that echoes its input.

The terminal's original mode is restored on every exit."))

(defgeneric test-fixture-terminal-input-mode (platform descriptor)
  (:documentation
   "Return DESCRIPTOR's terminal input mode as a comparable integer."))

(defgeneric test-fixture-terminal-echo-p (platform descriptor)
  (:documentation "Return true when DESCRIPTOR's terminal echoes its input."))

(-> test-context-registration (string) (option list))
(defun test-context-registration (identifier)
  "Return the context contributor registration named IDENTIFIER, or NIL."
  (find identifier (context-contributor-registrations)
        :test #'string=
        :key  (lambda (registration)
                (getf registration :identifier))))


;;;; -- Resource Fixtures --

(-> test-resource-field (string string) string)
(defun test-resource-field (content label)
  "Return the single-line value following LABEL in resource CONTENT."
  (let* ((start       (search label content))
         (value-start (and start (+ start (length label))))
         (end         (and value-start
                           (or (position #\Newline content :start value-start)
                               (length content)))))
    (unless (and value-start end)
      (error "Missing agenda resource field ~S in ~S." label content))
    (subseq content value-start end)))

(-> test-resource-call
    (tool-registry tool-context &key (:namespace string) (:name string) (:arguments list))
    tool-result)
(defun test-resource-call
    (registry context &key namespace name arguments)
  "Execute NAMESPACE.NAME with the ARGUMENTS plist through REGISTRY and CONTEXT."
  (tool-registry-execute-call
   registry
   (json-object "namespace" namespace
                "name" name
                "arguments" (json-encode (apply #'json-object arguments)))
   context))

(-> test-write-text (pathname string &key (:external-format t)) pathname)
(defun test-write-text (pathname text &key (external-format ':utf-8))
  "Create PATHNAME's parents, replace it with TEXT, and return PATHNAME."
  (ensure-directories-exist pathname)
  (write-string-into-file text pathname
                                    :if-exists       ':supersede
                                    :external-format external-format)
  pathname)

(-> test-substring-count (string string) (integer 0))
(defun test-substring-count (needle haystack)
  "Return the number of non-overlapping NEEDLE occurrences in HAYSTACK."
  (loop with start = 0
        for position = (search needle haystack :start2 start)
        while position
        count t
        do (setf start (+ position (length needle)))))

(-> test-caught-error (t function &key (:ignore-unexpected-p boolean)) (option error))
(defun test-caught-error (type function &key ignore-unexpected-p)
  "Return the matching error from FUNCTION, otherwise propagate unexpected errors."
  (block nil
    (handler-bind ((error (lambda (condition)
                            (cond
                              ((typep condition type)
                               (return condition))
                              (ignore-unexpected-p
                               (return nil))))))
      (funcall function))
    nil))

(-> test-signals-p (t function &key (:ignore-unexpected-p boolean)) boolean)
(defun test-signals-p (type function &key ignore-unexpected-p)
  "Return whether FUNCTION signalled an error matching TYPE."
  (not (null (test-caught-error type function :ignore-unexpected-p ignore-unexpected-p))))

(-> test-set-environment-value (string (option string)) null)
(defun test-set-environment-value (name value)
  "Set environment variable NAME to VALUE, or unset it for NIL."
  (if value
      (platform-setenv name value)
      (platform-unsetenv name))
  nil)


;;;; -- Conversation Fixtures --

(-> test-conversation-records (pathname) (values list boolean))
(defun test-conversation-records (pathname)
  "Return the complete records of the active segment of the conversation at PATHNAME.

The second value is true if the segment ends in an incomplete record."
  (log-read (conversation--record-source-pathname pathname)))

(-> test-conversation-inputs (conversation) list)
(defun test-conversation-inputs (conversation)
  "Return all editable inputs of CONVERSATION in chronological order."
  (let ((inputs nil))
    (conversation-map-input-history conversation (lambda (input) (push input inputs)))
    inputs))

(-> test-conversation-delete (configuration string) pathname)
(defun test-conversation-delete (configuration identifier)
  "Delete the history and the private artifacts of conversation IDENTIFIER.

Returns the identity pathname of the deleted conversation."
  (prog1 (conversation-delete-history configuration identifier)
    (conversation-delete-artifacts configuration identifier)))


;;;; -- Tool and Mutation Fixtures --

(-> test-tool-result-images (tool-result) list)
(defun test-tool-result-images (result)
  "Return the image attachments of the content blocks of RESULT in order."
  (loop for block in (tool-result-content-blocks result)
        when (typep block 'image-attachment) collect block))

(-> test-mutation-journal-records (configuration) list)
(defun test-mutation-journal-records (configuration)
  "Return the complete records of the mutation journal of CONFIGURATION in order."
  (let ((records nil))
    (mutation-journal-query configuration (lambda (record) (push record records)))
    (nreverse records)))


;;;; -- Input Fixtures --

(-> test-input-controller-submit
    (application-input-controller (or string user-message-input) &key (:steer-p boolean)) null)
(defun test-input-controller-submit (controller input &key steer-p)
  "Route INPUT through CONTROLLER as an admitted submission and record the outcome."
  (application-input-controller--call-submitted-input
   controller input
   (lambda ()
     (application-input-controller--route-submission controller input :steer-p steer-p)))
  nil)

(-> test-input-controller-take-queued-work (application-input-controller) (option list))
(defun test-input-controller-take-queued-work (controller)
  "Take the next queued work of CONTROLLER without waiting, or return NIL if none is queued."
  (let ((work (with-lock-held ((application-input-controller-lock controller))
                (when-let ((work (application-input-controller--take-queued-work-locked controller)))
                  (setf (application-input-controller-active-work-kind controller) (first work))
                  (application-input-controller--observe-activation-locked controller)
                  work))))
    (when work
      (application-input-controller--persist-pending controller)
      (application-input-controller--publish-turn-state controller)
      (application-input-controller--publish-counts controller))
    work))

(-> test-input-controller-begin-external-work
    (application-input-controller &key (:kind keyword))
    boolean)
(defun test-input-controller-begin-external-work
    (controller &key (kind ':message))
  "Mark one runner-free external turn active without consuming FIFO work."
  (let ((started-p
          (with-lock-held ((application-input-controller-lock controller))
            (unless (or (application-input-controller-stopping-p controller)
                        (application-input-controller-active-p controller))
              (setf (slot-value controller 'main-thread) (current-thread)
                    (application-input-controller-active-p controller) t
                    (application-input-controller-active-work-kind controller) kind
                    (application-input-controller-primary-steering-p controller) (eq kind ':message))
              (application-input-controller--observe-activation-locked controller)
              (sb-thread:condition-broadcast (application-input-controller-condition-variable controller))
              t))))
    (when started-p
      (application-input-controller--publish-turn-state controller))
    started-p))

(-> test-input-controller-finish-external-work (application-input-controller) null)
(defun test-input-controller-finish-external-work (controller)
  "Finish a runner-free external turn using native promotion and cleanup."
  (unwind-protect
       (progn
         (with-lock-held ((application-input-controller-lock controller))
           (setf (application-input-controller-primary-steering-p controller) nil)
           (when (application-input-controller-active-work controller)
             (deque-push-front
              (application-input-controller-work-items controller)
              (application-input-controller-active-work controller))
             (incf (application-input-controller-steering-promotion-prefix-count controller))))
         (application-input-controller--finish-work controller)
         (application-input-controller--persist-pending controller :error-p t))
    (with-lock-held ((application-input-controller-lock controller))
      (setf (slot-value controller 'main-thread) nil)))
  nil)

(-> test-recovery-input-vault-store-message
    (application (or string user-message-input) &key (:identifier string))
    string)
(defun test-recovery-input-vault-store-message
    (application input &key identifier)
  "Persist INPUT as one vault capture and return its identifier."
  (let* ((capture-identifier
           (or identifier (make-identifier)))
         (state
           (list :snapshot-identifier             capture-identifier
                 :active-work                     nil
                 :active-work-identifier          nil
                 :steering-in-flight-items        nil
                 :steering-items                  nil
                 :work-items                      (list (list ':message (user-message-input-copy input)))
                 :vault-capture-identifiers       nil
                 :steering-promotion-prefix-count 0)))
    (application-recovery-input-vault--call-with-publication-lock
     application
     (lambda ()
       (application-recovery-input-vault--replace-capture-locked
        application
        capture-identifier
        (application-recovery-input-vault--capture-state state (get-universal-time)))))
    capture-identifier))


;;;; -- Knowledge Fixtures --

(-> fact-observed-p (fact &key (:accepted list)) boolean)
(defun fact-observed-p (node &key (accepted '(:observation :user-assertion)))
  "Return true if some support path for NODE uses only ACCEPTED bases."
  (and (some (lambda (set) (subsetp set accepted)) (node-bases node)) t))

(-> knowledge-observe-file
    (pathname &key (:quote (option string)) (:workspace (option string)) (:time timestamp))
    list)
(defun knowledge-observe-file (pathname &key quote workspace (time (knowledge-now)))
  "Return fact resource evidence for PATHNAME in WORKSPACE at TIME."
  (let ((source (fact-source-observe-file pathname :quote quote :time time)))
    (values (fact-knowledge--evidence (make-instance 'tool-context) source workspace))))

(-> test-knowledge-retract (configuration string &key (:reason (option string))) list)
(defun test-knowledge-retract (configuration identifier &key reason)
  "Retract the support IDENTIFIER, or all active supports of the claim IDENTIFIER, through FACT-FORGET.
Return the identifiers of the retracted supports."
  (let* ((base    (knowledge-base-read configuration))
         (claim   (knowledge-base-claim base identifier))
         (targets (if claim
                      (remove-if (lambda (support)
                                   (getf (knowledge-base-support base support) :retracted-at))
                                 (getf claim :supports))
                      (list identifier))))
    (dolist (support targets targets)
      (fact-forget configuration (getf (knowledge-base-support base support) :claim)
                   :support support
                   :reason  reason))))


;;;; -- Papercut Fixtures --

(-> test-papercut-assess
    (configuration string &key (:verdict keyword) (:note string) (:diagnostic (option string)))
    tool-result)
(defun test-papercut-assess (configuration identifier &key verdict note diagnostic)
  "Assess the active papercut IDENTIFIER through resource.read and resource.edit.
Return the result of the edit, or the result of the read if the read fails."
  (let* ((registry (make-default-tool-registry))
         (context  (make-instance 'tool-context
                                  :configuration configuration
                                  :worker        nil
                                  :conversation  (conversation-create configuration)))
         (uri      (resource-item-uri "papercut" identifier))
         (read     (test-resource-call registry context :namespace  "resource"
                                                         :name      "read"
                                                         :arguments (list "uri" uri))))
    (if (tool-result-success-p read)
        (test-resource-call
         registry context
         :namespace "resource"
         :name      "edit"
         :arguments (list "uri" uri
                          "base-revision" (test-resource-field (tool-result-content read) "Revision: ")
                          "operations" (vector (apply #'json-object
                                                      "op" "papercut-assess"
                                                      "verdict" (string-downcase verdict)
                                                      "note" note
                                                      (when diagnostic (list "diagnostic" diagnostic))))))
        read)))
