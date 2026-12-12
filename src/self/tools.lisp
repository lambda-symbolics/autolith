(in-package #:autolith)

;;;; -- Active Image Inspection --

(defvar *exploratory-definitions* (make-hash-table :test #'equal)
  "Complete source forms installed in the active image for trial.")

(defvar *exploratory-undo-actions* (make-hash-table :test #'equal)
  "Exact in-memory undo actions for this process's pending mutations.")

(-> self-resolve-package ((option string)) package)
(defun self-resolve-package (name)
  "Return existing package NAME, defaulting to the AUTOLITH package.

NAME is accepted as written or upcased, so lowercase names resolve too."
  (let ((package (if (non-empty-string-p name)
                     (package-find name)
                     (find-package '#:autolith))))
    (unless package
      (error 'source-mutation-error
             :message   (format nil "No active Common Lisp package is named ~S."
                                name)
             :tool-name "self.define"
             :pathname  nil))
    package))

(-> self-read-form
    (string &key (:read-eval boolean) (:package package))
    t)
(defun self-read-form
    (source &key (read-eval t) (package (find-package '#:autolith)))
  "Read exactly one Common Lisp form from SOURCE relative to PACKAGE.

Accept AUTOLITH: references to internal symbols using the reader's continuation.
A source without a form, or ending inside one, signals END-OF-FILE."
  (handler-bind
      ((package-error
         (lambda (condition)
           (when (and (typep condition 'reader-error)
                      (eq (find-package (package-error-package condition))
                          (find-package '#:autolith)))
             (when-let ((restart (find-restart 'continue condition)))
               (invoke-restart restart))))))
    (read-one-form source :read-eval read-eval :package package)))

(-> self-resolve-symbol (string &key (:package package)) symbol)
(defun self-resolve-symbol (name &key (package (find-package '#:autolith)))
  "Resolve readable symbol NAME relative to PACKAGE.

A quoted or function-quoted symbol, as in 'name or #'name, resolves to the
symbol itself."
  (resolve-symbol name :package package))

(-> self-inspect-symbol (symbol) string)
(defun self-inspect-symbol (symbol)
  "Return structured documentation and description for active SYMBOL."
  (with-output-to-string (stream)
    (format stream "Symbol: ~S~%Package: ~A~%"
            symbol
            (or (and (symbol-package symbol)
                     (package-name (symbol-package symbol)))
                "uninterned"))
    (when (fboundp symbol)
      (format stream "Function binding: yes~%Lambda list: ~S~%Documentation: ~A~%"
              (symbol-lambda-list symbol)
              (or (documentation symbol 'function) "none")))
    (when (boundp symbol)
      (format stream "Value binding: yes~%Value: ~A~%Documentation: ~A~%"
              (bounded-string (symbol-value symbol) :limit 2000)
              (or (documentation symbol 'variable) "none")))
    (when-let ((class (find-class symbol nil)))
      (closer-mop:finalize-inheritance class)
      (format stream "Class binding: yes~%Class documentation: ~A~%Slots:~%"
              (or (documentation symbol 'type) "none"))
      (dolist (slot (closer-mop:class-slots class))
        (format stream "  ~S~@[ - ~A~]~%"
                (closer-mop:slot-definition-name slot)
                (documentation slot t))))
    (format stream "~%Describe:~%")
    (describe symbol stream)))

(defmethod lisp-describe-active-image
    ((context tool-context) (arguments hash-table))
  "Inspect one required symbol in CONTEXT's active image."
  (declare (ignore context))
  (let* ((package (self-resolve-package (tool-argument arguments "package")))
         (symbol  (self-resolve-symbol
                   (tool-argument arguments "designator" :required t)
                   :package package)))
    (unless (or (symbol-defined-p symbol)
                (keywordp symbol))
      (error 'tool-error
             :message
             (format nil "~S has no function, variable, class, or type definition in the active image.~A Find the exact name with lisp.apropos or search.content instead of guessing."
                     symbol
                     (self-symbol-suggestion-text (symbol-name symbol)
                                                  :package package))
             :tool-name "lisp.describe"))
    (tool-success (self-inspect-symbol symbol))))


;;;; -- Mutation Journal --

(defvar *live-mutation-lock* (make-recursive-lock "Autolith live mutation")
  "The process-wide lock serializing active-image and durable mutations.")

(defvar *active-image-lineage-identifier* nil
  "The journal lineage receiving mutations from the running image branch.")

(defvar *image-state-initialized-p* nil
  "True after startup selected the image commit represented by this heap.")

(defvar *active-image-commit-identifier* nil
  "The private image commit represented by the running image, or NIL for base.")

(defvar *active-image-history-commit* nil
  "The private Git commit backing the running image commit, or NIL for legacy state.")

(defmacro with-live-mutation (&body body)
  "Evaluate BODY while excluding checkpoints and other live mutations."
  `(with-recursive-lock-held (*live-mutation-lock*)
     ,@body))

(-> live-mutation--free-saved-lock () null)
(defun live-mutation--free-saved-lock ()
  "Free *LIVE-MUTATION-LOCK* in a booted saved heap.

A checkpoint saves the heap inside WITH-LIVE-MUTATION, so the saved lock
names the saving thread as its owner. That thread is gone after the boot,
and no thread of the new process can hold the lock yet."
  (when (sb-thread:mutex-owner *live-mutation-lock*)
    (sb-thread:release-mutex *live-mutation-lock* :if-not-owner ':force))
  nil)

(pushnew 'live-mutation--free-saved-lock sb-ext:*init-hooks*)


;;;; -- Repair Context --

(defvar *self-repair-context* nil
  "Portable metadata for the current explicit repair attempt; never source or values.")

(-> self-repair--journal-context (configuration (option string)) list)
(defun self-repair--journal-context (configuration identifier)
  "Return durable telemetry context for the exact journal IDENTIFIER."
  (let ((context nil))
    (when identifier
      (mutation-journal-query
       configuration
       (lambda (record)
         (let ((properties (rest record)))
           (when (and (or (equal identifier (getf properties :id))
                          (equal identifier (getf properties :mutation)))
                      (getf properties :repair-context))
             (setf context (copy-list (getf properties :repair-context))))))))
    context))

(-> self-repair--choice
    (tool hash-table string &key (:context tool-context) (:catalog list) (:message string))
    (option keyword))
(defun self-repair--choice (tool arguments name &key context catalog message)
  "Return the CATALOG keyword ARGUMENTS' NAME spells, NIL when absent, refusing an unknown one with MESSAGE."
  (when-let ((value (tool-argument arguments name)))
    (or (telemetry--enum value catalog)
        (error 'source-mutation-error
               :message   message
               :tool-name (tool-canonical-name tool)
               :pathname  (configuration-journal-path (tool-context-configuration context))))))

(defmethod tool-execute :around ((tool mutable-self-tool)
                                 (context tool-context)
                                 (arguments hash-table))
  "Validate explicit incident links before any mutable self operation."
  (let* ((configuration (tool-context-configuration context))
         (incident      (tool-argument arguments "incident"))
         (kind          (self-repair--choice tool arguments "repair-kind"
                                             :context context
                                             :catalog *telemetry-repair-kinds*
                                             :message "Unknown public repair kind."))
         (scope         (self-repair--choice tool arguments "verification-scope"
                                             :context context
                                             :catalog (remove ':none *telemetry-verification-scopes*
                                                              :key #'first)
                                             :message "Unknown verification scope."))
         (diagnostic    (telemetry-diagnostic-text (tool-argument arguments "diagnostic")))
         (inherited     (self-repair--journal-context
                         configuration (tool-argument arguments "mutation")))
         (linked        (when incident (papercut-repair-context configuration incident))))
    (when (and linked inherited
               (not (equal (getf linked :incident-id) (getf inherited :incident-id))))
      (error 'source-mutation-error
             :message   "The explicit incident does not match the selected mutation."
             :tool-name (tool-canonical-name tool)
             :pathname  (configuration-journal-path configuration)))
    (let ((*self-repair-context*
            (append (list :diagnostic diagnostic)
                    (when kind (list :repair-kind kind))
                    (when scope (list :verification-scope scope)) linked))
          (*telemetry-tool-name* (tool-canonical-name tool)))
      (call-next-method))))

(-> self-repair--record-context (configuration list) list)
(defun self-repair--record-context (configuration record)
  "Annotate a journal event with durable random attempt and incident metadata."
  (let* ((properties (rest record))
         (kind       (getf properties :kind))
         (identifier (or (getf properties :mutation) (getf properties :id)))
         (inherited  (self-repair--journal-context configuration identifier))
         (metadata   (or inherited (copy-list *self-repair-context*))))
    (when (and inherited (getf *self-repair-context* :incident-id)
               (not (equal (getf inherited :incident-id)
                           (getf *self-repair-context* :incident-id))))
      (error 'source-mutation-error
             :message   "The incident does not match the mutation's repair context."
             :tool-name (or *telemetry-tool-name* "self.exercise")
             :pathname  (configuration-journal-path configuration)))
    (unless (getf metadata :attempt-id)
      (let ((identifier (telemetry-new-report-id)))
        (unless identifier
          (return-from self-repair--record-context record))
        (setf (getf metadata :attempt-id) identifier)))
    (unless (getf metadata :repair-kind)
      (setf (getf metadata :repair-kind)
            (case kind
              ((:definition :durable-definition)
               ':redefine-function)
              (:set
               ':change-setting)
              (otherwise
               ':other))))
    (let ((scope (case kind
                   (:exercise
                    (or (getf *self-repair-context* :verification-scope) ':focused))
                   (:verification
                    (or (getf properties :verification-scope) ':focused))
                   (otherwise
                    ':none))))
      (setf (getf metadata :diagnostic) (getf *self-repair-context* :diagnostic)
            (getf metadata :operation) *telemetry-tool-name*
            (getf metadata :verification-scope) scope)
      ;; Evaluation journals have no mutation identifier; retain their call's attempt.
      (when (null identifier)
        (setf *self-repair-context* (copy-list metadata)))
      (let ((contexts
              (loop for mutation in (getf properties :mutations)
                    for context = (self-repair--journal-context configuration mutation)
                    when context
                      collect (list* :diagnostic         (getf *self-repair-context* :diagnostic)
                                     :operation          *telemetry-tool-name*
                                     :verification-scope scope context))))
        (list* (first record) :repair-context metadata :repair-contexts contexts (rest record))))))

(-> mutation-journal-append (configuration list) list)
(defun mutation-journal-append (configuration record)
  "Append a portable journal event and its durable structured repair context."
  (let* ((pathname  (configuration-journal-path configuration))
         (annotated (if (eq (first record) ':mutation)
                        (self-repair--record-context configuration record)
                        record))
         (entry     (list* (first annotated) :time (get-universal-time) (rest annotated))))
    (ensure-directories-exist pathname)
    (mutation-journal--append pathname entry)
    (telemetry-note-mutation-journal entry)
    entry))


;;;; -- Exploratory Evaluation --

(defparameter *self-evaluation-character-limit* 12000
  "The retained character budget for output, values, and assembled self results.")

(-> self--captured-text (bounded-output-stream) string)
(defun self--captured-text (stream)
  "Return STREAM's prefix with an explicit notice when characters were discarded."
  (let ((text (bounded-output-stream-text stream)))
    (if (bounded-output-stream-truncated-p stream)
        (concatenate 'string text (string #\Newline) "[truncated]")
        text)))

(-> self-capture-evaluation (function) (values list string list))
(defun self-capture-evaluation (function)
  "Call FUNCTION with bounded output and value rendering.

Return rendered values, captured output, and truncation metadata. Values share
one character budget; output has a separate budget. Printer traversal settings
match worker rendering. Conditions and nonlocal exits propagate unchanged."
  (let* ((stream             (bounded-output-stream-create *self-evaluation-character-limit*))
         (result-values
           (let ((*standard-output* stream)
                 (*error-output*    stream)
                 (*trace-output*    stream)
                 (*package*         (find-package '#:autolith)))
             (multiple-value-list (funcall function))))
         (remaining          *self-evaluation-character-limit*)
         (values-truncated-p nil)
         (rendered-values
           (loop for value in result-values
                 for value-stream = (bounded-output-stream-create remaining)
                 collect (progn
                           (let ((*print-pretty* nil))
                             (write value :stream value-stream :readably nil
                                    :circle t :level 10 :length 100))
                           (let* ((text        (bounded-output-stream-text value-stream))
                                  (truncated-p (bounded-output-stream-truncated-p value-stream))
                                  (marker      (if truncated-p
                                                  (concatenate 'string (string #\Newline)
                                                               "[truncated]")
                                                  ""))
                                  (available   remaining)
                                  (marker-p    (and truncated-p
                                                    (>= available (length marker))))
                                  (text-limit  (if marker-p
                                                   (- available (length marker))
                                                   available))
                                  (retained    (subseq text 0 (min (length text)
                                                                   (max 0 text-limit))))
                                  (rendered    (if marker-p
                                                   (concatenate 'string retained marker)
                                                   retained)))
                             (decf remaining (length rendered))
                             (when truncated-p
                               (setf values-truncated-p t))
                             rendered)))))
    (values rendered-values
            (self--captured-text stream)
            (list :character-limit    *self-evaluation-character-limit*
                  :output-truncated-p (bounded-output-stream-truncated-p stream)
                  :values-truncated-p values-truncated-p))))

(-> self-evaluation-result (list string) (values string list))
(defun self-evaluation-result (result-values output)
  "Return the rendered result and its bounded evaluation sections."
  (let ((evaluation (evaluation-details result-values output
                                        :limit (min *self-evaluation-character-limit*
                                                    *evaluation-section-character-limit*))))
    (values (evaluation-text evaluation) evaluation)))


;;;; -- Restart Selection --

(-> self--correctable-message (list) string)
(defun self--correctable-message (sections)
  "Describe a condition and its restarts using the bounded SECTIONS."
  (with-output-to-string (stream)
    (format stream "~A~2%Available restarts:~%" (getf sections :condition))
    (loop for (name report) in (getf sections :restarts)
          do (format stream "  ~A  ~A~%" name report))
    (write-string (getf sections :retry) stream)))

(-> self-call-with-restarts
    (function &key (:restart-name (option string))
              (:restart-value-source (option string)))
    t)
(defun self-call-with-restarts (thunk &key restart-name restart-value-source)
  "Call THUNK, invoking the chosen restart or describing the available ones.

Invoke the first matching non-ABORT restart named by RESTART-NAME while the
signaling operation is live, passing the evaluated RESTART-VALUE-SOURCE when
supplied. If a condition offers selectable restarts but none matches, signal
SELF-CORRECTABLE-ERROR with the available choices and retry instructions."
  (handler-case
      (call-with-restart-choice
       thunk
       :restart-name           restart-name
       :restart-value-function (and (non-empty-string-p restart-value-source)
                                    (lambda ()
                                      (eval (self-read-form restart-value-source)))))
    (restart-choice-available (available)
      (let* ((condition (restart-choice-available-condition available))
             (choices   (restart-choice-available-choices available))
             (sections  (list :condition (bounded-string (princ-to-string condition) :limit 4000)
                              :restarts  (loop for (name . report) in choices repeat 16
                                               collect (list (bounded-string name :limit 80)
                                                             (bounded-string report :limit 240)))
                              :retry     "Retry the identical call adding \"restart\": \"NAME\" to invoke one, and add \"restart-value\" with a value form when the restart consumes a value.")))
        (error 'self-correctable-error
               :message       (self--correctable-message sections)
               :condition     condition
               :choices       choices
               :sections      sections
               :restart-names (mapcar #'first choices))))))

(-> self-evaluate-forms (list function) t)
(defun self-evaluate-forms (sources position-function)
  "Read and evaluate each of SOURCES in turn, returning the last form's values.

Each form is read only after the previous one ran, so it may name packages an
earlier form created. POSITION-FUNCTION receives each form's one-based index
before that form is read."
  (loop for source in sources
        for index from 1
        for result = (progn
                       (funcall position-function index)
                       (multiple-value-list (eval (self-read-form source))))
        finally (return (values-list result))))

(-> self-evaluate-sources
    (list &key (:restart-name (option string)) (:restart-value-source (option string)))
    (values string list))
(defun self-evaluate-sources (sources &key restart-name restart-value-source)
  "Evaluate SOURCES in order and return the rendered result and its bounded sections.

A failure names the failing form when several ran and keeps its restart
choices, so the caller may retry with RESTART-NAME and RESTART-VALUE-SOURCE."
  (let ((position 0))
    (handler-case
        (multiple-value-bind (result-values output)
            (self-capture-evaluation
             (lambda ()
               (self-call-with-restarts
                (lambda ()
                  (self-evaluate-forms sources (lambda (index) (setf position index))))
                :restart-name         restart-name
                :restart-value-source restart-value-source)))
          (self-evaluation-result result-values output))
      (error (condition)
        (error (self--positioned-failure condition position (length sources)))))))

(-> self--evaluation-target (hash-table) (member :server :client))
(defun self--evaluation-target (arguments)
  "Return the image ARGUMENTS' forms run in: the server's unless they name the client."
  (multiple-value-bind (value present-p) (gethash "target" arguments)
    (cond
      ((or (not present-p) (equal value "server"))
       ':server)
      ((equal value "client")
       ':client)
      (t
       (error 'tool-error :tool-name "self.eval"
                          :message   "target must be server or client.")))))

(-> self--evaluate-in-active-image
    (configuration list &key (:restart-name (option string))
                   (:restart-value-source (option string)))
    (values string list))
(defun self--evaluate-in-active-image (configuration sources &key restart-name restart-value-source)
  "Evaluate SOURCES in the active image, journaling the attempt and its outcome."
  (with-live-mutation
    (let ((source (format nil "~{~A~^~%~}" sources)))
      (mutation-journal-append
       configuration
       (list :mutation :kind :eval :proposed source :result ':pending))
      (handler-case
          (multiple-value-prog1
              (self-evaluate-sources sources
                                     :restart-name         restart-name
                                     :restart-value-source restart-value-source)
            (mutation-journal-append
             configuration
             (list :mutation :kind :eval :proposed source :result ':installed)))
        (error (condition)
          (mutation-journal-append
           configuration
           (list :mutation
                 :kind      :eval
                 :proposed  source
                 :result    ':failed
                 :condition (princ-to-string condition)))
          (error condition))))))

(defmethod tool-execute ((tool self-eval-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Evaluate exploratory forms in order, in CONTEXT's active image or in the attached client's.

Only the active image's evaluations are journaled: the client's image is not
part of the reconstructible state."
  (declare (ignore tool))
  (let ((sources              (tool-forms-argument arguments "self.eval"))
        (restart-name         (tool-argument arguments "restart"))
        (restart-value-source (tool-argument arguments "restart-value")))
    (multiple-value-bind (text evaluation)
        (ecase (self--evaluation-target arguments)
          (:server
           (application-operation-install-tool-bindings (tool-context-registry context))
           (let ((*tool-lisp-context* context))
             (self--evaluate-in-active-image (tool-context-configuration context) sources
                                             :restart-name         restart-name
                                             :restart-value-source restart-value-source)))
          (:client
           (agent-observer-evaluate-on-client (tool-context-observer context) sources
                                              :restart-name         restart-name
                                              :restart-value-source restart-value-source)))
      (tool-success text :details (and evaluation (list :evaluation evaluation))))))

(-> self--positioned-failure (error integer integer) error)
(defun self--positioned-failure (condition position count)
  "Return CONDITION naming form POSITION of COUNT when several forms ran.

A correctable failure keeps its class and restart choices, so the restart menu
still applies; any other failure becomes a TOOL-ERROR keeping its failure code."
  (let ((prefix (format nil "Form ~D of ~D failed: " position count)))
    (cond
      ((= count 1)
       condition)
      ((typep condition 'self-correctable-error)
       (let ((sections (copy-list (self-correctable-error-sections condition))))
         (setf (getf sections :condition)
               (concatenate 'string prefix (getf sections :condition)))
         (make-condition 'self-correctable-error
                         :message       (self--correctable-message sections)
                         :condition     (restart-choice-available-condition condition)
                         :choices       (restart-choice-available-choices condition)
                         :sections      sections
                         :restart-names (self-correctable-error-restart-names condition))))
      (t
       (make-condition 'tool-error
                       :message   (format nil "~A~A" prefix condition)
                       :tool-name "self.eval"
                       :code      (tool-failure-code condition))))))


;;;; -- Definition Installation --

(defmethod definition-operator-p ((operator (eql 'define-context-contributor)))
  "Accept context contributor definitions."
  t)

(defmethod definition-operator-p ((operator (eql 'define-application-command)))
  "Accept application command definitions."
  t)

(defclass image-replay-skip ()
  ((definition
    :initarg       :definition
    :reader        image-replay-skip-definition
    :type          list
    :documentation "The parsed persisted definition that was not installed.")
   (key
    :initarg       :key
    :reader        image-replay-skip-key
    :type          string
    :documentation "The definition key computed in the replay's reader package.")
   (source
    :initarg       :source
    :reader        image-replay-skip-source
    :type          string
    :documentation "The complete persisted source of the skipped definition.")
   (tracked
    :initarg       :tracked
    :reader        image-replay-skip-tracked
    :type          (option string)
    :documentation "The tracked source recorded at publication, when the entry recorded one.")
   (tracked-recorded-p
    :initarg       :tracked-recorded-p
    :reader        image-replay-skip-tracked-recorded-p
    :type          boolean
    :documentation "Whether the replay entry recorded its tracked base at all.")
   (reason
    :initarg       :reason
    :reader        image-replay-skip-reason
    :type          (member :owner-moved :uninterned-target :tracked-changed
                           :tracked-removed :tracked-appeared :revision-moved)
    :documentation "Why the definition was skipped.")
   (message
    :initarg       :message
    :reader        image-replay-skip-message
    :type          string
    :documentation "The complete sentence explaining the skip."))
  (:documentation "One stale persisted definition a private replay left uninstalled."))

(defvar *image-replay-skips* nil
  "The IMAGE-REPLAY-SKIP records of the running image's private replay.")

(-> definition-foreign-home-p
    (list package &key (:home-package (option string))) boolean)
(defun definition-foreign-home-p
    (definition package &key (home-package (package-name package)))
  "Return true when DEFINITION's recorded owner is missing or has changed.
Legacy records assume the reader PACKAGE was the owner. Methods extend their
generic function and are not skipped merely because its ownership changed."
  (and (not (eq (first definition) 'defmethod))
       (or (null home-package)
           (not (equal (definition-home-package-name definition) home-package)))))

(-> self-previous-definition (configuration list) (option string))
(defun self-previous-definition (configuration definition)
  "Return complete reconstructible source preceding DEFINITION, when known."
  (let ((target (definition-key definition)))
    (or (gethash target *exploratory-definitions*)
        (and (fboundp 'image-commit-definition-source)
             (funcall (symbol-function 'image-commit-definition-source)
                      configuration
                      target))
        (and (fboundp 'durable-mutation--fallback-source)
             (funcall (symbol-function 'durable-mutation--fallback-source)
                      configuration
                      definition)))))

(defmethod definition-undo-capture ((operator (eql 'define-context-contributor))
                                    definition package &key previous-source)
  "Restore the contributor function and its registration."
  (declare (ignore package previous-source))
  (let* ((name         (second definition))
         (identifier   (context--definition-identifier name))
         (registration (context--registration-snapshot identifier))
         (binding      (function-binding-snapshot name)))
    (lambda ()
      (function-binding-restore name binding)
      (context--registration-restore identifier registration))))

(defmethod definition-undo-capture ((operator (eql 'define-application-command))
                                    definition package &key previous-source)
  "Restore the command function and its runtime registration."
  (declare (ignore package previous-source))
  (let* ((name         (second definition))
         (registration (application-command--registration-snapshot name ':runtime))
         (binding      (function-binding-snapshot name)))
    (lambda ()
      (function-binding-restore name binding)
      (application-command--registration-restore name ':runtime registration))))

(-> self--definition-undo-action (list (option string) package) function)
(defun self--definition-undo-action (definition previous-source package)
  "Return an exact undo action for installing DEFINITION in PACKAGE."
  (handler-case
      (definition-undo-capture (first definition) definition package
                               :previous-source previous-source)
    (definition-irreversible (condition)
      (error 'source-mutation-error
             :message   (surgeon-error-message condition)
             :tool-name "self.define"
             :pathname  nil))))

(-> self--definition-state-undo-action
    (list (option string) package)
    function)
(defun self--definition-state-undo-action
    (definition previous-source package)
  "Return an undo action for DEFINITION's live binding and source cache."
  (let ((target (let ((*package* package))
                  (definition-key definition)))
        (binding-undo
          (self--definition-undo-action definition previous-source package)))
    (multiple-value-bind (cached-source cached-source-p)
        (gethash target *exploratory-definitions*)
      (lambda ()
        (call-with-definition-unlocked definition package binding-undo)
        (if cached-source-p
            (setf (gethash target *exploratory-definitions*) cached-source)
            (remhash target *exploratory-definitions*))
        nil))))

(-> self--undo-failed-definition-installation
    (function serious-condition)
    null)
(defun self--undo-failed-definition-installation
    (undo-action original-condition)
  "Run UNDO-ACTION or signal corruption retaining both failure conditions."
  (handler-case
      (funcall undo-action)
    (error (restoration-condition)
      (error 'active-image-corruption
             :message
             "A failed definition mutation could not restore the active image."
             :original-condition    original-condition
             :restoration-condition restoration-condition)))
  nil)

(-> self--install-definition (list string &key (:package package)) t)
(defun self--install-definition
    (definition source &key (package (find-package '#:autolith)))
  "Compile and install parsed DEFINITION in PACKAGE, retaining complete SOURCE."
  (call-with-definition-unlocked
   definition package
   (lambda ()
     (let* ((*package* package)
            (result    (eval definition)))
       (setf (gethash (definition-key definition) *exploratory-definitions*)
             source)
       result))))

(defclass image-replay-context ()
  ((configuration
    :initarg       :configuration
    :reader        image-replay-context-configuration
    :type          configuration
    :documentation "The configuration whose tracked source root the replay checks against.")
   (lineage-source-commit
    :initarg       :lineage-source-commit
    :reader        image-replay-context-lineage-source-commit
    :type          (option string)
    :documentation "The tracked revision the replayed commit lineage was published against.")
   (image-source-commit
    :initarg       :image-source-commit
    :reader        image-replay-context-image-source-commit
    :type          (option string)
    :documentation "The tracked revision the running image was built from."))
  (:documentation
   "The tracked-source facts one private replay checks its definitions against."))

(defvar *image-replay-context* nil
  "The IMAGE-REPLAY-CONTEXT of the private replay in progress, or NIL outside one.")

(-> self--definition-sources-equal-p
    ((option string) (option string) package)
    boolean)
(defun self--definition-sources-equal-p (recorded current package)
  "Compare RECORDED and CURRENT with Autolith's inert source reader in PACKAGE."
  (surgeon:source-forms-equal-p
   recorded current
   (lambda (source)
     (self-read-form source :read-eval nil :package package))))

(-> self--replay-stale-reason
    (list package &key (:tracked (option string)) (:tracked-p boolean))
    (values (option keyword) (option string)))
(defun self--replay-stale-reason (definition package &key tracked tracked-p)
  "Return why replaying DEFINITION would shadow a moved tracked definition.

The values are the reason keyword and its explanation, or NIL twice when the
definition may replay. TRACKED is the tracked source recorded when the
definition was published and TRACKED-P whether its entry recorded one at all.
An entry without a record is judged by revision: it is stale when the lineage
was published against another tracked revision than the running image and a
tracked definition exists now. Outside a replay context, or when the tracked
source cannot be read, nothing can be checked and the definition replays."
  (when-let ((context *image-replay-context*))
    (multiple-value-bind (current known-p)
        (handler-case
            (values (self-tracked-definition-source
                     (image-replay-context-configuration context)
                     definition)
                    t)
          (error ()
            (values nil nil)))
      (when known-p
        (if tracked-p
            (unless (self--definition-sources-equal-p tracked current package)
              (cond
                ((null current)
                 (values ':tracked-removed
                         "its tracked definition was removed since the private commit was published. Reapply the definition to keep it."))
                ((null tracked)
                 (values ':tracked-appeared
                         "a tracked definition now exists where the private commit recorded none. Reapply the definition to replace the tracked one."))
                (t
                 (values ':tracked-changed
                         "its tracked definition changed since the private commit was published. Reapply the definition against the current source."))))
            (let ((lineage (image-replay-context-lineage-source-commit context))
                  (image   (image-replay-context-image-source-commit context)))
              (when (and lineage image current (string/= lineage image))
                (values ':revision-moved
                        (format nil
                                "its tracked definition may have changed: the private commit lineage was published against source ~A and this image runs ~A. Reapply the definition against the current source."
                                lineage
                                image)))))))))

(-> self-replay-definition
    (string string &key (:home-package (option string))
                        (:tracked (option string)))
    t)
(defun self-replay-definition
    (package-name source &key (home-package package-name) (tracked nil tracked-p))
  "Read and install persisted SOURCE in PACKAGE-NAME during reconstruction.
HOME-PACKAGE records the target's owner when the mutation was made. Intentional
foreign definitions replay; stale definitions whose ownership moved are skipped.
Legacy two-argument records assume their reader package owned the target.
TRACKED records the tracked source the definition shadowed when its commit was
published, or NIL when it introduced a new name. A definition whose tracked
base moved since then is skipped and reported, so the tracked system stays
authoritative; entries without the record are judged by source revision."
  (let* ((package (self-resolve-package package-name))
         (definition
           (self-read-form source :read-eval nil :package package)))
    (unless (definition-form-p definition)
      (error 'source-mutation-error
             :message   "A private image commit contains an invalid definition."
             :tool-name "self.commit"
             :pathname  nil))
    (multiple-value-bind (reason explanation)
        (if (definition-foreign-home-p definition package
                                       :home-package home-package)
            (if-let ((home (symbol-package (definition-name-symbol
                                            (second definition)))))
                (values ':owner-moved
                        (format nil "its owner changed from ~A to ~A. Reapply the definition to authorize its new owner."
                                (or home-package "an uninterned symbol")
                                (package-name home)))
                (values ':uninterned-target
                        "an uninterned target has no stable replay identity."))
            (self--replay-stale-reason definition package
                                       :tracked   tracked
                                       :tracked-p tracked-p))
      (if reason
          (progn
            (push (make-instance
                   'image-replay-skip
                   :definition         definition
                   :key                (let ((*package* package))
                                         (definition-key definition))
                   :source             source
                   :tracked            tracked
                   :tracked-recorded-p tracked-p
                   :reason             reason
                   :message
                   (format nil
                           "The persisted ~(~A~) of ~(~A~) was skipped: ~A"
                           (first definition)
                           (definition-name-symbol (second definition))
                           explanation))
                  *image-replay-skips*)
            nil)
          (self--install-definition definition source :package package)))))

(-> self-restore-definition
    (string serious-condition
     &key (:installer function) (:package (option package)))
    t)
(defun self-restore-definition
    (previous-source original-condition
     &key (installer #'self--install-definition) package)
  "Restore PREVIOUS-SOURCE or signal compound active-image corruption."
  (handler-case
      (if package
          (funcall installer
                   (self-read-form previous-source
                                   :read-eval nil
                                   :package   package)
                   previous-source
                   :package package)
          (funcall installer
                   (self-read-form previous-source :read-eval nil)
                   previous-source))
    (error (restoration-condition)
      (error 'active-image-corruption
             :message
             "A failed definition mutation could not restore the active image."
             :original-condition    original-condition
             :restoration-condition restoration-condition))))

(-> self-install-definition
    (configuration string &key (:package package))
    t)
(defun self-install-definition
    (configuration source &key (package (find-package '#:autolith)))
  "Compile and install one exploratory SOURCE definition in PACKAGE."
  (with-live-mutation
    (let ((definition   (self-read-form source
                                        :read-eval nil
                                        :package   package))
          (package-name (package-name package)))
      (unless (definition-form-p definition)
        (error 'source-mutation-error
               :message   "self.define accepts one complete supported definition."
               :tool-name "self.define"
               :pathname  nil))
      (let ((identifier   (make-identifier))
            (home-package (definition-home-package-name definition))
            (key          (definition-key definition))
            (previous     (self-previous-definition configuration definition))
            (undo-action  nil))
        (setf undo-action
              (self--definition-state-undo-action
               definition
               previous
               package))
        (mutation-journal-append
         configuration
         (list :mutation
               :kind :definition
               :id identifier
               :lineage      *active-image-lineage-identifier*
               :target       key
               :package      package-name
               :home-package home-package
               :previous     previous
               :proposed     source
               :result       ':pending))
        (handler-case
            (let ((result (self--install-definition definition
                                                    source
                                                    :package package)))
              (mutation-journal-append
               configuration
               (list :mutation
                     :kind :definition
                     :id identifier
                     :lineage      *active-image-lineage-identifier*
                     :target       key
                     :package      package-name
                     :home-package home-package
                     :previous     previous
                     :proposed     source
                     :result       ':installed))
              (setf (gethash identifier *exploratory-undo-actions*)
                    undo-action)
              result)
          (error (condition)
            (let ((reported-condition condition))
              (handler-case
                  (self--undo-failed-definition-installation
                   undo-action
                   condition)
                (active-image-corruption (corruption)
                  (setf reported-condition corruption)))
              (mutation-journal-append
               configuration
               (list :mutation
                     :kind :definition
                     :id identifier
                     :lineage      *active-image-lineage-identifier*
                     :target       key
                     :package      package-name
                     :home-package home-package
                     :previous     previous
                     :proposed     source
                     :result       ':failed
                     :condition    (princ-to-string reported-condition)))
              (error reported-condition))))))))

(defmethod tool-execute ((tool self-define-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Install one exploratory top-level definition in CONTEXT's active image."
  (declare (ignore tool))
  (let ((source (tool-argument arguments "definition" :required t))
        (package
          (self-resolve-package (tool-argument arguments "package"))))
    (self-call-with-restarts
     (lambda ()
       (self-install-definition (tool-context-configuration context)
                                source
                                :package package))
     :restart-name         (tool-argument arguments "restart")
     :restart-value-source (tool-argument arguments "restart-value"))
    (tool-success
     (format nil "The definition was compiled and installed in package ~A."
             (package-name package)))))

(defmethod tool-execute ((tool self-set-tool)
                         (context tool-context)
                         (arguments hash-table))
  "Set one active global binding after journaling its previous value."
  (declare (ignore tool))
  (with-live-mutation
    (let* ((identifier       (make-identifier))
           (symbol           (self-resolve-symbol
                              (tool-argument arguments "symbol" :required t)))
           (value-source     (tool-argument arguments "value" :required t))
           (configuration    (tool-context-configuration context))
           (previous         (and (boundp symbol)
                                  (sbcl-worker-render-value (symbol-value symbol))))
           (previous-bound-p (boundp symbol))
           (previous-value   (and (boundp symbol) (symbol-value symbol))))
      (mutation-journal-append
       configuration
       (list :mutation
             :kind :set
             :id identifier
             :lineage  *active-image-lineage-identifier*
             :target   (write-to-string symbol)
             :previous previous
             :proposed value-source
             :result   ':pending))
      (handler-case
          (let ((value (self-call-with-restarts
                        (lambda ()
                          (let ((evaluated (eval (self-read-form value-source))))
                            (setf (symbol-value symbol) evaluated)
                            evaluated))
                        :restart-name         (tool-argument arguments "restart")
                        :restart-value-source (tool-argument arguments
                                                             "restart-value"))))
            (mutation-journal-append
             configuration
             (list :mutation
                   :kind :set
                   :id identifier
                   :lineage  *active-image-lineage-identifier*
                   :target   (write-to-string symbol)
                   :previous previous
                   :proposed value-source
                   :result   ':installed))
            (setf (gethash identifier *exploratory-undo-actions*)
                  (lambda ()
                    (value-binding-restore symbol
                                           (list previous-bound-p previous-value))))
            (tool-success
             (format nil "~S is now ~A."
                     symbol
                     (sbcl-worker-render-value value))))
        (error (condition)
          (mutation-journal-append
           configuration
           (list :mutation
                 :kind :set
                 :id identifier
                 :lineage   *active-image-lineage-identifier*
                 :target    (write-to-string symbol)
                 :previous  previous
                 :proposed  value-source
                 :result    ':failed
                 :condition (bounded-string condition :limit 2000)))
          (error condition))))))


;;;; -- Form-Aware Source Persistence --

(defclass tracked-definition ()
  ((relative-pathname
    :initarg       :relative-pathname
    :reader        tracked-definition-relative-pathname
    :type          non-empty-string
    :documentation "The definition file relative to Autolith's source root.")
   (definition
    :initarg       :definition
    :reader        tracked-definition--definition
    :type          surgeon:source-definition
    :documentation "The indexed definition and its exact source provenance."))
  (:documentation "One tracked top-level definition exposed for safe self inspection."))

(-> tracked-definition-source-form (tracked-definition) source-form)
(defun tracked-definition-source-form (tracked)
  "Return TRACKED's parsed source form and span."
  (surgeon:source-definition-form (tracked-definition--definition tracked)))

(-> tracked-definition-source (tracked-definition) string)
(defun tracked-definition-source (tracked)
  "Return TRACKED's exact source text."
  (surgeon:source-definition-text (tracked-definition--definition tracked)))

(defclass tracked-definition-snapshot ()
  ((source-root
    :initarg       :source-root
    :reader        tracked-definition-snapshot-source-root
    :type          pathname
    :documentation "The source root whose tracked definitions the snapshot holds.")
   (scan-root
    :accessor      tracked-definition-snapshot--scan-root
    :type          pathname
    :documentation "The root used to display paths relative to the scanned tree.")
   (table
    :initform      nil
    :accessor      tracked-definition-snapshot--table
    :type          (option hash-table)
    :documentation "Tracked definitions by name, read on first use.")
   (failure
    :initform      nil
    :accessor      tracked-definition-snapshot--failure
    :type          (option condition)
    :documentation "The error that prevented reading the tracked source, if any."))
  (:documentation
   "Tracked definitions read once for a batch of lookups that leaves source unchanged."))

(defvar *tracked-definition-snapshot* nil
  "The TRACKED-DEFINITION-SNAPSHOT of the batch lookup in progress, or NIL.")

(defmacro with-tracked-definition-snapshot ((configuration) &body body)
  "Evaluate BODY while tracked definition lookups read CONFIGURATION's source once.

CONFIGURATION is evaluated once before BODY. An enclosing snapshot of the same
source root is reused. BODY must not edit tracked source, or later lookups in it
see the source as it was when first read."
  `(call-with-tracked-definition-snapshot ,configuration (lambda () ,@body)))

(-> call-with-tracked-definition-snapshot (configuration function) t)
(defun call-with-tracked-definition-snapshot (configuration function)
  "Call FUNCTION with one tracked definition snapshot of CONFIGURATION's source root."
  (let ((source-root (config :source-root configuration))
        (snapshot    *tracked-definition-snapshot*))
    (if (and snapshot
             (uiop:pathname-equal (tracked-definition-snapshot-source-root snapshot)
                                  source-root))
        (funcall function)
        (let ((*tracked-definition-snapshot*
                (make-instance 'tracked-definition-snapshot
                               :source-root source-root)))
          (funcall function)))))

(-> self-source--tracked-definitions (list pathname &key (:path-prefix string)) list)
(defun self-source--tracked-definitions (definitions root &key (path-prefix ""))
  "Present indexed DEFINITIONS using ROOT and Autolith's PATH-PREFIX."
  (loop for definition in definitions
        collect (make-instance 'tracked-definition
                               :relative-pathname
                               (format nil "~A~A" path-prefix
                                       (enough-namestring
                                        (surgeon:source-definition-pathname definition) root))
                               :definition definition)))

(-> self-source--definitions
    (list &key (:root pathname) (:package package) (:name t) (:path-prefix string))
    list)
(defun self-source--definitions (pathnames &key root package name (path-prefix ""))
  "Return NAME's definitions read from PATHNAMES relative to ROOT in PACKAGE."
  (self-source--tracked-definitions
   (gethash name (surgeon:source-definition-index pathnames :package package :name name))
   root :path-prefix path-prefix))

(-> tracked-definition-snapshot--definitions
    (tracked-definition-snapshot configuration t)
    list)
(defun tracked-definition-snapshot--definitions (snapshot configuration name)
  "Return NAME's tracked definitions from SNAPSHOT, reading the source on first use.

A failed read is remembered and signaled again for every later lookup."
  (when-let ((failure (tracked-definition-snapshot--failure snapshot)))
    (error failure))
  (unless (tracked-definition-snapshot--table snapshot)
    (handler-case
        (multiple-value-bind (pathnames scan-root)
            (self--tracked-source-pathnames configuration)
          (setf (tracked-definition-snapshot--scan-root snapshot) scan-root
                (tracked-definition-snapshot--table snapshot)
                (surgeon:source-definition-index pathnames :package (find-package '#:autolith))))
      (error (condition)
        (setf (tracked-definition-snapshot--failure snapshot) condition)
        (error condition))))
  (self-source--tracked-definitions (gethash name (tracked-definition-snapshot--table snapshot))
                                    (tracked-definition-snapshot--scan-root snapshot)))

(-> self-source--dependency-system (package (option string)) (option t))
(defun self-source--dependency-system (package requested-name)
  "Return the direct Autolith dependency selected by PACKAGE or REQUESTED-NAME."
  (block nil
    (let* ((name
             (if (non-empty-string-p requested-name)
                 requested-name
                 (string-downcase (package-name package))))
           (dependencies
              (surgeon:asdf-direct-dependency-names (asdf:find-system '#:autolith))))
      (unless (member name dependencies :test #'string-equal)
        (when (non-empty-string-p requested-name)
          (error 'source-mutation-error
                 :message
                 (format nil "~S is not a direct Autolith ASDF dependency."
                         requested-name)
                 :tool-name "lisp.source"
                 :pathname  nil))
        (return nil))
      (or (asdf:find-system name nil)
          (error 'source-mutation-error
                 :message   (format nil "ASDF cannot locate dependency ~S." name)
                 :tool-name "lisp.source"
                 :pathname  nil)))))

(-> self-source--declared-pathnames (asdf:component) list)
(defun self-source--declared-pathnames (component)
  "Return the paths of enabled Lisp components, including missing files."
  (let ((feature (asdf/component:component-if-feature component)))
    (cond
      ((and feature (not (uiop:featurep feature)))
       nil)
      ((typep component 'asdf:cl-source-file)
       (list (asdf:component-pathname component)))
      ((typep component 'asdf:module)
       (mapcan #'self-source--declared-pathnames (asdf:component-children component))))))

(-> self-source--system-definitions (asdf:system list package &key (:name t)) list)
(defun self-source--system-definitions (system pathnames package &key name)
  "Return definitions of NAME from PATHNAMES in SYSTEM."
  (self-source--definitions pathnames
                            :root        (asdf:system-source-directory system)
                            :package     package
                            :name        name
                            :path-prefix (format nil "~A:" (asdf:component-name system))))

(-> self-dependency-definitions
    (symbol package &key (:system-name (option string)))
    list)
(defun self-dependency-definitions (symbol package &key system-name)
  "Return SYMBOL definitions from one direct, loaded Autolith dependency."
  (when-let ((system (self-source--dependency-system package system-name)))
    (self-source--system-definitions system (surgeon:asdf-source-pathnames system)
                                     package :name symbol)))

(-> self-source--dependency-family-definitions (t package) list)
(defun self-source--dependency-family-definitions (name package)
  "Return definitions of NAME from the loaded ASDF systems of PACKAGE.

Match the primary system name to PACKAGE. Read every enabled Lisp file in
that family so a missing file signals an error rather than hiding a definition."
  (let ((primary (string-downcase (package-name package))))
    (loop for system-name in (asdf:already-loaded-systems)
          when (string= primary (asdf:primary-system-name system-name))
            append (let ((system (asdf:find-system system-name)))
                     (self-source--system-definitions
                      system (self-source--declared-pathnames system) package :name name)))))

(-> self-source--component-relative-pathname ((option pathname) (option pathname)) pathname)
(defun self-source--component-relative-pathname (pathname system-root)
  "Return PATHNAME relative to SYSTEM-ROOT or signal SOURCE-MUTATION-ERROR."
  (let ((relative (and pathname system-root (uiop:subpathp pathname system-root))))
    (unless (and relative
                 (not (intersection (pathname-directory relative) '(:up :back))))
      (error 'source-mutation-error
             :message   (format nil "The ASDF source path ~A is outside the system root ~A."
                                pathname system-root)
             :tool-name "lisp.source"
             :pathname  pathname))
    relative))

(-> self-source--withheld-files () list)
(defun self-source--withheld-files ()
  "Return the relative paths of source files that are unavailable in this image.

Paths are relative to the ASDF system that declares each file. A file shared
with a loaded system is available if that system loads it."
  (let* ((loaded    (asdf:already-loaded-systems))
         (systems   (loop for name in (asdf:registered-systems)
                          when (or (string= name "autolith")
                                   (uiop:string-prefix-p "autolith/" name))
                            collect (asdf:registered-system name)))
         (available (loop for system in systems
                          when (member (asdf:component-name system) loaded :test #'string-equal)
                            append (surgeon:asdf-source-pathnames system))))
    (labels ((collect (component system-root withheld-p)
               "Return the relative paths of withheld files below COMPONENT."
               (let* ((feature    (asdf/component:component-if-feature component))
                      (withheld-p (or withheld-p
                                      (and feature (not (uiop:featurep feature))))))
                 (cond
                   ((typep component 'asdf:module)
                    (mapcan (lambda (child) (collect child system-root withheld-p))
                            (asdf:component-children component)))
                   ((and (typep component 'asdf:cl-source-file) withheld-p)
                    (let ((pathname (asdf:component-pathname component)))
                      (unless (member pathname available :test #'uiop:pathname-equal)
                        (list (self-source--component-relative-pathname pathname system-root)))))
                   (t
                    nil)))))
      (remove-duplicates
       (mapcan (lambda (system)
                 (collect system (asdf:component-pathname system)
                          (not (member (asdf:component-name system) loaded
                                       :test #'string-equal))))
               systems)
       :test #'uiop:pathname-equal))))

(-> self-tracked-definitions (configuration t) list)
(defun self-tracked-definitions (configuration name)
  "Return complete tracked top-level definitions whose original name is NAME.

Files belonging only to unloaded optional systems or withheld features are left out.
Inside WITH-TRACKED-DEFINITION-SNAPSHOT the source is read once for all lookups."
  (let ((snapshot *tracked-definition-snapshot*))
    (if (and snapshot
             (uiop:pathname-equal (tracked-definition-snapshot-source-root snapshot)
                                  (config :source-root configuration)))
        (tracked-definition-snapshot--definitions snapshot configuration name)
        (multiple-value-bind (pathnames scan-root)
            (self--tracked-source-pathnames configuration)
          (self-source--definitions pathnames
                                    :root    scan-root
                                    :package (find-package '#:autolith)
                                    :name    name)))))

(-> self--tracked-source-pathnames (configuration) (values list pathname))
(defun self--tracked-source-pathnames (configuration)
  "Return the tracked src/ files and the scan root for CONFIGURATION.

Use the existing directory pathname as the scan root if available. Otherwise
use the configured source root. Exclude files that belong only to unloaded
optional systems or withheld features."
  (let* ((source-root (config :source-root configuration))
         (scan-root   (or (uiop:directory-exists-p source-root) source-root))
         (withheld    (self-source--withheld-files)))
    (values (remove-if (lambda (pathname)
                         (member (self-source--component-relative-pathname pathname scan-root)
                                 withheld :test #'uiop:pathname-equal))
                       (source-lisp-pathnames (merge-pathnames "src/" scan-root)))
            scan-root)))

(-> self-tracked-definition (configuration list) (option tracked-definition))
(defun self-tracked-definition (configuration definition)
  "Return the definition with the same key from Autolith or a loaded dependency."
  (let ((key  (definition-key definition))
        (name (second definition)))
    (flet ((find-match (definitions)
             "Return the definition whose key is KEY."
             (loop for tracked in definitions
                   when (string= (surgeon:source-definition-key (tracked-definition--definition tracked)) key)
                     return tracked)))
      (or (find-match (self-tracked-definitions configuration name))
          (when-let ((home (symbol-package (definition-name-symbol name))))
            (unless (eq home (find-package '#:autolith))
              (find-match (self-source--dependency-family-definitions name home))))))))

(-> self-tracked-definition-source (configuration list) (option string))
(defun self-tracked-definition-source (configuration definition)
  "Return the source of the tracked definition with the same key, if found."
  (let ((tracked (self-tracked-definition configuration definition)))
    (and tracked (tracked-definition-source tracked))))

(-> self-render-tracked-definitions (list symbol) string)
(defun self-render-tracked-definitions (definitions symbol)
  "Render complete DEFINITIONS for model inspection of SYMBOL."
  (unless definitions
    (error 'source-mutation-error
           :message   (format nil "No tracked top-level definition names ~S." symbol)
           :tool-name "lisp.source"
           :pathname  nil))
  (with-output-to-string (stream)
    (loop for definition in definitions
          for first-p = t then nil
          unless first-p
            do (format stream "~%~%")
          do (format stream
                     "~A~%~A"
                     (tracked-definition-relative-pathname definition)
                     (tracked-definition-source definition)))))

(defmethod lisp-source-active-image
    ((context tool-context) (arguments hash-table))
  "Return active-image source definitions selected by ARGUMENTS."
  (let* ((package
           (self-resolve-package (tool-argument arguments "package")))
         (symbol (self-resolve-symbol
                  (tool-argument arguments "name" :required t)
                  :package package))
         (tracked-definitions
           (self-tracked-definitions
            (tool-context-configuration context)
            symbol))
         (dependency-definitions
           (unless tracked-definitions
             (self-dependency-definitions
              symbol
              (or (symbol-package symbol) package)
              :system-name (tool-argument arguments "system")))))
    (cond
      (tracked-definitions
       (tool-success
        (self-render-tracked-definitions tracked-definitions symbol)))
      (dependency-definitions
       (tool-success
        (self-render-tracked-definitions dependency-definitions symbol)))
      ((non-empty-string-p (tool-argument arguments "system"))
       (tool-success
        (self-render-tracked-definitions dependency-definitions symbol)))
      ((not (symbol-defined-p symbol))
       (error 'tool-error
              :message
              (format nil "~S has no function, variable, class, or type definition in the active image.~A Find the exact name with lisp.apropos or search.content instead of guessing."
                      symbol
                      (self-symbol-suggestion-text (symbol-name symbol)
                                                   :package package))
              :tool-name "lisp.source"))
      (t
       (multiple-value-bind (values output)
           (handler-case
               (worker-source (write-to-string symbol :readably t)
                              (tool-argument arguments "kind"))
             (worker-error (condition)
               (error 'tool-error
                      :message   (format nil "~S: ~A"
                                         symbol
                                         (autolith-error-message condition))
                      :tool-name "lisp.source")))
         (declare (ignore values))
         (tool-success output))))))
