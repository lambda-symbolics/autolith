(in-package #:autolith)

;;;; -- Application Command Protocol Tests --

(-> application-command-tests--command
    (&key (:definition-name symbol) (:name string) (:aliases list)
          (:busy-behavior keyword) (:terminal-behavior keyword)
          (:handler function))
    application-command)
(defun application-command-tests--command
    (&key definition-name name aliases (busy-behavior ':inspect)
          (terminal-behavior ':shared)
          (handler (lambda (application)
                     (declare (ignore application))
                     ':continue)))
  "Return one complete command fixture with the supplied policy."
  (application-command-create
   :definition-name   definition-name
   :name              name
   :aliases           aliases
   :argument          nil
   :description       "test command"
   :tip               "exists for command protocol tests."
   :busy-behavior     busy-behavior
   :terminal-behavior terminal-behavior
   :handler           handler))

(-> application-command-tests--invocation (list) application-command-invocation)
(defun application-command-tests--invocation (form)
  "Construct a native command invocation from literal FORM values."
  (application-operation--command-invocation
   (application-command-find (string-downcase (string (first form))))
   (rest form)))

(defvar *application-command-tests-semantic-call* nil
  "The arguments observed by the semantic command protocol fixture.")

(defvar *application-command-tests-interactive-p* nil
  "Whether the semantic command fixture observed interactive command context.")

(-> application-command-tests--macroexpand-error-p (list) boolean)
(defun application-command-tests--macroexpand-error-p (form)
  "Return true when macroexpanding FORM signals an error."
  (handler-case
      (progn
        (macroexpand-1 form)
        nil)
    (error ()
      t)))

(-> test-application-command-defining-form () null)
(defun test-application-command-defining-form ()
  "Test literal command metadata and handler declarations fail closed."
  (let ((snapshot (application-command--registry-snapshot)))
    (dolist
        (form
         '((define-application-command application-command-tests--missing-tip
               (:name              "missing-tip"
                :argument          nil
                :description       "missing tip"
                :busy-behavior     :inspect
                :terminal-behavior :shared)
               (application)
             (declare (ignore application))
             :continue)
           (define-application-command application-command-tests--blank-tip
               (:name              "blank-tip"
                :argument          nil
                :description       "blank tip"
                :tip               "   "
                :busy-behavior     :inspect
                :terminal-behavior :shared)
               (application)
             (declare (ignore application))
             :continue)
           (define-application-command application-command-tests--bad-busy
               (:name              "bad-busy"
                :argument          nil
                :description       "bad busy policy"
                :tip               "has invalid policy."
                :busy-behavior     :immediate
                :terminal-behavior :shared)
               (application)
             (declare (ignore application))
             :continue)
           (define-application-command application-command-tests--bad-terminal
               (:name              "bad-terminal"
                :argument          nil
                :description       "bad terminal policy"
                :tip               "has invalid policy."
                :busy-behavior     :inspect
                :terminal-behavior :sometimes)
               (application)
             (declare (ignore application))
             :continue)
           (define-application-command :keyword-definition
               (:name              "keyword"
                :argument          nil
                :description       "keyword identity"
                :tip               "has invalid identity."
                :busy-behavior     :inspect
                :terminal-behavior :shared)
               (application)
             (declare (ignore application))
             :continue)
           (define-application-command application-command-tests--zero-argument-options
               (:name              "zero-argument-options"
                :description       "static options without a value parameter"
                :tip               "tests the positional parameter requirement."
                :busy-behavior     :inspect
                :terminal-behavior :shared
                :static-options    ("on" "off"))
               (application)
             (declare (ignore application))
             :continue)
           (define-application-command application-command-tests--duplicate-options
               (:name              "duplicate-options"
                :argument          "[on|off]"
                :description       "duplicated finite options"
                :tip               "has duplicated option metadata."
                :busy-behavior     :inspect
                :terminal-behavior :shared
                :static-options    ("on" "off"))
               (application &optional value)
             (declare (ignore application value))
             :continue)))
      (test-assert
       (application-command-tests--macroexpand-error-p form)
       "invalid command metadata fails during macro expansion"))
    (dolist (options '((t t) (nil nil) (t :on) (nil "off") (ordinary-symbol)))
      (test-assert
       (application-command-tests--macroexpand-error-p
        `(define-application-command application-command-tests--invalid-options
             (:name           "invalid-options"
              :description "invalid finite choices" :tip "tests finite option validation."
              :busy-behavior :inspect :terminal-behavior :shared
              :static-options ,options)
             (application value)
           (declare (ignore application value))
           :continue))
       "finite choices reject ambiguous spellings and non-literal symbols"))
    (test-assert
     (equal snapshot (application-command--registry-snapshot))
     "macro expansion never mutates the live command registry"))
  (test-assert
   (handler-case
       (progn
         (application-command-create
          :definition-name   'application-command-tests--invalid-static-constructor
          :name              "invalid-static-constructor"
          :aliases           nil
          :description       "invalid static constructor"
          :tip               "tests constructor validation."
          :busy-behavior     ':inspect
          :terminal-behavior ':shared
          :lambda-list       '()
          :static-options    '("on" "off")
          :handler           (lambda (application)
                               (declare (ignore application))
                               ':continue))
         nil)
     (configuration-error ()
       t))
   "programmatic construction enforces the finite-option arity invariant")
  nil)

(-> test-application-command-semantic-calls () null)
(defun test-application-command-semantic-calls ()
  "Test ordinary lambda-list and native Lisp semantics for commands."
  (application-command-tests--native-arguments)
  (let ((snapshot (application-command--registry-snapshot)))
    (unwind-protect
         (progn
           (eval
              '(define-application-command application-command-tests--semantic
                   (:name              "semantic"
                    :argument          "REQUIRED [OPTIONAL]"
                    :description       "exercise semantic command arguments"
                    :tip               "exists for semantic argument tests."
                    :busy-behavior     :inspect
                    :terminal-behavior :exclusive-without-arguments)
                   (application required &optional (optional "default"))
                (declare (ignore application))
                (setf *application-command-tests-semantic-call*
                      (list required optional)
                      *application-command-tests-interactive-p*
                      *application-command-interactive-p*)
                :continue))
           (let ((command (application-command-find "semantic")))
             (test-assert
              (and command
                   (equal (application-command-lambda-list command)
                          '(required &optional (optional "default"))))
              "command derives its contract from the handler lambda list")
             (let ((invocation
                     (application-operation--command-invocation command nil)))
               (test-assert
                (and (zerop
                      (application-command-invocation-supplied-argument-count
                       invocation))
                     (eq (application-command-busy-action command invocation)
                         ':apply-interactive)
                     (application-command-terminal-owner-p command invocation))
                "canonical calls without arguments retain argument-free policy"))
             (dolist (argument '(nil ""))
               (let ((invocation
                       (application-operation--command-invocation
                        command (list argument))))
                 (test-assert
                  (and (= 1
                          (application-command-invocation-supplied-argument-count
                           invocation))
                       (equal (application-command-invocation-arguments invocation)
                              (list argument))
                       (eq (application-command-busy-action command invocation)
                           ':apply)
                       (not
                        (application-command-terminal-owner-p command invocation)))
                  "canonical explicit NIL and empty strings count as supplied")))
             (dolist (argument '("alpha beta" "C:\\temp\\new file" "a\"b"))
               (let ((evaluation
                       (application-lisp-evaluate
                        (format nil "(semantic ~S)" argument)
                        :application (make-instance 'application))))
                 (test-assert
                  (and (eq (application-lisp-evaluation-status evaluation) ':ok)
                       (equal *application-command-tests-semantic-call*
                              (list argument "default")))
                  "native Lisp strings reach the canonical command handler")))
             (test-assert
              (not *application-command-tests-interactive-p*)
              "direct command execution is noninteractive by default")
             (multiple-value-bind (application root terminal tool)
                 (application-operation-tests--application)
               (declare (ignore terminal tool))
               (unwind-protect
                    (test-assert
                     (and (eq (application-run-lisp-input
                               application "(semantic \"interactive\")")
                              ':continue)
                          *application-command-tests-interactive-p*
                          (equal *application-command-tests-semantic-call*
                                 '("interactive" "default")))
                     "native prompt dispatch enables interactive command context")
                 (tool-registry-close-runtime-state (application-tool-registry application))
                 (platform-delete-directory-tree
                  *platform* root :validate t :if-does-not-exist ':ignore)))
            (let ((invocation
                    (make-instance
                     'application-command-invocation
                     :input                   "(semantic nil nil)"
                     :name                    "semantic"
                     :remainder               "nil nil"
                     :argument                "nil"
                     :arguments               '(nil nil)
                     :supplied-argument-count 2
                     :command                 command)))
              (application-command-execute command nil invocation)
              (test-assert
               (equal *application-command-tests-semantic-call* '(nil nil))
               "explicit NIL arguments remain explicitly supplied"))
            (test-assert
             (handler-case
                 (progn
                   (application-command-execute
                    command nil
                    (application-operation--command-invocation command nil))
                   nil)
               (program-error (condition)
                 (null (find-restart 'supply-arguments condition))))
             "noninteractive omission signals PROGRAM-ERROR without prompting")
            (let ((restart-seen-p                      nil)
                  (*application-command-interactive-p* t))
              (handler-bind
                  ((program-error
                     (lambda (condition)
                       (let ((restart
                               (find-restart 'supply-arguments condition)))
                         (setf restart-seen-p (not (null restart)))
                         (when restart
                           (invoke-restart restart "recovered" nil))))))
                (application-command-execute
                 command nil
                 (application-operation--command-invocation command nil)))
              (test-assert
               (and restart-seen-p
                    (equal *application-command-tests-semantic-call*
                           '("recovered" nil)))
               "interactive arity recovery retries with replacement arguments"))))
      (application-command--registry-restore snapshot)))
  nil)

(-> test-application-command-registry () null)
(defun test-application-command-registry ()
  "Test ordered replacement, layering, aliases, and collision atomicity."
  (let ((snapshot (application-command--registry-snapshot)))
    (unwind-protect
         (progn
           (application-command--registry-restore nil)
           (let* ((alpha
                    (application-command-tests--command
                     :definition-name
                     'application-command-tests--alpha
                     :name    "alpha"
                     :aliases '("a")))
                  (beta
                    (application-command-tests--command
                     :definition-name
                     'application-command-tests--beta
                     :name    "beta"
                     :aliases nil))
                  (renamed
                    (application-command-tests--command
                     :definition-name
                     'application-command-tests--alpha
                     :name    "renamed"
                     :aliases '("r"))))
             (register-application-command alpha :source ':runtime)
             (register-application-command beta :source ':runtime)
             (register-application-command renamed :source ':runtime)
             (test-assert
              (equal (mapcar #'application-command-name
                             (application-command-list))
                     '("renamed" "beta"))
              "redefining one command preserves its registry position")
             (test-assert
              (and (null (application-command-find "alpha"))
                   (null (application-command-find "a"))
                   (eq (application-command-find "R") renamed))
              "renaming a command removes stale names and resolves aliases")
             (let ((shadow
                     (application-command-tests--command
                      :definition-name
                      'application-command-tests--shadow
                      :name    "renamed"
                      :aliases '("layered-command"))))
               (register-application-command shadow :source ':user)
               (test-assert
                (eq (application-command-find "renamed") shadow)
                "a later layer shadows the same canonical command")
               (unregister-application-command
                'application-command-tests--shadow
                :source ':user)
               (test-assert
                (eq (application-command-find "renamed") renamed)
                "removing a layer reveals the preceding command"))
             (let* ((before (application-command--registry-snapshot))
                    (collision
                      (application-command-tests--command
                       :definition-name
                       'application-command-tests--collision
                       :name    "collision"
                       :aliases '("beta"))))
               (test-assert
                (handler-case
                    (progn
                      (register-application-command
                       collision
                       :source ':runtime)
                      nil)
                  (configuration-error ()
                    t))
                "an effective alias collision is rejected")
               (test-assert
                (equal before (application-command--registry-snapshot))
                "a rejected collision leaves every registry projection unchanged"))))
      (application-command--registry-restore snapshot)))
  nil)

(-> test-application-command-policies () null)
(defun test-application-command-policies ()
  "Test structured invocations and invocation-sensitive command policies."
  (let ((snapshot (application-command--registry-snapshot)))
    (unwind-protect
         (progn
           (application-command--registry-restore nil)
           (dolist
               (command
                (list
                 (application-command-tests--command
                   :definition-name 'application-command-tests--peek
                   :name            "peek"
                   :aliases         '("i")
                  :busy-behavior    ':inspect)
                 (application-command-tests--command
                  :definition-name   'application-command-tests--picker
                  :name              "picker"
                  :aliases           nil
                  :busy-behavior     ':apply
                  :terminal-behavior ':exclusive)
                 (application-command-tests--command
                  :definition-name   'application-command-tests--conditional
                  :name              "conditional"
                  :aliases           nil
                  :busy-behavior     ':execute
                  :terminal-behavior ':exclusive-without-arguments)))
             (register-application-command command :source ':runtime))
           (let* ((inspection               (application-command-tests--invocation '(i)))
                  (inspection-with-argument (application-command-tests--invocation '(peek "alpha" "beta")))
                  (picker                   (application-command-tests--invocation '(picker)))
                  (conditional              (application-command-tests--invocation '(conditional "value"))))
             (test-assert
              (and (string= (application-command-invocation-name inspection) "peek")
                   (eq (application-command-invocation-command inspection)
                       (application-command-find "I"))
                   (equal (application-command-invocation-arguments
                           inspection-with-argument)
                          '("alpha" "beta")))
              "native invocations resolve aliases and preserve their arguments")
            (test-assert
             (and
              (eq (application-command-busy-action
                   (application-command-invocation-command inspection)
                   inspection)
                  ':execute)
              (eq (application-command-busy-action
                   (application-command-invocation-command
                    inspection-with-argument)
                   inspection-with-argument)
                  ':apply)
              (eq (application-command-busy-action
                   (application-command-invocation-command picker)
                   picker)
                  ':apply-interactive)
              (eq (application-command-busy-action
                   (application-command-invocation-command conditional)
                   conditional)
                  ':execute))
             "busy behavior is declared by the command and refined by invocation")
            (test-assert
             (and
              (application-command-terminal-owner-p
                (application-command-invocation-command picker)
                picker)
              (not
               (application-command-terminal-owner-p
                (application-command-invocation-command conditional)
                conditional)))
             "terminal ownership follows each command's declared policy")))
      (application-command--registry-restore snapshot)))
  nil)

(-> test-built-in-application-command-policies () null)
(defun test-built-in-application-command-policies ()
  "Test representative built-ins follow active-turn and terminal policy."
  (dolist
      (case
       '(((help) :execute)
         ((cwd "/tmp") :apply)
         ((cwd) :execute)
         ((model "gpt-5.6-sol") :apply)
         ((exit) :execute)
         ((fix-skipped-definitions) :apply)
         ((vault-restore) :execute)
         ((vault-discard) :execute)))
    (destructuring-bind (form expected) case
      (let* ((invocation (application-command-tests--invocation form))
             (command    (application-command-invocation-command invocation)))
        (test-assert
         (eq (application-command-busy-action command invocation) expected)
         (format nil "~S has active-turn behavior ~S" form expected)))))
  (dolist
      (case
       '(((model) t)
         ((effort "high") nil)
         ((open "K-8vQ2mp") nil)
         ((compact) nil)
         ((exit) nil)))
    (destructuring-bind (form expected) case
      (let* ((invocation (application-command-tests--invocation form))
             (command    (application-command-invocation-command invocation)))
        (test-assert
         (eq (not
              (null
               (application-command-terminal-owner-p command invocation)))
             expected)
         (format nil "~S has terminal ownership ~S" form expected)))))
  nil)

(-> test-built-in-application-command-calls () null)
(defun test-built-in-application-command-calls ()
  "Test that built-ins accept native arguments without implicit picker calls."
  (let ((command (application-command-find "ste")))
    (test-assert
     (equal (application-command-static-options command) '(t nil))
     "finite command options retain native boolean values"))
  (dolist (objective '("fix argument mismatches without crashing the application"
                       "Fix the \"widget="))
    (let ((invocation
            (application-command-tests--invocation `(goal ,objective))))
      (test-assert
       (equal (application-command-invocation-arguments invocation)
              (list objective))
       "native command arguments preserve complete strings")))
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (application   (make-instance 'application :configuration configuration)))
    (unwind-protect
         (test-call-with-function-replacements
          (list
           (list 'application-present
                 (lambda (candidate entry)
                   (declare (ignore candidate entry))
                   t)))
          (lambda ()
             (dolist (name '("cwd" "ste" "hurry-up" "papercut" "papercut-close"))
               (test-assert
                (null (application-operation-call application name))
                (format nil "(~A) accepts its omitted optional argument" name)))))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  (dolist (form '((mcp :refresh :typo) (permissions :auto :garbage)))
    (test-assert
     (handler-case
         (let* ((invocation (application-command-tests--invocation form))
                (command    (application-command-invocation-command invocation)))
           (application-command-execute command nil invocation)
           nil)
      (configuration-error () t))
     (format nil "~S rejects excess arguments before handler effects" form)))
  (test-assert
   (eq (application-lisp-evaluation-status
        (application-lisp-evaluate "(cwd \"unfinished)"
                                   :application (make-instance 'application)))
     ':aborted)
   "native Lisp rejects unterminated string arguments")
  (let ((application (make-instance 'application)))
    (test-assert
     (handler-case
         (progn
           (funcall (application-command-handler (application-command-find "help"))
                    application ':extra ':more)
           nil)
       (program-error ()
         t))
     "a built-in rejects arguments beyond its optional Lisp parameter")
    (let ((*application-command-interactive-p* t))
      (test-assert
       (eq (application--builtin-model-command application nil) ':continue)
       "an explicit NIL optional argument never invokes its picker")))
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration :identifier "built-in-calls"))
           (application  (make-instance 'application :configuration configuration
                                                     :conversation  conversation)))
      (let ((*application-command-interactive-p* nil))
        (test-assert
         (eq (application--builtin-open-command application) ':continue)
         "noninteractive omission does not open a channel picker"))))
  nil)

(-> test-rename-command () null)
(defun test-rename-command ()
  "Test (rename) naming this channel's agent or a designated participant for @mentions."
  (multiple-value-bind (application root terminal tool)
      (application-operation-tests--application)
    (declare (ignore terminal tool))
    (unwind-protect
         (let ((presented nil))
           (conversation-append-user-message (application-conversation application) "stay")
           (test-call-with-function-replacements
            (list (list 'application-present
                        (lambda (candidate entry &key identifier)
                          (declare (ignore candidate identifier))
                          (push entry presented))))
            (lambda ()
              (application--builtin-rename-command application "helper")
              (test-assert (search "is now @helper" (test-terminal-row-text (first presented)))
                           "without a target the channel's agent is renamed")
              (application--builtin-rename-command application "helper" "worker")
              (test-assert (search "@helper is now @worker" (test-terminal-row-text (first presented)))
                           "a participant is designated by its name")
              (application--builtin-rename-command application "user" "lukas")
              (test-assert (search "@user is now @lukas" (test-terminal-row-text (first presented)))
                           "the person can take a name too")
              (test-assert (handler-case
                               (progn (application--builtin-rename-command application "bad name")
                                      nil)
                             (world-error () t))
                           "a name that no @mention could use is refused")
              (test-assert (handler-case
                               (progn (application--builtin-rename-command application "nobody" "x")
                                      nil)
                             (world-error () t))
                           "an unknown participant is refused"))))
      (tool-registry-close-runtime-state (application-tool-registry application))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-channel-id-command () null)
(defun test-channel-id-command ()
  "Test (channel-id) shows the current channel's ID and yields it to a Lisp caller."
  (multiple-value-bind (application root terminal tool)
      (application-operation-tests--application)
    (declare (ignore terminal tool))
    (unwind-protect
         (let ((identifier (conversation-identifier (application-conversation application)))
               (presented  nil))
           (test-call-with-function-replacements
            (list (list 'application-present
                        (lambda (candidate entry &key identifier)
                          (declare (ignore candidate identifier))
                          (push entry presented))))
            (lambda ()
              (test-assert (equal (application-operation-call application "channel-id") identifier)
                           "a Lisp call of the command returns the channel's identifier")
              (test-assert (search (conversation-identifier-display identifier)
                                   (test-terminal-row-text (first presented)))
                           "the transcript shows the identifier in its display form"))))
      (tool-registry-close-runtime-state (application-tool-registry application))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-call-with-typed-control-application (function) null)
(defun test-call-with-typed-control-application (function)
  "Call FUNCTION with an isolated public-operation application and observed service actions."
  (multiple-value-bind (application root terminal tool)
      (application-operation-tests--application)
    (declare (ignore terminal tool))
    (let ((observations (list nil)))
      (unwind-protect
          (with-test-environment (("AUTOLITH_CODEX_FAST_MODE" nil))
            (test-call-with-function-replacements
             (list
              (list 'application-present
                    (lambda (candidate entry &key group)
                      (declare (ignore candidate entry group)) t))
              (list 'application-reset-history-pagination
                    (lambda (candidate) (declare (ignore candidate)) nil))
              (list 'application--install-configuration
                    (lambda (candidate replacement &key conversation)
                      (declare (ignore conversation))
                      (setf (application-configuration candidate) replacement)))
              (list 'slynk-start
                    (lambda (configuration)
                      (declare (ignore configuration))
                      (push ':start (first observations))))
              (list 'slynk-stop (lambda () (push ':stop (first observations))))
              (list 'slynk-status (lambda () (list :state ':stopped)))
              (list 'mcp-tool-registry-refresh
                    (lambda (registry)
                      (declare (ignore registry))
                      (push ':refresh (first observations))))
              (list 'application-reload-mcp
                    (lambda (candidate)
                      (declare (ignore candidate))
                      (push ':reload (first observations))
                      (values nil nil))))
             (lambda () (funcall function application root observations))))
        (tool-registry-close-runtime-state (application-tool-registry application))
        (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist
                                        ':ignore))))
  nil)

(-> test-application-typed-boolean-controls () null)
(defun test-application-typed-boolean-controls ()
  "Test completed boolean calls, query defaults, and invalid native controls."
  (test-call-with-typed-control-application
   (lambda (application root observations)
     (declare (ignore root observations))
     (let ((configuration (application-configuration application))
           (entries       (application-operation-completion-entries application))
           (*read-eval*   nil))
       (dolist
           (case
            '(("ste" :simple-technical-english-p) ("hurry-up" :hurry-up-p)))
         (destructuring-bind (name setting) case
           (let* ((completions
                    (remove-if-not
                     (lambda (entry) (equal (getf entry :primary) (format nil "(~A" name)))
                     entries))
                  (forms (mapcar (lambda (entry) (read-from-string (getf entry :name)))
                                 completions))
                  (boolean-completions
                    (remove-if-not
                     (lambda (entry)
                       (typep (second (read-from-string (getf entry :name))) 'boolean))
                     completions))
                  (hint  (application-operation-completion-argument
                          (application-operation-find application name)))
                  (hint-values
                    (mapcar #'read-from-string
                            (uiop:split-string (string-trim '(#\[ #\] #\)) hint)
                                               :separator "|"))))
             (test-assert
              (equal (mapcar (lambda (entry) (second (read-from-string (getf entry :name))))
                             boolean-completions)
                     '(t nil))
              (format nil "~A completes both native boolean values" name))
             (test-assert (equal hint-values (mapcar #'second forms))
                          "native argument hints advertise the completed native values")
             (dolist (entry boolean-completions)
               (let* ((source     (getf entry :name))
                      (value      (second (read-from-string source)))
                      (evaluation (application-lisp-evaluate source :application application)))
                 (test-assert
                  (and (eq (application-lisp-evaluation-status evaluation) ':ok)
                       (eq (config setting configuration) value))
                  (format nil "completed ~A evaluates and applies its boolean value" source)))))
           (dolist (value '(t nil :on :off))
             (application-operation-call application name value)
             (test-assert
              (eq (config setting configuration) (not (null (member value '(t :on)))))
              (format nil "~A applies the native boolean ~S" name value)))
           (application-operation-call application name t)
           (let ((saved
                   (uiop/stream:read-file-string
                    (configuration-preferences-path configuration))))
              (let ((receipts 0))
                (test-call-with-function-replacements
                 (list (list 'application-present
                             (lambda (candidate entry)
                               (declare (ignore candidate entry))
                               (incf receipts))))
                 (lambda ()
                   (application-operation-call application name)
                   (test-assert (= receipts 1) "an omitted boolean action reports once")
                   (application-operation-call application name ':status)
                   (test-assert (= receipts 2) "explicit boolean status reports once"))))
             (dolist (invalid '("on" 42 :unknown))
               (test-assert
                (handler-case
                    (progn (application-operation-call application name invalid) nil)
                  (configuration-error () t))
                (format nil "~A rejects non-native control ~S" name invalid)))
             (test-assert
              (and (eq (config setting configuration) t)
                   (string= saved
                            (uiop/stream:read-file-string
                             (configuration-preferences-path configuration))))
              "status and invalid controls do not change state or preferences")))))))
  nil)

(-> test-application-authentication-command () null)
(defun test-application-authentication-command ()
  "Test that sign-in saves the API key without including it in interaction events or receipts."
  (with-test-configuration (configuration)
    (let* ((application (make-instance 'application :configuration configuration))
           (hub         (application-client-hub application))
           (principal   "owner")
           (connection  (make-world-mux-connection :capabilities '(:interactions :protected-interactions)))
           (route       (make-world-mux-route :connection connection :principal principal
                                             :topics *application-interaction-topics*))
           (other       (make-world-mux-route :connection connection :principal principal
                                             :topics *application-interaction-topics*))
           (fixture-key "synthetic-form-key")
           (await       (symbol-function 'application-interaction-await))
           (published   nil)
           (presented   nil)
           (picked-p    nil)
           (receipt     nil))
      (flet ((answer (route descriptor &key action (value ':null))
               "Answer the advertised revision from ROUTE."
               (application-interaction-answer application principal
                                               :route          route
                                               :interaction-id (getf descriptor :id)
                                               :revision       (getf descriptor :revision)
                                               :action         action
                                               :value          value)))
        (test-call-with-function-replacements
         (list
          (list 'world-mux-route-publish
                (lambda (target topic &key cursor data operation-id)
                  (declare (ignore operation-id))
                  (push (list target topic cursor data) published)
                  t))
          (list 'application-interaction-await
                (lambda (interaction)
                  (let ((descriptor (application-interaction-descriptor interaction)))
                    (ecase (getf descriptor :kind)
                      (:picker
                         (let* ((choice (find "openai-api" (getf (getf descriptor :content) :choices)
                                              :key (lambda (entry) (getf entry :label)) :test #'equal))
                                (reply  (answer route descriptor :action ':choose :value (getf choice :id))))
                           (setf picked-p (eq (getf reply :status) ':accepted))))
                      (:form
                       (test-assert (getf (getf descriptor :content) :masked-p) "The form masks the API key.")
                       (with-lock-held ((client-hub-lock hub))
                         (test-assert (null (application-interactions-snapshot-locked
                                             application principal :route route))
                                      "The snapshot omits the protected form."))
                       (test-assert
                        (handler-case
                            (progn (answer other descriptor :action ':submit :value fixture-key) nil)
                          (application-interaction-error (condition)
                            (eq (application-interaction-error-code condition) ':conflict)))
                        "A second route for the same principal cannot answer the form.")
                       (setf receipt (answer route descriptor :action ':submit :value fixture-key)))))
                  (funcall await interaction)))
          (list 'provider-refresh-models
                (lambda (target &key provider-name)
                  (declare (ignore target provider-name))
                  nil))
          (list 'application-present
                (lambda (target content)
                  (declare (ignore target))
                  (push content presented)
                  nil)))
         (lambda ()
           (let ((*application-client-route*      route)
                 (*application-interaction-owner* principal))
             (with-lock-held ((client-hub-lock hub))
               (setf (client-hub-routes hub) (list route other)))
             (unwind-protect
                   (progn
                     (application-operation-call application 'auth)
                     (test-assert picked-p
                                  "The route can select openai-api in the provider picker opened by (auth)."))
               (with-lock-held ((client-hub-lock hub))
                 (setf (client-hub-routes hub) nil)))))))
      (let* ((provider (provider-authentication-provider configuration "openai-api"))
             (source   (credential-manager-primary-source (provider-credential-manager provider)))
             (saved    (credential-source-load source)))
        (test-assert (and saved (equal (oauth-credentials-access-token saved) fixture-key))
                     "The selected provider can reload the protected key from the private store."))
      (let* ((form   (find-if (lambda (entry) (getf (fourth entry) :protected-p)) published))
             (id     (getf (fourth form) :id))
             (events (remove-if-not (lambda (entry) (equal (getf (fourth entry) :id) id)) published)))
        (test-assert (and form (every (lambda (entry) (eq (first entry) route)) events))
                     "Only the route that opened the form receives form events.")
        (with-lock-held ((client-hub-lock hub))
          (test-assert (and form
                            (notany (lambda (row) (equal (getf (getf row :data) :id) id))
                                    (client-hub--replay hub route 0)))
                       "Replay omits the protected form events.")))
      (test-assert (and receipt presented
                        (not (search fixture-key (prin1-to-string (list receipt (mapcar #'rest published) presented)))))
                   "The receipt, events, and presentation omit the API key.")))
  nil)

(-> test-application-typed-action-controls () null)
(defun test-application-typed-action-controls ()
  "Test keyword service and permission actions through native Lisp."
  (test-call-with-typed-control-application
   (lambda (application root observations)
     (let ((configuration (application-configuration application)))
       (setf (config :slynk-directory configuration) root)
       (dolist
           (source
            '("(slynk :start)" "(slynk :status)" "(slynk :stop)" "(mcp :refresh)"
              "(mcp :reload)" "(mcp :status)"))
         (test-assert
          (eq
           (application-lisp-evaluation-status
            (application-lisp-evaluate source :application application))
           ':ok)
          "keyword service controls execute through local Lisp"))
       (test-assert (equal (reverse (first observations)) '(:start :stop :refresh :reload))
                    "status does not start, stop, refresh, or reload a service")
       (let ((before (first observations)))
         (dolist
             (call
              '((slynk "stop") (slynk :unknown) (mcp "refresh") (mcp nil) (permissions "full")
                (permissions nil)))
           (test-assert
            (handler-case
             (progn
              (apply #'application-operation-call application (first call) (rest call))
              nil)
             (configuration-error nil t))
            "invalid service and permission actions signal before effects"))
         (test-assert (eq (first observations) before)
                      "invalid service actions leave services untouched"))
       (dolist (mode '((:ask . :ask) (:auto . :auto) (:full . :full-access)))
         (application-operation-call application 'permissions (first mode))
         (test-assert (and (eq (application-permission-mode application) (rest mode))
                           (eq (application--saved-permission-mode
                                configuration (application-conversation application))
                               (rest mode)))
                      "keyword permission actions persist the channel's effective mode"))
       (application-operation-call application 'permissions ':list)
       (application-operation-call application 'permissions ':clear))))
  nil)

(-> test-application-mcp-reload-capability-change () null)
(defun test-application-mcp-reload-capability-change ()
  "Test /mcp reload reports only a changed deterministic tool-name set."
  (test-application-typed-action-controls)
  (let ((application
          (make-instance 'application
                         :tool-registry (make-instance 'tool-registry)))
        (reload-count 0)
        (presented    nil))
    (test-call-with-function-replacements
     (list
      (list
       'application-reload-mcp
       (lambda (candidate)
         (declare (ignore candidate))
         (if (= (incf reload-count) 1)
             (values '("alpha.add" "zeta.add") '("beta.remove"))
             (values nil nil))))
      (list
       'application-present
       (lambda (candidate entry)
         (test-assert (eq candidate application)
                      "/mcp presents capability changes through its application")
         (push entry presented)
         t)))
     (lambda ()
       (test-assert
        (eq (application--builtin-mcp-command application ':reload) ':continue)
        "/mcp reload completes after reporting capability changes")
       (let* ((entries      (nreverse presented))
              (change-entry (first entries)))
         (test-assert
          (and (= (length entries) 2)
               (listp change-entry)
               (string=
                (apply #'concatenate
                       'string
                       (mapcar #'terminal-span-text change-entry))
                "· tools added: alpha.add, zeta.add; removed: beta.remove")
               (equal (mapcar #'terminal-span-style change-entry)
                      '(:hint :success :hint :failure))
               (terminal-styled-text-p (second entries)))
          "/mcp reload renders one deterministic added and removed tool chip"))
       (setf presented nil)
       (application--builtin-mcp-command application ':reload)
       (test-assert
        (and (= (length presented) 1) (terminal-styled-text-p (first presented)))
        "/mcp reload omits the capability chip when the tool-name set is unchanged")))
   nil))

(-> test-application-typed-setting-values (application) null)
(defun test-application-typed-setting-values (application)
  "Check schema-defined lists, paths, literal strings, and case-sensitive choices."
  (let* ((*settings* (make-setting-registry))
         (original   (application-configuration application)))
    (define-setting :typed-value (setting)
      :label "Typed value" :scope :session :default nil
      :type                      '(or null string list pathname))
    (define-setting :typed-choice (choice-setting)
      :label "Typed choice" :scope :session :default "Other"
      :type 'string :options '("Keep Case" "Other"))
    (let ((configuration (setinka:make-configuration)))
      (unwind-protect
           (progn
             (setf (application-configuration application) configuration)
             (dolist (value (list '("Keep Case" :keyword nil (1 2))
                                 #P"Mixed Case/file.lisp"
                                 "literal \" unmatched (text) \\ Keep Case"))
               (application-operation-call application 'settings ':typed-value value)
               (test-assert (eq (config :typed-value configuration) value)
                            "schema-accepted native values are not printed or reparsed"))
             (application-operation-call application 'settings ':typed-choice "Keep Case")
             (test-assert (string= (config :typed-choice configuration) "Keep Case")
                          "native string choice case is preserved")
             (test-assert
              (handler-case
                  (progn
                    (application-operation-call application 'settings ':typed-choice "keep case")
                    nil)
                (setting-invalid () t))
              "native choice validation does not silently normalize strings")
             (let ((literal "Keep \"quoted\" Case \\path"))
               (test-assert
                (eq (application-lisp-evaluation-status
                     (application-lisp-evaluate
                      (format nil "(settings :typed-value ~S)" literal)
                      :application application))
                    ':ok)
                "native settings evaluate literal string values")
               (test-assert (string= (config :typed-value configuration) literal)
                            "native quoted strings are decoded exactly once")))
        (setf (application-configuration application) original))))
  nil)

(-> test-application-typed-settings () null)
(defun test-application-typed-settings ()
  "Test schema-validated native setting values without coercion of Lisp data."
  (test-call-with-typed-control-application
   (lambda (application root observations)
     (declare (ignore root observations))
     (let ((configuration          (application-configuration application))
           (*terminal-theme*       *terminal-theme*)
           (*terminal-style-table* *terminal-style-table*))
       (application-operation-call application 'settings ':onboarding-p t)
       (let ((evaluation
              (application-lisp-evaluate
               "(progn (settings :onboarding-p nil) (settings :channel-idle-minutes 2))"
               :application application)))
         (test-assert
          (and (eq (application-lisp-evaluation-status evaluation) ':ok)
               (null (config :onboarding-p configuration))
               (= (config :channel-idle-minutes configuration) 2))
          "local Lisp settings accepts explicit NIL and numbers"))
       (application-operation-call application 'settings 'terminal-theme ':almighty)
       (test-assert (eq (config :terminal-theme configuration) ':almighty)
                    "symbol names and native choice values follow the schema")
       (test-assert
        (eq (application-lisp-evaluation-status
             (application-lisp-evaluate
              "(progn (settings :channel-idle-minutes 3.5) (settings :onboarding-p nil))"
              :application application))
            ':ok)
        "native settings accept numeric and boolean literals")
       (test-assert
         (and (= (config :channel-idle-minutes configuration) 3.5)
             (null (config :onboarding-p configuration)))
        "native literal setting values follow the active schema")
       (let ((saved
              (uiop/stream:read-file-string (configuration-preferences-path configuration))))
         (dolist
             (arguments
              '((:channel-idle-minutes "2") (:onboarding-p "off") (:onboarding-p 2)
                (:terminal-theme :unknown)))
           (test-assert
            (handler-case
             (progn (apply #'application-operation-call application 'settings arguments) nil)
             (setting-invalid nil t))
            "invalid native settings signal the setting condition"))
         (test-assert
           (and (= (config :channel-idle-minutes configuration) 3.5)
               (eq (config :terminal-theme configuration) ':almighty)
               (string= saved
                        (uiop/stream:read-file-string
                         (configuration-preferences-path configuration))))
          "invalid settings neither mutate nor persist"))
       (test-application-typed-setting-values application))))
  nil)

(-> test-application--setting-value-entry (configuration list keyword) null)
(defun test-application--setting-value-entry (configuration entry name)
  "Check feedback contains an executable getter, its native value, and one output row."
  (let* ((text                    (terminal--spans-text entry))
         (*read-eval*             nil)
         (*package*               (find-package '#:autolith))
         (setinka:*configuration* configuration))
    (multiple-value-bind (query end)
        (read-from-string text nil nil :start 2 :preserve-whitespace t)
      (test-assert (equal query (list 'config name))
                   "setting feedback names the real Lisp getter")
      (test-assert
       (equal (read-from-string text nil nil :start (+ end 4))
              (apply #'config (rest query)))
       "the reported Lisp value is the getter's current native value"))
    (test-assert
     (and (eq (terminal-span-style (first entry)) ':lisp-prompt)
          (find ':syntax-function entry :key #'terminal-span-style)
          (find ':success entry :key #'terminal-span-style))
     "setting feedback highlights the getter and marks its result")
    (let ((ui (terminal-ui-create
               :terminal (make-instance 'recording-terminal :columns 200))))
      (test-assert
       (string= (terminal-ui--finalized-content ui entry :group ':lisp-result)
                (concatenate 'string text (string #\Newline)))
       "each setting change occupies one finalized row without a blank separator")))
  nil)

(-> test-application-settings-command () null)
(defun test-application-settings-command ()
  "Test that the settings command lists, shows, changes and validates settings."
  (test-application-typed-settings)
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (terminal      (make-instance 'recording-terminal :columns 200
                                                          :interactive-p nil :styled-p nil))
         (ui            (terminal-ui-create :terminal terminal))
         (finalize      (symbol-function 'terminal-ui-append-finalized))
         (application   (make-instance 'application
                                       :configuration configuration
                                       :ui            ui))
         (presented     nil))
    (unwind-protect
         (test-call-with-function-replacements
          (list
           (list 'terminal-ui-append-finalized
                 (lambda (candidate identifier entry &key group)
                   (push entry presented)
                   (funcall finalize candidate identifier entry :group group))))
          (lambda ()
            (test-assert
             (eq (application--builtin-settings-command application) ':continue)
             "(settings) completes through the canonical command")
            (test-assert
             (let ((listing (test-entry-text (first presented))))
               (and (search "cache-miss-notices-p = off (default)" listing)
                    (search "transcript" listing)
                    (not (search "provider-endpoint" listing))))
             "the listing shows visible settings with values and sources")
            (application--builtin-settings-command application "cache-miss-notices-p" t)
            (test-assert
             (application-cache-miss-notices-p application)
             "a named setting changes through the command")
            (test-application--setting-value-entry
             configuration (first presented) ':cache-miss-notices-p)
            (dolist (name '(:hurry-up-p :model :channel-idle-minutes :terminal-theme))
              (test-application--setting-value-entry
               configuration (application--setting-value-entry application name) name))
            (test-assert
             (eq (configuration-setting-source configuration :cache-miss-notices-p) ':session)
             "an interactive change records the session source")
            (application--builtin-settings-command application "cache-miss-notices-p")
            (test-assert
             (search "cache miss notices is on (this session)" (test-entry-text (first presented)))
             "a named setting without a value is described")
            (test-assert
             (handler-case
                 (progn
                   (application--builtin-settings-command application "immutable-p" t)
                   nil)
               (configuration-error (condition)
                 (not (null (search "cannot change" (format nil "~A" condition))))))
             "process settings are refused in a running session")
            (test-assert
             (handler-case
                 (progn
                   (application--builtin-settings-command application "no-such-setting" t)
                   nil)
               (setting-unknown () t))
             "unknown settings are refused")
            (test-assert
             (handler-case
                 (progn
                   (application--builtin-settings-command application "compaction-threshold-percent" "abc")
                   nil)
               (setting-invalid () t))
             "values are validated by the setting")))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-authentication-preserves-non-copilot-model () null)
(defun test-authentication-preserves-non-copilot-model ()
  "Authenticate another registered account without changing the active backend."
  (with-test-environment (("AUTOLITH_MODEL" nil))
    (with-test-configuration (configuration)
      (setf (config :model configuration) *default-model*)
      (let ((snapshot (provider--registry-snapshot))
            (output   (make-string-output-stream))
            (logins   0))
        (unwind-protect
             (progn
               (register-provider
                "authentication-other"
                :models        '("authentication-other/test")
                :factory       (lambda (selected &key reasoning-summaries-p)
                                 (declare (ignore selected reasoning-summaries-p))
                                 (make-instance 'model-provider))
                :authenticator (lambda (provider &key stream open-browser-p)
                                 (declare (ignore provider stream open-browser-p))
                                 (incf logins)
                                 "provider authentication was saved"))
               (let ((*standard-output* output))
                 (main-authenticate configuration "authentication-other"))
               (test-assert (= logins 1) "startup authenticates the selected account")
               (test-assert (equal (config :model configuration) *default-model*)
                            "authenticating another account preserves the active model")
               (test-assert (equal (getf (preferences-load-values configuration) :model)
                                   *default-model*)
                            "startup persists the existing model selection"))
          (provider--registry-restore snapshot)))))
  nil)

(-> test-application-grouped-settings () null)
(defun test-application-grouped-settings ()
  "Test every visible setting is listed once, each group in one contiguous run."
  (with-test-configuration (configuration root)
    (declare (ignore root))
    (let* ((grouped (application--grouped-settings configuration))
           (runs    (loop for (setting next) on grouped
                          when (or (null next)
                                   (not (eq (setting-group setting) (setting-group next))))
                            collect (setting-group setting))))
      (test-assert (equal (sort (mapcar #'setting-name grouped) #'string<)
                          (sort (mapcar #'setting-name
                                        (remove-if-not #'setting-visible-p
                                                       (configuration-setting-list configuration)))
                                #'string<))
                   "every visible setting is listed once")
      (test-assert (= (length runs) (length (remove-duplicates runs)))
                   "each settings group forms one contiguous run")))
  nil)


;;;; -- Native Command Values --


(defclass application-command-tests-unprintable () ()
  (:documentation "An opaque value whose printer must not run during invocation."))

(defmethod print-object ((object application-command-tests-unprintable) stream)
  "Fail if command presentation attempts to inspect OBJECT."
  (declare (ignore object stream))
  (error 'configuration-error :message "A command argument was printed."))

(-> application-command-tests--native-arguments () null)
(defun application-command-tests--native-arguments ()
  "Exercise native value transport and ordinary keyword argument binding."
  (let ((snapshot (application-command--registry-snapshot)))
    (unwind-protect
         (progn
           (eval
            '(define-application-command application-command-tests--native
                 (:name "native-values" :argument "[VALUES...]"
                  :description "test native command values"
                  :tip         "tests native command values."
                  :busy-behavior :inspect :terminal-behavior :shared)
                 (application &rest values)
               (declare (ignore application))
               (setf *application-command-tests-semantic-call* values)
               :continue))
           (let* ((application (make-instance 'application))
                  (opaque      (make-instance 'application-command-tests-unprintable))
                  (cycle       (list :cycle))
                  (nested      (list :objective "Keep Case" :criteria nil
                                     (vector 1 (list :nested nil))))
                  (arguments   (list 'ordinary-symbol nil 37 #P"relative/path"
                                     nested opaque cycle))
                  (command     (application-command-find "native-values")))
             (setf (rest cycle) cycle)
             (apply #'application-operation-call application "native-values" arguments)
             (test-assert
              (and (= (length arguments)
                      (length *application-command-tests-semantic-call*))
                   (every #'eq arguments *application-command-tests-semantic-call*))
              "symbols, NIL, numbers, paths, nested and opaque values retain identity")
             ;; A submitted invocation owns its handler snapshot.
             (let ((old        (application-operation--command-invocation command '("old")))
                   (registered (application-command--registry-snapshot)))
               (eval
                '(define-application-command application-command-tests--native
                     (:name "native-values" :argument "[VALUES...]"
                      :description "replacement native command"
                      :tip         "tests command replacement."
                      :busy-behavior :inspect :terminal-behavior :shared)
                     (application &rest values)
                   (declare (ignore application))
                   (setf *application-command-tests-semantic-call*
                         (cons :replacement values))
                   :continue))
               (application-command-execute
                (application-command-invocation-command old) application old)
               (test-assert (equal *application-command-tests-semantic-call* '("old"))
                            "submitted invocations retain captured handler behavior")
               (let ((new (application-operation--command-invocation
                           (application-command-find "native-values") '("new value"))))
                 (application-command-execute
                  (application-command-invocation-command new) application new)
                 (test-assert
                  (equal *application-command-tests-semantic-call*
                         '(:replacement "new value"))
                  "new invocations use the replacement command behavior"))
               (application-command--registry-restore registered)
               (let ((restored (application-operation--command-invocation
                                (application-command-find "native-values")
                                '("restored \"literal\""))))
                 (application-command-execute
                  (application-command-invocation-command restored) application restored)
                 (test-assert
                  (equal *application-command-tests-semantic-call*
                         '("restored \"literal\""))
                  "restoring a registration restores its captured handler"))))
           (eval
            '(define-application-command application-command-tests--options
                 (:name "native-options" :static-options (:on "MiXeD")
                  :description "native finite choices" :tip "tests typed option completion."
                  :busy-behavior :inspect :terminal-behavior :shared)
                 (application mode)
               (declare (ignore application))
               (setf *application-command-tests-semantic-call* (list mode))
               :continue))
           (let ((application (make-instance 'application))
                 (lisp-values nil)
                 (*read-eval* nil))
             (dolist (entry (application-operation--command-option-completion-entries))
               (when (equal (getf entry :primary) "(native-options")
                 (let* ((source (getf entry :name))
                        (evaluation
                          (application-lisp-evaluate source :application application)))
                   (test-assert
                    (eq (application-lisp-evaluation-status evaluation) ':ok)
                    "completed native choices evaluate as Lisp forms")
                   (push (first *application-command-tests-semantic-call*) lisp-values))))
             (test-assert (equal (reverse lisp-values) '(:on "MiXeD"))
                          "Lisp option completions retain keyword types and string case"))
           (eval
            '(define-application-command application-command-tests--keywords
                 (:name "native-keywords" :argument "[VALUE] [:PAYLOAD VALUE]"
                  :description "test keyword command values"
                  :tip         "tests keyword command values."
                  :busy-behavior :inspect :terminal-behavior :shared)
                 (application &optional (value :default value-p)
                              &rest arguments &key (payload nil payload-p))
               (declare (ignore application))
               (setf *application-command-tests-semantic-call*
                     (list value value-p arguments payload payload-p))
               :continue))
           (let ((application (make-instance 'application)))
             (application-operation-call application "native-keywords")
             (test-assert
              (equal *application-command-tests-semantic-call* '(:default nil nil nil nil))
              "omitted optional and keyword values retain supplied-p semantics")
             (let ((payload (list :nested "literal")))
               (application-operation-call application "native-keywords" nil :payload payload)
               (test-assert
                (and (equal (subseq *application-command-tests-semantic-call* 0 2) '(nil t))
                     (eq (fourth *application-command-tests-semantic-call*) payload)
                     (fifth *application-command-tests-semantic-call*))
                "&REST &KEY preserves native values and explicit NIL supplied-p"))
             (dolist (arguments '((nil :unknown 1) (nil :payload)
                                  (nil ordinary-symbol 1)))
               (let ((before *application-command-tests-semantic-call*))
                 (test-assert
                  (handler-case
                      (progn
                        (apply #'application-operation-call
                               application "native-keywords" arguments)
                        nil)
                    (program-error () t))
                  "unknown or incomplete keyword arguments signal PROGRAM-ERROR")
                 (test-assert (eq before *application-command-tests-semantic-call*)
                              "invalid keyword invocation has no handler effects")))))
      (application-command--registry-restore snapshot)))
  nil)


;;;; -- Command View Semantics --

(-> command-view-tests--role-p (list keyword string) boolean)
(defun command-view-tests--role-p (entry style text)
  "Return true when ENTRY contains TEXT in the semantic STYLE."
  (not (null (find-if (lambda (span)
                        (and (eq (terminal-span-style span) style)
                             (search text (terminal-span-text span))))
                      entry))))

(-> test-command-view-fields-and-mcp () null)
(defun test-command-view-fields-and-mcp ()
  "Exercise cell-aligned labels and the severity of detached MCP server states."
  (let* ((fields       (application--entry-fields '(("猫" :code "one") ("abc" :plain "two"))))
         (first-label  (first fields))
         (second-label (fourth fields))
         (entry        (application-mcp-status-entry
                        '((:name "ready-server" :state :ready :source :workspace
                           :transport :stdio :required-p nil :tool-count 4
                           :task-required-tool-count 0)
                          (:name "failed-server" :state :failed :source :global
                           :transport :http :required-p t :tool-count 0
                           :task-required-tool-count 2 :task-required-tool-reason "task execution"
                           :failure "connection refused")))))
    (test-assert (= (text-cell-width (terminal-span-text first-label))
                    (text-cell-width (terminal-span-text second-label)))
                 "field values align after labels with different character and cell widths")
    (test-assert (terminal-styled-text-p entry) "MCP status is a typed transcript entry")
    (dolist (role '((:success "ready") (:failure "failed") (:failure "connection refused")
                    (:notice "required") (:notice "task execution") (:dim "optional")))
      (test-assert (command-view-tests--role-p entry (first role) (second role))
                   "connection state, failure, policy and unavailable tools retain severity")))
  nil)

(-> test-command-view-generations () null)
(defun test-command-view-generations ()
  "Keep generation identity, compatibility, missing metadata and paths distinct."
  (with-test-configuration (configuration root)
    (let* ((replay      (merge-pathnames "猫/reconstruct.lisp" root))
           (current     (make-instance 'generation :identifier "current-generation"
                                                  :metadata    (list :git-commit              "source-current"
                                                                     :mutation-history-commit "history-current"
                                                                     :reconstruction          (namestring replay))))
           (legacy      (make-instance 'generation :identifier "legacy-generation"
                                                  :metadata    '(:git-commit "source-legacy")))
           (application (make-instance 'application :configuration configuration))
           (entries     nil))
      (test-call-with-function-replacements
       (list (list 'generation-list (lambda (configuration)
                                      (declare (ignore configuration))
                                      (list current legacy)))
             (list 'generation-compatible-p (lambda (generation) (eq generation current)))
             (list 'application-present (lambda (application entry)
                                           (declare (ignore application))
                                           (push entry entries) nil)))
       (lambda ()
         (application-operation-call application 'generations)
         (test-assert (= (length entries) 1) "the native generation command presents its view")
         (let ((entry (first entries)))
           (dolist (role (list '(:code "current-generation") '(:success "compatible")
                              '(:failure "incompatible") '(:notice "unavailable")
                              (list ':code (namestring replay))))
             (test-assert (command-view-tests--role-p entry (first role) (second role))
                          "generation states and reconstruction metadata have appropriate roles")))))))
  nil)

(-> test-command-view-model-warnings () null)
(defun test-command-view-model-warnings ()
  "Present discovered models and partial discovery failures through native operations."
  (with-test-configuration (configuration root)
    (declare (ignore root))
    (let* ((application (make-instance 'application :configuration configuration))
           (model       (config :model configuration))
           (provider    (provider-model-provider-name model))
           (failure     (make-condition 'configuration-error :message "discovery unavailable"))
           (entries     nil))
      (test-call-with-function-replacements
       (list (list 'provider-refresh-models (lambda (&rest options)
                                              (declare (ignore options)) (list failure)))
             (list 'application--credentialed-provider-names
                   (lambda (application) (declare (ignore application)) (list provider)))
             (list 'application-present (lambda (application entry)
                                           (declare (ignore application)) (push entry entries) nil)))
       (lambda ()
         (application-operation-call application 'models)
         (test-assert (= (length entries) 1) "native model discovery presents its view")
         (dolist (entry entries)
           (test-assert (terminal-styled-text-p entry) "model discovery returns semantic spans")
           (test-assert (command-view-tests--role-p entry ':code model) "model identifiers use code style")
           (test-assert (command-view-tests--role-p entry ':success "current") "current model is distinguished")
           (test-assert (command-view-tests--role-p entry ':notice "discovery unavailable")
                        "partial model discovery errors use warning severity"))))))
  nil)

(-> test-command-view-permissions-and-conversations () null)
(defun test-command-view-permissions-and-conversations ()
  "Test that saved approvals and channel permission changes have semantic styles."
  (with-test-configuration (configuration root)
    (let* ((conversation (conversation-create configuration :identifier "permission-view"))
           (rules        (list (make-instance 'command-permission :command   "echo 猫"
                                                                  :directory (namestring root))
                               (make-instance 'command-permission :command   "server.lookup {}"
                                                                  :kind      ':external-tool
                                                                  :directory (namestring root))))
           (state        (make-instance 'permission-state :rules rules))
           (application  (make-instance 'application :configuration    configuration
                                                     :conversation     conversation
                                                     :permission-state state))
           (entries      nil))
      (test-call-with-function-replacements
       (list (list 'application-present (lambda (application entry)
                                           (declare (ignore application)) (push entry entries) nil)))
       (lambda ()
         (application-operation-call application 'permissions ':list)
         (test-assert (= (length entries) 1) "the native command lists saved approvals")
         (test-assert (every (lambda (entry)
                              (and (command-view-tests--role-p entry ':code "echo 猫")
                                   (command-view-tests--role-p entry ':code "server.lookup {}")
                                   (command-view-tests--role-p entry ':dim "external-tool"))) entries)
                      "saved shell and external requests retain code styling and domain metadata")
         (setf entries nil)
         (application-operation-call application 'permissions ':full)
         (test-assert (and (find ':notice (first entries) :key #'terminal-span-style)
                           (command-view-tests--role-p (first entries) ':code "full-access"))
                      "full-access receipt distinguishes mode and warning severity")
         (application-operation-call application 'permissions ':ask)
         (test-assert (and (find ':success (first entries) :key #'terminal-span-style)
                           (command-view-tests--role-p (first entries) ':code "ask"))
                      "ordinary permission changes distinguish mode and success severity")))))
  nil)

(-> test-channel-command-admission-safety () null)
(defun test-channel-command-admission-safety ()
  "Respect command lanes while deferring computed Lisp arguments."
  (let ((application (make-instance 'application)))
    (dolist (case '(("(model)" :apply-interactive)
                    ("(effort)" :apply-interactive)
                    ("(permissions)" :apply-interactive)
                    ("(effort (read-line))" :defer)
                    ("(compact)" :apply)
                    ("(cwd \"elsewhere\")" :apply)
                    ("(cwd)" :execute)
                    ("(cwd (read-line))" :defer)
                    ("(tell (read-line) \"message\")" :defer)))
      (destructuring-bind (source expected) case
        (test-assert (eq (application-operation-source-active-turn-action application source) expected)
                     (format nil "~A has channel admission ~S" source expected)))))
  nil)
