(in-package #:autolith)

;;;; -- Application Lifecycle --

(defparameter *application-banner-logo-lines*
  '((:brand-gradient-1 . "  :::.      :::")
    (:brand-gradient-2 . "  ;;`;;     ;;;")
    (:brand-gradient-3 . " ,[[ '[[,   [[[")
    (:brand-gradient-4 . "c$$$cc$$$c  $$'")
    (:brand-gradient-5 . " 888   888,o88oo,.__")
    (:brand-gradient-6 . " YMM   \"\"` \"\"\"\"YUMMM"))
  "The AL mark generated with FIGlet's Cosmic font, paired with row styles.")

(defparameter *application-banner-gap* "   "
  "Horizontal space between the startup mark and session data.")

(defparameter *application-banner-minimum-metadata-width* 32
  "The minimum useful width for metadata beside the startup mark.")

(-> application--banner-logo-lines () list)
(defun application--banner-logo-lines ()
  "Return the startup mark's styled rows."
  *application-banner-logo-lines*)

(-> application--banner-logo-width () (integer 1))
(defun application--banner-logo-width ()
  "Return the widest row of the embedded startup mark in terminal cells."
  (loop for entry in (application--banner-logo-lines)
        maximize (text-cell-width (rest entry))))

(-> application--banner-metadata-field (string string) list)
(defun application--banner-metadata-field (label value)
  "Return one aligned metadata LABEL and VALUE row without a newline."
  (list (terminal-span :dim (format nil "~12A  " label))
        (terminal-span :plain value)))

(-> application--banner-terminate-row (list) list)
(defun application--banner-terminate-row (spans)
  "Return SPANS followed by one plain newline span."
  (append spans (list (terminal-span :plain (string #\Newline)))))

(-> application--banner-side-by-side-spans (list integer) list)
(defun application--banner-side-by-side-spans (metadata-rows columns)
  "Return the startup mark with METADATA-ROWS aligned beside it within COLUMNS."
  (let* ((logo-width     (application--banner-logo-width))
         (metadata-width (- columns
                            logo-width
                            (text-cell-width *application-banner-gap*))))
    (loop for logo-entry in (application--banner-logo-lines)
          for index from 0
          for metadata-row = (nth index metadata-rows)
          append
          (let ((logo-text (rest logo-entry)))
            (application--banner-terminate-row
             (append
              (list (terminal-span
                     (first logo-entry)
                     (if metadata-row
                         (format nil "~VA" logo-width logo-text)
                         logo-text)))
              (when metadata-row
                (append
                 (list (terminal-span :plain *application-banner-gap*))
                 (termdown:fit-spans metadata-row metadata-width)))))))))

(-> application--banner-stacked-spans (list integer) list)
(defun application--banner-stacked-spans (metadata-rows columns)
  "Return the startup mark above clipped METADATA-ROWS within COLUMNS."
  (append
   (loop for logo-entry in (application--banner-logo-lines)
         append (application--banner-terminate-row
                 (list (terminal-span (first logo-entry)
                                      (rest logo-entry)))))
   (list (terminal-span :plain (string #\Newline)))
   (loop for metadata-row in metadata-rows
         append (application--banner-terminate-row
                 (termdown:fit-spans metadata-row columns)))))

(defparameter *application-startup-tips*
  '(((:plain "Telemetry helps us fix recurring bugs and reduce wasted tokens. Turn it off with ")
     (:code "(setf (config :telemetry-enabled-p) nil)")
     (:plain ". Details: ")
     (:code "docs/telemetry.org"))
    ((:plain "The prompt is a Lisp REPL, you can use it to evaluate arbitrary Common Lisp."))
    ((:plain "The tools available to the model are callable functions in the prompt, try for instance ")
     (:code "(search.files :query \"README\")")
     (:plain " to fuzzy-search workspace file paths with fff."))
    ((:code "AUTOLITH_WEB_SEARCH")
     (:plain " selects provider web search: disabled turns it off, cached uses indexed results, and live fetches fresh results where supported."))
    ((:plain "Configuring a language server in ")
     (:code "lsp.sexp")
     (:plain " under your configuration directory adds definition, hover, and diagnostics tools for workspace code."))
    ((:plain "Claude caches a prompt for five minutes. If you often pause longer, ")
     (:code "(setf (config :prompt-cache-ttl) :1h)")
     (:plain " asks Anthropic and OpenRouter Claude models for one hour, at twice the cache-write price."))
    ((:plain "Visit ")
     (:code "https://almightylisp.com/")
     (:plain " for almighty tools for almighty programmers, and try ")
     (:code "(settings :terminal-theme :almighty)")
     (:plain " to wear its colors.")))
  "Startup advice supplementing registered command tips, as styled span specifications.")

(-> application--tip-spans (list) terminal-styled-text)
(defun application--tip-spans (spans)
  "Return SPANS as one marked startup tip, with its ordinary words dimmed."
  (cons (terminal-span ':dim "· tip: ")
        (loop for span in spans
              collect (if (eq (terminal-span-style span) ':plain)
                          (terminal-span ':dim (terminal-span-text span))
                          span))))

(-> application--command-tip-spans
    (application-command)
    terminal-styled-text)
(defun application--command-tip-spans (entry)
  "Return ENTRY's startup advice with its call and inline code styled.

Use the Markdown renderer's inline parser without choosing a width here;
the terminal wraps the semantic spans."
  (application--tip-spans
   (list* (terminal-span ':code (format nil "(~A)" (application-operation--command-name entry)))
          (terminal-span ':plain " ")
          (termdown:markdown-inline-spans (application-command-tip entry)))))

(-> application--startup-tip-spans () terminal-styled-text)
(defun application--startup-tip-spans ()
  "Choose command or general advice without consuming the saved image's random state."
  (let* ((commands (application-command-list))
         (index    (random (+ (length commands) (length *application-startup-tips*))
                           (make-random-state t))))
    (if (< index (length commands))
        (application--command-tip-spans (nth index commands))
        (application--tip-spans
         (loop for (style text) in (nth (- index (length commands)) *application-startup-tips*)
               collect (terminal-span style text))))))

(-> update-availability-notice ((option update-availability) &key (:world-server-p boolean))
    (option string))
(defun update-availability-notice (availability &key world-server-p)
  "Return update instructions for AVAILABILITY, or NIL without a newer release."
  (when availability
    (format nil "~A ~A is available~A. ~A"
            (product-name) (subseq (update-availability-tag availability) 1)
            (if world-server-p " for the world server" "")
            (ecase (update-availability-method availability)
              (:release
               (format nil "Run ~A update in a shell." (product-command-name)))
              (:nix
               (format nil "Update the Nix flake or profile that provides ~A." (product-name)))))))

(-> application--expected-error-document
    ((or autolith-error world-protocol-error cl-llm-provider-api:provider-api-error))
    list)
(defun application--expected-error-document (condition)
  "Return the document that describes the expected CONDITION."
  (document
   (cons (document-paragraph (princ-to-string condition))
         (when (typep condition 'credentials-unavailable)
           (list (document-paragraph
                  (list (document-span ':command "(auth)")
                        (format nil " authenticates ~A directly" (product-name)))))))
   :level ':error))

(-> application-handle-expected-error
    (application (or autolith-error world-protocol-error cl-llm-provider-api:provider-api-error))
    null)
(defun application-handle-expected-error (application condition)
  "Present expected CONDITION without abandoning APPLICATION's active path."
  (application-set-activity application nil)
  (application-present-document application (application--expected-error-document condition))
  nil)

(-> application--initial-work-items ((option string)) list)
(defun application--initial-work-items (initial-command)
  "Return controller work for an initial command, when supplied."
  (when initial-command
    (when-let ((work (input-work-from-input initial-command)))
      (list work))))

(defparameter *main-fatal-status* 70
  "The process status for a fatal session failure.")

(-> application--fatal-debugger-hook (application) function)
(defun application--fatal-debugger-hook (application)
  "Return a noninteractive fatal debugger hook for APPLICATION."
  #+sbcl
  (let ((sb-ext:*invoke-debugger-hook* nil)
        (sb-debug::*old-debugger-hook* nil))
    (sb-ext:disable-debugger)
    (let ((fallback sb-ext:*invoke-debugger-hook*))
      (lambda (condition previous-hook)
        (declare (ignore previous-hook))
        (let ((sb-ext:*invoke-debugger-hook* fallback)
              (*debugger-hook*               nil))
          (funcall (fdefinition 'application-raise-fatal)
                   application condition (application-safe-backtrace))
          (funcall fallback condition fallback)))))
  #+miser
  (let ((miser-ext:*invoke-debugger-hook* nil))
    (miser-ext:disable-debugger)
    (let ((fallback miser-ext:*invoke-debugger-hook*))
      (lambda (condition previous-hook)
        (declare (ignore previous-hook))
        (let ((miser-ext:*invoke-debugger-hook* fallback)
              (*debugger-hook*                  nil))
          (funcall (fdefinition 'application-raise-fatal)
                   application condition (application-safe-backtrace))
          (if fallback
              (funcall fallback condition fallback)
              (uiop:quit *main-fatal-status*)))))))

(-> application-serve
    (application &key (:initial-command (option string))
                      (:adaptation-offer-p boolean)
                      (:ready-function (option function)))
    (option keyword))
(defun application-serve
    (application &key initial-command adaptation-offer-p ready-function)
  "Serve APPLICATION's world-owned channel on this thread until it exits.

The world server owns process services and final resource cleanup. Call
READY-FUNCTION once APPLICATION can admit subscriptions. Return the exit
reason of the controller."
  (let ((input-controller nil)
        (exit-reason      nil))
    (labels ((close-runtime-resources ()
               "Leave final cleanup to the owning world server."
               ; mallet:suppress no-ignore-errors -- the owner retries mandatory cleanup
               (ignore-errors (world-terminal-stop application))
               nil)

             (finish-shutdown ()
               "Preserve accepted input and retire the controller while closing runtimes."
               (if input-controller
                   (progn
                     (application-input-controller--prepare-shutdown input-controller ':shutdown)
                     (unwind-protect (close-runtime-resources)
                       (application-input-controller-stop input-controller))
                     (setf input-controller nil))
                   (close-runtime-resources))))
      (unwind-protect
           (progn
             (when-let ((update-notice
                          (update-availability-notice
                           (application-update-availability application)
                           :world-server-p (not (null (application-world-server application))))))
               (application-present-document application (document-line update-notice :subject ':update)))
             (when-let ((provenance
                          (application-installation-provenance application)))
               (setf (application-update-check-thread application)
                     (update-check-start
                      (application-configuration application)
                      provenance)))
             (dolist (failure
                      (application-mutation-replay-failures application))
               (application-present-document
                application
                (document (list (document-paragraph "mutation replay skipped")
                                (document-paragraph (document-span ':path (namestring (first failure))))
                                (document-paragraph (princ-to-string (rest failure))))
                          :level ':error)))
             (dolist (failure (application-lode-startup-failures application))
               (application-present-document
                application
                (application-lode-startup-failure-document failure)))
             (when-let ((skips (application-replay-skips-document application)))
               (application-present-document application skips))
             (setf input-controller
                   (application-input-controller-create
                    application
                    :initial-work-items
                     (application--initial-work-items initial-command)
                    :project-adaptation-offer-p adaptation-offer-p))
             (application-mission-schedules-recover application :startup-p t)
             (application-recovery-input-vault-present-startup-warning
              application)
             (world-terminal-start application)
             (when ready-function
               (funcall ready-function application))
             (let* ((configuration    (application-configuration application))
                    (selection-notice (config :saved-model-selection-notice configuration)))
               (when (non-empty-string-p selection-notice)
                 (configuration-unset configuration :saved-model-selection-notice)
                 (application-present-document application (document-line selection-notice))))
             (application-conversation-maintenance-start application)
             ;; A channel served for a message, or opened while
             ;; messages waited, reads them now.
             (handler-case (application-world-deliver application)
               (error (cause)
                 (warn 'world-session-warning
                       :pathname (configuration-world-path
                                  (application-configuration application))
                       :cause    cause)))
             ;; Entering the interactive debugger would hang the raw
             ;; terminal, so debugger entry becomes fatal recovery.
             (let ((#+sbcl sb-ext:*invoke-debugger-hook*
                    #+miser miser-ext:*invoke-debugger-hook*
                     (application--fatal-debugger-hook application)))
               (handler-case
                   (loop
                     for work =
                       (application-input-controller--next-work
                        input-controller)
                     while work
                      do (if (eq (first work) ':boundary-work)
                             (let ((*application-turn-cancellation-deliverable-p* nil))
                               (unwind-protect
                                    (application-input-controller--run-work input-controller work)
                                 (application-input-controller--finish-work input-controller)))
                             (handler-case
                                 (unwind-protect
                                      (let ((*application-turn-cancellation-deliverable-p* t))
                                        (application-world-note-child-turn application (first work))
                                        (application-input-controller--deliver-turn-cancellation
                                         input-controller)
                                        (application-input-controller--run-work
                                         input-controller work)
                                        (application-input-controller--deliver-turn-cancellation
                                         input-controller))
                                   (unwind-protect
                                        (application-input-controller--finish-work input-controller)
                                     (application-world-note-child-turn application (first work))))
                               (application-turn-cancelled ()
                                 (conversation--repair-incomplete-tool-calls
                                  (application-conversation application))
                                 nil))))
                 (application-input-failed (condition)
                   (application-raise-fatal
                    application
                    (application-input-failed-original-condition
                     condition)
                    (application-input-failed-backtrace condition)))))
             (setf exit-reason
                   (application-input-controller-exit-reason input-controller))
             (world-terminal-finish-attachments application :status 0))
        (finish-shutdown)))
    exit-reason))


;;;; -- Command-Line Entry --

(defgeneric main--launcher-exit (condition)
  (:documentation
   "Return CONDITION's exit status, terminal message and style, and optional
exit details for attached clients."))

(defmethod main--launcher-exit ((condition fatal-control-path-error))
  "Report the crash capsule and end the session."
  (let ((capsule (fatal-control-path-error-capsule-pathname condition)))
    (values *main-fatal-status*
            (format nil
                    "~A stopped after a fatal error.~@[~%Crash capsule: ~A~]~%If startup fails or self-modifications cause instability, run ~A --pristine."
                    (product-name) capsule (product-command-name))
            ':failure
            (when capsule (list :crash-capsule (namestring capsule))))))

(-> main--launcher-exit-text (condition) (values integer string list))
(defun main--launcher-exit-text (condition)
  "Return the launcher status, plain message and exit details for CONDITION."
  (multiple-value-bind (status message style details) (main--launcher-exit condition)
    (declare (ignore style))
    (values status message details)))

(defparameter *user-source-tree-skipped-directories*
  '("_build" "dist" "node_modules")
  "Directory leaves never searched for system definitions in user trees.
Dot-prefixed directories such as .git and .qlot are always skipped.")

(-> main--user-source-trees () list)
(defun main--user-source-trees ()
  "Return the conventional user source trees present on this host."
  (remove-if-not
   #'uiop:directory-exists-p
   (list (merge-pathnames "common-lisp/" (user-homedir-pathname))
         (merge-pathnames "quicklisp/local-projects/"
                          (user-homedir-pathname)))))

(-> main--find-system-definition-under (string pathname) (option pathname))
(defun main--find-system-definition-under (name root)
  "Return the first NAME.asd at or beneath directory ROOT, or NIL."
  (let ((definition (make-pathname :name name :type "asd")))
    (labels ((walk (directory)
               (let ((candidate (merge-pathnames definition directory)))
                 (when (uiop:file-exists-p candidate)
                   (return-from main--find-system-definition-under
                     candidate)))
               (dolist (subdirectory (uiop:subdirectories directory))
                 (let ((leaf (lastcar (pathname-directory subdirectory))))
                   (unless (or (not (stringp leaf))
                               (zerop (length leaf))
                               (char= (char leaf 0) #\.)
                               (member leaf *user-source-tree-skipped-directories*
                                       :test #'string=))
                     (walk subdirectory))))))
      (walk root)
      nil)))

(-> main--locate-user-tree-system (t &optional list) (option pathname))
(defun main--locate-user-tree-system
    (name &optional (trees (main--user-source-trees)))
  "Locate NAME's system definition in the user source TREES.

The locked dependency environment replaces ASDF's default configuration,
so ~/common-lisp and ~/quicklisp/local-projects would otherwise be
invisible to REPL forms like (ql:quickload ...). This locator runs after
every other ASDF search and never resolves a system that is already
registered, so user trees cannot shadow Autolith or its locked
dependencies."
  (handler-case
      (let ((primary (asdf:primary-system-name
                      (string-downcase (string name)))))
        (unless (asdf:registered-system primary)
          (loop for tree in trees
                  thereis (main--find-system-definition-under primary tree))))
    (error ()
      nil)))

(-> main--register-local-source-trees () null)
(defun main--register-local-source-trees ()
  "Let REPL system lookups fall back to the conventional user source trees."
  (unless (member 'main--locate-user-tree-system
                  asdf:*system-definition-search-functions*)
    (setf asdf:*system-definition-search-functions*
          (append asdf:*system-definition-search-functions*
                  (list 'main--locate-user-tree-system))))
  nil)

(-> main--site-root-arguments (clingon:command) list)
(defun main--site-root-arguments (command)
  "Return an explicit site-root override only when COMMAND supplies one."
  (let ((value (getopt* command ':site-config-root)))
    (when (non-empty-string-p value)
      (list :site-config-root (pathname value)))))

(-> main--client-site-init-p
    (configuration &key (:pristine-p boolean) (:server-p boolean)) boolean)
(defun main--client-site-init-p (configuration &key pristine-p server-p)
  "Return whether this process is a terminal client with a configured site layer.

A pristine recovery skips executable initialization, and a detached world
server loads every layer itself when it creates an application."
  (and (not (or pristine-p server-p))
       (not (null (configuration-site-init-path configuration)))))

(-> main--model-arguments (clingon:command) list)
(defun main--model-arguments (command)
  "Return transient model overrides, leaving provider validation to user init."
  (let ((model    (getopt* command ':model))
        (provider (getopt* command ':provider)))
    (when (and provider (not model))
      (error 'configuration-error :message "--provider requires --model MODEL."))
    (dolist (entry (list (cons "--model" model) (cons "--provider" provider)))
      (when (and (rest entry)
                 (or (not (non-empty-string-p (string-trim '(#\Space #\Tab #\Newline)
                                                          (rest entry))))
                     (uiop:string-prefix-p "--" (rest entry))))
        (error 'configuration-error
               :message (format nil "~A requires a nonempty value." (first entry)))))
    (when model
      (list :model model :model-provider (or provider "")
            :model-selection-override-p t))))

(-> main--launch-options (clingon:command &key (:permission-mode (option keyword))) list)
(defun main--launch-options (command &key permission-mode)
  "Return the launch options COMMAND states explicitly, as a world server applies them to a channel.

Only options given on the command line appear, PERMISSION-MODE among them
when --permissions was, so a channel the server already serves can tell a
request it conflicts with from one that says nothing."
  (append (when-let ((model (getopt* command ':model)))
            (list :model model))
          (when-let ((provider (getopt* command ':provider)))
            (list :provider provider))
          (when (and permission-mode (getopt* command ':permissions))
            (list :permission-mode permission-mode))
          (when (getopt* command ':immutable)
            (list :immutable-p t))))

(-> main--session-configuration (clingon:command boolean (option pathname)) configuration)
(defun main--session-configuration (command immutable-p directory)
  "Build the startup configuration for COMMAND before loading user settings."
  (apply #'configuration-create
         :immutable-p                 immutable-p
         :defer-provider-validation-p t
         (append (main--site-root-arguments command)
                 (when directory
                   (list :working-directory directory))
                 (main--model-arguments command))))

(-> main--run-server (configuration list keyword) null)
(defun main--run-server (configuration record permission-mode)
  "Claim the startup ticket in RECORD and run the detached server."
  (world-startup-begin-startup record)
  (let ((*world-startup-record* record))
    (world-server-run configuration :permission-mode permission-mode))
  nil)

(defgeneric main--start-session
    (command &key open-requested-p open-id new-directory authenticate-p
                  authentication-selection authentication-method)
  (:documentation "Run the client session requested by COMMAND and return NIL.
Set OPEN-REQUESTED-P to open an existing channel and pass its identifier as OPEN-ID.
Supply NEW-DIRECTORY to create a channel there. Set AUTHENTICATE-P to sign in
with the provider in AUTHENTICATION-SELECTION and the selected AUTHENTICATION-METHOD."))

(-> main--session-options () list)
(defun main--session-options ()
  "Return the persistent session options shared with every sub-command."
  (list
   (make-option ':string
                :long-name   "model"
                :key         ':model
                :parameter   "MODEL"
                :persistent  t
                :description "select a model for this launch without saving preferences")
   (make-option ':string
                :long-name   "provider"
                :key         ':provider
                :parameter   "PROVIDER"
                :persistent  t
                :description "select the registered provider for --model")
   (make-option ':flag
                :long-name   "immutable"
                :key         ':immutable
                :persistent  t
                :description "disable source and configuration mutation")
   (make-option ':flag
                :long-name   "pristine"
                :key         ':pristine
                :persistent  t
                :description "boot tracked source without private mutations or user init")
   (make-option ':string
                :long-name   "site-config-root"
                :key         ':site-config-root
                :parameter   "DIRECTORY"
                :persistent  t
                :description "load site configuration before user configuration")
   (make-option ':enum
                :long-name   "permissions"
                :key         ':permissions
                :parameter   "MODE"
                :persistent  t
                :items       '(("ask" . :ask)
                               ("auto" . :auto)
                               ("sandbox" . :sandboxed)
                               ("full" . :full-access))
                :description "initial command authorization mode")))

(-> main--single-selection (clingon:command string) (option string))
(defun main--single-selection (command description)
  "Return COMMAND's optional single positional argument named by DESCRIPTION."
  (let ((arguments (command-arguments command)))
    (when (rest arguments)
      (error 'configuration-error
             :message (format nil "~A accepts at most one ~A."
                              (command-name command)
                              description)))
    (let ((candidate (first arguments)))
      (and (non-empty-string-p candidate)
           candidate))))

(-> main--open-command () clingon:command)
(defun main--open-command ()
  "Return the open sub-command definition."
  (make-command
   :name        "open"
   :description "open a channel, defaulting to the latest in this workspace"
   :usage       "[TARGET] [--read-only]"
   :options     (list (make-option ':flag
                                   :long-name   "read-only"
                                   :key         ':read-only
                                   :description "observe without control"))
   :handler
   (lambda (command)
     (main--start-session
      command
      :open-requested-p t
       :open-id         (progn
                            (main--single-selection command "channel or agent designator")
                            (first (command-arguments command)))))))

(defgeneric main--new-detached (directory)
  (:documentation "Create a channel for DIRECTORY, print instructions for opening it and return NIL."))

(-> main--new-command () clingon:command)
(defun main--new-command ()
  "Return the command that creates a channel and attaches unless asked not to."
  (make-command
   :name        "new"
   :description "create and open a new channel"
   :usage       "[DIRECTORY] [-d|--detached]"
   :options     (list (make-option ':flag
                                   :short-name  #\d
                                   :long-name   "detached"
                                   :key         ':detached
                                   :description "create the channel without attaching"))
   :handler
   (lambda (command)
     (let* ((argument  (main--single-selection command "directory"))
            (directory (if argument
                           (merge-pathnames (platform-pathname argument) (uiop:getcwd))
                           (uiop:getcwd))))
       (unless (uiop:directory-exists-p directory)
         (error 'configuration-error :message
                (format nil "The directory ~A does not exist." directory)))
       (if (getopt command ':detached)
           (main--new-detached directory)
           (main--start-session command :new-directory directory))))))

(-> main--auth-command () clingon:command)
(defun main--auth-command ()
  "Return the auth sub-command definition."
  (make-command
   :name        "auth"
   :description "authenticate a provider, then start a session"
   :usage       "[PROVIDER] [METHOD]"
   :handler
   (lambda (command)
     (let ((arguments (command-arguments command)))
       (when (> (length arguments) 2)
         (error 'configuration-error
                :message "Auth accepts a provider and optional method."))
       (main--start-session
        command
        :authenticate-p           t
        :authentication-selection (first arguments)
        :authentication-method
        (provider--parse-authentication-method (second arguments)))))))

(-> main--known-model-identifiers () list)
(defun main--known-model-identifiers ()
  "Return all known model identifiers in deterministic display order."
  (sort (remove-duplicates (provider-model-selections)
                           :test #'string=)
        #'string<))

(-> main--models-command () clingon:command)
(defun main--models-command ()
  "Return the non-interactive model catalog sub-command definition."
  (make-command
   :name        "models"
   :description "list known model identifiers and exit"
   :handler
   (lambda (command)
     (let* ((pristine-p (not (null (getopt* command ':pristine))))
            (configuration
              (apply #'configuration-create
                     :immutable-p                 t
                     :defer-provider-validation-p t
                     (main--site-root-arguments command)))
            (replay-failures
              (image-state-load configuration :pristine-p pristine-p)))
       (dolist (failure replay-failures)
         (format *error-output* "~A: private image replay failed: ~A: ~A~%"
                 (product-name) (first failure) (rest failure)))
       (unless pristine-p
         (user-init-load configuration))
       (provider-bootstrap-configuration configuration)
       (dolist (model (main--known-model-identifiers))
         (format t "~A~%" model))
       (force-output)))))

(-> main--update-command () clingon:command)
(defun main--update-command ()
  "Describe the launcher-owned update operation without starting a session."
  (make-command
   :name        "update"
   :description "install the latest packaged release and exit"
   :long-description
   "Source checkouts update through Git and ./script/bootstrap; Nix installations
update through their flake or Nix profile."
   :handler
   (lambda (command)
     (declare (ignore command))
     (error 'configuration-error
            :message (format nil "Run update through the installed ~A launcher."
                             (product-command-name))))))

(-> main--uninstall-command () clingon:command)
(defun main--uninstall-command ()
  "Describe the launcher-owned uninstall operation without starting a session."
  (make-command
   :name        "uninstall"
   :description "remove the installation and keep user data"
   :long-description
   "Removes the packaged installation, managed runtimes, built images, and
caches. Conversations, facts, agendas, image commits, settings, credentials,
and configuration stay. The stable launcher performs the removal before any
Lisp starts; on Windows it prints the folders to delete."
   :options     (list (make-option ':flag
                                   :long-name   "yes"
                                   :key         ':yes
                                   :description "skip the confirmation prompt"))
   :handler
   (lambda (command)
     (declare (ignore command))
     (error 'configuration-error
            :message (format nil "Run uninstall through the installed ~A launcher."
                             (product-command-name))))))

(-> main--normalize-update-arguments (list) list)
(defun main--normalize-update-arguments (arguments)
  "Validate standalone update syntax."
  (if (equal (first arguments) "update")
      (let ((tail (rest arguments)))
        (when (equal (last tail) '("--"))
          (setf tail (butlast tail)))
        (unless (or (null tail) (equal tail '("--help")) (equal tail '("-h")))
          (error 'configuration-error
                 :message (format nil "Usage: ~A update [--help]" (product-command-name))))
        (cons "update" (when tail '("--help"))))
      arguments))

(defvar *main-client-command-functions* nil
  "Each loaded client registers a function that creates its command.")

(defvar *main-world-commands-function* nil
  "The client function that constructs the world management commands.")

(-> main--top-level-command () clingon:command)
(defun main--top-level-command ()
  "Return Autolith's top-level command-line definition."
  (make-command
   :name         (product-command-name)
   :description  "a small, live, self-modifying Common Lisp agent"
   :long-description
   (format nil "The stable launcher also accepts --recovery and --from-source.
These options select how ~A starts before this command line is parsed.
Use -- to end option parsing. ~A update installs the latest packaged
release and exits without starting a session.
~A uninstall removes the installation and keeps user data."
           (product-name) (product-command-name) (product-command-name))
   :version      *autolith-version*
   :options      (main--session-options)
   :sub-commands (append (list (main--open-command) (main--new-command))
                         (mapcar #'funcall *main-client-command-functions*)
                         (list (main--client-command)
                               (main--auth-command)
                               (main--models-command)
                               (main--update-command)
                               (main--uninstall-command))
                         (when *main-world-commands-function*
                           (funcall *main-world-commands-function*)))
   :handler
   (lambda (command)
     (when (command-arguments command)
       (error 'configuration-error
              :message (format nil "Unknown command ~S."
                               (first (command-arguments command)))))
     (main--start-session command))))

(-> main--parse-command (clingon:command list) clingon:command)
(defun main--parse-command (command arguments)
  "Parse ARGUMENTS for COMMAND and exit on help, version or syntax errors."
  (handler-case
      (parse-command-line command arguments)
    (exit-error (condition)
      (uiop:quit (exit-error-code condition)))
    (error (condition)
      (format *error-output* "~&~A~%" condition)
      (uiop:quit 64))))

(-> daemon--command () clingon:command)
(defun daemon--command ()
  "Return the command for the supervised server."
  (make-command :name        "autolithd"
                :description "Run the supervised Autolith server."
                :version     *autolith-version*
                :options
                (cons (make-option ':string
                                   :long-name   "world-startup"
                                   :key         ':world-startup
                                   :parameter   "FILE"
                                   :description "claim the supervisor startup ticket"
                                   :hidden      t)
                      (main--session-options))))

(-> daemon-dispatch (list) null)
(defun daemon-dispatch (arguments)
  "Start the server for the supervisor ticket in ARGUMENTS."
  (let* ((command (main--parse-command (daemon--command) arguments))
         (ticket  (getopt* command ':world-startup)))
    (unless ticket
      (error 'configuration-error :message "autolithd requires a startup ticket."))
    (main--register-local-source-trees)
    (setf *world-pristine-p* (not (null (getopt* command ':pristine))))
    (let* ((immutable-p   (or *world-pristine-p* (not (null (getopt* command ':immutable)))))
           (configuration (main--session-configuration command immutable-p nil))
           (record        (world-startup-selection configuration ticket)))
      (main--run-server configuration record (or (getopt* command ':permissions)
                                                 (config :permission-mode configuration)
                                                 ':ask)))))

(-> main-dispatch (list) null)
(defun main-dispatch (arguments)
  "Dispatch validated Autolith ARGUMENTS inside the active process."
  (when (equal (first arguments) "client")
    (let* ((immutable-p (equal (second arguments) "--immutable"))
           (program     (if immutable-p (rest (rest arguments)) (rest arguments))))
      (when (equal (first program) "--")
        (unless (rest program)
          (error 'configuration-error :message "client requires a program after --."))
        (uiop:quit (main--run-independent-client (rest program) (main--world-configuration)
                                                 :immutable-p immutable-p)))))
  (setf arguments (main--normalize-update-arguments arguments))
  (cond
    ((and (= (length arguments) 3)
          (string= (first arguments)
                   *image-commit-replay-probe-argument*))
     (image-commit-replay-probe-main (second arguments)
                                     (third arguments)))
    ((equal arguments '("--model-catalog-worker"))
     (model-catalog--worker-main))
    ((equal arguments '("--telemetry-worker"))
     (telemetry--worker-main))
    ((equal arguments '("--worker"))
     (worker-main))
    (t
     (let ((command (main--parse-command (main--top-level-command) arguments)))
       (setf *world-pristine-p* (not (null (getopt* command ':pristine))))
       (funcall (command-handler command) command))))
  nil)

(-> main--startup-error-text (condition) string)
(defun main--startup-error-text (condition)
  "Include the observed lease owner when reporting a busy conversation."
  (let ((original (princ-to-string condition)))
    (if (typep condition 'conversation-in-use)
        (let ((pid (conversation-in-use-owner-pid condition)))
          (cond
            ((null pid)
             original)
            ((= pid (current-process-id))
             (format nil "~A This process holds the conversation lease." original))
            (t
             (format nil "~A Process ~D held the conversation lease when checked." original pid))))
        original)))

(-> main--restore-caller-asdf-environment () null)
(defun main--restore-caller-asdf-environment ()
  "Restore one captured caller environment after loading our system and dependencies.

The initialized ASDF configuration belongs to this image. Only the process
variables for later user and child consumers are restored here."
  (dolist (name '("CL_SOURCE_REGISTRY" "ASDF_OUTPUT_TRANSLATIONS"))
    (let* ((value-name (concatenate 'string "AUTOLITH_CALLER_" name))
           (state-name (concatenate 'string value-name "_STATE"))
           (state      (uiop:getenv state-name)))
      (when (member state '("set" "absent") :test #'equal)
        (if (equal state "set")
            (platform-setenv name (or (uiop:getenv value-name) ""))
            (platform-unsetenv name))
        (platform-unsetenv value-name)
        (platform-unsetenv state-name))))
  nil)

(defgeneric main--startup-failure-line (message stream)
  (:documentation "Return the startup failure MESSAGE formatted for STREAM."))

(defmethod main--startup-failure-line (message stream)
  "Return a plain diagnostic when no client has installed a formatter."
  (declare (ignore stream))
  (format nil "! ~A could not start: ~A" (product-name) message))

(-> main--run (list boolean) null)
(defun main--run (arguments daemon-p)
  "Run ARGUMENTS as a server if DAEMON-P or as a client otherwise and return NIL."
  ;; Save the loader environment before restoring the ASDF variables of the caller.
  (supervised-process-record-loader-environment)
  (main--restore-caller-asdf-environment)
  (shell-log-accounting-reset)
  (handler-case
      (if daemon-p
          (daemon-dispatch arguments)
          (main-dispatch arguments))
    (fatal-control-path-error (condition)
      (multiple-value-bind (status message) (main--launcher-exit condition)
        (format *error-output* "~&~A~%" message)
        (uiop:quit status)))
    ((or autolith-error world-protocol-error cl-llm-provider-api:provider-api-error) (condition)
      (format *error-output* "~A~%"
              (if daemon-p
                  (main--startup-error-text condition)
                  (main--startup-failure-line (main--startup-error-text condition)
                                              *error-output*)))
      (uiop:quit 64))
    ;; Ctrl-C outside the raw-mode terminal interface ends the command, after
    ;; unwinding its cleanup, with the shell's interrupt status.
    (#+sbcl sb-sys:interactive-interrupt
     #+miser miser-sys:interactive-interrupt ()
      (uiop:quit 130)))
  nil)

(-> main (list) null)
(defun main (arguments)
  "Run the client command in ARGUMENTS and return NIL."
  (main--run arguments nil))

(-> daemon-main (list) null)
(defun daemon-main (arguments)
  "Run the detached server with ARGUMENTS and return NIL on normal shutdown."
  (main--run arguments t))
