(in-package #:autolith)

(load (merge-pathnames "../script/roots.lisp" *load-truename*))

;;;; -- Recovery State --

(defparameter *recovery-image-protocol-version* 2
  "The launcher handshake version implemented by this pristine recovery image.")

(defclass recovery-context ()
  ((source-root
    :initarg       :source-root
    :reader        recovery-context-source-root
    :type          pathname
    :documentation "The stable Autolith source checkout containing revision history.")
   (worktree-root
    :initarg       :worktree-root
    :reader        recovery-context-worktree-root
    :type          pathname
    :documentation "The directory for exact-commit recovery worktrees."))
  (:documentation "Stable paths available to the pristine recovery image."))

(defclass recovery-terminal-state ()
  ((settings
    :initarg       :settings
    :reader        recovery-terminal-state-settings
    :type          (or null string)
    :documentation "The trusted STTY settings captured before a recovered session starts."))
  (:documentation "Terminal state restored after a recovered session ends."))

(serapeum:-> recovery-context-create (pathname) recovery-context)
(defun recovery-context-create (source-root)
  "Return recovery context rooted at SOURCE-ROOT and XDG user directories."
  (make-instance
   'recovery-context
   :source-root   (uiop:ensure-directory-pathname source-root)
   :worktree-root (merge-pathnames "recovery-worktrees/"
                                   (autolith-application-root :data))))

(serapeum:-> recovery-terminal-state-capture () recovery-terminal-state)
(defun recovery-terminal-state-capture ()
  "Capture the current terminal settings without failing on non-terminal input."
  (make-instance
   'recovery-terminal-state
   :settings
   (handler-case
       (let ((settings
               (string-trim
                '(#\Space #\Tab #\Newline #\Return)
                (uiop:run-program '("stty" "-g")
                                  :input        ':interactive
                                  :output       ':string
                                  :error-output ':output))))
         (and (plusp (length settings)) settings))
     (error ()
       nil))))

(serapeum:-> recovery-terminal-state-restore (recovery-terminal-state) null)
(defun recovery-terminal-state-restore (state)
  "Restore trusted terminal STATE and disable presentation modes left by a failed session."
  (let ((settings (recovery-terminal-state-settings state)))
    (when settings
      (ignore-errors
        (uiop:run-program (list "stty" settings)
                          :input        ':interactive
                          :output       nil
                          :error-output nil)))
    (ignore-errors
      (with-open-file (stream #P"/dev/tty"
                              :direction         ':output
                              :if-does-not-exist nil
                              :external-format   ':utf-8)
        (when stream
          (format stream "~C[?2004l~C[?25h~C[0m"
                  #\Escape #\Escape #\Escape)
          (finish-output stream)))))
  nil)


;;;; -- Safe Data and Presentation --

(serapeum:-> recovery-sanitize-text (t) string)
(defun recovery-sanitize-text (value)
  "Return VALUE as one terminal-safe line without C0, C1, or escape controls."
  (let ((text (if (stringp value) value (princ-to-string value))))
    (map 'string
         (lambda (character)
           (let ((code (char-code character)))
             (if (or (< code 32)
                     (= code 127)
                     (<= 128 code 159))
                 #\Space
                 character)))
         text)))

(serapeum:-> recovery-print-introduction () null)
(defun recovery-print-introduction ()
  "Print the recovery banner to the error output."
  (let ((styled-p
          (and (interactive-stream-p *error-output*)
               (null (uiop:getenv "NO_COLOR")))))
    (when styled-p
      (format *error-output* "~C[1;31m" #\Escape))
    (write-line "RECOVERY IMAGE" *error-output*)
    (when styled-p
      (format *error-output* "~C[0m" #\Escape))
    (format *error-output*
            "Recovery boots pristine committed source.~2%")
    (finish-output *error-output*))
  nil)

(serapeum:-> recovery-identifier-p (t) boolean)
(defun recovery-identifier-p (value)
  "Return true for a bounded path-component-safe checkout identifier."
  (and (stringp value)
       (plusp (length value))
       (<= (length value) 128)
       (every (lambda (character)
                (or (alphanumericp character) (char= character #\-)))
              value)
       t))

(serapeum:-> recovery-git-commit-p (t) boolean)
(defun recovery-git-commit-p (value)
  "Return true when VALUE is one full hexadecimal Git object identifier."
  (and (stringp value)
       (= (length value) 40)
       (every (lambda (character) (digit-char-p character 16)) value)
       t))


;;;; -- Conversation Identifiers --

(serapeum:-> recovery-conversation-identifier-stored-p (t) boolean)
(defun recovery-conversation-identifier-stored-p (value)
  "Return true when VALUE is one stored short conversation identifier."
  (and (stringp value)
       (= (length value) 7)
       (every
        (lambda (character)
          (find character
                "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz"
                :test #'char=))
        value)
       t))

(serapeum:-> recovery-conversation-identifier-normalize-display (string) string)
(defun recovery-conversation-identifier-normalize-display (identifier)
  "Return stored syntax for a displayed short IDENTIFIER, otherwise IDENTIFIER."
  (if (and (= (length identifier) 8)
           (char= (char identifier 1) #\-)
           (recovery-conversation-identifier-stored-p
            (concatenate 'string
                         (subseq identifier 0 1)
                         (subseq identifier 2))))
      (concatenate 'string
                   (subseq identifier 0 1)
                   (subseq identifier 2))
      identifier))

(serapeum:-> recovery-normalize-forwarded-arguments
    (list)
    list)
(defun recovery-normalize-forwarded-arguments (arguments)
  "Return restart-safe application ARGUMENTS with the channel ID of an explicit open resolved."
  (let ((normalized nil)
        (remaining  arguments))
    (loop while remaining
          for argument = (pop remaining)
          do (if (and (stringp argument)
                      (string= argument "--world-startup"))
                 ;; This one-shot startup record was claimed before the active
                 ;; process failed and cannot be reused by recovery.
                 (when remaining
                   (pop remaining))
                 (push argument normalized)))
    (setf normalized (nreverse normalized))
    (loop for remaining on normalized
          when (and (stringp (first remaining))
                    (string= (first remaining) "open")
                    (rest remaining)
                    (stringp (second remaining))
                    (plusp (length (second remaining)))
                    (not (uiop:string-prefix-p "-" (second remaining))))
            do (setf (second remaining)
                     (recovery-conversation-identifier-normalize-display (second remaining)))
               (return))
    normalized))


;;;; -- Exact Source Boot --

(serapeum:-> recovery-git-output (pathname list) string)
(defun recovery-git-output (repository arguments)
  "Return trimmed output from one Git command in REPOSITORY."
  (string-trim
   '(#\Space #\Tab #\Newline #\Return)
   (uiop:run-program
    (append (list "git" "-C" (namestring repository)) arguments)
    :output       ':string
    :error-output ':output)))

(serapeum:-> recovery-jj-p (pathname) boolean)
(defun recovery-jj-p (repository)
  "Return true when REPOSITORY is a jj workspace."
  (not (null (probe-file (merge-pathnames ".jj/" repository)))))

(serapeum:-> recovery-jj-output (pathname list) string)
(defun recovery-jj-output (repository arguments)
  "Return trimmed output from one jj command in REPOSITORY."
  (string-trim
   '(#\Space #\Tab #\Newline #\Return)
   (uiop:run-program
    (append (list "jj" "--no-pager" "--color" "never"
                  "--repository" (namestring repository))
            arguments)
    :output ':string :error-output ':string)))

(serapeum:-> recovery-source-commit (recovery-context) string)
(defun recovery-source-commit (context)
  "Return the validated committed parent/HEAD at CONTEXT's source root."
  (let* ((source-root (recovery-context-source-root context))
         (commit
           (if (recovery-jj-p source-root)
               (recovery-jj-output
                source-root '("--ignore-working-copy" "log" "--no-graph"
                              "-r" "@-" "-T" "commit_id"))
               (recovery-git-output
                source-root '("rev-parse" "--verify" "HEAD^{commit}")))))
    (unless (recovery-git-commit-p commit)
      (error "The current source revision is not one full Git commit."))
    commit))

(serapeum:-> recovery-source-checkout-valid-p (pathname string) boolean)
(defun recovery-source-checkout-valid-p (checkout commit)
  "Return true when CHECKOUT is a clean private copy of COMMIT."
  (handler-case
      (if (recovery-jj-p checkout)
          (and (string= (recovery-jj-output
                         checkout '("log" "--no-graph" "-r" "@-" "-T" "commit_id"))
                        commit)
               (zerop (length (recovery-jj-output
                               checkout (list "diff" "--from" commit "--to" "@"
                                              "--name-only"))))
               t)
          (and (string= (recovery-git-output checkout '("rev-parse" "HEAD"))
                        commit)
               (zerop (length (recovery-git-output
                               checkout '("status" "--porcelain"))))
               t))
    (error ()
      nil)))

(serapeum:-> recovery--copy-object-store (pathname pathname) null)
(defun recovery--copy-object-store (source destination)
  "Copy Git object bytes without hard links, retaining existing destination files."
  (labels ((copy-directory (directory)
             (ensure-directories-exist
              (merge-pathnames (enough-namestring directory source) destination))
             (dolist (file (uiop:directory-files directory))
               (let ((target (merge-pathnames (enough-namestring file source) destination)))
                 (unless (probe-file target)
                   (uiop:copy-file file target))))
             (dolist (child (uiop:subdirectories directory))
               (copy-directory child))))
    (copy-directory source))
  nil)

(serapeum:-> recovery-jj-source-checkout (pathname pathname string) null)
(defun recovery-jj-source-checkout (source-root checkout commit)
  "Create an isolated jj checkout of COMMIT without changing SOURCE-ROOT.

Copy only Git objects, not source workspaces, configuration or indexes. A
private ref makes even unexported jj commits available to the new repository.
Colocation lets older committed source use its original Git provenance code."
  (let* ((git-root
           (uiop:ensure-directory-pathname
            (recovery-jj-output source-root '("--ignore-working-copy" "git" "root"))))
         (objects         (merge-pathnames "objects/" git-root))
         (private-objects (merge-pathnames ".git/objects/" checkout))
         (reference       (merge-pathnames ".git/refs/heads/recovery-source" checkout)))
    (uiop:run-program
     (list "jj" "--no-pager" "--color" "never" "git" "init" "--colocate"
           (namestring checkout))
     :output ':string :error-output ':string)
    (recovery--copy-object-store objects private-objects)
    (ensure-directories-exist reference)
    (with-open-file (stream reference :direction ':output :if-exists ':supersede
                                     :if-does-not-exist ':create)
      (write-line commit stream))
    (recovery-jj-output checkout '("git" "import"))
    (recovery-jj-output checkout (list "new" commit)))
  nil)

(serapeum:-> recovery-source-checkout
    (recovery-context string string)
    pathname)
(defun recovery-source-checkout (context commit identifier)
  "Return a private clean checkout of COMMIT named by safe IDENTIFIER."
  (unless (and (recovery-git-commit-p commit)
               (recovery-identifier-p identifier))
    (error "Invalid recovery source identity."))
  (let* ((root     (recovery-context-worktree-root context))
         (checkout (merge-pathnames (format nil "~A/" identifier) root)))
    (when (and (probe-file checkout)
               (not (recovery-source-checkout-valid-p checkout commit)))
      (uiop:delete-directory-tree checkout
                                  :validate          t
                                  :if-does-not-exist ':ignore))
    (unless (probe-file checkout)
      (ensure-directories-exist root)
      (let ((temporary
              (merge-pathnames
               (format nil ".~A.~D.tmp/" identifier
                       (#+sbcl sb-posix:getpid #+miser miser-sys:getpid))
               root)))
        (when (probe-file temporary)
          (uiop:delete-directory-tree temporary
                                      :validate          t
                                      :if-does-not-exist ':ignore))
        (unwind-protect
             (progn
               (let ((source-root (recovery-context-source-root context)))
                 (if (recovery-jj-p source-root)
                     (recovery-jj-source-checkout source-root temporary commit)
                     (progn
                       (uiop:run-program
                        (list "git" "clone" "--quiet" "--no-checkout"
                              "--no-hardlinks" (namestring source-root)
                              (namestring temporary))
                        :output ':string :error-output ':output)
                       (recovery-git-output temporary
                                            (list "checkout" "--quiet" "--detach"
                                                  commit)))))
               (unless (recovery-source-checkout-valid-p temporary commit)
                 (error "The private recovery checkout failed validation."))
               (rename-file temporary checkout))
          (when (probe-file temporary)
            (uiop:delete-directory-tree temporary
                                        :validate          t
                                        :if-does-not-exist ':ignore)))))
    checkout))

(serapeum:-> recovery-project-setup (recovery-context) (or null pathname))
(defun recovery-project-setup (context)
  "Return the usable locked dependency setup for recovery children, if any."
  (let ((override (uiop:getenv "AUTOLITH_PROJECT_SETUP"))
        (source-setup
          (merge-pathnames ".qlot/setup.lisp"
                           (recovery-context-source-root context))))
    (cond
      ((and override (plusp (length override)) (probe-file override))
       (pathname override))
      ((probe-file source-setup)
       source-setup)
      (t
       nil))))

(serapeum:-> recovery-prepare-source-environment
    (recovery-context pathname)
    null)
(defun recovery-prepare-source-environment (context source-root)
  "Point recovered children at SOURCE-ROOT and the original dependency store."
  #+sbcl (sb-posix:setenv "AUTOLITH_SOURCE_ROOT" (namestring source-root) 1)
  #+miser (setf (miser-sys:getenv "AUTOLITH_SOURCE_ROOT") (namestring source-root))
  (let ((project-setup (recovery-project-setup context)))
    (if project-setup
        (progn
          #+sbcl (sb-posix:setenv "AUTOLITH_PROJECT_SETUP" (namestring project-setup) 1)
          #+miser (setf (miser-sys:getenv "AUTOLITH_PROJECT_SETUP") (namestring project-setup)))
        (progn
          #+sbcl (sb-posix:unsetenv "AUTOLITH_PROJECT_SETUP")
          #+miser (setf (miser-sys:getenv "AUTOLITH_PROJECT_SETUP") nil))))
  nil)

(serapeum:-> recovery-boot-source
    (recovery-context list)
    integer)
(defun recovery-boot-source (context forwarded-arguments)
  "Boot clean committed source with FORWARDED-ARGUMENTS and return its status."
  (let* ((commit         (recovery-source-commit context))
         (identifier     (format nil "source-~A" commit))
         (checkout       (recovery-source-checkout context commit identifier))
         (launcher       (merge-pathnames #+miser "script/run-miser.lisp"
                                          #-miser "bin/autolith-active"
                                          checkout))
         (sbcl-command   #+miser (or (uiop:getenv "AUTOLITH_MISER")
                                     (and (miser-sys:executable-pathname)
                                          (uiop:native-namestring (miser-sys:executable-pathname)))
                                     "miser")
                         #-miser (or (uiop:getenv "AUTOLITH_SBCL") "sbcl"))
         (terminal-state (recovery-terminal-state-capture)))
    (unless (probe-file launcher)
      (error "The clean source checkout lacks ~A." launcher))
    (format *error-output*
            "Starting clean committed source ~A.~%"
            (recovery-sanitize-text commit))
    (recovery-prepare-source-environment context checkout)
    (unwind-protect
         (let ((process
                 (uiop:launch-program
                  (append #+miser (list sbcl-command (uiop:native-namestring launcher))
                          #-miser (list sbcl-command
                                        "--noinform"
                                        "--script"
                                        (namestring launcher))
                          forwarded-arguments)
                  :directory    checkout
                  :input        ':interactive
                  :output       ':interactive
                  :error-output ':interactive
                  :wait         nil)))
           (uiop:wait-process process))
      (recovery-terminal-state-restore terminal-state))))

(serapeum:-> recovery-boot-source-with-report (recovery-context list) integer)
(defun recovery-boot-source-with-report (context forwarded-arguments)
  "Boot clean committed source and report an unsuccessful exit."
  (let ((status (recovery-boot-source context forwarded-arguments)))
    (unless (zerop status)
      (format *error-output* "Clean committed source exited with status ~D.~%" status))
    status))


;;;; -- Argument Parsing and Entry --

(serapeum:-> recovery-parse-arguments (list) list)
(defun recovery-parse-arguments (arguments)
  "Return the application arguments of ARGUMENTS without a leading \"--\"."
  (if (equal (first arguments) "--")
      (rest arguments)
      arguments))

(serapeum:-> recovery-run (list) integer)
(defun recovery-run (arguments)
  "Run pristine recovery using complete command-line ARGUMENTS."
  (let ((source-root
          (uiop:ensure-directory-pathname
           (or (first arguments)
               (error "The recovery image needs the source root.")))))
    (if (equal (rest arguments) '("--probe"))
        (progn
          (let ((*print-readably* t))
            (prin1 (list :recovery-probe
                         :version *recovery-image-protocol-version*
                         :sbcl-version             (lisp-implementation-version)
                         :operating-system         (software-type)
                         :operating-system-version (software-version)
                         :architecture             (machine-type)))
            (terpri)
            (finish-output))
          0)
        (let ((context   (recovery-context-create source-root))
              (forwarded (recovery-normalize-forwarded-arguments
                          (recovery-parse-arguments (rest arguments)))))
          (recovery-print-introduction)
          (recovery-boot-source-with-report
           context (adjoin "--pristine" forwarded :test #'string=))))))

(serapeum:-> recovery-main () null)
(defun recovery-main ()
  "Run the pristine recovery core and terminate with its explicit status."
  (#+sbcl sb-ext:disable-debugger #+miser miser-ext:disable-debugger)
  (restart-case
      (handler-case
          (uiop:quit (recovery-run (uiop:command-line-arguments)))
        ;; Ctrl-C stops recovery after its cleanup unwinds, without a backtrace.
        (#+sbcl sb-sys:interactive-interrupt
         #+miser miser-sys:interactive-interrupt ()
          (uiop:quit 130))
        (error (condition)
          (format *error-output* "Recovery could not continue: ~A~%"
                  (recovery-sanitize-text condition))
          (uiop:quit 1)))
    (abort ()
      :report "Exit the pristine Autolith recovery image."
      (uiop:quit 1)))
  nil)

(serapeum:-> recovery-image-save (pathname) null)
(defun recovery-image-save (pathname)
  "Save the current minimal image to PATHNAME with RECOVERY-MAIN as its entry."
  (ensure-directories-exist pathname)
  #+sbcl
  (sb-ext:save-lisp-and-die (namestring pathname)
                            :toplevel    #'recovery-main
                            :executable  nil
                            :purify      t
                            :compression nil)
  #+miser
  (miser-exe:save-the-world pathname
                            :toplevel #'recovery-main
                            :exit     nil)
  nil)
