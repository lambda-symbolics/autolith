(in-package #:autolith)

;;;; -- Startup Dispatch --

(-> test-cli-world-client-start () null)
(defun test-cli-world-client-start ()
  "Test that open passes the designator and the attachment mode to the client."
  (with-test-configuration (configuration)
    (let ((calls nil))
      (test-call-with-function-replacements
       (list (list 'configuration-create
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     configuration))
             (list 'world-startup-selection (constantly nil))
             (list 'main--interactive-input-p (constantly t))
             (list 'main--run-world-client
                   (lambda (configuration &rest arguments)
                     (declare (ignore configuration))
                     (push (list (getf arguments :conversation-id)
                                 (getf arguments :attachment-mode)
                                 (getf arguments :latest-p))
                           calls))))
       (lambda ()
         (main-dispatch '("open" "@unloaded" "--read-only"))
         (main-dispatch '("open"))))
      (test-assert (equal (reverse calls) '(("@unloaded" :read-only nil) (nil :control t)))
                   "An explicit designator reaches the world client unchanged. A bare open selects the latest channel.")))
  nil)


;;;; -- Client Welcome --

(-> test-client-welcome-layout () null)
(defun test-client-welcome-layout ()
  "Test that the welcome screen fits the pane and counts agents by workspace without live hosts."
  (with-test-configuration (configuration root)
    (let ((directory  (world-workspace-name (config :working-directory configuration)))
          (connection (make-world-mux-connection :scope "test"))
          (catalogue  (world-catalogue-create configuration)))
      (world-channel-register configuration "blocal1" :workspace directory)
      (world-channel-register configuration "blocal2" :workspace directory)
      (world-channel-register configuration "bremote" :workspace (namestring (merge-pathnames "other/" root)))
      (test-call-with-function-replacements
       (list (list 'world-mux-call
                   (lambda (caller method &key fields)
                     (assert (and (eq caller connection) (eq method ':catalogue)))
                     (apply #'world-catalogue-page catalogue fields))))
       (lambda ()
         (multiple-value-bind (total local) (main--welcome-agent-counts connection directory)
           (test-assert (and (= total 3) (= local 2))
                        "Two local agents and one remote agent are counted by workspace.")))))
    (let* ((message (format nil "The channel is busy.~CWait for it.~C" #\Newline #\Escape))
           (refusal (make-condition 'world-mux-request-error :code ':conflict :message message
                                                            :details '("Private recovery data")))
           (notice  (main--switch-failure (format nil "target~C" #\Escape) refusal)))
      (test-assert (and (search (sanitize-text message :single-line-p t) notice)
                        (string= notice (sanitize-text notice :single-line-p t))
                        (not (search "Private" notice)))
                   "Only the sanitized public request message is displayed after a failed switch.")
      (test-assert (not (search "Private" (main--channel-failure
                                           "Could not open a channel"
                                           (make-condition 'simple-error :format-control "Private diagnostic data"))))
                   "Unexpected conditions are not printed in channel failure messages."))
    (test-call-with-function-replacements
     (list (list 'terminal--render-spans
                 (lambda (terminal spans) (declare (ignore terminal)) (terminal--spans-text spans))))
     (lambda ()
       (dolist (geometry '((120 32) (120 10) (60 10) (44 12) (20 8) (1 1)))
         (destructuring-bind (width height) geometry
            (let* ((terminal  (make-instance 'recording-terminal :columns width :rows height))
                   (screen    (world-terminal-screen-create :terminal terminal))
                   (notice    (update-availability-notice
                               (make-instance 'update-availability :tag "v99.0.0" :method ':nix)))
                   (failure   (format nil "Could not open a channel: ~C~{~A~^ ~}~C The final detail is visible."
                                      #\Escape (make-list 12 :initial-element "The requested channel is temporarily unavailable.") #\Return))
                   (failed    (main--welcome-frame screen "/launch/" :total 4 :local 2
                                                  :immutable-p t :update-notice notice :notice failure))
                   (fail-rows (coerce (clinedi:frame-snapshot-rows failed) 'list))
                   (frame     (main--welcome-frame screen "/launch/" :total 4 :local 2
                                                  :immutable-p t :update-notice notice))
                   (rows      (coerce (clinedi:frame-snapshot-rows frame) 'list))
                   (nonempty  (remove-if (lambda (row) (zerop (length (string-trim " " row)))) rows)))
             (test-assert (and (= (clinedi:frame-snapshot-height frame) height)
                               (= (clinedi:frame-snapshot-width frame) width)
                               (every (lambda (row) (<= (text-cell-width row) width)) (append rows fail-rows)))
                          "welcome fits wide, compact and one-cell geometry")
             (test-assert (and (plusp (length (string-trim " " (first (last fail-rows)))))
                               (every (lambda (row) (notany (lambda (char) (< (char-code char) 32)) row)) fail-rows)
                               (or (> height 1) (search "!" (first fail-rows))))
                          "A sanitized failure is visible immediately above the composer, even in one cell.")
             (when (= width 120)
               (let* ((block-width (loop for row in nonempty
                                         maximize (text-cell-width (string-left-trim " " row))))
                      (left        (loop for row in nonempty minimize (position-if-not (lambda (char) (char= char #\Space)) row))))
                 (test-assert (= left (floor (- width block-width) 2))
                              "center the actual content block within the pane")))
             (when (= height 32)
               (let* ((title  (format nil "~:@(~A~)" (product-name)))
                      (before (find-if (lambda (row) (search title row)) rows))
                      (after  (find-if (lambda (row) (search title row)) fail-rows)))
                 (test-assert (and before after (= (search title before) (search title after))
                                   (search "final detail" (format nil "~{~A~%~}" fail-rows)))
                              "Long failures retain the final detail without shifting the centered header.")))
             (when (>= width 44)
               (let ((text (format nil "~{~A~%~}" rows)))
                 (test-assert (and (search "99.0.0" text) (search "flake" text) (search "profile" text))
                              "welcome shows the available version and Nix update instructions")))
             (when (= height 32)
               (let ((text (format nil "~{~A~%~}" rows)))
                  (test-assert (and (search "/launch/" text) (search "4 (2 here)" text)
                                    (search "immutable" text))
                               "welcome shows launch workspace, durable counts and modes")))))))))
  nil)

(-> test-client-welcome-input () null)
(defun test-client-welcome-input ()
  "Check input startup, physical resize, quit and screen-preserving selection handoff."
  (with-test-configuration (configuration)
    (dolist (input '(:interrupt :enter #\Return #\Newline (:switch :session-id "b6uouHJ")
                     (:channel-command :new) "First request" "(+ 1 2)" "? (+ 1 2)"))
      (let* ((terminal                    (make-instance 'recording-terminal :columns 80 :rows 24))
             (screen                      (world-terminal-screen-create :terminal terminal))
             (event                       (cond
                                            ((characterp input)
                                             (with-input-from-string (stream (string input))
                                               (clinedi:read-event :stream stream)))
                                            ((stringp input)
                                             (list :paste input))
                                            (t
                                             input)))
             (events                      (append (list ':resize event)
                                                  (when (stringp input) (list ':submit))
                                                  (list ':stream-end)))
             (started-p                   nil)
             (stopped-p                   nil)
             (unwatched-p                 nil)
             (last-frame                  nil)
             (context-ui                  nil)
             (set-context-usage           (symbol-function 'terminal-ui-set-context-usage))
             (*terminal-resize-pending-p* nil))
        (test-call-with-function-replacements
         (list
          (list 'world-mux-call
                (lambda (connection method &key fields)
                  (declare (ignore connection))
                  (test-assert (and (eq method ':status)
                                    (equal (getf fields :model) (config :model configuration))
                                    (equal (getf fields :provider) (config :model-provider configuration)))
                               "The welcome query uses the selected model and provider.")
                  '(:model-context (:window 1048576 :compaction-limit 786432))))
          (list 'terminal-ui-set-context-usage
                (lambda (ui &rest arguments)
                  (setf context-ui ui)
                  (apply set-context-usage ui arguments)))
          (list 'main--welcome-agent-counts
                (lambda (connection directory)
                  (declare (ignore connection directory))
                  (values 0 0)))
          (list 'terminal-start (lambda (candidate) (declare (ignore candidate)) (setf started-p t)))
          (list 'terminal-stop (lambda (candidate) (when (eq candidate terminal) (setf stopped-p t))))
          (list 'platform-watch-terminal-resize
                (lambda (platform function) (declare (ignore platform function)) ':welcome-watch))
          (list 'platform-unwatch-terminal-resize
                (lambda (platform watch) (declare (ignore platform))
                  (setf unwatched-p (eq watch ':welcome-watch))))
          (list 'terminal-current-size (lambda () (values 12 44)))
          (list 'terminal-input-ready-p (lambda (candidate) (declare (ignore candidate)) t))
          (list 'terminal-read-event (lambda (candidate) (declare (ignore candidate)) (pop events)))
          (list 'world-terminal-screen-show-frame
                (lambda (candidate frame &rest arguments)
                  (declare (ignore arguments))
                  (setf last-frame frame (world-terminal-screen-frame candidate) frame))))
         (lambda ()
           (let ((exit (main--welcome-world-client
                        screen configuration
                        :directory "/launch/"
                        :launch    (list :model    (config :model configuration)
                                         :provider (config :model-provider configuration)))))
             (test-assert (and context-ui
                               (= 0 (terminal-ui-context-used context-ui))
                               (= 1048576 (terminal-ui-context-window context-ui))
                               (= 786432 (terminal-ui-context-compaction-limit context-ui)))
                          "The first welcome composer uses the limits from the server.")
             (test-assert (and started-p unwatched-p (not stopped-p)
                               (eq last-frame (world-terminal-screen-frame screen))
                               (= (clinedi:frame-snapshot-width last-frame) 44)
                               (= (clinedi:frame-snapshot-height last-frame) 12))
                          "welcome starts input, follows physical resize and releases only its watch on handoff")
             (test-assert (equal exit (cond
                                        ((stringp input)
                                         (list ':switch :new-p t :initial-input
                                               (list :action ':submit :payload input)))
                                        ((equal input '(:channel-command :new))
                                         (list ':switch :new-p t))
                                        (t
                                         (case input
                                           (:interrupt
                                            nil)
                                           ((:enter #\Return #\Newline)
                                            (list ':switch :new-p t))
                                           (otherwise
                                            input)))))
                          "navigation opens its target directly, while first submissions retain their input")
             (test-assert (search (config :model configuration)
                                  (clinedi:ansi-strip
                                   (format nil "~{~A~}" (coerce (clinedi:frame-snapshot-rows last-frame) 'list))))
                          "the welcome composer includes the configured modeline")))))))
  nil)

(-> test-client-welcome-boot () null)
(defun test-client-welcome-boot ()
  "Hold the initial welcome frame for input, then hand over to the sidebar and composer."
  (with-test-configuration (configuration)
    (dolist (mode '(:space :enter :detach :disabled))
      (let* ((terminal                    (make-instance 'queued-recording-terminal :columns 120 :rows 30))
             (panel                       (make-instance 'world-terminal-tests-panel :rows '("sidebar")))
             (screen                      (world-terminal-screen-create :terminal terminal :panel panel))
             (config                      (configuration-copy configuration :boot-screen-linger-p
                                                             (not (eq mode ':disabled))))
             (waiting-p                   (member mode '(:space :enter :detach)))
             (keys                        (if waiting-p
                                              (list (ecase mode (:space
                                                                 '(:insert " "))
                                                                (:enter
                                                                 ':submit)
                                                                (:detach
                                                                 ':interrupt))
                                                    '(:switch :session-id "from-sidebar"))
                                              (list '(:switch :session-id "from-sidebar"))))
             (read-event                  (symbol-function 'terminal-read-event))
             (*terminal-resize-pending-p* nil))
        (unwind-protect
             (progn
               (world-terminal-screen-show-loading screen "Loading home" :start-p t :boot-p t)
               (test-call-with-function-replacements
                (list (list 'platform-watch-terminal-resize (constantly nil))
                      (list 'terminal-input-ready-p (constantly t))
                      (list 'terminal-read-event
                            (lambda (candidate)
                              (if (not (eq candidate terminal))
                                  (funcall read-event candidate)
                                  (let ((event (pop keys)))
                                    (unless event (error "The welcome reader exhausted its input."))
                                    (if (and waiting-p keys)
                                        (test-assert
                                         (and (eq ':session (world-terminal-screen-painted-layout screen))
                                              (search *terminal-ui-boot-linger-prompt*
                                                      (recording-terminal-output terminal)))
                                         "the ready screen owns the full terminal before the first key")
                                        (test-assert (eq ':beside (world-terminal-screen-painted-layout screen))
                                                     "the composer and sidebar own the screen after handoff"))
                                    event)))))
                (lambda ()
                  (test-assert (equal (welcome-view-run
                                       screen config (lambda (height)
                                                       (main--welcome-frame screen "/launch/" :height-limit height)))
                                      (unless (eq mode ':detach) '(:switch :session-id "from-sidebar")))
                               "Space or Enter is consumed by boot, while Ctrl-C detaches")
                  (unless waiting-p
                    (test-assert (not (search *terminal-ui-boot-linger-prompt* (recording-terminal-output terminal)))
                                 "disabling the ready wait does not prompt")))))
          (world-terminal-screen-close screen)))))
  nil)

(-> test-client-initial-attach-boot () null)
(defun test-client-initial-attach-boot ()
  "Test that the first channel attachment waits for Space only when the client enables the wait."
  (with-test-configuration (configuration)
    (client-recovery-tests--call
     (lambda (connection identifier target)
       (dolist (linger-p '(t nil))
         (let* ((*configuration* (configuration-copy configuration :boot-screen-linger-p linger-p))
                (terminal        (make-instance 'queued-recording-terminal :columns 120 :rows 30))
                (panel           (make-instance 'world-terminal-tests-panel :rows '("sidebar")))
                (screen          (world-terminal-screen-create :terminal terminal :panel panel))
                (read-event      (symbol-function 'terminal-read-event))
                (reads           nil))
           (unwind-protect
                (progn
                  (world-terminal-screen-show-loading screen "Opening channel" :start-p t :boot-p t)
                  (when linger-p
                    (queued-recording-terminal-enqueue terminal '(:insert " ")))
                  (queued-recording-terminal-enqueue terminal ':detach)
                  (test-call-with-function-replacements
                   (list (list 'terminal--terminal-mode-or-nil (constantly t))
                         (list 'platform-watch-terminal-resize (constantly nil))
                         (list 'terminal-read-event
                               (lambda (candidate)
                                 (let ((event (funcall read-event candidate)))
                                   (when (eq candidate terminal)
                                     (push (list event (world-terminal-screen-painted-layout screen)) reads))
                                   event))))
                   (lambda ()
                     (main--attach-world-channel connection identifier ':read-only
                                                 :screen      screen
                                                 :incarnation (world-channel-target-incarnation target))))
                  (test-assert (equal (reverse reads)
                                      (if linger-p
                                          '(((:insert " ") :session) (:detach :beside))
                                          '((:detach :beside))))
                               "Space belongs to the ready screen when enabled. Detach belongs to the attached pane.")
                  (test-assert (eql linger-p (not (null (search *terminal-ui-boot-linger-prompt*
                                                               (recording-terminal-output terminal)))))
                               "The ready screen prompts for Space only when the wait is enabled."))
             (world-terminal-screen-close screen)))))))
  nil)

(-> test-client-boot-linger-setting () null)
(defun test-client-boot-linger-setting ()
  "Test that literal terminal settings read without writing and persist changes."
  (with-test-environment (("AUTOLITH_BOOT_LINGER" nil))
    (with-test-configuration (configuration)
      (let* ((*configuration*        configuration)
             (*terminal-theme*       *terminal-theme*)
             (*terminal-style-table* *terminal-style-table*)
             (terminal               (make-instance 'recording-terminal :columns 80 :rows 24))
             (screen                 (world-terminal-screen-create :terminal terminal))
             (view                   (channel-view-create (make-world-mux-connection) "bfirst1" screen))
             (preferences            (configuration-preferences-path configuration))
             (cases                  '((:boot-screen-linger-p t nil) (:terminal-theme :autolith :almighty))))
        (unwind-protect
             (flet ((submit (source)
                      "Run the local action for a parsed settings command."
                      (funcall (channel-view--local-action view (application-client--read-invocation source)))))
               (loop for (name initial) in cases
                     do (test-assert (and (submit (format nil "(settings ~S)" name))
                                          (eql initial (config name))
                                          (not (probe-file preferences)))
                                     "Reading a setting returns a value without creating preferences."))
               (test-assert (null (channel-view--local-action view '(settings :boot-screen-linger-p (not t))))
                            "A computed setting value is left to server evaluation.")
               (loop for (name nil value) in cases
                     do (submit (format nil "(settings ~S ~S)" name value))
                        (let ((fresh (configuration-create
                                      :config-root                 (config :config-root configuration)
                                      :defer-provider-validation-p t)))
                          (test-assert (and (eql value (config name))
                                            (eql value (config name fresh))
                                            (eq ':durable (configuration-setting-source fresh name)))
                                       "A supplied value takes effect in the current and next client.")))
               (test-assert (eq *terminal-theme* (terminal-theme-find ':almighty))
                            "The theme command installs the selected theme in the terminal."))
          (world-terminal-screen-close screen)))))
  nil)

(-> test-cli-product-identity () null)
(defun test-cli-product-identity ()
  "Test that CLI text uses the configured product and launcher names."
  (loop for (product command expected-product expected-command)
          in (list (list nil nil "Autolith" "autolith")
                   (list "" "" "Autolith" "autolith")
                   (list "Autolith: Braiins Edition" "iilith" "Autolith: Braiins Edition" "iilith")
                   (list (format nil "Two~%Lines") "cmd" nil "cmd"))
        do (with-test-environment (("AUTOLITH_PRODUCT_NAME" product)
                                   ("AUTOLITH_COMMAND_NAME" command))
             (test-assert (not (find #\Newline (product-name)))
                          "the product name is one line of text")
             (when expected-product
               (test-assert (string= (product-name) expected-product)
                            "the product name follows AUTOLITH_PRODUCT_NAME")
               (test-assert
                (string= (main--startup-failure-line "timeout" (make-broadcast-stream))
                         (format nil "! ~A could not start: timeout" expected-product))
                "the startup failure line contains the product name"))
             (test-assert (string= (clingon:command-name (main--top-level-command))
                                   expected-command)
                          "the top-level command takes the configured command name")
             (test-assert
              (handler-case
                  (progn
                    (main--normalize-update-arguments (list "update" "extra"))
                    nil)
                (configuration-error (condition)
                  (string= (autolith-error-message condition)
                           (format nil "Usage: ~A update [--help]" expected-command))))
              "the update usage text contains the configured command name")))
  nil)

(-> test-cli-startup-failure-line () null)
(defun test-cli-startup-failure-line ()
  "Test a failed start reports one marked line, styled only for a styled terminal."
  (dolist (styled-p '(nil t))
    (test-call-with-function-replacements
     (list (list 'main--output-styled-p
                 (lambda (stream)
                   (declare (ignore stream))
                   styled-p)))
     (lambda ()
       (let ((line     (main--startup-failure-line "World server response timeout" *error-output*))
             (expected "! Autolith could not start: World server response timeout")
             (sequence (terminal-style-sequence ':failure)))
         (if (and styled-p sequence)
             (test-assert (string= line (concatenate 'string sequence expected *terminal-style-reset*))
                          "a styled terminal shows the whole line in the failure style")
             (test-assert (string= line expected)
                          "other output shows the plain marked line"))))))
  nil)
