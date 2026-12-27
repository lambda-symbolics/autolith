(in-package #:autolith)

(defmethod main--start-session
    ((command clingon:command) &key open-requested-p open-id new-directory authenticate-p
                                    authentication-selection authentication-method)
  "Start an Autolith session from COMMAND and create a new channel for NEW-DIRECTORY when supplied."
  (main--register-local-source-trees)
  (let* ((pristine-p               (not (null (getopt* command ':pristine))))
         (read-only-p              (and open-requested-p (getopt command ':read-only)))
         (attachment-mode          (if read-only-p ':read-only ':control))
         (immutable-p              (or pristine-p
                                       (not (null (getopt* command ':immutable)))))
         (explicit-permission-mode (getopt* command ':permissions))
         (configuration
            (let ((base (main--session-configuration command immutable-p new-directory)))
              (terminal-theme-install (config :terminal-theme base))
              base))
         (permission-mode          (or (config :permission-mode configuration) ':ask))
         (conversation-id          open-id)
         (latest-p                 (and open-requested-p (null conversation-id)))
         (inbox-p                  (not (or open-requested-p conversation-id new-directory)))
         (image-state-loaded-p
           (and authenticate-p
                (or pristine-p
                    (not (typep *active-application* 'application))))))
    (when image-state-loaded-p
      (image-state-load configuration :pristine-p pristine-p))
    (when (main--client-site-init-p configuration :pristine-p pristine-p)
      (user-init-load-site configuration))
    (when authenticate-p
      (unless pristine-p
        (user-init-load configuration :layers '(:directory :user)))
      (main-authenticate (provider-bootstrap-configuration configuration)
                         authentication-selection
                         authentication-method))
    (when (and (main--interactive-input-p) (not pristine-p) (not authenticate-p))
      (user-init-load-client-layer configuration ':terminal))
    (when read-only-p
      (unless (main--interactive-input-p)
        (error 'configuration-error :message "Read-only opening requires an interactive terminal."))
      (when explicit-permission-mode
        (error 'configuration-error :message "--read-only cannot be combined with --permissions.")))
    (when (and (string-equal (software-type) "Linux")
               (not (application--command-sandbox-available-p)))
      (format *error-output* "~&~A: ~A~%"
              (product-name) (application--command-sandbox-unavailable-message))
      (force-output *error-output*))
    (unless (platform-supports-p *platform* ':detached-sessions)
      (error 'platform-capability-unavailable
             :capability ':detached-sessions
             :message    "Starting a world server requires detached-session support."))
    (if (main--interactive-input-p)
        (main--run-world-client
         configuration
         :permission-mode permission-mode
         :immutable-p     immutable-p
         :conversation-id conversation-id
         :attachment-mode attachment-mode
         :new-p           (not (null new-directory))
         :inbox-p         inbox-p
         :latest-p        latest-p
         :welcome-p       inbox-p
         :launch          (main--launch-options
                           command :permission-mode explicit-permission-mode))
        (let ((connection (world-startup-connect configuration :start-p         t
                                                               :permission-mode permission-mode
                                                               :immutable-p     immutable-p)))
          (unwind-protect
               (world-client-run-script connection
                                        :directory       (config :working-directory configuration)
                                        :conversation-id conversation-id
                                        :permission-mode permission-mode
                                        :launch          (main--launch-options
                                                          command :permission-mode explicit-permission-mode)
                                        :latest-p        latest-p)
            (world-mux-close connection)))))
  nil)

(-> main--interactive-input-p () boolean)
(defun main--interactive-input-p ()
  "Return true when standard input is a terminal someone types at, not piped input."
  (not (null (interactive-stream-p *standard-input*))))

(-> main--channel-failure (string condition) string)
(defun main--channel-failure (context condition)
  "Return sanitized CONTEXT with the public request message, if available."
  (sanitize-text (if (typep condition 'world-mux-request-error)
                     (format nil "~A: ~A" context (autolith-error-message condition))
                     context)
                 :single-line-p t))

(-> main--switch-failure (string condition) string)
(defun main--switch-failure (identifier condition)
  "Return a sanitized failure for a switch to channel IDENTIFIER."
  (main--channel-failure (format nil "could not switch to ~A" (conversation-identifier-display identifier))
                         condition))

(-> main--call-with-channel-wait (world-terminal-screen function &key (:startup-p boolean)) t)
(defun main--call-with-channel-wait (screen function &key startup-p)
  "Return the values of FUNCTION while one joined pump serves SCREEN."
  (let* ((owner     (current-thread))
         (lock      (make-lock "Autolith channel wait"))
         (changed   (make-condition-variable :name "Autolith channel wait"))
         (active-p  t)
         (failure   nil)
         (resized-p nil)
         (watch     nil)
         (pump      nil))
    (labels ((cancellation ()
               (sb-sys:without-interrupts
                 (with-lock-held (lock)
                   (when (typep failure 'world-terminal-client-cancelled) failure))))

             (wake-owner (condition)
               (when (sb-sys:without-interrupts
                       (with-lock-held (lock)
                         (when active-p
                           (setf failure condition))))
                 (interrupt-thread owner
                                   (lambda ()
                                     (when (sb-sys:without-interrupts
                                             (with-lock-held (lock) active-p))
                                      (error condition))))
                 t))

             (notice-resize ()
               (sb-sys:without-interrupts
                 (with-lock-held (lock)
                   (when active-p
                     (setf resized-p t)
                     (condition-notify changed)))))

             (wait-for-tick ()
               (sb-sys:without-interrupts
                 (with-lock-held (lock)
                   ;; The terminal has no input wakeup. Keep the existing readiness and paint cadence.
                   (loop while (and active-p (not resized-p))
                         while (condition-wait changed lock :timeout 0.025)))))

             (serve-terminal ()
               (handler-case
                   (loop
                     (multiple-value-bind (active resize)
                         (sb-sys:without-interrupts
                           (with-lock-held (lock)
                             (values active-p (shiftf resized-p nil))))
                       (unless active (return))
                       (when resize
                         (world-terminal-screen-refresh-size screen)))
                     (multiple-value-bind (event advanced-p)
                         (world-terminal-screen-buffer-input screen :startup-p startup-p)
                       (when event
                         (let ((cancelled-p
                                 (wake-owner (make-condition 'world-terminal-client-cancelled
                                                             :operation (if startup-p ':open ':switch)
                                                             :message   (if startup-p "Channel opening cancelled."
                                                                            "Channel switch cancelled.")))))
                           ;; A key read after retirement belongs to the view. EOF must also
                           ;; reach it after cancellation, since the raw stream may not be ready.
                           (when (or (not cancelled-p) (eq event ':stream-end))
                             (world-terminal-screen-queue-event screen event)))
                         (return))
                       (unless (and startup-p advanced-p)
                         (world-terminal-screen-tick screen)
                         (wait-for-tick))))
                 (error (condition)
                   (wake-owner condition))))

             (retire ()
               (with-lock-held (lock)
                  ;; The next owner must measure after installing its watch, even if
                  ;; SIGWINCH arrives while this pump joins or no watch is installed.
                  (setf active-p nil
                        *terminal-resize-pending-p* t)
                 (condition-notify changed)
                 failure)))
      ;; SIGWINCH can interrupt either thread. Mask local interrupts while the
      ;; lock is held, and retire before enabling any queued owner interrupt.
      (sb-sys:without-interrupts
        (unwind-protect
             (let ((*world-terminal-client-cancellation* #'cancellation))
               (setf watch (platform-watch-terminal-resize *platform* #'notice-resize))
               (when (shiftf *terminal-resize-pending-p* nil)
                 (notice-resize))
               (setf pump (make-thread #'serve-terminal :name "Autolith channel wait terminal"))
               (multiple-value-prog1
                   (sb-sys:with-local-interrupts (funcall function))
                 (when-let ((condition (retire)))
                   (error condition))))
          (retire)
          (unwind-protect
               (when pump
                 (sb-thread:join-thread pump :default nil))
            (when watch
              ; mallet:suppress no-ignore-errors -- releasing the watch must not mask the switch result
              (ignore-errors (platform-unwatch-terminal-resize *platform* watch)))))))))

(-> main--call-with-channel-loading
    (world-terminal-screen string function
     &key (:start-p boolean) (:boot-p boolean) (:agent-name (option string)) (:cancellable-p boolean)) t)
(defun main--call-with-channel-loading
    (screen title function &key start-p boot-p agent-name cancellable-p)
  "Pass FUNCTION a callback to update the loading screen as the channel opens.

The boot pump handles client cancellation. With CANCELLABLE-P, let Escape cancel a switch."
  (flet ((description (text)
           (if cancellable-p (format nil "~A (Esc: return)" text) text)))
    (world-terminal-screen-show-loading screen title :start-p start-p :boot-p boot-p
                                                    :agent-name  agent-name
                                                    :description (description "Connecting to world"))
    (flet ((load-channel ()
             (funcall function
                      (lambda (step text)
                        (world-terminal-screen-show-loading screen title
                                                           :step        step
                                                           :description (description text)
                                                           :agent-name  agent-name)))))
      (cond
        (boot-p
         (main--call-with-channel-wait screen #'load-channel :startup-p t))
        (cancellable-p
         (main--call-with-channel-wait screen #'load-channel))
        (t
         (load-channel))))))

(-> main--attach-world-channel
    (t string keyword
     &key (:screen world-terminal-screen) (:notice (option string)) (:client-version (option string))
          (:attached-function (option function)) (:wait-p boolean) (:initial-input list)
          (:update-notice (option string)) (:incarnation (option string)))
    list)
(defun main--attach-world-channel
    (connection identifier mode &key screen notice client-version attached-function wait-p initial-input
                                     update-notice incarnation)
  "Show channel IDENTIFIER on SCREEN until the terminal leaves it."
  (let ((boot-p (not (null (world-terminal-screen-boot-ui screen)))))
    (channel-view-run (channel-view-create connection identifier screen
                                           :read-only-p (eq mode ':read-only)
                                           :incarnation incarnation)
                      :notice            notice
                      :update-notice     update-notice
                      :client-version    client-version
                      :boot-p            boot-p
                      :boot-linger-p     (and boot-p (not wait-p) (config :boot-screen-linger-p))
                      :wait-function     (when wait-p
                                           (lambda (function)
                                             (main--call-with-channel-wait screen function)))
                      :attached-function attached-function
                      :initial-input     initial-input)))

(-> main--welcome-agent-counts (t string) (values integer integer))
(defun main--welcome-agent-counts (connection directory)
  "Return the total number of agents and the number in DIRECTORY as two values."
  (let ((workspaces (make-hash-table :test #'equal))
        (agents     nil)
        (workspace  (uiop:ensure-directory-pathname directory)))
    (main--map-catalogue
     connection
     (lambda (row)
       (case (getf row :kind)
         (:channel
          (when-let ((name (getf row :workspace)))
            (setf (gethash (getf row :channel-id) workspaces) (uiop:ensure-directory-pathname name))))
         (:participant
          (when (eq (getf row :participant-kind) ':agent)
            (push (getf row :channel-id) agents))))))
    (values (length agents)
            (count workspace agents :key (lambda (channel) (gethash channel workspaces)) :test #'equal))))

(-> main--welcome-frame
    (world-terminal-screen string &key (:total (option integer)) (:local (option integer))
     (:immutable-p boolean) (:tip list) (:height-limit (option integer)) (:notice (option string))
     (:update-notice (option string)))
    clinedi:frame-snapshot)
(defun main--welcome-frame
    (screen directory &key total local immutable-p tip notice height-limit update-notice)
  "Render safe client startup information centered in the current pane."
  (multiple-value-bind (height width) (world-terminal-screen-pane-size screen)
    (let* ((height        (if height-limit (min height height-limit) height))
           (content-width (clamp width 1 88))
           (terminal      (world-terminal-screen-terminal screen))
           (title
             (list (terminal-span ':brand (format nil "~:@(~A~) v~A" (product-name) *autolith-version*))))
           (details
             (list* (application--banner-metadata-field "workspace"
                     (sanitize-text directory :single-line-p t))
                    (application--banner-metadata-field
                     "agents" (if total (format nil "~D (~D here)" total local)
                                  "catalogue unavailable"))
                    (when immutable-p
                      (list (application--banner-metadata-field "mode" "immutable")))))
           (divider-width
             (min content-width
                  (loop for row in (cons title details) maximize (termdown:spans-width row))))
           (metadata
             (list* title (list (terminal-span ':dim (make-string divider-width :initial-element #\─)))
                    details))
           (header
             (cond
               ((>= content-width (+ (application--banner-logo-width)
                                     (text-cell-width *application-banner-gap*)
                                     *application-banner-minimum-metadata-width*))
                (application--banner-side-by-side-spans metadata content-width))
               (t
                (application--banner-stacked-spans metadata content-width))))
           (spans
             (append header
                     (when update-notice
                       (application--banner-terminate-row (list (terminal-span ':notice update-notice))))
                     (list (terminal-span ':dim "Sidebar: select channel. Enter: new. Ctrl-C/Z: quit.")
                           (terminal-span ':plain (format nil "~%"))))))
      (labels ((rows (content &optional (columns content-width))
                 (wrap-styled-text (terminal--spans-text content)
                                   (terminal--render-spans terminal content) columns)))
        (let* ((lines          (rows spans))
               (failure-rows   (when notice
                                 (rows (terminal-failure-line (sanitize-text notice :single-line-p t)) width)))
               (failure-height (min height (length failure-rows)))
               (banner-height  (- height failure-height))
               (warning        (rows (list (terminal-span ':notice
                                             (format nil "! ~A executes model-generated code with your user privileges.~%  Sandboxing is no substitute for human oversight."
                                                     (product-command-name))))))
               (tip-rows       (when tip (rows tip))))
          (when (> (length lines) banner-height)
            (setf lines
                  (rows (append
                         (loop for row in metadata append (application--banner-terminate-row row))
                         (nthcdr (length header) spans)))))
          (when (<= (+ (length lines) 1 (length warning)) banner-height)
            (setf lines (append lines (list (list "" "")) warning)))
          (when (and tip-rows (<= (+ (length lines) 1 (length tip-rows)) banner-height))
            (setf lines (append lines (list (list "" "")) tip-rows)))
          (let* ((block-width (loop for (text) in lines maximize (text-cell-width text)))
                 (top         (max 0 (floor (- banner-height (length lines)) 2)))
                 (left        (make-string (max 0 (floor (- width block-width) 2))
                                           :initial-element #\Space)))
            (clinedi:frame-snapshot-apply
             nil (append (loop for line in lines for row from top below banner-height
                               collect (list row (concatenate 'string left (second line))))
                         (loop for line in failure-rows for row from banner-height below height
                               collect (list row (second line))))
             :height height :width width :complete-p t)))))))

(-> main--welcome-context-usage (t configuration) list)
(defun main--welcome-context-usage (connection configuration)
  "Return zero usage and model limits from CONNECTION, or NIL if they are unavailable."
  (when (configuration-model-selected-p configuration)
    (handler-case
        (let* ((result  (world-mux-call
                         connection ':status
                         :fields (list :model    (config :model configuration)
                                       :provider (config :model-provider configuration))))
               (context (getf result :model-context))
               (window  (getf context :window))
               (limit   (getf context :compaction-limit)))
          (when (and (typep window '(integer 1)) (typep limit '(integer 1)) (<= limit window))
            (list :used 0 :window window :compaction-limit limit)))
      ((or autolith-error world-protocol-error) ()
        nil))))

(-> main--welcome-world-client
    (world-terminal-screen configuration &key (:connection t) (:directory string)
     (:immutable-p boolean) (:notice (option string)) (:update-notice (option string))
     (:launch list) (:input t))
    (option list))
(defun main--welcome-world-client
    (screen configuration &key connection directory immutable-p notice launch input update-notice)
  "Show startup information above the normal composer and retain its first input for a new channel."
  (let* ((overrides     (loop for (key setting) on '(:model :model :provider :model-provider) by #'cddr
                             for value = (getf launch key)
                             when value append (list setting value)))
         (configuration (apply #'configuration-copy configuration
                               :working-directory (pathname directory) overrides))
         (tip           (application--startup-tip-spans))
         (total         nil)
         (local         nil))
    (handler-case
        (multiple-value-setq (total local)
          (main--welcome-agent-counts connection directory))
      ((or autolith-error world-protocol-error) ()
        nil))
    (welcome-view-run
     screen configuration
     (lambda (height)
       (main--welcome-frame screen directory :total total :local local :immutable-p immutable-p
                           :tip tip :notice notice :update-notice update-notice :height-limit height))
     :input input :update-notice update-notice
     :context-usage (main--welcome-context-usage connection configuration))))

(-> main--run-world-client
    (configuration &key (:permission-mode keyword) (:immutable-p boolean)
     (:conversation-id (option string)) (:attachment-mode (member :control :read-only))
     (:new-p boolean) (:inbox-p boolean) (:latest-p boolean) (:welcome-p boolean)
     (:launch list))
    (values boolean list))
(defun main--run-world-client
    (configuration &key (permission-mode ':ask) immutable-p conversation-id (attachment-mode ':control)
                        new-p inbox-p latest-p welcome-p launch)
  "Serve one terminal and restore the previous terminal view if a channel switch fails."
  (let ((*configuration*  configuration)
        (connection       nil)
        (panel            nil)
        (screen           nil)
        (last-channel     nil)
        (final-exit       nil)
        (cleanup-failures nil)
        (launch-directory (namestring (config :working-directory configuration)))
        (pristine-warning (world-startup-pristine-warning configuration))
        (update-notice    (update-availability-notice
                           (update-availability-current
                            configuration (installation-provenance-detect configuration)))))
    (handler-case
        (unwind-protect
             (progn
              (setf connection (world-startup-connect configuration :start-p        t
                                                                   :permission-mode permission-mode
                                                                   :immutable-p     immutable-p
                                                                   :capabilities    '(:approvals :debugger :evaluation)))
              (setf panel (world-client-sidebar connection))
              (setf screen
                    (world-terminal-client-screen-create
                     :panel         panel
                     :configuration configuration))
              (multiple-value-bind (session-id started-p incarnation)
                  (main--call-with-channel-loading
                   screen (if welcome-p "Loading home" "Opening channel")
                   (lambda (progress)
                     (world-client-open connection :directory         launch-directory
                                                   :channel           conversation-id
                                                   :permission-mode   permission-mode
                                                   :new-p             new-p
                                                   :inbox-p           inbox-p
                                                   :latest-p          latest-p
                                                   :launch            (unless welcome-p launch)
                                                   :progress-function progress))
                   :start-p t
                   :boot-p  t)
                (when welcome-p
                  (setf session-id nil started-p nil incarnation nil))
                (loop with origin = nil
                      with origin-incarnation = nil
                      with switching-p = nil
                      with deletion-destination-p = nil
                      with restoring-p = nil
                      with client-version = *autolith-version*
                      with notice = pristine-warning
                      with pending-input = nil
                      for exit =
                        (handler-case
                            (if (null session-id)
                                (main--welcome-world-client
                                  screen configuration :connection connection :directory launch-directory
                                 :immutable-p   immutable-p
                                 :notice        (shiftf notice nil)
                                 :update-notice update-notice
                                 :launch        launch
                                 :input         (getf pending-input :payload))
                                (prog1
                                    (main--attach-world-channel
                                     connection session-id attachment-mode
                                     :incarnation       incarnation
                                     :initial-input     pending-input
                                     :screen            screen
                                     :notice            (shiftf notice nil)
                                     :client-version    (shiftf client-version nil)
                                     :update-notice     (unless welcome-p (shiftf update-notice nil))
                                     :wait-p            switching-p
                                     :attached-function (lambda ()
                                                          (setf (world-sidebar-current panel) session-id
                                                                last-channel session-id
                                                                switching-p nil
                                                                restoring-p nil
                                                                deletion-destination-p nil
                                                                started-p nil)))
                                  (setf pending-input nil)))
                           (terminal-fullscreen-unavailable (condition)
                             (error condition))
                          (error (condition)
                            (when started-p
                               (handler-case (world-mux-call connection ':park :channel-id session-id)
                                 ((or world-mux-request-error world-mux-interrupted) ()
                                   nil)))
                            (cond
                             (deletion-destination-p
                              (list ':attachment-lost :message
                                    (main--channel-failure "Channel deleted. Could not attach to the inbox" condition)))
                             (switching-p
                               (setf notice (main--switch-failure session-id condition)
                                     pending-input nil)
                              (list ':return))
                             (restoring-p
                              (setf last-channel nil)
                              (list :status 1 :message
                                    (main--channel-failure "Could not restore the source channel" condition)))
                             (t
                              (error condition)))))
                      do (case (first exit)
                           (:attachment-lost
                            (setf final-exit (list :status 1 :message (getf (rest exit) :message)))
                            (return))
                           (:return
                            (setf session-id origin
                                  incarnation origin-incarnation
                                  restoring-p (not (null origin))
                                  switching-p nil
                                  started-p nil))
                           (:retry-deletion-source
                            (handler-case
                                 (multiple-value-bind (source started source-incarnation)
                                     (world-client-open connection :channel session-id :permission-mode permission-mode
                                                                   :switch-p t)
                                   (unless (equal source session-id)
                                     (error 'configuration-error :message "The server did not reopen the source channel."))
                                   (setf started-p started
                                         incarnation source-incarnation
                                         notice (getf (rest exit) :message)
                                         restoring-p t switching-p nil))
                              (error (condition)
                                (setf final-exit (list :status 1 :message
                                                      (main--channel-failure "Could not restore the source channel" condition)))
                                (return))))
                           ((:switch :deleted-switch)
                            (let* ((target    (getf (rest exit) :session-id))
                                   (deleted-p (eq (first exit) ':deleted-switch)))
                              (setf origin (unless deleted-p session-id)
                                    origin-incarnation (unless deleted-p incarnation)
                                   pending-input (getf (rest exit) :initial-input))
                              (when deleted-p
                                (setf last-channel nil deletion-destination-p t))
                             (handler-case
                                 (progn
                                   (multiple-value-setq (session-id started-p incarnation)
                                     (main--call-with-channel-loading
                                      screen (if target "Loading channel" "Opening channel")
                                      (lambda (progress)
                                        (world-client-open connection :channel           target
                                                                       :directory        (unless (or origin deleted-p) launch-directory)
                                                                       :new-p            (getf (rest exit) :new-p)
                                                                       :launch           (unless (or origin deleted-p) launch)
                                                                      :permission-mode   permission-mode
                                                                      :switch-p          (not (null target))
                                                                      :progress-function progress))
                                      :cancellable-p t
                                      :agent-name    (when target (world-sidebar-agent-name panel target))))
                                   (when (and deleted-p (not (equal target session-id)))
                                     (error 'configuration-error :message "The server did not open the deletion destination."))
                                   (setf switching-p t))
                               (terminal-fullscreen-unavailable (condition)
                                 (error condition))
                               (error (condition)
                                (when deleted-p
                                 (setf final-exit (list :status 1 :message
                                                       (main--channel-failure "Channel deleted. Could not open the inbox" condition)))
                                 (return))
                                (setf notice (if target
                                                 (main--switch-failure target condition)
                                                 (main--channel-failure "Could not open a channel" condition))
                                      session-id origin
                                      incarnation origin-incarnation
                                       pending-input nil
                                      restoring-p (not (null origin))
                                      switching-p nil
                                      started-p nil)))))
                           (otherwise
                            (setf final-exit exit)
                            (return))))))
         (flet ((cleanup (stage function)
                  (handler-case (funcall function)
                    (error (condition)
                      (push (world-terminal--client-cleanup-failure stage condition) cleanup-failures)))))
           (when screen
             (cleanup "client-screen" (lambda () (world-terminal-client-screen-release screen))))
           (when connection
             (cleanup "world-connection" (lambda () (world-mux-close connection))))
           (when panel
             (cleanup "sidebar" (lambda () (world-sidebar-stop panel))))))
      (terminal-fullscreen-unavailable (condition)
        (setf final-exit (list :status 1 :message (princ-to-string condition))))
      (world-terminal-client-cancelled (condition)
        (unless (eq (autolith-protocol:world-terminal-error-operation condition) ':open)
          (error condition))))
    (world-terminal-relay-exit final-exit attachment-mode :session-id last-channel)
    (values t (when cleanup-failures (list :cleanup-failures (nreverse cleanup-failures))))))
