(in-package #:autolith)

;;;; -- Authentication Interactions --

(-> application-authentication--provider-items (application boolean) list)
(defun application-authentication--provider-items (application onboarding-p)
  "Return a list of choices for registered providers in APPLICATION.
If ONBOARDING-P is true, include a choice to keep the current account."
  (let ((current (configuration-model-provider-name (application-configuration application))))
    (append
     (if onboarding-p
         '((:name "skip" :value :skip :description "Keep the current account")))
     (loop for registration in (provider-registrations)
           for name = (provider-registration-name registration)
           collect (list :name        name
                         :argument    nil
                         :description (format nil "~A~A"
                                              (or (provider-registration-description registration)
                                                  "registered provider")
                                              (if (equal name current) " (current provider)" "")))))))

(-> application-authentication--provider-visible-count (application) (integer 1))
(defun application-authentication--provider-visible-count (application)
  "Return the native provider list height for local or hosted clients."
  (let ((ui (and (slot-boundp application 'ui) (application-ui application))))
    (if (and ui (not (terminal-ui-fullscreen-p ui)))
        *terminal-ui-visible-completions*
        20)))

(-> application-authentication--pick (application boolean) (values (option string) t keyword))
(defun application-authentication--pick (application onboarding-p)
  "Return the provider, method and outcome of the authentication pickers."
  (loop
    (multiple-value-bind (name status)
        (application--pick-identifier
         application :title "pick the provider to authenticate"
         :items             (application-authentication--provider-items application onboarding-p)
         :visible-count     (application-authentication--provider-visible-count application)
         :initial-name      (if onboarding-p
                                "skip"
                                (configuration-model-provider-name (application-configuration application)))
         :search-p          t
         :usage             "Usage: (auth \"PROVIDER\")"
         :empty-notice      "No registered providers exist.")
      (cond
        ((null name)
         (return (values nil nil status)))
        ((eq name ':skip)
         (return (values nil nil ':skipped)))
        ((and onboarding-p (string= name "chatgpt"))
         (multiple-value-bind (method status)
             (application--pick-identifier
              application :title "Choose a ChatGPT sign-in method"
              :items             '((:name "browser" :value :browser :description "Use a browser on the server host")
                                   (:name "device-code" :value :device-code :description "Use a browser on any machine"))
              :initial-name      "browser")
           (cond
             (method
              (return (values name method ':accepted)))
             ((not (eq status ':cancelled))
              (return (values nil nil status))))))
        (t
         (return (values name nil ':accepted)))))))

(-> application-authentication--await (application-interaction) (values t keyword))
(defun application-authentication--await (interaction)
  "Wait for INTERACTION. Return the private answer and :ACCEPTED,
or NIL and the reason if no answer was accepted."
  (multiple-value-bind (action value reason) (application-interaction-await interaction)
    (cond
      ((not (eq reason ':accepted))
       (values nil reason))
      ((eq action ':cancel)
       (values nil ':cancelled))
      (t
       (values value ':accepted)))))

(-> application-authentication--read-key
    (application string &key (:note (option string)) (:exit symbol)) string)
(defun application-authentication--read-key (application label &key note exit)
  "Read an API key from the admitted owner of a protected form."
  (let ((interaction
          (application-interaction-open
           application :kind ':form :protected-p t
           :title           (format nil "~A authentication" label)
           :content         (list :body-spans (application-transcript--notice
                                               (api-key--prompt-spans label :note note)))
           :actions         '((:id :submit :label "Save key") (:id :cancel :label "Cancel"))
           :answer-schema   '((:action :submit :schema (:type :string))
                              (:action :cancel :schema (:type :null)))
           :validate-answer (lambda (action value)
                              (or (eq action ':cancel)
                                  (if (find-if-not (lambda (character)
                                                     (find character *line-whitespace*))
                                                   value)
                                      t))))))
    (unless interaction
      (throw exit ':disconnected))
    (unwind-protect
         (multiple-value-bind (value status) (application-authentication--await interaction)
           (unless (eq status ':accepted)
             (throw exit status))
           (let ((reason (application-interaction-close interaction)))
             (unless (eq reason ':closed)
               (throw exit reason)))
           value)
      (application-interaction-close interaction))))

(-> application-authentication--wait (application-interaction function symbol) t)
(defun application-authentication--wait (interaction wait exit)
  "Call WAIT and return the values if INTERACTION closes normally.
Throw the reason to EXIT if INTERACTION is cancelled or closed for another
reason, even if WAIT returns before the close is checked."
  (sb-sys:without-interrupts
    (let ((waiting-p t)
          (target    (current-thread))
          (watcher   nil))
      (unwind-protect
           (progn
             (setf watcher
                   (make-thread
                    (lambda ()
                      (multiple-value-bind (value status) (application-authentication--await interaction)
                        (declare (ignore value))
                        (unless (eq status ':closed)
                          (interrupt-thread target
                                            (lambda ()
                                              (if waiting-p (throw exit status)))))))
                    :name "Autolith authentication cancellation"))
             (multiple-value-prog1
                 (sb-sys:with-local-interrupts (funcall wait))
                 (let ((reason (application-interaction-close interaction)))
                   (unless (eq reason ':closed)
                     (throw exit reason)))))
        (setf waiting-p nil)
        (application-interaction-close interaction)
        (if watcher (join-thread watcher))))))

(-> application-authentication--challenge
    (application &key (:title string) (:body string) (:wait function) (:exit symbol)) t)
(defun application-authentication--challenge (application &key title body wait exit)
  "Show TITLE and BODY in a protected page in APPLICATION. Return the values from WAIT.
Throw the reason to EXIT if the page cannot be opened, is cancelled, or loses the owner."
  (let ((interaction
          (application-interaction-open
           application :kind ':page :protected-p t :title title
           :content       (list :body body)
           :actions       '((:id :cancel :label "Cancel"))
           :answer-schema '((:action :cancel :schema (:type :null))))))
    (unless interaction
      (throw exit ':disconnected))
    (application-authentication--wait interaction wait exit)))

(-> application-authentication--run (application model-provider t) keyword)
(defun application-authentication--run (application provider method)
  "Authenticate PROVIDER with METHOD through protected prompts in APPLICATION.
Discard provider stream output and return the authentication status."
  (let* ((exit   (gensym))
         (input  (make-string-input-stream ""))
         (output (make-broadcast-stream))
         (io     (make-two-way-stream input output)))
    (catch exit
      (handler-case
          (let ((*provider-authentication-read-key-function*
                  (lambda (label note)
                    (application-authentication--read-key application label :note note :exit exit)))
                (*provider-authentication-challenge-function*
                  (lambda (title body wait)
                    (application-authentication--challenge application
                                                           :title title :body body :wait wait :exit exit)))
                (*standard-input*  input)
                (*standard-output* output)
                (*error-output*    output)
                (*trace-output*    output)
                (*terminal-io*     io)
                (*query-io*        io)
                (*debug-io*        io))
            (call-with-secret-use
             (lambda ()
               (provider-authenticate-with-method provider method :stream output :open-browser-p nil)))
            ':authenticated)
        (error () ':failed)))))

(-> application-authenticate (application (option string) &optional t) (values keyword (option string)))
(defun application-authenticate (application provider-name &optional method)
  "Return the sign-in outcome and the provider name on success.
Pass NIL as PROVIDER-NAME to choose a provider. With NIL as PROVIDER-NAME
and :ONBOARDING as METHOD, the picker also offers \"Keep the current account\"."
  (unless provider-name
    (multiple-value-bind (name selected-method status)
        (application-authentication--pick application (eq method ':onboarding))
      (unless name
        (return-from application-authenticate (values status nil)))
      (setf provider-name name
            method        selected-method)))
  (let* ((configuration (application-configuration application))
         (provider      (provider-authentication-provider
                         configuration provider-name
                         :reasoning-summaries-p (application-reasoning-traces-p application))))
    (provider--authentication-method provider method)
    (unless (and (application-interaction-available-p application ':form :protected-p t)
                 (application-interaction-available-p application ':page :protected-p t))
      (application-present application
                           (terminal-failure-line "Sign in from a client that supports private sign-in prompts."))
      (return-from application-authenticate (values ':unavailable nil)))
    (let ((status (application-authentication--run application provider method)))
      (case status
        (:authenticated
         (application-present application (application-success-line "Provider authentication succeeded."))
         (when-let ((model (provider-authenticated-model configuration provider)))
           (application-set-model application model
                                  :provider (provider-registration-name
                                             (model-provider-registration provider)))
           (application-present application
                                (format nil "Active provider: ~A. Model: ~A."
                                        (configuration-model-provider-name configuration) model))))
        (:failed
         (application-present application (terminal-failure-line "Provider authentication failed."))))
      (values status (if (eq status ':authenticated) provider-name)))))
