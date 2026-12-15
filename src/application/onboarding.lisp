(in-package #:autolith)

;;;; -- Local Onboarding --

(define-condition application-onboarding-error (error)
  ((result :initarg :result :reader application-onboarding-error-result
           :documentation "The unexpected value returned by the fixed demo."))
  (:documentation "The fixed onboarding demo returned an unexpected value.")
  (:report (lambda (condition stream)
             (format stream "The fixed onboarding demo returned ~S instead of 3."
                     (application-onboarding-error-result condition)))))

(-> application-onboarding--exercise ((option keyword) keyword) list)
(defun application-onboarding--exercise (exercise stage)
  "Return the local input exercise for EXERCISE at STAGE, or NIL."
  (case exercise
    (:continue
     '(:action :next :text "continue"))
    (:help
     (append '(:kind :help :action :help :text "(help)" :alternate "/help")
             (when (eq stage ':result)
               '(:skip (:action :next :text "continue")))))
    (:async
     (unless (eq stage ':result)
       '(:action :demo :text "? (+ 1 2)")))
    (:settings
     (unless (eq stage ':result)
       '(:action :settings :text "(settings)")))
    (:authentication
     (unless (eq stage ':result)
       '(:action :authenticate :text "(auth)"
         :skip (:action :skip-authentication :text "continue"))))))

(-> application-onboarding--hint ((option keyword) keyword) string)
(defun application-onboarding--hint (exercise stage)
  "Return the authored instruction for EXERCISE at STAGE, or the empty string."
  (let ((name (ecase exercise
                ((nil)
                 nil)
                (:continue
                 "hint-continue")
                (:help
                 (if (eq stage ':result) "hint-help-output" "hint-help-input"))
                (:async
                 (if (eq stage ':result) "hint-async-result" "hint-async-input"))
                (:settings
                 (if (eq stage ':result) "hint-settings-result" "hint-settings-input"))
                (:authentication
                 (case stage
                   (:result
                    "hint-auth-result")
                   (:failed
                    "hint-auth-failed")
                   (:cancelled
                    "hint-auth-cancelled")
                   (otherwise
                    "hint-auth-input"))))))
    (if name (onboarding-source-text name) "")))

(-> onboarding-client--show (onboarding-client &optional keyword (option string)) null)
(defun onboarding-client--show (client &optional (stage ':input) result)
  "Show the current lesson of CLIENT at STAGE with any exercise RESULT."
  (let* ((pages    (onboarding-client-pages client))
         (index    (onboarding-client-index client))
         (page     (nth index pages))
         (exercise (getf page :exercise))
         (input    (application-onboarding--exercise exercise stage))
         (skip     (getf (getf input :skip) :action)))
    (onboarding-client--update
     client
     (list :title   (getf page :title)
           :content (list :index (1+ index) :count (length pages) :introduction (onboarding-client-introduction client)
                          :stage stage :spans (getf page :body) :hint (application-onboarding--hint exercise stage)
                          :result result :exercise input)
           :actions (append (list (or (getf input :action) ':next) ':skip-page ':refuse ':cancel)
                            (when skip (list skip))
                            (when (plusp index) '(:back)))))))

(-> channel-view--setting-value (setting t) t)
(defun channel-view--setting-value (setting value)
  "Restore the typed option of SETTING that corresponds to VALUE."
  (if (stringp value)
      (or (find value (setting-options setting *configuration*)
                      :key #'application-client--setting-wire-value :test #'equal)
          (if (typep setting 'pathname-setting) (pathname value) value))
      value))

(-> channel-view--setting-choice (setting list) list)
(defun channel-view--setting-choice (setting records)
  "Return the local choice for SETTING from RECORDS or the terminal configuration."
  (let* ((name    (setting-name setting))
         (id      (string-downcase name))
         (local-p (member name '(:terminal-theme :keybinds :boot-screen-linger-p)))
         (record  (unless local-p
                    (find id records :key (lambda (item) (getf item :name)) :test #'equal))))
    (when (or local-p record)
      (let* ((value        (if local-p
                               (configuration-setting-value *configuration* setting)
                               (channel-view--setting-value setting (getf record :value))))
             (source       (if local-p
                               (configuration-setting-source *configuration* name)
                               (find (getf record :source) '(:environment :pending :override :durable :session)
                                     :test #'string-equal)))
             (origin       (application--setting-source-text source setting))
             (adjustable-p (if local-p (application--setting-adjustable-p setting) (getf record :adjustable-p))))
        (list :id id :label (setting-label setting) :group (string-downcase (setting-group setting))
              :detail (setting-render-value setting value)
              :description (format nil "~A~:[ · read-only~;~]" origin adjustable-p)
              :origin origin :setting setting :current value :record record :adjustable-p adjustable-p
              :options (if local-p
                           (setting-options setting *configuration*)
                           (mapcar (lambda (option) (channel-view--setting-value setting option))
                                   (getf record :options))))))))

(-> channel-view--adjust-setting (channel-view list) keyword)
(defun channel-view--adjust-setting (view choice)
  "Offer the options of CHOICE on VIEW and return the picker outcome."
  (let* ((setting (getf choice :setting))
         (record  (getf choice :record))
         (options (getf choice :options))
         (current (getf choice :current))
         (items   (loop for option in options
                        for index from 0
                        collect (list :id (write-to-string index) :label (setting-render-value setting option)
                                      :description (if (equal option current) "current" "")))))
    (multiple-value-bind (status id)
        (channel-view-pick view (list :kind ':picker :title (setting-label setting)
                                      :content (list :choices items :search-p t
                                                     :default-id (when-let ((index (position current options :test #'equal)))
                                                                   (write-to-string index)))))
      (when (eq status ':result)
        (let ((index (parse-integer id)))
          (if record
              (channel-subscription-call view ':set-setting :name (getf record :name)
                                         :value (nth index (getf record :options)) :revision (getf record :revision))
              (let ((name  (setting-name setting))
                    (value (nth index options)))
                (setf (config name *configuration*) value)
                (when (eq name ':terminal-theme)
                  (terminal-ui-set-theme (channel-view-ui view) value))))))
      status)))

(-> channel-view--settings (channel-view) keyword)
(defun channel-view--settings (view)
  "Browse settings on VIEW until cancellation or disconnection. Return the lesson stage."
  (loop with hint = nil
        for records = (getf (channel-subscription-call view ':settings) :items)
        for choices = (loop for setting in (application--grouped-settings *configuration*)
                            for choice = (channel-view--setting-choice setting records)
                            when choice collect choice)
        do (multiple-value-bind (status id)
               (channel-view-pick view (list :kind ':picker :title "settings"
                                             :content (list :choices choices :search-p t :visible-count 15 :hint hint)))
             (unless (eq status ':result)
               (return (if (eq status ':disconnected) status ':result)))
             (let* ((choice (find id choices :key (lambda (item) (getf item :id)) :test #'equal))
                    (label  (getf choice :label))
                    (detail (getf choice :detail)))
               (cond
                 ((not (getf choice :adjustable-p))
                  (setf hint (format nil "~A is ~A (~A). It is read-only in a running session."
                                     label detail (getf choice :origin))))
                 ((getf choice :options)
                  (setf hint nil)
                  (when (eq (channel-view--adjust-setting view choice) ':disconnected)
                    (return ':disconnected)))
                 (t
                  (setf hint (format nil "~A is ~A. Change it with (settings :~A VALUE)." label detail id))))))))

(-> channel-view--lesson (channel-view keyword t) (values keyword (option string)))
(defun channel-view--lesson (view action value)
  "Run ACTION outside the display lock. Return the next stage and optional result text."
  (ecase action
    (:help
     (values ':result (getf (channel-subscription-call view ':operations :topic value) :help)))
    (:demo
     (let ((thread (bordeaux-threads:make-thread (lambda () (+ 1 2))
                                                :name "Autolith onboarding Lisp demo")))
       (let ((result (bordeaux-threads:join-thread thread)))
         (unless (eql result 3)
           (error 'application-onboarding-error :result result)))
       (values ':result (onboarding-source-text "async-result"))))
    (:settings
     (values (channel-view--settings view) nil))
    (:authenticate
     (values (channel-view-sign-in view :onboarding-p t) nil))))

(-> channel-view-onboard (channel-view &key (:new-only-p boolean)) null)
(defun channel-view-onboard (view &key new-only-p)
  "Start the local tour on VIEW. For startup, show only enabled pending lessons."
  (let* ((state   (when new-only-p (channel-subscription-call view ':onboarding-state)))
         (ui      (channel-view-ui view))
         (dialogs (channel-view-interactions view)))
    (when (or (not new-only-p) (and (getf state :enabled-p) (getf state :pending)))
      (let* ((*onboarding-source-snapshot* (onboarding-source--read))
             (pages (onboarding-pages *configuration*))
             (selected (if new-only-p
                           (loop for page in pages
                                 when (member (getf page :id) (getf state :pending) :test #'equal)
                                   collect page)
                           pages)))
        (when selected
          (with-terminal-ui-locked (ui)
            (unless (or (channel-view-exit view) (channel-view-interactions-tour dialogs))
              (let ((client (onboarding-client-create ui nil)))
                (setf (onboarding-client-pages client) selected
                      (onboarding-client-introduction client)
                      (onboarding-source-text (if (< (length selected) (length pages)) "introduction-new" "introduction")))
                (onboarding-client--show client)
                (setf (channel-view-interactions-tour dialogs) (channel-view-interaction--make :onboarding client))
                (channel-view-interactions-paint dialogs))))))))
  nil)

(-> channel-view--tour-action (channel-view onboarding-client list) (values keyword (option string)))
(defun channel-view--tour-action (view client answer)
  "Apply ANSWER outside the UI lock. Return the next stage and optional result, or :CLOSE and NIL."
  (let* ((pages (onboarding-client-pages client))
         (index (onboarding-client-index client))
         (id    (getf (nth index pages) :id)))
    (destructuring-bind (action value) answer
      (ecase action
        (:cancel
         (values ':close nil))
        (:refuse
         (let ((pending (loop for page in pages
                              for name = (getf page :id)
                              unless (member name (onboarding-client-completed client) :test #'equal)
                                collect name)))
           (when pending
             (channel-subscription-call view ':onboarding-record :lessons pending :status ':refused)))
         (values ':close nil))
        (:back
         (decf (onboarding-client-index client))
         (values ':input nil))
        ((:next :skip-page :skip-authentication)
         (unless (member id (onboarding-client-completed client) :test #'equal)
           (channel-subscription-call view ':onboarding-record :lessons (list id) :status ':completed)
           (push id (onboarding-client-completed client)))
         (values (if (= (incf (onboarding-client-index client)) (length pages)) ':close ':input) nil))
        ((:help :demo :settings :authenticate)
         (channel-view--lesson view action value))))))

(-> channel-view--tour-event (channel-view t) boolean)
(defun channel-view--tour-event (view event)
  "Handle EVENT on the local card unless a nested dialog owns input. Return true for a consumed event."
  (let* ((ui      (channel-view-ui view))
         (dialogs (channel-view-interactions view))
         (entry   (with-terminal-ui-locked (ui)
                    (unless (channel-view-interactions-entries dialogs)
                      (channel-view-interactions-tour dialogs)))))
    (when entry
      (let* ((client (channel-view-interaction-onboarding entry))
             (*onboarding-source-snapshot* (onboarding-client-source client))
             (answer (with-terminal-ui-locked (ui)
                       (let ((choice (onboarding-client--event client event)))
                         (setf (onboarding-client-demo-running-p client) (eq (first choice) ':demo)
                               (channel-view-interaction-waiting-p entry) (not (null choice)))
                         (channel-view-interactions-paint dialogs)
                         choice))))
        (when answer
          (handler-case
              (multiple-value-bind (stage result) (channel-view--tour-action view client answer)
                (with-terminal-ui-locked (ui)
                  (when (eq entry (channel-view-interactions-tour dialogs))
                    (setf (channel-view-interaction-waiting-p entry) nil
                          (channel-view-interaction-notice entry) nil)
                    (if (member stage '(:close :disconnected))
                        (setf (channel-view-interactions-tour dialogs) nil)
                        (onboarding-client--show client stage result))
                    (channel-view-interactions-paint dialogs))))
            (autolith-error (condition)
              (with-terminal-ui-locked (ui)
                (setf (channel-view-interaction-waiting-p entry) nil
                      (onboarding-client-demo-running-p client) nil
                      (channel-view-interaction-notice entry) (princ-to-string condition))
                (channel-view-interactions-paint dialogs))))))
      t)))

(define-application-command application--builtin-onboard-command
    (:name              "onboard"
     :help-topic        :display
     :help-order        1
     :argument          nil
     :description       "replay the onboarding tour"
     :tip               "Use `(onboard)` to replay the internal onboarding guide."
     :busy-behavior     :apply
     :terminal-behavior :exclusive)
    (application)
  (declare (ignore application))
  (error 'configuration-error :message "This command requires an attached client."))
