(in-package #:autolith)

;;;; -- Onboarding Interactions --

(define-condition application-onboarding-error (error)
  ((result :initarg :result :reader application-onboarding-error-result
           :documentation "The unexpected value returned by the fixed demo."))
  (:documentation "The fixed onboarding demo returned an unexpected value.")
  (:report (lambda (condition stream)
             (format stream "The fixed onboarding demo returned ~S instead of 3."
                     (application-onboarding-error-result condition)))))

(defvar *application-onboarding-lock* (make-lock "Autolith onboarding")
  "The lock used to admit one tour per application.")

(defvar *application-onboarding-tours* (make-hash-table :test #'eq)
  "The applications with a tour in progress.")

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

(-> application-onboarding--actions (list boolean) list)
(defun application-onboarding--actions (exercise back-p)
  "Return the actions for EXERCISE. Include Back if BACK-P is true."
  (let ((primary (or (getf exercise :action) ':next))
        (skip    (getf (getf exercise :skip) :action)))
    (append (list (list :id primary :label (onboarding-source-text
                                            (if exercise "action-check" "action-next"))))
            (when skip
              (list (list :id skip :label (if (eq skip ':next) "Continue" "Skip sign-in"))))
            '((:id :skip-page :label "Skip page"))
            (when back-p
              '((:id :back :label "Back")))
            '((:id :refuse :label "End tour") (:id :cancel :label "Cancel")))))

(-> application-onboarding--page
    (list &key (:index (integer 1)) (:count (integer 1)) (:introduction string)
               (:stage keyword) (:result (option string)))
    list)
(defun application-onboarding--page (page &key index count introduction stage result)
  "Return the title, content, actions and answer schema for a revision of PAGE."
  (let* ((exercise (getf page :exercise))
         (input    (application-onboarding--exercise exercise stage))
         (actions  (application-onboarding--actions input (> index 1)))
         (body     (getf page :body)))
    (list :title         (getf page :title)
          :content       (list :page-id (getf page :id) :page-version (getf page :version)
                               :index index :count count :introduction introduction :stage stage
                               :body (format nil "~{~A~}" (mapcar (lambda (span) (getf span :text)) body))
                               :spans body :hint (application-onboarding--hint exercise stage)
                               :result result :exercise input)
          :actions       actions
          :answer-schema (loop for action in actions
                               for id = (getf action :id)
                               collect (list :action id :schema (if (eq id ':help)
                                                                    '(:type :string)
                                                                    '(:type :null)))))))

(-> application-onboarding--authenticate (application) keyword)
(defun application-onboarding--authenticate (application)
  "Ask the user to sign in. Offer model selection if the user signs in or skips sign-in.

Return :RESULT after offering model selection. Return :CANCELLED if the user
cancels sign-in, :DISCONNECTED if the client disconnects during sign-in, or
:FAILED if sign-in fails or is unavailable."
  (multiple-value-bind (outcome provider) (application-authenticate application nil ':onboarding)
    (case outcome
      ((:authenticated :skipped)
       (multiple-value-bind (model selected-provider) (application--pick-model application :provider provider)
         (when model
           (application-set-model application model :provider selected-provider)))
       ':result)
      (:cancelled
       ':cancelled)
      (:disconnected
       ':disconnected)
      ((:unavailable :failed)
       ':failed))))

(-> application-onboarding--lesson (application keyword t) (values keyword (option string)))
(defun application-onboarding--lesson (application action value)
  "Run the onboarding exercise for ACTION. Use VALUE as the help topic for :HELP.

Return the next page stage and the result text, if any. The stage is :RESULT
for :HELP, :DEMO and :SETTINGS. For :AUTHENTICATE, return the sign-in stage."
  (ecase action
    (:help
     (values ':result (application-operation-help application (unless (string= value "") value))))
    (:demo
     (let ((thread (bordeaux-threads:make-thread (lambda () (+ 1 2))
                                                :name "Autolith onboarding Lisp demo")))
       (let ((result (bordeaux-threads:join-thread thread)))
         (unless (eql result 3)
           (error 'application-onboarding-error :result result)))
       (values ':result (onboarding-source-text "async-result"))))
    (:settings
     (application--settings-page application)
     (values ':result nil))
    (:authenticate
     (values (application-onboarding--authenticate application) nil))))

(-> application-onboarding--present (application &key (:pages list) (:introduction string)) keyword)
(defun application-onboarding--present (application &key pages introduction)
  "Present PAGES to the admitted client and record explicit acknowledgements."
  (let* ((configuration (application-configuration application))
         (catalogue     (coerce pages 'vector))
         (count         (length catalogue))
         (completed     (make-array count :element-type 'bit :initial-element 0))
         (index         0)
         (stage         ':input)
         (result        nil)
         (interaction   nil))
    (unwind-protect
         (loop
           for page = (aref catalogue index)
           for fields = (application-onboarding--page page :index (1+ index) :count count
                                                            :introduction introduction :stage stage
                                                            :result result)
           do (if interaction
                  (unless (apply #'application-interaction-revise interaction fields)
                    (return (if (application-interaction-available-p application ':onboarding)
                                ':interrupted
                                ':disconnected)))
                  (unless (setf interaction (apply #'application-interaction-open application
                                                   :kind ':onboarding fields))
                    (return ':unavailable)))
              (multiple-value-bind (action value reason) (application-interaction-await interaction)
                (unless (eq reason ':accepted)
                  (return (if (eq reason ':disconnected) ':disconnected ':interrupted)))
                (ecase action
                  (:cancel
                   (return ':interrupted))
                  (:refuse
                   (let ((pending (loop for candidate across catalogue
                                        for offset from 0
                                        if (zerop (bit completed offset))
                                          collect candidate)))
                     (when pending
                       (onboarding-state-record configuration pending ':refused)))
                   (return ':refused))
                  (:back
                   (decf index)
                   (setf stage ':input result nil))
                  ((:next :skip-page :skip-authentication)
                   (when (zerop (bit completed index))
                     (onboarding-state-record configuration (list page) ':completed)
                     (setf (bit completed index) 1))
                   (when (= (incf index) count)
                     (return ':completed))
                   (setf stage ':input result nil))
                  ((:help :demo :settings :authenticate)
                   (multiple-value-setq (stage result)
                     (application-onboarding--lesson application action value))
                   (when (or (eq stage ':disconnected)
                             (not (application-interaction-available-p application ':onboarding)))
                     (return ':disconnected))))))
      (when interaction
        (application-interaction-close interaction)))))

(-> application-onboard (application &key (:new-only-p boolean)) keyword)
(defun application-onboard (application &key new-only-p)
  "Present the tour to the admitted client. If NEW-ONLY-P is true, present pending revisions."
  (block nil
    (unless (application-interaction-available-p application ':onboarding)
      (return ':unavailable))
    (let ((admitted-p nil))
      (unwind-protect
           (progn
             (with-lock-held (*application-onboarding-lock*)
               (when (gethash application *application-onboarding-tours*)
                 (return ':busy))
               (setf admitted-p t
                     (gethash application *application-onboarding-tours*) t))
             (let* ((*onboarding-source-snapshot* (onboarding-source--read))
                    (configuration                (application-configuration application))
                    (pages                        (onboarding-pages configuration))
                    (selected                     (if new-only-p
                                                      (onboarding-state-pending configuration pages)
                                                      pages)))
               (if selected
                   (application-onboarding--present
                    application :pages        selected
                                :introduction (onboarding-source-text
                                               (if (< (length selected) (length pages))
                                                   "introduction-new"
                                                   "introduction")))
                   ':completed)))
        (when admitted-p
          (with-lock-held (*application-onboarding-lock*)
            (remhash application *application-onboarding-tours*)))))))

(-> application-onboarding-startup (application &key (:owner (option string))) keyword)
(defun application-onboarding-startup (application &key owner)
  "Present pending first-run lessons to OWNER if onboarding is enabled. Return the outcome."
  (let ((*application-interaction-owner* owner))
    (if (config :onboarding-p (application-configuration application))
        (application-onboard application :new-only-p t)
        ':unavailable)))

(define-application-command application--builtin-onboard-command
    (:name              "onboard"
     :help-topic        :display
     :help-order        1
     :argument          nil
     :description       "replay the onboarding tour"
     :tip               "Use `(onboard)` to replay the internal onboarding guide."
     :busy-behavior     :apply
     :terminal-behavior :shared)
    (application)
  (application-onboard application)
  ':continue)
