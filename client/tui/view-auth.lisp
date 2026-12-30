(in-package #:autolith)

;;;; -- Local Sign-in --

(-> channel-view--pick-provider (channel-view list boolean) (values keyword t))
(defun channel-view--pick-provider (view catalog onboarding-p)
  "Return the picker outcome and provider name. Offer to keep the account during onboarding."
  (let* ((current (getf catalog :current))
         (choices (loop for item in (getf catalog :items)
                        for name = (getf item :name)
                        collect (list :id name :label name
                                      :description (format nil "~A~A" (or (getf item :description) "registered provider")
                                                           (if (equal name current) " (current provider)" ""))))))
    (when onboarding-p
      (push '(:id "" :label "skip" :description "Keep the current account") choices))
    (channel-view-pick view (list :kind ':picker :title "pick the provider to authenticate"
                                  :content (list :choices choices :visible-count 20 :search-p t
                                                 :default-id (if onboarding-p "" current))))))

(-> channel-view--sign-in-choice (channel-view list boolean) (values keyword t (option keyword)))
(defun channel-view--sign-in-choice (view catalog onboarding-p)
  "Return the outcome, provider and optional method. Go back if the method picker is cancelled."
  (loop
    (multiple-value-bind (status name) (channel-view--pick-provider view catalog onboarding-p)
      (unless (and onboarding-p (equal name "chatgpt"))
        (return (values status name nil)))
      (multiple-value-bind (status method)
          (channel-view-pick view '(:kind :picker :title "Choose a ChatGPT sign-in method"
                                    :content (:default-id "browser"
                                              :choices    ((:id "browser" :label "browser"
                                                            :description "Use a browser on the server host")
                                                           (:id "device-code" :label "device-code"
                                                            :description "Use a browser on any machine")))))
        (unless (eq status ':cancelled)
          (return (values status name (if (equal method "browser") ':browser ':device-code))))))))

(-> channel-view--sign-in-key (channel-view list function) list)
(defun channel-view--sign-in-key (view item call)
  "Read a private key for ITEM and submit it through CALL on the original connection."
  (let* ((name  (getf item :name))
         (label (or (getf item :label) name))
         (spans (api-key--prompt-spans label :note (getf item :note))))
    (multiple-value-bind (status key)
        (channel-view--dialog view (list :kind ':form :title (format nil "~A authentication" label)
                                         :content       (list :body-spans (application-spans-encode spans))
                                         :actions       '((:id :submit :label "Save key") (:id :cancel :label "Cancel"))
                                         :answer-schema '((:action :submit :schema (:type :string))
                                                          (:action :cancel :schema (:type :null)))))
      (if key
          (unwind-protect
               (funcall call ':auth-set-key (list :provider name :key key))
            (fill key #\Null))
          (list :status status)))))

(-> channel-view--sign-in-challenge (channel-view list function) list)
(defun channel-view--sign-in-challenge (view challenge call)
  "Display CHALLENGE until completion. Cancel the attempt if the dialog unwinds early."
  (let ((fields (list :auth-id (getf challenge :auth-id)))
        (done   nil)
        (next   0))
    (flet ((poll ()
             (when (>= (get-internal-real-time) next)
               (let ((reply (funcall call ':auth-status fields)))
                 (setf next (+ (get-internal-real-time) internal-time-units-per-second))
                 (unless (eq (getf reply :status) ':pending)
                   (setf done t)
                   reply)))))
      (unwind-protect
           (multiple-value-bind (status reply)
               (channel-view--dialog view (list :kind ':page :title (getf challenge :title)
                                                :content       (list :body (getf challenge :instructions))
                                                :actions       '((:id :cancel :label "Cancel"))
                                                :answer-schema '((:action :cancel :schema (:type :null))))
                                     :poll #'poll)
             (or reply (list :status status)))
        (unless done
          (funcall call ':auth-cancel fields))))))

(-> channel-view--offer-model (channel-view (option string) &key (:only-if-unselected-p boolean)) keyword)
(defun channel-view--offer-model (view provider &key only-if-unselected-p)
  "Return a successful sign-in result even if the user declines to change models."
  (let ((status (channel-view-pick-model view :provider provider :default-p t
                                              :only-if-unselected-p only-if-unselected-p)))
    (if (eq status ':cancelled) ':result status)))

(-> channel-view--sign-in-result (channel-view list boolean) keyword)
(defun channel-view--sign-in-result (view reply onboarding-p)
  "Show the outcome of REPLY and offer model selection in an interactive sign-in."
  (flet ((present (line)
           (terminal-ui-append-finalized (channel-view-ui view) (list ':view-notice (make-identifier)) line)))
    (case (getf reply :status)
      (:authenticated
       (present (application-success-line "Provider authentication succeeded."))
       (when-let ((model (getf reply :model)))
         (present (format nil "Active provider: ~A. Model: ~A." (getf reply :provider) model)))
       (cond
         (onboarding-p
          (channel-view--offer-model view (getf reply :provider)))
         ((and (not (getf reply :model)) (terminal-interactive-p (terminal-ui-terminal (channel-view-ui view))))
          (channel-view--offer-model view (getf reply :provider) :only-if-unselected-p t))
         (t
          ':result)))
      ((:cancelled :disconnected)
       (getf reply :status))
      (otherwise
       (present (terminal-failure-line "Provider authentication failed."))
       ':failed))))

(-> channel-view-sign-in (channel-view &key (:onboarding-p boolean) (:provider (option string)) (:method (option keyword))) keyword)
(defun channel-view-sign-in (view &key onboarding-p provider method)
  "Sign in to PROVIDER on the current connection. Return the local exercise outcome."
  (let ((connection (channel-view--physical-id view)))
    (unless connection
      (return-from channel-view-sign-in ':disconnected))
    (flet ((call (operation fields)
             (channel-view--physical-call view operation :connection-id connection :fields fields)))
      (handler-case
          (let ((catalog (call ':auth-providers nil)))
            (unless provider
              (multiple-value-bind (status name chosen) (channel-view--sign-in-choice view catalog onboarding-p)
                (unless (eq status ':result)
                  (return-from channel-view-sign-in status))
                (when (and onboarding-p (equal name ""))
                  (return-from channel-view-sign-in (channel-view--offer-model view nil)))
                (setf provider name method (or chosen method))))
            (let* ((item    (find provider (getf catalog :items) :key (lambda (item) (getf item :name)) :test #'string-equal))
                   (methods (getf item :methods))
                   (choice  (or method (first methods)))
                   (reply   (cond
                              ((not (member choice methods))
                               '(:status :failed))
                              ((eq choice ':api-key)
                               (channel-view--sign-in-key view item #'call))
                              (t
                               (call ':auth-start (list :provider (getf item :name) :method choice))))))
              (channel-view--sign-in-result view (if (eq (getf reply :status) ':pending)
                                                     (channel-view--sign-in-challenge view reply #'call)
                                                     reply)
                                            onboarding-p)))
        ((or channel-subscription-unavailable world-mux-interrupted) ()
          ':disconnected)
        (world-mux-request-error ()
          (channel-view--sign-in-result view '(:status :failed) onboarding-p))))))
