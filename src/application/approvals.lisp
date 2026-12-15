(in-package #:autolith)

;;;; -- Channel Approvals --

(-> application-approval-possible-p (application) boolean)
(defun application-approval-possible-p (application)
  "Return true if an admitted client can answer an approval in APPLICATION."
  (application-interaction-available-p application ':approval :owner ':channel))

(-> application-select-approval
    (application &key (:kind keyword) (:title string) (:items list) (:entry string) (:hint (option string))
     (:tool-name (option string)) (:description (option string)) (:fields list))
    (or null string keyword))
(defun application-select-approval (application &key kind title items entry hint tool-name description fields)
  "Ask admitted clients to choose from ITEMS for the approval described by KIND,
TITLE and ENTRY in APPLICATION. FIELDS contain named plain values.
Return the chosen value, or NIL if no choice is made."
  (if (and *application-local-user-evaluation-p* (not *application-command-interactive-p*))
      (error 'configuration-error :message "This operation requires interactive approval."))
  (let* ((owner   (if (eq kind ':channel-deletion)
                      (or *application-interaction-owner* ':channel)
                      ':channel))
         (values  (mapcar (lambda (item) (or (getf item :value) (getf item :name))) items))
         (ids     (mapcar #'string-downcase values))
         (choices (mapcar (lambda (id item)
                            (list :id id :label (getf item :name)
                                  :description (or (getf item :description) "")))
                          ids items)))
    (flet ((ask ()
             "Wait for an answer to the approval and return the native choice."
             (let ((interaction
                     (application-interaction-open
                      application :owner owner :kind ':approval :title title
                      :content       (list :kind kind :entry entry :choices choices
                                           :hint hint
                                           :tool-name tool-name :description description :fields fields)
                      :actions       '((:id :choose :label "Choose") (:id :cancel :label "Dismiss"))
                      :answer-schema (list (list :action ':choose :schema (list :type ':string :enum ids))
                                           '(:action :cancel :schema (:type :null))))))
               (if interaction
                   (unwind-protect
                        (multiple-value-bind (action value) (application-interaction-await interaction)
                          (if (eq action ':choose)
                              (nth (position value ids :test #'equal) values)))
                     (application-interaction-close interaction))))))
      (ask))))
