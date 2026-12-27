(in-package #:autolith)

;;;; -- Provider Account Reports --

(-> application-account-provider (application &key (:provider (option (or string keyword)))) model-provider)
(defun application-account-provider (application &key provider)
  "Return PROVIDER or the selected account without changing the model of APPLICATION."
  (let ((configuration (application-configuration application)))
    (if provider
        (provider-authentication-provider configuration (string-downcase (string provider)))
        (or (application-provider application)
            (and (configuration-model-selected-p configuration)
                 (provider-create configuration))
            (error 'configuration-error
                   :message "Select a provider and model, or supply :provider to the account command.")))))

(-> application-account--metric (t string &key (:currency-p boolean)) string)
(defun application-account--metric (entry field &key currency-p)
  "Format numeric FIELD of ENTRY, or return unknown if the service omits it."
  (let ((value (and (json-object-p entry) (json-get entry field))))
    (if (numberp value)
        (format nil "~A~A" value (if currency-p " USD" ""))
        "unknown")))

(-> application-account--usage-fields (json-object) list)
(defun application-account--usage-fields (entry)
  "Return the reported request, cost and token fields of one usage ENTRY."
  (list (list "requests" (application-account--metric entry "request_count"))
        (list "total service value" (application-account--metric entry "usage_usd" :currency-p t))
        (list "input tokens" (application-account--metric entry "input_tokens"))
        (list "cached input tokens (included in input)" (application-account--metric entry "cached_input_tokens"))
        (list "output tokens" (application-account--metric entry "output_tokens"))))

(-> application-account--usage-section (string json-object) list)
(defun application-account--usage-section (title entry)
  "Return the metrics, model groups and remainder of ENTRY under TITLE."
  (append
   (list (document-heading title)
         (document-fields (application-account--usage-fields entry)))
   (loop for group across (or (json-get entry "groups") #())
         append (list (document-heading (format nil "model ~A" (json-get group "model")))
                      (document-fields (application-account--usage-fields group))))
   (when-let ((remainder (json-get entry "remainder")))
     (list (document-heading "other models")
           (document-fields (application-account--usage-fields remainder))))))

(-> application-account-usage-document (model-provider json-object) list)
(defun application-account-usage-document (provider usage)
  "Return the account USAGE of PROVIDER with totals and chronological UTC buckets."
  (document
   (append
    (list (document-heading (format nil "~A account usage" (provider-account-label provider)))
          (document-fields
           (list (list "range" (json-get usage "range"))
                 (list "scope" (json-get usage "scope"))
                 (list "granularity" (json-get usage "granularity"))
                 (list "from (UTC, inclusive)" (json-get usage "from"))
                 (list "until (UTC, exclusive)" (json-get usage "until"))))
          (document-paragraph "The service may report usage late. Missing costs and tokens are unknown.")
          (document-paragraph "Total service value includes included credits. It is not purchased-credit spending. Cached input tokens are part of input tokens."))
    (application-account--usage-section "totals" (json-get usage "totals"))
    (loop for bucket across (json-get usage "buckets")
          append (application-account--usage-section
                  (format nil "~A to ~A~A"
                          (json-get bucket "from") (json-get bucket "until")
                          (if (eq (json-get bucket "partial") t) " (in progress)" ""))
                  bucket)))))

(-> application-account-balance-document (model-provider json-object) list)
(defun application-account-balance-document (provider balance)
  "Return included and purchased credits of PROVIDER, including legacy plan limits."
  (let* ((included (json-get balance "included"))
         (period   (json-get included "period")))
    (document
     (append
      (list (document-heading (format nil "~A account balance" (provider-account-label provider))))
      (if (or (json-get included "session") (json-get included "weekly"))
          (loop for name in '("session" "weekly")
                for limit = (json-get included name)
                append (list (document-heading (format nil "included ~A" name))
                             (document-fields
                              (list (list "remaining percent"
                                          (application-account--metric limit "remaining_percent"))
                                    (list "resets at (UTC)" (json-get limit "resets_at"))))))
          (list (document-heading "included credits")
                (document-fields
                 (list (list "balance" (application-account--metric included "balance_usd" :currency-p t))
                       (list "allowance" (application-account--metric included "allowance_usd" :currency-p t))
                       (list "period from (UTC, inclusive)" (json-get period "from"))
                       (list "period until (UTC, exclusive)" (json-get period "until"))))))
      (list (document-heading "purchased credits")
            (document-fields
             (list (list "unexpired balance"
                         (application-account--metric (json-get balance "purchased")
                                                      "balance_usd" :currency-p t)))))))))


;;;; -- Account Commands --

(define-application-command application--builtin-account-usage-command
    (:name              "account-usage"
     :help-topic        :models
     :help-order        7
     :argument          "[&key provider range scope group-by]"
     :description       "show provider account usage history"
     :tip               "Use `(account-usage :range \"24h\" :group-by \"model\")`. Ranges are 24h, 7d and 30d. Team scope requires an administrator."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &key provider (range "7d") (scope "self") group-by)
  (let* ((selected (application-account-provider application :provider provider))
         (usage    (provider-account-usage selected :range range :scope scope :group-by group-by)))
    (application-present-document application (application-account-usage-document selected usage)))
  ':continue)

(define-application-command application--builtin-account-balance-command
    (:name              "account-balance"
     :help-topic        :models
     :help-order        8
     :argument          "[&key provider]"
     :description       "show included and purchased provider credits"
     :tip               "The report contains current account credits or legacy session and weekly percentages. It is separate from the local conversation usage."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &key provider)
  (let* ((selected (application-account-provider application :provider provider))
         (balance  (provider-account-balance selected)))
    (application-present-document application (application-account-balance-document selected balance)))
  ':continue)
