(in-package #:autolith)

;;;; -- Provider Account Protocol --

(defgeneric provider-account-usage (provider &key range scope group-by)
  (:documentation
   "Return account usage history as service JSON, not local conversation estimates.

RANGE is 24h, 7d or 30d. SCOPE is self or team. GROUP-BY is NIL or model.
Providers without account reporting signal a configuration error."))

(defgeneric provider-account-balance (provider)
  (:documentation
   "Return current included and purchased credits as service JSON.

Legacy plans may report remaining percentages instead of dollar allowances.
Providers without account reporting signal a configuration error."))

(defmethod provider-account-usage ((provider model-provider) &key range scope group-by)
  "Signal that account usage history is unavailable for PROVIDER."
  (declare (ignore range scope group-by))
  (error 'configuration-error
         :message (format nil "~A does not provide account usage history."
                          (provider-account-label provider))))

(defmethod provider-account-balance ((provider model-provider))
  "Signal that account balances are unavailable for PROVIDER."
  (error 'configuration-error
         :message (format nil "~A does not provide account balances."
                          (provider-account-label provider))))


;;;; -- Ollama Cloud Account Reports --

(defmethod provider-account-usage ((provider ollama-cloud-provider)
                                   &key (range "7d") (scope "self") group-by)
  "Fetch account history from Ollama Cloud with request-local credentials."
  (unless (and (member range '("24h" "7d" "30d") :test #'equal)
               (member scope '("self" "team") :test #'equal)
               (or (null group-by) (equal group-by "model")))
    (error 'configuration-error
           :message "Use range 24h, 7d or 30d, scope self or team, and group-by NIL or model."))
  (ollama-cloud-call-with-client
   provider
   (lambda (client api-key)
     (let ((usage (cl-llm-provider-api:ollama-account-usage
                   client :api-key api-key :range range :scope scope :group-by group-by)))
       (unless (ollama-account--usage-p usage)
         (error 'cl-llm-provider-api:provider-protocol-error
                :message "Ollama Cloud returned an invalid account usage response."))
       usage))))

(defmethod provider-account-balance ((provider ollama-cloud-provider))
  "Fetch included and purchased Ollama Cloud credits without inferring their value."
  (ollama-cloud-call-with-client
   provider
   (lambda (client api-key)
     (let ((balance (cl-llm-provider-api:ollama-account-balance client :api-key api-key)))
       (unless (ollama-account--balance-p balance)
         (error 'cl-llm-provider-api:provider-protocol-error
                :message "Ollama Cloud returned an invalid account balance response."))
       balance))))

(-> ollama-account--array-p (t) boolean)
(defun ollama-account--array-p (value)
  "Return true if VALUE is a JSON array, including an empty array."
  (and (vectorp value) (not (stringp value))))

(-> ollama-account--usage-entry-p (t &key (:model-p boolean)) boolean)
(defun ollama-account--usage-entry-p (entry &key model-p)
  "Validate one usage ENTRY without replacing absent optional metrics with zero."
  (and (json-object-p entry)
       (typep (json-get entry "request_count") '(integer 0))
       (or (not model-p) (non-empty-string-p (json-get entry "model")))
       (loop for (field type) in '(("usage_usd" real)
                                   ("input_tokens" integer)
                                   ("cached_input_tokens" integer)
                                   ("output_tokens" integer))
             always (multiple-value-bind (value present-p) (gethash field entry)
                      (or (not present-p) (typep value type))))
       (multiple-value-bind (groups present-p) (gethash "groups" entry)
         (or (not present-p)
             (and (ollama-account--array-p groups)
                  (every (lambda (group) (ollama-account--usage-entry-p group :model-p t)) groups))))
       (multiple-value-bind (remainder present-p) (gethash "remainder" entry)
         (or (not present-p) (ollama-account--usage-entry-p remainder)))))

(-> ollama-account--usage-p (t) boolean)
(defun ollama-account--usage-p (usage)
  "Validate account USAGE before constructing a report from service data."
  (and (json-object-p usage)
       (member (json-get usage "range") '("24h" "7d" "30d") :test #'equal)
       (member (json-get usage "scope") '("self" "team") :test #'equal)
       (member (json-get usage "granularity") '("hour" "day") :test #'equal)
       (non-empty-string-p (json-get usage "from"))
       (non-empty-string-p (json-get usage "until"))
       (ollama-account--usage-entry-p (json-get usage "totals"))
       (let ((buckets (json-get usage "buckets")))
         (and (ollama-account--array-p buckets)
              (every (lambda (bucket)
                       (and (ollama-account--usage-entry-p bucket)
                            (non-empty-string-p (json-get bucket "from"))
                            (non-empty-string-p (json-get bucket "until"))
                            (let ((partial (json-get bucket "partial")))
                              (or (null partial) (eq partial t) (json-false-p partial)))))
                     buckets)))
       t))

(-> ollama-account--legacy-limit-p (t) boolean)
(defun ollama-account--legacy-limit-p (limit)
  "Return true for a legacy percentage and its next UTC reset time."
  (and (json-object-p limit)
       (typep (json-get limit "remaining_percent") '(real 0 100))
       (non-empty-string-p (json-get limit "resets_at"))))

(-> ollama-account--balance-p (t) boolean)
(defun ollama-account--balance-p (balance)
  "Validate dollar or legacy percentage balances without converting between them."
  (and (json-object-p balance)
       (let ((included  (json-get balance "included"))
             (purchased (json-get balance "purchased")))
         (and (json-object-p included)
              (json-object-p purchased)
              (realp (json-get purchased "balance_usd"))
              (or (and (ollama-account--legacy-limit-p (json-get included "session"))
                       (ollama-account--legacy-limit-p (json-get included "weekly")))
                  (and (realp (json-get included "balance_usd"))
                       (realp (json-get included "allowance_usd"))
                       (let ((period (json-get included "period")))
                         (and (json-object-p period)
                              (non-empty-string-p (json-get period "from"))
                              (non-empty-string-p (json-get period "until"))))))))))
