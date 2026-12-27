(in-package #:autolith)

;;;; -- Ollama Account Tests --

(-> ollama-account-tests--usage () json-object)
(defun ollama-account-tests--usage ()
  "Return account usage with zero buckets, model groups and legacy missing metrics."
  (json-object
   "range" "24h" "scope" "self" "granularity" "hour"
   "from" "2026-09-30T02:00:00Z" "until" "2026-10-01T02:30:00Z"
   "totals" (json-object
             "request_count" 17 "usage_usd" 0.01718
             "input_tokens" 106000 "cached_input_tokens" 46000 "output_tokens" 13600
             "groups" (vector (json-object "model" "legacy-model" "request_count" 12))
             "remainder" (json-object "request_count" 5))
   "buckets" (vector
              (json-object "from" "2026-09-30T02:00:00Z" "until" "2026-09-30T03:00:00Z"
                           "request_count" 0 "usage_usd" 0 "input_tokens" 0
                           "cached_input_tokens" 0 "output_tokens" 0 "groups" #())
              (json-object "from" "2026-10-01T02:00:00Z" "until" "2026-10-01T02:30:00Z"
                           "partial" t "request_count" 17))))

(-> ollama-account-tests--balance (&key (:legacy-p boolean)) json-object)
(defun ollama-account-tests--balance (&key legacy-p)
  "Return current dollar credits or legacy percentage limits."
  (json-object
   "included" (if legacy-p
                  (json-object
                   "session" (json-object "remaining_percent" 75 "resets_at" "2026-10-01T07:00:00Z")
                   "weekly" (json-object "remaining_percent" 0 "resets_at" "2026-10-05T00:00:00Z"))
                  (json-object
                   "balance_usd" 72.5 "allowance_usd" 100
                   "period" (json-object "from" "2026-09-15T09:30:00Z"
                                         "until" "2026-10-15T09:30:00Z")))
   "purchased" (json-object "balance_usd" 25)))

(-> ollama-account-tests--field-values (list) list)
(defun ollama-account-tests--field-values (document)
  "Return the field values of DOCUMENT in display order."
  (loop for block in (getf document :blocks)
        when (eq (first block) ':fields)
          append (mapcar #'second (second block))))

(-> test-ollama-account-reports () null)
(defun test-ollama-account-reports ()
  "Test that account reports preserve zeroes, missing metrics and both balance schemas."
  (with-test-configuration (configuration)
    (let* ((provider (make-instance 'ollama-cloud-provider :configuration configuration))
           (usage    (application-account-usage-document provider (ollama-account-tests--usage)))
           (values   (ollama-account-tests--field-values usage)))
      (test-assert (and (member "106000" values :test #'equal)
                        (member "46000" values :test #'equal)
                        (member "13600" values :test #'equal))
                   "account totals contain the service token counters")
      (test-assert (and (member "12" values :test #'equal)
                        (member "5" values :test #'equal)
                        (= (count "unknown" values :test #'equal) 12))
                   "legacy model groups, remainder and incomplete metrics remain distinct from zero")
      (test-assert (and (= (count "0" values :test #'equal) 4)
                        (member "0 USD" values :test #'equal))
                   "an empty bucket retains explicitly reported zero metrics")
      (let ((text (document-text usage)))
        (test-assert (< (search "2026-09-30T02:00:00Z to" text)
                        (search "2026-10-01T02:00:00Z to" text))
                     "usage buckets retain chronological service order"))
      (let ((values (ollama-account-tests--field-values
                     (application-account-balance-document
                      provider (ollama-account-tests--balance)))))
        (dolist (expected '("72.5 USD" "100 USD" "25 USD"
                            "2026-09-15T09:30:00Z" "2026-10-15T09:30:00Z"))
          (test-assert (member expected values :test #'equal)
                       "included allowance, period and purchased credits are reported separately")))
      (let ((values (ollama-account-tests--field-values
                     (application-account-balance-document
                      provider (ollama-account-tests--balance :legacy-p t)))))
        (test-assert (equal values '("75" "2026-10-01T07:00:00Z"
                                     "0" "2026-10-05T00:00:00Z" "25 USD"))
                     "legacy percentages and reset times do not become dollar allowances"))))
  nil)

(-> test-ollama-account-commands () null)
(defun test-ollama-account-commands ()
  "Test that account commands resolve and invoke provider APIs with caller options."
  (with-test-configuration (configuration)
    (let* ((provider      (make-instance 'ollama-cloud-provider :configuration configuration))
           (application   (make-instance 'application
                                         :configuration configuration
                                         :conversation  (conversation-create configuration)
                                         :provider      provider
                                         :tool-registry (make-instance 'tool-registry)
                                         :worker nil :agent nil))
           (initial-model (config :model configuration))
           (factory-calls 0)
           (calls         nil)
           (documents     nil))
      (test-call-with-function-replacements
       (list (list 'provider-account-usage
                   (lambda (selected &key range scope group-by)
                     (test-assert (eq selected provider) "usage uses the selected provider")
                     (push (list :usage range scope group-by) calls)
                     (ollama-account-tests--usage)))
             (list 'provider-account-balance
                   (lambda (selected)
                     (test-assert (eq selected provider) "balance uses the selected provider")
                     (push '(:balance) calls)
                     (ollama-account-tests--balance)))
             (list 'provider-authentication-provider
                   (lambda (selected name &key reasoning-summaries-p)
                     (declare (ignore reasoning-summaries-p))
                     (test-assert (and (eq selected configuration) (equal name "ollama-cloud"))
                                  "an explicit account provider uses the model-independent factory")
                     (incf factory-calls)
                     provider))
             (list 'application-present-document
                   (lambda (selected document)
                     (test-assert (eq selected application) "account output belongs to the calling application")
                     (push document documents)
                     nil)))
       (lambda ()
         (dolist (scenario '(("account-usage" (:range "24h" :scope "team" :group-by "model"))
                             ("account-usage" nil)
                             ("account-balance" nil)))
           (destructuring-bind (name arguments) scenario
             (let ((operation (application-operation-find application name)))
               (test-assert (typep operation 'application-command-operation)
                            "account commands resolve through the ordinary operation registry")
              (application-operation-invoke operation application arguments))))
         (setf (application-provider application) nil)
         (application-operation-invoke (application-operation-find application "account-balance")
                                       application '(:provider :ollama-cloud))))
      (test-assert (equal (reverse calls) '((:usage "24h" "team" "model")
                                            (:usage "7d" "self" nil) (:balance) (:balance)))
                   "explicit options and service defaults reach the provider account APIs")
      (test-assert (and (= factory-calls 1) (equal (config :model configuration) initial-model))
                   "account inspection can select a provider without changing the model")
      (test-assert (and (= (length documents) 4) (every #'document-p documents))
                   "each account request produces a structured document")))
  nil)

(-> test-ollama-account-api () null)
(defun test-ollama-account-api ()
  "Test native account endpoints, bearer authentication, query options and failures."
  (with-test-configuration (configuration)
    (let* ((provider (make-instance 'ollama-cloud-provider :configuration configuration))
           (usage    (ollama-account-tests--usage))
           (balance  (ollama-account-tests--balance))
           (status   200)
           (requests nil)
           (client
             (make-instance
              'cl-llm-provider-api:ollama-cloud-provider
              :http-function
              (lambda (url &key method headers content want-stream)
                (test-assert (and (eq method ':get) (null content) (null want-stream))
                             "account APIs use nonstreaming authenticated GET requests")
                (test-assert (equal (cdr (assoc "Authorization" headers :test #'string-equal))
                                    "Bearer ollama-account-test-key")
                             "account requests carry the request-local bearer key")
                (push url requests)
                (values (json-encode
                         (cond
                           ((/= status 200)
                            (json-object "error" "Account reporting unavailable."))
                           ((search "/usage?" url)
                            usage)
                           (t
                            balance)))
                        status '(("Retry-After" . "61")))))))
      (test-call-with-function-replacements
       (list (list 'ollama-cloud-call-with-client
                   (lambda (selected function)
                     (test-assert (eq selected provider) "account calls use the selected credential owner")
                     (funcall function client "ollama-account-test-key"))))
       (lambda ()
         (test-assert (equalp (provider-account-usage provider :range "24h" :scope "team" :group-by "model")
                             usage)
                      "native usage preserves buckets, groups, remainder and absent legacy fields")
         (let ((url (first requests)))
           (test-assert (and (eql (search "https://ollama.com/api/usage?" url) 0)
                             (search "range=24h" url) (search "scope=team" url)
                             (search "group_by=model" url))
                        "account options reach the hosted usage endpoint"))
         (test-assert (equalp (provider-account-balance provider) balance)
                      "the current balance schema survives the native request")
         (test-assert (equal (first requests) "https://ollama.com/api/balance")
                      "balances use a distinct endpoint without query parameters")
         (setf balance (ollama-account-tests--balance :legacy-p t))
         (test-assert (equalp (provider-account-balance provider) balance)
                      "the legacy balance schema survives the native request")
         (let ((before (length requests)))
           (dolist (arguments '((:range "1d") (:scope "everyone") (:group-by "user")))
             (test-assert
              (handler-case (progn (apply #'provider-account-usage provider arguments) nil)
                (configuration-error () t))
              "invalid account options fail before accessing credentials or transport"))
           (test-assert (= before (length requests)) "invalid options do not issue HTTP requests"))
         (dolist (failure '(401 402 403 429 503))
           (setf status failure)
           (dolist (operation (list (lambda () (provider-account-usage provider))
                                   (lambda () (provider-account-balance provider))))
             (let* ((before    (length requests))
                    (condition (handler-case (progn (funcall operation) nil)
                                 (provider-error (condition) condition))))
               (test-assert (and condition (= (provider-error-status condition) failure))
                            "account errors retain the HTTP status")
               (test-assert (= (length requests) (1+ before))
                            "account commands do not automatically poll or retry failed reports")
               (when (= failure 429)
                 (test-assert (= (provider-error-retry-after condition) 61)
                              "rate limits retain the service retry interval")))))
         (setf status 200
               (gethash "request_count" (json-get usage "totals")) -1)
         (test-assert
          (handler-case (progn (provider-account-usage provider) nil)
            (cl-llm-provider-api:provider-protocol-error () t))
          "invalid successful usage replies produce a protocol error")
         (setf balance (json-object "included" (json-object) "purchased" (json-object)))
         (test-assert
          (handler-case (progn (provider-account-balance provider) nil)
            (cl-llm-provider-api:provider-protocol-error () t))
          "invalid successful balance replies do not become invented zero credits")))))
  nil)
