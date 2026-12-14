(in-package #:autolith)

;;;; -- Kimi Code Provider Test Support --

(-> kimi-code-provider-test--credentials (pathname) oauth-credentials)
(defun kimi-code-provider-test--credentials (pathname)
  "Return renewable opaque Kimi credentials rooted at PATHNAME."
  (make-instance 'oauth-credentials
                 :access-token  "kimi-access-secret"
                 :refresh-token "kimi-refresh-secret"
                 :id-token      nil
                 :account-id    "kimi-code"
                 :expires-at    nil
                 :source-path   pathname))

(-> kimi-code-provider-test--save-credentials (configuration) oauth-credentials)
(defun kimi-code-provider-test--save-credentials (configuration)
  "Save one Kimi credential record for CONFIGURATION."
  (let* ((manager (kimi-code-credential-manager-create configuration))
         (source  (credential-manager-primary-source manager))
         (credentials
           (kimi-code-provider-test--credentials (credential-source-pathname source))))
    (credential-source-save source credentials)))

(-> kimi-code-provider-test--header-value (string list) (option string))
(defun kimi-code-provider-test--header-value (name headers)
  "Return NAME's case-insensitive value from HEADERS."
  (rest (assoc name headers :test #'string-equal)))


;;;; -- Registration and Discovery --

(-> kimi-code-provider-test--registration-and-discovery () null)
(defun kimi-code-provider-test--registration-and-discovery ()
  "Test built-in construction, regional discovery, context windows, and efforts."
  (with-test-configuration (configuration)
    (with-test-environment (("KIMI_CODE_REGION" "global"))
      (let ((registration (provider-registration-find "kimi-code"))
            (requests     nil))
          (test-assert
           (and registration
                (eq (provider-registration-source registration) ':builtin)
                (eq (provider-registration-family registration) ':kimi-code)
                (eq (provider-registration-protocol registration) ':messages)
                (string= (configuration--provider-endpoint-for "k3.1-pro" "kimi-code")
                         "https://api.kimi.ai/coding/v1/messages"))
           "Kimi Code is a built-in Messages provider whose endpoint follows the region")
          (test-assert
           (equal (provider-model-reasoning-efforts-for "kimi-for-coding" :provider "kimi-code")
                  '("low" "high" "max"))
           "Kimi Code declares the documented efforts for kimi-for-coding")
        (let ((provider (provider-authentication-provider configuration "kimi-code")))
          (test-assert
           (and (typep provider 'kimi-code-provider)
                 (equal (merge-pathnames "kimi-code-auth-global.sexp"
                                         (config :state-root configuration))
                       (credential-source-pathname
                        (credential-manager-primary-source
                         (provider-credential-manager provider)))))
           "authentication constructs the provider before discovering models"))
        (kimi-code-provider-test--save-credentials configuration)
        (test-call-with-function-replacements
         (list
           (list 'provider-call-with-response-deadline
                 (lambda (seconds function)
                   (declare (ignore seconds))
                   (with-test-environment (("KIMI_CODE_REGION" "mainland-cn"))
                     (funcall function))))
          (list 'dexador:get
                (lambda (url &rest arguments)
                  (push (list :url url :headers (getf arguments :headers)) requests)
                  (values
                   (json-encode
                    (json-object
                     "data"
                     (json-array
                      (json-object
                       "id" "k3.1-pro"
                       "limit" (json-object "context" 1048576)
                       "think_efforts"
                       (json-object "valid_efforts" (json-array "low" "high" "max")))
                      (json-object
                       "id" "kimi-for-coding-highspeed"
                       "limit" (json-object "context" 262144)))))
                   200 nil))))
         (lambda ()
           (let ((models (kimi-code--fetch-models configuration)))
             (test-assert
              (equal models
                     '((:name "k3.1-pro" :context-window 1048576
                        :reasoning-efforts ("low" "high" "max"))
                       (:name "kimi-for-coding-highspeed" :context-window 262144)))
              "discovery preserves independent model metadata and thinking efforts"))))
        (let* ((request (first requests))
               (authorization
                 (kimi-code-provider-test--header-value
                  "Authorization" (getf request :headers))))
          (test-assert
           (and (string= (getf request :url) "https://api.kimi.ai/coding/v1/models")
                (string= authorization "Bearer kimi-access-secret"))
           "discovery uses the region of its credentials even if the override changes before HTTP"))
        (with-test-environment (("KIMI_CODE_REGION" "mainland-cn"))
          (test-assert
           (and (string= (kimi-code-oauth-host configuration) "https://auth.kimi.com")
                (string= (kimi-code-messages-endpoint configuration)
                         "https://api.kimi.com/coding/v1/messages")
                (string= (configuration--provider-endpoint-for "k3.1-pro" "kimi-code")
                         "https://api.kimi.com/coding/v1/messages"))
           "mainland selection changes both OAuth and inference hosts")))))
  nil)

(-> kimi-code-provider-test--configured-endpoint () null)
(defun kimi-code-provider-test--configured-endpoint ()
  "Test that the Messages endpoint uses the supplied configuration's state root."
  (with-test-configuration (default root)
    (with-test-environment (("KIMI_CODE_REGION" nil))
      (let* ((*configuration* default)
             (configuration   (configuration-copy
                               default
                               :model          "k3.1-pro"
                               :model-provider "kimi-code"
                               :state-root     (merge-pathnames "kimi-state/" root))))
        (snapshot-write (kimi-code--region-pathname (config :state-root default)) ':global)
        (snapshot-write (kimi-code--region-pathname (config :state-root configuration)) ':mainland-cn)
        (test-assert (string= (config :provider-endpoint configuration)
                              "https://api.kimi.com/coding/v1/messages")
                     "the derived endpoint reads the supplied state root, not the ambient configuration"))))
  nil)


;;;; -- Request Projection and Transport --

(-> kimi-code-provider-test--request-and-transport () null)
(defun kimi-code-provider-test--request-and-transport ()
  "Test Kimi thinking fields and authenticated Messages streaming."
  (with-test-configuration (configuration)
    (with-test-environment (("KIMI_CODE_REGION" nil))
      (let* ((configuration
               (configuration-copy configuration
                                   :model            "k3.1-pro"
                                   :model-provider   "kimi-code"
                                   :reasoning-effort "high"))
             (provider     (provider-create configuration))
             (conversation (conversation-create configuration :identifier "kimi-request"))
             (credentials
               (kimi-code-provider-test--credentials
                 (configuration-kimi-code-auth-path configuration ':global)))
             (posts        nil))
        (multiple-value-bind (request delivery)
            (provider-request-object provider conversation #())
          (declare (ignore delivery))
          (test-assert
           (and (equal (json-get (json-get request "thinking") "type") "enabled")
                (equal (json-get (json-get request "output_config") "effort") "high"))
           "Kimi requests enable thinking and carry the selected effort")
          (snapshot-write (kimi-code--region-pathname (config :state-root configuration)) ':mainland-cn)
          (test-assert (eq (kimi-code-region configuration) ':mainland-cn)
                       "the saved mainland preference applies to new sessions")
          (test-call-with-function-replacements
           (list
            (list 'dexador:post
                  (lambda (url &rest arguments)
                    (push (list :url     url
                                :headers (getf arguments :headers)
                                :content (getf arguments :content))
                          posts)
                    (values (make-string-input-stream "") 200 nil))))
           (lambda ()
             (provider-open-response-stream
              provider request :credentials credentials :conversation conversation)))
          (let* ((post    (first posts))
                 (headers (getf post :headers)))
            (test-assert
             (and (string= (getf post :url) "https://api.kimi.ai/coding/v1/messages")
                  (string= (kimi-code-provider-test--header-value "x-api-key" headers)
                           "kimi-access-secret")
                  (string= (kimi-code-provider-test--header-value "anthropic-version" headers)
                           *anthropic-api-version*)
                  (null (kimi-code-provider-test--header-value "Authorization" headers)))
              "Messages streaming authenticates against the manager's region after the preference changes")))
        (let* ((configuration (configuration-copy configuration
                                                 :model            "kimi-for-coding-highspeed"
                                                 :model-provider   "kimi-code"
                                                 :reasoning-effort "high"))
               (provider      (provider-create configuration))
               (conversation  (conversation-create configuration :identifier "kimi-highspeed")))
          (multiple-value-bind (request delivery)
              (provider-request-object provider conversation #())
            (declare (ignore delivery))
            (test-assert
             (and (equal (json-get (json-get request "thinking") "type") "enabled")
                  (not (nth-value 1 (gethash "output_config" request))))
             "a Kimi Code model without a configurable effort receives thinking without an effort"))))))
  nil)
