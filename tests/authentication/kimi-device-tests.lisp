(in-package #:autolith)

;;;; -- Kimi Code Device Authentication Test Support --

(-> kimi-code-device-test--save-global-credentials (configuration) oauth-credentials)
(defun kimi-code-device-test--save-global-credentials (configuration)
  "Seed real global credentials with a token distinct from the device response."
  (let* ((manager (kimi-code-credential-manager-create configuration :region ':global))
         (source  (credential-manager-primary-source manager)))
    (credential-source-save
     source
     (make-instance 'oauth-credentials
                    :access-token  "kimi-global-access"
                    :refresh-token "kimi-global-refresh"
                    :id-token      nil
                    :account-id    "kimi-code"
                    :expires-at    nil
                    :source-path   (credential-source-pathname source)))))

(-> kimi-code-device-test--request-code-response (&key (:expires-in t)) string)
(defun kimi-code-device-test--request-code-response (&key (expires-in 1800))
  "Return a Kimi device authorization response with EXPIRES-IN."
  (json-encode
   (json-object "device_code" "kimi-device-secret"
                "user_code" "KIMI-CODE"
                "verification_uri" "https://auth.kimi.com/device"
                "verification_uri_complete" "https://auth.kimi.com/device?code=KIMI-CODE"
                "expires_in" expires-in
                "interval" 1)))

(-> kimi-code-device-test--token-response () string)
(defun kimi-code-device-test--token-response ()
  "Return an approved Kimi token response carrying opaque tokens."
  (json-encode
   (json-object "access_token"  "kimi-opaque-access"
                "refresh_token" "kimi-refresh"
                "expires_in"    900
                "token_type"    "Bearer")))

(-> kimi-code-device-test--approving-request-function () function)
(defun kimi-code-device-test--approving-request-function ()
  "Return a request function that approves a device authorization at its first poll."
  (lambda (&key method url headers content)
    (declare (ignore method headers content))
    (cond ((uiop:string-suffix-p url "/api/oauth/device_authorization")
           (values (kimi-code-device-test--request-code-response) 200 nil))
          ((uiop:string-suffix-p url "/api/oauth/token")
           (values (kimi-code-device-test--token-response) 200 nil))
          (t
           (error "Unexpected Kimi device test URL.")))))


;;;; -- Kimi Code Device Authentication Tests --

(-> kimi-code-device-test--complete-flow () null)
(defun kimi-code-device-test--complete-flow ()
  "Exercise device approval, opaque-token account identity, and region persistence."
  (with-test-configuration (configuration)
    (with-test-environment (("KIMI_CODE_REGION" nil))
      (let ((requests   nil)
            (poll-count 0)
            (clock      0))
        (flet ((request (&key method url headers content)
                 (push (list :method method :url url :headers headers :content content)
                       requests)
                 (cond
                   ((uiop:string-suffix-p url "/api/oauth/device_authorization")
                    (values (kimi-code-device-test--request-code-response) 200 nil))
                   ((uiop:string-suffix-p url "/api/oauth/token")
                    (incf poll-count)
                    (if (= poll-count 1)
                        (values (json-encode (json-object "error" "authorization_pending"))
                                400 nil)
                        (values (kimi-code-device-test--token-response) 200 nil)))
                   (t
                    (error "Unexpected Kimi device test URL."))))
               (pause (seconds)
                 (incf clock seconds))
               (now ()
                 clock))
          (let* ((client
                   (kimi-code-device-authentication-client-create
                    :oauth-host       "https://auth.kimi.com"
                    :request-function #'request
                    :sleep-function   #'pause
                    :clock-function   #'now
                    :browser-function (constantly t)))
                 (manager (kimi-code-credential-manager-create configuration :region ':mainland-cn))
                 (output  (make-string-output-stream)))
            (test-assert (eq (device-authentication-login client manager
                                                          :stream         output
                                                          :open-browser-p nil)
                             t)
                         "the Kimi device login reports success")
            (let* ((new-manager (kimi-code-credential-manager-create configuration))
                   (credentials (credential-manager-load new-manager)))
              (test-assert (eq (kimi-code-credential-manager-region new-manager) ':mainland-cn)
                           "a new session uses the region saved by login")
              (test-assert
               (and (string= (oauth-credentials-account-id credentials) "kimi-code")
                    (string= (oauth-credentials-access-token credentials) "kimi-opaque-access")
                    (string= (oauth-credentials-refresh-token credentials) "kimi-refresh"))
               "opaque Kimi tokens receive a stable account and remain renewable"))
            (let ((displayed (get-output-stream-string output)))
              (test-assert
               (and (search "KIMI-CODE" displayed)
                    (search "https://auth.kimi.com/device?code=KIMI-CODE" displayed)
                    (not (search "kimi-device-secret" displayed)))
               "the display includes only the public verification URL and code"))
            (let ((code-request
                    (device-authentication-test--request
                     requests "/api/oauth/device_authorization")))
              (test-assert
               (and code-request
                    (string= (getf code-request :content)
                             (format nil "client_id=~A" *kimi-code-oauth-client-id*)))
               "the device request uses Kimi's public client without an unsupported scope")))))))
  nil)

(-> kimi-code-device-test--reject-incomplete-authorization () null)
(defun kimi-code-device-test--reject-incomplete-authorization ()
  "Reject a device authorization that omits its expiry."
  (let ((client
          (kimi-code-device-authentication-client-create
           :request-function
           (lambda (&key method url headers content)
             (declare (ignore method url headers content))
             (values (kimi-code-device-test--request-code-response :expires-in nil)
                     200 nil)))))
    (test-assert
     (handler-case
         (progn (device-authentication-request-code client) nil)
       (device-authentication-error (condition)
          (test-object-contains-string-p condition "omitted required fields")))
     "a malformed Kimi device authorization signals a useful authentication error")
   nil))

(-> kimi-code-device-test--preserve-consistency-on-failure () null)
(defun kimi-code-device-test--preserve-consistency-on-failure ()
  "Publish the default only after credentials are safely stored in their own region."
  (with-test-configuration (configuration)
    (with-test-environment (("KIMI_CODE_REGION" nil))
      (kimi-code-device-test--save-global-credentials configuration)
      (let* ((client
               (kimi-code-device-authentication-client-create
                :oauth-host       "https://auth.kimi.com"
                :request-function (kimi-code-device-test--approving-request-function)))
             (preference (kimi-code--region-pathname (config :state-root configuration)))
             (mainland   (configuration-kimi-code-auth-path configuration ':mainland-cn))
             (writer     (symbol-function 'snapshot-write)))
        (snapshot-write preference ':global)
        (dolist (target (list mainland preference))
          (test-assert
           (test-call-with-function-replacements
            (list (list 'snapshot-write
                        (lambda (pathname form &rest arguments)
                          (when (equal pathname target)
                            (error 'store-error :pathname  pathname
                                                :operation ':write
                                                :message   "Injected Kimi login storage failure."))
                          (apply writer pathname form arguments))))
            (lambda ()
              (handler-case
                  (progn
                    (device-authentication-login
                     client (kimi-code-credential-manager-create configuration :region ':mainland-cn)
                     :stream (make-string-output-stream) :open-browser-p nil)
                    nil)
                (store-error (condition)
                  (equal (store-error-pathname condition) target)))))
           "login reports the failed publication")
          (test-assert (eq (snapshot-read preference) ':global)
                       "a failed login preserves the previous region preference")
          (test-assert
           (string= (oauth-credentials-access-token
                     (credential-manager-load (kimi-code-credential-manager-create configuration)))
                    "kimi-global-access")
           "a new session still loads the previous global credentials"))
        (with-test-environment (("KIMI_CODE_REGION" "mainland-cn"))
          (test-assert
           (string= (oauth-credentials-access-token
                     (credential-manager-load (kimi-code-credential-manager-create configuration)))
                    "kimi-opaque-access")
           "an explicit mainland session can load credentials saved before the preference write failed")))))
  nil)

(-> kimi-code-device-test--region-change-requires-login () null)
(defun kimi-code-device-test--region-change-requires-login ()
  "Selecting a region without its own credentials requires logging in there."
  (with-test-configuration (configuration)
    (kimi-code-device-test--save-global-credentials configuration)
    (with-test-environment (("KIMI_CODE_REGION" "mainland-cn"))
      (test-assert
       (handler-case
           (progn
             (credential-manager-load (kimi-code-credential-manager-create configuration))
             nil)
         (credentials-unavailable ()
           t))
       "mainland selection does not use saved global credentials")))
  nil)
