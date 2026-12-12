(in-package #:autolith)

;;;; -- ChatGPT Device Authentication Test Support --


(-> device-authentication-test--manager () credential-manager)
(defun device-authentication-test--manager ()
  "Return a credential manager whose writable source records test credentials."
  (make-instance
   'credential-manager
   :primary-source
   (make-instance 'recording-autolith-credential-source
                  :pathname #P"/tmp/autolith-device-authentication/auth.sexp")
   :bootstrap-source
   (make-instance 'codex-bootstrap-credential-source
                  :pathname #P"/tmp/autolith-device-authentication/codex-auth.json")))

(-> device-authentication-test--base64url (string) string)
(defun device-authentication-test--base64url (source)
  "Return SOURCE encoded as unpadded RFC 4648 Base64url text."
  (string-right-trim
   '(#\=)
   (substitute #\_
               #\/
               (substitute #\-
                           #\+
                           (cl-base64:string-to-base64-string source)))))

(-> device-authentication-test--jwt (json-object) string)
(defun device-authentication-test--jwt (payload)
  "Return an unsigned test JWT containing PAYLOAD."
  (format nil "~A.~A.signature"
          (device-authentication-test--base64url "{\"alg\":\"none\"}")
          (device-authentication-test--base64url (json-encode payload))))


;;;; -- ChatGPT Device Authentication Tests --

(-> device-authentication-test--complete-flow () null)
(defun device-authentication-test--complete-flow ()
  "Exercise request, pending poll, exchange, display, and secure publication."
  (let* ((account-id                                     "account-test-123")
         (id-token
           (device-authentication-test--jwt
            (json-object
             "https://api.openai.com/auth"
             (json-object "chatgpt_account_id" account-id))))
         (requests                                       nil)
         (poll-count                                     0)
         (clock                                          0)
         (sleeps                                         nil)
         (opened-url                                     nil)
         (*device-authentication-test-saved-credentials* nil))
    (flet ((request (&key method url headers content)
             (push (list :method  method
                         :url     url
                         :headers headers
                         :content content)
                   requests)
             (cond
               ((uiop:string-suffix-p
                 url
                 "/api/accounts/deviceauth/usercode")
                (values
                 (json-encode
                  (json-object
                   "device_auth_id" "device-test-123"
                   "user_code" "TEST-CODE"
                   "interval" "2"))
                 200
                 nil))
               ((uiop:string-suffix-p
                 url
                 "/api/accounts/deviceauth/token")
                (incf poll-count)
                (if (= poll-count 1)
                    (values "{}" 404 nil)
                    (values
                     (json-encode
                      (json-object
                       "authorization_code" "authorization-test-123"
                       "code_challenge" "challenge-test-123"
                       "code_verifier" "verifier-test-123"))
                     200
                     nil)))
               ((uiop:string-suffix-p url "/oauth/token")
                (values
                 (json-encode
                  (json-object
                   "id_token" id-token
                   "access_token" "access-test-123"
                   "refresh_token" "refresh-test-123"))
                 200
                 nil))
               (t
                (error "Unexpected test URL."))))

           (pause (seconds)
             (push seconds sleeps)
             (incf clock seconds))

           (now ()
             clock)

           (open-browser (url)
             (setf opened-url url)
             t))
      (let* ((client
               (device-authentication-client-create
                :issuer           "https://issuer.test/"
                :request-function #'request
                :sleep-function   #'pause
                :clock-function   #'now
                :browser-function #'open-browser))
             (manager          (device-authentication-test--manager))
             (output
               (with-output-to-string (stream)
                 (test-assert
                  (device-authentication-login client manager :stream stream)
                  "the complete device flow succeeds")))
             (ordered-requests (nreverse requests))
             (code-request
               (device-authentication-test--request
                ordered-requests
                "/api/accounts/deviceauth/usercode"))
             (exchange-request
               (device-authentication-test--request
                ordered-requests
                "/oauth/token"))
             (saved            *device-authentication-test-saved-credentials*))
        (test-assert (= poll-count 2)
                     "pending authorization is polled until approved")
        (test-assert (equal sleeps '(2))
                     "the server polling interval is honored")
        (test-assert
         (string= opened-url "https://issuer.test/codex/device")
         "the configured browser receives the verification URL")
        (test-assert (search "https://issuer.test/codex/device" output)
                     "the verification URL is always displayed")
        (test-assert (search "TEST-CODE" output)
                     "the one-time user code is always displayed")
        (dolist (secret (list id-token
                              "access-test-123"
                              "refresh-test-123"
                              "authorization-test-123"
                              "verifier-test-123"))
          (test-assert (null (search secret output))
                       "credential material is never displayed"))
        (test-assert
         (string=
          (json-get (json-decode (getf code-request :content)) "client_id")
          *openai-oauth-client-id*)
         "the current public OAuth client identifier is sent")
        (test-assert
         (string-equal
          (rest (assoc "Content-Type"
                       (getf exchange-request :headers)
                       :test #'string-equal))
          "application/x-www-form-urlencoded")
         "the code exchange uses form encoding")
        (test-assert
         (search "redirect_uri=https%3A%2F%2Fissuer.test%2Fdeviceauth%2Fcallback"
                 (getf exchange-request :content))
         "the code exchange uses the configured issuer's device callback")
        (test-assert (typep saved 'oauth-credentials)
                     "credentials are published through Autolith's store protocol")
        (test-assert
         (string= (oauth-credentials-account-id saved) account-id)
         "the nested ChatGPT account identifier is extracted")
        (test-assert
         (string= (oauth-credentials-access-token saved) "access-test-123")
         "the exchanged access token reaches only the credential store")
        (test-assert
         (equal (oauth-credentials-source-path saved)
                #P"/tmp/autolith-device-authentication/auth.sexp")
         "saved credentials are attributed to Autolith's private store")))
    nil))

(-> device-authentication-test--protected-login () null)
(defun device-authentication-test--protected-login ()
  "Test that device sign-in only saves credentials after approval."
  (dolist (expected '(:authenticated :cancelled :disconnected))
    (with-test-configuration (configuration)
      (let* ((application (make-instance 'application :configuration configuration))
             (provider    (provider-authentication-provider configuration "chatgpt"))
             (source      (credential-manager-primary-source (provider-credential-manager provider)))
             (await       (symbol-function 'application-interaction-await))
             (hub         (application-client-hub application))
             (principal   "owner")
             (connection  (make-world-mux-connection :capabilities '(:interactions :protected-interactions)))
             (route       (make-world-mux-route :connection connection :principal principal
                                               :topics *application-interaction-topics*))
             (challenge   nil)
             (code        "SYNTHETIC-DEVICE-CODE")
             (token       "synthetic-access-token"))
        (labels ((answer (descriptor &key action (value ':null))
                   "Answer DESCRIPTOR from the admitted route."
                   (application-interaction-answer application principal
                                                   :route          route
                                                   :interaction-id (getf descriptor :id)
                                                   :revision       (getf descriptor :revision)
                                                   :action         action
                                                   :value          value))

                 (request (&key method url headers content)
                   "Return synthetic code issuance and token exchange results."
                   (declare (ignore method headers content))
                   (cond
                     ((uiop:string-suffix-p url "/deviceauth/usercode")
                      (values (json-encode (json-object "device_auth_id" "device-fixture"
                                                        "user_code" code "interval" "1"))
                              200 nil))
                     ((uiop:string-suffix-p url "/oauth/token")
                      (values (json-encode (json-object "id_token" (device-authentication-test--jwt
                                                                    (json-object "chatgpt_account_id" "device-account"))
                                                        "access_token" token "refresh_token" "synthetic-refresh-token"))
                              200 nil))
                     (t
                      (error "Unexpected synthetic device authorization request."))))

                 (poll (client authorization)
                   "Simulate approval, cancellation, or disconnection during device polling."
                   (declare (ignore client authorization))
                   (case expected
                     (:cancelled
                      (answer challenge :action ':cancel))
                     (:disconnected
                      (client-hub--route-cleanup application route ':test-disconnected)
                      (sb-sys:with-deadline (:seconds 3) (sleep 10))))
                   (make-instance 'device-authorization-code
                                  :authorization-code "synthetic-authorization-code"
                                  :code-verifier      "synthetic-verifier")))
          (test-call-with-function-replacements
           (list
            (list 'world-mux-route-publish
                  (lambda (target topic &key cursor data operation-id)
                    (declare (ignore cursor operation-id))
                    (when (and (eq target route) (eq topic ':interaction-opened) (eq (getf data :kind) ':page))
                      (setf challenge data))
                    t))
            (list 'application-interaction-await
                  (lambda (interaction)
                    (let ((descriptor (application-interaction-descriptor interaction)))
                      (when (eq (getf descriptor :kind) ':picker)
                        (let ((choice (find-if (lambda (entry)
                                                (member (getf entry :label) '("chatgpt" "device-code") :test #'equal))
                                              (getf (getf descriptor :content) :choices))))
                          (answer descriptor :action ':choose :value (getf choice :id)))))
                    (funcall await interaction)))
            (list 'provider-device-authentication-client
                  (lambda (target)
                    (declare (ignore target))
                    (device-authentication-client-create
                     :issuer "https://issuer.test" :request-function #'request :poll-function #'poll)))
            (list 'chatgpt-oauth-login
                  (lambda (manager &key stream open-browser-p)
                    (declare (ignore manager stream open-browser-p))
                    (error "The device method must not start a browser login.")))
            (list 'application-present
                  (lambda (target content)
                    (declare (ignore target content))
                    nil)))
           (lambda ()
             (let ((*application-client-route*      route)
                   (*application-interaction-owner* principal))
               (with-lock-held ((client-hub-lock hub))
                 (push route (client-hub-routes hub)))
               (unwind-protect
                    (multiple-value-bind (status name)
                        (if (eq expected ':authenticated)
                            (application-authenticate application nil ':onboarding)
                            (application-authenticate application "chatgpt" ':device-code))
                      (test-assert (eq status expected) "Device sign-in returns the expected outcome.")
                      (test-assert (equal name (if (eq expected ':authenticated) "chatgpt"))
                                   "The provider name is returned after successful sign-in."))
                 (with-lock-held ((client-hub-lock hub))
                   (setf (client-hub-routes hub) nil))))))
          (test-assert (and (getf challenge :protected-p)
                            (search code (getf (getf challenge :content) :body)))
                       "The protected page contains the one-time code.")
          (let ((saved (credential-source-load source)))
            (if (eq expected ':authenticated)
                (test-assert (and saved (equal token (oauth-credentials-access-token saved)))
                             "approved authorization saves the exchanged credential")
                (test-assert (null saved) "abandoned authorization does not save a credential")))))))
  nil)

(-> device-authentication-test--injected-poll () null)
(defun device-authentication-test--injected-poll ()
  "Verify high-level authentication accepts an injected polling effect."
  (let* ((account-id                                     "account-from-access")
         (access-token
           (device-authentication-test--jwt
            (json-object "chatgpt_account_id" account-id)))
         (secret-guard-observed-p                        nil)
         (*device-authentication-test-saved-credentials* nil))
    (flet ((request (&key method url headers content)
             (declare (ignore method headers content))
             (cond
               ((uiop:string-suffix-p
                 url
                 "/api/accounts/deviceauth/usercode")
                (values
                 (json-encode
                  (json-object
                   "device_auth_id" "device-injected"
                   "user_code" "INJECTED-CODE"
                   "interval" "7"))
                 200
                 nil))
               ((uiop:string-suffix-p url "/oauth/token")
                (values
                 (json-encode
                  (json-object
                   "id_token"
                   (device-authentication-test--jwt (json-object))
                   "access_token" access-token
                   "refresh_token" "refresh-injected"))
                 200
                 nil))
               (t
                (error "The injected poll should avoid the poll endpoint."))))

           (poll (client authorization)
             (declare (ignore client))
             (setf secret-guard-observed-p (secret-use-active-p))
             (test-assert
              (string= (device-authorization-user-code authorization)
                       "INJECTED-CODE")
              "the injected poll receives the requested authorization")
             (make-instance 'device-authorization-code
                            :authorization-code "authorization-injected"
                            :code-verifier      "verifier-injected"))

           (unexpected-sleep (seconds)
             (declare (ignore seconds))
             (error "The injected poll must not sleep.")))
      (let ((client
              (device-authentication-client-create
               :issuer           "https://issuer.test"
               :request-function #'request
               :poll-function    #'poll
               :sleep-function   #'unexpected-sleep)))
        (with-output-to-string (stream)
          (device-authentication-login
           client
           (device-authentication-test--manager)
           :stream         stream
           :open-browser-p nil))
        (test-assert
         secret-guard-observed-p
         "device authorization holds the process-wide transient-secret guard")
        (test-assert
         (string= (oauth-credentials-account-id
                   *device-authentication-test-saved-credentials*)
                  account-id)
         "account extraction falls back from the ID token to the access token")))
    nil))

(-> device-authentication-test--timeout () null)
(defun device-authentication-test--timeout ()
  "Verify pending responses stop at the configured polling deadline."
  (let ((clock                                          0)
        (poll-count                                     0)
        (request-guard-observed-p                       nil)
        (*device-authentication-test-saved-credentials* nil))
    (flet ((request (&key method url headers content)
             (declare (ignore method headers content))
             (if (uiop:string-suffix-p
                  url
                  "/api/accounts/deviceauth/usercode")
                 (progn
                   (setf request-guard-observed-p
                         (secret-use-active-p))
                   (values
                    (json-encode
                     (json-object
                      "device_auth_id" "device-timeout"
                      "user_code" "TIMEOUT-CODE"
                      "interval" "5"))
                    200
                    nil))
                 (progn
                   (incf poll-count)
                   (values "{}" 403 nil))))

           (pause (seconds)
             (incf clock seconds))

           (now ()
             clock))
      (let* ((client
               (device-authentication-client-create
                :issuer           "https://issuer.test"
                :request-function #'request
                :sleep-function   #'pause
                :clock-function   #'now
                :poll-timeout     10))
             (authorization (device-authentication-request-code client)))
        (test-assert
         request-guard-observed-p
         "direct device-code requests hold the transient-secret guard")
        (device-authentication-test--signals
         (lambda ()
           (device-authentication-complete
            client
            authorization
            (device-authentication-test--manager)))
         ':poll)
        (test-assert (= poll-count 2)
                     "pending authorization stops at its deadline")
        (test-assert (null *device-authentication-test-saved-credentials*)
                     "timed-out authentication publishes no credentials")))
    nil))

(-> device-authentication-test--error-echo-containment () null)
(defun device-authentication-test--error-echo-containment ()
  "Verify device-flow failures cannot echo transient request credentials."
  (let ((device-id                                      "device-secret-echo")
        (user-code                                      "USER-SECRET-ECHO")
        (*device-authentication-test-saved-credentials* nil))
    (flet ((request (&key method url headers content)
             (declare (ignore method headers content))
             (if
              (uiop:string-suffix-p
               url
               "/api/accounts/deviceauth/usercode")
              (values
               (json-encode
                (json-object
                 "device_auth_id" device-id
                 "user_code" user-code
                 "interval" "1"))
               200
               nil)
              (values
               (json-encode
                (json-object
                 "error"
                 (format nil "~A/~A" device-id user-code)))
               400
               nil))))
      (let* ((client
               (device-authentication-client-create
                :issuer           "https://issuer.test"
                :request-function #'request))
             (authorization (device-authentication-request-code client))
             (condition
               (handler-case
                   (progn
                     (device-authentication-complete
                      client
                      authorization
                      (device-authentication-test--manager))
                     nil)
                 (device-authentication-error (failure)
                   failure))))
        (test-assert
         (and
          condition
          (not (test-object-contains-string-p condition device-id))
          (not (test-object-contains-string-p condition user-code))
          (test-object-contains-string-p
           condition
           *device-authentication-redaction-marker*))
         "poll failures redact echoed device identifiers and user codes"))))
  (let ((authorization-code                             "authorization-secret-echo")
        (code-verifier                                  "verifier-secret-echo")
        (*device-authentication-test-saved-credentials* nil))
    (flet ((request (&key method url headers content)
             (declare (ignore method headers content))
             (cond
               ((uiop:string-suffix-p
                 url
                 "/api/accounts/deviceauth/usercode")
                (values
                 (json-encode
                  (json-object
                   "device_auth_id" "device-exchange-echo"
                   "user_code" "EXCHANGE-ECHO"
                   "interval" "1"))
                 200
                 nil))
               ((uiop:string-suffix-p
                 url
                 "/api/accounts/deviceauth/token")
                (values
                 (json-encode
                  (json-object
                   "authorization_code" authorization-code
                   "code_verifier" code-verifier))
                 200
                 nil))
               (t
                (values
                 (json-encode
                  (json-object
                   "error"
                   (format
                    nil
                    "~A/~A"
                    authorization-code
                    code-verifier)))
                 400
                 nil)))))
      (let* ((client
               (device-authentication-client-create
                :issuer           "https://issuer.test"
                :request-function #'request))
             (authorization (device-authentication-request-code client))
             (condition
               (handler-case
                   (progn
                     (device-authentication-complete
                      client
                      authorization
                      (device-authentication-test--manager))
                     nil)
                 (device-authentication-error (failure)
                   failure))))
        (test-assert
         (and
          condition
          (not
           (test-object-contains-string-p
            condition authorization-code))
          (not (test-object-contains-string-p condition code-verifier))
          (test-object-contains-string-p
           condition
           *device-authentication-redaction-marker*))
         "exchange failures redact echoed authorization and PKCE values"))))
  nil)

(-> device-authentication-test--declined () null)
(defun device-authentication-test--declined ()
  "Verify a declined authorization exposes only its safe OAuth code."
  (let ((*device-authentication-test-saved-credentials* nil))
    (flet ((request (&key method url headers content)
             (declare (ignore method headers content))
             (if (uiop:string-suffix-p
                  url
                  "/api/accounts/deviceauth/usercode")
                 (values
                  (json-encode
                   (json-object
                    "device_auth_id" "device-declined"
                    "user_code" "DECLINED-CODE"
                    "interval" "1"))
                  200
                  nil)
                 (values
                  (json-encode
                   (json-object
                    "error" "authorization_declined"
                    "error_description" "A sensitive provider explanation"))
                  401
                  nil))))
      (let* ((client
               (device-authentication-client-create
                :issuer           "https://issuer.test"
                :request-function #'request))
             (authorization (device-authentication-request-code client)))
        (device-authentication-test--signals
         (lambda ()
           (device-authentication-complete
            client
            authorization
            (device-authentication-test--manager)))
         ':poll
         :status 401
         :code   "authorization_declined")
        (test-assert (null *device-authentication-test-saved-credentials*)
                     "declined authentication publishes no credentials")))
    nil))

(-> device-authentication-test--missing-account () null)
(defun device-authentication-test--missing-account ()
  "Verify token exchange without an account identifier is never published."
  (let ((*device-authentication-test-saved-credentials* nil))
    (flet ((request (&key method url headers content)
             (declare (ignore method headers content))
             (cond
               ((uiop:string-suffix-p
                 url
                 "/api/accounts/deviceauth/usercode")
                (values
                 (json-encode
                  (json-object
                   "device_auth_id" "device-no-account"
                   "user_code" "NO-ACCOUNT-CODE"
                   "interval" "1"))
                 200
                 nil))
               ((uiop:string-suffix-p
                 url
                 "/api/accounts/deviceauth/token")
                (values
                 (json-encode
                  (json-object
                   "authorization_code" "authorization-no-account"
                   "code_verifier" "verifier-no-account"))
                 200
                 nil))
               (t
                (values
                 (json-encode
                  (json-object
                   "id_token"
                   (device-authentication-test--jwt (json-object))
                   "access_token"
                   (device-authentication-test--jwt (json-object))
                   "refresh_token" "refresh-no-account"))
                 200
                 nil)))))
      (let* ((client
               (device-authentication-client-create
                :issuer           "https://issuer.test"
                :request-function #'request))
             (authorization (device-authentication-request-code client)))
        (device-authentication-test--signals
         (lambda ()
           (device-authentication-complete
            client
            authorization
            (device-authentication-test--manager)))
         ':credentials)
        (test-assert (null *device-authentication-test-saved-credentials*)
                     "an incomplete token exchange is never published")))
    nil))
