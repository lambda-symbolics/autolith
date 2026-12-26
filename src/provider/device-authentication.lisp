(in-package #:autolith)

;;;; -- RFC 8628 Conditions --

(define-condition device-authentication-error
    (cl-rfc8628:device-authentication-error authentication-error)
  ()
  (:documentation
   "A device authentication failure in Autolith's condition hierarchy."))


;;;; -- Private Device Challenges --

(defparameter *provider-device-authentication-poll-wrapper* nil
  "The optional function that wraps device polling in a private challenge.")

(defmethod device-authentication-client-poll-function :around
    ((client device-authentication-client))
  "Return a poll function that runs inside the private challenge, if configured.
The challenge must close successfully before credentials can be saved."
  (let ((poll    (call-next-method))
        (wrapper *provider-device-authentication-poll-wrapper*))
    (if wrapper
        (lambda (client authorization)
          (funcall wrapper (lambda () (funcall poll client authorization))))
        poll)))

(defmethod device-authentication-login :around
    ((client device-authentication-client) (manager credential-manager)
     &key stream open-browser-p)
  "Use a private challenge for device login if one is available."
  (declare (ignore stream open-browser-p))
  (if-let ((present *provider-authentication-challenge-function*))
    (let* ((authorization (device-authentication-request-code client))
           (body          (with-output-to-string (output)
                            (device-authentication-display-code client authorization output)))
           (challenge     (list :title            "Device sign-in"
                                :instructions     body
                                :verification-url (device-authorization-verification-url authorization)
                                :user-code        (device-authorization-user-code authorization)
                                :expires-in       (if (typep authorization 'rfc8628-device-authorization)
                                                      (rfc8628-device-authorization-expires-in authorization)
                                                      (device-authentication-client-poll-timeout client))))
           (*provider-device-authentication-poll-wrapper*
             (lambda (wait) (funcall present challenge wait))))
      (device-authentication-complete client authorization manager))
    (call-next-method)))


;;;; -- ChatGPT Device Authentication State --

(defclass device-authorization-code ()
  ((authorization-code
    :initarg       :authorization-code
    :reader        device-authorization-code-value
    :type          non-empty-string
    :documentation "The short-lived OAuth authorization code.")
   (code-verifier
    :initarg       :code-verifier
    :reader        device-authorization-code-verifier
    :type          non-empty-string
    :documentation "The PKCE verifier returned by the device service."))
  (:documentation "The short-lived result of an approved device authorization."))


;;;; -- ChatGPT Device Authentication Methods --

(defclass device-authentication-prompt ()
  ((service-name
    :initarg       :service-name
    :reader        device-authentication-prompt-service-name
    :type          non-empty-string
    :documentation "The printable name of the account service.")
   (notice
    :initarg       :notice
    :reader        device-authentication-prompt-notice
    :type          non-empty-string
    :documentation "The advice that is displayed below the code."))
  (:default-initargs
   :notice "Continue only if you started this login in Autolith and the browser shows the same code.")
  (:documentation "The text that a device authentication client displays for a login."))

(defmethod device-authentication-display-code
    ((client device-authentication-prompt) (authorization device-authorization) (stream stream))
  "Display the verification URL and the one-time code of AUTHORIZATION."
  (format stream "~&Sign in with ~A:~%  Open: ~A~%  Code: ~A~%~%~A~%"
          (device-authentication-prompt-service-name client)
          (device-authorization-verification-url authorization)
          (device-authorization-user-code authorization)
          (device-authentication-prompt-notice client))
  (finish-output stream)
  nil)

(defclass openai-device-authentication-client (device-authentication-prompt device-authentication-client)
  ()
  (:default-initargs
   :service-name "ChatGPT"
   :notice       "The code expires in 15 minutes. Continue only if you started this login in Autolith.")
  (:documentation
   "Client for OpenAI's proprietary ChatGPT device authorization."))

(defmethod device-authentication-request-code
    ((client openai-device-authentication-client))
  "Request a fresh user code from CLIENT's configured OpenAI issuer."
  (let* ((document
           (device-authentication-json-request
            :client       client
            :url          (device-authentication-issuer-url
                           client
                           "/api/accounts/deviceauth/usercode")
            :content-type "application/json"
            :content      (json-encode
                           (json-object
                            "client_id"
                            (device-authentication-client-id client)))
            :stage        ':request-code))
         (device-authorization-id
           (json-get document "device_auth_id"))
         (user-code
           (or (json-get document "user_code")
               (json-get document "usercode")))
         (poll-interval
           (device-authentication-poll-interval
            (json-get document "interval"))))
    (unless (and (non-empty-string-p device-authorization-id)
                 (non-empty-string-p user-code))
      (device-authentication-fail
       :stage   ':request-code
       :message "The device authorization response omitted required fields."))
    (make-instance 'device-authorization
                   :verification-url
                   (device-authentication-issuer-url client "/codex/device")
                   :user-code               user-code
                   :device-authorization-id device-authorization-id
                   :poll-interval           poll-interval)))

(defmethod device-authentication-complete
    ((client openai-device-authentication-client)
     (authorization device-authorization)
     (manager credential-manager))
  "Poll AUTHORIZATION, exchange the code, and save the credentials."
  (let* ((authorization-code
           (funcall
            (device-authentication-client-poll-function client)
            client
            authorization))
         (primary-source (credential-manager-primary-source manager)))
    (unless (typep authorization-code 'device-authorization-code)
      (device-authentication-fail
       :stage   ':poll
       :message "The device authorization poll returned an invalid result."))
    (let ((credentials
            (device-authentication--exchange-code
             :client             client
             :authorization-code authorization-code
             :source-path        (credential-source-pathname primary-source))))
      (credential-manager-accept-account
       manager credentials :allow-change t)
      (credential-source-save primary-source credentials))
    t))


;;;; -- ChatGPT Device Authentication Construction and Presentation --

(-> device-authentication-client-create
    (&key
     (:issuer string)
     (:client-id string)
     (:request-function (option function))
     (:poll-function (option function))
     (:sleep-function function)
     (:clock-function function)
     (:browser-function function)
     (:poll-timeout integer))
    device-authentication-client)
(defun device-authentication-client-create
    (&key
       (issuer *openai-oauth-issuer*)
       (client-id *openai-oauth-client-id*)
       request-function
       poll-function
       (sleep-function #'sleep)
       (clock-function #'device-authentication-monotonic-seconds)
       (browser-function #'device-authentication-open-browser)
       (poll-timeout *device-authentication-timeout*))
  "Create a ChatGPT device client with optional I/O and timing overrides."
  (unless (and (non-empty-string-p issuer)
               (non-empty-string-p client-id)
               (plusp poll-timeout))
    (device-authentication-fail
     :stage   ':configuration
     :message "Device authentication configuration is invalid."))
  (make-instance 'openai-device-authentication-client
                 :issuer           (string-right-trim '(#\/) issuer)
                 :client-id        client-id
                 :request-function
                 (or request-function #'device-authentication-request)
                 :poll-function
                 (or poll-function #'device-authentication--poll-for-code)
                 :sleep-function   sleep-function
                 :clock-function   clock-function
                 :browser-function browser-function
                 :poll-timeout     poll-timeout))


;;;; -- Private ChatGPT Device Flow --

(-> device-authentication--poll-for-code
    (device-authentication-client device-authorization)
    device-authorization-code)
(defun device-authentication--poll-for-code (client authorization)
  "Poll CLIENT until AUTHORIZATION succeeds, fails, or reaches its deadline."
  (let* ((clock      (device-authentication-client-clock-function client))
         (started-at (funcall clock))
         (deadline   (+ started-at
                        (device-authentication-client-poll-timeout client)))
         (url        (device-authentication-issuer-url
                      client
                      "/api/accounts/deviceauth/token"))
         (content
           (json-encode
            (json-object
             "device_auth_id" (device-authorization-id authorization)
             "user_code" (device-authorization-user-code authorization)))))
    (loop
      (multiple-value-bind (body status response-headers)
          (device-authentication-invoke-request
           :client  client
           :url     url
           :headers (list (cons "Content-Type" "application/json")
                          (cons "Accept" "application/json")
                          (cons "User-Agent"
                                (provider-user-agent)))
           :content content
           :stage   ':poll)
        (declare (ignore response-headers))
        (cond
          ((device-authentication-success-status-p status)
           (let* ((document
                    (handler-case
                        (json-decode body)
                      (error ()
                        (device-authentication-fail
                         :stage   ':poll
                         :message "The approved device response contained invalid JSON."))))
                  (authorization-code
                    (and (json-object-p document)
                         (json-get document "authorization_code")))
                  (code-verifier
                    (and (json-object-p document)
                         (json-get document "code_verifier"))))
             (unless (and (non-empty-string-p authorization-code)
                          (non-empty-string-p code-verifier))
               (device-authentication-fail
                :stage   ':poll
                :message "The approved device response omitted required fields."))
             (return
               (make-instance 'device-authorization-code
                              :authorization-code authorization-code
                              :code-verifier      code-verifier))))
          ((member status '(403 404))
           (unless (device-authentication-await-poll
                    client deadline (device-authorization-poll-interval authorization))
             (device-authentication-fail
              :stage   ':poll
              :message "Device authentication timed out after 15 minutes.")))
          (t
           (let ((code
                   (device-authentication-error-code-of-body
                    body
                    (list
                     (device-authorization-id authorization)
                     (device-authorization-user-code authorization)
                     content))))
             (device-authentication-fail
              :stage   ':poll
              :message (format nil "Device authorization was not completed~@[ (~A)~]."
                               code)
              :status  status
              :code    code))))))))

(-> device-authentication--exchange-code
    (&key
     (:client device-authentication-client)
     (:authorization-code device-authorization-code)
     (:source-path pathname))
    oauth-credentials)
(defun device-authentication--exchange-code
    (&key client authorization-code source-path)
  "Exchange AUTHORIZATION-CODE and record SOURCE-PATH in the credentials."
  (let* ((redirect-url
           (device-authentication-issuer-url client "/deviceauth/callback"))
         (content
           (url-encode-params
            (browser-authentication-code-parameters
             :client-id    (device-authentication-client-id client)
             :code         (device-authorization-code-value authorization-code)
             :verifier     (device-authorization-code-verifier authorization-code)
             :redirect-uri redirect-url)))
         (document
           (device-authentication-json-request
            :client       client
            :url          (device-authentication-issuer-url client "/oauth/token")
            :content-type "application/x-www-form-urlencoded"
            :content      content
            :stage        ':exchange
            :secret-values
            (list
             (device-authorization-code-value authorization-code)
             (device-authorization-code-verifier authorization-code)
             content)))
         (id-token      (json-get document "id_token"))
         (access-token  (json-get document "access_token"))
         (refresh-token (json-get document "refresh_token"))
         (account-id
           (or (and (stringp id-token)
                    (jwt-account-id id-token))
               (and (stringp access-token)
                    (jwt-account-id access-token)))))
    (unless (and (non-empty-string-p id-token)
                 (non-empty-string-p access-token)
                 (non-empty-string-p refresh-token)
                 (non-empty-string-p account-id))
      (device-authentication-fail
       :stage   ':credentials
       :message "The OAuth exchange omitted required credential fields."))
    (make-instance 'oauth-credentials
                   :access-token  access-token
                   :refresh-token refresh-token
                   :id-token      id-token
                   :account-id    account-id
                   :expires-at    (or (jwt-expiration access-token)
                                      (jwt-expiration id-token))
                   :source-path   source-path)))


;;;; -- cl-rfc8628 Host Wiring --

(setf cl-rfc8628:*user-agent-function* #'provider-user-agent
      cl-rfc8628:*device-authentication-error-class* 'device-authentication-error)
