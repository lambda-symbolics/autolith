(in-package #:autolith)

;;;; -- Amazon Bedrock Provider Tests --

(defparameter *bedrock-test-variables*
  '("AWS_BEARER_TOKEN_BEDROCK" "AWS_ACCESS_KEY_ID" "AWS_SECRET_ACCESS_KEY"
    "AWS_SESSION_TOKEN" "AWS_PROFILE" "AWS_REGION" "AWS_DEFAULT_REGION")
  "The AWS environment variables that every Amazon Bedrock test pins.")

(-> bedrock-test--call-with-sources (pathname list function) t)
(defun bedrock-test--call-with-sources (path bindings function)
  "Call FUNCTION with the environment BINDINGS and the shared credentials file at PATH.
Every other AWS variable of the provider is unset, so the credentials of the
host are never read."
  (test-call-with-environment
   (append (list (list "AWS_SHARED_CREDENTIALS_FILE" (uiop:native-namestring path)))
           (loop for name in *bedrock-test-variables*
                 unless (assoc name bindings :test #'string=)
                   collect (list name nil))
           bindings)
   function))

(-> bedrock-test--files-containing (pathname list) list)
(defun bedrock-test--files-containing (root strings)
  "Return the files below the directory ROOT whose text contains one of STRINGS."
  (let ((files nil))
    (uiop:collect-sub*directories
     root (constantly t) (constantly t)
     (lambda (directory)
       (dolist (file (uiop:directory-files directory))
         (let ((text (uiop:read-file-string file :external-format ':latin-1)))
           (when (some (lambda (string) (search string text)) strings)
             (push file files))))))
    files))

(-> bedrock-test--timestamp-time (string) integer)
(defun bedrock-test--timestamp-time (timestamp)
  "Return the universal time of the basic ISO 8601 TIMESTAMP."
  (flet ((field (start end)
           "Return the integer between START and END of the timestamp."
           (parse-integer timestamp :start start :end end)))
    (encode-universal-time (field 13 15) (field 11 13) (field 9 11)
                           (field 6 8) (field 4 6) (field 0 4) 0)))

(-> bedrock-test--signature-vectors () null)
(defun bedrock-test--signature-vectors ()
  "Sign the published POST requests of the AWS Signature Version 4 test suite."
  ;; The vectors post-vanilla, post-x-www-form-urlencoded and
  ;; post-sts-header-before of https://github.com/boto/botocore, in
  ;; tests/unit/auth/aws4_testsuite at 56fba55e9b185fdd21ecdcab60d582cc3df29f7c.
  (dolist (entry '((nil nil ""
                    "host;x-amz-date"
                    "5da7c1a2acd57cee7505fc6676e4e544621c30862966e37dddb68e92efbe5d6b")
                   (nil (("Content-Type" . "application/x-www-form-urlencoded")) "Param1=value1"
                    "content-type;host;x-amz-date"
                    "ff11897932ad3f4e8b18135d722051e5ac45fc38421b1da7b9d196a0fe09473a")
                   ("AQoDYXdzEPT//////////wEXAMPLEtc764bNrC9SAPBSM22wDOk4x4HIZ8j4FZTwdQWLWsKWHGBuFqwAeMicRXmxfpSPfIeoIYRqTflfKD8YUuwthAx7mSEI/qkPpKPi/kMcGdQrmGdeehM4IC1NtBmUpp2wUE8phUZampKsburEDy0KPkyQDYwT7WZ0wq5VSXDvp75YU9HFvlRd8Tx6q6fE8YQcHNVXAkiY9q6d+xo0rKwT38xVqr7ZD0u0iPPkUL64lIZbqBAz+scqKmlzm8FDrypNC9Yjc8fPOLn9FX9KSYvKTr4rvx3iSIlTJabIQwj2ICCR/oLxBA=="
                    nil ""
                    "host;x-amz-date;x-amz-security-token"
                    "85d96828115b5dc0cfc3bd16ad9e210dd772bbebba041836c64533a82be05ead")))
    (destructuring-bind (token headers body names signature) entry
      (let ((signed (aws-signature-headers
                     :access-key-id     "AKIDEXAMPLE"
                     :secret-access-key "wJalrXUtnFEMI/K7MDENG+bPxRfiCYEXAMPLEKEY"
                     :session-token     token
                     :region            "us-east-1"
                     :service           "service"
                     :host              "example.amazonaws.com"
                     :path              "/"
                     :headers           headers
                     :body              (utf8-string-to-octets body)
                     :time              (encode-universal-time 0 36 12 30 8 2015 0))))
        (test-assert
         (equal (response-header signed "Authorization")
                (format nil "AWS4-HMAC-SHA256 Credential=AKIDEXAMPLE/20150830/us-east-1/service/aws4_request, SignedHeaders=~A, Signature=~A"
                        names signature))
         (format nil "the signature over ~A matches the published vector" names))
        (test-assert
         (and (equal (response-header signed "X-Amz-Date") "20150830T123600Z")
              (equal (response-header signed "X-Amz-Security-Token") token))
         (format nil "the request over ~A carries the signed timestamp and session token" names)))))
  nil)

(-> bedrock-test--credential-sources () null)
(defun bedrock-test--credential-sources ()
  "Read each local credential source in its documented order and classify unusable sources."
  (with-test-configuration (base root)
    (let ((path          (merge-pathnames "aws/credentials" (config :state-root base)))
          (registration  (provider-registration-find "bedrock"))
          (configuration (configuration-copy base :bedrock-region "us-west-2"))
          (document      (format nil "# A comment~%[default]~%aws_access_key_id = TESTDEFAULTID~%aws_secret_access_key = test-default-secret~%~%[ work ]~%aws_access_key_id=TESTWORKID~%aws_secret_access_key=test-work-secret~%aws_session_token=test-work-session~%; Another comment~%[partial]~%aws_access_key_id = TESTPARTIALID~%")))
      (ensure-directories-exist path)
      (with-open-file (stream path :direction ':output :if-exists ':supersede)
        (write-string document stream))
      (dolist (entry '(((("AWS_BEARER_TOKEN_BEDROCK" "test-api-key")
                         ("AWS_ACCESS_KEY_ID" "TESTENVID")
                         ("AWS_SECRET_ACCESS_KEY" "test-env-secret"))
                        :available nil "test-api-key" nil)
                       ((("AWS_ACCESS_KEY_ID" "TESTENVID")
                         ("AWS_SECRET_ACCESS_KEY" "test-env-secret")
                         ("AWS_SESSION_TOKEN" "test-env-session")
                         ("AWS_PROFILE" "work"))
                        :available "TESTENVID" "test-env-secret" "test-env-session")
                       (()
                        :available "TESTDEFAULTID" "test-default-secret" nil)
                       ((("AWS_PROFILE" "work"))
                        :available "TESTWORKID" "test-work-secret" "test-work-session")
                       ((("AWS_PROFILE" "absent"))
                        :missing)
                       ((("AWS_PROFILE" "partial"))
                        :failed)
                       ((("AWS_ACCESS_KEY_ID" "TESTENVID"))
                        :failed)
                       ((("AWS_BEARER_TOKEN_BEDROCK" "test api key"))
                        :failed)))
        (destructuring-bind (bindings status &optional account secret session) entry
          (bedrock-test--call-with-sources
           path bindings
           (lambda ()
             (test-assert
              (eq status (provider-credential-status configuration registration :refresh-p nil))
              (format nil "the sources ~S are ~(~A~)" (mapcar #'first bindings) status))
             ;; A row whose sources are not available has no credentials to compare.
             (when (eq ':available
                       (provider-credential-status configuration registration :refresh-p nil))
               (with-credentials (credentials (make-instance 'bedrock-credential-manager))
                 (test-assert
                  (and (secret-use-active-p)
                       (equal account (oauth-credentials-account-id credentials))
                       (equal secret (oauth-credentials-access-token credentials))
                       (equal session
                              (and (typep credentials 'bedrock-signing-credentials)
                                   (bedrock-signing-credentials-session-token credentials))))
                  (format nil "the sources ~S supply the first credentials in the documented order"
                          (mapcar #'first bindings)))))))))
      (bedrock-test--call-with-sources
       path nil
       (lambda ()
         (test-assert
          (eq ':unconfigured
              (provider-credential-status (configuration-copy base :bedrock-region "")
                                          registration :refresh-p nil))
          "a missing region is reported before any credentials are read")
         (delete-file path)
         (test-assert
          (eq ':missing (provider-credential-status configuration registration :refresh-p nil))
          "an absent credentials file leaves the credentials missing")))
      (test-assert
       (null (bedrock-test--files-containing
              root '("test-api-key" "test-env-secret" "test-env-session"
                     "test-default-secret" "test-work-secret" "test-work-session")))
       "no file of Autolith holds a credential that was read")))
  nil)

(-> bedrock-test--fixture () string)
(defun bedrock-test--fixture ()
  "Return a complete Messages SSE response whose text is ok."
  (format nil "event: message_start~%data: {\"type\":\"message_start\",\"message\":{\"id\":\"bedrock-1\",\"type\":\"message\",\"role\":\"assistant\",\"content\":[],\"usage\":{\"input_tokens\":1,\"output_tokens\":0}}}~%~%event: content_block_start~%data: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}~%~%event: content_block_delta~%data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"ok\"}}~%~%event: content_block_stop~%data: {\"type\":\"content_block_stop\",\"index\":0}~%~%event: message_delta~%data: {\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"output_tokens\":1}}~%~%event: message_stop~%data: {\"type\":\"message_stop\"}~%~%"))

(-> bedrock-test--selection-and-streaming () null)
(defun bedrock-test--selection-and-streaming ()
  "Select the provider, project a request and stream a turn with each kind of credentials."
  (with-test-configuration (base root)
    (let* ((path          (merge-pathnames "aws/credentials" (config :state-root base)))
           (model         "anthropic.claude-opus-5-5")
           (configuration (configuration-copy base :model            model
                                                   :model-provider   "bedrock"
                                                   :bedrock-region   "us-west-2"
                                                   :reasoning-effort "high"))
           (provider      (provider-create configuration))
           (conversation  (conversation-create configuration)))
      (conversation-append-user-message conversation "hi")
      (dolist (name '("anthropic.claude-opus-5-5" "anthropic.claude-fable-5-1"
                      "anthropic.claude-fable-5"))
        (let* ((configuration (configuration-copy configuration :model          name
                                                                :model-provider "bedrock"))
               (request       (provider-request-object (provider-create configuration)
                                                       conversation #()))
               (output        (json-get request "output_config")))
          (test-assert (and (equal (json-get request "model") name)
                            (json-object-p output)
                            (equal (json-get output "effort") "high"))
                       (format nil "the model identifier ~A is sent unchanged and keeps its effort"
                               name))))
      (dolist (region '("" "us-west-2.example.com/"))
        (test-assert
         (handler-case
             (progn (provider-create (configuration-copy configuration :bedrock-region region))
                    nil)
           (configuration-error () t))
         (format nil "the region ~S is rejected before any credentials are read" region)))
      (dolist (entry '(((("AWS_BEARER_TOKEN_BEDROCK" "test-api-key"))
                        ("test-api-key"))
                       ((("AWS_ACCESS_KEY_ID" "TESTENVID")
                         ("AWS_SECRET_ACCESS_KEY" "test-env-secret")
                         ("AWS_SESSION_TOKEN" "test-env-session"))
                        ("TESTENVID" "test-env-secret" "test-env-session"))))
        (destructuring-bind (bindings secrets) entry
          (let ((posted-headers nil)
                (posted-body    nil))
            (bedrock-test--call-with-sources
             path bindings
             (lambda ()
               (test-call-with-function-replacements
                (list (list 'provider-post-event-stream
                            (lambda (url body &key headers)
                              (test-assert
                               (and (secret-use-active-p)
                                    (subsetp secrets *provider-active-credential-values*
                                             :test #'string=))
                               (format nil "the ~D credential values are redacted inside the secret scope"
                                       (length secrets)))
                              (test-assert
                               (and (equal url "https://bedrock-mantle.us-west-2.api.aws/anthropic/v1/messages")
                                    (equal (json-get (json-decode (sb-ext:octets-to-string
                                                                   body :external-format ':utf-8))
                                                     "model")
                                           model))
                               "the request names its model at the regional Messages endpoint")
                              (setf posted-headers headers
                                    posted-body    body)
                              (values (make-string-input-stream (bedrock-test--fixture)) 200 nil))))
                (lambda ()
                  (let ((result (provider-attempt-turn
                                 provider conversation
                                 :tool-namespaces #()
                                 :event-callback  (lambda (event) (declare (ignore event))))))
                    (test-assert (equal (provider-result-assistant-text result) "ok")
                                 "the Messages stream completes through the product request path"))))))
            (test-assert
             (equal (response-header posted-headers "anthropic-version") *anthropic-api-version*)
             (format nil "the request with ~D credential values carries the Messages version"
                     (length secrets)))
            (if (rest secrets)
                (let ((time (bedrock-test--timestamp-time
                             (response-header posted-headers "X-Amz-Date"))))
                  (test-assert
                   (and (null (response-header posted-headers "x-api-key"))
                        (notany (lambda (header) (search "test-env-secret" (rest header)))
                                posted-headers))
                   "an access key never sends its secret")
                  (test-assert
                   (equal (response-header posted-headers "X-Amz-Security-Token")
                          "test-env-session")
                   "a temporary access key sends its session token")
                  (test-assert
                   (<= (abs (- (get-universal-time) time)) 60)
                   "the signature is dated with the current time")
                  (test-assert
                   (equal (response-header posted-headers "Authorization")
                          (response-header
                           (aws-signature-headers
                            :access-key-id     "TESTENVID"
                            :secret-access-key "test-env-secret"
                            :session-token     "test-env-session"
                            :region            "us-west-2"
                            :service           "bedrock-mantle"
                            :host              "bedrock-mantle.us-west-2.api.aws"
                            :path              "/anthropic/v1/messages"
                            :headers           '(("Content-Type" . "application/json"))
                            :body              posted-body
                            :time              time)
                           "Authorization"))
                   "an access key signs the posted body for the bedrock-mantle service of the region"))
                (test-assert
                 (and (equal (response-header posted-headers "x-api-key") "test-api-key")
                      (null (response-header posted-headers "Authorization")))
                 "an API key replaces the signature")))))
      (test-assert
       (null (bedrock-test--files-containing
              root '("test-api-key" "test-env-secret" "test-env-session")))
       "no file of Autolith holds a credential that a request used")))
  nil)

(-> bedrock-test--default-region () null)
(defun bedrock-test--default-region ()
  "Take the region from AWS_DEFAULT_REGION when no other source supplies one."
  (dolist (entry '(("eu-west-1" "eu-west-1")
                   (nil "")))
    (destructuring-bind (default expected) entry
      (with-test-environment (("AWS_DEFAULT_REGION" default))
        (with-test-configuration (configuration)
          (test-assert (equal (config :bedrock-region configuration) expected)
                       (format nil "AWS_DEFAULT_REGION ~S selects the region ~S"
                               default expected))))))
  nil)
