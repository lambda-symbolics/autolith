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

(-> bedrock-test--fixture () string)
(defun bedrock-test--fixture ()
  "Return a complete Messages SSE response whose text is ok."
  (format nil "event: message_start~%data: {\"type\":\"message_start\",\"message\":{\"id\":\"bedrock-1\",\"type\":\"message\",\"role\":\"assistant\",\"content\":[],\"usage\":{\"input_tokens\":1,\"output_tokens\":0}}}~%~%event: content_block_start~%data: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}~%~%event: content_block_delta~%data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"ok\"}}~%~%event: content_block_stop~%data: {\"type\":\"content_block_stop\",\"index\":0}~%~%event: message_delta~%data: {\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"output_tokens\":1}}~%~%event: message_stop~%data: {\"type\":\"message_stop\"}~%~%"))

(-> bedrock-test--frame (list string) (simple-array (unsigned-byte 8) (*)))
(defun bedrock-test--frame (headers payload)
  "Return the event stream message of HEADERS and of the text PAYLOAD.
HEADERS is an alist of string names and values, or the octets of a header
block as a list of integers."
  (labels ((integer-octets (value count)
             "Return VALUE as COUNT big-endian octets."
             (loop for shift from (* 8 (1- count)) downto 0 by 8
                   collect (ldb (byte 8 shift) value)))

           (octets (list)
             "Return LIST as a simple octet vector."
             (coerce list '(simple-array (unsigned-byte 8) (*))))

           (checksum (list)
             "Return the CRC-32 of LIST as four octets."
             (coerce (ironclad:digest-sequence ':crc32 (octets list)) 'list))

           (text-octets (text)
             "Return the UTF-8 octets of TEXT."
             (coerce (utf8-string-to-octets text) 'list)))
    (let* ((header-octets  (if (integerp (first headers))
                               headers
                               (loop for (name . value) in headers
                                     append (append (list (length name))
                                                    (text-octets name)
                                                    (list 7)
                                                    (integer-octets (length value) 2)
                                                    (text-octets value)))))
           (payload-octets (text-octets payload))
           (prelude        (append (integer-octets (+ 16 (length header-octets)
                                                      (length payload-octets))
                                                   4)
                                   (integer-octets (length header-octets) 4)))
           (message        (append prelude (checksum prelude) header-octets payload-octets)))
      (octets (append message (checksum message))))))

(-> bedrock-test--chunks () (simple-array (unsigned-byte 8) (*)))
(defun bedrock-test--chunks ()
  "Return the response event stream whose chunks encode the events of the Messages fixture."
  (apply #'concatenate '(simple-array (unsigned-byte 8) (*))
         (loop for line in (uiop:split-string (bedrock-test--fixture) :separator '(#\Newline))
               when (uiop:string-prefix-p "data: " line)
                 collect (bedrock-test--frame
                          '((":event-type" . "chunk")
                            (":content-type" . "application/json")
                            (":message-type" . "event"))
                          (json-encode
                           (json-object "bytes" (usb8-array-to-base64-string
                                                 (utf8-string-to-octets (subseq line 6)))))))))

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
          (eq ':available
              (provider-credential-status
               (configuration-copy configuration :model "accounts/fireworks/models/kimi-k3")
               registration :refresh-p nil))
          "a selected model of another provider does not hide the Bedrock credentials")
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
      (dolist (name '("anthropic.claude-opus-4-8" "global.anthropic.claude-sonnet-4-6"))
        (let* ((configuration (configuration-copy configuration :model          name
                                                                :model-provider "bedrock"))
               (request       (provider-request-object (provider-create configuration)
                                                       conversation #())))
          (test-assert (and (equal (json-get request "model") name)
                            (not (nth-value 1 (gethash "thinking" request)))
                            (not (nth-value 1 (gethash "output_config" request))))
                       (format nil "the model identifier ~A is sent without thinking or an effort"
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
                 (and (equal (response-header posted-headers "Authorization")
                             "Bearer test-api-key")
                      (null (response-header posted-headers "X-Amz-Date")))
                 "an API key is sent as a bearer token in place of a signature")))))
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

(-> bedrock-test--event-stream-vectors () null)
(defun bedrock-test--event-stream-vectors ()
  "Decode the published messages of the AWS event stream encoding and reject the malformed ones."
  ;; The messages of https://github.com/boto/botocore, in
  ;; tests/unit/test_eventstream.py at 56fba55e9b185fdd21ecdcab60d582cc3df29f7c.
  ;; The oversized payload is the prelude of INVALID_PAYLOAD_LENGTH, and the
  ;; truncated message is EMPTY_MESSAGE without its last octet. The two
  ;; malformed header blocks have no published message and are encoded here.
  (labels ((octets (hex)
             "Return the octets that HEX names."
             (ironclad:hex-string-to-byte-array hex))

           (message (octets)
             "Read one message from OCTETS."
             (event-stream-read-message (flexi-streams:make-in-memory-input-stream octets)))

           (plain (value)
             "Return an octet vector VALUE as a list, and any other VALUE unchanged."
             (if (typep value '(vector (unsigned-byte 8)))
                 (coerce value 'list)
                 value)))
    (dolist (entry '(("an empty message"
                      "000000100000000005c248eb7d98c8ff"
                      nil "")
                     ("a negative short header"
                      "0000001900000009710e923e0573686f727403ffffb27cb6cc"
                      (("short" . -1)) "")
                     ("a payload without headers"
                      "0000001d00000000fd528c5a7b27666f6f273a27626172277dc3653936"
                      nil "{'foo':'bar'}")
                     ("a string header and a payload"
                      "0000003d0000002007fd83960c636f6e74656e742d747970650700106170706c69636174696f6e2f6a736f6e7b27666f6f273a27626172277d8d9c08b1"
                      (("content-type" . "application/json")) "{'foo':'bar'}")
                     ("a header of every type"
                      "000000620000005203b5cb9c0130000131010132020201330300030134040000000401350500000000000000050136060005627974657301370700047574663801380800000000000000080139093031323334353637383961626364656663353671"
                      (("0" . t) ("1" . nil) ("2" . 2) ("3" . 3) ("4" . 4) ("5" . 5)
                       ("6" . (98 121 116 101 115)) ("7" . "utf8") ("8" . 8)
                       ("9" . (48 49 50 51 52 53 54 55 56 57 97 98 99 100 101 102)))
                      "")))
      (destructuring-bind (label hex headers payload) entry
        (let ((message (message (octets hex))))
          (test-assert
           (and message
                (equal headers
                       (loop for (name . value) in (event-stream-message-headers message)
                             collect (cons name (plain value))))
                (equalp (utf8-string-to-octets payload) (event-stream-message-payload message)))
           (format nil "the published message with ~A decodes to its headers and payload" label)))))
    (dolist (entry `(("a corrupted total length"
                      ,(octets "0100001d00000000fd528c5a7b27666f6f273a27626172277dc3653936")
                      :checksum)
                     ("a corrupted payload"
                      ,(octets "0000001d00000000fd528c5a7b27666f6f273a27626172278dc3653936")
                      :checksum)
                     ("corrupted headers"
                      ,(octets "0000003d0000002007fd83960c636f6e74656e742b747970650700106170706c69636174696f6e2f6a736f6e7b27666f6f273a27626172277d8d9c08b1")
                      :checksum)
                     ("a corrupted headers length"
                      ,(octets "0000003dff00010207fd83960c636f6e74656e742d747970650700106170706c69636174696f6e2f6a736f6e7b27666f6f273a27626172277d8d9c08b1")
                      :checksum)
                     ("a duplicate header"
                      ,(octets "00000024000000144bb982d00474657374046173646604746573740461736466f3f47563")
                      :duplicate-header)
                     ("an oversized header block"
                      ,(octets "0000003dff0001021583f5c20c636f6e74656e742d747970650700106170706c69636174696f6e2f6a736f6e7b27666f6f273a27626172277d2f377f5d")
                      :headers-length)
                     ("an oversized payload"
                      ,(octets "0180002100000000dd3f33b1")
                      :payload-length)
                     ("a missing last octet"
                      ,(octets "000000100000000005c248eb7d98c8")
                      :truncated)
                     ("an unknown header type"
                      ,(bedrock-test--frame '(1 65 10) "")
                      :header)
                     ("a header value past its block"
                      ,(bedrock-test--frame '(1 65 7 0 9 66) "")
                      :header)))
      (destructuring-bind (label octets kind) entry
        (test-assert
         (eq kind (handler-case (progn (message octets) ':accepted)
                    (event-stream-error (condition) (event-stream-error-kind condition))
                    (error () ':unclassified)))
         (format nil "a message with ~A is rejected" label))))
    (test-assert
     (equalp (octets "0000003d0000002007fd83960c636f6e74656e742d747970650700106170706c69636174696f6e2f6a736f6e7b27666f6f273a27626172277d8d9c08b1")
             (bedrock-test--frame '(("content-type" . "application/json")) "{'foo':'bar'}"))
     "the message encoder of these tests reproduces a published message")
    (test-assert (null (handler-case (message (octets ""))
                         (event-stream-error () ':rejected)))
                 "the end of the stream between two messages is not an error"))
  nil)

(-> bedrock-test--event-stream-text () null)
(defun bedrock-test--event-stream-text ()
  "Read the text that a translator gives for each message of a binary event stream."
  (let* ((source (flexi-streams:make-in-memory-input-stream
                  (concatenate '(vector (unsigned-byte 8))
                               (bedrock-test--frame nil "first")
                               (bedrock-test--frame nil "")
                               (bedrock-test--frame nil "second"))))
         (stream (make-instance
                  'event-stream-text-stream
                  :source     source
                  :translator (lambda (message)
                                (let ((text (utf8-octets-to-string
                                             (event-stream-message-payload message))))
                                  (and (plusp (length text))
                                       (format nil "~A~%" text)))))))
    (test-assert
     (equal (list (read-line stream nil ':end) (peek-char nil stream nil ':end)
                  (read-line stream nil ':end) (read-line stream nil ':end))
            '("first" #\s "second" :end))
     "the text of each message is read in order, without the messages that give none")
    (close stream)
    (test-assert (not (open-stream-p source))
                 "closing the text stream closes its binary source"))
  nil)

(-> bedrock-test--call-with-response (vector function) list)
(defun bedrock-test--call-with-response (octets function)
  "Call FUNCTION while every HTTP POST returns OCTETS as a binary response stream.
Return the plist of the URL, the headers, the content and the stream options
of the last POST."
  (let ((posted nil))
    (test-call-with-function-replacements
     (list (list 'dexador:post
                 (lambda (url &key headers content want-stream force-binary keep-alive
                               connect-timeout read-timeout &allow-other-keys)
                   (setf posted (list :url     url
                                      :headers headers
                                      :content content
                                      :options (list want-stream force-binary keep-alive
                                                     connect-timeout read-timeout)))
                   (values (flexi-streams:make-in-memory-input-stream octets) 200 nil))))
     function)
    posted))

(-> bedrock-test--runtime-streaming () null)
(defun bedrock-test--runtime-streaming ()
  "Invoke a model of the bedrock-runtime endpoint and decode its event stream with each kind of credentials."
  (with-test-configuration (base)
    (let* ((path          (merge-pathnames "aws/credentials" (config :state-root base)))
           (model         "global.anthropic.claude-fable-5-2")
           (invoke-path   "/model/global.anthropic.claude-fable-5-2/invoke-with-response-stream")
           (configuration (configuration-copy base :model            model
                                                   :model-provider   "bedrock"
                                                   :bedrock-region   "us-west-2"
                                                   :reasoning-effort "high"))
           (provider      (provider-create configuration)))
      (dolist (bindings '((("AWS_BEARER_TOKEN_BEDROCK" "test-api-key"))
                          (("AWS_ACCESS_KEY_ID" "TESTENVID")
                           ("AWS_SECRET_ACCESS_KEY" "test-env-secret"))))
        (let* ((conversation (conversation-create configuration))
               (kind         (first (first bindings)))
               (posted
                 (progn
                   (conversation-append-user-message conversation "hi")
                   (bedrock-test--call-with-sources
                    path bindings
                    (lambda ()
                      (bedrock-test--call-with-response
                       (bedrock-test--chunks)
                       (lambda ()
                         (test-assert
                          (equal "ok" (handler-case
                                          (provider-result-assistant-text
                                           (provider-attempt-turn
                                            provider conversation
                                            :tool-namespaces #()
                                            :event-callback  (lambda (event) (declare (ignore event)))))
                                        (provider-error () nil)))
                          (format nil "the chunks of the event stream complete the turn with ~A" kind))))))))
               (headers      (getf posted :headers))
               (body         (json-decode (sb-ext:octets-to-string
                                           (or (getf posted :content) (utf8-string-to-octets "{}"))
                                           :external-format ':utf-8))))
          (test-assert
           (equal (getf posted :url)
                  (concatenate 'string "https://bedrock-runtime.us-west-2.amazonaws.com" invoke-path))
           (format nil "the inference profile is invoked on the regional runtime endpoint with ~A" kind))
          (test-assert
           (equal (getf posted :options) '(t t nil 30 300))
           (format nil "the response is read as a bounded binary stream with ~A" kind))
          (test-assert
           (and (not (nth-value 1 (gethash "model" body)))
                (not (nth-value 1 (gethash "stream" body)))
                (equal (json-get body "anthropic_version") "bedrock-2023-05-31"))
           (format nil "the body names the Bedrock version and leaves the model to the path with ~A" kind))
          (test-assert
           (let ((output (json-get body "output_config")))
             (and (json-object-p output)
                  (equal (json-get output "effort") "high")))
           (format nil "the inference profile of a current model keeps its effort with ~A" kind))
          (if (rest bindings)
              (test-assert
               (equal (response-header headers "Authorization")
                      (response-header
                       (aws-signature-headers
                        :access-key-id     "TESTENVID"
                        :secret-access-key "test-env-secret"
                        :session-token     nil
                        :region            "us-west-2"
                        :service           "bedrock"
                        :host              "bedrock-runtime.us-west-2.amazonaws.com"
                        :path              invoke-path
                        :headers           '(("Content-Type" . "application/json"))
                        :body              (getf posted :content)
                        :time              (bedrock-test--timestamp-time
                                            (response-header headers "X-Amz-Date")))
                       "Authorization"))
               "an access key signs the posted body for the bedrock service of the region")
              (test-assert
               (equal (response-header headers "Authorization") "Bearer test-api-key")
               "an API key is sent to the runtime endpoint as a bearer token"))))))
  nil)

(-> bedrock-test--runtime-failures () null)
(defun bedrock-test--runtime-failures ()
  "Classify the exceptions and the damage of a response event stream, and send betas in the body."
  (with-test-configuration (base)
    (let* ((path          (merge-pathnames "aws/credentials" (config :state-root base)))
           (configuration (configuration-copy base :model          "global.anthropic.claude-fable-5-2"
                                                   :model-provider "bedrock"
                                                   :bedrock-region "us-west-2"))
           (provider      (provider-create configuration))
           (chunks        (bedrock-test--chunks)))
      (flet ((exception (type message &optional (key "message"))
               "Return the stream of one exception message of TYPE, whose text is under KEY."
               (bedrock-test--frame
                `((":exception-type" . ,type)
                  (":content-type" . "application/json")
                  (":message-type" . "exception"))
                (json-encode (json-object key message))))

             (attempt (octets)
               "Return the class name, the code and the message of the failure of one turn that reads OCTETS."
               (let ((conversation (conversation-create configuration)))
                 (conversation-append-user-message conversation "hi")
                 (bedrock-test--call-with-sources
                  path '(("AWS_BEARER_TOKEN_BEDROCK" "test-api-key"))
                  (lambda ()
                    (let ((outcome nil))
                      (bedrock-test--call-with-response
                       octets
                       (lambda ()
                         (setf outcome
                               (handler-case
                                   (progn (provider-attempt-turn
                                           provider conversation
                                           :tool-namespaces #()
                                           :event-callback  (lambda (event) (declare (ignore event))))
                                          (list ':completed nil ""))
                                 (provider-error (condition)
                                   (list (cond
                                           ((typep condition 'response-stream-error)
                                            ':interrupted)
                                           ((typep condition 'provider-retryable-error)
                                            ':retryable)
                                           (t
                                            ':terminal))
                                         (provider-error-code condition)
                                         (cl-llm-provider-api:provider-api-error-message condition)))
                                 (error ()
                                   (list ':crashed nil ""))))))
                      outcome))))))
        (dolist (entry `(("a throttling exception"
                          ,(exception "throttlingException" "Too many requests")
                          :retryable "rate_limit_error" "throttlingException: Too many requests")
                         ("a service exception"
                          ,(exception "serviceUnavailableException" "Try again")
                          :retryable "service_unavailable_error" "serviceUnavailableException: Try again")
                         ("an internal exception"
                          ,(exception "internalServerException" "Try again")
                          :retryable "internal_server_error" "internalServerException: Try again")
                         ("a model stream exception"
                          ,(exception "modelStreamErrorException" "Try again")
                          :retryable "server_error" "modelStreamErrorException: Try again")
                         ("a validation exception"
                          ,(exception "validationException" "Malformed input")
                          :terminal "validationException" "validationException: Malformed input")
                         ("an exception with a capitalized message"
                          ,(exception "validationException" "Malformed input" "Message")
                          :terminal "validationException" "validationException: Malformed input")
                         ("a published error message"
                          ,(ironclad:hex-string-to-byte-array
                            "0000005200000042bf23637e0d3a6d6573736167652d747970650700056572726f720b3a6572726f722d636f6465070004636f64650e3a6572726f722d6d6573736167650700076d6573736167656b6cea3d")
                          :terminal "code" "code: message")
                         ("a stream that ends inside a message"
                          ,(subseq chunks 0 (- (length chunks) 5))
                          :interrupted nil "")
                         ("a stream with a damaged message"
                          ,(let ((damaged (copy-seq chunks)))
                             (setf (aref damaged (- (length damaged) 9))
                                   (logxor 1 (aref damaged (- (length damaged) 9))))
                             damaged)
                          :interrupted nil "")
                         ("a stream that ends between messages"
                          ,(bedrock-test--frame '((":event-type" . "metadata")
                                                  (":message-type" . "event"))
                                                "{}")
                          :interrupted nil "")))
          (destructuring-bind (label octets kind code text) entry
            (destructuring-bind (actual-kind actual-code actual-text) (attempt octets)
              (test-assert
               (and (eq kind actual-kind)
                    (equal code actual-code)
                    (search text actual-text))
               (format nil "~A ends the turn as ~(~A~)" label kind)))))
        (let* ((conversation (conversation-create configuration))
               (request      (json-object
                              "model" "global.anthropic.claude-fable-5-2"
                              "stream" t
                              "thinking" (json-object
                                          "type" "adaptive"
                                          "block_binding" (json-object
                                                           "prefix_mismatch_behavior" "drop_block"))))
               (credentials  (make-instance 'oauth-credentials
                                            :access-token  "test-api-key"
                                            :refresh-token nil
                                            :account-id    nil
                                            :expires-at    nil
                                            :source-path   path))
               (posts        (loop repeat 2
                                   collect (bedrock-test--call-with-response
                                            chunks
                                            (lambda ()
                                              (handler-case
                                                  (provider-open-response-stream
                                                   provider request
                                                   :credentials  credentials
                                                   :conversation conversation)
                                                (error () nil))))))
               (body         (json-decode (sb-ext:octets-to-string
                                           (or (getf (first posts) :content)
                                               (utf8-string-to-octets "{}"))
                                           :external-format ':utf-8))))
          (test-assert
           (and (equalp (json-get body "anthropic_beta") #("thinking-binding-controls-2026-08-01"))
                (null (response-header (getf (first posts) :headers) "anthropic-beta")))
           "a beta of the request is named in the body and not in a header")
          (test-assert
           (and (getf (second posts) :url)
                (equal (getf (first posts) :url) (getf (second posts) :url))
                (equalp (getf (first posts) :content) (getf (second posts) :content)))
           "a request that is posted again goes out unchanged")
          (let* ((rejected-p nil)
                 (posted     (bedrock-test--call-with-response
                              chunks
                              (lambda ()
                                (handler-case
                                    (provider-open-response-stream
                                     provider
                                     (json-object "model" "us.anthropic.claude-opus-4-5-20251101-v1:0"
                                                  "stream" t)
                                     :credentials  credentials
                                     :conversation conversation)
                                  (configuration-error ()
                                    (setf rejected-p t)))))))
            (test-assert
             (and rejected-p (null posted))
             "a model identifier that needs percent-encoding is rejected before it is posted"))))))
  nil)

(-> bedrock-test--endpoint-selection () null)
(defun bedrock-test--endpoint-selection ()
  "Select the client of the endpoint that serves each model and keep the session across a switch."
  (with-test-configuration (base)
    (flet ((configuration (model)
             "Return the Bedrock configuration of MODEL."
             (configuration-copy base :model          model
                                      :model-provider "bedrock"
                                      :bedrock-region "us-west-2")))
      (let* ((mantle   (provider-create (configuration "anthropic.claude-fable-5-1")))
             (runtime  (provider-with-configuration
                        mantle (configuration "global.anthropic.claude-fable-5-2")))
             (returned (provider-with-configuration
                        runtime (configuration "anthropic.claude-opus-5-5"))))
        (test-assert (and (typep mantle 'bedrock-mantle-provider)
                          (typep returned 'bedrock-mantle-provider))
                     "a bare model identifier selects the Messages endpoint")
        (test-assert (typep runtime 'bedrock-runtime-provider)
                     "an inference profile selects the runtime endpoint")
        (test-assert (and (equal (provider-session-id mantle) (provider-session-id runtime))
                          (equal (provider-session-id mantle) (provider-session-id returned))
                          (eq (provider-credential-manager mantle)
                              (provider-credential-manager returned)))
                     "a switch between the endpoints keeps the session and its credential manager"))
      (dolist (model (provider-registration-models (provider-registration-find "bedrock")))
        (let* ((name          (provider-model-name model))
               (configuration (configuration name))
               (posted
                 (bedrock-test--call-with-response
                  (bedrock-test--chunks)
                  (lambda ()
                    (handler-case
                        (provider-open-response-stream
                         (provider-create configuration)
                         (json-object "model" name "stream" t)
                         :credentials  (make-instance 'oauth-credentials
                                                      :access-token  "test-api-key"
                                                      :refresh-token nil
                                                      :account-id    nil
                                                      :expires-at    nil
                                                      :source-path   (config :state-root base))
                         :conversation (conversation-create configuration))
                      (error () nil))))))
          ;; The Messages endpoint takes the model in the body, the runtime endpoint in the path.
          (test-assert
           (search name (format nil "~A ~A"
                                (getf posted :url)
                                (sb-ext:octets-to-string
                                 (or (getf posted :content) (utf8-string-to-octets ""))
                                 :external-format ':utf-8)))
           (format nil "the registered model ~A is posted to one endpoint" name))))))
  nil)

(-> bedrock-test--prices () null)
(defun bedrock-test--prices ()
  "Price each model by its routing, its region, the prompt length and the cache lifetime."
  ;; The expected rates are cells of the two Anthropic tables at
  ;; https://aws.amazon.com/bedrock/pricing/ on 2026-11-30: global cross-Region
  ;; inference, and geographic and in-Region inference in US East (N. Virginia)
  ;; and in AWS GovCloud (US).
  (with-test-configuration (base)
    (flet ((price (model &key (region "us-east-1") tokens (ttl ':5m) (prices ""))
             "Return the price of MODEL in REGION for a prompt of TOKENS tokens."
             (let ((configuration (configuration-copy base :model            model
                                                           :model-provider   "bedrock"
                                                           :bedrock-region   region
                                                           :prompt-cache-ttl ttl
                                                           :model-prices     prices)))
               (provider-model-price (provider-create configuration) configuration
                                     :usage (and tokens (json-object "input_tokens" tokens))))))
      (dolist (entry '(("anthropic.claude-opus-5-5" ()
                        22/5 11/50 11/2 22)
                       ("anthropic.claude-opus-5-5" (:ttl :1h)
                        22/5 11/50 44/5 22)
                       ("anthropic.claude-opus-5-5" (:region "us-gov-west-1")
                        24/5 6/25 6 24)
                       ("global.anthropic.claude-fable-5-2" ()
                        8 1/5 10 40)
                       ("global.anthropic.claude-opus-4-6-v1" (:region "eu-central-1")
                        5 1/2 25/4 25)
                       ("anthropic.claude-haiku-5-5" (:tokens 100000)
                        11/100 11/1000 11/80 11/20)
                       ("anthropic.claude-haiku-5-5" (:tokens 100001)
                        11/20 11/200 11/16 11/4)))
        (destructuring-bind (model options input cache-read cache-write output) entry
          (let ((price (apply #'price model options)))
            (test-assert
             (and price
                  (= input (model-price-input price))
                  (= cache-read (cl-llm-provider-api:model-price-cache-read price))
                  (= cache-write (model-price-cache-write price))
                  (= output (cl-llm-provider-api:model-price-output price)))
             (format nil "~A with the options ~S takes its published price" model options)))))
      (test-assert (null (price "anthropic.claude-haiku-5-5"))
                   "the tiered price of Claude Haiku 5.5 needs a prompt length")
      (let ((configured (price "anthropic.claude-opus-5-5"
                               :prices "{\"anthropic.claude-opus-5-5\": {\"input\": 7, \"cache_read\": 1, \"output\": 9}}")))
        (test-assert (and configured (= 7 (model-price-input configured)))
                     "a configured price replaces the list price"))
      (let ((global    (price "global.anthropic.claude-fable-5-2"))
            (in-region (price "anthropic.claude-opus-5-5")))
        (test-assert (and global in-region
                          (search "global" (cl-llm-provider-api:model-price-source global))
                          (search "in-Region" (cl-llm-provider-api:model-price-source in-region)))
                     "the source of a price names the rate that applies"))
      (dolist (model (provider-registration-models (provider-registration-find "bedrock")))
        (let ((name (provider-model-name model)))
          (test-assert (price name :tokens 1)
                       (format nil "the registered model ~A has a list price" name))))))
  nil)

(-> bedrock-test--cost-limit () null)
(defun bedrock-test--cost-limit ()
  "Record the cost of a request and refuse the next request at the cost limit."
  (with-test-configuration (base)
    (let* ((path                   (merge-pathnames "aws/credentials" (config :state-root base)))
           (configuration          (configuration-copy base :model          "anthropic.claude-opus-5-5"
                                                            :model-provider "bedrock"
                                                            :bedrock-region "us-east-1"))
           (provider               (provider-create configuration))
           (conversation           (conversation-create configuration))
           (*provider-cost-ledger* (make-cost-ledger)))
      (conversation-append-user-message conversation "hi")
      (flet ((turn (provider)
               "Stream one turn of PROVIDER, whose response reports one input and one output token."
               (bedrock-test--call-with-sources
                path '(("AWS_BEARER_TOKEN_BEDROCK" "test-api-key"))
                (lambda ()
                  (test-call-with-function-replacements
                   (list (list 'provider-post-event-stream
                               (lambda (url body &key headers)
                                 (declare (ignore url body headers))
                                 (values (make-string-input-stream (bedrock-test--fixture)) 200 nil))))
                   (lambda ()
                     (provider-stream-turn provider conversation
                                           :tool-namespaces #()
                                           :event-callback  (lambda (event) (declare (ignore event))))))))))
        (turn provider)
        (test-assert
         (and (equal (getf (cost-ledger-summary *provider-cost-ledger*) :counts)
                     '(:reported 0 :estimated 1 :unpriced 0 :unknown 0))
              (= (cost-ledger-total *provider-cost-ledger*) (/ (+ 22/5 22) 1000000)))
         "a request is recorded at the in-Region price of one input and one output token")
        (let ((limited (provider-with-configuration
                        provider (configuration-copy configuration :cost-limit 1/100000))))
          (test-assert (handler-case (progn (turn limited) nil)
                         (cost-limit-reached () t))
                       "a request past the cost limit is refused")))))
  nil)
