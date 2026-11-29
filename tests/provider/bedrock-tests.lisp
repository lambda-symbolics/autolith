(in-package #:autolith)

;;;; -- Amazon Bedrock Provider Tests --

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
         (and (equal (response-header signed "X-Amz-Date") "20150830T123600Z")
              (equal (response-header signed "X-Amz-Security-Token") token)
              (equal (response-header signed "Authorization")
                     (format nil "AWS4-HMAC-SHA256 Credential=AKIDEXAMPLE/20150830/us-east-1/service/aws4_request, SignedHeaders=~A, Signature=~A"
                             names signature)))
         (format nil "the signature over ~A matches the published vector" names)))))
  nil)
