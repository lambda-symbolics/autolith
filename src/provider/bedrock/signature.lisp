(in-package #:autolith)

;;;; -- AWS Signature Version 4 --

(-> aws-signature--octets (t) (simple-array (unsigned-byte 8) (*)))
(defun aws-signature--octets (value)
  "Return the string or octet vector VALUE as a simple octet vector."
  (coerce (if (stringp value)
              (utf8-string-to-octets value)
              value)
          '(simple-array (unsigned-byte 8) (*))))

(-> aws-signature--digest (t) string)
(defun aws-signature--digest (value)
  "Return the lowercase hexadecimal SHA-256 digest of the string or octet vector VALUE."
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence ':sha256 (aws-signature--octets value))))

(-> aws-signature--mac (t string) (simple-array (unsigned-byte 8) (*)))
(defun aws-signature--mac (key text)
  "Return the HMAC-SHA-256 of TEXT under the string or octet vector KEY."
  (let ((mac (make-mac ':hmac (aws-signature--octets key) ':sha256)))
    (update-mac mac (aws-signature--octets text))
    (produce-mac mac)))

(-> aws-signature--timestamp (integer) string)
(defun aws-signature--timestamp (time)
  "Return the universal TIME as a basic ISO 8601 timestamp in UTC."
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time time 0)
    (format nil "~4,'0D~2,'0D~2,'0DT~2,'0D~2,'0D~2,'0DZ" year month day hour minute second)))

(-> aws-signature--canonical-headers (list) list)
(defun aws-signature--canonical-headers (headers)
  "Return the alist HEADERS with lowercase names and trimmed values, sorted by name."
  (sort (loop for (name . value) in headers
              collect (cons (string-downcase name) (string-trim " " value)))
        #'string< :key #'first))

(-> aws-signature-headers
    (&key (:access-key-id string) (:secret-access-key string)
          (:session-token (option string)) (:region string) (:service string)
          (:host string) (:path string) (:headers list) (:body vector) (:time integer))
    list)
(defun aws-signature-headers
    (&key access-key-id secret-access-key session-token region service host path headers body time)
  "Return the headers that sign one POST request with AWS Signature Version 4.

HOST and the canonical absolute PATH locate the request, which has no query
string. HEADERS is an alist of the request headers that are signed with the
host. BODY is the octet vector of the request body and TIME is the universal
time of the signature. The result is an alist of X-Amz-Date, of
X-Amz-Security-Token when SESSION-TOKEN is given, and of Authorization."
  (let* ((timestamp (aws-signature--timestamp time))
         (date      (subseq timestamp 0 8))
         (scope     (format nil "~A/~A/~A/aws4_request" date region service))
         (amazon    (list* (cons "X-Amz-Date" timestamp)
                           (when session-token
                             (list (cons "X-Amz-Security-Token" session-token)))))
         (canonical (aws-signature--canonical-headers
                     (append (list (cons "Host" host)) headers amazon)))
         (names     (format nil "~{~A~^;~}" (mapcar #'first canonical)))
         (request   (format nil "POST~%~A~%~%~{~A~%~}~%~A~%~A"
                            path
                            (loop for (name . value) in canonical
                                  collect (format nil "~A:~A" name value))
                            names
                            (aws-signature--digest body)))
         (text      (format nil "AWS4-HMAC-SHA256~%~A~%~A~%~A"
                            timestamp scope (aws-signature--digest request)))
         (key       (reduce #'aws-signature--mac
                            (list date region service "aws4_request")
                            :initial-value (concatenate 'string "AWS4" secret-access-key))))
    (append amazon
            (list (cons "Authorization"
                        (format nil "AWS4-HMAC-SHA256 Credential=~A/~A, SignedHeaders=~A, Signature=~A"
                                access-key-id scope names
                                (ironclad:byte-array-to-hex-string
                                 (aws-signature--mac key text))))))))
