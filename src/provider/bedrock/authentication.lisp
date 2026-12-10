(in-package #:autolith)

;;;; -- Amazon Bedrock Credentials --

(defclass bedrock-signing-credentials (oauth-credentials)
  ((session-token
    :initarg       :session-token
    :initform      nil
    :reader        bedrock-signing-credentials-session-token
    :type          (option string)
    :documentation "The session token of a temporary AWS access key, if any."))
  (:documentation
   "An AWS access key that signs each Amazon Bedrock request.
The account identifier is the access key ID and the access token is the secret
access key."))

(defclass bedrock-credential-manager (credential-manager)
  ()
  (:documentation
   "A read-only manager of the local AWS credentials, which are loaded again for every request."))

(defmethod credential-manager-provider-label ((manager bedrock-credential-manager))
  "Return the name of the Amazon Bedrock credential service."
  (declare (ignore manager))
  "Amazon Bedrock")

(defmethod credential-manager-login-hint ((manager bedrock-credential-manager))
  "Return the instruction that follows a rejection of the local AWS credentials."
  (declare (ignore manager))
  "check AWS_BEARER_TOKEN_BEDROCK or the AWS access key")

(defmethod credential-manager-refreshable-p ((manager bedrock-credential-manager))
  "Return NIL, because the credentials are read again for every request."
  (declare (ignore manager))
  nil)

(defmethod credential-manager-load ((manager bedrock-credential-manager))
  "Return the local credentials, which are neither retained nor saved."
  (declare (ignore manager))
  (bedrock-credentials-load))

(defmethod call-with-credentials
    ((manager bedrock-credential-manager) function &key force-refresh)
  "Call FUNCTION with credentials that are loaded again from the local sources."
  (declare (ignore force-refresh))
  (call-with-secret-use
   (lambda ()
     (funcall function (credential-manager-load manager)))))

(-> bedrock-credentials-load () oauth-credentials)
(defun bedrock-credentials-load ()
  "Return the first Amazon Bedrock credentials found in the local AWS sources.

The API key in AWS_BEARER_TOKEN_BEDROCK precedes the access key in
AWS_ACCESS_KEY_ID and AWS_SECRET_ACCESS_KEY. That access key precedes the
profile that AWS_PROFILE names in the shared credentials file. Signal
CREDENTIALS-UNAVAILABLE when no source holds credentials, and
AUTHENTICATION-ERROR when a source holds unusable ones."
  (let ((path    (bedrock--credentials-path))
        (profile (or (configuration-environment-value "AWS_PROFILE") "default")))
    (or (bedrock--api-key-credentials)
        (bedrock--signing-credentials
         :access-key-id     (configuration-environment-value "AWS_ACCESS_KEY_ID")
         :secret-access-key (configuration-environment-value "AWS_SECRET_ACCESS_KEY")
         :session-token     (configuration-environment-value "AWS_SESSION_TOKEN")
         :source-path       (environment-api-key-credential-source--pathname "bedrock")
         :origin            "The environment")
        (when (probe-file path)
          (let ((entries (bedrock--profile-entries path profile)))
            (flet ((entry (key)
                     "Return the value of KEY in the selected profile."
                     (rest (assoc key entries :test #'string=))))
              (bedrock--signing-credentials
               :access-key-id     (entry "aws_access_key_id")
               :secret-access-key (entry "aws_secret_access_key")
               :session-token     (entry "aws_session_token")
               :source-path       path
               :origin            (format nil "The profile ~A in ~A"
                                          profile (uiop:native-namestring path))))))
        (error 'credentials-unavailable
               :message        (format nil "No Amazon Bedrock credentials were found. Set AWS_BEARER_TOKEN_BEDROCK, set AWS_ACCESS_KEY_ID and AWS_SECRET_ACCESS_KEY, or add the profile ~A to ~A."
                                       profile (uiop:native-namestring path))
               :searched-paths (list path)))))

(-> bedrock--credentials-path () pathname)
(defun bedrock--credentials-path ()
  "Return the shared AWS credentials file, which AWS_SHARED_CREDENTIALS_FILE may relocate."
  (if-let ((path (configuration-environment-value "AWS_SHARED_CREDENTIALS_FILE")))
    (uiop:parse-native-namestring path)
    (merge-pathnames ".aws/credentials" (user-homedir-pathname))))

(-> bedrock--header-value-p (t) boolean)
(defun bedrock--header-value-p (value)
  "Return T when VALUE is a nonempty string of visible ASCII characters."
  (and (non-empty-string-p value)
       (every (lambda (character) (<= 33 (char-code character) 126)) value)
       t))

(-> bedrock--api-key-credentials () (option oauth-credentials))
(defun bedrock--api-key-credentials ()
  "Return the credentials of the API key in AWS_BEARER_TOKEN_BEDROCK, or NIL when it is unset."
  (when-let ((key (configuration-environment-value "AWS_BEARER_TOKEN_BEDROCK")))
    (unless (bedrock--header-value-p key)
      (error 'authentication-error
             :message "AWS_BEARER_TOKEN_BEDROCK holds a malformed Amazon Bedrock API key."))
    (make-instance 'oauth-credentials
                   :access-token  key
                   :refresh-token nil
                   :account-id    nil
                   :expires-at    nil
                   :source-path   (environment-api-key-credential-source--pathname "bedrock"))))

(-> bedrock--signing-credentials
    (&key (:access-key-id (option string)) (:secret-access-key (option string))
          (:session-token (option string)) (:source-path pathname) (:origin string))
    (option bedrock-signing-credentials))
(defun bedrock--signing-credentials
    (&key access-key-id secret-access-key session-token source-path origin)
  "Return the signing credentials of the access key read from ORIGIN, or NIL when ORIGIN holds none.
Signal AUTHENTICATION-ERROR when the access key is incomplete or malformed."
  (when (or access-key-id secret-access-key)
    (let ((session-token (and (non-empty-string-p session-token) session-token)))
      (unless (and (bedrock--header-value-p access-key-id)
                   (non-empty-string-p secret-access-key)
                   (or (null session-token) (bedrock--header-value-p session-token)))
        (error 'authentication-error
               :message (format nil "~A holds an incomplete or malformed AWS access key." origin)))
      (make-instance 'bedrock-signing-credentials
                     :access-token  secret-access-key
                     :refresh-token nil
                     :account-id    access-key-id
                     :expires-at    nil
                     :session-token session-token
                     :source-path   source-path))))

(-> bedrock--profile-entries (pathname string) list)
(defun bedrock--profile-entries (path profile)
  "Return the alist of the lowercase keys and the values in the section PROFILE of the INI file at PATH.
Signal AUTHENTICATION-ERROR when the file cannot be read."
  (let ((section nil)
        (entries nil))
    (dolist (line (handler-case (uiop:read-file-lines path)
                    ((or file-error stream-error) ()
                      (error 'authentication-error
                             :message (format nil "The AWS credentials file ~A could not be read."
                                              (uiop:native-namestring path))))))
      (let* ((text      (string-trim *line-whitespace* line))
             (separator (position #\= text)))
        (cond
          ((or (zerop (length text)) (find (char text 0) "#;"))
           nil)
          ((char= (char text 0) #\[)
           (setf section (string-trim *line-whitespace* (string-trim "[]" text))))
          ((and separator (equal section profile))
           (push (cons (string-downcase (string-trim *line-whitespace* (subseq text 0 separator)))
                       (string-trim *line-whitespace* (subseq text (1+ separator))))
                 entries)))))
    (nreverse entries)))
