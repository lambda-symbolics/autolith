(in-package #:autolith)

;;;; -- Persistent API-Key Credential Sources --

(defparameter *api-key-store-version* 1
  "The portable version of Autolith's OpenAI-compatible API-key store.")

(defclass api-key-credential-source (autolith-credential-source)
  ((provider-name
    :initarg       :provider-name
    :reader        api-key-credential-source-provider-name
    :type          non-empty-string
    :documentation "The provider name associated with this key source."))
  (:documentation
   "A private persistent credential source for one API-key provider."))

(-> api-key--canonical-provider-name (string) string)
(defun api-key--canonical-provider-name (provider-name)
  "Return the case-insensitive store key for PROVIDER-NAME."
  (string-downcase provider-name))

(-> api-key--invalid-store (pathname) null)
(defun api-key--invalid-store (pathname)
  "Signal that PATHNAME is not a valid private API-key store."
  (error 'authentication-error
         :message (format nil "Invalid Autolith API-key store at ~A." pathname)))

(-> api-key--entry-provider-name (list) (option string))
(defun api-key--entry-provider-name (entry)
  "Return the provider name from one validated or unvalidated ENTRY."
  (and (listp entry)
       (getf (rest entry) :provider-name)))

(-> api-key--entry-key (list) (option string))
(defun api-key--entry-key (entry)
  "Return the secret key from one validated or unvalidated ENTRY."
  (and (listp entry)
       (getf (rest entry) :api-key)))

(-> api-key--valid-store-p (t) boolean)
(defun api-key--valid-store-p (record)
  "Check the credential record and provider-name uniqueness before exposing entries."
  (and (sexp-store:record-check record
                               :tag                  ':api-keys
                               :versions             (list *api-key-store-version*)
                               :allow-duplicate-keys t)
       (let ((entries (getf (rest record) :providers))
             (seen    (make-hash-table :test #'equal)))
         (and (handler-case (integerp (list-length entries))
                (type-error () nil))
              (loop for entry in entries
                    always (and (sexp-store:record-check entry
                                                         :tag                  ':provider
                                                         :allow-duplicate-keys t)
                                (non-empty-string-p (api-key--entry-provider-name entry))
                                (non-empty-string-p (api-key--entry-key entry))
                                (let ((name (api-key--canonical-provider-name
                                             (api-key--entry-provider-name entry))))
                                  (unless (gethash name seen)
                                    (setf (gethash name seen) t)))))))))

(-> api-key--store (pathname) sexp-store:snapshot-store)
(defun api-key--store (pathname)
  "Build an uncached snapshot store using the stable API-key lock pathname."
  (make-instance 'sexp-store:snapshot-store
                 :pathname       pathname
                 :lock-pathname  (merge-pathnames "api-keys.lock"
                                                  (uiop:pathname-directory-pathname pathname))
                 :initial-state  (constantly nil)
                 :validator      #'api-key--valid-store-p
                 :duplicate-keys ':first
                 :decoder        (lambda (record) (getf (rest record) :providers))
                 :encoder        (lambda (entries)
                                   (sexp-store:make-record ':api-keys *api-key-store-version*
                                                           :providers entries))))

(-> api-key--entry-for (string list) (option list))
(defun api-key--entry-for (provider-name entries)
  "Find the API-key entry for PROVIDER-NAME in ENTRIES."
  (find (api-key--canonical-provider-name provider-name)
        entries
        :key  (lambda (entry)
                (api-key--canonical-provider-name
                 (api-key--entry-provider-name entry)))
        :test #'string=))

(defmethod credential-source-label ((source api-key-credential-source))
  "Name the API-key provider in credential failures."
  (api-key-credential-source-provider-name source))

(defmethod credential-source-load ((source api-key-credential-source))
  "Load SOURCE's API key into request scope, without retaining it in the image."
  (let* ((pathname     (credential-source-pathname source))
         (entries      (handler-case (sexp-store:store-read (api-key--store pathname))
                         (sexp-store:store-error ()
                           (api-key--invalid-store pathname))))
         (entry        (api-key--entry-for (api-key-credential-source-provider-name source) entries))
         (access-token (and entry (api-key--entry-key entry))))
    (when (non-empty-string-p access-token)
      (make-instance
       'oauth-credentials
       :access-token  access-token
       :refresh-token nil
       :id-token      nil
       :account-id    (format nil "api-key/~A"
                              (api-key--canonical-provider-name
                               (api-key-credential-source-provider-name source)))
       :expires-at    nil
       :source-path   pathname))))

(defmethod credential-source-save ((source api-key-credential-source)
                                   (credentials oauth-credentials))
  "Atomically save CREDENTIALS' API key in SOURCE's private store."
  (call-with-secret-use
   (lambda ()
     (let ((api-key (oauth-credentials-access-token credentials)))
       (unless (non-empty-string-p api-key)
         (error 'authentication-error
                :message (format nil "The ~A API key is empty."
                                 (credential-source-label source))))
       (let* ((pathname (credential-source-pathname source))
              (provider-name
                (api-key--canonical-provider-name
                 (api-key-credential-source-provider-name source))))
          (handler-case
              (sexp-store:store-transact
               (api-key--store pathname)
               (lambda (entries)
                 (let ((previous (api-key--entry-for provider-name entries))
                       (current  (list :provider :provider-name provider-name :api-key api-key)))
                   (values (append (remove previous entries :test #'eq) (list current))
                           nil t))))
            (sexp-store:store-error ()
              (api-key--invalid-store pathname))))
       credentials))))


;;;; -- Interactive API-Key Input --
(defparameter *api-key-input-echo-disabled-p* nil
  "Whether the dynamically bound API-key input transport already suppresses echo.")

(defparameter *api-key-input-file-descriptor* nil
  "The known descriptor for dynamically bound standard API-key input.")

(defparameter *api-key-output-styled-p* nil
  "Whether API-key prompts use trusted semantic terminal styling.")

(-> api-key--input-file-descriptor (stream (option integer)) (option integer))
(defun api-key--input-file-descriptor (input configured)
  "Return INPUT's configured or direct file descriptor."
  (or configured
      (handler-case (sb-sys:fd-stream-fd input)
        (type-error ()
          nil))))

(-> api-key--read-concealed (stream stream (option integer)) (option string))
(defun api-key--read-concealed (input output configured-descriptor)
  "Read one API-key line from INPUT through clinedi with terminal echo off.

The read fails closed: without a known descriptor, input is read only when the
bound transport already suppresses echo, and a terminal that cannot be
concealed signals AUTHENTICATION-ERROR before anything is read."
  (let ((descriptor (api-key--input-file-descriptor input configured-descriptor)))
    (when (and (null descriptor) (not *api-key-input-echo-disabled-p*))
      (error 'authentication-error
             :message
             "Could not identify the input descriptor for API-key entry; no key was read."))
    (handler-case
        (clinedi:terminal-read-concealed-line
         (stream-terminal-create :input-stream          input
                                 :output-stream         output
                                 :input-file-descriptor (or descriptor -1)))
      (clinedi:terminal-error (condition)
        (if (eq (clinedi:terminal-error-operation condition) ':conceal)
            (error 'authentication-error
                   :message
                   "Could not disable terminal echo for API-key entry; no key was read.")
            (error condition))))))

(-> api-key--prompt-spans (string &key (:note (option string))) list)
(defun api-key--prompt-spans (provider-name &key note)
  "Return the native API-key prompt as sanitized semantic spans."
  (let ((label   (sanitize-text provider-name :single-line-p t))
        (newline (string #\Newline)))
    (append
     (list (terminal-span ':brand (format nil "╭─ ~A authentication" label))
           (terminal-span ':plain newline)
           (terminal-span ':brand "│ ")
           (terminal-span ':dim (format nil "Paste the ~A API key below, then press Enter." label))
           (terminal-span ':plain newline)
           (terminal-span ':brand "│ ")
           (terminal-span ':dim "Input is hidden. Nothing will appear while you type or paste.")
           (terminal-span ':plain newline))
     (if (non-empty-string-p note)
         (list (terminal-span ':brand "│ ")
               (terminal-span ':hint (sanitize-text note :single-line-p t))
               (terminal-span ':plain newline)))
     (list (terminal-span ':brand "╰─ ")
           (terminal-span ':user "API key › ")))))

(-> api-key--write-prompt-span (stream terminal-style string) null)
(defun api-key--write-prompt-span (stream style text)
  "Write sanitized API-key prompt TEXT to STREAM in STYLE when enabled."
  (let ((sequence (and *api-key-output-styled-p*
                       (terminal-style-sequence style))))
    (when sequence
      (write-string sequence stream))
    (write-string (sanitize-text text :single-line-p t) stream)
    (when sequence
      (write-string (terminal-style-reset-sequence) stream)))
  nil)

(-> api-key-read-hidden
    (string &key
            (:input stream)
            (:input-file-descriptor (option integer))
            (:stream stream)
            (:note (option string)))
    (option string))
(defun api-key-read-hidden
    (provider-name
     &key
       (input *standard-input*)
       (input-file-descriptor
         (and (eq input *standard-input*)
              *api-key-input-file-descriptor*))
       (stream *standard-output*)
       note)
  "Prompt for PROVIDER-NAME's API key and read it without terminal echo."
  (when *provider-authentication-read-key-function*
    (return-from api-key-read-hidden
      (funcall *provider-authentication-read-key-function* provider-name note)))
  (fresh-line stream)
  (dolist (span (api-key--prompt-spans provider-name :note note))
    (if (eq (terminal-span-style span) ':plain)
        (write-string (terminal-span-text span) stream)
        (api-key--write-prompt-span stream (terminal-span-style span) (terminal-span-text span))))
  (finish-output stream)
  (unwind-protect
       (api-key--read-concealed input stream input-file-descriptor)
    (terpri stream)
    (finish-output stream)))


;;;; -- API-Key Credential Manager --

(defclass api-key-credential-manager (credential-manager)
  ()
  (:documentation "A credential manager for one persistent API-key source."))

(defmethod credential-manager-provider-label ((manager api-key-credential-manager))
  "Name the API-key provider in credential failures."
  (credential-source-label (credential-manager-primary-source manager)))

(defmethod credential-manager-credential-description
    ((manager api-key-credential-manager))
  "Return the API-key credential label."
  (declare (ignore manager))
  "API key")

(defmethod credential-manager-login-hint ((manager api-key-credential-manager))
  "Describe the command that stores this provider's API key."
  (format nil "run autolith auth ~A to enter it"
          (credential-manager-provider-label manager)))

(defmethod credential-manager-refreshable-p ((manager api-key-credential-manager))
  "Static provider API keys cannot refresh."
  (declare (ignore manager))
  nil)

(-> api-key-credential-manager-create
    (&key
     (:provider-name non-empty-string)
     (:pathname pathname)
     (:environment-variable (option string)))
    api-key-credential-manager)
(defun api-key-credential-manager-create
    (&key provider-name pathname environment-variable)
  "Create a manager for PROVIDER-NAME's API key stored in PATHNAME.

When ENVIRONMENT-VARIABLE is nonempty, its current value takes precedence over
the stored key and the store remains the fallback."
  (let* ((source
           (make-instance
            'api-key-credential-source
            :pathname      pathname
            :provider-name provider-name))
         (environment-source-p (non-empty-string-p environment-variable))
         (bootstrap-source
           (if environment-source-p
               (make-instance
                'environment-api-key-credential-source
                :environment-variable environment-variable
                :account-id
                (format nil "api-key/~A"
                        (api-key--canonical-provider-name provider-name)))
               source)))
    (make-instance (if environment-source-p
                       'static-api-key-credential-manager
                       'api-key-credential-manager)
                   :primary-source   source
                   :bootstrap-source bootstrap-source)))

(-> api-key-credential-manager-save-key
    (api-key-credential-manager non-empty-string)
    oauth-credentials)
(defun api-key-credential-manager-save-key (manager api-key)
  "Save API-KEY for MANAGER and return request-scoped credentials."
  (call-with-secret-use
   (lambda ()
     (let* ((source (credential-manager-primary-source manager))
            (credentials
              (make-instance
               'oauth-credentials
               :access-token  api-key
               :refresh-token nil
               :id-token      nil
               :account-id
               (format nil "api-key/~A"
                       (api-key--canonical-provider-name
                        (api-key-credential-source-provider-name source)))
               :expires-at    nil
               :source-path   (credential-source-pathname source))))
       (credential-source-save source credentials)))))

(-> api-key-credential-available-p (api-key-credential-manager) boolean)
(defun api-key-credential-available-p (manager)
  "Return true when MANAGER has a stored API key.

The probe uses the same request-scope secret accounting as a provider request and
never retains the resulting credential after this call."
  (handler-case
      (progn
        (call-with-credentials
         manager
         (lambda (credentials)
           (declare (ignore credentials))
           t))
        t)
    (credentials-unavailable () nil)))


;;;; -- Environment API-Key Credential Sources --

(defclass environment-api-key-credential-source
    (cl-rfc8628:environment-credential-source)
  ()
  (:documentation
   "A read-only adapter loading one static provider API key from the environment."))

(-> environment-api-key-credential-source--pathname (string) pathname)
(defun environment-api-key-credential-source--pathname (account-id)
  "Return the conventional reporting path for ACCOUNT-ID's environment source."
  (merge-pathnames
   (format nil "~A-auth.sexp"
           (if (uiop:string-prefix-p "api-key/" account-id)
               (subseq account-id (length "api-key/"))
               account-id))
   (merge-pathnames
    (platform-application-directory)
    (environment-directory
     "XDG_STATE_HOME"
     (merge-pathnames ".local/state/" (user-homedir-pathname))))))

(defmethod credential-source-pathname
    ((source environment-api-key-credential-source))
  "Report a conventional key path because the environment has no pathname."
  (environment-api-key-credential-source--pathname
   (cl-rfc8628:environment-credential-source-account-id source)))


;;;; -- Static API-Key Credential Manager --

(defclass static-api-key-credential-manager
    (api-key-credential-manager cl-rfc8628:static-credential-manager)
  ()
  (:documentation
   "A static API-key manager that prefers the current environment key."))

(defmethod credential-manager-accept-account :around
    ((manager static-api-key-credential-manager) (credentials oauth-credentials)
     &key allow-change)
  "Normalize old synthetic API-key identifiers before pinning the account."
  (let* ((bootstrap (credential-manager-bootstrap-source manager))
         (canonical (cl-rfc8628:environment-credential-source-account-id bootstrap))
         (account   (oauth-credentials-account-id credentials)))
    (if (and (uiop:string-prefix-p "api-key/" canonical)
             (string= account (subseq canonical (length "api-key/"))))
        (call-next-method
         manager
         (make-instance 'oauth-credentials
                        :access-token  (oauth-credentials-access-token credentials)
                        :refresh-token (oauth-credentials-refresh-token credentials)
                        :id-token      (oauth-credentials-id-token credentials)
                        :account-id    canonical
                        :expires-at    (oauth-credentials-expires-at credentials)
                        :source-path   (oauth-credentials-source-path credentials))
         :allow-change allow-change)
        (call-next-method))))

(-> api-key-credential-manager-persist-key
    (api-key-credential-manager non-empty-string)
    oauth-credentials)
(defun api-key-credential-manager-persist-key (manager key)
  "Save KEY to MANAGER's primary store using that store's credential shape."
  (let ((source (credential-manager-primary-source manager)))
    (if (typep source 'api-key-credential-source)
        (api-key-credential-manager-save-key manager key)
        (let ((bootstrap (credential-manager-bootstrap-source manager)))
          (credential-source-save
           source
           (make-instance
            'oauth-credentials
            :access-token  key
            :refresh-token nil
            :id-token      nil
            :account-id
            (if (typep bootstrap 'environment-api-key-credential-source)
                (cl-rfc8628:environment-credential-source-account-id bootstrap)
                (format nil "api-key/~A"
                        (string-downcase
                         (credential-manager-provider-label manager))))
            :expires-at    nil
            :source-path   (credential-source-pathname source)))))))

(-> api-key-validate-probe (string function) null)
(defun api-key-validate-probe (label thunk)
  "Run THUNK and translate network rejection into an authentication error for LABEL."
  (handler-case
      (progn
        (funcall thunk)
        nil)
    (sb-sys:deadline-timeout ()
      (error 'authentication-error
             :message
             (format nil "The ~A API key validation exceeded its response deadline."
                     label)))
    (dexador.error:http-request-unauthorized ()
      (error 'authentication-error
             :message (format nil "~A rejected the entered API key." label)))
    (http-request-failed (condition)
      (error 'authentication-error
             :message (format nil
                              "The ~A API key validation failed (HTTP ~D)."
                              label
                              (response-status condition))))
    (error (condition)
      (if (typep condition 'authentication-error)
          (error condition)
          (error 'authentication-error
                 :message
                 (format nil
                         "The ~A API key could not be validated; check the network."
                         label))))))

(-> api-key-login
    (api-key-credential-manager &key
                                (:stream stream)
                                (:input stream)
                                (:input-file-descriptor (option integer))
                                (:validate (option function)))
    string)
(defun api-key-login
    (manager
     &key
       (stream *standard-output*)
       (input *standard-input*)
       (input-file-descriptor
         (and (eq input *standard-input*)
              *api-key-input-file-descriptor*))
       validate)
  "Prompt for MANAGER's API key, optionally validate it, and persist it."
  (call-with-secret-use
   (lambda ()
     (let* ((label     (credential-manager-provider-label manager))
            (bootstrap (credential-manager-bootstrap-source manager))
            (note
              (when (typep bootstrap 'environment-api-key-credential-source)
                (format nil "~A overrides the stored key when set."
                        (cl-rfc8628:environment-credential-source-environment-variable
                         bootstrap))))
            (key
              (string-trim
               *line-whitespace*
               (or (api-key-read-hidden
                    label
                    :input                 input
                    :input-file-descriptor input-file-descriptor
                    :stream                stream
                    :note                  note)
                   ""))))
       (unless (non-empty-string-p key)
         (error 'authentication-error
                :message (format nil "No ~A API key was entered." label)))
       (when validate
         (funcall validate key))
       (api-key-credential-manager-persist-key manager key)
       (format nil "~A authentication was saved by Autolith." label)))))
