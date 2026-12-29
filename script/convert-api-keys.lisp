;; Convert a trusted offline copy. Remove this script after the next release.
(in-package #:autolith)

(-> convert-api-keys--entry (pathname string) list)
(defun convert-api-keys--entry (path provider)
  "Read one static credential at PATH, accepting PROVIDER's bare or canonical account."
  (multiple-value-bind (record sole-form-p) (snapshot-read path)
    (unless (and sole-form-p
                 (sexp-store:record-check record :tag ':oauth :versions '(1))
                 (non-empty-string-p (getf (rest record) :access-token))
                 (member (getf (rest record) :account-id)
                         (list provider (format nil "api-key/~A" provider))
                         :test #'equal)
                 (not (getf (rest record) :refresh-token))
                 (not (getf (rest record) :id-token))
                 (not (getf (rest record) :expires-at)))
      (error 'authentication-error :message "Invalid offline static API-key record."))
    (list :provider :provider-name provider :api-key (getf (rest record) :access-token))))

(-> convert-api-keys (configuration) null)
(defun convert-api-keys (configuration)
  "Import old OpenCode keys from an explicitly selected offline state copy. Return NIL.

Load this script manually alongside the strict runtime, then call this function
with CONFIGURATION's :STATE-ROOT set to the offline copy. Original credential
files are retained. Bare account IDs become api-key/<provider> through the shared
store. Conflicting keys or invalid records abort without changing that store.
No environment credentials are read and no credential data is returned or printed."
  (handler-case
      (let* ((root    (config :state-root configuration))
             (imports (loop for (provider filename)
                              in '(("opencode" "opencode-auth.sexp")
                                   ("opencode-zen" "opencode-zen-auth.sexp"))
                            for path = (merge-pathnames filename root)
                            when (probe-file path)
                              collect (convert-api-keys--entry path provider))))
        (when imports
          (sexp-store:store-transact
           (api-key--store (configuration-api-keys-path configuration))
           (lambda (entries)
             (let ((changed nil))
               (dolist (entry imports)
                 (let ((previous (api-key--entry-for (api-key--entry-provider-name entry) entries)))
                   (cond
                     ((null previous)
                      (setf entries (append entries (list entry))
                            changed t))
                     ((not (string= (api-key--entry-key previous) (api-key--entry-key entry)))
                      (error 'authentication-error :message "Conflicting offline API keys.")))))
               (values entries nil changed))))))
    (error ()
      (error 'authentication-error
             :message "Offline API-key conversion failed: invalid records, conflicting keys, or storage failure.")))
  nil)
