(in-package #:autolith)

;;;; -- Settings and Model Wire Tests --

(-> acp-settings-test--row (vector string) hash-table)
(defun acp-settings-test--row (rows name)
  "Find the complete settings row named NAME in ROWS."
  (or (find name rows :test #'equal :key (lambda (row) (gethash "name" row)))
      (error "Missing setting ~A." name)))

(-> test-acp-extension-settings-types-and-mutation () null)
(defun test-acp-extension-settings-types-and-mutation ()
  "Read typed settings, apply booleans, and reject invalid or fixed settings over ACP."
  (with-test-configuration (configuration root)
    (acp-session-test--call-with-client
     configuration
     (lambda (service client)
       (let* ((identifier  (agentcomms:client-new-session client (namestring root)))
              (session     (acp-service--session service identifier))
              (application (acp-session-test--application session)))
         (setf (config :turn-timestamps-p (application-configuration application)) nil)
         (labels ((request (method &rest fields)
                    "Send one exact-session extension request."
                    (agentcomms:client-agent-request
                     client method (apply #'agentcomms:json-object "sessionId" identifier fields))))
           (let* ((response (request "_autolith/settings"))
                  (rows     (gethash "items" (gethash "value" response)))
                  (boolean  (acp-settings-test--row rows "turn-timestamps-p")))
             (test-assert (equal "ok" (gethash "outcome" response)) "settings list succeeds")
             (test-assert (vectorp rows) "settings are a JSON array")
             (test-assert (equal "choice" (gethash "type" (acp-settings-test--row rows "model")))
                          "dynamic model choices are editable choices")
             (test-assert (equal "derived" (gethash "type" (acp-settings-test--row rows "context-window")))
                          "derived numeric values have a derived editor type")
             (test-assert (argo:json-false-p (gethash "adjustable" (acp-settings-test--row rows "working-directory")))
                          "process settings are fixed")
             (test-assert (argo:json-false-p (gethash "value" boolean)) "boolean defaults preserve false")
             (test-assert (find (argo:json-false) (gethash "options" boolean)) "boolean options include false"))
           (dolist (enabled (list t (argo:json-false)))
             (let* ((response (request "_autolith/set-setting" "name" "turn-timestamps-p" "value" enabled))
                    (row      (gethash "value" response)))
               (test-assert (equal "ok" (gethash "outcome" response)) "boolean setting mutation succeeds")
               (test-assert (equal "turn-timestamps-p" (gethash "name" row)) "the setter returns its complete row")
               (test-assert (stringp (gethash "scope" row)) "the updated row includes its setting scope")
               (test-assert (eql enabled (gethash "value" row)) "the updated boolean has its requested wire value")
               (test-assert (eq (eq enabled t) (config :turn-timestamps-p (application-configuration application)))
                            "the runtime side effect matches the setting")))
           (let* ((response (request "_autolith/set-setting" "name" "keybinds"
                                     "value" (vector (vector "Acp-Test-Action" #("Ctrl-X") "Custom action"))))
                  (rows     (gethash "value" (gethash "value" response)))
                  (bindings (config :keybinds (application-configuration application))))
             (test-assert (and (equal "ok" (gethash "outcome" response))
                               (equal "Acp-Test-Action" (aref (aref rows 0) 0))
                               (equal '("Ctrl-X") (first (gethash ':|Acp-Test-Action| bindings))))
                          "a custom keybinding action and the key sequence round-trip"))
           (let ((fixed (request "_autolith/set-setting" "name" "working-directory" "value" "/")))
             (test-assert (equal "unsupported" (gethash "outcome" fixed)) "fixed settings are rejected"))
           (let ((model (config :model (application-configuration application))))
             (let ((invalid (request "_autolith/set-setting" "name" "model" "value" "not-a-registered-model")))
               (test-assert (equal "condition" (gethash "outcome" invalid)) "invalid models fail validation")
               (test-assert (equal model (config :model (application-configuration application)))
                            "failed model validation does not change the active model"))))))))
  nil)

(-> test-acp-extension-model-verification () null)
(defun test-acp-extension-model-verification ()
  "Report local credential status and recent verification for exact provider/model pairs."
  (provider-selection-tests--with-providers
   (lambda ()
     (with-test-configuration (configuration root)
       (acp-session-test--call-with-client
        configuration
        (lambda (service client)
          (let* ((identifier  (agentcomms:client-new-session client (namestring root)))
                 (session     (acp-service--session service identifier))
                 (application (acp-session-test--application session)))
            (test-call-with-function-replacements
             (list (list 'provider-credential-status
                         (lambda (configuration registration &key refresh-p)
                           (declare (ignore configuration))
                           (when refresh-p (error "The catalogue must not refresh credentials."))
                           (if (string= (provider-registration-name registration) "selection-a")
                               ':available
                               ':failed))))
             (lambda ()
               (let ((providers (application--credentialed-provider-names application)))
                 (test-assert (equal providers '("selection-a"))
                              "the terminal picker uses the same local credential status"))
               (labels ((row (provider)
                          "Read the negotiated shared model row for PROVIDER."
                          (let* ((response (agentcomms:client-agent-request
                                            client "_autolith/models"
                                            (agentcomms:json-object "sessionId" identifier)))
                                 (items    (gethash "items" (gethash "value" response))))
                            (find-if (lambda (item)
                                       (and (equal "shared" (gethash "id" item))
                                            (equal provider (gethash "provider" item))))
                                     items))))
                 (application-clients-note-usage application '(("input_tokens" 3)))
                 (let ((before (row "selection-a")))
                   (test-assert (eq t (gethash "credentialStored" before)) "local presence is reported")
                   (test-assert (argo:json-false-p (gethash "recentlyVerified" before))
                                "usage without an accepted model is not verification"))
                 (application-clients-note-usage application '(("input_tokens" 5))
                                                 :verified-model '("selection-a" "shared"))
                 (test-assert (eq t (gethash "recentlyVerified" (row "selection-a")))
                              "successful provider completion marks its model verified")
                 (let ((other (row "selection-b")))
                   (test-assert (argo:json-false-p (gethash "credentialStored" other))
                                "failed credential inspection does not abort the catalogue")
                   (test-assert (argo:json-false-p (gethash "recentlyVerified" other))
                                "a duplicate model ID at another provider is not verified")))))))))))
  nil)
