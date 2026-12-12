(in-package #:autolith)

;;;; -- ACP Settings and Models Extensions --

(-> application-client--setting-type (setting list) string)
(defun application-client--setting-type (setting options)
  "Project SETTING and its effective OPTIONS into the editor's native types."
  (let ((type (setting-type setting)))
    (cond
      ((eq (setting-scope setting) ':derived)
       "derived")
      ((eq type 'boolean)
       "boolean")
      (options
       "choice")
      ((subtypep type 'integer)
       "integer")
      ((or (subtypep type 'pathname) (equal type '(option pathname)))
       "pathname")
      (t
       "string"))))

(-> application-client--setting-item (application setting) list)
(defun application-client--setting-item (application setting)
  "Return SETTING's effective state and metadata as a native plist."
  (multiple-value-bind (value source options adjustable-p)
      (application--setting-state application setting)
    (list :name          (setting-name setting)
          :label         (setting-label setting)
          :documentation (setting-documentation setting)
          :group         (setting-group setting)
          :type          (application-client--setting-type setting options)
          :options       options
          :value         (cond
                           ((pathnamep value)
                            (namestring value))
                           ((eq (setting-name setting) ':extra-skill-roots)
                            (mapcar (lambda (root) (if (pathnamep root) (namestring root) root)) value))
                           ((eq (setting-name setting) ':keybinds)
                            (loop for (action keys description) in (terminal-keybinds-snapshot value)
                                  collect (list (symbol-name action) keys description)))
                           (t
                            value))
          :source        source
          :scope         (setting-scope setting)
          :adjustable-p  adjustable-p
          :reason        (unless adjustable-p
                           (if (application--setting-do-not-track-p setting)
                               "Disabled by DO_NOT_TRACK=1 for this process."
                               "The setting is fixed by process configuration.")))))

(-> application-client-settings (application) list)
(defun application-client-settings (application)
  "Return all visible settings and their current native values."
  (let ((configuration (application-configuration application)))
    (list :items
          (loop for setting in (configuration-setting-list configuration)
                when (setting-visible-p setting)
                    collect (application-client--setting-item application setting)))))

(-> application-client--model-item (application provider-registration provider-model &key (:stored-p boolean)) list)
(defun application-client--model-item (application registration model &key stored-p)
  "Return native model metadata and only locally observed credential verification."
  (let* ((hub         (application-client-hub application))
         (key         (list (provider-registration-name registration) (provider-model-name model)))
         (verified-at (gethash key (client-hub-verified-models hub))))
    (list :id                  (provider-model-name model)
          :provider            (provider-registration-name registration)
          :credential-stored-p stored-p
          :recently-verified-p (and verified-at (< (- (get-universal-time) verified-at) 3600))
          :context-window      (provider-model-context-window model))))

(-> application-client-models (application) list)
(defun application-client-models (application)
  "Return the registered provider models without exposing credentials."
  (let ((configuration (application-configuration application)))
    (list :items
          (loop for registration in (provider-registrations)
                for stored-p = (eq (provider-credential-status configuration registration :refresh-p nil) ':available)
                append (loop for model in (provider-registration-models registration)
                             collect (application-client--model-item application registration model
                                                                    :stored-p stored-p))))))

(-> application-client--setting-value ((or string symbol) t) t)
(defun application-client--setting-value (name value)
  "Restore the native value for setting NAME from a client value."
  (cond
    ((and (string-equal name "extra-skill-roots") (vectorp value) (not (stringp value)))
     (coerce value 'list))
    ((and (string-equal name "keybinds") (not (hash-table-p value)))
     (let ((bindings (make-hash-table :test #'eq)))
       (map nil
            (lambda (row)
              (destructuring-bind (action keys description) (coerce row 'list)
                (let ((keyword (if (stringp action)
                                   (or (find-symbol action '#:keyword)
                                       (find-symbol (string-upcase action) '#:keyword))
                                   action)))
                  (unless (keywordp keyword)
                    (error 'application-client-unavailable :reason "Unknown keybinding action."))
                  (when (nth-value 1 (gethash keyword bindings))
                    (error 'application-client-unavailable :reason "Duplicate keybinding action."))
                  (setf (gethash keyword bindings)
                        (cons (if (and (vectorp keys) (not (stringp keys))) (coerce keys 'list) keys)
                              description)))))
            value)
       bindings))
    (t
     value)))

(-> application-client-set-setting (application &key (:name (or string symbol)) (:value t)) list)
(defun application-client-set-setting (application &key name (value nil value-p))
  "Apply one existing adjustable setting and return its complete native item."
  (unless value-p
    (error 'application-client-unavailable :reason "A setting change requires a value."))
  (let* ((configuration (application-configuration application))
         (setting       (find name (configuration-setting-list configuration)
                              :test (if (symbolp name) #'eq #'string-equal)
                              :key  (lambda (item)
                                      (if (symbolp name)
                                          (setting-name item)
                                          (string-downcase (symbol-name (setting-name item))))))))
    (unless setting
      (error 'application-client-unavailable :reason "The requested setting does not exist."))
    (unless (application--setting-adjustable-p setting)
      (error 'application-client-unavailable :reason "The requested setting is not adjustable."))
    (let ((name  (setting-name setting))
          (value (application-client--command-value value)))
      (application-apply-setting application name
                                 (if (and (typep setting 'pathname-setting) (stringp value))
                                     (setting-parse setting value configuration)
                                     (application-client--setting-value name value))))
    (application-clients-publish-state application)
    (application-client--setting-item application setting)))
