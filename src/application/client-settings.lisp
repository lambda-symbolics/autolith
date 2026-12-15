(in-package #:autolith)

;;;; -- Channel Settings and Models --

(defvar *application-client-setting-lock* (make-lock "Channel setting edits")
  "The lock used to check and apply native setting revisions.")

(-> application-client--visible-setting-p (setting) boolean)
(defun application-client--visible-setting-p (setting)
  "Return true if SETTING is visible and available through the channel settings methods."
  (and (setting-visible-p setting)
       (not (member (setting-name setting) '(:terminal-theme :keybinds :boot-screen-linger-p)))))

(-> application-client--setting-wire-value (t) t)
(defun application-client--setting-wire-value (value)
  "Return a setting value without exposing internal symbols or path objects."
  (typecase value
    ((or null (eql t) string)
     value)
    (rational
     (when (world-frame-rational-p value) value))
    (float
     (when (world-frame--finite-float-p value) value))
    (symbol
     (string-downcase (symbol-name value)))
    (pathname
     (namestring value))
    (list
     (mapcar #'application-client--setting-wire-value value))
    (t
     nil)))

(-> application-client--setting-revision (list) string)
(defun application-client--setting-revision (item)
  "Return a revision for one observable setting record."
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence ':sha256
                            (utf8-string-to-octets
                             (with-standard-io-syntax (prin1-to-string item))))))

(-> application-client--setting-type (setting list) string)
(defun application-client--setting-type (setting options)
  "Return the wire type name for SETTING and OPTIONS."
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
  "Return the current value, revision and metadata of SETTING."
  (multiple-value-bind (value source options adjustable-p)
      (application--setting-state application setting)
    (let* ((wire-value    (application-client--setting-wire-value value))
           (unavailable-p (and (realp value) (null wire-value)))
           (item          (list :name          (string-downcase (symbol-name (setting-name setting)))
                                :label         (setting-label setting)
                                :documentation (setting-documentation setting)
                                :group         (application-client--setting-wire-value (setting-group setting))
                                :type          (application-client--setting-type setting options)
                                :options       (application-client--setting-wire-value options)
                                :value         wire-value
                                :source        (application-client--setting-wire-value source)
                                :scope         (application-client--setting-wire-value (setting-scope setting))
                                :adjustable-p  (and adjustable-p (not unavailable-p))
                                :reason        (cond
                                                 (unavailable-p
                                                  "The current value cannot be represented in a native frame.")
                                                 ((application--setting-do-not-track-p setting)
                                                  "Disabled by DO_NOT_TRACK=1 for this process.")
                                                 ((not adjustable-p)
                                                  "The setting is fixed by process configuration.")))))
      (list* :revision (application-client--setting-revision item) item))))

(-> application-client-settings (application) list)
(defun application-client-settings (application)
  "Return the records for visible channel settings, including the current values."
  (let ((configuration (application-configuration application)))
    (list :items
          (loop for setting in (configuration-setting-list configuration)
                  when (application-client--visible-setting-p setting)
                    collect (application-client--setting-item application setting)))))

(-> application-client--model-item (application provider-registration provider-model &key (:stored-p boolean)) list)
(defun application-client--model-item (application registration model &key stored-p)
  "Return model metadata, credential availability and verification observed within the past hour."
  (let* ((hub         (application-client-hub application))
         (key         (list (provider-registration-name registration) (provider-model-name model)))
         (verified-at (gethash key (client-hub-verified-models hub))))
    (list :id                  (provider-model-name model)
          :provider            (provider-registration-name registration)
          :selection-id        (provider-model-selection-id (provider-model-name model) registration)
          :description         (provider-model-description model)
          :credential-stored-p stored-p
          :recently-verified-p (and verified-at (< (- (get-universal-time) verified-at) 3600))
          :context-window      (provider-model-context-window model))))

(-> application-client-models (application) list)
(defun application-client-models (application)
  "Return the registered provider models without exposing credentials."
  (let* ((configuration (application-configuration application))
         (current       (configuration-model-registration configuration)))
    (list :model (config :model configuration) :provider (and current (provider-registration-name current))
          :items
          (loop for registration in (provider-registrations)
                for stored-p = (handler-case
                                   (eq (provider-credential-status configuration registration :refresh-p nil) ':available)
                                 (error () nil))
                append (loop for model in (provider-registration-models registration)
                             collect (application-client--model-item application registration model
                                                                    :stored-p stored-p))))))

(-> application-client--setting-value ((or string symbol) t) t)
(defun application-client--setting-value (name value)
  "Restore the list of extra skill roots from a structured array."
  (if (and (string-equal name "extra-skill-roots") (vectorp value) (not (stringp value)))
      (coerce value 'list)
      value))

(-> application-client--setting-input (application setting t) t)
(defun application-client--setting-input (application setting wire-value)
  "Decode WIRE-VALUE using the admitted values of SETTING."
  (let* ((name    (setting-name setting))
         (options (nth-value 2 (application--setting-state application setting)))
         (value   (application-client--command-value wire-value)))
    (cond
      ((and (stringp value) (typep setting 'pathname-setting))
       (setting-parse setting value (application-configuration application)))
      ((and (stringp value) options)
       (or (find value options :test #'equal :key #'application-client--setting-wire-value) value))
      (t
       (application-client--setting-value name value)))))

(-> application-client-set-setting
    (application &key (:name string) (:value t) (:revision (option string))) list)
(defun application-client-set-setting (application &key name (value nil value-p) revision)
  "Apply VALUE to an adjustable setting and return the updated record.
If given, REVISION must match the current setting record."
  (unless value-p
    (world-mux-reject ':invalid-arguments "A setting change requires a value."))
  (let ((result
          (with-lock-held (*application-client-setting-lock*)
            (let* ((configuration (application-configuration application))
                   (setting       (find name (configuration-setting-list configuration) :test #'string-equal
                                                      :key                                    #'setting-name)))
              (unless (and setting (application-client--visible-setting-p setting))
                (world-mux-reject ':not-found "No channel setting has that name."))
              (let* ((item   (application-client--setting-item application setting))
                     (actual (getf item :revision)))
                (unless (getf item :adjustable-p)
                  (world-mux-reject ':permission-denied "The setting is not adjustable."))
                (when (and revision (not (string= revision actual)))
                  (world-mux-reject ':conflict "The setting revision changed." (list :revision actual)))
                (handler-case
                    (application-apply-setting application (setting-name setting)
                                               (application-client--setting-input application setting value))
                  (configuration-error ()
                    (world-mux-reject ':invalid-arguments "The setting value is invalid.")))
                (application-client--setting-item application setting))))))
    (application-clients-publish-state application)
    result))
