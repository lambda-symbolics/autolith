(in-package #:autolith)

;;;; -- Command Permission Tests --

(-> test-command-permission-persistence () null)
(defun test-command-permission-persistence ()
  "Test exact command approvals persist, remain directory-scoped, and clear."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (other         (merge-pathnames "other/" root))
         (state         (permissions-load configuration)))
    (unwind-protect
         (progn
           (test-assert
            (equal (configuration-permissions-path configuration)
                   (merge-pathnames "permissions.sexp"
                                    (config :state-root configuration)))
            "persistent command approvals live under the state root")
           (ensure-directories-exist other)
           (test-assert
            (not (permissions-allowed-p state "git status" root))
            "unknown commands are denied by persistent permission lookup")
           (let ((stale-a (permissions-load configuration))
                 (stale-b (permissions-load configuration)))
             (permissions-allow :configuration configuration
                                :state         stale-a
                                :command       "git diff"
                                :directory     root)
             (permissions-allow :configuration configuration
                                :state         stale-b
                                :command       "git show"
                                :directory     root)
             (test-assert (and (permissions-allowed-p stale-b "git diff" root)
                               (permissions-allowed-p stale-b "git show" root))
                          "stale approval callers merge fresh persisted permissions"))
           (permissions-allow :configuration configuration
                              :state         state
                              :command       "git status"
                              :directory     root)
           (test-assert (test-fixture-permissions-p
                         *platform*
                         (configuration-permissions-path configuration)
                         ':private-file)
                        "command permissions are private on disk")
           (let ((loaded (permissions-load configuration)))
             (test-assert (permissions-allowed-p loaded "git status" root)
                          "an exact command approval survives reload")
             (test-assert (not (permissions-allowed-p loaded "git status " root))
                          "command approvals match exact shell text")
             (test-assert (not (permissions-allowed-p loaded "git status" other))
                          "command approvals are scoped to their working directory")
             (permissions-clear configuration loaded)
             (test-assert
              (not (permissions-allowed-p
                    (permissions-load configuration) "git status" root))
              "clearing approvals persists an empty permission state")))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-command-permission-corruption () null)
(defun test-command-permission-corruption ()
  "Test corrupt permissions fail closed and explicit writes recover them."
  (with-test-configuration (configuration root)
    (let ((pathname (configuration-permissions-path configuration)))
      (dolist (source '("#.(error \"must not evaluate\")"
                        "(:permissions :version"
                        "(:permissions :version 99 :rules nil)"
                        "(:permissions :version 1 :rules nil :rules nil)"
                        "(:permissions :version 1 :rules ((:command \"\" :directory \"/\")))"
                        "(:permissions :version 1 :rules ((:command \"anything\" :directory \"/\" :command \"other\")))"))
        (snapshot-write-text pathname source)
        (let ((warned-p nil)
              (state    nil))
          (handler-bind
              ((permissions-load-warning
                 (lambda (condition)
                   (declare (ignore condition))
                   (setf warned-p t)
                   (muffle-warning))))
            (setf state (permissions-load configuration)))
          (test-assert warned-p "corrupt command permissions emit a warning")
          (test-assert (not (permissions-allowed-p state "anything" root))
                       "corrupt command permissions fail closed")
          (test-assert (string= source (uiop:read-file-string pathname))
                       "loading corrupt permissions preserves their bytes")
          (permissions-allow :configuration configuration :state state
                             :command "git status" :directory root)
          (test-assert (permissions-allowed-p (permissions-load configuration)
                                              "git status" root)
                       "an explicit approval replaces corrupt permission state")))
      (snapshot-write pathname
                      (list ':permissions ':version *permissions-version*
                            ':rules (list (list ':directory
                                                (permissions--directory-name root)
                                                ':command "git diff"))))
      (test-assert (permissions-allowed-p (permissions-load configuration)
                                          "git diff" root)
                   "permission records decode properties independently of key order")))
  nil)

(-> test-command-permission-write-failure () null)
(defun test-command-permission-write-failure ()
  "Test that a failed approval publication does not mutate its caller state."
  (let* ((configuration (test-configuration))
         (root          (test-configuration-root configuration))
         (state         (permissions-load configuration)))
    (unwind-protect
         (progn
           (ensure-directories-exist
            (merge-pathnames "permissions.sexp/"
                             (config :state-root configuration)))
           (test-assert
            (handler-case
                (progn
                  (permissions-allow :configuration configuration
                                     :state         state
                                     :command       "git status"
                                     :directory     root)
                  nil)
              (permissions-error () t))
            "a permission publication failure is reported")
           (test-assert (null (permission-state-rules state))
                        "a failed approval does not mutate caller state"))
      (platform-delete-directory-tree *platform* root :validate t :if-does-not-exist ':ignore)))
  nil)

(-> test-channel-permission-state () null)
(defun test-channel-permission-state ()
  "Test local mode isolation, exact approvals, and fail-closed mode storage."
  (with-test-configuration (configuration root)
    (let* ((conversation (conversation-create configuration :identifier "permission-test"))
           (identity     (conversation-pathname conversation))
           (created-at   (conversation-created-at conversation))
           (application  (make-instance 'application
                                        :configuration    configuration
                                        :conversation     conversation
                                        :permission-state (permissions-load configuration)
                                        :world-server     (test-world-server configuration))))
      (application-set-channel-permission-mode application ':full-access)
      (test-assert (null (permissions-channel-mode configuration identity (1+ created-at)))
                   "a replacement conversation cannot inherit the old channel mode")
      (application-set-channel-permission-mode application ':ask)
      (dolist (choice '(:once :always))
        (test-assert (eq (application--apply-command-authorization-choice application "git status" root
                                                                          :choice choice)
                         ':full-access)
                     "an exact approval grants this command")
        (test-assert (eq (application--saved-permission-mode configuration conversation) ':ask)
                     "an exact approval does not change the saved channel mode"))
      (application-permissions-command application ':clear)
      (test-assert (and (null (permission-state-rules (application-permission-state application)))
                        (eq (application--saved-permission-mode configuration conversation) ':ask))
                   "clearing exact approvals leaves the saved mode in place")
      (let* ((directory (merge-pathnames "channel-permissions/" (config :state-root configuration)))
             (pathname  (first (uiop:directory-files directory "*.sexp")))
             (warned-p  nil))
        (test-assert (test-fixture-permissions-p *platform* pathname ':private-file)
                     "channel authority is private on disk")
        (snapshot-write-text pathname "(:channel-permission :version 1 :mode :full-access)")
        (handler-bind ((permissions-load-warning
                         (lambda (condition)
                           (declare (ignore condition))
                           (setf warned-p t)
                           (muffle-warning))))
          (test-assert (eq (application--saved-permission-mode configuration conversation) ':ask)
                       "corrupt mode data cannot grant full access"))
        (test-assert warned-p "corrupt mode data is reported")
        (delete-file pathname)
        (ensure-directories-exist (uiop:ensure-directory-pathname pathname))
        (test-assert (handler-case
                         (progn
                           (application-set-channel-permission-mode application ':full-access)
                           nil)
                       (permissions-error () t))
                     "a failed mode write is reported")
        (test-assert (eq (application-permission-mode application) ':ask)
                     "an uncommitted mode cannot elevate live access"))))
  nil)

(-> test-permissions-sandbox-grants () null)
(defun test-permissions-sandbox-grants ()
  "Test that durable grants match exact privileges in one workspace across reloads."
  (with-test-configuration (configuration root)
    (let* ((state (permissions-load configuration))
           (other (merge-pathnames "other/" root))
           (grant '(:network-domains ("a.example" "b.example") :scope :session :reason "Download"))
           (later '(:network-domains ("b.example" "a.example" "a.example")
                    :scope :always :reason "Update" :command "fetch"))
           (unrestricted (list* :unrestricted-p t grant)))
      (ensure-directories-exist other)
      (permissions-allow-sandbox :configuration configuration :state state :grant grant :directory root)
      (test-assert (permissions-sandbox-allowed-p state later root)
                   "An equivalent request matches the published approval.")
      (test-assert (handler-case
                       (progn
                         (permissions-allow-sandbox :configuration configuration :state state
                                                    :grant unrestricted :directory root)
                         nil)
                     (permissions-error ()
                       t))
                   "Unrestricted access cannot be saved.")
      (let ((loaded (permissions-load configuration)))
        (test-assert (permissions-sandbox-allowed-p loaded later root)
                     "The approval survives reload.")
        (test-assert (not (permissions-sandbox-allowed-p loaded grant other))
                     "The approval applies only in its workspace.")
        (dolist (request (list unrestricted '(:network :enabled)
                               (list* :write-roots (list (namestring other)) grant)
                               (list* :allow-metadata-write '(".git") grant)))
          (test-assert (not (permissions-sandbox-allowed-p loaded request root))
                       "The saved approval excludes additional privileges."))
        (permissions-clear configuration loaded)
        (test-assert (not (permissions-sandbox-allowed-p (permissions-load configuration) grant root))
                     "Clearing saved approvals removes sandbox grants."))))
  nil)
(-> test-external-permission-persistence () null)
(defun test-external-permission-persistence ()
  "Exercise domain isolation, stale merging, reload, clear, and publication failure."
  (with-test-configuration (configuration root)
   (let* ((state (permissions-load configuration))
          (stale (permissions-load configuration))
          (other (merge-pathnames "other/" root)))
     (ensure-directories-exist other)
     (permissions-allow :configuration configuration :state state :command
                        "same-key" :directory root)
     (test-assert
      (not (permissions-allowed-p state "same-key" root :kind ':external-tool))
      "a shell approval cannot authorize an external call")
     (permissions-allow :configuration configuration :state stale :command
                        "same-key" :directory root :kind ':external-tool)
     (let ((loaded (permissions-load configuration)))
       (test-assert
        (and (permissions-allowed-p loaded "same-key" root)
             (permissions-allowed-p loaded "same-key" root :kind
                                    ':external-tool)
             (= 2 (length (permission-state-rules loaded))))
        "stale external approval merges with shell rules on disk")
       (test-assert
        (not
         (permissions-allowed-p loaded "same-key" other :kind ':external-tool))
        "external approvals are workspace-scoped")
       (permissions-clear configuration loaded)
       (test-assert
        (null (permission-state-rules (permissions-load configuration)))
        "the standard clear operation removes external rules too"))
     (test-call-with-function-replacements
      (list
       (list 'sexp-store:store-transact
             (lambda (&rest arguments)
               (declare (ignore arguments))
               (error 'store-error :message "forced failure" :pathname
                      (configuration-permissions-path configuration) :operation
                      ':write))))
      (lambda ()
        (test-assert
         (handler-case
          (progn
           (permissions-allow :configuration configuration :state state
                              :command "failed-key" :directory root :kind
                              ':external-tool)
           nil)
          (permissions-error nil t))
         "external publication failure is a typed permission failure")
        (test-assert
         (not
          (permissions-allowed-p state "failed-key" root :kind
                                 ':external-tool))
         "failed publication never grants an external approval")))))
  nil)

(-> test-external-tool-permission-modes () null)
(defun test-external-tool-permission-modes ()
  "Exercise external calls through shared modes, picker choices, and exact rules."
  (with-test-configuration (configuration root)
    (let* ((tool           (make-instance 'tool :namespace "service" :name "lookup"
                                          :description "Read one service record."
                                          :parameters  (json-object "type" "object")))
           (arguments      (json-object "record" "one"))
           (state          (permissions-load configuration))
           (application    (make-instance 'application :configuration configuration
                                          :permission-state           state
                                          :provider                   (make-instance 'rlm-inference-test-provider
                                                                                     :results nil)))
           (choice         ':once)
           (pick-count     0)
           (classify-count 0)
           (decision       ':full-access))
      (setf (application-input-controller application)
            (make-instance 'application-input-controller :application application))
      (test-call-with-function-replacements
       (list
        (list 'application-approval-possible-p
              (lambda (application) (declare (ignore application)) t))
        (list 'application-input-controller-call-with-exclusive-input
              (lambda (controller function)
                (declare (ignore controller)) (funcall function)))
        (list 'application-present-document
              (lambda (&rest arguments) (declare (ignore arguments)) nil))
        (list 'application-select-approval
              (lambda (application &key kind title items entry tool-name description fields)
                (declare (ignore application title tool-name description fields))
                (incf pick-count)
                (test-assert
                 (and (eq kind ':external-tool)
                      (search "External tool call" entry)
                      (equal (mapcar (lambda (item) (getf item :name)) items)
                             '("auto" "once" "always" "full" "deny")))
                 "external calls offer normal permission choices without sandbox")
                choice))
        (list 'permissions-model-classify-command
              (lambda (request directory &key provider configuration
                                            kind sandbox-available-p user-instructions)
                (declare (ignore directory provider configuration user-instructions))
                (incf classify-count)
                (test-assert (and (eq kind ':external-tool) (not sandbox-available-p)
                                  (search "External tool call" request)
                                  (search "one" request))
                             "auto classifies the external identity and arguments")
                (values decision "test policy"))))
       (lambda ()
         (test-assert (eq (application-authorize-tool application tool arguments) ':allow)
                      "once permits an external call")
         (test-assert (eq (application-permission-mode application) ':ask)
                      "once does not change session policy")
         (dolist (rejected '(:deny :sandbox :allow nil))
           (setf choice rejected)
           (multiple-value-bind (result denial) (application-authorize-tool application tool arguments)
             (test-assert (and (eq result ':deny)
                               (eq (getf denial :denial-source) (and (eq choice ':deny) ':user)))
                          "Only an explicit refusal counts as a user denial.")))
         (setf choice ':always)
         (test-assert (eq (application-authorize-tool application tool arguments) ':allow)
                      "always persists the exact external call")
         (setf (application-permission-state application) (permissions-load configuration))
         (let ((before pick-count))
           (test-assert (eq (application-authorize-tool application tool arguments) ':allow)
                        "a remembered external rule survives reload")
           (test-assert (= before pick-count) "remembered external calls do not prompt"))
         (test-assert (not (search "record" (uiop:read-file-string
                                              (configuration-permissions-path configuration))))
                      "external permission files contain hashes, not argument payloads")
         (setf arguments (json-object "record" "one" "extra" t)
               choice ':deny)
         (test-assert (eq (application-authorize-tool application tool arguments) ':deny)
                      "changed arguments require a new grant")
         (setf choice ':full)
         (test-assert (eq (application-authorize-tool application tool arguments) ':allow)
                      "full grants session-wide external access")
         (let ((before pick-count))
           (test-assert (and (eq (application-authorize-command application "anything" root)
                                ':full-access)
                             (eq (application-authorize-tool application tool arguments) ':allow)
                             (= before pick-count))
                        "shell and external calls share the same full-access session mode"))
         (setf (application-permission-mode application) ':ask
               choice ':auto)
         (test-assert (and (eq (application-authorize-tool application tool arguments) ':allow)
                           (eq (application-permission-mode application) ':auto))
                      "auto selects the shared session policy")
         (let ((before     pick-count)
               (classified classify-count))
           (test-assert (and (eq (application-authorize-tool application tool arguments) ':allow)
                             (= before pick-count)
                             (= classified classify-count))
                        "automatic external decisions reuse the normal classification cache"))
         (setf (application-permission-mode application) ':sandboxed choice ':deny)
         (test-assert (eq (application-authorize-tool application tool arguments) ':deny)
                      "local sandbox mode requires separate external approval")))))
  nil)

(-> test-command-classification-cache-bounds () null)
(defun test-command-classification-cache-bounds ()
  "Test that the cache bounds decisions and distinguishes instructions and classifier policies."
  (with-test-configuration (configuration root)
    (let ((application    (make-instance 'application :configuration configuration
                                         :permission-state           (permissions-load configuration)
                                         :provider                   (make-instance 'rlm-inference-test-provider
                                                                                    :results nil)))
          (instructions   "Build the project.")
          (decision       ':deny)
          (classify-count 0))
      (test-call-with-function-replacements
       (list (list 'application--current-user-instructions
                   (lambda (application) (declare (ignore application)) instructions))
             (list 'permissions-model-classify-command
                   (lambda (command directory &key provider configuration
                                                  kind sandbox-available-p user-instructions)
                     (declare (ignore command directory provider configuration
                                      kind sandbox-available-p user-instructions))
                     (incf classify-count)
                     (values decision "test policy"))))
       (lambda ()
         (flet ((classify (command)
                  (application--model-command-permission application command root
                                                         :sandbox-available-p t)))
           (test-assert (eq (classify "make") ':deny) "The initial policy denies the operation.")
           (setf decision ':sandboxed)
           (test-assert (and (eq (classify "make") ':deny) (= 1 classify-count))
                        "The same policy reuses the refusal.")
           (let ((*permissions-model-decision-guidance* "Reassess the build."))
             (test-assert (and (eq (classify "make") ':sandboxed) (= 2 classify-count))
                          "A policy change invalidates the cached denial for the same operation."))
           (maphash (lambda (key value)
                      (declare (ignore key))
                      (setf (first value) ':full-access))
                    (application-command-classifications application))
           (test-assert (eq (classify "make") ':deny) "Cached full access cannot bypass the sandbox.")
           (setf instructions "Run the tests.")
           (classify "make")
           (test-assert (= 3 classify-count) "A new instruction requires fresh classification.")
           (let ((*application-command-classification-limit* 4))
             (dotimes (index 10)
               (classify (format nil "command-~D" index)))
             (test-assert (<= (hash-table-count (application-command-classifications application)) 4)
                          "one instruction cannot grow the cache past its limit")))))))
  nil)

(-> test-external-tool-permission-keys () null)
(defun test-external-tool-permission-keys ()
  "Verify exact typed identity and order-independent JSON object keys."
  (let ((first  (make-instance 'tool :namespace "service" :name "first"))
        (second (make-instance 'tool :namespace "service" :name "second")))
    (test-assert
     (string=
      (application--tool-permission-key first (json-object "a" 1 "b" 2))
      (application--tool-permission-key first (json-object "b" 2 "a" 1)))
     "object field order does not invalidate an exact external rule")
    (test-assert
     (not
      (string= (application--tool-permission-key first (json-object))
               (application--tool-permission-key second (json-object))))
     "tool identity is part of the remembered external rule")
    (let ((values (list (json-object) #() nil (json-false) "" 0)))
      (test-assert
       (= (length values)
          (length
           (remove-duplicates
            (mapcar
             (lambda (value)
               (application--tool-permission-key first
                (json-object "value" value)))
             values)
            :test #'string=)))
       "external rules distinguish empty objects, arrays, null, booleans, strings, and numbers")))
  nil)

(-> test-external-tool-permission-failures () null)
(defun test-external-tool-permission-failures ()
  "Fail closed without an approval owner or after remembered-rule publication fails."
  (with-test-configuration (configuration root)
   (let* ((tool
           (make-instance 'tool :namespace "service" :name "lookup"
                          :description "Read one service record."))
          (arguments (json-object))
          (application
           (make-instance 'application :configuration configuration))
          (key       (application--tool-permission-key tool arguments)))
     (test-assert
      (eq (application-authorize-tool application tool arguments) ':deny)
      "a headless session without a classifier cannot silently grant an external call")
     (setf (application-permission-mode application) ':auto)
     (test-assert
      (eq (application-authorize-tool application tool arguments) ':deny)
      "auto denies when no model provider can classify the external call")
     (ensure-directories-exist
      (merge-pathnames "permissions.sexp/" (config :state-root configuration)))
     (test-assert
      (handler-case
       (progn
        (application--apply-command-authorization-choice application key root
                                                         :choice ':always
                                                         :kind   ':external-tool)
        nil)
       (permissions-error nil t))
      "remembered external approval cannot succeed after persistence failure")
     (test-assert
      (not
       (permissions-allowed-p (application-permission-state application) key
                              root :kind ':external-tool))
      "failed remembered approval never authorizes a later external call")))
  nil)
