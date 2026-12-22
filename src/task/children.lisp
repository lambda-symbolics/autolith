(in-package #:autolith)

;;;; -- Child Lifecycle Tools --

;;; A parent manages the children in its nested channels. A hosted child applies
;;; settings between turns. Compaction and removal require an idle child.

(defclass child-tool (tool)
  ((orchestrator
    :initarg       :orchestrator
    :reader        child-tool-orchestrator
    :type          task-orchestrator
    :documentation "The orchestrator that runs the caller's children."))
  (:documentation "A tool a parent uses to look after one of its children."))

(defclass child-rename-tool (child-tool)
  ()
  (:documentation "Give a child a new name."))

(defclass child-update-tool (child-tool)
  ()
  (:documentation "Update a child's model, effort, permissions or history."))

(defclass child-remove-tool (child-tool)
  ()
  (:documentation "Delete an idle child with its channel, its history and its own children."))


;;;; -- Tool Protocol --

(defmethod tool-execute ((tool child-rename-tool) (context tool-context) arguments)
  "Rename the child ARGUMENTS name."
  (task--validate-tool-arguments arguments '("child" "name") "child.rename")
  (let ((name (tool-argument arguments "name" :required t)))
    (multiple-value-bind (channel agent)
        (task-child--find context (tool-argument arguments "child" :required t) "child.rename")
      (declare (ignore channel))
      (world-participant-rename (tool-context-configuration context)
                                (participant-identifier agent)
                                name)
      (tool-success (format nil "@~A is now @~A." (participant-name agent) name)))))

(defmethod tool-execute ((tool child-update-tool) (context tool-context) arguments)
  "Apply settings at the next safe boundary. Compact only with an idle child."
  (task-child--validate-update arguments nil)
  (multiple-value-bind (channel participant)
      (task-child--find context (tool-argument arguments "child" :required t) "child.update")
    (let ((compact-p  (eq (gethash "compact" arguments) t))
          (settings-p (or (gethash "model" arguments) (gethash "effort" arguments)
                          (gethash "permissions" arguments))))
      (or (and settings-p (not compact-p)
               (task-child--request-hosted-update tool context :channel channel
                                                               :participant participant :arguments arguments))
          (let ((changed nil))
            (when (or compact-p settings-p)
              (flet ((permission-mode ()
                       "Read the parent's current mode."
                       (task-child--permission-mode context)))
                (task-child--validate-update arguments #'permission-mode)
                (task-child--call-with-lease
                 context channel
                 (lambda ()
                   (let ((resident (task-child--require-direct-resident
                                    (tool-context-configuration context)
                                    (conversation-identifier (tool-context-conversation context))
                                    channel :participant-id (participant-identifier participant)))
                         (mode     (task-child--validate-update arguments #'permission-mode)))
                     (setf changed (task-child--apply-update tool context :channel      channel
                                                                           :participant resident
                                                                           :arguments arguments :mode mode))))
                 :tool-name "child.update" :quiesce-p compact-p)))
            (task-child--update-result participant changed))))))

(defmethod tool-execute ((tool child-remove-tool) (context tool-context) arguments)
  "Delete the idle children ARGUMENTS name, with everything they own, in one pass."
  (declare (ignore tool))
  (task--validate-tool-arguments arguments '("children") "child.remove")
  (let* ((designators (coerce (tool-argument arguments "children" :required t) 'list))
         (found       (progn
                        (unless (and designators (every #'non-empty-string-p designators))
                          (error 'task-error
                                 :message   "child.remove takes children, a list of one or more names or channels."
                                 :tool-name "child.remove"))
                        (mapcar (lambda (designator)
                                  (multiple-value-list (task-child--find context designator "child.remove")))
                                designators)))
         (removed     (channel-remove (tool-context-configuration context) (mapcar #'first found)))
         (below       (- removed (length found))))
    (tool-success (format nil "Removed ~{@~A~^, ~}~[~:;, and the ~:*~D channels below them~]."
                          (mapcar (lambda (entry) (participant-name (second entry))) found)
                          below))))


;;;; -- Public Functions --

(-> task-children-register-tools (tool-registry task-orchestrator) tool-registry)
(defun task-children-register-tools (registry orchestrator)
  "Register tools for renaming, updating and removing children."
  (let ((child (tool-string-property "The child's name, or its channel.")))
    (flet ((register (class name description &key properties required)
             "Register a child lifecycle tool with its argument schema."
             (tool-registry-register
              registry
              (make-instance class :orchestrator orchestrator :namespace "child"
                                   :name name :description description
                                   :parameters (tool-object-schema properties required)))))
      (register 'child-rename-tool "rename"
                "Give one of your children a new name, which @mentions use."
                :properties (json-object "child" child
                             "name" (tool-string-property "The new name: letters, digits, hyphens and underscores."))
                :required   '("child" "name"))
      (register 'child-update-tool "update"
                  "Update a child's model, reasoning effort or permissions. A busy hosted child applies settings between turns and reports the result through a job. History compaction requires an idle child. With no options, report that nothing changed. Find models via (provider-model-selections [:provider PROVIDER])."
                :properties (json-object
                             "child" child
                             "compact" (tool-boolean-property "Compact the child's history. Defaults to false.")
                             "model" (tool-string-property "An optional registered model name, with a provider prefix if needed.")
                             "effort" (tool-string-property "An optional supported reasoning effort. A model change preserves the current effort if supported. Otherwise, it uses medium or the first supported effort.")
                             "permissions" (cl-llm-provider-api:provider-enum-schema
                                            '("ask" "auto" "sandboxed" "full-access")
                                            "An optional permission mode within the parent's authority. A full-access parent may select any mode. Other parents may select their own mode. An auto parent may also select ask."))
                :required   '("child"))
      (register 'child-remove-tool "remove"
                "Delete idle children, including their channels, histories and worktrees."
                :properties (json-object "children" (json-object "type" "array" "minItems" 1
                                                     "description" "The children to remove, by name or channel."
                                                     "items" child))
                :required   '("children"))))
  registry)


;;;; -- Private Functions --

(-> task-child--find (tool-context string string) (values string participant))
(defun task-child--find (context designator tool-name)
  "Return the channel and agent of the caller's child DESIGNATOR names, by name or channel."
  (let* ((world    (world-load (tool-context-configuration context)))
         (parent   (conversation-identifier (tool-context-conversation context)))
         (key      (string-left-trim "@" designator))
         (children (world-channel-children world parent)))
    (dolist (child children)
      (let* ((identifier (channel-identifier child))
             (agent      (find ':agent (world-channel-residents world identifier)
                               :key #'participant-kind)))
        (when (and agent
                   (or (string= key identifier)
                       (string= key (conversation-identifier-display identifier))
                       (string-equal key (participant-name agent))))
          (return-from task-child--find (values identifier agent)))))
    (error 'task-error
           :message   (format nil "Could not find a child agent named ~S. Read channel:current to see your child agents. If you just started this agent, wait until its first run finishes, then check again."
                              designator)
           :tool-name tool-name)))

(-> task-child--require-direct-resident (configuration string string &key (:participant-id string)) participant)
(defun task-child--require-direct-resident (configuration parent child &key participant-id)
  "Return the current child agent if CHILD is still a direct child of PARENT with PARTICIPANT-ID."
  (let* ((world    (world-load configuration))
         (resident (find ':agent (world-channel-residents world child) :key #'participant-kind)))
    (unless (and (find child (world-channel-children world parent) :key #'channel-identifier :test #'equal)
                 resident (equal (participant-identifier resident) participant-id))
      (error 'task-error :tool-name "child.update" :code ':authority
                         :message "The target is no longer a direct child of the requesting channel."))
    resident))

(-> task-child--call-with-lease
    (tool-context string function &key (:tool-name string) (:quiesce-p boolean)) null)
(defun task-child--call-with-lease (context channel function &key tool-name (quiesce-p t))
  "Call FUNCTION holding the child's lease. Quiesce a hosted child only when requested."
  (when quiesce-p
    (channel--quiesce (tool-context-configuration context) (list channel) tool-name))
  (let ((lease
         (handler-case (conversation-lease-acquire (tool-context-configuration context) channel)
                       (conversation-in-use nil (channel--busy channel tool-name)))))
    (unwind-protect (funcall function) (conversation-lease-release lease)))
  nil)

(-> task-child--agent (child-tool tool-context string) agent)
(defun task-child--agent (tool context channel)
  "Create an agent with the saved model and effort of the child at CHANNEL."
  (let* ((parent       (tool-context-agent context))
         (conversation (conversation-load-by-id (tool-context-configuration context) channel))
         (configuration
           (application--configuration-for-conversation
            (configuration-copy (agent-configuration parent) :model-selection-override-p nil)
            conversation)))
    (agent-create :configuration configuration
                  :provider      (provider-with-configuration (agent-provider parent) configuration)
                  :conversation  conversation
                  :tool-registry (task-child-tool-registry
                                  (agent-tool-registry parent) :orchestrator (child-tool-orchestrator tool))
                  :worker        nil)))


;;; Child update options

(-> task-child--update-result (participant list) tool-result)
(defun task-child--update-result (participant changes)
  "Report whether the settings of PARTICIPANT changed."
  (tool-success (if changes
                    (format nil "Updated @~A: ~{~A~^, ~}." (participant-name participant) changes)
                    (format nil "Nothing changed for @~A." (participant-name participant)))))

(-> task-child--hosted-update-result (participant list) tool-result)
(defun task-child--hosted-update-result (participant reply)
  "Translate a terminal server REPLY into a tool result."
  (case (getf reply :status)
    (:completed
     (task-child--update-result participant (getf reply :changes)))
    (:failed
     (error 'task-error :tool-name "child.update" :message (getf reply :message)))
    (:cancelled
     (error 'task-error :tool-name "child.update" :code ':cancelled
                        :message "The hosted child update was cancelled before application."))
    (otherwise
     (error 'task-error :tool-name "child.update" :code ':unavailable
                        :message "The world returned an invalid child update result."))))

(-> task-child--request-hosted-update
    (child-tool tool-context &key (:channel string) (:participant participant) (:arguments json-object))
    (option tool-result))
(defun task-child--request-hosted-update (tool context &key channel participant arguments)
  "Submit settings to the current world and return NIL only for an unhosted child."
  (let* ((configuration (tool-context-configuration context))
         (agent         (tool-context-agent context))
         (runtime       (and agent (or (tool-context-execution-runtime context)
                                      (child-tool-orchestrator tool))))
         (fields        (list :action (if runtime ':submit ':submit-idle) :channel-id channel
                              :parent-channel-id (conversation-identifier (tool-context-conversation context))
                              :participant-id    (participant-identifier participant))))
    (dolist (key '(:model :effort :permissions))
      (when-let ((value (gethash (string-downcase (symbol-name key)) arguments)))
        (setf (getf fields key) value)))
    (multiple-value-bind (reply server-id) (world-child-update-call configuration fields)
      (case (getf reply :status)
        (:unhosted
         nil)
        (:pending
         (let ((work-id   (getf reply :work-id))
               (settled-p nil))
           (flet ((cancel ()
                    "Cancel the admitted work if it has not started."
                    (world-child-update-cancel configuration server-id work-id))

                  (await-result ()
                    "Return the terminal result of the admitted work."
                    (task-child--hosted-update-result
                     participant (world-child-update-await configuration server-id work-id))))
             (unwind-protect
                  (prog1 (if (eq (getf reply :admission) ':idle)
                             (await-result)
                             (handler-case
                                 (tool-execution-invoke
                                  runtime agent :tool-name          "child.update"
                                                :description        "Wait for a pending child update"
                                                :summary            (format nil "Settings pending for @~A."
                                                                            (participant-name participant))
                                                :operation-function #'await-result
                                                :abandon-function   #'cancel
                                                :parent-call-id     (tool-context-call-id context)
                                                :async-p            t)
                               (error ()
                                 ;; If tracking failed, report the actual outcome to this caller.
                                 (cancel)
                                 (await-result))))
                    (setf settled-p t))
               (unless settled-p (cancel))))))
        (:busy
         (error 'task-error :tool-name "child.update" :code ':unavailable
                            :message "An inspectable execution context is required for a busy child update."))
        (otherwise
         (task-child--hosted-update-result participant reply))))))

(-> task-child--permission-mode (tool-context) (member :ask :auto :sandboxed :full-access))
(defun task-child--permission-mode (context)
  "Return this channel's live permission mode, with a saved-mode fallback."
  (declare (special *active-application*))
  (let* ((configuration (tool-context-configuration context))
         (conversation  (tool-context-conversation context))
         (origin        (and (typep *active-application* 'application)
                             *active-application*))
         (server        (or (and origin (application-world-server origin)) (world-server-local configuration))))
    (labels ((owner (identifier)
               "Return the application hosting IDENTIFIER, or NIL."
               (if (and origin (equal identifier (conversation-identifier (application-conversation origin))))
                   origin
                   (when server
                     (when-let ((host (world-server--find-host server identifier)))
                       (world-host-application host))))))
      (let ((application (owner (conversation-identifier conversation))))
        (or (and application (application-permission-mode application))
            (permissions-channel-mode configuration (conversation-pathname conversation)
                                      (conversation-created-at conversation))
            ':ask)))))

(-> task-child--validate-update (json-object (option function)) (option keyword))
(defun task-child--validate-update (arguments permission-mode-function)
  "Validate update options. Check permission authority when given PERMISSION-MODE-FUNCTION."
  (task--validate-tool-arguments arguments
                                 '("child" "compact" "model" "effort" "permissions")
                                 "child.update")
  (tool-boolean-argument arguments "compact" :tool-name "child.update")
  (dolist (key '("model" "effort"))
    (multiple-value-bind (value present-p) (gethash key arguments)
      (when (and present-p (not (non-empty-string-p value)))
        (error 'task-error :tool-name "child.update"
                           :message   (format nil "~A must be a non-empty string." key)))))
  (multiple-value-bind (value present-p) (gethash "permissions" arguments)
    (when present-p
      (let* ((modes       '(("ask" . :ask) ("auto" . :auto)
                            ("sandboxed" . :sandboxed) ("full-access" . :full-access)))
             (mode        (and (stringp value) (rest (assoc value modes :test #'string=))))
             (parent-mode (when permission-mode-function (funcall permission-mode-function))))
        (unless mode
          (error 'task-error :tool-name "child.update"
                             :message   "permissions must be ask, auto, sandboxed or full-access."))
        (unless (or (null permission-mode-function) (eq parent-mode ':full-access)
                    (eq mode parent-mode)
                    (and (eq parent-mode ':auto) (eq mode ':ask)))
          (error 'task-error :tool-name "child.update" :code ':authority
                             :message (format nil "Cannot grant ~A permissions from a parent with ~(~A~) permissions."
                                              value parent-mode)))
        (when (and permission-mode-function (eq mode ':sandboxed)
                   (not (application--command-sandbox-available-p)))
          (error 'task-error :tool-name "child.update" :code ':authority
                             :message (application--command-sandbox-unavailable-message)))
        mode))))

(-> task-child--updated-configuration (configuration json-object) configuration)
(defun task-child--updated-configuration (configuration arguments)
  "Resolve a child's requested model and effort without changing persistent state."
  (let ((model    (config :model configuration))
        (provider (config :model-provider configuration)))
    (when (gethash "model" arguments)
      (multiple-value-bind (identifier registration)
          (provider-resolve-model (gethash "model" arguments))
        (unless registration
          (error 'task-error :tool-name "child.update"
                             :message   (format nil "Unknown model ~S." (gethash "model" arguments))))
        (setf model identifier
              provider (provider-registration-name registration))))
    (let* ((efforts (configuration--reasoning-efforts-for model provider))
           (effort  (or (gethash "effort" arguments)
                        (and (member (config :reasoning-effort configuration) efforts :test #'string=)
                             (config :reasoning-effort configuration))
                        (find "medium" efforts :test #'string=)
                        (first efforts))))
      (unless (member effort efforts :test #'string=)
        (error 'task-error :tool-name "child.update"
                           :message   (format nil "Model ~A supports these efforts: ~{~A~^, ~}."
                                              model efforts)))
      (configuration-copy configuration :model model :model-provider provider
                                        :reasoning-effort effort))))

(-> task-child--model-selection (configuration) list)
(defun task-child--model-selection (configuration)
  "Return the model, provider and effort selected in CONFIGURATION."
  (list :model (config :model configuration) :model-provider (config :model-provider configuration)
        :reasoning-effort (config :reasoning-effort configuration)))

(-> task-child--save-model-metadata (configuration participant) boolean)
(defun task-child--save-model-metadata (configuration participant)
  "Save the selected model of PARTICIPANT if it changed and return whether it changed."
  (let ((settings (copy-list (participant-settings participant))))
    (loop for (key value) on (task-child--model-selection configuration) by #'cddr
          do (setf (getf settings key) value))
    (unless (equal settings (participant-settings participant))
      (world-participant-update configuration (participant-identifier participant) :settings settings)
      t)))

(-> task-child--apply-hosted-update
    (application json-object function) list)
(defun task-child--apply-hosted-update (application arguments check-authority)
  "Apply settings to the live APPLICATION between turns.

Call CHECK-AUTHORITY to revalidate the parent and return the current child
participant and requested permission mode before changing any setting."
  (multiple-value-bind (participant mode) (funcall check-authority)
    (let ((configuration (application-configuration application))
          (changed       nil))
      (handler-case
          (unwind-protect
               (progn
                 (when (or (gethash "model" arguments) (gethash "effort" arguments))
                   (let* ((updated     (task-child--updated-configuration configuration arguments))
                          (selection-p (not (equal (task-child--model-selection configuration)
                                                   (task-child--model-selection updated)))))
                     (when selection-p
                       (application--install-configuration application updated :persist-channel-model-p t)
                       (push "model/effort" changed))
                     (when (and (task-child--save-model-metadata updated participant) (not selection-p))
                       (push "model metadata" changed))))
                 (when (and mode (not (eq mode (application-permission-mode application))))
                   (application-set-channel-permission-mode application mode :publish-p nil)
                   (push "permissions" changed)))
            (when changed
              (application-refresh-context-meter application)
              (application-clients-publish-state application)))
        (error (condition)
          (error 'task-error :tool-name "child.update"
                             :message   (format nil "Update of @~A failed~@[ after changing ~{~A~^, ~}~].~@[ ~A~]"
                                                (participant-name participant) (reverse changed)
                                                (and (typep condition 'task-error)
                                                     (autolith-error-message condition))))))
      (nreverse changed))))

(-> task-child--apply-update (child-tool tool-context &key (:channel string) (:participant participant) (:arguments json-object) (:mode (option keyword))) list)
(defun task-child--apply-update (tool context &key channel participant arguments mode)
  "Apply validated options under the child's lease and report any completed changes."
  (let* ((conversation (conversation-load-by-id (tool-context-configuration context) channel))
         (configuration
           (application--configuration-for-conversation
            (configuration-copy (tool-context-configuration context)
                                :model-selection-override-p nil)
            conversation))
         (updated      (task-child--updated-configuration configuration arguments))
         (selection-changed-p
           (not (equal (task-child--model-selection configuration)
                       (task-child--model-selection updated))))
         (changed      nil))
    (handler-case
        (progn
          (when (eq (gethash "compact" arguments) t)
            (agent-compact-conversation (task-child--agent tool context channel)
                                        (make-instance 'agent-observer))
            (push "history" changed)
            (setf conversation
                  (conversation-load-by-id (tool-context-configuration context) channel)))
          (when selection-changed-p
            (conversation-set-model-selection conversation (config :model updated)
                                              (config :reasoning-effort updated)
                                              :provider (config :model-provider updated))
            (push "model/effort" changed))
          (when (and (or (gethash "model" arguments) (gethash "effort" arguments))
                     (task-child--save-model-metadata updated participant)
                     (not selection-changed-p))
            (push "model metadata" changed))
          (when (and mode
                     (not (eq mode
                              (permissions-channel-mode
                               (tool-context-configuration context)
                               (conversation-pathname conversation)
                               (conversation-created-at conversation)))))
            (permissions-save-channel-mode (tool-context-configuration context)
                                           (conversation-pathname conversation)
                                           (conversation-created-at conversation)
                                           :mode mode)
            (push "permissions" changed))
          (nreverse changed))
      (error (condition)
        (error 'task-error :tool-name "child.update"
                           :message   (format nil "Update of @~A failed~@[ after changing ~{~A~^, ~}~]: ~A"
                                              (participant-name participant) (reverse changed)
                                              condition))))))
