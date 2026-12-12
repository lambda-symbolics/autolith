(in-package #:autolith)

(-> application-client--usage-field (t string) (option integer))
(defun application-client--usage-field (usage name)
  "Return the counter NAME if it fits a native frame, or NIL if unavailable."
  (let ((value (conversation--usage-field usage name)))
    (when (world-frame-rational-p value) value)))

(-> application-client--usage (application list) list)
(defun application-client--usage (application usage)
  "Return measured usage and the configured context window."
  (let* ((conversation  (application-conversation application))
         (cached-usage  (with-recursive-lock-held ((conversation-append-lock conversation))
                          (conversation-prompt-cache-usage conversation)))
         (input         (application-client--usage-field (or usage cached-usage) "input_tokens"))
         (configuration (application-configuration application))
         (window        (and (configuration-model-selected-p configuration)
                             (config :context-window configuration))))
    (list :input              input
          :output             (application-client--usage-field usage "output_tokens")
          :cached             (application-client--usage-field (or usage cached-usage) "cached_input_tokens")
          :context-used       input
          :context-limit      (when (world-frame-rational-p window) window)
          :context-measured-p (not (null input)))))

(-> application-client-live-job-count (application) integer)
(defun application-client-live-job-count (application)
  "Count the nonterminal jobs visible to APPLICATION."
  (let ((orchestrator (application--task-orchestrator application)))
    (if orchestrator
        (count-if-not #'job-terminal-p
                      (task-orchestrator-list-visible-jobs
                       orchestrator (application-agent application)))
        0)))

(-> application-client--goal (application) list)
(defun application-client--goal (application)
  "Return the objective and status of the current mission goal."
  (let ((goal (application-goal application)))
    (when (mission-goal-p goal)
      (list :objective     (bounded-string (getf goal :objective) :limit 4096)
            :status        (getf goal :status)
            :kind          ':mission
            :created-at    (getf goal :created-at)
            :continuations (getf goal :continuations 0)))))

(-> application-client--plan (configuration) list)
(defun application-client--plan (configuration)
  "Return the ordered steps of the current workspace plan, or NIL."
  (when-let ((plan (plan-load configuration)))
    (list :explanation (workspace-plan-explanation plan)
          :updated-at  (workspace-plan-updated-at plan)
          :steps       (loop for step in (workspace-plan-steps plan)
                             collect (list :id     (plan-step-identifier step)
                                           :text   (plan-step-text step)
                                           :status (plan-step-status step))))))

(-> application-client--recall-ids (application t) (option hash-table))
(defun application-client--recall-ids (application route)
  "Return the unsettled submission IDs in the scope of an input route, or NIL if none."
  (when-let ((scope (and route (not (world-mux-route-watches-p route)) (application-client--route-scope route))))
    (let ((hub         (application-client-hub application))
          (identifiers (make-hash-table :test #'equal)))
      (with-lock-held ((client-hub-lock hub))
        (maphash (lambda (identifier metadata)
                   (when (equal scope (getf metadata :scope))
                     (setf (gethash identifier identifiers) t)))
                 (client-hub-submissions hub)))
      (when (plusp (hash-table-count identifiers))
        identifiers))))

(-> application-client-pending-input
    (application &key (:recall-route t)) (values list (option application-input-controller) (integer 0)))
(defun application-client-pending-input (application &key (recall-route nil recall-p))
  "Return the pending-input snapshot, the controller and the publication generation.
If RECALL-ROUTE is supplied, list editable entries in the authenticated scope.
Limit each lane to the first 64 matching entries in FIFO order. Counts are channel-wide."
  (let ((controller (application-input-controller application))
        (recall-ids (when recall-p (application-client--recall-ids application recall-route))))
    (if (null controller)
        (values (list :queued 0 :steering 0 :applying 0 :active-submission-id nil :entries nil) nil 0)
        (with-lock-held ((application-input-controller-lock controller))
          (let ((work     (application-input-controller-work-items controller))
                (steering (application-input-controller-steering-items controller)))
            (values
             (nconc (application-input-controller--pending-input-counts-locked controller)
                    (list :active-submission-id
                          (getf (application-input-controller--work-submission
                                 (application-input-controller-active-work controller)) :id)
                          :entries
                          (when (or (not recall-p) recall-ids)
                            (loop for queue in (list work steering)
                                  for status in '(:queued :steering)
                                  nconc (loop with remaining = 64
                                              for index below (if recall-p (deque-count queue) (min (deque-count queue) 64))
                                              for item = (deque-ref queue index)
                                              for entry = (if (eq status ':steering)
                                                              (application-input-controller--steering-work item)
                                                              item)
                                              for identifier = (getf (application-input-controller--work-submission entry) :id)
                                              while (plusp remaining)
                                              when (and identifier
                                                        (or (not recall-p)
                                                            (and (gethash identifier recall-ids)
                                                                 (input-work-editable-p entry))))
                                                collect (list :submission-id identifier :status status)
                                                and do (decf remaining))))))
             controller
             (application-input-controller-publication-generation controller)))))))

(-> application-client--activity-label ((option string) &optional string) (option string))
(defun application-client--activity-label (text &optional fallback)
  "Return a bounded single-line activity label, or FALLBACK if absent."
  (let ((label (when text (sanitize-text text :single-line-p t))))
    (if (non-empty-string-p label)
        (text--bounded-ellipsis label 160)
        fallback)))

(-> application-client--activity-row (list keyword) list)
(defun application-client--activity-row (row kind)
  "Project one live presentation ROW without exposing raw tool arguments."
  (let ((common (list :id          (copy-seq (getf row :id))
                      :kind        kind
                      :state       (getf row :state)
                      :title       (application-client--activity-label (or (getf row :title) (getf row :label)))
                      :index       (getf row :index)
                      :duration-ms (getf row :duration-ms)
                      :detached    (not (null (getf row :detached))))))
    (ecase kind
      (:job
       ;; Ordinary job descriptions may fall back to the full operation input.
       (let* ((name  (getf row :tool))
              (tool  (application-client--activity-label name "tool"))
              (label (cond ((and name (tool-recursive-inference-p name))
                            (application-client--activity-label (getf row :description) tool))
                           ((equal name "shell.run")
                            "shell command")
                           (t
                            tool))))
         (append common (list :tool            tool
                              :description     label
                              :activity-age-ms (getf row :activity-age-ms)))))
      (:child
       (append common
               (list :agent                    (application-client--activity-label (getf row :agent) "child")
                     :assignment               (application-client--activity-label (getf row :assignment) "")
                     :request-count            (getf row :request-count)
                     :current-tool             (application-client--activity-label (getf row :current-tool))
                     :current-tool-duration-ms (getf row :current-tool-duration-ms)
                     :recent-tools             (loop for tool in (getf row :recent-tools)
                                                     repeat *terminal-agent-activity-recent-tool-limit*
                                                     collect (application-client--activity-label tool "tool"))))))))

(-> application-client--activities (application) list)
(defun application-client--activities (application)
  "Return at most 32 job and 32 child channel activities with sampled ages."
  (let* ((orchestrator (application-task-presentation-orchestrator application))
         (jobs         (and orchestrator (application--live-job-activities application orchestrator)))
         (children     (application-world-child-activities application)))
    (loop for rows in (list jobs children)
          for kind in '(:job :child)
          nconc (loop for row in rows repeat 32
                      collect (application-client--activity-row row kind)))))

(-> application-client--activities-equal-p (list list) boolean)
(defun application-client--activities-equal-p (left right)
  "Compare ordered activity projections, ignoring the three sampled elapsed fields."
  (and (= (length left) (length right))
       (every (lambda (left-row right-row)
                (and (= (length left-row) (length right-row))
                     (loop for (left-key left-value) on left-row by #'cddr
                           for (right-key right-value) on right-row by #'cddr
                           always (and (eq left-key right-key)
                                       (or (member left-key '(:duration-ms :current-tool-duration-ms :activity-age-ms))
                                           (equal left-value right-value))))))
              left right)))

(-> application-client--default-keybinds-p (hash-table) boolean)
(defun application-client--default-keybinds-p (table)
  "Return true if TABLE has the same bindings and descriptions as the defaults."
  (and (= (hash-table-count table) (hash-table-count *terminal-keybinds-default*))
       (loop for action being the hash-keys of *terminal-keybinds-default* using (hash-value entry)
             always (multiple-value-bind (current present-p) (gethash action table)
                      (and present-p (equal current entry))))))

(-> application-client--keybinds-snapshot-matches-p (hash-table list) boolean)
(defun application-client--keybinds-snapshot-matches-p (table rows)
  "Compare TABLE to the saved wire ROWS without allocating a new projection."
  (and (= (hash-table-count table) (length rows))
       (loop for (name keys description) in rows
             always (multiple-value-bind (entry present-p) (gethash (find-symbol name :keyword) table)
                      (let ((bound (first entry)))
                        (and present-p (equal (rest entry) description)
                             (if (stringp bound)
                                 (and keys (null (rest keys)) (string= bound (first keys)))
                                 (equal bound keys))))))))

(-> application-client--keybinds (application configuration) (or list (eql :default)))
(defun application-client--keybinds (application configuration)
  "Return the default marker or a detached snapshot of the keybindings."
  (let* ((table (config :keybinds configuration))
         (hub   (application-client-hub application))
         (rows  (client-hub-keybinds-snapshot hub)))
    (cond
      ((application-client--default-keybinds-p table)
       (setf (client-hub-keybinds-snapshot hub) nil)
       ':default)
      ((application-client--keybinds-snapshot-matches-p table rows)
       rows)
      (t
       (setf (client-hub-keybinds-snapshot hub)
             (loop for (action keys description) in (terminal-keybinds-snapshot table)
                   collect (list (symbol-name action)
                                 (mapcar #'copy-seq (terminal-keybinds--labels keys))
                                 (and description (copy-seq description)))))))))

(-> application-client-state (application &key (:interactions list) (:usage list) (:pending-input list)) list)
(defun application-client-state (application &key interactions pending-input
                                                (usage (client-hub-usage (application-client-hub application))))
  "Return channel state fields. Include :PENDING-INPUT if PENDING-INPUT is non-NIL."
  (let ((configuration (application-configuration application))
        (conversation  (application-conversation application))
        (controller    (application-input-controller application)))
    (multiple-value-bind (turn-state turn-token)
        (application-input-controller-turn-observation controller)
      (let ((state (list :workspace        (namestring (config :working-directory configuration))
                         :title            (conversation-title conversation)
                         :inbox-p          (conversation-inbox-p conversation)
                         :keybinds         (application-client--keybinds application configuration)
                         :terminal-theme   (bounded-string (symbol-name (config :terminal-theme configuration)) :limit 64)
                         :compacting-p     (application-compacting-p application)
                         :provider         (config :model-provider configuration)
                         :model            (config :model configuration)
                         :effort           (config :reasoning-effort configuration)
                         :permission-mode  (application-permission-mode application)
                         :permission-modes (application-client-permission-modes)
                         :turn-state       turn-state
                         :turn-token       turn-token
                         :usage            (application-client--usage application usage)
                         :live-job-count   (application-client-live-job-count application)
                         :goal             (application-client--goal application)
                         :plan             (application-client--plan configuration)
                         :activities       (application-client--activities application)
                         :interactions     interactions)))
        (when pending-input
          (setf (getf state :pending-input) pending-input))
        state))))
