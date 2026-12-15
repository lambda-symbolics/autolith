(in-package #:autolith)

(-> application-client--usage-field (t string) (option integer))
(defun application-client--usage-field (usage name)
  "Return the counter NAME if it fits a native frame, or NIL if unavailable."
  (let ((value (conversation--usage-field usage name)))
    (when (world-frame-rational-p value) value)))

(-> application-client--usage (application list) list)
(defun application-client--usage (application usage)
  "Return request counters and the latest runtime context estimate, window and compaction threshold."
  (let* ((conversation  (application-conversation application))
         (cached-usage  (with-recursive-lock-held ((conversation-append-lock conversation))
                          (conversation-prompt-cache-usage conversation)))
         (input         (application-client--usage-field (or usage cached-usage) "input_tokens"))
         (configuration (application-configuration application))
         (window        (and (configuration-model-selected-p configuration) (not (conversation-inbox-p conversation))
                             (config :context-window configuration)))
         (estimate      (and window (application-context-estimate-cache application)))
         (used          (second estimate)))
    (list :input              input
          :output             (application-client--usage-field usage "output_tokens")
          :cached             (application-client--usage-field (or usage cached-usage) "cached_input_tokens")
          :context-used       (when (world-frame-rational-p used) used)
          :context-limit      (when (world-frame-rational-p window) window)
          :compaction-limit   (when (world-frame-rational-p window) (configuration-compaction-token-limit configuration))
          :context-measured-p (and (world-frame-rational-p used) (third estimate)))))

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
      (list :objective     (getf goal :objective)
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

(-> application-client--pending-locked (application-input-controller) list)
(defun application-client--pending-locked (controller)
  "Capture counts and editable submissions in FIFO order under the controller lock."
  (list* :active-submission-id
         (getf (application-input-controller--work-submission (application-input-controller-active-work controller)) :id)
         :entries
         (loop for queue in (list (application-input-controller-work-items controller)
                                  (application-input-controller-steering-items controller))
               for status in '(:queued :steering)
               nconc (loop for index below (deque-count queue)
                           for item = (deque-ref queue index)
                           for work = (if (eq status ':steering) (application-input-controller--steering-work item) item)
                           for id = (getf (application-input-controller--work-submission work) :id)
                           when (and id (input-work-editable-p work))
                             collect (list :submission-id id :status status
                                           :preview (user-message-input-text (second work)))))
         (application-input-controller--pending-input-counts-locked controller)))

(-> application-client--route-pending (client-hub t list) list)
(defun application-client--route-pending (hub route pending)
  "Return counts and private submission details in the writable scope of ROUTE."
  (let ((scope                (and route (not (world-mux-route-watches-p route)) (application-client--route-scope route)))
        (active-submission-id (getf pending :active-submission-id))
        (copy                 (copy-list pending)))
    (setf (getf copy :active-submission-id)
          (when (and scope active-submission-id
                     (equal scope (getf (gethash active-submission-id (client-hub-submissions hub)) :scope)))
            active-submission-id)
          (getf copy :entries)
          (when scope
            (loop for entry in (getf pending :entries)
                  for owner = (gethash (getf entry :submission-id) (client-hub-submissions hub))
                  when (equal scope (getf owner :scope))
                    collect entry)))
    copy))

(-> application-client-pending-input (application &key (:recall-route t)) list)
(defun application-client-pending-input (application &key recall-route)
  "Return current queue counts and editable entries for RECALL-ROUTE."
  (let* ((controller (application-input-controller application))
         (hub        (application-client-hub application))
         (pending    (if controller
                         (with-lock-held ((application-input-controller-lock controller))
                           (application-client--pending-locked controller))
                         (list :queued 0 :steering 0 :applying 0 :active-submission-id nil))))
    (with-lock-held ((client-hub-lock hub))
      (application-client--route-pending hub recall-route pending))))

(-> application-client--pending-publication-current-p (application list) boolean)
(defun application-client--pending-publication-current-p (application publication)
  "Check the controller identity and latest pending generation without acquiring locks."
  (let ((controller (application-input-controller application)))
    (and publication controller (eq controller (first publication))
         (>= (second publication) (application-input-controller-published-pending-generation controller)))))

(-> application-client--compact-pending (list string) list)
(defun application-client--compact-pending (pending publication)
  "Return counts, owned lane totals and the first three short previews in each lane."
  (let ((copy           (copy-list pending))
        (entries        nil)
        (queued-count   0)
        (steering-count 0))
    (dolist (entry (getf pending :entries))
      (let* ((status (getf entry :status))
             (index  (ecase status
                       (:queued
                        (incf queued-count))
                       (:steering
                        (incf steering-count)))))
        (when (<= index 3)
          (let* ((text (getf entry :preview))
                 (end  (min 128 (length text))))
            (push (list :submission-id      (getf entry :submission-id)
                        :status             status
                        :preview            (subseq text 0 end)
                        :preview-complete-p (= end (length text)))
                  entries)))))
    (setf (getf copy :entries)        (nreverse entries)
          (getf copy :publication)    publication
          (getf copy :entry-counts)   (list :queued queued-count :steering steering-count)
          (getf copy :entries-more-p) (or (> queued-count 3) (> steering-count 3)))
    copy))

(-> application-client--compact-pending-locked (application t) list)
(defun application-client--compact-pending-locked (application route)
  "Return compact pending data for ROUTE. Signal :CONFLICT for publication lag."
  (let* ((hub         (application-client-hub application))
         (publication (client-hub-pending-input-publication hub)))
    (unless (and (application-client--pending-publication-current-p application publication)
                 (stringp (fourth publication)))
      (world-mux-reject ':conflict "Pending input publication is stale. Retry the request."))
    (application-client--compact-pending
     (application-client--route-pending hub route (third publication)) (fourth publication))))

(-> application-client--pending-page-result (list string &key (:input-id (option string))
                                                            (:offset (integer 0)) (:limit (integer 1))) list)
(defun application-client--pending-page-result (entries publication &key input-id offset limit)
  "Return one FIFO metadata page or an exact character range from detached ENTRIES."
  (if input-id
      (let* ((entry (find input-id entries :test #'equal :key (lambda (entry) (getf entry :submission-id))))
             (text  (getf entry :preview)))
        (unless entry
          (world-mux-reject ':not-found "No pending work matches the requested input."))
        (when (> offset (length text))
          (world-mux-reject ':invalid-arguments "The text offset exceeds the input length."))
        (let ((end (min (length text) (+ offset limit))))
          (list :publication publication :input-id input-id :offset offset :end end
                :characters (length text) :text (subseq text offset end)
                :next-offset (when (< end (length text)) end))))
      (let* ((count (length entries))
             (start (min offset count))
             (end   (min count (+ start limit))))
        (list :publication publication :offset start :total count
              :entries     (loop for entry in (subseq entries start end)
                                 collect (list :submission-id (getf entry :submission-id)
                                               :status        (getf entry :status)
                                               :characters    (length (getf entry :preview))))
              :next-offset (when (< end count) end)))))

(-> application-client-pending-page (application list &key (:request-id (option (integer 1 #xffffffffffffffff)))) list)
(defun application-client-pending-page (application fields &key request-id)
  "Read owned pending metadata or text from one accepted publication without changing a queue."
  (application-client--check-fields fields '(:publication :input-id :offset :limit))
  (let* ((publication (getf fields :publication))
         (input-id    (getf fields :input-id))
         (offset      (getf fields :offset 0))
         (limit       (getf fields :limit (if input-id 4096 64)))
         (route       *application-client-route*)
         (hub         (application-client-hub application)))
    (unless (and (non-empty-string-p publication) (<= (length publication) 128)
                 (or (null input-id) (non-empty-string-p input-id))
                 (typep offset '(unsigned-byte 64))
                 (typep limit '(integer 1 #xffffffffffffffff)) (or input-id (<= limit 64)))
      (world-mux-reject ':invalid-arguments "Supply a publication, a nonnegative offset and a bounded positive limit."))
    (let ((entries
            (with-lock-held ((client-hub-lock hub))
              (unless (and route (not (world-mux-route-watches-p route))
                           (application-client--route-scope route)
                           (member route (client-hub-routes hub))
                           (not (world-mux-route-close-reason route)))
                (world-mux-reject ':permission-denied "Attach an input-capable subscription first."))
              (let ((accepted (client-hub-pending-input-publication hub)))
                (unless (and (application-client--pending-publication-current-p application accepted)
                             (equal publication (fourth accepted)))
                  (world-mux-reject ':conflict "Pending input publication is stale. Retry the request."))
                (if input-id
                    (progn
                      (unless (equal (application-client--route-scope route)
                                     (getf (gethash input-id (client-hub-submissions hub)) :scope))
                        (world-mux-reject ':not-found "No pending work matches the requested input."))
                      (getf (third accepted) :entries))
                    (getf (application-client--route-pending hub route (third accepted)) :entries))))))
      (when input-id
        ;; Ownership was checked under the hub lock. Search the detached publication outside it.
        (setf entries (list (or (find input-id entries :test #'equal
                                      :key                   (lambda (entry) (getf entry :submission-id)))
                               (world-mux-reject ':not-found "No pending work matches the requested input.")))
              limit   (min limit (max 1 (world-frame--octet-limit)))))
      (loop
        (let ((result (application-client--pending-page-result
                       entries publication :input-id input-id :offset offset :limit limit)))
          (handler-case
              (progn
                (world-frame-size (list :reply :id (or request-id #xffffffffffffffff) :result result))
                (return result))
            (world-frame-error (condition)
              (unless (and (> limit 1) (member (world-frame-error-reason condition) '(:size :structure)))
                (world-mux-reject ':frame-limit "The pending input page exceeds the physical frame limits."))
              (setf limit (max 1 (floor limit 2))))))))))

(-> application-client--activity-label ((option string) &optional string) (option string))
(defun application-client--activity-label (text &optional fallback)
  "Return a sanitized single-line activity label, or FALLBACK if absent."
  (let ((label (when text (sanitize-text text :single-line-p t))))
    (if (non-empty-string-p label)
        label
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
       (let* ((tool  (application-client--activity-label (getf row :tool) "tool"))
              (label (application-client--activity-label (getf row :public-description) tool)))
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
  "Return the job and child channel activities."
  (let* ((orchestrator (application-task-presentation-orchestrator application))
         (jobs         (and orchestrator (application--live-job-activities application orchestrator)))
         (children     (application-world-child-activities application)))
    (loop for rows in (list jobs children)
          for kind in '(:job :child)
          nconc (loop for row in rows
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

(defmethod (setf application-tool-registry) :after ((registry tool-registry) (application application))
  "Invalidate operation completions when APPLICATION adopts a different registry."
  (extension-registry--advance-generation))

(-> application-client--completion-revision (application) string)
(defun application-client--completion-revision (application)
  "Identify the registry generation and whether APPLICATION can offer web.run."
  (let ((provider (and (slot-boundp application 'provider) (application-provider application))))
    (format nil "~D~:[-~;+~]" *extension-registry-generation*
            (and provider (provider-standalone-web-search-endpoint provider)))))

(-> application-client-state (application &key (:interactions list) (:usage list) (:pending-input list)) list)
(defun application-client-state (application &key interactions pending-input
                                                (usage (client-hub-usage (application-client-hub application))))
  "Return channel state fields. Include :PENDING-INPUT if PENDING-INPUT is non-NIL."
  (let ((configuration (application-configuration application))
        (activity      (application-activity application))
        (controller    (application-input-controller application)))
    (multiple-value-bind (turn-state turn-token)
        (application-input-controller-turn-observation controller)
      (let ((state (list* :workspace          (namestring (config :working-directory configuration))
                          :activity           (application-client--activity-label (first activity))
                          :elapsed-ms         (when activity (task--milliseconds-between (second activity) (get-internal-real-time)))
                          :worked-seconds     (third activity)
                          :keybinds           (application-client--keybinds application configuration)
                          :terminal-theme     (symbol-name (config :terminal-theme configuration))
                          :compacting-p       (application-compacting-p application)
                          :annealing-progress (annealing-progress-running-snapshot configuration)
                          :provider           (config :model-provider configuration)
                          :permission-mode    (application-permission-mode application)
                          :permission-modes   (application-client-permission-modes)
                          :turn-state         turn-state
                          :turn-token         turn-token
                          :turn-exit-status   (when (and controller (eq turn-state ':idle))
                                                (application-input-controller-turn-exit-status controller))
                          :usage              (application-client--usage application usage)
                          :live-job-count     (application-client-live-job-count application)
                          :goal               (application-client--goal application)
                          :plan               (application-client--plan configuration)
                          :activities         (application-client--activities application)
                          :interactions       interactions
                          (application-status-state application))))
        (setf (getf state :completion-revision) (application-client--completion-revision application))
        (when pending-input
          (setf (getf state :pending-input) pending-input))
        state))))
