(in-package #:autolith)

;;;; -- Client Job Queries --

(-> application-client--job-orchestrator (application) task-orchestrator)
(defun application-client--job-orchestrator (application)
  "Return the task orchestrator for APPLICATION."
  (or (application--task-orchestrator application)
      (error 'application-client-unavailable :reason "The task runtime is unavailable.")))

(-> application-client--job-usage (t) list)
(defun application-client--job-usage (usage)
  "Project numeric counters as native values."
  (when (and usage
             (or (hash-table-p usage)
                 (and (proper-list-p usage) (every #'consp usage))))
    (list :input  (application-client--usage-field usage "input_tokens")
          :output (application-client--usage-field usage "output_tokens")
          :cached (application-client--usage-field usage "cached_input_tokens"))))

(-> application-client--job-artifacts (list) list)
(defun application-client--job-artifacts (record)
  "Return the conversation path, result path and shell log references from RECORD."
  (list :conversation (when-let ((path (getf record :conversation-file))) (namestring path))
        :result       (when-let ((path (getf record :artifact-path))) (namestring path))
        :shell-logs   (getf record :shell-log-references)))

(-> application-client--job-row (session-job) list)
(defun application-client--job-row (job)
  "Return the native fields of the row for JOB."
  (let* ((snapshot (session-job-snapshot job))
         (progress (getf snapshot :progress)))
    (list :id              (getf snapshot :job-id)
          :parent-id       (getf snapshot :parent-id)
          :role            (or (getf snapshot :agent) (getf snapshot :tool))
          :state           (getf snapshot :state)
          :elapsed-seconds (and (getf progress :duration-ms)
                                (floor (getf progress :duration-ms) 1000))
          :usage           (application-client--job-usage (getf progress :usage))
          :artifacts       (application-client--job-artifacts (getf snapshot :result))
          :activity        (or (getf progress :current-tool)
                               (getf (session-job-live-activity job) :description)))))

(-> application-client-jobs (application &key (:cursor (option integer)) (:limit (option integer))) list)
(defun application-client-jobs (application &key cursor limit)
  "Return owned jobs in stable order with bounded offset paging."
  (let ((limit  (or limit 100))
        (offset (or cursor 0)))
    (unless (and (<= 0 offset) (<= 1 limit 200))
      (world-mux-reject ':invalid-arguments "Invalid jobs page bounds."))
    (let* ((jobs  (task-orchestrator-list-visible-jobs
                   (application-client--job-orchestrator application)
                   (application-agent application)))
           (start (min offset (length jobs)))
           (end   (min (+ start limit) (length jobs))))
      (list :items       (mapcar #'application-client--job-row (subseq jobs start end))
            :next-cursor (and (< end (length jobs)) end)))))

(-> application-client-job-cancel (application &key (:job-id (option string))) list)
(defun application-client-job-cancel (application &key job-id)
  "Request cancellation of the owned live job and the retained descendants of that job."
  (multiple-value-bind (snapshot job)
      (task-query-job (application-client--job-orchestrator application)
                      (application-agent application)
                      :identifier job-id :execution-alias-p nil)
    (unless snapshot
      (world-mux-reject ':not-found "No visible job has that identifier."))
    (unless job
      (world-mux-reject ':conflict "The job is no longer live."))
    (multiple-value-bind (accepted descendants) (session-job-cancel job ':user)
      (list :accepted       (not (null accepted))
            :state          (getf (session-job-snapshot job) :state)
            :descendant-ids descendants))))
