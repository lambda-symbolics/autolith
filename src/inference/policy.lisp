(in-package #:autolith)

;;;; -- Recursive Inference Policies --

(defgeneric rlm-decompose-inference-task (policy task views budget)
  (:documentation
   "Return RLM-MAP subtask plists for TASK under POLICY, or NIL to run it directly.

Methods are eql-specialized on POLICY keywords so live self
modification can promote decomposition strategies distilled from
successful traces. VIEWS are TASK's materialized context views; each
returned subtask is a (:task ... :context ...) plist and the whole
fan-out runs under TASK's shared BUDGET."))

(defmethod rlm-decompose-inference-task
    ((policy (eql ':direct)) (task string) (views list) (budget rlm-budget))
  "Never decompose: the default policy runs TASK as one frame."
  (declare (ignore task views budget))
  nil)

(defgeneric rlm-synthesize-inference-results
    (policy task results
     &key contract budget capabilities provider configuration source-registry
          activity-callback)
  (:documentation
   "Compose TASK's answer from its RLM-MAP subtask RESULTS under POLICY.

Methods are eql-specialized on POLICY keywords like the decomposition
side. The default synthesis runs one more frame whose views are the
subtask results, so failed subtasks stay visible instead of silently
vanishing. Returns the value and its trace identifier."))

(-> rlm/synthesis-views (list) list)
(defun rlm/synthesis-views (results)
  "Convert RLM-MAP RESULTS into labeled synthesis views."
  (loop for result in results
        for index from 1
        collect
        (list ':label (format nil "subtask ~D" index)
              ':content
              (format nil "Task: ~A~%~A"
                      (getf result ':task)
                      (cond
                        ((getf result ':error)
                         (format nil "Failed: ~A" (getf result ':error)))
                        ((stringp (getf result ':value))
                         (getf result ':value))
                        (t
                         (rlm/result-sexp (getf result ':value))))))))

(-> rlm/phase-activity-callback ((option function) string) (option function))
(defun rlm/phase-activity-callback (callback phase)
  "Prefix compact progress with a content-free policy PHASE."
  (when callback
    (lambda (activity)
      (rlm/note-activity
       callback (bounded-string (format nil "~A · ~A" phase activity) :limit 160)))))

(defmethod rlm-synthesize-inference-results
    ((policy t) (task string) (results list)
     &key contract budget capabilities provider configuration
          source-registry activity-callback)
  "Synthesize by one frame reading every subtask result as a view.

This default applies to every policy, so a promoted strategy may
override decomposition alone and inherit the synthesis frame."
  (infer (format nil
                 "Subtask results are attached as views. Compose the answer to this task from them: ~A"
                 task)
         :context         (rlm/synthesis-views results)
         :contract        contract
         :budget          budget
         :capabilities    capabilities
         :provider        provider
         :configuration   configuration
         :source-registry source-registry
         :activity-callback
         (rlm/phase-activity-callback activity-callback "synthesis")))

(-> rlm-run
    (string &key (:policy keyword)
                 (:context list)
                 (:contract t)
                 (:budget (option rlm-budget))
                 (:capabilities (option keyword))
                 (:model (option string))
                 (:effort (option string))
                 (:provider (option model-provider))
                 (:configuration (option configuration))
                 (:source-registry (option tool-registry))
                 (:concurrency (integer 1))
                 (:activity-callback (option function)))
    (values t string (integer 0)))
(defun rlm-run
    (task &key (policy ':direct) context contract budget capabilities model
               effort provider configuration source-registry
               (concurrency *rlm-map-default-concurrency*) activity-callback)
  "Run TASK under POLICY: decompose, fan subtasks out, and synthesize.

When POLICY declines to decompose, TASK runs as one inference frame.
Otherwise the subtasks run as text frames through RLM-MAP and the
policy's synthesis composes the final answer under CONTRACT, all
sharing one BUDGET subtree. The third value is the settled billable
token spend across the subtasks and the synthesis."
  (multiple-value-bind (provider configuration)
      (rlm/resolve-environment :model model :effort effort
                                :provider      provider
                                :configuration configuration)
    (let* ((views  (rlm-views-materialize context))
           (budget (or budget (rlm-budget-create)))
           (subtasks
             (rlm-decompose-inference-task policy task views budget)))
      (if (null subtasks)
          (infer task
                 :context         views
                 :contract        contract
                 :budget          budget
                 :capabilities    capabilities
                 :provider        provider
                 :configuration   configuration
                 :source-registry source-registry
                 :activity-callback
                 (rlm/phase-activity-callback activity-callback "direct"))
          (let* ((results
                   (rlm-map subtasks
                            :budget          budget
                            :capabilities    capabilities
                            :provider        provider
                            :configuration   configuration
                            :source-registry source-registry
                            :concurrency     concurrency
                            :activity-callback
                            (rlm/phase-activity-callback activity-callback "map")))
                 (subtask-tokens
                   (loop for result in results
                         sum (or (getf result ':tokens) 0))))
            (multiple-value-bind (value trace-identifier synthesis-tokens)
                (rlm-synthesize-inference-results
                 policy task results
                 :contract          contract
                 :budget            budget
                 :capabilities      capabilities
                 :provider          provider
                 :configuration     configuration
                 :source-registry   source-registry
                 :activity-callback activity-callback)
              (values value
                      trace-identifier
                      (+ subtask-tokens (or synthesis-tokens 0)))))))))
