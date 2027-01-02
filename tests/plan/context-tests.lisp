(in-package #:autolith)

;;;; -- Authoritative Plan Context --

(-> test-plan-state-context-projects-current-plan () null)
(defun test-plan-state-context-projects-current-plan ()
  "Project the durable plan with its current revision and complete evidence."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration :identifier "plan-context"))
           (request      (make-instance 'request-context
                                        :configuration   configuration
                                        :conversation    conversation
                                        :tool-namespaces #())))
      (plan-update configuration
                    (list (list :text "inspect the queue" :status "pending"
                                :requires '((queue :open))))
                    :explanation "Release evidence.")
      (let* ((plan         (plan-load configuration))
             (contribution (plan-state-context request))
             (instruction  (context-contribution-instruction contribution)))
        (test-assert contribution "the active plan contributor is present")
        (test-assert (= (context-contribution-priority contribution) 1000)
                     "the active plan is mandatory high-priority context")
        (test-assert (search (namestring (plan/pathname configuration)) instruction)
                     "the contribution identifies its authoritative resource")
        (test-assert (search (princ-to-string (workspace-plan-updated-at plan)) instruction)
                     "the contribution identifies the exact plan revision")
        (test-assert (search "inspect the queue" instruction)
                     "the contribution includes the current plan steps")
        (test-assert (search "queue" instruction)
                     "the contribution includes durable step evidence"))))
  nil)

(-> test-plan-state-context-omits-missing-plan () null)
(defun test-plan-state-context-omits-missing-plan ()
  "Avoid contributing redundant context when no durable plan exists."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration :identifier "plan-absent"))
           (request      (make-instance 'request-context
                                        :configuration   configuration
                                        :conversation    conversation
                                        :tool-namespaces #())))
      (test-assert (null (plan-state-context request))
                   "no active-plan contribution is emitted without a plan")))
  nil)

(-> test-plan-state-context-rebuilds-requirements-and-receipts () null)
(defun test-plan-state-context-rebuilds-requirements-and-receipts ()
  "Rebuild all authoritative plan details after a durable replacement."
  (with-test-configuration (configuration)
    (let* ((conversation (conversation-create configuration :identifier "plan-evidence"))
           (request      (make-instance 'request-context
                                        :configuration   configuration
                                        :conversation    conversation
                                        :tool-namespaces #())))
      (plan-update configuration
                    (list (list :text "old step" :status "doing"
                                :requires '((queue :open))
                                :verify   '((queue :claimed))
                                :receipt  '(:worker "old-worker"))))
      (let ((old (context-contribution-instruction (plan-state-context request))))
        (plan-update configuration
                      (list (list :text "new step" :status "pending"
                                  :requires '((queue :closed))
                                  :verify   '((queue :released))
                                  :receipt  '(:worker "new-worker")))
                      :explanation "Current evidence")
        (let ((new (context-contribution-instruction (plan-state-context request))))
          (test-assert (not (equal old new))
                       "a replacement plan produces a new projection")
          (test-assert (and (search "new step" new)
                            (search "queue" new :test #'char-equal)
                            (search "CLOSED" new :test #'char-equal)
                            (search "RELEASED" new :test #'char-equal)
                            (search "new-worker" new)
                            (search "Current evidence" new))
                       "the projection contains current requirements and evidence")
          (test-assert (not (search "old-worker" new))
                       "the projection does not retain the summarized old plan")))))
  nil)

(-> test-plan-verifies-completed-subject () null)
(defun test-plan-verifies-completed-subject ()
  "Check the subject recorded at completion across changes to the knowledge view."
  (with-test-configuration (base root)
    (let ((configuration (configuration-copy base :working-directory root)))
      (dolist (predicate '("item.selected" "item.checked"))
        (knowledge-define-schema configuration
                                 (knowledge-make-schema
                                  :predicate predicate
                                  :arguments '((:name "item" :type :entity)))))
      (let* ((selected (knowledge-tests/said configuration "item.selected" '("a")
                                             :quote "Select a"))
             (steps '((:id "check" :text "Check {?item}" :status "done"
                       :requires (("item.selected" "?item"))
                       :verify ("item.checked" "?item")))))
        (plan-update configuration
                     (plan-tool/receipts steps nil (knowledge-tests/view configuration)))
        (let ((step (first (workspace-plan-steps (plan-load configuration)))))
          (flet ((check () (plan-step-check step (knowledge-tests/view configuration))))
            (test-assert (getf (check) :unverified) "no check has been observed")
            (knowledge-tests/said configuration "item.checked" '("b") :quote "Checked b")
            (test-assert (getf (check) :unverified) "checking b cannot verify a")
            (test-knowledge-retract configuration selected)
            (knowledge-tests/said configuration "item.selected" '("b") :quote "Select b")
            (let ((result (check)))
              (test-assert (and (getf result :changed) (getf result :unverified))
                           "a new selection cannot redirect a completed check"))
            (let ((proof (knowledge-tests/said configuration "item.checked" '("a")
                                               :quote "Checked a")))
              (test-assert (not (getf (check) :unverified)) "checking a verifies a")
              (test-knowledge-retract configuration proof)
              (test-assert (getf (check) :unverified) "withdrawing a leaves only b")))))))
  nil)
