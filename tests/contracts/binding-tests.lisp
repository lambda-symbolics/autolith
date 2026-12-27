(in-package #:autolith)

(-> test-contract-requirement-bindings () null)
(defun test-contract-requirement-bindings ()
  "Test that the values of met requirements are used in effects and observations."
  (with-test-configuration (base root)
    (let* ((configuration (configuration-copy base :working-directory root :knowledge-mode ':active))
           (registry      (make-default-tool-registry :configuration configuration))
           (conversation  (conversation-create configuration))
           (context       (make-instance 'tool-context :configuration configuration :worker nil
                                                       :registry registry :conversation conversation))
           (mail          (make-instance 'knowledge-tests--mail-tool
                                         :namespace "mail" :name "send" :description "Send."
                                         :parameters (tool-object-schema
                                                      (json-object "report" (tool-string-property "Report."))
                                                      '("report")))))
      (tool-registry-register registry mail)
      (dolist (predicate '("report.owner" "report.predicted" "report.observed"))
        (knowledge-define-schema
         configuration (knowledge-make-schema
                        :predicate predicate
                        :arguments '((:name "report" :type :entity)
                                     (:name "owner" :type :entity)))))
      (knowledge-tests--said configuration "report.owner" '("q3" "alice") :quote "Alice owns q3")
      (knowledge-define-schema
       configuration (knowledge-make-schema
                      :predicate "report.owner"
                      :arguments '((:name "report" :type :entity) (:name "owner" :type :entity)))
       :scope ':global)
      (knowledge-assert configuration '("report.owner" "q3" "alice")
                        :scope ':global :basis ':user-assertion
                        :evidence (knowledge-observe :source  '(:user :quote "Alice owns q3 globally")
                                                     :adapter "user/1"))
      (flet ((define-mapping (reference)
               (knowledge-define-contract
                configuration :id "send-owner" :tool "mail.send"
                :when     (json-object "report" "?report")
                :requires #(#("report.owner" "?report" "?owner"))
                :effects  #(#("report.predicted" "?report" "?owner"))
                :observes (vector (json-object "predicate" "report.observed"
                                               "arguments" (vector "?report" reference)))))

             (send ()
               (test-resource-call registry context
                                            :namespace "mail"
                                            :name      "send"
                                            :arguments (list "report" "q3"))))
        (define-mapping "?owner")
        (test-assert (tool-result-success-p (send)) "the requirement-bound observation dispatch succeeds")
        (let ((*knowledge-base-cache* (make-hash-table :test #'equal :synchronized t)))
          (let* ((view      (knowledge-view-current configuration))
                 (observed  (first (view-holds view '("report.observed" "q3" "alice"))))
                 (predicted (first (view-holds view '("report.predicted" "q3" "alice"))))
                 (support   (and observed (first (fact-supports observed))))
                 (evidence  (and support
                                 (knowledge-base-evidence-record
                                  (knowledge-view-base view) (getf support :evidence)))))
            (test-assert (and observed predicted (fact-observed-p observed))
                         "requirement bindings survive in observations and effects after replay")
            (test-assert (= 2 (length (getf (rest (getf evidence :source)) :requirements)))
                         "both facts with the same values are recorded in the evidence")))
        (dolist (reference '("$result.missing" "$result"))
          (define-mapping reference)
          (let ((content (tool-result-content (tool-execute mail context (json-object "report" "q3"))))
                (result  (send)))
            (test-assert (and (tool-result-success-p result)
                              (uiop:string-prefix-p content (tool-result-content result))
                              (> (length (tool-result-content result)) (length content)))
                         "a warning is added to the output of the call if a fact could not be recorded")))
        (knowledge-tests--said configuration "report.owner" '("q3" "bob") :quote "Bob also owns q3")
        (let ((before (knowledge-tests--mail-tool-calls mail)))
          (test-assert (and (tool-result-success-p (send))
                            (= (1+ before) (knowledge-tests--mail-tool-calls mail))
                            (knowledge-contract-check
                             configuration
                             (knowledge-contracts-for-call configuration "mail.send" (json-object "report" "q3"))))
                       "the tool runs if a requirement is met by facts that have different values")))))
  nil)
