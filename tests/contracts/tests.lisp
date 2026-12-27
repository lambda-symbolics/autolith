(in-package #:autolith)

;;;; -- Contract Matching --

(-> test-contract-repeated-variables () null)
(defun test-contract-repeated-variables ()
  "Test that contract conditions match JSON values at argument keys and dotted paths."
  (with-test-configuration (configuration)
    (contract-tests--define-ready configuration)
    (knowledge-define-contract configuration :id "same-target" :tool "resource.read"
                               :when     (json-object "source" "?x" "target" "?x")
                               :observes (gethash "observes" (contract-tests--operation "report-42")))
    (dolist (values (list (list "a" "b" nil)
                         (list "a" "a" t)
                         (list "A" "a" nil)
                         (list (vector (json-object "id" "a"))
                               (vector (json-object "id" "a")) t)
                         (list (json-object "id" "a") (json-object "id" "b") nil)
                         (list nil nil t)
                         (list 1 1.0 t)))
      (destructuring-bind (source target expected) values
        (let ((matches (knowledge-contracts-for-call
                        configuration "resource.read"
                        (json-object "source" source "target" target))))
          (test-assert (eq expected (not (null matches)))
                       "repeated variables compare actual JSON values")
          (test-assert (eq expected
                           (not (null (knowledge-contract-record
                                       configuration matches
                                       :arguments (json-object "source" source "target" target)
                                       :result    (make-instance 'tool-result
                                                                 :content   "read succeeded"
                                                                 :success-p t)
                                       :tool      "resource.read"))))
                       "only unified arguments produce observation claims"))))
    (test-assert (null (knowledge-contracts-for-call
                        configuration "resource.read" (json-object "source" "a")))
                 "a missing repeated argument cannot match")
    (knowledge-define-contract configuration :id "same-report" :tool "procedure.run"
                               :when (json-object "id" "check-report"
                                                  "arguments.source" "?x"
                                                  "arguments.target" "?x"
                                                  "arguments.confirmation" nil))
    (dolist (row '(("{\"source\":\"a\",\"target\":\"a\",\"confirmation\":null}" t)
                   ("{\"source\":\"a\",\"target\":\"b\",\"confirmation\":null}" nil)
                   ("{\"source\":\"a\",\"target\":\"a\"}" nil)
                   ("{\"source\":\"a\",\"confirmation\":null}" nil)
                   ("{\"source\":\"a\",\"target\":\"a\",\"confirmation\":false}" nil)
                   ("{\"source\":null,\"target\":null,\"confirmation\":null}" t)))
      (destructuring-bind (input expected) row
        (let* ((arguments (json-object "id" "check-report" "arguments" (json-decode input)))
               (matches   (knowledge-contracts-for-call configuration "procedure.run" arguments)))
          (test-assert (eq expected (not (null matches)))
                       (format nil "Expected match ~S for procedure arguments ~A." expected input)))))
    (test-assert
     (null (knowledge-contracts-for-call
            configuration "procedure.run"
            (json-object "id" "check-report" "arguments.target" "b"
                         "arguments" (json-object "source" "a" "target" "a" "confirmation" nil))))
     "An exact key takes precedence over a dotted path."))
  nil)

(-> test-contract-json-value-semantics () null)
(defun test-contract-json-value-semantics ()
  "Test that contract references select the argument or result root. Test that observations use native data without text decoding."
  (let ((arguments (json-object "items" (vector (json-object "value" "argument"))))
        (result    (json-object "items" (vector (json-object "value" "result")))))
    (test-assert
     (and (equal '("argument" t)
                 (multiple-value-list (knowledge--reference-value "$arg.items.0.value" arguments result)))
          (equal '("result" t)
                 (multiple-value-list (knowledge--reference-value "$result.items.0.value" arguments result))))
     "Contract references select the argument or result root."))
  (with-test-configuration (configuration)
    (contract-tests--define-ready configuration)
    (knowledge-define-contract
     configuration :id "native-result" :tool "resource.read"
     :observes (vector (json-object "predicate" "report.ready"
                                   "arguments" (vector "$result.value"))))
    (let* ((arguments (json-object))
           (matches   (knowledge-contracts-for-call configuration "resource.read" arguments))
           (value     (json-object "value" "report-native"))
           (content   (json-encode value))
           (result    (tool-success content :native-value value :native-present-p t))
           (decode    (symbol-function 'json-decode)))
      (test-call-with-function-replacements
       (list (list 'json-decode
                   (lambda (source &rest options)
                     (when (string= source content)
                       (error "Native contract output was decoded again."))
                     (apply decode source options))))
       (lambda ()
         (multiple-value-bind (claims errors)
             (knowledge-contract-record configuration matches :arguments arguments
                                                              :result result :tool "resource.read")
           (test-assert (and (= (length claims) 1) (null errors))
                        "Contract observations consume delivered native data without reparsing."))))))
  nil)


;;;; -- Contract Definitions --

(-> contract-tests--define-ready (configuration) null)
(defun contract-tests--define-ready (configuration)
  "Define a report readiness predicate for contract tests."
  (knowledge-define-schema configuration
                           (knowledge-make-schema
                            :predicate "report.ready"
                            :arguments '((:name "report" :type :entity))))
  nil)

(-> contract-tests--operation (string &key (:accepts vector)) hash-table)
(defun contract-tests--operation (report &key (accepts #()))
  "Return a resource contract mapping every successful read to REPORT readiness."
  (json-object "op" "contract-define" "id" "report-read" "tool" "resource.read"
               "observes" (vector (json-object "predicate" "report.ready"
                                               "arguments" (vector report)))
               "accepts" accepts))

(-> contract-tests--entry (configuration) list)
(defun contract-tests--entry (configuration)
  "Return this workspace's report-read contract entry."
  (gethash (list ':workspace (knowledge--workspace configuration) "report-read")
           (knowledge-base-contracts-table (knowledge-base-read configuration))))

(-> contract-tests--records (configuration) list)
(defun contract-tests--records (configuration)
  "Return the logical records in the fact ledger of CONFIGURATION."
  (let ((records nil))
    (knowledge--map-log-records (configuration-fact-path configuration)
                                (lambda (record) (push record records)))
    (nreverse records)))

(-> test-contract-record-duplicate-properties () null)
(defun test-contract-record-duplicate-properties ()
  "Test that contract records with duplicate properties are rejected."
  (with-test-configuration (configuration)
    (contract-tests--define-ready configuration)
    (knowledge-define-contract configuration :id "report-read" :tool "resource.read"
                               :observes (gethash "observes" (contract-tests--operation "report-42")))
    (let* ((record                (first (last (contract-tests--records configuration))))
           (duplicate-scope       (append (list :contract-defined :scope ':global) (rest record)))
           (duplicate-tool        (copy-tree record))
           (duplicate-observation (copy-tree record)))
      (setf (getf (rest duplicate-tool) :contract)
            (append (list :contract :tool "resource.read")
                    (rest (getf (rest record) :contract))))
      (let ((contract (getf (rest duplicate-observation) :contract)))
        (setf (getf (rest contract) :observes)
              (list (append (list :predicate "report.ready")
                            (first (getf (rest contract) :observes))))))
      (dolist (duplicate (list duplicate-scope duplicate-tool duplicate-observation))
        (test-assert (not (knowledge--record-valid-p duplicate))
                     "duplicate properties fail record validation"))))
  nil)

(-> test-contract-resource-definitions () null)
(defun test-contract-resource-definitions ()
  "Test that contracts are defined, replaced and retired through resource edits."
  (with-test-configuration (configuration)
    (contract-tests--define-ready configuration)
    (let* ((registry (make-default-tool-registry))
           (context  (make-instance 'tool-context :configuration configuration :worker nil
                                                  :conversation (conversation-create configuration))))
      (labels ((edit (operation)
                 "Apply OPERATION to fact:relevant."
                 (test-assert (tool-result-success-p
                               (test-resource-call
                                registry context
                                :namespace "resource"
                                :name      "edit"
                                :arguments (list "uri" "fact:relevant" "operations" (vector operation))))
                              "the contract edit succeeds"))

               (observed-reports ()
                 "Return the reports in the contracts that match a read."
                 (loop for (contract) in (knowledge-contracts-for-call
                                          configuration "resource.read" (json-object "uri" "workspace:report.txt"))
                       append (loop for observation in (getf (rest contract) :observes)
                                    append (getf observation :arguments))))

               (version ()
                 "Return the version of the stored contract."
                 (getf (contract-tests--entry configuration) :contract-version)))
        (loop for (report version) in '(("report-42" 1) ("report-42" 1) ("report-43" 2))
              do (edit (contract-tests--operation report))
                 (test-assert (and (equal (observed-reports) (list report)) (= (version) version))
                              "a changed definition replaces the contract and increases the version"))
        (edit (json-object "op" "contract-retire" "id" "report-read"))
        (test-assert (and (null (observed-reports)) (null (contract-tests--entry configuration)))
                     "a retired contract matches no calls")
        (edit (contract-tests--operation "report-43"))
        (test-assert (= (version) 3) "a contract that is defined again has a new version"))))
  nil)

(-> test-contract-replacement-replay () null)
(defun test-contract-replacement-replay ()
  "Test that conditions with array values are compared by content after a replay."
  (with-test-configuration (configuration)
    (let ((pathname (configuration-fact-path configuration)))
      (loop for (targets expected) in '((#("Report" 1) 1) (#("Report" 1) 1) (#("report" 1) 2) (#("report" 1.0) 3))
            do (knowledge-define-contract configuration :id "report-read" :tool "resource.read"
                                                        :when (json-object "targets" (copy-seq targets)))
               (remhash (namestring pathname) *knowledge-base-cache*)
               (test-assert (= expected (getf (contract-tests--entry configuration) :contract-version))
                            "only a different condition increases the version"))))
  nil)

(-> test-contract-unreadable-log () null)
(defun test-contract-unreadable-log ()
  "Test that tools run if the contracts cannot be read."
  (with-test-configuration (configuration)
    (let ((registry (make-default-tool-registry))
          (mail     (make-instance 'knowledge-tests--mail-tool
                                   :namespace "mail" :name "send" :description "Send."
                                   :parameters (tool-object-schema (json-object) nil)))
          (context  (make-instance 'tool-context :configuration configuration :worker nil)))
      (tool-registry-register registry mail)
      (knowledge-define-contract configuration :id "send" :tool "mail.send")
      (sexp-store:log-append (configuration-fact-path configuration)
                             '(:contract-defined :version 1 :contract nil)
                             :repair-tail-p nil)
      (test-assert (handler-case (progn (knowledge-base-read configuration) nil)
                     (knowledge-error () t))
                   "the log with a malformed contract cannot be read")
      (test-assert (and (tool-result-success-p
                         (test-resource-call registry context :namespace "mail" :name "send" :arguments nil))
                        (= 1 (knowledge-tests--mail-tool-calls mail)))
                   "the tool runs without the contracts")))
  nil)
