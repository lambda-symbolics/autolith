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


;;;; -- Contract Admission --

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

(-> test-contract-resource-admission () null)
(defun test-contract-resource-admission ()
  "Resource edits require authorization for each exact mapping and acceptance policy."
  (with-test-configuration (configuration)
    (contract-tests--define-ready configuration)
    (let* ((registry     (make-default-tool-registry))
           (conversation (conversation-create configuration :identifier "contract-admission"))
           (decision     ':deny)
           (requests     nil)
           (context      (make-instance 'tool-context :configuration configuration :worker nil
                                        :conversation conversation
                                        :command-authorization-function
                                        (lambda (command directory)
                                          (declare (ignore directory))
                                          (push command requests)
                                          decision)))
           (arguments    (json-object "uri" "workspace:report.txt"))
           (result       (make-instance 'tool-result :content "read succeeded" :success-p t)))
      (labels ((propose (operation)
                 "Edit fact:relevant using OPERATION."
                 (test-resource-call
                  registry context
                  :namespace "resource"
                  :name      "edit"
                  :arguments (list "uri" "fact:relevant" "operations" (vector operation))))

               (matches ()
                 "Return runtime contracts for the read."
                 (knowledge-contracts-for-call configuration "resource.read" arguments)))
        (let ((denied (propose (contract-tests--operation "report-42"))))
          (test-assert (and (tool-result-success-p denied)
                            (search "admission was declined" (tool-result-content denied))
                            (null (matches))
                            (null (knowledge-contract-record configuration (matches)
                                                             :arguments arguments
                                                             :result    result
                                                             :tool      "resource.read")))
                       "declined resource contract has no observation or runtime effects"))
        (test-assert (= 0 (hash-table-count
                           (knowledge-base-claims (knowledge-base-read configuration))))
                     "the arbitrary successful read creates no readiness claim")
        (test-assert (and (search "report-42" (first requests))
                          (search ":ACCEPTS" (first requests))
                          (search ":OBSERVES" (first requests)))
                     "authorization covers the complete mapping and acceptance policy")
        (setf decision ':sandboxed)
        (propose (contract-tests--operation "report-42"))
        (test-assert (and (knowledge-contract-admitted-p (contract-tests--entry configuration))
                          (= 1 (length (knowledge-contract-record configuration (matches)
                                                                   :arguments arguments
                                                                   :result    result
                                                                   :tool      "resource.read"))))
                     "the approved exact mapping records its observation")
        (let ((old-matches (matches))
              (count       (length requests)))
          (setf decision ':deny)
          (propose (contract-tests--operation "report-42"))
          (test-assert (= count (length requests))
                       "the unchanged admitted definition does not ask again")
          (propose (contract-tests--operation "report-43"))
          (test-assert (and (= (1+ count) (length requests))
                            (not (knowledge-contract-admitted-p (contract-tests--entry configuration)))
                            (equal old-matches (matches)))
                       "a denied replacement leaves only the previous admitted mapping active")
          (setf decision ':sandboxed)
          (propose (contract-tests--operation "report-43"))
          (test-assert (and (not (null (matches)))
                            (not (equal old-matches (matches)))
                            (null (knowledge-contract-record configuration old-matches
                                                             :arguments arguments
                                                             :result    result
                                                             :tool      "resource.read")))
                       "the separately admitted replacement supersedes the old mapping"))
        (setf decision ':deny)
        (let ((count       (length requests))
              (old-matches (matches)))
          (propose (contract-tests--operation "report-43" :accepts #("model-proposal")))
          (test-assert (and (= (1+ count) (length requests))
                            (equal old-matches (matches))
                            (not (knowledge-contract-admitted-p (contract-tests--entry configuration))))
                       "widening accepts requires a fresh admission"))
        (test-assert (= 3 (getf (contract-tests--entry configuration) :contract-version))
                     "admitting unchanged content does not create a new definition version")
        (knowledge-define-contract configuration :id "report-read" :tool "resource.read"
                                   :requires #(#("report.ready" "missing-report")))
        (fact-knowledge--define-contract context (contract-tests--operation "report-43"))
        (test-assert (knowledge-contract-refusal configuration (matches))
                     "a denied proposal cannot remove previously admitted call requirements")
        (let ((retirement (json-object "op" "contract-retire" "id" "report-read"))
              (version    (getf (contract-tests--entry configuration) :contract-version)))
          (test-assert (and (not (tool-result-success-p (propose retirement)))
                            (search "contract.retire" (first requests))
                            (knowledge-contract-refusal configuration (matches)))
                       "declining retirement preserves the admitted requirements")
          (setf decision ':sandboxed)
          (test-assert (and (tool-result-success-p (propose retirement))
                            (null (matches))
                            (null (contract-tests--entry configuration)))
                       "approved retirement removes the proposal and its admission")
          (setf decision ':deny)
          (propose (contract-tests--operation "report-43"))
          (test-assert (and (> (getf (contract-tests--entry configuration) :contract-version) version)
                            (null (matches)))
                       "redefining a retired contract assigns a fresh version and needs admission")))))
  nil)

(-> test-contract-admission-reload () null)
(defun test-contract-admission-reload ()
  "Persist exact admissions, reject stale approval, and keep legacy definitions inactive."
  (with-test-configuration (configuration)
    (contract-tests--define-ready configuration)
    (knowledge-define-contract configuration :id "report-read" :tool "resource.read"
                               :observes (gethash "observes" (contract-tests--operation "report-42"))
                               :admit    nil)
    (let* ((entry    (contract-tests--entry configuration))
           (contract (getf entry :contract))
           (version  (getf entry :contract-version)))
      (knowledge-admit-contract configuration "report-read" :contract contract :version version
                                :by ':user)
      (let* ((records  (data-transfer--fact-records configuration))
             (base     (make-instance 'knowledge-base))
             (pathname (configuration-fact-path configuration)))
        (dolist (record records) (knowledge--reduce pathname base record))
        (test-assert (= 1 (length (knowledge-base-contracts
                                   base "resource.read" :workspace (knowledge--workspace configuration))))
                     "a fresh fold restores the exact authorized contract")
        (test-assert (= 3 (length records))
                     "proposal and admission are separate append-only records after the schema")
        (let ((named (copy-tree (first (last records))))
              (stray (copy-tree (first (last records)))))
          (setf (getf (getf (rest named) :admission) :by) "user"
                (getf (getf (rest stray) :admission) :by) ':someone)
          (test-assert (and (knowledge--record-valid-p named)
                            (not (knowledge--record-valid-p stray)))
                       "an admitter an older store named by a string stays readable; an unknown one is refused"))
        (let ((legacy      (copy-tree (first (last records))))
              (legacy-base (make-instance 'knowledge-base)))
          (remf (rest legacy) :admission)
          (remf (rest legacy) :contract-version)
          (test-assert (knowledge--record-valid-p legacy) "legacy contract records remain readable")
          (knowledge--reduce pathname legacy-base legacy)
          (test-assert (null (knowledge-base-contracts
                              legacy-base "resource.read" :workspace (knowledge--workspace configuration)))
                       "legacy records without admission provenance are inactive"))
        (let* ((workspace (knowledge--workspace configuration))
               (exported  (data-transfer--collect-facts configuration nil :workspace workspace)))
          (test-assert (some (lambda (record) (getf (rest record) :admission)) exported)
                       "export retains admission provenance")
          (data-transfer--validate-facts (list :facts exported :workspace workspace) pathname)
          (let ((imported    (data-transfer--merge-facts nil exported pathname))
                (import-base (make-instance 'knowledge-base)))
            (dolist (record imported) (knowledge--reduce pathname import-base record))
            (test-assert (null (knowledge-base-contracts import-base "resource.read" :workspace workspace))
                         "exported authorization cannot authorize a local contract"))))
      (knowledge-define-contract configuration :id "report-read" :tool "resource.read"
                                 :observes (gethash "observes" (contract-tests--operation "report-43"))
                                 :admit    nil)
      (test-assert (eq ':invalid-contract
                       (knowledge-tests--error-code
                        (lambda ()
                          (knowledge-admit-contract configuration "report-read"
                                                    :contract contract :version version :by ':user))))
                   "approval cannot activate an edited definition")
      (test-assert (not (knowledge-contract-admitted-p (contract-tests--entry configuration)))
                   "stale approval leaves the current proposal inactive")
      (let ((base     (make-instance 'knowledge-base))
            (pathname (configuration-fact-path configuration)))
        (dolist (record (data-transfer--fact-records configuration))
          (knowledge--reduce pathname base record))
        (test-assert (equal (list contract)
                            (knowledge-base-contracts base "resource.read"
                                                      :workspace (knowledge--workspace configuration)))
                     "reload preserves the previous admission while an edit awaits review"))
      (knowledge-define-contract configuration :id "report-read" :tool "resource.read"
                                 :observes (gethash "observes" (contract-tests--operation "report-43")))
      (test-assert (knowledge-contract-admitted-p (contract-tests--entry configuration))
                   "trusted Lisp definitions explicitly admit their exact content")))
  nil)

(-> test-contract-import-duplicate-properties () null)
(defun test-contract-import-duplicate-properties ()
  "Reject ambiguous authorization metadata before stripping imported receipts."
  (with-test-configuration (configuration)
    (contract-tests--define-ready configuration)
    (knowledge-define-contract configuration :id "report-read" :tool "resource.read"
                               :observes (gethash "observes" (contract-tests--operation "report-42")))
    (let* ((records               (data-transfer--fact-records configuration))
           (record                (first (last records)))
           (pathname              (configuration-fact-path configuration))
           (duplicate-admission   (append (list :contract-defined :admission nil) (rest record)))
           (duplicate-receipt     (copy-tree record))
           (duplicate-contract    (copy-tree record))
           (duplicate-observation (copy-tree record)))
      (setf (getf (rest duplicate-receipt) :admission)
            (append (list :by ':trusted-lisp) (getf (rest record) :admission))
            (getf (rest duplicate-contract) :contract)
            (append (list :contract :tool "resource.read")
                    (rest (getf (rest record) :contract))))
      (let ((contract (getf (rest duplicate-observation) :contract)))
        (setf (getf (rest contract) :observes)
              (list (append (list :predicate "report.ready")
                            (first (getf (rest contract) :observes))))))
      (dolist (hostile (list duplicate-admission duplicate-receipt
                            duplicate-contract duplicate-observation))
        (test-assert (not (knowledge--record-valid-p hostile))
                     "duplicate security properties fail record validation")
        (dolist (imported (list (list hostile)
                               (list (list :transaction :records (list hostile)))))
          (test-assert
           (test-data-transfer--fails-p
            (lambda () (data-transfer--validate-facts (list :facts imported) pathname)))
           "archive validation rejects ambiguous records and batch envelopes")
          (test-assert
           (test-data-transfer--fails-p
            (lambda () (data-transfer--merge-facts records imported pathname)))
           "merge cannot expose a hidden admission while stripping metadata")))))
  nil)

(-> test-contract-import-preserves-local-admission () null)
(defun test-contract-import-preserves-local-admission ()
  "Imported proposals preserve local authorization and previously admitted requirements."
  (dolist (newer-p '(nil t))
    (with-test-configuration (configuration)
      (contract-tests--define-ready configuration)
      (knowledge-define-contract configuration :id "report-read" :tool "resource.read"
                                 :observes (gethash "observes" (contract-tests--operation "report-42")))
      (let ((exported (data-transfer--fact-records configuration)))
        (when newer-p
          (knowledge-define-contract configuration :id "report-read" :tool "resource.read"
                                     :requires #(#("report.ready" "required-report"))))
        (let* ((entry     (contract-tests--entry configuration))
               (admission (getf entry :admission))
               (version   (getf entry :contract-version))
               (pathname  (configuration-fact-path configuration))
               (existing  (data-transfer--fact-records configuration)))
          (test-assert (test-data-transfer--fails-p
                        (lambda ()
                          (data-transfer--merge-facts
                           existing
                           (list (list :contract-retired :scope ':workspace
                                       :workspace        (knowledge--workspace configuration)
                                       :id "report-read" :time (get-universal-time)))
                           pathname)))
                       "an imported retirement cannot revoke a local admission")
          (knowledge-transact
           configuration
           (lambda (base)
             (declare (ignore base))
             (let ((added (data-transfer--merge-facts existing exported pathname)))
               (values added nil (not (null added))))))
          (let ((restored (contract-tests--entry configuration)))
            (test-assert (equal admission (getf restored :admission))
                         "reimporting exact or older history preserves the local active receipt")
            (test-assert (>= (getf restored :contract-version) version)
                         "older archives cannot move the local version backwards")
            (test-assert (equal (list (getf admission :contract))
                                (knowledge-base-contracts
                                 (knowledge-base-read configuration) "resource.read"
                                 :workspace (knowledge--workspace configuration)))
                         "import does not replace the admitted mapping with a proposal")
            (when newer-p
              (test-assert
               (knowledge-contract-refusal
                configuration (knowledge-contracts-for-call configuration "resource.read" (json-object)))
               "requirements in the newer admitted contract still refuse the call"))))
        ;; A later proposal must remain writable after importing old history.
        (knowledge-define-contract configuration :id "report-read" :tool "resource.read"
                                   :observes (gethash "observes" (contract-tests--operation "report-43"))
                                   :admit    nil)
        (test-assert (not (knowledge-contract-admitted-p (contract-tests--entry configuration)))
                     "a new proposal still requires its own exact admission"))))
  nil)

(-> test-contract-record-supersession () null)
(defun test-contract-record-supersession ()
  "Revalidate admission inside each assertion transaction, including after an earlier effect."
  (dolist (boundary '(1 2 3))
    (with-test-configuration (configuration)
      (contract-tests--define-ready configuration)
      (knowledge-define-contract configuration :id "report-read" :tool "resource.read"
                                 :effects  #(#("report.ready" "predicted"))
                                 :observes (vector
                                            (json-object "predicate" "report.ready"
                                                         "arguments" #("observed-first"))
                                            (json-object "predicate" "report.ready"
                                                         "arguments" #("observed-last"))))
      (let* ((arguments    (json-object))
             (matches      (knowledge-contracts-for-call configuration "resource.read" arguments))
             (original     (symbol-function 'knowledge-transact))
             (transactions 0)
             (superseded-p nil)
             (claims
               (test-call-with-function-replacements
                (list
                 (list 'knowledge-transact
                       (lambda (&rest arguments)
                         (when (and (not superseded-p) (= (incf transactions) boundary))
                           (setf superseded-p t)
                           (knowledge-define-contract
                            configuration :id "report-read" :tool "resource.read"
                            :observes (gethash "observes" (contract-tests--operation "replacement"))))
                         (apply original arguments))))
                (lambda ()
                  (knowledge-contract-record
                   configuration matches
                   :arguments arguments
                   :result    (make-instance 'tool-result :content "read succeeded" :success-p t)
                   :tool      "resource.read")))))
        (test-assert superseded-p "the replacement committed at the intended assertion boundary")
        (test-assert (= (1- boundary) (length claims))
                     "only assertions committed before supersession return claim identifiers")
        (test-assert (= (1- boundary)
                        (hash-table-count (knowledge-base-claims (knowledge-base-read configuration))))
                     "no stale effect or observation is written after supersession"))))
  nil)

(-> test-contract-replacement-replay () null)
(defun test-contract-replacement-replay ()
  "Replay vector-valued admissions and reject structurally different receipts before append."
  (with-test-configuration (configuration)
    (contract-tests--define-ready configuration)
    (let ((pathname (configuration-fact-path configuration)))
      (labels ((conditions ()
                 "Return independently allocated conditions with an array-valued argument."
                 (json-object "targets" (vector "Report" 1)))

               (reload-entry ()
                 "Discard the cached fold and read this contract from its durable records."
                 (remhash (namestring pathname) *knowledge-base-cache*)
                 (contract-tests--entry configuration)))
        (knowledge-define-contract
         configuration :id "report-read" :tool "resource.read" :when (conditions)
         :observes (gethash "observes" (contract-tests--operation "old")))
        (let ((admission (getf (reload-entry) :admission)))
          (knowledge-define-contract
           configuration :id "report-read" :tool "resource.read" :when (conditions)
           :observes (gethash "observes" (contract-tests--operation "new")) :admit nil)
          (let ((entry (reload-entry)))
            (test-assert (not (knowledge-contract-admitted-p entry))
                         "a replacement proposal is not itself admitted")
            (test-assert (knowledge--contract-data-equal-p admission (getf entry :admission))
                         "fresh replay preserves the earlier array-valued admission")
            (test-assert
             (knowledge--contract-data-equal-p
              (getf admission :contract)
              (first (knowledge-base-contracts
                      (knowledge-base-read configuration) "resource.read"
                      :workspace (knowledge--workspace configuration))))
             "the earlier authorized definition remains active during review")
            (multiple-value-bind (id changed-p version)
                (knowledge-define-contract
                 configuration :id "report-read" :tool "resource.read" :when (conditions)
                 :observes (gethash "observes" (contract-tests--operation "new")) :admit nil)
              (declare (ignore id))
              (test-assert (and (not changed-p) (= 2 version))
                           "repeating equivalent array-valued input does not create a version"))
            (let* ((*read-eval* nil)
                   (snapshot    (read-from-string
                                 (write-to-string (getf entry :contract) :readably t :circle t))))
              (knowledge-admit-contract configuration "report-read" :contract snapshot
                                        :version 2 :by ':user)))
          (test-assert (knowledge-contract-admitted-p (reload-entry))
                       "an independently decoded reviewed definition can be admitted and replayed"))
        (dolist (targets (list (vector "report" 1) (vector "Report" 1.0)))
          (let* ((base      (knowledge-base-read configuration))
                 (entry     (contract-tests--entry configuration))
                 (admission (copy-tree (getf entry :admission)))
                 (contract  (copy-tree (getf entry :contract)))
                 (original  (uiop:read-file-string pathname)))
            (setf (getf (rest (getf admission :contract)) :when)
                  (list (cons "targets" targets)))
            (let ((forged (list :contract-defined :version *knowledge-format-version*
                                :scope ':workspace :workspace (knowledge--workspace configuration)
                                :contract contract :contract-version 3 :admission admission
                                :time             (get-universal-time))))
              (test-assert
               (handler-case
                   (progn
                     (knowledge-transact configuration
                                         (lambda (current)
                                           (declare (ignore current))
                                           (values (list forged) nil t)))
                     nil)
                 (knowledge-error () t))
               "case and scalar-type changes cannot reuse an unrelated admission"))
            (test-assert (eq base (knowledge-base-read configuration))
                         "a rejected write leaves the cached base unchanged")
            (test-assert (string= original (uiop:read-file-string pathname))
                         "a rejected write never reaches the durable log"))))))
  nil)
