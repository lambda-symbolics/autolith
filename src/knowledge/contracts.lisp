(in-package #:autolith)

;;;; -- Action Contracts --

(defparameter *knowledge-contract-pattern-limit* 8
  "The most requirements, effects, or observations one contract lists.")


;;;; -- Validation --

(-> knowledge--reference-p (t) boolean)
(defun knowledge--reference-p (value)
  "Return true when VALUE refers to a call argument or a result field."
  (and (stringp value)
       (or (uiop:string-prefix-p "$arg." value)
           (uiop:string-prefix-p "$result." value)
           (string= value "$result"))
       t))

(-> knowledge-contract-p (t) boolean)
(defun knowledge-contract-p (contract)
  "Return true when CONTRACT has the structure of a validated contract."
  (and (proper-list-p contract)
       (eq (first contract) :contract)
       (knowledge--properties-p (rest contract))
       (let ((properties (rest contract)))
         (and (rule-name-p (getf properties :id))
              (non-empty-string-p (getf properties :tool))
              (every (lambda (entry)
                       (and (consp entry) (non-empty-string-p (first entry))))
                     (getf properties :when))
              (every #'consp (getf properties :requires))
              (every #'consp (getf properties :effects))
              (every (lambda (basis) (typep basis 'knowledge-basis)) (getf properties :accepts))
              (every (lambda (observation)
                       (and (knowledge--properties-p observation)
                            (predicate-name-p (getf observation :predicate))
                            (proper-list-p (getf observation :arguments))))
                     (getf properties :observes))))
       t))

(-> knowledge--contract-list (t string) list)
(defun knowledge--contract-list (value field)
  "Return FIELD's input VALUE as a list, or signal an invalid contract."
  (cond
    ((proper-list-p value)
     value)
    ((and (vectorp value) (not (stringp value)))
     (coerce value 'list))
    (t
     (knowledge--fail ':invalid-contract value "~A must be a list or array." field))))

(-> knowledge-make-contract
    (&key (:id string) (:tool string) (:when t) (:requires t) (:effects t)
          (:observes t) (:accepts t) (:description (option string))
          (:schema-function function))
    list)
(defun knowledge-make-contract
    (&key id tool when requires effects observes accepts description schema-function)
  "Return a validated contract built from input forms.

WHEN maps argument names to required values or to variables they bind.
Requirement and effect variables must be bound by WHEN or a positive
requirement. Observation arguments are values, bound variables, or references
such as $arg.to and $result.id. ACCEPTS lists the allowed evidence bases.
The default is observations and user statements; include model-proposal to
allow predicted effects from earlier calls to satisfy requirements."
  (unless (rule-name-p id)
    (knowledge--fail ':invalid-contract id
                     "Contract names are lowercase letters, digits, hyphens, and dots."))
  (unless (non-empty-string-p tool)
    (knowledge--fail ':invalid-contract tool "A contract names the tool it describes, such as shell.run."))
  (flet ((patterns (value field)
           (let ((items (knowledge--contract-list value field)))
             (when (> (length items) *knowledge-contract-pattern-limit*)
               (knowledge--fail ':invalid-contract id "A contract lists at most ~D of each kind."
                                *knowledge-contract-pattern-limit*))
             (mapcar (lambda (pattern)
                       (knowledge--pattern-from-input pattern schema-function :negatable t))
                     items))))
    (let* ((conditions
             (cond
               ((null when)
                nil)
               ((hash-table-p when)
                (loop for name being the hash-keys of when using (hash-value value)
                      collect (cons name value)))
               (t
                (knowledge--fail ':invalid-contract when
                                 "when maps argument names to values or variables."))))
           (required  (patterns requires "requires"))
           (bound     (append (remove-if-not #'variable-p (mapcar #'rest conditions))
                              (loop for pattern in required
                                    unless (negation-p pattern)
                                      append (pattern-variables pattern))))
           (predicted (patterns effects "effects"))
           (observed
             (mapcar (lambda (observation)
                       (unless (hash-table-p observation)
                         (knowledge--fail ':invalid-contract observation
                                          "Each observation has a predicate and its arguments."))
                       (let* ((arguments (knowledge--contract-list
                                          (gethash "arguments" observation) "Observation arguments"))
                              (predicate (gethash "predicate" observation))
                              (schema    (funcall schema-function predicate)))
                         (unless schema
                           (knowledge--fail ':unknown-predicate predicate
                                            "Define predicate ~A before using it in a pattern."
                                            predicate))
                         (unless (= (length arguments) (length (schema-arguments schema)))
                           (knowledge--fail ':invalid-contract predicate "~A takes ~D arguments."
                                            predicate (length (schema-arguments schema))))
                         (list :predicate predicate
                               :arguments
                               (mapcar (lambda (argument)
                                         (cond
                                           ((knowledge--reference-p argument)
                                            argument)
                                           ((variable-p argument)
                                            (unless (member argument bound :test #'string=)
                                              (knowledge--fail ':invalid-contract argument
                                                               "~A is not bound by when or a requirement."
                                                               argument))
                                            argument)
                                           (t
                                            argument)))
                                       arguments))))
                     (knowledge--contract-list observes "observes"))))
      (dolist (pattern (append (remove-if-not #'negation-p required) predicted))
        (dolist (variable (pattern-variables pattern))
          (unless (member variable bound :test #'string=)
            (knowledge--fail ':invalid-contract variable
                             "~A is not bound by when or a positive requirement." variable))))
      (list :contract :id id :tool tool :when conditions :requires required
            :effects predicted :observes observed
            :accepts     (knowledge--accepted-bases accepts id)
            :description description))))

(-> knowledge--accepted-bases (t string) list)
(defun knowledge--accepted-bases (accepts identifier)
  "Return the bases ACCEPTS names, input text or keywords, or NIL for the default."
  (let ((items (knowledge--contract-list accepts "accepts")))
    (mapcar (lambda (item)
              (or (find item '(:observation :user-assertion :assumption :model-proposal)
                        :test (lambda (value basis)
                                (or (eq value basis)
                                    (and (stringp value)
                                         (string-equal value (symbol-name basis))))))
                  (knowledge--fail ':invalid-contract identifier
                                   "accepts lists observation, user-assertion, assumption, or model-proposal.")))
            items)))


;;;; -- Stored Contracts --

(-> knowledge--contract-data-equal-p (t t) boolean)
(defun knowledge--contract-data-equal-p (left right)
  "Compare persisted contract data structurally, preserving string case and scalar types."
  (cond
    ((and (consp left) (consp right))
     (and (knowledge--contract-data-equal-p (first left) (first right))
          (knowledge--contract-data-equal-p (rest left) (rest right))))
    ((and (hash-table-p left) (hash-table-p right))
     (and (= (hash-table-count left) (hash-table-count right))
          (loop for key being the hash-keys of left using (hash-value value)
                always (multiple-value-bind (other present-p) (gethash key right)
                         (and present-p (knowledge--contract-data-equal-p value other))))))
    ((and (vectorp left) (not (stringp left))
          (vectorp right) (not (stringp right)))
     (and (= (length left) (length right))
          (every #'knowledge--contract-data-equal-p left right)))
    (t
     (equal left right))))

(-> knowledge-contract-admitted-p (list) boolean)
(defun knowledge-contract-admitted-p (entry)
  "Return true when ENTRY's exact current contract has an admission receipt."
  (let ((admission (getf entry :admission)))
    (and admission
         (knowledge--contract-data-equal-p (getf admission :contract) (getf entry :contract))
         (eql (getf admission :contract-version) (getf entry :contract-version))
         t)))

(-> knowledge-base-contracts (knowledge-base string &key (:workspace (option string))) list)
(defun knowledge-base-contracts (base tool &key workspace)
  "Return admitted contracts describing TOOL visible from WORKSPACE."
  (loop for entry being the hash-values of (knowledge-base-contracts-table base)
        for contract = (getf (getf entry :admission) :contract)
        when (and contract
                  (knowledge-visible-p (getf entry :scope) (getf entry :workspace) workspace)
                  (string= (getf (rest contract) :tool) tool))
          collect contract))

(-> knowledge-define-contract
    (configuration &key (:id string) (:tool string) (:when t) (:requires t)
                        (:effects t) (:observes t) (:accepts t)
                        (:description (option string)) (:scope knowledge-scope)
                        (:source-conversation (option string)) (:admit boolean))
    (values string boolean integer))
(defun knowledge-define-contract
    (configuration &key id tool when requires effects observes accepts description
                        (scope ':workspace) source-conversation (admit t))
  "Validate and record contract ID in SCOPE.

This trusted Lisp entry point admits the exact definition by default. Pass
:ADMIT NIL to propose an inactive definition for separate authorization.
Until admitted, a replacement leaves the earlier admitted version active.
Return its ID, whether content changed, and its version."
  (let ((workspace (knowledge--owner configuration scope))
        (viewer    (knowledge--workspace configuration)))
    (values-list
     (knowledge-transact
      configuration
      (lambda (base)
        (let* ((contract  (knowledge-make-contract
                           :id id :tool tool :when when :requires requires :effects effects
                           :observes observes :accepts accepts :description description
                           :schema-function
                           (lambda (predicate)
                             (knowledge-base-schema base predicate
                                                    :workspace (and (eq scope ':workspace) viewer)))))
               (key       (list scope workspace id))
               (existing  (gethash key (knowledge-base-contracts-table base)))
               (changed-p (not (knowledge--contract-data-equal-p (getf existing :contract) contract)))
               (version   (+ (or (getf existing :contract-version)
                                 (gethash (cons ':contract-retired key)
                                          (knowledge-base-retired-definition-versions base) 0))
                             (if changed-p 1 0)))
               (time      (get-universal-time)))
          (if (and (not changed-p) (or (not admit) (knowledge-contract-admitted-p existing)))
              (values nil (list id nil version) nil)
              (values (list (list :contract-defined
                                  :version *knowledge-format-version*
                                  :scope               scope
                                  :workspace           workspace
                                  :contract            contract
                                  :contract-version    version
                                  :admission           (if admit
                                                           (list :contract contract :contract-version version
                                                                 :by ':trusted-lisp :time time)
                                                           (getf existing :admission))
                                  :time                time
                                  :source-conversation source-conversation))
                      (list id changed-p version)
                      t))))))))

(-> knowledge-admit-contract
    (configuration string &key (:scope knowledge-scope) (:contract list)
                               (:version integer) (:by knowledge-admitter))
    integer)
(defun knowledge-admit-contract (configuration id &key (scope ':workspace) contract version by)
  "Admit exactly CONTRACT and VERSION of ID after authorization, returning VERSION.

Refuse if a concurrent edit replaced the proposed definition."
  (let ((workspace (knowledge--owner configuration scope)))
    (knowledge-transact
     configuration
     (lambda (base)
       (let ((entry (gethash (list scope workspace id) (knowledge-base-contracts-table base))))
         (unless (and entry contract (knowledge--contract-data-equal-p contract (getf entry :contract))
                      (eql version (getf entry :contract-version)))
           (knowledge--fail ':invalid-contract id
                            "Contract ~A changed before admission; review its current version." id))
         (if (knowledge-contract-admitted-p entry)
             (values nil version nil)
             (let ((time (get-universal-time)))
               (values (list (list :contract-defined
                                   :version *knowledge-format-version*
                                   :scope scope :workspace workspace
                                   :contract contract :contract-version version
                                   :admission (list :contract contract :contract-version version
                                                    :by by :time time)
                                   :time      time))
                       version t))))))))


;;;; -- Calls --

(-> knowledge--reference-value (string hash-table t) (values t boolean))
(defun knowledge--reference-value (reference arguments result)
  "Return the value REFERENCE names in the call ARGUMENTS or its decoded RESULT."
  (let* ((rooted (uiop:string-prefix-p "$arg." reference))
         (path   (uiop:split-string (subseq reference (if rooted 5 (min 8 (length reference))))
                                    :separator '(#\.))))
    (if rooted
        (json-path-get-present arguments path :decimal-indices-p t)
        (if (string= reference "$result")
            (values result t)
            (json-path-get-present result path :decimal-indices-p t)))))

(-> knowledge--contract-bindings (list hash-table) (values list boolean))
(defun knowledge--contract-bindings (contract arguments)
  "Return the variable bindings and whether the conditions of CONTRACT match ARGUMENTS.
Exact argument keys take precedence over dotted paths."
  (let ((environment nil))
    (dolist (condition (getf (rest contract) :when) (values environment t))
      (multiple-value-bind (value present-p)
          (let ((name (first condition)))
            (multiple-value-bind (value present-p) (gethash name arguments)
              (if (or present-p (not (find #\. name)))
                  (values value present-p)
                  (json-path-get-present arguments (uiop:split-string name :separator '(#\.))
                                         :decimal-indices-p t))))
        (cond
          ((not present-p)
           (return (values nil nil)))
          ((variable-p (rest condition))
           (let ((binding (assoc (rest condition) environment :test #'string=)))
             (cond
               ((null binding)
                (push (cons (rest condition) value) environment))
               ((not (json-value-equal-p (rest binding) value))
                (return (values nil nil))))))
          ((not (json-value-equal-p (rest condition) value))
           (return (values nil nil))))))))

(-> knowledge--typed-environment (list list function) list)
(defun knowledge--typed-environment (patterns environment schema-function)
  "Return ENVIRONMENT with JSON values read by the schema types of the PATTERNS using them."
  (mapcar
   (lambda (binding)
     (if-let ((type (loop for pattern in patterns
                          for atom = (rule-premise-atom pattern)
                          for schema = (funcall schema-function (first atom))
                          for position = (and schema (position (first binding) (rest atom)
                                                               :test #'equal))
                          when position
                            return (getf (nth position (schema-arguments schema)) :type))))
         (cons (first binding) (knowledge-term-from-input (rest binding) type))
         binding))
   environment))

(-> knowledge-contracts-for-call (configuration string hash-table) list)
(defun knowledge-contracts-for-call (configuration tool arguments)
  "Return (CONTRACT ENVIRONMENT) for each contract describing this call of TOOL."
  (let* ((base            (knowledge-base-read configuration))
         (workspace       (knowledge--workspace configuration))
         (schema-function (lambda (predicate)
                            (knowledge-base-schema base predicate :workspace workspace))))
    (loop for contract in (knowledge-base-contracts base tool :workspace workspace)
          for (environment matched-p) = (multiple-value-list
                                         (knowledge--contract-bindings contract arguments))
          when matched-p
            collect (list contract
                          (knowledge--typed-environment
                           (append (getf (rest contract) :requires)
                                   (getf (rest contract) :effects))
                           environment schema-function)))))

(-> knowledge-contract-refusal (configuration list &key (:view (option knowledge-view)))
    (values (option string) list))
(defun knowledge-contract-refusal (configuration matches &key view)
  "Return a refusal and the admitted (CONTRACT ENVIRONMENT SUPPORTS) matches.

Requirements must have exactly one distinct binding environment on accepted,
undisputed facts. Multiple proof paths for that environment retain all their
claim identities. Incomplete searches and ambiguous environments refuse the call."
  (let ((view     (or view (knowledge-view-current configuration)))
        (admitted nil))
    (dolist (match matches (values nil (nreverse admitted)))
      (destructuring-bind (contract environment &optional supports) match
        (declare (ignore supports))
        (let* ((accepted (or (getf (rest contract) :accepts) *knowledge-established-bases*))
               (requires (mapcar (lambda (pattern)
                                   (instantiate-pattern pattern environment))
                                 (getf (rest contract) :requires))))
          (multiple-value-bind (solutions cut-p)
              (view-solve view requires
                                    :test (lambda (node)
                                            (fact-admissible-p
                                             view node :accepted accepted)))
            (let* ((environments (remove-duplicates (mapcar #'first solutions) :test #'equal))
                   (reason       (cond
                                   (cut-p
                                    "could not be decided within the search limit")
                                   ((rest environments)
                                    "has ambiguous requirement bindings")
                                   ((null solutions)
                                    (if (view-solve view requires :limit 1)
                                        (format nil "holds only on disputed facts or on bases it does not accept (it accepts ~{~(~A~)~^, ~})" accepted)
                                        "does not hold")))))
              (when reason
                (return (values
                         (format nil "Contract ~A requires ~{~A~^ and ~}, which ~A. The call was not made."
                                 (getf (rest contract) :id)
                                 (mapcar #'pattern-display requires) reason)
                         nil)))
              (push (list contract
                          (append environment (first environments))
                          (remove-duplicates
                           (loop for solution in solutions
                                append (mapcar #'node-identifier (rest solution)))
                           :test #'equal))
                    admitted))))))))

(-> knowledge-contract-record
    (configuration list &key (:arguments hash-table) (:result t) (:tool string)
                   (:conversation (option string)))
    (values list list))
(defun knowledge-contract-record (configuration matches &key arguments result tool conversation)
  "Return asserted claim identifiers and structured mapping errors for a successful call.

Requirement claim identities are retained in the evidence source. Mapping errors
never change the external action's outcome and never disappear silently."
  (let* ((decoded   (if (tool-result-native-present-p result)
                        (tool-result-native-value result)
                        (handler-case (json-decode (tool-result-content result))
                          (json-error ()
                            nil))))
         (base      (knowledge-base-read configuration))
         (workspace (knowledge--workspace configuration))
         (claims    nil)
         (errors    nil))
    (dolist (match matches)
      (destructuring-bind (contract environment &optional supports) match
        (let* ((identifier (getf (rest contract) :id))
               (call       (format nil "~A/~A" identifier
                                   (subseq (fact-source-text-digest
                                            (json-encode (or arguments (json-object))))
                                           0 16)))
               (source     (list :tool :name tool :conversation conversation
                                 :call call :requirements supports)))
          (labels ((record (pattern basis)
                     (push (knowledge-assert
                            configuration pattern
                            :evidence (knowledge-observe
                                       :source  (append source
                                                        (list :shell-logs
                                                              (shell-log-result-evidence-references
                                                               configuration result)))
                                       :digest  (fact-source-text-digest (tool-result-content result))
                                       :excerpt (tool-result-content result)
                                       :adapter (format nil "contract/~A/~(~A~)" identifier basis))
                            :basis basis :source-conversation conversation :contract contract)
                           claims))

                   (failed (kind condition)
                     (push (json-object "contract" identifier "mapping" kind
                                        "message" (autolith-error-message condition))
                           errors)))
            (dolist (effect (getf (rest contract) :effects))
              (handler-case
                  (record (instantiate-pattern effect environment) ':model-proposal)
                (knowledge-error (condition) (failed "effect" condition))))
            (dolist (observation (getf (rest contract) :observes))
              (handler-case
                  (let* ((schema (knowledge-base-schema base (getf observation :predicate)
                                                        :workspace workspace))
                         (inputs
                           (mapcar (lambda (argument)
                                     (cond
                                       ((knowledge--reference-p argument)
                                        (multiple-value-bind (value present-p)
                                            (knowledge--reference-value argument arguments decoded)
                                          (unless present-p
                                            (knowledge--fail ':missing-value argument
                                                             "~A is not in the call." argument))
                                          value))
                                       ((variable-p argument)
                                        (let ((binding (assoc argument environment :test #'string=)))
                                          (unless binding
                                            (knowledge--fail ':missing-value argument
                                                             "~A has no admitted binding." argument))
                                          (rest binding)))
                                       (t
                                        argument)))
                                   (getf observation :arguments))))
                    (record (knowledge-make-proposition schema inputs) ':observation))
                (knowledge-error (condition) (failed "observation" condition))))))))
    (values (nreverse claims) (nreverse errors))))


;;;; -- Emergency Contract Recovery --

(-> knowledge--without-contracts (list) (values list integer))
(defun knowledge--without-contracts (record)
  "Remove contract and diagnosis records without validating or replaying them.

Return the retained record, or NIL, and the number of abandoned records.
Preserve unrelated members of an atomic transaction."
  (case (first record)
    ((:contract-defined :contract-retired :diagnosis-defined :diagnosis-retired :diagnosis-recorded)
     (values nil 1))
    (:transaction
     (let ((retained nil)
           (removed  0))
       (dolist (inner (getf (rest record) :records))
         (multiple-value-bind (filtered count) (knowledge--without-contracts inner)
           (incf removed count)
           (when filtered
             (push filtered retained))))
       (if retained
           (let ((copy (copy-list record)))
             (setf (getf (rest copy) :records) (nreverse retained))
             (values copy removed))
           (values nil removed))))
    (otherwise
     (values record 0))))

(-> knowledge--archive-contract-reset (pathname) pathname)
(defun knowledge--archive-contract-reset (pathname)
  "Archive every byte of PATHNAME privately before replacing its operational log."
  (let ((archive (make-pathname :name    (format nil "~A.before-contract-reset-~A"
                                               (pathname-name pathname)
                                               (make-identifier))
                               :defaults pathname)))
    (uiop:call-with-temporary-file
     (lambda (temporary)
       (platform-make-private *platform* temporary)
       (with-open-file (input pathname :element-type '(unsigned-byte 8))
         (with-open-file (output temporary :direction         ':output
                                           :element-type      '(unsigned-byte 8)
                                           :if-exists         ':overwrite
                                           :if-does-not-exist ':error)
           (uiop:copy-stream-to-stream input output :element-type '(unsigned-byte 8))))
       (rename-file temporary archive))
     :want-stream-p nil
     :directory     (uiop:pathname-directory-pathname pathname)
     :prefix        ".contract-reset-archive.")
    archive))

(-> knowledge-reset-contracts (configuration) (values integer (option pathname)))
(defun knowledge-reset-contracts (configuration)
  "Abandon all contracts and saved diagnosis probes in CONFIGURATION's store.

Read forms with evaluation disabled, bypassing semantic validation and replay.
Archive the original bytes privately, then atomically publish the retained log
under the ordinary knowledge writer lock. Preserve facts, evidence, rules,
procedures and prose facts. Return the removed count and archive pathname,
or zero and NIL if no log exists. New contracts may be defined normally afterward."
  (let ((pathname (configuration-fact-path configuration)))
    (knowledge--translate-store-errors
     (lambda ()
       (with-recursive-lock-held (*knowledge-lock*)
         (call-with-file-lock
          (knowledge--lock-pathname configuration)
          (lambda ()
            (if (probe-file pathname)
                (let ((archive (knowledge--archive-contract-reset pathname))
                      (removed 0))
                  (sexp-store:log-write-streaming
                   pathname
                   (lambda (emit)
                     (sexp-store:log-map
                      (lambda (record)
                        (multiple-value-bind (retained count)
                            (knowledge--without-contracts record)
                          (incf removed count)
                          (when retained
                            (funcall emit retained))))
                      archive)))
                  (remhash (namestring pathname) *knowledge-base-cache*)
                  (values removed archive))
                (values 0 nil)))))))))
