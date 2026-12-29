(in-package #:autolith)

;;;; -- Reusable Knowledge Catalogs --

(defparameter *procedure-catalog-entry-limit* 32
  "The maximum number of active procedures shown in name order.")

(defparameter *procedure-catalog-character-budget* 4096
  "The target number of characters in the procedure catalog rows.")

(defparameter *symbolic-knowledge-catalog-character-budget* 8192
  "The target number of characters in the rule, predicate, diagnosis and contract catalog rows.")

(defparameter *knowledge-catalog-description-limit* 100
  "The maximum number of characters in a catalog description, including the ellipsis.")

(-> knowledge-catalog--base (request-context) (option knowledge-base))
(defun knowledge-catalog--base (request)
  "Read reusable knowledge for an ordinary request with active knowledge."
  (let ((configuration (request-context-configuration request)))
    (when (and (not (request-context-compaction-p request))
               (knowledge-active-p configuration))
      (handler-case (knowledge-base-read configuration)
        (knowledge-error () nil)))))

(-> knowledge-catalog--row (string (option string)) list)
(defun knowledge-catalog--row (selector description)
  "Return a row that contains SELECTOR and an optional single-line DESCRIPTION."
  (list selector (and (non-empty-string-p description) (sanitize-text description :single-line-p t))))

(-> knowledge-catalog--description-budget (list integer) integer)
(defun knowledge-catalog--description-budget (rows budget)
  "Return the allowance per description after reserving the selectors of ROWS.

BUDGET counts row characters. If the selectors exceed it, return zero."
  (loop for (selector description) in rows
        sum (+ 3 (length selector)) into selector-characters
        count description into description-count
        finally (return
                  (if (zerop description-count)
                      0
                      (min *knowledge-catalog-description-limit*
                           (max 0 (- (floor (- budget selector-characters) description-count) 2)))))))

(-> knowledge-catalog--description ((option string) integer) (option string))
(defun knowledge-catalog--description (description limit)
  "Return DESCRIPTION within LIMIT characters, or NIL if no excerpt fits."
  (cond
    ((or (null description) (zerop limit))
     nil)
    ((<= (length description) limit)
     description)
    ((> limit 3)
     (concatenate 'string (subseq description 0 (- limit 3)) "..."))))

(-> knowledge-catalog--contribution
    (&key (:identifier string) (:introduction string) (:rows list) (:resource string)
          (:description-limit integer) (:omitted integer))
    (option context-contribution))
(defun knowledge-catalog--contribution (&key identifier introduction rows resource description-limit (omitted 0))
  "Return a catalog of ROWS and a reference to RESOURCE for the full definitions."
  (when rows
    (make-context-contribution
     :identifier        identifier
     :instruction
     (with-output-to-string (stream)
       (format stream "~A~2%" introduction)
       (loop for (selector description) in rows
             do (format stream "- ~A~@[: ~A~]~%" selector
                        (knowledge-catalog--description description description-limit)))
       (when (plusp omitted)
         (format stream "~D more procedure~:P omitted. Search by name or read the full catalog.~%" omitted))
       (format stream "Read full definitions at ~A with resource.read. Use the label before the colon as query for one definition."
               resource))
     :priority          800
     :class             ':mandatory
     :deduplication-key identifier)))

(-> procedure-catalog-context (request-context) (option context-contribution))
(defun procedure-catalog-context (request)
  "Return the first active workspace procedures in name order and the omitted count."
  (when (provider-discovery-tools-p (request-context-tool-namespaces request))
    (return-from procedure-catalog-context nil))
  (when-let ((base (knowledge-catalog--base request)))
    (let* ((workspace (knowledge--workspace (request-context-configuration request)))
           (entries   (remove-if (lambda (entry) (getf entry :retired-p))
                                 (knowledge-base-procedures base workspace)))
           (rows      (loop for entry in entries
                            repeat *procedure-catalog-entry-limit*
                            collect (knowledge-catalog--row
                                     (format nil "~A workspace" (getf entry :id))
                                     (handler-case (procedure-documentation entry)
                                       (knowledge-error () nil))))))
      (knowledge-catalog--contribution
       :identifier        "procedure-catalog"
       :introduction      "## Procedures

Read the signature of an existing procedure before calling procedure.run."
       :resource          "fact:procedures"
       :rows              rows
       :description-limit (knowledge-catalog--description-budget rows *procedure-catalog-character-budget*)
       :omitted           (- (length entries) (length rows))))))

(register-context-contributor "procedure-catalog" 'procedure-catalog-context :source ':built-in)


;;;; -- Symbolic Knowledge Catalogs --

(-> knowledge-catalog--rule-rows (knowledge-base (option string)) list)
(defun knowledge-catalog--rule-rows (base workspace)
  "Return rows for all active rules visible from WORKSPACE."
  (sort (loop for (entry version rule) in (knowledge-base-active-rules base :workspace workspace)
              for properties = (rest rule)
              collect (knowledge-catalog--row
                       (format nil "~A ~(~A~) v~D" (getf entry :id) (getf entry :scope) version)
                       (or (getf properties :description) (pattern-display (getf properties :conclusion)))))
        #'string< :key #'first))

(-> knowledge-catalog--predicate-rows (knowledge-base (option string)) list)
(defun knowledge-catalog--predicate-rows (base workspace)
  "Return rows for all stored schemas used to resolve predicates in WORKSPACE."
  (sort (loop for (scope owner predicate) being the hash-keys of (knowledge-base-schemas base)
                using (hash-value entry)
              for schema = (first entry)
              when (and (knowledge-visible-p scope owner workspace)
                        (eq schema (knowledge-base-schema base predicate :workspace workspace)))
                collect (knowledge-catalog--row
                         (format nil "~A ~(~A~) v~D" predicate scope (second entry))
                         (getf (rest schema) :description)))
        #'string< :key #'first))

(-> knowledge-catalog--diagnosis-rows (knowledge-base (option string)) list)
(defun knowledge-catalog--diagnosis-rows (base workspace)
  "Return rows for all saved diagnoses available by name from WORKSPACE."
  (sort (loop for entry being the hash-values of (knowledge-base-diagnoses-table base)
              for diagnosis = (getf entry :diagnosis)
              for properties = (rest diagnosis)
              for id = (getf properties :id)
              for scope = (getf entry :scope)
              when (and (knowledge-visible-p scope (getf entry :workspace) workspace)
                        (eq diagnosis (knowledge-base-diagnosis base id :workspace workspace)))
                collect (knowledge-catalog--row
                         (format nil "~A ~(~A~)" id scope) (getf properties :description)))
        #'string< :key #'first))

(-> knowledge-catalog--contract-rows (knowledge-base (option string)) list)
(defun knowledge-catalog--contract-rows (base workspace)
  "Return rows for all contracts visible from WORKSPACE."
  (sort (loop for entry being the hash-values of (knowledge-base-contracts-table base)
              for contract = (rest (getf entry :contract))
              for scope = (getf entry :scope)
              when (knowledge-visible-p scope (getf entry :workspace) workspace)
                collect (knowledge-catalog--row
                         (format nil "~A ~(~A~) v~D"
                                 (getf contract :id) scope (getf entry :contract-version))
                         (format nil "~A~@[ may require ~{~A~^ and ~}~]~:[~; predicts effects~]~:[~; records observations~]~@[. ~A~]"
                                 (getf contract :tool)
                                 (mapcar #'pattern-display (getf contract :requires))
                                 (getf contract :effects) (getf contract :observes) (getf contract :description))))
        #'string< :key #'first))

(-> symbolic-knowledge-catalog-context (request-context) list)
(defun symbolic-knowledge-catalog-context (request)
  "Return nonempty catalogs of active rules, predicates, diagnoses and contracts."
  (when-let ((base (knowledge-catalog--base request)))
    (let* ((workspace (knowledge--workspace (request-context-configuration request)))
           (catalogs  (list (list "rule-catalog" "## Active rules" "fact:rules"
                                  (knowledge-catalog--rule-rows base workspace))
                            (list "predicate-catalog" "## Predicate schemas" "fact:predicates"
                                  (knowledge-catalog--predicate-rows base workspace))
                            (list "diagnosis-catalog" "## Saved diagnoses" "fact:diagnoses"
                                  (knowledge-catalog--diagnosis-rows base workspace))
                            (list "contract-catalog" "## Tool contracts" "fact:contracts"
                                  (knowledge-catalog--contract-rows base workspace))))
           (limit     (knowledge-catalog--description-budget
                       (apply #'append (mapcar #'fourth catalogs)) *symbolic-knowledge-catalog-character-budget*)))
      (loop for (identifier introduction resource rows) in catalogs
            when rows
              collect (knowledge-catalog--contribution
                       :identifier identifier :introduction introduction :resource resource
                       :rows rows :description-limit limit)))))

(register-context-contributor "symbolic-knowledge-catalog" 'symbolic-knowledge-catalog-context :source ':built-in)
