(in-package #:autolith)

;;;; -- Reusable Knowledge Catalogs --

(defparameter *knowledge-catalog-entry-limit* 32
  "The most reusable definitions listed in each request-local catalog.")

(defparameter *knowledge-catalog-entry-character-limit* 512
  "The most characters of one reusable definition shown in a catalog.")

(-> knowledge-catalog--rank (list list) list)
(defun knowledge-catalog--rank (rows terms)
  "Return ROWS in descending order by the number of TERMS that occur in each row."
  (let ((scored
          (loop for row in rows
                collect (cons (count-if (lambda (term) (search term row :test #'char-equal)) terms)
                              row))))
    (mapcar #'rest (stable-sort scored #'> :key #'first))))

(-> knowledge-catalog--base (request-context) (option knowledge-base))
(defun knowledge-catalog--base (request)
  "Read reusable knowledge for an ordinary request with active knowledge."
  (let ((configuration (request-context-configuration request)))
    (when (and (not (request-context-compaction-p request))
               (knowledge-active-p configuration))
      (handler-case (knowledge-base-read configuration)
        (knowledge-error () nil)))))

(-> knowledge-catalog--contribution
    (&key (:identifier string) (:introduction string) (:rows list) (:resource string))
    (option context-contribution))
(defun knowledge-catalog--contribution (&key identifier introduction rows resource)
  "Return a bounded anchored catalog of ROWS with a complete RESOURCE reference."
  (when rows
    (change-class
     (make-context-contribution
      :identifier        identifier
      :instruction
      (with-output-to-string (stream)
        (format stream "~A~2%" introduction)
        (loop for row in rows
              repeat *knowledge-catalog-entry-limit*
              do (format stream "- ~A~A~%"
                         (subseq row 0 (min (length row)
                                            *knowledge-catalog-entry-character-limit*))
                         (if (> (length row) *knowledge-catalog-entry-character-limit*)
                             "..." "")))
        (when (> (length rows) *knowledge-catalog-entry-limit*)
          (format stream "~D more definitions omitted.~%"
                  (- (length rows) *knowledge-catalog-entry-limit*)))
        (format stream "Full definitions: ~A (resource.read)." resource))
      :priority          800
      :class             ':mandatory
      :deduplication-key identifier)
     'anchored-context-contribution)))

(-> procedure-catalog-context (request-context) (option context-contribution))
(defun procedure-catalog-context (request)
  "Return the active workspace procedure signatures and documentation."
  (when-let ((base (knowledge-catalog--base request)))
    (knowledge-catalog--contribution
     :identifier   "procedure-catalog"
     :introduction "## Procedures

Run an existing procedure with procedure.run instead of reconstructing its workflow."
      :resource    "fact:procedures"
      :rows        (knowledge-catalog--rank
                    (loop for entry in (knowledge-base-procedures
                                        base (knowledge--workspace
                                              (request-context-configuration request)))
                          unless (getf entry :retired-p)
                            collect (handler-case
                                        (format nil "~A: ~A" (procedure-signature entry)
                                                (procedure-documentation entry))
                                      (knowledge-error (condition)
                                        (format nil "~A: ~A" (getf entry :id)
                                                (autolith-error-message condition)))))
                    (knowledge-catalog--terms request)))))

(register-context-contributor "procedure-catalog" 'procedure-catalog-context :source ':built-in)


;;;; -- Symbolic Knowledge Catalogs --

(-> knowledge-catalog--rule-rows (knowledge-base (option string)) list)
(defun knowledge-catalog--rule-rows (base workspace)
  "Return summaries of active rules visible from WORKSPACE."
  (sort (loop for (entry version rule) in (knowledge-base-active-rules base :workspace workspace)
              for properties = (rest rule)
              collect (sanitize-text
                       (format nil "~A v~D (~(~A~)): ~A from ~{~A~^ and ~}~:[~; (see guards and bindings in the definition)~]~@[. ~A~]"
                               (getf entry :id) version (getf entry :scope)
                               (knowledge-pattern-text (getf properties :conclusion))
                               (mapcar #'knowledge-pattern-text (getf properties :premises))
                               (or (getf properties :guards) (getf properties :bindings))
                               (getf properties :description))
                       :single-line-p t))
        #'string<))

(-> knowledge-catalog--predicate-rows (knowledge-base (option string)) list)
(defun knowledge-catalog--predicate-rows (base workspace)
  "Return summaries of stored schemas used to resolve predicates in WORKSPACE."
  (sort (loop for (scope owner predicate) being the hash-keys of (knowledge-base-schemas base)
                using (hash-value entry)
              for schema = (first entry)
              when (and (knowledge-visible-p scope owner workspace)
                        (eq schema (knowledge-base-schema base predicate :workspace workspace)))
                collect (sanitize-text
                         (format nil "~A(~{~A~^, ~}) (~(~A~))~@[: ~A~]"
                                 predicate
                                 (loop for argument in (knowledge-schema-arguments schema)
                                       collect (format nil "~A: ~(~A~)~@[ in ~A~]"
                                                       (getf argument :name) (getf argument :type)
                                                       (getf argument :unit)))
                                 scope (getf (rest schema) :description))
                         :single-line-p t))
        #'string<))

(-> knowledge-catalog--diagnosis-rows (knowledge-base (option string)) list)
(defun knowledge-catalog--diagnosis-rows (base workspace)
  "Return summaries of saved diagnoses available by name from WORKSPACE."
  (loop for diagnosis in (knowledge-base-diagnoses base :workspace workspace)
        for properties = (rest diagnosis)
        for id = (getf properties :id)
        when (eq diagnosis (knowledge-base-diagnosis base id :workspace workspace))
          collect (sanitize-text
                   (format nil "~A(~{~A~^, ~})~@[: ~A~]. Hypotheses: ~{~A~^, ~}."
                           id (getf properties :parameters) (getf properties :description)
                           (mapcar (lambda (hypothesis) (getf hypothesis :id))
                                   (getf properties :hypotheses)))
                   :single-line-p t)))

(-> knowledge-catalog--contract-rows (knowledge-base (option string)) list)

(defun knowledge-catalog--contract-rows (base workspace)
  "Return summaries of admitted preconditions visible from WORKSPACE."
  (sort (loop for entry being the hash-values of (knowledge-base-contracts-table base)
              for admission = (getf entry :admission)
              for contract = (rest (getf admission :contract))
              when (and (getf contract :requires)
                        (knowledge-visible-p (getf entry :scope) (getf entry :workspace) workspace))
                collect (sanitize-text
                         (format nil "~A v~D (~(~A~)): ~A~@[ when ~{~A~^, ~}~] requires ~{~A~^ and ~}~@[. ~A~]"
                                 (getf contract :id) (getf admission :contract-version) (getf entry :scope)
                                 (getf contract :tool)
                                 (mapcar (lambda (condition) (format nil "~A = ~A" (first condition) (rest condition)))
                                         (getf contract :when))
                                 (mapcar #'knowledge-pattern-text (getf contract :requires))
                                 (getf contract :description))
                         :single-line-p t))
        #'string<))

(-> symbolic-knowledge-catalog-context (request-context) list)
(defun symbolic-knowledge-catalog-context (request)
  "Return nonempty catalogs of rules, predicates, diagnoses and admitted preconditions."
  (when-let ((base (knowledge-catalog--base request)))
    (let* ((workspace (knowledge--workspace (request-context-configuration request)))
           (catalogs  (list (list "rule-catalog" "## Active rules" "fact:rules"
                                  (knowledge-catalog--rule-rows base workspace))
                            (list "predicate-catalog" "## Predicate schemas" "fact:predicates"
                                  (knowledge-catalog--predicate-rows base workspace))
                            (list "diagnosis-catalog" "## Saved diagnoses" "fact:diagnoses"
                                  (knowledge-catalog--diagnosis-rows base workspace))
                            (list "contract-catalog" "## Admitted tool preconditions" "fact:contracts"
                                  (knowledge-catalog--contract-rows base workspace))))
           (terms     (when (some #'fourth catalogs) (knowledge-catalog--terms request))))
      (loop for (identifier introduction resource rows) in catalogs
            when rows
              collect (knowledge-catalog--contribution
                       :identifier   identifier
                       :introduction introduction
                       :resource     resource
                       :rows         (knowledge-catalog--rank rows terms))))))

(register-context-contributor "symbolic-knowledge-catalog" 'symbolic-knowledge-catalog-context :source ':built-in)
