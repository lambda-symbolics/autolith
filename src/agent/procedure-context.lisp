(in-package #:autolith)

;;;; -- Reusable Knowledge Catalogs --

(defparameter *knowledge-catalog-entry-limit* 32
  "The most reusable definitions listed in each request-local catalog.")

(defparameter *knowledge-catalog-entry-character-limit* 512
  "The most characters of one reusable definition shown in a catalog.")

(defparameter *knowledge-catalog-query-term-limit* 64
  "The most distinct retrieval terms used to rank reusable definitions.")

(-> knowledge-catalog--terms (request-context) list)
(defun knowledge-catalog--terms (request)
  "Return bounded retrieval terms from REQUEST and its current plan step."
  (let* ((plan  (plan-load (request-context-configuration request)))
         (steps (and plan (workspace-plan-steps plan)))
         (step  (or (find ':doing steps :key #'plan-step-status)
                    (find ':pending steps :key #'plan-step-status)))
         (texts (list (request-context-latest-user-text request)
                      (request-context-goal-context request)
                      (and step (format nil "~A ~{~A~^ ~}"
                                        (plan-step-text step)
                                        (mapcar #'knowledge-pattern-text
                                                (plan-step-requires step))))))
         (terms (remove-duplicates
                 (loop for text in texts
                       when (non-empty-string-p text)
                         append (when-let ((query (memory-context--query text)))
                                  (memory--search-terms query)))
                 :test #'string= :from-end t)))
    (subseq terms 0 (min (length terms) *knowledge-catalog-query-term-limit*))))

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
      :resource    "memory:procedures"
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
