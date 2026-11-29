(in-package #:autolith)

;;;; -- Reusable Knowledge Catalogs --

(defparameter *knowledge-catalog-entry-limit* 32
  "The most reusable definitions listed in each request-local catalog.")

(defparameter *knowledge-catalog-entry-character-limit* 512
  "The most characters of one reusable definition shown in a catalog.")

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
     :resource     "memory:procedures"
     :rows         (loop for entry in (knowledge-base-procedures
                                       base (knowledge--workspace
                                             (request-context-configuration request)))
                         unless (getf entry :retired-p)
                           collect (handler-case
                                       (format nil "~A: ~A" (procedure-signature entry)
                                               (procedure-documentation entry))
                                     (knowledge-error (condition)
                                       (format nil "~A: ~A" (getf entry :id)
                                               (autolith-error-message condition))))))))

(-> task-method-catalog-context (request-context) (option context-contribution))
(defun task-method-catalog-context (request)
  "Return visible task signatures and conditions without copying workflow steps."
  (when-let ((base (knowledge-catalog--base request)))
    (let* ((workspace (knowledge--workspace (request-context-configuration request)))
           (entries   (sort
                       (loop for entry being the hash-values of (knowledge-base-methods-table base)
                             when (knowledge-visible-p (getf entry :scope) (getf entry :workspace)
                                                       workspace)
                               collect entry)
                       (lambda (left right)
                         (or (and (eq (getf left :scope) ':workspace)
                                  (eq (getf right :scope) ':global))
                             (and (eq (getf left :scope) (getf right :scope))
                                  (string< (getf (rest (getf left :method)) :id)
                                           (getf (rest (getf right :method)) :id))))))))
      (knowledge-catalog--contribution
       :identifier   "task-method-catalog"
       :introduction "## Task methods

Use plan.expand with a listed task and its arguments to reuse its planning steps. Conditions must hold for a method to apply. Prefer an executable procedure when it covers the workflow."
       :resource     "memory:methods"
       :rows         (loop for entry in entries
                           for method = (rest (getf entry :method))
                           collect (format nil "~A (~(~A~)): ~A~@[ when ~{~A~^ and ~}~]~@[. ~A~]"
                                           (getf method :id) (getf entry :scope)
                                           (knowledge-pattern-text (getf method :task))
                                           (mapcar #'knowledge-pattern-text (getf method :when))
                                           (getf method :description)))))))

(register-context-contributor "procedure-catalog" 'procedure-catalog-context :source ':built-in)
(register-context-contributor "task-method-catalog" 'task-method-catalog-context :source ':built-in)
