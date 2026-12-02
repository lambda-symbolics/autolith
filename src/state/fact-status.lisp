(in-package #:autolith)

;;;; -- Fact Assessment --

(deftype fact-status ()
  "Whether the recorded evidence supports a fact now."
  '(member :current :stale :unverified))

(defclass fact-assessment ()
  ((fact
    :initarg       :fact
    :reader        fact-assessment-fact
    :type          fact
    :documentation "The assessed fact.")
   (status
    :initarg       :status
    :reader        fact-assessment-status
    :type          fact-status
    :documentation "Whether the evidence supports the fact now.")
   (reasons
    :initarg       :reasons
    :reader        fact-assessment-reasons
    :type          list
    :documentation "The reasons for a stale or unverified status.")
   (source-outcomes
    :initarg       :source-outcomes
    :reader        fact-assessment-source-outcomes
    :type          list
    :documentation "The evaluated source observations.")
   (premise-outcomes
    :initarg       :premise-outcomes
    :reader        fact-assessment-premise-outcomes
    :type          list
    :documentation "The evaluated fact prerequisites."))
  (:documentation "The evidence status and explanation of one fact."))

(defclass fact-assessor ()
  ((facts
    :initarg       :facts
    :reader        fact-assessor-facts
    :type          hash-table
    :documentation "Accessible stored and derived facts from one view.")
   (view
    :initarg       :view
    :reader        fact-assessor-view
    :type          knowledge-view
    :documentation "The common evaluation of the folded store."))
  (:documentation "One owner-aware snapshot for recall and provenance presentation."))

(-> fact-assessor-create (configuration) fact-assessor)
(defun fact-assessor-create (configuration)
  "Return an assessor using one evaluated snapshot of CONFIGURATION."
  (let* ((view  (knowledge-view-current configuration))
         (facts (make-hash-table :test #'equal)))
    (dolist (fact (fact-current configuration :visibility ':all :view view))
      (setf (gethash (node-identifier fact) facts) fact))
    (make-instance 'fact-assessor :facts facts :view view)))

(-> fact-assessor-find (fact-assessor string) (option fact))
(defun fact-assessor-find (assessor identifier)
  "Return accessible fact IDENTIFIER in ASSESSOR, or NIL."
  (values (gethash identifier (fact-assessor-facts assessor))))

(-> fact-assessor-dependents (fact-assessor string) list)
(defun fact-assessor-dependents (assessor identifier)
  "Return facts that directly depend on IDENTIFIER, newest first."
  (sort (loop for fact being the hash-values of (fact-assessor-facts assessor)
              when (or (find identifier (fact-premises fact)
                             :key (lambda (premise) (getf premise :id)) :test #'string=)
                       (some (lambda (proof)
                               (member identifier (getf proof :premises) :test #'string=))
                             (node-justifications fact)))
                collect fact)
        #'> :key #'fact-updated-at))

(-> fact-assessor--evidence-outcome (fact-assessor list) list)
(defun fact-assessor--evidence-outcome (assessor evidence)
  "Return the shared check result and presentation data for EVIDENCE."
  (let ((source (getf evidence :source)))
    (multiple-value-bind (state why)
        (evidence-check-evidence (knowledge-view-check (fact-assessor-view assessor)) evidence)
      (list :source source :id (getf (rest source) :id)
            :outcome (case state
                       (:current
                        ':holds)
                       (:unverified
                        ':unverified)
                       (otherwise
                        ':failed))
            :reason  (unless (eq state ':current)
                       (list :kind ':evidence :source source :state state :why why))))))

(-> fact-assess (fact-assessor fact) fact-assessment)
(defun fact-assess (assessor fact)
  "Return the status and evidence outcomes of FACT in ASSESSOR's snapshot."
  (let* ((evaluated     (fact-assessor-find assessor (node-identifier fact)))
         (base          (knowledge-view-base (fact-assessor-view assessor)))
         (applicability (if evaluated (fact-applicability evaluated) ':missing))
         (outcomes
           (loop for id in (remove-duplicates
                            (loop for support in (and evaluated (fact-supports evaluated))
                                  unless (getf support :retracted-at)
                                    append (knowledge-support-evidence-identifiers support))
                            :test #'string=)
                 for evidence = (knowledge-base-evidence-record base id)
                 when evidence collect (fact-assessor--evidence-outcome assessor evidence)))
         (current-p     (eq applicability ':current))
         (status        (cond (current-p
                               ':current)
                              ((member applicability '(:unverified :unknown :pending))
                               ':unverified)
                              (t
                               ':stale)))
         (reasons       (unless current-p
                          (or (remove nil (mapcar (lambda (outcome) (getf outcome :reason)) outcomes))
                              (list (list :kind ':support :state applicability))))))
    (make-instance 'fact-assessment :fact fact :status status :reasons reasons
                   :source-outcomes  (remove-if (lambda (outcome)
                                                  (eq (first (getf outcome :source)) ':fact))
                                                outcomes)
                   :premise-outcomes (remove-if-not (lambda (outcome)
                                                     (eq (first (getf outcome :source)) ':fact))
                                                   outcomes))))


;;;; -- Presentation --

(-> fact-status-reason-text (list) string)
(defun fact-status-reason-text (reason)
  "Return a short explanation of REASON from the shared provenance check."
  (let ((source (getf reason :source))
        (state  (getf reason :state)))
    (format nil "~A is ~(~A~)~@[ (~(~A~))~]"
            (case (first source)
              (:file
               (fact-source-file-display source))
              (:fact
               (format nil "premise ~A" (getf (rest source) :id)))
              (:url
               (getf (rest source) :url))
              (otherwise
               "support"))
            state (getf reason :why))))

(-> fact-assessment-summary (fact-assessment) (option string))
(defun fact-assessment-summary (assessment)
  "Return an explanation of a stale or unverified ASSESSMENT, or NIL."
  (when-let ((reasons (fact-assessment-reasons assessment)))
    (format nil "~{~A~^; ~}" (mapcar #'fact-status-reason-text reasons))))
