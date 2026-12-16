(in-package #:autolith)

;;;; -- Diagnosis Commands --

(-> application-diagnoses-document (application) list)
(defun application-diagnoses-document (application)
  "Return a notice document with the saved diagnoses and recent diagnosis cases of the workspace of APPLICATION."
  (let* ((configuration (application-configuration application))
         (base          (knowledge-base-read configuration))
         (workspace     (knowledge--workspace configuration))
         (saved         (knowledge-base-diagnoses base :workspace workspace))
         (cases         (knowledge-base-diagnosis-cases base workspace)))
    (if (and (null saved) (null cases))
        (document-line
         (document-span
          ':hint
          (format nil "no diagnoses yet~:[; enable Diagnostic probes in (settings) to let the model test hypotheses with probes~;~]"
                  (config :diagnosis-p configuration))))
        (document
         (list (document-heading
                (list "diagnoses "
                      (document-span ':detail (format nil "~D saved, ~D recent case~:P"
                                                      (length saved) (length cases)))))
               (when saved
                 (document-table
                  (list "diagnosis" "hypotheses" "probes")
                  (loop for diagnosis in saved
                        for properties = (rest diagnosis)
                        collect (list (document-span ':title (princ-to-string (getf properties :id)))
                                      (format nil "~{~A~^, ~}"
                                              (mapcar (lambda (hypothesis) (getf hypothesis :id))
                                                      (getf properties :hypotheses)))
                                      (format nil "~{~A~^, ~}"
                                              (mapcar (lambda (probe) (getf probe :tool))
                                                      (getf properties :probes)))))))
               (when cases
                 (document-list (loop for case in cases
                                      append (application-diagnoses--case-items case)))))))))

(-> application-diagnoses--case-items (list) list)
(defun application-diagnoses--case-items (case)
  "Return the list items of one recorded diagnosis CASE and of the hypotheses that were ruled out in it."
  (let* ((remaining (getf case :remaining))
         (label     (format nil "~A~{ ~A=~A~}" (getf case :diagnosis)
                            (loop for (variable value) in (getf case :bindings)
                                  append (list (string-left-trim "?" variable) value)))))
    (cons (document-item (list (document-span ':title label)
                               (cond
                                 ((null remaining)
                                  ": every hypothesis was ruled out")
                                 ((rest remaining)
                                  (format nil ": ~{~A~^, ~} remain open" remaining))
                                 (t
                                  (format nil " → ~A" (first remaining)))))
                         :state  (cond
                                   ((null remaining)
                                    ':failed)
                                   ((rest remaining)
                                    ':open)
                                   (t
                                    ':done))
                         :detail (when (and remaining (null (rest remaining)) (getf case :repair))
                                   (format nil "repair: ~A" (getf case :repair))))
          (loop for entry in (getf case :eliminated)
                collect (document-item (document-span ':detail
                                                      (format nil "ruled out ~A: ~A"
                                                              (getf entry :hypothesis) (getf entry :text))))))))


;;;; -- Command Definitions --

(define-application-command application--builtin-diagnoses-command
    (:name              "diagnoses"
     :argument          nil
     :description       "list diagnoses and what decided their cases"
     :tip               "shows saved diagnoses and recent cases: what cause was discovered, how it was repaired, and the facts that were involved."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application)
  (application-present-document application (application-diagnoses-document application))
  ':continue)
