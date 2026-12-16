(in-package #:autolith)

;;;; -- Annealing Completion Events --

(-> annealing-completion-event (list list keyword) list)
(defun annealing-completion-event (snapshot decisions result)
  "Return the publication outcome, reviewed trace count and published definition changes."
  (let ((added nil) (modified nil) (retired nil) (retained 0))
    (when (eq result ':published)
      (dolist (decision decisions)
        (let ((key (annealing--key decision)))
          (cond
            ((equal (getf decision :action) "define")
             (if (annealing--observed-revision key snapshot)
                 (push key modified)
                 (push key added)))
            ((equal (getf decision :action) "retire")
             (push key retired))
            ((equal (getf decision :action) "retain")
             (incf retained))))))
    (list :identifier (knowledge-digest-identifier
                       #\a (list (getf snapshot :workspace) (getf snapshot :review-count)
                                 (getf snapshot :time) result))
          :result     result
          :reviewed   (if (eq result ':published) (length (getf snapshot :traces)) 0)
          :added (nreverse added) :modified (nreverse modified)
          :retired (nreverse retired) :retained retained)))

(-> application--annealing-completion-document (list) list)
(defun application--annealing-completion-document (event)
  "Return a notice document with the result and the changes of the annealing EVENT."
  (let* ((result  (getf event :result))
         (changes (loop for key in '(:added :modified :retired)
                        sum (length (getf event key))))
         (fields  (loop for key in '(:added :modified :retired)
                        for objects = (getf event key)
                        when objects
                          collect (list (string-downcase key)
                                        (format nil "~{~A~^, ~}"
                                                (loop for (kind id) in objects
                                                      collect (format nil "~(~A~) ~A" kind id))))))
         (heading
           (case result
             (:published
              (let ((reviewed (getf event :reviewed 0)))
                (format nil "~A~@[~A~]"
                        (if (zerop changes) "no changes warranted" (format nil "~D change~:P" changes))
                        (when (plusp reviewed) (format nil ", ~D trace~:P reviewed" reviewed)))))
             (:conflict
              "publication skipped after a revision conflict")
             (:failed
              "review failed")
             (otherwise
              (string-downcase (symbol-name result))))))
    (document
     (list (document-paragraph
            (list (document-span ':title "annealing") " "
                  (document-span (if (eq result ':failed) ':failure ':detail) heading)))
           (when fields
             (document-fields fields)))
     :level   (if (eq result ':failed) ':error ':info)
     :subject ':annealing)))
