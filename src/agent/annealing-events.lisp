(in-package #:autolith)

;;;; -- Annealing Completion Events --

(-> annealing-completion-event (list list keyword) list)
(defun annealing-completion-event (snapshot decisions result)
  "Return portable :ANNEALING-COMPLETED observer details for this review RESULT.

Pass these details to AGENT-OBSERVER-STATUS. The snapshot's review generation
keeps the presentation identifier stable across delivery retries.
Only published decisions are described as changes."
  (let ((added nil) (modified nil) (retired nil) (retained 0))
    (when (eq result ':published)
      (dolist (decision decisions)
        (let ((identifier (getf decision :id)))
          (cond
            ((equal (getf decision :action) "define")
             (if (assoc identifier (getf snapshot :observed) :test #'equal)
                 (push identifier modified)
                 (push identifier added)))
            ((equal (getf decision :action) "retire")
             (push identifier retired))
            ((equal (getf decision :action) "retain")
             (incf retained))))))
    (list :identifier (knowledge-digest-identifier
                       #\a (list (getf snapshot :workspace) (getf snapshot :review-count)
                                 (getf snapshot :time) result))
          :result     result
          :episodes   (length (getf snapshot :episodes))
          :added (nreverse added) :modified (nreverse modified)
          :retired (nreverse retired) :retained retained)))

(-> application--annealing-completion-entry (list) list)
(defun application--annealing-completion-entry (event)
  "Return EVENT's short colored result and procedure diff as one transcript entry."
  (let* ((result  (getf event :result))
         (changes (loop for key in '(:added :modified :retired)
                        sum (length (getf event key))))
         (heading
           (case result
             (:published
              (if (plusp changes)
                  (format nil "~D change~:P from ~D episode~:P" changes (getf event :episodes))
                  "no changes warranted"))
             (:conflict
              "publication deferred after a revision conflict")
             (:failed
              "review failed")
             (otherwise
              (string-downcase (symbol-name result))))))
    (append
     (list (terminal-span ':annealing-notice "◈ annealing ")
           (terminal-span (if (eq result ':failed) ':failure ':dim) heading))
     (loop for (key marker style) in '((:added "+" :success)
                                       (:modified "~" :annealing-notice)
                                       (:retired "-" :failure))
           for identifiers = (getf event key)
           when identifiers
             append (list (terminal-span ':plain (string #\Newline))
                          (terminal-span style
                                         (format nil "  ~A ~{~A~^, ~}"
                                                 marker (mapcar #'sanitize-text identifiers))))))))
