(in-package #:autolith)

;;;; -- Annealing Completion Events --

(-> annealing-completion-event (list list keyword &key (:dispositions list)) list)
(defun annealing-completion-event (snapshot decisions result &key dispositions)
  "Return the publication outcome, trace counts, and published definition changes."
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
          :reviewed   (if (eq result ':published)
                          (length (annealing--reviewed-trace-ids dispositions))
                          0)
          :deferred   (if (eq result ':published)
                          (count ':deferred dispositions :key (lambda (entry) (getf entry :disposition)))
                          0)
          :added (nreverse added) :modified (nreverse modified)
          :retired (nreverse retired) :retained retained)))

(-> application--annealing-completion-entry (list) list)
(defun application--annealing-completion-entry (event)
  "Return the result and the changes in EVENT as a colored transcript entry."
  (let* ((result  (getf event :result))
         (changes (loop for key in '(:added :modified :retired)
                        sum (length (getf event key))))
         (heading
           (case result
             (:published
               (let ((reviewed (getf event :reviewed 0))
                     (deferred (getf event :deferred 0)))
                 (format nil "~A~{, ~A~}"
                         (if (zerop changes) "no changes warranted" (format nil "~D change~:P" changes))
                         (append (when (plusp reviewed) (list (format nil "~D trace~:P reviewed" reviewed)))
                                 (when (plusp deferred) (list (format nil "~D trace~:P deferred" deferred)))))))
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
          for objects = (getf event key)
          when objects
            append (list (terminal-span ':plain (string #\Newline))
                         (terminal-span style
                                        (format nil "  ~A ~{~A~^, ~}" marker
                                                (loop for (kind id) in objects
                                                      collect (format nil "~(~A~) ~A" kind (sanitize-text id))))))))))
