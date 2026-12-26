(in-package #:autolith)

;;;; -- Durable Mutation Checks --

(-> self-repair-check-mutations (configuration &key (:mutations list)) string)
(defun self-repair-check-mutations (configuration &key mutations)
  "Check that all pending definitions in CONFIGURATION are complete forms.

MUTATIONS is a list of mutation identifiers. The result of the check is added to
the mutation journal for these identifiers. Returns a description of the result."
  (let ((identifier (mutation-identifier-allocate configuration)))
    (flet ((record (result)
             (mutation-journal-append
              configuration
              (list :mutation :kind ':verification :id identifier
                    :mutations mutations :verification-scope ':focused :result result))))
      (handler-case
          (multiple-value-prog1
              (image-commit-proposed-forms-check
               (image-commit-effective-diff-records configuration)
               (configuration-image-commit-root configuration))
            (record ':passed))
        (error (condition)
          (record ':failed)
          (error condition))))))


;;;; -- Mutation Journal --

(-> mutation-journal-query (configuration function) null)
(defun mutation-journal-query (configuration reducer)
  "Feed complete journal records to REDUCER in append order.
REDUCER owns its call-local domain state. No journal history is retained here.
An interrupted final form is ignored; malformed complete input signals a
SOURCE-MUTATION-ERROR. A nonlocal exit from REDUCER closes the input stream."
  (let ((pathname (configuration-journal-path configuration)))
    (when (probe-file pathname)
      (handler-case
          (log-map reducer pathname)
        (store-error (condition)
          (error 'source-mutation-error
                 :message   (format nil "Malformed mutation journal: ~A" condition)
                 :tool-name "self.status"
                 :pathname  pathname)))))
  nil)

(-> mutation-identifier-allocate (configuration &key (:occupied-p (option function))) string)
(defun mutation-identifier-allocate (configuration &key occupied-p)
  "Reserve a fresh identity against all complete records in the mutation journal."
  (let ((pathname (configuration-journal-path configuration)))
    (ensure-directories-exist pathname)
    (call-with-file-lock
     (readable-state-lock-pathname pathname "mutation-identifiers.lock")
     (lambda ()
       (let ((occupied (make-hash-table :test #'equal)))
         (mutation-journal-query
          configuration
          (lambda (record)
            (let ((identifier (getf (rest record) :id)))
              (when (stringp identifier)
                (setf (gethash identifier occupied) t)))))
         (let ((identifier (make-user-identifier
                            :occupied-p (lambda (candidate)
                                          (or (gethash candidate occupied)
                                              (and occupied-p (funcall occupied-p candidate)))))))
           (mutation-journal-append configuration
                                    (list :identifier-reserved :id identifier))
           identifier))))))


;;;; -- Source Revision Boundary --

(-> self-validate-commit-title (string) string)
(defun self-validate-commit-title (title)
  "Return valid commit TITLE or signal a tool error."
  (unless (and (non-empty-string-p title)
               (< (length title) 72)
               (null (find #\Newline title))
               (null (find #\Return title)))
    (error 'tool-error
           :message   "A commit title must be one non-empty line under 72 characters."
           :tool-name "self.commit"))
  title)
