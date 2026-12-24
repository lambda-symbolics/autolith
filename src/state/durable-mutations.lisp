(in-package #:autolith)

;;;; -- Durable Mutation Checks --

(defclass mutation-checker ()
  ()
  (:documentation "A strategy for checking live and source mutation states."))

(defclass standard-mutation-checker (mutation-checker)
  ()
  (:documentation
   "Check the syntax of pending definitions.
IMAGE-COMMIT-PUBLISH separately probes replay in a clean process.
Use self.exercise for focused behavior checks."))

(defclass full-suite-mutation-checker (mutation-checker)
  ()
  (:documentation
   "Run the complete Autolith test suite in the active image.
Requires the test system and uses the live session's dynamic state.
This opt-in checker may run for minutes without output."))

(defclass callback-mutation-checker (mutation-checker)
  ((active-callback
    :initarg       :active-callback
    :reader        callback-mutation-checker-active-callback
    :type          function
    :documentation "The injected active-image check callback."))
  (:documentation "A mutation checker backed by explicit boundary callbacks."))

(defgeneric mutation-checker-verification-scope (checker)
  (:documentation "Return the public scope of CHECKER's actual active-state checks, :FOCUSED or :FULL."))

(defmethod mutation-checker-verification-scope ((checker mutation-checker))
  "Classify structural and injected checks as focused unless explicitly specialized."
  ':focused)

(defmethod mutation-checker-verification-scope ((checker full-suite-mutation-checker))
  "Classify the complete in-image test suite as a full check."
  ':full)

(defgeneric mutation-checker-check-active (checker configuration definition-source)
  (:documentation
   "Check installed DEFINITION-SOURCE in the active image and return captured output."))

(defmethod mutation-checker-check-active
    ((checker full-suite-mutation-checker)
     (configuration configuration)
     (definition-source string))
  "Run Autolith's ASDF tests against the installed active-image definition."
  (declare (ignore checker configuration definition-source))
  (with-output-to-string (stream)
    (let ((*standard-output*          stream)
          (*error-output*             stream)
          (*trace-output*             stream)
          (*skill-logical-turn-state* nil))
      (asdf:test-system :autolith))))

(defmethod mutation-checker-check-active
    ((checker callback-mutation-checker)
     (configuration configuration)
     (definition-source string))
  "Invoke CHECKER's injected active-image callback."
  (or (funcall (callback-mutation-checker-active-callback checker)
               configuration
               definition-source)
      ""))

(-> self-repair-check-mutations
    (configuration mutation-checker string &key (:mutations list)) string)
(defun self-repair-check-mutations (configuration checker source &key mutations)
  "Run the configured active-state checker and journal its result for MUTATIONS."
  (let ((identifier (mutation-identifier-allocate configuration))
        (scope      (mutation-checker-verification-scope checker)))
    (handler-case
        (multiple-value-prog1
            (mutation-checker-check-active checker configuration source)
          (mutation-journal-append
           configuration
           (list :mutation :kind ':verification :id identifier
                 :mutations mutations :verification-scope scope :result ':passed)))
      (error (condition)
        (mutation-journal-append
         configuration
         (list :mutation :kind ':verification :id identifier
               :mutations mutations :verification-scope scope :result ':failed))
        (error condition)))))

(-> tool-context-effective-mutation-checker (tool-context) mutation-checker)
(defun tool-context-effective-mutation-checker (context)
  "Return CONTEXT's checker or a production checker when none was injected."
  (or (tool-context-mutation-checker context)
      (make-instance 'standard-mutation-checker)))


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
