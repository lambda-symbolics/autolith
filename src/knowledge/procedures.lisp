(in-package #:autolith)

;;;; -- Procedures --

;;; Procedures are Lisp functions stored in the knowledge log of a workspace.
;;; The source forms contain keyword parameters and documentation strings.

(-> procedure--lambda-list-valid-p (t) boolean)
(defun procedure--lambda-list-valid-p (lambda-list)
  "Return true if LAMBDA-LIST is a valid keyword-only lambda list."
  (and (proper-list-p lambda-list)
       (or (null lambda-list) (eq (first lambda-list) '&key))
       (handler-case
           (multiple-value-bind (required optional rest keywords allow-other-keys auxiliary)
               (parse-ordinary-lambda-list lambda-list)
             (declare (ignore allow-other-keys))
             (let ((names (append
                           (loop for specification in keywords
                               append (cons (second (first specification))
                                            (when (third specification)
                                              (list (third specification)))))
                           (mapcar #'first auxiliary))))
               (and (null required)
                    (null optional)
                    (null rest)
                    (every (lambda (name)
                             (and (symbolp name)
                                  (not (constantp name))
                                  (not (member name lambda-list-keywords))))
                           names)
                    (= (length names) (length (remove-duplicates names)))
                    t)))
         (program-error () nil))))

(-> procedure-form (string) list)
(defun procedure-form (source)
  "Return the LAMBDA form read from SOURCE.

Signal KNOWLEDGE-ERROR if SOURCE is not a LAMBDA form that has keyword parameters,
a documentation string and a body."
  (let ((form (handler-case (self-read-form source :read-eval nil)
                (error (condition)
                  (knowledge--fail ':invalid-procedure source
                                   "The source cannot be read: ~A" condition)))))
    (unless (and (proper-list-p form)
                 (>= (length form) 4)
                 (eq (first form) 'lambda)
                 (procedure--lambda-list-valid-p (second form))
                 (stringp (third form)))
      (knowledge--fail ':invalid-procedure source
                       "The source must be a LAMBDA form that has keyword parameters, a documentation string and a body."))
    form))

(-> procedure-signature (list) string)
(defun procedure-signature (entry)
  "Return the name and the lambda list of the procedure ENTRY, such as \"report (&key quarter)\"."
  (let ((*package*    (find-package '#:autolith))
        (*print-case* :downcase))
    (format nil "~A ~S" (getf entry :id) (second (procedure-form (getf entry :source))))))

(-> procedure-documentation (list) string)
(defun procedure-documentation (entry)
  "Return the documentation string of the procedure ENTRY."
  (third (procedure-form (getf entry :source))))


;;;; -- Stored Procedures --

(-> procedure-record-valid-p (t) boolean)
(defun procedure-record-valid-p (record)
  "Return true if RECORD is a well-formed procedure record.

Step-procedure records are accepted until the next knowledge-log format migration."
  (let ((properties (rest record)))
    (and (eq (getf properties :scope) ':workspace)
         (non-empty-string-p (getf properties :workspace))
         (typep (getf properties :time) 'timestamp)
         (case (first record)
           (:lisp-procedure-defined
            (and (knowledge-rule-name-p (getf properties :id))
                 (stringp (getf properties :source))))
           (:lisp-procedure-retired
            (knowledge-rule-name-p (getf properties :id)))
           ((:procedure-defined :procedure-admitted :procedure-retired :procedure-run)
            (or (getf properties :procedure)
                (knowledge-rule-name-p (getf properties :id)))))
         t)))

(-> procedure-entry-reduce ((option list) list) (option list))
(defun procedure-entry-reduce (entry record)
  "Return the procedure entry after applying RECORD without modifying ENTRY.

Entries contain :ID, :SOURCE, :TIME and :RETIRED-P. Return NIL if RECORD
adds no procedure entry."
  (let ((properties (rest record)))
    (case (first record)
      (:lisp-procedure-defined
       (when (getf properties :source)
         (list :id        (getf properties :id)
               :source    (getf properties :source)
               :time      (getf properties :time)
               :retired-p nil)))
      (:lisp-procedure-retired
       (when entry
         (let ((entry (copy-list entry)))
           (setf (getf entry :retired-p) t)
           entry))))))

(-> knowledge-base-procedure (knowledge-base string string) (option list))
(defun knowledge-base-procedure (base workspace identifier)
  "Return the procedure entry named IDENTIFIER of WORKSPACE in BASE, or NIL."
  (gethash (list workspace identifier) (knowledge-base-procedures-table base)))

(-> knowledge-base-procedures (knowledge-base string) list)
(defun knowledge-base-procedures (base workspace)
  "Return the procedure entries of WORKSPACE in BASE, ordered by name."
  (let ((entries nil))
    (maphash (lambda (key entry)
               (when (equal (first key) workspace)
                 (push entry entries)))
             (knowledge-base-procedures-table base))
    (sort entries #'string< :key (lambda (entry) (getf entry :id)))))

(-> procedure--definition-record
    (string string string &key (:now timestamp) (:version (option integer))
                           (:source-conversation (option string)))
    list)
(defun procedure--definition-record
    (workspace identifier source &key now version (source-conversation nil source-conversation-p))
  "Return the record that defines IDENTIFIER in WORKSPACE from SOURCE at NOW.

Include VERSION if non-NIL. Include SOURCE-CONVERSATION if supplied."
  `(:lisp-procedure-defined
    ,@(if version (list :version version))
    :scope :workspace :workspace ,workspace :id ,identifier :source ,source :time ,now
    ,@(if source-conversation-p (list :source-conversation source-conversation))))

(-> procedure--retirement-record (string string timestamp) list)
(defun procedure--retirement-record (workspace identifier now)
  "Return the record that retires IDENTIFIER in WORKSPACE at NOW."
  (list :lisp-procedure-retired :scope ':workspace :workspace workspace :id identifier :time now))

(-> procedure-define
    (configuration string string &key (:source-conversation (option string)))
    null)
(defun procedure-define (configuration identifier source &key source-conversation)
  "Record SOURCE as the procedure IDENTIFIER of the workspace of CONFIGURATION.

Signal KNOWLEDGE-ERROR if IDENTIFIER is not a valid name or SOURCE is not a
valid procedure."
  (unless (knowledge-rule-name-p identifier)
    (knowledge--fail ':invalid-procedure identifier
                     "Procedure names only contain lowercase letters, digits, hyphens and dots."))
  (procedure-form source)
  (knowledge-transact
   configuration
   (lambda (base)
     (declare (ignore base))
     (values (list (procedure--definition-record (knowledge--workspace configuration) identifier source
                                                :now                 (get-universal-time)
                                                :version             *knowledge-format-version*
                                                :source-conversation source-conversation))
             nil
             t)))
  nil)

(-> procedure-retire (configuration string) boolean)
(defun procedure-retire (configuration identifier)
  "Retire the procedure IDENTIFIER until it is defined again.

Return true if it was not already retired."
  (let ((workspace (knowledge--workspace configuration)))
    (knowledge-transact
     configuration
     (lambda (base)
       (let ((entry (knowledge-base-procedure base workspace identifier)))
         (unless entry
           (knowledge--fail ':unknown-procedure identifier "No procedure is named ~A." identifier))
         (if (getf entry :retired-p)
             (values nil nil nil)
             (values (list (procedure--retirement-record workspace identifier (get-universal-time)))
                     t
                     t)))))))
