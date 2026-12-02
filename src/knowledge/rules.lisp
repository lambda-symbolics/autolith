(in-package #:autolith)

(-> knowledge--normalize-pattern-input (t) t)
(defun knowledge--normalize-pattern-input (value)
  "Convert the JSON false marker in pattern input to a Lisp boolean term."
  (cond ((json-false-p value)
         ':false)
        ((consp value)
         (cons (knowledge--normalize-pattern-input (first value))
               (knowledge--normalize-pattern-input (rest value))))
        ((and (vectorp value) (not (stringp value)))
         (map 'vector #'knowledge--normalize-pattern-input value))
        (t
         value)))

(-> knowledge--pattern-from-input (t function &key (:negatable boolean)) list)
(defun knowledge--pattern-from-input (value schema-function &key negatable)
  "Return a canonical pattern for VALUE."
  (with-knowledge-errors
    (datalisp:parse-pattern (knowledge--normalize-pattern-input value) schema-function :negatable negatable)))

(-> knowledge-make-rule (&rest t) list)
(defun knowledge-make-rule (&rest options)
  "Return a validated rule from OPTIONS."
  (let ((options (copy-list options)))
    (loop for (key value) on options by (lambda (tail) (rest (rest tail)))
          if (member key '(:premises :conclusion))
            do (setf (getf options key) (knowledge--normalize-pattern-input value)))
    (with-knowledge-errors (apply #'datalisp:make-rule options))))

;;;; -- Stored Rules --

(-> knowledge-base-rule (knowledge-base string &key (:workspace (option string)))
    (option list))
(defun knowledge-base-rule (base identifier &key workspace)
  "Return the entry of rule IDENTIFIER visible from WORKSPACE, preferring its own."
  (or (and workspace
           (gethash (list ':workspace workspace identifier) (knowledge-base-rules base)))
      (gethash (list ':global nil identifier) (knowledge-base-rules base))))

(-> knowledge-rule-entry-version (list integer) (option list))
(defun knowledge-rule-entry-version (entry version)
  "Return VERSION's plist from rule ENTRY, or NIL."
  (find version (getf entry :versions) :key (lambda (item) (getf item :version))))

(-> knowledge-base-rule-entries (knowledge-base &key (:workspace (option string))) list)
(defun knowledge-base-rule-entries (base &key workspace)
  "Return every rule entry visible from WORKSPACE."
  (loop for entry being the hash-values of (knowledge-base-rules base)
        when (knowledge-visible-p (getf entry :scope) (getf entry :workspace) workspace)
          collect entry))

(-> knowledge-base-active-rules (knowledge-base &key (:workspace (option string))) list)
(defun knowledge-base-active-rules (base &key workspace)
  "Return (ENTRY VERSION RULE) for each active rule visible from WORKSPACE."
  (loop for entry in (knowledge-base-rule-entries base :workspace workspace)
        for version = (getf entry :active)
        when version
          collect (list entry version
                        (getf (knowledge-rule-entry-version entry version) :rule))))

(-> knowledge--rule-owner-key (list) list)
(defun knowledge--rule-owner-key (entry)
  "Return rule ENTRY's (SCOPE WORKSPACE IDENTIFIER) key."
  (list (getf entry :scope) (getf entry :workspace) (getf entry :id)))

(-> knowledge--check-acyclic
    (knowledge-base list &key (:rule list) (:workspace (option string)))
    null)
(defun knowledge--check-acyclic (base key &key rule workspace)
  "Refuse RULE under KEY when it would make the visible active rules cyclic."
  (unless (rules-acyclic-p
           (cons rule
                 (loop for (entry nil active) in (knowledge-base-active-rules
                                                  base :workspace workspace)
                       unless (equal (knowledge--rule-owner-key entry) key)
                         collect active)))
    (knowledge--fail ':rule-cycle (getf (rest rule) :id)
                     "Rule ~A would make a predicate depend on itself through other rules."
                     (getf (rest rule) :id)))
  nil)

(-> knowledge--plan-rule-definition
    (knowledge-base list &key (:scope knowledge-scope) (:workspace (option string))
                               (:viewer (option string)) (:source-conversation (option string))
                               (:check-cycle-p boolean) (:now timestamp))
    (values list list boolean))
(defun knowledge--plan-rule-definition
    (base rule &key scope workspace viewer source-conversation (check-cycle-p t) (now (get-universal-time)))
  "Return the records, result and write flag for defining RULE against BASE.

If CHECK-CYCLE-P is false, skip cycle validation."
  (let* ((prepared (knowledge-make-rule
                    :id          (getf rule :id)
                    :premises    (getf rule :premises)
                    :guards      (getf rule :guards)
                    :bindings    (getf rule :bindings)
                    :conclusion  (getf rule :conclusion)
                    :description (getf rule :description)
                    :schema-function
                    (lambda (predicate)
                      (knowledge-base-schema base predicate
                                              :workspace (and (eq scope ':workspace)
                                                              viewer)))))
         (key      (list scope workspace (getf rule :id)))
         (entry    (gethash key (knowledge-base-rules base)))
         (latest   (first (last (getf entry :versions)))))
    (when check-cycle-p
      (knowledge--check-acyclic base key :rule prepared :workspace viewer))
    (if (and latest (equal (getf latest :rule) prepared)
             (eql (getf entry :active) (getf latest :version)))
        (values nil (list (getf rule :id) (getf latest :version) nil) nil)
        (values (list (list :rule-defined
                            :version *knowledge-format-version*
                            :scope               scope
                            :workspace           workspace
                            :rule                prepared
                            :activation          ':automatic
                            :time                now
                            :source-conversation source-conversation))
                (list (getf rule :id) (1+ (length (getf entry :versions))) t)
                t))))

(-> knowledge--plan-rule-retirement
    (knowledge-base string &key (:scope knowledge-scope) (:workspace (option string)) (:now timestamp))
    (values list integer boolean))
(defun knowledge--plan-rule-retirement (base id &key scope workspace now)
  "Return the records, latest version and write-p for deactivating RULE ID."
  (let* ((entry   (gethash (list scope workspace id) (knowledge-base-rules base)))
         (version (length (getf entry :versions))))
    (unless entry
      (knowledge--fail ':unknown-rule id "No ~(~A~) rule ~A exists." scope id))
    (if (null (getf entry :active))
        (values nil version nil)
        (values (list (list :rule-retired :version *knowledge-format-version*
                            :scope scope :workspace workspace :id id
                            :rule-version version :time now))
                version t))))

(-> knowledge-retire-rule (configuration string &key (:scope knowledge-scope)) integer)
(defun knowledge-retire-rule (configuration id &key (scope ':workspace))
  "Deactivate rule ID and return its latest version; its conclusions lose that support."
  (let ((workspace (knowledge--owner configuration scope)))
    (knowledge-transact
     configuration
     (lambda (base)
       (knowledge--plan-rule-retirement base id :scope scope :workspace workspace
                                               :now (get-universal-time))))))
