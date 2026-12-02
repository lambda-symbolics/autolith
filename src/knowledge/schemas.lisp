(in-package #:autolith)

(defparameter *knowledge-identifier-digits* 20
  "The hexadecimal digits of a digest identifier after its one-letter prefix.")

(-> knowledge-digest-identifier (character t) string)
(defun knowledge-digest-identifier (prefix value)
  "Return PREFIX followed by digest digits identifying portable VALUE."
  (format nil "~C~A"
          prefix
          (subseq (fact-source-text-digest
                   (with-standard-io-syntax
                     (let ((*print-readably* nil))
                       (prin1-to-string value))))
                  0 *knowledge-identifier-digits*)))

(-> knowledge-claim-identifier
    (list &key (:scope fact-scope) (:workspace (option string)) (:owner (option string))) string)
(defun knowledge-claim-identifier (proposition &key scope workspace owner)
  "Return a deterministic idsmall for PROPOSITION within one ownership boundary."
  (let ((digest (parse-integer
                 (knowledge-digest-identifier #\c (if (eq scope ':personal)
                                                     (list scope workspace owner proposition)
                                                     (list scope workspace proposition)))
                 :start 1 :radix 16)))
    (identifier-from-seed (ldb (byte 32 0) digest)
                          (mod (ash digest -32) (identifier-base)))))

(-> knowledge-make-schema (&rest t) list)
(defun knowledge-make-schema (&rest options)
  "Return a schema from OPTIONS."
  (with-knowledge-errors (apply #'datalisp:make-schema options)))

(-> knowledge-make-proposition (list list &key (:negated boolean)) list)
(defun knowledge-make-proposition (schema inputs &key negated)
  "Return the proposition applying SCHEMA to INPUTS."
  (with-knowledge-errors
    (datalisp:make-proposition schema
                               (if (proper-list-p inputs)
                                   (mapcar (lambda (value) (if (json-false-p value) ':false value)) inputs)
                                   inputs)
                               :negated negated)))

(-> knowledge-schema-from-json (t) list)
(defun knowledge-schema-from-json (object)
  "Read a predicate schema from its JSON definition."
  (unless (hash-table-p object)
    (knowledge--fail ':invalid-schema object "Schema definition must be an object."))
  (let ((arguments (gethash "arguments" object))
        (key       (gethash "key" object)))
    (unless (and (vectorp arguments) (not (stringp arguments)))
      (knowledge--fail ':invalid-schema object "Schema arguments must be an array."))
    (unless (or (null key) (and (vectorp key) (not (stringp key))))
      (knowledge--fail ':invalid-schema object "Schema key must be an array."))
    (knowledge-make-schema
     :predicate   (gethash "predicate" object)
     :arguments
     (map 'list
          (lambda (argument)
            (unless (and (hash-table-p argument) (stringp (gethash "type" argument)))
              (knowledge--fail ':invalid-schema argument "An argument needs a name and a type."))
            (append (list :name (gethash "name" argument)
                          :type (intern (string-upcase (gethash "type" argument)) :keyword))
                    (when (gethash "unit" argument) (list :unit (gethash "unit" argument)))))
          arguments)
     :key         (coerce key 'list)
     :template    (gethash "template" object)
     :description (gethash "description" object))))
