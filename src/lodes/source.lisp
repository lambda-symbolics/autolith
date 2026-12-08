(in-package #:autolith)

;;;; -- Lode Source Specifications --

(defparameter *lode-source-spec-maximum-depth* 32
  "The maximum nesting depth of a lode source specification.")

(defparameter *lode-source-spec-maximum-nodes* 16384
  "The maximum number of values in a lode source specification.")

(-> lode--source-spec-error (string &rest t) null)
(defun lode--source-spec-error (control &rest arguments)
  "Signal an invalid lode source specification described by CONTROL and ARGUMENTS."
  (error 'lode-declaration-error
         :message (apply #'format nil control arguments)
         :field   ':source))

(-> lode--source-spec-copy (t) t)
(defun lode--source-spec-copy (specification)
  "Return a detached copy of SPECIFICATION and validate that it is portable data."
  (handler-case
      (portable-value-map
       specification
       (lambda (value children)
         (typecase value
           (string
            (copy-seq value))
           ((or symbol number character)
            value)
           (vector
            (map 'vector children value))
           (t
            (lode--source-spec-error
             "A source specification contains a value that is not portable data."))))
       :containers-p     t
       :proper-lists-p   t
       :list             #'identity
       :maximum-depth    *lode-source-spec-maximum-depth*
       :maximum-nodes    *lode-source-spec-maximum-nodes*
       :list-node-policy ':container)
    (portable-value-error ()
      (lode--source-spec-error
       "A source specification is cyclic or exceeds its structural bounds."))))

(-> lode-source-spec-check (t) list)
(defun lode-source-spec-check (specification)
  "Return SPECIFICATION after validating its generic source shape.

A valid specification is a proper list containing a source-kind keyword, a
nonempty location string, and a keyword option plist. The options must form a
proper list of distinct keywords with portable data values. Fetchers and
kind-specific rules belong to a later phase."
  (unless (and (proper-list-p specification)
               (>= (length specification) 2))
    (lode--source-spec-error
     "A source specification must be a proper list with a kind and a location."))
  (let ((kind     (first specification))
        (location (second specification))
        (options  (rest (rest specification))))
    (unless (keywordp kind)
      (lode--source-spec-error
       "A source specification kind must be a keyword, not ~S." kind))
    (unless (non-empty-string-p location)
      (lode--source-spec-error
       "A source specification location must be a nonempty string, not ~S."
       location))
    (unless (and (proper-list-p options)
                 (evenp (length options)))
      (lode--source-spec-error
       "A source specification needs a proper option plist, not ~S." options))
    (let ((keys nil))
      (loop for index from 0 below (length options) by 2
            for key = (nth index options)
            do (unless (keywordp key)
                 (lode--source-spec-error
                  "A source specification option key must be a keyword, not ~S."
                  key))
               (when (member key keys :test #'eq)
                 (lode--source-spec-error
                  "A source specification option ~S appears more than once." key))
               (push key keys)))
    (lode--source-spec-copy specification)
    specification))

(-> lode-source-spec-p (t) boolean)
(defun lode-source-spec-p (value)
  "Return true when VALUE is a valid generic lode source specification."
  (handler-case
      (progn (lode-source-spec-check value) t)
    (lode-declaration-error () nil)))

(-> lode-source-kind (list) keyword)
(defun lode-source-kind (specification)
  "Return the source-kind keyword of SPECIFICATION."
  (first specification))

(-> lode-source-location (list) non-empty-string)
(defun lode-source-location (specification)
  "Return the location string of SPECIFICATION."
  (second specification))

(-> lode-source-options (list) list)
(defun lode-source-options (specification)
  "Return the keyword option plist of SPECIFICATION."
  (rest (rest specification)))

(-> lode--hex-string-p (t) boolean)
(defun lode--hex-string-p (value)
  "Return true when VALUE is a 4 to 64 character hexadecimal string."
  (and (stringp value)
       (<= 4 (length value) 64)
       (every (lambda (character)
                (or (char<= #\0 character #\9)
                    (char<= #\a character #\f)
                    (char<= #\A character #\F)))
              value)
       t))
