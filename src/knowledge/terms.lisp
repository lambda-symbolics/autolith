(in-package #:autolith)

(-> knowledge--fail (keyword t string &rest t) nil)
(defun knowledge--fail (code subject control &rest arguments)
  "Signal a knowledge error with CODE about SUBJECT."
  (error 'knowledge-error :code code :subject subject :message (apply #'format nil control arguments)))

(defmacro with-knowledge-errors (&body body)
  "Translate Datalisp errors to Autolith knowledge errors."
  `(handler-case (progn ,@body)
     (datalisp:datalisp-error (condition)
       (error 'knowledge-error :code   (datalisp:datalisp-error-code condition)
                              :subject (datalisp:datalisp-error-subject condition)
                              :message (datalisp:datalisp-error-message condition)))))

(-> knowledge-term-from-input (t keyword) t)
(defun knowledge-term-from-input (value type)
  "Return a canonical term of TYPE from VALUE."
  (with-knowledge-errors
    (datalisp:term-from-input (if (json-false-p value) ':false value) type)))

(-> knowledge-term->json (t) t)
(defun knowledge-term->json (term)
  "Return TERM as the JSON value a model reads and can write back."
  (case (term-type-of term)
    (:string
     term)
    (:number
     (knowledge--number-json term))
    (:boolean
     (if (eq term :true) t (json-false)))
    ((:instant :date)
     (second term))
    (:duration
     (format nil "PT~DS" (second term)))
    (:quantity
     (json-object "magnitude" (knowledge--number-json (second term))
                  "unit" (third term)))
    (otherwise
     (format nil "~S" term))))

(-> knowledge--number-json (rational) real)
(defun knowledge--number-json (number)
  "Return NUMBER as an integer or double float for JSON."
  (if (integerp number) number (float number 1d0)))
