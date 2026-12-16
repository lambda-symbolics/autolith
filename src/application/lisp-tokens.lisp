(in-package #:autolith)

;;;; -- Lisp Tokens --

(-> application--lisp-simple-symbol-name-p (string) boolean)
(defun application--lisp-simple-symbol-name-p (name)
  "Return whether NAME is a conservative unescaped Lisp symbol token."
  (and (non-empty-string-p name)
       (alpha-char-p (char name 0))
       (every (lambda (character)
                (or (alphanumericp character)
                    (find character "-+*/<>=!?$%_&~^." :test #'char=)))
              name)))

(-> application--lisp-escaped-symbol-name (string) string)
(defun application--lisp-escaped-symbol-name (name)
  "Return NAME as a Common Lisp multiple-escape symbol token."
  (with-output-to-string (stream)
    (write-char #\| stream)
    (loop for character across name
          do
             (when (find character "\\|" :test #'char=)
               (write-char #\\ stream))
             (write-char character stream))
    (write-char #\| stream)))

(-> application--lisp-symbol-token (string) string)
(defun application--lisp-symbol-token (name)
  "Return NAME as one reader-safe unqualified Lisp symbol token."
  (if (application--lisp-simple-symbol-name-p name)
      name
      (application--lisp-escaped-symbol-name name)))

(-> application--lisp-key-token (string) string)
(defun application--lisp-key-token (name)
  "Return a reader-safe local call key naming JSON property NAME exactly.

Plain keywords are upcased by the reader and lowercased at the local call
boundary. Escape mixed-case names; use strings for names with uppercase
letters but no lowercase letters."
  (cond
    ((notany #'upper-case-p name)
     (format nil ":~A" (application--lisp-symbol-token name)))
    ((some #'lower-case-p name)
     (format nil ":~A" (application--lisp-escaped-symbol-name name)))
    (t
     (prin1-to-string name))))
