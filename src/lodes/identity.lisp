(in-package #:autolith)

;;;; -- Lode Identity --

(defclass lode-identity ()
  ((source
    :initarg       :source
    :reader        lode-identity-source
    :type          non-empty-string
    :documentation "The requested git repository URL or local checkout path.")
   (commit
    :initarg       :commit
    :reader        lode-identity-commit
    :type          non-empty-string
    :documentation "The exact git commit the requested ref resolved to."))
  (:documentation "The identity of one resolved lode: git source plus commit.

A ref that resolves to another commit names another identity. One identity means
one exact checkout of one repository."))

(-> lode-identity-p (t) boolean)
(defun lode-identity-p (value)
  "Return true when VALUE is a resolved lode identity."
  (typep value 'lode-identity))

(-> lode-identity-equal-p (t t) boolean)
(defun lode-identity-equal-p (left right)
  "Return true when LEFT and RIGHT name the same source and resolved commit."
  (and (lode-identity-p left)
       (lode-identity-p right)
       (string= (lode-identity-source left)
                (lode-identity-source right))
       (string= (lode-identity-commit left)
                (lode-identity-commit right))
       t))

(-> lode-identity->form (lode-identity) list)
(defun lode-identity->form (identity)
  "Return IDENTITY as a portable readable form."
  (list :plugin-identity
        :source (copy-seq (lode-identity-source identity))
        :commit (copy-seq (lode-identity-commit identity))))

(defmethod print-object ((identity lode-identity) stream)
  "Print IDENTITY as its source and resolved commit."
  (print-unreadable-object (identity stream :type t)
    (format stream "~S ~S"
            (lode-identity-source identity)
            (lode-identity-commit identity))))
