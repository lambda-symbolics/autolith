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

(defmethod print-object ((identity lode-identity) stream)
  "Print IDENTITY as its source and resolved commit."
  (print-unreadable-object (identity stream :type t)
    (format stream "~S ~S"
            (lode-identity-source identity)
            (lode-identity-commit identity))))
