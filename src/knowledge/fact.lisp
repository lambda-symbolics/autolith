(in-package #:autolith)

;;;; -- Facts --

(defclass fact (relation-node)
  ((scope
    :initarg       :scope
    :reader        fact-scope
    :type          fact-scope
    :documentation "Whether the fact is personal, global or workspace-local.")
   (workspace
    :initarg       :workspace
    :initform      nil
    :reader        fact-workspace
    :type          (option string)
    :documentation "The workspace owning a workspace fact.")
   (owner
    :initarg       :owner
    :initform      nil
    :reader        fact-owner
    :type          (option string)
    :documentation "The durable participant owning a personal fact.")
   (created-at
    :initarg       :created-at
    :initform      0
    :reader        fact-created-at
    :type          timestamp
    :documentation "The creation time as Common Lisp universal time.")
   (updated-at
    :initarg       :updated-at
    :initform      0
    :reader        fact-updated-at
    :type          timestamp
    :documentation "The newest stored revision time.")
   (title
    :initarg       :title
    :initform      nil
    :reader        fact-title
    :type          (option string)
    :documentation "An optional retrieval-oriented title.")
   (content
    :initarg       :content
    :initform      nil
    :reader        fact-content
    :type          (option string)
    :documentation "The assertion in prose, independent of its optional formal proposition.")
   (tags
    :initarg       :tags
    :initform      nil
    :reader        fact-tags
    :type          list
    :documentation "Retrieval terms attached to the fact.")
   (source-conversation
    :initarg       :source-conversation
    :initform      nil
    :reader        fact-source-conversation
    :type          (option string)
    :documentation "The conversation that most recently wrote the fact.")
   (sources
    :initarg       :sources
    :initform      nil
    :reader        fact-sources
    :type          list
    :documentation "The source observations supporting the stored assertion.")
   (premises
    :initarg       :premises
    :initform      nil
    :reader        fact-premises
    :type          list
    :documentation "The fact dependencies and their observed revisions.")
   (supports
    :initarg       :supports
    :initform      nil
    :accessor      fact-supports
    :type          list
    :documentation "The evaluated stored supports and their provenance.")
   (text
    :initform      nil
    :accessor      fact--text
    :type          (option string)
    :documentation "The rendered assertion, computed once for this view.")
   (haystack
    :initform      nil
    :accessor      fact--haystack
    :type          (option string)
    :documentation "The searchable text, computed once for this view."))
  (:documentation "One remembered assertion, with optional prose and a formal proposition."))
