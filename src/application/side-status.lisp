(in-package #:autolith)

;;;; -- Display-Only History --

(-> application-side-status--validate-record (conversation list) list)
(defun application-side-status--validate-record (conversation properties)
  "Validate the stored notice document in PROPERTIES before replay."
  (unless (and (record-check
                properties :properties-p t :keyword-keys-p t :maximum-length 8
                :fields '((:indicator :seq :required t)
                          (:indicator :time :required t)
                          (:indicator :source :required t)
                          (:indicator :document :required t)))
               (typep (getf properties :seq) '(integer 1))
               (typep (getf properties :time) 'timestamp)
               (typep (getf properties :source) 'string)
               (<= (length (getf properties :source)) 4096)
               (let ((document (getf properties :document)))
                 (and (proper-list-p document)
                      (evenp (length document))
                      (document-p document))))
    (conversation--record-error conversation properties
                                "A persisted side status has invalid display data."))
  properties)

(defmethod conversation--project-record
    ((kind (eql :side-status)) (conversation conversation) properties)
  "Validate display-only history without adding input or operation context."
  (declare (ignore kind))
  (application-side-status--validate-record conversation properties)
  nil)

(-> application-side-status-append (conversation string list) list)
(defun application-side-status-append (conversation source document)
  "Append DOCUMENT to CONVERSATION and return the durable notice record."
  (let ((properties (list :source   (conversation-user-operation--bounded-text source 4096)
                          :document document)))
    (application-side-status--validate-record
     conversation (list* :seq  (conversation-next-sequence conversation)
                         :time (get-universal-time) properties))
    (conversation-append-record conversation (list* :side-status properties))))

(-> application-side-status-present (application string list) null)
(defun application-side-status-present (application source document)
  "Persist DOCUMENT for display in the current conversation of APPLICATION."
  (application-side-status-append (application-conversation application) source document)
  nil)
