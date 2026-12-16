(in-package #:autolith)

;;;; -- Display-Only History --

(-> application-side-status--validate-record (conversation list) list)
(defun application-side-status--validate-record (conversation properties)
  "Validate bounded semantic output before replay without projecting model input.

The output is a notice document under :DOCUMENT or a list of terminal spans
under :SPANS."
  (unless (and (record-check
                properties :properties-p t :keyword-keys-p t :maximum-length 8
                :fields '((:indicator :seq :required t)
                          (:indicator :time :required t)
                          (:indicator :source :required t)))
               (typep (getf properties :seq) '(integer 1))
               (typep (getf properties :time) 'timestamp)
               (typep (getf properties :source) 'string)
               (<= (length (getf properties :source)) 4096)
               (let ((document (getf properties :document)))
                 (if document
                     (and (proper-list-p document)
                          (evenp (length document))
                          (document-p document))
                     (and (get-properties properties '(:spans))
                          (proper-list-p (getf properties :spans))
                          (<= (length (getf properties :spans)) 128)
                          (every #'terminal-span-p (getf properties :spans))
                          (<= (loop for span in (getf properties :spans)
                                    sum (length (terminal-span-text span)))
                              16384)))))
    (conversation--record-error conversation properties
                                "A persisted side status has invalid display data."))
  properties)

(defmethod conversation--project-record
    ((kind (eql :side-status)) (conversation conversation) properties)
  "Validate display-only history without adding input or operation context."
  (declare (ignore kind))
  (application-side-status--validate-record conversation properties)
  nil)

(-> application-side-status-present (application string list) null)
(defun application-side-status-present (application source output)
  "Persist OUTPUT once and present it with the same identity used after resume.

OUTPUT is a notice document, which is stored under :DOCUMENT, or a list of
terminal spans, which is stored under :SPANS."
  (let* ((conversation (application-conversation application))
         (properties   (list :source (conversation-user-operation--bounded-text source 4096)
                             (if (terminal-styled-text-p output) ':spans ':document) output)))
    (application-side-status--validate-record
     conversation (list* :seq  (conversation-next-sequence conversation)
                         :time (get-universal-time) properties))
    (conversation-append-record conversation (list* :side-status properties)))
  nil)
