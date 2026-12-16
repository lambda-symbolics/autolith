(in-package #:autolith)

;;;; -- Mutable State Change Presentation --

(-> application--single-resource-operation-p (t) boolean)
(defun application--single-resource-operation-p (operations)
  "Return whether OPERATIONS is exactly one JSON operation vector."
  (and (vectorp operations)
       (not (stringp operations))
       (= (length operations) 1)))


;;; Agenda changes

(-> application--agenda-item-document (agenda-status string list) string)
(defun application--agenda-item-document (status text fact-identifiers)
  "Return one stable editable line document for an agenda item."
  (format nil "status: ~(~A~)~%text: ~A~%fact-ids: ~:[none~;~:*~{~A~^, ~}~]"
          status text fact-identifiers))

(-> application--agenda-item->document (agenda-item) string)
(defun application--agenda-item->document (item)
  "Return ITEM as one stable editable line document."
  (application--agenda-item-document
   (agenda-item-status item)
   (agenda-item-text item)
   (agenda-item-fact-identifiers item)))

(-> application--agenda-record-item
    ((option workspace-agenda) non-empty-string)
    (option agenda-item))
(defun application--agenda-record-item (record identifier)
  "Return agenda item IDENTIFIER from RECORD, when present."
  (and record
       (find identifier
             (workspace-agenda-items record)
             :test #'string=
             :key  #'agenda-item-identifier)))

(-> application--call-with-observation-state
    (transcript-presenter string string &key (:state-class symbol) (:observation-class symbol)
                                     (:function function))
    *)
(defun application--call-with-observation-state
    (application uri revision &key state-class observation-class function)
  "Call FUNCTION with the retained state and observation while holding their lock.

Return NIL and NIL when the application's conversation does not own a matching
observation. Otherwise return FUNCTION's values."
  (block nil
    (unless (and (typep application 'application) (slot-boundp application 'conversation)
                 (non-empty-string-p uri)
                 (non-empty-string-p revision))
      (return (values nil nil)))
    (let ((conversation (application-conversation application)))
      (unless (typep conversation 'conversation)
        (return (values nil nil)))
      (with-recursive-lock-held
          ((conversation-resource-observation-lock conversation))
        (let* ((state       (resource-observation-state-find
                             (conversation-resource-observations conversation)
                             revision
                             state-class))
               (observation (and state (resource-observation-state-observation state))))
          (if (and observation
                   (typep observation observation-class)
                   (string= uri (resource-observation-uri observation)))
              (funcall function state observation)
              (values nil nil)))))))

(-> application--agenda-resource-record
    (transcript-presenter string string)
    (values (option workspace-agenda) boolean))
(defun application--agenda-resource-record (application uri revision)
  "Return the exact observed agenda record for URI and REVISION, when retained."
  (application--call-with-observation-state
   application uri revision
   :state-class       'agenda-observation-state
   :observation-class 'agenda-observation
   :function          (lambda (state observation)
                        (declare (ignore state))
                        (let* ((snapshot (agenda-observation-snapshot observation))
                               (form     (getf snapshot :record)))
                          (cond
                            ((null form)
                             (values nil t))
                            ((agenda--record-form-p form *agenda-version*)
                             (values (agenda--record-form->record form *agenda-version*) t))
                            (t
                             (values nil nil)))))))

(-> application--agenda-operation-change-documents
    (json-object (option workspace-agenda))
    (values (option string) (option string)
            (option integer) (option integer) boolean))
(defun application--agenda-operation-change-documents (operation record)
  "Return before and after agenda item documents for OPERATION against RECORD."
  (handler-case
      (let ((normalized (agenda-resource--normalize-operation operation)))
        (case (getf normalized :kind)
          (:add
           (values
            nil
            (application--agenda-item-document
             (getf normalized :status)
             (getf normalized :text)
             (getf normalized :fact-identifiers))
            nil 1 t))
          (:update
           (if-let ((item
                      (application--agenda-record-item
                       record (getf normalized :identifier))))
               (values
                (application--agenda-item->document item)
                (application--agenda-item-document
                 (or (getf normalized :status) (agenda-item-status item))
                 (or (getf normalized :text) (agenda-item-text item))
                 (if (getf normalized :fact-identifiers-supplied-p)
                     (getf normalized :fact-identifiers)
                     (agenda-item-fact-identifiers item)))
                1 1 t)
               (values nil nil nil nil nil)))
          (:remove
           (if-let ((item
                      (application--agenda-record-item
                       record (getf normalized :identifier))))
               (values (application--agenda-item->document item)
                       nil 1 nil t)
               (values nil nil nil nil nil)))
          (otherwise
           (values nil nil nil nil nil))))
    (error ()
      (values nil nil nil nil nil))))

(-> application--agenda-operation-change-rows
    (json-object (option workspace-agenda))
    (option list))
(defun application--agenda-operation-change-rows (operation record)
  "Return the shared colored line view for one agenda OPERATION."
  (multiple-value-bind (old-text new-text old-start-line new-start-line available-p)
      (application--agenda-operation-change-documents operation record)
    (and available-p
         (change-viewer-render
          :removed-content    old-text
          :added-content      new-text
          :removed-start-line old-start-line
          :added-start-line   new-start-line))))


;;; Fact changes

(-> application--fact-document
    (&key (:title (option string)) (:content (option string)) (:scope fact-scope) (:tags list) (:proposition t)) string)
(defun application--fact-document (&key title content scope tags proposition)
  "Return a line document for editable fact fields and a submitted proposition."
  (format nil "title: ~A~%scope: ~(~A~)~%tags: ~:[none~;~:*~{~A~^, ~}~]~%proposition: ~A~%content:~%~A"
          (or title "") scope tags (or proposition "none") (or content "")))

(-> application--fact-resource-observation
    (transcript-presenter string string)
    (values (option fact-observation) boolean))
(defun application--fact-resource-observation (application uri revision)
  "Return the exact retained fact observation for URI and REVISION."
  (application--call-with-observation-state
   application uri revision
   :state-class       'fact-observation-state
   :observation-class 'fact-observation
   :function          (lambda (state observation)
                        (declare (ignore state))
                        (values observation t))))

(-> application--fact-observation-item
    (fact-observation)
    (option fact))
(defun application--fact-observation-item (observation)
  "Return the exact item value carried by OBSERVATION, when it is an item."
  (when (eq (getf (resource-observation-metadata observation) :kind) ':item)
    (when-let ((record (getf (fact-observation-snapshot observation) :record)))
      (fact--record->fact record))))

(-> application--fact-edit-document (json-object (option fact) fact-scope) string)
(defun application--fact-edit-document (operation before scope)
  "Return the proposed prose and proposition fields, retaining omitted values."
  (application--fact-document
   :title       (gethash "title" operation (and before (fact-title before)))
   :content     (gethash "content" operation (and before (fact-content before)))
   :tags        (multiple-value-bind (tags supplied-p) (fact-resource--operation-tags operation)
                  (if supplied-p tags (and before (fact-tags before))))
   :scope       scope
   :proposition (if (nth-value 1 (gethash "predicate" operation))
                    (json-encode (vector (gethash "predicate" operation) (gethash "arguments" operation)
                                         (gethash "negated" operation)))
                    (when (and before (node-proposition before))
                      (proposition-display (node-proposition before) (node-schema before))))))

(-> application--fact-resource-operation-change-documents
    (json-object fact-observation) (values (option string) (option string) (option integer) (option integer) boolean))
(defun application--fact-resource-operation-change-documents (operation observation)
  "Return before and after documents for one edit against its observation."
  (handler-case
      (let* ((kind (getf (resource-observation-metadata observation) :kind))
             (old  (application--fact-observation-item observation))
             (op   (gethash "op" operation)))
        (cond
          ((and (equal op "fact-assert") (member kind '(:relevant :workspace :global :personal)))
           (values nil (application--fact-edit-document
                        operation nil (or (fact-resource--operation-scope operation)
                                          (if (eq kind ':relevant) ':workspace kind))) nil 1 t))
          ((and old (equal op "fact-replace"))
           (values (application--fact-edit-document (json-object) old (fact-scope old))
                   (application--fact-edit-document operation old (or (fact-resource--operation-scope operation)
                                                                      (fact-scope old))) 1 1 t))
          ((and old (equal op "fact-retract"))
           (values (application--fact-edit-document (json-object) old (fact-scope old)) nil 1 nil t))
          (t
           (values nil nil nil nil nil))))
    (error ()
      (values nil nil nil nil nil))))

(-> application--fact-resource-operation-change-rows
    (json-object fact-observation)
    (option list))
(defun application--fact-resource-operation-change-rows
    (operation observation)
  "Return the shared colored line view for one fact resource OPERATION."
  (multiple-value-bind (old-text new-text old-start-line new-start-line available-p)
      (application--fact-resource-operation-change-documents operation observation)
    (and available-p
         (change-viewer-render
          :removed-content    old-text
          :added-content      new-text
          :removed-start-line old-start-line
          :added-start-line   new-start-line))))

;;; Resource edit dispatch

(-> application--file-observation-uri (transcript-presenter string string) string)
(defun application--file-observation-uri (application uri path)
  "Use a relative URI for files under the working directory without consulting the filesystem."
  (if (and (typep application 'application) (uiop:string-prefix-p "workspace:" uri))
      (handler-case
          (let ((file (uiop:parse-native-namestring path))
                (root (config :working-directory (application-configuration application))))
            (if (and (uiop:absolute-pathname-p file) (uiop:subpathp file root))
                (format nil "workspace:~A"
                        (workspace-file--encode-identifier (workspace-tool--relative-identifier file root)))
                uri))
        (error ()
          uri))
      uri))

(defmethod application-tool-call-entry
    ((tool resource-edit-presentation) (application transcript-presenter) (call list))
  "Present resource.edit operations through resource-specific change adapters."
  (declare (ignore tool))
  (let* ((arguments  (getf call :arguments))
         (uri        (let ((value (and arguments (json-get arguments "uri"))))
                       (if (stringp value) (resource-tool-identity value) "")))
         (revision
           (let ((value (and arguments (json-get arguments "base-revision"))))
             (if (stringp value) value "")))
         (operations (and arguments (json-get arguments "operations")))
         (path       (application--file-resource-path uri)))
    (application--tool-entry
     application
     :style  ':tool
     :header "▸ resource.edit"
     :rows
     (append
      (application--generic-argument-rows
       application arguments :excluded-keys '("operations"))
      (list nil)
      (cond
        (path
         (application--workspace-resource-operation-rows
          application operations
           :uri      (application--file-observation-uri application uri path)
           :revision revision
           :path     path))
        ((string= uri "agenda:current")
         (multiple-value-bind (record observed-p)
             (application--agenda-resource-record application uri revision)
           (application--resource-operation-rows
            application
            operations
            :change-rows-function
            (and observed-p
                 (application--single-resource-operation-p operations)
                 (lambda (operation index)
                   (declare (ignore index))
                   (application--agenda-operation-change-rows
                    operation record))))))
        ((uiop:string-prefix-p "fact:" uri)
         (multiple-value-bind (observation observed-p)
             (application--fact-resource-observation application uri revision)
           (application--resource-operation-rows
            application
            operations
            :change-rows-function
            (and observed-p
                 (application--single-resource-operation-p operations)
                 (lambda (operation index)
                   (declare (ignore index))
                   (application--fact-resource-operation-change-rows
                    operation observation))))))
        (t
         (application--resource-operation-rows application operations)))))))
