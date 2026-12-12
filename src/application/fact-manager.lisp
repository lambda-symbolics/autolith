(in-package #:autolith)

;;;; -- Fact Manager Interaction --

(defparameter *fact-manager-page-size* 16
  "The most facts in one browse descriptor.")

(-> fact-manager--message ((option string) list) string)
(defun fact-manager--message (notice spans)
  "Return a bounded plain message from NOTICE and the text of SPANS."
  (bounded-string
   (with-output-to-string (stream)
     (when notice (format stream "~A~%~%" notice))
     (dolist (span spans) (write-string (terminal-span-text span) stream)))
   :limit 16000))

(-> fact-manager--arguments (string list list) list)
(defun fact-manager--arguments (title content actions)
  "Return the descriptor arguments for TITLE, CONTENT and the action specs in ACTIONS."
  (list :title title :content content
        :actions       (loop for (id label) in actions collect (list :id id :label label))
        :answer-schema (loop for (id nil schema) in actions
                             collect (list :action id :schema (or schema '(:type :null))))))

(-> fact-manager--browse-items (list string keyword) list)
(defun fact-manager--browse-items (items query scope)
  "Select the ITEMS whose visible fields match QUERY and SCOPE. An empty QUERY matches every item in SCOPE."
  (let ((terms (when (non-empty-string-p query) (fact--search-terms query))))
    (remove-if-not (lambda (item)
                     (and (or (eq scope ':all) (eq scope (fact-manager-item-scope item)))
                          (every (lambda (term)
                                   (search term (fact-manager-item-search-text item) :test #'char-equal))
                                 terms)))
                   items)))

(-> fact-manager--browse (list &key (:query string) (:scope keyword) (:offset integer) (:notice (option string))) list)
(defun fact-manager--browse (items &key query scope offset notice)
  "Describe a page of ITEMS and the actions available to browse them."
  (let* ((total   (length items))
         (end     (min total (+ offset *fact-manager-page-size*)))
         (page    (subseq items offset end))
         (choices (loop for item in page
                        collect (list :id          (fact-manager-item-key item)
                                      :label       (bounded-string (fact-manager-item-title item) :limit 200)
                                      :description (format nil "~(~A~) · ~(~A~)"
                                                           (fact-manager-item-scope item)
                                                           (fact-manager-item-status item)))))
         (ids     (loop for choice in choices collect (getf choice :id))))
    (fact-manager--arguments
     "Facts"
     (list :message (format nil "~@[~A~%~%~]Scope: ~(~A~). ~A" notice scope
                             (if page (format nil "~D to ~D of ~D facts" (1+ offset) end total)
                                 "No matching facts."))
           :choices choices :choice-action ':inspect
           :input   (list :action ':search :initial-value query :label "Search"))
     (append (when ids (list (list ':inspect "Inspect" (list :type ':string :enum ids))))
             '((:search "Search" (:type :string :max-length 1024)) (:new "New fact") (:refresh "Refresh"))
             (when (plusp offset) '((:previous "Previous page")))
             (when (< end total) '((:next "Next page")))
             (remove scope '((:all "All scopes") (:workspace "Workspace") (:global "Global")
                             (:personal "Personal")) :key #'first)
             '((:cancel "Close"))))))

(-> fact-manager--detail-arguments (application fact-manager-item (option string)) list)
(defun fact-manager--detail-arguments (application item notice)
  "Describe the evidence for ITEM and include actions to edit or forget the fact if allowed."
  (fact-manager--arguments
   (bounded-string (fact-manager-item-title item) :limit 200)
   (list :message (fact-manager--message notice (application-fact-manager-detail application item)))
   (append (when (application-fact-manager-editable-p item) '((:edit "Edit")))
           (when (application-fact-manager-deletable-p item) '((:forget "Forget")))
           '((:back "Back to facts") (:cancel "Close")))))

(-> fact-manager--initial-draft ((option fact-manager-item)) list)
(defun fact-manager--initial-draft (item)
  "Return the editable field values of ITEM, or the defaults for a new fact."
  (let ((fact (and item (fact-manager-item-data item))))
    (list ':object
          (list "title" (or (and fact (fact-title fact)) ""))
          (list "tags" (format nil "~{~A~^, ~}" (and fact (fact-tags fact))))
          (list "scope" (string-downcase (symbol-name (if fact (fact-scope fact) ':workspace))))
          (list "content" (or (and fact (fact-content fact)) "")))))

(-> fact-manager--draft-value (list string) string)
(defun fact-manager--draft-value (draft field)
  "Return the string for FIELD in a validated DRAFT."
  (second (assoc field (rest draft) :test #'equal)))

(-> fact-manager--draft-schema () list)
(defun fact-manager--draft-schema ()
  "Describe the required wire fields for a submitted editor draft."
  (let ((fields '("title" "tags" "scope" "content")))
    (list :type ':object :required fields
          :properties (loop for field in fields
                            collect (list field (list :type ':string :max-length *fact-content-limit*))))))

(-> fact-manager--editor ((option fact-manager-item) list (option string)) list)
(defun fact-manager--editor (item draft notice)
  "Return the description of the editor for ITEM. Populate the fields from DRAFT."
  (fact-manager--arguments
   (if item "Edit fact" "New fact")
   (list :message     (or notice
                          (if (and item (node-proposition (fact-manager-item-data item)))
                              "Edit the optional title and content."
                              "Enter content and an optional title."))
         :form-action ':save
         :fields      (loop for (id label) in
                            `(("title" "Title") ("tags" "Tags (comma separated)")
                              ("scope" ,(if (and item (eq (fact-manager-item-scope item) ':personal))
                                            "Scope (personal)" "Scope (workspace or global)"))
                              ("content" "Content"))
                            collect (append (list :id id :label label :type ':string
                                                  :initial-value (fact-manager--draft-value draft id))
                                            (when (equal id "content") '(:multiline-p t)))))
   (cons (list ':save "Save" (fact-manager--draft-schema)) '((:back "Back") (:cancel "Close")))))

(-> fact-manager--confirmation (fact-manager-item) list)
(defun fact-manager--confirmation (item)
  "Ask for confirmation before forgetting ITEM."
  (fact-manager--arguments
   "Forget fact"
   (list :message (format nil "Forget ~A? Dependent facts may become stale or stop holding."
                          (bounded-string (fact-manager-item-title item) :limit 200)))
   '((:confirm "Forget fact") (:back "Back") (:cancel "Close"))))

(-> fact-manager--save-draft (application (option fact-manager-item) list) fact)
(defun fact-manager--save-draft (application item draft)
  "Write DRAFT as a new fact or a guarded edit of ITEM."
  (let* ((title   (fact-manager--draft-value draft "title"))
         (content (fact-manager--draft-value draft "content"))
         (tags    (fact-manager--draft-value draft "tags"))
         (scope   (fact-manager--draft-value draft "scope"))
         (scopes  (if (and item (eq (fact-manager-item-scope item) ':personal))
                      '(:personal) '(:workspace :global)))
         (kind    (find scope scopes :key #'symbol-name :test #'string-equal)))
    (unless kind
      (knowledge--fail ':invalid-scope scope "Enter ~A for the scope."
                       (if (equal scopes '(:personal)) "personal" "workspace or global")))
    (let ((arguments (list :title   (and (non-empty-string-p title) title)
                           :content (and (non-empty-string-p content) content)
                           :tags    (remove "" (mapcar (lambda (tag) (string-trim '(#\Space #\Tab) tag))
                                                      (uiop:split-string tags :separator '(#\,)))
                                            :test #'equal)
                           :scope   kind)))
      (if item
          (apply #'application-fact-manager-save application item arguments)
          (apply #'application-fact-manager-create application arguments)))))

(-> application-fact-manager (application &key (:query (option string)) (:identifier (option string))) null)
(defun application-fact-manager (application &key query identifier)
  "Browse, inspect and edit visible facts through a connection-owned interaction."
  (let ((items (application-fact-manager-items application))
        (query (bounded-string (or query "") :limit 1024))
        (scope ':all) (offset 0) (mode ':browse) item draft notice interaction)
    (when identifier
      (multiple-value-bind (fact status) (application-fact--resolve (application-configuration application) identifier)
        (cond
          ((eq status ':found)
           (setf item (find (node-identifier fact) items :key #'fact-manager-item-identifier :test #'equal))
           (when item (setf mode ':detail)))
          (t
           (setf query (bounded-string identifier :limit 1024)
                 notice (if (eq status ':ambiguous) "More than one fact matches this ID."
                            "No fact matches this ID."))))))
    (unwind-protect
         (loop
           (let* ((matches  (fact-manager--browse-items items query scope))
                  (page-end (min (length matches) (+ offset *fact-manager-page-size*)))
                  (arguments
                    (ecase mode
                      (:browse
                       (fact-manager--browse matches :query query :scope scope :offset offset :notice notice))
                      (:detail
                       (fact-manager--detail-arguments application item notice))
                      (:edit
                       (fact-manager--editor item draft notice))
                      (:forget
                       (fact-manager--confirmation item)))))
             (unless (if interaction
                         (apply #'application-interaction-revise interaction arguments)
                         (setf interaction (apply #'application-interaction-open application :kind ':fact-manager arguments)))
               (return))
             (multiple-value-bind (action value reason) (application-interaction-await interaction)
               (unless (and (eq reason ':accepted) (not (eq action ':cancel))) (return))
               (setf notice nil)
               (handler-case
                   (ecase action
                     (:inspect
                      (setf item (find value matches :start offset :end page-end
                                       :key #'fact-manager-item-key :test #'equal)
                            mode ':detail))
                     (:search
                      (setf query value offset 0))
                     ((:all :workspace :global :personal)
                      (setf scope action offset 0))
                     (:next
                      (incf offset *fact-manager-page-size*))
                     (:previous
                      (decf offset *fact-manager-page-size*))
                     (:refresh
                      (setf items (application-fact-manager-items application) offset 0))
                     ((:new :edit)
                      (when (eq action ':new) (setf item nil))
                      (setf draft (fact-manager--initial-draft item) mode ':edit))
                     (:back
                      (setf mode (if (and item (member mode '(:edit :forget))) ':detail ':browse)
                            draft nil))
                     (:save
                      (setf draft value)
                      (let ((fact (fact-manager--save-draft application item draft)))
                        (setf items  (application-fact-manager-items application)
                              item   (find (node-identifier fact) items :key #'fact-manager-item-identifier :test #'equal)
                              offset 0 draft nil mode (if item ':detail ':browse) notice "Fact saved.")))
                     (:forget
                      (setf mode ':forget))
                     (:confirm
                      (setf mode ':detail)
                      (let ((report (application-fact-manager-forget application item)))
                        (setf notice (fact-manager--message nil report)
                              items  (application-fact-manager-items application)
                              offset 0 item nil mode ':browse))))
                 (autolith-error (condition)
                   (setf notice (bounded-string (princ-to-string condition) :limit 1000)))))))
      (when interaction (application-interaction-close interaction))))
  nil)
