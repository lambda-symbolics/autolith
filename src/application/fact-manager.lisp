(in-package #:autolith)

;;;; -- Fact Manager Interaction --

(defparameter *fact-manager-page-size* 16
  "The initial number of rows in a fact manager window.")

(-> fact-manager--spans (list) list)
(defun fact-manager--spans (spans)
  "Encode semantic SPANS without changing their text or styles."
  (mapcar (lambda (span)
            (append (list :style (terminal-span-style span) :text (terminal-span-text span))
                    (when (termdown:widget-p span) (list :action (termdown:widget-action span))))) spans))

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

(-> fact-manager--browse
    (list &key (:query string) (:scope keyword) (:offset integer) (:limit integer)
     (:selected (option fact-manager-item)) (:detail list) (:notice list) (:total integer) (:scopes list)
     (:focus keyword)) list)
(defun fact-manager--browse (items &key query scope offset limit selected detail notice total scopes focus)
  "Describe a filtered window and the selected semantic preview of ITEMS."
  (let* ((page    (subseq items offset (min (length items) (+ offset limit))))
         (choices (loop for item in page
                        collect (list :id (fact-manager-item-key item) :label (fact-manager-item-title item)
                                      :scope (fact-manager-item-scope item) :status (fact-manager-item-status item))))
         (ids     (mapcar (lambda (choice) (getf choice :id)) choices)))
    (fact-manager--arguments
     "Facts"
     (list :mode ':browse :query query :scope scope :scopes scopes :focus focus
             :count (length items) :total total :offset offset :limit limit
             :choices choices :default-id (and selected (fact-manager-item-key selected))
             :detail detail :message notice)
     (append (when ids
               (list (list ':inspect "Inspect" (list :type ':string :enum ids))
                     (list ':window "Window"
                           (list :type ':object :required '("index" "top" "limit")
                                 :properties (list (list "index" (list :type ':integer :minimum 0 :maximum (1- (length items))))
                                                   (list "top" '(:type :integer :minimum 0))
                                                   (list "limit" '(:type :integer :minimum 1)))))))
             '((:search "Search" (:type :string)) (:new "New fact") (:refresh "Refresh"))
             (when (and selected (application-fact-manager-editable-p selected)) '((:edit "Edit")))
             (when (and selected (application-fact-manager-deletable-p selected)) '((:forget "Forget")))
             (loop for candidate in scopes unless (eq candidate scope) collect (list candidate (string-capitalize candidate)))
             '((:back "Back to facts") (:cancel "Close"))))))

(-> fact-manager--initial-draft ((option fact-manager-item)) hash-table)
(defun fact-manager--initial-draft (item)
  "Return the editable field values of ITEM, or the defaults for a new fact."
  (let ((fact (and item (fact-manager-item-data item))))
    (json-object "title" (or (and fact (fact-title fact)) "")
                 "tags" (format nil "~{~A~^, ~}" (and fact (fact-tags fact)))
                 "scope" (string-downcase (symbol-name (if fact (fact-scope fact) ':workspace)))
                 "content" (or (and fact (fact-content fact)) ""))))

(-> fact-manager--draft-value (hash-table string) string)
(defun fact-manager--draft-value (draft field)
  "Return the string for FIELD in a validated DRAFT."
  (gethash field draft))

(-> fact-manager--draft-schema () list)
(defun fact-manager--draft-schema ()
  "Describe the required wire fields for a submitted editor draft."
  (let ((fields '("title" "tags" "scope" "content")))
    (list :type ':object :required fields
          :properties (loop for field in fields
                            collect (list field (list :type ':string :max-length *fact-content-limit*))))))

(-> fact-manager--editor ((option fact-manager-item) hash-table list) list)
(defun fact-manager--editor (item draft notice)
  "Return the description of the editor for ITEM. Populate the fields from DRAFT."
  (fact-manager--arguments
   (if item "Edit fact" "New fact")
   (list :mode ':edit :message notice :default-id (and item (fact-manager-item-key item))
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
   (list :mode ':forget :default-id (fact-manager-item-key item)
         :label (fact-manager-item-title item))
   '((:confirm "Forget fact") (:back "Back") (:cancel "Close"))))

(-> fact-manager--save-draft (application (option fact-manager-item) hash-table) fact)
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
  (let* ((items   (application-fact-manager-items application))
         (query   (or query ""))
         (scope   ':all)
         (matches (fact-manager--browse-items items query scope))
         (offset 0) (limit *fact-manager-page-size*) (index 0) (mode ':browse) (focus ':list)
         item draft notice interaction preview-item preview)
    (labels ((reconcile (&optional selected-key)
               "Retain the selected key and clamp the window after an inventory change."
               (setf index (or (and selected-key
                                   (position selected-key matches :key #'fact-manager-item-key :test #'equal))
                              (min index (max 0 (1- (length matches)))))
                     item (nth index matches)
                     offset (min offset (max 0 (- (length matches) limit))))
               (unless (<= offset index (+ offset (1- limit)))
                 (setf offset (max 0 (- index (floor limit 2))))))

             (refilter (&optional selected-key)
               "Apply server filtering once after the query, scope or inventory changes."
               (setf matches (fact-manager--browse-items items query scope))
               (reconcile selected-key))

             (reload-items (&optional selected-key)
               "Capture current facts and retain SELECTED-KEY if it is visible."
               (setf items (application-fact-manager-items application))
               (refilter selected-key))

             (selected-preview ()
               "Compute evidence only for the selected captured fact."
               (unless (eq item preview-item)
                 (setf preview-item item
                       preview (when item (fact-manager--spans (application-fact-manager-detail application item)))))
               (when item (list :id (fact-manager-item-key item) :spans preview))))
      (when identifier
        (multiple-value-bind (fact status) (application-fact--resolve (application-configuration application) identifier)
          (if (eq status ':found)
            (progn
              (reconcile (resource-item-uri "fact" (node-identifier fact)))
              (setf focus ':detail))
            (progn
              (setf query identifier
                    notice (fact-manager--spans
                            (list (terminal-span ':notice
                                                 (if (eq status ':ambiguous) "Ambiguous ID. Use / to enter more characters."
                                                     "No fact matches this ID.")))))
              (refilter)))))
      (reconcile)
      (unwind-protect
           (loop
             (let* ((arguments
                      (ecase mode
                        (:browse
                         (fact-manager--browse
                          matches :query query :scope scope :offset offset :limit limit :selected item
                          :detail (selected-preview) :notice notice :total (length items) :focus focus
                          :scopes (if (find ':personal items :key #'fact-manager-item-scope)
                                      '(:all :workspace :global :personal) '(:all :workspace :global))))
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
                (unless (eq action ':window) (setf notice nil))
                (handler-case
                    (ecase action
                      (:inspect
                       (setf index (position value matches :start offset :end (min (length matches) (+ offset limit))
                                             :key #'fact-manager-item-key :test #'equal)
                             item (nth index matches)))
                      (:window
                       (setf index (gethash "index" value)
                             limit (gethash "limit" value)
                           offset (max 0 (min (gethash "top" value) index)))
                       (reconcile))
                      (:search
                       (let ((key (and item (fact-manager-item-key item))))
                         (setf query value index 0 offset 0)
                         (refilter key)))
                      ((:all :workspace :global :personal)
                       (let ((key (and item (fact-manager-item-key item))))
                         (setf scope action offset 0)
                         (refilter key)))
                      (:refresh
                       (reload-items (and item (fact-manager-item-key item)))
                       (setf notice (fact-manager--spans (list (terminal-span ':success "Facts reloaded.")))))
                      ((:new :edit)
                       (when (eq action ':new) (setf item nil))
                       (setf draft (fact-manager--initial-draft item) mode ':edit))
                      (:back
                       (setf mode ':browse draft nil)
                       (reconcile))
                      (:save
                       (setf draft value)
                       (let* ((fact (fact-manager--save-draft application item draft))
                              (key  (resource-item-uri "fact" (node-identifier fact))))
                         (setf scope (fact-scope fact))
                         (reload-items key)
                         (setf draft nil mode ':browse
                               notice (fact-manager--spans (list (terminal-span ':success "Fact saved."))))))
                      (:forget
                       (setf mode ':forget))
                      (:confirm
                       (let ((report (application-fact-manager-forget application item)))
                         (reload-items)
                         (setf notice (fact-manager--spans report) mode ':browse))))
                  (autolith-error (condition)
                    (when (eq mode ':forget) (setf mode ':browse))
                    (setf notice (fact-manager--spans (list (terminal-span ':failure (princ-to-string condition))))))))))
        (when interaction (application-interaction-close interaction)))))
  nil)
