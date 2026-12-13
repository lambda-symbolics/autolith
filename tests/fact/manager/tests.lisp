(in-package #:autolith)

;;;; -- Fact Manager Interaction Tests --

(-> fact-manager-tests--answer (application list keyword &key (:value t) (:revision integer)) list)
(defun fact-manager-tests--answer (application descriptor action &key (value ':null) (revision (getf descriptor :revision)))
  "Answer DESCRIPTOR as the fixture connection."
  (application-interaction-answer application "fact-client"
                                  :interaction-id (getf descriptor :id)
                                  :revision       revision
                                  :action         action
                                  :value          value))

(-> fact-manager-tests--answer-error (function) (option keyword))
(defun fact-manager-tests--answer-error (answer)
  "Call ANSWER and return the public code of an interaction refusal, if any."
  (handler-case (progn (funcall answer) nil)
    (application-interaction-error (condition) (application-interaction-error-code condition))))

(-> fact-manager-tests--drive (application function list) null)
(defun fact-manager-tests--drive (application invoke steps)
  "Call INVOKE with one answer function per revision delivered to its originating route."
  (let* ((hub                             (application-client-hub application))
         (connection                      (make-world-mux-connection :capabilities '(:interactions)))
         (route                           (make-world-mux-route :connection connection :principal "fact-client"
                                                                :topics *application-interaction-topics*))
         (other                           (make-world-mux-route :connection connection :principal "fact-client"
                                                                :topics *application-interaction-topics*))
         (*application-client-route*      route)
         (*application-interaction-owner* "fact-client")
         (await                           (symbol-function 'application-interaction-await))
         descriptor identifier (revision  0))
    (setf (client-hub-routes hub) (list other route))
    (test-call-with-function-replacements
     (list (list 'world-mux-route-publish
                 (lambda (candidate topic &key cursor data operation-id)
                   (declare (ignore cursor operation-id))
                   (test-assert (eq candidate route) "only the originating route receives fact interaction events")
                   (when (member topic '(:interaction-opened :interaction-updated))
                      (let ((*world-frame-keywords* (world-mux--wire-table)))
                        (setf descriptor (world-frame-decode (world-frame-encode data)))))
                   t))
           (list 'application-interaction-await
                 (lambda (interaction)
                   (let ((step (pop steps)))
                     (unless step (error "Unexpected fact manager revision."))
                     (test-assert (and (eq (getf descriptor :kind) ':fact-manager)
                                       (= (getf descriptor :revision) (incf revision))
                                       (equal (getf descriptor :id)
                                              (or identifier (setf identifier (getf descriptor :id)))))
                                  "one interaction advances by revision")
                     (multiple-value-bind (action value) (funcall step descriptor)
                       (fact-manager-tests--answer application descriptor action :value (or value ':null)))
                     (funcall await interaction)))))
     invoke)
    (test-assert (and identifier (null steps)) "the producer consumed the expected revisions")
    (with-lock-held ((client-hub-lock hub))
      (test-assert (zerop (hash-table-count (client-hub-interactions hub)))
                   "the producer closed the interaction after cancellation")))
  nil)

(-> fact-manager-tests--choices (list) list)
(defun fact-manager-tests--choices (descriptor)
  "Return the choice identities in DESCRIPTOR."
  (mapcar (lambda (choice) (getf choice :id)) (getf (getf descriptor :content) :choices)))

(-> fact-manager-tests--text (list &key (:report-p boolean)) string)
(defun fact-manager-tests--text (descriptor &key report-p)
  "Return the semantic explanation or result text in DESCRIPTOR."
  (let* ((content (getf descriptor :content))
         (spans   (if report-p (getf content :message) (getf (getf content :detail) :spans))))
    (format nil "~{~A~}" (mapcar (lambda (span) (getf span :text)) spans))))

(-> fact-manager-tests--draft (list) hash-table)
(defun fact-manager-tests--draft (descriptor)
  "Return the initial draft in DESCRIPTOR as an answer object."
  (let ((draft (make-hash-table :test #'equal)))
    (dolist (field (getf (getf descriptor :content) :fields) draft)
      (setf (gethash (getf field :id) draft) (getf field :initial-value)))))

(-> test-fact-manager-navigation () null)
(defun test-fact-manager-navigation ()
  "Test that facts can be paged, filtered and inspected by exact URI."
  (with-test-configuration (configuration)
    (let* ((application (fact-manager-model-tests--application configuration))
           (global      (application-fact-manager-create application :title  "Global note"
                                                                    :content "Across workspaces"
                                                                    :scope   ':global))
           (global-key  (resource-item-uri "fact" (node-identifier global)))
           first-page)
      (dotimes (index 17)
        (application-fact-manager-create application :title    (format nil "Note ~D" index)
                                                      :content (format nil "searchable-body-~D" index)))
      (fact-manager-tests--drive
       application
       (lambda () (application-operation-invoke (application-operation-find application 'facts) application nil))
       (list (lambda (descriptor)
               (setf first-page (fact-manager-tests--choices descriptor))
               (test-assert (and first-page (< (length first-page) 18)) "the browse revision contains one page")
               (values ':window (json-object "index" 16 "top" 8 "limit" 16)))
             (lambda (descriptor)
               (let ((choices (fact-manager-tests--choices descriptor)))
                  (test-assert (and (= 18 (length (union first-page choices :test #'equal)))
                                    (intersection first-page choices :test #'equal))
                               "overlapping windows include the next rows without losing the previous anchor"))
               (test-assert (eq ':invalid-arguments
                                (fact-manager-tests--answer-error
                                 (lambda () (fact-manager-tests--answer application descriptor ':inspect
                                                                         :value (first first-page)))))
                            "an exact URI from another page cannot select a row")
               (test-assert (eq ':conflict
                                (fact-manager-tests--answer-error
                                 (lambda () (fact-manager-tests--answer application descriptor ':cancel :revision 1))))
                            "a stale revision cannot close the current page")
               (values ':global))
             (lambda (descriptor)
               (test-assert (equal (list global-key) (fact-manager-tests--choices descriptor))
                            "the global scope contains only the global fact")
               (values ':all))
             (lambda (descriptor) (declare (ignore descriptor)) (values ':search "searchable-body-16"))
             (lambda (descriptor)
               (let ((choices (fact-manager-tests--choices descriptor)))
                 (test-assert (= 1 (length choices)) "search matches fact content")
                 (values ':inspect (first choices))))
             (lambda (descriptor)
                (test-assert (search "searchable-body-16" (fact-manager-tests--text descriptor))
                            "the selected fact is displayed")
               (values ':back))
             (lambda (descriptor)
               (test-assert (= 1 (length (fact-manager-tests--choices descriptor)))
                            "returning from detail preserves the search results")
               (values ':search ""))
             (lambda (descriptor)
               (test-assert (equal first-page (fact-manager-tests--choices descriptor))
                            "clearing the search restores the first page")
               (values ':cancel))))))
  nil)

(-> test-fact-manager-note-form () null)
(defun test-fact-manager-note-form ()
  "Test that a submitted draft is preserved on failure and that stale edits do not overwrite facts."
  (with-test-configuration (configuration)
    (let* ((application (fact-manager-model-tests--application configuration))
           (body        (format nil "First line~%Second line"))
           (invalid     (json-object "title" "Draft" "tags" "one, two" "scope" "bad" "content" body))
           (valid       (json-object "title" "Draft" "tags" "one, two" "scope" "workspace" "content" body))
           (edit        (json-object "title" "My edit" "tags" "" "scope" "workspace" "content" "Replacement"))
           identifier)
      (fact-manager-tests--drive
       application (lambda () (application-fact-manager application))
       (list (lambda (descriptor) (declare (ignore descriptor)) (values ':new))
             (lambda (descriptor)
               (let* ((form  (getf descriptor :content))
                      (field (find "content" (getf form :fields) :key (lambda (field) (getf field :id)) :test #'equal)))
                 (test-assert (and (eq (getf form :form-action) ':save) (getf field :multiline-p))
                              "the draft uses a multiline content field"))
               (test-assert (eq ':invalid-arguments
                                (fact-manager-tests--answer-error
                                 (lambda () (fact-manager-tests--answer application descriptor ':save
                                                                         :value '(:object ("title" "Draft") . :bad)))))
                            "the malformed draft is refused, and the same editor revision is still available")
               (values ':save invalid))
             (lambda (descriptor)
               (test-assert (and (null (application-fact-manager-items application))
                                 (equalp invalid (fact-manager-tests--draft descriptor)))
                            "a refused save writes nothing and returns the submitted values")
               (values ':save valid))
             (lambda (descriptor)
               (declare (ignore descriptor))
               (let* ((item (first (application-fact-manager-items application)))
                      (note (fact-manager-item-data item)))
                 (setf identifier (node-identifier note))
                 (test-assert (and (equal body (fact-content note)) (equal '("one" "two") (fact-tags note)))
                              "the admitted draft was persisted"))
               (values ':edit))
             (lambda (descriptor)
               (declare (ignore descriptor))
               (application-fact-manager-save application (fact-manager-model-tests--item application identifier)
                                              :title "Concurrent edit" :content "Concurrent content")
               (values ':save edit))
             (lambda (descriptor)
                (test-assert (and (equalp edit (fact-manager-tests--draft descriptor))
                                 (equal "Concurrent content" (fact-content (fact-find configuration identifier))))
                            "an edit conflict keeps the submitted values without overwriting the record")
               (values ':save edit))
             (lambda (descriptor)
                (declare (ignore descriptor))
                (test-assert (equal "Concurrent content" (fact-content (fact-find configuration identifier)))
                             "retrying a stale draft leaves the concurrent edit intact")
                (values ':back))
             (lambda (descriptor)
               (test-assert (find ':edit (getf descriptor :actions) :key (lambda (action) (getf action :id)))
                            "a null back answer leaves the editor and returns to detail")
               (values ':cancel))))))
  nil)

(-> test-fact-manager-lifecycle () null)
(defun test-fact-manager-lifecycle ()
  "Test that the detail for a derived fact includes the rule that produced it.
Test that confirming retraction withdraws a dependent fact."
  (with-test-configuration (configuration)
    (let* ((application (fact-manager-model-tests--application configuration))
           (schema      (fact-manager-model-tests--schema configuration))
           (claim       (fact-manager-model-tests--assert configuration schema '("direct" 1))))
      (knowledge-define-schema
       configuration (knowledge-make-schema :predicate "manager.copy"
                                            :arguments '((:name "subject" :type :entity) (:name "value" :type :number))
                                            :template  "{subject} copies {value}"))
      (test-define-rule configuration
                        :id         "manager-copy"
                        :premises   '(("manager.value" "?subject" "?value"))
                        :conclusion '("manager.copy" "?subject" "?value"))
      (let ((derived (find "direct copies 1" (application-fact-manager-items application)
                           :test #'equal :key #'fact-manager-item-title)))
        (fact-manager-tests--drive
         application
         (lambda () (application-operation-invoke (application-operation-find application 'fact)
                                                  application (list (fact-manager-item-key derived))))
         (list (lambda (descriptor)
                  (test-assert (and (search "manager-copy" (fact-manager-tests--text descriptor))
                                   (notany (lambda (action) (member (getf action :id) '(:edit :forget)))
                                           (getf descriptor :actions)))
                              "a derived fact exposes its rule and no mutation actions")
                 (values ':cancel)))))
      (fact-manager-tests--drive
       application (lambda () (application-fact-manager application :identifier claim))
       (list (lambda (descriptor)
                (test-assert (search "direct copies 1" (fact-manager-tests--text descriptor))
                            "the detail for the direct fact lists the dependent fact")
               (values ':forget))
             (lambda (descriptor)
               (declare (ignore descriptor))
               (test-assert (fact-find configuration claim) "opening confirmation does not retract the fact")
               (values ':back))
             (lambda (descriptor) (declare (ignore descriptor)) (values ':forget))
             (lambda (descriptor) (declare (ignore descriptor)) (values ':confirm))
             (lambda (descriptor)
               (test-assert (and (not (fact-find configuration claim))
                                 (search "direct copies 1" (fact-manager-tests--text descriptor :report-p t)))
                            "confirmed retraction reports the withdrawn dependent fact")
               (values ':cancel))))))
  nil)

(-> test-fact-manager-command () null)
(defun test-fact-manager-command ()
  "Test that the fact commands present text when no interaction is admitted."
  (with-test-configuration (configuration)
    (let* ((application (fact-manager-model-tests--application configuration))
           (note        (application-fact-manager-create application :title "Fall back" :content "Visible detail"))
           (seen        nil))
      (test-call-with-function-replacements
       (list (list 'application-present (lambda (target entry) (declare (ignore target)) (push entry seen))))
       (lambda ()
         (application-operation-invoke (application-operation-find application 'facts) application nil)
         (application-operation-invoke (application-operation-find application 'fact)
                                       application (list (node-identifier note)))))
      (test-assert (and (= 2 (length seen))
                        (search "Visible detail" (terminal--spans-text (first seen)))
                        (search "Fall back" (terminal--spans-text (second seen))))
                   "both commands present facts without a terminal or a paired client")))
  nil)
