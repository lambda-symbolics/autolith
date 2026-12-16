(in-package #:autolith)

;;;; -- Fact Commands --

(-> application-fact--short (string) string)
(defun application-fact--short (identifier)
  "Return IDENTIFIER's compact display prefix."
  (subseq identifier 0 (min *fact-short-identifier-length* (length identifier))))

(-> application-fact--label (fact) string)
(defun application-fact--label (fact)
  "Return the title of FACT, or else the proposition, the content or the identifier of FACT."
  (or (fact-title fact)
      (and (node-proposition fact)
           (proposition-display (node-proposition fact) (node-schema fact)))
      (fact-content fact)
      (node-identifier fact)))

(-> application-fact--title (fact) string)
(defun application-fact--title (fact)
  "Return the label of FACT as one line of terminal-safe text."
  (sanitize-text (application-fact--label fact) :single-line-p t))

(-> application-fact--resolve (configuration string) (values (option fact) keyword list))
(defun application-fact--resolve (configuration reference)
  "Resolve a case-sensitive exact URI or a raw identifier that may be a prefix."
  (let ((prefix "fact:id/"))
    (if (uiop:string-prefix-p prefix reference)
        (let* ((id   (resource-item-decode-identifier "fact" "fact" (subseq reference (length prefix))))
               (view (knowledge-view-current configuration))
               (fact (or (fact-find configuration id :base (knowledge-view-base view))
                         (let ((node (view-node view id)))
                           (and node (node-derived-p node) node)))))
          (if fact (values fact ':found nil) (values nil ':missing nil)))
        (fact-resolve configuration reference))))

(-> application-fact--ambiguous (string list) list)
(defun application-fact--ambiguous (identifier matches)
  "Return a notice document about the ambiguous IDENTIFIER with the exact references of MATCHES."
  (document (list (document-paragraph (format nil "fact ID ~S is ambiguous" identifier))
                  (document-list
                   (loop for fact in matches
                         collect (document-item (application-fact--label fact)
                                                :detail (document-span ':identifier
                                                                       (resource-item-uri "fact" (node-identifier fact)))))))
            :level ':error))

(-> application-fact--missing (string) list)
(defun application-fact--missing (identifier)
  "Return a notice document about an IDENTIFIER that matches no accessible fact."
  (document-line (format nil "no fact matches ~S; (facts) lists them" identifier) :level ':error))

(-> application-facts-document (application &key (:query (option string))) list)
(defun application-facts-document (application &key query)
  "Return a notice document with the facts in the order of the fact manager.

All listed facts contain the search terms of the optional QUERY."
  (let* ((terms (and query (fact--search-terms query)))
         (items (remove-if-not (lambda (item)
                                (let ((text (string-downcase (fact-manager-item-search-text item))))
                                  (every (lambda (term) (search term text)) terms)))
                              (application-fact-manager-items application))))
    (if (null items)
        (document-line
         (document-span ':hint (if query
                                   (format nil "no facts match ~S" query)
                                   "no facts are recorded for this workspace")))
        (document
         (list (document-heading
                (list "facts " (document-span ':detail (format nil "~D~@[ matching ~S~]" (length items) query))))
               (document-list
                (loop for item in items
                      collect (document-item
                               (document-span ':title (application-fact--label (fact-manager-item-data item)))
                               :state  (fact-manager-item-status item)
                               :detail (list (document-span ':identifier (fact-manager-item-key item))
                                             (format nil ", ~(~A~)" (fact-manager-item-scope item)))))))))))

(-> application-fact--link (string) list)
(defun application-fact--link (identifier)
  "Return the exact reference of the fact IDENTIFIER as a span.

The span has an :INSERT action with the lookup form of the fact."
  (document-span ':identifier (resource-item-uri "fact" identifier)
                 :action (list ':insert (format nil "(fact ~S)" identifier))))

(-> application-fact--timestamp-field (string timestamp) list)
(defun application-fact--timestamp-field (label time)
  "Return a field with LABEL and the local TIME, or NIL if TIME is zero."
  (when (plusp time)
    (list label (list (document-span ':time (application--timestamp-text time)) " local"))))

(-> application-fact--details (fact) list)
(defun application-fact--details (fact)
  "Return the blocks with the scope, dates, conversation and tags of FACT."
  (list (document-heading "Details")
        (document-fields
         (list (list "scope" (document-span ':code (fact-resource--scope-label fact)))
               (application-fact--timestamp-field "created" (fact-created-at fact))
               (application-fact--timestamp-field "updated" (fact-updated-at fact))
               (when (fact-source-conversation fact)
                 (list "conversation"
                       (document-span ':identifier
                                      (conversation-identifier-display (fact-source-conversation fact)))))
               (when (fact-tags fact)
                 (list "tags" (format nil "~{~A~^, ~}" (fact-tags fact))))))))

(-> application-fact--source (list) list)
(defun application-fact--source (outcome)
  "Return a list item with the label, the quote and the validation note of the source OUTCOME."
  (multiple-value-bind (label quote note) (fact-resource--source-parts outcome)
    (document-item (append (list label)
                           (when quote
                             (list " " (document-span ':code (format nil "\"~A\"" quote))))
                           (list note))
                   :state (getf outcome :outcome))))

(-> application-fact--premise (list) list)
(defun application-fact--premise (outcome)
  "Return a list item with the reference and the validation reason of the premise OUTCOME."
  (let ((reason (getf outcome :reason)))
    (document-item (application-fact--link (getf outcome :id))
                   :state  (getf outcome :outcome)
                   :detail (when reason
                             (string-downcase (if (eq (getf reason :kind) ':premise-claim)
                                                  (getf reason :applicability)
                                                  (getf reason :kind)))))))

(-> application-fact--proof (list &key (:root-p boolean)) list)
(defun application-fact--proof (tree &key root-p)
  "Return the list items of the explanation TREE in depth-first order.

The items contain linked premises and the states of the evidence. If ROOT-P is
true, the item of the claim at the root of TREE is left out."
  (let ((hint (cond
                ((getf tree :repeated)
                 "shown above")
                ((getf tree :more)
                 "open the fact to continue"))))
    (append
     (unless root-p
       (list (document-item (list (application-fact--link (getf tree :claim)) " " (or (getf tree :text) ""))
                            :state  (unless hint
                                      (getf tree :status))
                            :detail (if hint
                                        (document-span ':hint hint)
                                        (format nil "~(~A~)" (getf tree :applicability))))))
     (if hint
         (when root-p
           (list (document-item (document-span ':hint hint))))
         (append
          (loop for support in (getf tree :supports)
                for state = (getf support :state)
                collect (document-item (document-span (if (eq state ':current) ':emphasis ':detail)
                                                      (getf support :text))
                                       :state  state
                                       :detail (format nil "~(~A~), ~A, ~A"
                                                       (getf support :basis)
                                                       (knowledge-applicability-text state (getf support :reason))
                                                       (getf support :support))))
          (loop for justification in (getf tree :justifications)
                append (cons (document-item
                              (list "derived by "
                                    (document-span ':code (knowledge-justification-label justification))
                                    (format nil "~@[ with ~{~A~^, ~}~]"
                                            (mapcar (lambda (binding)
                                                      (format nil "~A = ~A" (first binding)
                                                              (term-display (rest binding))))
                                                    (getf justification :bindings)))))
                             (loop for premise in (getf justification :premises)
                                   append (application-fact--proof premise))))
          (loop for identifier in (getf tree :conflicts)
                collect (document-item (list (document-span ':failure "conflicts with") " "
                                             (application-fact--link identifier))))
          (when (plusp (getf tree :archived-supports 0))
            (list (document-item
                   (document-span ':detail (format nil "~D archived support~:P"
                                                   (getf tree :archived-supports)))))))))))

(-> application-fact-document (application string) list)
(defun application-fact-document (application reference)
  "Return a notice document with the provenance, proofs, conflicts and dependents of the fact REFERENCE."
  (let ((configuration (application-configuration application)))
    (multiple-value-bind (fact status matches)
        (application-fact--resolve configuration reference)
      (case status
        (:found
         (let* ((assessor   (fact-assessor-create configuration))
                (view       (fact-assessor-view assessor))
                (id         (node-identifier fact))
                (assessment (fact-assess assessor fact))
                (state      (application-fact-manager--status fact assessor :evaluated (view-node view id)))
                (dependents (fact-assessor-dependents assessor id))
                (proof      (when (node-proposition fact) (first (knowledge-explain view id))))
                (sources    (fact-assessment-source-outcomes assessment))
                (premises   (fact-assessment-premise-outcomes assessment)))
           (document
            (append
             (list (document-heading (format nil "fact ~A" (application-fact--label fact)))
                   (document-fields
                    (list (list "id" (application-fact--link id))
                          (list "status" (format nil "~(~A~)~@[ (~A)~]" state
                                                 (unless (eq (fact-assessment-status assessment) ':current)
                                                   (fact-assessment-summary assessment))))))
                   (when (fact-content fact)
                     (document-paragraph (fact-content fact))))
             (when (node-proposition fact)
               (list (document-heading "Proposition")
                     (document-paragraph
                      (document-span ':code (proposition-display (node-proposition fact) (node-schema fact))))))
             (when sources
               (list (document-heading "Sources")
                     (document-list (mapcar #'application-fact--source sources))))
             (when premises
               (list (document-heading "Premises")
                     (document-list (mapcar #'application-fact--premise premises))))
             (when dependents
               (list (document-heading "Relied on by")
                     (document-list
                      (loop for dependent in dependents
                            collect (document-item (application-fact--label dependent)
                                                   :detail (application-fact--link (node-identifier dependent)))))))
             (when (getf proof :text)
               (list (document-heading "Proof")
                     (document-list (application-fact--proof proof :root-p t))))
             (application-fact--details fact)))))
        (:ambiguous
         (application-fact--ambiguous reference matches))
        (otherwise
         (application-fact--missing reference))))))

(-> application-fact--withdrawn-blocks (list) list)
(defun application-fact--withdrawn-blocks (changes)
  "Return the blocks with the derived or changed facts of CHANGES, or NIL if CHANGES is empty."
  (when changes
    (list (document-paragraph
           (document-span ':warning (format nil "~D fact~:P changed or stopped holding:" (length changes))))
          (document-list
           (loop for change in changes
                 collect (document-item (or (getf change :from) (getf change :text))))))))

(-> application-fact-retract (application fact &key (:guard (option function))) list)
(defun application-fact-retract (application fact &key guard)
  "Retract FACT and return the affected dependents and derived claims."
  (let* ((configuration (application-configuration application))
         (id            (node-identifier fact))
         (assessor      (fact-assessor-create configuration))
         (before        (knowledge-view-snapshot (fact-assessor-view assessor)))
         (dependents    (fact-assessor-dependents assessor id)))
    (fact-forget configuration id :guard guard :reason "Forgotten with (forget)."
                 :source-conversation (conversation-identifier (application-conversation application)))
    (list :id id :title (application-fact--title fact) :retracted-p t
          :dependents (loop for dependent in dependents
                            collect (list :id (node-identifier dependent) :title (application-fact--title dependent)))
          :changes    (remove-if (lambda (change)
                                  (or (equal id (getf change :claim))
                                      (not (member (getf change :kind) '(:withdrawn :changed)))))
                              (knowledge-view-changes before (knowledge-view-current configuration))))))

(-> application-fact-forget-document (application string &key (:guard (option function))) list)
(defun application-fact-forget-document (application reference &key guard)
  "Retract the fact REFERENCE. Return a notice document with the dependent and the changed facts.

GUARD binds a manager write to its snapshot."
  (let ((configuration (application-configuration application)))
    (multiple-value-bind (fact status matches) (application-fact--resolve configuration reference)
      (case status
        (:found
         (when (node-derived-p fact)
           (when guard
             (error 'fact-manager-conflict :key reference))
           (return-from application-fact-forget-document
             (document-line "You cannot retract a derived fact. Use (why \"ID\") to inspect the supporting facts."
                            :level ':error)))
         (let* ((result     (application-fact-retract application fact :guard guard))
                (dependents (getf result :dependents)))
           (document
            (append
             (list (document-paragraph (format nil "forgot ~A" (application-fact--label fact))))
             (when dependents
               (list (document-paragraph (document-span ':warning "Dependent facts may now be stale:"))
                     (document-list
                      (loop for dependent in dependents
                            collect (document-item (getf dependent :title)
                                                   :detail (document-span ':identifier
                                                                          (resource-item-uri "fact" (getf dependent :id))))))))
             (application-fact--withdrawn-blocks (getf result :changes)))
            :level ':success)))
        (otherwise
         (when guard
           (error 'fact-manager-conflict :key reference))
         (if (eq status ':ambiguous) (application-fact--ambiguous reference matches)
             (application-fact--missing reference)))))))


;;;; -- Command Definitions --

(define-application-command application--builtin-facts-command
    (:name              "facts"
     :argument          "[QUERY]"
     :description       "browse and manage facts"
     :tip               "Browse facts and their evidence; use a query to narrow the list."
     :busy-behavior     :apply
     :terminal-behavior :exclusive)
    (application &optional query)
  (application-present-document application (application-facts-document application :query query))
  ':continue)

(define-application-command application--builtin-fact-command
    (:name              "fact"
     :aliases           ("why")
     :argument          "[ID]"
     :description       "inspect one fact and its evidence"
     :tip               "Inspect a fact's sources and premises, and what relies on it."
     :busy-behavior     :apply
     :terminal-behavior :exclusive)
    (application &optional identifier)
  (application-present-document
   application
   (if identifier
       (application-fact-document application identifier)
       (document-line "Use (fact \"ID\") to open a fact. Use (facts) to list facts." :level ':error)))
  ':continue)

(define-application-command application--builtin-forget-command
    (:name              "forget"
     :argument          "[ID]"
     :description       "retract one fact"
     :tip               "Retract a fact and see what relied on it."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &optional identifier)
  (application-present-document
   application
   (if identifier
       (application-fact-forget-document application identifier)
       (document-line "Use (forget \"ID\") to retract a fact. Use (facts) to list facts." :level ':error)))
  ':continue)
