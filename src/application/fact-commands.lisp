(in-package #:autolith)

;;;; -- Fact Commands --

(defparameter *fact-command-limit* 20
  "The most facts listed before asking for a narrower query.")

(-> application-fact--short (string) string)
(defun application-fact--short (identifier)
  "Return IDENTIFIER's compact display prefix."
  (subseq identifier 0 (min *fact-short-identifier-length* (length identifier))))

(-> application-fact--title (fact) string)
(defun application-fact--title (fact)
  "Return the best terminal-safe label for FACT."
  (sanitize-text (or (fact-title fact)
                     (and (fact-proposition fact)
                          (knowledge-proposition-display (fact-proposition fact) (fact-schema fact)))
                     (fact-content fact)
                     (fact-identifier fact))
                 :single-line-p t))

(-> application-fact--resolve (configuration string) (values (option fact) keyword list))
(defun application-fact--resolve (configuration reference)
  "Resolve a case-sensitive exact URI or a raw identifier that may be a prefix."
  (let ((prefix "fact:id/"))
    (if (uiop:string-prefix-p prefix reference)
        (let* ((id   (resource-item-decode-identifier "fact" "fact" (subseq reference (length prefix))))
               (view (knowledge-view-current configuration))
               (fact (or (fact-find configuration id :base (knowledge-view-base view))
                         (let ((node (knowledge-view-node view id)))
                           (and node (fact-derived-p node) node)))))
          (if fact (values fact ':found nil) (values nil ':missing nil)))
        (fact-resolve configuration reference))))

(-> application-fact--ambiguous (string list) list)
(defun application-fact--ambiguous (identifier matches)
  "Report ambiguous IDENTIFIER with exact references for MATCHES."
  (append
   (application-failure-line (format nil "fact ID ~S is ambiguous" (sanitize-text identifier :single-line-p t)))
   (loop for fact in matches
         collect (terminal-span ':dim
                                (format nil "~%  ~A · ~A"
                                        (application-fact--title fact)
                                        (resource-item-uri "fact" (fact-identifier fact)))))))

(-> application-fact--missing (string) list)
(defun application-fact--missing (identifier)
  "Report an IDENTIFIER matching no accessible fact."
  (application-failure-line
   (format nil "no fact matches ~S; (facts) lists them" (sanitize-text identifier :single-line-p t))))

(-> application-facts-entry (application &key (:query (option string))) list)
(defun application-facts-entry (application &key query)
  "List facts using the same inventory and attention order as the fullscreen browser."
  (let* ((terms   (and query (fact--search-terms query)))
         (items   (remove-if-not (lambda (item)
                                  (let ((text (string-downcase (fact-manager-item-search-text item))))
                                    (every (lambda (term) (search term text)) terms)))
                                (application-fact-manager-items application)))
         (count   (length items)))
    (if (null items)
        (application-hint-line
         (if query (format nil "no facts match ~S" (sanitize-text query :single-line-p t))
             "no facts are recorded for this workspace"))
        (append
         (list (terminal-span ':brand "# facts")
               (terminal-span ':dim
                              (format nil "  ~D~@[ matching ~S~]~@[ (showing ~D; narrow with a query)~]~%"
                                      count (and query (sanitize-text query :single-line-p t))
                                      (and (> count *fact-command-limit*) *fact-command-limit*))))
         (loop for item in items repeat *fact-command-limit*
               append (list (terminal-span ':strong (format nil "  ~A~%" (fact-manager-item-title item)))
                            (terminal-span ':dim
                                           (format nil "    ~A · ~(~A~) · ~(~A~)~%"
                                                   (fact-manager-item-key item) (fact-manager-item-scope item)
                                                   (fact-manager-item-status item)))))))))

(-> application-fact-entry (application string) list)
(defun application-fact-entry (application reference)
  "Inspect one fact, including its provenance, proofs, conflicts and dependents."
  (let ((configuration (application-configuration application)))
    (multiple-value-bind (fact status matches)
        (application-fact--resolve configuration reference)
      (case status
        (:found
         (let* ((assessor   (fact-assessor-create configuration))
                (view       (fact-assessor-view assessor))
                (id         (fact-identifier fact))
                (assessment (fact-assess assessor fact))
                (dependents (fact-assessor-dependents assessor id))
                (proof      (when (fact-proposition fact) (first (knowledge-explain view id)))))
           (list (terminal-span ':brand (format nil "# fact  ~A~%" (application-fact--title fact)))
                 (terminal-span ':plain
                                (sanitize-text
                                 (with-output-to-string (stream)
                                   (write-string (fact-resource--render-item fact assessment dependents) stream)
                                   (cond
                                     ((getf proof :text)
                                      (format stream "~%Proposition and evidence:~%")
                                      (fact-resource--render-tree proof stream 0))
                                     ((fact-proposition fact)
                                      (format stream "~%Proposition: ~A~%"
                                              (knowledge-proposition-display (fact-proposition fact) (fact-schema fact)))))))))))
        (:ambiguous
         (application-fact--ambiguous reference matches))
        (otherwise
         (application-fact--missing reference))))))

(-> application-fact--withdrawn-rows (list) list)
(defun application-fact--withdrawn-rows (changes)
  "Return compact impact lines for derived or changed facts."
  (when changes
    (cons (terminal-span ':notice (format nil "  ~D fact~:P changed or stopped holding:~%" (length changes)))
          (loop for change in changes
                collect (terminal-span ':plain
                                       (format nil "    ~A~%"
                                               (sanitize-text (or (getf change :from) (getf change :text))
                                                              :single-line-p t)))))))

(-> application-fact-forget-entry (application string &key (:guard (option function))) list)
(defun application-fact-forget-entry (application reference &key guard)
  "Retract one fact and show what relied on it. GUARD binds a manager write to its snapshot."
  (let ((configuration (application-configuration application)))
    (multiple-value-bind (fact status matches) (application-fact--resolve configuration reference)
      (case status
        (:found
         (when (fact-derived-p fact)
           (when guard
             (error 'fact-manager-conflict :key reference))
           (return-from application-fact-forget-entry
             (application-failure-line "cannot retract a derived fact; inspect its supporting facts with (why)")))
         (let* ((id         (fact-identifier fact))
                (assessor   (fact-assessor-create configuration))
                (before     (knowledge-view-snapshot (fact-assessor-view assessor)))
                (dependents (fact-assessor-dependents assessor id)))
           (fact-forget configuration id :guard guard :reason "Forgotten with (forget)."
                        :source-conversation (conversation-identifier (application-conversation application)))
           (let* ((after (knowledge-view-current configuration))
                  (lost  (remove-if (lambda (change)
                                     (or (equal id (getf change :claim))
                                         (not (member (getf change :kind) '(:withdrawn :changed)))))
                                   (knowledge-view-changes before after))))
             (append
              (list (terminal-span ':success (format nil "✓ forgot  ~A~%" (application-fact--title fact))))
              (when dependents
                (cons (terminal-span ':notice (format nil "  Dependent facts may now be stale:~%"))
                      (loop for dependent in dependents
                            collect (terminal-span ':plain
                                                   (format nil "    ~A · ~A~%"
                                                           (application-fact--title dependent)
                                                           (resource-item-uri "fact" (fact-identifier dependent)))))))
              (application-fact--withdrawn-rows lost)))))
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
     :busy-behavior     :hold
     :terminal-behavior :exclusive)
    (application &optional query)
  (let ((ui (application-ui application)))
    (if (and ui (terminal-ui-pages-p ui) (terminal-interactive-p (terminal-ui-terminal ui)))
        (application-fact-manager application :query query)
        (application-present application (application-facts-entry application :query query))))
  ':continue)

(define-application-command application--builtin-fact-command
    (:name              "fact"
     :aliases           ("why")
     :argument          "[ID]"
     :description       "inspect one fact and its evidence"
     :tip               "Inspect a fact's sources and premises, and what relies on it."
     :busy-behavior     :hold
     :terminal-behavior :exclusive)
    (application &optional identifier)
  (let ((ui (application-ui application)))
    (cond
      ((and ui (terminal-ui-pages-p ui) (terminal-interactive-p (terminal-ui-terminal ui)))
       (application-fact-manager application :identifier identifier))
      (identifier
       (application-present application (application-fact-entry application identifier)))
      (t
       (application-present application (application-failure-line "usage: (fact \"ID\"); (facts) lists facts")))))
  ':continue)

(define-application-command application--builtin-forget-command
    (:name              "forget"
     :argument          "[ID]"
     :description       "retract one fact"
     :tip               "Retract a fact and see what relied on it."
     :busy-behavior     :apply
     :terminal-behavior :shared)
    (application &optional identifier)
  (application-present
   application
   (if identifier
       (application-fact-forget-entry application identifier)
       (application-failure-line "usage: (forget \"ID\"); (facts) lists facts")))
  ':continue)
