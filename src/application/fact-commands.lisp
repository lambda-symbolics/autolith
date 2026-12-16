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
                     (and (node-proposition fact)
                          (proposition-display (node-proposition fact) (node-schema fact)))
                     (fact-content fact)
                     (node-identifier fact))
                 :single-line-p t))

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
  "Report ambiguous IDENTIFIER with exact references for MATCHES."
  (append
   (terminal-failure-line (format nil "fact ID ~S is ambiguous" (sanitize-text identifier :single-line-p t)))
   (loop for fact in matches
         collect (terminal-span ':dim
                                (format nil "~%  ~A · ~A"
                                        (application-fact--title fact)
                                        (resource-item-uri "fact" (node-identifier fact)))))))

(-> application-fact--missing (string) list)
(defun application-fact--missing (identifier)
  "Report an IDENTIFIER matching no accessible fact."
  (terminal-failure-line
   (format nil "no fact matches ~S; (facts) lists them" (sanitize-text identifier :single-line-p t))))

(-> application-facts-entry (application &key (:query (option string))) list)
(defun application-facts-entry (application &key query)
  "List facts in the same attention order as the fact manager."
  (let* ((terms (and query (fact--search-terms query)))
         (items (remove-if-not (lambda (item)
                                (let ((text (string-downcase (fact-manager-item-search-text item))))
                                  (every (lambda (term) (search term text)) terms)))
                              (application-fact-manager-items application)))
         (count (length items)))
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

(-> application-fact--status-style (keyword) terminal-style)
(defun application-fact--status-style (status)
  "Return the semantic terminal style for fact or evidence STATUS."
  (case status
    ((:current :supported :holds)
     ':success)
    (:conflicted
     ':failure)
    ((:stale :expired :changed :missing :failed)
     ':notice)
    ((:pending :unverified)
     ':hint)
    (otherwise
     ':dim)))

(-> application-fact--link (string) termdown:widget)
(defun application-fact--link (identifier)
  "Return a colored exact fact reference that inserts its lookup when clicked."
  (termdown:make-widget ':link (resource-item-uri "fact" identifier)
                        (list ':insert (format nil "(fact ~S)" identifier))))

(-> application-fact--field (string list) list)
(defun application-fact--field (label spans)
  "Return an aligned metadata row with LABEL and styled value SPANS."
  (append (list (terminal-span ':dim (format nil "  ~12A  " label)))
          spans (list (terminal-span ':plain (string #\Newline)))))

(-> application-fact--timestamp (string timestamp) list)
(defun application-fact--timestamp (label time)
  "Return a local timestamp row with distinct colors for its date and time."
  (when (plusp time)
    (let ((text (application--timestamp-text time)))
      (application-fact--field
       label (list (terminal-span ':syntax-number (subseq text 0 10))
                   (terminal-span ':dim "  ")
                   (terminal-span ':timestamp-time (subseq text 11))
                   (terminal-span ':dim " local"))))))

(-> application-fact--details (fact) list)
(defun application-fact--details (fact)
  "Return the scope, dates, conversation and tags of FACT as styled metadata."
  (append
   (list (terminal-span ':brand (format nil "~%Details~%")))
   (application-fact--field
    "scope" (list (terminal-span ':code (sanitize-text (fact-resource--scope-label fact)
                                                     :single-line-p t))))
   (application-fact--timestamp "created" (fact-created-at fact))
   (application-fact--timestamp "updated" (fact-updated-at fact))
   (when (fact-source-conversation fact)
     (application-fact--field
      "conversation" (list (terminal-span ':code
                                         (sanitize-text
                                          (conversation-identifier-display (fact-source-conversation fact))
                                          :single-line-p t)))))
   (when (fact-tags fact)
     (application-fact--field
      "tags" (list (terminal-span ':syntax-keyword
                                 (sanitize-text (format nil "~{~A~^, ~}" (fact-tags fact))
                                                :single-line-p t)))))))

(-> application-fact--source (list) list)
(defun application-fact--source (outcome)
  "Return a bulleted source with distinct styles for its label and quote."
  (multiple-value-bind (label quote note) (fact-resource--source-parts outcome)
    (let ((style (application-fact--status-style (getf outcome :outcome))))
      (append
       (list (terminal-span ':dim "  • ")
             (terminal-span style (sanitize-text label :single-line-p t)))
       (when quote
         (list (terminal-span ':code (format nil " \"~A\"" (sanitize-text quote)))))
       (list (terminal-span style (format nil "~A~%" note)))))))

(-> application-fact--proof (list &key (:indent integer) (:root-p boolean)) list)
(defun application-fact--proof (tree &key (indent 2) root-p)
  "Return a styled explanation TREE with linked premises and colored evidence states."
  (let ((padding (make-string indent :initial-element #\Space)))
    (append
     (unless root-p
       (list (terminal-span ':dim padding)
             (application-fact--link (getf tree :claim))
             (terminal-span ':plain
                            (format nil " ~A~%"
                                    (sanitize-text (or (getf tree :text) "") :single-line-p t)))))
     (cond
       ((or (getf tree :repeated) (getf tree :more))
        (list (terminal-span ':hint
                             (format nil "~A  ~A~%" padding
                                     (if (getf tree :repeated) "shown above" "open the fact to continue")))))
       (t
        (append
         (unless root-p
           (list (terminal-span (application-fact--status-style (getf tree :status))
                                (format nil "~A  ~(~A~) · ~(~A~)~%" padding
                                        (getf tree :status) (getf tree :applicability)))))
         (loop for support in (getf tree :supports)
               for state = (getf support :state)
               append
               (list (terminal-span ':dim (format nil "~A• " padding))
                     (terminal-span ':syntax-keyword (format nil "~(~A~)" (getf support :basis)))
                     (terminal-span ':dim " · ")
                     (terminal-span (application-fact--status-style state)
                                    (knowledge-applicability-text state (getf support :reason)))
                     (terminal-span ':dim (format nil " · ~A~%" (sanitize-text (getf support :support) :single-line-p t)))
                     (terminal-span (if (eq state ':current) ':emphasis ':dim)
                                    (format nil "~A  ~A~%" padding (sanitize-text (getf support :text))))))
         (loop for justification in (getf tree :justifications)
               append
               (append
                (list (terminal-span ':dim (format nil "~Aderived by " padding))
                      (terminal-span ':code (sanitize-text (knowledge-justification-label justification)
                                                           :single-line-p t))
                      (terminal-span ':dim
                                     (format nil "~@[ with ~{~A~^, ~}~]~%"
                                             (mapcar (lambda (binding)
                                                       (sanitize-text
                                                        (format nil "~A = ~A" (first binding)
                                                                (term-display (rest binding)))
                                                        :single-line-p t))
                                                     (getf justification :bindings)))))
                (loop for premise in (getf justification :premises)
                      append (application-fact--proof premise :indent (+ indent 2)))))
         (when (getf tree :conflicts)
           (append (list (terminal-span ':failure (format nil "~Aconflicts with~%" padding)))
                   (loop for id in (getf tree :conflicts)
                         append (list (terminal-span ':dim (format nil "~A  " padding))
                                      (application-fact--link id)
                                      (terminal-span ':plain (string #\Newline))))))
         (when (plusp (getf tree :archived-supports 0))
           (list (terminal-span ':dim
                                (format nil "~A~D archived support~:P~%"
                                        padding (getf tree :archived-supports)))))))))))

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
                (id         (node-identifier fact))
                (assessment (fact-assess assessor fact))
                (state      (application-fact-manager--status fact assessor :evaluated (view-node view id)))
                (dependents (fact-assessor-dependents assessor id))
                (proof      (when (node-proposition fact) (first (knowledge-explain view id)))))
           (append
            (list (terminal-span ':brand (format nil "# fact  ~A~%" (application-fact--title fact)))
                  (terminal-span ':dim "  ")
                  (application-fact--link id)
                  (terminal-span ':dim (format nil " · ~(~A~)~%  status: " (fact-scope fact)))
                  (terminal-span (application-fact--status-style state) (string-downcase (symbol-name state)))
                  (terminal-span ':dim
                                 (if (eq (fact-assessment-status assessment) ':current)
                                     (string #\Newline)
                                     (format nil " (~A)~%" (sanitize-text (fact-assessment-summary assessment))))))
            (when (fact-content fact)
              (list (terminal-span ':plain (format nil "~%~A~%" (sanitize-text (fact-content fact))))))
            (when (node-proposition fact)
              (list (terminal-span ':brand (format nil "~%Proposition~%"))
                    (terminal-span ':code
                                   (format nil "  ~A~%"
                                           (sanitize-text (proposition-display (node-proposition fact)
                                                                               (node-schema fact)))))))
            (when (fact-assessment-source-outcomes assessment)
             (append (list (terminal-span ':brand (format nil "~%Sources~%")))
                     (loop for outcome in (fact-assessment-source-outcomes assessment)
                           append (application-fact--source outcome))))
            (when (fact-assessment-premise-outcomes assessment)
              (cons (terminal-span ':brand (format nil "~%Premises~%"))
                    (loop for outcome in (fact-assessment-premise-outcomes assessment)
                          collect (termdown:make-widget
                                   (application-fact--status-style (getf outcome :outcome))
                                   (sanitize-text (fact-resource--premise-line outcome :bullet "•"))
                                   (list ':insert (format nil "(fact ~S)" (getf outcome :id)))))))
            (when dependents
              (cons (terminal-span ':brand (format nil "~%Relied on by~%"))
                    (loop for dependent in dependents
                          append (list (terminal-span ':dim "  ")
                                       (application-fact--link (node-identifier dependent))
                                       (terminal-span ':plain
                                                      (format nil "  ~A~%" (application-fact--title dependent)))))))
            (when (getf proof :text)
              (cons (terminal-span ':brand (format nil "~%Proof~%"))
                    (application-fact--proof proof :root-p t)))
            (application-fact--details fact))))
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

(-> application-fact-forget-entry (application string &key (:guard (option function))) list)
(defun application-fact-forget-entry (application reference &key guard)
  "Retract one fact and show what relied on it. GUARD binds a manager write to its snapshot."
  (let ((configuration (application-configuration application)))
    (multiple-value-bind (fact status matches) (application-fact--resolve configuration reference)
      (case status
        (:found
         (when (node-derived-p fact)
           (when guard
             (error 'fact-manager-conflict :key reference))
           (return-from application-fact-forget-entry
             (terminal-failure-line "You cannot retract a derived fact. Use (why \"ID\") to inspect the supporting facts.")))
         (let* ((result     (application-fact-retract application fact :guard guard))
                (dependents (getf result :dependents)))
           (append
            (list (terminal-span ':success (format nil "✓ forgot  ~A~%" (getf result :title))))
            (when dependents
              (cons (terminal-span ':notice (format nil "  Dependent facts may now be stale:~%"))
                    (loop for dependent in dependents
                          collect (terminal-span ':plain
                                                 (format nil "    ~A · ~A~%"
                                                         (getf dependent :title)
                                                         (resource-item-uri "fact" (getf dependent :id)))))))
            (application-fact--withdrawn-rows (getf result :changes)))))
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
  (application-present application (application-facts-entry application :query query))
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
  (cond
    (identifier
     (application-present application (application-fact-entry application identifier)))
    (t
     (application-present application (terminal-failure-line "Use (fact \"ID\") to open a fact. Use (facts) to list facts."))))
  ':continue)

(define-application-command application--builtin-forget-command
    (:name              "forget"
     :argument          "[ID]"
     :description       "retract one fact"
     :tip               "Retract a fact and see what relied on it."
     :busy-behavior     :inspect
     :terminal-behavior :shared)
    (application &optional identifier)
  (application-present
   application
   (if identifier
       (application-fact-forget-entry application identifier)
       (terminal-failure-line "Use (forget \"ID\") to retract a fact. Use (facts) to list facts.")))
  ':continue)
