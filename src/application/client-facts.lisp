(in-package #:autolith)

;;;; -- Client Fact Data --

(-> application-client--fact-revision (fact-manager-item) string)
(defun application-client--fact-revision (item)
  "Return a digest of the complete direct record, or the evaluated derived record."
  (fact-source-text-digest
   (with-standard-io-syntax
     (prin1-to-string (or (fact-manager-item--version item) (fact--record (fact-manager-item-data item)))))))

(-> application-client--fact-summary (fact-manager-item) list)
(defun application-client--fact-summary (item)
  "Return the identity, revision and searchable metadata of ITEM."
  (let ((fact (fact-manager-item-data item)))
    (list :id (fact-manager-item-identifier item) :uri (fact-manager-item-key item)
          :revision    (application-client--fact-revision item)
          :scope (fact-scope fact) :title (fact-manager-item-title item) :tags (copy-list (fact-tags fact))
          :updated-at (fact-updated-at fact) :status (fact-manager-item-status item)
          :editable-p  (application-fact-manager-editable-p item)
          :search-text (fact-manager-item-search-text item))))

(-> application-client--fact-item (application string &key (:revision (option string))) fact-manager-item)
(defun application-client--fact-item (application id &key revision)
  "Find an exact visible ID or URI and check REVISION if supplied."
  (let ((item (find-if (lambda (item)
                         (or (equal id (fact-manager-item-identifier item))
                             (equal id (fact-manager-item-key item))))
                       (application-fact-manager-items application))))
    (unless item
      (world-mux-reject (if revision ':conflict ':not-found) "The fact changed or disappeared."))
    (when (and revision (or (not (application-fact-manager-editable-p item))
                            (not (equal revision (application-client--fact-revision item)))))
      (world-mux-reject ':conflict "The fact changed or disappeared. Refresh before editing."))
    item))

(-> application-client--fact-proof (list) list)
(defun application-client--fact-proof (tree)
  "Return TREE with rule bindings represented as named display values."
  (let ((copy (copy-list tree)))
    (dolist (kind '(:supports :justifications))
      (setf (getf copy kind)
            (loop for proof in (getf tree kind)
                  collect (let ((entry (copy-list proof)))
                            (when (getf proof :bindings)
                              (setf (getf entry :bindings)
                                    (loop for binding in (getf proof :bindings)
                                          collect (list :name (first binding) :text (term-display (rest binding))))))
                            (setf (getf entry :premises) (mapcar #'application-client--fact-proof (getf proof :premises)))
                            entry))))
    copy))

(-> application-client-facts
    (application &key (:scope keyword) (:query string) (:offset integer) (:limit (option integer))
                      (:request-id (option (unsigned-byte 64))) &allow-other-keys) list)
(defun application-client-facts
    (application &key (scope ':all) (query "") (offset 0) limit request-id &allow-other-keys)
  "Return all matching visible summaries that fit in a reply, or at most LIMIT if supplied."
  (unless (and (member scope '(:all :workspace :global :personal)) (not (minusp offset))
               (or (null limit) (plusp limit)))
    (world-mux-reject ':invalid-arguments "Use a visible scope, a nonnegative offset and a positive limit."))
  (let* ((items     (application-fact-manager-items application))
         (terms     (when (non-empty-string-p query) (fact--search-terms query)))
         (matches   (remove-if-not
                     (lambda (item)
                       (and (or (eq scope ':all) (eq scope (fact-manager-item-scope item)))
                            (every (lambda (term) (search term (fact-manager-item-search-text item) :test #'char-equal)) terms)))
                     items))
         (total     (length matches))
         (start     (min offset total))
         (end       (if limit (min total (+ start limit)) total))
         (summaries (mapcar #'application-client--fact-summary (subseq matches start end)))
         (count     (length summaries)))
    (labels ((page (size)
               (let ((next (+ start size)))
                 (list :items (subseq summaries 0 size) :total total :unfiltered-total (length items)
                       :next-offset (when (< next total) next))))

             (frame (reply)
               (list :reply :id (or request-id #xffffffffffffffff) :result reply)))
      (let ((reply (page count)))
        (if (application-client-history--frame-size (frame reply))
            reply
            (let* ((low  1)
                   (high (1- count))
                   (best (page (min 1 count))))
              (world-frame-size (frame best))
              (loop while (< low high)
                    for middle = (ceiling (+ low high) 2)
                    for candidate = (page middle)
                    do (if (application-client-history--frame-size (frame candidate))
                           (setf low middle best candidate)
                           (setf high (1- middle))))
              best))))))

(-> application-client-fact-get (application &key (:fact-id string) &allow-other-keys) list)
(defun application-client-fact-get (application &key fact-id &allow-other-keys)
  "Return a visible fact record with assessed provenance, proof and dependents."
  (let* ((item       (application-client--fact-item application fact-id))
         (fact       (fact-manager-item-data item))
         (assessor   (fact-assessor-create (application-configuration application)))
         (assessment (fact-assess assessor fact))
         (record     (copy-list (rest (fact--record fact)))))
    (remf record :proposition)
    (setf (getf record :uri) (fact-manager-item-key item)
          (getf record :revision) (application-client--fact-revision item)
          (getf record :status) (fact-manager-item-status item)
          (getf record :editable-p) (application-fact-manager-editable-p item)
          (getf record :label) (fact-manager-item-title item)
          (getf record :proposition-text) (when (node-proposition fact)
                                           (proposition-display (node-proposition fact) (node-schema fact)))
          (getf record :assessment) (list :status  (fact-assessment-status assessment)
                                         :summary  (fact-assessment-summary assessment)
                                         :sources  (copy-tree (fact-assessment-source-outcomes assessment))
                                         :premises (copy-tree (fact-assessment-premise-outcomes assessment)))
          (getf record :proof) (when (node-proposition fact)
                                (application-client--fact-proof
                                 (first (knowledge-explain (fact-assessor-view assessor) (node-identifier fact)))))
          (getf record :dependents) (loop for dependent in (fact-assessor-dependents assessor (node-identifier fact))
                                         collect (list :id (node-identifier dependent) :title (application-fact--title dependent))))
    record))

(-> application-client-fact-save
    (application &key (:fact-id (option string)) (:revision (option string)) (:scope fact-scope)
     (:title (option string)) (:tags list) (:content (option string)) &allow-other-keys) list)
(defun application-client-fact-save
    (application &key fact-id revision (scope ':workspace scope-p) (title nil title-p)
                      (tags nil tags-p) (content nil content-p) &allow-other-keys)
  "Create a prose fact or update the captured direct record at FACT-ID and REVISION."
  (when (and fact-id (not (non-empty-string-p revision)))
    (world-mux-reject ':invalid-arguments "Supply the observed revision for an edit."))
  (handler-case
      (let* ((arguments (append (when scope-p (list :scope scope))
                                (when title-p (list :title (and (non-empty-string-p title) title)))
                                (when tags-p (list :tags tags))
                                (when content-p (list :content (and (non-empty-string-p content) content)))))
             (fact      (if fact-id
                            (apply #'application-fact-manager-save application
                                   (application-client--fact-item application fact-id :revision revision) arguments)
                            (apply #'application-fact-manager-create application arguments))))
        (application-client--fact-summary (application-client--fact-item application (node-identifier fact))))
    (fact-manager-conflict ()
      (world-mux-reject ':conflict "The fact changed or disappeared. Refresh before editing."))
    (fact-error (condition)
      (world-mux-reject ':invalid-arguments (autolith-error-message condition)))
    (knowledge-error (condition)
      (world-mux-reject ':invalid-arguments (princ-to-string condition)))))

(-> application-client-fact-forget
    (application &key (:fact-id string) (:revision string) &allow-other-keys) list)
(defun application-client-fact-forget (application &key fact-id revision &allow-other-keys)
  "Retract the direct record at FACT-ID and REVISION and return the dependent impact."
  (unless (non-empty-string-p revision)
    (world-mux-reject ':invalid-arguments "Supply the observed revision for a retraction."))
  (handler-case
      (application-fact-manager-forget application (application-client--fact-item application fact-id :revision revision))
    (fact-manager-conflict ()
      (world-mux-reject ':conflict "The fact changed or disappeared. Refresh before editing."))))
