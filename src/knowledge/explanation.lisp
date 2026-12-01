(in-package #:autolith)

;;;; -- Knowledge Explanations and Changes --

(defparameter *knowledge-explanation-node-limit* 32
  "The most claims one page of an explanation expands.")

(defparameter *knowledge-change-limit* 64
  "The most changes one comparison reports.")


;;;; -- Text --

(-> fact-text (fact) string)
(defun fact-text (node)
  "Return the prose or rendered formal assertion of NODE."
  (or (fact--text node)
      (setf (fact--text node)
            (or (fact-content node)
                (and (fact-proposition node)
                     (knowledge-proposition-display (fact-proposition node) (fact-schema node)))
                (fact-title node) (fact-identifier node)))))

(-> knowledge-evidence-text (list) string)
(defun knowledge-evidence-text (evidence)
  "Return a short description of where EVIDENCE, an evidence plist, came from."
  (let* ((source     (getf evidence :source))
         (properties (rest source))
         (quote      (getf properties :quote)))
    (format nil "~A~@[ \"~A\"~]"
            (ecase (first source)
              (:file
               (getf properties :path))
              (:url
               (getf properties :url))
              (:user
               "you said")
              (:tool
               (format nil "tool ~A" (getf properties :name)))
              (:fact
               (format nil "fact ~A" (getf properties :id)))
              (:mission
               (format nil "mission ~A" (getf properties :id)))
              (:skill
               (format nil "skill ~A" (getf properties :id))))
            quote)))

(-> knowledge-applicability-text (keyword (option keyword)) string)
(defun knowledge-applicability-text (state reason)
  "Return why evidence in STATE, refined by REASON, does or does not apply."
  (ecase state
    (:current
     "holds")
    (:changed
     "changed")
    (:missing
     (if (eq reason ':forgotten) "was forgotten" "is missing"))
    (:expired
     "expired")
    (:retracted
     "was retracted")
    (:pending
     "is not valid yet")
    (:unverified
     "could not be checked")))

(-> knowledge-justification-label (list) string)
(defun knowledge-justification-label (proof)
  "Return the scope, rule ID and version of PROOF as a label."
  (format nil "~@[~(~A~) ~]~A v~D" (first (getf proof :owner))
          (getf proof :rule) (getf proof :version)))

(-> fact-json (knowledge-view fact) json-object)
(defun fact-json (view fact)
  "Return FACT's identity, prose, optional proposition, basis and evaluated status as JSON."
  (let ((object (json-object
                 "id" (fact-identifier fact)
                 "fact" (fact-text fact)
                 "basis" (map 'vector
                              (lambda (set) (format nil "~{~(~A~)~^+~}" set))
                              (fact-bases fact))))
        (proposition (fact-proposition fact)))
    (when proposition
      (setf (gethash "predicate" object) (knowledge-proposition-predicate proposition)
            (gethash "arguments" object) (map 'vector #'knowledge-term->json
                                               (knowledge-proposition-arguments proposition))))
    (when (fact-negated-p fact)
      (setf (gethash "negated" object) t))
    (when (fact-derived-p fact)
      (setf (gethash "derived" object)
            (knowledge-justification-label (first (fact-justifications fact)))))
    (unless (eq (fact-status view fact) ':supported)
      (setf (gethash "status" object)
            (string-downcase (symbol-name (fact-status view fact)))))
    object))

(-> fact-relevance (fact list) (integer 0))
(defun fact-relevance (fact terms)
  "Return how many lowercase TERMS appear in FACT's prose or proposition."
  (let ((haystack (or (fact--haystack fact)
                      (setf (fact--haystack fact)
                            (string-downcase
                             (format nil "~A ~@[~A~] ~{~A~^ ~} ~S"
                                     (fact-text fact) (fact-title fact) (fact-tags fact)
                                     (fact-proposition fact)))))))
    (count-if (lambda (term) (search term haystack)) terms)))


;;;; -- Explanations --

(-> knowledge--explain-support (knowledge-view list) list)
(defun knowledge--explain-support (view support)
  "Return the root observation and conjunctive prerequisites of evaluated SUPPORT."
  (let* ((evidence (loop for id in (knowledge-support-evidence-identifiers support)
                         for record = (or (find id (getf support :evidence-records)
                                                :key (lambda (item) (getf item :id)) :test #'string=)
                                          (knowledge-base-evidence-record (knowledge-view-base view) id))
                         when record collect record))
         (root (first evidence)))
    (list :support (getf support :id) :basis (getf support :basis)
          :state (getf support :state) :reason (getf support :reason)
          :evidence (getf support :evidence) :requirements (copy-list (getf support :requirements))
          :premises (loop for record in evidence
                          for source = (getf record :source)
                          when (eq (first source) ':fact) collect (getf (rest source) :id))
          :text (if evidence (format nil "~{~A~^ + ~}" (mapcar #'knowledge-evidence-text evidence)) "assumed")
          :observed-at (and root (getf root :observed-at)))))

(-> knowledge--archived-node (knowledge-view string) (option fact))
(defun knowledge--archived-node (view identifier)
  "Return the accessible historical fact IDENTIFIER, without modifying VIEW."
  (let* ((base (knowledge-view-base view))
         (history (knowledge-base-claim-history base identifier)))
    (when (and history
               (knowledge-visible-p (getf history :scope) (getf history :workspace)
                                    (knowledge-view-workspace view) :owner (getf history :owner)))
      (let ((node (fact--snapshot base history)))
        (setf (fact-supports node)
              (mapcar (lambda (support)
                        (multiple-value-bind (state reason)
                            (evidence-check-support (knowledge-view-check view) base support)
                          (list* :id (getf support :support) :state state :reason reason
                                 :evidence-records
                                 (loop for id in (knowledge-support-evidence-identifiers support)
                                       for record = (gethash id (getf history :evidence))
                                       when record collect record)
                                 support)))
                      (fact-supports node)))
        node))))

(-> knowledge--node-premises (knowledge-view fact) list)
(defun knowledge--node-premises (view node)
  "Return the fact prerequisites of stored supports and rule proofs of NODE."
  (remove-duplicates
   (append (loop for support in (fact-supports node)
                 append (getf (knowledge--explain-support view support) :premises))
           (loop for proof in (fact-justifications node) append (getf proof :premises)))
   :test #'string=))

(-> knowledge-explain
    (knowledge-view (or string list) &key (:limit integer))
    (values list list))
(defun knowledge-explain (view identifiers &key (limit *knowledge-explanation-node-limit*))
  "Return explanation trees for claim IDENTIFIERS and the cursor to continue.

IDENTIFIERS is one claim identifier or a cursor returned earlier. Claims are
expanded breadth first, at most LIMIT per page; a premise left unexpanded is
marked :MORE and its identifier joins the returned cursor. :ARCHIVED-SUPPORTS
counts a claim's retracted supports kept only in the log; an archived claim is
explained from the log."
  (let ((queue    (if (stringp identifiers) (list identifiers) (copy-list identifiers)))
        (trees    (make-hash-table :test #'equal))
        (roots    (if (stringp identifiers) (list identifiers) (copy-list identifiers)))
        (expanded 0)
        (cursor   nil))
    (loop while queue
          do (let* ((identifier (pop queue))
                    (node       (or (knowledge-view-node view identifier)
                                    (knowledge--archived-node view identifier))))
               (cond
                 ((gethash identifier trees))
                 ((null node)
                  (setf (gethash identifier trees)
                        (list :claim identifier :status ':unknown :applicability ':unknown)))
                 ((>= expanded limit)
                  (push identifier cursor)
                  (setf (gethash identifier trees)
                        (list :claim identifier :text (fact-text node) :more t)))
                 (t
                  (incf expanded)
                  (setf (gethash identifier trees)
                        (list :claim         identifier
                              :text          (fact-text node)
                              :status        (fact-status view node)
                              :applicability (fact-applicability node)
                              :bases         (fact-bases node)
                              :conflicts     (fact-conflicts node)
                              :supports      (mapcar (lambda (support)
                                                       (knowledge--explain-support view support))
                                                     (fact-supports node))
                              :justifications
                              (mapcar (lambda (justification)
                                        (list :rule     (getf justification :rule)
                                              :owner    (getf justification :owner)
                                              :version  (getf justification :version)
                                              :bindings (getf justification :bindings)
                                              :premises (getf justification :premises)))
                                      (fact-justifications node))))
                  (let ((archived (getf (knowledge-base-claim (knowledge-view-base view) identifier)
                                        :archived-supports 0)))
                    (when (plusp archived)
                      (setf (getf (gethash identifier trees) :archived-supports) archived)))
                  (setf queue (append queue (knowledge--node-premises view node)))))))
    (labels ((tree (identifier seen)
               (let ((entry (copy-list (gethash identifier trees))))
                 (dolist (kind '(:supports :justifications))
                   (setf (getf entry kind)
                         (mapcar (lambda (proof)
                                   (let ((copy (copy-list proof)))
                                     (setf (getf copy :premises)
                                           (mapcar (lambda (premise)
                                                     (if (member premise seen :test #'string=)
                                                         (list :claim premise :repeated t)
                                                         (tree premise (cons premise seen))))
                                                   (getf proof :premises)))
                                     copy))
                                 (getf entry kind))))
                 entry)))
      (values (mapcar (lambda (root) (tree root (list root))) roots)
              (nreverse cursor)))))


;;;; -- Snapshots and Changes --

(-> knowledge-view-snapshot (knowledge-view) list)
(defun knowledge-view-snapshot (view)
  "Return the portable record of which claims VIEW supports.

Each entry includes stored and derived prerequisites, so a later withdrawal
can be traced through the same fact graph."
  (sort
   (loop for node being the hash-values of (knowledge-view-nodes view)
         when (fact-supported-p node)
           collect (list :claim      (fact-identifier node)
                         :text       (fact-text node)
                         :key        (and (fact-schema node)
                                          (knowledge-proposition-key (fact-proposition node)
                                                                     (fact-schema node)))
                         :premises   (knowledge--node-premises view node)
                         :conflicted (and (fact-conflicts node) t)))
   #'string< :key (lambda (entry) (getf entry :claim))))

(-> knowledge--withdrawal-causes (knowledge-view list) list)
(defun knowledge--withdrawal-causes (view entry)
  "Return sentences explaining why snapshot ENTRY's claim is no longer supported."
  (let ((node (or (knowledge-view-node view (getf entry :claim))
                  (knowledge--archived-node view (getf entry :claim)))))
    (cond
      ((and node (fact-supports node) (null (getf entry :premises)))
       (loop for support in (fact-supports node)
             unless (eq (getf support :state) ':current)
               collect (let ((explained (knowledge--explain-support view support)))
                         (format nil "~A ~A" (getf explained :text)
                                 (knowledge-applicability-text (getf support :state)
                                                               (getf support :reason))))))
      ((getf entry :premises)
       (loop for premise in (getf entry :premises)
             for premise-node = (or (knowledge-view-node view premise)
                                    (knowledge--archived-node view premise))
             unless (and premise-node (fact-supported-p premise-node))
               append (if premise-node
                          (let ((reasons (knowledge--withdrawal-causes
                                          view (list :claim premise))))
                            (list (format nil "~A ~(~A~)~@[: ~{~A~^; ~}~]"
                                          (fact-text premise-node)
                                          (fact-applicability premise-node)
                                          reasons)))
                          (list (format nil "premise ~A is unknown" premise)))))
      (t
       nil))))

(-> knowledge-view-changes (list knowledge-view) list)
(defun knowledge-view-changes (snapshot view)
  "Return what changed from SNAPSHOT to VIEW, at most the change limit.

Changes are plists of :KIND :CHANGED (a keyed value moved :FROM one text :TO
another), :NEW, :WITHDRAWN (with :CAUSES), or :CONFLICT."
  (let* ((current (knowledge-view-snapshot view))
         (before  (make-hash-table :test #'equal))
         (after   (make-hash-table :test #'equal))
         (changes nil)
         (moved   (make-hash-table :test #'equal)))
    (dolist (entry snapshot)
      (setf (gethash (getf entry :claim) before) entry))
    (dolist (entry current)
      (setf (gethash (getf entry :claim) after) entry))
    (dolist (entry current)
      (unless (gethash (getf entry :claim) before)
        (let ((replaced (and (getf entry :key)
                             (find-if (lambda (old)
                                        (and (equal (getf old :key) (getf entry :key))
                                             (null (gethash (getf old :claim) after))))
                                      snapshot))))
          (cond
            (replaced
             (setf (gethash (getf replaced :claim) moved) t)
             (push (list :kind   ':changed
                         :claim  (getf entry :claim)
                         :from   (getf replaced :text)
                         :to     (getf entry :text)
                         :causes (knowledge--withdrawal-causes view replaced))
                   changes))
            (t
             (push (list :kind ':new :claim (getf entry :claim) :text (getf entry :text))
                   changes))))))
    (dolist (entry snapshot)
      (unless (or (gethash (getf entry :claim) after)
                  (gethash (getf entry :claim) moved))
        (push (list :kind   ':withdrawn
                    :claim  (getf entry :claim)
                    :text   (getf entry :text)
                    :causes (knowledge--withdrawal-causes view entry))
              changes)))
    (dolist (entry current)
      (let ((old (gethash (getf entry :claim) before)))
        (when (and (getf entry :conflicted) (or (null old) (not (getf old :conflicted))))
          (push (list :kind ':conflict :claim (getf entry :claim) :text (getf entry :text))
                changes))))
    (let ((ordered (nreverse changes)))
      (subseq ordered 0 (min (length ordered) *knowledge-change-limit*)))))

(-> knowledge-change-lines (list) list)
(defun knowledge-change-lines (changes)
  "Return one line describing each knowledge change."
  (mapcar (lambda (change)
            (ecase (getf change :kind)
              (:new
               (format nil "now holds: ~A (~A)" (getf change :text) (getf change :claim)))
              (:withdrawn
               (format nil "no longer holds: ~A~@[ because ~{~A~^; ~}~]"
                       (getf change :text) (getf change :causes)))
              (:changed
               (format nil "changed: ~A, was ~A" (getf change :to) (getf change :from)))
              (:conflict
               (format nil "conflicts: ~A (~A)" (getf change :text)
                       (getf change :claim)))))
          changes))
