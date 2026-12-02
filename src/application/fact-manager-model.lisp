(in-package #:autolith)

;;;; -- Fact Manager Model --

(defclass fact-manager-item ()
  ((data :initarg :data :reader fact-manager-item-data
         :documentation "The visible fact captured for this row.")
   (key :initarg :key :reader fact-manager-item-key
        :documentation "The canonical exact fact URI used for selection.")
   (title :initarg :title :reader fact-manager-item-title
          :documentation "The terminal-safe title or proposition.")
   (status :initarg :status :reader fact-manager-item-status
           :documentation "The most urgent finding from assessment and evaluation.")
   (search-text :initarg :search-text :reader fact-manager-item-search-text
                :documentation "The searchable text, provenance and identifiers.")
   (version :initarg :version :reader fact-manager-item--version
            :documentation "The direct record snapshot, or NIL for a derived-only fact."))
  (:documentation "One searchable, revisioned fact row."))

(define-condition fact-manager-conflict (autolith-error)
  ((key :initarg :key :reader fact-manager-conflict-key
        :documentation "The exact URI whose captured version no longer matches."))
  (:default-initargs :message "The fact changed or disappeared. Refresh before editing.")
  (:documentation "A fact manager mutation used a changed or disappeared assertion.")
  (:report (lambda (condition stream)
             (format stream "~A changed or disappeared. Refresh before editing."
                     (fact-manager-conflict-key condition)))))

(-> fact-manager-item-identifier (fact-manager-item) string)
(defun fact-manager-item-identifier (item)
  "Return the stable fact identifier of ITEM."
  (node-identifier (fact-manager-item-data item)))

(-> fact-manager-item-scope (fact-manager-item) fact-scope)
(defun fact-manager-item-scope (item)
  "Return the scope of ITEM."
  (fact-scope (fact-manager-item-data item)))

(-> application-fact-manager--status (fact fact-assessor &key (:evaluated (option fact))) keyword)
(defun application-fact-manager--status (fact assessor &key evaluated)
  "Return the most urgent status among FACT's provenance and current proposition."
  (let ((assessment (fact-assessment-status (fact-assess assessor fact)))
        (formal     (when evaluated
                      (if (eq (node-status (fact-assessor-view assessor) evaluated) ':conflicted)
                          ':conflicted
                          (fact-applicability evaluated)))))
    (cond
      ((member formal '(:conflicted :stale :expired))
       formal)
      ((eq assessment ':stale)
       assessment)
      ((member formal '(:unverified :pending))
       formal)
      ((eq assessment ':unverified)
       assessment)
      (t
       (or formal assessment)))))

(-> application-fact-manager--item (fact fact-assessor &key (:stored (option fact))) fact-manager-item)
(defun application-fact-manager--item (fact assessor &key stored)
  "Project FACT and its evaluated proof into a single manager row."
  (let* ((view      (fact-assessor-view assessor))
         (id        (node-identifier fact))
         (evaluated (view-node view id))
         (uri       (resource-item-uri "fact" id))
         (sentence  (when (node-proposition fact)
                      (proposition-display (node-proposition fact) (node-schema (or evaluated fact))))))
    (make-instance 'fact-manager-item
                   :data        fact
                   :key         uri
                   :title       (application-fact--title fact)
                   :status      (application-fact-manager--status fact assessor :evaluated evaluated)
                   :search-text (format nil "~A ~A ~A ~A ~{~A ~} ~S ~S ~S"
                                        uri (fact-title fact) (fact-content fact) sentence (fact-tags fact)
                                        (fact-sources fact) (fact-premises fact)
                                        (and evaluated (fact-supports evaluated)))
                   :version     (fact-resource--record-snapshot stored))))

(-> application-fact-manager--rank (fact-manager-item) integer)
(defun application-fact-manager--rank (item)
  "Rank items that need attention above well-supported items."
  (case (fact-manager-item-status item)
    ((:conflicted :stale :expired)
     0)
    ((:unverified :pending)
     1)
    (otherwise
     2)))

(-> application-fact-manager-items (application &key (:assessor fact-assessor)) list)
(defun application-fact-manager-items
    (application &key (assessor (fact-assessor-create (application-configuration application))))
  "List visible facts in one order: attention first, newest next, exact ID last."
  (let* ((configuration (application-configuration application))
         (view          (fact-assessor-view assessor))
         (base          (knowledge-view-base view))
         (direct        (make-hash-table :test #'equal)))
    (dolist (fact (fact-list configuration :base base))
      (setf (gethash (node-identifier fact) direct) fact))
    (sort (loop for fact in (fact-current configuration :view view)
                for stored = (gethash (node-identifier fact) direct)
                collect (application-fact-manager--item fact assessor :stored stored))
          (lambda (left right)
            (let ((a-rank (application-fact-manager--rank left))
                  (b-rank (application-fact-manager--rank right))
                  (a-time (fact-updated-at (fact-manager-item-data left)))
                  (b-time (fact-updated-at (fact-manager-item-data right))))
              (cond
                ((/= a-rank b-rank)
                 (< a-rank b-rank))
                ((/= a-time b-time)
                 (> a-time b-time))
                (t
                 (string< (fact-manager-item-identifier left) (fact-manager-item-identifier right)))))))))

(-> application-fact-manager-detail (application fact-manager-item) list)
(defun application-fact-manager-detail (application item)
  "Inspect ITEM by its exact URI."
  (application-fact-entry application (fact-manager-item-key item)))

(-> application-fact-manager-editable-p (fact-manager-item) boolean)
(defun application-fact-manager-editable-p (item)
  "Return true when ITEM has a stored assertion to annotate or edit."
  (not (null (fact-manager-item--version item))))

(-> application-fact-manager-deletable-p (fact-manager-item) boolean)
(defun application-fact-manager-deletable-p (item)
  "Return true when ITEM can be retracted independently of a rule."
  (application-fact-manager-editable-p item))

(-> application-fact-manager--guard (application fact-manager-item) function)
(defun application-fact-manager--guard (application item)
  "Return a guard that verifies ITEM against the locked direct record."
  (let ((configuration (application-configuration application))
        (id            (fact-manager-item-identifier item))
        (expected      (fact-manager-item--version item)))
    (lambda (base)
      (unless (and expected (equal expected (fact-resource--record-snapshot
                                             (fact-find configuration id :base base))))
        (error 'fact-manager-conflict :key (fact-manager-item-key item))))))

(-> application-fact-manager-create
    (application &key (:title (option string)) (:content (option string)) (:tags list) (:scope fact-scope)) fact)
(defun application-fact-manager-create (application &key title content tags (scope ':workspace))
  "Create a prose fact attributed to the active conversation."
  (fact-remember (application-configuration application)
                 :title title :content content :tags tags :scope scope
                 :source-conversation (conversation-identifier (application-conversation application))))

(-> application-fact-manager-save
    (application fact-manager-item &key (:title (option string)) (:content (option string)) (:tags list)
                                         (:scope (option fact-scope))) fact)
(defun application-fact-manager-save
    (application item &key (title nil title-p) (content nil content-p) (tags nil tags-p) scope)
  "Update the prose fields of ITEM without replacing its proposition or provenance."
  (unless (application-fact-manager-editable-p item)
    (error 'fact-manager-conflict :key (fact-manager-item-key item)))
  (apply #'fact-remember (application-configuration application)
         :identifier          (fact-manager-item-identifier item)
         :guard               (application-fact-manager--guard application item)
         :source-conversation (conversation-identifier (application-conversation application))
         (append (when title-p (list :title title))
                 (when content-p (list :content content))
                 (when tags-p (list :tags tags))
                 (when (and scope (not (eq scope (fact-manager-item-scope item)))) (list :scope scope)))))

(-> application-fact-manager-forget (application fact-manager-item) list)
(defun application-fact-manager-forget (application item)
  "Retract ITEM at its observed version and report the dependent impact."
  (unless (application-fact-manager-deletable-p item)
    (error 'fact-manager-conflict :key (fact-manager-item-key item)))
  (application-fact-forget-entry application (fact-manager-item-key item)
                                 :guard (application-fact-manager--guard application item)))
