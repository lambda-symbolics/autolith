(in-package #:autolith)

;;;; -- Fact Manager Model Tests --

(-> fact-manager-model-tests--application (configuration) application)
(defun fact-manager-model-tests--application (configuration)
  "Return an isolated application with a durable conversation for mutations."
  (make-instance 'application :configuration configuration
                             :conversation   (conversation-create configuration)))

(-> fact-manager-model-tests--item (application string) fact-manager-item)
(defun fact-manager-model-tests--item (application identifier)
  "Find the current manager snapshot for IDENTIFIER."
  (or (find identifier (application-fact-manager-items application)
            :test #'string= :key #'fact-manager-item-identifier)
      (error "Missing test item ~A." identifier)))

(-> fact-manager-model-tests--schema (configuration) list)
(defun fact-manager-model-tests--schema (configuration)
  "Define a global test vocabulary and return its input schema."
  (let ((schema (knowledge-make-schema
                 :predicate "manager.value"
                 :arguments '((:name "subject" :type :entity) (:name "value" :type :number))
                 :key '("subject") :template "{subject} has value {value}")))
    (knowledge-define-schema configuration schema :scope ':global)
    schema))

(-> fact-manager-model-tests--assert
    (configuration list list &key (:scope fact-scope)) string)
(defun fact-manager-model-tests--assert (configuration schema values &key (scope ':workspace))
  "Assert VALUES with searchable user evidence and return the claim ID."
  (knowledge-assert configuration (knowledge-make-proposition schema values)
                    :scope scope :basis ':user-assertion
                    :evidence (knowledge-observe :source  '(:user :quote "manager evidence")
                                                 :adapter "user/1")))

(-> fact-manager-model-tests--conflict-p (function) boolean)
(defun fact-manager-model-tests--conflict-p (function)
  "Return true only for the adapter's typed, user-presentable conflict."
  (handler-case
      (progn (funcall function) nil)
    (fact-manager-conflict (condition)
      (and (typep condition 'autolith-error)
           (non-empty-string-p (autolith-error-message condition))))))

(-> test-fact-manager-model-listing () null)
(defun test-fact-manager-model-listing ()
  "Cover the complete fact inventory, visibility, status, search evidence and order."
  (with-test-configuration (base root)
    (let* ((configuration (configuration-copy base :working-directory root))
           (application   (fact-manager-model-tests--application configuration))
           (schema        (fact-manager-model-tests--schema configuration))
           (source        (merge-pathnames "evidence.txt" root))
           (other-root    (merge-pathnames "other/" root))
           (other         (configuration-copy configuration :working-directory other-root)))
      (ensure-directories-exist other-root)
      (with-open-file (stream source :direction ':output :if-exists ':supersede)
        (write-string "original evidence" stream))
      (dotimes (index 55)
        (application-fact-manager-create application :title (format nil "Note ~2,'0D" index)
                                                      :content "body text" :tags '("tag-search")))
      (let* ((global (application-fact-manager-create application :title   "Global note"
                                                                  :content "Across workspaces"
                                                                  :scope   ':global))
             (stale  (fact-remember configuration :title "Stale note" :content "old text"
                                      :sources (list (fact-source-observe-file
                                                      source :quote "original evidence" :time 1))))
             (hidden (fact-remember other :title "Other workspace" :content "Not visible")))
        (dotimes (index 25)
          (fact-manager-model-tests--assert configuration schema (list (format nil "fact~D" index) index)))
        (let ((global-fact (fact-manager-model-tests--assert configuration schema '("global" 7)
                                                             :scope ':global)))
          (fact-manager-model-tests--assert configuration schema '("fact0" 100))
          (fact-manager-model-tests--assert other schema '("hidden" 1))
          (with-open-file (stream source :direction ':output :if-exists ':supersede)
            (write-string "changed evidence" stream))
          (let* ((items       (application-fact-manager-items application))
                 (stale-item  (find (node-identifier stale) items :test #'string=
                                   :key                                 #'fact-manager-item-identifier))
                 (global-item (fact-manager-model-tests--item application (node-identifier global)))
                 (formal-item (fact-manager-model-tests--item application global-fact)))
            (test-assert (= 84 (length items)) "the full inventory includes prose and formal facts")
            (test-assert (= (length items)
                            (length (remove-duplicates items :test #'string= :key #'fact-manager-item-key)))
                         "fact selection keys are unique")
            (test-assert (not (find (node-identifier hidden) items :test #'string=
                                   :key                                  #'fact-manager-item-identifier))
                         "another workspace's prose facts are hidden")
            (test-assert (not (find "hidden has value 1" items :test #'string=
                                   :key                              #'fact-manager-item-title))
                         "another workspace's formal facts are hidden")
            (test-assert (and (eq ':global (fact-manager-item-scope global-item))
                              (eq ':global (fact-manager-item-scope formal-item)))
                         "global prose and formal facts expose their scope")
            (test-assert (and (eq ':stale (fact-manager-item-status stale-item))
                              (eq ':current (fact-manager-item-status global-item))
                              (= 2 (count ':conflicted items :key #'fact-manager-item-status)))
                         "stale, current and conflicted statuses appear in one inventory")
            (test-assert (every (lambda (item) (member (fact-manager-item-status item) '(:stale :conflicted)))
                                (subseq items 0 3))
                         "items needing attention precede current items")
            (test-assert (and (search "original evidence" (fact-manager-item-search-text stale-item))
                              (search (node-identifier stale) (fact-manager-item-search-text stale-item))
                              (some (lambda (item) (search "tag-search" (fact-manager-item-search-text item))) items)
                              (search "manager evidence" (fact-manager-item-search-text formal-item)))
                         "search text includes source quotes, tags, raw IDs and formal evidence")
            (test-assert (search "changed" (terminal--spans-text
                                             (application-fact-entry application (fact-manager-item-key stale-item))))
                         "note detail uses the evidence explanation"))))))
  nil)

(-> test-fact-manager-model-note-mutations () null)
(defun test-fact-manager-model-note-mutations ()
  "Exercise attributed note CRUD, scope changes, evidence retention and replay."
  (with-test-configuration (configuration)
    (let* ((application     (fact-manager-model-tests--application configuration))
           (conversation-id (conversation-identifier (application-conversation application)))
           (premise         (application-fact-manager-create application :title "Premise" :content "First"))
           (note            (fact-remember configuration :title "Dependent" :content "Conclusion"
                                             :sources  '((:user :quote "The original statement" :observed-at 1))
                                             :premises (list (node-identifier premise))))
           (snapshot        (fact-manager-model-tests--item application (node-identifier note))))
      (test-assert (and (eq ':workspace (fact-scope premise))
                        (string= conversation-id (fact-source-conversation premise))
                        (application-fact-manager-editable-p snapshot)
                        (application-fact-manager-deletable-p snapshot))
                   "new notes default to workspace scope and are attributed/editable/deletable")
      (fact-remember configuration :identifier (node-identifier premise)
                                    :title "Premise" :content "Changed")
      (let ((saved (application-fact-manager-save application snapshot :title "Retitled"
                                                    :content "Edited prose" :tags '("edited"))))
        (test-assert (and (equal (fact-sources note) (fact-sources saved))
                          (equal (fact-premises note) (fact-premises saved))
                          (string= conversation-id (fact-source-conversation saved))
                          (equal '("edited") (fact-tags saved)))
                     "ordinary edits preserve exact source/premise versions and attribute the change")
        (test-assert (eq ':stale (fact-manager-item-status
                                  (fact-manager-model-tests--item application (node-identifier note))))
                     "editing prose does not refresh changed evidence")
        (test-assert (string= "Edited prose" (fact-content
                                              (find (node-identifier saved) (fact-list configuration)
                                                    :test #'string= :key #'node-identifier)))
                     "edited note is durable on reread"))
      (let* ((global (application-fact-manager-create application :title "Global" :content "Shared"
                                                                  :scope ':global))
             (saved  (application-fact-manager-save
                      application (fact-manager-model-tests--item application (node-identifier global))
                      :title "Local" :content "Here" :tags '("local") :scope ':workspace)))
        (test-assert (and (eq ':workspace (fact-scope saved))
                          (string= (fact-workspace saved) (namestring (config :working-directory configuration))))
                     "scope edits use the existing placement semantics"))
      (let* ((premise-item (fact-manager-model-tests--item application (node-identifier premise)))
             (result       (application-fact-manager-forget application premise-item)))
        (test-assert (find "Retitled" (getf result :dependents) :test #'equal :key (lambda (item) (getf item :title)))
                     "forget returns the identities and titles of dependent notes")
        (test-assert (not (find (node-identifier premise) (fact-list configuration)
                               :test #'string= :key #'node-identifier))
                     "forget persists a tombstone"))))
  nil)

(-> test-fact-manager-model-conflicts () null)
(defun test-fact-manager-model-conflicts ()
  "Reject stale edits and deletions, including same-second changes and disappearance."
  (with-test-configuration (configuration)
    (let* ((application (fact-manager-model-tests--application configuration))
           (note        (application-fact-manager-create application :title "Original" :content "Original"))
           (snapshot    (fact-manager-model-tests--item application (node-identifier note))))
      (fact-remember configuration :identifier (node-identifier note) :title "Concurrent"
                                    :content "Concurrent edit")
      (test-assert (fact-manager-model-tests--conflict-p
                    (lambda () (application-fact-manager-save application snapshot :title "Overwrite" :content "Lost")))
                   "stale saves signal a typed conflict")
      (test-assert (fact-manager-model-tests--conflict-p
                    (lambda () (application-fact-manager-forget application snapshot)))
                   "stale deletions signal a typed conflict")
      (test-assert (string= "Concurrent edit"
                            (fact-content (fact-manager-item-data
                                             (fact-manager-model-tests--item application (node-identifier note)))))
                   "conflicted mutations do not overwrite the newer value")
      (let ((current (fact-manager-model-tests--item application (node-identifier note))))
        (fact-forget configuration (node-identifier note))
        (test-assert (fact-manager-model-tests--conflict-p
                      (lambda () (application-fact-manager-forget application current)))
                     "a disappeared note signals a conflict")
        (test-assert (fact-manager-model-tests--conflict-p
                      (lambda () (application-fact-manager-save application current :title "Recreate" :content "No")))
                     "saving a disappeared note does not recreate it"))))
  nil)

(-> test-fact-manager-model-fact-mutations () null)
(defun test-fact-manager-model-fact-mutations ()
  "Cover fact derivation, guarded retraction, dependent impact and persistence."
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
      (let* ((direct  (fact-manager-model-tests--item application claim))
             (derived (find "direct copies 1" (application-fact-manager-items application)
                            :test #'string= :key #'fact-manager-item-title)))
        (test-assert (and derived (not (application-fact-manager-editable-p derived))
                          (not (application-fact-manager-deletable-p derived))
                          (application-fact-manager-editable-p direct)
                          (application-fact-manager-deletable-p direct))
                     "stored facts are prose-editable and retractable, while derived-only facts are read-only")
        (test-assert (fact-manager-model-tests--conflict-p
                      (lambda () (application-fact-manager-forget application derived)))
                     "derived retraction is refused at the mutation boundary")
        (test-assert (search "manager-copy" (terminal--spans-text
                                              (application-fact-entry application (fact-manager-item-key derived))))
                     "derived detail includes its rule explanation")
        (knowledge-assert configuration (knowledge-make-proposition schema '("direct" 1))
                          :basis ':assumption)
        (test-assert (fact-manager-model-tests--conflict-p
                      (lambda () (application-fact-manager-forget application direct)))
                     "new concurrent support invalidates a captured fact deletion")
        (let* ((current (fact-manager-model-tests--item application claim))
               (result  (application-fact-manager-forget application current))
               (base    (progn (clrhash *knowledge-base-cache*) (knowledge-base-read configuration))))
          (test-assert (find "direct copies 1" (getf result :changes)
                             :test #'equal :key (lambda (change) (or (getf change :from) (getf change :text))))
                       "fact retraction returns the withdrawn derived claims")
          (test-assert (and (every (lambda (identifier)
                                    (getf (knowledge-base-support base identifier) :retracted-at))
                                  (getf (knowledge-base-claim base claim) :supports))
                            (search (conversation-identifier (application-conversation application))
                                    (uiop:read-file-string (configuration-fact-path configuration))))
                       "retraction and active-conversation attribution survive log replay")
          (test-assert (fact-manager-model-tests--conflict-p
                        (lambda () (application-fact-manager-forget application current)))
                       "retracting an already-disappeared fact signals a conflict")))))
  nil)
