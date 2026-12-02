(in-package #:autolith)

;;;; -- Temporary Fact Upgrade Tests --

;;; Remove with src/state/fact-upgrade.lisp in 0.74.0.

(-> test-fact-upgrade () null)
(defun test-fact-upgrade ()
  "Resume interrupted publication without changing identities, provenance or active links."
  (with-test-configuration (configuration root)
    (setf configuration (configuration-copy configuration :working-directory root))
    (let* ((*fact-owner*   "upgrade-owner")
           (schema         (knowledge-tests--event-schema))
           (proposition    (knowledge-make-proposition schema '("review" "2026-10-22T13:00:00Z")))
           (ledger         (configuration-fact-path configuration))
           (knowledge-path (merge-pathnames "knowledge.sexp" (config :data-root configuration)))
           (prose-path     (merge-pathnames "memories.sexp" (config :data-root configuration)))
           (agenda-path    (configuration-agenda-path configuration))
           (workspace      (namestring root))
           (publish        (symbol-function 'sexp-store:files-publish))
           (interrupted-p  nil))
      (knowledge-define-schema configuration schema)
      (let ((formal (knowledge-assert configuration proposition
                                      :evidence (knowledge-tests--statement "the review is at one")
                                      :basis    ':user-assertion)))
        (sexp-store:log-write knowledge-path
                              (cons '(:knowledge :version 1)
                                    (remove ':fact-updated (fact-upgrade--read ledger ':facts) :key #'first)))
        (delete-file ledger)
        (test-write-text (merge-pathnames "source.txt" root) "The source was edited.")
        (flet ((record (id content &key sources premises (scope ':workspace))
                 (list :memory :version 1 :id id :title id :content content :tags nil
                       :created-at 5 :updated-at 10 :scope scope
                       :workspace (and (eq scope ':workspace) workspace)
                       :owner     (and (eq scope ':personal) *fact-owner*)
                       :source-conversation "origin" :sources sources :premises premises)))
          (sexp-store:log-write
           prose-path
           (list '(:memories :version 1)
                 (record "OldCase" "The recorded fact."
                         :sources (list (list :file :path "source.txt" :relative t
                                              :quote "The old source." :digest (make-string 64 :initial-element #\0)
                                              :observed-at 7)))
                 (record "Dependent" "A dependent fact."
                         :premises (list (list :id "OldCase" :text "OldCase"
                                               :digest (fact-content-digest "OldCase" "The recorded fact."))))
                 (record "FormalDependent" "A formal premise."
                         :premises (list (list :id formal :kind ':claim :text "review"
                                               :digest (fact-source-text-digest formal))))
                 (record "PrivateCase" "A personal fact." :scope ':personal))))
        (snapshot-write agenda-path
                        (list :agendas :version *agenda-version*
                              :records (list (list :agenda :directory workspace
                                                   :items  (list (list :item :id "upgrade-link" :text "Check the fact."
                                                                       :status ':todo :created-at 5 :updated-at 10
                                                                       :memory-ids '("OldCase")))))))
        (let ((originals (mapcar (lambda (path) (cons path (read-file-into-byte-vector path)))
                                 (list knowledge-path prose-path agenda-path))))
          (test-call-with-function-replacements
           (list (list 'sexp-store:files-publish
                       (lambda (writes)
                         (prog1 (funcall publish writes)
                           (when (find ledger writes :key (lambda (write) (getf write :pathname)) :test #'equal)
                             (setf interrupted-p t)
                             (knowledge--fail ':upgrade-interrupted ledger "Injected interruption after publication."))))))
           (lambda ()
             (test-assert (eq (knowledge-tests--error-code (lambda () (fact-store-upgrade configuration)))
                              ':upgrade-interrupted)
                          "the interruption follows coordinated publication")))
          (test-assert (and interrupted-p (probe-file knowledge-path) (probe-file prose-path))
                       "an interrupted upgrade retains both retired journals")
          (let* ((fact (fact-find configuration "OldCase"))
                 (view (knowledge-tests--view configuration)))
            (test-assert (and fact (fact-find configuration formal)
                              (= (getf (rest (first (fact-sources fact))) :observed-at) 7)
                              (string= (getf (rest (first (fact-sources fact))) :digest)
                                       (make-string 64 :initial-element #\0))
                              (eq (fact-applicability (view-node view "OldCase")) ':stale)
                              (eq (fact-applicability (view-node view "Dependent")) ':stale)
                              (node-supported-p (view-node view "FormalDependent")))
                         "replay retains exact IDs, stale observations and both premise digest meanings")
            (test-assert (and (fact-find configuration "PrivateCase")
                              (let ((*fact-owner* "another-owner"))
                                (null (fact-find configuration "PrivateCase")))
                              (equal (agenda-item-fact-identifiers
                                      (first (workspace-agenda-items (agenda-current configuration (agenda-load configuration)))))
                                     '("OldCase")))
                         "personal ownership and attached fact identities survive the upgrade"))
          (dolist (original originals)
            (test-assert (equalp (rest original)
                                 (read-file-into-byte-vector
                                  (fact-upgrade--backup-path (first original) (fact-upgrade--digest (rest original)))))
                         "each original journal and rewritten snapshot has a byte-exact backup"))
          (let ((bytes (read-file-into-byte-vector ledger)))
            (fact-store-upgrade configuration)
            (test-assert (and (not (probe-file knowledge-path)) (not (probe-file prose-path))
                              (equalp bytes (read-file-into-byte-vector ledger)))
                         "completed upgrade retirement and repeated startup are idempotent"))))))
  nil)
