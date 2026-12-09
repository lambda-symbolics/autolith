(in-package #:autolith)

;;;; -- Procedures --

(-> test-procedure-definition () null)
(defun test-procedure-definition ()
  "Test that a defined procedure calls tools as functions. Test that a retired one does not run."
  (with-test-configuration (base root)
    (let* ((configuration (configuration-copy base :working-directory root))
           (registry      (make-default-tool-registry :configuration configuration))
           (context       (make-instance 'tool-context
                                         :configuration configuration :worker nil :registry registry
                                         :conversation (conversation-create configuration))))
      (test-write-text (merge-pathnames "notes.txt" root) "quarterly notes")
      (flet ((call (name &rest arguments)
               (test-resource-call registry context
                                   :namespace "procedure" :name name :arguments arguments)))
        (test-assert (not (tool-result-success-p
                           (call "define" "id" "read-note" "source" "(lambda (name) \"Read NAME.\" name)")))
                     "a procedure with positional parameters is rejected")
        (test-assert (tool-result-success-p
                      (call "define" "id" "read-note"
                            "source" "(lambda (&key name)
  \"Read the workspace file NAME.\"
  (resource.read :uri (format nil \"workspace:~A\" name)))"))
                     "a procedure is defined")
        (test-assert (search "quarterly notes"
                             (tool-result-content
                              (call "run" "id" "read-note" "arguments" (json-object "name" "notes.txt"))))
                     "the procedure calls a tool as a function")
        (procedure-retire configuration "read-note")
        (test-assert (not (tool-result-success-p
                           (call "run" "id" "read-note" "arguments" (json-object "name" "notes.txt"))))
                     "a retired procedure does not run"))))
  nil)

(-> test-procedure-syntax () null)
(defun test-procedure-syntax ()
  "Test that malformed procedure forms signal knowledge errors."
  (dolist (source '("(lambda (&key . name) \"Read.\" name)"
                    "(lambda (&key (42 nil)) \"Read.\" nil)"
                    "(lambda (&key &optional name) \"Read.\" name)"
                    "(lambda (&key name name) \"Read.\" name)"
                    "(lambda (&key (&key nil)) \"Read.\" nil)"
                    "(lambda (&key (name nil 42)) \"Read.\" name)"
                    "(lambda (nil) \"Read.\" nil)"
                    "(lambda (&key nil) \"Read.\" nil)"
                    "(lambda (&key :name) \"Read.\" nil)"
                    "(lambda (&key (name nil name)) \"Read.\" name)"
                    "(lambda nil \"Read.\" . name)"
                    "(lambda nil \"Read.\")"
                    "(lambda #1=(&key . #1#) \"Read.\" nil)"
                    "#1=(lambda nil \"Read.\" . #1#)"
                    "#.(error \"Read-time evaluation.\")"
                    "(lambda nil \"Read.\" nil) (error \"Extra form.\")"))
    (test-assert (handler-case (progn (procedure-form source) nil)
                   (knowledge-error () t))
                 (format nil "malformed procedure source is rejected: ~A" source)))
  (dolist (source '("(lambda nil \"Read.\" nil)"
                    "(lambda (&key name) \"Read.\" name)"
                    "(lambda (&key ((:path name) \"notes.txt\" supplied-p)) \"Read.\" (list name supplied-p))"
                    "(lambda (&key name &allow-other-keys &aux (value name)) \"Read.\" value)"))
    (test-assert (consp (procedure-form source))
                 (format nil "valid keyword procedure source is accepted: ~A" source)))
  nil)

(-> test-procedure-persistence () null)
(defun test-procedure-persistence ()
  "Test that procedure catalogs reflect persisted definitions and retirement."
  (with-test-configuration (base root)
    (let* ((configuration (configuration-copy base :working-directory root))
           (registry      (make-default-tool-registry :configuration configuration))
           (conversation  (conversation-create configuration))
           (context       (make-instance 'tool-context :configuration configuration
                                                      :worker nil :registry registry
                                                      :conversation   conversation))
           (request       (make-instance 'request-context :configuration  configuration
                                                         :conversation    conversation
                                                         :tool-namespaces #()))
           (workspace     (knowledge--workspace configuration))
           (source        "(lambda (&key (amount 1)) \"Return AMOUNT.\" amount)"))
      (procedure-define configuration "amount" source)
      (let* ((snapshot (knowledge-base-read configuration))
             (entry    (knowledge-base-procedure snapshot workspace "amount"))
             (catalog  (context-contribution-instruction (procedure-catalog-context request))))
        (test-assert (and (search "amount" catalog)
                          (search (procedure-documentation entry) catalog))
                     "the catalog contains the procedure name and documentation")
        (setf source "(lambda (&key (amount 7)) \"Return the updated AMOUNT.\" amount)")
        (procedure-define configuration "amount" source)
        (test-assert (equal source
                            (getf (knowledge-base-procedure
                                   (knowledge-tests--reread configuration) workspace "amount")
                                  :source))
                     "redefinition is reconstructed from the knowledge log")
        (test-assert (and (search "7" (procedure-run context "amount" nil))
                          (search "19" (procedure-run context "amount" '(:amount 19))))
                     "the reloaded procedure accepts defaults and supplied arguments")
        (test-assert (and (procedure-retire configuration "amount")
                          (not (procedure-retire configuration "amount"))
                          (getf (knowledge-base-procedure
                                 (knowledge-tests--reread configuration) workspace "amount")
                                :retired-p)
                          (null (procedure-catalog-context request))
                          (not (getf entry :retired-p)))
                     "retirement is persistent and idempotent without changing prior snapshots")
        (let ((archive     (merge-pathnames "procedures.sexp" root))
              (destination (merge-pathnames "moved/" root)))
          (ensure-directories-exist destination)
          (data-export archive :workspace root :configuration configuration)
          (with-test-configuration (target)
            (let ((target (configuration-copy target :working-directory destination)))
              (data-import archive :workspace destination :configuration target)
              (let ((entry (knowledge-base-procedure
                            (knowledge-tests--reread target) (knowledge--workspace target) "amount")))
                (test-assert (and entry (equal source (getf entry :source))
                                  (getf entry :retired-p))
                             "workspace archives retain procedure definitions and retirement after remapping")))))
        (procedure-define configuration "amount" source)
        (let ((kinds nil))
          (sexp-store:log-map
           (lambda (record)
             (case (first record)
               (:transaction
                (setf kinds (append (mapcar #'first (getf (rest record) :records)) kinds)))
              (:knowledge
               nil)
              (otherwise
               (push (first record) kinds))))
           (configuration-fact-path configuration))
          (test-assert
           (and kinds (notany (lambda (kind)
                                (member kind '(:procedure-defined :procedure-admitted
                                               :procedure-retired :procedure-run)))
                              kinds))
           "Lisp procedure records have distinct kinds for rollback to step-procedure readers"))
        (knowledge-transact
         configuration
         (lambda (base)
           (declare (ignore base))
           (values
            (loop for record in
                  '((:procedure-defined
                     :procedure (:procedure :id "amount" :parameters nil
                                 :steps ((:tool "resource.read" :arguments (:object)))))
                    (:procedure-admitted :id "amount" :procedure-version 1)
                    (:procedure-run :id "amount" :procedure-version 1
                     :status :ok :caller :user :steps 1)
                    (:procedure-retired :id "amount"))
                  collect (append record (list :scope ':workspace :workspace workspace :time 1)))
            nil
            t)))
        (test-assert (and (not (getf (knowledge-base-procedure
                                      (knowledge-tests--reread configuration) workspace "amount")
                                    :retired-p))
                          (procedure-catalog-context request))
                     "legacy step-procedure history does not replace or retire a Lisp procedure"))))
  nil)

(-> test-procedure-context-ranking () null)
(defun test-procedure-context-ranking ()
  "Test that anchored procedure truncation follows name order, independent of request text."
  (with-test-configuration (base root)
    (let ((configuration                   (configuration-copy base :working-directory root))
          (*procedure-catalog-entry-limit* 1))
      (procedure-define configuration "z-deploy" "(lambda nil \"Deploy the release.\" nil)")
      (procedure-define configuration "a-recover" "(lambda nil \"Recover the backup.\" nil)")
      (dolist (case '(("Deploy the release" nil nil)
                      ("yes" "Deploy the release" nil)
                      ("yes" nil ((:text "Deploy the release" :status :doing)))))
        (destructuring-bind (input goal steps) case
          (when steps (plan-update configuration steps))
          (let ((conversation (conversation-create configuration)))
            (conversation-append-user-message conversation input)
            (let* ((request (make-instance 'request-context :configuration configuration
                                                           :conversation   conversation
                                                           :goal-context  goal :tool-namespaces #()))
                   (text    (context-contribution-instruction (procedure-catalog-context request))))
              (test-assert (and (search (format nil "~%- a-recover workspace:") text)
                                (not (search "z-deploy" text)))
                           "the alphabetically first procedure is shown regardless of input, goal or plan")))))))
  nil)

(-> test-symbolic-knowledge-catalog-context () null)
(defun test-symbolic-knowledge-catalog-context ()
  "Test that ordinary requests include all visible symbolic definitions."
  (with-test-configuration (base root)
    (let* ((other-root    (ensure-directories-exist (merge-pathnames "other/" root)))
           (configuration (configuration-copy base :working-directory root))
           (other         (configuration-copy base :working-directory other-root))
           (conversation  (conversation-create configuration)))
      (conversation-append-user-message conversation "Is the report sendable?")
      (flet ((catalogs (&key compaction-p)
               "Return the symbolic catalogs selected for this request."
               (remove-if-not
                (lambda (contribution)
                  (member (context-contribution-identifier contribution)
                          '("rule-catalog" "predicate-catalog" "diagnosis-catalog" "contract-catalog") :test #'string=))
                (context-delivery-contributions
                 (context-resolve-request configuration conversation #() :compaction-p compaction-p)))))
        (test-assert (null (catalogs)) "an empty workspace contributes no symbolic catalogs")
        (dolist (predicate '("report.draft" "report.pending" "report.sendable"))
          (knowledge-define-schema configuration
                                   (knowledge-make-schema :predicate predicate
                                                          :arguments '((:name "report" :type :entity)))
                                   :scope ':global))
        (loop for (owner id predicate) in (list (list configuration "a-pending" "report.pending")
                                                (list configuration "z-sendable" "report.sendable")
                                                (list other "a-foreign-sendable" "report.sendable"))
              do (test-define-rule owner :id id :premises '(("report.draft" "?report"))
                                         :conclusion (list predicate "?report"))
                 (knowledge-define-diagnosis
                  owner :id id :parameters '("?report")
                  :hypotheses (vector (json-object "id" "not-ready" "predicts" (vector (vector predicate "?report"))))))
        (knowledge-define-contract configuration :id "a-pending" :tool "procedure.run"
                                   :when     (json-object "id" "send")
                                   :requires '(("report.pending" "monthly")))
        (knowledge-define-contract configuration :id "a-pending" :tool "procedure.run"
                                   :requires '(("report.draft" "monthly")) :admit nil)
        (knowledge-define-contract configuration :id "z-sendable" :tool "procedure.run"
                                   :requires '(("report.sendable" "monthly")))
        (knowledge-define-contract other :id "a-foreign-sendable" :tool "procedure.run"
                                   :requires '(("report.sendable" "monthly")))
        (knowledge-define-contract configuration :id "a-observe" :tool "shell.run")
        (let ((selected (catalogs)))
          (dolist (case '(("rule-catalog" "fact:rules" ("a-pending workspace v1" "z-sendable workspace v1"))
                          ("predicate-catalog" "fact:predicates"
                           ("report.draft global v1" "report.pending global v1" "report.sendable global v1"))
                          ("diagnosis-catalog" "fact:diagnoses" ("a-pending workspace" "z-sendable workspace"))
                          ("contract-catalog" "fact:contracts"
                           ("a-observe workspace v1 admitted" "a-pending workspace v1 admitted"
                            "z-sendable workspace v1 admitted")
                           "report.pending")))
            (destructuring-bind (identifier resource expected &optional requirement) case
              (let* ((catalog (find identifier selected :test #'string= :key #'context-contribution-identifier))
                     (text    (and catalog (context-contribution-instruction catalog))))
                (test-assert (and text (search resource text)
                                  (every (lambda (label) (search (format nil "~%- ~A" label) text)) expected)
                                  (or (null requirement) (search requirement text))
                                  (not (search "a-foreign-sendable" text)))
                             (format nil "the visible effective definitions are listed in ~A" identifier))))))
        (knowledge-retire-rule configuration "a-pending")
        (knowledge-retire-rule configuration "z-sendable")
        (test-assert (not (find "rule-catalog" (catalogs) :test #'string= :key #'context-contribution-identifier))
                     "retired and foreign rules do not produce a catalog")
        (test-assert (null (catalogs :compaction-p t)) "compaction omits the symbolic catalogs")
        (setf (config :knowledge-mode configuration) ':passive)
        (test-assert (null (catalogs)) "passive knowledge mode omits the symbolic catalogs"))))
  nil)
