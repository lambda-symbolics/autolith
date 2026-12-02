(in-package #:autolith)

(defparameter *knowledge-basis-order*
  '(:observation :user-assertion :model-proposal :assumption)
  "The canonical order of bases within a basis set.")

(defclass knowledge-view (relation-view)
  ((base
    :initarg       :base
    :reader        knowledge-view-base
    :type          knowledge-base
    :documentation "The folded log the view was evaluated from.")
   (check
    :initarg       :check
    :initform      (evidence-check-create)
    :reader        knowledge-view-check
    :type          evidence-check
    :documentation "The shared provenance checks used for every stored fact.")
   (workspace
    :initarg       :workspace
    :reader        knowledge-view-workspace
    :type          (option string)
    :documentation "The workspace whose visible knowledge the view holds.")
   (now
    :initarg       :now
    :reader        knowledge-view-now
    :type          timestamp
    :documentation "The time validity and expiry were evaluated at.")
   (boundary
    :initform      nil
    :accessor      knowledge-view-boundary
    :type          (option timestamp)
    :documentation "The earliest later time a support or evidence starts or stops being valid."))
  (:documentation "Knowledge visible from one workspace, evaluated at one time."))

;;;; -- Node Status --

(defmethod datalisp:node-asserted-p ((node fact))
  "Return true when NODE has a current stored support."
  (and (find ':current (fact-supports node) :key (lambda (support) (getf support :state))) t))

(-> knowledge--make-view (knowledge-base &key (:workspace (option string)) (:now timestamp) (:check evidence-check)) knowledge-view)
(defun knowledge--make-view (base &key workspace now (check (evidence-check-create)))
  "Return a view of BASE for WORKSPACE and NOW."
  (make-instance 'knowledge-view :base base :check check :workspace workspace :now now
                 :basis-order     *knowledge-basis-order*
                 :schema-function (lambda (predicate) (knowledge-base-schema base predicate :workspace workspace))))

(-> fact-applicability (fact) keyword)
(defun fact-applicability (node)
  "Return whether NODE applies now, or the strongest reason it does not.

A supported claim is :CURRENT. Otherwise the reason is taken from its supports:
:STALE when evidence changed or disappeared, then :UNVERIFIED, :EXPIRED,
:PENDING, :RETRACTED, and :UNKNOWN when it has no supports at all."
  (if (node-supported-p node)
      ':current
      (let ((states (mapcar (lambda (support) (getf support :state))
                            (fact-supports node))))
        (cond
          ((intersection states '(:changed :missing))
           ':stale)
          ((member ':unverified states)
           ':unverified)
          ((member ':expired states)
           ':expired)
          ((member ':pending states)
           ':pending)
          ((member ':retracted states)
           ':retracted)
          (t
           ':unknown)))))

(defparameter *knowledge-established-bases* '(:observation :user-assertion)
  "The bases a fact may rest on to satisfy a gate or an action's requirement by default.")

(-> fact-admissible-p (knowledge-view fact &key (:accepted list)) boolean)
(defun fact-admissible-p
    (view node &key (accepted *knowledge-established-bases*))
  "Return true when NODE may justify an action, a gate, or a diagnosis.

The view must be complete and error-free, and some complete support path must
rest only on ACCEPTED bases with no conflicted premise. Independent paths are
alternatives; a disputed derivation does not disqualify a clean observation."
  (when (or (view-incomplete view) (view-errors view))
    (return-from fact-admissible-p nil))
  (let ((states (make-hash-table :test #'eq)))
    (labels ((accepted-support-p (support)
               (and (eq (getf support :state) ':current)
                    (member (getf support :basis) accepted)))

             (accepted-justification-p (justification)
               (every (lambda (identifier)
                        (let ((premise (view-node view identifier)))
                          (and premise (admissible-p premise))))
                      (getf justification :premises)))

             (admissible-p (candidate)
               (multiple-value-bind (state known-p) (gethash candidate states)
                 (if known-p
                     (eq state ':accepted)
                     (progn
                       (setf (gethash candidate states) ':visiting)
                       (let ((admitted-p
                               (and (node-supported-p candidate)
                                    (not (node-conflicts candidate))
                                    (or (some #'accepted-support-p
                                              (fact-supports candidate))
                                        (some #'accepted-justification-p
                                              (node-justifications candidate))))))
                         (setf (gethash candidate states)
                               (if admitted-p ':accepted ':rejected))
                         (and admitted-p t)))))))
      (admissible-p node))))

(-> fact-observed-p (fact &key (:accepted list)) boolean)
(defun fact-observed-p (node &key (accepted '(:observation :user-assertion)))
  "Return true when some path supporting NODE rests only on ACCEPTED bases.

For decisions, use FACT-ADMISSIBLE-P to validate the view and every premise
of a support path."
  (and (some (lambda (set) (subsetp set accepted)) (node-bases node)) t))


;;;; -- Building the View --

(-> knowledge--view-node
    (knowledge-view string
     &key (:proposition list) (:scope fact-scope) (:workspace (option string)) (:owner (option string)))
    fact)
(defun knowledge--view-node (view identifier &key proposition scope workspace owner)
  "Return VIEW's fact IDENTIFIER, creating its canonical projection when absent."
  (let ((existing (view-node view identifier)))
    (when (and existing
               (not (and (equal (node-proposition existing) proposition)
                         (eq (fact-scope existing) scope)
                         (equal (fact-workspace existing) workspace)
                         (equal (fact-owner existing) owner))))
      (knowledge--fail ':identifier-collision identifier "Fact identifier ~A names a different fact." identifier))
    (or existing
        (setf (gethash identifier (view-nodes view))
              (fact--snapshot (knowledge-view-base view)
                              (list :id identifier :proposition proposition
                                    :scope scope :workspace workspace :owner owner))))))

(defmethod conclusion-node ((view knowledge-view) proposition &key rule owner version premises)
  "Return the scoped conclusion fact and stable justification identifier for VIEW."
  (declare (ignore rule))
  (let* ((base        (knowledge-view-base view))
         (workspace-p (or (eq (first owner) ':workspace)
                          (some (lambda (premise) (eq (fact-scope premise) ':workspace)) premises)))
         (personal-p  (some (lambda (premise) (eq (fact-scope premise) ':personal)) premises))
         (scope       (cond (personal-p
                             ':personal)
                            (workspace-p
                             ':workspace)
                            (t
                             ':global)))
         (fact-owner  (and personal-p *fact-owner*))
         (workspace   (and workspace-p (not personal-p) (knowledge-view-workspace view)))
         (stored      (fact--matching-claim base proposition :scope scope :workspace workspace :owner fact-owner))
         (identifier  (or (getf stored :id)
                          (knowledge--checked-claim-identifier base proposition :scope scope
                                                               :workspace workspace :owner fact-owner))))
    (values (knowledge--view-node view identifier :proposition proposition :scope scope :workspace workspace :owner fact-owner)
            (knowledge-digest-identifier #\j (list owner version (mapcar #'node-identifier premises))))))

(-> knowledge--note-boundaries (knowledge-view list (option list)) null)
(defun knowledge--note-boundaries (view support evidence)
  "Lower VIEW's boundary to SUPPORT's or EVIDENCE's next validity change.

A support becomes valid at its valid-from time and stops being valid the
second after its valid-until time, so those are the instants that change it."
  (let ((now (knowledge-view-now view)))
    (dolist (time (list (getf support :valid-from)
                        (let ((until (getf support :valid-until))) (and until (1+ until)))
                        (let ((until (and evidence (getf evidence :valid-until))))
                          (and until (1+ until)))))
      (when (and time (> time now)
                 (or (null (knowledge-view-boundary view))
                     (< time (knowledge-view-boundary view))))
        (setf (knowledge-view-boundary view) time))))
  nil)

(-> knowledge--evaluate-stored (knowledge-view evidence-check) null)
(defun knowledge--evaluate-stored (view check)
  "Evaluate every visible stored fact and index formal propositions for rules."
  (let ((base      (knowledge-view-base view))
        (workspace (knowledge-view-workspace view)))
    (loop for entry being the hash-values of (knowledge-base-claims base)
          when (and (null (getf entry :forgotten-at))
                    (knowledge-visible-p (getf entry :scope) (getf entry :workspace) workspace
                                         :owner (getf entry :owner)))
            do (let ((node (or (view-node view (getf entry :id))
                              (setf (gethash (getf entry :id) (view-nodes view))
                                    (fact--snapshot base entry)))))
                 (setf (fact-supports node) nil)
                 (dolist (identifier (getf entry :supports))
                   (let ((support (knowledge-base-support base identifier)))
                     (knowledge--note-boundaries view support nil)
                     (dolist (evidence-id (knowledge-support-evidence-identifiers support))
                       (knowledge--note-boundaries view support
                                                   (knowledge-base-evidence-record base evidence-id)))
                     (multiple-value-bind (state reason)
                         (evidence-check-support check base support)
                       (let ((evaluated (copy-tree support)))
                         (setf (getf evaluated :id) identifier
                               (getf evaluated :state) state
                               (getf evaluated :reason) reason)
                         (push evaluated (fact-supports node)))
                       (when (eq state ':current)
                         (node-add-basis-set node (list (getf support :basis)))))))
                 (when (and (node-proposition node) (node-supported-p node))
                   (seed-node view node)))))
  nil)

(-> knowledge--evaluate-rules (knowledge-view list) knowledge-view)
(defun knowledge--evaluate-rules (view goals)
  "Evaluate the active rules relevant to GOALS in VIEW."
  (evaluate-rules view
                  (loop for (entry version rule) in
                        (knowledge-base-active-rules (knowledge-view-base view) :workspace (knowledge-view-workspace view))
                        collect (list (knowledge--rule-owner-key entry) version rule))
                  :goals goals))

(-> knowledge-evaluate
    (knowledge-base &key (:workspace (option string)) (:check evidence-check) (:goals list))
    knowledge-view)
(defun knowledge-evaluate (base &key workspace check goals)
  "Return the view of BASE from WORKSPACE, with evidence decided by CHECK.

GOALS, a list of predicates, limits rule evaluation to rules that can
contribute to them; by default every active rule runs. A view whose work
limits were reached lists the unfinished rules as incomplete; their absent
conclusions are unknown, never false."
  (let* ((check          (or check (evidence-check-create)))
         (view           (knowledge--make-view base :check check :workspace workspace :now (evidence-check-now check)))
         (dependencies-p (loop for evidence being the hash-values of (knowledge-base-evidence base)
                               thereis (eq (first (getf evidence :source)) ':fact))))
    (setf (evidence-check-base check) base
          (evidence-check-view check) view)
    (loop for entry being the hash-values of (knowledge-base-claims base)
          when (and (null (getf entry :forgotten-at))
                    (knowledge-visible-p (getf entry :scope) (getf entry :workspace) workspace
                                         :owner (getf entry :owner)))
            do (setf (gethash (getf entry :id) (evidence-check-facts check))
                     (fact--snapshot base entry)))
    (loop with progress = nil
          for previous = nil then progress
          repeat (if dependencies-p (1+ (hash-table-count (knowledge-base-claims base))) 1)
          do (when dependencies-p
               (maphash (lambda (id outcome)
                          (declare (ignore outcome))
                          (when (eq (first (getf (knowledge-base-evidence-record base id) :source)) ':fact)
                            (remhash id (evidence-check-results check))))
                        (evidence-check-results check)))
             (knowledge--evaluate-stored view check)
             (knowledge--evaluate-rules view (unless dependencies-p goals))
             (setf progress (list (view-matches view)
                                  (loop for node being the hash-values of (view-nodes view)
                                        count (node-supported-p node))))
          until (or (equal previous progress) (view-incomplete view)))
    view))


;;;; -- Current Views --

(defparameter *knowledge-view-cache-limit* 8
  "Maximum cached views. Each isolated task worktree is its own workspace, so
without a limit every child would leave a whole view and its base behind.")

(defvar *knowledge-view-cache*
  (structlisp:make-fifo-cache :test 'equal :maximum-count *knowledge-view-cache-limit*)
  "The latest view per (knowledge log, workspace), in evaluation order.")

(defvar *knowledge-view-cache-lock* (make-lock "knowledge view cache")
  "Owner lock for view lookup, validation, evaluation and bounded admission.")

(-> knowledge--view-cache-current () structlisp:fifo-cache)
(defun knowledge--view-cache-current ()
  "Return the cache with the current policy, while its owner lock is held."
  (unless (typep *knowledge-view-cache* 'structlisp:fifo-cache)
    (setf *knowledge-view-cache*
          (structlisp:make-fifo-cache :test 'equal :maximum-count *knowledge-view-cache-limit*)))
  (unless (= (structlisp:fifo-cache-maximum-count *knowledge-view-cache*)
             *knowledge-view-cache-limit*)
    (let ((replacement (structlisp:make-fifo-cache
                        :test 'equal :maximum-count *knowledge-view-cache-limit*)))
      (structlisp:fifo-cache-map
       (lambda (key entry) (structlisp:fifo-cache-put replacement key entry))
       *knowledge-view-cache*)
      (setf *knowledge-view-cache* replacement)))
  *knowledge-view-cache*)

(-> knowledge--file-fingerprint (pathname source-observation-context) t)
(defun knowledge--file-fingerprint (pathname sources)
  "Return PATHNAME's observed digest or failure from the shared pass SOURCES."
  (let ((entry (source-observation-context-file sources pathname)))
    (or (source-observation-digest entry) (source-observation-failure entry))))

(-> knowledge--file-unchanged-p (list source-observation-context) boolean)
(defun knowledge--file-unchanged-p (file sources)
  "Return true when cached FILE's fingerprint matches this pass's observation.

Use the same observation for cache validation and any later evidence or prose
assessment, including files modified within a filesystem timestamp tick."
  (destructuring-bind (pathname status fingerprint) file
    (declare (ignore status))
    (and (equal (knowledge--file-fingerprint pathname sources) fingerprint) t)))

(-> knowledge--view-cache-valid-p
    (list knowledge-base &key (:now timestamp) (:sources source-observation-context)) boolean)
(defun knowledge--view-cache-valid-p (entry base &key now sources)
  "Return true when cached ENTRY describes BASE and the observed files at NOW."
  (let ((view (getf entry :view)))
    (and view
         (eq (knowledge-base-graph-token (knowledge-view-base view))
             (knowledge-base-graph-token base))
         (>= now (knowledge-view-now view))
         (let ((boundary (knowledge-view-boundary view)))
           (or (null boundary) (< now boundary)))
         (every (lambda (file) (knowledge--file-unchanged-p file sources))
                (getf entry :files))
         t)))

(-> knowledge-view-current
    (configuration &key (:workspace (option string)) (:sources source-observation-context))
    knowledge-view)
(defun knowledge-view-current (configuration &key workspace
                                                 (sources (source-observation-context-create)))
  "Return the current knowledge view of CONFIGURATION from WORKSPACE.

Reuse a view while its fact graph, observed files and validity boundaries agree.
Views are shared and must not be modified."
  (with-lock-held (*knowledge-view-cache-lock*)
    (let* ((workspace (or workspace (knowledge--workspace configuration)))
           (base      (knowledge-base-read configuration))
           (now       (knowledge-now))
           (key       (list (namestring (configuration-fact-path configuration)) workspace *fact-owner*))
           (cache     (knowledge--view-cache-current))
           (cached    (structlisp:fifo-cache-get cache key)))
      (if (and cached (knowledge--view-cache-valid-p cached base
                                                   :now     now
                                                   :sources sources))
          (getf cached :view)
          (let* ((check (evidence-check-create
                                :now     now
                                 :facts  (fact-list configuration :visibility ':all :base base)
                                :sources sources))
                 (view  (knowledge-evaluate base :workspace workspace :check check)))
            (unless (source-observation-context-exhausted-p sources)
              (structlisp:fifo-cache-move-to-back cache key)
              (structlisp:fifo-cache-put
               cache key (list :view  view
                               :files (loop for pathname being the hash-keys
                                            of (source-observation-context-files sources)
                                            using (hash-value entry)
                                            collect (list (pathname pathname)
                                                          (source-observation-status entry)
                                                          (or (source-observation-digest entry)
                                                              (source-observation-failure entry)))))))
            view)))))
