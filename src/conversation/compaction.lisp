(in-package #:autolith)

;;;; -- Cutoff Capture and Carry-Forward --

(defclass conversation-compaction ()
  ((conversation
    :initarg       :conversation
    :reader        conversation-compaction--conversation
    :documentation "The conversation whose projection was captured.")
   (view
    :initarg       :view
    :reader        conversation-compaction-view
    :documentation "Detached request view of the captured durable items.")
   (source-items
    :initarg       :source-items
    :reader        conversation-compaction--source-items
    :documentation "Original item identities used to detect chronological arrivals.")
   (plan
    :initarg       :plan
    :reader        conversation-compaction--plan
    :documentation "Pure transcript carry-forward plan for the captured projection.")
   (cutoff-sequence
    :initarg       :cutoff-sequence
    :reader        conversation-compaction-cutoff-sequence
    :documentation "Last durable record sequence included in the request snapshot."))
  (:documentation "A detached compaction capture, materialized only at publication."))

(-> conversation-compaction--repaired-output-p (json-object) boolean)
(defun conversation-compaction--repaired-output-p (output)
  "Recognize the harness's replaceable interrupted/unknown output."
  (equal (json-get output "output") *conversation-interrupted-tool-output*))

(-> conversation-compaction--repair-output
    (clinker-transcript:missing-output-repair) json-object)
(defun conversation-compaction--repair-output (repair)
  "Return a truthful correlated output without executing or persisting a tool."
  (function-call-output-item
   (clinker-transcript:missing-output-repair-call-id repair)
   *conversation-interrupted-tool-output*))

(-> conversation-compaction-capture (conversation) conversation-compaction)
(defun conversation-compaction-capture (conversation)
  "Capture a fixed durable cutoff before any compaction provider request.

The request view contains pure protocol repairs; the authoritative plan keeps
original calls so actual arrivals take precedence when publishing."
  (with-recursive-lock-held ((conversation-append-lock conversation))
    (let* ((items (conversation-input-items-for-request
                   conversation :include-ephemeral-p nil))
           (view  (conversation-compaction-summary-view conversation items))
           (plan  (clinker-transcript:make-compaction-plan
                   (conversation-projection view)
                   :repaired-output-p #'conversation-compaction--repaired-output-p)))
      (setf (conversation-input-items view)
            (clinker-transcript:reconciliation-items
             (clinker-transcript:reconcile-items
              items :repaired-output-p #'conversation-compaction--repaired-output-p)
             :repair-output #'conversation-compaction--repair-output))
      (make-instance 'conversation-compaction
                     :conversation    conversation
                     :view            view
                     :source-items    items
                     :plan            plan
                     :cutoff-sequence (1- (conversation-next-sequence conversation))))))

(-> conversation-compaction-evidence (conversation-compaction) list)
(defun conversation-compaction-evidence (compaction)
  "Return the user messages and tool results COMPACTION captured, newest first.

Each is the property list that names the item's durable record, extended by
the item's :TEXT and a tool result's :CALL-ID. :RETAINED-P marks one of the
tail that stays after the checkpoint, which the model is not shown. Records a
previous checkpoint carried forward are among them, and so are those an
adopted context brought from another conversation."
  (let ((records (conversation-item-records (conversation-compaction--conversation compaction)))
        (shown   (make-hash-table :test #'eq)))
    (dolist (item (conversation-input-items (conversation-compaction-view compaction)))
      (setf (gethash item shown) t))
    (loop for item in (reverse (conversation-compaction--source-items compaction))
          for record = (gethash item records)
          when record
            collect (list* :text (item-text item)
                           (append (and (json-get item "call_id")
                                        (list :call-id (json-get item "call_id")))
                                   (and (not (gethash item shown))
                                        (list :retained-p t))
                                   record)))))

(-> conversation-compaction--arrivals (conversation conversation-compaction) list)
(defun conversation-compaction--arrivals (conversation compaction)
  "Return chronological durable arrivals, rejecting a replaced source projection."
  (let ((source  (conversation-compaction--source-items compaction))
        (current (conversation-input-items-for-request
                  conversation :include-ephemeral-p nil)))
    (unless (and (eq conversation (conversation-compaction--conversation compaction))
                 (<= (conversation-compaction-cutoff-sequence compaction)
                     (1- (conversation-next-sequence conversation)))
                 (<= (length source) (length current))
                 (every #'eq source (subseq current 0 (length source))))
      (error 'conversation-invariant-error
             :message  "The conversation projection changed after compaction capture."
             :pathname (conversation-pathname conversation)
             :sequence (conversation-next-sequence conversation)))
    (nthcdr (length source) current)))

(defparameter *conversation-compaction-row-metadata*
  '(:family :reasoning-model :handoff-family :checkpoint-summary :continuation :record)
  "The projection metadata a carried context row keeps for its item.")

(-> conversation-compaction--serialize-item
    (clinker-transcript:projection json-object) list)
(defun conversation-compaction--serialize-item (projection item)
  "Encode ITEM and its projection metadata as one portable carry-forward row."
  (let ((row (list :wire-json (json-encode item))))
    (dolist (key *conversation-compaction-row-metadata*)
      (multiple-value-bind (value present-p)
          (gethash item (clinker-transcript:projection-metadata-table projection key))
        (when present-p
          (setf (getf row key) value))))
    row))

(-> conversation-compaction--mark-checkpoint
    (clinker-transcript:projection json-object (option list)) null)
(defun conversation-compaction--mark-checkpoint (projection item continuation)
  "Record in PROJECTION that ITEM is a checkpoint, with its typed CONTINUATION when it has one."
  (flet ((table (key)
           "Return PROJECTION's metadata table for KEY."
           (clinker-transcript:projection-metadata-table projection key)))
    (setf (gethash item (table ':checkpoint-summary)) t)
    (when continuation
      (setf (gethash item (table ':continuation)) continuation)))
  nil)

(-> conversation-continuation (conversation) (option list))
(defun conversation-continuation (conversation)
  "Return the typed checkpoint CONVERSATION's provider context holds, or NIL."
  (let ((continuations (clinker-transcript:projection-metadata-table
                        (conversation-projection conversation) ':continuation)))
    (loop for item in (reverse (conversation-input-items conversation))
          thereis (gethash item continuations))))

(defparameter *conversation-compaction-publication-function* nil
  "Internal bookkeeping callback for the exact committed compaction record.")

(-> conversation-compaction--prepare
    (conversation &key (:compaction conversation-compaction)
                       (:replacement-items list) (:record list)
                       (:experience-p boolean) (:workspace (option string)))
    clinker-transcript:projection)
(defun conversation-compaction--prepare
    (conversation &key compaction replacement-items record experience-p workspace)
  "Build a detached projection and fill in the carry-forward fields of RECORD."
  (unless (continuation-p (getf (rest record) :continuation))
    (error 'conversation-invariant-error
           :message  "The compaction checkpoint is invalid."
           :pathname (conversation-pathname conversation)
           :sequence (conversation-next-sequence conversation)))
  (let* ((arrivals (conversation-compaction--arrivals conversation compaction))
         (projection
           (clinker-transcript:compaction-plan-projection
            (conversation-compaction--plan compaction)
            :replacement-items replacement-items
            :additional-items  arrivals
            :repair-output     #'conversation-compaction--repair-output))
         (items    (clinker-transcript:projection-items projection))
         (ephemeral-items
           (mapcar (lambda (entry) (getf entry :item))
                   (conversation-ephemeral-input-entries conversation))))
    (clinker-transcript:projection-copy-metadata
     (conversation-projection conversation) projection)
    (conversation-compaction--mark-checkpoint
     projection (lastcar replacement-items) (getf (rest record) :continuation))
    (setf (getf (rest record) :through-seq)
          (1- (conversation-next-sequence conversation))
          (getf (rest record) :cutoff-seq)
          (conversation-compaction-cutoff-sequence compaction)
          (getf (rest record) :carry-forward)
          (mapcar (lambda (item)
                    (conversation-compaction--serialize-item projection item))
                  (nthcdr (length replacement-items) items)))
    ;; Publish flat traces with the summary before indexing the knowledge log.
    (when (and experience-p workspace)
      (when-let ((traces (experience-checkpoint conversation (getf (rest record) :continuation)
                                                 :workspace workspace
                                                 :cutoff    (getf (rest record) :cutoff-seq))))
        (setf (getf (rest record) :experience-traces) traces)))
    (clinker-transcript:projection-replace projection (append items ephemeral-items))
    (let ((remap (make-hash-table :test #'eq)))
      (dolist (item ephemeral-items) (setf (gethash item remap) item))
      (clinker-transcript:projection-copy-metadata
       (conversation-projection conversation) projection :remap remap))
    projection))

(-> conversation-compaction--commit
    (conversation list clinker-transcript:projection &key (:unfinished-work list)) list)
(defun conversation-compaction--commit (conversation record projection &key unfinished-work)
  "Append RECORD and install the validated PROJECTION."
  (when (and unfinished-work
             (not (and (task-unfinished-work-snapshot-p unfinished-work)
                       (equal (getf unfinished-work :owner-conversation)
                              (conversation-identifier conversation)))))
    (error 'conversation-invariant-error
           :message  "The compaction job snapshot is invalid or belongs to another conversation."
           :pathname (conversation-pathname conversation)
           :sequence (conversation-next-sequence conversation)))
  (setf (getf (rest record) :unfinished-work) unfinished-work)
  (let* ((publication-function                           *conversation-compaction-publication-function*)
         (*conversation-compaction-publication-function* nil)
         (previous-function                              *conversation-append-publication-function*)
         (*conversation-append-publication-function*
           (lambda (published-conversation published-record)
             (when (and (eq published-conversation conversation)
                        (eq published-record record))
               (when-let ((title (getf (rest record) :title)))
                 (setf (conversation-title conversation) title
                       (conversation-title-source conversation) ':generated))
               (when publication-function
                 (funcall publication-function record)))
             (when previous-function
               (funcall previous-function published-conversation published-record)))))
    (sb-sys:without-interrupts
      (let ((published (conversation-append-record conversation record)))
        (setf (slot-value conversation 'projection) projection
              (conversation-last-total-tokens conversation) 0)
        published))))

(-> conversation-compaction--state (conversation) list)
(defun conversation-compaction--state (conversation)
  "Return the publication state of CONVERSATION under the append lock."
  ;; Request-local changes can replace items without advancing the sequence.
  (list (conversation-next-sequence conversation)
        (conversation-projection conversation)
        (conversation-input-items conversation)
        (conversation-ephemeral-input-entries conversation)
        (conversation-model conversation)
        (conversation-model-provider conversation)
        (conversation-reasoning-effort conversation)))

(-> conversation-append-summary
    (conversation list &key (:compaction (option conversation-compaction))
                            (:unfinished-work list) (:refresh-unfinished-work (option function))
                            (:validate-projection (option function)) (:recovery list)
                            (:experience-p boolean) (:workspace (option string))
                            (:configuration (option configuration)))
    list)
(defun conversation-append-summary
    (conversation continuation &key compaction unfinished-work refresh-unfinished-work
                                    validate-projection recovery (experience-p t) workspace
                                    configuration)
  "Persist CONTINUATION with captured protocol context and arrivals as one checkpoint.

If CONFIGURATION is supplied, use the workspace annealing setting to decide
whether to publish experiences. VALIDATE-PROJECTION receives a detached
request view without either storage lock held. If the publication inputs
change during validation, prepare and validate another candidate. If supplied,
REFRESH-UNFINISHED-WORK returns the job snapshot under the append lock."
  (let ((capture (or compaction (conversation-compaction-capture conversation))))
    (labels ((call-with-experience-setting (function)
               "Call FUNCTION with the effective experience setting."
               (if (and experience-p configuration)
                   (knowledge-call-with-locked-base
                    configuration
                    (lambda (base)
                      (funcall function (annealing-enabled-p configuration base))))
                   (funcall function experience-p)))

             (prepare (enabled-p)
               "Return the record and projection for the effective setting ENABLED-P."
               (let* ((checkpoint (if enabled-p continuation (copy-list continuation)))
                      (content    (progn
                                    (unless enabled-p (remf checkpoint :experiences))
                                    (continuation-render checkpoint)))
                      (record     (list :summary :content content :continuation checkpoint
                                        :recovery recovery))
                      (projection (conversation-compaction--prepare
                                   conversation
                                   :compaction        capture
                                   :replacement-items (list (conversation-summary-item content))
                                   :record            record
                                   :experience-p      enabled-p
                                   :workspace         workspace)))
                 (values record projection)))

             (commit (record projection)
               "Publish RECORD and install PROJECTION with a current job snapshot."
               (let* ((view     (conversation-compaction-view capture))
                      (proposal (getf (getf (rest record) :continuation) :title))
                      (title    (and (stringp proposal) (conversation-title-normalize proposal))))
                 (when (and title
                            (equal (conversation-title conversation) (conversation-title view))
                            (eq (conversation-title-source conversation) (conversation-title-source view))
                            (not (equal title (conversation-title conversation))))
                   (setf (getf (rest record) :title) title)))
               (conversation-compaction--commit
                conversation record projection
                :unfinished-work (if refresh-unfinished-work
                                     (funcall refresh-unfinished-work)
                                     unfinished-work))))
      (loop
        (multiple-value-bind (state enabled-p record candidate)
            (with-recursive-lock-held ((conversation-append-lock conversation))
              (call-with-experience-setting
               (lambda (enabled-p)
                 (multiple-value-bind (record projection) (prepare enabled-p)
                   (unless validate-projection
                     (return-from conversation-append-summary (commit record projection)))
                   (values (conversation-compaction--state conversation) enabled-p record
                           (conversation-compaction-summary-view conversation projection))))))
          ;; Context contributors can acquire storage locks during request encoding.
          (funcall validate-projection candidate)
          (with-recursive-lock-held ((conversation-append-lock conversation))
            (when (equal state (conversation-compaction--state conversation))
              (call-with-experience-setting
               (lambda (current-enabled-p)
                 ;; Validation may write knowledge usage records. Compare only the setting.
                 (when (eq enabled-p current-enabled-p)
                   (return-from conversation-append-summary
                      (commit record (conversation-projection candidate)))))))))))))


;;;; -- Checkpoint Replay --

(-> conversation-compaction--restore
    (conversation list clinker-transcript:projection) null)
(defun conversation-compaction--restore (conversation properties projection)
  "Validate and restore carry-forward items before installing PROJECTION."
  (when (and (member :carry-forward properties)
             (not (member :cutoff-seq properties)))
    (conversation--record-error
     conversation properties "Carry-forward state has no compaction cutoff."))
  (let ((work (getf properties :unfinished-work)))
    (when (and work
               (not (and (task-unfinished-work-snapshot-p work)
                         (equal (getf work :owner-conversation)
                                (conversation-identifier conversation)))))
      (conversation--record-error
       conversation properties "A compaction job snapshot is invalid.")))
  (when (member :cutoff-seq properties)
    (let ((cutoff  (getf properties :cutoff-seq))
          (through (getf properties :through-seq)))
      (unless (and (integerp cutoff) (integerp through) (<= 0 cutoff through)
                   (= through (1- (getf properties :seq))))
        (conversation--record-error
         conversation properties "A compaction cutoff is outside its checkpoint."))))
  (conversation-compaction--append-rows conversation properties projection
                                        :rows (getf properties :carry-forward))
  (conversation-compaction--check-correlations conversation properties projection)
  (setf (slot-value conversation 'projection) projection
        (conversation-last-total-tokens conversation) 0)
  nil)

(-> conversation-compaction--row-metadata-p (keyword t) boolean)
(defun conversation-compaction--row-metadata-p (key value)
  "Return true when VALUE is well formed as a carried row's metadata KEY."
  (case key
    (:checkpoint-summary
     t)
    (:reasoning-model
     (non-empty-string-p value))
    (:continuation
     (continuation-p value))
    (:record
     (conversation-item-record-p value))
    (otherwise
     (typep value '(or null keyword)))))

(-> conversation-compaction--append-rows
    (conversation list clinker-transcript:projection &key (:rows list)) null)
(defun conversation-compaction--append-rows (conversation properties projection &key rows)
  "Decode carried ROWS of the record with PROPERTIES onto PROJECTION, with their family metadata.

A row is a plist of its item's :WIRE-JSON and the metadata the item had where
it was carried from, named by *CONVERSATION-COMPACTION-ROW-METADATA*."
  (handler-case
      (dolist (row rows)
        (unless (and (sexp-store:plist-schema-p
                      row :required-keys '(:wire-json)
                          :allowed-keys  (cons :wire-json *conversation-compaction-row-metadata*))
                     (stringp (getf row :wire-json)))
          (conversation--record-error
           conversation properties "A carried context row is invalid."))
        (let ((item (json-decode (getf row :wire-json))))
          (unless (typep item 'json-object)
            (conversation--record-error
             conversation properties "A carried context item is not an object."))
          (native-compaction-item-canonicalize item)
          (clinker-transcript:projection-append projection item)
          (dolist (key *conversation-compaction-row-metadata*)
            (when (member key row)
              (let ((value (getf row key)))
                (cond
                  ((conversation-compaction--row-metadata-p key value)
                   (setf (gethash item
                                  (clinker-transcript:projection-metadata-table projection key))
                         value))
                  ;; The item is what the model reads, so a typed checkpoint
                  ;; or a record name this version cannot read is left out.
                  ((not (member key '(:continuation :record)))
                   (conversation--record-error
                    conversation properties "A carried context row has invalid metadata."))))))))
    (conversation-error (condition)
      (error condition))
    (error ()
      (conversation--record-error
       conversation properties "A carried context payload is invalid.")))
  nil)

(-> conversation-compaction--check-correlations
    (conversation list clinker-transcript:projection) null)
(defun conversation-compaction--check-correlations (conversation properties projection)
  "Reject PROJECTION, restored from the record with PROPERTIES, when a call lacks its output."
  (handler-case
      (let ((reconciliation
              (clinker-transcript:reconcile-items
               (clinker-transcript:projection-items projection)
               :repaired-output-p #'conversation-compaction--repaired-output-p)))
        (when (clinker-transcript:reconciliation-repairs reconciliation)
          (conversation--record-error
           conversation properties "A restored context has unresolved calls.")))
    (clinker-transcript:projection-error ()
      (conversation--record-error
       conversation properties "A restored context has invalid correlations.")))
  nil)

(-> conversation-compaction--continuation (conversation list) (option list))
(defun conversation-compaction--continuation (conversation properties)
  "Return the typed checkpoint of the record with PROPERTIES, or NIL when it cannot be used.

The record's text is what the model reads, so the record loads either way. A
typed checkpoint of another format, or one that cites a record of CONVERSATION
after the cutoff, is left out."
  (let ((continuation (getf properties :continuation))
        (cutoff       (getf properties :cutoff-seq)))
    (and (continuation-p continuation)
         (every (lambda (reference)
                  (or (not (equal (getf reference :conversation)
                                  (conversation-identifier conversation)))
                      (and (integerp cutoff)
                           (integerp (getf reference :sequence))
                           (<= (getf reference :sequence) cutoff))))
                (getf continuation :references))
         continuation)))

(defmethod conversation--project-record
    ((kind (eql :summary)) conversation properties)
  "Restore a portable checkpoint and its validated chronological carry-forward."
  (let ((content (getf properties :content)))
    (unless (stringp content)
      (conversation--record-error
       conversation properties "A persisted summary checkpoint has invalid content."))
    (when (plist-key-present-p properties :title)
      (let* ((title      (getf properties :title))
             (normalized (and (stringp title) (conversation-title-normalize title))))
        (unless normalized
          (conversation--record-error conversation properties "A compaction title is invalid."))
        (setf (conversation-title conversation) normalized
              (conversation-title-source conversation) ':generated)))
    (let* ((item       (conversation-summary-item content))
           (projection (clinker-transcript:make-projection :items (list item))))
      (conversation-compaction--mark-checkpoint
       projection item (conversation-compaction--continuation conversation properties))
      (conversation-compaction--restore conversation properties projection))))

(defmethod conversation--project-record
    ((kind (eql :native-compaction)) conversation properties)
  "Restore native family privacy, the checkpoint, and carry-forward context.

No request produces a native window any more: this reads the ones earlier
versions stored. A record written before checkpoints were typed holds a text
handoff, which the family that owns the native window does not read."
  (let ((family    (getf properties :family))
        (wire-json (getf properties :wire-json))
        (summary   (getf properties :summary)))
    (unless (and (keywordp family) (stringp wire-json) (non-empty-string-p summary))
      (conversation--record-error
       conversation properties "A persisted native compaction checkpoint is invalid."))
    (let ((decoded (handler-case (json-decode wire-json)
                     (error ()
                       (conversation--record-error
                        conversation properties "A native checkpoint is not JSON.")))))
      (let ((window (if (vectorp decoded)
                        (coerce decoded 'list)
                        (list decoded))))
        (dolist (item window)
          (when (json-object-p item)
            (native-compaction-item-canonicalize item)))
        (unless (and (every #'json-object-p window)
                     (some #'native-compaction-item-p window))
          (conversation--record-error
           conversation properties "A persisted native compaction window is unsupported."))
        (let* ((summary-item (conversation-summary-item summary))
               (projection   (clinker-transcript:make-projection
                              :items (append window (list summary-item))))
               (continuation (conversation-compaction--continuation conversation properties)))
          (dolist (item window)
            (setf (gethash item
                           (clinker-transcript:projection-metadata-table projection ':family))
                  family)
            (when (and (encrypted-reasoning-item-p item) (conversation-model conversation))
              (setf (gethash item (clinker-transcript:projection-metadata-table projection ':reasoning-model))
                    (conversation-model conversation))))
          (unless (member :continuation properties)
            (setf (gethash summary-item
                           (clinker-transcript:projection-metadata-table projection ':handoff-family))
                  family))
          (conversation-compaction--mark-checkpoint projection summary-item continuation)
          (conversation-compaction--restore conversation properties projection))))))
