(in-package #:autolith)

;;;; -- Revisioned Semantic Proposals --

(defparameter *lsp-semantic-maximum-entries* 32
  "Maximum retained proposals and action choices per conversation.")

(defparameter *lsp-semantic-maximum-snapshots-per-entry* 128
  "Maximum resource snapshots retained by one semantic choice.")

(defparameter *lsp-semantic-maximum-snapshots* 512
  "Maximum resource snapshots retained by all choices in one conversation.")

(defparameter *lsp-semantic-maximum-snapshot-bytes* (* 16 1024 1024)
  "Maximum UTF-8 snapshot bytes retained by semantic choices per conversation.")

(defparameter *lsp-semantic-maximum-characters* 240000
  "Maximum encoded characters in a semantic proposal or action choice.")

(define-condition lsp-semantic-error (lsp-error) ()
  (:documentation "A semantic proposal violates Autolith application policy."))

(define-condition lsp-semantic-authority-denied (lsp-semantic-error tool-authority-denied) ()
  (:documentation "A semantic proposal lacks explicit authority for an annotation."))

(defmethod tool-failure-code ((condition lsp-semantic-authority-denied))
  "Preserve the semantic policy failure code while marking the authority refusal."
  ':tool-failure)

(defclass lsp-semantic-state ()
  ((entries :initform      (make-hash-table :test #'eq :weakness :key)
            :reader        lsp-semantic-state-entries
            :documentation "The retained entries of each conversation, newest first. The table does not keep conversations alive.")
   (operation-lock :initform      (make-recursive-lock "LSP semantic operations")
                   :reader        lsp-semantic-state-operation-lock
                   :documentation "Serializes semantic operations independently of the server pool lock."))
  (:documentation "The proposals and action choices retained for each conversation."))

(defclass lsp-semantic-observation-state (workspace-file-observation-state)
  ((stamp :initarg :stamp :reader lsp-semantic-observation-stamp
          :documentation "Opaque library freshness stamp for this addressed URI."))
  (:documentation "An owned host baseline with text-free synchronized-document identity."))

(defclass lsp-semantic-entry ()
  ((identifier :initform (daemon-random-token) :reader lsp-semantic-entry-identifier
               :documentation "The identifier of the entry in its conversation.")
   (snapshots :initarg :snapshots :reader lsp-semantic-entry-snapshots
              :documentation "A table from URIs to lists of a resource, an observation state and an optional version.")
   (client :initarg :client :reader lsp-semantic-entry-client
           :documentation "Server that returned this choice.")
   (transport :initarg :transport :reader lsp-semantic-entry-transport
              :documentation "Opaque library session stamp, invalidated by restart.")
   (value :initarg :value :reader lsp-semantic-entry-value
          :documentation "Normalized proposal or raw action row.")
   (kind :initarg :kind :reader lsp-semantic-entry-kind
         :documentation "Either :proposal or :action."))
  (:documentation "An immutable proposed transformation against exact retained snapshots."))

(declaim (inline lsp-semantic--fail))

(-> lsp-semantic--fail (string) null)
(defun lsp-semantic--fail (message)
  "Signal a policy failure with a bounded actionable MESSAGE."
  (error 'lsp-semantic-error :message message))

(-> lsp-semantic--resource (tool-context string) workspace-file-resource)
(defun lsp-semantic--resource (context uri)
  "Resolve a local file URI through the ordinary workspace resource boundary."
  (unless (and (stringp uri) (uiop:string-prefix-p "file:///" uri)
               (not (find #\? uri)) (not (find #\# uri)))
    (lsp-semantic--fail "Semantic edits require local file URIs without authorities, queries or fragments."))
  (let* ((name     (cl-lsp:lsp-file-uri-components uri))
         (path     (platform-file-uri-pathname *platform* name))
         (resource (resource-registry-resolve
                    (tool-registry-resource-registry (tool-context-registry context))
                    (concatenate 'string "workspace:" (workspace-file--encode-identifier
                                                       (uiop:native-namestring path)))
                    context)))
    (unless (typep resource 'workspace-file-resource)
      (lsp-semantic--fail "Semantic edits support regular workspace files only."))
    resource))

(-> lsp-semantic--observation (tool-context list) workspace-file-observation)
(defun lsp-semantic--observation (context record)
  "Return the immutable observation owned by a proposal snapshot."
  (declare (ignore context))
  (resource-observation-state-observation (second record)))

(-> lsp-semantic--snapshot-bytes (hash-table) (integer 0))
(defun lsp-semantic--snapshot-bytes (snapshots)
  "Return the total UTF-8 bytes owned by SNAPSHOTS."
  (loop for record being the hash-values of snapshots
        sum (workspace-file--observation-retained-bytes
             (resource-observation-state-observation (second record)))))

(-> lsp-semantic--snapshot-function (tool-context lsp-client hash-table) function)
(defun lsp-semantic--snapshot-function (context client snapshots)
  "Capture bounded authorized resources and synchronized versions before normalization."
  (let ((frozen (cl-lsp:lsp-client-document-snapshot client))
        (bytes  (lsp-semantic--snapshot-bytes snapshots)))
    (lambda (uri)
      (let ((record (gethash uri snapshots)))
        (unless record
          (when (>= (hash-table-count snapshots)
                    (min *lsp-semantic-maximum-snapshots-per-entry* *lsp-semantic-maximum-snapshots*))
            (lsp-semantic--fail "Semantic proposal addresses too many resources; narrow the request."))
          (let* ((resource (lsp-semantic--resource context uri))
                 (observation
                   (workspace-file--call-with-authorized-access
                    resource context ':read
                    :function (lambda () (resource-observe resource context))))
                 (kind     (workspace-file-observation-kind observation))
                 (version  (multiple-value-list (funcall frozen uri)))
                 (weight   (workspace-file--observation-retained-bytes observation)))
            (unless (member kind '(:file :missing))
              (lsp-semantic--fail "Semantic edits do not support directories or service resources."))
            (when (> (+ bytes weight) *lsp-semantic-maximum-snapshot-bytes*)
              (lsp-semantic--fail "Semantic snapshots exceed the retained byte limit; narrow the request."))
            (when (and (eq (third version) ':file)
                       (not (and (eq kind ':file)
                                 (equal (first version) (resource-observation-content observation)))))
              (lsp-semantic--fail "Synchronized document differs from the observed file; retry the query."))
            (maphash (lambda (other-uri other)
                       (when (and (not (equal uri other-uri))
                                  (equal (resource-uri resource) (resource-uri (first other))))
                         (lsp-semantic--fail "A proposal addresses one resource through multiple URI aliases.")))
                     snapshots)
            (setf record (list resource
                               (make-instance 'lsp-semantic-observation-state
                                              :alias (format nil "P~A" (daemon-random-token))
                                              :observation observation :visible-ranges nil
                                              :stamp (fourth version))
                               (second version))
                  (gethash uri snapshots) record)
            (incf bytes weight)))
        (let ((observation (lsp-semantic--observation context record)))
          (values (and (eq (workspace-file-observation-kind observation) ':file)
                       (resource-observation-content observation))
                  (third record) (workspace-file-observation-kind observation)))))))

(-> lsp-semantic--over-limit-p (list) boolean)
(defun lsp-semantic--over-limit-p (entries)
  "Return true if ENTRIES exceed the retention limits of one conversation."
  (or (> (length entries) *lsp-semantic-maximum-entries*)
      (> (loop for entry in entries
               sum (hash-table-count (lsp-semantic-entry-snapshots entry)))
         *lsp-semantic-maximum-snapshots*)
      (> (loop for entry in entries
               sum (lsp-semantic--snapshot-bytes (lsp-semantic-entry-snapshots entry)))
         *lsp-semantic-maximum-snapshot-bytes*)))

(-> lsp-semantic--store (lsp-semantic-state tool-context lsp-semantic-entry) string)
(defun lsp-semantic--store (state context entry)
  "Retain ENTRY for the conversation of CONTEXT and return the identifier of ENTRY.

The oldest entries are removed until the rest fits the retention limits. Signal
an error if ENTRY does not fit."
  (when (> (length (json-encode (lsp-semantic-entry-value entry)))
           *lsp-semantic-maximum-characters*)
    (lsp-semantic--fail "Semantic proposal exceeds the retained choice limit; narrow the request."))
  (when (> (hash-table-count (lsp-semantic-entry-snapshots entry))
           *lsp-semantic-maximum-snapshots-per-entry*)
    (lsp-semantic--fail "Semantic proposal addresses too many resources; narrow the request."))
  (let* ((conversation (tool-context-conversation context))
         (retained     (gethash conversation (lsp-semantic-state-entries state))))
    (loop while (lsp-semantic--over-limit-p (cons entry retained))
          do (unless retained
               (lsp-semantic--fail "The proposal does not fit the retention limits. Narrow the request."))
             (setf retained (butlast retained)))
    (setf (gethash conversation (lsp-semantic-state-entries state)) (cons entry retained)))
  (lsp-semantic-entry-identifier entry))

(-> lsp-semantic--find
    (lsp-semantic-state tool-context &key (:identifier string) (:kind symbol))
    (values lsp-semantic-entry &rest t))
(defun lsp-semantic--find (state context &key identifier kind)
  "Find an unexpired semantic choice of KIND in the current conversation."
  (let ((entry (find identifier (gethash (tool-context-conversation context) (lsp-semantic-state-entries state))
                     :key #'lsp-semantic-entry-identifier :test #'equal)))
    (unless entry
      (lsp-semantic--fail "The proposal or choice is not available. Request a new one."))
    (unless (eq kind (lsp-semantic-entry-kind entry))
      (lsp-semantic--fail "Semantic choice has the wrong kind; request a fresh proposal."))
    entry))

(-> lsp-semantic--validate (tool-context lsp-semantic-entry) null)
(defun lsp-semantic--validate (context entry)
  "Signal an error if a resource, a document or the language server changed after ENTRY was created."
  (let ((client    (lsp-semantic-entry-client entry))
        (snapshots (lsp-semantic-entry-snapshots entry)))
    (loop for record being the hash-values of snapshots
          for resource = (first record)
          for before = (lsp-semantic--observation context record)
          for current = (workspace-file--call-with-authorized-access
                         resource context ':edit
                         :function (lambda () (resource-observe resource context)))
          unless (workspace-file--same-observation-p before current)
            do (workspace-file--signal-stale resource before current))
    (unless (cl-lsp:lsp-client-snapshot-current-p client (lsp-semantic-entry-transport entry))
      (lsp-semantic--fail "Language server restarted; request a fresh proposal."))
    (maphash (lambda (uri record)
               (unless (cl-lsp:lsp-client-snapshot-current-p
                        client (lsp-semantic-observation-stamp (second record)) :uri uri)
                 (lsp-semantic--fail "Document version changed; request a fresh proposal.")))
             snapshots))
  nil)

(-> lsp-semantic--requests (tool-context lsp-semantic-entry &key (:snapshot (or null function))) list)
(defun lsp-semantic--requests (context entry &key snapshot)
  "Materialize library effects and wrap them in revisioned host publication requests."
  (let* ((snapshots (lsp-semantic-entry-snapshots entry))
         (effects
           (cl-lsp:lsp-materialize-workspace-plan
            (lsp-semantic-entry-value entry)
            :snapshot
            (or snapshot
                (lambda (uri)
                  (let ((record (gethash uri snapshots)))
                    (unless record
                      (lsp-semantic--fail "Proposal contains an unobserved resource."))
                    (let ((base (lsp-semantic--observation context record)))
                      (values (and (eq (workspace-file-observation-kind base) ':file)
                                   (resource-observation-content base))
                              (third record) (workspace-file-observation-kind base)))))))))
    (loop for effect across effects
          for uri = (json-get effect "uri")
          for record = (gethash uri snapshots)
          for revision = (resource-observation-state-alias (second record))
          for base = (lsp-semantic--observation context record)
          for before = (and (eq (workspace-file-observation-kind base) ':file)
                            (resource-observation-content base))
          for after = (json-get effect "text")
          for donor-uri = (json-get effect "originUri")
          for moved-p = (and donor-uri (not (equal uri donor-uri)))
          unless (and (equal before after) (not moved-p))
            collect (cl-resources:make-resource-change
                     (first record) :base-revision revision
                     :operations
                     (list (make-instance
                            'workspace-content-operation :content after
                            :permission-donor
                            (and moved-p
                                 (lsp-semantic--observation context (gethash donor-uri snapshots)))))))))

(-> lsp-semantic--capture-plan
    (tool-context lsp-client &key (:snapshots hash-table) (:plan json-object))
    (values lsp-semantic-entry &rest t))
(defun lsp-semantic--capture-plan (context client &key snapshots plan)
  "Authorize all operation paths, retain snapshots and reject unsupported effects before presenting."
  (let ((snapshot (lsp-semantic--snapshot-function context client snapshots)))
    (let ((entry (make-instance 'lsp-semantic-entry :client client
                                :transport (cl-lsp:lsp-client-session-snapshot client) :kind ':proposal
                                :value plan :snapshots snapshots)))
      (lsp-semantic--requests context entry :snapshot snapshot)
      entry)))

(-> lsp-semantic--approve (tool-context lsp-semantic-entry vector) null)
(defun lsp-semantic--approve (context entry approved)
  "Require explicit annotation approval and fresh host authority before applying."
  (maphash
   (lambda (identifier annotation)
     (when (eq (json-get annotation "needsConfirmation") t)
       (unless (find identifier approved :test #'equal)
         (error 'lsp-semantic-authority-denied
                :message (format nil "Annotation ~A requires explicit approval before applying." identifier)))
       (unless (eq (tool-context-authorize-command
                    context
                    (format nil "lsp.semantic-confirmation --proposal ~S --annotation ~S --details ~A"
                            (lsp-semantic-entry-identifier entry) identifier
                            (json-encode annotation))
                    (config :working-directory (tool-context-configuration context)))
                   ':full-access)
         (error 'lsp-semantic-authority-denied
                :message (format nil "Permission to apply annotation ~A was denied." identifier)))))
   (json-get (lsp-semantic-entry-value entry) "annotations"))
  nil)

(-> lsp-semantic--remove (lsp-semantic-state tool-context lsp-semantic-entry) null)
(defun lsp-semantic--remove (state context entry)
  "Remove ENTRY from the entries of the conversation of CONTEXT."
  (let ((conversation (tool-context-conversation context))
        (entries      (lsp-semantic-state-entries state)))
    (setf (gethash conversation entries) (remove entry (gethash conversation entries))))
  nil)

(-> lsp-semantic--observations (tool-context lsp-semantic-entry) hash-table)
(defun lsp-semantic--observations (context entry)
  "Return the observation states of ENTRY as a value for *WORKSPACE-FILE-PROPOSAL-OBSERVATIONS*."
  (let ((observations (make-hash-table :test #'equal)))
    (loop for (resource state) being the hash-values of (lsp-semantic-entry-snapshots entry)
          do (setf (gethash (list (tool-context-conversation context) (resource-uri resource)
                                  (resource-observation-state-alias state))
                            observations)
                   state))
    observations))

(-> lsp-semantic--apply
    (lsp-semantic-state tool-context lsp-semantic-entry &key (:approved vector)) list)
(defun lsp-semantic--apply (state context entry &key (approved #()))
  "Write the changes of ENTRY, remove ENTRY from STATE and return the published observations.

APPROVED contains the identifiers of the approved annotations. If validation or
publication fails, ENTRY can be applied again."
  (lsp-semantic--approve context entry approved)
  (let* ((*workspace-file-proposal-observations* (lsp-semantic--observations context entry))
         (requests                               (lsp-semantic--requests context entry))
         (results
           (with-recursive-lock-held (*workspace-file-mutation-lock*)
             (lsp-semantic--validate context entry)
             (when requests
               (workspace-change-set-apply context requests)))))
    (lsp-semantic--remove state context entry)
    results))
