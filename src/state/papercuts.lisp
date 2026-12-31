(in-package #:autolith)

;;;; -- Persistent Papercuts --

(defparameter *papercut-format-version* 1
  "The readable persistent papercut format version.")

(defparameter *papercut-title-limit* 200
  "The maximum characters in one papercut title.")

(defparameter *papercut-content-limit* 8000
  "The maximum characters in one papercut report.")

(defparameter *papercut-resolution-limit* 1000
  "The maximum characters in one papercut closure resolution.")

(defparameter *papercut-assessment-note-limit* 1000
  "The maximum characters in one papercut effectiveness assessment note.")

(defparameter *papercut-short-identifier-length* 8
  "The characters shown when a papercut identifier is abbreviated.")

(defparameter *papercut-duplicate-window-seconds* 86400
  "How long an active report absorbs new reports of the same problem.")

(defparameter *papercut-duplicate-similarity* 3/5
  "The word-set similarity at which a new report repeats an active one.")

(defparameter *papercut-duplicate-session-window-seconds* 3600
  "How long a report from the same conversation is judged by the looser session similarity.")

(defparameter *papercut-duplicate-session-similarity* 2/5
  "The word-set similarity at which a report repeats one its own conversation filed recently.

A conversation that keeps re-filing a problem rewrites the report each time,
so its repeats share fewer words than reports from different sessions do.")

(defparameter *papercut-clock* #'get-universal-time
  "The function returning the universal time stamped on new reports.")

(defvar *papercut-lock* (make-lock "Autolith persistent papercuts")
  "The process-local lock serializing papercut reads and appends.")

(defvar *papercut-seen-identifiers* nil
  "Historical identities available during a store transaction.")

(deftype papercut-issue-kind ()
  "The category a papercut report states for its problem."
  '(member :broken-tool :misleading-success :authorization :performance :other))

(defclass papercut ()
  ((identifier
    :initarg       :identifier
    :reader        papercut-identifier
    :type          non-empty-string
    :documentation "The stable identifier of this papercut report.")
   (reference
    :initform nil :accessor papercut-reference :type (option string)
    :documentation "A distinguishing presentation prefix computed with active peers.")
   (reported-at
    :initarg       :reported-at
    :reader        papercut-reported-at
    :type          timestamp
    :documentation "The time at which the report was recorded.")
   (workspace
    :initarg       :workspace
    :reader        papercut-workspace
    :type          non-empty-string
    :documentation "The workspace in which the problem was observed.")
   (title
    :initarg       :title
    :reader        papercut-title
    :type          non-empty-string
    :documentation "A short description of the problem.")
   (content
    :initarg       :content
    :reader        papercut-content
    :type          non-empty-string
    :documentation "The complete user-visible problem report.")
   (issue-kind
    :initarg :issue-kind :initform ':other :reader papercut-issue-kind
    :type papercut-issue-kind :documentation "The explicit structured category of the observed problem.")
   (diagnostic
    :initarg :diagnostic :initform nil :reader papercut-diagnostic
    :type          (option string)
    :documentation "An explicit explanation intended for optional redacted telemetry.")
   (tool
    :initarg :tool :initform nil :reader papercut-tool
    :type (option string) :documentation "The name of the affected tool, if known.")
   (metadata
    :initarg :metadata :initform nil :reader papercut-metadata
    :type list :documentation "The runtime and local evidence recorded with this report.")
   (telemetry-id
    :initarg :telemetry-id :initform nil :accessor papercut-telemetry-id
    :type (option string) :documentation "An independently random issue export ID, allocated only with consent.")
   (assessment-verdict
    :initform      nil
    :accessor      papercut-assessment-verdict
    :type          (option (member :improved :worse :unchanged :too-early))
    :documentation "The verdict from the latest effectiveness assessment, if any.")
   (assessment-note
    :initform      nil
    :accessor      papercut-assessment-note
    :type          (option string)
    :documentation "The bounded explanatory note from the latest assessment, if any.")
   (assessed-at
    :initform      nil
    :accessor      papercut-assessed-at
    :type          (option timestamp)
    :documentation "The time of the latest effectiveness assessment, if any.")
   (assessment-version
    :initform nil :accessor papercut-assessment-version :type (option string)
    :documentation "The Autolith release at the latest assessment, if recorded.")
   (source-conversation
    :initarg       :source-conversation
    :reader        papercut-source-conversation
    :type          (option string)
    :documentation "The conversation that most recently reported the papercut."))
  (:documentation "One persistent user-visible report of an Autolith problem."))


;;;; -- Validation and Records --

(-> papercut/validate-text (t string integer) string)
(defun papercut/validate-text (value field limit)
  "Return non-empty string VALUE after validating FIELD and LIMIT."
  (unless (non-empty-string-p value)
    (error 'papercut-error
           :message    (format nil "Papercut ~A must be a non-empty string." field)
           :pathname   #P"papercuts.sexp"
           :identifier nil))
  (when (> (length value) limit)
    (error 'papercut-error
           :message    (format nil "Papercut ~A exceeds the ~:D-character limit."
                               field
                               limit)
           :pathname   #P"papercuts.sexp"
           :identifier nil))
  value)

(-> papercut/job-identifier-p (t) boolean)
(defun papercut/job-identifier-p (value)
  "Return true if VALUE is a full session job identifier."
  (and (stringp value)
       (uiop:string-prefix-p "exec:" value)
       (> (length value) 5)
       (every #'digit-char-p (subseq value 5))))

(-> papercut/metadata-p (t) boolean)
(defun papercut/metadata-p (metadata)
  "Return true if METADATA contains optional runtime strings and local evidence IDs."
  (and (proper-list-p metadata)
       (evenp (length metadata))
       (loop for (field value) on metadata by #'cddr
             always (case field
                      ((:autolith-version :source-commit :image-commit :os :os-version
                        :architecture :lisp :lisp-version)
                       (typep value '(option non-empty-string)))
                      (:job-ids
                       (and (proper-list-p value) (every #'papercut/job-identifier-p value)))
                      (:execution-ids
                       (and (proper-list-p value) (every #'identifier-p value)))
                      (:inference-trace-ids
                       (and (proper-list-p value) (every #'rlm/trace-identifier-p value)))))))

(-> papercut/report-metadata (list list list) list)
(defun papercut/report-metadata (job-ids execution-ids inference-trace-ids)
  "Capture the running image and explicit evidence IDs for a new report."
  (declare (special *active-image-commit-identifier*))
  (let ((metadata (list :autolith-version    *autolith-version*
                        :source-commit       (image-commit/base-source-commit nil)
                        :image-commit        *active-image-commit-identifier*
                        :os                  (software-type)
                        :os-version          (software-version)
                        :architecture        (machine-type)
                        :lisp                (lisp-implementation-type)
                        :lisp-version        (lisp-implementation-version)
                        :job-ids             job-ids
                        :execution-ids       execution-ids
                        :inference-trace-ids inference-trace-ids)))
    (unless (papercut/metadata-p metadata)
      (error 'papercut-error
             :message    "Supply full job IDs such as exec:12 and bare execution and inference trace IDs."
             :pathname   #P"papercuts.sexp"
             :identifier nil))
    metadata))

(-> papercut/record (papercut) list)
(defun papercut/record (papercut)
  "Return the complete portable record for PAPERCUT."
  (list :papercut
        :version *papercut-format-version*
        :id                  (papercut-identifier papercut)
        :reported-at         (papercut-reported-at papercut)
        :workspace           (papercut-workspace papercut)
        :title               (papercut-title papercut)
        :content             (papercut-content papercut)
        :diagnostic          (papercut-diagnostic papercut)
        :issue-kind          (papercut-issue-kind papercut)
        :tool                (papercut-tool papercut)
        :metadata            (papercut-metadata papercut)
        :telemetry-id        (papercut-telemetry-id papercut)
        :source-conversation (papercut-source-conversation papercut)))

(-> papercut/issue-kind (t) papercut-issue-kind)
(defun papercut/issue-kind (value)
  "Parse VALUE as a public issue category without inferring it from private prose."
  (or (telemetry/enum value *telemetry-issue-kinds*)
      (error 'papercut-error :message "Unknown papercut issue category."
                            :pathname #P"papercuts.sexp" :identifier nil)))

(-> papercut/note-report (papercut boolean) null)
(defun papercut/note-report (papercut duplicate-p)
  "Export a newly committed report through the consent-gated projection."
  (telemetry/call-safely
   (lambda ()
     (telemetry-note-report :report-id       (papercut-telemetry-id papercut)
                           :tool             (telemetry/tool (papercut-tool papercut))
                           :issue-kind       (papercut-issue-kind papercut)
                           :duplicate-p      duplicate-p
                           :summary-function (lambda () (or (papercut-diagnostic papercut)
                                                            (papercut-title papercut))))))
  nil)

(-> papercut/note-repair (papercut keyword (option string)) null)
(defun papercut/note-repair (papercut outcome summary)
  "Export an assessment verdict or the :CLOSED closure as OUTCOME, without claiming passed checks."
  (telemetry/call-safely
   (lambda ()
     (telemetry-note-repair :report-id       (papercut-telemetry-id papercut)
                           :incident-id      (papercut-telemetry-id papercut)
                           :event-kind       (if (eq outcome ':closed) ':closure ':assessment)
                           :target           (telemetry/tool (papercut-tool papercut))
                           :issue-kind       (papercut-issue-kind papercut)
                           :repair-kind ':other :outcome outcome :verified nil
                           :operation        *telemetry-tool-name*
                           :summary-function (lambda () summary))))
  nil)

(-> papercut/telemetry-record (papercut) list)
(defun papercut/telemetry-record (papercut)
  "Return a durable identity annotation when a previously unexported issue gains consent."
  (unless (papercut-telemetry-id papercut)
    (when-let ((identifier (telemetry-new-report-id)))
      (setf (papercut-telemetry-id papercut) identifier)
      (list (list :papercut-telemetry :version *papercut-format-version*
                  :id (papercut-identifier papercut) :telemetry-id identifier)))))

(-> papercut/closed-record (string string timestamp &key (:diagnostic (option string))) list)
(defun papercut/closed-record (identifier resolution closed-at &key diagnostic)
  "Return one portable closure record for IDENTIFIER and RESOLUTION."
  (list :papercut-closed
        :version *papercut-format-version*
        :autolith-version *autolith-version*
        :id               identifier
        :closed-at        closed-at
        :resolution       resolution
        :diagnostic       diagnostic))

(-> papercut/assessed-record
    (string &key (:verdict (member :improved :worse :unchanged :too-early)) (:note string)
                 (:assessed-at timestamp) (:diagnostic (option string)))
    list)
(defun papercut/assessed-record (identifier &key verdict note assessed-at diagnostic)
  "Return one portable effectiveness assessment record for IDENTIFIER."
  (list :papercut-assessed
        :version *papercut-format-version*
        :autolith-version *autolith-version*
        :id               identifier
        :assessed-at      assessed-at
        :verdict          verdict
        :note             note
        :diagnostic       diagnostic))

(-> papercut/validate-assessed-record (pathname list) list)
(defun papercut/validate-assessed-record (pathname record)
  "Validate assessment RECORD from PATHNAME and return its replay values."
  (let ((version     (getf (rest record) :version))
        (release     (getf (rest record) :autolith-version))
        (identifier  (getf (rest record) :id))
        (assessed-at (getf (rest record) :assessed-at))
        (verdict     (getf (rest record) :verdict))
        (note        (getf (rest record) :note)))
    (unless (and (eql version *papercut-format-version*)
                 (typep release '(option non-empty-string))
                 (non-empty-string-p identifier)
                 (typep assessed-at 'timestamp)
                 (member verdict '(:improved :worse :unchanged :too-early)))
      (error 'papercut-error
             :message    "A papercut assessment record has invalid metadata."
             :pathname   pathname
             :identifier (and (stringp identifier) identifier)))
    (handler-case
        (papercut/validate-text
         note "assessment note" *papercut-assessment-note-limit*)
      (papercut-error (condition)
        (error 'papercut-error
               :message    (autolith-error-message condition)
               :pathname   pathname
               :identifier identifier)))
    (list identifier verdict note assessed-at release)))

(-> papercut/validate-closed-record (pathname list) string)
(defun papercut/validate-closed-record (pathname record)
  "Validate closure RECORD from PATHNAME and return its identifier."
  (let ((version    (getf (rest record) :version))
        (identifier (getf (rest record) :id))
        (closed-at  (getf (rest record) :closed-at))
        (resolution (getf (rest record) :resolution)))
    (unless (and (eql version *papercut-format-version*)
                 (typep (getf (rest record) :autolith-version) '(option non-empty-string))
                 (non-empty-string-p identifier)
                 (typep closed-at 'timestamp))
      (error 'papercut-error
             :message    "A papercut closure record has invalid metadata."
             :pathname   pathname
             :identifier (and (stringp identifier) identifier)))
    (handler-case
        (papercut/validate-text
         resolution "closure resolution" *papercut-resolution-limit*)
      (papercut-error (condition)
        (error 'papercut-error
               :message    (autolith-error-message condition)
               :pathname   pathname
               :identifier identifier)))
    identifier))

(-> papercut/record->papercut (pathname list) papercut)
(defun papercut/record->papercut (pathname record)
  "Validate and convert one portable papercut RECORD from PATHNAME."
  (let ((version             (getf (rest record) :version))
        (identifier          (getf (rest record) :id))
        (reported-at         (getf (rest record) :reported-at))
        (workspace           (getf (rest record) :workspace))
        (title               (getf (rest record) :title))
        (content             (getf (rest record) :content))
        (metadata            (getf (rest record) :metadata))
        (source-conversation (getf (rest record) :source-conversation)))
    (unless (and (eql version *papercut-format-version*)
                 (non-empty-string-p identifier)
                 (typep reported-at 'timestamp)
                 (non-empty-string-p workspace)
                 (typep (getf (rest record) :issue-kind) 'papercut-issue-kind)
                 (typep (getf (rest record) :tool) '(option non-empty-string))
                 (papercut/metadata-p metadata)
                 (or (null (getf (rest record) :telemetry-id))
                     (telemetry/report-id-p (getf (rest record) :telemetry-id)))
                 (or (null source-conversation)
                     (non-empty-string-p source-conversation)))
      (error 'papercut-error
             :message    "A persistent papercut record has invalid metadata."
             :pathname   pathname
             :identifier (and (stringp identifier) identifier)))
    (handler-case
        (make-instance 'papercut
                       :identifier          identifier
                       :reported-at         reported-at
                       :workspace           workspace
                       :title               (papercut/validate-text
                                             title "title" *papercut-title-limit*)
                       :content             (papercut/validate-text
                                             content "content" *papercut-content-limit*)
                       :diagnostic          (telemetry-diagnostic-text (getf (rest record) :diagnostic))
                       :issue-kind          (getf (rest record) :issue-kind)
                       :tool                (getf (rest record) :tool)
                       :metadata            metadata
                       :telemetry-id        (getf (rest record) :telemetry-id)
                       :source-conversation source-conversation)
      (papercut-error (condition)
        (error 'papercut-error
               :message    (autolith-error-message condition)
               :pathname   pathname
               :identifier identifier)))))


;;;; -- Readable Log --

(-> papercut/store (configuration) sexp-store:log-store)
(defun papercut/store (configuration)
  "Describe papercut paths and lifecycle validation for the transaction store."
  (let ((pathname (configuration-papercut-path configuration)))
    (make-instance
     'sexp-store:log-store
     :pathname      pathname
     :lock-pathname (readable-state-lock-pathname pathname "papercuts.lock")
     :header        (list :papercuts :version *papercut-format-version*)
     :header-validator
     (lambda (form)
       (sexp-store:record-check form :tag ':papercuts
                               :versions  (list *papercut-format-version*)))
     :validator     (lambda (form) (keywordp (first form)))
     :initial-state (lambda () (cons (make-hash-table :test #'equal)
                                     (make-hash-table :test #'equal)))
     :reducer       (lambda (state record)
                      (papercut/reduce-record pathname state record))
     :finalizer     #'identity)))

(-> papercut/reduce-record (pathname cons list) cons)
(defun papercut/reduce-record (pathname state record)
  "Apply one report, assessment, or closure to private lifecycle STATE."
  (let ((seen   (first state))
        (active (rest state)))
    (case (first record)
      (:papercut-telemetry
       (let* ((properties (rest record))
              (papercut   (gethash (getf properties :id) active))
              (identifier (getf properties :telemetry-id)))
         (unless (and papercut (eql (getf properties :version) *papercut-format-version*)
                      (telemetry/report-id-p identifier)
                      (null (papercut-telemetry-id papercut)))
           (error 'papercut-error :message "Invalid papercut telemetry identity annotation."
                                 :pathname pathname :identifier nil))
         (setf (papercut-telemetry-id papercut) identifier)))
      (:papercut
       (let* ((papercut   (papercut/record->papercut pathname record))
              (identifier (papercut-identifier papercut)))
         (when (gethash identifier seen)
           (error 'papercut-error
                  :message    (format nil
                                      "Persistent papercut identifier ~A occurs more than once."
                                      identifier)
                  :pathname   pathname
                  :identifier identifier))
         (setf (gethash identifier seen) t
               (gethash identifier active) papercut)))
      (:papercut-assessed
       (destructuring-bind (identifier verdict note assessed-at release)
           (papercut/validate-assessed-record pathname record)
         (let ((papercut (gethash identifier active)))
           (unless papercut
             (error 'papercut-error
                    :message    (format nil
                                        "Papercut assessment references inactive or unknown identifier ~A."
                                        identifier)
                    :pathname   pathname
                    :identifier identifier))
           (setf (papercut-assessment-verdict papercut) verdict
                 (papercut-assessment-note papercut) note
                 (papercut-assessment-version papercut) release
                 (papercut-assessed-at papercut) assessed-at))))
      (:papercut-closed
       (let ((identifier (papercut/validate-closed-record pathname record)))
         (unless (gethash identifier seen)
           (error 'papercut-error
                  :message    (format nil "Papercut closure references unknown identifier ~A."
                                      identifier)
                  :pathname   pathname
                  :identifier identifier))
         (unless (gethash identifier active)
           (error 'papercut-error
                  :message    (format nil "Papercut identifier ~A is closed more than once."
                                      identifier)
                  :pathname   pathname
                  :identifier identifier))
         (when (member (papercut-assessment-verdict (gethash identifier active))
                       '(:worse :unchanged :too-early))
           (error 'papercut-error
                  :message    (format nil
                                      "Papercut ~A closure conflicts with its latest ~A assessment."
                                      identifier
                                      (papercut-assessment-verdict (gethash identifier active)))
                  :pathname   pathname
                  :identifier identifier))
         (remhash identifier active)))
      (otherwise
       (error 'papercut-error
              :message    (format nil "Unsupported persistent papercut record ~S."
                                  (first record))
              :pathname   pathname
              :identifier nil)))
    state))

(-> papercut/sort-active (cons) list)
(defun papercut/sort-active (state)
  "Return active reports in deterministic newest-first presentation order."
  (let* ((reports     (loop for report being the hash-values of (rest state) collect report))
         (identifiers (mapcar #'papercut-identifier reports)))
    (dolist (report reports)
      (setf (papercut-reference report)
            (identifier-reference (papercut-identifier report) identifiers
                                  :minimum-length *papercut-short-identifier-length*)))
    (sort reports
          (lambda (left right)
            (or (> (papercut-reported-at left) (papercut-reported-at right))
                (and (= (papercut-reported-at left) (papercut-reported-at right))
                     (string< (papercut-identifier left)
                              (papercut-identifier right))))))))

(-> papercut/transact (configuration function) t)
(defun papercut/transact (configuration update)
  "Apply UPDATE through the store, translating storage failures for callers."
  (handler-case
      (sexp-store:store-transact
       (papercut/store configuration)
       (lambda (state)
         (let ((*papercut-seen-identifiers* (first state)))
           (funcall update (papercut/sort-active state)))))
    (sexp-store:store-error (cause)
      (error 'papercut-error
             :message    (sexp-store:store-error-message cause)
             :pathname   (sexp-store:store-error-pathname cause)
             :identifier nil))))


;;;; -- Selection and Mutation --

(-> papercut/workspace (configuration) non-empty-string)
(defun papercut/workspace (configuration)
  "Return CONFIGURATION's current workspace identity used by papercut records."
  (namestring (config :working-directory configuration)))

(-> papercut/workspace-reports (configuration list) list)
(defun papercut/workspace-reports (configuration active)
  "Select current-workspace reports from ACTIVE transaction state."
  (let ((workspace (papercut/workspace configuration)))
    (remove-if-not
     (lambda (papercut)
       (string= workspace (papercut-workspace papercut)))
     active)))

(-> papercut-list (configuration) list)
(defun papercut-list (configuration)
  "Return papercuts reported in CONFIGURATION's current workspace, newest first."
  (with-lock-held (*papercut-lock*)
    (papercut/transact
     configuration
     (lambda (active)
       (values nil (papercut/workspace-reports configuration active) nil)))))

(-> papercut-find (configuration string) (option papercut))
(defun papercut-find (configuration identifier)
  "Return the exact or uniquely prefixed active workspace papercut."
  (identifier-select identifier (papercut-list configuration)
                     :key #'papercut-identifier))

(-> papercut-repair-context (configuration string) list)
(defun papercut-repair-context (configuration identifier)
  "Validate an exact active incident and persist its consented telemetry identity."
  (with-lock-held (*papercut-lock*)
    (papercut/transact
     configuration
     (lambda (active)
       (let ((papercut (find identifier (papercut/workspace-reports configuration active)
                            :key #'papercut-identifier :test #'equal)))
         (unless papercut
           (error 'papercut-error :message   "No active incident has the supplied exact identifier."
                                 :pathname   (configuration-papercut-path configuration)
                                 :identifier identifier))
         (values (papercut/telemetry-record papercut)
                 (list :incident-id (papercut-telemetry-id papercut)
                       :tool        (telemetry/tool (papercut-tool papercut))
                       :issue-kind  (papercut-issue-kind papercut))))))))

(-> papercut-resolve
    (configuration string)
    (values (option papercut) (member :missing :ambiguous :found) list))
(defun papercut-resolve (configuration identifier)
  "Resolve an exact or unique identifier prefix in the current workspace.

The second value is :FOUND, :MISSING, or :AMBIGUOUS. The third value contains
matching reports for :AMBIGUOUS."
  (handler-case
      (let ((papercut (papercut-find configuration identifier)))
        (values papercut (if papercut ':found ':missing) nil))
    (identifier-ambiguity ()
      (values nil ':ambiguous
              (remove-if-not
               (lambda (papercut)
                 (uiop:string-prefix-p identifier (papercut-identifier papercut)))
               (papercut-list configuration))))))

(-> papercut/tokens (string) list)
(defun papercut/tokens (text)
  "Return TEXT's distinct lowercase words of three or more characters.

Words keep inner dots, slashes, colons, hyphens, and underscores, so tool and
symbol names such as lisp.source survive, while surrounding punctuation drops."
  (let ((tokens nil)
        (start  nil))
    (flet ((flush (end)
             (when start
               (let ((word (string-trim "-_./:"
                                        (string-downcase (subseq text start end)))))
                 (when (>= (length word) 3)
                   (pushnew word tokens :test #'string=)))
               (setf start nil))))
      (loop for index from 0 below (length text)
            for character = (char text index)
            do (if (or (alphanumericp character)
                       (find character "-_./:"))
                   (unless start
                     (setf start index))
                   (flush index))
            finally (flush (length text))))
    tokens))

(-> papercut/similarity (list list) rational)
(defun papercut/similarity (left right)
  "Return the Jaccard similarity of word lists LEFT and RIGHT, from 0 to 1."
  (let ((union (union left right :test #'string=)))
    (if (null union)
        0
        (/ (length (intersection left right :test #'string=))
           (length union)))))

(-> papercut/same-words-p (list list) boolean)
(defun papercut/same-words-p (left right)
  "Return true when word lists LEFT and RIGHT hold the same words."
  (and (subsetp left right :test #'string=)
       (subsetp right left :test #'string=)))

(-> papercut/duplicate
    (configuration list
     &key (:title non-empty-string) (:content non-empty-string)
          (:source-conversation (option string)) (:now integer))
    (option papercut))
(defun papercut/duplicate (configuration active &key title content source-conversation now)
  "Return the recent active report of this workspace that TITLE and CONTENT repeat.

A report repeats another filed within *PAPERCUT-DUPLICATE-WINDOW-SECONDS* when
their titles hold the same words, or when the words of title and body together
overlap at *PAPERCUT-DUPLICATE-SIMILARITY* or more. A report from
SOURCE-CONVERSATION filed within *PAPERCUT-DUPLICATE-SESSION-WINDOW-SECONDS*
only needs *PAPERCUT-DUPLICATE-SESSION-SIMILARITY*. The closest match wins."
  (let ((title-words (papercut/tokens title))
        (words       (union (papercut/tokens title) (papercut/tokens content)
                            :test #'string=))
        (best        nil)
        (best-score  0))
    (dolist (papercut (papercut/workspace-reports configuration active) best)
      (let ((age (abs (- now (papercut-reported-at papercut)))))
        (when (<= age *papercut-duplicate-window-seconds*)
          (let* ((other-title-words (papercut/tokens (papercut-title papercut)))
                 (other-words       (union other-title-words
                                           (papercut/tokens (papercut-content papercut))
                                           :test #'string=))
                 (score             (if (papercut/same-words-p title-words other-title-words)
                                        1
                                        (papercut/similarity words other-words)))
                 (threshold
                   (if (and source-conversation
                            (equal source-conversation
                                   (papercut-source-conversation papercut))
                            (<= age *papercut-duplicate-session-window-seconds*))
                       *papercut-duplicate-session-similarity*
                       *papercut-duplicate-similarity*)))
            (when (and (>= score threshold)
                       (> score best-score))
              (setf best papercut
                    best-score score))))))))

(-> papercut/report-unlocked
    (configuration &key (:title non-empty-string) (:content non-empty-string)
                        (:diagnostic (option string))
                        (:source-conversation (option string))
                        (:issue-kind papercut-issue-kind) (:tool (option string))
                        (:metadata list)
                        (:active list))
    (values list list boolean))
(defun papercut/report-unlocked
    (configuration &key title content diagnostic source-conversation (issue-kind ':other) tool metadata active)
  "Return the records to append and (PAPERCUT DUPLICATE-P) for a report.

When the report repeats an ACTIVE papercut, persist any newly consented telemetry
identity and return that existing papercut with DUPLICATE-P true."
  (let* ((now       (funcall *papercut-clock*))
         (duplicate (papercut/duplicate configuration
                                         (remove-if-not
                                          (lambda (item)
                                            (and (eq (papercut-issue-kind item) issue-kind)
                                               (equal (papercut-tool item) tool)))
                                          active)
                                         :title               title
                                         :content             content
                                         :source-conversation source-conversation
                                         :now                 now)))
    (if duplicate
        (let ((records (papercut/telemetry-record duplicate)))
          (values records (list duplicate t) (not (null records))))
        (let ((papercut
                (make-instance
                 'papercut
                 :identifier          (make-user-identifier
                                       :occupied-p (lambda (identifier)
                                                     (and *papercut-seen-identifiers*
                                                          (gethash identifier *papercut-seen-identifiers*))))
                 :reported-at         now
                 :workspace           (papercut/workspace configuration)
                 :title               title
                 :content             content
                 :diagnostic          diagnostic
                 :issue-kind          (papercut/issue-kind issue-kind)
                 :tool                tool
                 :metadata            metadata
                 :telemetry-id        (telemetry-new-report-id)
                 :source-conversation source-conversation)))
          (values (list (papercut/record papercut)) (list papercut nil) t)))))

(-> papercut-report
    (configuration &key (:title string) (:content string)
                   (:diagnostic (option string))
                   (:issue-kind papercut-issue-kind) (:tool (option string))
                   (:job-ids list) (:execution-ids list) (:inference-trace-ids list)
                   (:source-conversation (option string)))
    (values papercut boolean))
(defun papercut-report (configuration &key title content diagnostic source-conversation (issue-kind ':other)
                                        tool job-ids execution-ids inference-trace-ids)
  "Record one new user-visible report about a problem in the current workspace.

Return the recorded papercut and NIL, or, when the report repeats an active
papercut of the workspace, that existing papercut and T. A duplicate may append
its first consented telemetry identity without recording another report."
  (let ((validated-title
          (papercut/validate-text title "title" *papercut-title-limit*))
        (validated-content
          (papercut/validate-text content "content" *papercut-content-limit*))
        (metadata (papercut/report-metadata job-ids execution-ids inference-trace-ids)))
    (when (and tool (not (non-empty-string-p tool)))
      (error 'papercut-error :message "The affected tool must have a non-empty name."
                             :pathname (configuration-papercut-path configuration) :identifier nil))
    (setf diagnostic (telemetry-diagnostic-text diagnostic))
    (unless (or (null source-conversation)
                (non-empty-string-p source-conversation))
      (error 'papercut-error
             :message    "Papercut source conversation must be a non-empty string."
             :pathname   (configuration-papercut-path configuration)
             :identifier nil))
    (destructuring-bind (papercut duplicate-p)
        (with-lock-held (*papercut-lock*)
          (papercut/transact
           configuration
           (lambda (active)
             (papercut/report-unlocked
              configuration :title validated-title :content validated-content
                            :diagnostic          diagnostic
                            :issue-kind issue-kind :tool tool
                            :metadata            metadata
                            :source-conversation source-conversation
                            :active              active))))
      (papercut/note-report papercut duplicate-p)
      (values papercut duplicate-p))))

(-> papercut/assess-unlocked
    (configuration non-empty-string
     &key (:active list) (:verdict (member :improved :worse :unchanged :too-early))
          (:note non-empty-string) (:diagnostic (option string)))
    (values list papercut boolean))
(defun papercut/assess-unlocked (configuration identifier &key active verdict note diagnostic)
  "Return the assessment event and its updated report from private state."
  (let ((papercut
          (identifier-select identifier
                             (papercut/workspace-reports configuration active)
                             :key #'papercut-identifier))
        (assessed-at (get-universal-time)))
    (unless papercut
      (error 'papercut-error
             :message    (format nil
                                 "No active papercut ~A exists in this workspace."
                                 identifier)
             :pathname   (configuration-papercut-path configuration)
             :identifier identifier))
    (setf (papercut-assessment-verdict papercut) verdict
          (papercut-assessment-note papercut) note
          (papercut-assessment-version papercut) *autolith-version*
          (papercut-assessed-at papercut) assessed-at)
    (values
     (append (papercut/telemetry-record papercut)
            (list (papercut/assessed-record (papercut-identifier papercut)
                                            :verdict     verdict
                                            :note        note
                                            :assessed-at assessed-at
                                            :diagnostic  diagnostic)))
     papercut t)))

(-> papercut/mark-closed-unlocked
    (configuration non-empty-string non-empty-string &key (:active list) (:diagnostic (option string)))
    (values list papercut boolean))
(defun papercut/mark-closed-unlocked
    (configuration identifier resolution &key active diagnostic)
  "Return a closure event after checking the workspace and assessment policy."
  (let ((papercut
          (identifier-select identifier
                             (papercut/workspace-reports configuration active)
                             :key #'papercut-identifier)))
    (unless papercut
      (error 'papercut-error
             :message    (format nil
                                 "No active papercut ~A exists in this workspace."
                                 identifier)
             :pathname   (configuration-papercut-path configuration)
             :identifier identifier))
    (when (member (papercut-assessment-verdict papercut)
                  '(:worse :unchanged :too-early))
      (error 'papercut-error
             :message    (format nil
                                 "Papercut ~A cannot be closed while its latest assessment is ~A."
                                 identifier
                                 (papercut-assessment-verdict papercut))
             :pathname   (configuration-papercut-path configuration)
             :identifier identifier))
    (values
     (append (papercut/telemetry-record papercut)
            (list (papercut/closed-record (papercut-identifier papercut) resolution (get-universal-time) :diagnostic diagnostic)))
     papercut t)))

(-> papercut-mark-closed (configuration string &key (:resolution string) (:diagnostic (option string))) papercut)
(defun papercut-mark-closed (configuration identifier &key resolution diagnostic)
  "Close active papercut IDENTIFIER with a durable RESOLUTION and return it."
  (setf diagnostic (telemetry-diagnostic-text diagnostic))
  (unless (non-empty-string-p identifier)
    (error 'papercut-error
           :message    "Papercut identifier must be a non-empty string."
           :pathname   (configuration-papercut-path configuration)
           :identifier nil))
  (let ((validated-resolution
          (papercut/validate-text
           resolution "closure resolution" *papercut-resolution-limit*)))
    (let ((papercut
            (with-lock-held (*papercut-lock*)
              (papercut/transact
               configuration
               (lambda (active)
                 (papercut/mark-closed-unlocked
                  configuration identifier validated-resolution :active active :diagnostic diagnostic))))))
      (papercut/note-repair papercut ':closed diagnostic)
      papercut)))


;;;; -- Presentation Values --

(-> papercut/incident-fields (papercut &key (:summary-p boolean)) list)
(defun papercut/incident-fields (papercut &key summary-p)
  "Return labelled incident fields. Omit local evidence and build details for summaries."
  (let ((metadata (papercut-metadata papercut)))
    (append
     (list (list "Autolith version" (or (getf metadata :autolith-version) "unknown"))
           (list "tool" (or (papercut-tool papercut) "unknown"))
           (list "issue kind" (string-downcase (papercut-issue-kind papercut))))
     (unless summary-p
       (list (list "workspace" (papercut-workspace papercut))
             (list "source conversation" (or (papercut-source-conversation papercut) "unknown"))
             (list "source commit" (or (getf metadata :source-commit) "unknown"))
             (list "private image commit" (or (getf metadata :image-commit "unknown") "none"))
             (list "OS" (format nil "~A~@[ ~A~]" (or (getf metadata :os) "unknown") (getf metadata :os-version)))
             (list "architecture" (or (getf metadata :architecture) "unknown"))
             (list "Lisp" (format nil "~A~@[ ~A~]" (or (getf metadata :lisp) "unknown") (getf metadata :lisp-version)))))
     (unless summary-p
       (loop for (field label) in '((:job-ids "job IDs")
                                    (:execution-ids "execution IDs")
                                    (:inference-trace-ids "inference trace IDs"))
             for identifiers = (getf metadata field)
             when identifiers
               collect (list label (format nil "~{~A~^, ~}" identifiers)))))))

(-> papercut/assessment-fields (papercut integer) list)
(defun papercut/assessment-fields (papercut note-limit)
  "Return the latest assessment fields with NOTE-LIMIT applied to the note."
  (if (papercut-assessment-verdict papercut)
      (list (list "assessment" (string-downcase (papercut-assessment-verdict papercut)))
            (list "assessed" (format-utc-timestamp (papercut-assessed-at papercut)))
            (list "assessed on Autolith" (or (papercut-assessment-version papercut) "unknown"))
            (list "assessment note" (single-line-excerpt (papercut-assessment-note papercut) note-limit)))
      (list (list "assessment" "unassessed"))))

(-> papercut-short-identifier (papercut) string)
(defun papercut-short-identifier (papercut)
  "Return a distinguishing presentation prefix, or the full identity."
  (or (papercut-reference papercut) (papercut-identifier papercut)))

(-> papercut-call-source (papercut) string)
(defun papercut-call-source (papercut)
  "Return the canonical Lisp call that opens PAPERCUT."
  (format nil "(papercut ~S)" (papercut-short-identifier papercut)))
