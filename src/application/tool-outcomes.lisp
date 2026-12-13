(in-package #:autolith)

;;;; -- Fullscreen Tool Outcomes --

(-> application--tool-outcome-key (transcript-presenter keyword t) (option list))
(defun application--tool-outcome-key (application kind identifier)
  "Scope IDENTIFIER to its conversation. Channel call identifiers already include their scope."
  (when (or (non-empty-string-p identifier) (consp identifier))
    (list kind (when (typep application 'application)
                 (conversation-identifier (application-conversation application)))
          identifier)))

(-> application--entry-body (list) list)
(defun application--entry-body (entry)
  "Return ENTRY from its first body newline, preserving styled widgets."
  (nth-value 1 (termdown:split-first-line entry)))

(-> application--tool-outcome-body (transcript-presenter list) list)
(defun application--tool-outcome-body (application rows)
  "Indent styled outcome ROWS beneath the original invocation."
  (loop for row in rows
        append (cons (terminal-span ':plain (string #\Newline))
                     (application--tool-row-spans application row))))

(-> application--tool-result-outcome
    (transcript-presenter list list &key (:metadata-only-p boolean)) (option list))
(defun application--tool-result-outcome (application record entry &key metadata-only-p)
  "Describe RECORD's outcome, omitting formatted body work when METADATA-ONLY-P."
  (let* ((properties (rest record))
         (call-key   (application--tool-outcome-key
                      application ':call (getf properties :call-id)))
         (handoff    (application--tool-execution-handoff record))
         (job        (getf (rest handoff) :job))
         (state      (cond
                       (handoff
                        ':pending)
                       ((member (getf properties :status) '(:error :mechanics))
                        ':failure)
                       (t
                        ':success))))
    (when call-key
      (list :kind                   ':result
            :call-key               call-key
            :job-key                (application--tool-outcome-key application ':job (getf job :id))
            :state                  state
            :retain-output-p        (not (null entry))
            :shell-command-denial-p (and (eq state ':failure)
                                         (equal (getf properties :tool) "shell.run")
                                         (equal (getf properties :details)
                                                (list :shell-command-denial (getf properties :output))))
            :entry-transform        (when (and (eq state ':failure)
                                               (equal (getf properties :tool) "resource.edit"))
                                      #'application--resource-edit-failure-entry)
            :handoff                (and handoff (application--tool-execution-handoff-annotation handoff))
            :body                   (unless (or metadata-only-p handoff)
                                      (cond
                                        ((and (eq state ':success) entry
                                              (typep (application--find-tool application (getf properties :tool))
                                                     'papercut-report-tool))
                                         ;; Prominent notices, such as papercut reports, retain their heading.
                                         (cons (terminal-span ':plain (string #\Newline)) entry))
                                        (t
                                         (application--entry-body entry))))))))

(-> application--job-completion-outcome
    (transcript-presenter list list &key (:metadata-only-p boolean)) (option list))
(defun application--job-completion-outcome (application completion entry &key metadata-only-p)
  "Associate a job notice with its invocation, optionally omitting formatted body work."
  (let* ((outcome    (getf completion :outcome))
         (job-key    (application--tool-outcome-key
                      application ':job (getf completion :job-id)))
         (state      (case outcome
                       (:success
                        ':success)
                       ((:failure :cancelled :aborted)
                        ':failure)
                       (otherwise
                        ':pending)))
         (summary    (getf completion :summary)))
    (when job-key
      (list :kind ':completion :job-key job-key :state state
            :retain-output-p (or (not (eq state ':success))
                                 (not (null (getf completion :transcript-shell))))
            :body            (unless metadata-only-p
                               (cond
                                 ((getf completion :transcript-shell)
                                  (application--entry-body entry))
                                 ((and (eq state ':failure) (non-empty-string-p summary))
                                  (application--tool-outcome-body
                                   application
                                   (application--failure-result-rows summary)))
                                 ((eq state ':pending)
                                  (cons (terminal-span ':plain (string #\Newline)) entry))))))))

(-> application--record-tool-outcome-basic
    (transcript-presenter list list &key (:item t) (:metadata-only-p boolean)) (option list))
(defun application--record-tool-outcome-basic
    (application record entry &key (item nil item-supplied-p) metadata-only-p)
  "Extract RECORD's identity and lifecycle state, reusing decoded provider ITEM.

METADATA-ONLY-P suppresses formatted outcome bodies during history selection."
  (case (first record)
    ((:provider-item :tool-call)
     (let* ((native-p (eq (first record) ':tool-call))
            (fields   (rest record))
            (wire     (getf fields :wire-json))
            (item     (if item-supplied-p item (and wire (application--transcript-json wire))))
            (id       (if native-p (getf fields :call-id)
                          (and (function-call-item-p item) (json-get item "call_id"))))
            (name     (if native-p (getf fields :name) (and id (function-call-canonical-name item))))
            (call-key (application--tool-outcome-key application ':call id)))
       (when (and call-key (not (equal name "web_search")))
         (let* ((tool     (application--find-tool application name))
                (source-p (typep tool 'lisp-source-input)))
           (append
            (list :kind ':call :call-key call-key :state ':pending :expandable-input-p source-p)
            (when (and source-p (not metadata-only-p))
              (let* ((call                              (if native-p fields (application--provider-call item)))
                     (*application-tool-call-invocation* (application--tool-call-invocation call)))
                (list :source-input
                      (application--lisp-input-description application call (tool-source-argument tool))))))))))
    (:tool-result
     (application--tool-result-outcome application record entry :metadata-only-p metadata-only-p))
    ((:message :job-completion)
     (let ((completion (if (eq (first record) ':job-completion)
                           (rest record)
                           (getf (rest record) :job-completion))))
       (when completion
         (application--job-completion-outcome application completion entry :metadata-only-p metadata-only-p))))))

(-> application--associate-tool-outcomes (list) list)
(defun application--associate-tool-outcomes (presentations)
  "Associate chronological PRESENTATIONS without reading conversation history."
  (let ((calls (make-hash-table :test #'equal))
        (jobs  (make-hash-table :test #'equal)))
    (dolist (presentation presentations)
      (let* ((metadata (third presentation))
             (call-key (getf metadata :call-key))
             (job-key  (getf metadata :job-key)))
        (case (getf metadata :kind)
          (:call
           (setf (gethash call-key calls) presentation))
          ((:result :annotation)
           (let ((origin (gethash call-key calls)))
             (setf (getf (third presentation) :origin) origin)
             (when (and origin job-key)
               (setf (gethash job-key jobs) origin))))
          (:completion
           (setf (getf (third presentation) :origin) (gethash job-key jobs)))))))
  presentations)

(-> application--record-tool-outcome (transcript-presenter list list) (option list))
(defun application--record-tool-outcome (application record entry)
  "Retain the logical outcome source alongside its current fullscreen metadata."
  (let ((metadata (application--record-tool-outcome-basic application record entry)))
    (when (and entry (getf metadata :retain-output-p)
               (terminal-ui-fullscreen-p (application-ui application)))
      (let ((layout (application--record-layout application record)))
        (setf (getf metadata :body-source-characters) (application--record-source-weight record)
              (getf metadata :body-layout)
              (lambda (columns)
                (let ((entry (funcall layout columns)))
                  (getf (application--record-tool-outcome-basic application record entry) :body))))))
    metadata))
