(in-package #:autolith)

;;;; -- Fullscreen Tool Outcomes --

(-> application--tool-outcome-key (keyword t) (option list))
(defun application--tool-outcome-key (kind identifier)
  "Return the key of the call or job IDENTIFIER, or NIL if IDENTIFIER is missing."
  (when (or (non-empty-string-p identifier) (consp identifier))
    (list kind identifier)))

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

(-> application--tool-result-outcome (list list) (option list))
(defun application--tool-result-outcome (record entry)
  "Describe the outcome of tool result RECORD, which has the styled ENTRY."
  (let* ((properties (rest record))
         (call-key   (application--tool-outcome-key ':call (getf properties :call-id)))
         (handoff    (application--tool-execution-handoff (getf properties :details) (getf properties :status)))
         (job        (getf (rest handoff) :job))
         (state      (cond
                       (handoff
                        ':pending)
                       ((eq (getf properties :status) ':error)
                        ':failure)
                       ((eq (getf properties :status) ':none)
                        ':neutral)
                       (t
                        ':success))))
    (when call-key
      (list :kind                   ':result
            :call-key               call-key
            :job-key                (application--tool-outcome-key ':job (getf job :id))
            :state                  state
            :retain-output-p        (not (null entry))
            :shell-command-denial-p (and (eq state ':failure)
                                         (equal (getf properties :tool) "shell.run")
                                         (let ((details (getf properties :details)))
                                           (and (consp details)
                                                (eq (first details) ':shell-command-denial)
                                                (equal (second details) (getf properties :output)))))
            :entry-transform        (when (and (eq state ':failure)
                                               (equal (getf properties :tool) "resource.edit"))
                                      #'application--resource-edit-failure-entry)
            :handoff                (and handoff (application--tool-execution-handoff-annotation handoff))
            :body                   (unless handoff
                                      (cond
                                        ((and (eq state ':success) entry
                                              (eq (tool-layout (getf properties :tool) ':layout) ':papercut-report))
                                         ;; Prominent notices, such as papercut reports, retain their heading.
                                         (cons (terminal-span ':plain (string #\Newline)) entry))
                                        (t
                                         (application--entry-body entry))))))))

(-> application--job-completion-outcome (transcript-presenter list list) (option list))
(defun application--job-completion-outcome (application completion entry)
  "Associate the job notice COMPLETION, which has the styled ENTRY, with its invocation."
  (let* ((outcome (getf completion :outcome))
         (job-key (application--tool-outcome-key ':job (getf completion :job-id)))
         (state   (case outcome
                    (:success
                     ':success)
                    ((:failure :cancelled :aborted)
                     ':failure)
                    (otherwise
                     ':pending)))
         (summary (getf completion :summary)))
    (when job-key
      (list :kind ':completion :job-key job-key :state state
            :retain-output-p (or (not (eq state ':success))
                                 (not (null (getf completion :transcript-shell))))
            :body            (cond
                               ((getf completion :transcript-shell)
                                (application--entry-body entry))
                               ((and (eq state ':failure) (non-empty-string-p summary))
                                (application--tool-outcome-body
                                 application
                                 (application--failure-result-rows summary)))
                               ((eq state ':pending)
                                (cons (terminal-span ':plain (string #\Newline)) entry)))))))

(-> application--record-tool-outcome-basic (transcript-presenter list list) (option list))
(defun application--record-tool-outcome-basic (application record entry)
  "Return the outcome identity and lifecycle state of RECORD, which has the styled ENTRY."
  (case (first record)
    (:tool-call
     (let* ((call     (rest record))
            (name     (getf call :name))
            (call-key (application--tool-outcome-key ':call (getf call :call-id))))
       (when (and call-key (not (equal name "web_search")))
         (let ((source-argument (tool-layout name ':source-argument)))
           (append
            (list :kind ':call :call-key call-key :state ':pending :expandable-input-p (not (null source-argument)))
            (when source-argument
              (let ((*application-tool-call-invocation* (application--tool-call-invocation call)))
                (list :source-input
                      (application--lisp-input-description application call source-argument)))))))))
    (:tool-result
     (application--tool-result-outcome record entry))
    (:job-completion
     (application--job-completion-outcome application (rest record) entry))))

(-> application--record-tool-outcome (transcript-presenter list list) (option list))
(defun application--record-tool-outcome (application record entry)
  "Retain the logical outcome source alongside its current fullscreen metadata."
  (let ((metadata (application--record-tool-outcome-basic application record entry)))
    (when (and entry (getf metadata :retain-output-p))
      (let ((layout (application--record-layout application record)))
        (setf (getf metadata :body-source-characters) (application--record-source-weight record)
              (getf metadata :body-layout)
              (lambda (columns)
                (let ((entry (funcall layout columns)))
                  (getf (application--record-tool-outcome-basic application record entry) :body))))))
    metadata))
