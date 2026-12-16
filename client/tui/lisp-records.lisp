(in-package #:autolith)

;;;; -- Lisp Evaluation Records --

(-> application-lisp-code-spans (string) list)
(defun application-lisp-code-spans (source)
  "Return Lisp SOURCE as syntax-highlighted spans, or as plain code when it does not highlight."
  (or (syntax--highlight-spans source
                               :language              *application-common-lisp-language*
                               :rainbow-parentheses-p t)
      (list (terminal-span ':code source))))

(-> application-lisp--source-entry (string &key (:prompt string)) list)
(defun application-lisp--source-entry (source &key (prompt "* "))
  "Return exact submitted SOURCE after PROMPT as one syntax-highlighted local transcript entry."
  (append
   (list (terminal-span ':lisp-prompt prompt))
   (application-lisp-code-spans source)))

(-> application-lisp--output-spans (string &key (:header string)) list)
(defun application-lisp--output-spans (output &key (header "· output"))
  "Return captured OUTPUT as a local evaluation section below HEADER."
  (when (non-empty-string-p output)
    (append
     (list (terminal-span ':notice header)
           (terminal-span ':plain (string #\Newline))
           (terminal-span ':plain output))
     (unless (char= (char output (1- (length output))) #\Newline)
       (list (terminal-span ':plain (string #\Newline)))))))

(-> application-lisp--result-entry (transcript-presenter application-lisp-evaluation) list)
(defun application-lisp--result-entry (presenter evaluation)
  "Return the output, values, or condition of EVALUATION as terminal spans.
PRESENTER describes the tools of background handoffs."
  (append
   (application-lisp--output-spans
    (application-lisp-evaluation-output evaluation))
   (case (application-lisp-evaluation-status evaluation)
     (:ok
      (if-let ((values (application-lisp-evaluation-values evaluation)))
          (loop for value in values
                for index from 0
                for kind = (nth index (application-lisp-evaluation-value-kinds evaluation))
                append
                (append
                 (unless (zerop index)
                   (list (terminal-span ':plain (string #\Newline))))
                 (case kind
                   (:handoff
                    (application-lisp--handoff-entry presenter value))
                   (:text
                    (list (terminal-span ':success "⇒ ")
                          (terminal-span ':plain value)))
                   (otherwise
                    (cons (terminal-span ':success "⇒ ")
                          (application-lisp--value-spans value))))))
          (list (terminal-span ':success "⇒ ")
                (terminal-span ':dim "no values"))))
     (:aborted
      (append
       (list (terminal-span ':failure "! aborted"))
       (when (application-lisp-evaluation-condition evaluation)
         (list
          (terminal-span
           ':failure
           (format nil ": ~A"
                   (application-lisp-evaluation-condition evaluation)))))))
     (:error
      (list
       (terminal-span ':failure "! error: ")
       (terminal-span
        ':failure
        (or (application-lisp-evaluation-condition evaluation)
            "unknown local evaluation failure")))))))

(-> application-lisp--handoff-entry (transcript-presenter list) list)
(defun application-lisp--handoff-entry (presenter handoff)
  "Return the background job of the tool HANDOFF as the entry of a tool handoff.
HANDOFF is a plist with the :TOOL, :JOB-ID, :STATE and :REASON of the job."
  (application--tool-execution-handoff-entry
   presenter (getf handoff :tool)
   (list :tool-execution
         :handed-off-p   t
         :handoff-reason (getf handoff :reason)
         :job            (list :id (getf handoff :job-id) :state (getf handoff :state)))))

(-> application-lisp--value-spans (string) list)
(defun application-lisp--value-spans (value)
  "Highlight a rendered VALUE, including canonical Common Lisp booleans."
  (if (member value '("NIL" "T") :test #'string-equal)
      (list (terminal-span ':syntax-number value))
      (or (handler-case
              (syntax--highlight-spans value
                                       :language              *application-common-lisp-language*
                                       :rainbow-parentheses-p t)
            (error () nil))
          (list (terminal-span ':code value)))))

(-> application-lisp-value-entry (string t) list)
(defun application-lisp-value-entry (title value)
  "Return VALUE as highlighted Lisp beneath a marked TITLE."
  (cons (terminal-span ':brand (format nil "# ~A~%" title))
        (application-lisp--value-spans (application-lisp-render-value value :columns 16000))))
