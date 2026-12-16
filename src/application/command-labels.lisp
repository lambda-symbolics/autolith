(in-package #:autolith)

(-> terminal-completion-label (list) string)
(defun terminal-completion-label (entry)
  "Return completion ENTRY's display name including its argument hint."
  (let ((argument (getf entry :argument)))
    (if argument
        (format nil "~A ~A" (getf entry :name) argument)
        (getf entry :name))))

(-> terminal-ui--job-cancel-text (string) string)
(defun terminal-ui--job-cancel-text (identifier)
  "Return a portable job.cancel call for IDENTIFIER, independent of printer bindings."
  (with-standard-io-syntax
    (let ((*print-readably* nil))
      (format nil "(job.cancel :id ~S)" identifier))))

(-> terminal-ui--job-cancel-widget (list t) list)
(defun terminal-ui--job-cancel-widget (spans identifier)
  "Highlight fully visible cancellation calls and insert the complete quoted call."
  (let ((text (and (stringp identifier) (terminal-ui--job-cancel-text identifier))))
    (if (null text)
        spans
        (loop for span in spans
              for content = (and (not (termdown:widget-p span)) (terminal-span-text span))
              for position = (and content (search text content :from-end t))
              if (and position (= (+ position (length text)) (length content)))
                append
                (cons
                 (terminal-span (terminal-span-style span) (subseq content 0 position))
                 (let ((action (list ':insert text)))
                   (mapcar (lambda (token)
                             (termdown:make-widget (terminal-span-style token)
                                                  (terminal-span-text token)
                                                  action))
                           (or (syntax--highlight-spans
                                text :language *application-common-lisp-language*)
                               (list (terminal-span ':code text))))))
              else
                collect span))))
