(in-package #:autolith)

;;;; -- Symbolic Session Presentation --

(-> test-symbolic-session-notices () null)
(defun test-symbolic-session-notices ()
  "Test the presentation of request-local notices through the application observer."
  (with-test-configuration (configuration)
    (let* ((terminal    (make-instance 'recording-terminal :columns 80 :styled-p t))
           (application (make-instance 'application
                                       :configuration configuration
                                       :conversation  (conversation-create configuration
                                                                           :identifier (make-identifier)))))
      (dolist (case (list (list ':related-facts '(:count 2 :facts 3) '(:notice))
                          (list ':related-facts '(:count 2 :stale 1) '(:notice :notice))
                          (list ':related-facts '(:count 2 :unverified 1) '(:notice :notice))
                          (list ':knowledge-changes '(:count 1) '(:notice))
                          (list ':plan-changes '(:count 1) '(:notice))))
        (destructuring-bind (status details styles) case
          (let (presented)
            (test-call-with-function-replacements
             (list (list 'application-present-document
                         (lambda (owner document &key transcript-p)
                           (declare (ignore owner transcript-p))
                           (setf presented (terminal-document-entry (make-instance 'transcript-presenter) document))
                           t)))
             (lambda ()
               (agent-observer-status (application-agent-observer application) status details)))
            (test-assert (and (terminal-styled-text-p presented)
                              (equal styles
                                     (loop for span in (rest presented)
                                           when (find-if #'digit-char-p (terminal-span-text span))
                                             collect (terminal-span-style span))))
                         (format nil "~A has visible semantic styles" status))
            (let ((text (string-right-trim '(#\Newline) (terminal/spans-text presented))))
              (test-assert (and (plusp (length text))
                                (not (find #\Escape text))
                                (not (find #\Newline text)))
                           "A request-local notice is one safe logical line."))
            (dolist (width '(40 80))
              (let* ((ui       (terminal-ui-create :terminal terminal))
                     (viewport (terminal-ui-viewport ui)))
                (terminal-ui-fullscreen/ensure-width ui width)
                (multiple-value-bind (text display regions) (terminal-ui/finalized-content ui presented)
                  (terminal-ui-fullscreen/append ui text display :regions regions))
                (let ((rows (loop for index below (clinedi:transcript-viewport-row-count viewport)
                                  collect (list (clinedi:transcript-viewport-row-text viewport index)
                                                (clinedi:transcript-viewport-row-display viewport index)))))
                  (test-assert (every (lambda (row) (<= (text-cell-width (first row)) width)) rows)
                               "Colored notices fit the fullscreen viewport at normal and narrow widths.")
                  (test-assert (every (lambda (row)
                                       (string= (first row) (cl-colorist:strip-ansi (second row)))) rows)
                               "Transcript reflow preserves the colored notice's visible text.")))))))))
  nil)
