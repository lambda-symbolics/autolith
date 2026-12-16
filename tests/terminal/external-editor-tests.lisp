(in-package #:autolith)

;;;; -- External Draft Editing --

(-> test-terminal-external-editor () null)
(defun test-terminal-external-editor ()
  "Test that local editing restores drafts, terminal ownership and temporary files on every outcome."
  (dolist (hosted-p '(nil t))
    (dolist (case '(("visual --wait" "fallback" :success)
                    (" " "editor --wait" :success)
                    (nil nil :missing)
                    ("editor" nil :nonzero)
                    ("editor" nil :launch-error)
                    ("editor" nil :read-error)))
      (destructuring-bind (visual fallback outcome) case
        (with-test-environment (("VISUAL" visual) ("EDITOR" fallback))
          (let* ((terminal       (make-instance 'recording-terminal :columns 80 :rows 24))
                 (screen         (and hosted-p (world-terminal-screen-create :terminal terminal)))
                 (ui             (terminal-ui-create :terminal (if screen (pane-terminal-create screen) terminal)))
                 (original       (format nil "original~%draft"))
                 (edited         (format nil "edited~%λ draft"))
                 (directory      nil)
                 (calls          0)
                 (make-directory (symbol-function 'platform-make-temporary-directory)))
            (unwind-protect
                 (progn
                   (terminal-start terminal)
                   (with-terminal-ui (active ui)
                     (terminal-ui-set-input active original)
                     (test-call-with-function-replacements
                      (list
                       (list 'platform-make-temporary-directory
                             (lambda (platform root prefix)
                               (setf directory (funcall make-directory platform root prefix))))
                       (list 'uiop:run-program
                             (lambda (command &rest options)
                               (incf calls)
                               (let ((pathname (merge-pathnames "draft.txt" directory)))
                                 (test-assert
                                  (string= command
                                           (format nil "~A ~A"
                                                   (if (non-empty-string-p visual) visual fallback)
                                                   (uiop:escape-shell-token (uiop:native-namestring pathname))))
                                  "The editor command retains arguments and has a quoted draft pathname.")
                                 (test-assert
                                  (and (eq (getf options :input) ':interactive)
                                       (eq (getf options :output) ':interactive)
                                       (eq (getf options :error-output) ':interactive)
                                       (not (terminal-started-p terminal))
                                       (not (fullscreen-terminal-ui-active-p active))
                                       (or (null screen) (not (world-terminal-screen-active-p screen))))
                                  "The editor owns the physical input and screen during execution.")
                                 (test-assert (string= original (uiop:read-file-string pathname))
                                              "The complete original draft is written before launching the editor.")
                                 (if (eq outcome ':launch-error)
                                     (error 'terminal-error :operation ':external-editor :message "Launch failed.")
                                     (with-open-file (stream pathname :direction ':output :if-exists ':supersede
                                                                     :external-format ':utf-8)
                                       (write-string edited stream)))
                                 (when (eq outcome ':read-error)
                                   (delete-file pathname))
                                 (values nil nil (if (eq outcome ':nonzero) 7 0))))))
                      (lambda ()
                        (terminal-ui-dispatch-event active nil ':edit-external)))
                     (test-assert (= calls (if (eq outcome ':missing) 0 1))
                                  "An editor is launched only if a command is configured.")
                     (test-assert (string= (line-editor-text (terminal-ui-editor active))
                                           (if (eq outcome ':success) edited original))
                                  "Successful edits return to the composer and failures preserve the original draft.")
                     (test-assert (and (terminal-started-p terminal)
                                       (fullscreen-terminal-ui-active-p active)
                                       (or (null screen) (world-terminal-screen-active-p screen)))
                                  "The physical terminal and full screen are restored after editing.")
                     (test-assert (if (eq outcome ':success)
                                      (null (terminal-ui-notice active))
                                      (non-empty-string-p (terminal-ui-notice active)))
                                  "Editor failures are reported in the composer.")
                     (test-assert (or (null directory) (not (probe-file directory)))
                                  "The private draft directory is removed after editing.")))
              (when screen
                (world-terminal-screen-close screen))
              (terminal-stop terminal)))))))
  nil)

(-> test-terminal-external-editor-command () null)
(defun test-terminal-external-editor-command ()
  "Test that a real synchronous editor command accepts arguments and returns a multiline draft."
  (with-test-fixture (':posix-shell "external editor command arguments")
    (with-test-environment
        (("VISUAL" "sh -c 'printf \"%s\\n\" \"$1\" \"second line\" > \"$2\"' editor 'first line'")
         ("EDITOR" nil))
      (with-terminal-ui (ui (terminal-ui-create :terminal (make-instance 'recording-terminal :columns 80)))
        (terminal-ui-set-input ui "original")
        (terminal-ui-dispatch-event ui nil ':edit-external)
        (test-assert (string= (line-editor-text (terminal-ui-editor ui)) (format nil "first line~%second line~%"))
                     "An editor command with arguments returns its multiline output without submitting it.")
        (test-assert (null (terminal-ui-notice ui)) "The editor exits successfully."))))
  nil)
