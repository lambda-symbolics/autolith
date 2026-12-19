(in-package #:autolith)

;;;; -- External Draft Editing --

(defgeneric terminal-call-with-editor (terminal function)
  (:documentation "Call FUNCTION with the local terminal input restored for an external editor."))

(defmethod terminal-call-with-editor ((terminal terminal) function)
  "Restore ordinary input for FUNCTION and restart TERMINAL afterwards."
  (let ((started-p (terminal-started-p terminal)))
    (unwind-protect
         (progn
           (terminal-stop terminal)
           (funcall function))
      (when started-p
        (terminal-start terminal)))))

(-> terminal-ui-edit-externally (terminal-ui) null)
(defun terminal-ui-edit-externally (ui)
  "Edit the draft with VISUAL or EDITOR and restore it to the composer without submitting it."
  (handler-case
      (with-terminal-ui-locked (ui)
        (let* ((command (find-if #'non-empty-string-p
                                 (list (uiop:getenv "VISUAL") (uiop:getenv "EDITOR"))))
               (editor  (terminal-ui-editor ui)))
          (unless command
            (error 'terminal-error
                   :operation ':external-editor
                   :message   "Set VISUAL or EDITOR to an editor command, such as vim or code --wait."))
          (let* ((directory (platform-make-temporary-directory
                             *platform* (uiop:temporary-directory) "autolith-draft-"))
                 (pathname  (merge-pathnames "draft.txt" directory))
                 (started-p (terminal-ui-started-p ui)))
            (unwind-protect
                 (progn
                   (with-open-file (stream pathname :direction ':output :if-exists ':error
                                                   :external-format ':utf-8)
                     (write-string (line-editor-text editor) stream))
                   (let ((terminal (terminal-ui-terminal ui))
                         (resume-p (and started-p (fullscreen-terminal-ui-active-p ui))))
                     (terminal-screen--require-editor-ready terminal (fullscreen-terminal-ui-screen-status ui))
                     (unwind-protect
                          (progn
                            (when resume-p
                              (terminal-ui-fullscreen-leave ui))
                            (let ((status
                                    (terminal-call-with-editor
                                     terminal
                                     (lambda ()
                                       (nth-value 2
                                         (uiop:run-program
                                          (format nil "~A ~A" command
                                                  (uiop:escape-shell-token (uiop:native-namestring pathname)))
                                          :input ':interactive :output ':interactive :error-output ':interactive
                                          :ignore-error-status t))))))
                              (unless (eql status 0)
                                (error 'terminal-error
                                       :operation ':external-editor
                                       :message   (format nil "External editor exited with status ~A." status)))))
                       (when resume-p
                         (terminal-ui-fullscreen-enter ui))))
                   (let ((text (uiop:read-file-string pathname :external-format ':utf-8)))
                     (terminal-ui--clear-completions ui)
                     (terminal-ui--end-completion ui)
                     (line-editor-set-text editor (sanitize-text text))
                     (setf (terminal-ui-completion-dismissed-p ui) t))
                   (when started-p
                     (terminal-ui--paint-live ui)))
              (platform-delete-directory-tree *platform* directory :validate t :if-does-not-exist ':ignore)))))
    (terminal-fullscreen-unavailable (condition)
      (error condition))
    (error (condition)
      (terminal-ui-set-notice ui (format nil "External editor: ~A" condition) :duration-seconds 6)))
  nil)

(defmethod terminal-ui-dispatch-event ((ui terminal-ui) port (event (eql :edit-external)))
  "Edit the local composer externally without sending an input action to PORT."
  (declare (ignore port))
  (unless (or (terminal-ui-boot-divert-event ui event) (terminal-ui-selector ui))
    (terminal-ui-edit-externally ui))
  nil)
