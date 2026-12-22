(in-package #:autolith)

;;;; -- Transcript Actions --

(defparameter *application-transcript-action-notice-seconds* 4
  "The duration of clipboard and browser notices in seconds.")

(defparameter *application-opened-url-notice-cells* 60
  "The longest URL shown whole in an opening notice before it is abbreviated.")

(-> terminal-ui--transcript-action-notice (terminal-ui string &key (:status-row-p boolean)) null)
(defun terminal-ui--transcript-action-notice (ui text &key status-row-p)
  "Show TEXT transiently in UI. Use the modeline if STATUS-ROW-P is true."
  (terminal-ui-set-notice ui text :duration-seconds *application-transcript-action-notice-seconds*
                                 :status-row-p      status-row-p)
  nil)

(-> terminal-ui-copy-text (terminal-ui string) boolean)
(defun terminal-ui-copy-text (ui text)
  "Copy TEXT to the host clipboard and the terminal of UI.
Return whether either request succeeded, and show a notice with the outcome.
Only report a host clipboard failure if neither request succeeded."
  (let ((lines (1+ (count #\Newline (string-right-trim '(#\Newline) text)))))
    (multiple-value-bind (host-p terminal-p host-condition)
        (sophisticated-clipboard:clipboard-copy-text text :terminal-writer (terminal-ui-clipboard-writer ui))
      (terminal-ui--transcript-action-notice
       ui
       (cond
         (host-p
          (format nil "copied ~D line~:P to the clipboard" lines))
         (terminal-p
          (format nil "sent ~D line~:P to the terminal clipboard" lines))
         (t
           (format nil "nothing copied: ~A" host-condition)))
       :status-row-p t)
      (or host-p terminal-p))))

(-> terminal-ui-open-url (terminal-ui string) boolean)
(defun terminal-ui-open-url (ui url)
  "Open URL with the default application of UI's host and announce the outcome."
  (cond
    ((platform-open-url *platform* url)
     (terminal-ui--transcript-action-notice
      ui
      (format nil "opening ~A"
              (text-cell-prefix url *application-opened-url-notice-cells*)))
     t)
    (t
     (terminal-ui--transcript-action-notice
      ui "no URL launcher is available on this host")
     nil)))

(-> terminal-ui-transcript-action (terminal-ui list) null)
(defun terminal-ui-transcript-action (ui action)
  "Perform clicked transcript ACTION in UI: (:copy TEXT), (:open-url URL) or (:insert TEXT).

Inserting puts TEXT, such as a tool call's Lisp invocation, into the composer.
All three happen where the terminal is: the clipboard and the browser are the
user's own."
  (when (stringp (second action))
    (case (first action)
      (:copy
       (terminal-ui-copy-text ui (second action)))
      (:open-url
       (terminal-ui-open-url ui (second action)))
      (:insert
       (terminal-ui-insert-input ui (second action)))))
  nil)

(-> terminal-ui-connect-transcript-actions (terminal-ui) null)
(defun terminal-ui-connect-transcript-actions (ui)
  "Route clicks on UI's transcript widgets and links to its actions."
  (setf (terminal-ui-action-function ui)
        (lambda (action)
          (terminal-ui-transcript-action ui action)))
  nil)
