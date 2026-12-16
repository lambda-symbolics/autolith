(in-package #:autolith)

(-> terminal-ui-fullscreen--record-entry (list keyword list) list)
(defun terminal-ui-fullscreen--record-entry (entry state body)
  "Color ENTRY's original call header for STATE, preserving widgets and BODY."
  (let ((header-p t)
        (style    (case state (:success
                               ':success)
                              (:failure
                               ':failure)
                              (t
                               ':tool)))
        (marker   (case state (:success
                               #\✓)
                              (:failure
                               #\!)
                              (t
                               #\▸))))
    (append
     (loop for span in entry
           for text = (terminal-span-text span)
           for role = (terminal-span-style span)
           collect (if (and header-p (eq role ':tool))
                       (let ((label (if (uiop:string-prefix-p "▸ " text)
                                        (concatenate 'string (string marker) (subseq text 1))
                                        text)))
                          (termdown:item-with-text span label :role style))
                       span)
           when (find #\Newline text)
             do (setf header-p nil))
     body)))
