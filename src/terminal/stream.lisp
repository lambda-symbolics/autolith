(in-package #:autolith)

;;;; -- Application transport adapter --

(-> terminal-current-size () (values integer integer))
(defun terminal-current-size ()
  "Return current terminal rows and columns through Clinedi's size lookup."
  (clinedi:terminal-current-size
   :file-descriptor (terminal-standard-input-file-descriptor)
   :default-rows    *terminal-default-rows*
   :default-columns *terminal-default-columns*))

(defmethod terminal--write ((terminal stream-terminal) (text string))
  "Write trusted application presentation to the stream transport."
  (write-string text (stream-terminal-output-stream terminal))
  nil)


;;;; -- Scoped Keybindings --

(defparameter *terminal-keybinds-override* nil
  "The stream terminal keybindings for the current scope, or NIL to use local keybindings.")

(defmacro with-terminal-keybinds ((bindings) &body body)
  "Evaluate BINDINGS once and use that table for stream terminals in BODY.
Use local keybindings if BINDINGS is NIL. Return the values of BODY."
  `(let ((*terminal-keybinds-override* ,bindings))
     ,@body))


;;;; -- Public Construction --

(-> stream-terminal-create
    (&key
     (:configuration (option configuration))
     (:keybinds (option hash-table))
     (:input-stream stream)
     (:output-stream stream)
     (:input-file-descriptor integer)
     (:rows integer)
     (:columns integer))
    stream-terminal)
(defun stream-terminal-create
    (&key configuration keybinds
       (input-stream *standard-input*)
       (output-stream *standard-output*)
       (input-file-descriptor 0)
       (rows *terminal-default-rows*)
       (columns *terminal-default-columns*))
  "Create a stream terminal that uses KEYBINDS if supplied.
If KEYBINDS is NIL, read the bindings from CONFIGURATION or use the defaults."
  (let ((keybinds-source (cond
                          (keybinds
                           (constantly keybinds))
                          (configuration
                           (lambda () (config :keybinds configuration)))
                          (t
                           (constantly *terminal-keybinds-default*)))))
    (flet ((effective-keybinds ()
             "Return the scoped bindings if supplied or read the local bindings."
             (or *terminal-keybinds-override* (funcall keybinds-source))))
      (make-instance 'stream-terminal
                     :keybinds-source       #'effective-keybinds
                     :event-decoder
                     (lambda (stream &key (escape-delay *terminal-escape-delay-seconds*))
                       (terminal--decode-editing-event
                        stream :escape-delay escape-delay :bindings (effective-keybinds)))
                     :event-prefix-p-function
                     (lambda (character)
                       (terminal--event-prefix-p character (effective-keybinds)))
                     :input-stream          input-stream
                     :output-stream         output-stream
                     :input-file-descriptor input-file-descriptor
                     :rows                  (if (plusp rows)
                                                rows
                                                *terminal-default-rows*)
                     :columns               (if (plusp columns)
                                                columns
                                                *terminal-default-columns*)))))

(-> terminal--terminal-mode-or-nil (stream-terminal) t)
(defun terminal--terminal-mode-or-nil (terminal)
  "Capture native mode through the transport adapter for attachment integration."
  (clinedi:terminal-capture-input-mode terminal))
