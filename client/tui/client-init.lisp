(in-package #:autolith)

(-> configuration-terminal-init-path (configuration) pathname)
(defun configuration-terminal-init-path (configuration)
  "Return the pathname of the Lisp initialization file of the terminal client."
  (merge-pathnames "tui.lisp" (config :config-root configuration)))

(-> user-init-load-client-layer (configuration (member :site :terminal) &key (:stream stream)) (option pathname))
(defun user-init-load-client-layer (configuration layer &key (stream *error-output*))
  "Load LAYER for the client and report a failure on STREAM without stopping startup."
  (handler-case
      (let ((previous (config :terminal-theme configuration)))
        (prog1 (ecase layer
                 (:site
                  (user-init-load configuration :layers '(:site)))
                 (:terminal
                  (terminal-init--load configuration)))
          (unless (eq previous (config :terminal-theme configuration))
            (terminal-theme-install (config :terminal-theme configuration)))))
    (#+sbcl sb-sys:interactive-interrupt
     #+miser miser-sys:interactive-interrupt (condition)
      (error condition))
    (serious-condition (condition)
      (let ((pathname (handler-case
                          (ecase layer
                            (:site
                              (configuration-site-init-path configuration))
                            (:terminal
                              (configuration-terminal-init-path configuration)))
                        (error () nil))))
        (format stream "~&Autolith: ~(~A~) initialization failed~@[ at ~A~]: ~A~%"
                layer pathname (bounded-string (princ-to-string condition) :limit 400))
        (finish-output stream))
      nil)))

(-> user-init-load-site (configuration &key (:stream stream)) (option pathname))
(defun user-init-load-site (configuration &key (stream *error-output*))
  "Load the site layer of CONFIGURATION and report any failure on STREAM."
  (user-init-load-client-layer configuration ':site :stream stream))

(-> terminal-init--load (configuration) (option pathname))
(defun terminal-init--load (configuration)
  "Load the terminal initialization file of CONFIGURATION in the AUTOLITH package.

Return the pathname of the file, or NIL if the file does not exist."
  (let ((pathname (configuration-terminal-init-path configuration)))
    (when (probe-file pathname)
      (let ((*package*       (find-package '#:autolith))
            (*configuration* configuration))
        (load pathname :verbose nil :print nil))
      pathname)))
