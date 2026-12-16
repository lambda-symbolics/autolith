(in-package #:autolith)

(-> user-init-load-client-layer (configuration (member :site :user) &key (:stream stream)) (option pathname))
(defun user-init-load-client-layer (configuration layer &key (stream *error-output*))
  "Load LAYER for the client and report a failure on STREAM without stopping startup."
  (handler-case
      (let ((previous (config :terminal-theme configuration)))
        (prog1 (user-init-load configuration :layers (list layer))
          (unless (eq previous (config :terminal-theme configuration))
            (terminal-theme-install (config :terminal-theme configuration)))))
    (sb-sys:interactive-interrupt (condition)
      (error condition))
    (serious-condition (condition)
      (let ((pathname (handler-case
                          (ecase layer
                            (:site
                              (configuration-site-init-path configuration))
                            (:user
                              (configuration-user-init-path configuration)))
                        (error () nil))))
        (format stream "~&Autolith: ~(~A~) initialization failed~@[ at ~A~]: ~A~%"
                layer pathname (bounded-string (princ-to-string condition) :limit 400))
        (finish-output stream))
      nil)))

(-> user-init-load-site (configuration &key (:stream stream)) (option pathname))
(defun user-init-load-site (configuration &key (stream *error-output*))
  "Load the site layer of CONFIGURATION and report any failure on STREAM."
  (user-init-load-client-layer configuration ':site :stream stream))
