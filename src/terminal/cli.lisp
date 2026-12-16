(in-package #:autolith)

(-> main--authentication-provider (configuration (option string)) model-provider)
(defun main--authentication-provider (configuration selection)
  "Return a provider for the active or explicitly selected registration."
  (if selection
      (provider-authentication-provider configuration selection)
      (provider-create configuration)))

(-> main--output-styled-p (stream) boolean)
(defun main--output-styled-p (stream)
  "Return true when command-line output to STREAM may be styled."
  (and (interactive-stream-p stream)
       (terminal-environment-styling-p)))

(defmethod main--startup-failure-line (message (stream stream))
  "Color the failure line when STREAM supports terminal styling."
  (let ((line     (call-next-method))
        (sequence (and (main--output-styled-p stream)
                       (terminal-style-sequence ':failure))))
    (if sequence
        (concatenate 'string sequence line *terminal-style-reset*)
        line)))

(-> main-authenticate
    (configuration (option string) &optional (option keyword))
    null)
(defun main-authenticate (configuration selection &optional method)
  "Authenticate a registered provider using native METHOD before the UI starts."
  (let ((provider (main--authentication-provider configuration selection)))
    (provider--authentication-method provider method)
    (configuration-ensure-directories configuration)
    (let ((*api-key-input-file-descriptor* (terminal-standard-input-file-descriptor))
          (*api-key-output-styled-p*       (main--output-styled-p *standard-output*)))
      (format t "~&~A~%"
              (provider-authenticate-with-method
               provider method :stream *standard-output* :open-browser-p t))
      (when-let ((model (provider-authenticated-model configuration provider)))
        (let ((provider-name (provider-registration-name (model-provider-registration provider))))
          (setf (config :model-provider configuration) provider-name
                (config :model configuration)          model)
          (format t "~&Active provider: ~A; model: ~A.~%" provider-name model)))))
  nil)
