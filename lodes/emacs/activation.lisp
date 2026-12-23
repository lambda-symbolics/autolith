(in-package #:autolith)

(-> emacs--initialize-registry (tool-registry (option configuration)) (option function))
(defun emacs--initialize-registry (registry configuration)
  "Register Emacs operations when CONFIGURATION names an available socket."
  (when (emacs-server-available-p configuration)
    (let* ((descriptions (tool-registry-namespace-descriptions registry))
           (previous     (gethash "emacs" descriptions)))
      (emacs-register-tools registry)
      (let ((installed (gethash "emacs" descriptions)))
        (lambda ()
          (with-extension-registry-transaction
            (when (eq installed (gethash "emacs" descriptions))
              (if previous
                  (setf (gethash "emacs" descriptions) previous)
                  (remhash "emacs" descriptions)))))))))

(-> emacs--initialize-world (world-server) (option function))
(defun emacs--initialize-world (server)
  "Start Slynk outside the extension lock and return cleanup for this world."
  (let ((configuration (world-server-configuration server)))
    (when (config :slynk-directory configuration)
      (let* ((owner       (list nil))
             (cancelled-p nil)
             (thread
               (make-thread
                (lambda ()
                  (with-recursive-lock-held (*slynk-lock*)
                    (unless cancelled-p
                      (handler-case (slynk-start configuration :owner owner)
                        (error (condition) (warn "Could not start Slynk: ~A" condition))))))
                :name "Autolith Slynk start")))
        (lambda ()
          (unwind-protect
               (with-recursive-lock-held (*slynk-lock*)
                 (setf cancelled-p t)
                 (slynk--stop-owner owner))
            (unless (eq thread (current-thread))
              (join-thread thread))))))))

(-> emacs--slynk-action (configuration t t) string)
(defun emacs--slynk-action (configuration action owner)
  "Apply ACTION to Slynk and return the status text. OWNER identifies the lode run."
  (application--control-choice action '(:start :stop :status))
  (cond
    ((eq action ':stop)
     (slynk-stop)
     "Slynk stopped. sly connections to this image are closed.")
    ((and (eq action ':start) (null (config :slynk-directory configuration)))
     "Set AUTOLITH_SLYNK_DIRECTORY to the slynk/ directory of your sly installation, or start Autolith from M-x autolith-ide.")
    (t
     (when (eq action ':start)
       (slynk-start configuration :owner owner))
     (destructuring-bind (&key state port message &allow-other-keys) (slynk-status)
       (if (eq state ':running)
           (format nil "Slynk serves this image on ~A:~D. In Emacs: M-x sly-connect RET ~A RET ~D."
                   *slynk-interface* port *slynk-interface* port)
           (format nil "Slynk is ~(~A~)~@[: ~A~]." state message))))))

(-> emacs-activate (t) function)
(defun emacs-activate (context)
  "Register Emacs operations and arrange Slynk startup for ready worlds."
  (declare (ignore context))
  (let ((owner    (list nil))
        (active-p t))
    (register-application-command
     (application-command-create
      :definition-name   'emacs--slynk-command
      :name              "slynk"
      :description       "serve this image to sly"
      :tip               "Use `(slynk)` to start Slynk and show its port for M-x sly-connect, or `(slynk :stop)` to close it."
      :busy-behavior     ':inspect
      :terminal-behavior ':shared
      :lambda-list       '(&optional (action :start))
      :static-options    '(:start :stop :status)
      :handler           (lambda (application &optional (action ':start))
                           (let ((text (with-recursive-lock-held (*slynk-lock*)
                                         (unless active-p
                                           (error 'configuration-error :message "The Emacs lode is no longer active."))
                                         (emacs--slynk-action (application-configuration application) action owner))))
                             (application-present-document application (document-line text)))
                           ':continue)))
    (register-context-contributor "slynk-shared-image" 'slynk-shared-image)
    (tool-registry-register-initializer 'emacs #'emacs--initialize-registry)
    (world-ready-register-initializer 'emacs #'emacs--initialize-world)
    (lambda ()
      (with-recursive-lock-held (*slynk-lock*)
        (setf active-p nil)
        (slynk--stop-owner owner)))))
